use super::{
    super::{
        abi::{CompiledExpr, JitEnv},
        body::BodyCx,
        jit::{Names, host_isa},
        lower::{Channel, HelperFuncIds, HelperRefs, LowerCtx, StateChannel, TailCtx},
    },
    *,
};
use crate::{
    ExecCtx, Node, NodeView, TagValue, Update,
    env::Env,
    expr::{Expr, ExprKind},
    fusion::{LambdaSites, emit_helpers::all_helpers, kernel_abi::KernelSig},
    node::Nop,
};
use ahash::AHashMap;
use arcstr::literal;
use cranelift_codegen::{
    Context,
    ir::{
        AbiParam, ExternalName, Function, InstructionData, Signature, Type as ClifTy,
        UserExternalName,
    },
};
use cranelift_frontend::FunctionBuilderContext;
use cranelift_jit::{JITBuilder, JITModule};
use cranelift_module::{Linkage, Module, default_libcall_names};
use graphix_types::SourcePosition;
use netidx_value::Typ;
use std::{
    cell::{Cell, OnceCell, RefCell},
    collections::BTreeMap,
    fmt,
};
use triomphe::Arc;

pub(in crate::fusion::emit) struct EmitNode {
    spec: Arc<Expr>,
    typ: Type,
    nop: Nop,
    emit: Box<dyn Fn(&mut BodyCx) -> Result<CompiledExpr> + Send + Sync>,
}

impl fmt::Debug for EmitNode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("EmitNode").field("typ", &self.typ).finish()
    }
}

impl EmitNode {
    pub(in crate::fusion::emit) fn new(
        typ: Type,
        emit: impl Fn(&mut BodyCx) -> Result<CompiledExpr> + Send + Sync + 'static,
    ) -> Node {
        let spec = Arc::new(Expr::new(
            ExprKind::Constant(netidx_value::Value::Null),
            SourcePosition::default(),
        ));
        let nop = Nop { typ: typ.clone() };
        Node::new(Self { spec, typ, nop, emit: Box::new(emit) })
    }
}

impl Update for EmitNode {
    fn update(&mut self, _ctx: &mut ExecCtx<'_>) -> &TagValue {
        unreachable!("EmitNode is for CLIF emission tests only")
    }

    fn for_each_child<'a>(&'a self, _f: &mut dyn FnMut(&'a Node)) {}

    fn for_each_child_mut(&mut self, _f: &mut dyn FnMut(&mut Node)) {}

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::Nop(&self.nop)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        (self.emit)(cx)
    }
}

pub(in crate::fusion::emit) struct EmittedTestFn {
    pub(in crate::fusion::emit) func: Function,
    helper_by_index: AHashMap<u32, &'static str>,
    helper_sigs: AHashMap<&'static str, Signature>,
}

impl EmittedTestFn {
    pub(in crate::fusion::emit) fn helper_calls(&self) -> Vec<&'static str> {
        let mut out = Vec::new();
        for block in self.func.layout.blocks() {
            for inst in self.func.layout.block_insts(block) {
                if let InstructionData::Call { func_ref, .. } = self.func.dfg.insts[inst]
                    && let ExternalName::User(uref) =
                        self.func.dfg.ext_funcs[func_ref].name
                {
                    let uname = &self.func.params.user_named_funcs()[uref];
                    if let Some(&name) = self.helper_by_index.get(&uname.index) {
                        out.push(name);
                    }
                }
            }
        }
        out
    }

    pub(in crate::fusion::emit) fn compile_jit(
        mut self,
    ) -> Result<(JITModule, *const u8)> {
        let isa = host_isa()?;
        let mut builder = JITBuilder::with_isa(isa, default_libcall_names());
        for h in all_helpers() {
            builder.symbol(h.name, h.ptr);
        }
        let mut module = JITModule::new(builder);
        let mut declared: AHashMap<&'static str, u32> = AHashMap::new();
        let urefs: Vec<_> = self.func.params.user_named_funcs().keys().collect();
        for uref in urefs {
            let idx = self.func.params.user_named_funcs()[uref].index;
            if let Some(&name) = self.helper_by_index.get(&idx) {
                let mod_idx = match declared.get(name) {
                    Some(&id) => id,
                    None => {
                        let sig = self
                            .helper_sigs
                            .get(name)
                            .ok_or_else(|| anyhow!("missing helper sig {name}"))?;
                        let id = module.declare_function(name, Linkage::Import, sig)?;
                        let raw = id.as_u32();
                        declared.insert(name, raw);
                        raw
                    }
                };
                self.func
                    .params
                    .reset_user_func_name(uref, UserExternalName::new(0, mod_idx));
            }
        }
        let fn_id =
            module.declare_function("test_fn", Linkage::Local, &self.func.signature)?;
        let mut ctx = Context::for_function(self.func);
        module.define_function(fn_id, &mut ctx)?;
        module.finalize_definitions()?;
        let ptr = module.get_finalized_function(fn_id);
        Ok((module, ptr))
    }
}

pub(in crate::fusion::emit) fn emit_test_fn(
    param_tys: &[ClifTy],
    ret_tys: &[ClifTy],
    build: impl FnOnce(&mut BodyCx, &[ClifValue]) -> Result<Option<Vec<ClifValue>>>,
) -> Result<EmittedTestFn> {
    let isa = host_isa()?;
    let cc = isa.default_call_conv();
    let frontend = isa.frontend_config();
    let mut names = Names::default();
    let mut helper_by_index: AHashMap<u32, &'static str> = AHashMap::new();
    let mut helper_sigs: AHashMap<&'static str, Signature> = AHashMap::new();
    let helper_ids = HelperFuncIds::new(cc, |name, sig| {
        let id = names.local(sig);
        helper_by_index.insert(id.as_u32(), name);
        helper_sigs.insert(name, sig.clone());
        Ok(id)
    })?;
    let names = RefCell::new(&mut names);
    let helper_refs = HelperRefs::new(&helper_ids, &names);
    let mut sig = Signature::new(cc);
    for &t in param_tys {
        sig.params.push(AbiParam::new(t));
    }
    for &t in ret_tys {
        sig.returns.push(AbiParam::new(t));
    }
    let mut func = Function::with_name_signature(
        cranelift_codegen::ir::UserFuncName::user(0, 0),
        sig,
    );
    let mut fbc = FunctionBuilderContext::new();
    let mut b = FunctionBuilder::new(&mut func, &mut fbc);
    let entry = b.create_block();
    b.append_block_params_for_function_params(entry);
    b.switch_to_block(entry);
    b.seal_block(entry);
    let entry_params: Vec<ClifValue> = b.block_params(entry).to_vec();
    let zero = b.ins().iconst(types::I64, 0);
    let tail_scrut = b.declare_var(types::I64);
    b.def_var(tail_scrut, zero);
    let kernel = KernelSig {
        fn_name: literal!("test_fn"),
        params: Vec::new(),
        return_type: Type::Primitive(Typ::I64.into()),
        has_tail_loop: false,
        skipped_args: Vec::new(),
        tail_invariant: Vec::new(),
        site_block_words: Default::default(),
    };
    let env_types = Env::default();
    let callee_refs = BTreeMap::new();
    let callee_ids = BTreeMap::new();
    let callee_layouts = AHashMap::new();
    let chunks = RefCell::new(Vec::new());
    let child_roots = OnceCell::new();
    let consts = RefCell::new(Vec::new());
    let builtin_apply_sites = nohash::IntMap::default();
    let lambda_call_sites = LambdaSites::default();
    let loops = nohash::IntMap::default();
    let lower = LowerCtx {
        tail: TailCtx {
            loop_head: None,
            param_mark: 0,
            call_slots: &kernel.params,
            tail_scrut_stale_acc: tail_scrut,
        },
        born_flag: zero,
        wake_flag: zero,
        caught_up_birth_flag: zero,
        run_gen: zero,
        claims: Channel::State,
        state: StateChannel::new(zero),
        site: StateChannel::new(zero),
        region_inputs_ptr: zero,
        region_captures: &[],
        parent_let_slots: None,
        callee_layouts: &callee_layouts,
        slot_tables: RefCell::new(Vec::new()),
        closed_frame: RefCell::new(None),
        callee_refs: &callee_refs,
        callee_ids: &callee_ids,
        helper_ids: &helper_ids,
        helper_refs,
        chunks: &chunks,
        outline_frame: Cell::new(None),
        grow_slot: Cell::new(None),
        chunk: false,
        owned_floor: 0,
        ladder: RefCell::default(),
        in_flight_bufs: RefCell::new(Vec::new()),
        owned_input_stack: RefCell::new(Vec::new()),
        collection_site: Cell::new(None),
        recursion_call: Cell::new(None),
        self_call_roots: RefCell::new(Vec::new()),
        child_roots: &child_roots,
        consts: &consts,
        names: &names,
        kernel: &kernel,
        pending_exit: RefCell::new(None),
        builtin_apply_sites: &builtin_apply_sites,
        lambda_call_sites: &lambda_call_sites,
        loops: &loops,
        self_call: None,
        type_env: &env_types,
        frontend,
    };
    let mut jit_env = JitEnv::new();
    let mut cx = BodyCx { b: &mut b, env: &mut jit_env, ctx: &lower };
    if let Some(rets) = build(&mut cx, &entry_params)? {
        cx.b.ins().return_(&rets);
    }
    if let Some(exit) = lower.pending_exit.borrow().as_ref().copied() {
        b.switch_to_block(exit);
        b.seal_block(exit);
        b.ins().return_(&[]);
    }
    b.finalize(frontend);
    Ok(EmittedTestFn { func, helper_by_index, helper_sigs })
}
