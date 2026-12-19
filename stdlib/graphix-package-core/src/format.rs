use crate::{CachedVals, EvalCached, ImageState};
use ahash::AHashSet;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::{
    CompileCtx, ExecCtx, Node, Scope, TypSlice,
    effects::Effect,
    env::Env,
    errf,
    expr::ExprId,
    image::ImageBuf,
    node::coretraits,
    rep,
    typ::{AbstractId, CastInput, FnType, Naked, Type, Unnamed},
};
use netidx::{path::Path, publisher::Typ, subscriber::Value};
use netidx_core::pack::{Pack, PackError};
use poolshark::local::LPooled;
use std::{borrow::Cow, fmt::Debug, marker::PhantomData};

/// The success member `T` of a `Result<T, E>` return type, in either the
/// named form or the expanded `[T, Error<E>]` form. Shape only; the
/// typecheck-time validation is [`data_target`].
pub fn cast_target(rtype: &Type) -> Option<Type> {
    let target = rtype.with_deref(|t| match t? {
        Type::Ref(tr)
            if Path::basename(&*tr.name) == Some("Result") && tr.params.len() == 2 =>
        {
            Some(tr.params[0].clone())
        }
        Type::Set(elements) if elements.len() == 2 => {
            elements.iter().find(|elem| !matches!(elem, Type::Error(_))).cloned()
        }
        _ => None,
    })?;
    without_errors(&target)
}

/// `t` with its error members gone: data is never cast into an error (a
/// checker may bind the success type to a union holding one), and a type
/// that is only errors is no target.
fn without_errors(t: &Type) -> Option<Type> {
    fn member(t: &Type) -> Option<Type> {
        t.with_deref(|d| match d? {
            Type::Error(_) => None,
            Type::Primitive(p) if p.contains(Typ::Error) => {
                let mut p = *p;
                p.remove(Typ::Error);
                (!p.is_empty()).then(|| Type::Primitive(p))
            }
            _ => Some(t.clone()),
        })
    }
    t.with_deref(|d| match d? {
        Type::Set(els) => {
            let mut kept = els.iter().filter_map(member);
            match (kept.next(), kept.next()) {
                (None, _) => None,
                (Some(one), None) => Some(one),
                (Some(a), Some(b)) => {
                    Some(Type::Set(TypSlice::from_iter([a, b].into_iter().chain(kept))))
                }
            }
        }
        _ => member(t),
    })
}

/// The success member of the `Result` `t`, when a read can cast to it.
fn result_cast_type(env: &Env, t: &Type) -> Option<Type> {
    cast_target(t).filter(|t| castable(env, t))
}

/// Whether a read can cast to `t`: the checker's Concrete rule.
pub fn castable(env: &Env, t: &Type) -> bool {
    t.is_concrete(env)
}

/// A type-directed builtin's target: the success type of its resolved
/// return type, set at init and again at `typecheck1`, imaged with it.
#[derive(Debug, Default, Clone, netidx_derive::Pack)]
pub struct CastTarget {
    typ: Option<Type>,
    check_keys: bool,
}

impl CastTarget {
    fn convert(
        &self,
        t: &Type,
        env: &Env,
        v: Value,
        input: CastInput,
        unnamed: Unnamed,
    ) -> Value {
        t.cast_with(env, None, v, input, self.check_keys, unnamed).unwrap_or_else(|e| e)
    }

    pub fn of(env: &Env, resolved: Option<&FnType>) -> Self {
        Self::of_result(env, resolved.map(|ft| &ft.rtype))
    }

    /// The target of a value of the `Result` type `result`.
    pub fn of_result(env: &Env, result: Option<&Type>) -> Self {
        let typ = result.and_then(|t| result_cast_type(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    /// The target of an element of this target, an array.
    pub fn element(&self, env: &Env) -> Self {
        let elem = self.typ.as_ref().and_then(|t| {
            t.with_deref(|t| match t? {
                Type::Array(e) => Some((**e).clone()),
                _ => None,
            })
        });
        let typ = elem.filter(|t| castable(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    /// The target of the field `name` of the struct the `Result` a call
    /// returns holds, past a `Result` the field itself may be.
    pub fn of_field(env: &Env, resolved: Option<&FnType>, name: &str) -> Self {
        let mut held = resolved.and_then(|ft| cast_target(&ft.rtype));
        // the struct may be written by a name
        while let Some(named) = held.as_ref().and_then(|t| {
            t.with_deref(|t| t.filter(|t| matches!(t, Type::Ref(_))).cloned())
        }) {
            held = named.lookup_ref(env).ok()
        }
        let field = held.and_then(|t| {
            t.with_deref(|t| match t? {
                Type::Struct(fields) => {
                    fields.iter().find(|(n, _, _)| n == name).map(|(_, t, _)| t.clone())
                }
                _ => None,
            })
        });
        // the field may hold a `Result` of what is read
        let field = field.map(|t| cast_target(&t).unwrap_or(t));
        let typ = field.filter(|t| castable(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    pub fn refresh(&mut self, env: &Env, resolved: &FnType) {
        *self = Self::of(env, Some(resolved))
    }

    /// Whether a part of the target reads a number exactly
    /// (`Type::holds_exact_number`).
    pub fn holds_exact_number(&self, env: &Env) -> bool {
        self.typ.as_ref().is_some_and(|t| t.holds_exact_number(env))
    }

    /// `v` cast to the target, or as it is when there is none.
    pub fn cast(&self, env: &Env, v: Value, unnamed: Unnamed) -> Value {
        match &self.typ {
            Some(t) => self.convert(t, env, v, CastInput::Data, unnamed),
            None => v,
        }
    }

    /// One value of `input` data read into the target. `Err` is the
    /// refusal, so an error value the data holds is told from it.
    pub fn read_one(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        input: CastInput,
        unnamed: Unnamed,
    ) -> std::result::Result<Value, Value> {
        match &self.typ {
            Some(t) => t.cast_with(env, None, v, input, self.check_keys, unnamed),
            None => Err(errf!(tag, "no concrete return type found")),
        }
    }

    /// The target of one value of a reader that answers batches,
    /// `` [`Eof, Array<T>] ``: T.
    pub fn of_batch(env: &Env, resolved: Option<&FnType>) -> Self {
        fn element(t: &Type) -> Option<Type> {
            t.with_deref(|t| match t? {
                Type::Array(e) => Some((**e).clone()),
                Type::Set(ts) => ts.iter().find_map(element),
                _ => None,
            })
        }
        let typ = resolved
            .and_then(|ft| cast_target(&ft.rtype))
            .and_then(|t| element(&t))
            .filter(|t| castable(env, t));
        let check_keys = typ.as_ref().is_some_and(|t| t.holds_abstract(env));
        Self { typ, check_keys }
    }

    /// The values `found` at the front of a buffer, each read into the
    /// target, and the bytes they take. They stop before one the cast
    /// refuses; where the first is refused, the answer is its refusal and
    /// its bytes alone, so the reader that takes them is past it.
    pub fn read_front<F: FrontFormat>(
        &self,
        env: &Env,
        found: &mut Vec<(Value, usize)>,
        all: usize,
        unnamed: Unnamed,
    ) -> (std::result::Result<LPooled<Vec<Value>>, Value>, usize) {
        let mut read: LPooled<Vec<Value>> = LPooled::take();
        let mut before = 0;
        for (v, end) in found.drain(..) {
            match self.read_one(env, &F::TAG, v, F::INPUT, unnamed) {
                Ok(v) => {
                    read.push(v);
                    before = end
                }
                Err(e) if read.is_empty() => return (Err(e), end),
                Err(_) => return (Ok(read), before),
            }
        }
        (Ok(read), all)
    }

    /// What a reader whose errors are tagged `tag` hands back: its own
    /// error as it is, and data as [`Self::read_data`] does.
    pub fn read(&self, env: &Env, tag: &ArcStr, v: Value, unnamed: Unnamed) -> Value {
        match v {
            v @ Value::Error(_) => v,
            v => self.read_data(env, tag, v, unnamed),
        }
    }

    /// [`Self::read`] of JSON or TOML data (`CastInput::Text`), whose
    /// decimals stand for floats read exactly where `exact_floats`.
    pub fn read_text(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        exact_floats: bool,
        unnamed: Unnamed,
    ) -> Value {
        match (&self.typ, v) {
            (Some(t), v) if !matches!(v, Value::Error(_)) => {
                self.convert(t, env, v, CastInput::Text { exact_floats }, unnamed)
            }
            (_, v) => self.read(env, tag, v, unnamed),
        }
    }

    /// Binary data with preserved composite kinds, read into the target.
    pub fn read_marked_data(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        unnamed: Unnamed,
    ) -> Value {
        match &self.typ {
            Some(t) => self.convert(t, env, v, CastInput::Marked, unnamed),
            None => errf!(tag, "no concrete return type found"),
        }
    }

    /// Data cast to the target (an error in it refused like any value the
    /// target does not admit), or with no target an error saying so.
    pub fn read_data(
        &self,
        env: &Env,
        tag: &ArcStr,
        v: Value,
        unnamed: Unnamed,
    ) -> Value {
        match &self.typ {
            Some(t) => self.convert(t, env, v, CastInput::Data, unnamed),
            None => errf!(tag, "no concrete return type found"),
        }
    }
}

/// A text format's input: a string, or bytes holding one.
#[derive(Debug)]
pub enum ReadInput {
    Str(ArcStr),
    Bytes(bytes::Bytes),
}

impl ReadInput {
    /// `v`, when it is a string or bytes.
    pub fn of(v: &Value) -> Option<Self> {
        match v {
            Value::String(s) => Some(Self::Str(s.clone())),
            Value::Bytes(b) => Some(Self::Bytes((**b).clone())),
            _ => None,
        }
    }
}

/// A format a typed reader parses: what it reads its input from, how it
/// parses it, and the tag of its own errors.
pub trait ReadFormat: Debug + Send + Sync + 'static {
    const NAME: &str;
    const TAG: ArcStr;
    /// Where the reader `NAME` takes `#strict` and its input, among its
    /// arguments.
    const STRICT: usize;
    const INPUT: usize;
    type Args;

    /// What `parse` takes for the reader's `input`, none where the format
    /// does not read such a value; `exact` when the target holds a number
    /// read exactly ([`CastTarget::holds_exact_number`]), which a number
    /// the format names past a float's precision should reach exactly.
    fn args(input: &Value, exact: bool) -> Option<Self::Args>;

    /// The parsed value, or an error tagged `TAG`.
    fn parse(args: Self::Args) -> Value;

    /// What the reader hands back for what `parse` made.
    fn read(target: &CastTarget, env: &Env, v: Value, unnamed: Unnamed) -> Value {
        target.read(env, &Self::TAG, v, unnamed)
    }
}

/// What a typed reader does with a field of the data that a struct of its
/// target does not name: dropped, or refused under `#strict`.
pub fn unnamed(strict: bool) -> Unnamed {
    match strict {
        true => Unnamed::Refused,
        false => Unnamed::Dropped,
    }
}

/// A builtin that parses its input with `F` and casts what it parsed to
/// its call site's type, in the cycle its input arrives. A struct of the
/// type reads the fields it names: a field of the data it does not name
/// is dropped, or refused under `#strict`, the builtin's first argument.
#[derive(Debug)]
pub struct TypedRead<F> {
    target: CastTarget,
    exact: bool,
    format: PhantomData<fn() -> F>,
}

impl<F> TypedRead<F> {
    fn new(env: &Env, target: CastTarget) -> Self {
        Self { exact: target.holds_exact_number(env), target, format: PhantomData }
    }
}

impl<F> Default for TypedRead<F> {
    fn default() -> Self {
        Self { target: CastTarget::default(), exact: false, format: PhantomData }
    }
}

impl<F> ImageState for TypedRead<F> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.target.encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        Ok(Self::new(&ctx.env, CastTarget::decode(buf)?))
    }
}

impl<F: ReadFormat> EvalCached for TypedRead<F> {
    const NAME: &str = F::NAME;
    const EFFECT: Effect = Effect::Stateless(None);

    fn init(
        ctx: &mut CompileCtx,
        _typ: &FnType,
        resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self::new(&ctx.env, CastTarget::of(&ctx.env, resolved))
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.target.refresh(&ctx.env, resolved);
        self.exact = self.target.holds_exact_number(&ctx.env);
        Ok(())
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        let unnamed = unnamed(from.get::<bool>(F::STRICT)?);
        let parsed = F::parse(F::args(from.value(F::INPUT)?, self.exact)?);
        let v = coretraits::with_display_hooks(ctx, |env| {
            F::read(&self.target, env, parsed, unnamed)
        });
        (!ctx.interrupted()).then_some(v)
    }
}

/// A format whose values a reader takes off the front of a buffer: what
/// frames a stream of them.
pub trait FrontFormat: Debug + Send + Sync + 'static {
    const TAG: ArcStr;

    /// The data a value `front` found is, to the cast that reads it.
    const INPUT: CastInput;

    /// The whole values at the front of `data`, at most `max` of them,
    /// each with the offset it ends at, and how many bytes all of them
    /// take with what separates them from the next. Where more data may
    /// follow (`!at_end`), a value the data cuts short is left for it, as
    /// is one that runs to the data's end and may go on; at the end the
    /// first is an error tagged `TAG` and the second is whole. `exact` as
    /// [`ReadFormat::prepare_args`] has it.
    fn front(
        data: &[u8],
        max: usize,
        at_end: bool,
        exact: bool,
    ) -> std::result::Result<(LPooled<Vec<(Value, usize)>>, usize), Value>;
}

/// How a writer serializes a value: an object's entries or a sequence's
/// elements, each with the type that directs it, or a leaf.
pub enum Shape {
    Object(LPooled<Vec<(ArcStr, Value, Option<Type>)>>, Keys),
    Seq(LPooled<Vec<(Value, Option<Type>)>>),
    Pairs(LPooled<Vec<(Value, Option<Type>, Value, Option<Type>)>>),
    Leaf(Value),
}

/// Whose keys an object's are: a struct's fields, which a cast reads
/// back as null when one is left out, or data (a map's, an abstract
/// value's name).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Keys {
    Fields,
    Data,
}

/// How a writer writes the values it meets.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Form {
    /// JSON or TOML: an abstract value as an object of one entry keyed by
    /// its type's name, the data its `Cast` implementation writes inside,
    /// so a reader tells it from every other value; a `Transparent` value
    /// as what its parameter writes, under no key; a map as an object
    /// only under a `string` key type.
    Text,
    /// The data inside an abstract value of [`Form::Text`] whose `Cast`
    /// implementation reads it with `from_value`, a cast of data: an
    /// abstract value as the data its implementation writes; a map as
    /// under `Text`.
    Data,
    /// A template's data, which nothing reads back: an abstract value as
    /// the data its implementation writes; a map whose keys are scalars
    /// that print apart as an object keyed by their text.
    Template,
}

/// The f64 a text writer gives an f32: the one its shortest decimal
/// names, which is the number the program wrote and reads back to it.
pub fn f32_as_written(n: f32) -> f64 {
    format_compact!("{n}").parse().unwrap_or(n as f64)
}

/// The data the abstract value `v`, `depth` implementations into a
/// write, is written as, with the type that directs it: its
/// representation's type when that is the data, else none.
fn data_of(env: &Env, v: &Value, depth: usize) -> Result<(Option<Type>, Value)> {
    use graphix_compiler::abstract_value::{Written, written_as};
    Ok(match written_as(v, depth)? {
        Written::Representation(g) => (
            env.abstract_reps.get(&g.id).map(|r| r.instantiate_with(&g.params)),
            g.payload.clone(),
        ),
        Written::Ran(d) => (None, d),
    })
}

/// The form the data of a text's abstract value of type `id` at `params` is
/// written in: as its reader reads it, text where it reads the representation,
/// else data, which `from_value` casts.
fn form_inside(env: &Env, id: AbstractId, params: &TypSlice<Type>) -> Form {
    match env.read_as_representation_type(id, params) {
        true => Form::Text,
        false => Form::Data,
    }
}

/// What a writer writes of a value: its data, with the type that directs
/// it, the name of the abstract type whose object a text holds it in,
/// and the form its parts are written in.
struct Written<'a> {
    t: Option<Type>,
    v: Cow<'a, Value>,
    wrapper: Option<ArcStr>,
    form: Form,
}

/// `v` as a writer writes it in `form`. What `abstract_value::to_data`
/// refuses is refused.
fn written<'a>(
    env: &Env,
    mut t: Option<Type>,
    v: &'a Value,
    mut form: Form,
) -> Result<Written<'a>> {
    use graphix_compiler::abstract_value::{self, GxAbstract};
    let transparent = |g: &&GxAbstract| g.id == AbstractId::transparent();
    let mut v = Cow::Borrowed(v);
    for depth in 0.. {
        let Value::Abstract(_) = &*v else { break };
        let (dt, d) = match (form, abstract_value::get(&v)) {
            (Form::Text, Some(mut g)) if transparent(&g) => {
                while let Some(p) = abstract_value::get(&g.payload).filter(transparent) {
                    g = p
                }
                match abstract_value::get(&g.payload) {
                    Some(p) => {
                        form = form_inside(env, p.id, &p.params);
                        data_of(env, &g.payload, depth)?
                    }
                    None => (g.params.first().cloned(), g.payload.clone()),
                }
            }
            (Form::Text, g) => {
                let wrapper = g.map(|g| g.name.clone());
                let form = g.map_or(Form::Text, |g| form_inside(env, g.id, &g.params));
                let (t, d) = data_of(env, &v, depth)?;
                return Ok(Written { t, v: Cow::Owned(d), wrapper, form });
            }
            (Form::Data | Form::Template, _) => data_of(env, &v, depth)?,
        };
        t = dt;
        v = Cow::Owned(d);
    }
    Ok(Written { t, v, wrapper: None, form })
}

/// `v`'s shape under `t`, the type its call site gave it, and the form
/// its parts are written in: a struct is an object, a map as `form`
/// says; an array, a list, a tuple or a variant's tag and payload a
/// sequence; a bare variant its tag; a union reads as the member `v`
/// inhabits. `v` is the program's value: its kind markers decide
/// members, lists and composites, and an abstract value in it is written
/// as `form` says. Where the type says nothing (`None`, `Any`, an open
/// variable), an unmarked non-empty array of `(string, _)` pairs in key
/// order (data a read left untyped) reads as an object.
pub fn shape(
    env: &Env,
    t: Option<&Type>,
    v: &Value,
    form: Form,
) -> Result<(Shape, Form)> {
    let w = written(env, t.and_then(|t| constructor(env, t)), v, form)?;
    let (t, v, form) = (w.t, w.v, w.form);
    if let Some(name) = w.wrapper {
        let mut entry: LPooled<Vec<_>> = LPooled::take();
        entry.push((name, v.into_owned(), t));
        return Ok((Shape::Object(entry, Keys::Data), form));
    }
    let t = t.and_then(|t| constructor(env, &t));
    let v = &*v;
    let shape = match (t.as_ref(), v) {
        (Some(Type::Set(ts)), v) => {
            let member = graphix_compiler::typ::member_of(env, ts, v).map(|i| &ts[i]);
            return shape(env, member, v, form);
        }
        (Some(Type::Struct(fs)), v) => match rep::read_struct(v).map(rep::Parts::elems) {
            Some(a) if fs.len() == a.len() => {
                let mut entries: LPooled<Vec<_>> = LPooled::take();
                for (f, (_, t, _)) in a.iter().zip(fs.iter()) {
                    if let Some((k, v)) = rep::field(f) {
                        entries.push((k.clone(), v.clone(), Some(t.clone())));
                    }
                }
                Shape::Object(entries, Keys::Fields)
            }
            _ => untyped_shape(env, v, form)?,
        },
        (Some(Type::Map(t)), Value::Map(m)) => {
            map_shape(env, Some(&t.key), Some(&t.value), m, form)?
        }
        (Some(Type::Array(e)), v) if let Some(a) = rep::array_elems(v) => {
            Shape::Seq(a.iter().map(|x| (x.clone(), Some(Type::clone(e)))).collect())
        }
        (Some(Type::List(e)), v) if graphix_compiler::list::is_list(v) => Shape::Seq(
            graphix_compiler::list::Iter::new(v.clone())
                .map(|x| (x, Some(Type::clone(e))))
                .collect(),
        ),
        (Some(Type::Tuple(ts)), v) => match rep::read_tuple(v).map(rep::Parts::elems) {
            Some(a) if ts.len() == a.len() => Shape::Seq(
                a.iter()
                    .zip(ts.iter())
                    .map(|(x, t)| (x.clone(), Some(t.clone())))
                    .collect(),
            ),
            _ => untyped_shape(env, v, form)?,
        },
        (Some(Type::Variant(_, ps, _)), v) => match rep::read_variant(v) {
            Some((tag, p)) if !ps.is_empty() && p.elems().len() == ps.len() => {
                let payload = p
                    .elems()
                    .iter()
                    .zip(ps.iter())
                    .map(|(x, t)| (x.clone(), Some(t.clone())));
                let tag = (Value::String(tag.clone()), None);
                Shape::Seq(std::iter::once(tag).chain(payload).collect())
            }
            _ => untyped_shape(env, v, form)?,
        },
        (_, v) => untyped_shape(env, v, form)?,
    };
    Ok((shape, form))
}

/// `v` written as data: every tuple, struct, variant and list in it in
/// its data form, markers gone, and every abstract value in it the data
/// its `Cast` implementation writes it as (`abstract_value::to_data`),
/// under the hooks the implementation runs through.
pub fn write_data(ctx: &mut ExecCtx<'_>, v: &Value) -> Result<Value> {
    coretraits::with_hooks(ctx, || graphix_compiler::abstract_value::to_data(v))
}

/// [`write_data`] with its tuples, structs, variants and lists kept as
/// values ([`graphix_compiler::abstract_value::to_marked_data`]).
pub fn write_marked_data(ctx: &mut ExecCtx<'_>, v: &Value) -> Result<Value> {
    coretraits::with_hooks(ctx, || graphix_compiler::abstract_value::to_marked_data(v))
}

/// `t` through its variables and names to its constructor; `None` for
/// `Any` or an open variable.
pub(crate) fn constructor(env: &Env, t: &Type) -> Option<Type> {
    let mut t = t.deref_cloned()?;
    while let Type::Ref(_) = &t {
        t = t.lookup_ref_peek(env).ok()?.deref_cloned()?;
    }
    match t {
        Type::Any => None,
        t => Some(t),
    }
}

/// A map's shape in `form`: an object where its key type is `string`, the
/// array of its `[key, value]` pairs under any other key type or none;
/// for a template an object wherever its keys are scalars that print
/// apart ([`template_key`]), else the pairs.
fn map_shape(
    env: &Env,
    key_type: Option<&Type>,
    value_type: Option<&Type>,
    m: &netidx_value::Map,
    form: Form,
) -> Result<Shape> {
    let pairs = || {
        Shape::Pairs(
            m.into_iter()
                .map(|(k, v)| {
                    (k.clone(), key_type.cloned(), v.clone(), value_type.cloned())
                })
                .collect(),
        )
    };
    match form {
        Form::Text | Form::Data => {
            let text = key_type
                .and_then(|t| constructor(env, t))
                .is_some_and(|t| matches!(t, Type::Primitive(p) if p == Typ::String));
            if !text {
                return Ok(pairs());
            }
            let entries = m
                .into_iter()
                .map(|(k, v)| match k {
                    Value::String(k) => Ok((k.clone(), v.clone(), value_type.cloned())),
                    k => bail!("a map key of type string holds {k}"),
                })
                .collect::<Result<_>>()?;
            Ok(Shape::Object(entries, Keys::Data))
        }
        Form::Template => {
            let mut keys: LPooled<AHashSet<ArcStr>> = LPooled::take();
            let mut object: LPooled<Vec<_>> = LPooled::take();
            for (k, v) in m.into_iter() {
                match template_key(k)? {
                    Some(k) if keys.insert(k.clone()) => {
                        object.push((k, v.clone(), value_type.cloned()))
                    }
                    _ => return Ok(pairs()),
                }
            }
            Ok(Shape::Object(object, Keys::Data))
        }
    }
}

/// The text a template keys a map's entry by: a scalar key's data, a
/// string itself, a datetime in RFC3339, a duration in seconds and any
/// other scalar as it prints; `None` for a key that is no scalar.
fn template_key(k: &Value) -> Result<Option<ArcStr>> {
    Ok(match graphix_compiler::abstract_value::to_data(k)? {
        Value::String(s) => Some(s),
        Value::DateTime(dt) => Some(dt.to_rfc3339().into()),
        Value::Duration(d) => {
            Some(format_compact!("{}", d.as_secs_f64()).as_str().into())
        }
        k if matches!(k, Value::Bool(_)) || Typ::number().contains(Typ::get(&k)) => {
            Some(format_compact!("{}", Naked(&k)).as_str().into())
        }
        _ => None,
    })
}

/// `v`'s shape by its kind marker, or as data where it has none.
fn untyped_shape(env: &Env, v: &Value, form: Form) -> Result<Shape> {
    let seq = |vs: &[Value]| Shape::Seq(vs.iter().map(|x| (x.clone(), None)).collect());
    let object = |fs: &[Value]| {
        Shape::Object(
            fs.iter()
                .filter_map(|f| rep::field(f).map(|(k, v)| (k.clone(), v.clone(), None)))
                .collect(),
            Keys::Fields,
        )
    };
    Ok(match rep::kind(v) {
        Some(rep::Kind::Struct) => object(rep::struct_fields(v).unwrap_or(&[])),
        Some(rep::Kind::Tuple) => seq(rep::tuple_elems(v).unwrap_or(&[])),
        Some(rep::Kind::Variant) => match rep::variant(v) {
            Some((tag, [])) => Shape::Leaf(Value::String(tag.clone())),
            Some((tag, payload)) => Shape::Seq(
                std::iter::once((Value::String(tag.clone()), None))
                    .chain(payload.iter().map(|x| (x.clone(), None)))
                    .collect(),
            ),
            None => seq(&[]),
        },
        Some(rep::Kind::List) => Shape::Seq(
            graphix_compiler::list::Iter::new(v.clone()).map(|x| (x, None)).collect(),
        ),
        Some(rep::Kind::Abstract) => match rep::abstract_data(v) {
            Some((name, data)) => {
                let mut entry: LPooled<Vec<_>> = LPooled::take();
                entry.push((name.clone(), data.clone(), None));
                Shape::Object(entry, Keys::Data)
            }
            None => Shape::Leaf(v.clone()),
        },
        None => match v {
            Value::Array(a) if rep::is_struct(a) => object(a),
            Value::Array(a) => seq(a),
            Value::Map(m) => map_shape(env, None, None, m, form)?,
            v => Shape::Leaf(v.clone()),
        },
    })
}

/// The type a builtin answering with stored data reads it back as: its
/// success type. Stored data preserves composite kinds and reads
/// abstract types through their Cast implementation.
pub fn data_target(env: &Env, resolved: Option<&FnType>) -> Option<Type> {
    result_cast_type(env, &resolved?.rtype)
}

/// Stored data `v` read back as `t` ([`data_target`]); data it can't be is
/// an error tagged `tag`.
pub fn read_back(ctx: &mut ExecCtx<'_>, t: &Type, tag: &ArcStr, v: Value) -> Value {
    match coretraits::with_display_hooks(ctx, |env| t.cast_marked_value(env, v)) {
        Value::Error(e) => errf!(tag.clone(), "{}", ErrorText(&e)),
        v => v,
    }
}

/// The message an error's payload carries: a variant's one string
/// (`InvalidCast(msg)`), else the payload's naked form.
pub struct ErrorText<'a>(pub &'a Value);

impl std::fmt::Display for ErrorText<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match rep::variant(self.0) {
            Some((_, [Value::String(m)])) => f.write_str(m),
            _ => write!(f, "{}", Naked(self.0)),
        }
    }
}
