use super::{Bind, Env};
use crate::{
    CFlag, SourcePosition,
    expr::{At, Expr, ModPath, Origin},
    ide::{
        FieldRefSite, Ide, Lowered, ModuleRefSite, ReferenceSite, ScopeMapEntry,
        SigImplLink, TypeRefSite, TypeSigImplLink, Warning,
    },
    is_lowered,
    typ::ResolvedRef,
};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::path::Path;
use std::fmt;
use triomphe::Arc;

impl Env {
    /// Run `f` on the active IDE sink, if any.
    pub fn with_ide(&self, f: impl FnOnce(&mut Ide)) {
        if let Some(ide) = self.ide.sink() {
            f(&mut ide.lock())
        }
    }

    // CR claude for claude: [bug/low] Find-references misses reads in an `on` or
    // `seq` text whose cell's `written` is a path. In
    // `on k { self::n + self::n }` the language server records the first only,
    // the lowering's own sample: a read redirected to the cell records nothing,
    // the lookup below taking `written` as one segment. A name a `use` imports
    // shares its path's cell, so where the path is noted first, as in
    // `{ let a = m::x; let f = |z| { use m::x as o; o + z }; .. }`, nothing is
    // recorded at `o` either. A simple name is recorded at each site.
    // probe: design/review-2026-12-26/repro/fix27-h-path-read-unreferenced.gx
    // (fix27-h-01)
    /// A reference written in the source. One a lowering redirected to a
    /// cell of its own is told under the name written there: the binding
    /// that name resolves to, or the cell, when the seq declared the name.
    pub fn push_reference(&self, mut site: ReferenceSite) {
        let Some(sink) = self.ide.sink() else { return };
        if site.pos == SourcePosition::NOWHERE
            || Path::parts(&site.name.0).next() == Some(crate::expr::seq::CORE_ROOT)
        {
            return;
        }
        if let Some(base) = Path::basename(&site.name.0).filter(|n| is_lowered(n)) {
            let Some(l) = sink.lock().lowered_entry(base).cloned() else { return };
            if !l.sites.contains(&site.pos) {
                return;
            }
            let mut written = l.written;
            if l.decl.is_none() {
                let mut resolved_decl = false;
                while is_lowered(&written) {
                    let Some(inner) = sink.lock().lowered_entry(&written).cloned() else {
                        break;
                    };
                    if inner.decl.is_some() {
                        match self
                            .lookup_bind(&site.scope, &ModPath::from([written.as_str()]))
                        {
                            Ok(Some((_, b))) => site.bind_id = b.id,
                            _ => return,
                        }
                        written = inner.written;
                        resolved_decl = true;
                        break;
                    }
                    written = inner.written;
                }
                if !resolved_decl {
                    match self
                        .lookup_bind(&site.scope, &ModPath::from([written.as_str()]))
                    {
                        Ok(Some((_, b))) => site.bind_id = b.id,
                        _ => return,
                    }
                }
            }
            site.name = ModPath::from([written.as_str()]);
        }
        sink.lock().references.push(site)
    }

    /// The cell `cell` a seq's lowering made stands for `lowered`.
    pub fn note_lowered(&self, cell: ArcStr, lowered: Lowered) {
        self.with_ide(|ide| ide.note_lowered(cell, lowered))
    }

    pub fn push_module_reference(&self, site: ModuleRefSite) {
        self.with_ide(|ide| ide.module_references.push(site))
    }

    /// Warn about the text `[pos, end)` of `spec`: an error under
    /// `WarningsAreErrors`, else to the IDE sink under a check that has
    /// one, else to stderr.
    pub fn warn(
        &self,
        flags: BitFlags<CFlag>,
        spec: &Expr,
        pos: SourcePosition,
        end: SourcePosition,
        message: impl fmt::Display,
    ) -> Result<()> {
        if flags.contains(CFlag::WarningsAreErrors) {
            return Err(anyhow!("{message}").at(spec));
        }
        self.publish_warning(&spec.ori, pos, end, message);
        Ok(())
    }

    /// [`Self::warn`] about a position no expression stands at.
    pub fn warn_at(
        &self,
        flags: BitFlags<CFlag>,
        ori: &Arc<Origin>,
        pos: SourcePosition,
        end: SourcePosition,
        message: impl fmt::Display,
    ) -> Result<()> {
        if flags.contains(CFlag::WarningsAreErrors) {
            return Err(anyhow!("{message}")
                .context(crate::expr::ParserContext { ori: ori.clone(), pos }));
        }
        self.publish_warning(ori, pos, end, message);
        Ok(())
    }

    fn publish_warning(
        &self,
        ori: &Arc<Origin>,
        pos: SourcePosition,
        end: SourcePosition,
        message: impl fmt::Display,
    ) {
        match self.ide.sink() {
            None => {
                let warning = format_compact!("WARNING at {pos} {ori}: {message}");
                self.ide.print_warning(warning, &self.recorded)
            }
            Some(ide) => ide.lock().warnings.push(Warning {
                pos,
                end,
                ori: ori.clone(),
                message: format_compact!("{message}").as_str().into(),
            }),
        }
    }

    /// Record each warning printed from now until
    /// [`Self::recorded_warnings`].
    pub fn record_warnings(&self) {
        *self.recorded.lock() = Some(vec![])
    }

    /// The warnings printed since [`Self::record_warnings`], ending the
    /// record.
    pub fn recorded_warnings(&self) -> Vec<ArcStr> {
        self.recorded.lock().take().unwrap_or_default()
    }

    /// Print again warnings a compile printed ([`Self::recorded_warnings`]).
    pub fn replay_warnings(&self, warnings: &[ArcStr]) {
        for w in warnings {
            self.ide.print_warning(CompactString::from(w.as_str()), &self.recorded)
        }
    }

    pub fn push_field_ref(&self, site: FieldRefSite) {
        self.with_ide(|ide| ide.field_refs.push(site))
    }

    pub fn push_scope_map_entry(&self, entry: ScopeMapEntry) {
        self.with_ide(|ide| ide.scope_map.push(entry))
    }

    pub fn push_type_ref(&self, site: TypeRefSite) {
        self.with_ide(|ide| ide.push_type_ref(site))
    }

    /// The canonical name `def` was declared under in its canonical scope,
    /// falling back to the basename of `written` if no declaration matches.
    pub(crate) fn canonical_typedef_name(
        &self,
        def: &ResolvedRef,
        written: &ModPath,
    ) -> CompactString {
        let key = def.def_key();
        if let Some(defs) = self.lexical.typedefs.get(def.canonical_scope())
            && let Some((name, _)) = defs.iter().find(|(_, td)| td.def.def_key() == key)
        {
            return name.clone();
        }
        if let Some(sink) = self.ide.sink() {
            let ide = sink.lock();
            if let Some((_, name, _)) =
                ide.typedefs.iter().rev().find(|(scope, _, td)| {
                    scope == def.canonical_scope() && td.def.def_key() == key
                })
            {
                return name.clone();
            }
        }
        Path::basename(&written.0).unwrap_or(&written.0).into()
    }

    /// Record, for the IDE, that `name`, written at `pos` in `scope`,
    /// names `td`.
    pub fn push_typedef_ref(
        &self,
        td: &ResolvedRef,
        name: &ModPath,
        scope: &ModPath,
        pos: SourcePosition,
        ori: &Arc<Origin>,
    ) {
        if self.ide.is_lsp() {
            self.push_type_ref(TypeRefSite {
                pos,
                ori: ori.clone(),
                scope: scope.clone(),
                name: name.clone(),
                canonical_scope: td.canonical_scope().clone(),
                canonical_name: self.canonical_typedef_name(td, name),
            })
        }
    }

    pub fn push_sig_link(&self, link: SigImplLink) {
        self.with_ide(|ide| ide.sig_links.push(link))
    }

    pub fn push_type_sig_link(&self, link: TypeSigImplLink) {
        self.with_ide(|ide| ide.type_sig_links.push(link))
    }

    /// Give the IDE the binding as it stands. One a lowering named is
    /// given only as the name the seq declared it by, where it did: no
    /// source wrote any other, so no query or completion may answer it.
    pub(super) fn mirror_bind(&self, b: &Bind) {
        self.with_ide(|ide| {
            if let Some(prev) = ide.binds.iter_mut().rev().find(|p| p.id == b.id) {
                prev.typ = b.typ.clone();
                return;
            }
            if !is_lowered(&b.name) {
                return ide.binds.push(b.clone());
            }
            if let Some(Lowered { written, decl: Some((pos, ori)), .. }) =
                ide.lowered_entry(b.name.as_str())
            {
                let mut b = b.clone();
                b.name = written.as_str().into();
                b.pos = *pos;
                b.ori = ori.clone();
                ide.binds.push(b)
            }
        })
    }
}
