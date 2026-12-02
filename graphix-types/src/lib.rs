//! Graphix's static half: the syntax (parser, AST, printer, formatter,
//! module resolution), the types and their checker, the environment
//! the checker reads, and the image session that writes all of them.

#[macro_use]
extern crate serde_derive;
#[macro_use]
mod ids;
pub use ids::{AddrMap, AddrSet, MINT_BASE};

pub mod abstract_value;
pub mod arg;
pub(crate) mod dbgenv;
pub mod env;
pub mod eval_pool;
pub mod expr;
pub mod ide;
pub mod image;
pub mod list;
#[doc(hidden)]
pub mod profile;
pub mod reference;
pub mod rep;
pub mod shared_map;
#[doc(hidden)]
pub mod stack;
pub mod tracked;
pub mod typ;

pub use stack::set_stack_budget;

use ahash::AHashMap;
use arcstr::ArcStr;
use compact_str::CompactString;
use enumflags2::{BitFlags, bitflags};
use netidx_value::{Abstract, ValArray, Value};
use parking_lot::Mutex;
use std::{
    any::{Any, TypeId},
    cell::Cell,
    fmt,
    sync::LazyLock,
    thread::LocalKey,
};
pub use uuid::Uuid;

/// A place in a source text: its line and its column, each counted from 1;
/// line 0, column 0 is no place ([`expr::WrittenAt::NOWHERE`]).
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Ord, PartialOrd)]
pub struct SourcePosition {
    pub line: i32,
    pub column: i32,
}

impl SourcePosition {
    /// Sentinel for a synthetic or unwritten position (line 0, column 0).
    pub const NOWHERE: Self = Self { line: 0, column: 0 };
}

impl Default for SourcePosition {
    fn default() -> Self {
        SourcePosition { line: 1, column: 1 }
    }
}

impl fmt::Display for SourcePosition {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "line: {}, column: {}", self.line, self.column)
    }
}

#[derive(Debug, Clone, Copy)]
#[bitflags]
#[repr(u64)]
pub enum CFlag {
    WarnUnhandled,
    WarningsAreErrors,
    /// Disable fusion: no kernels are built or spliced and the program
    /// runs purely through the node-walk.
    FusionDisabled,
    /// REPL policy: a colliding `use` shadows instead of erroring.
    ReplaceImports,
    /// Print each `seq`'s lowered machine to stdout as it is compiled
    /// (`graphix --expand`): the source position, then the program.
    ExpandSeq,
    /// Stop after the check: typecheck0 and the settle it records, no
    /// elaboration, analysis or fusion. The nodes compiled this way are
    /// only for inspection, never for running.
    CheckOnly,
    /// Refuse a lambda that names a builtin. A loaded module's body
    /// compiles under it, and its definitions carry it into every
    /// later compile of their bodies and defaults.
    NoBuiltins,
    /// Admit a lambda that names a builtin outside a package's own
    /// source, where it is otherwise refused: the signature written for
    /// a builtin is trusted, so this is for a harness or an embedder
    /// whose own programs bind the builtins it registered. `NoBuiltins`
    /// still refuses.
    BindBuiltins,
    /// Compiling a seq machine's steps: each is born again at every run,
    /// so a select's arms there act at every run, not only at a first
    /// entry, and its definition check does not warn of their constants.
    /// A lambda's body compiles without it.
    SeqStep,
    /// A seq's `abort(..)` or `flush(..)` event select: every entry of its
    /// arm is the arm's birth, as each run's entry of a step is. Its arms
    /// compile without it.
    RunEvent,
    /// Compiling a select arm's body: the outermost select's check walks
    /// the arms nested in it, knowing what each entry fires. A lambda's
    /// body compiles without it.
    InArm,
    /// The select a trait call over a union receiver lowers to. It is a
    /// call: it emits what the method it takes emits, and the receiver's
    /// delivery is that method's argument's, no event of the select's
    /// own. Its arms compile without it.
    Dispatch,
}

/// Sets a thread-local `Cell` for a scope and puts the previous value
/// back when dropped, by an unwind too.
#[doc(hidden)]
pub struct Restore<T: Copy + 'static> {
    key: &'static LocalKey<Cell<T>>,
    prev: T,
}

impl<T: Copy + 'static> Restore<T> {
    pub fn replace(key: &'static LocalKey<Cell<T>>, v: T) -> Self {
        Self { key, prev: key.replace(v) }
    }

    /// The value the scope replaced.
    pub fn prev(&self) -> T {
        self.prev
    }
}

impl<T: Copy + 'static> Drop for Restore<T> {
    fn drop(&mut self) {
        self.key.set(self.prev)
    }
}

/// What [`err`] and [`errf`] name: a crate that calls them need not
/// depend on these itself.
#[doc(hidden)]
pub mod __m {
    pub use {arcstr, compact_str, netidx_value};
}

#[macro_export]
macro_rules! err {
    ($tag:expr, $err:literal) => {{
        let tag = $crate::__m::arcstr::ArcStr::from($tag.clone());
        let msg =
            $crate::__m::netidx_value::Value::from($crate::__m::arcstr::literal!($err));
        $crate::__m::netidx_value::Value::Error(
            $crate::rep::make_variant(tag, [msg]).into(),
        )
    }};
}

#[macro_export]
macro_rules! errf {
    ($tag:expr, $fmt:expr, $($args:expr),*) => {{
        let msg: $crate::__m::arcstr::ArcStr =
            $crate::__m::compact_str::format_compact!($fmt, $($args),*).as_str().into();
        let tag = $crate::__m::arcstr::ArcStr::from($tag.clone());
        let e = $crate::rep::make_variant(tag, [$crate::__m::netidx_value::Value::from(msg)]);
        $crate::__m::netidx_value::Value::Error(e.into())
    }};
    ($tag:expr, $fmt:expr) => {{
        let msg: $crate::__m::arcstr::ArcStr =
            $crate::__m::compact_str::format_compact!($fmt).as_str().into();
        let tag = $crate::__m::arcstr::ArcStr::from($tag.clone());
        let e = $crate::rep::make_variant(tag, [$crate::__m::netidx_value::Value::from(msg)]);
        $crate::__m::netidx_value::Value::Error(e.into())
    }};
}

#[macro_export]
macro_rules! defetyp {
    ($(#[$attr:meta])* $vis:vis $name:ident, $tag_vis:vis $tag_name:ident, $tag:literal, $typ:expr) => {
        $(#[$attr])*
        $tag_vis static $tag_name: ArcStr = ::arcstr::literal!($tag);
        $(#[$attr])*
        $vis static $name: ::std::sync::LazyLock<$crate::typ::Type> =
            ::std::sync::LazyLock::new(|| {
                let scope = $crate::expr::ModPath::root();
                $crate::expr::parser::parse_type(&format!($typ, $tag))
                    .expect("failed to parse type")
                    .scope_refs(&scope)
            });
    };
}

defetyp!(#[doc(hidden)] pub CAST_ERR, pub CAST_ERR_TAG, "InvalidCast", "Error<`{}(string)>");

image_id!(LambdaId);

image_id!(LambdaInstanceId);

image_id!(BindId);

impl From<u64> for BindId {
    fn from(v: u64) -> Self {
        BindId(v)
    }
}

#[derive(Debug, Clone, Copy)]
#[bitflags]
#[repr(u64)]
pub enum PrintFlag {
    /// Print each type variable with its binding or "unbound".
    DerefTVars,
    /// Print core's short names for primitive sets (`Any`, `Number`).
    ReplacePrims,
    /// Print an Origin's location without its source.
    NoSource,
    /// Print an Origin without its parents.
    NoParents,
    /// Print what the author chose where the canonical form differs:
    /// fields and variants in written order, strings between their
    /// delimiters. The formatter's flag. Without it printed text is a
    /// function of the syntax alone, which program-visible text (a cast
    /// error, a null error) has to be: `WrittenAt` and `Expr::str_form`
    /// are not part of a session image, and a type is shared by content,
    /// so whose written order it carries is incidental.
    AsWritten,
    /// Print the names a lowering built (`--expand`) rather than the
    /// names the program wrote for them.
    Lowered,
    /// Print signature headers and variable names as the cells stand, as
    /// `DerefTVars` does, each variable by its name alone: the language
    /// server's view of a resolved type.
    StandingHeaders,
}

thread_local! {
    static PRINT_FLAGS: Cell<BitFlags<PrintFlag>> = Cell::new(PrintFlag::ReplacePrims.into());
}

#[doc(hidden)]
pub fn print_as_written() -> bool {
    PRINT_FLAGS.get().contains(PrintFlag::AsWritten)
}

#[doc(hidden)]
pub fn print_lowered() -> bool {
    PRINT_FLAGS.get().contains(PrintFlag::Lowered)
}

/// Whether headers and names print as the cells stand
/// ([`PrintFlag::StandingHeaders`], or [`PrintFlag::DerefTVars`]).
pub(crate) fn print_standing() -> bool {
    PRINT_FLAGS.get().intersects(PrintFlag::DerefTVars | PrintFlag::StandingHeaders)
}

/// Run `f` with the given type-formatting flags on this thread, as one
/// message: where cells print as they stand, each named cell keeps one
/// name through the outermost of these ([`typ::tvar::Message`]).
pub fn format_with_flags<G: Into<BitFlags<PrintFlag>>, R, F: FnOnce() -> R>(
    flags: G,
    f: F,
) -> R {
    let _restore = Restore::replace(&PRINT_FLAGS, flags.into());
    let _message = typ::tvar::Message::enter();
    f()
}

/// Library state for builtins, one value per type, shared by every
/// branch of a cycle: values are handles, read out as clones, and a value
/// that changes guards itself.
#[derive(Default)]
pub struct LibState(Mutex<AHashMap<TypeId, Box<dyn Any + Send + Sync>>>);

impl LibState {
    /// The library state of type `T`, created with `T::default` if absent.
    pub fn get_or_default<T>(&self) -> T
    where
        T: Default + Clone + Any + Send + Sync,
    {
        self.get_or_else(T::default)
    }

    /// The library state of type `T`, created with `f` if absent.
    pub fn get_or_else<T, F>(&self, f: F) -> T
    where
        T: Clone + Any + Send + Sync,
        F: FnOnce() -> T,
    {
        self.0
            .lock()
            .entry(TypeId::of::<T>())
            .or_insert_with(|| Box::new(f()) as Box<dyn Any + Send + Sync>)
            .downcast_ref::<T>()
            .unwrap()
            .clone()
    }

    /// True if `T` is present.
    pub fn contains<T>(&self) -> bool
    where
        T: Any + Send + Sync,
    {
        self.0.lock().contains_key(&TypeId::of::<T>())
    }

    /// The library state of type `T`, if registered.
    pub fn get<T>(&self) -> Option<T>
    where
        T: Clone + Any + Send + Sync,
    {
        self.0
            .lock()
            .get(&TypeId::of::<T>())
            .map(|t| t.downcast_ref::<T>().unwrap().clone())
    }

    /// Set the library state of type `T`, returning any existing state.
    pub fn set<T>(&self, t: T) -> Option<Box<T>>
    where
        T: Any + Send + Sync,
    {
        self.0
            .lock()
            .insert(TypeId::of::<T>(), Box::new(t) as Box<dyn Any + Send + Sync>)
            .map(|t| t.downcast::<T>().unwrap())
    }

    /// Remove and return the library state of type `T`.
    pub fn remove<T>(&self) -> Option<Box<T>>
    where
        T: Any + Send + Sync,
    {
        self.0.lock().remove(&TypeId::of::<T>()).map(|t| t.downcast::<T>().unwrap())
    }
}

/// A registry of abstract type UUIDs with a string tag per type; the
/// tag lets non-parameterized code (printers) know what a value
/// generally is.
#[derive(Default)]
pub struct AbstractTypeRegistry {
    by_tid: AHashMap<TypeId, Uuid>,
    by_uuid: AHashMap<Uuid, &'static str>,
}

impl AbstractTypeRegistry {
    fn with<V, F: FnMut(&mut AbstractTypeRegistry) -> V>(mut f: F) -> V {
        static REG: LazyLock<Mutex<AbstractTypeRegistry>> =
            LazyLock::new(|| Mutex::new(AbstractTypeRegistry::default()));
        let mut g = REG.lock();
        f(&mut *g)
    }

    /// The UUID of abstract type T.
    pub fn uuid<T: Any>(tag: &'static str) -> Uuid {
        Self::with(|rg| {
            *rg.by_tid.entry(TypeId::of::<T>()).or_insert_with(|| {
                let id = Uuid::new_v4();
                rg.by_uuid.insert(id, tag);
                id
            })
        })
    }

    /// The tag of this abstract type, if registered.
    pub fn tag(a: &Abstract) -> Option<&'static str> {
        Self::with(|rg| rg.by_uuid.get(&a.id()).map(|r| *r))
    }

    /// True if the abstract type has `tag`.
    pub fn is_a(a: &Abstract, tag: &str) -> bool {
        match Self::tag(a) {
            Some(t) => t == tag,
            None => false,
        }
    }
}

/// Format a generated block-scope component for a scope Rust builds at
/// run time, named by a fresh id. The `#` prefix marks a non-module level
/// (identifiers cannot start with `#`); [`mod_root`] strips them.
pub fn block_component(kind: &str, id: u64) -> CompactString {
    compact_str::format_compact!("#{kind}{id}")
}

/// Format the generated component of a scope an expression opens, named
/// by where the expression is written: `#do12.5~<tag>` for line 12,
/// column 5 of the source whose [`expr::Origin::tag`] is `<tag>`, and
/// `#sel12.5.2~<tag>` for the third scope one expression there opens. A
/// lowering's expression carries the position of what it stands for. So
/// every compile of one source names a scope alike, cold or restored from
/// an image, and two sources, or two loads of one, never do.
pub fn place_component(
    kind: &str,
    ori: &expr::Origin,
    pos: SourcePosition,
    ordinal: Option<usize>,
) -> CompactString {
    let SourcePosition { line, column } = pos;
    let tag = ori.tag() & 0xffff_ffff_ffff;
    match ordinal {
        None => compact_str::format_compact!("#{kind}{line}.{column}~{tag:x}"),
        Some(i) => compact_str::format_compact!("#{kind}{line}.{column}.{i}~{tag:x}"),
    }
}

/// True iff `part` is a generated component of `kind`: `#<kind>` and a
/// digit, by an id or by a place.
fn is_block_kind(part: &str, kind: &str) -> bool {
    part.strip_prefix('#')
        .and_then(|p| p.strip_prefix(kind))
        .is_some_and(|rest| rest.bytes().next().is_some_and(|b| b.is_ascii_digit()))
}

/// True iff `name` is one a lowering built (`#seqpc12`): it starts with
/// `#`, which no source can write.
pub fn is_lowered(name: &str) -> bool {
    name.starts_with('#')
}

/// True iff `part` is a generated block-scope component rather than
/// a module name.
pub fn is_block_component(part: &str) -> bool {
    part.starts_with('#')
}

/// True iff `part` is a function body's scope component, which every
/// instance of the function compiles again.
pub fn is_fn_block(part: &str) -> bool {
    is_block_kind(part, "fn")
}

/// True iff `part` is a `do` block's scope component: a loaded
/// script's top level is one.
// CR claude for claude: [dead/low] `is_do_block` has no caller in this repo or in
// ../netidx; graphix-compiler only re-exports it. Delete it, and its entry in
// graphix-compiler's `pub use graphix_types::{..}` list. Found by grep; not run.
// (t-misc-05)
pub fn is_do_block(part: &str) -> bool {
    is_block_kind(part, "do")
}

/// True iff `part` is an impl's or a trait's default methods' scope
/// component: a `let` directly in one binds a method.
pub fn is_method_block(part: &str) -> bool {
    ["impl", "trait"].iter().any(|kind| is_block_kind(part, kind))
}

/// A lexical scope as the source names it: every generated block
/// component dropped.
pub fn written_scope(scope: &str) -> compact_str::CompactString {
    let mut out = compact_str::CompactString::new("");
    for part in netidx_core::path::Path::parts(scope).filter(|p| !is_block_component(p)) {
        out.push('/');
        out.push_str(part);
    }
    if out.is_empty() {
        out.push('/');
    }
    out
}

/// The module root of a lexical scope path: the path minus trailing
/// generated block components.
pub fn mod_root(mut scope: &str) -> &str {
    use netidx_core::path::Path;
    while let Some(base) = Path::basename(scope) {
        if !is_block_component(base) {
            break;
        }
        match Path::dirname(scope) {
            Some(d) => scope = d,
            None => return "/",
        }
    }
    scope
}

/// The `ValArray` of the `len` values `it` yields, for an iterator that
/// knows its length but cannot say so (a chain, a flat map).
pub fn valarray_of(len: usize, it: impl Iterator<Item = Value>) -> ValArray {
    struct Counted<I> {
        it: I,
        left: usize,
    }
    impl<I: Iterator<Item = Value>> Iterator for Counted<I> {
        type Item = Value;
        fn next(&mut self) -> Option<Value> {
            let v = self.it.next()?;
            self.left -= 1;
            Some(v)
        }
        fn size_hint(&self) -> (usize, Option<usize>) {
            (self.left, Some(self.left))
        }
    }
    impl<I: Iterator<Item = Value>> ExactSizeIterator for Counted<I> {}
    ValArray::from_iter_exact(Counted { it, left: len })
}
