use super::*;
use crate::{
    TypArc, TypSlice,
    expr::parser::parse_one,
    format_with_flags,
    typ::{Bound, FnArgKind, FnArgType, FnType, Mutability, Type, TypeRef},
};
use bytes::Bytes;
use chrono::prelude::*;
use enumflags2::BitFlags;
use netidx_value::PBytes;
use netidx_value::Typ;
use prop::option;
use proptest::{collection, prelude::*, sample};
use rust_decimal::Decimal;
use std::{iter, ops::Range, time::Duration};

const SLEN: usize = 16;

fn datetime() -> impl Strategy<Value = DateTime<Utc>> {
    (
        DateTime::<Utc>::MIN_UTC.timestamp()..DateTime::<Utc>::MAX_UTC.timestamp(),
        0..1_000_000_000u32,
    )
        .prop_map(|(s, ns)| Utc.timestamp_opt(s, ns).unwrap())
}

/// Any duration: a literal's count is read exactly.
fn duration() -> impl Strategy<Value = Duration> {
    (any::<u64>(), 0..1_000_000_000u32).prop_map(|(s, ns)| Duration::new(s, ns))
}

fn pbytes() -> impl Strategy<Value = PBytes> {
    any::<Vec<u8>>().prop_map(|b| PBytes::from(Bytes::from(b)))
}

fn arcstr() -> impl Strategy<Value = ArcStr> {
    prop_oneof![
        3 => any::<String>(),
        1 => "[ab \\n\\r\\t\\x00\\x07\\x1b\"\\[\\]\\\\#]{0,12}",
    ]
    .prop_map(ArcStr::from)
}

/// `e` with no comment, doc or attribute anywhere, as a string's splice
/// holds none.
fn uncommented(e: &Expr) -> Expr {
    stripped(e, true)
}

/// `e` without the comments after list items, which a flat print, all
/// on one line, leaves out.
fn untrailed(e: &Expr) -> Expr {
    stripped(e, false)
}

/// `e` with no comment after a list item, nor, when `above`, above one;
/// `above` drops docs and attributes too, which stand nowhere a splice's
/// expression prints. A type's comments go either way: no single line
/// holds one.
fn stripped(e: &Expr, above: bool) -> Expr {
    let lines = |c: &Comments| if above { Comments::default() } else { c.clone() };
    let doc = |d: &Doc| if above { Doc(None) } else { d.clone() };
    let mut e = e.map_children(&mut |c| stripped(c, above));
    if let Some(d) = e.dec.clone() {
        let d = Decorations {
            comments: if above { Arc::from_iter([]) } else { d.comments.clone() },
            attrs: if above { Arc::from_iter([]) } else { d.attrs.clone() },
            eol: None,
            below: Arc::from_iter([]),
        };
        e.dec = (!d.attrs.is_empty() || !d.comments.is_empty()).then(|| Arc::new(d));
    }
    let methods = |t: &TraitExpr| {
        Arc::new(TraitExpr {
            methods: Arc::from_iter(t.methods.iter().map(|m| TraitMethod {
                comments: lines(&m.comments),
                eol: Eol::default(),
                doc: doc(&m.doc),
                attrs: if above { Arc::from_iter([]) } else { m.attrs.clone() },
                ..m.clone()
            })),
            below: Comments::default(),
            ..t.clone()
        })
    };
    let unnoted =
        |td: &TypeDefExpr| TypeDefExpr { notes: TypeNotes::default(), ..td.clone() };
    let kind = match &e.kind {
        ExprKind::Trait(t) => Some(ExprKind::Trait(methods(t))),
        ExprKind::Impl(im) => Some(ExprKind::Impl(Arc::new(ImplExpr {
            below: Comments::default(),
            ..(**im).clone()
        }))),
        ExprKind::TypeDef(td) => Some(ExprKind::TypeDef(Arc::new(unnoted(td)))),
        ExprKind::Module { name, value } => match &**value {
            ModuleKind::Dynamic { sig, source } => {
                let items = sig.items.iter().map(|si| SigItem {
                    comments: lines(&si.comments),
                    eol: Eol::default(),
                    doc: doc(&si.doc),
                    kind: match &si.kind {
                        SigKind::Trait(t) => SigKind::Trait(methods(t)),
                        SigKind::TypeDef(td) => SigKind::TypeDef(unnoted(td)),
                        k => k.clone(),
                    },
                    ..si.clone()
                });
                let sig = Sig {
                    items: Arc::from_iter(items),
                    toplevel: sig.toplevel,
                    below: Comments::default(),
                };
                let value = Arc::new(ModuleKind::Dynamic { sig, source: source.clone() });
                Some(ExprKind::Module { name: name.clone(), value })
            }
            _ => None,
        },
        _ => None,
    };
    if let Some(kind) = kind {
        e.kind = kind
    }
    e
}

/// The comments after a list's items: the one ending each item's line,
/// most having none, and the lines below the last.
#[derive(Debug, Clone)]
struct Trailers {
    eols: Vec<Option<ArcStr>>,
    below: Vec<Comment>,
}

fn trailers() -> impl Strategy<Value = Trailers> {
    (
        collection::vec(
            prop_oneof![4 => Just(None), 1 => comment().prop_map(Some)],
            1..10,
        ),
        prop_oneof![4 => Just(vec![]), 1 => comment_lines(1..4)],
    )
        .prop_map(|(eols, below)| Trailers { eols, below })
}

impl Trailers {
    fn eol(&self, i: usize) -> Option<ArcStr> {
        self.eols[i % self.eols.len()].clone()
    }

    /// Hang the comments on `items`: no comment ends the line of the
    /// empty statement a trailing `;` leaves, which a separator precedes.
    fn on<'a>(&self, items: impl Iterator<Item = &'a mut Expr>) {
        let mut items: Vec<&mut Expr> = items.collect();
        let n = items.len();
        for (i, e) in items.iter_mut().enumerate() {
            let eol = self.eol(i).filter(|_| !matches!(e.kind, ExprKind::NoOp));
            parser::trail(e, eol, if i + 1 == n { &self.below } else { &[] })
        }
    }

    /// Hang the comments on a trait's or an interface's items, the lines
    /// below on the list.
    fn on_decls<T>(&self, items: &mut [T], eol: impl Fn(&mut T) -> &mut Eol) -> Comments {
        for (i, it) in items.iter_mut().enumerate() {
            *eol(it) = Eol::new(self.eol(i))
        }
        Comments::of(self.below.iter().cloned())
    }
}

/// `"..[e].."` or `"""..\[e].."""`: text runs as the parser leaves them
/// (merged, never empty) around one or more splices.
fn interpolation(inner: impl Strategy<Value = Expr>) -> impl Strategy<Value = Expr> {
    let text = || prop_oneof![Just(ArcStr::from("")), arcstr()];
    (collection::vec((text(), inner), 1..4), text(), any::<bool>()).prop_map(
        |(parts, last, template)| {
            let text = |s: ArcStr| {
                let mut e = ExprKind::Constant(Value::String(s)).to_expr_nopos();
                e.str_form = StrForm::Text;
                e
            };
            let mut args: Vec<Expr> = Vec::new();
            for (t, e) in parts {
                if !t.is_empty() {
                    args.push(text(t))
                }
                args.push(uncommented(&e))
            }
            if !last.is_empty() {
                args.push(text(last))
            }
            let mut e =
                ExprKind::StringInterpolate { args: Arc::from(args) }.to_expr_nopos();
            e.str_form = if template { StrForm::Template } else { StrForm::Quoted };
            e
        },
    )
}

/// A doc's text: lines, and none ends in a `\r`, which ends a line.
/// Doc text; no line opens with `/`, which would print as `////`, a
/// plain comment.
fn doc_text() -> impl Strategy<Value = ArcStr> {
    prop_oneof![
        3 => any::<String>(),
        1 => "[ab \\n\\t\\x07\\[\\]]{0,12}",
    ]
    .prop_map(|s| {
        let lines: Vec<String> = s
            .split('\n')
            .map(|l| if l.starts_with('/') { format!(" {l}") } else { l.to_string() })
            .collect();
        ArcStr::from(lines.join("\n"))
    })
}

/// A seq trigger the head reads bare: a name, or a prefix operator over one.
fn bare_trigger() -> impl Strategy<Value = Expr> {
    use ExprKind::*;
    prop_oneof![
        3 => reference(),
        1 => reference().prop_map(|e| Deref(Arc::new(e)).to_expr_nopos()),
        1 => reference().prop_map(|e| Not { expr: Arc::new(e) }.to_expr_nopos()),
        1 => reference().prop_map(|e| Neg(Arc::new(e)).to_expr_nopos()),
        1 => reference().prop_map(|e| ByRef(Mutability::Mut, Arc::new(e)).to_expr_nopos()),
        1 => (reference(), reference()).prop_map(|(a, b)| parsed(&format!("{a} + {b}"))),
        1 => (reference(), reference()).prop_map(|(a, b)| parsed(&format!("{a} ~ |x| {b}"))),
        1 => (reference(), reference()).prop_map(|(a, b)| parsed(&format!("{a} ~ |x| {b}{{x}}"))),
        1 => (reference(), reference()).prop_map(|(a, b)| parsed(&format!("{a}({b})"))),
        1 => reference().prop_map(|a| parsed(&format!("{a}?.f"))),
        1 => reference().prop_map(|a| parsed(&format!("{a}$"))),
    ]
}

fn parsed(s: &str) -> Expr {
    parse_one(s).unwrap()
}

/// A `let` trigger's value: also a brace form or a call of `flush`, which
/// a bare trigger would read as the body or the clause.
fn bound_trigger() -> impl Strategy<Value = Expr> {
    use ExprKind::*;
    prop_oneof![
        3 => bare_trigger(),
        1 => reference().prop_map(|e| {
            Struct(StructExpr { args: Arc::from_iter([(literal!("a"), e)]) }).to_expr_nopos()
        }),
        1 => reference().prop_map(|e| {
            Apply(ApplyExpr {
                function: Arc::new(Ref { name: ModPath::from(["flush"]) }.to_expr_nopos()),
                args: Arc::from_iter([(None, e)]),
            })
            .to_expr_nopos()
        }),
    ]
}

/// `#[name]` / `#[name(arg, ..)]`. The args are leaves: a decorated arg
/// would print a comment line inside the brackets.
fn attr() -> impl Strategy<Value = Attr> {
    (random_fname(), collection::vec(prop_oneof![constant(), reference()], 0..3))
        .prop_map(|(name, args)| Attr { name, args: Arc::from_iter(args) })
}

/// The text of a `//` line.
fn comment() -> impl Strategy<Value = ArcStr> {
    "[ a-zA-Z0-9_,.!?*-]{0,24}".prop_map(ArcStr::from)
}

/// A list of `//` lines, a blank line between some, never before the
/// first.
fn comment_lines(n: Range<usize>) -> impl Strategy<Value = Vec<Comment>> {
    collection::vec((any::<bool>(), comment()), n).prop_map(|lines| {
        let lines = lines.into_iter().enumerate();
        lines
            .map(|(i, (spaced, text))| Comment { spaced: spaced && i > 0, text })
            .collect()
    })
}

/// The `//` lines above an interface item or a trait method.
fn comments() -> impl Strategy<Value = Comments> {
    comment_lines(0..4).prop_map(|c| Comments::of(c.into_iter()))
}

/// The `//` comment lines and `#[..]` attributes an expression can carry.
/// Comment text must not open with `/` (that reads back as `///`). `None`
/// when there are none of either.
/// Mostly none: one decoration anywhere below a node makes it unprintable
/// flat, so a tree must often have none for the flat layouts to run.
fn decorations() -> impl Strategy<Value = Option<Arc<Decorations>>> {
    let some = (comment_lines(0..4), collection::vec(attr(), 0..2)).prop_map(
        |(comments, attrs)| {
            if comments.is_empty() && attrs.is_empty() {
                None
            } else {
                Some(Arc::new(Decorations {
                    comments: Arc::from_iter(comments),
                    attrs: Arc::from_iter(attrs),
                    ..Decorations::default()
                }))
            }
        },
    );
    prop_oneof![4 => Just(None), 1 => some]
}

/// `inner` with decorations above it. Legal only where the parser captures
/// decorations: an expression position or a select arm, impl method or
/// struct field head. Decorating an operand is a parse error.
fn decorated(inner: impl Strategy<Value = Expr>) -> impl Strategy<Value = Expr> {
    (inner, decorations()).prop_map(|(mut e, dec)| {
        e.dec = dec;
        e
    })
}

fn value() -> impl Strategy<Value = Value> {
    let leaf = prop_oneof![
        any::<i8>().prop_map(Value::I8),
        any::<u8>().prop_map(Value::U8),
        any::<i16>().prop_map(Value::I16),
        any::<u16>().prop_map(Value::U16),
        any::<u32>().prop_map(Value::U32),
        any::<u32>().prop_map(Value::V32),
        any::<i32>().prop_map(Value::I32),
        any::<i32>().prop_map(Value::Z32),
        any::<u64>().prop_map(Value::U64),
        any::<u64>().prop_map(Value::V64),
        any::<i64>().prop_map(Value::I64),
        any::<i64>().prop_map(Value::Z64),
        any::<f32>().prop_map(Value::F32),
        any::<f64>().prop_map(Value::F64),
        any::<[u8; 16]>().prop_map(|a| Value::Decimal(Arc::new(Decimal::deserialize(a)))),
        datetime().prop_map(|d| Value::DateTime(Arc::new(d))),
        duration().prop_map(|d| Value::Duration(Arc::new(d))),
        arcstr().prop_map(Value::String),
        pbytes().prop_map(Value::Bytes),
        Just(Value::Bool(true)),
        Just(Value::Bool(false)),
        Just(Value::Null),
    ];
    leaf.prop_recursive(1, 1, 1, |inner| {
        prop_oneof![inner.clone().prop_map(|v| Value::Error(v.into())),]
    })
}

fn random_modpart() -> impl Strategy<Value = String> {
    collection::vec(prop_oneof![Just(b'_'), b'a'..=b'z', b'0'..=b'9'], 1..=SLEN - 1)
        .prop_map(|mut v| unsafe {
            if v[0] == b'_' {
                v[0] = b'a';
            }
            if v[0] >= b'0' && v[0] <= b'9' {
                v[0] += 49;
            }
            String::from_utf8_unchecked(v)
        })
        .prop_filter("Filter reserved words", |s| !parser::is_reserved(s.as_str()))
}

fn typart() -> impl Strategy<Value = ArcStr> {
    collection::vec(prop_oneof![Just(b'_'), b'a'..=b'z', b'0'..=b'9'], 1..=SLEN - 1)
        .prop_map(|mut v| unsafe {
            if v[0] == b'_' {
                v[0] = b'A';
            }
            if v[0] >= b'0' && v[0] <= b'9' {
                v[0] += 17;
            }
            if v[0] >= 97 {
                v[0] -= 32;
            }
            ArcStr::from(String::from_utf8_unchecked(v))
        })
        .prop_filter("Filter reserved words", |s| !parser::is_reserved(s.as_str()))
}

/// Names a program might bind; the first ones are also paths, `join` and
/// `concat` under `str`.
const FNAMES: &[&str] = &[
    "all",
    "sum",
    "product",
    "divide",
    "mean",
    "min",
    "max",
    "and",
    "or",
    "not",
    "cmp",
    "filter",
    "isa",
    "eval",
    "count",
    "sample",
    "join",
    "concat",
    "navigate",
    "confirm",
    "load",
    "get",
    "store",
    "set",
    "selected",
    "throwsstuff",
    "anything",
    "letstuff",
    "recval",
    "castval",
    "withval",
    "catchit",
    "valn",
    "used",
    "mods",
    "sigs",
    "as_thing",
    "if_thing",
    // Type keywords are legal binding names; mix them into every name pool.
    "duration",
    "string",
    "i64",
    "bool",
    "datetime",
    "f64",
    "decimal",
];

/// How many of [`FNAMES`] are paths.
const PATH_NAMES: usize = 24;

fn valid_fname() -> impl Strategy<Value = ArcStr> {
    proptest::sample::select(FNAMES).prop_map(ArcStr::from)
}

fn random_fname() -> impl Strategy<Value = ArcStr> {
    prop_oneof![random_modpart().prop_map(ArcStr::from), valid_fname()]
}

/// Struct field names may be reserved words; binding and type names stay
/// `random_fname`.
fn field_name() -> impl Strategy<Value = ArcStr> {
    prop_oneof![
        random_fname(),
        random_fname(),
        random_fname(),
        Just(ArcStr::from("duration")),
        Just(ArcStr::from("string")),
        Just(ArcStr::from("i64")),
        Just(ArcStr::from("bool")),
        Just(ArcStr::from("datetime")),
        Just(ArcStr::from("select")),
        Just(ArcStr::from("cast")),
        // `bytes` is field-only: it cannot bind.
        Just(ArcStr::from("bytes")),
    ]
}

fn tvar() -> impl Strategy<Value = ArcStr> {
    random_fname()
}

/// Optional keyword root (`self`/`package`/a `super` chain), legal
/// leading-only.
fn path_lead() -> impl Strategy<Value = Vec<String>> {
    prop_oneof![
        6 => Just(Vec::new()),
        1 => Just(vec!["self".to_string()]),
        1 => Just(vec!["package".to_string()]),
        1 => (1..3usize).prop_map(|n| vec!["super".to_string(); n]),
    ]
}

fn random_modpath() -> impl Strategy<Value = ModPath> {
    // `self` inside a use group means the enclosing prefix, so keyword
    // roots come only from `path_lead`.
    let segs = collection::vec(
        random_modpart().prop_filter("self is special in use", |s| s != "self"),
        (1, 5),
    );
    (path_lead(), segs)
        .prop_map(|(lead, segs)| ModPath::from_iter(lead.into_iter().chain(segs)))
}

fn typath() -> impl Strategy<Value = ModPath> {
    (path_lead(), collection::vec(random_modpart(), (0, 4)), typart()).prop_map(
        |(lead, path, typ)| {
            ModPath(
                ModPath::from_iter(lead.into_iter().chain(path)).0.append(typ.as_str()),
            )
        },
    )
}

fn valid_modpath() -> impl Strategy<Value = ModPath> {
    proptest::sample::select(&FNAMES[..PATH_NAMES]).prop_map(|n| match n {
        "join" | "concat" => ModPath::from_iter(["str", n]),
        n => ModPath::from_iter([n]),
    })
}

fn modpath() -> impl Strategy<Value = ModPath> {
    prop_oneof![random_modpath(), valid_modpath()]
}

/// The delimiters string `v` is written between, `form` where it can be:
/// a line ending in source reads as LF, so no raw string holds a CRLF.
/// None for a value that is no string.
fn written_form(v: &Value, form: StrForm) -> Option<StrForm> {
    match v {
        Value::String(s) if form == StrForm::Raw && s.contains("\r\n") => {
            Some(StrForm::Quoted)
        }
        Value::String(_) => Some(form),
        _ => None,
    }
}

fn constant() -> impl Strategy<Value = Expr> {
    (value(), str_form(), int_radix()).prop_map(|(v, form, radix)| {
        let form = written_form(&v, form);
        let radix = is_int_value(&v).then_some(radix).unwrap_or_default();
        let mut e = ExprKind::Constant(v).to_expr_nopos();
        if let Some(form) = form {
            e.str_form = form;
        }
        e.radix = radix;
        e
    })
}

fn str_form() -> impl Strategy<Value = StrForm> {
    prop_oneof![Just(StrForm::Quoted), Just(StrForm::Raw), Just(StrForm::Template)]
}

fn int_radix() -> impl Strategy<Value = IntRadix> {
    prop_oneof![
        Just(IntRadix::Decimal),
        Just(IntRadix::Hex),
        Just(IntRadix::Octal),
        Just(IntRadix::Binary),
    ]
}

/// `e0` and `e1` write their strings and integers, expressions' and
/// patterns', in the same delimiters and radixes.
fn same_str_forms(e0: &Expr, e1: &Expr) -> bool {
    *ornament::str_forms(e0) == *ornament::str_forms(e1)
        && *ornament::int_radixes(e0) == *ornament::int_radixes(e1)
}

fn reference() -> impl Strategy<Value = Expr> {
    modpath().prop_map(|name| ExprKind::Ref { name }.to_expr_nopos())
}

fn typ() -> impl Strategy<Value = Typ> {
    prop_oneof![
        Just(Typ::I8),
        Just(Typ::U8),
        Just(Typ::I16),
        Just(Typ::U16),
        Just(Typ::U32),
        Just(Typ::V32),
        Just(Typ::I32),
        Just(Typ::Z32),
        Just(Typ::U64),
        Just(Typ::V64),
        Just(Typ::I64),
        Just(Typ::Z64),
        Just(Typ::F32),
        Just(Typ::F64),
        Just(Typ::Decimal),
        Just(Typ::DateTime),
        Just(Typ::Duration),
        Just(Typ::Bool),
        Just(Typ::String),
        Just(Typ::Bytes),
        Just(Typ::Error),
        Just(Typ::Array),
        Just(Typ::Null),
    ]
}

/// A type variable's bound: a type, or one of the bound names.
fn bound(inner: impl Strategy<Value = Type>) -> impl Strategy<Value = Type> {
    let bounds = prop::sample::select(vec![
        Bound::Concrete,
        Bound::Data,
        Bound::Function,
        Bound::Singleton,
        Bound::OneNumber,
        Bound::NoError,
        Bound::Discernible,
        Bound::Ordered,
        Bound::JsonData,
        Bound::TomlData,
    ]);
    prop_oneof![6 => inner, 10 => bounds.prop_map(Type::Bound)]
}

/// Strip quantifiers/bounds from any `FnType` reachable inside `t`: nested
/// `fn<'a: ..>(..)` headers are refused by the parser (`QUANTIFIED_FN`).
fn strip_fn_quantifiers(t: Type) -> Type {
    fn go(t: &Type) -> Option<Type> {
        match t {
            Type::Fn(ft) => {
                let args = TypSlice::from_iter(ft.args.iter().map(|a| FnArgType {
                    kind: match &a.kind {
                        FnArgKind::Labeled {
                            name,
                            default: Some(crate::typ::DefaultType::Of(d)),
                        } => FnArgKind::Labeled {
                            name: name.clone(),
                            default: Some(crate::typ::DefaultType::Of(
                                go(d).unwrap_or_else(|| d.clone()),
                            )),
                        },
                        k => k.clone(),
                    },
                    typ: go(&a.typ).unwrap_or_else(|| a.typ.clone()),
                }));
                let vargs = ft.vargs.as_ref().map(|v| go(v).unwrap_or_else(|| v.clone()));
                let rtype = go(&ft.rtype).unwrap_or_else(|| ft.rtype.clone());
                let throws = go(&ft.throws).unwrap_or_else(|| ft.throws.clone());
                Some(Type::Fn(TypArc::new(FnType {
                    args,
                    vargs,
                    rtype,
                    throws,
                    explicit_throws: ft.explicit_throws,
                    quantifiers: Arc::from_iter([]),
                    bounds: TypSlice::from_iter([]),
                    lambda_ids: ft.lambda_ids.clone(),
                })))
            }
            _ => t.cow_children(&mut go),
        }
    }
    go(&t).unwrap_or(t)
}

fn typexp() -> impl Strategy<Value = Type> {
    let leaf = prop_oneof![
        Just(Type::Bottom),
        Just(Type::Any),
        collection::vec(typ(), (0, 10)).prop_map(|mut prims| {
            prims.sort();
            prims.dedup();
            Type::Primitive(BitFlags::from_iter(prims))
        }),
        tvar().prop_map(Type::Param),
    ];
    leaf.prop_recursive(5, 20, 10, |inner| {
        prop_oneof![
            collection::vec(inner.clone(), (2, 20))
                .prop_map(|t| Type::Set(TypSlice::from(t))),
            collection::vec(inner.clone(), (2, 20))
                .prop_map(|t| Type::Tuple(TypSlice::from(t))),
            (typart(), collection::vec(inner.clone(), (0, 20))).prop_map(
                |(tag, typs)| Type::Variant(
                    tag,
                    TypSlice::from_iter(typs),
                    WrittenAt::NOWHERE
                )
            ),
            collection::vec((field_name(), inner.clone()), (1, 20)).prop_map(|mut t| {
                t.sort_by_key(|(n, _)| n.clone());
                t.dedup_by_key(|(n, _)| n.clone());
                Type::Struct(TypSlice::from_iter(
                    t.into_iter().map(|(n, t)| (n, t, WrittenAt::NOWHERE)),
                ))
            }),
            inner.clone().prop_map(|t| Type::Array(TypArc::new(t))),
            inner.clone().prop_map(|t| Type::Array(TypArc::new(t))),
            inner.clone().prop_map(|t| Type::List(TypArc::new(t))),
            inner.clone().prop_map(|t| Type::Error(TypArc::new(t))),
            (inner.clone(), inner.clone()).prop_map(|(k, v)| Type::map(k, v)),
            (tvar(), inner.clone()).prop_map(|(c, t)| Type::App(
                TypArc::new(Type::Param(c)),
                TypArc::new(t)
            )),
            (mutability(), inner.clone())
                .prop_map(|(m, t)| Type::ByRef(m, TypArc::new(t))),
            (typath(), collection::vec(inner.clone(), (0, 8))).prop_map(
                |(name, params)| {
                    Type::Ref(TypArc::new(TypeRef::synthetic(
                        ModPath::root(),
                        name,
                        TypSlice::from(params),
                    )))
                }
            ),
            (
                collection::vec(
                    (
                        option::of(random_fname()),
                        random_fname(),
                        any::<bool>(),
                        inner.clone(),
                    ),
                    (1, 10),
                ),
                option::of(inner.clone()),
                inner.clone(),
                collection::vec((any::<sample::Index>(), bound(inner.clone())), (0, 4)),
                option::of(inner.clone())
            )
                .prop_map(|(mut args, vargs, rtype, constraints, throws)| {
                    args.sort_by(|(k0, _, _, _), (k1, _, _, _)| k1.cmp(k0));
                    // a fn type names each argument once
                    let mut names: Vec<ArcStr> = vec![];
                    args.retain(|(label, pos_name, _, _)| {
                        let n = label.as_ref().unwrap_or(pos_name);
                        let fresh = !names.contains(n);
                        names.push(n.clone());
                        fresh
                    });
                    let args =
                        args.into_iter().map(|(label, pos_name, optional, typ)| {
                            let kind = match label {
                                Some(n) => FnArgKind::Labeled {
                                    name: n,
                                    default: optional
                                        .then_some(crate::typ::DefaultType::Param),
                                },
                                None => FnArgKind::Positional { name: Some(pos_name) },
                            };
                            FnArgType { kind, typ: strip_fn_quantifiers(typ) }
                        });
                    let vargs = vargs.map(strip_fn_quantifiers);
                    let rtype = strip_fn_quantifiers(rtype);
                    let explicit_throws = throws.is_some();
                    let throws = throws.map(strip_fn_quantifiers).unwrap_or(Type::Bottom);
                    let ft = FnType {
                        args: TypSlice::from_iter(args),
                        vargs,
                        rtype,
                        throws,
                        explicit_throws,
                        ..Default::default()
                    };
                    // a fn type declares only variables its positions hold
                    // as the parser reads them (`[Any, 'a]` is `Any`)
                    let mut held = ahash::AHashSet::new();
                    ft.for_each_type(&mut |t| {
                        t.normalize().collect_param_names(&mut held)
                    });
                    let mut held: Vec<ArcStr> = held.into_iter().collect();
                    held.sort();
                    let mut declared: Vec<(ArcStr, Type)> = vec![];
                    if !held.is_empty() {
                        for (i, t) in constraints {
                            let name = held[i.index(held.len())].clone();
                            declared.push((name, strip_fn_quantifiers(t)));
                            // nor a bound that reaches its own variable
                            if crate::typ::check_param_bounds_acyclic(&declared).is_err()
                            {
                                declared.pop();
                            }
                        }
                    }
                    let undeclared = TypArc::new(ft.clone());
                    Type::Fn(ft.declaring_params(&declared).unwrap_or(undeclared))
                })
        ]
    })
}

fn random_name() -> impl Strategy<Value = Name> {
    random_fname().prop_map(Name::from)
}

fn structure_pattern() -> impl Strategy<Value = StructurePattern> {
    let leaf = prop_oneof![
        (option::of(random_name()), value(), str_form(), int_radix()).prop_map(
            |(all, value, form, radix)| {
                let form = WrittenForm {
                    str_form: written_form(&value, form).unwrap_or_default(),
                    radix: is_int_value(&value).then_some(radix).unwrap_or_default(),
                };
                StructurePattern::Literal { all, value, form }
            }
        ),
        option::of(random_name()).prop_map(|name| match name {
            None => StructurePattern::Ignore,
            Some(name) => StructurePattern::Bind(name),
        }),
    ];
    leaf.prop_recursive(5, 20, 10, |inner| {
        prop_oneof![
            (option::of(random_name()), collection::vec(inner.clone(), (0, 10)))
                .prop_map(|(all, b)| {
                    StructurePattern::Slice { list: false, all, binds: Arc::from_iter(b) }
                }),
            (option::of(random_name()), collection::vec(inner.clone(), (0, 10)))
                .prop_map(|(all, b)| {
                    StructurePattern::Slice { list: true, all, binds: Arc::from_iter(b) }
                }),
            (option::of(random_name()), collection::vec(inner.clone(), (2, 10)))
                .prop_map(|(all, b)| {
                    StructurePattern::Tuple { all, binds: Arc::from_iter(b) }
                }),
            (
                option::of(random_name()),
                typart(),
                collection::vec(inner.clone(), (0, 10))
            )
                .prop_map(|(all, tag, b)| {
                    StructurePattern::Variant { all, tag, binds: Arc::from_iter(b) }
                }),
            (option::of(random_name()), typart(), inner.clone()).prop_map(
                |(all, name, b)| {
                    StructurePattern::Abstract {
                        all,
                        name: ModPath::from([name]),
                        at: WrittenAt::NOWHERE,
                        bind: Arc::new(b),
                    }
                }
            ),
            (
                option::of(random_name()),
                collection::vec((field_name(), inner.clone()), (1, 10)),
                any::<bool>()
            )
                .prop_map(|(all, mut b, exhaustive)| {
                    b.sort_by_key(|(f, _)| f.clone());
                    b.dedup_by_key(|(f, _)| f.clone());
                    let binds = Arc::from_iter(
                        b.into_iter().map(|(f, p)| (f, p, WrittenAt::NOWHERE)),
                    );
                    StructurePattern::Struct { all, exhaustive, binds }
                }),
            (
                option::of(random_name()),
                collection::vec(inner.clone(), (1, 10)),
                option::of(random_name())
            )
                .prop_map(|(all, p, tail)| StructurePattern::SlicePrefix {
                    list: false,
                    all,
                    prefix: Arc::from_iter(p),
                    tail
                }),
            (
                option::of(random_name()),
                collection::vec(inner.clone(), (1, 10)),
                option::of(random_name())
            )
                .prop_map(|(all, p, tail)| StructurePattern::SlicePrefix {
                    list: true,
                    all,
                    prefix: Arc::from_iter(p),
                    tail
                }),
            (
                option::of(random_name()),
                option::of(random_name()),
                collection::vec(inner.clone(), (1, 10))
            )
                .prop_map(|(all, head, s)| StructurePattern::SliceSuffix {
                    all,
                    head,
                    suffix: Arc::from_iter(s)
                }),
            // Or is flat: an alternative is never itself an Or.
            collection::vec(
                inner.clone().prop_filter("no nested or in or", |p| {
                    !matches!(p, StructurePattern::Or(_))
                }),
                (2, 5)
            )
            .prop_map(|alts| StructurePattern::Or(Arc::from_iter(alts))),
        ]
    })
}

/// The strategy for irrefutable top-level positions (`let`, lambda
/// params): everything but a top-level `Or`.
fn structure_pattern_no_or() -> impl Strategy<Value = StructurePattern> {
    structure_pattern()
        .prop_filter("or is select-arm-only", |p| !matches!(p, StructurePattern::Or(_)))
}

fn pattern() -> impl Strategy<Value = Pattern> {
    (option::of(typexp()), structure_pattern())
        .prop_filter("bare primitive type name arm is refused", |(tp, sp)| {
            tp.is_some() || parser::bare_primitive_type_bind(sp).is_none()
        })
        .prop_map(|(type_predicate, structure_predicate)| Pattern {
            type_predicate,
            structure_predicate,
            guard: None,
            pos: WrittenAt::NOWHERE,
            end: WrittenAt::NOWHERE,
        })
}

/// A scrutinee that ends in a declaration is parenthesized: an impl or a
/// module would read the arms' `{` as its body.
fn build_pattern(arg: Expr, arms: Vec<(Option<Expr>, Pattern, Expr)>) -> Expr {
    fn ends_in_declaration(e: &Expr) -> bool {
        use ExprKind::*;
        match &e.kind {
            Use { .. } | TypeDef(_) | Module { .. } | Trait(_) | Impl(_) => true,
            Lambda(l) => match &l.body {
                LambdaBody::Expr(b) => ends_in_declaration(b),
                LambdaBody::Builtin(_) => false,
            },
            Neg(e) | Not { expr: e } | Deref(e) | ByRef(_, e) => ends_in_declaration(e),
            ExprKind::BinOp { rhs, .. } => ends_in_declaration(rhs),
            _ => false,
        }
    }
    let arg = if ends_in_declaration(&arg) { paren(arg) } else { arg };
    let arms = arms.into_iter().map(|(guard, mut pat, expr)| {
        pat.guard = guard;
        (pat, expr)
    });
    ExprKind::Select(SelectExpr { arg: Arc::new(arg), arms: Arc::from_iter(arms) })
        .to_expr_nopos()
}

/// One use item: optional keyword lead, plain segments, an optional final
/// glob, an optional rename (never on a glob).
fn use_item() -> impl Strategy<Value = UseItem> {
    let lead = prop_oneof![
        4 => Just(Vec::new()),
        1 => Just(vec![ArcStr::from("self")]),
        1 => Just(vec![ArcStr::from("package")]),
        1 => (1..3usize).prop_map(|n| vec![ArcStr::from("super"); n]),
    ];
    let glob = prop_oneof![4 => Just(false), 1 => Just(true)];
    // The terminal segment may be uppercase; interior segments are modules.
    let upper = prop_oneof![
        Just(ArcStr::from("Client")),
        Just(ArcStr::from("T0")),
        Just(ArcStr::from("StyleSheet")),
    ];
    let leaf = prop_oneof![3 => random_fname(), 1 => upper.clone()];
    // a rename keeps its leaf's case
    let rename = (random_fname(), upper);
    (lead, collection::vec(random_fname(), 0..3), leaf, glob, option::of(rename))
        .prop_map(|(lead, segs, leaf, glob, rename)| {
            let capitalized = leaf.starts_with(char::is_uppercase);
            let rename =
                rename.map(|(lower, upper)| if capitalized { upper } else { lower });
            let mut parts = lead;
            parts.extend(segs);
            parts.push(leaf);
            if glob {
                parts.push(ArcStr::from("*"));
            }
            UseItem {
                comments: Default::default(),
                path: ModPath::from_iter(parts),
                rename: if glob { None } else { rename.map(Name::from) },
                at: Default::default(),
            }
        })
}

fn reexport() -> impl Strategy<Value = bool> {
    prop_oneof![7 => Just(false), 1 => Just(true)]
}

fn usestmt() -> impl Strategy<Value = Expr> {
    (reexport(), collection::vec(use_item(), 1..4)).prop_map(|(reexport, names)| {
        ExprKind::Use { reexport, names: UseItem::sorted(names) }.to_expr_nopos()
    })
}

/// The comments around one field or member: mostly none.
fn type_note() -> impl Strategy<Value = Option<(Comments, Option<ArcStr>)>> {
    let some = (comments(), option::of(comment()))
        .prop_filter("a comment", |(c, eol)| !c.lines().is_empty() || eol.is_some());
    prop_oneof![2 => Just(None), 1 => some.prop_map(Some)]
}

/// A struct type of distinct fields or a union of distinct variants,
/// canonical, its fields or members written one to a line in that order,
/// and the comments on them; the lines below the last on the last.
fn noted_body() -> impl Strategy<Value = (Type, TypeNotes)> {
    let at = |i: usize| SourcePosition { line: i as i32 + 1, column: 1 };
    let fields =
        collection::vec((field_name(), typexp()), 1..6).prop_map(move |mut fs| {
            fs.sort_by(|(a, _), (b, _)| a.cmp(b));
            fs.dedup_by(|(a, _), (b, _)| a == b);
            let fs =
                fs.into_iter().enumerate().map(|(i, (n, t))| (n, t, WrittenAt(at(i))));
            Type::Struct(TypSlice::from_iter(fs))
        });
    let variants = collection::vec((typart(), collection::vec(typexp(), 0..3)), 2..6)
        .prop_map(move |mut vs| {
            vs.sort_by(|(a, _), (b, _)| a.cmp(b));
            vs.dedup_by(|(a, _), (b, _)| a == b);
            let vs = vs.into_iter().map(|(tag, ts)| {
                Type::Variant(tag, TypSlice::from_iter(ts), WrittenAt::NOWHERE)
            });
            match &Type::flatten_written(vs) {
                Type::Set(ms) => {
                    Type::Set(TypSlice::from_iter(ms.iter().enumerate().map(|(i, m)| {
                        match m {
                            Type::Variant(tag, ts, _) => {
                                Type::Variant(tag.clone(), ts.clone(), WrittenAt(at(i)))
                            }
                            m => m.clone(),
                        }
                    })))
                }
                t => t.clone(),
            }
        });
    prop_oneof![fields, variants]
        .prop_flat_map(|t| {
            let mut n = 0;
            noted_items(&t, &mut |_| n += 1);
            (Just(t), collection::vec(type_note(), n), comments())
        })
        .prop_map(|(t, mut notes, below)| {
            let mut ats: Vec<SourcePosition> = vec![];
            noted_items(&t, &mut |at| ats.push(at));
            let last = ats.iter().max_by_key(|at| (at.line, at.column)).copied();
            let mut kept: Vec<TypeNote> = vec![];
            for (at, n) in ats.into_iter().zip(notes.drain(..)) {
                let below =
                    if Some(at) == last { below.clone() } else { Comments::default() };
                let (above, eol) = n.unwrap_or_default();
                if !above.lines().is_empty() || eol.is_some() || !below.lines().is_empty()
                {
                    let comments = ItemComments { above, eol: Eol::new(eol) };
                    kept.push(TypeNote { at, comments, below })
                }
            }
            (t, TypeNotes::of(&mut kept))
        })
}

fn typedef() -> impl Strategy<Value = Expr> {
    let body = prop_oneof![
        4 => typexp().prop_map(|t| (TypeDefBody::Alias(t), TypeNotes::default())),
        2 => option::of(typexp())
            .prop_map(|t| (TypeDefBody::Abstract(t), TypeNotes::default())),
        1 => noted_body().prop_map(|(t, notes)| (TypeDefBody::Alias(t), notes)),
        1 => noted_body().prop_map(|(t, notes)| (TypeDefBody::Abstract(Some(t)), notes)),
    ];
    (typart(), collection::vec((tvar(), option::of(typexp())), 0..4), body).prop_map(
        |(name, params, (body, notes))| {
            let params = Arc::from_iter(params.into_iter());
            let td = TypeDefExpr { name: name.into(), params, body, notes };
            ExprKind::TypeDef(Arc::new(td)).to_expr_nopos()
        },
    )
}

/// A trait method signature: `fn(self, x: T, ..) -> R`.
fn trait_method_sig() -> impl Strategy<Value = TypArc<FnType>> {
    (collection::vec((random_fname(), typexp()), 0..3), typexp()).prop_map(
        |(mut args, rtype)| {
            args.sort_by(|(a, _), (b, _)| a.cmp(b));
            args.dedup_by(|(a, _), (b, _)| a == b);
            let recv = FnArgType {
                kind: FnArgKind::Positional { name: Some(ArcStr::from("self")) },
                typ: Type::Param(ArcStr::from("self")),
            };
            let args =
                iter::once(recv).chain(args.into_iter().map(|(n, typ)| FnArgType {
                    kind: FnArgKind::Positional { name: Some(n) },
                    typ: strip_fn_quantifiers(typ),
                }));
            TypArc::new(FnType {
                args: TypSlice::from_iter(args),
                vargs: None,
                rtype: strip_fn_quantifiers(rtype),
                throws: Type::Bottom,
                explicit_throws: false,
                ..Default::default()
            })
        },
    )
}

/// A trait; `$doc` makes its methods' docs, which only an interface has.
macro_rules! trait_decl {
    ($inner:expr, $doc:expr) => {
        (
            typart(),
            any::<bool>(),
            collection::vec(typath(), 0..3),
            collection::vec(
                (
                    random_fname(),
                    trait_method_sig(),
                    option::of($inner),
                    $doc,
                    comments(),
                    any::<bool>(),
                ),
                0..4,
            ),
            trailers(),
        )
            .prop_map(|(name, sealed, supers, methods, trailers)| {
                let mut seen: ahash::AHashSet<ArcStr> = ahash::AHashSet::default();
                let mut methods: Vec<TraitMethod> = methods
                    .into_iter()
                    .filter(|(n, _, _, _, _, _)| seen.insert(n.clone()))
                    .map(|(name, typ, default, doc, comments, pure)| TraitMethod {
                        comments,
                        eol: Eol::default(),
                        doc: Doc(doc),
                        attrs: match pure {
                            true => Arc::from_iter([Attr {
                                name: literal!("pure"),
                                args: Arc::from_iter([]),
                            }]),
                            false => Arc::from_iter([]),
                        },
                        name: name.into(),
                        typ,
                        self_index: Some(0),
                        default,
                    })
                    .collect();
                let below = trailers.on_decls(&mut methods, |m| &mut m.eol);
                let supers = supers.into_iter().map(|s| (s, WrittenPath::default()));
                ExprKind::Trait(Arc::new(TraitExpr {
                    name: name.into(),
                    sealed,
                    supers: Arc::from_iter(supers),
                    methods: Arc::from_iter(methods),
                    below,
                }))
                .to_expr_nopos()
            })
    };
}

macro_rules! impl_decl {
    ($inner:expr) => {
        (
            collection::vec((tvar(), collection::vec(bound(typexp()), 0..3)), 0..3),
            typath(),
            prop_oneof![
                3 => typexp(),
                1 => Just(Type::Array(TypArc::new(Type::Hole))),
                1 => typath().prop_map(|name| {
                    Type::Ref(TypArc::new(TypeRef::synthetic(
                        ModPath::root(),
                        name,
                        TypSlice::from_iter([Type::Hole]),
                    )))
                }),
            ],
            collection::vec(
                (random_fname(), option::of(typexp()), $inner, decorations()),
                0..3,
            ),
            trailers(),
        )
            .prop_map(|(params, trait_name, target, methods, trailers)| {
                let mut seen: ahash::AHashSet<ArcStr> = ahash::AHashSet::default();
                let params: Vec<(ArcStr, Vec<Type>)> =
                    params.into_iter().filter(|(n, _)| seen.insert(n.clone())).collect();
                let constraints = params
                    .iter()
                    .flat_map(|(n, bs)| bs.iter().map(move |b| (n.clone(), b.clone())));
                let mut seen: ahash::AHashSet<ArcStr> = ahash::AHashSet::default();
                let mut methods: Vec<Expr> = methods
                    .into_iter()
                    .filter(|(n, _, _, _)| seen.insert(n.clone()))
                    .map(|(name, typ, value, dec)| {
                        let mut m = ExprKind::Bind(Arc::new(BindExpr {
                            rec: false,
                            mutable: false,
                            pattern: StructurePattern::Bind(name.into()),
                            typ,
                            value,
                        }))
                        .to_expr_nopos();
                        m.dec = dec;
                        m
                    })
                    .collect();
                trailers.on(methods.iter_mut());
                let below = match methods.is_empty() {
                    true => Comments::of(trailers.below.iter().cloned()),
                    false => Comments::default(),
                };
                ExprKind::Impl(Arc::new(ImplExpr {
                    head: ImplHead {
                        trait_name,
                        trait_at: WrittenPath::default(),
                        constraints: Arc::from_iter(constraints),
                        params: Arc::from_iter(params.iter().map(|(tv, _)| tv.clone())),
                        target,
                    },
                    methods: Arc::from_iter(methods),
                    below,
                }))
                .to_expr_nopos()
            })
    };
}

macro_rules! structref {
    ($inner:expr) => {
        ($inner, field_name()).prop_map(|(source, field)| {
            ExprKind::StructRef { source: Arc::new(source), field: field.into() }
                .to_expr_nopos()
        })
    };
}

macro_rules! tupleref {
    ($inner:expr) => {
        ($inner, any::<usize>()).prop_map(|(source, field)| {
            ExprKind::TupleRef { source: Arc::new(source), field }.to_expr_nopos()
        })
    };
}

macro_rules! bind {
    ($inner:expr) => {
        (
            decorated($inner),
            prop_oneof![Just((false, false)), Just((true, false)), Just((false, true))],
            structure_pattern_no_or(),
            option::of(typexp()),
        )
            .prop_map(|(value, (rec, mutable), p, typ)| {
                ExprKind::Bind(Arc::new(BindExpr {
                    rec,
                    mutable,
                    pattern: p,
                    value,
                    typ,
                }))
                .to_expr_nopos()
            })
    };
}

macro_rules! qop {
    ($inner:expr) => {
        ($inner, any::<bool>()).prop_map(|(e, qop)| match &e.kind {
            ExprKind::Block { .. }
            | ExprKind::Select { .. }
            | ExprKind::TypeCast { .. }
            | ExprKind::Never { .. }
            | ExprKind::Ref { .. }
            | ExprKind::Any { .. }
            | ExprKind::Apply { .. }
            | ExprKind::ArrayRef { .. }
            | ExprKind::ArraySlice { .. }
            | ExprKind::MapRef { .. }
            | ExprKind::Qop { .. }
            | ExprKind::OrNever(_)
            | ExprKind::TupleRef { .. }
            | ExprKind::StructRef { .. } => {
                if qop {
                    ExprKind::Qop { written: None, arg: Arc::new(e) }.to_expr_nopos()
                } else {
                    ExprKind::OrNever(Arc::new(e)).to_expr_nopos()
                }
            }
            _ => e,
        })
    };
}

macro_rules! catch_stmt {
    ($inner:expr) => {
        (random_fname(), option::of(typexp()), decorated($inner)).prop_map(
            |(bind, constraint, handler)| {
                ExprKind::Catch(Arc::new(CatchExpr {
                    bind: bind.into(),
                    constraint,
                    handler: Arc::new(handler),
                    role: CatchRole::User,
                }))
                .to_expr_nopos()
            },
        )
    };
}

macro_rules! arrayslice {
    ($inner:expr) => {
        ($inner, option::of(decorated($inner)), option::of(decorated($inner))).prop_map(
            |(source, start, end)| {
                ExprKind::ArraySlice {
                    source: Arc::new(source),
                    start: start.map(Arc::new),
                    end: end.map(Arc::new),
                }
                .to_expr_nopos()
            },
        )
    };
}

macro_rules! apply {
    ($inner:expr) => {
        (
            $inner,
            collection::vec((option::of(random_fname()), decorated($inner)), (0, 10)),
            trailers(),
        )
            .prop_map(|(f, mut args, trailers)| {
                args.sort_unstable_by(|(n0, _), (n1, _)| n1.cmp(n0));
                trailers.on(args.iter_mut().map(|(_, e)| e));
                ExprKind::Apply(ApplyExpr {
                    function: Arc::new(f),
                    args: Arc::from(args),
                })
                .to_expr_nopos()
            })
    };
}

macro_rules! any {
    ($inner:expr) => {
        (collection::vec(decorated($inner), (0, 10)), trailers()).prop_map(
            |(mut args, trailers)| {
                trailers.on(args.iter_mut());
                ExprKind::Any { args: Arc::from(args) }.to_expr_nopos()
            },
        )
    };
}

macro_rules! await_expr {
    ($inner:expr) => {
        decorated($inner).prop_map(|e| ExprKind::Await(Arc::new(e)).to_expr_nopos())
    };
}

macro_rules! until_stmt {
    ($inner:expr) => {
        (decorated($inner), any::<bool>()).prop_map(|(e, live)| {
            let e = match live {
                true => ExprKind::Live(Arc::new(e)).to_expr_nopos(),
                false => e,
            };
            ExprKind::Until(Arc::new(e)).to_expr_nopos()
        })
    };
}

// A seq statement: `until`, `try { .. } with(e[: T]) { .. }`, or an
// expression.
macro_rules! seq_item {
    ($inner:expr) => {
        prop_oneof![
            until_stmt!($inner.clone()),
            (
                collection::vec(
                    decorated(prop_oneof![until_stmt!($inner.clone()), $inner.clone()]),
                    1..4
                ),
                prop_oneof![Just(ArcStr::from("_")), random_fname()],
                option::of(typexp()),
                collection::vec(
                    decorated(prop_oneof![until_stmt!($inner.clone()), $inner.clone()]),
                    1..4
                ),
            )
                .prop_map(|(body, bind, constraint, handler)| {
                    ExprKind::TryWith(Arc::new(TryWithExpr {
                        body: Arc::from(body),
                        bind: bind.into(),
                        constraint,
                        handler: Arc::from(handler),
                    }))
                    .to_expr_nopos()
                }),
            $inner
        ]
    };
}

macro_rules! do_block {
    ($inner:expr) => {
        (
            collection::vec(
                decorated(prop_oneof![
                    typedef(),
                    usestmt(),
                    catch_stmt!($inner.clone()),
                    trait_decl!($inner.clone(), Just(None)),
                    impl_decl!($inner.clone()),
                    $inner
                ]),
                (2, 10),
            ),
            any::<bool>(),
            trailers(),
        )
            .prop_map(|(mut e, nop, trailers)| {
                if nop {
                    e.push(ExprKind::NoOp.to_expr_nopos())
                }
                trailers.on(e.iter_mut());
                ExprKind::Block { exprs: Arc::from(e) }.to_expr_nopos()
            })
    };
}

macro_rules! lambda {
    ($inner:expr) => {
        (
            collection::vec(
                (
                    any::<bool>(),
                    random_fname(),
                    structure_pattern_no_or(),
                    option::of(typexp()),
                    option::of(decorated($inner)),
                ),
                (0, 10),
            ),
            option::of(option::of(typexp())),
            option::of(typexp()),
            collection::vec((random_fname(), bound(typexp())), (0, 4)),
            option::of(typexp()),
            option::of(random_fname()),
            decorated($inner),
        )
            .prop_map(
                |(mut args, vargs, rtype, constraints, throws, builtin, body)| {
                    args.sort_unstable_by(|(k0, _, _, _, _), (k1, _, _, _, _)| {
                        k1.cmp(k0)
                    });
                    let args = args.into_iter().map(
                        |(labeled, name, pattern, constraint, default)| {
                            let pattern = if labeled {
                                StructurePattern::Bind(name.into())
                            } else {
                                pattern
                            };
                            Arg {
                                comments: Default::default(),
                                kind: match (labeled, default) {
                                    (false, _) => ArgKind::Positional,
                                    (true, None) => ArgKind::Labeled,
                                    (true, Some(e)) => ArgKind::Defaulted(e),
                                },
                                pattern,
                                constraint,
                                pos: Default::default(),
                            }
                        },
                    );
                    let constraints = Arc::from_iter(constraints);
                    ExprKind::Lambda(Arc::new(LambdaExpr {
                        vargs_comments: Default::default(),
                        below: Default::default(),
                        args: Arc::from_iter(args),
                        vargs,
                        rtype,
                        constraints,
                        throws,
                        body: match builtin {
                            None => LambdaBody::Expr(body),
                            Some(name) => LambdaBody::Builtin(name),
                        },
                    }))
                    .to_expr_nopos()
                },
            )
    };
}

macro_rules! select {
    ($inner:expr) => {
        (
            decorated($inner),
            collection::vec(
                (option::of(decorated($inner)), pattern(), decorated($inner)),
                (1, 10),
            ),
            trailers(),
        )
            .prop_map(|(arg, mut arms, trailers)| {
                trailers.on(arms.iter_mut().map(|(_, _, e)| e));
                build_pattern(arg, arms)
            })
    };
}

macro_rules! structure {
    ($inner:expr) => {
        (collection::vec((field_name(), decorated($inner)), (1, 10)), trailers())
            .prop_map(|(mut a, trailers)| {
                a.sort_by_key(|(n, _)| n.clone());
                a.dedup_by_key(|(n, _)| n.clone());
                trailers.on(a.iter_mut().map(|(_, e)| e));
                ExprKind::Struct(StructExpr { args: Arc::from_iter(a) }).to_expr_nopos()
            })
    };
}

macro_rules! variant {
    ($inner:expr) => {
        (typart(), collection::vec(decorated($inner), (0, 10)), trailers()).prop_map(
            |(tag, mut a, trailers)| {
                trailers.on(a.iter_mut());
                ExprKind::Variant { tag, args: Arc::from_iter(a) }.to_expr_nopos()
            },
        )
    };
}

macro_rules! construct {
    ($inner:expr) => {
        (typart(), decorated($inner)).prop_map(|(name, a)| {
            ExprKind::Construct { name: ModPath::from([name]), arg: Arc::new(a) }
                .to_expr_nopos()
        })
    };
}

macro_rules! connect {
    ($inner:expr) => {
        (decorated($inner), any::<bool>(), modpath()).prop_map(|(e, deref, n)| {
            ExprKind::Connect {
                name: n,
                at: WrittenAt::NOWHERE,
                value: Arc::new(e),
                deref,
            }
            .to_expr_nopos()
        })
    };
}

macro_rules! arrayref {
    ($inner:expr) => {
        ($inner, decorated($inner)).prop_map(|(source, i)| {
            ExprKind::ArrayRef { source: Arc::new(source), i: Arc::new(i) }
                .to_expr_nopos()
        })
    };
}

macro_rules! mapref {
    ($inner:expr) => {
        ($inner, decorated($inner)).prop_map(|(source, key)| {
            ExprKind::MapRef { source: Arc::new(source), key: Arc::new(key) }
                .to_expr_nopos()
        })
    };
}

macro_rules! typecast {
    ($inner:expr) => {
        (decorated($inner), typexp()).prop_map(|(expr, typ)| {
            ExprKind::TypeCast { expr: Arc::new(expr), typ: Arc::new(typ) }
                .to_expr_nopos()
        })
    };
}

macro_rules! never {
    ($inner:expr) => {
        (collection::vec(decorated($inner), 0..3), option::of(typexp()), trailers())
            .prop_map(|(mut args, typ, trailers)| {
                trailers.on(args.iter_mut());
                ExprKind::Never { typ: typ.map(Arc::new), args: Arc::from(args) }
                    .to_expr_nopos()
            })
    };
}

macro_rules! array {
    ($inner:expr) => {
        (collection::vec(decorated($inner), (0, 10)), trailers()).prop_map(
            |(mut a, trailers)| {
                trailers.on(a.iter_mut());
                ExprKind::Array { args: Arc::from_iter(a) }.to_expr_nopos()
            },
        )
    };
}

macro_rules! list_lit {
    ($inner:expr) => {
        (collection::vec(decorated($inner), (0, 10)), trailers()).prop_map(
            |(mut a, trailers)| {
                trailers.on(a.iter_mut());
                ExprKind::List { args: Arc::from_iter(a) }.to_expr_nopos()
            },
        )
    };
}

macro_rules! map {
    ($inner:expr) => {
        (collection::vec((decorated($inner), decorated($inner)), (0, 10)), trailers())
            .prop_map(|(mut a, trailers)| {
                trailers.on(a.iter_mut().map(|(_, v)| v));
                ExprKind::Map { args: Arc::from_iter(a) }.to_expr_nopos()
            })
    };
}

macro_rules! tuple {
    ($inner:expr) => {
        (collection::vec(decorated($inner), (2, 10)), trailers()).prop_map(
            |(mut a, trailers)| {
                trailers.on(a.iter_mut());
                ExprKind::Tuple { args: Arc::from_iter(a) }.to_expr_nopos()
            },
        )
    };
}

macro_rules! structwith {
    ($inner:expr) => {
        ($inner, collection::vec((field_name(), decorated($inner)), (1, 10)), trailers())
            .prop_map(|(source, mut replace, trailers)| {
                let source = Arc::new(source);
                replace.sort_by_key(|(f, _)| f.clone());
                replace.dedup_by_key(|(f, _)| f.clone());
                trailers.on(replace.iter_mut().map(|(_, e)| e));
                ExprKind::StructWith(StructWithExpr {
                    source,
                    replace: Arc::from_iter(replace),
                })
                .to_expr_nopos()
            })
    };
}

fn mutability() -> impl Strategy<Value = Mutability> {
    prop_oneof![Just(Mutability::Shared), Just(Mutability::Mut)]
}

macro_rules! byref {
    ($inner:expr) => {
        (mutability(), $inner)
            .prop_map(|(m, e)| ExprKind::ByRef(m, Arc::new(e)).to_expr_nopos())
            .prop_map(add_parens)
    };
}

macro_rules! neg {
    ($inner:expr) => {
        $inner
            .prop_map(|e| ExprKind::Neg(Arc::new(e)).to_expr_nopos())
            .prop_map(add_parens)
    };
}

macro_rules! deref {
    ($inner:expr) => {
        $inner
            .prop_map(|e| ExprKind::Deref(Arc::new(e)).to_expr_nopos())
            .prop_map(add_parens)
    };
}

/// An interface: a file's when `toplevel`, else a `sig { .. }`.
fn module_sig(toplevel: bool) -> impl Strategy<Value = Sig> {
    (collection::vec(module_sigitem(), (1, 10)), trailers()).prop_map(
        move |(mut items, trailers)| {
            let below = trailers.on_decls(&mut items, |si| &mut si.eol);
            Sig { items: Arc::from(items), toplevel, below }
        },
    )
}

fn module_sigitem() -> impl Strategy<Value = SigItem> {
    (undecorated_sigitem(), comments()).prop_map(|(mut si, comments)| {
        si.comments = comments;
        si
    })
}

fn undecorated_sigitem() -> impl Strategy<Value = SigItem> {
    prop_oneof![
        (random_fname(), typexp(), option::of(doc_text())).prop_map(
            |(name, typ, doc)| {
                SigItem {
                    kind: SigKind::Bind(BindSig { name: name.into(), typ }),
                    comments: Comments::default(),
                    eol: Eol::default(),
                    doc: Doc(doc),
                    pos: Default::default(),
                    ori: Arc::new(Origin::default()),
                }
            }
        ),
        (typedef(), option::of(doc_text())).prop_map(|(mut td, doc)| {
            match std::mem::replace(&mut td.kind, ExprKind::NoOp) {
                ExprKind::TypeDef(td) => SigItem {
                    kind: SigKind::TypeDef((*td).clone()),
                    comments: Comments::default(),
                    eol: Eol::default(),
                    doc: Doc(doc),
                    pos: Default::default(),
                    ori: Arc::new(Origin::default()),
                },
                _ => unreachable!(),
            }
        }),
        (reexport(), collection::vec(use_item(), 1..4), option::of(doc_text())).prop_map(
            |(reexport, paths, doc)| SigItem {
                kind: SigKind::Use { reexport, names: UseItem::sorted(paths) },
                comments: Comments::default(),
                eol: Eol::default(),
                doc: Doc(doc),
                pos: Default::default(),
                ori: Arc::new(Origin::default()),
            }
        ),
        (random_fname(), option::of(doc_text())).prop_map(|(name, doc)| SigItem {
            kind: SigKind::Module(name.into()),
            comments: Comments::default(),
            eol: Eol::default(),
            doc: Doc(doc),
            pos: Default::default(),
            ori: Arc::new(Origin::default()),
        }),
        (trait_decl!(constant(), option::of(doc_text())), option::of(doc_text()))
            .prop_map(|(mut t, doc)| {
                match std::mem::replace(&mut t.kind, ExprKind::NoOp) {
                    ExprKind::Trait(t) => SigItem {
                        kind: SigKind::Trait(t),
                        comments: Comments::default(),
                        eol: Eol::default(),
                        doc: Doc(doc),
                        pos: Default::default(),
                        ori: Arc::new(Origin::default()),
                    },
                    _ => unreachable!(),
                }
            }),
        (impl_decl!(constant()), option::of(doc_text())).prop_map(|(mut i, doc)| {
            match std::mem::replace(&mut i.kind, ExprKind::NoOp) {
                ExprKind::Impl(i) => SigItem {
                    kind: SigKind::Impl(Arc::new(i.head.clone())),
                    comments: Comments::default(),
                    eol: Eol::default(),
                    doc: Doc(doc),
                    pos: Default::default(),
                    ori: Arc::new(Origin::default()),
                },
                _ => unreachable!(),
            }
        })
    ]
}

fn check_attrs(a0: &[Attr], a1: &[Attr]) -> bool {
    a0.len() == a1.len()
        && a0.iter().zip(a1.iter()).all(|(a0, a1)| {
            a0.name == a1.name
                && a0.args.len() == a1.args.len()
                && a0.args.iter().zip(a1.args.iter()).all(|(e0, e1)| check(e0, e1))
        })
}

fn check_trait(t0: &TraitExpr, t1: &TraitExpr) -> bool {
    (t0.name == t1.name)
        && (t0.sealed == t1.sealed)
        && t0.supers.iter().map(|(s, _)| s).eq(t1.supers.iter().map(|(s, _)| s))
        && (t0.below.lines() == t1.below.lines())
        && (t0.methods.len() == t1.methods.len())
        && t0.methods.iter().zip(t1.methods.iter()).all(|(m0, m1)| {
            (m0.name == m1.name)
                && (m0.doc == m1.doc)
                && (m0.comments.lines() == m1.comments.lines())
                && (m0.eol.text() == m1.eol.text())
                && check_attrs(&m0.attrs, &m1.attrs)
                && (m0.self_index == m1.self_index)
                && (check_type(&Type::Fn(m0.typ.clone()), &Type::Fn(m1.typ.clone())))
                && match (&m0.default, &m1.default) {
                    (Some(d0), Some(d1)) => check(d0, d1),
                    (None, None) => true,
                    _ => false,
                }
        })
}

fn check_impl(i0: &ImplExpr, i1: &ImplExpr) -> bool {
    check_impl_head(&i0.head, &i1.head)
        && (i0.below.lines() == i1.below.lines())
        && (i0.methods.len() == i1.methods.len())
        && i0.methods.iter().zip(i1.methods.iter()).all(|(a, b)| check(a, b))
}

fn check_impl_head(i0: &ImplHead, i1: &ImplHead) -> bool {
    (i0.trait_name == i1.trait_name)
        && (i0.params.len() == i1.params.len())
        && i0.params.iter().zip(i1.params.iter()).all(|(a, b)| a == b)
        && (i0.constraints.len() == i1.constraints.len())
        && i0
            .constraints
            .iter()
            .zip(i1.constraints.iter())
            .all(|((a, ta), (b, tb))| a == b && check_type(ta, tb))
        && (check_type(&i0.target, &i1.target))
}

macro_rules! dynamic_module {
    ($inner:expr) => {
        (random_fname(), module_sig(false), decorated($inner)).prop_map(
            |(name, sig, source)| {
                ExprKind::Module {
                    name: name.into(),
                    value: Arc::new(ModuleKind::Dynamic {
                        sig,
                        source: Arc::new(source),
                    }),
                }
                .to_expr_nopos()
            },
        )
    };
}

fn module() -> impl Strategy<Value = Expr> {
    (random_fname()).prop_map(|name| {
        ExprKind::Module {
            name: name.into(),
            value: Arc::new(ModuleKind::Unresolved { from_interface: false }),
        }
        .to_expr_nopos()
    })
}

/// The precedence of a binary-operator expression (higher binds tighter);
/// `None` otherwise.
fn binop_precedence(e: &ExprKind) -> Option<u8> {
    match e {
        ExprKind::BinOp { op, .. } => Some(op.precedence()),
        _ => None,
    }
}

/// Prefix-unary operators bind tighter than every binary operator.
const UNARY_PREC: u8 = 255;

fn paren(child: Expr) -> Expr {
    ExprKind::ExplicitParens(Arc::new(child)).to_expr_nopos()
}

/// Children that need parens regardless of position: a statement form
/// (`let`, a declaration, `catch`, a connect). `None` defers to
/// binary-operator precedence and, for a lambda, to the position.
fn loose_needs_parens(child: &ExprKind) -> Option<bool> {
    match child {
        ExprKind::Connect { .. }
        | ExprKind::Bind(_)
        | ExprKind::Use { .. }
        | ExprKind::TypeDef(_)
        | ExprKind::Module { .. }
        | ExprKind::Trait(_)
        | ExprKind::Impl(_)
        | ExprKind::Catch(_)
        | ExprKind::TryWith(_) => Some(true),
        _ => None,
    }
}

/// Whether `e` reads ending in a bare lambda, whose body takes whatever
/// follows: a lambda, or an operator whose last operand is one.
fn trails_lambda(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Lambda(_) => true,
        ExprKind::BinOp { rhs: x, .. } | ExprKind::ByRef(_, x) => trails_lambda(x),
        _ => false,
    }
}

/// Parenthesize a left child of lower precedence than the parent, or one
/// ending in a lambda, which something follows.
fn maybe_paren_lhs(child: Expr, parent_prec: u8) -> Expr {
    let needs = loose_needs_parens(&child.kind).unwrap_or_else(|| {
        binop_precedence(&child.kind).is_some_and(|p| p < parent_prec)
            || trails_lambda(&child)
    });
    if needs { paren(child) } else { child }
}

/// Parenthesize a right child of lower or equal precedence than the parent;
/// all operators are left-associative. A lambda may stand bare: it is the
/// operator's last operand.
fn maybe_paren_rhs(child: Expr, parent_prec: u8) -> Expr {
    let needs = loose_needs_parens(&child.kind).unwrap_or_else(|| {
        binop_precedence(&child.kind).is_some_and(|p| p <= parent_prec)
    });
    if needs { paren(child) } else { child }
}

/// Parenthesize the operand of `?` or `$` where the suffix would bind
/// tighter: an operator, a prefix form or a lambda.
fn maybe_paren_suffixed(child: Expr) -> Expr {
    use ExprKind::*;
    let needs = loose_needs_parens(&child.kind).unwrap_or(matches!(
        child.kind,
        BinOp { .. } | Not { .. } | Neg(_) | Deref(_) | ByRef(..) | Lambda(_)
    ));
    if needs { paren(child) } else { child }
}

/// `e` with the written parens around operator expressions, and around a
/// lambda an operator takes, taken out: the trees the compiler builds
/// without them (error messages, --expand, hover). A declaration as an
/// operand is written only in parens, so those stay.
fn strip_parens(e: &Expr) -> Expr {
    use ExprKind::*;
    let bare = |p: &Expr, lambda: bool| match &p.kind {
        ExplicitParens(inner) if p.dec.is_none() && inner.dec.is_none() => {
            matches!(
                inner.kind,
                BinOp { .. }
                    | Not { .. }
                    | Neg(_)
                    | Deref(_)
                    | ByRef(..)
                    | Qop { .. }
                    | OrNever(_)
            ) || (lambda && matches!(inner.kind, Lambda(_)))
        }
        _ => false,
    };
    let operator = matches!(
        e.kind,
        BinOp { .. }
            | Not { .. }
            | Neg(_)
            | Deref(_)
            | ByRef(..)
            | Qop { .. }
            | OrNever(_)
    );
    match &e.kind {
        ExplicitParens(inner) if bare(e, false) => strip_parens(inner),
        _ => e.map_children(&mut |c| match &c.kind {
            ExplicitParens(inner) if operator && bare(c, true) => strip_parens(inner),
            _ => strip_parens(c),
        }),
    }
}

/// Add the ExplicitParens a generated tree needs to reparse with the same
/// shape.
fn add_parens(mut e: Expr) -> Expr {
    if let ExprKind::BinOp { op, lhs, rhs } = &e.kind {
        let (op, prec) = (*op, op.precedence());
        let lhs = maybe_paren_lhs(add_parens((**lhs).clone()), prec);
        let rhs = maybe_paren_rhs(add_parens((**rhs).clone()), prec);
        let kind = ExprKind::BinOp { op, lhs: Arc::new(lhs), rhs: Arc::new(rhs) };
        return e.with_kind(kind);
    }
    let kind = match std::mem::replace(&mut e.kind, ExprKind::NoOp) {
        ExprKind::Not { expr } => ExprKind::Not {
            expr: Arc::new(maybe_paren_lhs(Arc::unwrap_or_clone(expr), UNARY_PREC)),
        },
        ExprKind::Deref(e) => ExprKind::Deref(Arc::new(maybe_paren_lhs(
            Arc::unwrap_or_clone(e),
            UNARY_PREC,
        ))),
        ExprKind::ByRef(m, e) => ExprKind::ByRef(
            m,
            Arc::new(maybe_paren_lhs(Arc::unwrap_or_clone(e), UNARY_PREC)),
        ),
        ExprKind::Neg(e) => {
            ExprKind::Neg(Arc::new(maybe_paren_lhs(Arc::unwrap_or_clone(e), UNARY_PREC)))
        }
        ExprKind::Qop { written, arg } => ExprKind::Qop {
            written,
            arg: Arc::new(maybe_paren_suffixed(Arc::unwrap_or_clone(arg))),
        },
        ExprKind::OrNever(e) => {
            ExprKind::OrNever(Arc::new(maybe_paren_suffixed(Arc::unwrap_or_clone(e))))
        }
        other => other,
    };
    Expr {
        kind,
        id: e.id,
        ori: e.ori.clone(),
        pos: e.pos,
        dec: e.dec.take(),
        str_form: e.str_form,
        radix: e.radix,
        end: e.end,
    }
}

fn arithexpr() -> impl Strategy<Value = Expr> {
    let leaf = prop_oneof![
        4 => constant(),
        4 => reference(),
        1 => lambda!(prop_oneof![constant(), reference()]),
    ];
    leaf.prop_recursive(5, 20, 10, |inner| {
        prop_oneof![
            1 => select!(inner.clone().prop_map(add_parens)),
            1 => do_block!(inner.clone().prop_map(add_parens)),
            1 => any!(inner.clone().prop_map(add_parens)),
            1 => apply!(inner.clone().prop_map(add_parens)),
            1 => typecast!(inner.clone().prop_map(add_parens)),
            1 => never!(inner.clone().prop_map(add_parens)),
            1 => arrayref!(inner.clone().prop_map(add_parens)),
            1 => arrayslice!(inner.clone().prop_map(add_parens)),
            1 => structref!(inner.clone().prop_map(add_parens)),
            1 => tupleref!(inner.clone().prop_map(add_parens)),
            1 => mapref!(inner.clone().prop_map(add_parens)),
            1 => tuple!(inner.clone().prop_map(add_parens)),
            1 => structure!(inner.clone().prop_map(add_parens)),
            1 => structwith!(inner.clone().prop_map(add_parens)),
            1 => variant!(inner.clone().prop_map(add_parens)),
            1 => construct!(inner.clone().prop_map(add_parens)),
            1 => byref!(inner.clone().prop_map(add_parens)),
            1 => deref!(inner.clone().prop_map(add_parens)),
            1 => neg!(inner.clone().prop_map(add_parens)),
            1 => (inner.clone().prop_map(add_parens), any::<bool>()).prop_map(|(e, qop)| {
                let arg = Arc::new(e);
                let kind = match qop {
                    true => ExprKind::Qop { written: None, arg },
                    false => ExprKind::OrNever(arg),
                };
                add_parens(kind.to_expr_nopos())
            }),
            20 => (
                sample::select(&BinOp::ALL[..]),
                inner.clone().prop_map(add_parens),
                inner.clone().prop_map(add_parens),
            )
                .prop_map(|(op, l, r)| {
                    ExprKind::BinOp { op, lhs: Arc::new(l), rhs: Arc::new(r) }.to_expr_nopos()
                }),
            1 => inner
                .clone()
                .prop_map(add_parens)
                .prop_map(|e0| ExprKind::Not { expr: Arc::new(e0) }.to_expr_nopos()),
        ]
    })
    .prop_map(add_parens)
}

fn expr() -> impl Strategy<Value = Expr> {
    decorated(undecorated_expr())
}

fn undecorated_expr() -> impl Strategy<Value = Expr> {
    let leaf = prop_oneof![
        constant(),
        reference(),
        usestmt(),
        typedef(),
        module(),
        trait_decl!(constant(), Just(None)),
        impl_decl!(constant())
    ];
    leaf.prop_recursive(5, 100, 25, |inner| {
        prop_oneof![
            dynamic_module!(inner.clone()),
            arrayref!(inner.clone()),
            arrayslice!(inner.clone()),
            mapref!(inner.clone()),
            qop!(inner.clone()),
            arithexpr(),
            byref!(inner.clone()),
            deref!(inner.clone()),
            structref!(inner.clone()),
            tupleref!(inner.clone()),
            any!(inner.clone()),
            await_expr!(inner.clone()),
            apply!(inner.clone()),
            typecast!(inner.clone()),
            never!(inner.clone()),
            do_block!(inner.clone()),
            interpolation(inner.clone()),
            (
                prop_oneof![
                    bare_trigger().prop_map(|e| SeqTrigger::Expr(Arc::new(e))),
                    (
                        bound_trigger(),
                        any::<bool>(),
                        structure_pattern_no_or(),
                        option::of(typexp()),
                    )
                        .prop_map(
                            |(value, mutable, pattern, typ)| {
                                SeqTrigger::Bind(Arc::new(BindExpr {
                                    rec: false,
                                    mutable,
                                    pattern,
                                    typ,
                                    value,
                                }))
                            }
                        ),
                ],
                collection::vec(decorated(seq_item!(inner.clone())), 1..5),
                trailers(),
                any::<bool>(),
            )
                .prop_map(|(clock, mut body, trailers, fresh)| {
                    trailers.on(body.iter_mut());
                    ExprKind::Seq(Arc::new(SeqExpr {
                        kind: if fresh { SeqKind::Fresh } else { SeqKind::On },
                        trigger: Some(clock),
                        abort: None,
                        body: Arc::from(body),
                    }))
                    .to_expr_nopos()
                }),
            (
                any::<bool>(),
                option::of(prop_oneof![
                    bare_trigger().prop_map(|e| SeqTrigger::Expr(Arc::new(e))),
                    (
                        bound_trigger(),
                        any::<bool>(),
                        structure_pattern_no_or(),
                        option::of(typexp()),
                    )
                        .prop_map(
                            |(value, mutable, pattern, typ)| {
                                SeqTrigger::Bind(Arc::new(BindExpr {
                                    rec: false,
                                    mutable,
                                    pattern,
                                    typ,
                                    value,
                                }))
                            }
                        ),
                ]),
                option::of(decorated(inner.clone())),
                option::of(decorated(inner.clone())),
                collection::vec(decorated(seq_item!(inner.clone())), 1..5),
                trailers(),
            )
                .prop_map(
                    |(queued, trigger, abort, flush, mut body, trailers)| {
                        trailers.on(body.iter_mut());
                        ExprKind::Seq(Arc::new(SeqExpr {
                            kind: if queued {
                                SeqKind::Queued { flush: flush.map(Arc::new) }
                            } else {
                                SeqKind::Plain
                            },
                            trigger,
                            abort: abort.map(Arc::new),
                            body: Arc::from(body),
                        }))
                        .to_expr_nopos()
                    }
                ),
            lambda!(inner.clone()),
            bind!(inner.clone()),
            connect!(inner.clone()),
            select!(inner.clone()),
            array!(inner.clone()),
            list_lit!(inner.clone()),
            map!(inner.clone()),
            tuple!(inner.clone()),
            variant!(inner.clone()),
            construct!(inner.clone()),
            structure!(inner.clone()),
            structwith!(inner.clone()),
        ]
    })
}

/// Types equal as values and as written: Type's equality calls any two
/// open cells equal, so the names and bounds are compared by the
/// canonical text. A written type's variable is its name, so each side's
/// same-named cells are one first.
fn check_type(t0: &Type, t1: &Type) -> bool {
    let t0 = t0.normalize();
    let t1 = t1.normalize();
    t0 == t1 && t0.to_string() == t1.to_string()
}

fn check_type_opt(t0: &Option<Type>, t1: &Option<Type>) -> bool {
    match (t0, t1) {
        (Some(t0), Some(t1)) => check_type(&t0, &t1),
        (None, None) => true,
        (_, _) => false,
    }
}

fn check_structure_pattern(pat0: &StructurePattern, pat1: &StructurePattern) -> bool {
    match (pat0, pat1) {
        (StructurePattern::Bind(n0), StructurePattern::Bind(n1)) => n0 == n1,
        (StructurePattern::Ignore, StructurePattern::Ignore) => true,
        (
            StructurePattern::Literal { all: a0, value: v0, form: _ },
            StructurePattern::Literal { all: a1, value: v1, form: _ },
        ) => a0 == a1 && v0 == v1,
        (
            StructurePattern::Slice { list: l0, all: a0, binds: p0 },
            StructurePattern::Slice { list: l1, all: a1, binds: p1 },
        ) => {
            l0 == l1
                && a0 == a1
                && p0.len() == p1.len()
                && p0
                    .iter()
                    .zip(p1.iter())
                    .all(|(p0, p1)| check_structure_pattern(p0, p1))
        }
        (
            StructurePattern::SlicePrefix { list: l0, all: a0, prefix: p0, tail: t0 },
            StructurePattern::SlicePrefix { list: l1, all: a1, prefix: p1, tail: t1 },
        ) => {
            l0 == l1
                && a0 == a1
                && t0 == t1
                && p0.len() == p1.len()
                && p0
                    .iter()
                    .zip(p1.iter())
                    .all(|(p0, p1)| check_structure_pattern(p0, p1))
        }
        (
            StructurePattern::SliceSuffix { all: a0, head: h0, suffix: p0 },
            StructurePattern::SliceSuffix { all: a1, head: h1, suffix: p1 },
        ) => {
            a0 == a1
                && h0 == h1
                && p0.len() == p1.len()
                && p0
                    .iter()
                    .zip(p1.iter())
                    .all(|(p0, p1)| check_structure_pattern(p0, p1))
        }
        (
            StructurePattern::Tuple { all: a0, binds: p0 },
            StructurePattern::Tuple { all: a1, binds: p1 },
        ) => {
            a0 == a1
                && p0.len() == p1.len()
                && p0
                    .iter()
                    .zip(p1.iter())
                    .all(|(p0, p1)| check_structure_pattern(p0, p1))
        }
        (StructurePattern::Or(p0), StructurePattern::Or(p1)) => {
            p0.len() == p1.len()
                && p0
                    .iter()
                    .zip(p1.iter())
                    .all(|(p0, p1)| check_structure_pattern(p0, p1))
        }
        (
            StructurePattern::Abstract { all: a0, name: n0, bind: b0, .. },
            StructurePattern::Abstract { all: a1, name: n1, bind: b1, .. },
        ) => a0 == a1 && n0 == n1 && check_structure_pattern(b0, b1),
        (
            StructurePattern::Variant { all: a0, tag: t0, binds: p0 },
            StructurePattern::Variant { all: a1, tag: t1, binds: p1 },
        ) => {
            a0 == a1
                && t0 == t1
                && p0.len() == p1.len()
                && p0
                    .iter()
                    .zip(p1.iter())
                    .all(|(p0, p1)| check_structure_pattern(p0, p1))
        }
        (
            StructurePattern::Struct { exhaustive: e0, all: a0, binds: p0 },
            StructurePattern::Struct { exhaustive: e1, all: a1, binds: p1 },
        ) => {
            e0 == e1
                && a0 == a1
                && p0.len() == p1.len()
                && p0.iter().zip(p1.iter()).all(|((f0, p0, _), (f1, p1, _))| {
                    f0 == f1 && check_structure_pattern(p0, p1)
                })
        }
        (_, _) => false,
    }
}

fn check_pattern(pat0: &Pattern, pat1: &Pattern) -> bool {
    (check_type_opt(&pat0.type_predicate, &pat1.type_predicate))
        && check_structure_pattern(&pat0.structure_predicate, &pat1.structure_predicate)
        && (match (&pat0.guard, &pat1.guard) {
            (Some(g0), Some(g1)) => check(g0, g1),
            (None, None) => true,
            (_, _) => false,
        })
}

fn check_args(args0: &[Arg], args1: &[Arg]) -> bool {
    args0.len() == args1.len()
        && args0.iter().zip(args1.iter()).fold(true, |r, (a0, a1)| {
            r && (check_structure_pattern(&a0.pattern, &a1.pattern))
                && (check_type_opt(&a0.constraint, &a1.constraint))
                && (match (&a0.kind, &a1.kind) {
                    (ArgKind::Positional, ArgKind::Positional)
                    | (ArgKind::Labeled, ArgKind::Labeled) => true,
                    (ArgKind::Defaulted(d0), ArgKind::Defaulted(d1)) => check(d0, d1),
                    (_, _) => false,
                })
        })
}

fn check_opt(s0: &Option<Arc<Expr>>, s1: &Option<Arc<Expr>>) -> bool {
    match (s0, s1) {
        (None, None) => true,
        (Some(_), None) | (None, Some(_)) => false,
        (Some(e0), Some(e1)) => check(e0, e1),
    }
}

/// A type definition's comments, each field's and member's that has any,
/// in canonical order.
fn type_notes(td: &TypeDefExpr) -> Vec<String> {
    let mut out = vec![];
    if let TypeDefBody::Alias(t) | TypeDefBody::Abstract(Some(t)) = &td.body {
        td.notes.each_in(t, &mut |n| {
            if let Some(n) = n {
                let (above, eol) = (n.comments.above.lines(), n.comments.eol.text());
                out.push(format!("{above:?} {eol:?} {:?}", n.below.lines()))
            }
        })
    }
    out
}

fn check_typedef(td0: &TypeDefExpr, td1: &TypeDefExpr) -> bool {
    let TypeDefExpr { name: name0, params: p0, body: body0, notes: _ } = td0;
    let TypeDefExpr { name: name1, params: p1, body: body1, notes: _ } = td1;
    type_notes(td0) == type_notes(td1)
        && (name0 == name1)
        && (p0.len() == p1.len()
            && p0.iter().zip(p1.iter()).all(|((t0, c0), (t1, c1))| {
                t0 == t1
                    && match (c0.as_ref(), c1.as_ref()) {
                        (Some(c0), Some(c1)) => check_type(c0, c1),
                        (None, None) => true,
                        _ => false,
                    }
            }))
        && (match (body0, body1) {
            (TypeDefBody::Alias(t0), TypeDefBody::Alias(t1)) => check_type(t0, t1),
            (TypeDefBody::Abstract(Some(t0)), TypeDefBody::Abstract(Some(t1))) => {
                check_type(t0, t1)
            }
            (TypeDefBody::Abstract(None), TypeDefBody::Abstract(None)) => true,
            _ => false,
        })
}

fn check_module_sig(sig0: &Sig, sig1: &Sig) -> bool {
    let (s0, s1) = (&sig0.items[..], &sig1.items[..]);
    sig0.below.lines() == sig1.below.lines()
        && s0.len() == s1.len()
        && s0.iter().zip(s1.iter()).all(|(s0, s1)| {
            s0.comments.lines() == s1.comments.lines() && s0.eol.text() == s1.eol.text()
        })
        && s0.iter().zip(s1.iter()).all(|(s0, s1)| match (s0, s1) {
            (
                SigItem {
                    kind: SigKind::Bind(BindSig { name: n0, typ: t0 }),
                    doc: d0,
                    ..
                },
                SigItem {
                    kind: SigKind::Bind(BindSig { name: n1, typ: t1 }),
                    doc: d1,
                    ..
                },
            ) => n0 == n1 && check_type(t0, t1) && d0 == d1,
            (
                SigItem { kind: SigKind::TypeDef(td0), doc: d0, .. },
                SigItem { kind: SigKind::TypeDef(td1), doc: d1, .. },
            ) => check_typedef(td0, td1) && d0 == d1,
            (
                SigItem {
                    kind: SigKind::Use { reexport: r0, names: path0 },
                    doc: d0,
                    ..
                },
                SigItem {
                    kind: SigKind::Use { reexport: r1, names: path1 },
                    doc: d1,
                    ..
                },
            ) => r0 == r1 && path0 == path1 && d0 == d1,
            (
                SigItem { kind: SigKind::Module(n0), doc: d0, .. },
                SigItem { kind: SigKind::Module(n1), doc: d1, .. },
            ) => n0 == n1 && d0 == d1,
            (
                SigItem { kind: SigKind::Trait(t0), doc: d0, .. },
                SigItem { kind: SigKind::Trait(t1), doc: d1, .. },
            ) => check_trait(t0, t1) && d0 == d1,
            (
                SigItem { kind: SigKind::Impl(i0), doc: d0, .. },
                SigItem { kind: SigKind::Impl(i1), doc: d1, .. },
            ) => check_impl_head(i0, i1) && d0 == d1,
            (_, _) => false,
        })
}

fn check_dec(d0: &Option<Arc<Decorations>>, d1: &Option<Arc<Decorations>>) -> bool {
    match (d0, d1) {
        (None, None) => true,
        (Some(d0), Some(d1)) => {
            (d0.comments == d1.comments)
                && (d0.eol == d1.eol)
                && (d0.below == d1.below)
                && check_attrs(&d0.attrs, &d1.attrs)
        }
        _ => false,
    }
}

/// Constants as a program sees them: the sign of a zero and a decimal's
/// scale count, and every NaN is one.
fn same_constant(v0: &Value, v1: &Value) -> bool {
    match (v0, v1) {
        (Value::F64(a), Value::F64(b)) => {
            a.to_bits() == b.to_bits() || (a.is_nan() && b.is_nan())
        }
        (Value::F32(a), Value::F32(b)) => {
            a.to_bits() == b.to_bits() || (a.is_nan() && b.is_nan())
        }
        (Value::Decimal(a), Value::Decimal(b)) => {
            a.mantissa() == b.mantissa() && a.scale() == b.scale()
        }
        (v0, v1) => v0 == v1,
    }
}

fn check(s0: &Expr, s1: &Expr) -> bool {
    if !check_dec(&s0.dec, &s1.dec) {
        return false;
    }
    if let (
        ExprKind::BinOp { op: o0, lhs: l0, rhs: r0 },
        ExprKind::BinOp { op: o1, lhs: l1, rhs: r1 },
    ) = (&s0.kind, &s1.kind)
    {
        return o0 == o1 && check(l0, l1) && check(r0, r1);
    }
    match (&s0.kind, &s1.kind) {
        (ExprKind::ExplicitParens(e0), ExprKind::ExplicitParens(e1)) => check(e0, e1),
        (ExprKind::Constant(v0), ExprKind::Constant(v1)) => same_constant(v0, v1),
        (ExprKind::Array { args: a0 }, ExprKind::Array { args: a1 })
        | (ExprKind::List { args: a0 }, ExprKind::List { args: a1 })
        | (ExprKind::Tuple { args: a0 }, ExprKind::Tuple { args: a1 }) => {
            a0.len() == a1.len() && a0.iter().zip(a1.iter()).all(|(e0, e1)| check(e0, e1))
        }
        (
            ExprKind::Construct { name: n0, arg: a0 },
            ExprKind::Construct { name: n1, arg: a1 },
        ) => n0 == n1 && check(a0, a1),
        (
            ExprKind::Variant { tag: t0, args: a0 },
            ExprKind::Variant { tag: t1, args: a1 },
        ) => {
            t0 == t1
                && a0.len() == a1.len()
                && a0.iter().zip(a1.iter()).all(|(e0, e1)| check(e0, e1))
        }
        (ExprKind::Map { args: a0 }, ExprKind::Map { args: a1 }) => {
            a0.len() == a1.len()
                && a0
                    .iter()
                    .zip(a1.iter())
                    .all(|((k0, v0), (k1, v1))| check(k0, k1) && check(v0, v1))
        }
        (
            ExprKind::MapRef { source: s0, key: k0 },
            ExprKind::MapRef { source: s1, key: k1 },
        ) => check(s0, s1) && check(k0, k1),
        (
            ExprKind::Struct(StructExpr { args: a0 }),
            ExprKind::Struct(StructExpr { args: a1 }),
        ) => {
            a0.len() == a1.len()
                && a0
                    .iter()
                    .zip(a1.iter())
                    .all(|((n0, e0), (n1, e1))| n0 == n1 && check(e0, e1))
        }
        (
            ExprKind::StructWith(StructWithExpr { source: s0, replace: r0 }),
            ExprKind::StructWith(StructWithExpr { source: s1, replace: r1 }),
        ) => {
            check(s0, s1)
                && r0.len() == r1.len()
                && r0
                    .iter()
                    .zip(r1.iter())
                    .all(|((n0, e0), (n1, e1))| n0 == n1 && check(e0, e1))
        }
        (
            ExprKind::ArrayRef { source: s0, i: i0 },
            ExprKind::ArrayRef { source: s1, i: i1 },
        ) => check(s0, s1) && check(i0, i1),
        (
            ExprKind::ArraySlice { source: s0, start: st0, end: e0 },
            ExprKind::ArraySlice { source: s1, start: st1, end: e1 },
        ) => check(s0, s1) && check_opt(st0, st1) && check_opt(e0, e1),
        (
            ExprKind::TupleRef { source: s0, field: f0 },
            ExprKind::TupleRef { source: s1, field: f1 },
        ) => check(s0, s1) && f0 == f1,
        (
            ExprKind::StructRef { source: s0, field: f0 },
            ExprKind::StructRef { source: s1, field: f1 },
        ) => check(s0, s1) && f0 == f1,
        (
            ExprKind::StringInterpolate { args: a0 },
            ExprKind::StringInterpolate { args: a1 },
        ) => {
            a0.len() == a1.len() && a0.iter().zip(a1.iter()).all(|(s0, s1)| check(s0, s1))
        }
        (
            ExprKind::Apply(ApplyExpr { args: srs0, function: f0 }),
            ExprKind::Apply(ApplyExpr { args: srs1, function: f1 }),
        ) if check(f0, f1) && srs0.len() == srs1.len() => srs0
            .iter()
            .zip(srs1.iter())
            .fold(true, |r, ((n0, s0), (n1, s1))| r && n0 == n1 && check(s0, s1)),
        (ExprKind::Not { expr: expr0 }, ExprKind::Not { expr: expr1 }) => {
            check(expr0, expr1)
        }
        (
            ExprKind::Module { name: name0, value: v0 },
            ExprKind::Module { name: name1, value: v1 },
        ) if let (
            ModuleKind::Unresolved { from_interface: fi0 },
            ModuleKind::Unresolved { from_interface: fi1 },
        ) = (&**v0, &**v1) =>
        {
            (name0 == name1) && fi0 == fi1
        }
        (
            ExprKind::Module { name: name0, value: v0 },
            ExprKind::Module { name: name1, value: v1 },
        ) if let (
            ModuleKind::Dynamic { sig: si0, source: sr0 },
            ModuleKind::Dynamic { sig: si1, source: sr1 },
        ) = (&**v0, &**v1) =>
        {
            (name0 == name1) && (check_module_sig(si0, si1)) && (check(sr0, sr1))
        }
        (ExprKind::Block { exprs: exprs0 }, ExprKind::Block { exprs: exprs1 }) => {
            exprs0.len() == exprs1.len()
                && exprs0.iter().zip(exprs1.iter()).all(|(v0, v1)| check(v0, v1))
        }
        (
            ExprKind::Use { reexport: r0, names: names0 },
            ExprKind::Use { reexport: r1, names: names1 },
        ) => r0 == r1 && names0 == names1,
        (ExprKind::Bind(b0), ExprKind::Bind(b1)) => {
            let BindExpr { rec: r0, mutable: m0, pattern: p0, value: value0, typ: typ0 } =
                &**b0;
            let BindExpr { rec: r1, mutable: m1, pattern: p1, value: value1, typ: typ1 } =
                &**b1;

            (r0 == r1)
                && (m0 == m1)
                && (check_structure_pattern(p0, p1))
                && (check_type_opt(typ0, typ1))
                && (check(value0, value1))
        }
        (
            ExprKind::Connect { name: name0, value: value0, deref: d0, .. },
            ExprKind::Connect { name: name1, value: value1, deref: d1, .. },
        ) => (d0 == d1) && (name0 == name1) && (check(value0, value1)),
        (ExprKind::Qop { arg: e0, .. }, ExprKind::Qop { arg: e1, .. }) => check(e0, e1),
        (ExprKind::OrNever(e0), ExprKind::OrNever(e1)) => check(e0, e1),
        (ExprKind::Catch(c0), ExprKind::Catch(c1)) => {
            let CatchExpr { bind: b0, constraint: c0, handler: h0, role: r0 } = &**c0;
            let CatchExpr { bind: b1, constraint: c1, handler: h1, role: r1 } = &**c1;
            b0 == b1
                && check_type_opt(c0, c1)
                && check(h0, h1)
                && match (r0, r1) {
                    (CatchRole::User, CatchRole::User) => true,
                    (
                        CatchRole::Machine { action: a0, manual: m0, pc: p0, clock: k0 },
                        CatchRole::Machine { action: a1, manual: m1, pc: p1, clock: k1 },
                    ) => {
                        p0 == p1
                            && k0 == k1
                            && check(a0, a1)
                            && match (m0, m1) {
                                (None, None) => true,
                                (Some(m0), Some(m1)) => check(m0, m1),
                                _ => false,
                            }
                    }
                    (
                        CatchRole::Try { action: a0, capture: s0 },
                        CatchRole::Try { action: a1, capture: s1 },
                    ) => s0 == s1 && check(a0, a1),
                    _ => false,
                }
        }
        (ExprKind::Ref { name: name0 }, ExprKind::Ref { name: name1 }) => name0 == name1,
        (ExprKind::Lambda(l0), ExprKind::Lambda(l1)) => {
            let LambdaExpr {
                vargs_comments: _,
                below: _,
                args: args0,
                vargs: vargs0,
                rtype: rtype0,
                constraints: constraints0,
                throws: throws0,
                body: body0,
            } = &**l0;
            let LambdaExpr {
                vargs_comments: _,
                below: _,
                args: args1,
                vargs: vargs1,
                rtype: rtype1,
                constraints: constraints1,
                throws: throws1,
                body: body1,
            } = &**l1;
            check_args(args0, args1)
                && (match (vargs0, vargs1) {
                    (Some(t0), Some(t1)) => check_type_opt(t0, t1),
                    (None, None) => true,
                    _ => false,
                })
                && check_type_opt(rtype0, rtype1)
                && constraints0.len() == constraints1.len()
                && constraints0
                    .iter()
                    .zip(constraints1.iter())
                    .all(|((tv0, tc0), (tv1, tc1))| tv0 == tv1 && check_type(tc0, tc1))
                && check_type_opt(throws0, throws1)
                && match (body0, body1) {
                    (LambdaBody::Expr(b0), LambdaBody::Expr(b1)) => check(b0, b1),
                    (LambdaBody::Builtin(b0), LambdaBody::Builtin(b1)) => b0 == b1,
                    _ => false,
                }
        }
        (
            ExprKind::Select(SelectExpr { arg: arg0, arms: arms0 }),
            ExprKind::Select(SelectExpr { arg: arg1, arms: arms1 }),
        ) => {
            (check(arg0, arg1))
                && (arms0.len() == arms1.len())
                && (arms0.iter().zip(arms1.iter()).all(|((pat0, b0), (pat1, b1))| {
                    check(b0, b1) && (check_pattern(pat0, pat1))
                }))
        }
        (ExprKind::TypeDef(td0), ExprKind::TypeDef(td1)) => check_typedef(td0, td1),
        (ExprKind::Trait(t0), ExprKind::Trait(t1)) => check_trait(t0, t1),
        (ExprKind::Impl(i0), ExprKind::Impl(i1)) => check_impl(i0, i1),
        (
            ExprKind::TypeCast { expr: expr0, typ: typ0 },
            ExprKind::TypeCast { expr: expr1, typ: typ1 },
        ) => (check(expr0, expr1)) && (check_type(&typ0, &typ1)),
        (
            ExprKind::Never { typ: typ0, args: a0 },
            ExprKind::Never { typ: typ1, args: a1 },
        ) => {
            let typ = match (typ0, typ1) {
                (None, None) => true,
                (Some(t0), Some(t1)) => check_type(t0, t1),
                _ => false,
            };
            typ && a0.len() == a1.len()
                && a0.iter().zip(a1.iter()).all(|(a0, a1)| check(a0, a1))
        }
        (ExprKind::Any { args: a0 }, ExprKind::Any { args: a1 }) => {
            a0.len() == a1.len() && a0.iter().zip(a1.iter()).all(|(a0, a1)| check(a0, a1))
        }
        (ExprKind::ByRef(m0, e0), ExprKind::ByRef(m1, e1)) => m0 == m1 && check(e0, e1),
        (ExprKind::Deref(e0), ExprKind::Deref(e1)) => check(e0, e1),
        (ExprKind::Neg(e0), ExprKind::Neg(e1)) => check(e0, e1),
        (ExprKind::NoOp, ExprKind::NoOp) => true,
        (ExprKind::Seq(s0), ExprKind::Seq(s1)) => {
            let SeqExpr { kind: k0, trigger: t0, abort: a0, body: b0 } = &**s0;
            let SeqExpr { kind: k1, trigger: t1, abort: a1, body: b1 } = &**s1;
            let clause = |a: Option<&Arc<Expr>>, b: Option<&Arc<Expr>>| match (a, b) {
                (None, None) => true,
                (Some(a), Some(b)) => check(a, b),
                _ => false,
            };
            let trig = match (t0, t1) {
                (None, None) => true,
                (Some(SeqTrigger::Expr(a)), Some(SeqTrigger::Expr(b))) => check(a, b),
                // CR gemini for gemini: [test-gap/low] `check` compares
                // `b0.rec == b1.rec` on `SeqTrigger::Bind` but omits
                // `b0.mutable == b1.mutable`, so a parser/printer regression
                // dropping `mut` on `seq`/`seqq`/`on`/`fresh` triggers would
                // silently pass the proptest round-trip. (lm-12)
                (Some(SeqTrigger::Bind(b0)), Some(SeqTrigger::Bind(b1))) => {
                    b0.rec == b1.rec
                        && check_structure_pattern(&b0.pattern, &b1.pattern)
                        && check_type_opt(&b0.typ, &b1.typ)
                        && check(&b0.value, &b1.value)
                }
                _ => false,
            };
            k0.keyword() == k1.keyword()
                && trig
                && clause(a0.as_ref(), a1.as_ref())
                && clause(k0.flush(), k1.flush())
                && b0.len() == b1.len()
                && b0.iter().zip(b1.iter()).all(|(a, b)| check(a, b))
        }
        (ExprKind::Until(a), ExprKind::Until(b))
        | (ExprKind::Live(a), ExprKind::Live(b))
        | (ExprKind::Await(a), ExprKind::Await(b)) => check(a, b),
        (ExprKind::TryWith(a), ExprKind::TryWith(b)) => {
            a.bind == b.bind
                && check_type_opt(&a.constraint, &b.constraint)
                && a.body.len() == b.body.len()
                && a.body.iter().zip(b.body.iter()).all(|(x, y)| check(x, y))
                && a.handler.len() == b.handler.len()
                && a.handler.iter().zip(b.handler.iter()).all(|(x, y)| check(x, y))
        }
        (_, _) => false,
    }
}

/// Whether `a` and `b` stand at the same positions, node for node.
fn same_positions(a: &Expr, b: &Expr) -> bool {
    let children = |e: &Expr| {
        let mut acc: Vec<Expr> = vec![];
        e.for_each_child(&mut |c| acc.push(c.clone()));
        acc
    };
    let (ac, bc) = (children(a), children(b));
    a.pos == b.pos
        && ac.len() == bc.len()
        && ac.iter().zip(bc.iter()).all(|(a, b)| same_positions(a, b))
}

/// An operand that ends in a lambda prints in parens wherever something
/// would follow it, and a lambda under `?`, `$` or a prefix operator, or a
/// `&` of one under any prefix operator, in parens, so each reads back as
/// itself, flat and laid out.
#[test]
fn operands_ending_in_a_lambda_print_in_parens() {
    let e = |kind: ExprKind| kind.to_expr_nopos();
    let lambda = || parse_one("|x| x").unwrap();
    let r = |n: &str| e(ExprKind::Ref { name: ModPath::from([n]) });
    let bin = |lhs: Expr, rhs: Expr| {
        e(ExprKind::BinOp { op: BinOp::Add, lhs: Arc::new(lhs), rhs: Arc::new(rhs) })
    };
    let by_ref = |m: Mutability| e(ExprKind::ByRef(m, Arc::new(lambda())));
    for tree in [
        bin(bin(r("a"), lambda()), r("b")),
        bin(lambda(), r("b")),
        e(ExprKind::Qop { written: None, arg: Arc::new(lambda()) }),
        e(ExprKind::OrNever(Arc::new(lambda()))),
        e(ExprKind::Neg(Arc::new(lambda()))),
        e(ExprKind::Not { expr: Arc::new(lambda()) }),
        e(ExprKind::Deref(Arc::new(lambda()))),
        e(ExprKind::ByRef(Mutability::Shared, Arc::new(lambda()))),
        bin(e(ExprKind::ByRef(Mutability::Shared, Arc::new(lambda()))), r("b")),
        e(ExprKind::Deref(Arc::new(by_ref(Mutability::Shared)))),
        e(ExprKind::Not { expr: Arc::new(by_ref(Mutability::Mut)) }),
        e(ExprKind::Neg(Arc::new(by_ref(Mutability::Shared)))),
        e(ExprKind::ByRef(Mutability::Shared, Arc::new(by_ref(Mutability::Mut)))),
    ] {
        for printed in [tree.to_string(), tree.to_string_pretty(0).to_string()] {
            let read = parse_one(&printed).unwrap_or_else(|e| panic!("{printed}: {e}"));
            assert!(check(&tree, &strip_parens(&read)), "{printed}\n{tree:?}\n{read:?}");
        }
    }
}

/// A decoration anywhere below a node makes it unprintable flat, so the
/// pretty round trip runs flat layouts only over trees with none: the
/// generator makes enough of those.
#[test]
fn generated_trees_are_often_undecorated() {
    use proptest::{strategy::ValueTree, test_runner::TestRunner};
    let (strategy, mut runner) = (expr(), TestRunner::deterministic());
    let bare = (0..400)
        .filter(|_| {
            let e = strategy.new_tree(&mut runner).expect("a tree").current();
            format_with_flags(PrintFlag::AsWritten, || !print::decorated(&e))
        })
        .count();
    assert!(bare >= 120, "{bare} of 400 trees undecorated");
}

/// The package codec hands back the parsed tree as it prints, and at its
/// positions; a decoded type's same-named variables are the typechecker's to
/// alias.
fn pack_round_trip(s: &Expr) -> Result<(), TestCaseError> {
    use crate::expr::serialize::{pack_module, unpack_module};
    let st = format_with_flags(PrintFlag::AsWritten, || s.to_string_pretty(80));
    let e = parse_one(st.as_str()).unwrap();
    let packed = pack_module(std::slice::from_ref(&e)).unwrap();
    let unpacked = unpack_module(&packed, Arc::new(Origin::unspecified(""))).unwrap();
    prop_assert_eq!(unpacked.len(), 1);
    let print = |e: &Expr| format_with_flags(BitFlags::empty(), || e.to_string());
    prop_assert_eq!(print(&e), print(&unpacked[0]));
    prop_assert_eq!(decorations_of(&e), decorations_of(&unpacked[0]), "{}", st);
    prop_assert!(same_positions(&e, &unpacked[0]), "{st}");
    Ok(())
}

// the cases split over four tests, so they run side by side
proptest! {
    #![proptest_config(ProptestConfig::with_cases(512))]

    #[test]
    fn pack_round_trip_0(s in expr()) {
        pack_round_trip(&s)?
    }

    #[test]
    fn pack_round_trip_1(s in expr()) {
        pack_round_trip(&s)?
    }

    #[test]
    fn pack_round_trip_2(s in expr()) {
        pack_round_trip(&s)?
    }

    #[test]
    fn pack_round_trip_3(s in expr()) {
        pack_round_trip(&s)?
    }
}

/// `s` printed at `width` parses back to itself, string forms included.
fn pp_round_trip(s: &Expr, width: usize) -> Result<(), TestCaseError> {
    let st = format_with_flags(PrintFlag::AsWritten, || s.to_string_pretty(width));
    let e = parse_one(st.as_str()).unwrap_or_else(|e| panic!("{e:#}\n{st}"));
    prop_assert!(check(s, &e), "width {width}\n{st}\n{s:?}\n{e:?}");
    prop_assert!(same_str_forms(s, &e), "width {width}\n{st}\n{s:?}\n{e:?}");
    Ok(())
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(2048))]

    #[test]
    fn expr_round_trip(s in expr()) {
        let s = untrailed(&s);
        let st = format_with_flags(PrintFlag::AsWritten, || s.to_string());
        let e = parse_one(st.as_str()).unwrap();
        prop_assert!(check(&s, &e), "{st}\n{s:?}\n{e:?}");
        prop_assert!(same_str_forms(&s, &e), "{st}\n{s:?}\n{e:?}")
    }

    /// The printer's own parenthesization: a tree with every written
    /// paren taken out prints with the parens it needs, so it reads back
    /// as itself, parens aside.
    #[test]
    fn printer_parenthesizes_unparenthesized_trees(s in expr()) {
        let s = strip_parens(&untrailed(&s));
        let st = format_with_flags(PrintFlag::AsWritten, || s.to_string());
        let e = strip_parens(&parse_one(st.as_str()).unwrap());
        prop_assert!(check(&s, &e), "{st}\n{s:?}\n{e:?}")
    }

    // every layout, each its own test: all broken, the usual width, and
    // anywhere between
    #[test]
    fn expr_pp_round_trip_broken(s in expr()) {
        pp_round_trip(&s, 0)?
    }

    #[test]
    fn expr_pp_round_trip_usual(s in expr()) {
        pp_round_trip(&s, 80)?
    }

    #[test]
    fn expr_pp_round_trip_any(s in expr(), width in 0usize..120) {
        pp_round_trip(&s, width)?
    }

    /// `map_children` rebuilds from exactly the children `for_each_child`
    /// visits, in the same order, at every node.
    #[test]
    fn children_agree(s in expr()) {
        let mut disagree = None;
        s.fold((), &mut |(), e| {
            let mut visited: Vec<ExprId> = vec![];
            e.for_each_child(&mut |c| visited.push(c.id));
            let mut mapped: Vec<ExprId> = vec![];
            e.map_children(&mut |c| {
                mapped.push(c.id);
                c.clone()
            });
            if visited != mapped && disagree.is_none() {
                disagree = Some(format!("{e:?}"))
            }
        });
        prop_assert!(disagree.is_none(), "{disagree:?}")
    }

    /// The package codec hands back an interface as it prints.
    #[test]
    fn sig_pack_round_trip(sig in module_sig(true)) {
        use crate::expr::serialize::{pack_sig, unpack_sig};
        let packed = pack_sig(&sig).unwrap();
        let unpacked = unpack_sig(&packed, Arc::new(Origin::unspecified(""))).unwrap();
        prop_assert_eq!(sig.to_string(), unpacked.to_string());
        prop_assert_eq!(sig_comments(&sig), sig_comments(&unpacked))
    }
}

/// Each node's decorations in preorder, with its trait methods' comments:
/// what a canonical print leaves out.
fn decorations_of(e: &Expr) -> Vec<String> {
    let mut out = vec![];
    e.fold((), &mut |(), e| {
        out.push(format!("{:?}", e.dec));
        match &e.kind {
            ExprKind::Trait(t) => out.extend(trait_comments(t)),
            ExprKind::Impl(im) => out.push(format!("{:?}", im.below.lines())),
            _ => (),
        }
    });
    out
}

/// A trait's comments in order: above and after each method, and below
/// the last.
fn trait_comments(t: &TraitExpr) -> impl Iterator<Item = String> + '_ {
    t.methods
        .iter()
        .map(|m| format!("{:?} {:?}", m.comments.lines(), m.eol.text()))
        .chain(iter::once(format!("{:?}", t.below.lines())))
}

/// The comments of an interface's items and trait methods, in order: what
/// a canonical print leaves out.
fn sig_comments(sig: &Sig) -> Vec<String> {
    let mut out = vec![];
    for si in sig.items.iter() {
        out.push(format!("{:?} {:?}", si.comments.lines(), si.eol.text()));
        if let SigKind::Trait(t) = &si.kind {
            out.extend(trait_comments(t))
        }
    }
    out.push(format!("{:?}", sig.below.lines()));
    out
}

mod tree_sitter_compat {
    use super::*;

    fn find_tree_error(node: tree_sitter::Node, source: &str) -> Option<String> {
        if node.is_error() {
            return Some(format!(
                "ERROR at {}:{}: {:?}",
                node.start_position().row,
                node.start_position().column,
                &source[node.byte_range()]
            ));
        }
        if node.is_missing() {
            return Some(format!(
                "MISSING {} at {}:{}",
                node.kind(),
                node.start_position().row,
                node.start_position().column
            ));
        }
        let mut cursor = node.walk();
        for child in node.children(&mut cursor) {
            if let Some(err) = find_tree_error(child, source) {
                return Some(err);
            }
        }
        None
    }

    /// A stale node name makes a whole editor query fail to compile.
    #[test]
    fn queries_compile() {
        const QUERIES: [(&str, &str); 3] = [
            (
                "highlights.scm",
                include_str!("../../../ide/tree-sitter-graphix/queries/highlights.scm"),
            ),
            (
                "locals.scm",
                include_str!("../../../ide/tree-sitter-graphix/queries/locals.scm"),
            ),
            (
                "indents.scm",
                include_str!("../../../ide/tree-sitter-graphix/queries/indents.scm"),
            ),
        ];
        let lang: tree_sitter::Language = tree_sitter_graphix::LANGUAGE.into();
        for (name, src) in QUERIES {
            if let Err(e) = tree_sitter::Query::new(&lang, src) {
                panic!("{name} does not compile against the grammar: {e}")
            }
        }
        // The emacs mode embeds its queries in elisp, so it rots separately.
        let el = include_str!("../../../ide/editors/emacs/graphix-mode.el");
        let queries = emacs_queries(el);
        assert!(queries.len() > 10, "found only {} emacs queries", queries.len());
        for (feature, src) in queries {
            if let Err(e) = tree_sitter::Query::new(&lang, &src) {
                panic!("graphix-mode.el: the {feature} query does not compile: {e}")
            }
        }
    }

    /// Zed builds the grammar at the commit its extension.toml pins and
    /// reads the queries from the checkout, so the pinned grammar must be
    /// this one. Skipped outside a git checkout and in a shallow clone that
    /// lacks the pinned commit.
    #[test]
    fn zed_grammar_rev_is_current() {
        let toml = include_str!("../../../ide/editors/zed/extension.toml");
        let rev = toml
            .lines()
            .find_map(|l| l.trim().strip_prefix("rev = \""))
            .and_then(|r| r.strip_suffix('"'))
            .expect("extension.toml pins a grammar rev");
        let root = concat!(env!("CARGO_MANIFEST_DIR"), "/..");
        for file in ["src/parser.c", "src/scanner.c"] {
            let path = format!("ide/tree-sitter-graphix/{file}");
            let Ok(out) = std::process::Command::new("git")
                .args(["-C", root, "show", &format!("{rev}:{path}")])
                .output()
            else {
                return;
            };
            if !out.status.success() {
                // outside a checkout, or in a shallow clone that lacks the
                // rev, there is nothing to compare against
                let shallow = std::process::Command::new("git")
                    .args(["-C", root, "rev-parse", "--is-shallow-repository"])
                    .output()
                    .is_ok_and(|o| o.stdout.starts_with(b"true"));
                let in_checkout = std::path::Path::new(root).join(".git").exists();
                assert!(
                    !in_checkout || shallow,
                    "the zed grammar rev {rev} has no {path}: {out:?}"
                );
                return;
            }
            let now = std::fs::read(format!("{root}/{path}")).unwrap();
            assert!(
                out.stdout == now,
                "ide/editors/zed/extension.toml pins {rev}, whose {file} differs from \
                 the checkout's: bump the rev to the latest commit that changed the grammar"
            );
        }
        let in_history = std::process::Command::new("git")
            .args(["-C", root, "merge-base", "--is-ancestor", rev, "HEAD"])
            .status()
            .is_ok_and(|s| s.success());
        assert!(
            in_history,
            "ide/editors/zed/extension.toml pins {rev}, which is not in this branch's \
             history (a rebase replaced it): pin the commit that replaced it"
        );
    }

    /// The tree-sitter queries embedded in the emacs mode: the form after
    /// each `:feature 'name` keyword, a quoted list or a string.
    fn emacs_queries(src: &str) -> Vec<(String, String)> {
        let mut res = vec![];
        let mut rest = src;
        while let Some(i) = rest.find(":feature '") {
            rest = &rest[i + ":feature '".len()..];
            let end = rest.find(|c: char| !c.is_alphanumeric() && c != '-').unwrap();
            let feature = rest[..end].to_string();
            rest = &rest[end..];
            loop {
                rest = rest.trim_start();
                if rest.starts_with(";;") {
                    rest = &rest[rest.find('\n').unwrap()..];
                } else {
                    break;
                }
            }
            let (body, len) = match rest.as_bytes()[0] {
                b'\'' => {
                    let (b, n) = balanced(&rest[1..]);
                    (b.to_string(), n + 1)
                }
                // an elisp string: `\"` and `\\` are escapes
                b'"' => {
                    let (mut body, mut chars) = (String::new(), rest[1..].char_indices());
                    let n = loop {
                        match chars.next().expect("an elisp string ends") {
                            (_, '\\') => body.extend(chars.next().map(|(_, c)| c)),
                            (i, '"') => break i,
                            (_, c) => body.push(c),
                        }
                    };
                    (body, n + 2)
                }
                c => panic!("{feature}: unexpected query form starting {:?}", c as char),
            };
            res.push((feature, body));
            rest = &rest[len..];
        }
        res
    }

    /// The text of the parenthesized form at the head of `s`, and how
    /// many bytes of `s` it spans. Elisp strings can hold parens.
    fn balanced(s: &str) -> (&str, usize) {
        let b = s.as_bytes();
        assert_eq!(b[0], b'(');
        let (mut depth, mut instr, mut i) = (0, false, 0);
        while i < b.len() {
            match b[i] {
                b'\\' if instr => i += 1,
                b'"' => instr = !instr,
                b'(' if !instr => depth += 1,
                b')' if !instr => {
                    depth -= 1;
                    if depth == 0 {
                        return (&s[..=i], i + 1);
                    }
                }
                _ => (),
            }
            i += 1;
        }
        panic!("unbalanced form: {}", &s[..s.len().min(80)])
    }

    pub(super) fn find_probe_error(source: &str) -> Option<String> {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&tree_sitter_graphix::LANGUAGE.into()).unwrap();
        let tree = parser.parse(source, None).unwrap();
        find_tree_error(tree.root_node(), source)
    }

    fn assert_ts_parses(source: &str) {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&tree_sitter_graphix::LANGUAGE.into()).unwrap();
        let tree = parser.parse(source, None).unwrap();
        if let Some(err) = find_tree_error(tree.root_node(), source) {
            panic!(
                "tree-sitter: {err}\n\nSource:\n{source}\n\nTree:\n{}",
                tree.root_node().to_sexp()
            );
        }
    }

    /// Attributes at every position the parser captures a decoration, in
    /// every shape it admits.
    #[test]
    fn ts_attributes_parse() {
        const SRCS: [&str; 6] = [
            "#[sync]\nlet f = |x| x + 1",
            "#[foo(1, \"two\", a::b)]\nlet f = 3",
            "let f = |n| select n {\n  // above the pattern\n  #[native]\n  0 => 0,\n  k => k\n}",
            "type Counter = Abstract<i64>;\nimpl Show for Counter {\n  #[sync]\n  let show = |c| \"x\"\n}",
            "let s = {\n  #[native]\n  a: 1,\n  // and a comment\n  #[sync]\n  b: 2\n}",
            "{\n  #[sync]\n  let a = 1;\n  #[async]\n  a + 1\n}",
        ];
        for src in SRCS {
            assert_ts_parses(src);
        }
    }

    /// An attribute is a node of its own, so an editor can color it.
    #[test]
    fn ts_attribute_is_a_node() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&tree_sitter_graphix::LANGUAGE.into()).unwrap();
        let src = "#[foo(1)]\nlet f = 3";
        let tree = parser.parse(src, None).unwrap();
        let sexp = tree.root_node().to_sexp();
        assert!(sexp.contains("attribute"), "no attribute node in {sexp}");
    }

    /// The tree, not only its absence of errors: forms the grammar once
    /// read as another valid tree.
    #[test]
    fn ts_tree_shapes() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&tree_sitter_graphix::LANGUAGE.into()).unwrap();
        for (src, shape) in [
            (
                "a ~! b",
                "(binary_expression (reference (module_path (identifier))) (reference (module_path (identifier))))",
            ),
            (
                "&|x| x + 1",
                "(by_ref (lambda (lambda_params (lambda_param (structure_pattern (pattern_bind name: (identifier))))) (binary_expression",
            ),
            ("`A(x)", "(variant (type_identifier) (reference"),
            (
                "t.0.1",
                "(tuple_ref (tuple_ref (reference (module_path (identifier))) (number)) (number))",
            ),
            ("|a, x| a + x", "(lambda (lambda_params"),
            (
                "i64:4/i64:2",
                "(binary_expression (type_ascription (primitive_type) (literal (number))) (type_ascription",
            ),
            ("bytes:AQID", "(type_ascription (primitive_type))"),
            // an annotation keeps the binding; a primitive is a primitive
            ("let x: Foo = 1", "(let_binding pattern: (structure_pattern (pattern_bind"),
            ("let mut x = 1", "(let_binding pattern: (structure_pattern (pattern_bind"),
            (
                "let mut (a, b) = (1, 2)",
                "(let_binding pattern: (structure_pattern (tuple_pattern",
            ),
            ("|e: Event| e", "(lambda_param (structure_pattern (pattern_bind"),
            ("let a: Array<i64> = []", "(array_type (primitive_type))"),
            ("select x { i64 as n => n }", "(primitive_type)"),
            ("let f = |x: i64| -> string x", "(primitive_type))) (primitive_type)"),
            // every primary takes a postfix
            ("any(a, b).f", "(struct_ref (any"),
            ("-0XFF", "(number)"),
            ("let 名前 = 한글", "(pattern_bind name: (identifier))) value: (reference"),
            // a combining vowel sign continues a name, as char::is_alphanumeric
            ("let कि = कि", "(pattern_bind name: (identifier))) value: (reference"),
            (
                "type Aि = i64",
                "(type_def name: (type_identifier) type: (primitive_type))",
            ),
            ("seq t { until live(x > 1) }", "(until (live (binary_expression"),
            // a tight `{` after a body's map access still opens the body
            ("select m{k} { _ => 1 }", "(select value: (map_ref"),
        ] {
            assert!(parser_takes(src), "{src}: parser refused a tree-sitter shape");
            let tree = parser.parse(src, None).unwrap();
            let sexp = tree.root_node().to_sexp();
            assert!(sexp.contains(shape), "{src}: expected {shape} in {sexp}");
        }
    }

    /// A body's `{` written tight against the scrutinee or trigger opens
    /// the body, as the parser reads it.
    #[test]
    fn ts_tight_body_brace_parses() {
        for src in [
            "select x{ _ => 1 }",
            "seq t{ 1; 2 }",
            "seqq t{ 1; 2 }",
            "select m{k} { _ => 1 }",
            "let कि = 1;\nकि",
        ] {
            assert_ts_parses(src);
        }
    }

    /// Every program and interface the repo ships parses with no ERROR or
    /// MISSING node.
    #[test]
    fn ts_repo_sources_parse() {
        fn walk(dir: &std::path::Path, out: &mut Vec<std::path::PathBuf>) {
            for entry in std::fs::read_dir(dir).unwrap() {
                let path = entry.unwrap().path();
                if path.is_dir() {
                    walk(&path, out)
                } else if path.extension().is_some_and(|e| e == "gx" || e == "gxi") {
                    out.push(path)
                }
            }
        }
        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
        let mut files = Vec::new();
        for dir in ["book/src/examples", "stdlib", "bench"] {
            walk(&root.join(dir), &mut files);
        }
        assert!(files.len() > 100, "found only {} sources", files.len());
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&tree_sitter_graphix::LANGUAGE.into()).unwrap();
        let mut failed = Vec::new();
        for path in &files {
            let src = std::fs::read_to_string(path).unwrap();
            let tree = parser.parse(&src, None).unwrap();
            if let Some(e) = find_tree_error(tree.root_node(), &src) {
                failed.push(format!("{}: {e}", path.display()));
            }
        }
        assert!(failed.is_empty(), "tree-sitter refuses:\n{}", failed.join("\n"));
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(1024))]

        #[test]
        fn ts_expr(s in expr()) {
            let s = untrailed(&s);
            let st = format_with_flags(PrintFlag::AsWritten, || s.to_string());
            assert_ts_parses(&st);
        }

        #[test]
        fn ts_pp(s in expr()) {
            let st = format_with_flags(PrintFlag::AsWritten, || s.to_string_pretty(80));
            assert_ts_parses(&st);
        }
    }
}

/// The `>]` list closer is one external terminal, so a last element whose
/// top operator binds looser than comparison (`[<1 != 2>]`) parses.
#[test]
fn ts_list_closer_parses() {
    use tree_sitter_compat::find_probe_error;
    const SRCS: &[&str] = &[
        "[<1 != 2>]",
        "[<1 == 2>]",
        "[<true && false>]",
        "[<1 ~ 2>]",
        "[<1 < 2>]",
        "[<1 > 2>]",
        "[<1, 2 >]",
        "[<>]",
        "select x { [<a, b>] => a, [<h, t..>] => h, [<>] => 0 }",
    ];
    for s in SRCS {
        if let Some(e) = find_probe_error(s) {
            panic!("{s:?} failed: {e}");
        }
    }
}

/// A capture over a literal, in each form a literal pattern takes.
#[test]
fn ts_literal_capture_parses() {
    use tree_sitter_compat::find_probe_error;
    const SRCS: &[&str] = &[
        "select x { t@ 1 => t, _ => 0 }",
        r#"select x { s@ "go" => s, r@ r"raw" => r, _ => "" }"#,
        "select x { b@ true | b@ false => b }",
        "select x { n@ null => n, d@ duration:1.s => d, u@ u8:3 => u, _ => x }",
        "select x { (k@ 2, `A(j@ 3)) => k + j, _ => 0 }",
    ];
    for s in SRCS {
        if let Some(e) = find_probe_error(s) {
            panic!("{s:?} failed: {e}");
        }
        parse_one(s).unwrap();
    }
}

/// What the parser takes at a file's head, between its tokens and in a
/// pattern, tree-sitter takes too.
#[test]
fn ts_accepts_what_the_parser_does() {
    use tree_sitter_compat::find_probe_error;
    const SRCS: &[&str] = &[
        "#!/usr/bin/env graphix\nlet x = 1;\nx",
        "\u{feff}#!/usr/bin/env graphix\nx",
        "\u{feff}let x = 1;\nx",
        "\u{feff}/// d\nval y: i64",
        "val x: i64;\n  /// d\nval y: i64",
        "val x: i64; // c\n/// d\nval y: i64",
        "trait T {\n  /// m\n  val m: fn(self) -> i64;\n  /// n\n  val n: fn(self) -> i64\n}",
        "select x { r\"a\" => 1, \"\"\"b\"\"\" => 2, r#\"c\"# => 3, _ => 4 }",
        "use  array::map",
        "use\n    array::map",
        "mod m dynamic {\n  sig\n  { val y: i64 };\n  source \"let y = 1\"\n}",
        "a[\n  1\n]",
        "a[1 ..\n 2\n]",
        "a[\n  1..\n]",
        "(1, 2,)",
        "let (x, y,) = t",
    ];
    for s in SRCS {
        assert!(parser_takes(s), "the parser refuses {s:?}");
        if let Some(e) = find_probe_error(s) {
            panic!("{s:?} failed: {e}");
        }
    }
}

/// Whether the parser takes `s` as a program or as an interface, past
/// the byte-order mark and `#!` line every reader skips.
fn parser_takes(s: &str) -> bool {
    let text = parser::without_shebang(&ArcStr::from(s));
    let ori = || Origin::new(None, Source::Unspecified, text.clone());
    parser::parse(ori()).is_ok() || parser::parse_sig(ori()).is_ok()
}

/// What the parser refuses for its shape alone, tree-sitter refuses too.
/// A fn type's duplicate argument names are beyond a context-free grammar.
#[test]
fn ts_refuses_what_the_parser_does() {
    use tree_sitter_compat::find_probe_error;
    const SRCS: &[&str] = &[
        "(1,)",
        "let t: (i64,) = (1, 2)",
        "let (x,) = t",
        "let (x) = t",
        "val x: i64; /// d\nval y: i64",
        "trait T {\n val m: fn(self) -> i64; /// d\n val n: fn(self) -> i64\n}",
        "let x = 1;\u{feff}\nx",
        "x;\n#!/usr/bin/env graphix",
    ];
    for s in SRCS {
        assert!(!parser_takes(s), "the parser takes {s:?}");
        assert!(find_probe_error(s).is_some(), "tree-sitter accepts {s:?}");
    }
}

/// A parse and a decode leave the thread's origin as they found it, so
/// an expression built next on a shared thread, for another context,
/// never takes their source.
#[test]
fn a_unit_leaves_no_origin_behind() {
    let unit = |name: &str, text: &str| {
        Origin::new(None, Source::Vfs(ArcStr::from(name)), ArcStr::from(text))
    };
    let unscoped = || ExprKind::NoOp.to_expr_nopos().ori.source.clone();
    let exprs = parser::parse(unit("parsed", "1; 2")).unwrap();
    assert_eq!(exprs[0].ori.source, Source::Vfs(ArcStr::from("parsed")));
    assert_eq!(unscoped(), Source::Unspecified);
    parser::parse_sig(unit("sig", "val x: i64")).unwrap();
    assert_eq!(unscoped(), Source::Unspecified);
    let packed = serialize::pack_module(&exprs).unwrap();
    serialize::unpack_module(&packed, Arc::new(unit("unpacked", "1; 2"))).unwrap();
    assert_eq!(unscoped(), Source::Unspecified);
}

/// A module a packed interface declares, and the implementation lacks,
/// comes from the interface.
#[test]
fn an_interface_module_has_the_interface_origin() {
    let intf = |text: &str| {
        Origin::new(None, Source::Vfs(ArcStr::from("m.gxi")), ArcStr::from(text))
    };
    let sig = parser::parse_sig(intf("mod sub")).unwrap();
    let ori = Arc::new(intf("mod sub"));
    let sig =
        serialize::unpack_sig(&serialize::pack_sig(&sig).unwrap(), ori.clone()).unwrap();
    let exprs = resolver::add_interface_modules(Arc::from_iter([]), &sig);
    assert!(matches!(exprs[0].kind, ExprKind::Module { .. }), "{exprs:?}");
    assert!(Arc::ptr_eq(&exprs[0].ori, &ori));
}

/// The kinds only the compiler builds (seq lowering, module resolution):
/// `map_children` rebuilds from the children `for_each_child` visits.
#[test]
fn compiler_kinds_children_agree() {
    use ExprKind::*;
    let leaf = |n: &str| Ref { name: ModPath::from([n]) }.to_expr_nopos();
    let arc = |n: &str| Arc::new(leaf(n));
    let catch = |role| {
        Catch(Arc::new(CatchExpr {
            bind: literal!("e").into(),
            constraint: None,
            handler: arc("h"),
            role,
        }))
    };
    let kinds = [
        (Rethrow(arc("a")), 1),
        (SeqGuard(arc("a")), 1),
        (SeqAbort(arc("a")), 1),
        (Fresh(arc("a")), 1),
        (SeqAwait(arc("a")), 1),
        (
            SeqMachine(Arc::new(SeqMachineExpr {
                id: ExprId::new(),
                pc: arc("pc"),
                scopes: Arc::from_iter([0]),
                steps: Arc::from_iter([
                    SeqStep {
                        label: literal!("S0"),
                        scope: 0,
                        until: false,
                        value: literal!("v"),
                        items: Arc::from_iter([leaf("a"), leaf("b")]),
                        next: Some(1),
                    },
                    SeqStep {
                        label: literal!("S1"),
                        scope: 0,
                        until: true,
                        value: literal!("w"),
                        items: Arc::from_iter([leaf("c")]),
                        next: None,
                    },
                ]),
            })),
            4,
        ),
        (
            SeqCapture(Arc::new(SeqCaptureExpr {
                machine: ExprId::new(),
                snapshot: arc("s"),
                live: arc("l"),
            })),
            2,
        ),
        (
            catch(CatchRole::Machine {
                action: arc("act"),
                manual: Some(arc("m")),
                pc: literal!("pc"),
                clock: Some(literal!("clock")),
            }),
            3,
        ),
        (catch(CatchRole::Try { action: arc("act"), capture: literal!("c") }), 2),
        (
            Module {
                name: literal!("m").into(),
                value: Arc::new(ModuleKind::Resolved {
                    exprs: Arc::from_iter([leaf("a"), leaf("b")]),
                    sig: None,
                    from_interface: false,
                }),
            },
            2,
        ),
    ];
    for (kind, n) in kinds {
        let e = kind.to_expr_nopos();
        let mut visited: Vec<ExprId> = vec![];
        e.for_each_child(&mut |c| visited.push(c.id));
        let mut mapped: Vec<ExprId> = vec![];
        e.map_children(&mut |c| {
            mapped.push(c.id);
            c.clone()
        });
        assert_eq!(visited.len(), n, "{e:?}");
        assert_eq!(visited, mapped, "{e:?}");
    }
}

/// `map_written_types` reaches every type a node writes itself, and only
/// where `f` changes one does it rebuild the node, under the same id.
#[test]
fn map_written_types_reaches_each_kind() {
    let e = parse_one(
        r#"{
        let a: 'z = cast<'z>(never<'z>());
        let f = 'q: 'z |#y: 'z = 1, x: 'z| -> 'z throws 'z x;
        type Y = 'z;
        select a { 'z as b => b, _ => 0 };
        catch(e: 'z) 1;
        seq let t: 'z = a { try { 1 } with(e: 'z) { 2 } };
        mod d dynamic {
            sig { type S<'p: 'z> = 'z; val v: 'z; trait Q { val q: fn(self) -> i64 } };
            source ""
        }
    }"#,
    )
    .unwrap();
    let (mut written, mut rebuilt) = (0, 0);
    e.fold((), &mut |(), n| {
        let mut own = 0;
        assert!(n.map_written_types(&mut |_| None).is_none());
        if let Some(m) = n.map_written_types(&mut |t| {
            own += 1;
            assert!(matches!(t, Type::Param(n) if &**n == "z"), "{t}");
            Some(Type::Bottom)
        }) {
            assert_eq!(m.id, n.id);
            rebuilt += 1;
            m.map_written_types(&mut |t| {
                assert_eq!(t, &Type::Bottom);
                None
            });
        }
        written += own;
    });
    assert_eq!((written, rebuilt), (16, 10));
}

/// An image shares an expression only with a clone of the same tree: a
/// clone that differs in a decoration, its own or a child's, is another.
#[test]
fn a_decorated_clone_is_another_tree() {
    let e = parse_one("f(x)").unwrap();
    let dec = Some(Arc::new(Decorations {
        attrs: Arc::from_iter([Attr {
            name: literal!("serial"),
            args: Arc::from_iter([]),
        }]),
        ..Decorations::default()
    }));
    assert!(e.same_tree(&e.clone()));
    let mut own = e.clone();
    own.dec = dec.clone();
    assert!(!e.same_tree(&own));
    let mut child = e.map_children(&mut |c| {
        let mut c = c.clone();
        c.dec = dec.clone();
        c
    });
    (child.id, child.pos, child.ori) = (e.id, e.pos, e.ori.clone());
    assert_eq!(child, e);
    assert!(!e.same_tree(&child));
}

/// The comparator fails on a dropped or added element.
#[test]
fn check_sees_a_lost_element() {
    for (a, b) in [
        ("|x, y| x", "|x| x"),
        ("\"a[x]b[y]\"", "\"a[x]\""),
        ("\"a[\"b\"][x]\"", "\"ab[x]\""),
        ("'a: Number, 'b: Int |x: 'a, y: 'b| x", "'a: Number |x: 'a, y: 'b| x"),
        ("v32:1", "u32:1"),
        ("i16:1", "1"),
        ("1e-300", "0.0"),
        ("-0.0", "0.0"),
        ("|x: 'a| x", "|x: 'b| x"),
        ("|x: 'a, y: 'b| -> 'a x", "|x: 'a, y: 'a| -> 'a x"),
        ("type T<'a> = 'a", "type T<'b> = 'b"),
        ("decimal:1.00", "decimal:1.0"),
    ] {
        let (a, b) = (parse_one(a).unwrap(), parse_one(b).unwrap());
        assert!(!check(&a, &b), "{a} vs {b}");
        assert!(!check(&b, &a), "{b} vs {a}");
    }
}

/// A labeled call argument with leading comments or attributes — including a
/// punned `#name` — keeps its decorations in both flat and pretty forms.
#[test]
fn decorated_labeled_apply_args_round_trip() {
    for src in [
        "f(\n  // keep\n  #product\n)",
        "f(\n  #[native]\n  #product\n)",
        "f(\n  // keep\n  #[native]\n  #product\n)",
        "f(\n  // keep\n  #x: 1\n)",
        "f(\n  // first\n  #a,\n  // second\n  #b: 2,\n  // pos\n  3\n)",
    ] {
        let e = parse_one(src).unwrap();
        let flat = format_with_flags(PrintFlag::AsWritten, || e.to_string());
        let reparsed = parse_one(&flat).unwrap_or_else(|err| panic!("{err:#}\n{flat}"));
        assert!(check(&e, &reparsed), "flat:\n{flat}\n{e:?}\n{reparsed:?}");
        let pretty = format_with_flags(PrintFlag::AsWritten, || e.to_string_pretty(80));
        let reparsed =
            parse_one(&pretty).unwrap_or_else(|err| panic!("{err:#}\n{pretty}"));
        assert!(check(&e, &reparsed), "pretty:\n{pretty}\n{e:?}\n{reparsed:?}");
    }
    let e = parse_one("f(\n  // gone\n  #product\n)").unwrap();
    assert_eq!(e.to_string(), "f(#product)");
}

#[test]
fn dynamic_module_sig_trait_defaults_are_children() {
    // t-expr-core-06
    let src = r#"mod m dynamic {
        sig {
            trait T {
                val f: fn(self) -> i64 = |_| 41
            };
            val y: i64
        };
        source "let y = 1"
    }"#;
    let e = parse_one(src).unwrap();
    let mut children = 0usize;
    e.for_each_child(&mut |_| children += 1);
    assert_eq!(children, 2, "expected trait default + source as direct children");
    let mapped = e.map_children(&mut |c| match &c.kind {
        ExprKind::Lambda(l) => {
            let mut l = (**l).clone();
            l.body = LambdaBody::Expr(ExprKind::Constant(Value::I64(42)).to_expr(c.pos));
            let mut n = c.clone();
            n.kind = ExprKind::Lambda(Arc::new(l));
            n
        }
        _ => c.clone(),
    });
    assert!(
        !e.same_tree(&mapped),
        "same_tree must distinguish changed sig trait defaults"
    );
    assert!(mapped.same_tree(&mapped));
    let mut saw_42 = false;
    mapped.for_each_child(&mut |c| {
        if let ExprKind::Lambda(l) = &c.kind
            && let LambdaBody::Expr(b) = &l.body
            && matches!(b.kind, ExprKind::Constant(Value::I64(42)))
        {
            saw_42 = true;
        }
    });
    assert!(saw_42, "map_children must rewrite sig trait default");
}

mod origin_drop_tests {
    use super::super::{Origin, Source};
    use arcstr::literal;
    use triomphe::Arc;

    #[test]
    fn deep_origin_drops_iteratively() {
        let mut ori = Arc::new(Origin::new(None, Source::Unspecified, literal!("")));
        for _ in 0..50_000 {
            ori = Arc::new(Origin::new(Some(ori), Source::Unspecified, literal!("")));
        }
        drop(ori);
    }
}
