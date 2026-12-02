# Program image: cached compilation, in three steps

Status: the registration image and the program image are built, kernels
included as stored bytes; step 2 was dropped. Pins:
`stdlib/graphix-tests/src/lang/image.rs`, `graphix-types/src/image/mod.rs`
and `graphix-types/src/shared_map.rs` unit tests,
`graphix-shell/src/cache.rs`.
Supersedes: the compiled-packages plan (build-time package-definition
images).

## Goal and budget

A 5 kloc or a 100 kloc Graphix application deploys as one executable
and starts quickly on a machine ten times slower than the development
box: a free-tier cloud instance with part of a hyperthread. The first
run after a rebuild may be slow; every run after it is fast. The
application's root program is fixed (the admin TUI, the netidx
browser), but the same mechanism serves the shell running a file.

The current fast-machine profile (`jit_startup.md`, admin workload):

| phase | ms |
|---|---:|
| registration (AST decode 10, definition gate 64, rest 16) | 90 |
| app request, fusion off (2,513 instances of 382 defs: 120) | 189 |
| app request, fusion on (fusion 190, Cranelift backend 120) | 390 |

That is 4.8 s on the target machine. A first frame near 500 ms there
leaves roughly 50 ms of fast-machine-equivalent work for everything
before it. Two consequences shape the design:

- Machine code is cached. Fusion alone is 1.9 s on the target.
- Startup is proportional to what the first frame reaches, not to what
  was written. Eager decode of every instance is already the whole
  budget at 5 kloc and twenty times over at 100 kloc.

## Everything is a cache written by the binary that reads it

Nothing is produced at build time. The executable that will consume a
compiled artifact is the only artifact with the complete builtin
registry, and it is the exact bytes the artifact must match, so the
executable produces the artifact on its first run and reads it back on
every later run. This removes build scripts, host/target registries,
cross-compilation, sidecars, and any way for a producer and consumer to
disagree.

**Key.** Entries are filed under the executable's build id: the ELF
linker's `.note.gnu.build-id`, a Mach-O `LC_UUID`, or a PE link stamp
and size, never a hash of the whole executable, which is too slow to
compute at every startup on the target machine. The build id covers
the packages compiled in; an executable without one has no cache. The
registration entry's key is the image format and the package root; a
program entry's adds the program (a script's path, or an embedded
program's text), the compile flags, `GRAPHIX_MODPATH`, and `--package`
mounts, and the entry
opens with a record of every place its module resolution looked, as
resolution reported them (`expr::Probes`): each file it read, with its
digest, and each place it found nothing. Pure-Graphix `--package`
mounts compile after restoring the registration entry so stdlib stays
warm; compiled-package overrides skip the registration entry and record
their file probes into the program entry instead. A load re-verifies the record
and a mismatch is a miss; a program whose resolution looked in netidx
gets no entry (`cache.rs::sources_record`).
A restored program compiles nothing, so its entry carries the warnings
its compile printed (`ProgramRoot::warnings`) and a restore prints them
again: a warm start warns as a cold one does.
A file added where resolution found nothing (an interface beside a
module, a module in a search directory ahead of the one it came from)
is a miss (`a_program_entry_misses_when_a_module_is_shadowed`).

**Store.** `$XDG_CACHE_HOME/graphix/registration/<build-id>/<key>.img`.
Entries are written to a temporary file of the writer's own, synced
and renamed into place, so concurrent first runs are safe. A load
touches its entry; a write collects, across build ids, the entries
unused for 30 days and the least recently used past 512 MiB.

**Trust.** On Unix, loading and writing check the cache base and each
managed directory, refusing foreign ownership, other write permission on
the base and group/other write permission on a managed directory. The
base may be group-writable (a user private group's umask): its group can
remove the managed directory, a cold start, but nothing it puts in its
place is trusted, since a managed directory and every entry must be the
user's and are checked, the entry on the opened file. The cache base may
follow up to 40 symlinks: every link must belong to the effective user,
and the final target must be a trusted base. Relative targets resolve against their link's parent.
Trust is checked before creating managed subdirectories. Managed
directories refuse symlinks, including during collection. Entries are regular
files owned by the effective user without group/other write permission. The reader opens without following
symlinks and checks the opened file's metadata before mapping it; it also
opens nonblocking so a non-file entry cannot wait for a writer. New
directories use 0700 and files 0600. A write renames over whatever stands
at its entry's name, and collection removes an entry in a trusted directory
that is not a trusted file, so a bad entry costs one miss. Collection
traverses only trusted directories. A refusal (`cache::Untrusted`) is a miss,
logged, and the first in a process prints one stderr line, since without a
log nothing else says why every start is cold. The checks go by path: someone who can
write to an ancestor of the cache base can swap the tree between a check
and the open or rename that follows it. The checksum detects corruption; it does
not authenticate bytes supplied through an untrusted cache. Pins:
`cache::tests::privacy` in the shell.

**Correctness.** An entry is written only after the work it caches
succeeded, and before any cycle runs, so a cache never masks a
compile error and never captures live state. A program whose flags ask
for fusion where the JIT does not build has no kernels to cache, so it
writes no program entry: the next run with a JIT compiles it fused. A hit must be
indistinguishable from a cold compile: the cached path is the shipped
path, so the test suite and the fuzzer run it (see IDs below for why
that is possible), and a warm-versus-cold differential is the pin for
every cache here. A test runtime restores its package root from the
image its process compiled once per root, in every mode, as a warm
shell start does; building that image is the compiled path, and
`GRAPHIX_TEST_ROOT=compile` has every start compile instead (a start
through `testing::config` always compiles: the fuzzer's sessions, the
image tests). A miss is the documented cold path, not a silent
fallback. `--warm` runs the cold path, writes every entry and exits,
for deployment pipelines that want the first run fast too.

Package validation stays where it is: a package's type errors surface
when its tests run and at its first use, exactly as today.

<!-- CR claude for claude: [doc-drift/low] Step 1 is a plan, not the design as built.
The built registration image restores the whole session; nothing parses and compiles the
package top level on a hit or aliases stored schemes onto fresh cells, and the section's
file:line references point at unrelated code. The doc also narrates history ('The
earlier scheme rebuilt builtins ...', 'Earlier versions wrote a definition at its first
occurrence ...', 'The first version renumbered IDs densely ...'). Fix: delete Step 1 and
Step 2, keeping one sentence on why kernels travel inside the program image, and delete
the history parentheticals. Found by reading; not run. (x-image-03) -->
## Step 1: cache the definition gate

At registration every let-bound lambda in every package is checked
once as a definition: `Lambda::typecheck0` builds faux arguments,
compiles the body from source through `def.init`, typechecks it and
deletes it (`graphix-compiler/src/node/lambda.rs:1199`, `:1233`).
That is 339 bodies and about 64 ms of the 90 ms registration.

The gate produces three things: validation; the definition's scheme,
its signature's cells as the body bound them (`unbind_vacuous_tvars`
reopens only a vacuous ⊥, `node/lambda.rs`); and the builtin check applies
retained for per-site `typecheck1` (`node/callsite.rs:120`). Only the
scheme facts are data the runtime needs afterward, and the builtin
checks are cheap and stay.

The entry is every definition's post-gate scheme, keyed within the
entry by a stable definition identity (the lambda literal's preorder
index in its packed module; `ExprId`s are fresh per decode). On a hit, registration parses and compiles the package top
level as today, and where the gate would run it decodes the stored
scheme, aliases its variables by name onto the fresh scheme's cells
with the mechanism definition creation already uses (`lambda.rs:976`),
and applies the constraints. Nested gates are skipped the same way.

The pin: register the stdlib cold and warm and compare every
definition's resolved scheme. The gate's other side effects look
inert (`TypeRef` cells are write-once, nested defs and `bind_to_lambda`
entries die with the deleted body); the comparison is what proves it.

Expected: registration from about 90 ms to about 35 ms.

## Step 2: dropped

Kernels travel inside the program image as the bytes and relocations
the cold run produced, keyed within the image by the in-process kernel
key, so the program image needs no CLIF determinism and no second
cache. A content-keyed kernel cache would only speed up the cold run
after an edit and share kernels across programs; if that matters
later it is additive, and deterministic CLIF (two processes emitting
one region byte for byte) becomes its prerequisite then.

## Built: the registration image

The first slice of step 3 (the compiled program), keyed and stored as the cache rule above
says. The image is the session after the package root modules compiled
and before any cycle: the environment (`image/env.rs`), every lambda
definition as data (`image/defs.rs`: body, lexical snapshot, scope,
scheme, analysis facts, its check's table; `init` is rebuilt by
`make_init`, a builtin's check `Apply` on first use), the context's tables, the root nodes and
the root scope (`image/registration.rs`). Ids relocate through
`image_id!`; expressions keep their ids and origins; type variables
keep their two-level sharing; handlers of the dynamic scope, module
paths, origins and type-reference resolution cells are shared
objects. A definition's or a module's snapshot carries only the four
lexical fields, the only ones `Env::swap_lexical` exchanges, which keeps
the stdlib test image at 1.2 MB where the whole env made it 7.5 MB.

A definition's check table (`node::lambda::DefTable`, what its
instances substitute) is an object, and a restored definition keeps
only its ordinal: its first instance decodes it, from whatever compile
task asks, through the session's shared decoder (`SharedDecoder`;
`node::lambda::DefTables`). A lambda an instance defined is written
with its rows renamed through the enclosing instance's map. Admin app,
bench mode, realtime: the image grows from 7.5 to 8.4 MB (fusion on:
8.1 to 9.0), and the warm start drops from 60.9 to 58.8 ms (fusion on:
65.4 to 62.8), its run-time binds substituting instead of checking.
Decoding every table at the restore instead cost 4 to 7 ms.

Expressions and function types are objects too, keyed by content
(`Type::content_key`, `image::expr_key`): a node's spec and a definition's
body are value clones of subtrees of one tree, and a binding's type
shares its definition's `FnType`, so each is written once and
referenced afterwards. That took the full stdlib image from 2.3 MB to
1.6 MB and the node phase of the restore from 9 ms to 5 ms. The session
keeps what its keys name alive itself: its own clone of each expression
(`ImageEncoder::exprs_by_id`), each function type's `LambdaIds` and each
shared type node (`type_keys`). Everything a session encodes must still
be borrowed from the context and the root nodes for the whole session,
since the instance heap is written after the eager part from the nodes
it borrowed (`CallSite::image_encode` defers each body).

A typedef remembers when a seed walk filled every reachable
resolution cell (`TypeDef::seeded`, carried in the image), so
`seed_typedef_refs` at the end of every compile walks only the
typedefs added since; it cost each compile 3.6 ms in release before.

The package root compiles with fusion off: its ten fused constants
bought nothing at runtime and would have put kernels in the image.

Measured over the full stdlib in an optimized build (frame pointers,
no LTO), pinned to a performance core with the governor on
performance; this machine idles at 400 MHz on powersave and a 30 ms
process is otherwise mostly clock ramp:

| root init, `--check` of a one-line file | ms |
|---|---|
| cold (`--no-cache`, one core) | 32 |
| warm, before these changes | 22 |
| warm, typedef seed memo | 18 |
| warm, expression and function-type objects | 14 |

The warm split: environment 3.9, definitions 5.1, nodes 5.1, the
program's own compile 0.5. In the debug profile over the graphix-tests
package set: 36 ms cold, 7.8 ms warm, 0.77 MB.

Node kinds imaged so far are the ones package modules produce at top
level; the rest, `FusedKernel` included, come with the program image.
Not yet imaged: core hook sites (empty before any cycle), dynamic
modules' runtime environment, `DefOrigin::Runtime` definitions.

## Built: the program image, slice (a)

Every node kind a fusion-off program produces has a codec: the
registration kinds plus parentheses, string interpolation, connect
and connect-through-reference, casts, `any`, sampling, array and map
references and slices, struct update and field and tuple references,
abstract construction, place references and dereferences, catch,
`?`, seq guards, `or_never`, select with its pattern nodes (and its
`CFlag::RunEvent` and `CFlag::SeqStep`, so a cached start runs a seq
step's select as a cold start does), the call
site, and the collection intrinsics (`NodeTag::Collection` plus the
intrinsic, one decoder per `MapQ`/`FoldQ` instantiation). A call
site's callee travels three ways: unbound (a dynamic site before its
first cycle), an imaged instance of a lambda (`GXLambda`: argument
patterns, body, scheme, analysis facts, lexical snapshot), or a
builtin's own image (`CALLEE_BUILTIN`): the wrapper's site type, the
builtin's name and the bytes its `Apply::image_encode` wrote, decoded
by the decoder `register_builtin` recorded for that name
(`BuiltIn::image_decode`, over the restored argument references).
Nothing is typechecked or re-inferred at decode; a builtin's state
after `init` and its typecheck passes is what the image carries, and
the codec methods have no defaults, so a builtin without one does not
compile. The generic wrappers own their codecs and their payloads
implement `ImageState`; a `TagValue` resident decodes as phantom; a
bind id the builtin registered with `ctx.rt.ref_var` is re-registered
at decode; a generated node goes through the node codec; state that
exists only once a cycle ran (a prepared async argument, a live
handle, a runtime-built definition) refuses the write with
`NOT_QUIESCENT`. The earlier scheme rebuilt builtins by replaying
their typecheck passes and failed when the replay's tvar cells were
not the cold pass's (sep12a, 11 findings). A `?`'s
handler and a catch's own handler are the scope codec's shared
objects. Dynamic modules' runtime environment and
`DefOrigin::Runtime` definitions stay outside the image.

The runtime compiles a script at construction (`GXConfig::program`),
before any cycle, so the image can carry it; the image records the
program root's id, output flag and type, and `GXHandle::program`
hands the embedder what `load` used to. A program that fails to
compile is reported through the same call, so the shell's error text
is unchanged. The shell keeps two cache entries per build id, the
registration and the program, and the runtime restores the most
complete one that reads; it writes whichever it compiled, a missing
entry or one that failed to restore. A warm run compiles nothing, so
the entry carries the compile-time diagnostics (an uncaught `?`, unused
bindings) its compile printed and the restore prints them again
(`ProgramRoot::warnings`): a warm start warns as a cold one does.

Pins: `program_image_restores` restores a program of every new kind
and compares the value sequence of the first cycles, cold against
warm; a cold-versus-warm differential over the whole fuzz corpus and
the bench programs (490 programs, fusion off) ran clean before
landing, after finding a decode-time re-resolution failure, a
builtin's lost argument type and a dropped select fact.

Measured, fusion off. A one-page script in the optimized build,
pinned: the whole session restores in the 14 ms the registration
alone took, against 30 ms of cold registration plus 2 to 4 ms of
compile. The admin TUI (`milestone_image` in
graphix-package-netidx-admin, unpinned): optimized without LTO, cold
462 ms, warm 114 to 122 ms; debug, cold 4.9 s, warm 0.73 to 0.76 s;
image 9.1 MB either way. The image holds every instance the cold run
created and the restore decodes all of them; the census says the
first frame reaches about a third, which is what slice (b) is for.

## Built: the program image, slice (b): offsets and lazy instances

Every shared object is referenced by an ordinal, and a reference to an
object the session has not built decodes it from its definition's
offset on demand (`image::object_decode`, `decode_at`, and the same in
every hand codec and the map-node table). Every occurrence of an
object, the first included, is a reference; the definition is written
once, when the encode first meets the object, into a scratch buffer and
from there to the definitions area, which `ImageEncoder::finish` appends
after the body and the heap (so a definition's own nested objects come
before it there). The object is marked defined before its contents are
written, so an occurrence of it inside its own definition is a reference
too; a decode that reaches an object while that object is being decoded
builds it again from its offset, and every such cycle passes through a
kind that registers before its contents (a type variable's wrapper and
cell, a resolution cell), so it enters an object between any two entries
of one definition and ends, the slots being counted; an entry with nothing
entered since that definition's last is a corrupt image and fails the read,
and a failed read empties every slot it entered. The trailer carries the
ordinal-to-offset table the reader loads before anything decodes (every
decode buffer is a slice of the mapped image). An occurrence costs its
reference, a function of its ordinal alone, in any length query of the
encode, whatever was measured or written before it, which is what lets
a derived `Pack` frame an image object by its measured length. The
writer makes one pass: nothing is measured ahead of the encode. (Earlier versions wrote a definition at its first
occurrence: an offset-sized reference over-counted, and an ordinal
reference beside inline definitions could not tell a frame's sibling
fields from a repeated measurement.) With that, any part of the image
decodes in any order.

A program image writes instance bodies to a heap after the eager part
and records an instance table at the end (the header carries both
offsets). The eager call site keeps `Callee::Imaged`: the instance id,
the resolved type, and the body's reference summary, which `refs`
answers with until the body exists; `sleep` and `delete` leave an
imaged instance imaged. The first dispatch decodes the body
synchronously inside `update` through the decoder the context retains,
and binds it; nested sites inside the body are imaged in turn, so
laziness cascades. Until its body decodes, an imaged site holds its
callee's flat reads, registered under its own boundary, so a delivery
marks the boundaries between it and the root (`design/walk_pruning.md`);
it releases them once the decoded body's nodes have registered their
own. A decode failure falls back to fresh static
resolution. The shell maps the entry into memory, which saves a copy; the
checksum (`image::sealed`) reads the whole entry once at restore, so
a lazy decode saves decode work, not I/O. The checksum itself is cheap
(crc32 over 10 MiB, the admin image's size, about 0.1 ms); what a
per-region seal would save is reading the heap a restore leaves
untouched, which matters only on a cold page cache over a slow disk.

Measured, the admin TUI (`milestone_image`), optimized without LTO,
unpinned: cold 500 ms (registration 105, program compile 197, first
cycle 11); warm restore 19 ms, first cycle 42 ms, of which about 32
is materializing the instances the first frame reaches; image
10.6 MB, 6.9 MB of it heap. The corpus differential ran clean under
laziness (172 programs).

## Built: the program image, slice (c): shared types and expression clones

A profile of the warm first cycle (frame-pointer perf build, pinned)
put the whole cost in decoding per-node metadata: types 29% (41,800
type references, 14,000 variable lookups and 133,000 path lookups per
first cycle, every type a fresh structural decode), expressions 32%
(38,000 expression definitions: every node's spec is a value clone of
the tree it compiled from, so each clone was its own object), then
variable reference bookkeeping, lexical environments and the builtin
typecheck replay.

Two changes. A type (and a function type) is now an object keyed by
its canonical bytes, `Type::content_key`: the structure, with every
shared leaf (a type variable, a resolution cell, an origin, a lambda
ids cell) written by identity, so two types are one object exactly
when they are interchangeable; equal types decode to one shared
value, and a top-level hit skips the whole subtree (the key walk
memoizes per shared subtree, `image::shared_key`, and a shared node's
key holds its shared children by their interned keys, so the writer's
walk and the memo are linear; the memo holds each node it keyed, so an address names
one node for the session even when the writer measures a node built on
the fly, as a function type's normalized constraint view is). A type can reach itself through a resolution cell it
contains; the nested occurrence is a reference like any other. And an
expression is keyed by
the address of the first expression seen with its id and contents
(`image::expr_key`, `Expr::same_tree`), so every clone of a def body
shares one definition. A restore keeps every object it builds in one
slot per ordinal (`ImageDecoder::objects`), so a reference is an index,
not a lookup: warm start 77 to 67 ms on two P-cores, 784 to 683 ms in
potato mode, against fourteen tables keyed by definition offset.
Decoding the objects ahead of their uses on worker threads, in levels
of reference cycles, measured 87 ms on two P-cores and 698 in potato
mode: the threads contend on the shared objects' reference counts, and
an object built long before its use is cold when used.

Measured on the admin TUI, pinned, optimized without LTO: restore 19
to 14 ms, first cycle 42 to 28 ms, warm start 70 to 51 ms; image 10.6
to 5.8 MB; the cold write costs about 25 ms more for the key walks.
The first cycle now decodes 7,200 expression definitions (from
38,000), 40,000 path lookups (from 133,000), 1,100 type-reference
cells (from 41,800). What remains is spread: object table lookups and
clones, the runtime's per-reference bookkeeping (6%), path lookups,
the lexical environments and the builtin replay, none above 10%.
<!-- CR claude for claude: [doc-drift/low] shell-05 remainder: this sentence still says
compile-time warnings print cold only. The entry carries them and a warm start replays
them, as this file says above (ProgramRoot::warnings), and both runs of the old repro
print two warnings. Drop the clause, or the whole measurement sentence, which is
history. probe: design/review-2026-10-26/repro/x-image-warm-replays-warnings.sh
(x-rerun-6-04) -->
The corpus differential ran clean (490 programs; the only differences
are compile-time warnings, which print cold only, and programs that
run until the timeout).

## Built: the program image, slice (d): kernels

The cold run produces what the warm run loads. Every function the JIT
defines (a kernel body, its spill thunk, a region's wrapper) is
compiled to bytes and relocations and installed through
`define_function_bytes`, cold and warm alike; the bytes stay on an
`Arc<BodyRecord>` shared by the wrapped kernel that uses them. A trap
stub for an abandoned symbol is never referenced by live code and has
no record.

A record's relocations name their targets symbolically: a helper by
name, another body by record, the body itself, its thunk, a libcall
by name, or one of the body's constants. Symbol names are labels; the
loader mints fresh ones, so a restored session and its later compiles
never collide.

Every process address the emitter used to bake as an immediate is an
imported data symbol whose address resolves to the pointer itself (a
`symbol_value`, an absolute relocation), registered in the module's
symbol table as it is emitted. The record stores the recipe the loader
recreates the pointee from: an interned string, a value constant, a
cast type, a `?` site (handler, own top, spec), a builtin's fast fn by
name, the cast fn, a slot-chain leaf (an image object shared with the
layout that owns it), and the body's own `site_block_words` cell.
Abstract ids are UUIDs of the type's path and stay immediates.

Image objects: `KernelSig` and `SiteLeaf` by `Arc`, `BodyRecord` by
`Arc` with callees written before callers (a self reference and the
thunk are inside the record). The fused node writes its spec, type,
feeders, signature, wrapper record and the layout data the runtime
node allocates from (state words, anchors, own site, self blocks).
Loading a record declares a fresh symbol, declares its constants as
imports and enters their pointers in the symbol table, translates the
relocations to the module's ids and defines the bytes; a region
finalizes after its wrapper. The pointees, leaves and signatures a
loaded body needs live on the `Jit` for the module's life. Restored
kernels enter no cache; a later compile in the session rebuilds what
it needs.

The program entry key includes the compile flags (fusion on and off
produce different graphs) and the image header carries the ISA
description and the build fingerprint (`fusion::emit::build_fingerprint`:
the helpers by name and signature, the libcall list, the compiler's
version), each refused on a mismatch, since native code binds them. The quiescence check no longer refuses kernels.

Pins: `program_image_restores_kernels` (a fusion-on program image
restores the same values and runs the JIT, by the invocation counter);
the corpus differential with fusion on (490 programs, the same five
timing-only differences as fusion off); `milestone_image_fused`; and
the fuzzer's session axis (`design/graphix_fuzz.md`): every `check`
compares no cache, cold and warm per engine at trace strength, and
`regress` runs the whole findings corpus through it.

Measured on the admin TUI with fusion on, LTO, bench mode (P cores at
4.5 GHz), pinned: cold 674 ms including the image write (compile alone
527: registration 85, program 442 with 1,787 kernels attempted and
526 fused); warm 54 to 55 ms (restore 15, first cycle 31); image
6.2 MB, 0.4 MB of it kernels. Fusion off on the same build: warm 47
to 49 ms (restore 13, first cycle 27); the difference is the 526
regions' installation and the kernels' own first frame.

## IDs and the environment

### IDs: two regions, block relocation

Each domain has two regions (`ids.rs`): IDs are minted from
`MINT_BASE` (2^62) up, and the blocks readers reserve come from below
it. An ID is written as its region bit and its offset in the region, so
a minted ID costs the varint of its distance from `MINT_BASE`. Encode
records each domain's span per region, the smallest and one past the
largest; the spans are known only once the session ends, so they follow
the trailer, at an offset the header carries, and the reader takes them
before anything decodes. Decode reserves, per domain, one block the size
of both spans, at or above the image's reserved extent, with a single
update of the reserved allocator, and maps the reserved span then the
minted one into it, each in order; it also lifts the minted allocator
past the image's minted extent. So an allocator never moves backwards
and never overlaps anything already handed out, the same image loads
into several runtimes in one process (the test suite, the GUI harness,
the LSP, the fuzzer's session pairs), each with its own block, and no ID
this process mints or relocates equals one the image wrote: a scope
component Rust mints at run time (`#fn7`) never spells one the image's
scope text holds. Restored IDs stay below the IDs minted after the
restore, as in the runtime that wrote them.

### Scope names

An image never rewrites a name. A scope an expression opens (a block, a
function body, a select arm, a catch, an impl, a seq machine's step) is
named by where the expression is written, never by an id
(`place_component`): its kind, its line and column, an ordinal where one
expression opens several (a select's arms, a machine's scopes), and its
source's tag (`Origin::tag`: a fixed hash of the source's kind and name,
its text and its load number). Positions and origins are imaged
(`Expr::pos`, `origin_encode`, the load number included), so a block a
warm session compiles again (an instance bound at run time) is named as
the cold compile named it, and finds what the image holds under that
name: a block's type definition (`Env::block_types`), a trait's id
(`TraitId::of` hashes the scope). A lowering's expression carries the
position of the expression it stands for; the synthesized ones that share
a position bind only names the lowering made unique or their own
parameters, so a shared name holds nothing two of them read. A load a
session may repeat (a REPL input, a `load`, a check, a dynamic module's
source) takes a number of the session's own (`BlockTypes::next_load`),
so two loads of one text never share a scope; a module a resolver serves
is part of the load that reached it (`Origin::new` takes its parent's),
so each check of a root names an unchanged module's blocks apart from
the last check's; the loads an image holds (the root, the program and
the modules they reach) are load 0.
Pins: `graphix-shell/tests/shell/block_type_image.rs`,
`lang::image::a_restored_block_type_outlives_its_activation`,
`lang::image::a_restored_block_trait_dispatches`,
`graphix-shell/tests/lsp`'s `a_module_block_type_follows_each_check`.

The regions are what keep a chain of restores small. With one region, a
restored runtime's IDs sit in its block while the ones it mints later
sit above every block other runtimes reserved in between, so its image's
span held their reservations, and the next reader's reservation held
that span: under concurrency the size multiplied per generation until
the allocator ran out (`image::tests::a_chain_of_restores_keeps_its_span`).
With two, a runtime's reserved span is its one block and its minted span
holds only IDs minted meanwhile. An ID outside its spans, or a block
that would take the reserved allocator into the minted region, fails
the read. This is one add per ID during a pass that touches every ID
anyway. (The first version renumbered IDs densely in first-seen order
and then sorted them so maps keyed by IDs kept their order, which cost
a second measure pass over the whole image so every ID was measured at
its final width: 40% of the write.)

The compiler's ids are `image_id!` (`graphix-types/src/ids.rs`),
`atomic_id!` plus the reserve-block API decode uses. Every persisted
domain is accounted for (`BindId`, `LambdaId`, `LambdaInstanceId`,
`ExprId`, `TVarId`,
`AbstractId`, `TraitId`, `TypeRef` cells, nominal registries on the
Rust side), and nominal identities reconnect by name, not by
registration order.

Definition identity and activation identity differ. Loading preserves
a definition's IDs. A later call still allocates fresh locals and state
owners above the block, while captures keep the identities of the
bindings actually captured.

### Env: maps packed with their sharing

<!-- CR claude for claude: [doc-drift/low] Stale: `Lexical` has nine fields. An image
writes five (`binds`, `modules`, `typedefs`, `traits`, `block_names`:
`image::lexical_encode`), refuses a snapshot holding `body` or `kept`, and drops `input`
and `open`. `Env::swap_lexical` exchanges the whole `Lexical`, so the registration
section's "only the four lexical fields, the only ones `Env::swap_lexical` exchanges" is
wrong too. `Env` has no `lsp_mode` (its configuration is `ide`), and `kept_traits`,
`kept_impls`, `unsettled`, `hidden_impls` and `recorded` never travel either. Fix: say
what travels and why the rest may not: a load and a kept impl exist only after a cycle,
and a restored view has no input or open statement list (`ScopeNames::held_by` lets such
a view read what it finds). Found by reading; not run. (t-image-03) -->
Only four `Env` fields are lexical: `binds`, `modules`, `typedefs`,
`traits`. Everything else is global and is written once, as the final
tables, except the IDE sink and `lsp_mode`, which are the runtime's
configuration and never travel.

A definition's `def_env` is a persistent snapshot sharing all but a
root path with its neighbours, so the image packs the maps with their
sharing instead of replaying their construction.
The env's maps are imhm hash tries (`env::Map`, `env::Set`, hashed by
`env::Hasher`), which expose their nodes (`Map::root`, `NodeRef`,
`NodeHandle::inner`/`leaf`, `Map::from_root`), and
`graphix-types/src/shared_map.rs` packs a map through them: each
node is written once, as its depth, kind and pairs or slots, and
referenced afterwards. A decoded node is rebuilt through imhm's checked
constructors, which recompute every hash and refuse a node the map
could not have built, so an image hashed differently fails the read.
A snapshot whose maps are unchanged costs one reference per field.
A node is an image object of the session (`image::object_encode`): the
encoder holds the nodes seen for one image write, and a decoded node is
an object of the runtime's decoder, so an instance decoded later
resolves into nodes decoded earlier. `encoded_len` is exact: `tree_len` goes
through `image::object_len`, so every occurrence costs its reference,
and a derived `Pack` may frame a shared map.

## Built: static-callee holds

A call bound statically keeps the definition it bound, so a later
compile's `<-` to the binding is refused, naming the call
(`CompileCtx::mark_connect_target`). The record of that belongs to what
keeps the static binding alive, and goes with it.

`CompileCtx::static_callees` is one `StaticCallees` index a context and
every compile task it forks share: per binding, each holding call (by
its expression) and how many holders hold it. It is not compile state:
no `Saved` entry, no `TrackedMap` join. A holder keeps a `StaticHold`,
whose drop releases its count, so a failed compile, a deleted input, a
dynamic module's replaced body or a shrunk activation lets go by being
dropped. `Bind::delete` of the callee forgets its entry.

The holders:

- a `CallSite`, for the function it resolved statically
  (`try_static_resolve`) and for each fn-typed argument whose definition
  its instance bound (`register_fn_params`'s `held`, taken once the
  instance checks);
- an alias `Bind` (`let h = f`, `aliased_lambda`);
- a `FusedKernel`, which takes the holds of the region it replaced,
  its callees' instances included (`kernel_node`, a `Refs::holding`
  walk): the kernel calls those definitions.

A definition holds nothing. Its check does not resolve calls
statically (that is `typecheck1`'s), and an alias its check published is
discarded with the check. An instance built later resolves against
`bind_to_lambda`, which the runtime prunes of every `<-` target before
the next compile (`GX::prune_static_resolution`), so after a write the
definition's instances call through the binding.

A module's interface binding and the binding implementing it (a
`Proxy` with a private inner binding) are one variable
(`design/module_system.md`). The index joins them
(`StaticCallees::join`, at `check_sig` and at a module's decode;
`unjoin` when its body retires), so `mark_connect_target` refuses a
write to either while a call holds either. A write marks only the
binding it names, whenever it compiles, and takes that binding's
typing (the value restriction, a generic binding holding the write to
its generality). Static resolution reads the variable when it binds a
call (`CompileCtx::rebinds`): a call through either binding of a pair
dispatches at run time where this batch writes either or any compile
has, so a sibling module's write, which its own compile task marks,
reaches the implementation's calls whichever check ran first. The
image carries no join: a module's decode joins its pairs again.

A dynamic module's reload compiles while the body it replaces is set
aside: that body goes with a load that compiles, so its holds are left
out of the refusal while the new source compiles
(`StaticCallees::set_aside`, the holds a `Refs::holders` walk finds, each
counted once), and count again when the guard drops, which a load that
fails leaves running.

The image carries holds, never the index (registration format 104).
A `CallSite` writes the bindings it holds, an alias `Bind` its one, a
`FusedKernel` its `(binding, call)` pairs; each holds them again at
decode. An instance body the image decodes lazily is held for by the
imaged site in front of it: the instance table's row carries the body's
own holds (`InstanceRefs::holds`, from the `Refs::stopping_at_callees`
walk that collects its reads), and an imaged site decoded outside every
decoding instance holds its whole tree's (`ImagedRefs::reach`) for as
long as it lives. A site decoded inside a decoding instance holds
nothing for its tree: the site that decoded it already does.

Pins: `lang::types::{a_deleted_static_call_releases_its_callee,
a_reloaded_module_releases_its_static_callee,
a_reload_may_write_what_the_replaced_body_calls,
a_write_through_an_interface_reaches_a_later_static_call,
an_alias_holds_its_callee_while_its_instance_lives}`,
`lang::modules::{a_write_through_an_interface_is_refused_while_its_body_calls_it,
a_write_inside_a_module_is_refused_while_its_interface_is_called,
a_body_write_reaches_a_call_through_its_interface,
a_write_through_an_interface_reaches_the_bodys_call,
a_write_through_an_interface_reaches_the_bodys_alias,
a_body_write_reaches_a_later_load_through_its_interface,
a_write_through_an_interface_reaches_a_later_load,
a_body_write_keeps_a_generic_interface_generic,
a_write_through_a_generic_interface_keeps_the_body_generic,
a_load_cannot_narrow_a_written_generic_interface,
a_reload_may_write_what_an_old_instance_calls,
a_body_write_reaches_a_call_through_its_interface_in_an_instance,
a_write_through_an_interface_outlasts_its_arms_sleep,
a_write_through_an_interface_outlasts_a_sleep_in_an_instance}`,
`lang::image::{a_restored_static_call_holds_its_callee_while_it_lives,
a_restored_interface_pair_calls_what_was_written}`.

## The rules in brief

**Session images** (`design/program_image.md`): the shell caches the
session state before any cycle (`graphix-compiler/src/image/` over
the session core in `graphix-types/src/image/`) under
`$XDG_CACHE_HOME/graphix/registration/<build-id>/<key>.img`: the
registration entry (the package root compiled under fixed flags; key =
image format + root; the build id covers the packages compiled in, and
an executable without one has no cache) and, for a script, the program
entry (the program compiled too; key adds the script's path or an
embedded program's text, the flags and `GRAPHIX_MODPATH`; the entry
records every place its module resolution looked, each file read and each
found absent (`expr::Probes`), and a load re-verifies them). The
runtime restores the first of the program entry and the registration
entry that reads, else compiles; an entry that fails to read leaves the
session untouched, and whatever was compiled is written, except a
program that asked for fusion where the JIT does not build. `--no-cache`
disables the cache, `--warm` writes and exits (failing when it cannot);
on Unix the graphix/registration directories, build directory and entry
must belong to the effective user and forbid group/other writes, and the
cache base must belong to that user and forbid other writes (group write,
a user private group's umask, is fine: each entry is checked when
opened). The cache base may be a symlink chain owned by that user to such
a directory; it is checked before creating anything beneath it.
Managed directories and entries refuse symlinks; new directories and
files use 0700 and 0600. A run's first refusal prints one stderr line
(`cache::report`). The collector skips untrusted paths;
the header carries the ISA, the build's fingerprint (its helpers,
libcalls and version, `build_fingerprint`), refused on a mismatch as the
ISA is, and a checksum of everything after it
(`image::seal`), so a corrupted entry is a failed read, never decoded. A script compiles at runtime
construction (`GXConfig::program`, `GXHandle::program`), never through
`load`. The package root compiles with fusion off. A fused region
travels as its wrapper's `BodyRecord` (`fusion/emit/record.rs`):
machine code, relocations by symbolic target and constants by recipe;
every JIT function is installed from its record through
`define_function_bytes`, cold and warm alike, and every process
address the code refers to is an imported data symbol (`BodyCx::
const_ptr`), never an immediate. A restored kernel enters no cache.
Every
imaged node kind owns an `Update::image_encode` / `image_decode` pair
in its own file; a kind without one fails the write (`image::NOT_IMAGED`,
logged) and the shell runs cold, never a partial image. Every shared
object (expressions, types, function types, origins, paths, handlers,
resolution cells, type variables, map nodes, definitions' check tables)
is written once, in the
definitions area after the body and the heap (`ImageEncoder::finish`),
and every occurrence of it, the first included, is a reference to the
ordinal its first sight assigned; the trailer maps ordinals to
definition offsets, and a reference to an object not built yet decodes
it from its offset, so any part of the image decodes in any order. An
occurrence costs its reference whatever was measured or written
before it, so every `encoded_len` under a session is exact and a
derived `Pack` may frame an image object.
Types and function types are keyed by their canonical bytes with every
shared leaf by identity (`Type::content_key`), so equal types decode to
one value. An expression is keyed by the first expression seen with its
id and contents (`image::expr_key`), so a node's spec shares its def
body's definition.
Everything a session encodes must be borrowed from the context and
root nodes for the whole session. A program image writes instance
bodies to a heap after the eager part with an instance table, which
holds each instance's own reads and its callees by instance; a call
site keeps `Callee::Imaged` and decodes the body on its first
dispatch, synchronously, through `ExecCtx::image_decoder`; an imaged
site holds its callee's flat reads under its boundary until the callee
decodes, whose nodes then register their own; a builtin callee travels as its own bytes:
every `Apply` owns `image_encode` and every `BuiltIn` an
`image_decode` (no defaults — a builtin without a codec does not
compile), wrapper payloads implement `graphix_package_core::ImageState`
(`unit_image_state!` / `pack_image_state!` for the common shapes), a
resident `TagValue` decodes as phantom, a bind id created with
`ctx.rt.ref_var` is re-registered at decode, and state that exists only
once a cycle ran refuses the write with `NOT_QUIESCENT`.
Compiler ids are `image_id!` (the compiler's `atomic_id!` plus
relocation); netidx's ids and wire format are untouched. A definition
built by Rust at runtime is `DefOrigin::Runtime` and is never imaged.
Pins: `stdlib/graphix-tests/src/lang/image.rs`.

An image object of a type the core does not know rides `image::Foreign` and
the session's extension (`image::Compiled`, `image::Restored` in the compiler).
