# T-0048: compose-utils typed-ID macros let any crate forge identities

Status: open

Severity: medium. Standards: layers and contracts (typed identifiers: raw conversion stays at the
owning module's seam); comments and documentation (never promise unenforced behavior).

In `compose-utils/src/id.rs`: `define_id!` emits a public `impl From<NonZeroU64>` (`117-134`),
and a blanket `Id` impl covers every `From<NonZeroU64>` type (`283-287`); `define_dense_id!`
gives `from_index` and `index` the type's own visibility (`155-169`); the `DenseId::from_index`
trait method is public, only `doc(hidden)` (`178-193`). `define_scoped_id!` documents that its IDs
"can only be constructed through the store interface" (`250-253`), but `IdDomain: From<NonZeroU64>`
is public (`388-392`) and `ScopedId::from_offset` is a public trait method (`403-405`), so any
crate can forge a scoped ID for any domain and offset. Every consumer of a public ID type can mint
arbitrary IDs, defeating the reason the newtypes exist. The one hand-rolled ID outside these
helpers is `FileId(NonZeroU16)` in `compose-syntax/src/file.rs:257`, which has its own lease table.

Fix sketch: generate construction as a private associated function or behind a sealed token held
by the owning module; make `IdDomain` construction crate-private; seal `ScopedId` and `DenseId`;
if full sealing is impractical inside `macro_rules!`, correct the documentation.
