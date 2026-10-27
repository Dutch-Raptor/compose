# Lexical items and file-scoped extension activation

Status: accepted. Member-collision rules are superseded by
[ADR 0032](0032-core-iterator-extensions-activate-by-default.md).

The declaration- and activation-time collision prohibitions below are historical.
ADR 0032 permits coexistence, gives inherent members lookup priority, and diagnoses
ambiguous interface/extension lookup at the use site. The remaining scope, privacy,
selection, and qualification rules continue to apply.

Module-system clarification: the [LSP completion plan](../lsp-completion-plan.md)
replaces physical-file explicit activation with logical-module activation.
Inline and file-backed modules behave alike; explicit activation applies to the
module's ordinary blocks, not automatically to child modules. Block-local
explicit activation remains deferred and must be supported by the scope model.

Class, inherent-implementation, and extension declarations may occur in any lexical
block. They are hoisted across that entire block rather than taking effect in runtime
statement order. Only module-scoped items may be exported; applying `pub` to a local item
is an error.

A block-local nominal declaration has one compile-time identity associated with its
source declaration. Re-entering a function, loop, or branch does not create a new runtime
type identity. Local items do not capture enclosing runtime values or generic parameters;
each item declares every generic parameter it uses.

A nested inherent implementation augments its target only within its lexical scope. It
does not permanently add members to the type outside that block, and it remains legal
only in the target class's home module. Disjoint scopes may therefore define different
local inherent members with the same name, while overlapping visible definitions are
duplicates.

An extension declaration is implicitly active wherever the declaration itself is
visible. A local extension is active throughout its enclosing block, and a module-scoped
extension is active throughout its defining source file. Activating an extension imported
from elsewhere uses a source-file-scoped `use extension` directive and is independent of
textual order. The directive accepts either a fully qualified path or an extension name
made available by an ordinary import; using an extension does not itself import a name.
Conflicting active extensions are diagnosed at their declarations or use directives;
import and use order never choose a winner.

`use extension path::{member, ...}` activates only the listed receiver methods or
associated functions; an optional concrete target further narrows a generic extension.
Members omitted from the list remain available through qualified extension access. Full
activation is atomic, so any conflicting member rejects the entire use rather than
silently activating a subset. Inclusion lists are stable when a library later adds new
extension members.

A module-scoped extension remains implicitly fully active in its defining file unless an
explicit `use extension` for that same extension supplies a member selection, which
replaces the implicit full activation. A local extension remains implicitly fully active
throughout its block.

Extensions may contribute both receiver methods and associated functions. Neither may
conflict with an inherent member of the target type. A later version of the target that
adds such an inherent member consequently makes the extension invalid rather than
silently changing member resolution. Receiver methods and associated functions share one
non-overloaded callable-member namespace, while fields occupy a separate namespace.
Qualified access through the extension's own path always works without activation;
activation enables lookup through the target type or value. Associated constants and
static fields are outside the initial class and extension design. Inherent implementation
blocks have no visibility modifier; extension blocks and their members have independent
visibility because importing an extension and calling one of its members are separate
permissions.

When a nested inherent implementation introduces a callable name that conflicts with an
extension active in that lexical scope, the nested member is diagnosed as the declaration
that introduced the conflict. The extension remains valid in scopes where the local
inherent member is absent.

Importing an interface makes its coherently implemented members candidates in the same
file. An extension activation that would introduce a same-named candidate is rejected;
neither provider is selected by use order, and both remain available by qualification.
