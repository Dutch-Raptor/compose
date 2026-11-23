# T-0094: Associated-path lookup lowers into a throwaway solver and uses the result in the body's solver

Status: open

Severity: medium-high. Standards: misuse resistance (the abstraction's documented contract is
violated; swallowed diagnostics); design process (silent workaround).

`compose-types/src/body/associated.rs:158-163` calls `ty.lower(&mut TypeResolver::new(), ..)` and
then `self.solver.declares_interface(&ty, ..)` and `supports_interface`. `solver.rs:425-427`
documents that types with variables or error holes belong exclusively to the session that created
them and that passing one to another session is misuse that panics. The throwaway has an empty
interface environment, and the well-formedness obligations (`declared.rs:292`), missing-projection
diagnostics (`solver/projections.rs:249-266`), and fresh variables that lowering adds to it are
dropped. If the owner is a concrete projection, the throwaway returns a variable from its own store
and `self.solver.head()` indexes it in the body's store, so `ScopedIdStore` panics with "ID belongs
to a different store" (`compose-utils/src/id.rs:170`). The contract violation and dropped
diagnostics are confirmed; the panic is plausible.

Fix sketch: lower into `self.solver`, or add a solver-free query that matches a `DeclaredType`
owner against interface evidence; remove `TypeResolver::new` from production paths (see T-0104).
