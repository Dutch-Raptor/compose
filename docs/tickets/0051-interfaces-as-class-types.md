# T-0051: Interfaces are registered as runtime class types with name-derived identity

Status: open

Severity: low-medium. Standards: layers and contracts (domain vocabulary: CONTEXT.md defines a
class as a final, non-null user-defined reference type).

`compose-library/src/lib.rs:83, 185` and `compose-library/src/interfaces.rs:460, 623-627, 694`
model `Display`, `PartialEq`, `From`, and `Into` with `Type::class(..)`, and `ClassTypeData.identity`
is `TypeName::new(name)` (`compose-library/src/foundations/types/ty.rs:94-104`). A source class
named `Display` gets the same `TypeName` as the interface, and `Type::eq` (`ty.rs:71-82`) compares
them equal.

Fix sketch: add an interface variant to `TypeData`, or stop publishing interfaces into the
runtime scope (the resolution environment can come from `type_info`); derive class identity from
a unique declaration identity rather than the name.
