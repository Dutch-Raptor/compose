# Classes are final, non-null reference records

Status: accepted.

Compose classes are final, non-null nominal reference types whose instance data is
heap allocated, so assignment, parameters, and returns may create aliases to the same
instance. Classes do not support inheritance; interfaces and interface values provide
polymorphism, leaving value-semantic records available for a future `struct` concept.
The built-in `is` operation observes reference identity; value equality remains an
interface-defined operation rather than implicitly comparing identity or fields. Generic
class parameters are invariant. Initial classes have neither destructuring patterns nor
destructors/finalizers; fields are read explicitly and lifetime is managed by the garbage
collector. A generic class may also have inherent implementations for concrete
instantiations, without specialization or most-specific implementation selection. Class
bodies contain fields only, and implementation blocks contain behavior. Recursive and
mutually recursive class declarations are valid because fields hold references; all fields
must still receive explicit non-null values during construction. Empty classes are valid
and each construction creates a distinct identity.

Assignment, parameter passing, and return copy a class reference and preserve its
identity. Compose provides no blanket `clone` method. Cloning is available only through an
explicit interface implementation supplied for the type. Implementations should perform a
deep clone where feasible but may intentionally retain shared references. Each
implementation documents its concrete identity and sharing behavior; the language does
not attempt to prove cloning depth.
