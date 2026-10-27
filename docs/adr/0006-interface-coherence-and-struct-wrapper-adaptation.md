# Interface coherence and struct-wrapper adaptation

Status: accepted. The extension collision policy below is superseded by
[ADR 0032](0032-core-iterator-extensions-activate-by-default.md), which permits
coexisting providers and requires qualification for ambiguous lookup.

Compose has one category of interface implementation. An implementation is globally
discoverable and is legal only when its statically analysed coherence unit owns the
interface or the target type. This orphan rule gives implicit interface use one stable
meaning throughout a program. The initial coherence unit is one module/source file. A
future package or crate boundary may make several modules one unit, allowing
implementations to live in separate files without weakening the ownership rule.
The module-completion milestone now adopts a Compose package as that unit; see
[ADR 0017](0017-package-coherence-and-module-privacy.md).

Compose does not provide extension-interface implementations, locally selected interface
witnesses, or a dedicated `newtype` declaration. Once ordinary nominal structs exist, a
one-field wrapper can adapt a foreign type to a foreign interface through an ordinary
coherent implementation. That wrapper behaves like every other struct; it receives no
special representation, conversion, delegation, or runtime rules merely because it has
one field.

Method extensions remain separate. They may add explicitly activated methods to a type,
but they do not implement interfaces, alter operators, or satisfy interface bounds.

A coherent implementation is globally selected, but its interface must be imported before
its members participate in dot or target-qualified lookup. Inherent callables win over
same-named interface members; the interface operation remains available through interface
qualification. A visible interface member instead blocks activation of a conflicting
extension member. These rules apply equally to receiver methods and associated functions.
When an interface-qualified associated function does not name its target type, such as
`Default::default()`, ordinary expected-type inference must determine `Self`; ambiguous
calls require an annotation.
