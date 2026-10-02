# Compose interface semantics lead native adaptation

Status: accepted.

Compose's general interface semantics take priority over automatic generation from
existing Rust traits. The interface milestone supports Compose-defined conversion
interfaces and implementations, plus explicitly registered conversions between
native types. Making a Compose-defined implementation satisfy an actual Rust trait
bound is outside the current roadmap. Native metadata and callable adapters may
be redesigned where Rust trait-object requirements conflict with Compose's model.

`From` and `Into` conversions require explicit calls; expected types may guide those
calls but do not insert conversions. `U: concrete From<T>` provides `T: Into<U>` through a
blanket implementation. General interface design must permit static use without
requiring every interface to support existential values; unsupported existential
use receives a diagnostic. Conditional implementations are a general facility, with
the conversion blanket declared by the library owning `Into`; it must also be usable
from declared bounds in generic bodies. Mixed-interface existential values expose
dynamic members; concrete members and evidence follow ADRs 0019 and 0021.

Conversions follow ordinary Compose value semantics, preserving class aliases and
introducing no move checking or binding invalidation. Native adapters must explicitly
supply compatible ownership behavior rather than automatically introducing cloning.
`From` carries a documented infallible, meaning-preserving conversion contract.
Fallible conversion interfaces and their enum/`Result` prerequisites are out of scope.
