# A small language core with library-provided implementations

Status: accepted and implemented for the initial core.

Compose will define a small core of primitives and interfaces used by language
semantics. Libraries supplied through `World` add type definitions and interface
implementations using the shared representation owned by `compose-typeinfo`.
This keeps the standard library replaceable without making fundamental language
requirements, such as branching, depend on an arbitrary library-selected type.

Initially Bool, Int, and String are core types, with Unit and function types
intrinsic to the language. Keeping literal types in core avoids requiring general
interface checking and literal conversion during this foundation work. The later
direction is library-defined construction from integer, float, and string
literals, with a default type for each literal category. Float support and those
conversion interfaces are deferred; the initial Vec iteration stopgap also avoids
requiring an iteration interface.
