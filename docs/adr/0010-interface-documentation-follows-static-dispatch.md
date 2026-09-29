# Interface documentation follows static dispatch

Status: accepted.

Documentation for an interface method and documentation for a concrete implementation
serve different purposes. Compose tooling shows the interface method's general contract
and supplements it with implementation-specific documentation whenever static method
resolution identifies that implementation. Generic calls and erased interface values show
only documentation justified by their static information. Implementation documentation is
optional; its absence is never a type error, though documentation policy may be enforced
separately by linting or package-publishing rules.
