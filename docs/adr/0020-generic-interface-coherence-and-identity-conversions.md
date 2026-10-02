# Generic interface coherence and identity conversions

Status: accepted.

Compose rejects overlapping interface implementations without specialization or
priority, including direct implementations that overlap conditional blankets. This
keeps conversion behavior coherent regardless of the call path. The library supplies
`From<T> for T`, with identity `Into` supplied by the ordinary conversion blanket;
identity conversion preserves ordinary value semantics and class references rather
than cloning, and cannot be overridden.

For generic interfaces, owning a nominal type in an interface argument can authorize
an implementation in addition to owning the interface or implementing type. This
permits a package owning `MyRecord` to implement foreign `From<MyRecord>` for foreign
`String`. It extends ADR 0006's ownership policy. For a foreign interface, inspect
the implementing type followed by interface arguments; require an outer nominal
declaration owned by the current package and prohibit uncovered implementation
parameters before the first such slot. Foreign containers do not inherit ownership
from their arguments, and there are no transparent-container exceptions initially.

Overlap checking is conservative: potentially overlapping target and applied-interface
patterns are rejected rather than using currently absent bound implementations to
prove disjointness. This preserves coherence as implementations are added later.
