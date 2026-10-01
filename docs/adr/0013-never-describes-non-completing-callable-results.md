# Never describes non-completing callable results

Compose introduces the uninhabited bottom type `!` so ordinary native functions,
source functions, and indirect calls can express guaranteed non-completion through
their result types. Directional compatibility permits ! in any expected result
position, including a same-parameter function result, without equating it with the
expected type. This replaces the earlier exclusion of source-level Never while
retaining completion tracking for control-flow checking and diagnostics.

Unreachable source remains checked and produces one warning per contiguous region,
but does not widen a lambda's inferred ! or change an enclosing non-completing
result. Unreachable returns still obey a declared return expectation. Panic uses
the existing traced runtime-failure channel; recovery is deferred.
