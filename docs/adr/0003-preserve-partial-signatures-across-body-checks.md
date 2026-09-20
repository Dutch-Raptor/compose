# Preserve partial signatures across independent body checks

Compose retains the known portions of a function declaration when an annotation
is invalid or missing, so callers can still use its known parameter types, return
type, and surrounding structure. Unavailable portions carry the declaration's
original error across body checks instead of rejecting the whole signature or
emitting another error at each use; declaration error identity must therefore be
portable even though inference variables remain body-local.
