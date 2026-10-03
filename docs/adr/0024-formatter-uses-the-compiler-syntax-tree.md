# Formatter uses the compiler syntax tree

Compose's CLI and LSP formatter share an engine built on the compiler's lossless
syntax tree. The compiler tree preserves comments and whitespace while representing
expression structure; the tolerant Tree-sitter editor grammar does not provide the
same authoritative structure. Formatting must preserve parsing and documentation
attachment, including cases where moving a newline changes how a class literal is
recognized, and must be idempotent. This keeps formatting independent of type checking
and module reachability while giving CLI and editor users the same result.
