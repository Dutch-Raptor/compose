; Only file-level, non-generic, zero-parameter main functions identify check roots.
(source_file
  (function_definition
    name: (identifier) @run
    . parameters: (parameter_list "(" . ")"))
  (#eq? @run "main")
  (#set! tag compose-check))
