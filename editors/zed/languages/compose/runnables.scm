; Only file-level, non-generic, zero-parameter main functions are entry points.
(source_file
  (function_definition
    name: (identifier) @run
    . parameters: (parameter_list "(" . ")"))
  (#eq? @run "main")
  (#set! tag compose-main))
