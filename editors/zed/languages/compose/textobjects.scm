(function_definition
  body: (braces) @function.inside) @function.around

[
  (class_declaration body: (braces) @class.inside)
  (extension_declaration body: (braces) @class.inside)
  (interface_declaration body: (braces) @class.inside)
  (impl_block body: (braces) @class.inside)
] @class.around

[(line_comment) (doc_comment) (block_comment)]+ @comment.around
