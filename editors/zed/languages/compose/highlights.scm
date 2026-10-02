(identifier) @variable
((identifier) @type
  (#match? @type "^[A-Z]"))
((identifier) @type.builtin
  (#match? @type.builtin "^(Bool|Int|bool|int|Vec|Fn)$"))
((identifier) @function . (parentheses))
("fn" . (identifier) @function)
(function_definition name: (identifier) @function)
(function_declaration name: (identifier) @function)
(parameter pattern: (identifier) @variable.parameter)
(function_type_parameter name: (identifier) @variable.parameter)
(type_path (identifier) @type .)
(never_type) @type.builtin
(unit_type) @type.builtin
(class_declaration name: (identifier) @type)
(extension_declaration name: (identifier) @type)
(interface_declaration name: (identifier) @type)
(field name: (identifier) @property)
((field name: (identifier) @function) . (parentheses))

(number) @number
(boolean) @boolean
(string) @string
(escape_sequence) @string.escape
(line_comment) @comment
(block_comment) @comment
(doc_comment) @comment.doc

["as" "break" "class" "continue" "else" "enum" "extension" "for"
 "if" "impl" "import" "in" "interface" "let" "loop" "match" "mut"
 "ref" "pub" "return" "self" "root" "super" "while" "is" "fn"
 "mod" "use" "where" "concrete"] @keyword
(operator) @operator
["(" ")" "[" "]" "{" "}"] @punctuation.bracket
["," ";" ":" "::" "."] @punctuation.delimiter
["->" "..." "=" "+" "?"] @operator
