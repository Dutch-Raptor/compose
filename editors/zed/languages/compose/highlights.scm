(identifier) @variable
((identifier) @type
  (#match? @type "^[A-Z]"))
((identifier) @type.builtin
  (#match? @type.builtin "^(Bool|Int|bool|int|Vec|Fn)$"))
((identifier) @function . (parentheses))
("fn" . (identifier) @function)
(field name: (identifier) @property)
((field name: (identifier) @function) . (parentheses))

(number) @number
(boolean) @boolean
(string) @string
(escape_sequence) @string.escape
(line_comment) @comment
(block_comment) @comment
(doc_comment) @comment.doc

["as" "break" "continue" "else" "enum" "for" "if" "import"
 "in" "let" "loop" "mut" "ref" "pub" "return" "while" "match"
 "is" "fn"] @keyword
(operator) @operator
["(" ")" "[" "]" "{" "}"] @punctuation.bracket
["," ";" ":" "::" "."] @punctuation.delimiter
