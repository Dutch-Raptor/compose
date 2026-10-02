// A tolerant editor grammar, not a replacement for compose-syntax.
// Declarations are structured for navigation; expressions remain token groups so
// highlighting and later text objects survive incomplete code.
module.exports = grammar({
  name: 'compose',
  extras: $ => [/[ \t\n\r\v\f]/, $.line_comment, $.doc_comment, $.block_comment],
  word: $ => $.identifier,
  rules: {
    source_file: $ => repeat($._item),
    _item: $ => choice(
      $.class_declaration,
      $.extension_declaration,
      $.interface_declaration,
      $.impl_block,
      $.function_definition,
      $.function_declaration,
      $.module_declaration,
      $.use_declaration,
      $._token,
    ),
    class_declaration: $ => prec(2, seq(
      optional('pub'),
      'class',
      field('name', $.identifier),
      optional($.type_parameters),
      field('body', $.braces),
    )),
    extension_declaration: $ => prec(2, seq(
      optional('pub'),
      'extension',
      field('name', $.identifier),
      optional($.type_parameters),
      'for',
      field('target', $.type),
      optional($.where_clause),
      field('body', $.braces),
    )),
    interface_declaration: $ => prec(2, seq(
      optional('pub'),
      'interface',
      field('name', $.identifier),
      optional($.type_parameters),
      optional($.where_clause),
      field('body', $.braces),
    )),
    impl_block: $ => prec(2, seq(
      'impl',
      optional($.type_parameters),
      choice(
        seq(field('interface', $.type), 'for', field('target', $.type)),
        field('target', $.type),
      ),
      optional($.where_clause),
      field('body', $.braces),
    )),
    function_definition: $ => prec(2, seq(
      $._function_header,
      field('body', $.braces),
    )),
    function_declaration: $ => prec(2, seq($._function_header, ';')),
    _function_header: $ => prec(2, seq(
      optional('pub'),
      optional('concrete'),
      'fn',
      field('name', $.identifier),
      optional($.type_parameters),
      field('parameters', $.parameter_list),
      optional(seq('->', field('return_type', $.type))),
      optional($.where_clause),
    )),
    parameter_list: $ => seq('(', optional(seq(
      $.parameter, repeat(seq(',', $.parameter)), optional(','),
    )), ')'),
    parameter: $ => seq(
      optional('ref'), optional('mut'), optional('...'),
      field('pattern', choice($.identifier, $.brackets, $.braces, $.parentheses)),
      optional(seq(':', field('type', $.type))),
      optional(seq('=', field('default', $.default_value))),
    ),
    // Defaults remain tolerant expression token groups. The compiler, not this
    // editor grammar, validates which defaults and parameter modes are legal.
    default_value: $ => repeat1(choice(
      $.identifier, $.number, $.boolean, $.string, $.field,
      $.parentheses, $.brackets, $.braces, $.operator, '::', ':',
      'self', 'root', 'super', '_',
    )),
    module_declaration: $ => prec(2, seq(
      optional('pub'), 'mod', field('name', $.identifier),
      choice(';', field('body', $.braces)),
    )),
    // Optional terminators keep the next declaration visible while an import
    // group is being edited. Missing delimiters are diagnosed by the compiler.
    use_declaration: $ => prec.right(2, seq(
      optional('pub'), 'use', field('tree', $.use_tree), optional(';'),
    )),
    use_tree: $ => choice($.use_group, $.use_path, $.use_leaf),
    use_group: $ => prec.right(seq('{', optional(seq(
      $.use_tree, repeat(seq(',', $.use_tree)), optional(','),
    )), optional('}'))),
    use_path: $ => seq(field('name', $._path_segment), '::', field('rest', $.use_tree)),
    use_leaf: $ => prec.right(seq(field('name', $._path_segment), optional(seq('as', field('alias', $.identifier))))),
    _path_segment: $ => choice($.identifier, alias('root', $.identifier), alias('self', $.identifier), alias('super', $.identifier)),
    where_clause: $ => seq('where', $.where_bound, repeat(seq(',', $.where_bound)), optional(',')),
    where_bound: $ => seq(
      field('target', $.type), ':', optional('concrete'), field('constraint', $.type),
      repeat(seq('+', optional('concrete'), field('constraint', $.type))),
    ),
    type_parameters: $ => seq('<', $.identifier, repeat(seq(',', $.identifier)), optional(','), '>'),
    type_arguments: $ => seq('<', $.type, repeat(seq(',', $.type)), optional(','), '>'),
    type: $ => prec.right(choice(
      $.never_type, $.unit_type, $.inferred_type, $.function_type,
      seq($.type_path, optional($.type_arguments)),
    )),
    never_type: _ => '!',
    unit_type: _ => seq('(', ')'),
    inferred_type: _ => '_',
    type_path: $ => seq($._path_segment, repeat(seq('::', $._path_segment))),
    function_type: $ => seq(
      alias('Fn', $.identifier), $.function_type_parameters, '->', field('result', $.type),
    ),
    function_type_parameters: $ => seq('(', optional(seq(
      $.function_type_parameter, repeat(seq(',', $.function_type_parameter)), optional(','),
    )), ')'),
    function_type_parameter: $ => seq(
      optional('mut'), optional('...'),
      optional(seq(field('name', $.identifier), '?', ':')),
      field('type', $.type),
    ),
    _token: $ => choice(
      $.identifier, $.number, $.boolean, $.string, $.field,
      $.parentheses, $.brackets, $.braces, $.operator,
      'as', 'break', 'class', 'continue', 'else', 'enum', 'extension', 'for',
      'if', 'impl', 'import', 'in', 'interface', 'let', 'loop', 'match', 'mut',
      'ref', 'pub', 'return', 'self', 'root', 'super', 'while', 'is', 'fn',
      'mod', 'use', 'where', 'concrete', '_', '?', ',', ';', ':', '::', '.',
    ),
    parentheses: $ => seq('(', repeat($._item), ')'),
    brackets: $ => seq('[', repeat($._item), ']'),
    braces: $ => seq('{', repeat($._item), '}'),
    // Compose allows keywords as field names directly after a dot.
    field: $ => prec(1, seq('.', field('name', alias(token.immediate(/[\p{L}_][\p{L}\p{N}_]*/), $.identifier)))),
    identifier: _ => /[\p{L}_][\p{L}\p{N}_]*/,
    number: _ => /[0-9]+(\.([0-9]+([eE][+-]?[0-9]+)?|[eE][+-]?[0-9]+))?/,
    boolean: _ => choice('true', 'false'),
    string: $ => seq('"', repeat(choice($.string_content, $.escape_sequence)), '"'),
    string_content: _ => token.immediate(/[^"\\]+/),
    escape_sequence: _ => token.immediate(/\\(.|\n|\r)/),
    line_comment: _ => token(seq('//', /[^\n\r\v\f\u0085\u2028\u2029]*/)),
    doc_comment: _ => token(prec(1, seq('///', /[^\n\r\v\f\u0085\u2028\u2029]*/))),
    block_comment: _ => token(seq('/*', /[^*]*\*+([^/*][^*]*\*+)*/, '/')),
    operator: _ => choice(
      '==', '!=', '+=', '-=', '−=', '*=', '/=', '->', '−>', '=>',
      '...', '..=', '..', '<=', '>=', '||', '|=', '&&', '&=', '~=', '^=',
      '*', '+', '-', '/', '%', '$', '#', '@', '^', '`', "'", '!', '~', '|', '&', '>', '<', '=',
    ),
  },
});
