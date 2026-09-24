// A tolerant highlighting grammar, not a replacement for compose-syntax.
// Keeping expressions as token groups lets highlighting survive incomplete code.
module.exports = grammar({
  name: 'compose',
  extras: $ => [/[ \t\n\r\v\f]/, $.line_comment, $.doc_comment, $.block_comment],
  word: $ => $.identifier,
  rules: {
    source_file: $ => repeat($._token),
    _token: $ => choice(
      $.identifier, $.number, $.boolean, $.string, $.field,
      $.parentheses, $.brackets, $.braces, $.operator,
      'as', 'break', 'continue', 'else', 'enum', 'for', 'if', 'import',
      'in', 'let', 'loop', 'mut', 'ref', 'pub', 'return', 'while', 'match',
      'is', 'fn', ',', ';', ':', '::', '.',
    ),
    parentheses: $ => seq('(', repeat($._token), ')'),
    brackets: $ => seq('[', repeat($._token), ']'),
    braces: $ => seq('{', repeat($._token), '}'),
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
