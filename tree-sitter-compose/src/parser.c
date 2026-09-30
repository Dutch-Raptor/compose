#include <tree_sitter/parser.h>

#if defined(__GNUC__) || defined(__clang__)
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wmissing-field-initializers"
#endif

#define LANGUAGE_VERSION 14
#define STATE_COUNT 242
#define LARGE_STATE_COUNT 103
#define SYMBOL_COUNT 108
#define ALIAS_COUNT 0
#define TOKEN_COUNT 86
#define EXTERNAL_TOKEN_COUNT 0
#define FIELD_COUNT 6
#define MAX_ALIAS_SEQUENCE_LENGTH 8
#define PRODUCTION_ID_COUNT 22

enum {
  sym_identifier = 1,
  anon_sym_pub = 2,
  anon_sym_class = 3,
  anon_sym_extension = 4,
  anon_sym_for = 5,
  anon_sym_interface = 6,
  anon_sym_impl = 7,
  anon_sym_fn = 8,
  anon_sym_DASH_GT = 9,
  anon_sym_LT = 10,
  anon_sym_COMMA = 11,
  anon_sym_GT = 12,
  anon_sym_as = 13,
  anon_sym_break = 14,
  anon_sym_continue = 15,
  anon_sym_else = 16,
  anon_sym_enum = 17,
  anon_sym_if = 18,
  anon_sym_import = 19,
  anon_sym_in = 20,
  anon_sym_let = 21,
  anon_sym_loop = 22,
  anon_sym_match = 23,
  anon_sym_mut = 24,
  anon_sym_ref = 25,
  anon_sym_return = 26,
  anon_sym_self = 27,
  anon_sym_while = 28,
  anon_sym_is = 29,
  anon_sym_SEMI = 30,
  anon_sym_COLON = 31,
  anon_sym_COLON_COLON = 32,
  anon_sym_DOT = 33,
  anon_sym_LPAREN = 34,
  anon_sym_RPAREN = 35,
  anon_sym_LBRACK = 36,
  anon_sym_RBRACK = 37,
  anon_sym_LBRACE = 38,
  anon_sym_RBRACE = 39,
  aux_sym_field_token1 = 40,
  sym_number = 41,
  anon_sym_true = 42,
  anon_sym_false = 43,
  anon_sym_DQUOTE = 44,
  sym_string_content = 45,
  sym_escape_sequence = 46,
  sym_line_comment = 47,
  sym_doc_comment = 48,
  sym_block_comment = 49,
  anon_sym_EQ_EQ = 50,
  anon_sym_BANG_EQ = 51,
  anon_sym_PLUS_EQ = 52,
  anon_sym_DASH_EQ = 53,
  anon_sym_EQ = 54,
  anon_sym_STAR_EQ = 55,
  anon_sym_SLASH_EQ = 56,
  anon_sym_GT2 = 57,
  anon_sym_EQ_GT = 58,
  anon_sym_DOT_DOT_DOT = 59,
  anon_sym_DOT_DOT_EQ = 60,
  anon_sym_DOT_DOT = 61,
  anon_sym_LT_EQ = 62,
  anon_sym_GT_EQ = 63,
  anon_sym_PIPE_PIPE = 64,
  anon_sym_PIPE_EQ = 65,
  anon_sym_AMP_AMP = 66,
  anon_sym_AMP_EQ = 67,
  anon_sym_TILDE_EQ = 68,
  anon_sym_CARET_EQ = 69,
  anon_sym_STAR = 70,
  anon_sym_PLUS = 71,
  anon_sym_DASH = 72,
  anon_sym_SLASH = 73,
  anon_sym_PERCENT = 74,
  anon_sym_DOLLAR = 75,
  anon_sym_POUND = 76,
  anon_sym_AT = 77,
  anon_sym_CARET = 78,
  anon_sym_BQUOTE = 79,
  anon_sym_SQUOTE = 80,
  anon_sym_BANG = 81,
  anon_sym_TILDE = 82,
  anon_sym_PIPE = 83,
  anon_sym_AMP = 84,
  anon_sym_EQ2 = 85,
  sym_source_file = 86,
  sym__item = 87,
  sym_class_declaration = 88,
  sym_extension_declaration = 89,
  sym_interface_declaration = 90,
  sym_impl_block = 91,
  sym_function_definition = 92,
  sym_type_parameters = 93,
  sym_type_arguments = 94,
  sym_type = 95,
  sym__token = 96,
  sym_parentheses = 97,
  sym_brackets = 98,
  sym_braces = 99,
  sym_field = 100,
  sym_boolean = 101,
  sym_string = 102,
  sym_operator = 103,
  aux_sym_source_file_repeat1 = 104,
  aux_sym_type_parameters_repeat1 = 105,
  aux_sym_type_arguments_repeat1 = 106,
  aux_sym_string_repeat1 = 107,
};

static const char * const ts_symbol_names[] = {
  [ts_builtin_sym_end] = "end",
  [sym_identifier] = "identifier",
  [anon_sym_pub] = "pub",
  [anon_sym_class] = "class",
  [anon_sym_extension] = "extension",
  [anon_sym_for] = "for",
  [anon_sym_interface] = "interface",
  [anon_sym_impl] = "impl",
  [anon_sym_fn] = "fn",
  [anon_sym_DASH_GT] = "->",
  [anon_sym_LT] = "<",
  [anon_sym_COMMA] = ",",
  [anon_sym_GT] = ">",
  [anon_sym_as] = "as",
  [anon_sym_break] = "break",
  [anon_sym_continue] = "continue",
  [anon_sym_else] = "else",
  [anon_sym_enum] = "enum",
  [anon_sym_if] = "if",
  [anon_sym_import] = "import",
  [anon_sym_in] = "in",
  [anon_sym_let] = "let",
  [anon_sym_loop] = "loop",
  [anon_sym_match] = "match",
  [anon_sym_mut] = "mut",
  [anon_sym_ref] = "ref",
  [anon_sym_return] = "return",
  [anon_sym_self] = "self",
  [anon_sym_while] = "while",
  [anon_sym_is] = "is",
  [anon_sym_SEMI] = ";",
  [anon_sym_COLON] = ":",
  [anon_sym_COLON_COLON] = "::",
  [anon_sym_DOT] = ".",
  [anon_sym_LPAREN] = "(",
  [anon_sym_RPAREN] = ")",
  [anon_sym_LBRACK] = "[",
  [anon_sym_RBRACK] = "]",
  [anon_sym_LBRACE] = "{",
  [anon_sym_RBRACE] = "}",
  [aux_sym_field_token1] = "identifier",
  [sym_number] = "number",
  [anon_sym_true] = "true",
  [anon_sym_false] = "false",
  [anon_sym_DQUOTE] = "\"",
  [sym_string_content] = "string_content",
  [sym_escape_sequence] = "escape_sequence",
  [sym_line_comment] = "line_comment",
  [sym_doc_comment] = "doc_comment",
  [sym_block_comment] = "block_comment",
  [anon_sym_EQ_EQ] = "==",
  [anon_sym_BANG_EQ] = "!=",
  [anon_sym_PLUS_EQ] = "+=",
  [anon_sym_DASH_EQ] = "-=",
  [anon_sym_EQ] = "−=",
  [anon_sym_STAR_EQ] = "*=",
  [anon_sym_SLASH_EQ] = "/=",
  [anon_sym_GT2] = "−>",
  [anon_sym_EQ_GT] = "=>",
  [anon_sym_DOT_DOT_DOT] = "...",
  [anon_sym_DOT_DOT_EQ] = "..=",
  [anon_sym_DOT_DOT] = "..",
  [anon_sym_LT_EQ] = "<=",
  [anon_sym_GT_EQ] = ">=",
  [anon_sym_PIPE_PIPE] = "||",
  [anon_sym_PIPE_EQ] = "|=",
  [anon_sym_AMP_AMP] = "&&",
  [anon_sym_AMP_EQ] = "&=",
  [anon_sym_TILDE_EQ] = "~=",
  [anon_sym_CARET_EQ] = "^=",
  [anon_sym_STAR] = "*",
  [anon_sym_PLUS] = "+",
  [anon_sym_DASH] = "-",
  [anon_sym_SLASH] = "/",
  [anon_sym_PERCENT] = "%",
  [anon_sym_DOLLAR] = "$",
  [anon_sym_POUND] = "#",
  [anon_sym_AT] = "@",
  [anon_sym_CARET] = "^",
  [anon_sym_BQUOTE] = "`",
  [anon_sym_SQUOTE] = "'",
  [anon_sym_BANG] = "!",
  [anon_sym_TILDE] = "~",
  [anon_sym_PIPE] = "|",
  [anon_sym_AMP] = "&",
  [anon_sym_EQ2] = "=",
  [sym_source_file] = "source_file",
  [sym__item] = "_item",
  [sym_class_declaration] = "class_declaration",
  [sym_extension_declaration] = "extension_declaration",
  [sym_interface_declaration] = "interface_declaration",
  [sym_impl_block] = "impl_block",
  [sym_function_definition] = "function_definition",
  [sym_type_parameters] = "type_parameters",
  [sym_type_arguments] = "type_arguments",
  [sym_type] = "type",
  [sym__token] = "_token",
  [sym_parentheses] = "parentheses",
  [sym_brackets] = "brackets",
  [sym_braces] = "braces",
  [sym_field] = "field",
  [sym_boolean] = "boolean",
  [sym_string] = "string",
  [sym_operator] = "operator",
  [aux_sym_source_file_repeat1] = "source_file_repeat1",
  [aux_sym_type_parameters_repeat1] = "type_parameters_repeat1",
  [aux_sym_type_arguments_repeat1] = "type_arguments_repeat1",
  [aux_sym_string_repeat1] = "string_repeat1",
};

static const TSSymbol ts_symbol_map[] = {
  [ts_builtin_sym_end] = ts_builtin_sym_end,
  [sym_identifier] = sym_identifier,
  [anon_sym_pub] = anon_sym_pub,
  [anon_sym_class] = anon_sym_class,
  [anon_sym_extension] = anon_sym_extension,
  [anon_sym_for] = anon_sym_for,
  [anon_sym_interface] = anon_sym_interface,
  [anon_sym_impl] = anon_sym_impl,
  [anon_sym_fn] = anon_sym_fn,
  [anon_sym_DASH_GT] = anon_sym_DASH_GT,
  [anon_sym_LT] = anon_sym_LT,
  [anon_sym_COMMA] = anon_sym_COMMA,
  [anon_sym_GT] = anon_sym_GT,
  [anon_sym_as] = anon_sym_as,
  [anon_sym_break] = anon_sym_break,
  [anon_sym_continue] = anon_sym_continue,
  [anon_sym_else] = anon_sym_else,
  [anon_sym_enum] = anon_sym_enum,
  [anon_sym_if] = anon_sym_if,
  [anon_sym_import] = anon_sym_import,
  [anon_sym_in] = anon_sym_in,
  [anon_sym_let] = anon_sym_let,
  [anon_sym_loop] = anon_sym_loop,
  [anon_sym_match] = anon_sym_match,
  [anon_sym_mut] = anon_sym_mut,
  [anon_sym_ref] = anon_sym_ref,
  [anon_sym_return] = anon_sym_return,
  [anon_sym_self] = anon_sym_self,
  [anon_sym_while] = anon_sym_while,
  [anon_sym_is] = anon_sym_is,
  [anon_sym_SEMI] = anon_sym_SEMI,
  [anon_sym_COLON] = anon_sym_COLON,
  [anon_sym_COLON_COLON] = anon_sym_COLON_COLON,
  [anon_sym_DOT] = anon_sym_DOT,
  [anon_sym_LPAREN] = anon_sym_LPAREN,
  [anon_sym_RPAREN] = anon_sym_RPAREN,
  [anon_sym_LBRACK] = anon_sym_LBRACK,
  [anon_sym_RBRACK] = anon_sym_RBRACK,
  [anon_sym_LBRACE] = anon_sym_LBRACE,
  [anon_sym_RBRACE] = anon_sym_RBRACE,
  [aux_sym_field_token1] = sym_identifier,
  [sym_number] = sym_number,
  [anon_sym_true] = anon_sym_true,
  [anon_sym_false] = anon_sym_false,
  [anon_sym_DQUOTE] = anon_sym_DQUOTE,
  [sym_string_content] = sym_string_content,
  [sym_escape_sequence] = sym_escape_sequence,
  [sym_line_comment] = sym_line_comment,
  [sym_doc_comment] = sym_doc_comment,
  [sym_block_comment] = sym_block_comment,
  [anon_sym_EQ_EQ] = anon_sym_EQ_EQ,
  [anon_sym_BANG_EQ] = anon_sym_BANG_EQ,
  [anon_sym_PLUS_EQ] = anon_sym_PLUS_EQ,
  [anon_sym_DASH_EQ] = anon_sym_DASH_EQ,
  [anon_sym_EQ] = anon_sym_EQ,
  [anon_sym_STAR_EQ] = anon_sym_STAR_EQ,
  [anon_sym_SLASH_EQ] = anon_sym_SLASH_EQ,
  [anon_sym_GT2] = anon_sym_GT2,
  [anon_sym_EQ_GT] = anon_sym_EQ_GT,
  [anon_sym_DOT_DOT_DOT] = anon_sym_DOT_DOT_DOT,
  [anon_sym_DOT_DOT_EQ] = anon_sym_DOT_DOT_EQ,
  [anon_sym_DOT_DOT] = anon_sym_DOT_DOT,
  [anon_sym_LT_EQ] = anon_sym_LT_EQ,
  [anon_sym_GT_EQ] = anon_sym_GT_EQ,
  [anon_sym_PIPE_PIPE] = anon_sym_PIPE_PIPE,
  [anon_sym_PIPE_EQ] = anon_sym_PIPE_EQ,
  [anon_sym_AMP_AMP] = anon_sym_AMP_AMP,
  [anon_sym_AMP_EQ] = anon_sym_AMP_EQ,
  [anon_sym_TILDE_EQ] = anon_sym_TILDE_EQ,
  [anon_sym_CARET_EQ] = anon_sym_CARET_EQ,
  [anon_sym_STAR] = anon_sym_STAR,
  [anon_sym_PLUS] = anon_sym_PLUS,
  [anon_sym_DASH] = anon_sym_DASH,
  [anon_sym_SLASH] = anon_sym_SLASH,
  [anon_sym_PERCENT] = anon_sym_PERCENT,
  [anon_sym_DOLLAR] = anon_sym_DOLLAR,
  [anon_sym_POUND] = anon_sym_POUND,
  [anon_sym_AT] = anon_sym_AT,
  [anon_sym_CARET] = anon_sym_CARET,
  [anon_sym_BQUOTE] = anon_sym_BQUOTE,
  [anon_sym_SQUOTE] = anon_sym_SQUOTE,
  [anon_sym_BANG] = anon_sym_BANG,
  [anon_sym_TILDE] = anon_sym_TILDE,
  [anon_sym_PIPE] = anon_sym_PIPE,
  [anon_sym_AMP] = anon_sym_AMP,
  [anon_sym_EQ2] = anon_sym_EQ2,
  [sym_source_file] = sym_source_file,
  [sym__item] = sym__item,
  [sym_class_declaration] = sym_class_declaration,
  [sym_extension_declaration] = sym_extension_declaration,
  [sym_interface_declaration] = sym_interface_declaration,
  [sym_impl_block] = sym_impl_block,
  [sym_function_definition] = sym_function_definition,
  [sym_type_parameters] = sym_type_parameters,
  [sym_type_arguments] = sym_type_arguments,
  [sym_type] = sym_type,
  [sym__token] = sym__token,
  [sym_parentheses] = sym_parentheses,
  [sym_brackets] = sym_brackets,
  [sym_braces] = sym_braces,
  [sym_field] = sym_field,
  [sym_boolean] = sym_boolean,
  [sym_string] = sym_string,
  [sym_operator] = sym_operator,
  [aux_sym_source_file_repeat1] = aux_sym_source_file_repeat1,
  [aux_sym_type_parameters_repeat1] = aux_sym_type_parameters_repeat1,
  [aux_sym_type_arguments_repeat1] = aux_sym_type_arguments_repeat1,
  [aux_sym_string_repeat1] = aux_sym_string_repeat1,
};

static const TSSymbolMetadata ts_symbol_metadata[] = {
  [ts_builtin_sym_end] = {
    .visible = false,
    .named = true,
  },
  [sym_identifier] = {
    .visible = true,
    .named = true,
  },
  [anon_sym_pub] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_class] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_extension] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_for] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_interface] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_impl] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_fn] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DASH_GT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_LT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_COMMA] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_GT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_as] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_break] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_continue] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_else] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_enum] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_if] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_import] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_in] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_let] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_loop] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_match] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_mut] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_ref] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_return] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_self] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_while] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_is] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_SEMI] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_COLON] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_COLON_COLON] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DOT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_LPAREN] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_RPAREN] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_LBRACK] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_RBRACK] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_LBRACE] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_RBRACE] = {
    .visible = true,
    .named = false,
  },
  [aux_sym_field_token1] = {
    .visible = true,
    .named = true,
  },
  [sym_number] = {
    .visible = true,
    .named = true,
  },
  [anon_sym_true] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_false] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DQUOTE] = {
    .visible = true,
    .named = false,
  },
  [sym_string_content] = {
    .visible = true,
    .named = true,
  },
  [sym_escape_sequence] = {
    .visible = true,
    .named = true,
  },
  [sym_line_comment] = {
    .visible = true,
    .named = true,
  },
  [sym_doc_comment] = {
    .visible = true,
    .named = true,
  },
  [sym_block_comment] = {
    .visible = true,
    .named = true,
  },
  [anon_sym_EQ_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_BANG_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_PLUS_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DASH_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_STAR_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_SLASH_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_GT2] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_EQ_GT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DOT_DOT_DOT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DOT_DOT_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DOT_DOT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_LT_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_GT_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_PIPE_PIPE] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_PIPE_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_AMP_AMP] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_AMP_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_TILDE_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_CARET_EQ] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_STAR] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_PLUS] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DASH] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_SLASH] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_PERCENT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_DOLLAR] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_POUND] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_AT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_CARET] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_BQUOTE] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_SQUOTE] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_BANG] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_TILDE] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_PIPE] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_AMP] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_EQ2] = {
    .visible = true,
    .named = false,
  },
  [sym_source_file] = {
    .visible = true,
    .named = true,
  },
  [sym__item] = {
    .visible = false,
    .named = true,
  },
  [sym_class_declaration] = {
    .visible = true,
    .named = true,
  },
  [sym_extension_declaration] = {
    .visible = true,
    .named = true,
  },
  [sym_interface_declaration] = {
    .visible = true,
    .named = true,
  },
  [sym_impl_block] = {
    .visible = true,
    .named = true,
  },
  [sym_function_definition] = {
    .visible = true,
    .named = true,
  },
  [sym_type_parameters] = {
    .visible = true,
    .named = true,
  },
  [sym_type_arguments] = {
    .visible = true,
    .named = true,
  },
  [sym_type] = {
    .visible = true,
    .named = true,
  },
  [sym__token] = {
    .visible = false,
    .named = true,
  },
  [sym_parentheses] = {
    .visible = true,
    .named = true,
  },
  [sym_brackets] = {
    .visible = true,
    .named = true,
  },
  [sym_braces] = {
    .visible = true,
    .named = true,
  },
  [sym_field] = {
    .visible = true,
    .named = true,
  },
  [sym_boolean] = {
    .visible = true,
    .named = true,
  },
  [sym_string] = {
    .visible = true,
    .named = true,
  },
  [sym_operator] = {
    .visible = true,
    .named = true,
  },
  [aux_sym_source_file_repeat1] = {
    .visible = false,
    .named = false,
  },
  [aux_sym_type_parameters_repeat1] = {
    .visible = false,
    .named = false,
  },
  [aux_sym_type_arguments_repeat1] = {
    .visible = false,
    .named = false,
  },
  [aux_sym_string_repeat1] = {
    .visible = false,
    .named = false,
  },
};

enum {
  field_body = 1,
  field_interface = 2,
  field_name = 3,
  field_parameters = 4,
  field_return_type = 5,
  field_target = 6,
};

static const char * const ts_field_names[] = {
  [0] = NULL,
  [field_body] = "body",
  [field_interface] = "interface",
  [field_name] = "name",
  [field_parameters] = "parameters",
  [field_return_type] = "return_type",
  [field_target] = "target",
};

static const TSFieldMapSlice ts_field_map_slices[PRODUCTION_ID_COUNT] = {
  [1] = {.index = 0, .length = 1},
  [2] = {.index = 1, .length = 2},
  [3] = {.index = 3, .length = 2},
  [4] = {.index = 5, .length = 2},
  [5] = {.index = 7, .length = 2},
  [6] = {.index = 9, .length = 2},
  [7] = {.index = 11, .length = 3},
  [8] = {.index = 14, .length = 2},
  [9] = {.index = 16, .length = 3},
  [10] = {.index = 19, .length = 3},
  [11] = {.index = 22, .length = 3},
  [12] = {.index = 25, .length = 3},
  [13] = {.index = 28, .length = 3},
  [14] = {.index = 31, .length = 3},
  [15] = {.index = 34, .length = 3},
  [16] = {.index = 37, .length = 3},
  [17] = {.index = 40, .length = 4},
  [18] = {.index = 44, .length = 3},
  [19] = {.index = 47, .length = 4},
  [20] = {.index = 51, .length = 4},
  [21] = {.index = 55, .length = 4},
};

static const TSFieldMapEntry ts_field_map_entries[] = {
  [0] =
    {field_name, 1},
  [1] =
    {field_body, 2},
    {field_name, 1},
  [3] =
    {field_body, 2},
    {field_target, 1},
  [5] =
    {field_body, 3},
    {field_name, 2},
  [7] =
    {field_body, 3},
    {field_name, 1},
  [9] =
    {field_body, 3},
    {field_target, 2},
  [11] =
    {field_body, 3},
    {field_name, 1},
    {field_parameters, 2},
  [14] =
    {field_body, 4},
    {field_name, 2},
  [16] =
    {field_body, 4},
    {field_name, 2},
    {field_parameters, 3},
  [19] =
    {field_body, 4},
    {field_name, 1},
    {field_target, 3},
  [22] =
    {field_body, 4},
    {field_interface, 1},
    {field_target, 3},
  [25] =
    {field_body, 4},
    {field_name, 1},
    {field_parameters, 3},
  [28] =
    {field_body, 5},
    {field_name, 2},
    {field_target, 4},
  [31] =
    {field_body, 5},
    {field_name, 2},
    {field_parameters, 4},
  [34] =
    {field_body, 5},
    {field_name, 1},
    {field_target, 4},
  [37] =
    {field_body, 5},
    {field_interface, 2},
    {field_target, 4},
  [40] =
    {field_body, 5},
    {field_name, 1},
    {field_parameters, 2},
    {field_return_type, 4},
  [44] =
    {field_body, 6},
    {field_name, 2},
    {field_target, 5},
  [47] =
    {field_body, 6},
    {field_name, 2},
    {field_parameters, 3},
    {field_return_type, 5},
  [51] =
    {field_body, 6},
    {field_name, 1},
    {field_parameters, 3},
    {field_return_type, 5},
  [55] =
    {field_body, 7},
    {field_name, 2},
    {field_parameters, 4},
    {field_return_type, 6},
};

static const TSSymbol ts_alias_sequences[PRODUCTION_ID_COUNT][MAX_ALIAS_SEQUENCE_LENGTH] = {
  [0] = {0},
};

static const uint16_t ts_non_terminal_alias_map[] = {
  0,
};

static const TSStateId ts_primary_state_ids[STATE_COUNT] = {
  [0] = 0,
  [1] = 1,
  [2] = 2,
  [3] = 3,
  [4] = 3,
  [5] = 5,
  [6] = 6,
  [7] = 7,
  [8] = 8,
  [9] = 7,
  [10] = 10,
  [11] = 8,
  [12] = 10,
  [13] = 3,
  [14] = 14,
  [15] = 7,
  [16] = 2,
  [17] = 5,
  [18] = 6,
  [19] = 19,
  [20] = 19,
  [21] = 21,
  [22] = 22,
  [23] = 23,
  [24] = 24,
  [25] = 25,
  [26] = 26,
  [27] = 27,
  [28] = 28,
  [29] = 29,
  [30] = 30,
  [31] = 31,
  [32] = 32,
  [33] = 33,
  [34] = 34,
  [35] = 35,
  [36] = 36,
  [37] = 37,
  [38] = 38,
  [39] = 39,
  [40] = 40,
  [41] = 41,
  [42] = 42,
  [43] = 43,
  [44] = 44,
  [45] = 45,
  [46] = 46,
  [47] = 47,
  [48] = 48,
  [49] = 49,
  [50] = 50,
  [51] = 51,
  [52] = 52,
  [53] = 53,
  [54] = 54,
  [55] = 55,
  [56] = 56,
  [57] = 57,
  [58] = 58,
  [59] = 59,
  [60] = 60,
  [61] = 61,
  [62] = 21,
  [63] = 23,
  [64] = 26,
  [65] = 40,
  [66] = 43,
  [67] = 36,
  [68] = 61,
  [69] = 38,
  [70] = 59,
  [71] = 57,
  [72] = 37,
  [73] = 56,
  [74] = 54,
  [75] = 35,
  [76] = 41,
  [77] = 53,
  [78] = 52,
  [79] = 51,
  [80] = 50,
  [81] = 49,
  [82] = 47,
  [83] = 34,
  [84] = 42,
  [85] = 55,
  [86] = 44,
  [87] = 33,
  [88] = 22,
  [89] = 25,
  [90] = 45,
  [91] = 31,
  [92] = 24,
  [93] = 58,
  [94] = 30,
  [95] = 29,
  [96] = 60,
  [97] = 27,
  [98] = 32,
  [99] = 48,
  [100] = 46,
  [101] = 28,
  [102] = 39,
  [103] = 103,
  [104] = 103,
  [105] = 105,
  [106] = 106,
  [107] = 107,
  [108] = 108,
  [109] = 109,
  [110] = 110,
  [111] = 111,
  [112] = 112,
  [113] = 113,
  [114] = 114,
  [115] = 115,
  [116] = 116,
  [117] = 117,
  [118] = 118,
  [119] = 119,
  [120] = 120,
  [121] = 121,
  [122] = 122,
  [123] = 122,
  [124] = 124,
  [125] = 125,
  [126] = 126,
  [127] = 126,
  [128] = 117,
  [129] = 115,
  [130] = 121,
  [131] = 113,
  [132] = 132,
  [133] = 133,
  [134] = 116,
  [135] = 135,
  [136] = 136,
  [137] = 137,
  [138] = 138,
  [139] = 139,
  [140] = 140,
  [141] = 120,
  [142] = 110,
  [143] = 138,
  [144] = 118,
  [145] = 145,
  [146] = 114,
  [147] = 147,
  [148] = 148,
  [149] = 149,
  [150] = 150,
  [151] = 124,
  [152] = 137,
  [153] = 153,
  [154] = 145,
  [155] = 135,
  [156] = 150,
  [157] = 147,
  [158] = 112,
  [159] = 133,
  [160] = 148,
  [161] = 161,
  [162] = 149,
  [163] = 163,
  [164] = 164,
  [165] = 165,
  [166] = 166,
  [167] = 167,
  [168] = 168,
  [169] = 169,
  [170] = 170,
  [171] = 171,
  [172] = 170,
  [173] = 173,
  [174] = 174,
  [175] = 164,
  [176] = 176,
  [177] = 177,
  [178] = 178,
  [179] = 171,
  [180] = 167,
  [181] = 166,
  [182] = 168,
  [183] = 163,
  [184] = 165,
  [185] = 185,
  [186] = 186,
  [187] = 187,
  [188] = 188,
  [189] = 52,
  [190] = 190,
  [191] = 191,
  [192] = 192,
  [193] = 193,
  [194] = 194,
  [195] = 195,
  [196] = 196,
  [197] = 186,
  [198] = 185,
  [199] = 187,
  [200] = 200,
  [201] = 201,
  [202] = 202,
  [203] = 191,
  [204] = 204,
  [205] = 188,
  [206] = 192,
  [207] = 201,
  [208] = 200,
  [209] = 202,
  [210] = 204,
  [211] = 211,
  [212] = 212,
  [213] = 213,
  [214] = 44,
  [215] = 215,
  [216] = 211,
  [217] = 196,
  [218] = 213,
  [219] = 193,
  [220] = 212,
  [221] = 221,
  [222] = 221,
  [223] = 223,
  [224] = 223,
  [225] = 225,
  [226] = 226,
  [227] = 227,
  [228] = 228,
  [229] = 229,
  [230] = 227,
  [231] = 231,
  [232] = 232,
  [233] = 226,
  [234] = 232,
  [235] = 235,
  [236] = 236,
  [237] = 228,
  [238] = 225,
  [239] = 239,
  [240] = 236,
  [241] = 235,
};

static inline bool aux_sym_field_token1_character_set_1(int32_t c) {
  return (c < 6688
    ? (c < 2990
      ? (c < 2384
        ? (c < 1519
          ? (c < 890
            ? (c < 248
              ? (c < 186
                ? (c < 170
                  ? (c >= 'A' && c <= 'z')
                  : (c <= 170 || c == 181))
                : (c <= 186 || (c < 216
                  ? (c >= 192 && c <= 214)
                  : c <= 246)))
              : (c <= 705 || (c < 750
                ? (c < 736
                  ? (c >= 710 && c <= 721)
                  : (c <= 740 || c == 748))
                : (c <= 750 || (c < 886
                  ? (c >= 880 && c <= 884)
                  : c <= 887)))))
            : (c <= 893 || (c < 1015
              ? (c < 908
                ? (c < 902
                  ? c == 895
                  : (c <= 902 || (c >= 904 && c <= 906)))
                : (c <= 908 || (c < 931
                  ? (c >= 910 && c <= 929)
                  : c <= 1013)))
              : (c <= 1153 || (c < 1369
                ? (c < 1329
                  ? (c >= 1162 && c <= 1327)
                  : c <= 1366)
                : (c <= 1369 || (c < 1488
                  ? (c >= 1376 && c <= 1416)
                  : c <= 1514)))))))
          : (c <= 1522 || (c < 2036
            ? (c < 1786
              ? (c < 1749
                ? (c < 1646
                  ? (c >= 1568 && c <= 1610)
                  : (c <= 1647 || (c >= 1649 && c <= 1747)))
                : (c <= 1749 || (c < 1774
                  ? (c >= 1765 && c <= 1766)
                  : c <= 1775)))
              : (c <= 1788 || (c < 1869
                ? (c < 1808
                  ? c == 1791
                  : (c <= 1808 || (c >= 1810 && c <= 1839)))
                : (c <= 1957 || (c < 1994
                  ? c == 1969
                  : c <= 2026)))))
            : (c <= 2037 || (c < 2144
              ? (c < 2084
                ? (c < 2048
                  ? c == 2042
                  : (c <= 2069 || c == 2074))
                : (c <= 2084 || (c < 2112
                  ? c == 2088
                  : c <= 2136)))
              : (c <= 2154 || (c < 2208
                ? (c < 2185
                  ? (c >= 2160 && c <= 2183)
                  : c <= 2190)
                : (c <= 2249 || (c < 2365
                  ? (c >= 2308 && c <= 2361)
                  : c <= 2365)))))))))
        : (c <= 2384 || (c < 2707
          ? (c < 2556
            ? (c < 2482
              ? (c < 2447
                ? (c < 2417
                  ? (c >= 2392 && c <= 2401)
                  : (c <= 2432 || (c >= 2437 && c <= 2444)))
                : (c <= 2448 || (c < 2474
                  ? (c >= 2451 && c <= 2472)
                  : c <= 2480)))
              : (c <= 2482 || (c < 2524
                ? (c < 2493
                  ? (c >= 2486 && c <= 2489)
                  : (c <= 2493 || c == 2510))
                : (c <= 2525 || (c < 2544
                  ? (c >= 2527 && c <= 2529)
                  : c <= 2545)))))
            : (c <= 2556 || (c < 2616
              ? (c < 2602
                ? (c < 2575
                  ? (c >= 2565 && c <= 2570)
                  : (c <= 2576 || (c >= 2579 && c <= 2600)))
                : (c <= 2608 || (c < 2613
                  ? (c >= 2610 && c <= 2611)
                  : c <= 2614)))
              : (c <= 2617 || (c < 2674
                ? (c < 2654
                  ? (c >= 2649 && c <= 2652)
                  : c <= 2654)
                : (c <= 2676 || (c < 2703
                  ? (c >= 2693 && c <= 2701)
                  : c <= 2705)))))))
          : (c <= 2728 || (c < 2877
            ? (c < 2809
              ? (c < 2749
                ? (c < 2738
                  ? (c >= 2730 && c <= 2736)
                  : (c <= 2739 || (c >= 2741 && c <= 2745)))
                : (c <= 2749 || (c < 2784
                  ? c == 2768
                  : c <= 2785)))
              : (c <= 2809 || (c < 2858
                ? (c < 2831
                  ? (c >= 2821 && c <= 2828)
                  : (c <= 2832 || (c >= 2835 && c <= 2856)))
                : (c <= 2864 || (c < 2869
                  ? (c >= 2866 && c <= 2867)
                  : c <= 2873)))))
            : (c <= 2877 || (c < 2962
              ? (c < 2947
                ? (c < 2911
                  ? (c >= 2908 && c <= 2909)
                  : (c <= 2913 || c == 2929))
                : (c <= 2947 || (c < 2958
                  ? (c >= 2949 && c <= 2954)
                  : c <= 2960)))
              : (c <= 2965 || (c < 2974
                ? (c < 2972
                  ? (c >= 2969 && c <= 2970)
                  : c <= 2972)
                : (c <= 2975 || (c < 2984
                  ? (c >= 2979 && c <= 2980)
                  : c <= 2986)))))))))))
      : (c <= 3001 || (c < 4186
        ? (c < 3450
          ? (c < 3242
            ? (c < 3160
              ? (c < 3090
                ? (c < 3077
                  ? c == 3024
                  : (c <= 3084 || (c >= 3086 && c <= 3088)))
                : (c <= 3112 || (c < 3133
                  ? (c >= 3114 && c <= 3129)
                  : c <= 3133)))
              : (c <= 3162 || (c < 3205
                ? (c < 3168
                  ? c == 3165
                  : (c <= 3169 || c == 3200))
                : (c <= 3212 || (c < 3218
                  ? (c >= 3214 && c <= 3216)
                  : c <= 3240)))))
            : (c <= 3251 || (c < 3342
              ? (c < 3296
                ? (c < 3261
                  ? (c >= 3253 && c <= 3257)
                  : (c <= 3261 || (c >= 3293 && c <= 3294)))
                : (c <= 3297 || (c < 3332
                  ? (c >= 3313 && c <= 3314)
                  : c <= 3340)))
              : (c <= 3344 || (c < 3406
                ? (c < 3389
                  ? (c >= 3346 && c <= 3386)
                  : c <= 3389)
                : (c <= 3406 || (c < 3423
                  ? (c >= 3412 && c <= 3414)
                  : c <= 3425)))))))
          : (c <= 3455 || (c < 3751
            ? (c < 3634
              ? (c < 3517
                ? (c < 3482
                  ? (c >= 3461 && c <= 3478)
                  : (c <= 3505 || (c >= 3507 && c <= 3515)))
                : (c <= 3517 || (c < 3585
                  ? (c >= 3520 && c <= 3526)
                  : c <= 3632)))
              : (c <= 3635 || (c < 3718
                ? (c < 3713
                  ? (c >= 3648 && c <= 3654)
                  : (c <= 3714 || c == 3716))
                : (c <= 3722 || (c < 3749
                  ? (c >= 3724 && c <= 3747)
                  : c <= 3749)))))
            : (c <= 3760 || (c < 3904
              ? (c < 3782
                ? (c < 3773
                  ? (c >= 3762 && c <= 3763)
                  : (c <= 3773 || (c >= 3776 && c <= 3780)))
                : (c <= 3782 || (c < 3840
                  ? (c >= 3804 && c <= 3807)
                  : c <= 3840)))
              : (c <= 3911 || (c < 4096
                ? (c < 3976
                  ? (c >= 3913 && c <= 3948)
                  : c <= 3980)
                : (c <= 4138 || (c < 4176
                  ? c == 4159
                  : c <= 4181)))))))))
        : (c <= 4189 || (c < 5024
          ? (c < 4698
            ? (c < 4295
              ? (c < 4213
                ? (c < 4197
                  ? c == 4193
                  : (c <= 4198 || (c >= 4206 && c <= 4208)))
                : (c <= 4225 || (c < 4256
                  ? c == 4238
                  : c <= 4293)))
              : (c <= 4295 || (c < 4682
                ? (c < 4304
                  ? c == 4301
                  : (c <= 4346 || (c >= 4348 && c <= 4680)))
                : (c <= 4685 || (c < 4696
                  ? (c >= 4688 && c <= 4694)
                  : c <= 4696)))))
            : (c <= 4701 || (c < 4802
              ? (c < 4786
                ? (c < 4746
                  ? (c >= 4704 && c <= 4744)
                  : (c <= 4749 || (c >= 4752 && c <= 4784)))
                : (c <= 4789 || (c < 4800
                  ? (c >= 4792 && c <= 4798)
                  : c <= 4800)))
              : (c <= 4805 || (c < 4882
                ? (c < 4824
                  ? (c >= 4808 && c <= 4822)
                  : c <= 4880)
                : (c <= 4885 || (c < 4992
                  ? (c >= 4888 && c <= 4954)
                  : c <= 5007)))))))
          : (c <= 5109 || (c < 6103
            ? (c < 5888
              ? (c < 5761
                ? (c < 5121
                  ? (c >= 5112 && c <= 5117)
                  : (c <= 5740 || (c >= 5743 && c <= 5759)))
                : (c <= 5786 || (c < 5873
                  ? (c >= 5792 && c <= 5866)
                  : c <= 5880)))
              : (c <= 5905 || (c < 5984
                ? (c < 5952
                  ? (c >= 5919 && c <= 5937)
                  : c <= 5969)
                : (c <= 5996 || (c < 6016
                  ? (c >= 5998 && c <= 6000)
                  : c <= 6067)))))
            : (c <= 6103 || (c < 6400
              ? (c < 6279
                ? (c < 6176
                  ? c == 6108
                  : (c <= 6264 || (c >= 6272 && c <= 6276)))
                : (c <= 6312 || (c < 6320
                  ? c == 6314
                  : c <= 6389)))
              : (c <= 6430 || (c < 6528
                ? (c < 6512
                  ? (c >= 6480 && c <= 6509)
                  : c <= 6516)
                : (c <= 6571 || (c < 6656
                  ? (c >= 6576 && c <= 6601)
                  : c <= 6678)))))))))))))
    : (c <= 6740 || (c < 43261
      ? (c < 11264
        ? (c < 8064
          ? (c < 7406
            ? (c < 7168
              ? (c < 7043
                ? (c < 6917
                  ? c == 6823
                  : (c <= 6963 || (c >= 6981 && c <= 6988)))
                : (c <= 7072 || (c < 7098
                  ? (c >= 7086 && c <= 7087)
                  : c <= 7141)))
              : (c <= 7203 || (c < 7312
                ? (c < 7258
                  ? (c >= 7245 && c <= 7247)
                  : (c <= 7293 || (c >= 7296 && c <= 7304)))
                : (c <= 7354 || (c < 7401
                  ? (c >= 7357 && c <= 7359)
                  : c <= 7404)))))
            : (c <= 7411 || (c < 8008
              ? (c < 7680
                ? (c < 7418
                  ? (c >= 7413 && c <= 7414)
                  : (c <= 7418 || (c >= 7424 && c <= 7615)))
                : (c <= 7957 || (c < 7968
                  ? (c >= 7960 && c <= 7965)
                  : c <= 8005)))
              : (c <= 8013 || (c < 8027
                ? (c < 8025
                  ? (c >= 8016 && c <= 8023)
                  : c <= 8025)
                : (c <= 8027 || (c < 8031
                  ? c == 8029
                  : c <= 8061)))))))
          : (c <= 8116 || (c < 8455
            ? (c < 8160
              ? (c < 8134
                ? (c < 8126
                  ? (c >= 8118 && c <= 8124)
                  : (c <= 8126 || (c >= 8130 && c <= 8132)))
                : (c <= 8140 || (c < 8150
                  ? (c >= 8144 && c <= 8147)
                  : c <= 8155)))
              : (c <= 8172 || (c < 8319
                ? (c < 8182
                  ? (c >= 8178 && c <= 8180)
                  : (c <= 8188 || c == 8305))
                : (c <= 8319 || (c < 8450
                  ? (c >= 8336 && c <= 8348)
                  : c <= 8450)))))
            : (c <= 8455 || (c < 8490
              ? (c < 8484
                ? (c < 8469
                  ? (c >= 8458 && c <= 8467)
                  : (c <= 8469 || (c >= 8473 && c <= 8477)))
                : (c <= 8484 || (c < 8488
                  ? c == 8486
                  : c <= 8488)))
              : (c <= 8493 || (c < 8517
                ? (c < 8508
                  ? (c >= 8495 && c <= 8505)
                  : c <= 8511)
                : (c <= 8521 || (c < 8579
                  ? c == 8526
                  : c <= 8580)))))))))
        : (c <= 11492 || (c < 12704
          ? (c < 11720
            ? (c < 11631
              ? (c < 11559
                ? (c < 11506
                  ? (c >= 11499 && c <= 11502)
                  : (c <= 11507 || (c >= 11520 && c <= 11557)))
                : (c <= 11559 || (c < 11568
                  ? c == 11565
                  : c <= 11623)))
              : (c <= 11631 || (c < 11696
                ? (c < 11680
                  ? (c >= 11648 && c <= 11670)
                  : (c <= 11686 || (c >= 11688 && c <= 11694)))
                : (c <= 11702 || (c < 11712
                  ? (c >= 11704 && c <= 11710)
                  : c <= 11718)))))
            : (c <= 11726 || (c < 12353
              ? (c < 12293
                ? (c < 11736
                  ? (c >= 11728 && c <= 11734)
                  : (c <= 11742 || c == 11823))
                : (c <= 12294 || (c < 12347
                  ? (c >= 12337 && c <= 12341)
                  : c <= 12348)))
              : (c <= 12438 || (c < 12540
                ? (c < 12449
                  ? (c >= 12445 && c <= 12447)
                  : c <= 12538)
                : (c <= 12543 || (c < 12593
                  ? (c >= 12549 && c <= 12591)
                  : c <= 12686)))))))
          : (c <= 12735 || (c < 42786
            ? (c < 42240
              ? (c < 19968
                ? (c < 13312
                  ? (c >= 12784 && c <= 12799)
                  : (c <= 13312 || c == 19903))
                : (c <= 19968 || (c < 42192
                  ? (c >= 40959 && c <= 42124)
                  : c <= 42237)))
              : (c <= 42508 || (c < 42623
                ? (c < 42538
                  ? (c >= 42512 && c <= 42527)
                  : (c <= 42539 || (c >= 42560 && c <= 42606)))
                : (c <= 42653 || (c < 42775
                  ? (c >= 42656 && c <= 42725)
                  : c <= 42783)))))
            : (c <= 42888 || (c < 43015
              ? (c < 42965
                ? (c < 42960
                  ? (c >= 42891 && c <= 42954)
                  : (c <= 42961 || c == 42963))
                : (c <= 42969 || (c < 43011
                  ? (c >= 42994 && c <= 43009)
                  : c <= 43013)))
              : (c <= 43018 || (c < 43138
                ? (c < 43072
                  ? (c >= 43020 && c <= 43042)
                  : c <= 43123)
                : (c <= 43187 || (c < 43259
                  ? (c >= 43250 && c <= 43255)
                  : c <= 43259)))))))))))
      : (c <= 43262 || (c < 65345
        ? (c < 43816
          ? (c < 43646
            ? (c < 43494
              ? (c < 43396
                ? (c < 43312
                  ? (c >= 43274 && c <= 43301)
                  : (c <= 43334 || (c >= 43360 && c <= 43388)))
                : (c <= 43442 || (c < 43488
                  ? c == 43471
                  : c <= 43492)))
              : (c <= 43503 || (c < 43588
                ? (c < 43520
                  ? (c >= 43514 && c <= 43518)
                  : (c <= 43560 || (c >= 43584 && c <= 43586)))
                : (c <= 43595 || (c < 43642
                  ? (c >= 43616 && c <= 43638)
                  : c <= 43642)))))
            : (c <= 43695 || (c < 43744
              ? (c < 43712
                ? (c < 43701
                  ? c == 43697
                  : (c <= 43702 || (c >= 43705 && c <= 43709)))
                : (c <= 43712 || (c < 43739
                  ? c == 43714
                  : c <= 43741)))
              : (c <= 43754 || (c < 43785
                ? (c < 43777
                  ? (c >= 43762 && c <= 43764)
                  : c <= 43782)
                : (c <= 43790 || (c < 43808
                  ? (c >= 43793 && c <= 43798)
                  : c <= 43814)))))))
          : (c <= 43822 || (c < 64298
            ? (c < 55243
              ? (c < 44032
                ? (c < 43868
                  ? (c >= 43824 && c <= 43866)
                  : (c <= 43881 || (c >= 43888 && c <= 44002)))
                : (c <= 44032 || (c < 55216
                  ? c == 55203
                  : c <= 55238)))
              : (c <= 55291 || (c < 64275
                ? (c < 64112
                  ? (c >= 63744 && c <= 64109)
                  : (c <= 64217 || (c >= 64256 && c <= 64262)))
                : (c <= 64279 || (c < 64287
                  ? c == 64285
                  : c <= 64296)))))
            : (c <= 64310 || (c < 64848
              ? (c < 64323
                ? (c < 64318
                  ? (c >= 64312 && c <= 64316)
                  : (c <= 64318 || (c >= 64320 && c <= 64321)))
                : (c <= 64324 || (c < 64467
                  ? (c >= 64326 && c <= 64433)
                  : c <= 64829)))
              : (c <= 64911 || (c < 65136
                ? (c < 65008
                  ? (c >= 64914 && c <= 64967)
                  : c <= 65019)
                : (c <= 65140 || (c < 65313
                  ? (c >= 65142 && c <= 65276)
                  : c <= 65338)))))))))
        : (c <= 65370 || (c < 66928
          ? (c < 66208
            ? (c < 65549
              ? (c < 65490
                ? (c < 65474
                  ? (c >= 65382 && c <= 65470)
                  : (c <= 65479 || (c >= 65482 && c <= 65487)))
                : (c <= 65495 || (c < 65536
                  ? (c >= 65498 && c <= 65500)
                  : c <= 65547)))
              : (c <= 65574 || (c < 65616
                ? (c < 65596
                  ? (c >= 65576 && c <= 65594)
                  : (c <= 65597 || (c >= 65599 && c <= 65613)))
                : (c <= 65629 || (c < 66176
                  ? (c >= 65664 && c <= 65786)
                  : c <= 66204)))))
            : (c <= 66256 || (c < 66504
              ? (c < 66384
                ? (c < 66349
                  ? (c >= 66304 && c <= 66335)
                  : (c <= 66368 || (c >= 66370 && c <= 66377)))
                : (c <= 66421 || (c < 66464
                  ? (c >= 66432 && c <= 66461)
                  : c <= 66499)))
              : (c <= 66511 || (c < 66776
                ? (c < 66736
                  ? (c >= 66560 && c <= 66717)
                  : c <= 66771)
                : (c <= 66811 || (c < 66864
                  ? (c >= 66816 && c <= 66855)
                  : c <= 66915)))))))
          : (c <= 66938 || (c < 67506
            ? (c < 67003
              ? (c < 66967
                ? (c < 66956
                  ? (c >= 66940 && c <= 66954)
                  : (c <= 66962 || (c >= 66964 && c <= 66965)))
                : (c <= 66977 || (c < 66995
                  ? (c >= 66979 && c <= 66993)
                  : c <= 67001)))
              : (c <= 67004 || (c < 67424
                ? (c < 67392
                  ? (c >= 67072 && c <= 67382)
                  : c <= 67413)
                : (c <= 67431 || (c < 67463
                  ? (c >= 67456 && c <= 67461)
                  : c <= 67504)))))
            : (c <= 67514 || (c < 67680
              ? (c < 67639
                ? (c < 67592
                  ? (c >= 67584 && c <= 67589)
                  : (c <= 67592 || (c >= 67594 && c <= 67637)))
                : (c <= 67640 || (c < 67647
                  ? c == 67644
                  : c <= 67669)))
              : (c <= 67702 || (c < 67828
                ? (c < 67808
                  ? (c >= 67712 && c <= 67742)
                  : c <= 67826)
                : (c <= 67829 || (c < 67872
                  ? (c >= 67840 && c <= 67861)
                  : c <= 67883)))))))))))))));
}

static inline bool aux_sym_field_token1_character_set_2(int32_t c) {
  return (c < 6656
    ? (c < 3046
      ? (c < 2392
        ? (c < 1376
          ? (c < 748
            ? (c < 185
              ? (c < 'a'
                ? (c < 'A'
                  ? (c >= '0' && c <= '9')
                  : (c <= 'Z' || c == '_'))
                : (c <= 'z' || (c < 178
                  ? c == 170
                  : (c <= 179 || c == 181))))
              : (c <= 186 || (c < 248
                ? (c < 192
                  ? (c >= 188 && c <= 190)
                  : (c <= 214 || (c >= 216 && c <= 246)))
                : (c <= 705 || (c < 736
                  ? (c >= 710 && c <= 721)
                  : c <= 740)))))
            : (c <= 748 || (c < 908
              ? (c < 890
                ? (c < 880
                  ? c == 750
                  : (c <= 884 || (c >= 886 && c <= 887)))
                : (c <= 893 || (c < 902
                  ? c == 895
                  : (c <= 902 || (c >= 904 && c <= 906)))))
              : (c <= 908 || (c < 1162
                ? (c < 931
                  ? (c >= 910 && c <= 929)
                  : (c <= 1013 || (c >= 1015 && c <= 1153)))
                : (c <= 1327 || (c < 1369
                  ? (c >= 1329 && c <= 1366)
                  : c <= 1369)))))))
          : (c <= 1416 || (c < 1984
            ? (c < 1765
              ? (c < 1632
                ? (c < 1519
                  ? (c >= 1488 && c <= 1514)
                  : (c <= 1522 || (c >= 1568 && c <= 1610)))
                : (c <= 1641 || (c < 1649
                  ? (c >= 1646 && c <= 1647)
                  : (c <= 1747 || c == 1749))))
              : (c <= 1766 || (c < 1810
                ? (c < 1791
                  ? (c >= 1774 && c <= 1788)
                  : (c <= 1791 || c == 1808))
                : (c <= 1839 || (c < 1969
                  ? (c >= 1869 && c <= 1957)
                  : c <= 1969)))))
            : (c <= 2026 || (c < 2144
              ? (c < 2074
                ? (c < 2042
                  ? (c >= 2036 && c <= 2037)
                  : (c <= 2042 || (c >= 2048 && c <= 2069)))
                : (c <= 2074 || (c < 2088
                  ? c == 2084
                  : (c <= 2088 || (c >= 2112 && c <= 2136)))))
              : (c <= 2154 || (c < 2308
                ? (c < 2185
                  ? (c >= 2160 && c <= 2183)
                  : (c <= 2190 || (c >= 2208 && c <= 2249)))
                : (c <= 2361 || (c < 2384
                  ? c == 2365
                  : c <= 2384)))))))))
        : (c <= 2401 || (c < 2730
          ? (c < 2556
            ? (c < 2486
              ? (c < 2447
                ? (c < 2417
                  ? (c >= 2406 && c <= 2415)
                  : (c <= 2432 || (c >= 2437 && c <= 2444)))
                : (c <= 2448 || (c < 2474
                  ? (c >= 2451 && c <= 2472)
                  : (c <= 2480 || c == 2482))))
              : (c <= 2489 || (c < 2527
                ? (c < 2510
                  ? c == 2493
                  : (c <= 2510 || (c >= 2524 && c <= 2525)))
                : (c <= 2529 || (c < 2548
                  ? (c >= 2534 && c <= 2545)
                  : c <= 2553)))))
            : (c <= 2556 || (c < 2649
              ? (c < 2602
                ? (c < 2575
                  ? (c >= 2565 && c <= 2570)
                  : (c <= 2576 || (c >= 2579 && c <= 2600)))
                : (c <= 2608 || (c < 2613
                  ? (c >= 2610 && c <= 2611)
                  : (c <= 2614 || (c >= 2616 && c <= 2617)))))
              : (c <= 2652 || (c < 2693
                ? (c < 2662
                  ? c == 2654
                  : (c <= 2671 || (c >= 2674 && c <= 2676)))
                : (c <= 2701 || (c < 2707
                  ? (c >= 2703 && c <= 2705)
                  : c <= 2728)))))))
          : (c <= 2736 || (c < 2908
            ? (c < 2821
              ? (c < 2768
                ? (c < 2741
                  ? (c >= 2738 && c <= 2739)
                  : (c <= 2745 || c == 2749))
                : (c <= 2768 || (c < 2790
                  ? (c >= 2784 && c <= 2785)
                  : (c <= 2799 || c == 2809))))
              : (c <= 2828 || (c < 2866
                ? (c < 2835
                  ? (c >= 2831 && c <= 2832)
                  : (c <= 2856 || (c >= 2858 && c <= 2864)))
                : (c <= 2867 || (c < 2877
                  ? (c >= 2869 && c <= 2873)
                  : c <= 2877)))))
            : (c <= 2909 || (c < 2969
              ? (c < 2947
                ? (c < 2918
                  ? (c >= 2911 && c <= 2913)
                  : (c <= 2927 || (c >= 2929 && c <= 2935)))
                : (c <= 2947 || (c < 2958
                  ? (c >= 2949 && c <= 2954)
                  : (c <= 2960 || (c >= 2962 && c <= 2965)))))
              : (c <= 2970 || (c < 2984
                ? (c < 2974
                  ? c == 2972
                  : (c <= 2975 || (c >= 2979 && c <= 2980)))
                : (c <= 2986 || (c < 3024
                  ? (c >= 2990 && c <= 3001)
                  : c <= 3024)))))))))))
      : (c <= 3058 || (c < 4176
        ? (c < 3450
          ? (c < 3242
            ? (c < 3168
              ? (c < 3114
                ? (c < 3086
                  ? (c >= 3077 && c <= 3084)
                  : (c <= 3088 || (c >= 3090 && c <= 3112)))
                : (c <= 3129 || (c < 3160
                  ? c == 3133
                  : (c <= 3162 || c == 3165))))
              : (c <= 3169 || (c < 3205
                ? (c < 3192
                  ? (c >= 3174 && c <= 3183)
                  : (c <= 3198 || c == 3200))
                : (c <= 3212 || (c < 3218
                  ? (c >= 3214 && c <= 3216)
                  : c <= 3240)))))
            : (c <= 3251 || (c < 3342
              ? (c < 3296
                ? (c < 3261
                  ? (c >= 3253 && c <= 3257)
                  : (c <= 3261 || (c >= 3293 && c <= 3294)))
                : (c <= 3297 || (c < 3313
                  ? (c >= 3302 && c <= 3311)
                  : (c <= 3314 || (c >= 3332 && c <= 3340)))))
              : (c <= 3344 || (c < 3412
                ? (c < 3389
                  ? (c >= 3346 && c <= 3386)
                  : (c <= 3389 || c == 3406))
                : (c <= 3414 || (c < 3430
                  ? (c >= 3416 && c <= 3425)
                  : c <= 3448)))))))
          : (c <= 3455 || (c < 3749
            ? (c < 3634
              ? (c < 3517
                ? (c < 3482
                  ? (c >= 3461 && c <= 3478)
                  : (c <= 3505 || (c >= 3507 && c <= 3515)))
                : (c <= 3517 || (c < 3558
                  ? (c >= 3520 && c <= 3526)
                  : (c <= 3567 || (c >= 3585 && c <= 3632)))))
              : (c <= 3635 || (c < 3716
                ? (c < 3664
                  ? (c >= 3648 && c <= 3654)
                  : (c <= 3673 || (c >= 3713 && c <= 3714)))
                : (c <= 3716 || (c < 3724
                  ? (c >= 3718 && c <= 3722)
                  : c <= 3747)))))
            : (c <= 3749 || (c < 3840
              ? (c < 3776
                ? (c < 3762
                  ? (c >= 3751 && c <= 3760)
                  : (c <= 3763 || c == 3773))
                : (c <= 3780 || (c < 3792
                  ? c == 3782
                  : (c <= 3801 || (c >= 3804 && c <= 3807)))))
              : (c <= 3840 || (c < 3976
                ? (c < 3904
                  ? (c >= 3872 && c <= 3891)
                  : (c <= 3911 || (c >= 3913 && c <= 3948)))
                : (c <= 3980 || (c < 4159
                  ? (c >= 4096 && c <= 4138)
                  : c <= 4169)))))))))
        : (c <= 4181 || (c < 5024
          ? (c < 4696
            ? (c < 4256
              ? (c < 4206
                ? (c < 4193
                  ? (c >= 4186 && c <= 4189)
                  : (c <= 4193 || (c >= 4197 && c <= 4198)))
                : (c <= 4208 || (c < 4238
                  ? (c >= 4213 && c <= 4225)
                  : (c <= 4238 || (c >= 4240 && c <= 4249)))))
              : (c <= 4293 || (c < 4348
                ? (c < 4301
                  ? c == 4295
                  : (c <= 4301 || (c >= 4304 && c <= 4346)))
                : (c <= 4680 || (c < 4688
                  ? (c >= 4682 && c <= 4685)
                  : c <= 4694)))))
            : (c <= 4696 || (c < 4802
              ? (c < 4752
                ? (c < 4704
                  ? (c >= 4698 && c <= 4701)
                  : (c <= 4744 || (c >= 4746 && c <= 4749)))
                : (c <= 4784 || (c < 4792
                  ? (c >= 4786 && c <= 4789)
                  : (c <= 4798 || c == 4800))))
              : (c <= 4805 || (c < 4888
                ? (c < 4824
                  ? (c >= 4808 && c <= 4822)
                  : (c <= 4880 || (c >= 4882 && c <= 4885)))
                : (c <= 4954 || (c < 4992
                  ? (c >= 4969 && c <= 4988)
                  : c <= 5007)))))))
          : (c <= 5109 || (c < 6112
            ? (c < 5919
              ? (c < 5761
                ? (c < 5121
                  ? (c >= 5112 && c <= 5117)
                  : (c <= 5740 || (c >= 5743 && c <= 5759)))
                : (c <= 5786 || (c < 5870
                  ? (c >= 5792 && c <= 5866)
                  : (c <= 5880 || (c >= 5888 && c <= 5905)))))
              : (c <= 5937 || (c < 6016
                ? (c < 5984
                  ? (c >= 5952 && c <= 5969)
                  : (c <= 5996 || (c >= 5998 && c <= 6000)))
                : (c <= 6067 || (c < 6108
                  ? c == 6103
                  : c <= 6108)))))
            : (c <= 6121 || (c < 6320
              ? (c < 6272
                ? (c < 6160
                  ? (c >= 6128 && c <= 6137)
                  : (c <= 6169 || (c >= 6176 && c <= 6264)))
                : (c <= 6276 || (c < 6314
                  ? (c >= 6279 && c <= 6312)
                  : c <= 6314)))
              : (c <= 6389 || (c < 6528
                ? (c < 6470
                  ? (c >= 6400 && c <= 6430)
                  : (c <= 6509 || (c >= 6512 && c <= 6516)))
                : (c <= 6571 || (c < 6608
                  ? (c >= 6576 && c <= 6601)
                  : c <= 6618)))))))))))))
    : (c <= 6678 || (c < 43138
      ? (c < 10102
        ? (c < 8064
          ? (c < 7357
            ? (c < 7043
              ? (c < 6823
                ? (c < 6784
                  ? (c >= 6688 && c <= 6740)
                  : (c <= 6793 || (c >= 6800 && c <= 6809)))
                : (c <= 6823 || (c < 6981
                  ? (c >= 6917 && c <= 6963)
                  : (c <= 6988 || (c >= 6992 && c <= 7001)))))
              : (c <= 7072 || (c < 7245
                ? (c < 7168
                  ? (c >= 7086 && c <= 7141)
                  : (c <= 7203 || (c >= 7232 && c <= 7241)))
                : (c <= 7293 || (c < 7312
                  ? (c >= 7296 && c <= 7304)
                  : c <= 7354)))))
            : (c <= 7359 || (c < 7968
              ? (c < 7418
                ? (c < 7406
                  ? (c >= 7401 && c <= 7404)
                  : (c <= 7411 || (c >= 7413 && c <= 7414)))
                : (c <= 7418 || (c < 7680
                  ? (c >= 7424 && c <= 7615)
                  : (c <= 7957 || (c >= 7960 && c <= 7965)))))
              : (c <= 8005 || (c < 8027
                ? (c < 8016
                  ? (c >= 8008 && c <= 8013)
                  : (c <= 8023 || c == 8025))
                : (c <= 8027 || (c < 8031
                  ? c == 8029
                  : c <= 8061)))))))
          : (c <= 8116 || (c < 8455
            ? (c < 8178
              ? (c < 8134
                ? (c < 8126
                  ? (c >= 8118 && c <= 8124)
                  : (c <= 8126 || (c >= 8130 && c <= 8132)))
                : (c <= 8140 || (c < 8150
                  ? (c >= 8144 && c <= 8147)
                  : (c <= 8155 || (c >= 8160 && c <= 8172)))))
              : (c <= 8180 || (c < 8319
                ? (c < 8304
                  ? (c >= 8182 && c <= 8188)
                  : (c <= 8305 || (c >= 8308 && c <= 8313)))
                : (c <= 8329 || (c < 8450
                  ? (c >= 8336 && c <= 8348)
                  : c <= 8450)))))
            : (c <= 8455 || (c < 8495
              ? (c < 8484
                ? (c < 8469
                  ? (c >= 8458 && c <= 8467)
                  : (c <= 8469 || (c >= 8473 && c <= 8477)))
                : (c <= 8484 || (c < 8488
                  ? c == 8486
                  : (c <= 8488 || (c >= 8490 && c <= 8493)))))
              : (c <= 8505 || (c < 8528
                ? (c < 8517
                  ? (c >= 8508 && c <= 8511)
                  : (c <= 8521 || c == 8526))
                : (c <= 8585 || (c < 9450
                  ? (c >= 9312 && c <= 9371)
                  : c <= 9471)))))))))
        : (c <= 10131 || (c < 12690
          ? (c < 11712
            ? (c < 11568
              ? (c < 11517
                ? (c < 11499
                  ? (c >= 11264 && c <= 11492)
                  : (c <= 11502 || (c >= 11506 && c <= 11507)))
                : (c <= 11517 || (c < 11559
                  ? (c >= 11520 && c <= 11557)
                  : (c <= 11559 || c == 11565))))
              : (c <= 11623 || (c < 11688
                ? (c < 11648
                  ? c == 11631
                  : (c <= 11670 || (c >= 11680 && c <= 11686)))
                : (c <= 11694 || (c < 11704
                  ? (c >= 11696 && c <= 11702)
                  : c <= 11710)))))
            : (c <= 11718 || (c < 12344
              ? (c < 11823
                ? (c < 11728
                  ? (c >= 11720 && c <= 11726)
                  : (c <= 11734 || (c >= 11736 && c <= 11742)))
                : (c <= 11823 || (c < 12321
                  ? (c >= 12293 && c <= 12295)
                  : (c <= 12329 || (c >= 12337 && c <= 12341)))))
              : (c <= 12348 || (c < 12540
                ? (c < 12445
                  ? (c >= 12353 && c <= 12438)
                  : (c <= 12447 || (c >= 12449 && c <= 12538)))
                : (c <= 12543 || (c < 12593
                  ? (c >= 12549 && c <= 12591)
                  : c <= 12686)))))))
          : (c <= 12693 || (c < 42560
            ? (c < 13312
              ? (c < 12872
                ? (c < 12784
                  ? (c >= 12704 && c <= 12735)
                  : (c <= 12799 || (c >= 12832 && c <= 12841)))
                : (c <= 12879 || (c < 12928
                  ? (c >= 12881 && c <= 12895)
                  : (c <= 12937 || (c >= 12977 && c <= 12991)))))
              : (c <= 13312 || (c < 42192
                ? (c < 19968
                  ? c == 19903
                  : (c <= 19968 || (c >= 40959 && c <= 42124)))
                : (c <= 42237 || (c < 42512
                  ? (c >= 42240 && c <= 42508)
                  : c <= 42539)))))
            : (c <= 42606 || (c < 42965
              ? (c < 42786
                ? (c < 42656
                  ? (c >= 42623 && c <= 42653)
                  : (c <= 42735 || (c >= 42775 && c <= 42783)))
                : (c <= 42888 || (c < 42960
                  ? (c >= 42891 && c <= 42954)
                  : (c <= 42961 || c == 42963))))
              : (c <= 42969 || (c < 43020
                ? (c < 43011
                  ? (c >= 42994 && c <= 43009)
                  : (c <= 43013 || (c >= 43015 && c <= 43018)))
                : (c <= 43042 || (c < 43072
                  ? (c >= 43056 && c <= 43061)
                  : c <= 43123)))))))))))
      : (c <= 43187 || (c < 65345
        ? (c < 43808
          ? (c < 43600
            ? (c < 43396
              ? (c < 43261
                ? (c < 43250
                  ? (c >= 43216 && c <= 43225)
                  : (c <= 43255 || c == 43259))
                : (c <= 43262 || (c < 43312
                  ? (c >= 43264 && c <= 43301)
                  : (c <= 43334 || (c >= 43360 && c <= 43388)))))
              : (c <= 43442 || (c < 43520
                ? (c < 43488
                  ? (c >= 43471 && c <= 43481)
                  : (c <= 43492 || (c >= 43494 && c <= 43518)))
                : (c <= 43560 || (c < 43588
                  ? (c >= 43584 && c <= 43586)
                  : c <= 43595)))))
            : (c <= 43609 || (c < 43714
              ? (c < 43697
                ? (c < 43642
                  ? (c >= 43616 && c <= 43638)
                  : (c <= 43642 || (c >= 43646 && c <= 43695)))
                : (c <= 43697 || (c < 43705
                  ? (c >= 43701 && c <= 43702)
                  : (c <= 43709 || c == 43712))))
              : (c <= 43714 || (c < 43777
                ? (c < 43744
                  ? (c >= 43739 && c <= 43741)
                  : (c <= 43754 || (c >= 43762 && c <= 43764)))
                : (c <= 43782 || (c < 43793
                  ? (c >= 43785 && c <= 43790)
                  : c <= 43798)))))))
          : (c <= 43814 || (c < 64287
            ? (c < 55216
              ? (c < 43888
                ? (c < 43824
                  ? (c >= 43816 && c <= 43822)
                  : (c <= 43866 || (c >= 43868 && c <= 43881)))
                : (c <= 44002 || (c < 44032
                  ? (c >= 44016 && c <= 44025)
                  : (c <= 44032 || c == 55203))))
              : (c <= 55238 || (c < 64256
                ? (c < 63744
                  ? (c >= 55243 && c <= 55291)
                  : (c <= 64109 || (c >= 64112 && c <= 64217)))
                : (c <= 64262 || (c < 64285
                  ? (c >= 64275 && c <= 64279)
                  : c <= 64285)))))
            : (c <= 64296 || (c < 64848
              ? (c < 64320
                ? (c < 64312
                  ? (c >= 64298 && c <= 64310)
                  : (c <= 64316 || c == 64318))
                : (c <= 64321 || (c < 64326
                  ? (c >= 64323 && c <= 64324)
                  : (c <= 64433 || (c >= 64467 && c <= 64829)))))
              : (c <= 64911 || (c < 65142
                ? (c < 65008
                  ? (c >= 64914 && c <= 64967)
                  : (c <= 65019 || (c >= 65136 && c <= 65140)))
                : (c <= 65276 || (c < 65313
                  ? (c >= 65296 && c <= 65305)
                  : c <= 65338)))))))))
        : (c <= 65370 || (c < 66816
          ? (c < 65930
            ? (c < 65576
              ? (c < 65490
                ? (c < 65474
                  ? (c >= 65382 && c <= 65470)
                  : (c <= 65479 || (c >= 65482 && c <= 65487)))
                : (c <= 65495 || (c < 65536
                  ? (c >= 65498 && c <= 65500)
                  : (c <= 65547 || (c >= 65549 && c <= 65574)))))
              : (c <= 65594 || (c < 65664
                ? (c < 65599
                  ? (c >= 65596 && c <= 65597)
                  : (c <= 65613 || (c >= 65616 && c <= 65629)))
                : (c <= 65786 || (c < 65856
                  ? (c >= 65799 && c <= 65843)
                  : c <= 65912)))))
            : (c <= 65931 || (c < 66464
              ? (c < 66304
                ? (c < 66208
                  ? (c >= 66176 && c <= 66204)
                  : (c <= 66256 || (c >= 66273 && c <= 66299)))
                : (c <= 66339 || (c < 66384
                  ? (c >= 66349 && c <= 66378)
                  : (c <= 66421 || (c >= 66432 && c <= 66461)))))
              : (c <= 66499 || (c < 66720
                ? (c < 66513
                  ? (c >= 66504 && c <= 66511)
                  : (c <= 66517 || (c >= 66560 && c <= 66717)))
                : (c <= 66729 || (c < 66776
                  ? (c >= 66736 && c <= 66771)
                  : c <= 66811)))))))
          : (c <= 66855 || (c < 67506
            ? (c < 66995
              ? (c < 66956
                ? (c < 66928
                  ? (c >= 66864 && c <= 66915)
                  : (c <= 66938 || (c >= 66940 && c <= 66954)))
                : (c <= 66962 || (c < 66967
                  ? (c >= 66964 && c <= 66965)
                  : (c <= 66977 || (c >= 66979 && c <= 66993)))))
              : (c <= 67001 || (c < 67424
                ? (c < 67072
                  ? (c >= 67003 && c <= 67004)
                  : (c <= 67382 || (c >= 67392 && c <= 67413)))
                : (c <= 67431 || (c < 67463
                  ? (c >= 67456 && c <= 67461)
                  : c <= 67504)))))
            : (c <= 67514 || (c < 67672
              ? (c < 67639
                ? (c < 67592
                  ? (c >= 67584 && c <= 67589)
                  : (c <= 67592 || (c >= 67594 && c <= 67637)))
                : (c <= 67640 || (c < 67647
                  ? c == 67644
                  : c <= 67669)))
              : (c <= 67702 || (c < 67828
                ? (c < 67751
                  ? (c >= 67705 && c <= 67742)
                  : (c <= 67759 || (c >= 67808 && c <= 67826)))
                : (c <= 67829 || (c < 67872
                  ? (c >= 67835 && c <= 67867)
                  : c <= 67883)))))))))))))));
}

static inline bool sym_identifier_character_set_1(int32_t c) {
  return (c < 6656
    ? (c < 2979
      ? (c < 2308
        ? (c < 1376
          ? (c < 880
            ? (c < 192
              ? (c < 170
                ? (c < '_'
                  ? (c >= 'A' && c <= 'Z')
                  : (c <= '_' || (c >= 'a' && c <= 'z')))
                : (c <= 170 || (c < 186
                  ? c == 181
                  : c <= 186)))
              : (c <= 214 || (c < 736
                ? (c < 248
                  ? (c >= 216 && c <= 246)
                  : (c <= 705 || (c >= 710 && c <= 721)))
                : (c <= 740 || (c < 750
                  ? c == 748
                  : c <= 750)))))
            : (c <= 884 || (c < 910
              ? (c < 902
                ? (c < 890
                  ? (c >= 886 && c <= 887)
                  : (c <= 893 || c == 895))
                : (c <= 902 || (c < 908
                  ? (c >= 904 && c <= 906)
                  : c <= 908)))
              : (c <= 929 || (c < 1162
                ? (c < 1015
                  ? (c >= 931 && c <= 1013)
                  : c <= 1153)
                : (c <= 1327 || (c < 1369
                  ? (c >= 1329 && c <= 1366)
                  : c <= 1369)))))))
          : (c <= 1416 || (c < 1969
            ? (c < 1765
              ? (c < 1646
                ? (c < 1519
                  ? (c >= 1488 && c <= 1514)
                  : (c <= 1522 || (c >= 1568 && c <= 1610)))
                : (c <= 1647 || (c < 1749
                  ? (c >= 1649 && c <= 1747)
                  : c <= 1749)))
              : (c <= 1766 || (c < 1808
                ? (c < 1786
                  ? (c >= 1774 && c <= 1775)
                  : (c <= 1788 || c == 1791))
                : (c <= 1808 || (c < 1869
                  ? (c >= 1810 && c <= 1839)
                  : c <= 1957)))))
            : (c <= 1969 || (c < 2088
              ? (c < 2048
                ? (c < 2036
                  ? (c >= 1994 && c <= 2026)
                  : (c <= 2037 || c == 2042))
                : (c <= 2069 || (c < 2084
                  ? c == 2074
                  : c <= 2084)))
              : (c <= 2088 || (c < 2160
                ? (c < 2144
                  ? (c >= 2112 && c <= 2136)
                  : c <= 2154)
                : (c <= 2183 || (c < 2208
                  ? (c >= 2185 && c <= 2190)
                  : c <= 2249)))))))))
        : (c <= 2361 || (c < 2693
          ? (c < 2527
            ? (c < 2451
              ? (c < 2417
                ? (c < 2384
                  ? c == 2365
                  : (c <= 2384 || (c >= 2392 && c <= 2401)))
                : (c <= 2432 || (c < 2447
                  ? (c >= 2437 && c <= 2444)
                  : c <= 2448)))
              : (c <= 2472 || (c < 2493
                ? (c < 2482
                  ? (c >= 2474 && c <= 2480)
                  : (c <= 2482 || (c >= 2486 && c <= 2489)))
                : (c <= 2493 || (c < 2524
                  ? c == 2510
                  : c <= 2525)))))
            : (c <= 2529 || (c < 2610
              ? (c < 2575
                ? (c < 2556
                  ? (c >= 2544 && c <= 2545)
                  : (c <= 2556 || (c >= 2565 && c <= 2570)))
                : (c <= 2576 || (c < 2602
                  ? (c >= 2579 && c <= 2600)
                  : c <= 2608)))
              : (c <= 2611 || (c < 2649
                ? (c < 2616
                  ? (c >= 2613 && c <= 2614)
                  : c <= 2617)
                : (c <= 2652 || (c < 2674
                  ? c == 2654
                  : c <= 2676)))))))
          : (c <= 2701 || (c < 2866
            ? (c < 2768
              ? (c < 2738
                ? (c < 2707
                  ? (c >= 2703 && c <= 2705)
                  : (c <= 2728 || (c >= 2730 && c <= 2736)))
                : (c <= 2739 || (c < 2749
                  ? (c >= 2741 && c <= 2745)
                  : c <= 2749)))
              : (c <= 2768 || (c < 2831
                ? (c < 2809
                  ? (c >= 2784 && c <= 2785)
                  : (c <= 2809 || (c >= 2821 && c <= 2828)))
                : (c <= 2832 || (c < 2858
                  ? (c >= 2835 && c <= 2856)
                  : c <= 2864)))))
            : (c <= 2867 || (c < 2949
              ? (c < 2911
                ? (c < 2877
                  ? (c >= 2869 && c <= 2873)
                  : (c <= 2877 || (c >= 2908 && c <= 2909)))
                : (c <= 2913 || (c < 2947
                  ? c == 2929
                  : c <= 2947)))
              : (c <= 2954 || (c < 2969
                ? (c < 2962
                  ? (c >= 2958 && c <= 2960)
                  : c <= 2965)
                : (c <= 2970 || (c < 2974
                  ? c == 2972
                  : c <= 2975)))))))))))
      : (c <= 2980 || (c < 4159
        ? (c < 3412
          ? (c < 3214
            ? (c < 3114
              ? (c < 3077
                ? (c < 2990
                  ? (c >= 2984 && c <= 2986)
                  : (c <= 3001 || c == 3024))
                : (c <= 3084 || (c < 3090
                  ? (c >= 3086 && c <= 3088)
                  : c <= 3112)))
              : (c <= 3129 || (c < 3168
                ? (c < 3160
                  ? c == 3133
                  : (c <= 3162 || c == 3165))
                : (c <= 3169 || (c < 3205
                  ? c == 3200
                  : c <= 3212)))))
            : (c <= 3216 || (c < 3313
              ? (c < 3261
                ? (c < 3242
                  ? (c >= 3218 && c <= 3240)
                  : (c <= 3251 || (c >= 3253 && c <= 3257)))
                : (c <= 3261 || (c < 3296
                  ? (c >= 3293 && c <= 3294)
                  : c <= 3297)))
              : (c <= 3314 || (c < 3346
                ? (c < 3342
                  ? (c >= 3332 && c <= 3340)
                  : c <= 3344)
                : (c <= 3386 || (c < 3406
                  ? c == 3389
                  : c <= 3406)))))))
          : (c <= 3414 || (c < 3724
            ? (c < 3520
              ? (c < 3482
                ? (c < 3450
                  ? (c >= 3423 && c <= 3425)
                  : (c <= 3455 || (c >= 3461 && c <= 3478)))
                : (c <= 3505 || (c < 3517
                  ? (c >= 3507 && c <= 3515)
                  : c <= 3517)))
              : (c <= 3526 || (c < 3713
                ? (c < 3634
                  ? (c >= 3585 && c <= 3632)
                  : (c <= 3635 || (c >= 3648 && c <= 3654)))
                : (c <= 3714 || (c < 3718
                  ? c == 3716
                  : c <= 3722)))))
            : (c <= 3747 || (c < 3804
              ? (c < 3773
                ? (c < 3751
                  ? c == 3749
                  : (c <= 3760 || (c >= 3762 && c <= 3763)))
                : (c <= 3773 || (c < 3782
                  ? (c >= 3776 && c <= 3780)
                  : c <= 3782)))
              : (c <= 3807 || (c < 3913
                ? (c < 3904
                  ? c == 3840
                  : c <= 3911)
                : (c <= 3948 || (c < 4096
                  ? (c >= 3976 && c <= 3980)
                  : c <= 4138)))))))))
        : (c <= 4159 || (c < 4888
          ? (c < 4688
            ? (c < 4238
              ? (c < 4197
                ? (c < 4186
                  ? (c >= 4176 && c <= 4181)
                  : (c <= 4189 || c == 4193))
                : (c <= 4198 || (c < 4213
                  ? (c >= 4206 && c <= 4208)
                  : c <= 4225)))
              : (c <= 4238 || (c < 4304
                ? (c < 4295
                  ? (c >= 4256 && c <= 4293)
                  : (c <= 4295 || c == 4301))
                : (c <= 4346 || (c < 4682
                  ? (c >= 4348 && c <= 4680)
                  : c <= 4685)))))
            : (c <= 4694 || (c < 4792
              ? (c < 4746
                ? (c < 4698
                  ? c == 4696
                  : (c <= 4701 || (c >= 4704 && c <= 4744)))
                : (c <= 4749 || (c < 4786
                  ? (c >= 4752 && c <= 4784)
                  : c <= 4789)))
              : (c <= 4798 || (c < 4808
                ? (c < 4802
                  ? c == 4800
                  : c <= 4805)
                : (c <= 4822 || (c < 4882
                  ? (c >= 4824 && c <= 4880)
                  : c <= 4885)))))))
          : (c <= 4954 || (c < 6016
            ? (c < 5792
              ? (c < 5121
                ? (c < 5024
                  ? (c >= 4992 && c <= 5007)
                  : (c <= 5109 || (c >= 5112 && c <= 5117)))
                : (c <= 5740 || (c < 5761
                  ? (c >= 5743 && c <= 5759)
                  : c <= 5786)))
              : (c <= 5866 || (c < 5952
                ? (c < 5888
                  ? (c >= 5873 && c <= 5880)
                  : (c <= 5905 || (c >= 5919 && c <= 5937)))
                : (c <= 5969 || (c < 5998
                  ? (c >= 5984 && c <= 5996)
                  : c <= 6000)))))
            : (c <= 6067 || (c < 6320
              ? (c < 6272
                ? (c < 6108
                  ? c == 6103
                  : (c <= 6108 || (c >= 6176 && c <= 6264)))
                : (c <= 6276 || (c < 6314
                  ? (c >= 6279 && c <= 6312)
                  : c <= 6314)))
              : (c <= 6389 || (c < 6512
                ? (c < 6480
                  ? (c >= 6400 && c <= 6430)
                  : c <= 6509)
                : (c <= 6516 || (c < 6576
                  ? (c >= 6528 && c <= 6571)
                  : c <= 6601)))))))))))))
    : (c <= 6678 || (c < 43259
      ? (c < 8579
        ? (c < 8031
          ? (c < 7401
            ? (c < 7098
              ? (c < 6981
                ? (c < 6823
                  ? (c >= 6688 && c <= 6740)
                  : (c <= 6823 || (c >= 6917 && c <= 6963)))
                : (c <= 6988 || (c < 7086
                  ? (c >= 7043 && c <= 7072)
                  : c <= 7087)))
              : (c <= 7141 || (c < 7296
                ? (c < 7245
                  ? (c >= 7168 && c <= 7203)
                  : (c <= 7247 || (c >= 7258 && c <= 7293)))
                : (c <= 7304 || (c < 7357
                  ? (c >= 7312 && c <= 7354)
                  : c <= 7359)))))
            : (c <= 7404 || (c < 7968
              ? (c < 7424
                ? (c < 7413
                  ? (c >= 7406 && c <= 7411)
                  : (c <= 7414 || c == 7418))
                : (c <= 7615 || (c < 7960
                  ? (c >= 7680 && c <= 7957)
                  : c <= 7965)))
              : (c <= 8005 || (c < 8025
                ? (c < 8016
                  ? (c >= 8008 && c <= 8013)
                  : c <= 8023)
                : (c <= 8025 || (c < 8029
                  ? c == 8027
                  : c <= 8029)))))))
          : (c <= 8061 || (c < 8450
            ? (c < 8150
              ? (c < 8130
                ? (c < 8118
                  ? (c >= 8064 && c <= 8116)
                  : (c <= 8124 || c == 8126))
                : (c <= 8132 || (c < 8144
                  ? (c >= 8134 && c <= 8140)
                  : c <= 8147)))
              : (c <= 8155 || (c < 8305
                ? (c < 8178
                  ? (c >= 8160 && c <= 8172)
                  : (c <= 8180 || (c >= 8182 && c <= 8188)))
                : (c <= 8305 || (c < 8336
                  ? c == 8319
                  : c <= 8348)))))
            : (c <= 8450 || (c < 8488
              ? (c < 8473
                ? (c < 8458
                  ? c == 8455
                  : (c <= 8467 || c == 8469))
                : (c <= 8477 || (c < 8486
                  ? c == 8484
                  : c <= 8486)))
              : (c <= 8488 || (c < 8508
                ? (c < 8495
                  ? (c >= 8490 && c <= 8493)
                  : c <= 8505)
                : (c <= 8511 || (c < 8526
                  ? (c >= 8517 && c <= 8521)
                  : c <= 8526)))))))))
        : (c <= 8580 || (c < 12593
          ? (c < 11712
            ? (c < 11568
              ? (c < 11520
                ? (c < 11499
                  ? (c >= 11264 && c <= 11492)
                  : (c <= 11502 || (c >= 11506 && c <= 11507)))
                : (c <= 11557 || (c < 11565
                  ? c == 11559
                  : c <= 11565)))
              : (c <= 11623 || (c < 11688
                ? (c < 11648
                  ? c == 11631
                  : (c <= 11670 || (c >= 11680 && c <= 11686)))
                : (c <= 11694 || (c < 11704
                  ? (c >= 11696 && c <= 11702)
                  : c <= 11710)))))
            : (c <= 11718 || (c < 12347
              ? (c < 11823
                ? (c < 11728
                  ? (c >= 11720 && c <= 11726)
                  : (c <= 11734 || (c >= 11736 && c <= 11742)))
                : (c <= 11823 || (c < 12337
                  ? (c >= 12293 && c <= 12294)
                  : c <= 12341)))
              : (c <= 12348 || (c < 12449
                ? (c < 12445
                  ? (c >= 12353 && c <= 12438)
                  : c <= 12447)
                : (c <= 12538 || (c < 12549
                  ? (c >= 12540 && c <= 12543)
                  : c <= 12591)))))))
          : (c <= 12686 || (c < 42775
            ? (c < 42192
              ? (c < 19903
                ? (c < 12784
                  ? (c >= 12704 && c <= 12735)
                  : (c <= 12799 || c == 13312))
                : (c <= 19903 || (c < 40959
                  ? c == 19968
                  : c <= 42124)))
              : (c <= 42237 || (c < 42560
                ? (c < 42512
                  ? (c >= 42240 && c <= 42508)
                  : (c <= 42527 || (c >= 42538 && c <= 42539)))
                : (c <= 42606 || (c < 42656
                  ? (c >= 42623 && c <= 42653)
                  : c <= 42725)))))
            : (c <= 42783 || (c < 43011
              ? (c < 42963
                ? (c < 42891
                  ? (c >= 42786 && c <= 42888)
                  : (c <= 42954 || (c >= 42960 && c <= 42961)))
                : (c <= 42963 || (c < 42994
                  ? (c >= 42965 && c <= 42969)
                  : c <= 43009)))
              : (c <= 43013 || (c < 43072
                ? (c < 43020
                  ? (c >= 43015 && c <= 43018)
                  : c <= 43042)
                : (c <= 43123 || (c < 43250
                  ? (c >= 43138 && c <= 43187)
                  : c <= 43255)))))))))))
      : (c <= 43259 || (c < 65313
        ? (c < 43808
          ? (c < 43642
            ? (c < 43488
              ? (c < 43360
                ? (c < 43274
                  ? (c >= 43261 && c <= 43262)
                  : (c <= 43301 || (c >= 43312 && c <= 43334)))
                : (c <= 43388 || (c < 43471
                  ? (c >= 43396 && c <= 43442)
                  : c <= 43471)))
              : (c <= 43492 || (c < 43584
                ? (c < 43514
                  ? (c >= 43494 && c <= 43503)
                  : (c <= 43518 || (c >= 43520 && c <= 43560)))
                : (c <= 43586 || (c < 43616
                  ? (c >= 43588 && c <= 43595)
                  : c <= 43638)))))
            : (c <= 43642 || (c < 43739
              ? (c < 43705
                ? (c < 43697
                  ? (c >= 43646 && c <= 43695)
                  : (c <= 43697 || (c >= 43701 && c <= 43702)))
                : (c <= 43709 || (c < 43714
                  ? c == 43712
                  : c <= 43714)))
              : (c <= 43741 || (c < 43777
                ? (c < 43762
                  ? (c >= 43744 && c <= 43754)
                  : c <= 43764)
                : (c <= 43782 || (c < 43793
                  ? (c >= 43785 && c <= 43790)
                  : c <= 43798)))))))
          : (c <= 43814 || (c < 64287
            ? (c < 55216
              ? (c < 43888
                ? (c < 43824
                  ? (c >= 43816 && c <= 43822)
                  : (c <= 43866 || (c >= 43868 && c <= 43881)))
                : (c <= 44002 || (c < 55203
                  ? c == 44032
                  : c <= 55203)))
              : (c <= 55238 || (c < 64256
                ? (c < 63744
                  ? (c >= 55243 && c <= 55291)
                  : (c <= 64109 || (c >= 64112 && c <= 64217)))
                : (c <= 64262 || (c < 64285
                  ? (c >= 64275 && c <= 64279)
                  : c <= 64285)))))
            : (c <= 64296 || (c < 64467
              ? (c < 64320
                ? (c < 64312
                  ? (c >= 64298 && c <= 64310)
                  : (c <= 64316 || c == 64318))
                : (c <= 64321 || (c < 64326
                  ? (c >= 64323 && c <= 64324)
                  : c <= 64433)))
              : (c <= 64829 || (c < 65008
                ? (c < 64914
                  ? (c >= 64848 && c <= 64911)
                  : c <= 64967)
                : (c <= 65019 || (c < 65142
                  ? (c >= 65136 && c <= 65140)
                  : c <= 65276)))))))))
        : (c <= 65338 || (c < 66864
          ? (c < 66176
            ? (c < 65536
              ? (c < 65482
                ? (c < 65382
                  ? (c >= 65345 && c <= 65370)
                  : (c <= 65470 || (c >= 65474 && c <= 65479)))
                : (c <= 65487 || (c < 65498
                  ? (c >= 65490 && c <= 65495)
                  : c <= 65500)))
              : (c <= 65547 || (c < 65599
                ? (c < 65576
                  ? (c >= 65549 && c <= 65574)
                  : (c <= 65594 || (c >= 65596 && c <= 65597)))
                : (c <= 65613 || (c < 65664
                  ? (c >= 65616 && c <= 65629)
                  : c <= 65786)))))
            : (c <= 66204 || (c < 66464
              ? (c < 66370
                ? (c < 66304
                  ? (c >= 66208 && c <= 66256)
                  : (c <= 66335 || (c >= 66349 && c <= 66368)))
                : (c <= 66377 || (c < 66432
                  ? (c >= 66384 && c <= 66421)
                  : c <= 66461)))
              : (c <= 66499 || (c < 66736
                ? (c < 66560
                  ? (c >= 66504 && c <= 66511)
                  : c <= 66717)
                : (c <= 66771 || (c < 66816
                  ? (c >= 66776 && c <= 66811)
                  : c <= 66855)))))))
          : (c <= 66915 || (c < 67506
            ? (c < 66995
              ? (c < 66964
                ? (c < 66940
                  ? (c >= 66928 && c <= 66938)
                  : (c <= 66954 || (c >= 66956 && c <= 66962)))
                : (c <= 66965 || (c < 66979
                  ? (c >= 66967 && c <= 66977)
                  : c <= 66993)))
              : (c <= 67001 || (c < 67424
                ? (c < 67072
                  ? (c >= 67003 && c <= 67004)
                  : (c <= 67382 || (c >= 67392 && c <= 67413)))
                : (c <= 67431 || (c < 67463
                  ? (c >= 67456 && c <= 67461)
                  : c <= 67504)))))
            : (c <= 67514 || (c < 67680
              ? (c < 67639
                ? (c < 67592
                  ? (c >= 67584 && c <= 67589)
                  : (c <= 67592 || (c >= 67594 && c <= 67637)))
                : (c <= 67640 || (c < 67647
                  ? c == 67644
                  : c <= 67669)))
              : (c <= 67702 || (c < 67828
                ? (c < 67808
                  ? (c >= 67712 && c <= 67742)
                  : c <= 67826)
                : (c <= 67829 || (c < 67872
                  ? (c >= 67840 && c <= 67861)
                  : c <= 67883)))))))))))))));
}

static inline bool sym_identifier_character_set_2(int32_t c) {
  return (c < 6688
    ? (c < 2984
      ? (c < 2365
        ? (c < 1488
          ? (c < 886
            ? (c < 216
              ? (c < 181
                ? (c < '_'
                  ? (c >= 'A' && c <= 'Z')
                  : (c <= 'z' || c == 170))
                : (c <= 181 || (c < 192
                  ? c == 186
                  : c <= 214)))
              : (c <= 246 || (c < 748
                ? (c < 710
                  ? (c >= 248 && c <= 705)
                  : (c <= 721 || (c >= 736 && c <= 740)))
                : (c <= 748 || (c < 880
                  ? c == 750
                  : c <= 884)))))
            : (c <= 887 || (c < 931
              ? (c < 904
                ? (c < 895
                  ? (c >= 890 && c <= 893)
                  : (c <= 895 || c == 902))
                : (c <= 906 || (c < 910
                  ? c == 908
                  : c <= 929)))
              : (c <= 1013 || (c < 1329
                ? (c < 1162
                  ? (c >= 1015 && c <= 1153)
                  : c <= 1327)
                : (c <= 1366 || (c < 1376
                  ? c == 1369
                  : c <= 1416)))))))
          : (c <= 1514 || (c < 1994
            ? (c < 1774
              ? (c < 1649
                ? (c < 1568
                  ? (c >= 1519 && c <= 1522)
                  : (c <= 1610 || (c >= 1646 && c <= 1647)))
                : (c <= 1747 || (c < 1765
                  ? c == 1749
                  : c <= 1766)))
              : (c <= 1775 || (c < 1810
                ? (c < 1791
                  ? (c >= 1786 && c <= 1788)
                  : (c <= 1791 || c == 1808))
                : (c <= 1839 || (c < 1969
                  ? (c >= 1869 && c <= 1957)
                  : c <= 1969)))))
            : (c <= 2026 || (c < 2112
              ? (c < 2074
                ? (c < 2042
                  ? (c >= 2036 && c <= 2037)
                  : (c <= 2042 || (c >= 2048 && c <= 2069)))
                : (c <= 2074 || (c < 2088
                  ? c == 2084
                  : c <= 2088)))
              : (c <= 2136 || (c < 2185
                ? (c < 2160
                  ? (c >= 2144 && c <= 2154)
                  : c <= 2183)
                : (c <= 2190 || (c < 2308
                  ? (c >= 2208 && c <= 2249)
                  : c <= 2361)))))))))
        : (c <= 2365 || (c < 2703
          ? (c < 2544
            ? (c < 2474
              ? (c < 2437
                ? (c < 2392
                  ? c == 2384
                  : (c <= 2401 || (c >= 2417 && c <= 2432)))
                : (c <= 2444 || (c < 2451
                  ? (c >= 2447 && c <= 2448)
                  : c <= 2472)))
              : (c <= 2480 || (c < 2510
                ? (c < 2486
                  ? c == 2482
                  : (c <= 2489 || c == 2493))
                : (c <= 2510 || (c < 2527
                  ? (c >= 2524 && c <= 2525)
                  : c <= 2529)))))
            : (c <= 2545 || (c < 2613
              ? (c < 2579
                ? (c < 2565
                  ? c == 2556
                  : (c <= 2570 || (c >= 2575 && c <= 2576)))
                : (c <= 2600 || (c < 2610
                  ? (c >= 2602 && c <= 2608)
                  : c <= 2611)))
              : (c <= 2614 || (c < 2654
                ? (c < 2649
                  ? (c >= 2616 && c <= 2617)
                  : c <= 2652)
                : (c <= 2654 || (c < 2693
                  ? (c >= 2674 && c <= 2676)
                  : c <= 2701)))))))
          : (c <= 2705 || (c < 2869
            ? (c < 2784
              ? (c < 2741
                ? (c < 2730
                  ? (c >= 2707 && c <= 2728)
                  : (c <= 2736 || (c >= 2738 && c <= 2739)))
                : (c <= 2745 || (c < 2768
                  ? c == 2749
                  : c <= 2768)))
              : (c <= 2785 || (c < 2835
                ? (c < 2821
                  ? c == 2809
                  : (c <= 2828 || (c >= 2831 && c <= 2832)))
                : (c <= 2856 || (c < 2866
                  ? (c >= 2858 && c <= 2864)
                  : c <= 2867)))))
            : (c <= 2873 || (c < 2958
              ? (c < 2929
                ? (c < 2908
                  ? c == 2877
                  : (c <= 2909 || (c >= 2911 && c <= 2913)))
                : (c <= 2929 || (c < 2949
                  ? c == 2947
                  : c <= 2954)))
              : (c <= 2960 || (c < 2972
                ? (c < 2969
                  ? (c >= 2962 && c <= 2965)
                  : c <= 2970)
                : (c <= 2972 || (c < 2979
                  ? (c >= 2974 && c <= 2975)
                  : c <= 2980)))))))))))
      : (c <= 2986 || (c < 4176
        ? (c < 3423
          ? (c < 3218
            ? (c < 3133
              ? (c < 3086
                ? (c < 3024
                  ? (c >= 2990 && c <= 3001)
                  : (c <= 3024 || (c >= 3077 && c <= 3084)))
                : (c <= 3088 || (c < 3114
                  ? (c >= 3090 && c <= 3112)
                  : c <= 3129)))
              : (c <= 3133 || (c < 3200
                ? (c < 3165
                  ? (c >= 3160 && c <= 3162)
                  : (c <= 3165 || (c >= 3168 && c <= 3169)))
                : (c <= 3200 || (c < 3214
                  ? (c >= 3205 && c <= 3212)
                  : c <= 3216)))))
            : (c <= 3240 || (c < 3332
              ? (c < 3293
                ? (c < 3253
                  ? (c >= 3242 && c <= 3251)
                  : (c <= 3257 || c == 3261))
                : (c <= 3294 || (c < 3313
                  ? (c >= 3296 && c <= 3297)
                  : c <= 3314)))
              : (c <= 3340 || (c < 3389
                ? (c < 3346
                  ? (c >= 3342 && c <= 3344)
                  : c <= 3386)
                : (c <= 3389 || (c < 3412
                  ? c == 3406
                  : c <= 3414)))))))
          : (c <= 3425 || (c < 3749
            ? (c < 3585
              ? (c < 3507
                ? (c < 3461
                  ? (c >= 3450 && c <= 3455)
                  : (c <= 3478 || (c >= 3482 && c <= 3505)))
                : (c <= 3515 || (c < 3520
                  ? c == 3517
                  : c <= 3526)))
              : (c <= 3632 || (c < 3716
                ? (c < 3648
                  ? (c >= 3634 && c <= 3635)
                  : (c <= 3654 || (c >= 3713 && c <= 3714)))
                : (c <= 3716 || (c < 3724
                  ? (c >= 3718 && c <= 3722)
                  : c <= 3747)))))
            : (c <= 3749 || (c < 3840
              ? (c < 3776
                ? (c < 3762
                  ? (c >= 3751 && c <= 3760)
                  : (c <= 3763 || c == 3773))
                : (c <= 3780 || (c < 3804
                  ? c == 3782
                  : c <= 3807)))
              : (c <= 3840 || (c < 3976
                ? (c < 3913
                  ? (c >= 3904 && c <= 3911)
                  : c <= 3948)
                : (c <= 3980 || (c < 4159
                  ? (c >= 4096 && c <= 4138)
                  : c <= 4159)))))))))
        : (c <= 4181 || (c < 4992
          ? (c < 4696
            ? (c < 4256
              ? (c < 4206
                ? (c < 4193
                  ? (c >= 4186 && c <= 4189)
                  : (c <= 4193 || (c >= 4197 && c <= 4198)))
                : (c <= 4208 || (c < 4238
                  ? (c >= 4213 && c <= 4225)
                  : c <= 4238)))
              : (c <= 4293 || (c < 4348
                ? (c < 4301
                  ? c == 4295
                  : (c <= 4301 || (c >= 4304 && c <= 4346)))
                : (c <= 4680 || (c < 4688
                  ? (c >= 4682 && c <= 4685)
                  : c <= 4694)))))
            : (c <= 4696 || (c < 4800
              ? (c < 4752
                ? (c < 4704
                  ? (c >= 4698 && c <= 4701)
                  : (c <= 4744 || (c >= 4746 && c <= 4749)))
                : (c <= 4784 || (c < 4792
                  ? (c >= 4786 && c <= 4789)
                  : c <= 4798)))
              : (c <= 4800 || (c < 4824
                ? (c < 4808
                  ? (c >= 4802 && c <= 4805)
                  : c <= 4822)
                : (c <= 4880 || (c < 4888
                  ? (c >= 4882 && c <= 4885)
                  : c <= 4954)))))))
          : (c <= 5007 || (c < 6103
            ? (c < 5873
              ? (c < 5743
                ? (c < 5112
                  ? (c >= 5024 && c <= 5109)
                  : (c <= 5117 || (c >= 5121 && c <= 5740)))
                : (c <= 5759 || (c < 5792
                  ? (c >= 5761 && c <= 5786)
                  : c <= 5866)))
              : (c <= 5880 || (c < 5984
                ? (c < 5919
                  ? (c >= 5888 && c <= 5905)
                  : (c <= 5937 || (c >= 5952 && c <= 5969)))
                : (c <= 5996 || (c < 6016
                  ? (c >= 5998 && c <= 6000)
                  : c <= 6067)))))
            : (c <= 6103 || (c < 6400
              ? (c < 6279
                ? (c < 6176
                  ? c == 6108
                  : (c <= 6264 || (c >= 6272 && c <= 6276)))
                : (c <= 6312 || (c < 6320
                  ? c == 6314
                  : c <= 6389)))
              : (c <= 6430 || (c < 6528
                ? (c < 6512
                  ? (c >= 6480 && c <= 6509)
                  : c <= 6516)
                : (c <= 6571 || (c < 6656
                  ? (c >= 6576 && c <= 6601)
                  : c <= 6678)))))))))))))
    : (c <= 6740 || (c < 43261
      ? (c < 11264
        ? (c < 8064
          ? (c < 7406
            ? (c < 7168
              ? (c < 7043
                ? (c < 6917
                  ? c == 6823
                  : (c <= 6963 || (c >= 6981 && c <= 6988)))
                : (c <= 7072 || (c < 7098
                  ? (c >= 7086 && c <= 7087)
                  : c <= 7141)))
              : (c <= 7203 || (c < 7312
                ? (c < 7258
                  ? (c >= 7245 && c <= 7247)
                  : (c <= 7293 || (c >= 7296 && c <= 7304)))
                : (c <= 7354 || (c < 7401
                  ? (c >= 7357 && c <= 7359)
                  : c <= 7404)))))
            : (c <= 7411 || (c < 8008
              ? (c < 7680
                ? (c < 7418
                  ? (c >= 7413 && c <= 7414)
                  : (c <= 7418 || (c >= 7424 && c <= 7615)))
                : (c <= 7957 || (c < 7968
                  ? (c >= 7960 && c <= 7965)
                  : c <= 8005)))
              : (c <= 8013 || (c < 8027
                ? (c < 8025
                  ? (c >= 8016 && c <= 8023)
                  : c <= 8025)
                : (c <= 8027 || (c < 8031
                  ? c == 8029
                  : c <= 8061)))))))
          : (c <= 8116 || (c < 8455
            ? (c < 8160
              ? (c < 8134
                ? (c < 8126
                  ? (c >= 8118 && c <= 8124)
                  : (c <= 8126 || (c >= 8130 && c <= 8132)))
                : (c <= 8140 || (c < 8150
                  ? (c >= 8144 && c <= 8147)
                  : c <= 8155)))
              : (c <= 8172 || (c < 8319
                ? (c < 8182
                  ? (c >= 8178 && c <= 8180)
                  : (c <= 8188 || c == 8305))
                : (c <= 8319 || (c < 8450
                  ? (c >= 8336 && c <= 8348)
                  : c <= 8450)))))
            : (c <= 8455 || (c < 8490
              ? (c < 8484
                ? (c < 8469
                  ? (c >= 8458 && c <= 8467)
                  : (c <= 8469 || (c >= 8473 && c <= 8477)))
                : (c <= 8484 || (c < 8488
                  ? c == 8486
                  : c <= 8488)))
              : (c <= 8493 || (c < 8517
                ? (c < 8508
                  ? (c >= 8495 && c <= 8505)
                  : c <= 8511)
                : (c <= 8521 || (c < 8579
                  ? c == 8526
                  : c <= 8580)))))))))
        : (c <= 11492 || (c < 12704
          ? (c < 11720
            ? (c < 11631
              ? (c < 11559
                ? (c < 11506
                  ? (c >= 11499 && c <= 11502)
                  : (c <= 11507 || (c >= 11520 && c <= 11557)))
                : (c <= 11559 || (c < 11568
                  ? c == 11565
                  : c <= 11623)))
              : (c <= 11631 || (c < 11696
                ? (c < 11680
                  ? (c >= 11648 && c <= 11670)
                  : (c <= 11686 || (c >= 11688 && c <= 11694)))
                : (c <= 11702 || (c < 11712
                  ? (c >= 11704 && c <= 11710)
                  : c <= 11718)))))
            : (c <= 11726 || (c < 12353
              ? (c < 12293
                ? (c < 11736
                  ? (c >= 11728 && c <= 11734)
                  : (c <= 11742 || c == 11823))
                : (c <= 12294 || (c < 12347
                  ? (c >= 12337 && c <= 12341)
                  : c <= 12348)))
              : (c <= 12438 || (c < 12540
                ? (c < 12449
                  ? (c >= 12445 && c <= 12447)
                  : c <= 12538)
                : (c <= 12543 || (c < 12593
                  ? (c >= 12549 && c <= 12591)
                  : c <= 12686)))))))
          : (c <= 12735 || (c < 42786
            ? (c < 42240
              ? (c < 19968
                ? (c < 13312
                  ? (c >= 12784 && c <= 12799)
                  : (c <= 13312 || c == 19903))
                : (c <= 19968 || (c < 42192
                  ? (c >= 40959 && c <= 42124)
                  : c <= 42237)))
              : (c <= 42508 || (c < 42623
                ? (c < 42538
                  ? (c >= 42512 && c <= 42527)
                  : (c <= 42539 || (c >= 42560 && c <= 42606)))
                : (c <= 42653 || (c < 42775
                  ? (c >= 42656 && c <= 42725)
                  : c <= 42783)))))
            : (c <= 42888 || (c < 43015
              ? (c < 42965
                ? (c < 42960
                  ? (c >= 42891 && c <= 42954)
                  : (c <= 42961 || c == 42963))
                : (c <= 42969 || (c < 43011
                  ? (c >= 42994 && c <= 43009)
                  : c <= 43013)))
              : (c <= 43018 || (c < 43138
                ? (c < 43072
                  ? (c >= 43020 && c <= 43042)
                  : c <= 43123)
                : (c <= 43187 || (c < 43259
                  ? (c >= 43250 && c <= 43255)
                  : c <= 43259)))))))))))
      : (c <= 43262 || (c < 65345
        ? (c < 43816
          ? (c < 43646
            ? (c < 43494
              ? (c < 43396
                ? (c < 43312
                  ? (c >= 43274 && c <= 43301)
                  : (c <= 43334 || (c >= 43360 && c <= 43388)))
                : (c <= 43442 || (c < 43488
                  ? c == 43471
                  : c <= 43492)))
              : (c <= 43503 || (c < 43588
                ? (c < 43520
                  ? (c >= 43514 && c <= 43518)
                  : (c <= 43560 || (c >= 43584 && c <= 43586)))
                : (c <= 43595 || (c < 43642
                  ? (c >= 43616 && c <= 43638)
                  : c <= 43642)))))
            : (c <= 43695 || (c < 43744
              ? (c < 43712
                ? (c < 43701
                  ? c == 43697
                  : (c <= 43702 || (c >= 43705 && c <= 43709)))
                : (c <= 43712 || (c < 43739
                  ? c == 43714
                  : c <= 43741)))
              : (c <= 43754 || (c < 43785
                ? (c < 43777
                  ? (c >= 43762 && c <= 43764)
                  : c <= 43782)
                : (c <= 43790 || (c < 43808
                  ? (c >= 43793 && c <= 43798)
                  : c <= 43814)))))))
          : (c <= 43822 || (c < 64298
            ? (c < 55243
              ? (c < 44032
                ? (c < 43868
                  ? (c >= 43824 && c <= 43866)
                  : (c <= 43881 || (c >= 43888 && c <= 44002)))
                : (c <= 44032 || (c < 55216
                  ? c == 55203
                  : c <= 55238)))
              : (c <= 55291 || (c < 64275
                ? (c < 64112
                  ? (c >= 63744 && c <= 64109)
                  : (c <= 64217 || (c >= 64256 && c <= 64262)))
                : (c <= 64279 || (c < 64287
                  ? c == 64285
                  : c <= 64296)))))
            : (c <= 64310 || (c < 64848
              ? (c < 64323
                ? (c < 64318
                  ? (c >= 64312 && c <= 64316)
                  : (c <= 64318 || (c >= 64320 && c <= 64321)))
                : (c <= 64324 || (c < 64467
                  ? (c >= 64326 && c <= 64433)
                  : c <= 64829)))
              : (c <= 64911 || (c < 65136
                ? (c < 65008
                  ? (c >= 64914 && c <= 64967)
                  : c <= 65019)
                : (c <= 65140 || (c < 65313
                  ? (c >= 65142 && c <= 65276)
                  : c <= 65338)))))))))
        : (c <= 65370 || (c < 66928
          ? (c < 66208
            ? (c < 65549
              ? (c < 65490
                ? (c < 65474
                  ? (c >= 65382 && c <= 65470)
                  : (c <= 65479 || (c >= 65482 && c <= 65487)))
                : (c <= 65495 || (c < 65536
                  ? (c >= 65498 && c <= 65500)
                  : c <= 65547)))
              : (c <= 65574 || (c < 65616
                ? (c < 65596
                  ? (c >= 65576 && c <= 65594)
                  : (c <= 65597 || (c >= 65599 && c <= 65613)))
                : (c <= 65629 || (c < 66176
                  ? (c >= 65664 && c <= 65786)
                  : c <= 66204)))))
            : (c <= 66256 || (c < 66504
              ? (c < 66384
                ? (c < 66349
                  ? (c >= 66304 && c <= 66335)
                  : (c <= 66368 || (c >= 66370 && c <= 66377)))
                : (c <= 66421 || (c < 66464
                  ? (c >= 66432 && c <= 66461)
                  : c <= 66499)))
              : (c <= 66511 || (c < 66776
                ? (c < 66736
                  ? (c >= 66560 && c <= 66717)
                  : c <= 66771)
                : (c <= 66811 || (c < 66864
                  ? (c >= 66816 && c <= 66855)
                  : c <= 66915)))))))
          : (c <= 66938 || (c < 67506
            ? (c < 67003
              ? (c < 66967
                ? (c < 66956
                  ? (c >= 66940 && c <= 66954)
                  : (c <= 66962 || (c >= 66964 && c <= 66965)))
                : (c <= 66977 || (c < 66995
                  ? (c >= 66979 && c <= 66993)
                  : c <= 67001)))
              : (c <= 67004 || (c < 67424
                ? (c < 67392
                  ? (c >= 67072 && c <= 67382)
                  : c <= 67413)
                : (c <= 67431 || (c < 67463
                  ? (c >= 67456 && c <= 67461)
                  : c <= 67504)))))
            : (c <= 67514 || (c < 67680
              ? (c < 67639
                ? (c < 67592
                  ? (c >= 67584 && c <= 67589)
                  : (c <= 67592 || (c >= 67594 && c <= 67637)))
                : (c <= 67640 || (c < 67647
                  ? c == 67644
                  : c <= 67669)))
              : (c <= 67702 || (c < 67828
                ? (c < 67808
                  ? (c >= 67712 && c <= 67742)
                  : c <= 67826)
                : (c <= 67829 || (c < 67872
                  ? (c >= 67840 && c <= 67861)
                  : c <= 67883)))))))))))))));
}

static bool ts_lex(TSLexer *lexer, TSStateId state) {
  START_LEXER();
  eof = lexer->eof(lexer);
  switch (state) {
    case 0:
      if (eof) ADVANCE(12);
      if (lookahead == '!') ADVANCE(79);
      if (lookahead == '"') ADVANCE(34);
      if (lookahead == '#') ADVANCE(74);
      if (lookahead == '$') ADVANCE(73);
      if (lookahead == '%') ADVANCE(72);
      if (lookahead == '&') ADVANCE(82);
      if (lookahead == '\'') ADVANCE(78);
      if (lookahead == '(') ADVANCE(23);
      if (lookahead == ')') ADVANCE(24);
      if (lookahead == '*') ADVANCE(68);
      if (lookahead == '+') ADVANCE(69);
      if (lookahead == ',') ADVANCE(16);
      if (lookahead == '-') ADVANCE(70);
      if (lookahead == '.') ADVANCE(22);
      if (lookahead == '/') ADVANCE(71);
      if (lookahead == ':') ADVANCE(20);
      if (lookahead == ';') ADVANCE(19);
      if (lookahead == '<') ADVANCE(15);
      if (lookahead == '=') ADVANCE(83);
      if (lookahead == '>') ADVANCE(18);
      if (lookahead == '@') ADVANCE(75);
      if (lookahead == '[') ADVANCE(25);
      if (lookahead == '\\') ADVANCE(10);
      if (lookahead == ']') ADVANCE(26);
      if (lookahead == '^') ADVANCE(76);
      if (lookahead == '`') ADVANCE(77);
      if (lookahead == '{') ADVANCE(27);
      if (lookahead == '|') ADVANCE(81);
      if (lookahead == '}') ADVANCE(28);
      if (lookahead == '~') ADVANCE(80);
      if (lookahead == 8722) ADVANCE(6);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') SKIP(11)
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(31);
      if (aux_sym_field_token1_character_set_1(lookahead)) ADVANCE(29);
      END_STATE();
    case 1:
      if (lookahead == '"') ADVANCE(34);
      if (lookahead == '/') ADVANCE(35);
      if (lookahead == '\\') ADVANCE(10);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') ADVANCE(38);
      if (lookahead != 0) ADVANCE(41);
      END_STATE();
    case 2:
      if (lookahead == '(') ADVANCE(23);
      if (lookahead == ',') ADVANCE(16);
      if (lookahead == '/') ADVANCE(3);
      if (lookahead == '<') ADVANCE(14);
      if (lookahead == '>') ADVANCE(17);
      if (lookahead == '{') ADVANCE(27);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') SKIP(2)
      if (sym_identifier_character_set_1(lookahead)) ADVANCE(30);
      END_STATE();
    case 3:
      if (lookahead == '*') ADVANCE(5);
      if (lookahead == '/') ADVANCE(43);
      END_STATE();
    case 4:
      if (lookahead == '*') ADVANCE(4);
      if (lookahead == '/') ADVANCE(47);
      if (lookahead != 0) ADVANCE(5);
      END_STATE();
    case 5:
      if (lookahead == '*') ADVANCE(4);
      if (lookahead != 0) ADVANCE(5);
      END_STATE();
    case 6:
      if (lookahead == '=') ADVANCE(52);
      if (lookahead == '>') ADVANCE(55);
      END_STATE();
    case 7:
      if (lookahead == '+' ||
          lookahead == '-') ADVANCE(9);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(33);
      END_STATE();
    case 8:
      if (lookahead == 'E' ||
          lookahead == 'e') ADVANCE(7);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(32);
      END_STATE();
    case 9:
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(33);
      END_STATE();
    case 10:
      if (lookahead != 0) ADVANCE(42);
      END_STATE();
    case 11:
      if (eof) ADVANCE(12);
      if (lookahead == '!') ADVANCE(79);
      if (lookahead == '"') ADVANCE(34);
      if (lookahead == '#') ADVANCE(74);
      if (lookahead == '$') ADVANCE(73);
      if (lookahead == '%') ADVANCE(72);
      if (lookahead == '&') ADVANCE(82);
      if (lookahead == '\'') ADVANCE(78);
      if (lookahead == '(') ADVANCE(23);
      if (lookahead == ')') ADVANCE(24);
      if (lookahead == '*') ADVANCE(68);
      if (lookahead == '+') ADVANCE(69);
      if (lookahead == ',') ADVANCE(16);
      if (lookahead == '-') ADVANCE(70);
      if (lookahead == '.') ADVANCE(22);
      if (lookahead == '/') ADVANCE(71);
      if (lookahead == ':') ADVANCE(20);
      if (lookahead == ';') ADVANCE(19);
      if (lookahead == '<') ADVANCE(15);
      if (lookahead == '=') ADVANCE(83);
      if (lookahead == '>') ADVANCE(18);
      if (lookahead == '@') ADVANCE(75);
      if (lookahead == '[') ADVANCE(25);
      if (lookahead == ']') ADVANCE(26);
      if (lookahead == '^') ADVANCE(76);
      if (lookahead == '`') ADVANCE(77);
      if (lookahead == '{') ADVANCE(27);
      if (lookahead == '|') ADVANCE(81);
      if (lookahead == '}') ADVANCE(28);
      if (lookahead == '~') ADVANCE(80);
      if (lookahead == 8722) ADVANCE(6);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') SKIP(11)
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(31);
      if (sym_identifier_character_set_2(lookahead)) ADVANCE(30);
      END_STATE();
    case 12:
      ACCEPT_TOKEN(ts_builtin_sym_end);
      END_STATE();
    case 13:
      ACCEPT_TOKEN(anon_sym_DASH_GT);
      END_STATE();
    case 14:
      ACCEPT_TOKEN(anon_sym_LT);
      END_STATE();
    case 15:
      ACCEPT_TOKEN(anon_sym_LT);
      if (lookahead == '=') ADVANCE(60);
      END_STATE();
    case 16:
      ACCEPT_TOKEN(anon_sym_COMMA);
      END_STATE();
    case 17:
      ACCEPT_TOKEN(anon_sym_GT);
      END_STATE();
    case 18:
      ACCEPT_TOKEN(anon_sym_GT);
      if (lookahead == '=') ADVANCE(61);
      END_STATE();
    case 19:
      ACCEPT_TOKEN(anon_sym_SEMI);
      END_STATE();
    case 20:
      ACCEPT_TOKEN(anon_sym_COLON);
      if (lookahead == ':') ADVANCE(21);
      END_STATE();
    case 21:
      ACCEPT_TOKEN(anon_sym_COLON_COLON);
      END_STATE();
    case 22:
      ACCEPT_TOKEN(anon_sym_DOT);
      if (lookahead == '.') ADVANCE(59);
      END_STATE();
    case 23:
      ACCEPT_TOKEN(anon_sym_LPAREN);
      END_STATE();
    case 24:
      ACCEPT_TOKEN(anon_sym_RPAREN);
      END_STATE();
    case 25:
      ACCEPT_TOKEN(anon_sym_LBRACK);
      END_STATE();
    case 26:
      ACCEPT_TOKEN(anon_sym_RBRACK);
      END_STATE();
    case 27:
      ACCEPT_TOKEN(anon_sym_LBRACE);
      END_STATE();
    case 28:
      ACCEPT_TOKEN(anon_sym_RBRACE);
      END_STATE();
    case 29:
      ACCEPT_TOKEN(aux_sym_field_token1);
      if (aux_sym_field_token1_character_set_2(lookahead)) ADVANCE(29);
      END_STATE();
    case 30:
      ACCEPT_TOKEN(sym_identifier);
      if (aux_sym_field_token1_character_set_2(lookahead)) ADVANCE(30);
      END_STATE();
    case 31:
      ACCEPT_TOKEN(sym_number);
      if (lookahead == '.') ADVANCE(8);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(31);
      END_STATE();
    case 32:
      ACCEPT_TOKEN(sym_number);
      if (lookahead == 'E' ||
          lookahead == 'e') ADVANCE(7);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(32);
      END_STATE();
    case 33:
      ACCEPT_TOKEN(sym_number);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(33);
      END_STATE();
    case 34:
      ACCEPT_TOKEN(anon_sym_DQUOTE);
      END_STATE();
    case 35:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '*') ADVANCE(37);
      if (lookahead == '/') ADVANCE(39);
      if (lookahead != 0 &&
          lookahead != '"' &&
          lookahead != '\\') ADVANCE(41);
      END_STATE();
    case 36:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '*') ADVANCE(36);
      if (lookahead == '/') ADVANCE(41);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(5);
      if (lookahead != 0) ADVANCE(37);
      END_STATE();
    case 37:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '*') ADVANCE(36);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(5);
      if (lookahead != 0) ADVANCE(37);
      END_STATE();
    case 38:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '/') ADVANCE(35);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') ADVANCE(38);
      if (lookahead != 0 &&
          lookahead != '"' &&
          lookahead != '\\') ADVANCE(41);
      END_STATE();
    case 39:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '/') ADVANCE(45);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(44);
      if (('\n' <= lookahead && lookahead <= '\r') ||
          lookahead == 133 ||
          lookahead == 8232 ||
          lookahead == 8233) ADVANCE(41);
      if (lookahead != 0) ADVANCE(40);
      END_STATE();
    case 40:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(44);
      if (('\n' <= lookahead && lookahead <= '\r') ||
          lookahead == 133 ||
          lookahead == 8232 ||
          lookahead == 8233) ADVANCE(41);
      if (lookahead != 0) ADVANCE(40);
      END_STATE();
    case 41:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead != 0 &&
          lookahead != '"' &&
          lookahead != '\\') ADVANCE(41);
      END_STATE();
    case 42:
      ACCEPT_TOKEN(sym_escape_sequence);
      END_STATE();
    case 43:
      ACCEPT_TOKEN(sym_line_comment);
      if (lookahead == '/') ADVANCE(46);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(44);
      END_STATE();
    case 44:
      ACCEPT_TOKEN(sym_line_comment);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(44);
      END_STATE();
    case 45:
      ACCEPT_TOKEN(sym_doc_comment);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(46);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(45);
      END_STATE();
    case 46:
      ACCEPT_TOKEN(sym_doc_comment);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(46);
      END_STATE();
    case 47:
      ACCEPT_TOKEN(sym_block_comment);
      END_STATE();
    case 48:
      ACCEPT_TOKEN(anon_sym_EQ_EQ);
      END_STATE();
    case 49:
      ACCEPT_TOKEN(anon_sym_BANG_EQ);
      END_STATE();
    case 50:
      ACCEPT_TOKEN(anon_sym_PLUS_EQ);
      END_STATE();
    case 51:
      ACCEPT_TOKEN(anon_sym_DASH_EQ);
      END_STATE();
    case 52:
      ACCEPT_TOKEN(anon_sym_EQ);
      END_STATE();
    case 53:
      ACCEPT_TOKEN(anon_sym_STAR_EQ);
      END_STATE();
    case 54:
      ACCEPT_TOKEN(anon_sym_SLASH_EQ);
      END_STATE();
    case 55:
      ACCEPT_TOKEN(anon_sym_GT2);
      END_STATE();
    case 56:
      ACCEPT_TOKEN(anon_sym_EQ_GT);
      END_STATE();
    case 57:
      ACCEPT_TOKEN(anon_sym_DOT_DOT_DOT);
      END_STATE();
    case 58:
      ACCEPT_TOKEN(anon_sym_DOT_DOT_EQ);
      END_STATE();
    case 59:
      ACCEPT_TOKEN(anon_sym_DOT_DOT);
      if (lookahead == '.') ADVANCE(57);
      if (lookahead == '=') ADVANCE(58);
      END_STATE();
    case 60:
      ACCEPT_TOKEN(anon_sym_LT_EQ);
      END_STATE();
    case 61:
      ACCEPT_TOKEN(anon_sym_GT_EQ);
      END_STATE();
    case 62:
      ACCEPT_TOKEN(anon_sym_PIPE_PIPE);
      END_STATE();
    case 63:
      ACCEPT_TOKEN(anon_sym_PIPE_EQ);
      END_STATE();
    case 64:
      ACCEPT_TOKEN(anon_sym_AMP_AMP);
      END_STATE();
    case 65:
      ACCEPT_TOKEN(anon_sym_AMP_EQ);
      END_STATE();
    case 66:
      ACCEPT_TOKEN(anon_sym_TILDE_EQ);
      END_STATE();
    case 67:
      ACCEPT_TOKEN(anon_sym_CARET_EQ);
      END_STATE();
    case 68:
      ACCEPT_TOKEN(anon_sym_STAR);
      if (lookahead == '=') ADVANCE(53);
      END_STATE();
    case 69:
      ACCEPT_TOKEN(anon_sym_PLUS);
      if (lookahead == '=') ADVANCE(50);
      END_STATE();
    case 70:
      ACCEPT_TOKEN(anon_sym_DASH);
      if (lookahead == '=') ADVANCE(51);
      if (lookahead == '>') ADVANCE(13);
      END_STATE();
    case 71:
      ACCEPT_TOKEN(anon_sym_SLASH);
      if (lookahead == '*') ADVANCE(5);
      if (lookahead == '/') ADVANCE(43);
      if (lookahead == '=') ADVANCE(54);
      END_STATE();
    case 72:
      ACCEPT_TOKEN(anon_sym_PERCENT);
      END_STATE();
    case 73:
      ACCEPT_TOKEN(anon_sym_DOLLAR);
      END_STATE();
    case 74:
      ACCEPT_TOKEN(anon_sym_POUND);
      END_STATE();
    case 75:
      ACCEPT_TOKEN(anon_sym_AT);
      END_STATE();
    case 76:
      ACCEPT_TOKEN(anon_sym_CARET);
      if (lookahead == '=') ADVANCE(67);
      END_STATE();
    case 77:
      ACCEPT_TOKEN(anon_sym_BQUOTE);
      END_STATE();
    case 78:
      ACCEPT_TOKEN(anon_sym_SQUOTE);
      END_STATE();
    case 79:
      ACCEPT_TOKEN(anon_sym_BANG);
      if (lookahead == '=') ADVANCE(49);
      END_STATE();
    case 80:
      ACCEPT_TOKEN(anon_sym_TILDE);
      if (lookahead == '=') ADVANCE(66);
      END_STATE();
    case 81:
      ACCEPT_TOKEN(anon_sym_PIPE);
      if (lookahead == '=') ADVANCE(63);
      if (lookahead == '|') ADVANCE(62);
      END_STATE();
    case 82:
      ACCEPT_TOKEN(anon_sym_AMP);
      if (lookahead == '&') ADVANCE(64);
      if (lookahead == '=') ADVANCE(65);
      END_STATE();
    case 83:
      ACCEPT_TOKEN(anon_sym_EQ2);
      if (lookahead == '=') ADVANCE(48);
      if (lookahead == '>') ADVANCE(56);
      END_STATE();
    default:
      return false;
  }
}

static bool ts_lex_keywords(TSLexer *lexer, TSStateId state) {
  START_LEXER();
  eof = lexer->eof(lexer);
  switch (state) {
    case 0:
      if (lookahead == 'a') ADVANCE(1);
      if (lookahead == 'b') ADVANCE(2);
      if (lookahead == 'c') ADVANCE(3);
      if (lookahead == 'e') ADVANCE(4);
      if (lookahead == 'f') ADVANCE(5);
      if (lookahead == 'i') ADVANCE(6);
      if (lookahead == 'l') ADVANCE(7);
      if (lookahead == 'm') ADVANCE(8);
      if (lookahead == 'p') ADVANCE(9);
      if (lookahead == 'r') ADVANCE(10);
      if (lookahead == 's') ADVANCE(11);
      if (lookahead == 't') ADVANCE(12);
      if (lookahead == 'w') ADVANCE(13);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') SKIP(0)
      END_STATE();
    case 1:
      if (lookahead == 's') ADVANCE(14);
      END_STATE();
    case 2:
      if (lookahead == 'r') ADVANCE(15);
      END_STATE();
    case 3:
      if (lookahead == 'l') ADVANCE(16);
      if (lookahead == 'o') ADVANCE(17);
      END_STATE();
    case 4:
      if (lookahead == 'l') ADVANCE(18);
      if (lookahead == 'n') ADVANCE(19);
      if (lookahead == 'x') ADVANCE(20);
      END_STATE();
    case 5:
      if (lookahead == 'a') ADVANCE(21);
      if (lookahead == 'n') ADVANCE(22);
      if (lookahead == 'o') ADVANCE(23);
      END_STATE();
    case 6:
      if (lookahead == 'f') ADVANCE(24);
      if (lookahead == 'm') ADVANCE(25);
      if (lookahead == 'n') ADVANCE(26);
      if (lookahead == 's') ADVANCE(27);
      END_STATE();
    case 7:
      if (lookahead == 'e') ADVANCE(28);
      if (lookahead == 'o') ADVANCE(29);
      END_STATE();
    case 8:
      if (lookahead == 'a') ADVANCE(30);
      if (lookahead == 'u') ADVANCE(31);
      END_STATE();
    case 9:
      if (lookahead == 'u') ADVANCE(32);
      END_STATE();
    case 10:
      if (lookahead == 'e') ADVANCE(33);
      END_STATE();
    case 11:
      if (lookahead == 'e') ADVANCE(34);
      END_STATE();
    case 12:
      if (lookahead == 'r') ADVANCE(35);
      END_STATE();
    case 13:
      if (lookahead == 'h') ADVANCE(36);
      END_STATE();
    case 14:
      ACCEPT_TOKEN(anon_sym_as);
      END_STATE();
    case 15:
      if (lookahead == 'e') ADVANCE(37);
      END_STATE();
    case 16:
      if (lookahead == 'a') ADVANCE(38);
      END_STATE();
    case 17:
      if (lookahead == 'n') ADVANCE(39);
      END_STATE();
    case 18:
      if (lookahead == 's') ADVANCE(40);
      END_STATE();
    case 19:
      if (lookahead == 'u') ADVANCE(41);
      END_STATE();
    case 20:
      if (lookahead == 't') ADVANCE(42);
      END_STATE();
    case 21:
      if (lookahead == 'l') ADVANCE(43);
      END_STATE();
    case 22:
      ACCEPT_TOKEN(anon_sym_fn);
      END_STATE();
    case 23:
      if (lookahead == 'r') ADVANCE(44);
      END_STATE();
    case 24:
      ACCEPT_TOKEN(anon_sym_if);
      END_STATE();
    case 25:
      if (lookahead == 'p') ADVANCE(45);
      END_STATE();
    case 26:
      ACCEPT_TOKEN(anon_sym_in);
      if (lookahead == 't') ADVANCE(46);
      END_STATE();
    case 27:
      ACCEPT_TOKEN(anon_sym_is);
      END_STATE();
    case 28:
      if (lookahead == 't') ADVANCE(47);
      END_STATE();
    case 29:
      if (lookahead == 'o') ADVANCE(48);
      END_STATE();
    case 30:
      if (lookahead == 't') ADVANCE(49);
      END_STATE();
    case 31:
      if (lookahead == 't') ADVANCE(50);
      END_STATE();
    case 32:
      if (lookahead == 'b') ADVANCE(51);
      END_STATE();
    case 33:
      if (lookahead == 'f') ADVANCE(52);
      if (lookahead == 't') ADVANCE(53);
      END_STATE();
    case 34:
      if (lookahead == 'l') ADVANCE(54);
      END_STATE();
    case 35:
      if (lookahead == 'u') ADVANCE(55);
      END_STATE();
    case 36:
      if (lookahead == 'i') ADVANCE(56);
      END_STATE();
    case 37:
      if (lookahead == 'a') ADVANCE(57);
      END_STATE();
    case 38:
      if (lookahead == 's') ADVANCE(58);
      END_STATE();
    case 39:
      if (lookahead == 't') ADVANCE(59);
      END_STATE();
    case 40:
      if (lookahead == 'e') ADVANCE(60);
      END_STATE();
    case 41:
      if (lookahead == 'm') ADVANCE(61);
      END_STATE();
    case 42:
      if (lookahead == 'e') ADVANCE(62);
      END_STATE();
    case 43:
      if (lookahead == 's') ADVANCE(63);
      END_STATE();
    case 44:
      ACCEPT_TOKEN(anon_sym_for);
      END_STATE();
    case 45:
      if (lookahead == 'l') ADVANCE(64);
      if (lookahead == 'o') ADVANCE(65);
      END_STATE();
    case 46:
      if (lookahead == 'e') ADVANCE(66);
      END_STATE();
    case 47:
      ACCEPT_TOKEN(anon_sym_let);
      END_STATE();
    case 48:
      if (lookahead == 'p') ADVANCE(67);
      END_STATE();
    case 49:
      if (lookahead == 'c') ADVANCE(68);
      END_STATE();
    case 50:
      ACCEPT_TOKEN(anon_sym_mut);
      END_STATE();
    case 51:
      ACCEPT_TOKEN(anon_sym_pub);
      END_STATE();
    case 52:
      ACCEPT_TOKEN(anon_sym_ref);
      END_STATE();
    case 53:
      if (lookahead == 'u') ADVANCE(69);
      END_STATE();
    case 54:
      if (lookahead == 'f') ADVANCE(70);
      END_STATE();
    case 55:
      if (lookahead == 'e') ADVANCE(71);
      END_STATE();
    case 56:
      if (lookahead == 'l') ADVANCE(72);
      END_STATE();
    case 57:
      if (lookahead == 'k') ADVANCE(73);
      END_STATE();
    case 58:
      if (lookahead == 's') ADVANCE(74);
      END_STATE();
    case 59:
      if (lookahead == 'i') ADVANCE(75);
      END_STATE();
    case 60:
      ACCEPT_TOKEN(anon_sym_else);
      END_STATE();
    case 61:
      ACCEPT_TOKEN(anon_sym_enum);
      END_STATE();
    case 62:
      if (lookahead == 'n') ADVANCE(76);
      END_STATE();
    case 63:
      if (lookahead == 'e') ADVANCE(77);
      END_STATE();
    case 64:
      ACCEPT_TOKEN(anon_sym_impl);
      END_STATE();
    case 65:
      if (lookahead == 'r') ADVANCE(78);
      END_STATE();
    case 66:
      if (lookahead == 'r') ADVANCE(79);
      END_STATE();
    case 67:
      ACCEPT_TOKEN(anon_sym_loop);
      END_STATE();
    case 68:
      if (lookahead == 'h') ADVANCE(80);
      END_STATE();
    case 69:
      if (lookahead == 'r') ADVANCE(81);
      END_STATE();
    case 70:
      ACCEPT_TOKEN(anon_sym_self);
      END_STATE();
    case 71:
      ACCEPT_TOKEN(anon_sym_true);
      END_STATE();
    case 72:
      if (lookahead == 'e') ADVANCE(82);
      END_STATE();
    case 73:
      ACCEPT_TOKEN(anon_sym_break);
      END_STATE();
    case 74:
      ACCEPT_TOKEN(anon_sym_class);
      END_STATE();
    case 75:
      if (lookahead == 'n') ADVANCE(83);
      END_STATE();
    case 76:
      if (lookahead == 's') ADVANCE(84);
      END_STATE();
    case 77:
      ACCEPT_TOKEN(anon_sym_false);
      END_STATE();
    case 78:
      if (lookahead == 't') ADVANCE(85);
      END_STATE();
    case 79:
      if (lookahead == 'f') ADVANCE(86);
      END_STATE();
    case 80:
      ACCEPT_TOKEN(anon_sym_match);
      END_STATE();
    case 81:
      if (lookahead == 'n') ADVANCE(87);
      END_STATE();
    case 82:
      ACCEPT_TOKEN(anon_sym_while);
      END_STATE();
    case 83:
      if (lookahead == 'u') ADVANCE(88);
      END_STATE();
    case 84:
      if (lookahead == 'i') ADVANCE(89);
      END_STATE();
    case 85:
      ACCEPT_TOKEN(anon_sym_import);
      END_STATE();
    case 86:
      if (lookahead == 'a') ADVANCE(90);
      END_STATE();
    case 87:
      ACCEPT_TOKEN(anon_sym_return);
      END_STATE();
    case 88:
      if (lookahead == 'e') ADVANCE(91);
      END_STATE();
    case 89:
      if (lookahead == 'o') ADVANCE(92);
      END_STATE();
    case 90:
      if (lookahead == 'c') ADVANCE(93);
      END_STATE();
    case 91:
      ACCEPT_TOKEN(anon_sym_continue);
      END_STATE();
    case 92:
      if (lookahead == 'n') ADVANCE(94);
      END_STATE();
    case 93:
      if (lookahead == 'e') ADVANCE(95);
      END_STATE();
    case 94:
      ACCEPT_TOKEN(anon_sym_extension);
      END_STATE();
    case 95:
      ACCEPT_TOKEN(anon_sym_interface);
      END_STATE();
    default:
      return false;
  }
}

static const TSLexMode ts_lex_modes[STATE_COUNT] = {
  [0] = {.lex_state = 0},
  [1] = {.lex_state = 11},
  [2] = {.lex_state = 11},
  [3] = {.lex_state = 11},
  [4] = {.lex_state = 11},
  [5] = {.lex_state = 11},
  [6] = {.lex_state = 11},
  [7] = {.lex_state = 11},
  [8] = {.lex_state = 11},
  [9] = {.lex_state = 11},
  [10] = {.lex_state = 11},
  [11] = {.lex_state = 11},
  [12] = {.lex_state = 11},
  [13] = {.lex_state = 11},
  [14] = {.lex_state = 11},
  [15] = {.lex_state = 11},
  [16] = {.lex_state = 11},
  [17] = {.lex_state = 11},
  [18] = {.lex_state = 11},
  [19] = {.lex_state = 11},
  [20] = {.lex_state = 11},
  [21] = {.lex_state = 0},
  [22] = {.lex_state = 11},
  [23] = {.lex_state = 11},
  [24] = {.lex_state = 11},
  [25] = {.lex_state = 11},
  [26] = {.lex_state = 11},
  [27] = {.lex_state = 11},
  [28] = {.lex_state = 11},
  [29] = {.lex_state = 11},
  [30] = {.lex_state = 11},
  [31] = {.lex_state = 11},
  [32] = {.lex_state = 11},
  [33] = {.lex_state = 11},
  [34] = {.lex_state = 11},
  [35] = {.lex_state = 11},
  [36] = {.lex_state = 11},
  [37] = {.lex_state = 11},
  [38] = {.lex_state = 11},
  [39] = {.lex_state = 11},
  [40] = {.lex_state = 11},
  [41] = {.lex_state = 11},
  [42] = {.lex_state = 11},
  [43] = {.lex_state = 11},
  [44] = {.lex_state = 11},
  [45] = {.lex_state = 11},
  [46] = {.lex_state = 11},
  [47] = {.lex_state = 11},
  [48] = {.lex_state = 11},
  [49] = {.lex_state = 11},
  [50] = {.lex_state = 11},
  [51] = {.lex_state = 11},
  [52] = {.lex_state = 11},
  [53] = {.lex_state = 11},
  [54] = {.lex_state = 11},
  [55] = {.lex_state = 11},
  [56] = {.lex_state = 11},
  [57] = {.lex_state = 11},
  [58] = {.lex_state = 11},
  [59] = {.lex_state = 11},
  [60] = {.lex_state = 11},
  [61] = {.lex_state = 11},
  [62] = {.lex_state = 0},
  [63] = {.lex_state = 11},
  [64] = {.lex_state = 11},
  [65] = {.lex_state = 11},
  [66] = {.lex_state = 11},
  [67] = {.lex_state = 11},
  [68] = {.lex_state = 11},
  [69] = {.lex_state = 11},
  [70] = {.lex_state = 11},
  [71] = {.lex_state = 11},
  [72] = {.lex_state = 11},
  [73] = {.lex_state = 11},
  [74] = {.lex_state = 11},
  [75] = {.lex_state = 11},
  [76] = {.lex_state = 11},
  [77] = {.lex_state = 11},
  [78] = {.lex_state = 11},
  [79] = {.lex_state = 11},
  [80] = {.lex_state = 11},
  [81] = {.lex_state = 11},
  [82] = {.lex_state = 11},
  [83] = {.lex_state = 11},
  [84] = {.lex_state = 11},
  [85] = {.lex_state = 11},
  [86] = {.lex_state = 11},
  [87] = {.lex_state = 11},
  [88] = {.lex_state = 11},
  [89] = {.lex_state = 11},
  [90] = {.lex_state = 11},
  [91] = {.lex_state = 11},
  [92] = {.lex_state = 11},
  [93] = {.lex_state = 11},
  [94] = {.lex_state = 11},
  [95] = {.lex_state = 11},
  [96] = {.lex_state = 11},
  [97] = {.lex_state = 11},
  [98] = {.lex_state = 11},
  [99] = {.lex_state = 11},
  [100] = {.lex_state = 11},
  [101] = {.lex_state = 11},
  [102] = {.lex_state = 11},
  [103] = {.lex_state = 2},
  [104] = {.lex_state = 2},
  [105] = {.lex_state = 2},
  [106] = {.lex_state = 2},
  [107] = {.lex_state = 2},
  [108] = {.lex_state = 2},
  [109] = {.lex_state = 2},
  [110] = {.lex_state = 11},
  [111] = {.lex_state = 11},
  [112] = {.lex_state = 1},
  [113] = {.lex_state = 11},
  [114] = {.lex_state = 2},
  [115] = {.lex_state = 11},
  [116] = {.lex_state = 11},
  [117] = {.lex_state = 11},
  [118] = {.lex_state = 2},
  [119] = {.lex_state = 11},
  [120] = {.lex_state = 2},
  [121] = {.lex_state = 11},
  [122] = {.lex_state = 1},
  [123] = {.lex_state = 1},
  [124] = {.lex_state = 11},
  [125] = {.lex_state = 2},
  [126] = {.lex_state = 11},
  [127] = {.lex_state = 11},
  [128] = {.lex_state = 11},
  [129] = {.lex_state = 11},
  [130] = {.lex_state = 11},
  [131] = {.lex_state = 11},
  [132] = {.lex_state = 11},
  [133] = {.lex_state = 11},
  [134] = {.lex_state = 11},
  [135] = {.lex_state = 2},
  [136] = {.lex_state = 2},
  [137] = {.lex_state = 11},
  [138] = {.lex_state = 11},
  [139] = {.lex_state = 11},
  [140] = {.lex_state = 1},
  [141] = {.lex_state = 2},
  [142] = {.lex_state = 11},
  [143] = {.lex_state = 11},
  [144] = {.lex_state = 2},
  [145] = {.lex_state = 2},
  [146] = {.lex_state = 11},
  [147] = {.lex_state = 2},
  [148] = {.lex_state = 11},
  [149] = {.lex_state = 2},
  [150] = {.lex_state = 11},
  [151] = {.lex_state = 11},
  [152] = {.lex_state = 11},
  [153] = {.lex_state = 11},
  [154] = {.lex_state = 2},
  [155] = {.lex_state = 2},
  [156] = {.lex_state = 11},
  [157] = {.lex_state = 2},
  [158] = {.lex_state = 1},
  [159] = {.lex_state = 11},
  [160] = {.lex_state = 11},
  [161] = {.lex_state = 2},
  [162] = {.lex_state = 2},
  [163] = {.lex_state = 0},
  [164] = {.lex_state = 0},
  [165] = {.lex_state = 0},
  [166] = {.lex_state = 11},
  [167] = {.lex_state = 2},
  [168] = {.lex_state = 0},
  [169] = {.lex_state = 2},
  [170] = {.lex_state = 11},
  [171] = {.lex_state = 2},
  [172] = {.lex_state = 11},
  [173] = {.lex_state = 2},
  [174] = {.lex_state = 2},
  [175] = {.lex_state = 0},
  [176] = {.lex_state = 2},
  [177] = {.lex_state = 2},
  [178] = {.lex_state = 2},
  [179] = {.lex_state = 2},
  [180] = {.lex_state = 2},
  [181] = {.lex_state = 11},
  [182] = {.lex_state = 0},
  [183] = {.lex_state = 0},
  [184] = {.lex_state = 0},
  [185] = {.lex_state = 0},
  [186] = {.lex_state = 0},
  [187] = {.lex_state = 0},
  [188] = {.lex_state = 0},
  [189] = {.lex_state = 2},
  [190] = {.lex_state = 2},
  [191] = {.lex_state = 0},
  [192] = {.lex_state = 0},
  [193] = {.lex_state = 0},
  [194] = {.lex_state = 2},
  [195] = {.lex_state = 2},
  [196] = {.lex_state = 0},
  [197] = {.lex_state = 0},
  [198] = {.lex_state = 0},
  [199] = {.lex_state = 0},
  [200] = {.lex_state = 0},
  [201] = {.lex_state = 0},
  [202] = {.lex_state = 0},
  [203] = {.lex_state = 0},
  [204] = {.lex_state = 0},
  [205] = {.lex_state = 0},
  [206] = {.lex_state = 0},
  [207] = {.lex_state = 0},
  [208] = {.lex_state = 0},
  [209] = {.lex_state = 0},
  [210] = {.lex_state = 0},
  [211] = {.lex_state = 0},
  [212] = {.lex_state = 0},
  [213] = {.lex_state = 0},
  [214] = {.lex_state = 2},
  [215] = {.lex_state = 2},
  [216] = {.lex_state = 0},
  [217] = {.lex_state = 0},
  [218] = {.lex_state = 0},
  [219] = {.lex_state = 0},
  [220] = {.lex_state = 0},
  [221] = {.lex_state = 0},
  [222] = {.lex_state = 0},
  [223] = {.lex_state = 0},
  [224] = {.lex_state = 0},
  [225] = {.lex_state = 11},
  [226] = {.lex_state = 11},
  [227] = {.lex_state = 0},
  [228] = {.lex_state = 11},
  [229] = {.lex_state = 11},
  [230] = {.lex_state = 0},
  [231] = {.lex_state = 11},
  [232] = {.lex_state = 11},
  [233] = {.lex_state = 11},
  [234] = {.lex_state = 11},
  [235] = {.lex_state = 11},
  [236] = {.lex_state = 11},
  [237] = {.lex_state = 11},
  [238] = {.lex_state = 11},
  [239] = {.lex_state = 0},
  [240] = {.lex_state = 11},
  [241] = {.lex_state = 11},
};

static const uint16_t ts_parse_table[LARGE_STATE_COUNT][SYMBOL_COUNT] = {
  [0] = {
    [ts_builtin_sym_end] = ACTIONS(1),
    [sym_identifier] = ACTIONS(1),
    [anon_sym_pub] = ACTIONS(1),
    [anon_sym_class] = ACTIONS(1),
    [anon_sym_extension] = ACTIONS(1),
    [anon_sym_for] = ACTIONS(1),
    [anon_sym_interface] = ACTIONS(1),
    [anon_sym_impl] = ACTIONS(1),
    [anon_sym_fn] = ACTIONS(1),
    [anon_sym_DASH_GT] = ACTIONS(1),
    [anon_sym_LT] = ACTIONS(1),
    [anon_sym_COMMA] = ACTIONS(1),
    [anon_sym_GT] = ACTIONS(1),
    [anon_sym_as] = ACTIONS(1),
    [anon_sym_break] = ACTIONS(1),
    [anon_sym_continue] = ACTIONS(1),
    [anon_sym_else] = ACTIONS(1),
    [anon_sym_enum] = ACTIONS(1),
    [anon_sym_if] = ACTIONS(1),
    [anon_sym_import] = ACTIONS(1),
    [anon_sym_in] = ACTIONS(1),
    [anon_sym_let] = ACTIONS(1),
    [anon_sym_loop] = ACTIONS(1),
    [anon_sym_match] = ACTIONS(1),
    [anon_sym_mut] = ACTIONS(1),
    [anon_sym_ref] = ACTIONS(1),
    [anon_sym_return] = ACTIONS(1),
    [anon_sym_self] = ACTIONS(1),
    [anon_sym_while] = ACTIONS(1),
    [anon_sym_is] = ACTIONS(1),
    [anon_sym_SEMI] = ACTIONS(1),
    [anon_sym_COLON] = ACTIONS(1),
    [anon_sym_COLON_COLON] = ACTIONS(1),
    [anon_sym_DOT] = ACTIONS(1),
    [anon_sym_LPAREN] = ACTIONS(1),
    [anon_sym_RPAREN] = ACTIONS(1),
    [anon_sym_LBRACK] = ACTIONS(1),
    [anon_sym_RBRACK] = ACTIONS(1),
    [anon_sym_LBRACE] = ACTIONS(1),
    [anon_sym_RBRACE] = ACTIONS(1),
    [aux_sym_field_token1] = ACTIONS(1),
    [sym_number] = ACTIONS(1),
    [anon_sym_true] = ACTIONS(1),
    [anon_sym_false] = ACTIONS(1),
    [anon_sym_DQUOTE] = ACTIONS(1),
    [sym_escape_sequence] = ACTIONS(1),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(1),
    [anon_sym_BANG_EQ] = ACTIONS(1),
    [anon_sym_PLUS_EQ] = ACTIONS(1),
    [anon_sym_DASH_EQ] = ACTIONS(1),
    [anon_sym_EQ] = ACTIONS(1),
    [anon_sym_STAR_EQ] = ACTIONS(1),
    [anon_sym_SLASH_EQ] = ACTIONS(1),
    [anon_sym_GT2] = ACTIONS(1),
    [anon_sym_EQ_GT] = ACTIONS(1),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(1),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(1),
    [anon_sym_DOT_DOT] = ACTIONS(1),
    [anon_sym_LT_EQ] = ACTIONS(1),
    [anon_sym_GT_EQ] = ACTIONS(1),
    [anon_sym_PIPE_PIPE] = ACTIONS(1),
    [anon_sym_PIPE_EQ] = ACTIONS(1),
    [anon_sym_AMP_AMP] = ACTIONS(1),
    [anon_sym_AMP_EQ] = ACTIONS(1),
    [anon_sym_TILDE_EQ] = ACTIONS(1),
    [anon_sym_CARET_EQ] = ACTIONS(1),
    [anon_sym_STAR] = ACTIONS(1),
    [anon_sym_PLUS] = ACTIONS(1),
    [anon_sym_DASH] = ACTIONS(1),
    [anon_sym_SLASH] = ACTIONS(1),
    [anon_sym_PERCENT] = ACTIONS(1),
    [anon_sym_DOLLAR] = ACTIONS(1),
    [anon_sym_POUND] = ACTIONS(1),
    [anon_sym_AT] = ACTIONS(1),
    [anon_sym_CARET] = ACTIONS(1),
    [anon_sym_BQUOTE] = ACTIONS(1),
    [anon_sym_SQUOTE] = ACTIONS(1),
    [anon_sym_BANG] = ACTIONS(1),
    [anon_sym_TILDE] = ACTIONS(1),
    [anon_sym_PIPE] = ACTIONS(1),
    [anon_sym_AMP] = ACTIONS(1),
    [anon_sym_EQ2] = ACTIONS(1),
  },
  [1] = {
    [sym_source_file] = STATE(239),
    [sym__item] = STATE(14),
    [sym_class_declaration] = STATE(14),
    [sym_extension_declaration] = STATE(14),
    [sym_interface_declaration] = STATE(14),
    [sym_impl_block] = STATE(14),
    [sym_function_definition] = STATE(14),
    [sym__token] = STATE(14),
    [sym_parentheses] = STATE(14),
    [sym_brackets] = STATE(14),
    [sym_braces] = STATE(14),
    [sym_field] = STATE(14),
    [sym_boolean] = STATE(14),
    [sym_string] = STATE(14),
    [sym_operator] = STATE(14),
    [aux_sym_source_file_repeat1] = STATE(14),
    [ts_builtin_sym_end] = ACTIONS(7),
    [sym_identifier] = ACTIONS(9),
    [anon_sym_pub] = ACTIONS(11),
    [anon_sym_class] = ACTIONS(13),
    [anon_sym_extension] = ACTIONS(15),
    [anon_sym_for] = ACTIONS(9),
    [anon_sym_interface] = ACTIONS(17),
    [anon_sym_impl] = ACTIONS(19),
    [anon_sym_fn] = ACTIONS(21),
    [anon_sym_DASH_GT] = ACTIONS(23),
    [anon_sym_LT] = ACTIONS(25),
    [anon_sym_COMMA] = ACTIONS(27),
    [anon_sym_GT] = ACTIONS(25),
    [anon_sym_as] = ACTIONS(9),
    [anon_sym_break] = ACTIONS(9),
    [anon_sym_continue] = ACTIONS(9),
    [anon_sym_else] = ACTIONS(9),
    [anon_sym_enum] = ACTIONS(9),
    [anon_sym_if] = ACTIONS(9),
    [anon_sym_import] = ACTIONS(9),
    [anon_sym_in] = ACTIONS(9),
    [anon_sym_let] = ACTIONS(9),
    [anon_sym_loop] = ACTIONS(9),
    [anon_sym_match] = ACTIONS(9),
    [anon_sym_mut] = ACTIONS(9),
    [anon_sym_ref] = ACTIONS(9),
    [anon_sym_return] = ACTIONS(9),
    [anon_sym_self] = ACTIONS(9),
    [anon_sym_while] = ACTIONS(9),
    [anon_sym_is] = ACTIONS(9),
    [anon_sym_SEMI] = ACTIONS(27),
    [anon_sym_COLON] = ACTIONS(9),
    [anon_sym_COLON_COLON] = ACTIONS(27),
    [anon_sym_DOT] = ACTIONS(29),
    [anon_sym_LPAREN] = ACTIONS(31),
    [anon_sym_LBRACK] = ACTIONS(33),
    [anon_sym_LBRACE] = ACTIONS(35),
    [sym_number] = ACTIONS(27),
    [anon_sym_true] = ACTIONS(37),
    [anon_sym_false] = ACTIONS(37),
    [anon_sym_DQUOTE] = ACTIONS(39),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(23),
    [anon_sym_BANG_EQ] = ACTIONS(23),
    [anon_sym_PLUS_EQ] = ACTIONS(23),
    [anon_sym_DASH_EQ] = ACTIONS(23),
    [anon_sym_EQ] = ACTIONS(23),
    [anon_sym_STAR_EQ] = ACTIONS(23),
    [anon_sym_SLASH_EQ] = ACTIONS(23),
    [anon_sym_GT2] = ACTIONS(23),
    [anon_sym_EQ_GT] = ACTIONS(23),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(23),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(23),
    [anon_sym_DOT_DOT] = ACTIONS(25),
    [anon_sym_LT_EQ] = ACTIONS(23),
    [anon_sym_GT_EQ] = ACTIONS(23),
    [anon_sym_PIPE_PIPE] = ACTIONS(23),
    [anon_sym_PIPE_EQ] = ACTIONS(23),
    [anon_sym_AMP_AMP] = ACTIONS(23),
    [anon_sym_AMP_EQ] = ACTIONS(23),
    [anon_sym_TILDE_EQ] = ACTIONS(23),
    [anon_sym_CARET_EQ] = ACTIONS(23),
    [anon_sym_STAR] = ACTIONS(25),
    [anon_sym_PLUS] = ACTIONS(25),
    [anon_sym_DASH] = ACTIONS(25),
    [anon_sym_SLASH] = ACTIONS(25),
    [anon_sym_PERCENT] = ACTIONS(23),
    [anon_sym_DOLLAR] = ACTIONS(23),
    [anon_sym_POUND] = ACTIONS(23),
    [anon_sym_AT] = ACTIONS(23),
    [anon_sym_CARET] = ACTIONS(25),
    [anon_sym_BQUOTE] = ACTIONS(23),
    [anon_sym_SQUOTE] = ACTIONS(23),
    [anon_sym_BANG] = ACTIONS(25),
    [anon_sym_TILDE] = ACTIONS(25),
    [anon_sym_PIPE] = ACTIONS(25),
    [anon_sym_AMP] = ACTIONS(25),
    [anon_sym_EQ2] = ACTIONS(25),
  },
  [2] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(41),
    [anon_sym_pub] = ACTIONS(44),
    [anon_sym_class] = ACTIONS(47),
    [anon_sym_extension] = ACTIONS(50),
    [anon_sym_for] = ACTIONS(41),
    [anon_sym_interface] = ACTIONS(53),
    [anon_sym_impl] = ACTIONS(56),
    [anon_sym_fn] = ACTIONS(59),
    [anon_sym_DASH_GT] = ACTIONS(62),
    [anon_sym_LT] = ACTIONS(65),
    [anon_sym_COMMA] = ACTIONS(68),
    [anon_sym_GT] = ACTIONS(65),
    [anon_sym_as] = ACTIONS(41),
    [anon_sym_break] = ACTIONS(41),
    [anon_sym_continue] = ACTIONS(41),
    [anon_sym_else] = ACTIONS(41),
    [anon_sym_enum] = ACTIONS(41),
    [anon_sym_if] = ACTIONS(41),
    [anon_sym_import] = ACTIONS(41),
    [anon_sym_in] = ACTIONS(41),
    [anon_sym_let] = ACTIONS(41),
    [anon_sym_loop] = ACTIONS(41),
    [anon_sym_match] = ACTIONS(41),
    [anon_sym_mut] = ACTIONS(41),
    [anon_sym_ref] = ACTIONS(41),
    [anon_sym_return] = ACTIONS(41),
    [anon_sym_self] = ACTIONS(41),
    [anon_sym_while] = ACTIONS(41),
    [anon_sym_is] = ACTIONS(41),
    [anon_sym_SEMI] = ACTIONS(68),
    [anon_sym_COLON] = ACTIONS(41),
    [anon_sym_COLON_COLON] = ACTIONS(68),
    [anon_sym_DOT] = ACTIONS(71),
    [anon_sym_LPAREN] = ACTIONS(74),
    [anon_sym_RPAREN] = ACTIONS(77),
    [anon_sym_LBRACK] = ACTIONS(79),
    [anon_sym_RBRACK] = ACTIONS(77),
    [anon_sym_LBRACE] = ACTIONS(82),
    [anon_sym_RBRACE] = ACTIONS(77),
    [sym_number] = ACTIONS(68),
    [anon_sym_true] = ACTIONS(85),
    [anon_sym_false] = ACTIONS(85),
    [anon_sym_DQUOTE] = ACTIONS(88),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(62),
    [anon_sym_BANG_EQ] = ACTIONS(62),
    [anon_sym_PLUS_EQ] = ACTIONS(62),
    [anon_sym_DASH_EQ] = ACTIONS(62),
    [anon_sym_EQ] = ACTIONS(62),
    [anon_sym_STAR_EQ] = ACTIONS(62),
    [anon_sym_SLASH_EQ] = ACTIONS(62),
    [anon_sym_GT2] = ACTIONS(62),
    [anon_sym_EQ_GT] = ACTIONS(62),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(62),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(62),
    [anon_sym_DOT_DOT] = ACTIONS(65),
    [anon_sym_LT_EQ] = ACTIONS(62),
    [anon_sym_GT_EQ] = ACTIONS(62),
    [anon_sym_PIPE_PIPE] = ACTIONS(62),
    [anon_sym_PIPE_EQ] = ACTIONS(62),
    [anon_sym_AMP_AMP] = ACTIONS(62),
    [anon_sym_AMP_EQ] = ACTIONS(62),
    [anon_sym_TILDE_EQ] = ACTIONS(62),
    [anon_sym_CARET_EQ] = ACTIONS(62),
    [anon_sym_STAR] = ACTIONS(65),
    [anon_sym_PLUS] = ACTIONS(65),
    [anon_sym_DASH] = ACTIONS(65),
    [anon_sym_SLASH] = ACTIONS(65),
    [anon_sym_PERCENT] = ACTIONS(62),
    [anon_sym_DOLLAR] = ACTIONS(62),
    [anon_sym_POUND] = ACTIONS(62),
    [anon_sym_AT] = ACTIONS(62),
    [anon_sym_CARET] = ACTIONS(65),
    [anon_sym_BQUOTE] = ACTIONS(62),
    [anon_sym_SQUOTE] = ACTIONS(62),
    [anon_sym_BANG] = ACTIONS(65),
    [anon_sym_TILDE] = ACTIONS(65),
    [anon_sym_PIPE] = ACTIONS(65),
    [anon_sym_AMP] = ACTIONS(65),
    [anon_sym_EQ2] = ACTIONS(65),
  },
  [3] = {
    [sym__item] = STATE(9),
    [sym_class_declaration] = STATE(9),
    [sym_extension_declaration] = STATE(9),
    [sym_interface_declaration] = STATE(9),
    [sym_impl_block] = STATE(9),
    [sym_function_definition] = STATE(9),
    [sym__token] = STATE(9),
    [sym_parentheses] = STATE(9),
    [sym_brackets] = STATE(9),
    [sym_braces] = STATE(9),
    [sym_field] = STATE(9),
    [sym_boolean] = STATE(9),
    [sym_string] = STATE(9),
    [sym_operator] = STATE(9),
    [aux_sym_source_file_repeat1] = STATE(9),
    [sym_identifier] = ACTIONS(91),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(91),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(109),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(91),
    [anon_sym_break] = ACTIONS(91),
    [anon_sym_continue] = ACTIONS(91),
    [anon_sym_else] = ACTIONS(91),
    [anon_sym_enum] = ACTIONS(91),
    [anon_sym_if] = ACTIONS(91),
    [anon_sym_import] = ACTIONS(91),
    [anon_sym_in] = ACTIONS(91),
    [anon_sym_let] = ACTIONS(91),
    [anon_sym_loop] = ACTIONS(91),
    [anon_sym_match] = ACTIONS(91),
    [anon_sym_mut] = ACTIONS(91),
    [anon_sym_ref] = ACTIONS(91),
    [anon_sym_return] = ACTIONS(91),
    [anon_sym_self] = ACTIONS(91),
    [anon_sym_while] = ACTIONS(91),
    [anon_sym_is] = ACTIONS(91),
    [anon_sym_SEMI] = ACTIONS(109),
    [anon_sym_COLON] = ACTIONS(91),
    [anon_sym_COLON_COLON] = ACTIONS(109),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_RPAREN] = ACTIONS(115),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(109),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [4] = {
    [sym__item] = STATE(15),
    [sym_class_declaration] = STATE(15),
    [sym_extension_declaration] = STATE(15),
    [sym_interface_declaration] = STATE(15),
    [sym_impl_block] = STATE(15),
    [sym_function_definition] = STATE(15),
    [sym__token] = STATE(15),
    [sym_parentheses] = STATE(15),
    [sym_brackets] = STATE(15),
    [sym_braces] = STATE(15),
    [sym_field] = STATE(15),
    [sym_boolean] = STATE(15),
    [sym_string] = STATE(15),
    [sym_operator] = STATE(15),
    [aux_sym_source_file_repeat1] = STATE(15),
    [sym_identifier] = ACTIONS(125),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(125),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(127),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(125),
    [anon_sym_break] = ACTIONS(125),
    [anon_sym_continue] = ACTIONS(125),
    [anon_sym_else] = ACTIONS(125),
    [anon_sym_enum] = ACTIONS(125),
    [anon_sym_if] = ACTIONS(125),
    [anon_sym_import] = ACTIONS(125),
    [anon_sym_in] = ACTIONS(125),
    [anon_sym_let] = ACTIONS(125),
    [anon_sym_loop] = ACTIONS(125),
    [anon_sym_match] = ACTIONS(125),
    [anon_sym_mut] = ACTIONS(125),
    [anon_sym_ref] = ACTIONS(125),
    [anon_sym_return] = ACTIONS(125),
    [anon_sym_self] = ACTIONS(125),
    [anon_sym_while] = ACTIONS(125),
    [anon_sym_is] = ACTIONS(125),
    [anon_sym_SEMI] = ACTIONS(127),
    [anon_sym_COLON] = ACTIONS(125),
    [anon_sym_COLON_COLON] = ACTIONS(127),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_RPAREN] = ACTIONS(129),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(127),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [5] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(131),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(131),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(133),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(131),
    [anon_sym_break] = ACTIONS(131),
    [anon_sym_continue] = ACTIONS(131),
    [anon_sym_else] = ACTIONS(131),
    [anon_sym_enum] = ACTIONS(131),
    [anon_sym_if] = ACTIONS(131),
    [anon_sym_import] = ACTIONS(131),
    [anon_sym_in] = ACTIONS(131),
    [anon_sym_let] = ACTIONS(131),
    [anon_sym_loop] = ACTIONS(131),
    [anon_sym_match] = ACTIONS(131),
    [anon_sym_mut] = ACTIONS(131),
    [anon_sym_ref] = ACTIONS(131),
    [anon_sym_return] = ACTIONS(131),
    [anon_sym_self] = ACTIONS(131),
    [anon_sym_while] = ACTIONS(131),
    [anon_sym_is] = ACTIONS(131),
    [anon_sym_SEMI] = ACTIONS(133),
    [anon_sym_COLON] = ACTIONS(131),
    [anon_sym_COLON_COLON] = ACTIONS(133),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [anon_sym_RBRACE] = ACTIONS(135),
    [sym_number] = ACTIONS(133),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [6] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(131),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(131),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(133),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(131),
    [anon_sym_break] = ACTIONS(131),
    [anon_sym_continue] = ACTIONS(131),
    [anon_sym_else] = ACTIONS(131),
    [anon_sym_enum] = ACTIONS(131),
    [anon_sym_if] = ACTIONS(131),
    [anon_sym_import] = ACTIONS(131),
    [anon_sym_in] = ACTIONS(131),
    [anon_sym_let] = ACTIONS(131),
    [anon_sym_loop] = ACTIONS(131),
    [anon_sym_match] = ACTIONS(131),
    [anon_sym_mut] = ACTIONS(131),
    [anon_sym_ref] = ACTIONS(131),
    [anon_sym_return] = ACTIONS(131),
    [anon_sym_self] = ACTIONS(131),
    [anon_sym_while] = ACTIONS(131),
    [anon_sym_is] = ACTIONS(131),
    [anon_sym_SEMI] = ACTIONS(133),
    [anon_sym_COLON] = ACTIONS(131),
    [anon_sym_COLON_COLON] = ACTIONS(133),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_RBRACK] = ACTIONS(137),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(133),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [7] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(131),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(131),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(133),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(131),
    [anon_sym_break] = ACTIONS(131),
    [anon_sym_continue] = ACTIONS(131),
    [anon_sym_else] = ACTIONS(131),
    [anon_sym_enum] = ACTIONS(131),
    [anon_sym_if] = ACTIONS(131),
    [anon_sym_import] = ACTIONS(131),
    [anon_sym_in] = ACTIONS(131),
    [anon_sym_let] = ACTIONS(131),
    [anon_sym_loop] = ACTIONS(131),
    [anon_sym_match] = ACTIONS(131),
    [anon_sym_mut] = ACTIONS(131),
    [anon_sym_ref] = ACTIONS(131),
    [anon_sym_return] = ACTIONS(131),
    [anon_sym_self] = ACTIONS(131),
    [anon_sym_while] = ACTIONS(131),
    [anon_sym_is] = ACTIONS(131),
    [anon_sym_SEMI] = ACTIONS(133),
    [anon_sym_COLON] = ACTIONS(131),
    [anon_sym_COLON_COLON] = ACTIONS(133),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_RPAREN] = ACTIONS(139),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(133),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [8] = {
    [sym__item] = STATE(5),
    [sym_class_declaration] = STATE(5),
    [sym_extension_declaration] = STATE(5),
    [sym_interface_declaration] = STATE(5),
    [sym_impl_block] = STATE(5),
    [sym_function_definition] = STATE(5),
    [sym__token] = STATE(5),
    [sym_parentheses] = STATE(5),
    [sym_brackets] = STATE(5),
    [sym_braces] = STATE(5),
    [sym_field] = STATE(5),
    [sym_boolean] = STATE(5),
    [sym_string] = STATE(5),
    [sym_operator] = STATE(5),
    [aux_sym_source_file_repeat1] = STATE(5),
    [sym_identifier] = ACTIONS(141),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(141),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(143),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(141),
    [anon_sym_break] = ACTIONS(141),
    [anon_sym_continue] = ACTIONS(141),
    [anon_sym_else] = ACTIONS(141),
    [anon_sym_enum] = ACTIONS(141),
    [anon_sym_if] = ACTIONS(141),
    [anon_sym_import] = ACTIONS(141),
    [anon_sym_in] = ACTIONS(141),
    [anon_sym_let] = ACTIONS(141),
    [anon_sym_loop] = ACTIONS(141),
    [anon_sym_match] = ACTIONS(141),
    [anon_sym_mut] = ACTIONS(141),
    [anon_sym_ref] = ACTIONS(141),
    [anon_sym_return] = ACTIONS(141),
    [anon_sym_self] = ACTIONS(141),
    [anon_sym_while] = ACTIONS(141),
    [anon_sym_is] = ACTIONS(141),
    [anon_sym_SEMI] = ACTIONS(143),
    [anon_sym_COLON] = ACTIONS(141),
    [anon_sym_COLON_COLON] = ACTIONS(143),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [anon_sym_RBRACE] = ACTIONS(145),
    [sym_number] = ACTIONS(143),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [9] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(131),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(131),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(133),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(131),
    [anon_sym_break] = ACTIONS(131),
    [anon_sym_continue] = ACTIONS(131),
    [anon_sym_else] = ACTIONS(131),
    [anon_sym_enum] = ACTIONS(131),
    [anon_sym_if] = ACTIONS(131),
    [anon_sym_import] = ACTIONS(131),
    [anon_sym_in] = ACTIONS(131),
    [anon_sym_let] = ACTIONS(131),
    [anon_sym_loop] = ACTIONS(131),
    [anon_sym_match] = ACTIONS(131),
    [anon_sym_mut] = ACTIONS(131),
    [anon_sym_ref] = ACTIONS(131),
    [anon_sym_return] = ACTIONS(131),
    [anon_sym_self] = ACTIONS(131),
    [anon_sym_while] = ACTIONS(131),
    [anon_sym_is] = ACTIONS(131),
    [anon_sym_SEMI] = ACTIONS(133),
    [anon_sym_COLON] = ACTIONS(131),
    [anon_sym_COLON_COLON] = ACTIONS(133),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_RPAREN] = ACTIONS(147),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(133),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [10] = {
    [sym__item] = STATE(18),
    [sym_class_declaration] = STATE(18),
    [sym_extension_declaration] = STATE(18),
    [sym_interface_declaration] = STATE(18),
    [sym_impl_block] = STATE(18),
    [sym_function_definition] = STATE(18),
    [sym__token] = STATE(18),
    [sym_parentheses] = STATE(18),
    [sym_brackets] = STATE(18),
    [sym_braces] = STATE(18),
    [sym_field] = STATE(18),
    [sym_boolean] = STATE(18),
    [sym_string] = STATE(18),
    [sym_operator] = STATE(18),
    [aux_sym_source_file_repeat1] = STATE(18),
    [sym_identifier] = ACTIONS(149),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(149),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(151),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(149),
    [anon_sym_break] = ACTIONS(149),
    [anon_sym_continue] = ACTIONS(149),
    [anon_sym_else] = ACTIONS(149),
    [anon_sym_enum] = ACTIONS(149),
    [anon_sym_if] = ACTIONS(149),
    [anon_sym_import] = ACTIONS(149),
    [anon_sym_in] = ACTIONS(149),
    [anon_sym_let] = ACTIONS(149),
    [anon_sym_loop] = ACTIONS(149),
    [anon_sym_match] = ACTIONS(149),
    [anon_sym_mut] = ACTIONS(149),
    [anon_sym_ref] = ACTIONS(149),
    [anon_sym_return] = ACTIONS(149),
    [anon_sym_self] = ACTIONS(149),
    [anon_sym_while] = ACTIONS(149),
    [anon_sym_is] = ACTIONS(149),
    [anon_sym_SEMI] = ACTIONS(151),
    [anon_sym_COLON] = ACTIONS(149),
    [anon_sym_COLON_COLON] = ACTIONS(151),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_RBRACK] = ACTIONS(153),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(151),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [11] = {
    [sym__item] = STATE(17),
    [sym_class_declaration] = STATE(17),
    [sym_extension_declaration] = STATE(17),
    [sym_interface_declaration] = STATE(17),
    [sym_impl_block] = STATE(17),
    [sym_function_definition] = STATE(17),
    [sym__token] = STATE(17),
    [sym_parentheses] = STATE(17),
    [sym_brackets] = STATE(17),
    [sym_braces] = STATE(17),
    [sym_field] = STATE(17),
    [sym_boolean] = STATE(17),
    [sym_string] = STATE(17),
    [sym_operator] = STATE(17),
    [aux_sym_source_file_repeat1] = STATE(17),
    [sym_identifier] = ACTIONS(155),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(155),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(157),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(155),
    [anon_sym_break] = ACTIONS(155),
    [anon_sym_continue] = ACTIONS(155),
    [anon_sym_else] = ACTIONS(155),
    [anon_sym_enum] = ACTIONS(155),
    [anon_sym_if] = ACTIONS(155),
    [anon_sym_import] = ACTIONS(155),
    [anon_sym_in] = ACTIONS(155),
    [anon_sym_let] = ACTIONS(155),
    [anon_sym_loop] = ACTIONS(155),
    [anon_sym_match] = ACTIONS(155),
    [anon_sym_mut] = ACTIONS(155),
    [anon_sym_ref] = ACTIONS(155),
    [anon_sym_return] = ACTIONS(155),
    [anon_sym_self] = ACTIONS(155),
    [anon_sym_while] = ACTIONS(155),
    [anon_sym_is] = ACTIONS(155),
    [anon_sym_SEMI] = ACTIONS(157),
    [anon_sym_COLON] = ACTIONS(155),
    [anon_sym_COLON_COLON] = ACTIONS(157),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [anon_sym_RBRACE] = ACTIONS(159),
    [sym_number] = ACTIONS(157),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [12] = {
    [sym__item] = STATE(6),
    [sym_class_declaration] = STATE(6),
    [sym_extension_declaration] = STATE(6),
    [sym_interface_declaration] = STATE(6),
    [sym_impl_block] = STATE(6),
    [sym_function_definition] = STATE(6),
    [sym__token] = STATE(6),
    [sym_parentheses] = STATE(6),
    [sym_brackets] = STATE(6),
    [sym_braces] = STATE(6),
    [sym_field] = STATE(6),
    [sym_boolean] = STATE(6),
    [sym_string] = STATE(6),
    [sym_operator] = STATE(6),
    [aux_sym_source_file_repeat1] = STATE(6),
    [sym_identifier] = ACTIONS(161),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(161),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(163),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(161),
    [anon_sym_break] = ACTIONS(161),
    [anon_sym_continue] = ACTIONS(161),
    [anon_sym_else] = ACTIONS(161),
    [anon_sym_enum] = ACTIONS(161),
    [anon_sym_if] = ACTIONS(161),
    [anon_sym_import] = ACTIONS(161),
    [anon_sym_in] = ACTIONS(161),
    [anon_sym_let] = ACTIONS(161),
    [anon_sym_loop] = ACTIONS(161),
    [anon_sym_match] = ACTIONS(161),
    [anon_sym_mut] = ACTIONS(161),
    [anon_sym_ref] = ACTIONS(161),
    [anon_sym_return] = ACTIONS(161),
    [anon_sym_self] = ACTIONS(161),
    [anon_sym_while] = ACTIONS(161),
    [anon_sym_is] = ACTIONS(161),
    [anon_sym_SEMI] = ACTIONS(163),
    [anon_sym_COLON] = ACTIONS(161),
    [anon_sym_COLON_COLON] = ACTIONS(163),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_RBRACK] = ACTIONS(165),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(163),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [13] = {
    [sym__item] = STATE(7),
    [sym_class_declaration] = STATE(7),
    [sym_extension_declaration] = STATE(7),
    [sym_interface_declaration] = STATE(7),
    [sym_impl_block] = STATE(7),
    [sym_function_definition] = STATE(7),
    [sym__token] = STATE(7),
    [sym_parentheses] = STATE(7),
    [sym_brackets] = STATE(7),
    [sym_braces] = STATE(7),
    [sym_field] = STATE(7),
    [sym_boolean] = STATE(7),
    [sym_string] = STATE(7),
    [sym_operator] = STATE(7),
    [aux_sym_source_file_repeat1] = STATE(7),
    [sym_identifier] = ACTIONS(167),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(167),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(169),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(167),
    [anon_sym_break] = ACTIONS(167),
    [anon_sym_continue] = ACTIONS(167),
    [anon_sym_else] = ACTIONS(167),
    [anon_sym_enum] = ACTIONS(167),
    [anon_sym_if] = ACTIONS(167),
    [anon_sym_import] = ACTIONS(167),
    [anon_sym_in] = ACTIONS(167),
    [anon_sym_let] = ACTIONS(167),
    [anon_sym_loop] = ACTIONS(167),
    [anon_sym_match] = ACTIONS(167),
    [anon_sym_mut] = ACTIONS(167),
    [anon_sym_ref] = ACTIONS(167),
    [anon_sym_return] = ACTIONS(167),
    [anon_sym_self] = ACTIONS(167),
    [anon_sym_while] = ACTIONS(167),
    [anon_sym_is] = ACTIONS(167),
    [anon_sym_SEMI] = ACTIONS(169),
    [anon_sym_COLON] = ACTIONS(167),
    [anon_sym_COLON_COLON] = ACTIONS(169),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_RPAREN] = ACTIONS(171),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(169),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [14] = {
    [sym__item] = STATE(16),
    [sym_class_declaration] = STATE(16),
    [sym_extension_declaration] = STATE(16),
    [sym_interface_declaration] = STATE(16),
    [sym_impl_block] = STATE(16),
    [sym_function_definition] = STATE(16),
    [sym__token] = STATE(16),
    [sym_parentheses] = STATE(16),
    [sym_brackets] = STATE(16),
    [sym_braces] = STATE(16),
    [sym_field] = STATE(16),
    [sym_boolean] = STATE(16),
    [sym_string] = STATE(16),
    [sym_operator] = STATE(16),
    [aux_sym_source_file_repeat1] = STATE(16),
    [ts_builtin_sym_end] = ACTIONS(173),
    [sym_identifier] = ACTIONS(175),
    [anon_sym_pub] = ACTIONS(11),
    [anon_sym_class] = ACTIONS(13),
    [anon_sym_extension] = ACTIONS(15),
    [anon_sym_for] = ACTIONS(175),
    [anon_sym_interface] = ACTIONS(17),
    [anon_sym_impl] = ACTIONS(19),
    [anon_sym_fn] = ACTIONS(21),
    [anon_sym_DASH_GT] = ACTIONS(23),
    [anon_sym_LT] = ACTIONS(25),
    [anon_sym_COMMA] = ACTIONS(177),
    [anon_sym_GT] = ACTIONS(25),
    [anon_sym_as] = ACTIONS(175),
    [anon_sym_break] = ACTIONS(175),
    [anon_sym_continue] = ACTIONS(175),
    [anon_sym_else] = ACTIONS(175),
    [anon_sym_enum] = ACTIONS(175),
    [anon_sym_if] = ACTIONS(175),
    [anon_sym_import] = ACTIONS(175),
    [anon_sym_in] = ACTIONS(175),
    [anon_sym_let] = ACTIONS(175),
    [anon_sym_loop] = ACTIONS(175),
    [anon_sym_match] = ACTIONS(175),
    [anon_sym_mut] = ACTIONS(175),
    [anon_sym_ref] = ACTIONS(175),
    [anon_sym_return] = ACTIONS(175),
    [anon_sym_self] = ACTIONS(175),
    [anon_sym_while] = ACTIONS(175),
    [anon_sym_is] = ACTIONS(175),
    [anon_sym_SEMI] = ACTIONS(177),
    [anon_sym_COLON] = ACTIONS(175),
    [anon_sym_COLON_COLON] = ACTIONS(177),
    [anon_sym_DOT] = ACTIONS(29),
    [anon_sym_LPAREN] = ACTIONS(31),
    [anon_sym_LBRACK] = ACTIONS(33),
    [anon_sym_LBRACE] = ACTIONS(35),
    [sym_number] = ACTIONS(177),
    [anon_sym_true] = ACTIONS(37),
    [anon_sym_false] = ACTIONS(37),
    [anon_sym_DQUOTE] = ACTIONS(39),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(23),
    [anon_sym_BANG_EQ] = ACTIONS(23),
    [anon_sym_PLUS_EQ] = ACTIONS(23),
    [anon_sym_DASH_EQ] = ACTIONS(23),
    [anon_sym_EQ] = ACTIONS(23),
    [anon_sym_STAR_EQ] = ACTIONS(23),
    [anon_sym_SLASH_EQ] = ACTIONS(23),
    [anon_sym_GT2] = ACTIONS(23),
    [anon_sym_EQ_GT] = ACTIONS(23),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(23),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(23),
    [anon_sym_DOT_DOT] = ACTIONS(25),
    [anon_sym_LT_EQ] = ACTIONS(23),
    [anon_sym_GT_EQ] = ACTIONS(23),
    [anon_sym_PIPE_PIPE] = ACTIONS(23),
    [anon_sym_PIPE_EQ] = ACTIONS(23),
    [anon_sym_AMP_AMP] = ACTIONS(23),
    [anon_sym_AMP_EQ] = ACTIONS(23),
    [anon_sym_TILDE_EQ] = ACTIONS(23),
    [anon_sym_CARET_EQ] = ACTIONS(23),
    [anon_sym_STAR] = ACTIONS(25),
    [anon_sym_PLUS] = ACTIONS(25),
    [anon_sym_DASH] = ACTIONS(25),
    [anon_sym_SLASH] = ACTIONS(25),
    [anon_sym_PERCENT] = ACTIONS(23),
    [anon_sym_DOLLAR] = ACTIONS(23),
    [anon_sym_POUND] = ACTIONS(23),
    [anon_sym_AT] = ACTIONS(23),
    [anon_sym_CARET] = ACTIONS(25),
    [anon_sym_BQUOTE] = ACTIONS(23),
    [anon_sym_SQUOTE] = ACTIONS(23),
    [anon_sym_BANG] = ACTIONS(25),
    [anon_sym_TILDE] = ACTIONS(25),
    [anon_sym_PIPE] = ACTIONS(25),
    [anon_sym_AMP] = ACTIONS(25),
    [anon_sym_EQ2] = ACTIONS(25),
  },
  [15] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(131),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(131),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(133),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(131),
    [anon_sym_break] = ACTIONS(131),
    [anon_sym_continue] = ACTIONS(131),
    [anon_sym_else] = ACTIONS(131),
    [anon_sym_enum] = ACTIONS(131),
    [anon_sym_if] = ACTIONS(131),
    [anon_sym_import] = ACTIONS(131),
    [anon_sym_in] = ACTIONS(131),
    [anon_sym_let] = ACTIONS(131),
    [anon_sym_loop] = ACTIONS(131),
    [anon_sym_match] = ACTIONS(131),
    [anon_sym_mut] = ACTIONS(131),
    [anon_sym_ref] = ACTIONS(131),
    [anon_sym_return] = ACTIONS(131),
    [anon_sym_self] = ACTIONS(131),
    [anon_sym_while] = ACTIONS(131),
    [anon_sym_is] = ACTIONS(131),
    [anon_sym_SEMI] = ACTIONS(133),
    [anon_sym_COLON] = ACTIONS(131),
    [anon_sym_COLON_COLON] = ACTIONS(133),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_RPAREN] = ACTIONS(179),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(133),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [16] = {
    [sym__item] = STATE(16),
    [sym_class_declaration] = STATE(16),
    [sym_extension_declaration] = STATE(16),
    [sym_interface_declaration] = STATE(16),
    [sym_impl_block] = STATE(16),
    [sym_function_definition] = STATE(16),
    [sym__token] = STATE(16),
    [sym_parentheses] = STATE(16),
    [sym_brackets] = STATE(16),
    [sym_braces] = STATE(16),
    [sym_field] = STATE(16),
    [sym_boolean] = STATE(16),
    [sym_string] = STATE(16),
    [sym_operator] = STATE(16),
    [aux_sym_source_file_repeat1] = STATE(16),
    [ts_builtin_sym_end] = ACTIONS(77),
    [sym_identifier] = ACTIONS(181),
    [anon_sym_pub] = ACTIONS(184),
    [anon_sym_class] = ACTIONS(187),
    [anon_sym_extension] = ACTIONS(190),
    [anon_sym_for] = ACTIONS(181),
    [anon_sym_interface] = ACTIONS(193),
    [anon_sym_impl] = ACTIONS(196),
    [anon_sym_fn] = ACTIONS(199),
    [anon_sym_DASH_GT] = ACTIONS(202),
    [anon_sym_LT] = ACTIONS(205),
    [anon_sym_COMMA] = ACTIONS(208),
    [anon_sym_GT] = ACTIONS(205),
    [anon_sym_as] = ACTIONS(181),
    [anon_sym_break] = ACTIONS(181),
    [anon_sym_continue] = ACTIONS(181),
    [anon_sym_else] = ACTIONS(181),
    [anon_sym_enum] = ACTIONS(181),
    [anon_sym_if] = ACTIONS(181),
    [anon_sym_import] = ACTIONS(181),
    [anon_sym_in] = ACTIONS(181),
    [anon_sym_let] = ACTIONS(181),
    [anon_sym_loop] = ACTIONS(181),
    [anon_sym_match] = ACTIONS(181),
    [anon_sym_mut] = ACTIONS(181),
    [anon_sym_ref] = ACTIONS(181),
    [anon_sym_return] = ACTIONS(181),
    [anon_sym_self] = ACTIONS(181),
    [anon_sym_while] = ACTIONS(181),
    [anon_sym_is] = ACTIONS(181),
    [anon_sym_SEMI] = ACTIONS(208),
    [anon_sym_COLON] = ACTIONS(181),
    [anon_sym_COLON_COLON] = ACTIONS(208),
    [anon_sym_DOT] = ACTIONS(211),
    [anon_sym_LPAREN] = ACTIONS(214),
    [anon_sym_LBRACK] = ACTIONS(217),
    [anon_sym_LBRACE] = ACTIONS(220),
    [sym_number] = ACTIONS(208),
    [anon_sym_true] = ACTIONS(223),
    [anon_sym_false] = ACTIONS(223),
    [anon_sym_DQUOTE] = ACTIONS(226),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(202),
    [anon_sym_BANG_EQ] = ACTIONS(202),
    [anon_sym_PLUS_EQ] = ACTIONS(202),
    [anon_sym_DASH_EQ] = ACTIONS(202),
    [anon_sym_EQ] = ACTIONS(202),
    [anon_sym_STAR_EQ] = ACTIONS(202),
    [anon_sym_SLASH_EQ] = ACTIONS(202),
    [anon_sym_GT2] = ACTIONS(202),
    [anon_sym_EQ_GT] = ACTIONS(202),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(202),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(202),
    [anon_sym_DOT_DOT] = ACTIONS(205),
    [anon_sym_LT_EQ] = ACTIONS(202),
    [anon_sym_GT_EQ] = ACTIONS(202),
    [anon_sym_PIPE_PIPE] = ACTIONS(202),
    [anon_sym_PIPE_EQ] = ACTIONS(202),
    [anon_sym_AMP_AMP] = ACTIONS(202),
    [anon_sym_AMP_EQ] = ACTIONS(202),
    [anon_sym_TILDE_EQ] = ACTIONS(202),
    [anon_sym_CARET_EQ] = ACTIONS(202),
    [anon_sym_STAR] = ACTIONS(205),
    [anon_sym_PLUS] = ACTIONS(205),
    [anon_sym_DASH] = ACTIONS(205),
    [anon_sym_SLASH] = ACTIONS(205),
    [anon_sym_PERCENT] = ACTIONS(202),
    [anon_sym_DOLLAR] = ACTIONS(202),
    [anon_sym_POUND] = ACTIONS(202),
    [anon_sym_AT] = ACTIONS(202),
    [anon_sym_CARET] = ACTIONS(205),
    [anon_sym_BQUOTE] = ACTIONS(202),
    [anon_sym_SQUOTE] = ACTIONS(202),
    [anon_sym_BANG] = ACTIONS(205),
    [anon_sym_TILDE] = ACTIONS(205),
    [anon_sym_PIPE] = ACTIONS(205),
    [anon_sym_AMP] = ACTIONS(205),
    [anon_sym_EQ2] = ACTIONS(205),
  },
  [17] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(131),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(131),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(133),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(131),
    [anon_sym_break] = ACTIONS(131),
    [anon_sym_continue] = ACTIONS(131),
    [anon_sym_else] = ACTIONS(131),
    [anon_sym_enum] = ACTIONS(131),
    [anon_sym_if] = ACTIONS(131),
    [anon_sym_import] = ACTIONS(131),
    [anon_sym_in] = ACTIONS(131),
    [anon_sym_let] = ACTIONS(131),
    [anon_sym_loop] = ACTIONS(131),
    [anon_sym_match] = ACTIONS(131),
    [anon_sym_mut] = ACTIONS(131),
    [anon_sym_ref] = ACTIONS(131),
    [anon_sym_return] = ACTIONS(131),
    [anon_sym_self] = ACTIONS(131),
    [anon_sym_while] = ACTIONS(131),
    [anon_sym_is] = ACTIONS(131),
    [anon_sym_SEMI] = ACTIONS(133),
    [anon_sym_COLON] = ACTIONS(131),
    [anon_sym_COLON_COLON] = ACTIONS(133),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(119),
    [anon_sym_RBRACE] = ACTIONS(229),
    [sym_number] = ACTIONS(133),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [18] = {
    [sym__item] = STATE(2),
    [sym_class_declaration] = STATE(2),
    [sym_extension_declaration] = STATE(2),
    [sym_interface_declaration] = STATE(2),
    [sym_impl_block] = STATE(2),
    [sym_function_definition] = STATE(2),
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(131),
    [anon_sym_pub] = ACTIONS(93),
    [anon_sym_class] = ACTIONS(95),
    [anon_sym_extension] = ACTIONS(97),
    [anon_sym_for] = ACTIONS(131),
    [anon_sym_interface] = ACTIONS(99),
    [anon_sym_impl] = ACTIONS(101),
    [anon_sym_fn] = ACTIONS(103),
    [anon_sym_DASH_GT] = ACTIONS(105),
    [anon_sym_LT] = ACTIONS(107),
    [anon_sym_COMMA] = ACTIONS(133),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_as] = ACTIONS(131),
    [anon_sym_break] = ACTIONS(131),
    [anon_sym_continue] = ACTIONS(131),
    [anon_sym_else] = ACTIONS(131),
    [anon_sym_enum] = ACTIONS(131),
    [anon_sym_if] = ACTIONS(131),
    [anon_sym_import] = ACTIONS(131),
    [anon_sym_in] = ACTIONS(131),
    [anon_sym_let] = ACTIONS(131),
    [anon_sym_loop] = ACTIONS(131),
    [anon_sym_match] = ACTIONS(131),
    [anon_sym_mut] = ACTIONS(131),
    [anon_sym_ref] = ACTIONS(131),
    [anon_sym_return] = ACTIONS(131),
    [anon_sym_self] = ACTIONS(131),
    [anon_sym_while] = ACTIONS(131),
    [anon_sym_is] = ACTIONS(131),
    [anon_sym_SEMI] = ACTIONS(133),
    [anon_sym_COLON] = ACTIONS(131),
    [anon_sym_COLON_COLON] = ACTIONS(133),
    [anon_sym_DOT] = ACTIONS(111),
    [anon_sym_LPAREN] = ACTIONS(113),
    [anon_sym_LBRACK] = ACTIONS(117),
    [anon_sym_RBRACK] = ACTIONS(231),
    [anon_sym_LBRACE] = ACTIONS(119),
    [sym_number] = ACTIONS(133),
    [anon_sym_true] = ACTIONS(121),
    [anon_sym_false] = ACTIONS(121),
    [anon_sym_DQUOTE] = ACTIONS(123),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(105),
    [anon_sym_BANG_EQ] = ACTIONS(105),
    [anon_sym_PLUS_EQ] = ACTIONS(105),
    [anon_sym_DASH_EQ] = ACTIONS(105),
    [anon_sym_EQ] = ACTIONS(105),
    [anon_sym_STAR_EQ] = ACTIONS(105),
    [anon_sym_SLASH_EQ] = ACTIONS(105),
    [anon_sym_GT2] = ACTIONS(105),
    [anon_sym_EQ_GT] = ACTIONS(105),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(105),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(105),
    [anon_sym_DOT_DOT] = ACTIONS(107),
    [anon_sym_LT_EQ] = ACTIONS(105),
    [anon_sym_GT_EQ] = ACTIONS(105),
    [anon_sym_PIPE_PIPE] = ACTIONS(105),
    [anon_sym_PIPE_EQ] = ACTIONS(105),
    [anon_sym_AMP_AMP] = ACTIONS(105),
    [anon_sym_AMP_EQ] = ACTIONS(105),
    [anon_sym_TILDE_EQ] = ACTIONS(105),
    [anon_sym_CARET_EQ] = ACTIONS(105),
    [anon_sym_STAR] = ACTIONS(107),
    [anon_sym_PLUS] = ACTIONS(107),
    [anon_sym_DASH] = ACTIONS(107),
    [anon_sym_SLASH] = ACTIONS(107),
    [anon_sym_PERCENT] = ACTIONS(105),
    [anon_sym_DOLLAR] = ACTIONS(105),
    [anon_sym_POUND] = ACTIONS(105),
    [anon_sym_AT] = ACTIONS(105),
    [anon_sym_CARET] = ACTIONS(107),
    [anon_sym_BQUOTE] = ACTIONS(105),
    [anon_sym_SQUOTE] = ACTIONS(105),
    [anon_sym_BANG] = ACTIONS(107),
    [anon_sym_TILDE] = ACTIONS(107),
    [anon_sym_PIPE] = ACTIONS(107),
    [anon_sym_AMP] = ACTIONS(107),
    [anon_sym_EQ2] = ACTIONS(107),
  },
  [19] = {
    [sym_type_parameters] = STATE(150),
    [sym_type] = STATE(181),
    [sym_parentheses] = STATE(161),
    [sym_identifier] = ACTIONS(233),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(239),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(31),
    [anon_sym_RPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_RBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [anon_sym_RBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [20] = {
    [sym_type_parameters] = STATE(156),
    [sym_type] = STATE(166),
    [sym_parentheses] = STATE(161),
    [ts_builtin_sym_end] = ACTIONS(237),
    [sym_identifier] = ACTIONS(233),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(239),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(31),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [21] = {
    [sym_identifier] = ACTIONS(235),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_RPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_RBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [anon_sym_RBRACE] = ACTIONS(237),
    [aux_sym_field_token1] = ACTIONS(241),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [22] = {
    [sym_identifier] = ACTIONS(243),
    [anon_sym_pub] = ACTIONS(243),
    [anon_sym_class] = ACTIONS(243),
    [anon_sym_extension] = ACTIONS(243),
    [anon_sym_for] = ACTIONS(243),
    [anon_sym_interface] = ACTIONS(243),
    [anon_sym_impl] = ACTIONS(243),
    [anon_sym_fn] = ACTIONS(243),
    [anon_sym_DASH_GT] = ACTIONS(245),
    [anon_sym_LT] = ACTIONS(243),
    [anon_sym_COMMA] = ACTIONS(245),
    [anon_sym_GT] = ACTIONS(243),
    [anon_sym_as] = ACTIONS(243),
    [anon_sym_break] = ACTIONS(243),
    [anon_sym_continue] = ACTIONS(243),
    [anon_sym_else] = ACTIONS(243),
    [anon_sym_enum] = ACTIONS(243),
    [anon_sym_if] = ACTIONS(243),
    [anon_sym_import] = ACTIONS(243),
    [anon_sym_in] = ACTIONS(243),
    [anon_sym_let] = ACTIONS(243),
    [anon_sym_loop] = ACTIONS(243),
    [anon_sym_match] = ACTIONS(243),
    [anon_sym_mut] = ACTIONS(243),
    [anon_sym_ref] = ACTIONS(243),
    [anon_sym_return] = ACTIONS(243),
    [anon_sym_self] = ACTIONS(243),
    [anon_sym_while] = ACTIONS(243),
    [anon_sym_is] = ACTIONS(243),
    [anon_sym_SEMI] = ACTIONS(245),
    [anon_sym_COLON] = ACTIONS(243),
    [anon_sym_COLON_COLON] = ACTIONS(245),
    [anon_sym_DOT] = ACTIONS(243),
    [anon_sym_LPAREN] = ACTIONS(245),
    [anon_sym_RPAREN] = ACTIONS(245),
    [anon_sym_LBRACK] = ACTIONS(245),
    [anon_sym_RBRACK] = ACTIONS(245),
    [anon_sym_LBRACE] = ACTIONS(245),
    [anon_sym_RBRACE] = ACTIONS(245),
    [sym_number] = ACTIONS(245),
    [anon_sym_true] = ACTIONS(243),
    [anon_sym_false] = ACTIONS(243),
    [anon_sym_DQUOTE] = ACTIONS(245),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(245),
    [anon_sym_BANG_EQ] = ACTIONS(245),
    [anon_sym_PLUS_EQ] = ACTIONS(245),
    [anon_sym_DASH_EQ] = ACTIONS(245),
    [anon_sym_EQ] = ACTIONS(245),
    [anon_sym_STAR_EQ] = ACTIONS(245),
    [anon_sym_SLASH_EQ] = ACTIONS(245),
    [anon_sym_GT2] = ACTIONS(245),
    [anon_sym_EQ_GT] = ACTIONS(245),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(245),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(245),
    [anon_sym_DOT_DOT] = ACTIONS(243),
    [anon_sym_LT_EQ] = ACTIONS(245),
    [anon_sym_GT_EQ] = ACTIONS(245),
    [anon_sym_PIPE_PIPE] = ACTIONS(245),
    [anon_sym_PIPE_EQ] = ACTIONS(245),
    [anon_sym_AMP_AMP] = ACTIONS(245),
    [anon_sym_AMP_EQ] = ACTIONS(245),
    [anon_sym_TILDE_EQ] = ACTIONS(245),
    [anon_sym_CARET_EQ] = ACTIONS(245),
    [anon_sym_STAR] = ACTIONS(243),
    [anon_sym_PLUS] = ACTIONS(243),
    [anon_sym_DASH] = ACTIONS(243),
    [anon_sym_SLASH] = ACTIONS(243),
    [anon_sym_PERCENT] = ACTIONS(245),
    [anon_sym_DOLLAR] = ACTIONS(245),
    [anon_sym_POUND] = ACTIONS(245),
    [anon_sym_AT] = ACTIONS(245),
    [anon_sym_CARET] = ACTIONS(243),
    [anon_sym_BQUOTE] = ACTIONS(245),
    [anon_sym_SQUOTE] = ACTIONS(245),
    [anon_sym_BANG] = ACTIONS(243),
    [anon_sym_TILDE] = ACTIONS(243),
    [anon_sym_PIPE] = ACTIONS(243),
    [anon_sym_AMP] = ACTIONS(243),
    [anon_sym_EQ2] = ACTIONS(243),
  },
  [23] = {
    [sym_identifier] = ACTIONS(247),
    [anon_sym_pub] = ACTIONS(247),
    [anon_sym_class] = ACTIONS(247),
    [anon_sym_extension] = ACTIONS(247),
    [anon_sym_for] = ACTIONS(247),
    [anon_sym_interface] = ACTIONS(247),
    [anon_sym_impl] = ACTIONS(247),
    [anon_sym_fn] = ACTIONS(247),
    [anon_sym_DASH_GT] = ACTIONS(249),
    [anon_sym_LT] = ACTIONS(247),
    [anon_sym_COMMA] = ACTIONS(249),
    [anon_sym_GT] = ACTIONS(247),
    [anon_sym_as] = ACTIONS(247),
    [anon_sym_break] = ACTIONS(247),
    [anon_sym_continue] = ACTIONS(247),
    [anon_sym_else] = ACTIONS(247),
    [anon_sym_enum] = ACTIONS(247),
    [anon_sym_if] = ACTIONS(247),
    [anon_sym_import] = ACTIONS(247),
    [anon_sym_in] = ACTIONS(247),
    [anon_sym_let] = ACTIONS(247),
    [anon_sym_loop] = ACTIONS(247),
    [anon_sym_match] = ACTIONS(247),
    [anon_sym_mut] = ACTIONS(247),
    [anon_sym_ref] = ACTIONS(247),
    [anon_sym_return] = ACTIONS(247),
    [anon_sym_self] = ACTIONS(247),
    [anon_sym_while] = ACTIONS(247),
    [anon_sym_is] = ACTIONS(247),
    [anon_sym_SEMI] = ACTIONS(249),
    [anon_sym_COLON] = ACTIONS(247),
    [anon_sym_COLON_COLON] = ACTIONS(249),
    [anon_sym_DOT] = ACTIONS(247),
    [anon_sym_LPAREN] = ACTIONS(249),
    [anon_sym_RPAREN] = ACTIONS(249),
    [anon_sym_LBRACK] = ACTIONS(249),
    [anon_sym_RBRACK] = ACTIONS(249),
    [anon_sym_LBRACE] = ACTIONS(249),
    [anon_sym_RBRACE] = ACTIONS(249),
    [sym_number] = ACTIONS(249),
    [anon_sym_true] = ACTIONS(247),
    [anon_sym_false] = ACTIONS(247),
    [anon_sym_DQUOTE] = ACTIONS(249),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(249),
    [anon_sym_BANG_EQ] = ACTIONS(249),
    [anon_sym_PLUS_EQ] = ACTIONS(249),
    [anon_sym_DASH_EQ] = ACTIONS(249),
    [anon_sym_EQ] = ACTIONS(249),
    [anon_sym_STAR_EQ] = ACTIONS(249),
    [anon_sym_SLASH_EQ] = ACTIONS(249),
    [anon_sym_GT2] = ACTIONS(249),
    [anon_sym_EQ_GT] = ACTIONS(249),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(249),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(249),
    [anon_sym_DOT_DOT] = ACTIONS(247),
    [anon_sym_LT_EQ] = ACTIONS(249),
    [anon_sym_GT_EQ] = ACTIONS(249),
    [anon_sym_PIPE_PIPE] = ACTIONS(249),
    [anon_sym_PIPE_EQ] = ACTIONS(249),
    [anon_sym_AMP_AMP] = ACTIONS(249),
    [anon_sym_AMP_EQ] = ACTIONS(249),
    [anon_sym_TILDE_EQ] = ACTIONS(249),
    [anon_sym_CARET_EQ] = ACTIONS(249),
    [anon_sym_STAR] = ACTIONS(247),
    [anon_sym_PLUS] = ACTIONS(247),
    [anon_sym_DASH] = ACTIONS(247),
    [anon_sym_SLASH] = ACTIONS(247),
    [anon_sym_PERCENT] = ACTIONS(249),
    [anon_sym_DOLLAR] = ACTIONS(249),
    [anon_sym_POUND] = ACTIONS(249),
    [anon_sym_AT] = ACTIONS(249),
    [anon_sym_CARET] = ACTIONS(247),
    [anon_sym_BQUOTE] = ACTIONS(249),
    [anon_sym_SQUOTE] = ACTIONS(249),
    [anon_sym_BANG] = ACTIONS(247),
    [anon_sym_TILDE] = ACTIONS(247),
    [anon_sym_PIPE] = ACTIONS(247),
    [anon_sym_AMP] = ACTIONS(247),
    [anon_sym_EQ2] = ACTIONS(247),
  },
  [24] = {
    [sym_identifier] = ACTIONS(251),
    [anon_sym_pub] = ACTIONS(251),
    [anon_sym_class] = ACTIONS(251),
    [anon_sym_extension] = ACTIONS(251),
    [anon_sym_for] = ACTIONS(251),
    [anon_sym_interface] = ACTIONS(251),
    [anon_sym_impl] = ACTIONS(251),
    [anon_sym_fn] = ACTIONS(251),
    [anon_sym_DASH_GT] = ACTIONS(253),
    [anon_sym_LT] = ACTIONS(251),
    [anon_sym_COMMA] = ACTIONS(253),
    [anon_sym_GT] = ACTIONS(251),
    [anon_sym_as] = ACTIONS(251),
    [anon_sym_break] = ACTIONS(251),
    [anon_sym_continue] = ACTIONS(251),
    [anon_sym_else] = ACTIONS(251),
    [anon_sym_enum] = ACTIONS(251),
    [anon_sym_if] = ACTIONS(251),
    [anon_sym_import] = ACTIONS(251),
    [anon_sym_in] = ACTIONS(251),
    [anon_sym_let] = ACTIONS(251),
    [anon_sym_loop] = ACTIONS(251),
    [anon_sym_match] = ACTIONS(251),
    [anon_sym_mut] = ACTIONS(251),
    [anon_sym_ref] = ACTIONS(251),
    [anon_sym_return] = ACTIONS(251),
    [anon_sym_self] = ACTIONS(251),
    [anon_sym_while] = ACTIONS(251),
    [anon_sym_is] = ACTIONS(251),
    [anon_sym_SEMI] = ACTIONS(253),
    [anon_sym_COLON] = ACTIONS(251),
    [anon_sym_COLON_COLON] = ACTIONS(253),
    [anon_sym_DOT] = ACTIONS(251),
    [anon_sym_LPAREN] = ACTIONS(253),
    [anon_sym_RPAREN] = ACTIONS(253),
    [anon_sym_LBRACK] = ACTIONS(253),
    [anon_sym_RBRACK] = ACTIONS(253),
    [anon_sym_LBRACE] = ACTIONS(253),
    [anon_sym_RBRACE] = ACTIONS(253),
    [sym_number] = ACTIONS(253),
    [anon_sym_true] = ACTIONS(251),
    [anon_sym_false] = ACTIONS(251),
    [anon_sym_DQUOTE] = ACTIONS(253),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(253),
    [anon_sym_BANG_EQ] = ACTIONS(253),
    [anon_sym_PLUS_EQ] = ACTIONS(253),
    [anon_sym_DASH_EQ] = ACTIONS(253),
    [anon_sym_EQ] = ACTIONS(253),
    [anon_sym_STAR_EQ] = ACTIONS(253),
    [anon_sym_SLASH_EQ] = ACTIONS(253),
    [anon_sym_GT2] = ACTIONS(253),
    [anon_sym_EQ_GT] = ACTIONS(253),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(253),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(253),
    [anon_sym_DOT_DOT] = ACTIONS(251),
    [anon_sym_LT_EQ] = ACTIONS(253),
    [anon_sym_GT_EQ] = ACTIONS(253),
    [anon_sym_PIPE_PIPE] = ACTIONS(253),
    [anon_sym_PIPE_EQ] = ACTIONS(253),
    [anon_sym_AMP_AMP] = ACTIONS(253),
    [anon_sym_AMP_EQ] = ACTIONS(253),
    [anon_sym_TILDE_EQ] = ACTIONS(253),
    [anon_sym_CARET_EQ] = ACTIONS(253),
    [anon_sym_STAR] = ACTIONS(251),
    [anon_sym_PLUS] = ACTIONS(251),
    [anon_sym_DASH] = ACTIONS(251),
    [anon_sym_SLASH] = ACTIONS(251),
    [anon_sym_PERCENT] = ACTIONS(253),
    [anon_sym_DOLLAR] = ACTIONS(253),
    [anon_sym_POUND] = ACTIONS(253),
    [anon_sym_AT] = ACTIONS(253),
    [anon_sym_CARET] = ACTIONS(251),
    [anon_sym_BQUOTE] = ACTIONS(253),
    [anon_sym_SQUOTE] = ACTIONS(253),
    [anon_sym_BANG] = ACTIONS(251),
    [anon_sym_TILDE] = ACTIONS(251),
    [anon_sym_PIPE] = ACTIONS(251),
    [anon_sym_AMP] = ACTIONS(251),
    [anon_sym_EQ2] = ACTIONS(251),
  },
  [25] = {
    [sym_identifier] = ACTIONS(255),
    [anon_sym_pub] = ACTIONS(255),
    [anon_sym_class] = ACTIONS(255),
    [anon_sym_extension] = ACTIONS(255),
    [anon_sym_for] = ACTIONS(255),
    [anon_sym_interface] = ACTIONS(255),
    [anon_sym_impl] = ACTIONS(255),
    [anon_sym_fn] = ACTIONS(255),
    [anon_sym_DASH_GT] = ACTIONS(257),
    [anon_sym_LT] = ACTIONS(255),
    [anon_sym_COMMA] = ACTIONS(257),
    [anon_sym_GT] = ACTIONS(255),
    [anon_sym_as] = ACTIONS(255),
    [anon_sym_break] = ACTIONS(255),
    [anon_sym_continue] = ACTIONS(255),
    [anon_sym_else] = ACTIONS(255),
    [anon_sym_enum] = ACTIONS(255),
    [anon_sym_if] = ACTIONS(255),
    [anon_sym_import] = ACTIONS(255),
    [anon_sym_in] = ACTIONS(255),
    [anon_sym_let] = ACTIONS(255),
    [anon_sym_loop] = ACTIONS(255),
    [anon_sym_match] = ACTIONS(255),
    [anon_sym_mut] = ACTIONS(255),
    [anon_sym_ref] = ACTIONS(255),
    [anon_sym_return] = ACTIONS(255),
    [anon_sym_self] = ACTIONS(255),
    [anon_sym_while] = ACTIONS(255),
    [anon_sym_is] = ACTIONS(255),
    [anon_sym_SEMI] = ACTIONS(257),
    [anon_sym_COLON] = ACTIONS(255),
    [anon_sym_COLON_COLON] = ACTIONS(257),
    [anon_sym_DOT] = ACTIONS(255),
    [anon_sym_LPAREN] = ACTIONS(257),
    [anon_sym_RPAREN] = ACTIONS(257),
    [anon_sym_LBRACK] = ACTIONS(257),
    [anon_sym_RBRACK] = ACTIONS(257),
    [anon_sym_LBRACE] = ACTIONS(257),
    [anon_sym_RBRACE] = ACTIONS(257),
    [sym_number] = ACTIONS(257),
    [anon_sym_true] = ACTIONS(255),
    [anon_sym_false] = ACTIONS(255),
    [anon_sym_DQUOTE] = ACTIONS(257),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(257),
    [anon_sym_BANG_EQ] = ACTIONS(257),
    [anon_sym_PLUS_EQ] = ACTIONS(257),
    [anon_sym_DASH_EQ] = ACTIONS(257),
    [anon_sym_EQ] = ACTIONS(257),
    [anon_sym_STAR_EQ] = ACTIONS(257),
    [anon_sym_SLASH_EQ] = ACTIONS(257),
    [anon_sym_GT2] = ACTIONS(257),
    [anon_sym_EQ_GT] = ACTIONS(257),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(257),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(257),
    [anon_sym_DOT_DOT] = ACTIONS(255),
    [anon_sym_LT_EQ] = ACTIONS(257),
    [anon_sym_GT_EQ] = ACTIONS(257),
    [anon_sym_PIPE_PIPE] = ACTIONS(257),
    [anon_sym_PIPE_EQ] = ACTIONS(257),
    [anon_sym_AMP_AMP] = ACTIONS(257),
    [anon_sym_AMP_EQ] = ACTIONS(257),
    [anon_sym_TILDE_EQ] = ACTIONS(257),
    [anon_sym_CARET_EQ] = ACTIONS(257),
    [anon_sym_STAR] = ACTIONS(255),
    [anon_sym_PLUS] = ACTIONS(255),
    [anon_sym_DASH] = ACTIONS(255),
    [anon_sym_SLASH] = ACTIONS(255),
    [anon_sym_PERCENT] = ACTIONS(257),
    [anon_sym_DOLLAR] = ACTIONS(257),
    [anon_sym_POUND] = ACTIONS(257),
    [anon_sym_AT] = ACTIONS(257),
    [anon_sym_CARET] = ACTIONS(255),
    [anon_sym_BQUOTE] = ACTIONS(257),
    [anon_sym_SQUOTE] = ACTIONS(257),
    [anon_sym_BANG] = ACTIONS(255),
    [anon_sym_TILDE] = ACTIONS(255),
    [anon_sym_PIPE] = ACTIONS(255),
    [anon_sym_AMP] = ACTIONS(255),
    [anon_sym_EQ2] = ACTIONS(255),
  },
  [26] = {
    [sym_identifier] = ACTIONS(259),
    [anon_sym_pub] = ACTIONS(259),
    [anon_sym_class] = ACTIONS(259),
    [anon_sym_extension] = ACTIONS(259),
    [anon_sym_for] = ACTIONS(259),
    [anon_sym_interface] = ACTIONS(259),
    [anon_sym_impl] = ACTIONS(259),
    [anon_sym_fn] = ACTIONS(259),
    [anon_sym_DASH_GT] = ACTIONS(261),
    [anon_sym_LT] = ACTIONS(259),
    [anon_sym_COMMA] = ACTIONS(261),
    [anon_sym_GT] = ACTIONS(259),
    [anon_sym_as] = ACTIONS(259),
    [anon_sym_break] = ACTIONS(259),
    [anon_sym_continue] = ACTIONS(259),
    [anon_sym_else] = ACTIONS(259),
    [anon_sym_enum] = ACTIONS(259),
    [anon_sym_if] = ACTIONS(259),
    [anon_sym_import] = ACTIONS(259),
    [anon_sym_in] = ACTIONS(259),
    [anon_sym_let] = ACTIONS(259),
    [anon_sym_loop] = ACTIONS(259),
    [anon_sym_match] = ACTIONS(259),
    [anon_sym_mut] = ACTIONS(259),
    [anon_sym_ref] = ACTIONS(259),
    [anon_sym_return] = ACTIONS(259),
    [anon_sym_self] = ACTIONS(259),
    [anon_sym_while] = ACTIONS(259),
    [anon_sym_is] = ACTIONS(259),
    [anon_sym_SEMI] = ACTIONS(261),
    [anon_sym_COLON] = ACTIONS(259),
    [anon_sym_COLON_COLON] = ACTIONS(261),
    [anon_sym_DOT] = ACTIONS(259),
    [anon_sym_LPAREN] = ACTIONS(261),
    [anon_sym_RPAREN] = ACTIONS(261),
    [anon_sym_LBRACK] = ACTIONS(261),
    [anon_sym_RBRACK] = ACTIONS(261),
    [anon_sym_LBRACE] = ACTIONS(261),
    [anon_sym_RBRACE] = ACTIONS(261),
    [sym_number] = ACTIONS(261),
    [anon_sym_true] = ACTIONS(259),
    [anon_sym_false] = ACTIONS(259),
    [anon_sym_DQUOTE] = ACTIONS(261),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(261),
    [anon_sym_BANG_EQ] = ACTIONS(261),
    [anon_sym_PLUS_EQ] = ACTIONS(261),
    [anon_sym_DASH_EQ] = ACTIONS(261),
    [anon_sym_EQ] = ACTIONS(261),
    [anon_sym_STAR_EQ] = ACTIONS(261),
    [anon_sym_SLASH_EQ] = ACTIONS(261),
    [anon_sym_GT2] = ACTIONS(261),
    [anon_sym_EQ_GT] = ACTIONS(261),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(261),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(261),
    [anon_sym_DOT_DOT] = ACTIONS(259),
    [anon_sym_LT_EQ] = ACTIONS(261),
    [anon_sym_GT_EQ] = ACTIONS(261),
    [anon_sym_PIPE_PIPE] = ACTIONS(261),
    [anon_sym_PIPE_EQ] = ACTIONS(261),
    [anon_sym_AMP_AMP] = ACTIONS(261),
    [anon_sym_AMP_EQ] = ACTIONS(261),
    [anon_sym_TILDE_EQ] = ACTIONS(261),
    [anon_sym_CARET_EQ] = ACTIONS(261),
    [anon_sym_STAR] = ACTIONS(259),
    [anon_sym_PLUS] = ACTIONS(259),
    [anon_sym_DASH] = ACTIONS(259),
    [anon_sym_SLASH] = ACTIONS(259),
    [anon_sym_PERCENT] = ACTIONS(261),
    [anon_sym_DOLLAR] = ACTIONS(261),
    [anon_sym_POUND] = ACTIONS(261),
    [anon_sym_AT] = ACTIONS(261),
    [anon_sym_CARET] = ACTIONS(259),
    [anon_sym_BQUOTE] = ACTIONS(261),
    [anon_sym_SQUOTE] = ACTIONS(261),
    [anon_sym_BANG] = ACTIONS(259),
    [anon_sym_TILDE] = ACTIONS(259),
    [anon_sym_PIPE] = ACTIONS(259),
    [anon_sym_AMP] = ACTIONS(259),
    [anon_sym_EQ2] = ACTIONS(259),
  },
  [27] = {
    [sym_identifier] = ACTIONS(263),
    [anon_sym_pub] = ACTIONS(263),
    [anon_sym_class] = ACTIONS(263),
    [anon_sym_extension] = ACTIONS(263),
    [anon_sym_for] = ACTIONS(263),
    [anon_sym_interface] = ACTIONS(263),
    [anon_sym_impl] = ACTIONS(263),
    [anon_sym_fn] = ACTIONS(263),
    [anon_sym_DASH_GT] = ACTIONS(265),
    [anon_sym_LT] = ACTIONS(263),
    [anon_sym_COMMA] = ACTIONS(265),
    [anon_sym_GT] = ACTIONS(263),
    [anon_sym_as] = ACTIONS(263),
    [anon_sym_break] = ACTIONS(263),
    [anon_sym_continue] = ACTIONS(263),
    [anon_sym_else] = ACTIONS(263),
    [anon_sym_enum] = ACTIONS(263),
    [anon_sym_if] = ACTIONS(263),
    [anon_sym_import] = ACTIONS(263),
    [anon_sym_in] = ACTIONS(263),
    [anon_sym_let] = ACTIONS(263),
    [anon_sym_loop] = ACTIONS(263),
    [anon_sym_match] = ACTIONS(263),
    [anon_sym_mut] = ACTIONS(263),
    [anon_sym_ref] = ACTIONS(263),
    [anon_sym_return] = ACTIONS(263),
    [anon_sym_self] = ACTIONS(263),
    [anon_sym_while] = ACTIONS(263),
    [anon_sym_is] = ACTIONS(263),
    [anon_sym_SEMI] = ACTIONS(265),
    [anon_sym_COLON] = ACTIONS(263),
    [anon_sym_COLON_COLON] = ACTIONS(265),
    [anon_sym_DOT] = ACTIONS(263),
    [anon_sym_LPAREN] = ACTIONS(265),
    [anon_sym_RPAREN] = ACTIONS(265),
    [anon_sym_LBRACK] = ACTIONS(265),
    [anon_sym_RBRACK] = ACTIONS(265),
    [anon_sym_LBRACE] = ACTIONS(265),
    [anon_sym_RBRACE] = ACTIONS(265),
    [sym_number] = ACTIONS(265),
    [anon_sym_true] = ACTIONS(263),
    [anon_sym_false] = ACTIONS(263),
    [anon_sym_DQUOTE] = ACTIONS(265),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(265),
    [anon_sym_BANG_EQ] = ACTIONS(265),
    [anon_sym_PLUS_EQ] = ACTIONS(265),
    [anon_sym_DASH_EQ] = ACTIONS(265),
    [anon_sym_EQ] = ACTIONS(265),
    [anon_sym_STAR_EQ] = ACTIONS(265),
    [anon_sym_SLASH_EQ] = ACTIONS(265),
    [anon_sym_GT2] = ACTIONS(265),
    [anon_sym_EQ_GT] = ACTIONS(265),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(265),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(265),
    [anon_sym_DOT_DOT] = ACTIONS(263),
    [anon_sym_LT_EQ] = ACTIONS(265),
    [anon_sym_GT_EQ] = ACTIONS(265),
    [anon_sym_PIPE_PIPE] = ACTIONS(265),
    [anon_sym_PIPE_EQ] = ACTIONS(265),
    [anon_sym_AMP_AMP] = ACTIONS(265),
    [anon_sym_AMP_EQ] = ACTIONS(265),
    [anon_sym_TILDE_EQ] = ACTIONS(265),
    [anon_sym_CARET_EQ] = ACTIONS(265),
    [anon_sym_STAR] = ACTIONS(263),
    [anon_sym_PLUS] = ACTIONS(263),
    [anon_sym_DASH] = ACTIONS(263),
    [anon_sym_SLASH] = ACTIONS(263),
    [anon_sym_PERCENT] = ACTIONS(265),
    [anon_sym_DOLLAR] = ACTIONS(265),
    [anon_sym_POUND] = ACTIONS(265),
    [anon_sym_AT] = ACTIONS(265),
    [anon_sym_CARET] = ACTIONS(263),
    [anon_sym_BQUOTE] = ACTIONS(265),
    [anon_sym_SQUOTE] = ACTIONS(265),
    [anon_sym_BANG] = ACTIONS(263),
    [anon_sym_TILDE] = ACTIONS(263),
    [anon_sym_PIPE] = ACTIONS(263),
    [anon_sym_AMP] = ACTIONS(263),
    [anon_sym_EQ2] = ACTIONS(263),
  },
  [28] = {
    [sym_identifier] = ACTIONS(267),
    [anon_sym_pub] = ACTIONS(267),
    [anon_sym_class] = ACTIONS(267),
    [anon_sym_extension] = ACTIONS(267),
    [anon_sym_for] = ACTIONS(267),
    [anon_sym_interface] = ACTIONS(267),
    [anon_sym_impl] = ACTIONS(267),
    [anon_sym_fn] = ACTIONS(267),
    [anon_sym_DASH_GT] = ACTIONS(269),
    [anon_sym_LT] = ACTIONS(267),
    [anon_sym_COMMA] = ACTIONS(269),
    [anon_sym_GT] = ACTIONS(267),
    [anon_sym_as] = ACTIONS(267),
    [anon_sym_break] = ACTIONS(267),
    [anon_sym_continue] = ACTIONS(267),
    [anon_sym_else] = ACTIONS(267),
    [anon_sym_enum] = ACTIONS(267),
    [anon_sym_if] = ACTIONS(267),
    [anon_sym_import] = ACTIONS(267),
    [anon_sym_in] = ACTIONS(267),
    [anon_sym_let] = ACTIONS(267),
    [anon_sym_loop] = ACTIONS(267),
    [anon_sym_match] = ACTIONS(267),
    [anon_sym_mut] = ACTIONS(267),
    [anon_sym_ref] = ACTIONS(267),
    [anon_sym_return] = ACTIONS(267),
    [anon_sym_self] = ACTIONS(267),
    [anon_sym_while] = ACTIONS(267),
    [anon_sym_is] = ACTIONS(267),
    [anon_sym_SEMI] = ACTIONS(269),
    [anon_sym_COLON] = ACTIONS(267),
    [anon_sym_COLON_COLON] = ACTIONS(269),
    [anon_sym_DOT] = ACTIONS(267),
    [anon_sym_LPAREN] = ACTIONS(269),
    [anon_sym_RPAREN] = ACTIONS(269),
    [anon_sym_LBRACK] = ACTIONS(269),
    [anon_sym_RBRACK] = ACTIONS(269),
    [anon_sym_LBRACE] = ACTIONS(269),
    [anon_sym_RBRACE] = ACTIONS(269),
    [sym_number] = ACTIONS(269),
    [anon_sym_true] = ACTIONS(267),
    [anon_sym_false] = ACTIONS(267),
    [anon_sym_DQUOTE] = ACTIONS(269),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(269),
    [anon_sym_BANG_EQ] = ACTIONS(269),
    [anon_sym_PLUS_EQ] = ACTIONS(269),
    [anon_sym_DASH_EQ] = ACTIONS(269),
    [anon_sym_EQ] = ACTIONS(269),
    [anon_sym_STAR_EQ] = ACTIONS(269),
    [anon_sym_SLASH_EQ] = ACTIONS(269),
    [anon_sym_GT2] = ACTIONS(269),
    [anon_sym_EQ_GT] = ACTIONS(269),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(269),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(269),
    [anon_sym_DOT_DOT] = ACTIONS(267),
    [anon_sym_LT_EQ] = ACTIONS(269),
    [anon_sym_GT_EQ] = ACTIONS(269),
    [anon_sym_PIPE_PIPE] = ACTIONS(269),
    [anon_sym_PIPE_EQ] = ACTIONS(269),
    [anon_sym_AMP_AMP] = ACTIONS(269),
    [anon_sym_AMP_EQ] = ACTIONS(269),
    [anon_sym_TILDE_EQ] = ACTIONS(269),
    [anon_sym_CARET_EQ] = ACTIONS(269),
    [anon_sym_STAR] = ACTIONS(267),
    [anon_sym_PLUS] = ACTIONS(267),
    [anon_sym_DASH] = ACTIONS(267),
    [anon_sym_SLASH] = ACTIONS(267),
    [anon_sym_PERCENT] = ACTIONS(269),
    [anon_sym_DOLLAR] = ACTIONS(269),
    [anon_sym_POUND] = ACTIONS(269),
    [anon_sym_AT] = ACTIONS(269),
    [anon_sym_CARET] = ACTIONS(267),
    [anon_sym_BQUOTE] = ACTIONS(269),
    [anon_sym_SQUOTE] = ACTIONS(269),
    [anon_sym_BANG] = ACTIONS(267),
    [anon_sym_TILDE] = ACTIONS(267),
    [anon_sym_PIPE] = ACTIONS(267),
    [anon_sym_AMP] = ACTIONS(267),
    [anon_sym_EQ2] = ACTIONS(267),
  },
  [29] = {
    [sym_identifier] = ACTIONS(271),
    [anon_sym_pub] = ACTIONS(271),
    [anon_sym_class] = ACTIONS(271),
    [anon_sym_extension] = ACTIONS(271),
    [anon_sym_for] = ACTIONS(271),
    [anon_sym_interface] = ACTIONS(271),
    [anon_sym_impl] = ACTIONS(271),
    [anon_sym_fn] = ACTIONS(271),
    [anon_sym_DASH_GT] = ACTIONS(273),
    [anon_sym_LT] = ACTIONS(271),
    [anon_sym_COMMA] = ACTIONS(273),
    [anon_sym_GT] = ACTIONS(271),
    [anon_sym_as] = ACTIONS(271),
    [anon_sym_break] = ACTIONS(271),
    [anon_sym_continue] = ACTIONS(271),
    [anon_sym_else] = ACTIONS(271),
    [anon_sym_enum] = ACTIONS(271),
    [anon_sym_if] = ACTIONS(271),
    [anon_sym_import] = ACTIONS(271),
    [anon_sym_in] = ACTIONS(271),
    [anon_sym_let] = ACTIONS(271),
    [anon_sym_loop] = ACTIONS(271),
    [anon_sym_match] = ACTIONS(271),
    [anon_sym_mut] = ACTIONS(271),
    [anon_sym_ref] = ACTIONS(271),
    [anon_sym_return] = ACTIONS(271),
    [anon_sym_self] = ACTIONS(271),
    [anon_sym_while] = ACTIONS(271),
    [anon_sym_is] = ACTIONS(271),
    [anon_sym_SEMI] = ACTIONS(273),
    [anon_sym_COLON] = ACTIONS(271),
    [anon_sym_COLON_COLON] = ACTIONS(273),
    [anon_sym_DOT] = ACTIONS(271),
    [anon_sym_LPAREN] = ACTIONS(273),
    [anon_sym_RPAREN] = ACTIONS(273),
    [anon_sym_LBRACK] = ACTIONS(273),
    [anon_sym_RBRACK] = ACTIONS(273),
    [anon_sym_LBRACE] = ACTIONS(273),
    [anon_sym_RBRACE] = ACTIONS(273),
    [sym_number] = ACTIONS(273),
    [anon_sym_true] = ACTIONS(271),
    [anon_sym_false] = ACTIONS(271),
    [anon_sym_DQUOTE] = ACTIONS(273),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(273),
    [anon_sym_BANG_EQ] = ACTIONS(273),
    [anon_sym_PLUS_EQ] = ACTIONS(273),
    [anon_sym_DASH_EQ] = ACTIONS(273),
    [anon_sym_EQ] = ACTIONS(273),
    [anon_sym_STAR_EQ] = ACTIONS(273),
    [anon_sym_SLASH_EQ] = ACTIONS(273),
    [anon_sym_GT2] = ACTIONS(273),
    [anon_sym_EQ_GT] = ACTIONS(273),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(273),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(273),
    [anon_sym_DOT_DOT] = ACTIONS(271),
    [anon_sym_LT_EQ] = ACTIONS(273),
    [anon_sym_GT_EQ] = ACTIONS(273),
    [anon_sym_PIPE_PIPE] = ACTIONS(273),
    [anon_sym_PIPE_EQ] = ACTIONS(273),
    [anon_sym_AMP_AMP] = ACTIONS(273),
    [anon_sym_AMP_EQ] = ACTIONS(273),
    [anon_sym_TILDE_EQ] = ACTIONS(273),
    [anon_sym_CARET_EQ] = ACTIONS(273),
    [anon_sym_STAR] = ACTIONS(271),
    [anon_sym_PLUS] = ACTIONS(271),
    [anon_sym_DASH] = ACTIONS(271),
    [anon_sym_SLASH] = ACTIONS(271),
    [anon_sym_PERCENT] = ACTIONS(273),
    [anon_sym_DOLLAR] = ACTIONS(273),
    [anon_sym_POUND] = ACTIONS(273),
    [anon_sym_AT] = ACTIONS(273),
    [anon_sym_CARET] = ACTIONS(271),
    [anon_sym_BQUOTE] = ACTIONS(273),
    [anon_sym_SQUOTE] = ACTIONS(273),
    [anon_sym_BANG] = ACTIONS(271),
    [anon_sym_TILDE] = ACTIONS(271),
    [anon_sym_PIPE] = ACTIONS(271),
    [anon_sym_AMP] = ACTIONS(271),
    [anon_sym_EQ2] = ACTIONS(271),
  },
  [30] = {
    [sym_identifier] = ACTIONS(275),
    [anon_sym_pub] = ACTIONS(275),
    [anon_sym_class] = ACTIONS(275),
    [anon_sym_extension] = ACTIONS(275),
    [anon_sym_for] = ACTIONS(275),
    [anon_sym_interface] = ACTIONS(275),
    [anon_sym_impl] = ACTIONS(275),
    [anon_sym_fn] = ACTIONS(275),
    [anon_sym_DASH_GT] = ACTIONS(277),
    [anon_sym_LT] = ACTIONS(275),
    [anon_sym_COMMA] = ACTIONS(277),
    [anon_sym_GT] = ACTIONS(275),
    [anon_sym_as] = ACTIONS(275),
    [anon_sym_break] = ACTIONS(275),
    [anon_sym_continue] = ACTIONS(275),
    [anon_sym_else] = ACTIONS(275),
    [anon_sym_enum] = ACTIONS(275),
    [anon_sym_if] = ACTIONS(275),
    [anon_sym_import] = ACTIONS(275),
    [anon_sym_in] = ACTIONS(275),
    [anon_sym_let] = ACTIONS(275),
    [anon_sym_loop] = ACTIONS(275),
    [anon_sym_match] = ACTIONS(275),
    [anon_sym_mut] = ACTIONS(275),
    [anon_sym_ref] = ACTIONS(275),
    [anon_sym_return] = ACTIONS(275),
    [anon_sym_self] = ACTIONS(275),
    [anon_sym_while] = ACTIONS(275),
    [anon_sym_is] = ACTIONS(275),
    [anon_sym_SEMI] = ACTIONS(277),
    [anon_sym_COLON] = ACTIONS(275),
    [anon_sym_COLON_COLON] = ACTIONS(277),
    [anon_sym_DOT] = ACTIONS(275),
    [anon_sym_LPAREN] = ACTIONS(277),
    [anon_sym_RPAREN] = ACTIONS(277),
    [anon_sym_LBRACK] = ACTIONS(277),
    [anon_sym_RBRACK] = ACTIONS(277),
    [anon_sym_LBRACE] = ACTIONS(277),
    [anon_sym_RBRACE] = ACTIONS(277),
    [sym_number] = ACTIONS(277),
    [anon_sym_true] = ACTIONS(275),
    [anon_sym_false] = ACTIONS(275),
    [anon_sym_DQUOTE] = ACTIONS(277),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(277),
    [anon_sym_BANG_EQ] = ACTIONS(277),
    [anon_sym_PLUS_EQ] = ACTIONS(277),
    [anon_sym_DASH_EQ] = ACTIONS(277),
    [anon_sym_EQ] = ACTIONS(277),
    [anon_sym_STAR_EQ] = ACTIONS(277),
    [anon_sym_SLASH_EQ] = ACTIONS(277),
    [anon_sym_GT2] = ACTIONS(277),
    [anon_sym_EQ_GT] = ACTIONS(277),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(277),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(277),
    [anon_sym_DOT_DOT] = ACTIONS(275),
    [anon_sym_LT_EQ] = ACTIONS(277),
    [anon_sym_GT_EQ] = ACTIONS(277),
    [anon_sym_PIPE_PIPE] = ACTIONS(277),
    [anon_sym_PIPE_EQ] = ACTIONS(277),
    [anon_sym_AMP_AMP] = ACTIONS(277),
    [anon_sym_AMP_EQ] = ACTIONS(277),
    [anon_sym_TILDE_EQ] = ACTIONS(277),
    [anon_sym_CARET_EQ] = ACTIONS(277),
    [anon_sym_STAR] = ACTIONS(275),
    [anon_sym_PLUS] = ACTIONS(275),
    [anon_sym_DASH] = ACTIONS(275),
    [anon_sym_SLASH] = ACTIONS(275),
    [anon_sym_PERCENT] = ACTIONS(277),
    [anon_sym_DOLLAR] = ACTIONS(277),
    [anon_sym_POUND] = ACTIONS(277),
    [anon_sym_AT] = ACTIONS(277),
    [anon_sym_CARET] = ACTIONS(275),
    [anon_sym_BQUOTE] = ACTIONS(277),
    [anon_sym_SQUOTE] = ACTIONS(277),
    [anon_sym_BANG] = ACTIONS(275),
    [anon_sym_TILDE] = ACTIONS(275),
    [anon_sym_PIPE] = ACTIONS(275),
    [anon_sym_AMP] = ACTIONS(275),
    [anon_sym_EQ2] = ACTIONS(275),
  },
  [31] = {
    [sym_identifier] = ACTIONS(279),
    [anon_sym_pub] = ACTIONS(279),
    [anon_sym_class] = ACTIONS(279),
    [anon_sym_extension] = ACTIONS(279),
    [anon_sym_for] = ACTIONS(279),
    [anon_sym_interface] = ACTIONS(279),
    [anon_sym_impl] = ACTIONS(279),
    [anon_sym_fn] = ACTIONS(279),
    [anon_sym_DASH_GT] = ACTIONS(281),
    [anon_sym_LT] = ACTIONS(279),
    [anon_sym_COMMA] = ACTIONS(281),
    [anon_sym_GT] = ACTIONS(279),
    [anon_sym_as] = ACTIONS(279),
    [anon_sym_break] = ACTIONS(279),
    [anon_sym_continue] = ACTIONS(279),
    [anon_sym_else] = ACTIONS(279),
    [anon_sym_enum] = ACTIONS(279),
    [anon_sym_if] = ACTIONS(279),
    [anon_sym_import] = ACTIONS(279),
    [anon_sym_in] = ACTIONS(279),
    [anon_sym_let] = ACTIONS(279),
    [anon_sym_loop] = ACTIONS(279),
    [anon_sym_match] = ACTIONS(279),
    [anon_sym_mut] = ACTIONS(279),
    [anon_sym_ref] = ACTIONS(279),
    [anon_sym_return] = ACTIONS(279),
    [anon_sym_self] = ACTIONS(279),
    [anon_sym_while] = ACTIONS(279),
    [anon_sym_is] = ACTIONS(279),
    [anon_sym_SEMI] = ACTIONS(281),
    [anon_sym_COLON] = ACTIONS(279),
    [anon_sym_COLON_COLON] = ACTIONS(281),
    [anon_sym_DOT] = ACTIONS(279),
    [anon_sym_LPAREN] = ACTIONS(281),
    [anon_sym_RPAREN] = ACTIONS(281),
    [anon_sym_LBRACK] = ACTIONS(281),
    [anon_sym_RBRACK] = ACTIONS(281),
    [anon_sym_LBRACE] = ACTIONS(281),
    [anon_sym_RBRACE] = ACTIONS(281),
    [sym_number] = ACTIONS(281),
    [anon_sym_true] = ACTIONS(279),
    [anon_sym_false] = ACTIONS(279),
    [anon_sym_DQUOTE] = ACTIONS(281),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(281),
    [anon_sym_BANG_EQ] = ACTIONS(281),
    [anon_sym_PLUS_EQ] = ACTIONS(281),
    [anon_sym_DASH_EQ] = ACTIONS(281),
    [anon_sym_EQ] = ACTIONS(281),
    [anon_sym_STAR_EQ] = ACTIONS(281),
    [anon_sym_SLASH_EQ] = ACTIONS(281),
    [anon_sym_GT2] = ACTIONS(281),
    [anon_sym_EQ_GT] = ACTIONS(281),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(281),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(281),
    [anon_sym_DOT_DOT] = ACTIONS(279),
    [anon_sym_LT_EQ] = ACTIONS(281),
    [anon_sym_GT_EQ] = ACTIONS(281),
    [anon_sym_PIPE_PIPE] = ACTIONS(281),
    [anon_sym_PIPE_EQ] = ACTIONS(281),
    [anon_sym_AMP_AMP] = ACTIONS(281),
    [anon_sym_AMP_EQ] = ACTIONS(281),
    [anon_sym_TILDE_EQ] = ACTIONS(281),
    [anon_sym_CARET_EQ] = ACTIONS(281),
    [anon_sym_STAR] = ACTIONS(279),
    [anon_sym_PLUS] = ACTIONS(279),
    [anon_sym_DASH] = ACTIONS(279),
    [anon_sym_SLASH] = ACTIONS(279),
    [anon_sym_PERCENT] = ACTIONS(281),
    [anon_sym_DOLLAR] = ACTIONS(281),
    [anon_sym_POUND] = ACTIONS(281),
    [anon_sym_AT] = ACTIONS(281),
    [anon_sym_CARET] = ACTIONS(279),
    [anon_sym_BQUOTE] = ACTIONS(281),
    [anon_sym_SQUOTE] = ACTIONS(281),
    [anon_sym_BANG] = ACTIONS(279),
    [anon_sym_TILDE] = ACTIONS(279),
    [anon_sym_PIPE] = ACTIONS(279),
    [anon_sym_AMP] = ACTIONS(279),
    [anon_sym_EQ2] = ACTIONS(279),
  },
  [32] = {
    [sym_identifier] = ACTIONS(235),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(283),
    [anon_sym_extension] = ACTIONS(285),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(287),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(289),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_RPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_RBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [anon_sym_RBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [33] = {
    [sym_identifier] = ACTIONS(291),
    [anon_sym_pub] = ACTIONS(291),
    [anon_sym_class] = ACTIONS(291),
    [anon_sym_extension] = ACTIONS(291),
    [anon_sym_for] = ACTIONS(291),
    [anon_sym_interface] = ACTIONS(291),
    [anon_sym_impl] = ACTIONS(291),
    [anon_sym_fn] = ACTIONS(291),
    [anon_sym_DASH_GT] = ACTIONS(293),
    [anon_sym_LT] = ACTIONS(291),
    [anon_sym_COMMA] = ACTIONS(293),
    [anon_sym_GT] = ACTIONS(291),
    [anon_sym_as] = ACTIONS(291),
    [anon_sym_break] = ACTIONS(291),
    [anon_sym_continue] = ACTIONS(291),
    [anon_sym_else] = ACTIONS(291),
    [anon_sym_enum] = ACTIONS(291),
    [anon_sym_if] = ACTIONS(291),
    [anon_sym_import] = ACTIONS(291),
    [anon_sym_in] = ACTIONS(291),
    [anon_sym_let] = ACTIONS(291),
    [anon_sym_loop] = ACTIONS(291),
    [anon_sym_match] = ACTIONS(291),
    [anon_sym_mut] = ACTIONS(291),
    [anon_sym_ref] = ACTIONS(291),
    [anon_sym_return] = ACTIONS(291),
    [anon_sym_self] = ACTIONS(291),
    [anon_sym_while] = ACTIONS(291),
    [anon_sym_is] = ACTIONS(291),
    [anon_sym_SEMI] = ACTIONS(293),
    [anon_sym_COLON] = ACTIONS(291),
    [anon_sym_COLON_COLON] = ACTIONS(293),
    [anon_sym_DOT] = ACTIONS(291),
    [anon_sym_LPAREN] = ACTIONS(293),
    [anon_sym_RPAREN] = ACTIONS(293),
    [anon_sym_LBRACK] = ACTIONS(293),
    [anon_sym_RBRACK] = ACTIONS(293),
    [anon_sym_LBRACE] = ACTIONS(293),
    [anon_sym_RBRACE] = ACTIONS(293),
    [sym_number] = ACTIONS(293),
    [anon_sym_true] = ACTIONS(291),
    [anon_sym_false] = ACTIONS(291),
    [anon_sym_DQUOTE] = ACTIONS(293),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(293),
    [anon_sym_BANG_EQ] = ACTIONS(293),
    [anon_sym_PLUS_EQ] = ACTIONS(293),
    [anon_sym_DASH_EQ] = ACTIONS(293),
    [anon_sym_EQ] = ACTIONS(293),
    [anon_sym_STAR_EQ] = ACTIONS(293),
    [anon_sym_SLASH_EQ] = ACTIONS(293),
    [anon_sym_GT2] = ACTIONS(293),
    [anon_sym_EQ_GT] = ACTIONS(293),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(293),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(293),
    [anon_sym_DOT_DOT] = ACTIONS(291),
    [anon_sym_LT_EQ] = ACTIONS(293),
    [anon_sym_GT_EQ] = ACTIONS(293),
    [anon_sym_PIPE_PIPE] = ACTIONS(293),
    [anon_sym_PIPE_EQ] = ACTIONS(293),
    [anon_sym_AMP_AMP] = ACTIONS(293),
    [anon_sym_AMP_EQ] = ACTIONS(293),
    [anon_sym_TILDE_EQ] = ACTIONS(293),
    [anon_sym_CARET_EQ] = ACTIONS(293),
    [anon_sym_STAR] = ACTIONS(291),
    [anon_sym_PLUS] = ACTIONS(291),
    [anon_sym_DASH] = ACTIONS(291),
    [anon_sym_SLASH] = ACTIONS(291),
    [anon_sym_PERCENT] = ACTIONS(293),
    [anon_sym_DOLLAR] = ACTIONS(293),
    [anon_sym_POUND] = ACTIONS(293),
    [anon_sym_AT] = ACTIONS(293),
    [anon_sym_CARET] = ACTIONS(291),
    [anon_sym_BQUOTE] = ACTIONS(293),
    [anon_sym_SQUOTE] = ACTIONS(293),
    [anon_sym_BANG] = ACTIONS(291),
    [anon_sym_TILDE] = ACTIONS(291),
    [anon_sym_PIPE] = ACTIONS(291),
    [anon_sym_AMP] = ACTIONS(291),
    [anon_sym_EQ2] = ACTIONS(291),
  },
  [34] = {
    [sym_identifier] = ACTIONS(295),
    [anon_sym_pub] = ACTIONS(295),
    [anon_sym_class] = ACTIONS(295),
    [anon_sym_extension] = ACTIONS(295),
    [anon_sym_for] = ACTIONS(295),
    [anon_sym_interface] = ACTIONS(295),
    [anon_sym_impl] = ACTIONS(295),
    [anon_sym_fn] = ACTIONS(295),
    [anon_sym_DASH_GT] = ACTIONS(297),
    [anon_sym_LT] = ACTIONS(295),
    [anon_sym_COMMA] = ACTIONS(297),
    [anon_sym_GT] = ACTIONS(295),
    [anon_sym_as] = ACTIONS(295),
    [anon_sym_break] = ACTIONS(295),
    [anon_sym_continue] = ACTIONS(295),
    [anon_sym_else] = ACTIONS(295),
    [anon_sym_enum] = ACTIONS(295),
    [anon_sym_if] = ACTIONS(295),
    [anon_sym_import] = ACTIONS(295),
    [anon_sym_in] = ACTIONS(295),
    [anon_sym_let] = ACTIONS(295),
    [anon_sym_loop] = ACTIONS(295),
    [anon_sym_match] = ACTIONS(295),
    [anon_sym_mut] = ACTIONS(295),
    [anon_sym_ref] = ACTIONS(295),
    [anon_sym_return] = ACTIONS(295),
    [anon_sym_self] = ACTIONS(295),
    [anon_sym_while] = ACTIONS(295),
    [anon_sym_is] = ACTIONS(295),
    [anon_sym_SEMI] = ACTIONS(297),
    [anon_sym_COLON] = ACTIONS(295),
    [anon_sym_COLON_COLON] = ACTIONS(297),
    [anon_sym_DOT] = ACTIONS(295),
    [anon_sym_LPAREN] = ACTIONS(297),
    [anon_sym_RPAREN] = ACTIONS(297),
    [anon_sym_LBRACK] = ACTIONS(297),
    [anon_sym_RBRACK] = ACTIONS(297),
    [anon_sym_LBRACE] = ACTIONS(297),
    [anon_sym_RBRACE] = ACTIONS(297),
    [sym_number] = ACTIONS(297),
    [anon_sym_true] = ACTIONS(295),
    [anon_sym_false] = ACTIONS(295),
    [anon_sym_DQUOTE] = ACTIONS(297),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(297),
    [anon_sym_BANG_EQ] = ACTIONS(297),
    [anon_sym_PLUS_EQ] = ACTIONS(297),
    [anon_sym_DASH_EQ] = ACTIONS(297),
    [anon_sym_EQ] = ACTIONS(297),
    [anon_sym_STAR_EQ] = ACTIONS(297),
    [anon_sym_SLASH_EQ] = ACTIONS(297),
    [anon_sym_GT2] = ACTIONS(297),
    [anon_sym_EQ_GT] = ACTIONS(297),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(297),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(297),
    [anon_sym_DOT_DOT] = ACTIONS(295),
    [anon_sym_LT_EQ] = ACTIONS(297),
    [anon_sym_GT_EQ] = ACTIONS(297),
    [anon_sym_PIPE_PIPE] = ACTIONS(297),
    [anon_sym_PIPE_EQ] = ACTIONS(297),
    [anon_sym_AMP_AMP] = ACTIONS(297),
    [anon_sym_AMP_EQ] = ACTIONS(297),
    [anon_sym_TILDE_EQ] = ACTIONS(297),
    [anon_sym_CARET_EQ] = ACTIONS(297),
    [anon_sym_STAR] = ACTIONS(295),
    [anon_sym_PLUS] = ACTIONS(295),
    [anon_sym_DASH] = ACTIONS(295),
    [anon_sym_SLASH] = ACTIONS(295),
    [anon_sym_PERCENT] = ACTIONS(297),
    [anon_sym_DOLLAR] = ACTIONS(297),
    [anon_sym_POUND] = ACTIONS(297),
    [anon_sym_AT] = ACTIONS(297),
    [anon_sym_CARET] = ACTIONS(295),
    [anon_sym_BQUOTE] = ACTIONS(297),
    [anon_sym_SQUOTE] = ACTIONS(297),
    [anon_sym_BANG] = ACTIONS(295),
    [anon_sym_TILDE] = ACTIONS(295),
    [anon_sym_PIPE] = ACTIONS(295),
    [anon_sym_AMP] = ACTIONS(295),
    [anon_sym_EQ2] = ACTIONS(295),
  },
  [35] = {
    [sym_identifier] = ACTIONS(299),
    [anon_sym_pub] = ACTIONS(299),
    [anon_sym_class] = ACTIONS(299),
    [anon_sym_extension] = ACTIONS(299),
    [anon_sym_for] = ACTIONS(299),
    [anon_sym_interface] = ACTIONS(299),
    [anon_sym_impl] = ACTIONS(299),
    [anon_sym_fn] = ACTIONS(299),
    [anon_sym_DASH_GT] = ACTIONS(301),
    [anon_sym_LT] = ACTIONS(299),
    [anon_sym_COMMA] = ACTIONS(301),
    [anon_sym_GT] = ACTIONS(299),
    [anon_sym_as] = ACTIONS(299),
    [anon_sym_break] = ACTIONS(299),
    [anon_sym_continue] = ACTIONS(299),
    [anon_sym_else] = ACTIONS(299),
    [anon_sym_enum] = ACTIONS(299),
    [anon_sym_if] = ACTIONS(299),
    [anon_sym_import] = ACTIONS(299),
    [anon_sym_in] = ACTIONS(299),
    [anon_sym_let] = ACTIONS(299),
    [anon_sym_loop] = ACTIONS(299),
    [anon_sym_match] = ACTIONS(299),
    [anon_sym_mut] = ACTIONS(299),
    [anon_sym_ref] = ACTIONS(299),
    [anon_sym_return] = ACTIONS(299),
    [anon_sym_self] = ACTIONS(299),
    [anon_sym_while] = ACTIONS(299),
    [anon_sym_is] = ACTIONS(299),
    [anon_sym_SEMI] = ACTIONS(301),
    [anon_sym_COLON] = ACTIONS(299),
    [anon_sym_COLON_COLON] = ACTIONS(301),
    [anon_sym_DOT] = ACTIONS(299),
    [anon_sym_LPAREN] = ACTIONS(301),
    [anon_sym_RPAREN] = ACTIONS(301),
    [anon_sym_LBRACK] = ACTIONS(301),
    [anon_sym_RBRACK] = ACTIONS(301),
    [anon_sym_LBRACE] = ACTIONS(301),
    [anon_sym_RBRACE] = ACTIONS(301),
    [sym_number] = ACTIONS(301),
    [anon_sym_true] = ACTIONS(299),
    [anon_sym_false] = ACTIONS(299),
    [anon_sym_DQUOTE] = ACTIONS(301),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(301),
    [anon_sym_BANG_EQ] = ACTIONS(301),
    [anon_sym_PLUS_EQ] = ACTIONS(301),
    [anon_sym_DASH_EQ] = ACTIONS(301),
    [anon_sym_EQ] = ACTIONS(301),
    [anon_sym_STAR_EQ] = ACTIONS(301),
    [anon_sym_SLASH_EQ] = ACTIONS(301),
    [anon_sym_GT2] = ACTIONS(301),
    [anon_sym_EQ_GT] = ACTIONS(301),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(301),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(301),
    [anon_sym_DOT_DOT] = ACTIONS(299),
    [anon_sym_LT_EQ] = ACTIONS(301),
    [anon_sym_GT_EQ] = ACTIONS(301),
    [anon_sym_PIPE_PIPE] = ACTIONS(301),
    [anon_sym_PIPE_EQ] = ACTIONS(301),
    [anon_sym_AMP_AMP] = ACTIONS(301),
    [anon_sym_AMP_EQ] = ACTIONS(301),
    [anon_sym_TILDE_EQ] = ACTIONS(301),
    [anon_sym_CARET_EQ] = ACTIONS(301),
    [anon_sym_STAR] = ACTIONS(299),
    [anon_sym_PLUS] = ACTIONS(299),
    [anon_sym_DASH] = ACTIONS(299),
    [anon_sym_SLASH] = ACTIONS(299),
    [anon_sym_PERCENT] = ACTIONS(301),
    [anon_sym_DOLLAR] = ACTIONS(301),
    [anon_sym_POUND] = ACTIONS(301),
    [anon_sym_AT] = ACTIONS(301),
    [anon_sym_CARET] = ACTIONS(299),
    [anon_sym_BQUOTE] = ACTIONS(301),
    [anon_sym_SQUOTE] = ACTIONS(301),
    [anon_sym_BANG] = ACTIONS(299),
    [anon_sym_TILDE] = ACTIONS(299),
    [anon_sym_PIPE] = ACTIONS(299),
    [anon_sym_AMP] = ACTIONS(299),
    [anon_sym_EQ2] = ACTIONS(299),
  },
  [36] = {
    [sym_identifier] = ACTIONS(303),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_RPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_RBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [anon_sym_RBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [37] = {
    [sym_identifier] = ACTIONS(305),
    [anon_sym_pub] = ACTIONS(305),
    [anon_sym_class] = ACTIONS(305),
    [anon_sym_extension] = ACTIONS(305),
    [anon_sym_for] = ACTIONS(305),
    [anon_sym_interface] = ACTIONS(305),
    [anon_sym_impl] = ACTIONS(305),
    [anon_sym_fn] = ACTIONS(305),
    [anon_sym_DASH_GT] = ACTIONS(307),
    [anon_sym_LT] = ACTIONS(305),
    [anon_sym_COMMA] = ACTIONS(307),
    [anon_sym_GT] = ACTIONS(305),
    [anon_sym_as] = ACTIONS(305),
    [anon_sym_break] = ACTIONS(305),
    [anon_sym_continue] = ACTIONS(305),
    [anon_sym_else] = ACTIONS(305),
    [anon_sym_enum] = ACTIONS(305),
    [anon_sym_if] = ACTIONS(305),
    [anon_sym_import] = ACTIONS(305),
    [anon_sym_in] = ACTIONS(305),
    [anon_sym_let] = ACTIONS(305),
    [anon_sym_loop] = ACTIONS(305),
    [anon_sym_match] = ACTIONS(305),
    [anon_sym_mut] = ACTIONS(305),
    [anon_sym_ref] = ACTIONS(305),
    [anon_sym_return] = ACTIONS(305),
    [anon_sym_self] = ACTIONS(305),
    [anon_sym_while] = ACTIONS(305),
    [anon_sym_is] = ACTIONS(305),
    [anon_sym_SEMI] = ACTIONS(307),
    [anon_sym_COLON] = ACTIONS(305),
    [anon_sym_COLON_COLON] = ACTIONS(307),
    [anon_sym_DOT] = ACTIONS(305),
    [anon_sym_LPAREN] = ACTIONS(307),
    [anon_sym_RPAREN] = ACTIONS(307),
    [anon_sym_LBRACK] = ACTIONS(307),
    [anon_sym_RBRACK] = ACTIONS(307),
    [anon_sym_LBRACE] = ACTIONS(307),
    [anon_sym_RBRACE] = ACTIONS(307),
    [sym_number] = ACTIONS(307),
    [anon_sym_true] = ACTIONS(305),
    [anon_sym_false] = ACTIONS(305),
    [anon_sym_DQUOTE] = ACTIONS(307),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(307),
    [anon_sym_BANG_EQ] = ACTIONS(307),
    [anon_sym_PLUS_EQ] = ACTIONS(307),
    [anon_sym_DASH_EQ] = ACTIONS(307),
    [anon_sym_EQ] = ACTIONS(307),
    [anon_sym_STAR_EQ] = ACTIONS(307),
    [anon_sym_SLASH_EQ] = ACTIONS(307),
    [anon_sym_GT2] = ACTIONS(307),
    [anon_sym_EQ_GT] = ACTIONS(307),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(307),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(307),
    [anon_sym_DOT_DOT] = ACTIONS(305),
    [anon_sym_LT_EQ] = ACTIONS(307),
    [anon_sym_GT_EQ] = ACTIONS(307),
    [anon_sym_PIPE_PIPE] = ACTIONS(307),
    [anon_sym_PIPE_EQ] = ACTIONS(307),
    [anon_sym_AMP_AMP] = ACTIONS(307),
    [anon_sym_AMP_EQ] = ACTIONS(307),
    [anon_sym_TILDE_EQ] = ACTIONS(307),
    [anon_sym_CARET_EQ] = ACTIONS(307),
    [anon_sym_STAR] = ACTIONS(305),
    [anon_sym_PLUS] = ACTIONS(305),
    [anon_sym_DASH] = ACTIONS(305),
    [anon_sym_SLASH] = ACTIONS(305),
    [anon_sym_PERCENT] = ACTIONS(307),
    [anon_sym_DOLLAR] = ACTIONS(307),
    [anon_sym_POUND] = ACTIONS(307),
    [anon_sym_AT] = ACTIONS(307),
    [anon_sym_CARET] = ACTIONS(305),
    [anon_sym_BQUOTE] = ACTIONS(307),
    [anon_sym_SQUOTE] = ACTIONS(307),
    [anon_sym_BANG] = ACTIONS(305),
    [anon_sym_TILDE] = ACTIONS(305),
    [anon_sym_PIPE] = ACTIONS(305),
    [anon_sym_AMP] = ACTIONS(305),
    [anon_sym_EQ2] = ACTIONS(305),
  },
  [38] = {
    [sym_identifier] = ACTIONS(309),
    [anon_sym_pub] = ACTIONS(309),
    [anon_sym_class] = ACTIONS(309),
    [anon_sym_extension] = ACTIONS(309),
    [anon_sym_for] = ACTIONS(309),
    [anon_sym_interface] = ACTIONS(309),
    [anon_sym_impl] = ACTIONS(309),
    [anon_sym_fn] = ACTIONS(309),
    [anon_sym_DASH_GT] = ACTIONS(311),
    [anon_sym_LT] = ACTIONS(309),
    [anon_sym_COMMA] = ACTIONS(311),
    [anon_sym_GT] = ACTIONS(309),
    [anon_sym_as] = ACTIONS(309),
    [anon_sym_break] = ACTIONS(309),
    [anon_sym_continue] = ACTIONS(309),
    [anon_sym_else] = ACTIONS(309),
    [anon_sym_enum] = ACTIONS(309),
    [anon_sym_if] = ACTIONS(309),
    [anon_sym_import] = ACTIONS(309),
    [anon_sym_in] = ACTIONS(309),
    [anon_sym_let] = ACTIONS(309),
    [anon_sym_loop] = ACTIONS(309),
    [anon_sym_match] = ACTIONS(309),
    [anon_sym_mut] = ACTIONS(309),
    [anon_sym_ref] = ACTIONS(309),
    [anon_sym_return] = ACTIONS(309),
    [anon_sym_self] = ACTIONS(309),
    [anon_sym_while] = ACTIONS(309),
    [anon_sym_is] = ACTIONS(309),
    [anon_sym_SEMI] = ACTIONS(311),
    [anon_sym_COLON] = ACTIONS(309),
    [anon_sym_COLON_COLON] = ACTIONS(311),
    [anon_sym_DOT] = ACTIONS(309),
    [anon_sym_LPAREN] = ACTIONS(311),
    [anon_sym_RPAREN] = ACTIONS(311),
    [anon_sym_LBRACK] = ACTIONS(311),
    [anon_sym_RBRACK] = ACTIONS(311),
    [anon_sym_LBRACE] = ACTIONS(311),
    [anon_sym_RBRACE] = ACTIONS(311),
    [sym_number] = ACTIONS(311),
    [anon_sym_true] = ACTIONS(309),
    [anon_sym_false] = ACTIONS(309),
    [anon_sym_DQUOTE] = ACTIONS(311),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(311),
    [anon_sym_BANG_EQ] = ACTIONS(311),
    [anon_sym_PLUS_EQ] = ACTIONS(311),
    [anon_sym_DASH_EQ] = ACTIONS(311),
    [anon_sym_EQ] = ACTIONS(311),
    [anon_sym_STAR_EQ] = ACTIONS(311),
    [anon_sym_SLASH_EQ] = ACTIONS(311),
    [anon_sym_GT2] = ACTIONS(311),
    [anon_sym_EQ_GT] = ACTIONS(311),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(311),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(311),
    [anon_sym_DOT_DOT] = ACTIONS(309),
    [anon_sym_LT_EQ] = ACTIONS(311),
    [anon_sym_GT_EQ] = ACTIONS(311),
    [anon_sym_PIPE_PIPE] = ACTIONS(311),
    [anon_sym_PIPE_EQ] = ACTIONS(311),
    [anon_sym_AMP_AMP] = ACTIONS(311),
    [anon_sym_AMP_EQ] = ACTIONS(311),
    [anon_sym_TILDE_EQ] = ACTIONS(311),
    [anon_sym_CARET_EQ] = ACTIONS(311),
    [anon_sym_STAR] = ACTIONS(309),
    [anon_sym_PLUS] = ACTIONS(309),
    [anon_sym_DASH] = ACTIONS(309),
    [anon_sym_SLASH] = ACTIONS(309),
    [anon_sym_PERCENT] = ACTIONS(311),
    [anon_sym_DOLLAR] = ACTIONS(311),
    [anon_sym_POUND] = ACTIONS(311),
    [anon_sym_AT] = ACTIONS(311),
    [anon_sym_CARET] = ACTIONS(309),
    [anon_sym_BQUOTE] = ACTIONS(311),
    [anon_sym_SQUOTE] = ACTIONS(311),
    [anon_sym_BANG] = ACTIONS(309),
    [anon_sym_TILDE] = ACTIONS(309),
    [anon_sym_PIPE] = ACTIONS(309),
    [anon_sym_AMP] = ACTIONS(309),
    [anon_sym_EQ2] = ACTIONS(309),
  },
  [39] = {
    [sym_identifier] = ACTIONS(313),
    [anon_sym_pub] = ACTIONS(313),
    [anon_sym_class] = ACTIONS(313),
    [anon_sym_extension] = ACTIONS(313),
    [anon_sym_for] = ACTIONS(313),
    [anon_sym_interface] = ACTIONS(313),
    [anon_sym_impl] = ACTIONS(313),
    [anon_sym_fn] = ACTIONS(313),
    [anon_sym_DASH_GT] = ACTIONS(315),
    [anon_sym_LT] = ACTIONS(313),
    [anon_sym_COMMA] = ACTIONS(315),
    [anon_sym_GT] = ACTIONS(313),
    [anon_sym_as] = ACTIONS(313),
    [anon_sym_break] = ACTIONS(313),
    [anon_sym_continue] = ACTIONS(313),
    [anon_sym_else] = ACTIONS(313),
    [anon_sym_enum] = ACTIONS(313),
    [anon_sym_if] = ACTIONS(313),
    [anon_sym_import] = ACTIONS(313),
    [anon_sym_in] = ACTIONS(313),
    [anon_sym_let] = ACTIONS(313),
    [anon_sym_loop] = ACTIONS(313),
    [anon_sym_match] = ACTIONS(313),
    [anon_sym_mut] = ACTIONS(313),
    [anon_sym_ref] = ACTIONS(313),
    [anon_sym_return] = ACTIONS(313),
    [anon_sym_self] = ACTIONS(313),
    [anon_sym_while] = ACTIONS(313),
    [anon_sym_is] = ACTIONS(313),
    [anon_sym_SEMI] = ACTIONS(315),
    [anon_sym_COLON] = ACTIONS(313),
    [anon_sym_COLON_COLON] = ACTIONS(315),
    [anon_sym_DOT] = ACTIONS(313),
    [anon_sym_LPAREN] = ACTIONS(315),
    [anon_sym_RPAREN] = ACTIONS(315),
    [anon_sym_LBRACK] = ACTIONS(315),
    [anon_sym_RBRACK] = ACTIONS(315),
    [anon_sym_LBRACE] = ACTIONS(315),
    [anon_sym_RBRACE] = ACTIONS(315),
    [sym_number] = ACTIONS(315),
    [anon_sym_true] = ACTIONS(313),
    [anon_sym_false] = ACTIONS(313),
    [anon_sym_DQUOTE] = ACTIONS(315),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(315),
    [anon_sym_BANG_EQ] = ACTIONS(315),
    [anon_sym_PLUS_EQ] = ACTIONS(315),
    [anon_sym_DASH_EQ] = ACTIONS(315),
    [anon_sym_EQ] = ACTIONS(315),
    [anon_sym_STAR_EQ] = ACTIONS(315),
    [anon_sym_SLASH_EQ] = ACTIONS(315),
    [anon_sym_GT2] = ACTIONS(315),
    [anon_sym_EQ_GT] = ACTIONS(315),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(315),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(315),
    [anon_sym_DOT_DOT] = ACTIONS(313),
    [anon_sym_LT_EQ] = ACTIONS(315),
    [anon_sym_GT_EQ] = ACTIONS(315),
    [anon_sym_PIPE_PIPE] = ACTIONS(315),
    [anon_sym_PIPE_EQ] = ACTIONS(315),
    [anon_sym_AMP_AMP] = ACTIONS(315),
    [anon_sym_AMP_EQ] = ACTIONS(315),
    [anon_sym_TILDE_EQ] = ACTIONS(315),
    [anon_sym_CARET_EQ] = ACTIONS(315),
    [anon_sym_STAR] = ACTIONS(313),
    [anon_sym_PLUS] = ACTIONS(313),
    [anon_sym_DASH] = ACTIONS(313),
    [anon_sym_SLASH] = ACTIONS(313),
    [anon_sym_PERCENT] = ACTIONS(315),
    [anon_sym_DOLLAR] = ACTIONS(315),
    [anon_sym_POUND] = ACTIONS(315),
    [anon_sym_AT] = ACTIONS(315),
    [anon_sym_CARET] = ACTIONS(313),
    [anon_sym_BQUOTE] = ACTIONS(315),
    [anon_sym_SQUOTE] = ACTIONS(315),
    [anon_sym_BANG] = ACTIONS(313),
    [anon_sym_TILDE] = ACTIONS(313),
    [anon_sym_PIPE] = ACTIONS(313),
    [anon_sym_AMP] = ACTIONS(313),
    [anon_sym_EQ2] = ACTIONS(313),
  },
  [40] = {
    [sym_identifier] = ACTIONS(317),
    [anon_sym_pub] = ACTIONS(317),
    [anon_sym_class] = ACTIONS(317),
    [anon_sym_extension] = ACTIONS(317),
    [anon_sym_for] = ACTIONS(317),
    [anon_sym_interface] = ACTIONS(317),
    [anon_sym_impl] = ACTIONS(317),
    [anon_sym_fn] = ACTIONS(317),
    [anon_sym_DASH_GT] = ACTIONS(319),
    [anon_sym_LT] = ACTIONS(317),
    [anon_sym_COMMA] = ACTIONS(319),
    [anon_sym_GT] = ACTIONS(317),
    [anon_sym_as] = ACTIONS(317),
    [anon_sym_break] = ACTIONS(317),
    [anon_sym_continue] = ACTIONS(317),
    [anon_sym_else] = ACTIONS(317),
    [anon_sym_enum] = ACTIONS(317),
    [anon_sym_if] = ACTIONS(317),
    [anon_sym_import] = ACTIONS(317),
    [anon_sym_in] = ACTIONS(317),
    [anon_sym_let] = ACTIONS(317),
    [anon_sym_loop] = ACTIONS(317),
    [anon_sym_match] = ACTIONS(317),
    [anon_sym_mut] = ACTIONS(317),
    [anon_sym_ref] = ACTIONS(317),
    [anon_sym_return] = ACTIONS(317),
    [anon_sym_self] = ACTIONS(317),
    [anon_sym_while] = ACTIONS(317),
    [anon_sym_is] = ACTIONS(317),
    [anon_sym_SEMI] = ACTIONS(319),
    [anon_sym_COLON] = ACTIONS(317),
    [anon_sym_COLON_COLON] = ACTIONS(319),
    [anon_sym_DOT] = ACTIONS(317),
    [anon_sym_LPAREN] = ACTIONS(319),
    [anon_sym_RPAREN] = ACTIONS(319),
    [anon_sym_LBRACK] = ACTIONS(319),
    [anon_sym_RBRACK] = ACTIONS(319),
    [anon_sym_LBRACE] = ACTIONS(319),
    [anon_sym_RBRACE] = ACTIONS(319),
    [sym_number] = ACTIONS(319),
    [anon_sym_true] = ACTIONS(317),
    [anon_sym_false] = ACTIONS(317),
    [anon_sym_DQUOTE] = ACTIONS(319),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(319),
    [anon_sym_BANG_EQ] = ACTIONS(319),
    [anon_sym_PLUS_EQ] = ACTIONS(319),
    [anon_sym_DASH_EQ] = ACTIONS(319),
    [anon_sym_EQ] = ACTIONS(319),
    [anon_sym_STAR_EQ] = ACTIONS(319),
    [anon_sym_SLASH_EQ] = ACTIONS(319),
    [anon_sym_GT2] = ACTIONS(319),
    [anon_sym_EQ_GT] = ACTIONS(319),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(319),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(319),
    [anon_sym_DOT_DOT] = ACTIONS(317),
    [anon_sym_LT_EQ] = ACTIONS(319),
    [anon_sym_GT_EQ] = ACTIONS(319),
    [anon_sym_PIPE_PIPE] = ACTIONS(319),
    [anon_sym_PIPE_EQ] = ACTIONS(319),
    [anon_sym_AMP_AMP] = ACTIONS(319),
    [anon_sym_AMP_EQ] = ACTIONS(319),
    [anon_sym_TILDE_EQ] = ACTIONS(319),
    [anon_sym_CARET_EQ] = ACTIONS(319),
    [anon_sym_STAR] = ACTIONS(317),
    [anon_sym_PLUS] = ACTIONS(317),
    [anon_sym_DASH] = ACTIONS(317),
    [anon_sym_SLASH] = ACTIONS(317),
    [anon_sym_PERCENT] = ACTIONS(319),
    [anon_sym_DOLLAR] = ACTIONS(319),
    [anon_sym_POUND] = ACTIONS(319),
    [anon_sym_AT] = ACTIONS(319),
    [anon_sym_CARET] = ACTIONS(317),
    [anon_sym_BQUOTE] = ACTIONS(319),
    [anon_sym_SQUOTE] = ACTIONS(319),
    [anon_sym_BANG] = ACTIONS(317),
    [anon_sym_TILDE] = ACTIONS(317),
    [anon_sym_PIPE] = ACTIONS(317),
    [anon_sym_AMP] = ACTIONS(317),
    [anon_sym_EQ2] = ACTIONS(317),
  },
  [41] = {
    [sym_identifier] = ACTIONS(321),
    [anon_sym_pub] = ACTIONS(321),
    [anon_sym_class] = ACTIONS(321),
    [anon_sym_extension] = ACTIONS(321),
    [anon_sym_for] = ACTIONS(321),
    [anon_sym_interface] = ACTIONS(321),
    [anon_sym_impl] = ACTIONS(321),
    [anon_sym_fn] = ACTIONS(321),
    [anon_sym_DASH_GT] = ACTIONS(323),
    [anon_sym_LT] = ACTIONS(321),
    [anon_sym_COMMA] = ACTIONS(323),
    [anon_sym_GT] = ACTIONS(321),
    [anon_sym_as] = ACTIONS(321),
    [anon_sym_break] = ACTIONS(321),
    [anon_sym_continue] = ACTIONS(321),
    [anon_sym_else] = ACTIONS(321),
    [anon_sym_enum] = ACTIONS(321),
    [anon_sym_if] = ACTIONS(321),
    [anon_sym_import] = ACTIONS(321),
    [anon_sym_in] = ACTIONS(321),
    [anon_sym_let] = ACTIONS(321),
    [anon_sym_loop] = ACTIONS(321),
    [anon_sym_match] = ACTIONS(321),
    [anon_sym_mut] = ACTIONS(321),
    [anon_sym_ref] = ACTIONS(321),
    [anon_sym_return] = ACTIONS(321),
    [anon_sym_self] = ACTIONS(321),
    [anon_sym_while] = ACTIONS(321),
    [anon_sym_is] = ACTIONS(321),
    [anon_sym_SEMI] = ACTIONS(323),
    [anon_sym_COLON] = ACTIONS(321),
    [anon_sym_COLON_COLON] = ACTIONS(323),
    [anon_sym_DOT] = ACTIONS(321),
    [anon_sym_LPAREN] = ACTIONS(323),
    [anon_sym_RPAREN] = ACTIONS(323),
    [anon_sym_LBRACK] = ACTIONS(323),
    [anon_sym_RBRACK] = ACTIONS(323),
    [anon_sym_LBRACE] = ACTIONS(323),
    [anon_sym_RBRACE] = ACTIONS(323),
    [sym_number] = ACTIONS(323),
    [anon_sym_true] = ACTIONS(321),
    [anon_sym_false] = ACTIONS(321),
    [anon_sym_DQUOTE] = ACTIONS(323),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(323),
    [anon_sym_BANG_EQ] = ACTIONS(323),
    [anon_sym_PLUS_EQ] = ACTIONS(323),
    [anon_sym_DASH_EQ] = ACTIONS(323),
    [anon_sym_EQ] = ACTIONS(323),
    [anon_sym_STAR_EQ] = ACTIONS(323),
    [anon_sym_SLASH_EQ] = ACTIONS(323),
    [anon_sym_GT2] = ACTIONS(323),
    [anon_sym_EQ_GT] = ACTIONS(323),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(323),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(323),
    [anon_sym_DOT_DOT] = ACTIONS(321),
    [anon_sym_LT_EQ] = ACTIONS(323),
    [anon_sym_GT_EQ] = ACTIONS(323),
    [anon_sym_PIPE_PIPE] = ACTIONS(323),
    [anon_sym_PIPE_EQ] = ACTIONS(323),
    [anon_sym_AMP_AMP] = ACTIONS(323),
    [anon_sym_AMP_EQ] = ACTIONS(323),
    [anon_sym_TILDE_EQ] = ACTIONS(323),
    [anon_sym_CARET_EQ] = ACTIONS(323),
    [anon_sym_STAR] = ACTIONS(321),
    [anon_sym_PLUS] = ACTIONS(321),
    [anon_sym_DASH] = ACTIONS(321),
    [anon_sym_SLASH] = ACTIONS(321),
    [anon_sym_PERCENT] = ACTIONS(323),
    [anon_sym_DOLLAR] = ACTIONS(323),
    [anon_sym_POUND] = ACTIONS(323),
    [anon_sym_AT] = ACTIONS(323),
    [anon_sym_CARET] = ACTIONS(321),
    [anon_sym_BQUOTE] = ACTIONS(323),
    [anon_sym_SQUOTE] = ACTIONS(323),
    [anon_sym_BANG] = ACTIONS(321),
    [anon_sym_TILDE] = ACTIONS(321),
    [anon_sym_PIPE] = ACTIONS(321),
    [anon_sym_AMP] = ACTIONS(321),
    [anon_sym_EQ2] = ACTIONS(321),
  },
  [42] = {
    [sym_identifier] = ACTIONS(325),
    [anon_sym_pub] = ACTIONS(325),
    [anon_sym_class] = ACTIONS(325),
    [anon_sym_extension] = ACTIONS(325),
    [anon_sym_for] = ACTIONS(325),
    [anon_sym_interface] = ACTIONS(325),
    [anon_sym_impl] = ACTIONS(325),
    [anon_sym_fn] = ACTIONS(325),
    [anon_sym_DASH_GT] = ACTIONS(327),
    [anon_sym_LT] = ACTIONS(325),
    [anon_sym_COMMA] = ACTIONS(327),
    [anon_sym_GT] = ACTIONS(325),
    [anon_sym_as] = ACTIONS(325),
    [anon_sym_break] = ACTIONS(325),
    [anon_sym_continue] = ACTIONS(325),
    [anon_sym_else] = ACTIONS(325),
    [anon_sym_enum] = ACTIONS(325),
    [anon_sym_if] = ACTIONS(325),
    [anon_sym_import] = ACTIONS(325),
    [anon_sym_in] = ACTIONS(325),
    [anon_sym_let] = ACTIONS(325),
    [anon_sym_loop] = ACTIONS(325),
    [anon_sym_match] = ACTIONS(325),
    [anon_sym_mut] = ACTIONS(325),
    [anon_sym_ref] = ACTIONS(325),
    [anon_sym_return] = ACTIONS(325),
    [anon_sym_self] = ACTIONS(325),
    [anon_sym_while] = ACTIONS(325),
    [anon_sym_is] = ACTIONS(325),
    [anon_sym_SEMI] = ACTIONS(327),
    [anon_sym_COLON] = ACTIONS(325),
    [anon_sym_COLON_COLON] = ACTIONS(327),
    [anon_sym_DOT] = ACTIONS(325),
    [anon_sym_LPAREN] = ACTIONS(327),
    [anon_sym_RPAREN] = ACTIONS(327),
    [anon_sym_LBRACK] = ACTIONS(327),
    [anon_sym_RBRACK] = ACTIONS(327),
    [anon_sym_LBRACE] = ACTIONS(327),
    [anon_sym_RBRACE] = ACTIONS(327),
    [sym_number] = ACTIONS(327),
    [anon_sym_true] = ACTIONS(325),
    [anon_sym_false] = ACTIONS(325),
    [anon_sym_DQUOTE] = ACTIONS(327),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(327),
    [anon_sym_BANG_EQ] = ACTIONS(327),
    [anon_sym_PLUS_EQ] = ACTIONS(327),
    [anon_sym_DASH_EQ] = ACTIONS(327),
    [anon_sym_EQ] = ACTIONS(327),
    [anon_sym_STAR_EQ] = ACTIONS(327),
    [anon_sym_SLASH_EQ] = ACTIONS(327),
    [anon_sym_GT2] = ACTIONS(327),
    [anon_sym_EQ_GT] = ACTIONS(327),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(327),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(327),
    [anon_sym_DOT_DOT] = ACTIONS(325),
    [anon_sym_LT_EQ] = ACTIONS(327),
    [anon_sym_GT_EQ] = ACTIONS(327),
    [anon_sym_PIPE_PIPE] = ACTIONS(327),
    [anon_sym_PIPE_EQ] = ACTIONS(327),
    [anon_sym_AMP_AMP] = ACTIONS(327),
    [anon_sym_AMP_EQ] = ACTIONS(327),
    [anon_sym_TILDE_EQ] = ACTIONS(327),
    [anon_sym_CARET_EQ] = ACTIONS(327),
    [anon_sym_STAR] = ACTIONS(325),
    [anon_sym_PLUS] = ACTIONS(325),
    [anon_sym_DASH] = ACTIONS(325),
    [anon_sym_SLASH] = ACTIONS(325),
    [anon_sym_PERCENT] = ACTIONS(327),
    [anon_sym_DOLLAR] = ACTIONS(327),
    [anon_sym_POUND] = ACTIONS(327),
    [anon_sym_AT] = ACTIONS(327),
    [anon_sym_CARET] = ACTIONS(325),
    [anon_sym_BQUOTE] = ACTIONS(327),
    [anon_sym_SQUOTE] = ACTIONS(327),
    [anon_sym_BANG] = ACTIONS(325),
    [anon_sym_TILDE] = ACTIONS(325),
    [anon_sym_PIPE] = ACTIONS(325),
    [anon_sym_AMP] = ACTIONS(325),
    [anon_sym_EQ2] = ACTIONS(325),
  },
  [43] = {
    [sym_identifier] = ACTIONS(329),
    [anon_sym_pub] = ACTIONS(329),
    [anon_sym_class] = ACTIONS(329),
    [anon_sym_extension] = ACTIONS(329),
    [anon_sym_for] = ACTIONS(329),
    [anon_sym_interface] = ACTIONS(329),
    [anon_sym_impl] = ACTIONS(329),
    [anon_sym_fn] = ACTIONS(329),
    [anon_sym_DASH_GT] = ACTIONS(331),
    [anon_sym_LT] = ACTIONS(329),
    [anon_sym_COMMA] = ACTIONS(331),
    [anon_sym_GT] = ACTIONS(329),
    [anon_sym_as] = ACTIONS(329),
    [anon_sym_break] = ACTIONS(329),
    [anon_sym_continue] = ACTIONS(329),
    [anon_sym_else] = ACTIONS(329),
    [anon_sym_enum] = ACTIONS(329),
    [anon_sym_if] = ACTIONS(329),
    [anon_sym_import] = ACTIONS(329),
    [anon_sym_in] = ACTIONS(329),
    [anon_sym_let] = ACTIONS(329),
    [anon_sym_loop] = ACTIONS(329),
    [anon_sym_match] = ACTIONS(329),
    [anon_sym_mut] = ACTIONS(329),
    [anon_sym_ref] = ACTIONS(329),
    [anon_sym_return] = ACTIONS(329),
    [anon_sym_self] = ACTIONS(329),
    [anon_sym_while] = ACTIONS(329),
    [anon_sym_is] = ACTIONS(329),
    [anon_sym_SEMI] = ACTIONS(331),
    [anon_sym_COLON] = ACTIONS(329),
    [anon_sym_COLON_COLON] = ACTIONS(331),
    [anon_sym_DOT] = ACTIONS(329),
    [anon_sym_LPAREN] = ACTIONS(331),
    [anon_sym_RPAREN] = ACTIONS(331),
    [anon_sym_LBRACK] = ACTIONS(331),
    [anon_sym_RBRACK] = ACTIONS(331),
    [anon_sym_LBRACE] = ACTIONS(331),
    [anon_sym_RBRACE] = ACTIONS(331),
    [sym_number] = ACTIONS(331),
    [anon_sym_true] = ACTIONS(329),
    [anon_sym_false] = ACTIONS(329),
    [anon_sym_DQUOTE] = ACTIONS(331),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(331),
    [anon_sym_BANG_EQ] = ACTIONS(331),
    [anon_sym_PLUS_EQ] = ACTIONS(331),
    [anon_sym_DASH_EQ] = ACTIONS(331),
    [anon_sym_EQ] = ACTIONS(331),
    [anon_sym_STAR_EQ] = ACTIONS(331),
    [anon_sym_SLASH_EQ] = ACTIONS(331),
    [anon_sym_GT2] = ACTIONS(331),
    [anon_sym_EQ_GT] = ACTIONS(331),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(331),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(331),
    [anon_sym_DOT_DOT] = ACTIONS(329),
    [anon_sym_LT_EQ] = ACTIONS(331),
    [anon_sym_GT_EQ] = ACTIONS(331),
    [anon_sym_PIPE_PIPE] = ACTIONS(331),
    [anon_sym_PIPE_EQ] = ACTIONS(331),
    [anon_sym_AMP_AMP] = ACTIONS(331),
    [anon_sym_AMP_EQ] = ACTIONS(331),
    [anon_sym_TILDE_EQ] = ACTIONS(331),
    [anon_sym_CARET_EQ] = ACTIONS(331),
    [anon_sym_STAR] = ACTIONS(329),
    [anon_sym_PLUS] = ACTIONS(329),
    [anon_sym_DASH] = ACTIONS(329),
    [anon_sym_SLASH] = ACTIONS(329),
    [anon_sym_PERCENT] = ACTIONS(331),
    [anon_sym_DOLLAR] = ACTIONS(331),
    [anon_sym_POUND] = ACTIONS(331),
    [anon_sym_AT] = ACTIONS(331),
    [anon_sym_CARET] = ACTIONS(329),
    [anon_sym_BQUOTE] = ACTIONS(331),
    [anon_sym_SQUOTE] = ACTIONS(331),
    [anon_sym_BANG] = ACTIONS(329),
    [anon_sym_TILDE] = ACTIONS(329),
    [anon_sym_PIPE] = ACTIONS(329),
    [anon_sym_AMP] = ACTIONS(329),
    [anon_sym_EQ2] = ACTIONS(329),
  },
  [44] = {
    [sym_identifier] = ACTIONS(333),
    [anon_sym_pub] = ACTIONS(333),
    [anon_sym_class] = ACTIONS(333),
    [anon_sym_extension] = ACTIONS(333),
    [anon_sym_for] = ACTIONS(333),
    [anon_sym_interface] = ACTIONS(333),
    [anon_sym_impl] = ACTIONS(333),
    [anon_sym_fn] = ACTIONS(333),
    [anon_sym_DASH_GT] = ACTIONS(335),
    [anon_sym_LT] = ACTIONS(333),
    [anon_sym_COMMA] = ACTIONS(335),
    [anon_sym_GT] = ACTIONS(333),
    [anon_sym_as] = ACTIONS(333),
    [anon_sym_break] = ACTIONS(333),
    [anon_sym_continue] = ACTIONS(333),
    [anon_sym_else] = ACTIONS(333),
    [anon_sym_enum] = ACTIONS(333),
    [anon_sym_if] = ACTIONS(333),
    [anon_sym_import] = ACTIONS(333),
    [anon_sym_in] = ACTIONS(333),
    [anon_sym_let] = ACTIONS(333),
    [anon_sym_loop] = ACTIONS(333),
    [anon_sym_match] = ACTIONS(333),
    [anon_sym_mut] = ACTIONS(333),
    [anon_sym_ref] = ACTIONS(333),
    [anon_sym_return] = ACTIONS(333),
    [anon_sym_self] = ACTIONS(333),
    [anon_sym_while] = ACTIONS(333),
    [anon_sym_is] = ACTIONS(333),
    [anon_sym_SEMI] = ACTIONS(335),
    [anon_sym_COLON] = ACTIONS(333),
    [anon_sym_COLON_COLON] = ACTIONS(335),
    [anon_sym_DOT] = ACTIONS(333),
    [anon_sym_LPAREN] = ACTIONS(335),
    [anon_sym_RPAREN] = ACTIONS(335),
    [anon_sym_LBRACK] = ACTIONS(335),
    [anon_sym_RBRACK] = ACTIONS(335),
    [anon_sym_LBRACE] = ACTIONS(335),
    [anon_sym_RBRACE] = ACTIONS(335),
    [sym_number] = ACTIONS(335),
    [anon_sym_true] = ACTIONS(333),
    [anon_sym_false] = ACTIONS(333),
    [anon_sym_DQUOTE] = ACTIONS(335),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(335),
    [anon_sym_BANG_EQ] = ACTIONS(335),
    [anon_sym_PLUS_EQ] = ACTIONS(335),
    [anon_sym_DASH_EQ] = ACTIONS(335),
    [anon_sym_EQ] = ACTIONS(335),
    [anon_sym_STAR_EQ] = ACTIONS(335),
    [anon_sym_SLASH_EQ] = ACTIONS(335),
    [anon_sym_GT2] = ACTIONS(335),
    [anon_sym_EQ_GT] = ACTIONS(335),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(335),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(335),
    [anon_sym_DOT_DOT] = ACTIONS(333),
    [anon_sym_LT_EQ] = ACTIONS(335),
    [anon_sym_GT_EQ] = ACTIONS(335),
    [anon_sym_PIPE_PIPE] = ACTIONS(335),
    [anon_sym_PIPE_EQ] = ACTIONS(335),
    [anon_sym_AMP_AMP] = ACTIONS(335),
    [anon_sym_AMP_EQ] = ACTIONS(335),
    [anon_sym_TILDE_EQ] = ACTIONS(335),
    [anon_sym_CARET_EQ] = ACTIONS(335),
    [anon_sym_STAR] = ACTIONS(333),
    [anon_sym_PLUS] = ACTIONS(333),
    [anon_sym_DASH] = ACTIONS(333),
    [anon_sym_SLASH] = ACTIONS(333),
    [anon_sym_PERCENT] = ACTIONS(335),
    [anon_sym_DOLLAR] = ACTIONS(335),
    [anon_sym_POUND] = ACTIONS(335),
    [anon_sym_AT] = ACTIONS(335),
    [anon_sym_CARET] = ACTIONS(333),
    [anon_sym_BQUOTE] = ACTIONS(335),
    [anon_sym_SQUOTE] = ACTIONS(335),
    [anon_sym_BANG] = ACTIONS(333),
    [anon_sym_TILDE] = ACTIONS(333),
    [anon_sym_PIPE] = ACTIONS(333),
    [anon_sym_AMP] = ACTIONS(333),
    [anon_sym_EQ2] = ACTIONS(333),
  },
  [45] = {
    [sym_identifier] = ACTIONS(337),
    [anon_sym_pub] = ACTIONS(337),
    [anon_sym_class] = ACTIONS(337),
    [anon_sym_extension] = ACTIONS(337),
    [anon_sym_for] = ACTIONS(337),
    [anon_sym_interface] = ACTIONS(337),
    [anon_sym_impl] = ACTIONS(337),
    [anon_sym_fn] = ACTIONS(337),
    [anon_sym_DASH_GT] = ACTIONS(339),
    [anon_sym_LT] = ACTIONS(337),
    [anon_sym_COMMA] = ACTIONS(339),
    [anon_sym_GT] = ACTIONS(337),
    [anon_sym_as] = ACTIONS(337),
    [anon_sym_break] = ACTIONS(337),
    [anon_sym_continue] = ACTIONS(337),
    [anon_sym_else] = ACTIONS(337),
    [anon_sym_enum] = ACTIONS(337),
    [anon_sym_if] = ACTIONS(337),
    [anon_sym_import] = ACTIONS(337),
    [anon_sym_in] = ACTIONS(337),
    [anon_sym_let] = ACTIONS(337),
    [anon_sym_loop] = ACTIONS(337),
    [anon_sym_match] = ACTIONS(337),
    [anon_sym_mut] = ACTIONS(337),
    [anon_sym_ref] = ACTIONS(337),
    [anon_sym_return] = ACTIONS(337),
    [anon_sym_self] = ACTIONS(337),
    [anon_sym_while] = ACTIONS(337),
    [anon_sym_is] = ACTIONS(337),
    [anon_sym_SEMI] = ACTIONS(339),
    [anon_sym_COLON] = ACTIONS(337),
    [anon_sym_COLON_COLON] = ACTIONS(339),
    [anon_sym_DOT] = ACTIONS(337),
    [anon_sym_LPAREN] = ACTIONS(339),
    [anon_sym_RPAREN] = ACTIONS(339),
    [anon_sym_LBRACK] = ACTIONS(339),
    [anon_sym_RBRACK] = ACTIONS(339),
    [anon_sym_LBRACE] = ACTIONS(339),
    [anon_sym_RBRACE] = ACTIONS(339),
    [sym_number] = ACTIONS(339),
    [anon_sym_true] = ACTIONS(337),
    [anon_sym_false] = ACTIONS(337),
    [anon_sym_DQUOTE] = ACTIONS(339),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(339),
    [anon_sym_BANG_EQ] = ACTIONS(339),
    [anon_sym_PLUS_EQ] = ACTIONS(339),
    [anon_sym_DASH_EQ] = ACTIONS(339),
    [anon_sym_EQ] = ACTIONS(339),
    [anon_sym_STAR_EQ] = ACTIONS(339),
    [anon_sym_SLASH_EQ] = ACTIONS(339),
    [anon_sym_GT2] = ACTIONS(339),
    [anon_sym_EQ_GT] = ACTIONS(339),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(339),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(339),
    [anon_sym_DOT_DOT] = ACTIONS(337),
    [anon_sym_LT_EQ] = ACTIONS(339),
    [anon_sym_GT_EQ] = ACTIONS(339),
    [anon_sym_PIPE_PIPE] = ACTIONS(339),
    [anon_sym_PIPE_EQ] = ACTIONS(339),
    [anon_sym_AMP_AMP] = ACTIONS(339),
    [anon_sym_AMP_EQ] = ACTIONS(339),
    [anon_sym_TILDE_EQ] = ACTIONS(339),
    [anon_sym_CARET_EQ] = ACTIONS(339),
    [anon_sym_STAR] = ACTIONS(337),
    [anon_sym_PLUS] = ACTIONS(337),
    [anon_sym_DASH] = ACTIONS(337),
    [anon_sym_SLASH] = ACTIONS(337),
    [anon_sym_PERCENT] = ACTIONS(339),
    [anon_sym_DOLLAR] = ACTIONS(339),
    [anon_sym_POUND] = ACTIONS(339),
    [anon_sym_AT] = ACTIONS(339),
    [anon_sym_CARET] = ACTIONS(337),
    [anon_sym_BQUOTE] = ACTIONS(339),
    [anon_sym_SQUOTE] = ACTIONS(339),
    [anon_sym_BANG] = ACTIONS(337),
    [anon_sym_TILDE] = ACTIONS(337),
    [anon_sym_PIPE] = ACTIONS(337),
    [anon_sym_AMP] = ACTIONS(337),
    [anon_sym_EQ2] = ACTIONS(337),
  },
  [46] = {
    [sym_identifier] = ACTIONS(341),
    [anon_sym_pub] = ACTIONS(341),
    [anon_sym_class] = ACTIONS(341),
    [anon_sym_extension] = ACTIONS(341),
    [anon_sym_for] = ACTIONS(341),
    [anon_sym_interface] = ACTIONS(341),
    [anon_sym_impl] = ACTIONS(341),
    [anon_sym_fn] = ACTIONS(341),
    [anon_sym_DASH_GT] = ACTIONS(343),
    [anon_sym_LT] = ACTIONS(341),
    [anon_sym_COMMA] = ACTIONS(343),
    [anon_sym_GT] = ACTIONS(341),
    [anon_sym_as] = ACTIONS(341),
    [anon_sym_break] = ACTIONS(341),
    [anon_sym_continue] = ACTIONS(341),
    [anon_sym_else] = ACTIONS(341),
    [anon_sym_enum] = ACTIONS(341),
    [anon_sym_if] = ACTIONS(341),
    [anon_sym_import] = ACTIONS(341),
    [anon_sym_in] = ACTIONS(341),
    [anon_sym_let] = ACTIONS(341),
    [anon_sym_loop] = ACTIONS(341),
    [anon_sym_match] = ACTIONS(341),
    [anon_sym_mut] = ACTIONS(341),
    [anon_sym_ref] = ACTIONS(341),
    [anon_sym_return] = ACTIONS(341),
    [anon_sym_self] = ACTIONS(341),
    [anon_sym_while] = ACTIONS(341),
    [anon_sym_is] = ACTIONS(341),
    [anon_sym_SEMI] = ACTIONS(343),
    [anon_sym_COLON] = ACTIONS(341),
    [anon_sym_COLON_COLON] = ACTIONS(343),
    [anon_sym_DOT] = ACTIONS(341),
    [anon_sym_LPAREN] = ACTIONS(343),
    [anon_sym_RPAREN] = ACTIONS(343),
    [anon_sym_LBRACK] = ACTIONS(343),
    [anon_sym_RBRACK] = ACTIONS(343),
    [anon_sym_LBRACE] = ACTIONS(343),
    [anon_sym_RBRACE] = ACTIONS(343),
    [sym_number] = ACTIONS(343),
    [anon_sym_true] = ACTIONS(341),
    [anon_sym_false] = ACTIONS(341),
    [anon_sym_DQUOTE] = ACTIONS(343),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(343),
    [anon_sym_BANG_EQ] = ACTIONS(343),
    [anon_sym_PLUS_EQ] = ACTIONS(343),
    [anon_sym_DASH_EQ] = ACTIONS(343),
    [anon_sym_EQ] = ACTIONS(343),
    [anon_sym_STAR_EQ] = ACTIONS(343),
    [anon_sym_SLASH_EQ] = ACTIONS(343),
    [anon_sym_GT2] = ACTIONS(343),
    [anon_sym_EQ_GT] = ACTIONS(343),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(343),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(343),
    [anon_sym_DOT_DOT] = ACTIONS(341),
    [anon_sym_LT_EQ] = ACTIONS(343),
    [anon_sym_GT_EQ] = ACTIONS(343),
    [anon_sym_PIPE_PIPE] = ACTIONS(343),
    [anon_sym_PIPE_EQ] = ACTIONS(343),
    [anon_sym_AMP_AMP] = ACTIONS(343),
    [anon_sym_AMP_EQ] = ACTIONS(343),
    [anon_sym_TILDE_EQ] = ACTIONS(343),
    [anon_sym_CARET_EQ] = ACTIONS(343),
    [anon_sym_STAR] = ACTIONS(341),
    [anon_sym_PLUS] = ACTIONS(341),
    [anon_sym_DASH] = ACTIONS(341),
    [anon_sym_SLASH] = ACTIONS(341),
    [anon_sym_PERCENT] = ACTIONS(343),
    [anon_sym_DOLLAR] = ACTIONS(343),
    [anon_sym_POUND] = ACTIONS(343),
    [anon_sym_AT] = ACTIONS(343),
    [anon_sym_CARET] = ACTIONS(341),
    [anon_sym_BQUOTE] = ACTIONS(343),
    [anon_sym_SQUOTE] = ACTIONS(343),
    [anon_sym_BANG] = ACTIONS(341),
    [anon_sym_TILDE] = ACTIONS(341),
    [anon_sym_PIPE] = ACTIONS(341),
    [anon_sym_AMP] = ACTIONS(341),
    [anon_sym_EQ2] = ACTIONS(341),
  },
  [47] = {
    [sym_identifier] = ACTIONS(345),
    [anon_sym_pub] = ACTIONS(345),
    [anon_sym_class] = ACTIONS(345),
    [anon_sym_extension] = ACTIONS(345),
    [anon_sym_for] = ACTIONS(345),
    [anon_sym_interface] = ACTIONS(345),
    [anon_sym_impl] = ACTIONS(345),
    [anon_sym_fn] = ACTIONS(345),
    [anon_sym_DASH_GT] = ACTIONS(347),
    [anon_sym_LT] = ACTIONS(345),
    [anon_sym_COMMA] = ACTIONS(347),
    [anon_sym_GT] = ACTIONS(345),
    [anon_sym_as] = ACTIONS(345),
    [anon_sym_break] = ACTIONS(345),
    [anon_sym_continue] = ACTIONS(345),
    [anon_sym_else] = ACTIONS(345),
    [anon_sym_enum] = ACTIONS(345),
    [anon_sym_if] = ACTIONS(345),
    [anon_sym_import] = ACTIONS(345),
    [anon_sym_in] = ACTIONS(345),
    [anon_sym_let] = ACTIONS(345),
    [anon_sym_loop] = ACTIONS(345),
    [anon_sym_match] = ACTIONS(345),
    [anon_sym_mut] = ACTIONS(345),
    [anon_sym_ref] = ACTIONS(345),
    [anon_sym_return] = ACTIONS(345),
    [anon_sym_self] = ACTIONS(345),
    [anon_sym_while] = ACTIONS(345),
    [anon_sym_is] = ACTIONS(345),
    [anon_sym_SEMI] = ACTIONS(347),
    [anon_sym_COLON] = ACTIONS(345),
    [anon_sym_COLON_COLON] = ACTIONS(347),
    [anon_sym_DOT] = ACTIONS(345),
    [anon_sym_LPAREN] = ACTIONS(347),
    [anon_sym_RPAREN] = ACTIONS(347),
    [anon_sym_LBRACK] = ACTIONS(347),
    [anon_sym_RBRACK] = ACTIONS(347),
    [anon_sym_LBRACE] = ACTIONS(347),
    [anon_sym_RBRACE] = ACTIONS(347),
    [sym_number] = ACTIONS(347),
    [anon_sym_true] = ACTIONS(345),
    [anon_sym_false] = ACTIONS(345),
    [anon_sym_DQUOTE] = ACTIONS(347),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(347),
    [anon_sym_BANG_EQ] = ACTIONS(347),
    [anon_sym_PLUS_EQ] = ACTIONS(347),
    [anon_sym_DASH_EQ] = ACTIONS(347),
    [anon_sym_EQ] = ACTIONS(347),
    [anon_sym_STAR_EQ] = ACTIONS(347),
    [anon_sym_SLASH_EQ] = ACTIONS(347),
    [anon_sym_GT2] = ACTIONS(347),
    [anon_sym_EQ_GT] = ACTIONS(347),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(347),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(347),
    [anon_sym_DOT_DOT] = ACTIONS(345),
    [anon_sym_LT_EQ] = ACTIONS(347),
    [anon_sym_GT_EQ] = ACTIONS(347),
    [anon_sym_PIPE_PIPE] = ACTIONS(347),
    [anon_sym_PIPE_EQ] = ACTIONS(347),
    [anon_sym_AMP_AMP] = ACTIONS(347),
    [anon_sym_AMP_EQ] = ACTIONS(347),
    [anon_sym_TILDE_EQ] = ACTIONS(347),
    [anon_sym_CARET_EQ] = ACTIONS(347),
    [anon_sym_STAR] = ACTIONS(345),
    [anon_sym_PLUS] = ACTIONS(345),
    [anon_sym_DASH] = ACTIONS(345),
    [anon_sym_SLASH] = ACTIONS(345),
    [anon_sym_PERCENT] = ACTIONS(347),
    [anon_sym_DOLLAR] = ACTIONS(347),
    [anon_sym_POUND] = ACTIONS(347),
    [anon_sym_AT] = ACTIONS(347),
    [anon_sym_CARET] = ACTIONS(345),
    [anon_sym_BQUOTE] = ACTIONS(347),
    [anon_sym_SQUOTE] = ACTIONS(347),
    [anon_sym_BANG] = ACTIONS(345),
    [anon_sym_TILDE] = ACTIONS(345),
    [anon_sym_PIPE] = ACTIONS(345),
    [anon_sym_AMP] = ACTIONS(345),
    [anon_sym_EQ2] = ACTIONS(345),
  },
  [48] = {
    [sym_identifier] = ACTIONS(349),
    [anon_sym_pub] = ACTIONS(349),
    [anon_sym_class] = ACTIONS(349),
    [anon_sym_extension] = ACTIONS(349),
    [anon_sym_for] = ACTIONS(349),
    [anon_sym_interface] = ACTIONS(349),
    [anon_sym_impl] = ACTIONS(349),
    [anon_sym_fn] = ACTIONS(349),
    [anon_sym_DASH_GT] = ACTIONS(351),
    [anon_sym_LT] = ACTIONS(349),
    [anon_sym_COMMA] = ACTIONS(351),
    [anon_sym_GT] = ACTIONS(349),
    [anon_sym_as] = ACTIONS(349),
    [anon_sym_break] = ACTIONS(349),
    [anon_sym_continue] = ACTIONS(349),
    [anon_sym_else] = ACTIONS(349),
    [anon_sym_enum] = ACTIONS(349),
    [anon_sym_if] = ACTIONS(349),
    [anon_sym_import] = ACTIONS(349),
    [anon_sym_in] = ACTIONS(349),
    [anon_sym_let] = ACTIONS(349),
    [anon_sym_loop] = ACTIONS(349),
    [anon_sym_match] = ACTIONS(349),
    [anon_sym_mut] = ACTIONS(349),
    [anon_sym_ref] = ACTIONS(349),
    [anon_sym_return] = ACTIONS(349),
    [anon_sym_self] = ACTIONS(349),
    [anon_sym_while] = ACTIONS(349),
    [anon_sym_is] = ACTIONS(349),
    [anon_sym_SEMI] = ACTIONS(351),
    [anon_sym_COLON] = ACTIONS(349),
    [anon_sym_COLON_COLON] = ACTIONS(351),
    [anon_sym_DOT] = ACTIONS(349),
    [anon_sym_LPAREN] = ACTIONS(351),
    [anon_sym_RPAREN] = ACTIONS(351),
    [anon_sym_LBRACK] = ACTIONS(351),
    [anon_sym_RBRACK] = ACTIONS(351),
    [anon_sym_LBRACE] = ACTIONS(351),
    [anon_sym_RBRACE] = ACTIONS(351),
    [sym_number] = ACTIONS(351),
    [anon_sym_true] = ACTIONS(349),
    [anon_sym_false] = ACTIONS(349),
    [anon_sym_DQUOTE] = ACTIONS(351),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(351),
    [anon_sym_BANG_EQ] = ACTIONS(351),
    [anon_sym_PLUS_EQ] = ACTIONS(351),
    [anon_sym_DASH_EQ] = ACTIONS(351),
    [anon_sym_EQ] = ACTIONS(351),
    [anon_sym_STAR_EQ] = ACTIONS(351),
    [anon_sym_SLASH_EQ] = ACTIONS(351),
    [anon_sym_GT2] = ACTIONS(351),
    [anon_sym_EQ_GT] = ACTIONS(351),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(351),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(351),
    [anon_sym_DOT_DOT] = ACTIONS(349),
    [anon_sym_LT_EQ] = ACTIONS(351),
    [anon_sym_GT_EQ] = ACTIONS(351),
    [anon_sym_PIPE_PIPE] = ACTIONS(351),
    [anon_sym_PIPE_EQ] = ACTIONS(351),
    [anon_sym_AMP_AMP] = ACTIONS(351),
    [anon_sym_AMP_EQ] = ACTIONS(351),
    [anon_sym_TILDE_EQ] = ACTIONS(351),
    [anon_sym_CARET_EQ] = ACTIONS(351),
    [anon_sym_STAR] = ACTIONS(349),
    [anon_sym_PLUS] = ACTIONS(349),
    [anon_sym_DASH] = ACTIONS(349),
    [anon_sym_SLASH] = ACTIONS(349),
    [anon_sym_PERCENT] = ACTIONS(351),
    [anon_sym_DOLLAR] = ACTIONS(351),
    [anon_sym_POUND] = ACTIONS(351),
    [anon_sym_AT] = ACTIONS(351),
    [anon_sym_CARET] = ACTIONS(349),
    [anon_sym_BQUOTE] = ACTIONS(351),
    [anon_sym_SQUOTE] = ACTIONS(351),
    [anon_sym_BANG] = ACTIONS(349),
    [anon_sym_TILDE] = ACTIONS(349),
    [anon_sym_PIPE] = ACTIONS(349),
    [anon_sym_AMP] = ACTIONS(349),
    [anon_sym_EQ2] = ACTIONS(349),
  },
  [49] = {
    [sym_identifier] = ACTIONS(353),
    [anon_sym_pub] = ACTIONS(353),
    [anon_sym_class] = ACTIONS(353),
    [anon_sym_extension] = ACTIONS(353),
    [anon_sym_for] = ACTIONS(353),
    [anon_sym_interface] = ACTIONS(353),
    [anon_sym_impl] = ACTIONS(353),
    [anon_sym_fn] = ACTIONS(353),
    [anon_sym_DASH_GT] = ACTIONS(355),
    [anon_sym_LT] = ACTIONS(353),
    [anon_sym_COMMA] = ACTIONS(355),
    [anon_sym_GT] = ACTIONS(353),
    [anon_sym_as] = ACTIONS(353),
    [anon_sym_break] = ACTIONS(353),
    [anon_sym_continue] = ACTIONS(353),
    [anon_sym_else] = ACTIONS(353),
    [anon_sym_enum] = ACTIONS(353),
    [anon_sym_if] = ACTIONS(353),
    [anon_sym_import] = ACTIONS(353),
    [anon_sym_in] = ACTIONS(353),
    [anon_sym_let] = ACTIONS(353),
    [anon_sym_loop] = ACTIONS(353),
    [anon_sym_match] = ACTIONS(353),
    [anon_sym_mut] = ACTIONS(353),
    [anon_sym_ref] = ACTIONS(353),
    [anon_sym_return] = ACTIONS(353),
    [anon_sym_self] = ACTIONS(353),
    [anon_sym_while] = ACTIONS(353),
    [anon_sym_is] = ACTIONS(353),
    [anon_sym_SEMI] = ACTIONS(355),
    [anon_sym_COLON] = ACTIONS(353),
    [anon_sym_COLON_COLON] = ACTIONS(355),
    [anon_sym_DOT] = ACTIONS(353),
    [anon_sym_LPAREN] = ACTIONS(355),
    [anon_sym_RPAREN] = ACTIONS(355),
    [anon_sym_LBRACK] = ACTIONS(355),
    [anon_sym_RBRACK] = ACTIONS(355),
    [anon_sym_LBRACE] = ACTIONS(355),
    [anon_sym_RBRACE] = ACTIONS(355),
    [sym_number] = ACTIONS(355),
    [anon_sym_true] = ACTIONS(353),
    [anon_sym_false] = ACTIONS(353),
    [anon_sym_DQUOTE] = ACTIONS(355),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(355),
    [anon_sym_BANG_EQ] = ACTIONS(355),
    [anon_sym_PLUS_EQ] = ACTIONS(355),
    [anon_sym_DASH_EQ] = ACTIONS(355),
    [anon_sym_EQ] = ACTIONS(355),
    [anon_sym_STAR_EQ] = ACTIONS(355),
    [anon_sym_SLASH_EQ] = ACTIONS(355),
    [anon_sym_GT2] = ACTIONS(355),
    [anon_sym_EQ_GT] = ACTIONS(355),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(355),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(355),
    [anon_sym_DOT_DOT] = ACTIONS(353),
    [anon_sym_LT_EQ] = ACTIONS(355),
    [anon_sym_GT_EQ] = ACTIONS(355),
    [anon_sym_PIPE_PIPE] = ACTIONS(355),
    [anon_sym_PIPE_EQ] = ACTIONS(355),
    [anon_sym_AMP_AMP] = ACTIONS(355),
    [anon_sym_AMP_EQ] = ACTIONS(355),
    [anon_sym_TILDE_EQ] = ACTIONS(355),
    [anon_sym_CARET_EQ] = ACTIONS(355),
    [anon_sym_STAR] = ACTIONS(353),
    [anon_sym_PLUS] = ACTIONS(353),
    [anon_sym_DASH] = ACTIONS(353),
    [anon_sym_SLASH] = ACTIONS(353),
    [anon_sym_PERCENT] = ACTIONS(355),
    [anon_sym_DOLLAR] = ACTIONS(355),
    [anon_sym_POUND] = ACTIONS(355),
    [anon_sym_AT] = ACTIONS(355),
    [anon_sym_CARET] = ACTIONS(353),
    [anon_sym_BQUOTE] = ACTIONS(355),
    [anon_sym_SQUOTE] = ACTIONS(355),
    [anon_sym_BANG] = ACTIONS(353),
    [anon_sym_TILDE] = ACTIONS(353),
    [anon_sym_PIPE] = ACTIONS(353),
    [anon_sym_AMP] = ACTIONS(353),
    [anon_sym_EQ2] = ACTIONS(353),
  },
  [50] = {
    [sym_identifier] = ACTIONS(357),
    [anon_sym_pub] = ACTIONS(357),
    [anon_sym_class] = ACTIONS(357),
    [anon_sym_extension] = ACTIONS(357),
    [anon_sym_for] = ACTIONS(357),
    [anon_sym_interface] = ACTIONS(357),
    [anon_sym_impl] = ACTIONS(357),
    [anon_sym_fn] = ACTIONS(357),
    [anon_sym_DASH_GT] = ACTIONS(359),
    [anon_sym_LT] = ACTIONS(357),
    [anon_sym_COMMA] = ACTIONS(359),
    [anon_sym_GT] = ACTIONS(357),
    [anon_sym_as] = ACTIONS(357),
    [anon_sym_break] = ACTIONS(357),
    [anon_sym_continue] = ACTIONS(357),
    [anon_sym_else] = ACTIONS(357),
    [anon_sym_enum] = ACTIONS(357),
    [anon_sym_if] = ACTIONS(357),
    [anon_sym_import] = ACTIONS(357),
    [anon_sym_in] = ACTIONS(357),
    [anon_sym_let] = ACTIONS(357),
    [anon_sym_loop] = ACTIONS(357),
    [anon_sym_match] = ACTIONS(357),
    [anon_sym_mut] = ACTIONS(357),
    [anon_sym_ref] = ACTIONS(357),
    [anon_sym_return] = ACTIONS(357),
    [anon_sym_self] = ACTIONS(357),
    [anon_sym_while] = ACTIONS(357),
    [anon_sym_is] = ACTIONS(357),
    [anon_sym_SEMI] = ACTIONS(359),
    [anon_sym_COLON] = ACTIONS(357),
    [anon_sym_COLON_COLON] = ACTIONS(359),
    [anon_sym_DOT] = ACTIONS(357),
    [anon_sym_LPAREN] = ACTIONS(359),
    [anon_sym_RPAREN] = ACTIONS(359),
    [anon_sym_LBRACK] = ACTIONS(359),
    [anon_sym_RBRACK] = ACTIONS(359),
    [anon_sym_LBRACE] = ACTIONS(359),
    [anon_sym_RBRACE] = ACTIONS(359),
    [sym_number] = ACTIONS(359),
    [anon_sym_true] = ACTIONS(357),
    [anon_sym_false] = ACTIONS(357),
    [anon_sym_DQUOTE] = ACTIONS(359),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(359),
    [anon_sym_BANG_EQ] = ACTIONS(359),
    [anon_sym_PLUS_EQ] = ACTIONS(359),
    [anon_sym_DASH_EQ] = ACTIONS(359),
    [anon_sym_EQ] = ACTIONS(359),
    [anon_sym_STAR_EQ] = ACTIONS(359),
    [anon_sym_SLASH_EQ] = ACTIONS(359),
    [anon_sym_GT2] = ACTIONS(359),
    [anon_sym_EQ_GT] = ACTIONS(359),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(359),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(359),
    [anon_sym_DOT_DOT] = ACTIONS(357),
    [anon_sym_LT_EQ] = ACTIONS(359),
    [anon_sym_GT_EQ] = ACTIONS(359),
    [anon_sym_PIPE_PIPE] = ACTIONS(359),
    [anon_sym_PIPE_EQ] = ACTIONS(359),
    [anon_sym_AMP_AMP] = ACTIONS(359),
    [anon_sym_AMP_EQ] = ACTIONS(359),
    [anon_sym_TILDE_EQ] = ACTIONS(359),
    [anon_sym_CARET_EQ] = ACTIONS(359),
    [anon_sym_STAR] = ACTIONS(357),
    [anon_sym_PLUS] = ACTIONS(357),
    [anon_sym_DASH] = ACTIONS(357),
    [anon_sym_SLASH] = ACTIONS(357),
    [anon_sym_PERCENT] = ACTIONS(359),
    [anon_sym_DOLLAR] = ACTIONS(359),
    [anon_sym_POUND] = ACTIONS(359),
    [anon_sym_AT] = ACTIONS(359),
    [anon_sym_CARET] = ACTIONS(357),
    [anon_sym_BQUOTE] = ACTIONS(359),
    [anon_sym_SQUOTE] = ACTIONS(359),
    [anon_sym_BANG] = ACTIONS(357),
    [anon_sym_TILDE] = ACTIONS(357),
    [anon_sym_PIPE] = ACTIONS(357),
    [anon_sym_AMP] = ACTIONS(357),
    [anon_sym_EQ2] = ACTIONS(357),
  },
  [51] = {
    [sym_identifier] = ACTIONS(361),
    [anon_sym_pub] = ACTIONS(361),
    [anon_sym_class] = ACTIONS(361),
    [anon_sym_extension] = ACTIONS(361),
    [anon_sym_for] = ACTIONS(361),
    [anon_sym_interface] = ACTIONS(361),
    [anon_sym_impl] = ACTIONS(361),
    [anon_sym_fn] = ACTIONS(361),
    [anon_sym_DASH_GT] = ACTIONS(363),
    [anon_sym_LT] = ACTIONS(361),
    [anon_sym_COMMA] = ACTIONS(363),
    [anon_sym_GT] = ACTIONS(361),
    [anon_sym_as] = ACTIONS(361),
    [anon_sym_break] = ACTIONS(361),
    [anon_sym_continue] = ACTIONS(361),
    [anon_sym_else] = ACTIONS(361),
    [anon_sym_enum] = ACTIONS(361),
    [anon_sym_if] = ACTIONS(361),
    [anon_sym_import] = ACTIONS(361),
    [anon_sym_in] = ACTIONS(361),
    [anon_sym_let] = ACTIONS(361),
    [anon_sym_loop] = ACTIONS(361),
    [anon_sym_match] = ACTIONS(361),
    [anon_sym_mut] = ACTIONS(361),
    [anon_sym_ref] = ACTIONS(361),
    [anon_sym_return] = ACTIONS(361),
    [anon_sym_self] = ACTIONS(361),
    [anon_sym_while] = ACTIONS(361),
    [anon_sym_is] = ACTIONS(361),
    [anon_sym_SEMI] = ACTIONS(363),
    [anon_sym_COLON] = ACTIONS(361),
    [anon_sym_COLON_COLON] = ACTIONS(363),
    [anon_sym_DOT] = ACTIONS(361),
    [anon_sym_LPAREN] = ACTIONS(363),
    [anon_sym_RPAREN] = ACTIONS(363),
    [anon_sym_LBRACK] = ACTIONS(363),
    [anon_sym_RBRACK] = ACTIONS(363),
    [anon_sym_LBRACE] = ACTIONS(363),
    [anon_sym_RBRACE] = ACTIONS(363),
    [sym_number] = ACTIONS(363),
    [anon_sym_true] = ACTIONS(361),
    [anon_sym_false] = ACTIONS(361),
    [anon_sym_DQUOTE] = ACTIONS(363),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(363),
    [anon_sym_BANG_EQ] = ACTIONS(363),
    [anon_sym_PLUS_EQ] = ACTIONS(363),
    [anon_sym_DASH_EQ] = ACTIONS(363),
    [anon_sym_EQ] = ACTIONS(363),
    [anon_sym_STAR_EQ] = ACTIONS(363),
    [anon_sym_SLASH_EQ] = ACTIONS(363),
    [anon_sym_GT2] = ACTIONS(363),
    [anon_sym_EQ_GT] = ACTIONS(363),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(363),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(363),
    [anon_sym_DOT_DOT] = ACTIONS(361),
    [anon_sym_LT_EQ] = ACTIONS(363),
    [anon_sym_GT_EQ] = ACTIONS(363),
    [anon_sym_PIPE_PIPE] = ACTIONS(363),
    [anon_sym_PIPE_EQ] = ACTIONS(363),
    [anon_sym_AMP_AMP] = ACTIONS(363),
    [anon_sym_AMP_EQ] = ACTIONS(363),
    [anon_sym_TILDE_EQ] = ACTIONS(363),
    [anon_sym_CARET_EQ] = ACTIONS(363),
    [anon_sym_STAR] = ACTIONS(361),
    [anon_sym_PLUS] = ACTIONS(361),
    [anon_sym_DASH] = ACTIONS(361),
    [anon_sym_SLASH] = ACTIONS(361),
    [anon_sym_PERCENT] = ACTIONS(363),
    [anon_sym_DOLLAR] = ACTIONS(363),
    [anon_sym_POUND] = ACTIONS(363),
    [anon_sym_AT] = ACTIONS(363),
    [anon_sym_CARET] = ACTIONS(361),
    [anon_sym_BQUOTE] = ACTIONS(363),
    [anon_sym_SQUOTE] = ACTIONS(363),
    [anon_sym_BANG] = ACTIONS(361),
    [anon_sym_TILDE] = ACTIONS(361),
    [anon_sym_PIPE] = ACTIONS(361),
    [anon_sym_AMP] = ACTIONS(361),
    [anon_sym_EQ2] = ACTIONS(361),
  },
  [52] = {
    [sym_identifier] = ACTIONS(365),
    [anon_sym_pub] = ACTIONS(365),
    [anon_sym_class] = ACTIONS(365),
    [anon_sym_extension] = ACTIONS(365),
    [anon_sym_for] = ACTIONS(365),
    [anon_sym_interface] = ACTIONS(365),
    [anon_sym_impl] = ACTIONS(365),
    [anon_sym_fn] = ACTIONS(365),
    [anon_sym_DASH_GT] = ACTIONS(367),
    [anon_sym_LT] = ACTIONS(365),
    [anon_sym_COMMA] = ACTIONS(367),
    [anon_sym_GT] = ACTIONS(365),
    [anon_sym_as] = ACTIONS(365),
    [anon_sym_break] = ACTIONS(365),
    [anon_sym_continue] = ACTIONS(365),
    [anon_sym_else] = ACTIONS(365),
    [anon_sym_enum] = ACTIONS(365),
    [anon_sym_if] = ACTIONS(365),
    [anon_sym_import] = ACTIONS(365),
    [anon_sym_in] = ACTIONS(365),
    [anon_sym_let] = ACTIONS(365),
    [anon_sym_loop] = ACTIONS(365),
    [anon_sym_match] = ACTIONS(365),
    [anon_sym_mut] = ACTIONS(365),
    [anon_sym_ref] = ACTIONS(365),
    [anon_sym_return] = ACTIONS(365),
    [anon_sym_self] = ACTIONS(365),
    [anon_sym_while] = ACTIONS(365),
    [anon_sym_is] = ACTIONS(365),
    [anon_sym_SEMI] = ACTIONS(367),
    [anon_sym_COLON] = ACTIONS(365),
    [anon_sym_COLON_COLON] = ACTIONS(367),
    [anon_sym_DOT] = ACTIONS(365),
    [anon_sym_LPAREN] = ACTIONS(367),
    [anon_sym_RPAREN] = ACTIONS(367),
    [anon_sym_LBRACK] = ACTIONS(367),
    [anon_sym_RBRACK] = ACTIONS(367),
    [anon_sym_LBRACE] = ACTIONS(367),
    [anon_sym_RBRACE] = ACTIONS(367),
    [sym_number] = ACTIONS(367),
    [anon_sym_true] = ACTIONS(365),
    [anon_sym_false] = ACTIONS(365),
    [anon_sym_DQUOTE] = ACTIONS(367),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(367),
    [anon_sym_BANG_EQ] = ACTIONS(367),
    [anon_sym_PLUS_EQ] = ACTIONS(367),
    [anon_sym_DASH_EQ] = ACTIONS(367),
    [anon_sym_EQ] = ACTIONS(367),
    [anon_sym_STAR_EQ] = ACTIONS(367),
    [anon_sym_SLASH_EQ] = ACTIONS(367),
    [anon_sym_GT2] = ACTIONS(367),
    [anon_sym_EQ_GT] = ACTIONS(367),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(367),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(367),
    [anon_sym_DOT_DOT] = ACTIONS(365),
    [anon_sym_LT_EQ] = ACTIONS(367),
    [anon_sym_GT_EQ] = ACTIONS(367),
    [anon_sym_PIPE_PIPE] = ACTIONS(367),
    [anon_sym_PIPE_EQ] = ACTIONS(367),
    [anon_sym_AMP_AMP] = ACTIONS(367),
    [anon_sym_AMP_EQ] = ACTIONS(367),
    [anon_sym_TILDE_EQ] = ACTIONS(367),
    [anon_sym_CARET_EQ] = ACTIONS(367),
    [anon_sym_STAR] = ACTIONS(365),
    [anon_sym_PLUS] = ACTIONS(365),
    [anon_sym_DASH] = ACTIONS(365),
    [anon_sym_SLASH] = ACTIONS(365),
    [anon_sym_PERCENT] = ACTIONS(367),
    [anon_sym_DOLLAR] = ACTIONS(367),
    [anon_sym_POUND] = ACTIONS(367),
    [anon_sym_AT] = ACTIONS(367),
    [anon_sym_CARET] = ACTIONS(365),
    [anon_sym_BQUOTE] = ACTIONS(367),
    [anon_sym_SQUOTE] = ACTIONS(367),
    [anon_sym_BANG] = ACTIONS(365),
    [anon_sym_TILDE] = ACTIONS(365),
    [anon_sym_PIPE] = ACTIONS(365),
    [anon_sym_AMP] = ACTIONS(365),
    [anon_sym_EQ2] = ACTIONS(365),
  },
  [53] = {
    [sym_identifier] = ACTIONS(369),
    [anon_sym_pub] = ACTIONS(369),
    [anon_sym_class] = ACTIONS(369),
    [anon_sym_extension] = ACTIONS(369),
    [anon_sym_for] = ACTIONS(369),
    [anon_sym_interface] = ACTIONS(369),
    [anon_sym_impl] = ACTIONS(369),
    [anon_sym_fn] = ACTIONS(369),
    [anon_sym_DASH_GT] = ACTIONS(371),
    [anon_sym_LT] = ACTIONS(369),
    [anon_sym_COMMA] = ACTIONS(371),
    [anon_sym_GT] = ACTIONS(369),
    [anon_sym_as] = ACTIONS(369),
    [anon_sym_break] = ACTIONS(369),
    [anon_sym_continue] = ACTIONS(369),
    [anon_sym_else] = ACTIONS(369),
    [anon_sym_enum] = ACTIONS(369),
    [anon_sym_if] = ACTIONS(369),
    [anon_sym_import] = ACTIONS(369),
    [anon_sym_in] = ACTIONS(369),
    [anon_sym_let] = ACTIONS(369),
    [anon_sym_loop] = ACTIONS(369),
    [anon_sym_match] = ACTIONS(369),
    [anon_sym_mut] = ACTIONS(369),
    [anon_sym_ref] = ACTIONS(369),
    [anon_sym_return] = ACTIONS(369),
    [anon_sym_self] = ACTIONS(369),
    [anon_sym_while] = ACTIONS(369),
    [anon_sym_is] = ACTIONS(369),
    [anon_sym_SEMI] = ACTIONS(371),
    [anon_sym_COLON] = ACTIONS(369),
    [anon_sym_COLON_COLON] = ACTIONS(371),
    [anon_sym_DOT] = ACTIONS(369),
    [anon_sym_LPAREN] = ACTIONS(371),
    [anon_sym_RPAREN] = ACTIONS(371),
    [anon_sym_LBRACK] = ACTIONS(371),
    [anon_sym_RBRACK] = ACTIONS(371),
    [anon_sym_LBRACE] = ACTIONS(371),
    [anon_sym_RBRACE] = ACTIONS(371),
    [sym_number] = ACTIONS(371),
    [anon_sym_true] = ACTIONS(369),
    [anon_sym_false] = ACTIONS(369),
    [anon_sym_DQUOTE] = ACTIONS(371),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(371),
    [anon_sym_BANG_EQ] = ACTIONS(371),
    [anon_sym_PLUS_EQ] = ACTIONS(371),
    [anon_sym_DASH_EQ] = ACTIONS(371),
    [anon_sym_EQ] = ACTIONS(371),
    [anon_sym_STAR_EQ] = ACTIONS(371),
    [anon_sym_SLASH_EQ] = ACTIONS(371),
    [anon_sym_GT2] = ACTIONS(371),
    [anon_sym_EQ_GT] = ACTIONS(371),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(371),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(371),
    [anon_sym_DOT_DOT] = ACTIONS(369),
    [anon_sym_LT_EQ] = ACTIONS(371),
    [anon_sym_GT_EQ] = ACTIONS(371),
    [anon_sym_PIPE_PIPE] = ACTIONS(371),
    [anon_sym_PIPE_EQ] = ACTIONS(371),
    [anon_sym_AMP_AMP] = ACTIONS(371),
    [anon_sym_AMP_EQ] = ACTIONS(371),
    [anon_sym_TILDE_EQ] = ACTIONS(371),
    [anon_sym_CARET_EQ] = ACTIONS(371),
    [anon_sym_STAR] = ACTIONS(369),
    [anon_sym_PLUS] = ACTIONS(369),
    [anon_sym_DASH] = ACTIONS(369),
    [anon_sym_SLASH] = ACTIONS(369),
    [anon_sym_PERCENT] = ACTIONS(371),
    [anon_sym_DOLLAR] = ACTIONS(371),
    [anon_sym_POUND] = ACTIONS(371),
    [anon_sym_AT] = ACTIONS(371),
    [anon_sym_CARET] = ACTIONS(369),
    [anon_sym_BQUOTE] = ACTIONS(371),
    [anon_sym_SQUOTE] = ACTIONS(371),
    [anon_sym_BANG] = ACTIONS(369),
    [anon_sym_TILDE] = ACTIONS(369),
    [anon_sym_PIPE] = ACTIONS(369),
    [anon_sym_AMP] = ACTIONS(369),
    [anon_sym_EQ2] = ACTIONS(369),
  },
  [54] = {
    [sym_identifier] = ACTIONS(373),
    [anon_sym_pub] = ACTIONS(373),
    [anon_sym_class] = ACTIONS(373),
    [anon_sym_extension] = ACTIONS(373),
    [anon_sym_for] = ACTIONS(373),
    [anon_sym_interface] = ACTIONS(373),
    [anon_sym_impl] = ACTIONS(373),
    [anon_sym_fn] = ACTIONS(373),
    [anon_sym_DASH_GT] = ACTIONS(375),
    [anon_sym_LT] = ACTIONS(373),
    [anon_sym_COMMA] = ACTIONS(375),
    [anon_sym_GT] = ACTIONS(373),
    [anon_sym_as] = ACTIONS(373),
    [anon_sym_break] = ACTIONS(373),
    [anon_sym_continue] = ACTIONS(373),
    [anon_sym_else] = ACTIONS(373),
    [anon_sym_enum] = ACTIONS(373),
    [anon_sym_if] = ACTIONS(373),
    [anon_sym_import] = ACTIONS(373),
    [anon_sym_in] = ACTIONS(373),
    [anon_sym_let] = ACTIONS(373),
    [anon_sym_loop] = ACTIONS(373),
    [anon_sym_match] = ACTIONS(373),
    [anon_sym_mut] = ACTIONS(373),
    [anon_sym_ref] = ACTIONS(373),
    [anon_sym_return] = ACTIONS(373),
    [anon_sym_self] = ACTIONS(373),
    [anon_sym_while] = ACTIONS(373),
    [anon_sym_is] = ACTIONS(373),
    [anon_sym_SEMI] = ACTIONS(375),
    [anon_sym_COLON] = ACTIONS(373),
    [anon_sym_COLON_COLON] = ACTIONS(375),
    [anon_sym_DOT] = ACTIONS(373),
    [anon_sym_LPAREN] = ACTIONS(375),
    [anon_sym_RPAREN] = ACTIONS(375),
    [anon_sym_LBRACK] = ACTIONS(375),
    [anon_sym_RBRACK] = ACTIONS(375),
    [anon_sym_LBRACE] = ACTIONS(375),
    [anon_sym_RBRACE] = ACTIONS(375),
    [sym_number] = ACTIONS(375),
    [anon_sym_true] = ACTIONS(373),
    [anon_sym_false] = ACTIONS(373),
    [anon_sym_DQUOTE] = ACTIONS(375),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(375),
    [anon_sym_BANG_EQ] = ACTIONS(375),
    [anon_sym_PLUS_EQ] = ACTIONS(375),
    [anon_sym_DASH_EQ] = ACTIONS(375),
    [anon_sym_EQ] = ACTIONS(375),
    [anon_sym_STAR_EQ] = ACTIONS(375),
    [anon_sym_SLASH_EQ] = ACTIONS(375),
    [anon_sym_GT2] = ACTIONS(375),
    [anon_sym_EQ_GT] = ACTIONS(375),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(375),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(375),
    [anon_sym_DOT_DOT] = ACTIONS(373),
    [anon_sym_LT_EQ] = ACTIONS(375),
    [anon_sym_GT_EQ] = ACTIONS(375),
    [anon_sym_PIPE_PIPE] = ACTIONS(375),
    [anon_sym_PIPE_EQ] = ACTIONS(375),
    [anon_sym_AMP_AMP] = ACTIONS(375),
    [anon_sym_AMP_EQ] = ACTIONS(375),
    [anon_sym_TILDE_EQ] = ACTIONS(375),
    [anon_sym_CARET_EQ] = ACTIONS(375),
    [anon_sym_STAR] = ACTIONS(373),
    [anon_sym_PLUS] = ACTIONS(373),
    [anon_sym_DASH] = ACTIONS(373),
    [anon_sym_SLASH] = ACTIONS(373),
    [anon_sym_PERCENT] = ACTIONS(375),
    [anon_sym_DOLLAR] = ACTIONS(375),
    [anon_sym_POUND] = ACTIONS(375),
    [anon_sym_AT] = ACTIONS(375),
    [anon_sym_CARET] = ACTIONS(373),
    [anon_sym_BQUOTE] = ACTIONS(375),
    [anon_sym_SQUOTE] = ACTIONS(375),
    [anon_sym_BANG] = ACTIONS(373),
    [anon_sym_TILDE] = ACTIONS(373),
    [anon_sym_PIPE] = ACTIONS(373),
    [anon_sym_AMP] = ACTIONS(373),
    [anon_sym_EQ2] = ACTIONS(373),
  },
  [55] = {
    [sym_identifier] = ACTIONS(377),
    [anon_sym_pub] = ACTIONS(377),
    [anon_sym_class] = ACTIONS(377),
    [anon_sym_extension] = ACTIONS(377),
    [anon_sym_for] = ACTIONS(377),
    [anon_sym_interface] = ACTIONS(377),
    [anon_sym_impl] = ACTIONS(377),
    [anon_sym_fn] = ACTIONS(377),
    [anon_sym_DASH_GT] = ACTIONS(379),
    [anon_sym_LT] = ACTIONS(377),
    [anon_sym_COMMA] = ACTIONS(379),
    [anon_sym_GT] = ACTIONS(377),
    [anon_sym_as] = ACTIONS(377),
    [anon_sym_break] = ACTIONS(377),
    [anon_sym_continue] = ACTIONS(377),
    [anon_sym_else] = ACTIONS(377),
    [anon_sym_enum] = ACTIONS(377),
    [anon_sym_if] = ACTIONS(377),
    [anon_sym_import] = ACTIONS(377),
    [anon_sym_in] = ACTIONS(377),
    [anon_sym_let] = ACTIONS(377),
    [anon_sym_loop] = ACTIONS(377),
    [anon_sym_match] = ACTIONS(377),
    [anon_sym_mut] = ACTIONS(377),
    [anon_sym_ref] = ACTIONS(377),
    [anon_sym_return] = ACTIONS(377),
    [anon_sym_self] = ACTIONS(377),
    [anon_sym_while] = ACTIONS(377),
    [anon_sym_is] = ACTIONS(377),
    [anon_sym_SEMI] = ACTIONS(379),
    [anon_sym_COLON] = ACTIONS(377),
    [anon_sym_COLON_COLON] = ACTIONS(379),
    [anon_sym_DOT] = ACTIONS(377),
    [anon_sym_LPAREN] = ACTIONS(379),
    [anon_sym_RPAREN] = ACTIONS(379),
    [anon_sym_LBRACK] = ACTIONS(379),
    [anon_sym_RBRACK] = ACTIONS(379),
    [anon_sym_LBRACE] = ACTIONS(379),
    [anon_sym_RBRACE] = ACTIONS(379),
    [sym_number] = ACTIONS(379),
    [anon_sym_true] = ACTIONS(377),
    [anon_sym_false] = ACTIONS(377),
    [anon_sym_DQUOTE] = ACTIONS(379),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(379),
    [anon_sym_BANG_EQ] = ACTIONS(379),
    [anon_sym_PLUS_EQ] = ACTIONS(379),
    [anon_sym_DASH_EQ] = ACTIONS(379),
    [anon_sym_EQ] = ACTIONS(379),
    [anon_sym_STAR_EQ] = ACTIONS(379),
    [anon_sym_SLASH_EQ] = ACTIONS(379),
    [anon_sym_GT2] = ACTIONS(379),
    [anon_sym_EQ_GT] = ACTIONS(379),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(379),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(379),
    [anon_sym_DOT_DOT] = ACTIONS(377),
    [anon_sym_LT_EQ] = ACTIONS(379),
    [anon_sym_GT_EQ] = ACTIONS(379),
    [anon_sym_PIPE_PIPE] = ACTIONS(379),
    [anon_sym_PIPE_EQ] = ACTIONS(379),
    [anon_sym_AMP_AMP] = ACTIONS(379),
    [anon_sym_AMP_EQ] = ACTIONS(379),
    [anon_sym_TILDE_EQ] = ACTIONS(379),
    [anon_sym_CARET_EQ] = ACTIONS(379),
    [anon_sym_STAR] = ACTIONS(377),
    [anon_sym_PLUS] = ACTIONS(377),
    [anon_sym_DASH] = ACTIONS(377),
    [anon_sym_SLASH] = ACTIONS(377),
    [anon_sym_PERCENT] = ACTIONS(379),
    [anon_sym_DOLLAR] = ACTIONS(379),
    [anon_sym_POUND] = ACTIONS(379),
    [anon_sym_AT] = ACTIONS(379),
    [anon_sym_CARET] = ACTIONS(377),
    [anon_sym_BQUOTE] = ACTIONS(379),
    [anon_sym_SQUOTE] = ACTIONS(379),
    [anon_sym_BANG] = ACTIONS(377),
    [anon_sym_TILDE] = ACTIONS(377),
    [anon_sym_PIPE] = ACTIONS(377),
    [anon_sym_AMP] = ACTIONS(377),
    [anon_sym_EQ2] = ACTIONS(377),
  },
  [56] = {
    [sym_identifier] = ACTIONS(381),
    [anon_sym_pub] = ACTIONS(381),
    [anon_sym_class] = ACTIONS(381),
    [anon_sym_extension] = ACTIONS(381),
    [anon_sym_for] = ACTIONS(381),
    [anon_sym_interface] = ACTIONS(381),
    [anon_sym_impl] = ACTIONS(381),
    [anon_sym_fn] = ACTIONS(381),
    [anon_sym_DASH_GT] = ACTIONS(383),
    [anon_sym_LT] = ACTIONS(381),
    [anon_sym_COMMA] = ACTIONS(383),
    [anon_sym_GT] = ACTIONS(381),
    [anon_sym_as] = ACTIONS(381),
    [anon_sym_break] = ACTIONS(381),
    [anon_sym_continue] = ACTIONS(381),
    [anon_sym_else] = ACTIONS(381),
    [anon_sym_enum] = ACTIONS(381),
    [anon_sym_if] = ACTIONS(381),
    [anon_sym_import] = ACTIONS(381),
    [anon_sym_in] = ACTIONS(381),
    [anon_sym_let] = ACTIONS(381),
    [anon_sym_loop] = ACTIONS(381),
    [anon_sym_match] = ACTIONS(381),
    [anon_sym_mut] = ACTIONS(381),
    [anon_sym_ref] = ACTIONS(381),
    [anon_sym_return] = ACTIONS(381),
    [anon_sym_self] = ACTIONS(381),
    [anon_sym_while] = ACTIONS(381),
    [anon_sym_is] = ACTIONS(381),
    [anon_sym_SEMI] = ACTIONS(383),
    [anon_sym_COLON] = ACTIONS(381),
    [anon_sym_COLON_COLON] = ACTIONS(383),
    [anon_sym_DOT] = ACTIONS(381),
    [anon_sym_LPAREN] = ACTIONS(383),
    [anon_sym_RPAREN] = ACTIONS(383),
    [anon_sym_LBRACK] = ACTIONS(383),
    [anon_sym_RBRACK] = ACTIONS(383),
    [anon_sym_LBRACE] = ACTIONS(383),
    [anon_sym_RBRACE] = ACTIONS(383),
    [sym_number] = ACTIONS(383),
    [anon_sym_true] = ACTIONS(381),
    [anon_sym_false] = ACTIONS(381),
    [anon_sym_DQUOTE] = ACTIONS(383),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(383),
    [anon_sym_BANG_EQ] = ACTIONS(383),
    [anon_sym_PLUS_EQ] = ACTIONS(383),
    [anon_sym_DASH_EQ] = ACTIONS(383),
    [anon_sym_EQ] = ACTIONS(383),
    [anon_sym_STAR_EQ] = ACTIONS(383),
    [anon_sym_SLASH_EQ] = ACTIONS(383),
    [anon_sym_GT2] = ACTIONS(383),
    [anon_sym_EQ_GT] = ACTIONS(383),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(383),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(383),
    [anon_sym_DOT_DOT] = ACTIONS(381),
    [anon_sym_LT_EQ] = ACTIONS(383),
    [anon_sym_GT_EQ] = ACTIONS(383),
    [anon_sym_PIPE_PIPE] = ACTIONS(383),
    [anon_sym_PIPE_EQ] = ACTIONS(383),
    [anon_sym_AMP_AMP] = ACTIONS(383),
    [anon_sym_AMP_EQ] = ACTIONS(383),
    [anon_sym_TILDE_EQ] = ACTIONS(383),
    [anon_sym_CARET_EQ] = ACTIONS(383),
    [anon_sym_STAR] = ACTIONS(381),
    [anon_sym_PLUS] = ACTIONS(381),
    [anon_sym_DASH] = ACTIONS(381),
    [anon_sym_SLASH] = ACTIONS(381),
    [anon_sym_PERCENT] = ACTIONS(383),
    [anon_sym_DOLLAR] = ACTIONS(383),
    [anon_sym_POUND] = ACTIONS(383),
    [anon_sym_AT] = ACTIONS(383),
    [anon_sym_CARET] = ACTIONS(381),
    [anon_sym_BQUOTE] = ACTIONS(383),
    [anon_sym_SQUOTE] = ACTIONS(383),
    [anon_sym_BANG] = ACTIONS(381),
    [anon_sym_TILDE] = ACTIONS(381),
    [anon_sym_PIPE] = ACTIONS(381),
    [anon_sym_AMP] = ACTIONS(381),
    [anon_sym_EQ2] = ACTIONS(381),
  },
  [57] = {
    [sym_identifier] = ACTIONS(385),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_RPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_RBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [anon_sym_RBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [58] = {
    [sym_identifier] = ACTIONS(387),
    [anon_sym_pub] = ACTIONS(387),
    [anon_sym_class] = ACTIONS(387),
    [anon_sym_extension] = ACTIONS(387),
    [anon_sym_for] = ACTIONS(387),
    [anon_sym_interface] = ACTIONS(387),
    [anon_sym_impl] = ACTIONS(387),
    [anon_sym_fn] = ACTIONS(387),
    [anon_sym_DASH_GT] = ACTIONS(389),
    [anon_sym_LT] = ACTIONS(387),
    [anon_sym_COMMA] = ACTIONS(389),
    [anon_sym_GT] = ACTIONS(387),
    [anon_sym_as] = ACTIONS(387),
    [anon_sym_break] = ACTIONS(387),
    [anon_sym_continue] = ACTIONS(387),
    [anon_sym_else] = ACTIONS(387),
    [anon_sym_enum] = ACTIONS(387),
    [anon_sym_if] = ACTIONS(387),
    [anon_sym_import] = ACTIONS(387),
    [anon_sym_in] = ACTIONS(387),
    [anon_sym_let] = ACTIONS(387),
    [anon_sym_loop] = ACTIONS(387),
    [anon_sym_match] = ACTIONS(387),
    [anon_sym_mut] = ACTIONS(387),
    [anon_sym_ref] = ACTIONS(387),
    [anon_sym_return] = ACTIONS(387),
    [anon_sym_self] = ACTIONS(387),
    [anon_sym_while] = ACTIONS(387),
    [anon_sym_is] = ACTIONS(387),
    [anon_sym_SEMI] = ACTIONS(389),
    [anon_sym_COLON] = ACTIONS(387),
    [anon_sym_COLON_COLON] = ACTIONS(389),
    [anon_sym_DOT] = ACTIONS(387),
    [anon_sym_LPAREN] = ACTIONS(389),
    [anon_sym_RPAREN] = ACTIONS(389),
    [anon_sym_LBRACK] = ACTIONS(389),
    [anon_sym_RBRACK] = ACTIONS(389),
    [anon_sym_LBRACE] = ACTIONS(389),
    [anon_sym_RBRACE] = ACTIONS(389),
    [sym_number] = ACTIONS(389),
    [anon_sym_true] = ACTIONS(387),
    [anon_sym_false] = ACTIONS(387),
    [anon_sym_DQUOTE] = ACTIONS(389),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(389),
    [anon_sym_BANG_EQ] = ACTIONS(389),
    [anon_sym_PLUS_EQ] = ACTIONS(389),
    [anon_sym_DASH_EQ] = ACTIONS(389),
    [anon_sym_EQ] = ACTIONS(389),
    [anon_sym_STAR_EQ] = ACTIONS(389),
    [anon_sym_SLASH_EQ] = ACTIONS(389),
    [anon_sym_GT2] = ACTIONS(389),
    [anon_sym_EQ_GT] = ACTIONS(389),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(389),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(389),
    [anon_sym_DOT_DOT] = ACTIONS(387),
    [anon_sym_LT_EQ] = ACTIONS(389),
    [anon_sym_GT_EQ] = ACTIONS(389),
    [anon_sym_PIPE_PIPE] = ACTIONS(389),
    [anon_sym_PIPE_EQ] = ACTIONS(389),
    [anon_sym_AMP_AMP] = ACTIONS(389),
    [anon_sym_AMP_EQ] = ACTIONS(389),
    [anon_sym_TILDE_EQ] = ACTIONS(389),
    [anon_sym_CARET_EQ] = ACTIONS(389),
    [anon_sym_STAR] = ACTIONS(387),
    [anon_sym_PLUS] = ACTIONS(387),
    [anon_sym_DASH] = ACTIONS(387),
    [anon_sym_SLASH] = ACTIONS(387),
    [anon_sym_PERCENT] = ACTIONS(389),
    [anon_sym_DOLLAR] = ACTIONS(389),
    [anon_sym_POUND] = ACTIONS(389),
    [anon_sym_AT] = ACTIONS(389),
    [anon_sym_CARET] = ACTIONS(387),
    [anon_sym_BQUOTE] = ACTIONS(389),
    [anon_sym_SQUOTE] = ACTIONS(389),
    [anon_sym_BANG] = ACTIONS(387),
    [anon_sym_TILDE] = ACTIONS(387),
    [anon_sym_PIPE] = ACTIONS(387),
    [anon_sym_AMP] = ACTIONS(387),
    [anon_sym_EQ2] = ACTIONS(387),
  },
  [59] = {
    [sym_identifier] = ACTIONS(391),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_RPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_RBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [anon_sym_RBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [60] = {
    [sym_identifier] = ACTIONS(393),
    [anon_sym_pub] = ACTIONS(393),
    [anon_sym_class] = ACTIONS(393),
    [anon_sym_extension] = ACTIONS(393),
    [anon_sym_for] = ACTIONS(393),
    [anon_sym_interface] = ACTIONS(393),
    [anon_sym_impl] = ACTIONS(393),
    [anon_sym_fn] = ACTIONS(393),
    [anon_sym_DASH_GT] = ACTIONS(395),
    [anon_sym_LT] = ACTIONS(393),
    [anon_sym_COMMA] = ACTIONS(395),
    [anon_sym_GT] = ACTIONS(393),
    [anon_sym_as] = ACTIONS(393),
    [anon_sym_break] = ACTIONS(393),
    [anon_sym_continue] = ACTIONS(393),
    [anon_sym_else] = ACTIONS(393),
    [anon_sym_enum] = ACTIONS(393),
    [anon_sym_if] = ACTIONS(393),
    [anon_sym_import] = ACTIONS(393),
    [anon_sym_in] = ACTIONS(393),
    [anon_sym_let] = ACTIONS(393),
    [anon_sym_loop] = ACTIONS(393),
    [anon_sym_match] = ACTIONS(393),
    [anon_sym_mut] = ACTIONS(393),
    [anon_sym_ref] = ACTIONS(393),
    [anon_sym_return] = ACTIONS(393),
    [anon_sym_self] = ACTIONS(393),
    [anon_sym_while] = ACTIONS(393),
    [anon_sym_is] = ACTIONS(393),
    [anon_sym_SEMI] = ACTIONS(395),
    [anon_sym_COLON] = ACTIONS(393),
    [anon_sym_COLON_COLON] = ACTIONS(395),
    [anon_sym_DOT] = ACTIONS(393),
    [anon_sym_LPAREN] = ACTIONS(395),
    [anon_sym_RPAREN] = ACTIONS(395),
    [anon_sym_LBRACK] = ACTIONS(395),
    [anon_sym_RBRACK] = ACTIONS(395),
    [anon_sym_LBRACE] = ACTIONS(395),
    [anon_sym_RBRACE] = ACTIONS(395),
    [sym_number] = ACTIONS(395),
    [anon_sym_true] = ACTIONS(393),
    [anon_sym_false] = ACTIONS(393),
    [anon_sym_DQUOTE] = ACTIONS(395),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(395),
    [anon_sym_BANG_EQ] = ACTIONS(395),
    [anon_sym_PLUS_EQ] = ACTIONS(395),
    [anon_sym_DASH_EQ] = ACTIONS(395),
    [anon_sym_EQ] = ACTIONS(395),
    [anon_sym_STAR_EQ] = ACTIONS(395),
    [anon_sym_SLASH_EQ] = ACTIONS(395),
    [anon_sym_GT2] = ACTIONS(395),
    [anon_sym_EQ_GT] = ACTIONS(395),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(395),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(395),
    [anon_sym_DOT_DOT] = ACTIONS(393),
    [anon_sym_LT_EQ] = ACTIONS(395),
    [anon_sym_GT_EQ] = ACTIONS(395),
    [anon_sym_PIPE_PIPE] = ACTIONS(395),
    [anon_sym_PIPE_EQ] = ACTIONS(395),
    [anon_sym_AMP_AMP] = ACTIONS(395),
    [anon_sym_AMP_EQ] = ACTIONS(395),
    [anon_sym_TILDE_EQ] = ACTIONS(395),
    [anon_sym_CARET_EQ] = ACTIONS(395),
    [anon_sym_STAR] = ACTIONS(393),
    [anon_sym_PLUS] = ACTIONS(393),
    [anon_sym_DASH] = ACTIONS(393),
    [anon_sym_SLASH] = ACTIONS(393),
    [anon_sym_PERCENT] = ACTIONS(395),
    [anon_sym_DOLLAR] = ACTIONS(395),
    [anon_sym_POUND] = ACTIONS(395),
    [anon_sym_AT] = ACTIONS(395),
    [anon_sym_CARET] = ACTIONS(393),
    [anon_sym_BQUOTE] = ACTIONS(395),
    [anon_sym_SQUOTE] = ACTIONS(395),
    [anon_sym_BANG] = ACTIONS(393),
    [anon_sym_TILDE] = ACTIONS(393),
    [anon_sym_PIPE] = ACTIONS(393),
    [anon_sym_AMP] = ACTIONS(393),
    [anon_sym_EQ2] = ACTIONS(393),
  },
  [61] = {
    [sym_identifier] = ACTIONS(397),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_RPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_RBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [anon_sym_RBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [62] = {
    [ts_builtin_sym_end] = ACTIONS(237),
    [sym_identifier] = ACTIONS(235),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [aux_sym_field_token1] = ACTIONS(399),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [63] = {
    [ts_builtin_sym_end] = ACTIONS(249),
    [sym_identifier] = ACTIONS(247),
    [anon_sym_pub] = ACTIONS(247),
    [anon_sym_class] = ACTIONS(247),
    [anon_sym_extension] = ACTIONS(247),
    [anon_sym_for] = ACTIONS(247),
    [anon_sym_interface] = ACTIONS(247),
    [anon_sym_impl] = ACTIONS(247),
    [anon_sym_fn] = ACTIONS(247),
    [anon_sym_DASH_GT] = ACTIONS(249),
    [anon_sym_LT] = ACTIONS(247),
    [anon_sym_COMMA] = ACTIONS(249),
    [anon_sym_GT] = ACTIONS(247),
    [anon_sym_as] = ACTIONS(247),
    [anon_sym_break] = ACTIONS(247),
    [anon_sym_continue] = ACTIONS(247),
    [anon_sym_else] = ACTIONS(247),
    [anon_sym_enum] = ACTIONS(247),
    [anon_sym_if] = ACTIONS(247),
    [anon_sym_import] = ACTIONS(247),
    [anon_sym_in] = ACTIONS(247),
    [anon_sym_let] = ACTIONS(247),
    [anon_sym_loop] = ACTIONS(247),
    [anon_sym_match] = ACTIONS(247),
    [anon_sym_mut] = ACTIONS(247),
    [anon_sym_ref] = ACTIONS(247),
    [anon_sym_return] = ACTIONS(247),
    [anon_sym_self] = ACTIONS(247),
    [anon_sym_while] = ACTIONS(247),
    [anon_sym_is] = ACTIONS(247),
    [anon_sym_SEMI] = ACTIONS(249),
    [anon_sym_COLON] = ACTIONS(247),
    [anon_sym_COLON_COLON] = ACTIONS(249),
    [anon_sym_DOT] = ACTIONS(247),
    [anon_sym_LPAREN] = ACTIONS(249),
    [anon_sym_LBRACK] = ACTIONS(249),
    [anon_sym_LBRACE] = ACTIONS(249),
    [sym_number] = ACTIONS(249),
    [anon_sym_true] = ACTIONS(247),
    [anon_sym_false] = ACTIONS(247),
    [anon_sym_DQUOTE] = ACTIONS(249),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(249),
    [anon_sym_BANG_EQ] = ACTIONS(249),
    [anon_sym_PLUS_EQ] = ACTIONS(249),
    [anon_sym_DASH_EQ] = ACTIONS(249),
    [anon_sym_EQ] = ACTIONS(249),
    [anon_sym_STAR_EQ] = ACTIONS(249),
    [anon_sym_SLASH_EQ] = ACTIONS(249),
    [anon_sym_GT2] = ACTIONS(249),
    [anon_sym_EQ_GT] = ACTIONS(249),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(249),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(249),
    [anon_sym_DOT_DOT] = ACTIONS(247),
    [anon_sym_LT_EQ] = ACTIONS(249),
    [anon_sym_GT_EQ] = ACTIONS(249),
    [anon_sym_PIPE_PIPE] = ACTIONS(249),
    [anon_sym_PIPE_EQ] = ACTIONS(249),
    [anon_sym_AMP_AMP] = ACTIONS(249),
    [anon_sym_AMP_EQ] = ACTIONS(249),
    [anon_sym_TILDE_EQ] = ACTIONS(249),
    [anon_sym_CARET_EQ] = ACTIONS(249),
    [anon_sym_STAR] = ACTIONS(247),
    [anon_sym_PLUS] = ACTIONS(247),
    [anon_sym_DASH] = ACTIONS(247),
    [anon_sym_SLASH] = ACTIONS(247),
    [anon_sym_PERCENT] = ACTIONS(249),
    [anon_sym_DOLLAR] = ACTIONS(249),
    [anon_sym_POUND] = ACTIONS(249),
    [anon_sym_AT] = ACTIONS(249),
    [anon_sym_CARET] = ACTIONS(247),
    [anon_sym_BQUOTE] = ACTIONS(249),
    [anon_sym_SQUOTE] = ACTIONS(249),
    [anon_sym_BANG] = ACTIONS(247),
    [anon_sym_TILDE] = ACTIONS(247),
    [anon_sym_PIPE] = ACTIONS(247),
    [anon_sym_AMP] = ACTIONS(247),
    [anon_sym_EQ2] = ACTIONS(247),
  },
  [64] = {
    [ts_builtin_sym_end] = ACTIONS(261),
    [sym_identifier] = ACTIONS(259),
    [anon_sym_pub] = ACTIONS(259),
    [anon_sym_class] = ACTIONS(259),
    [anon_sym_extension] = ACTIONS(259),
    [anon_sym_for] = ACTIONS(259),
    [anon_sym_interface] = ACTIONS(259),
    [anon_sym_impl] = ACTIONS(259),
    [anon_sym_fn] = ACTIONS(259),
    [anon_sym_DASH_GT] = ACTIONS(261),
    [anon_sym_LT] = ACTIONS(259),
    [anon_sym_COMMA] = ACTIONS(261),
    [anon_sym_GT] = ACTIONS(259),
    [anon_sym_as] = ACTIONS(259),
    [anon_sym_break] = ACTIONS(259),
    [anon_sym_continue] = ACTIONS(259),
    [anon_sym_else] = ACTIONS(259),
    [anon_sym_enum] = ACTIONS(259),
    [anon_sym_if] = ACTIONS(259),
    [anon_sym_import] = ACTIONS(259),
    [anon_sym_in] = ACTIONS(259),
    [anon_sym_let] = ACTIONS(259),
    [anon_sym_loop] = ACTIONS(259),
    [anon_sym_match] = ACTIONS(259),
    [anon_sym_mut] = ACTIONS(259),
    [anon_sym_ref] = ACTIONS(259),
    [anon_sym_return] = ACTIONS(259),
    [anon_sym_self] = ACTIONS(259),
    [anon_sym_while] = ACTIONS(259),
    [anon_sym_is] = ACTIONS(259),
    [anon_sym_SEMI] = ACTIONS(261),
    [anon_sym_COLON] = ACTIONS(259),
    [anon_sym_COLON_COLON] = ACTIONS(261),
    [anon_sym_DOT] = ACTIONS(259),
    [anon_sym_LPAREN] = ACTIONS(261),
    [anon_sym_LBRACK] = ACTIONS(261),
    [anon_sym_LBRACE] = ACTIONS(261),
    [sym_number] = ACTIONS(261),
    [anon_sym_true] = ACTIONS(259),
    [anon_sym_false] = ACTIONS(259),
    [anon_sym_DQUOTE] = ACTIONS(261),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(261),
    [anon_sym_BANG_EQ] = ACTIONS(261),
    [anon_sym_PLUS_EQ] = ACTIONS(261),
    [anon_sym_DASH_EQ] = ACTIONS(261),
    [anon_sym_EQ] = ACTIONS(261),
    [anon_sym_STAR_EQ] = ACTIONS(261),
    [anon_sym_SLASH_EQ] = ACTIONS(261),
    [anon_sym_GT2] = ACTIONS(261),
    [anon_sym_EQ_GT] = ACTIONS(261),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(261),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(261),
    [anon_sym_DOT_DOT] = ACTIONS(259),
    [anon_sym_LT_EQ] = ACTIONS(261),
    [anon_sym_GT_EQ] = ACTIONS(261),
    [anon_sym_PIPE_PIPE] = ACTIONS(261),
    [anon_sym_PIPE_EQ] = ACTIONS(261),
    [anon_sym_AMP_AMP] = ACTIONS(261),
    [anon_sym_AMP_EQ] = ACTIONS(261),
    [anon_sym_TILDE_EQ] = ACTIONS(261),
    [anon_sym_CARET_EQ] = ACTIONS(261),
    [anon_sym_STAR] = ACTIONS(259),
    [anon_sym_PLUS] = ACTIONS(259),
    [anon_sym_DASH] = ACTIONS(259),
    [anon_sym_SLASH] = ACTIONS(259),
    [anon_sym_PERCENT] = ACTIONS(261),
    [anon_sym_DOLLAR] = ACTIONS(261),
    [anon_sym_POUND] = ACTIONS(261),
    [anon_sym_AT] = ACTIONS(261),
    [anon_sym_CARET] = ACTIONS(259),
    [anon_sym_BQUOTE] = ACTIONS(261),
    [anon_sym_SQUOTE] = ACTIONS(261),
    [anon_sym_BANG] = ACTIONS(259),
    [anon_sym_TILDE] = ACTIONS(259),
    [anon_sym_PIPE] = ACTIONS(259),
    [anon_sym_AMP] = ACTIONS(259),
    [anon_sym_EQ2] = ACTIONS(259),
  },
  [65] = {
    [ts_builtin_sym_end] = ACTIONS(319),
    [sym_identifier] = ACTIONS(317),
    [anon_sym_pub] = ACTIONS(317),
    [anon_sym_class] = ACTIONS(317),
    [anon_sym_extension] = ACTIONS(317),
    [anon_sym_for] = ACTIONS(317),
    [anon_sym_interface] = ACTIONS(317),
    [anon_sym_impl] = ACTIONS(317),
    [anon_sym_fn] = ACTIONS(317),
    [anon_sym_DASH_GT] = ACTIONS(319),
    [anon_sym_LT] = ACTIONS(317),
    [anon_sym_COMMA] = ACTIONS(319),
    [anon_sym_GT] = ACTIONS(317),
    [anon_sym_as] = ACTIONS(317),
    [anon_sym_break] = ACTIONS(317),
    [anon_sym_continue] = ACTIONS(317),
    [anon_sym_else] = ACTIONS(317),
    [anon_sym_enum] = ACTIONS(317),
    [anon_sym_if] = ACTIONS(317),
    [anon_sym_import] = ACTIONS(317),
    [anon_sym_in] = ACTIONS(317),
    [anon_sym_let] = ACTIONS(317),
    [anon_sym_loop] = ACTIONS(317),
    [anon_sym_match] = ACTIONS(317),
    [anon_sym_mut] = ACTIONS(317),
    [anon_sym_ref] = ACTIONS(317),
    [anon_sym_return] = ACTIONS(317),
    [anon_sym_self] = ACTIONS(317),
    [anon_sym_while] = ACTIONS(317),
    [anon_sym_is] = ACTIONS(317),
    [anon_sym_SEMI] = ACTIONS(319),
    [anon_sym_COLON] = ACTIONS(317),
    [anon_sym_COLON_COLON] = ACTIONS(319),
    [anon_sym_DOT] = ACTIONS(317),
    [anon_sym_LPAREN] = ACTIONS(319),
    [anon_sym_LBRACK] = ACTIONS(319),
    [anon_sym_LBRACE] = ACTIONS(319),
    [sym_number] = ACTIONS(319),
    [anon_sym_true] = ACTIONS(317),
    [anon_sym_false] = ACTIONS(317),
    [anon_sym_DQUOTE] = ACTIONS(319),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(319),
    [anon_sym_BANG_EQ] = ACTIONS(319),
    [anon_sym_PLUS_EQ] = ACTIONS(319),
    [anon_sym_DASH_EQ] = ACTIONS(319),
    [anon_sym_EQ] = ACTIONS(319),
    [anon_sym_STAR_EQ] = ACTIONS(319),
    [anon_sym_SLASH_EQ] = ACTIONS(319),
    [anon_sym_GT2] = ACTIONS(319),
    [anon_sym_EQ_GT] = ACTIONS(319),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(319),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(319),
    [anon_sym_DOT_DOT] = ACTIONS(317),
    [anon_sym_LT_EQ] = ACTIONS(319),
    [anon_sym_GT_EQ] = ACTIONS(319),
    [anon_sym_PIPE_PIPE] = ACTIONS(319),
    [anon_sym_PIPE_EQ] = ACTIONS(319),
    [anon_sym_AMP_AMP] = ACTIONS(319),
    [anon_sym_AMP_EQ] = ACTIONS(319),
    [anon_sym_TILDE_EQ] = ACTIONS(319),
    [anon_sym_CARET_EQ] = ACTIONS(319),
    [anon_sym_STAR] = ACTIONS(317),
    [anon_sym_PLUS] = ACTIONS(317),
    [anon_sym_DASH] = ACTIONS(317),
    [anon_sym_SLASH] = ACTIONS(317),
    [anon_sym_PERCENT] = ACTIONS(319),
    [anon_sym_DOLLAR] = ACTIONS(319),
    [anon_sym_POUND] = ACTIONS(319),
    [anon_sym_AT] = ACTIONS(319),
    [anon_sym_CARET] = ACTIONS(317),
    [anon_sym_BQUOTE] = ACTIONS(319),
    [anon_sym_SQUOTE] = ACTIONS(319),
    [anon_sym_BANG] = ACTIONS(317),
    [anon_sym_TILDE] = ACTIONS(317),
    [anon_sym_PIPE] = ACTIONS(317),
    [anon_sym_AMP] = ACTIONS(317),
    [anon_sym_EQ2] = ACTIONS(317),
  },
  [66] = {
    [ts_builtin_sym_end] = ACTIONS(331),
    [sym_identifier] = ACTIONS(329),
    [anon_sym_pub] = ACTIONS(329),
    [anon_sym_class] = ACTIONS(329),
    [anon_sym_extension] = ACTIONS(329),
    [anon_sym_for] = ACTIONS(329),
    [anon_sym_interface] = ACTIONS(329),
    [anon_sym_impl] = ACTIONS(329),
    [anon_sym_fn] = ACTIONS(329),
    [anon_sym_DASH_GT] = ACTIONS(331),
    [anon_sym_LT] = ACTIONS(329),
    [anon_sym_COMMA] = ACTIONS(331),
    [anon_sym_GT] = ACTIONS(329),
    [anon_sym_as] = ACTIONS(329),
    [anon_sym_break] = ACTIONS(329),
    [anon_sym_continue] = ACTIONS(329),
    [anon_sym_else] = ACTIONS(329),
    [anon_sym_enum] = ACTIONS(329),
    [anon_sym_if] = ACTIONS(329),
    [anon_sym_import] = ACTIONS(329),
    [anon_sym_in] = ACTIONS(329),
    [anon_sym_let] = ACTIONS(329),
    [anon_sym_loop] = ACTIONS(329),
    [anon_sym_match] = ACTIONS(329),
    [anon_sym_mut] = ACTIONS(329),
    [anon_sym_ref] = ACTIONS(329),
    [anon_sym_return] = ACTIONS(329),
    [anon_sym_self] = ACTIONS(329),
    [anon_sym_while] = ACTIONS(329),
    [anon_sym_is] = ACTIONS(329),
    [anon_sym_SEMI] = ACTIONS(331),
    [anon_sym_COLON] = ACTIONS(329),
    [anon_sym_COLON_COLON] = ACTIONS(331),
    [anon_sym_DOT] = ACTIONS(329),
    [anon_sym_LPAREN] = ACTIONS(331),
    [anon_sym_LBRACK] = ACTIONS(331),
    [anon_sym_LBRACE] = ACTIONS(331),
    [sym_number] = ACTIONS(331),
    [anon_sym_true] = ACTIONS(329),
    [anon_sym_false] = ACTIONS(329),
    [anon_sym_DQUOTE] = ACTIONS(331),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(331),
    [anon_sym_BANG_EQ] = ACTIONS(331),
    [anon_sym_PLUS_EQ] = ACTIONS(331),
    [anon_sym_DASH_EQ] = ACTIONS(331),
    [anon_sym_EQ] = ACTIONS(331),
    [anon_sym_STAR_EQ] = ACTIONS(331),
    [anon_sym_SLASH_EQ] = ACTIONS(331),
    [anon_sym_GT2] = ACTIONS(331),
    [anon_sym_EQ_GT] = ACTIONS(331),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(331),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(331),
    [anon_sym_DOT_DOT] = ACTIONS(329),
    [anon_sym_LT_EQ] = ACTIONS(331),
    [anon_sym_GT_EQ] = ACTIONS(331),
    [anon_sym_PIPE_PIPE] = ACTIONS(331),
    [anon_sym_PIPE_EQ] = ACTIONS(331),
    [anon_sym_AMP_AMP] = ACTIONS(331),
    [anon_sym_AMP_EQ] = ACTIONS(331),
    [anon_sym_TILDE_EQ] = ACTIONS(331),
    [anon_sym_CARET_EQ] = ACTIONS(331),
    [anon_sym_STAR] = ACTIONS(329),
    [anon_sym_PLUS] = ACTIONS(329),
    [anon_sym_DASH] = ACTIONS(329),
    [anon_sym_SLASH] = ACTIONS(329),
    [anon_sym_PERCENT] = ACTIONS(331),
    [anon_sym_DOLLAR] = ACTIONS(331),
    [anon_sym_POUND] = ACTIONS(331),
    [anon_sym_AT] = ACTIONS(331),
    [anon_sym_CARET] = ACTIONS(329),
    [anon_sym_BQUOTE] = ACTIONS(331),
    [anon_sym_SQUOTE] = ACTIONS(331),
    [anon_sym_BANG] = ACTIONS(329),
    [anon_sym_TILDE] = ACTIONS(329),
    [anon_sym_PIPE] = ACTIONS(329),
    [anon_sym_AMP] = ACTIONS(329),
    [anon_sym_EQ2] = ACTIONS(329),
  },
  [67] = {
    [ts_builtin_sym_end] = ACTIONS(237),
    [sym_identifier] = ACTIONS(401),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [68] = {
    [ts_builtin_sym_end] = ACTIONS(237),
    [sym_identifier] = ACTIONS(403),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [69] = {
    [ts_builtin_sym_end] = ACTIONS(311),
    [sym_identifier] = ACTIONS(309),
    [anon_sym_pub] = ACTIONS(309),
    [anon_sym_class] = ACTIONS(309),
    [anon_sym_extension] = ACTIONS(309),
    [anon_sym_for] = ACTIONS(309),
    [anon_sym_interface] = ACTIONS(309),
    [anon_sym_impl] = ACTIONS(309),
    [anon_sym_fn] = ACTIONS(309),
    [anon_sym_DASH_GT] = ACTIONS(311),
    [anon_sym_LT] = ACTIONS(309),
    [anon_sym_COMMA] = ACTIONS(311),
    [anon_sym_GT] = ACTIONS(309),
    [anon_sym_as] = ACTIONS(309),
    [anon_sym_break] = ACTIONS(309),
    [anon_sym_continue] = ACTIONS(309),
    [anon_sym_else] = ACTIONS(309),
    [anon_sym_enum] = ACTIONS(309),
    [anon_sym_if] = ACTIONS(309),
    [anon_sym_import] = ACTIONS(309),
    [anon_sym_in] = ACTIONS(309),
    [anon_sym_let] = ACTIONS(309),
    [anon_sym_loop] = ACTIONS(309),
    [anon_sym_match] = ACTIONS(309),
    [anon_sym_mut] = ACTIONS(309),
    [anon_sym_ref] = ACTIONS(309),
    [anon_sym_return] = ACTIONS(309),
    [anon_sym_self] = ACTIONS(309),
    [anon_sym_while] = ACTIONS(309),
    [anon_sym_is] = ACTIONS(309),
    [anon_sym_SEMI] = ACTIONS(311),
    [anon_sym_COLON] = ACTIONS(309),
    [anon_sym_COLON_COLON] = ACTIONS(311),
    [anon_sym_DOT] = ACTIONS(309),
    [anon_sym_LPAREN] = ACTIONS(311),
    [anon_sym_LBRACK] = ACTIONS(311),
    [anon_sym_LBRACE] = ACTIONS(311),
    [sym_number] = ACTIONS(311),
    [anon_sym_true] = ACTIONS(309),
    [anon_sym_false] = ACTIONS(309),
    [anon_sym_DQUOTE] = ACTIONS(311),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(311),
    [anon_sym_BANG_EQ] = ACTIONS(311),
    [anon_sym_PLUS_EQ] = ACTIONS(311),
    [anon_sym_DASH_EQ] = ACTIONS(311),
    [anon_sym_EQ] = ACTIONS(311),
    [anon_sym_STAR_EQ] = ACTIONS(311),
    [anon_sym_SLASH_EQ] = ACTIONS(311),
    [anon_sym_GT2] = ACTIONS(311),
    [anon_sym_EQ_GT] = ACTIONS(311),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(311),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(311),
    [anon_sym_DOT_DOT] = ACTIONS(309),
    [anon_sym_LT_EQ] = ACTIONS(311),
    [anon_sym_GT_EQ] = ACTIONS(311),
    [anon_sym_PIPE_PIPE] = ACTIONS(311),
    [anon_sym_PIPE_EQ] = ACTIONS(311),
    [anon_sym_AMP_AMP] = ACTIONS(311),
    [anon_sym_AMP_EQ] = ACTIONS(311),
    [anon_sym_TILDE_EQ] = ACTIONS(311),
    [anon_sym_CARET_EQ] = ACTIONS(311),
    [anon_sym_STAR] = ACTIONS(309),
    [anon_sym_PLUS] = ACTIONS(309),
    [anon_sym_DASH] = ACTIONS(309),
    [anon_sym_SLASH] = ACTIONS(309),
    [anon_sym_PERCENT] = ACTIONS(311),
    [anon_sym_DOLLAR] = ACTIONS(311),
    [anon_sym_POUND] = ACTIONS(311),
    [anon_sym_AT] = ACTIONS(311),
    [anon_sym_CARET] = ACTIONS(309),
    [anon_sym_BQUOTE] = ACTIONS(311),
    [anon_sym_SQUOTE] = ACTIONS(311),
    [anon_sym_BANG] = ACTIONS(309),
    [anon_sym_TILDE] = ACTIONS(309),
    [anon_sym_PIPE] = ACTIONS(309),
    [anon_sym_AMP] = ACTIONS(309),
    [anon_sym_EQ2] = ACTIONS(309),
  },
  [70] = {
    [ts_builtin_sym_end] = ACTIONS(237),
    [sym_identifier] = ACTIONS(405),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [71] = {
    [ts_builtin_sym_end] = ACTIONS(237),
    [sym_identifier] = ACTIONS(407),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(235),
    [anon_sym_extension] = ACTIONS(235),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(235),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(235),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [72] = {
    [ts_builtin_sym_end] = ACTIONS(307),
    [sym_identifier] = ACTIONS(305),
    [anon_sym_pub] = ACTIONS(305),
    [anon_sym_class] = ACTIONS(305),
    [anon_sym_extension] = ACTIONS(305),
    [anon_sym_for] = ACTIONS(305),
    [anon_sym_interface] = ACTIONS(305),
    [anon_sym_impl] = ACTIONS(305),
    [anon_sym_fn] = ACTIONS(305),
    [anon_sym_DASH_GT] = ACTIONS(307),
    [anon_sym_LT] = ACTIONS(305),
    [anon_sym_COMMA] = ACTIONS(307),
    [anon_sym_GT] = ACTIONS(305),
    [anon_sym_as] = ACTIONS(305),
    [anon_sym_break] = ACTIONS(305),
    [anon_sym_continue] = ACTIONS(305),
    [anon_sym_else] = ACTIONS(305),
    [anon_sym_enum] = ACTIONS(305),
    [anon_sym_if] = ACTIONS(305),
    [anon_sym_import] = ACTIONS(305),
    [anon_sym_in] = ACTIONS(305),
    [anon_sym_let] = ACTIONS(305),
    [anon_sym_loop] = ACTIONS(305),
    [anon_sym_match] = ACTIONS(305),
    [anon_sym_mut] = ACTIONS(305),
    [anon_sym_ref] = ACTIONS(305),
    [anon_sym_return] = ACTIONS(305),
    [anon_sym_self] = ACTIONS(305),
    [anon_sym_while] = ACTIONS(305),
    [anon_sym_is] = ACTIONS(305),
    [anon_sym_SEMI] = ACTIONS(307),
    [anon_sym_COLON] = ACTIONS(305),
    [anon_sym_COLON_COLON] = ACTIONS(307),
    [anon_sym_DOT] = ACTIONS(305),
    [anon_sym_LPAREN] = ACTIONS(307),
    [anon_sym_LBRACK] = ACTIONS(307),
    [anon_sym_LBRACE] = ACTIONS(307),
    [sym_number] = ACTIONS(307),
    [anon_sym_true] = ACTIONS(305),
    [anon_sym_false] = ACTIONS(305),
    [anon_sym_DQUOTE] = ACTIONS(307),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(307),
    [anon_sym_BANG_EQ] = ACTIONS(307),
    [anon_sym_PLUS_EQ] = ACTIONS(307),
    [anon_sym_DASH_EQ] = ACTIONS(307),
    [anon_sym_EQ] = ACTIONS(307),
    [anon_sym_STAR_EQ] = ACTIONS(307),
    [anon_sym_SLASH_EQ] = ACTIONS(307),
    [anon_sym_GT2] = ACTIONS(307),
    [anon_sym_EQ_GT] = ACTIONS(307),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(307),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(307),
    [anon_sym_DOT_DOT] = ACTIONS(305),
    [anon_sym_LT_EQ] = ACTIONS(307),
    [anon_sym_GT_EQ] = ACTIONS(307),
    [anon_sym_PIPE_PIPE] = ACTIONS(307),
    [anon_sym_PIPE_EQ] = ACTIONS(307),
    [anon_sym_AMP_AMP] = ACTIONS(307),
    [anon_sym_AMP_EQ] = ACTIONS(307),
    [anon_sym_TILDE_EQ] = ACTIONS(307),
    [anon_sym_CARET_EQ] = ACTIONS(307),
    [anon_sym_STAR] = ACTIONS(305),
    [anon_sym_PLUS] = ACTIONS(305),
    [anon_sym_DASH] = ACTIONS(305),
    [anon_sym_SLASH] = ACTIONS(305),
    [anon_sym_PERCENT] = ACTIONS(307),
    [anon_sym_DOLLAR] = ACTIONS(307),
    [anon_sym_POUND] = ACTIONS(307),
    [anon_sym_AT] = ACTIONS(307),
    [anon_sym_CARET] = ACTIONS(305),
    [anon_sym_BQUOTE] = ACTIONS(307),
    [anon_sym_SQUOTE] = ACTIONS(307),
    [anon_sym_BANG] = ACTIONS(305),
    [anon_sym_TILDE] = ACTIONS(305),
    [anon_sym_PIPE] = ACTIONS(305),
    [anon_sym_AMP] = ACTIONS(305),
    [anon_sym_EQ2] = ACTIONS(305),
  },
  [73] = {
    [ts_builtin_sym_end] = ACTIONS(383),
    [sym_identifier] = ACTIONS(381),
    [anon_sym_pub] = ACTIONS(381),
    [anon_sym_class] = ACTIONS(381),
    [anon_sym_extension] = ACTIONS(381),
    [anon_sym_for] = ACTIONS(381),
    [anon_sym_interface] = ACTIONS(381),
    [anon_sym_impl] = ACTIONS(381),
    [anon_sym_fn] = ACTIONS(381),
    [anon_sym_DASH_GT] = ACTIONS(383),
    [anon_sym_LT] = ACTIONS(381),
    [anon_sym_COMMA] = ACTIONS(383),
    [anon_sym_GT] = ACTIONS(381),
    [anon_sym_as] = ACTIONS(381),
    [anon_sym_break] = ACTIONS(381),
    [anon_sym_continue] = ACTIONS(381),
    [anon_sym_else] = ACTIONS(381),
    [anon_sym_enum] = ACTIONS(381),
    [anon_sym_if] = ACTIONS(381),
    [anon_sym_import] = ACTIONS(381),
    [anon_sym_in] = ACTIONS(381),
    [anon_sym_let] = ACTIONS(381),
    [anon_sym_loop] = ACTIONS(381),
    [anon_sym_match] = ACTIONS(381),
    [anon_sym_mut] = ACTIONS(381),
    [anon_sym_ref] = ACTIONS(381),
    [anon_sym_return] = ACTIONS(381),
    [anon_sym_self] = ACTIONS(381),
    [anon_sym_while] = ACTIONS(381),
    [anon_sym_is] = ACTIONS(381),
    [anon_sym_SEMI] = ACTIONS(383),
    [anon_sym_COLON] = ACTIONS(381),
    [anon_sym_COLON_COLON] = ACTIONS(383),
    [anon_sym_DOT] = ACTIONS(381),
    [anon_sym_LPAREN] = ACTIONS(383),
    [anon_sym_LBRACK] = ACTIONS(383),
    [anon_sym_LBRACE] = ACTIONS(383),
    [sym_number] = ACTIONS(383),
    [anon_sym_true] = ACTIONS(381),
    [anon_sym_false] = ACTIONS(381),
    [anon_sym_DQUOTE] = ACTIONS(383),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(383),
    [anon_sym_BANG_EQ] = ACTIONS(383),
    [anon_sym_PLUS_EQ] = ACTIONS(383),
    [anon_sym_DASH_EQ] = ACTIONS(383),
    [anon_sym_EQ] = ACTIONS(383),
    [anon_sym_STAR_EQ] = ACTIONS(383),
    [anon_sym_SLASH_EQ] = ACTIONS(383),
    [anon_sym_GT2] = ACTIONS(383),
    [anon_sym_EQ_GT] = ACTIONS(383),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(383),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(383),
    [anon_sym_DOT_DOT] = ACTIONS(381),
    [anon_sym_LT_EQ] = ACTIONS(383),
    [anon_sym_GT_EQ] = ACTIONS(383),
    [anon_sym_PIPE_PIPE] = ACTIONS(383),
    [anon_sym_PIPE_EQ] = ACTIONS(383),
    [anon_sym_AMP_AMP] = ACTIONS(383),
    [anon_sym_AMP_EQ] = ACTIONS(383),
    [anon_sym_TILDE_EQ] = ACTIONS(383),
    [anon_sym_CARET_EQ] = ACTIONS(383),
    [anon_sym_STAR] = ACTIONS(381),
    [anon_sym_PLUS] = ACTIONS(381),
    [anon_sym_DASH] = ACTIONS(381),
    [anon_sym_SLASH] = ACTIONS(381),
    [anon_sym_PERCENT] = ACTIONS(383),
    [anon_sym_DOLLAR] = ACTIONS(383),
    [anon_sym_POUND] = ACTIONS(383),
    [anon_sym_AT] = ACTIONS(383),
    [anon_sym_CARET] = ACTIONS(381),
    [anon_sym_BQUOTE] = ACTIONS(383),
    [anon_sym_SQUOTE] = ACTIONS(383),
    [anon_sym_BANG] = ACTIONS(381),
    [anon_sym_TILDE] = ACTIONS(381),
    [anon_sym_PIPE] = ACTIONS(381),
    [anon_sym_AMP] = ACTIONS(381),
    [anon_sym_EQ2] = ACTIONS(381),
  },
  [74] = {
    [ts_builtin_sym_end] = ACTIONS(375),
    [sym_identifier] = ACTIONS(373),
    [anon_sym_pub] = ACTIONS(373),
    [anon_sym_class] = ACTIONS(373),
    [anon_sym_extension] = ACTIONS(373),
    [anon_sym_for] = ACTIONS(373),
    [anon_sym_interface] = ACTIONS(373),
    [anon_sym_impl] = ACTIONS(373),
    [anon_sym_fn] = ACTIONS(373),
    [anon_sym_DASH_GT] = ACTIONS(375),
    [anon_sym_LT] = ACTIONS(373),
    [anon_sym_COMMA] = ACTIONS(375),
    [anon_sym_GT] = ACTIONS(373),
    [anon_sym_as] = ACTIONS(373),
    [anon_sym_break] = ACTIONS(373),
    [anon_sym_continue] = ACTIONS(373),
    [anon_sym_else] = ACTIONS(373),
    [anon_sym_enum] = ACTIONS(373),
    [anon_sym_if] = ACTIONS(373),
    [anon_sym_import] = ACTIONS(373),
    [anon_sym_in] = ACTIONS(373),
    [anon_sym_let] = ACTIONS(373),
    [anon_sym_loop] = ACTIONS(373),
    [anon_sym_match] = ACTIONS(373),
    [anon_sym_mut] = ACTIONS(373),
    [anon_sym_ref] = ACTIONS(373),
    [anon_sym_return] = ACTIONS(373),
    [anon_sym_self] = ACTIONS(373),
    [anon_sym_while] = ACTIONS(373),
    [anon_sym_is] = ACTIONS(373),
    [anon_sym_SEMI] = ACTIONS(375),
    [anon_sym_COLON] = ACTIONS(373),
    [anon_sym_COLON_COLON] = ACTIONS(375),
    [anon_sym_DOT] = ACTIONS(373),
    [anon_sym_LPAREN] = ACTIONS(375),
    [anon_sym_LBRACK] = ACTIONS(375),
    [anon_sym_LBRACE] = ACTIONS(375),
    [sym_number] = ACTIONS(375),
    [anon_sym_true] = ACTIONS(373),
    [anon_sym_false] = ACTIONS(373),
    [anon_sym_DQUOTE] = ACTIONS(375),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(375),
    [anon_sym_BANG_EQ] = ACTIONS(375),
    [anon_sym_PLUS_EQ] = ACTIONS(375),
    [anon_sym_DASH_EQ] = ACTIONS(375),
    [anon_sym_EQ] = ACTIONS(375),
    [anon_sym_STAR_EQ] = ACTIONS(375),
    [anon_sym_SLASH_EQ] = ACTIONS(375),
    [anon_sym_GT2] = ACTIONS(375),
    [anon_sym_EQ_GT] = ACTIONS(375),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(375),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(375),
    [anon_sym_DOT_DOT] = ACTIONS(373),
    [anon_sym_LT_EQ] = ACTIONS(375),
    [anon_sym_GT_EQ] = ACTIONS(375),
    [anon_sym_PIPE_PIPE] = ACTIONS(375),
    [anon_sym_PIPE_EQ] = ACTIONS(375),
    [anon_sym_AMP_AMP] = ACTIONS(375),
    [anon_sym_AMP_EQ] = ACTIONS(375),
    [anon_sym_TILDE_EQ] = ACTIONS(375),
    [anon_sym_CARET_EQ] = ACTIONS(375),
    [anon_sym_STAR] = ACTIONS(373),
    [anon_sym_PLUS] = ACTIONS(373),
    [anon_sym_DASH] = ACTIONS(373),
    [anon_sym_SLASH] = ACTIONS(373),
    [anon_sym_PERCENT] = ACTIONS(375),
    [anon_sym_DOLLAR] = ACTIONS(375),
    [anon_sym_POUND] = ACTIONS(375),
    [anon_sym_AT] = ACTIONS(375),
    [anon_sym_CARET] = ACTIONS(373),
    [anon_sym_BQUOTE] = ACTIONS(375),
    [anon_sym_SQUOTE] = ACTIONS(375),
    [anon_sym_BANG] = ACTIONS(373),
    [anon_sym_TILDE] = ACTIONS(373),
    [anon_sym_PIPE] = ACTIONS(373),
    [anon_sym_AMP] = ACTIONS(373),
    [anon_sym_EQ2] = ACTIONS(373),
  },
  [75] = {
    [ts_builtin_sym_end] = ACTIONS(301),
    [sym_identifier] = ACTIONS(299),
    [anon_sym_pub] = ACTIONS(299),
    [anon_sym_class] = ACTIONS(299),
    [anon_sym_extension] = ACTIONS(299),
    [anon_sym_for] = ACTIONS(299),
    [anon_sym_interface] = ACTIONS(299),
    [anon_sym_impl] = ACTIONS(299),
    [anon_sym_fn] = ACTIONS(299),
    [anon_sym_DASH_GT] = ACTIONS(301),
    [anon_sym_LT] = ACTIONS(299),
    [anon_sym_COMMA] = ACTIONS(301),
    [anon_sym_GT] = ACTIONS(299),
    [anon_sym_as] = ACTIONS(299),
    [anon_sym_break] = ACTIONS(299),
    [anon_sym_continue] = ACTIONS(299),
    [anon_sym_else] = ACTIONS(299),
    [anon_sym_enum] = ACTIONS(299),
    [anon_sym_if] = ACTIONS(299),
    [anon_sym_import] = ACTIONS(299),
    [anon_sym_in] = ACTIONS(299),
    [anon_sym_let] = ACTIONS(299),
    [anon_sym_loop] = ACTIONS(299),
    [anon_sym_match] = ACTIONS(299),
    [anon_sym_mut] = ACTIONS(299),
    [anon_sym_ref] = ACTIONS(299),
    [anon_sym_return] = ACTIONS(299),
    [anon_sym_self] = ACTIONS(299),
    [anon_sym_while] = ACTIONS(299),
    [anon_sym_is] = ACTIONS(299),
    [anon_sym_SEMI] = ACTIONS(301),
    [anon_sym_COLON] = ACTIONS(299),
    [anon_sym_COLON_COLON] = ACTIONS(301),
    [anon_sym_DOT] = ACTIONS(299),
    [anon_sym_LPAREN] = ACTIONS(301),
    [anon_sym_LBRACK] = ACTIONS(301),
    [anon_sym_LBRACE] = ACTIONS(301),
    [sym_number] = ACTIONS(301),
    [anon_sym_true] = ACTIONS(299),
    [anon_sym_false] = ACTIONS(299),
    [anon_sym_DQUOTE] = ACTIONS(301),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(301),
    [anon_sym_BANG_EQ] = ACTIONS(301),
    [anon_sym_PLUS_EQ] = ACTIONS(301),
    [anon_sym_DASH_EQ] = ACTIONS(301),
    [anon_sym_EQ] = ACTIONS(301),
    [anon_sym_STAR_EQ] = ACTIONS(301),
    [anon_sym_SLASH_EQ] = ACTIONS(301),
    [anon_sym_GT2] = ACTIONS(301),
    [anon_sym_EQ_GT] = ACTIONS(301),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(301),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(301),
    [anon_sym_DOT_DOT] = ACTIONS(299),
    [anon_sym_LT_EQ] = ACTIONS(301),
    [anon_sym_GT_EQ] = ACTIONS(301),
    [anon_sym_PIPE_PIPE] = ACTIONS(301),
    [anon_sym_PIPE_EQ] = ACTIONS(301),
    [anon_sym_AMP_AMP] = ACTIONS(301),
    [anon_sym_AMP_EQ] = ACTIONS(301),
    [anon_sym_TILDE_EQ] = ACTIONS(301),
    [anon_sym_CARET_EQ] = ACTIONS(301),
    [anon_sym_STAR] = ACTIONS(299),
    [anon_sym_PLUS] = ACTIONS(299),
    [anon_sym_DASH] = ACTIONS(299),
    [anon_sym_SLASH] = ACTIONS(299),
    [anon_sym_PERCENT] = ACTIONS(301),
    [anon_sym_DOLLAR] = ACTIONS(301),
    [anon_sym_POUND] = ACTIONS(301),
    [anon_sym_AT] = ACTIONS(301),
    [anon_sym_CARET] = ACTIONS(299),
    [anon_sym_BQUOTE] = ACTIONS(301),
    [anon_sym_SQUOTE] = ACTIONS(301),
    [anon_sym_BANG] = ACTIONS(299),
    [anon_sym_TILDE] = ACTIONS(299),
    [anon_sym_PIPE] = ACTIONS(299),
    [anon_sym_AMP] = ACTIONS(299),
    [anon_sym_EQ2] = ACTIONS(299),
  },
  [76] = {
    [ts_builtin_sym_end] = ACTIONS(323),
    [sym_identifier] = ACTIONS(321),
    [anon_sym_pub] = ACTIONS(321),
    [anon_sym_class] = ACTIONS(321),
    [anon_sym_extension] = ACTIONS(321),
    [anon_sym_for] = ACTIONS(321),
    [anon_sym_interface] = ACTIONS(321),
    [anon_sym_impl] = ACTIONS(321),
    [anon_sym_fn] = ACTIONS(321),
    [anon_sym_DASH_GT] = ACTIONS(323),
    [anon_sym_LT] = ACTIONS(321),
    [anon_sym_COMMA] = ACTIONS(323),
    [anon_sym_GT] = ACTIONS(321),
    [anon_sym_as] = ACTIONS(321),
    [anon_sym_break] = ACTIONS(321),
    [anon_sym_continue] = ACTIONS(321),
    [anon_sym_else] = ACTIONS(321),
    [anon_sym_enum] = ACTIONS(321),
    [anon_sym_if] = ACTIONS(321),
    [anon_sym_import] = ACTIONS(321),
    [anon_sym_in] = ACTIONS(321),
    [anon_sym_let] = ACTIONS(321),
    [anon_sym_loop] = ACTIONS(321),
    [anon_sym_match] = ACTIONS(321),
    [anon_sym_mut] = ACTIONS(321),
    [anon_sym_ref] = ACTIONS(321),
    [anon_sym_return] = ACTIONS(321),
    [anon_sym_self] = ACTIONS(321),
    [anon_sym_while] = ACTIONS(321),
    [anon_sym_is] = ACTIONS(321),
    [anon_sym_SEMI] = ACTIONS(323),
    [anon_sym_COLON] = ACTIONS(321),
    [anon_sym_COLON_COLON] = ACTIONS(323),
    [anon_sym_DOT] = ACTIONS(321),
    [anon_sym_LPAREN] = ACTIONS(323),
    [anon_sym_LBRACK] = ACTIONS(323),
    [anon_sym_LBRACE] = ACTIONS(323),
    [sym_number] = ACTIONS(323),
    [anon_sym_true] = ACTIONS(321),
    [anon_sym_false] = ACTIONS(321),
    [anon_sym_DQUOTE] = ACTIONS(323),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(323),
    [anon_sym_BANG_EQ] = ACTIONS(323),
    [anon_sym_PLUS_EQ] = ACTIONS(323),
    [anon_sym_DASH_EQ] = ACTIONS(323),
    [anon_sym_EQ] = ACTIONS(323),
    [anon_sym_STAR_EQ] = ACTIONS(323),
    [anon_sym_SLASH_EQ] = ACTIONS(323),
    [anon_sym_GT2] = ACTIONS(323),
    [anon_sym_EQ_GT] = ACTIONS(323),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(323),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(323),
    [anon_sym_DOT_DOT] = ACTIONS(321),
    [anon_sym_LT_EQ] = ACTIONS(323),
    [anon_sym_GT_EQ] = ACTIONS(323),
    [anon_sym_PIPE_PIPE] = ACTIONS(323),
    [anon_sym_PIPE_EQ] = ACTIONS(323),
    [anon_sym_AMP_AMP] = ACTIONS(323),
    [anon_sym_AMP_EQ] = ACTIONS(323),
    [anon_sym_TILDE_EQ] = ACTIONS(323),
    [anon_sym_CARET_EQ] = ACTIONS(323),
    [anon_sym_STAR] = ACTIONS(321),
    [anon_sym_PLUS] = ACTIONS(321),
    [anon_sym_DASH] = ACTIONS(321),
    [anon_sym_SLASH] = ACTIONS(321),
    [anon_sym_PERCENT] = ACTIONS(323),
    [anon_sym_DOLLAR] = ACTIONS(323),
    [anon_sym_POUND] = ACTIONS(323),
    [anon_sym_AT] = ACTIONS(323),
    [anon_sym_CARET] = ACTIONS(321),
    [anon_sym_BQUOTE] = ACTIONS(323),
    [anon_sym_SQUOTE] = ACTIONS(323),
    [anon_sym_BANG] = ACTIONS(321),
    [anon_sym_TILDE] = ACTIONS(321),
    [anon_sym_PIPE] = ACTIONS(321),
    [anon_sym_AMP] = ACTIONS(321),
    [anon_sym_EQ2] = ACTIONS(321),
  },
  [77] = {
    [ts_builtin_sym_end] = ACTIONS(371),
    [sym_identifier] = ACTIONS(369),
    [anon_sym_pub] = ACTIONS(369),
    [anon_sym_class] = ACTIONS(369),
    [anon_sym_extension] = ACTIONS(369),
    [anon_sym_for] = ACTIONS(369),
    [anon_sym_interface] = ACTIONS(369),
    [anon_sym_impl] = ACTIONS(369),
    [anon_sym_fn] = ACTIONS(369),
    [anon_sym_DASH_GT] = ACTIONS(371),
    [anon_sym_LT] = ACTIONS(369),
    [anon_sym_COMMA] = ACTIONS(371),
    [anon_sym_GT] = ACTIONS(369),
    [anon_sym_as] = ACTIONS(369),
    [anon_sym_break] = ACTIONS(369),
    [anon_sym_continue] = ACTIONS(369),
    [anon_sym_else] = ACTIONS(369),
    [anon_sym_enum] = ACTIONS(369),
    [anon_sym_if] = ACTIONS(369),
    [anon_sym_import] = ACTIONS(369),
    [anon_sym_in] = ACTIONS(369),
    [anon_sym_let] = ACTIONS(369),
    [anon_sym_loop] = ACTIONS(369),
    [anon_sym_match] = ACTIONS(369),
    [anon_sym_mut] = ACTIONS(369),
    [anon_sym_ref] = ACTIONS(369),
    [anon_sym_return] = ACTIONS(369),
    [anon_sym_self] = ACTIONS(369),
    [anon_sym_while] = ACTIONS(369),
    [anon_sym_is] = ACTIONS(369),
    [anon_sym_SEMI] = ACTIONS(371),
    [anon_sym_COLON] = ACTIONS(369),
    [anon_sym_COLON_COLON] = ACTIONS(371),
    [anon_sym_DOT] = ACTIONS(369),
    [anon_sym_LPAREN] = ACTIONS(371),
    [anon_sym_LBRACK] = ACTIONS(371),
    [anon_sym_LBRACE] = ACTIONS(371),
    [sym_number] = ACTIONS(371),
    [anon_sym_true] = ACTIONS(369),
    [anon_sym_false] = ACTIONS(369),
    [anon_sym_DQUOTE] = ACTIONS(371),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(371),
    [anon_sym_BANG_EQ] = ACTIONS(371),
    [anon_sym_PLUS_EQ] = ACTIONS(371),
    [anon_sym_DASH_EQ] = ACTIONS(371),
    [anon_sym_EQ] = ACTIONS(371),
    [anon_sym_STAR_EQ] = ACTIONS(371),
    [anon_sym_SLASH_EQ] = ACTIONS(371),
    [anon_sym_GT2] = ACTIONS(371),
    [anon_sym_EQ_GT] = ACTIONS(371),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(371),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(371),
    [anon_sym_DOT_DOT] = ACTIONS(369),
    [anon_sym_LT_EQ] = ACTIONS(371),
    [anon_sym_GT_EQ] = ACTIONS(371),
    [anon_sym_PIPE_PIPE] = ACTIONS(371),
    [anon_sym_PIPE_EQ] = ACTIONS(371),
    [anon_sym_AMP_AMP] = ACTIONS(371),
    [anon_sym_AMP_EQ] = ACTIONS(371),
    [anon_sym_TILDE_EQ] = ACTIONS(371),
    [anon_sym_CARET_EQ] = ACTIONS(371),
    [anon_sym_STAR] = ACTIONS(369),
    [anon_sym_PLUS] = ACTIONS(369),
    [anon_sym_DASH] = ACTIONS(369),
    [anon_sym_SLASH] = ACTIONS(369),
    [anon_sym_PERCENT] = ACTIONS(371),
    [anon_sym_DOLLAR] = ACTIONS(371),
    [anon_sym_POUND] = ACTIONS(371),
    [anon_sym_AT] = ACTIONS(371),
    [anon_sym_CARET] = ACTIONS(369),
    [anon_sym_BQUOTE] = ACTIONS(371),
    [anon_sym_SQUOTE] = ACTIONS(371),
    [anon_sym_BANG] = ACTIONS(369),
    [anon_sym_TILDE] = ACTIONS(369),
    [anon_sym_PIPE] = ACTIONS(369),
    [anon_sym_AMP] = ACTIONS(369),
    [anon_sym_EQ2] = ACTIONS(369),
  },
  [78] = {
    [ts_builtin_sym_end] = ACTIONS(367),
    [sym_identifier] = ACTIONS(365),
    [anon_sym_pub] = ACTIONS(365),
    [anon_sym_class] = ACTIONS(365),
    [anon_sym_extension] = ACTIONS(365),
    [anon_sym_for] = ACTIONS(365),
    [anon_sym_interface] = ACTIONS(365),
    [anon_sym_impl] = ACTIONS(365),
    [anon_sym_fn] = ACTIONS(365),
    [anon_sym_DASH_GT] = ACTIONS(367),
    [anon_sym_LT] = ACTIONS(365),
    [anon_sym_COMMA] = ACTIONS(367),
    [anon_sym_GT] = ACTIONS(365),
    [anon_sym_as] = ACTIONS(365),
    [anon_sym_break] = ACTIONS(365),
    [anon_sym_continue] = ACTIONS(365),
    [anon_sym_else] = ACTIONS(365),
    [anon_sym_enum] = ACTIONS(365),
    [anon_sym_if] = ACTIONS(365),
    [anon_sym_import] = ACTIONS(365),
    [anon_sym_in] = ACTIONS(365),
    [anon_sym_let] = ACTIONS(365),
    [anon_sym_loop] = ACTIONS(365),
    [anon_sym_match] = ACTIONS(365),
    [anon_sym_mut] = ACTIONS(365),
    [anon_sym_ref] = ACTIONS(365),
    [anon_sym_return] = ACTIONS(365),
    [anon_sym_self] = ACTIONS(365),
    [anon_sym_while] = ACTIONS(365),
    [anon_sym_is] = ACTIONS(365),
    [anon_sym_SEMI] = ACTIONS(367),
    [anon_sym_COLON] = ACTIONS(365),
    [anon_sym_COLON_COLON] = ACTIONS(367),
    [anon_sym_DOT] = ACTIONS(365),
    [anon_sym_LPAREN] = ACTIONS(367),
    [anon_sym_LBRACK] = ACTIONS(367),
    [anon_sym_LBRACE] = ACTIONS(367),
    [sym_number] = ACTIONS(367),
    [anon_sym_true] = ACTIONS(365),
    [anon_sym_false] = ACTIONS(365),
    [anon_sym_DQUOTE] = ACTIONS(367),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(367),
    [anon_sym_BANG_EQ] = ACTIONS(367),
    [anon_sym_PLUS_EQ] = ACTIONS(367),
    [anon_sym_DASH_EQ] = ACTIONS(367),
    [anon_sym_EQ] = ACTIONS(367),
    [anon_sym_STAR_EQ] = ACTIONS(367),
    [anon_sym_SLASH_EQ] = ACTIONS(367),
    [anon_sym_GT2] = ACTIONS(367),
    [anon_sym_EQ_GT] = ACTIONS(367),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(367),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(367),
    [anon_sym_DOT_DOT] = ACTIONS(365),
    [anon_sym_LT_EQ] = ACTIONS(367),
    [anon_sym_GT_EQ] = ACTIONS(367),
    [anon_sym_PIPE_PIPE] = ACTIONS(367),
    [anon_sym_PIPE_EQ] = ACTIONS(367),
    [anon_sym_AMP_AMP] = ACTIONS(367),
    [anon_sym_AMP_EQ] = ACTIONS(367),
    [anon_sym_TILDE_EQ] = ACTIONS(367),
    [anon_sym_CARET_EQ] = ACTIONS(367),
    [anon_sym_STAR] = ACTIONS(365),
    [anon_sym_PLUS] = ACTIONS(365),
    [anon_sym_DASH] = ACTIONS(365),
    [anon_sym_SLASH] = ACTIONS(365),
    [anon_sym_PERCENT] = ACTIONS(367),
    [anon_sym_DOLLAR] = ACTIONS(367),
    [anon_sym_POUND] = ACTIONS(367),
    [anon_sym_AT] = ACTIONS(367),
    [anon_sym_CARET] = ACTIONS(365),
    [anon_sym_BQUOTE] = ACTIONS(367),
    [anon_sym_SQUOTE] = ACTIONS(367),
    [anon_sym_BANG] = ACTIONS(365),
    [anon_sym_TILDE] = ACTIONS(365),
    [anon_sym_PIPE] = ACTIONS(365),
    [anon_sym_AMP] = ACTIONS(365),
    [anon_sym_EQ2] = ACTIONS(365),
  },
  [79] = {
    [ts_builtin_sym_end] = ACTIONS(363),
    [sym_identifier] = ACTIONS(361),
    [anon_sym_pub] = ACTIONS(361),
    [anon_sym_class] = ACTIONS(361),
    [anon_sym_extension] = ACTIONS(361),
    [anon_sym_for] = ACTIONS(361),
    [anon_sym_interface] = ACTIONS(361),
    [anon_sym_impl] = ACTIONS(361),
    [anon_sym_fn] = ACTIONS(361),
    [anon_sym_DASH_GT] = ACTIONS(363),
    [anon_sym_LT] = ACTIONS(361),
    [anon_sym_COMMA] = ACTIONS(363),
    [anon_sym_GT] = ACTIONS(361),
    [anon_sym_as] = ACTIONS(361),
    [anon_sym_break] = ACTIONS(361),
    [anon_sym_continue] = ACTIONS(361),
    [anon_sym_else] = ACTIONS(361),
    [anon_sym_enum] = ACTIONS(361),
    [anon_sym_if] = ACTIONS(361),
    [anon_sym_import] = ACTIONS(361),
    [anon_sym_in] = ACTIONS(361),
    [anon_sym_let] = ACTIONS(361),
    [anon_sym_loop] = ACTIONS(361),
    [anon_sym_match] = ACTIONS(361),
    [anon_sym_mut] = ACTIONS(361),
    [anon_sym_ref] = ACTIONS(361),
    [anon_sym_return] = ACTIONS(361),
    [anon_sym_self] = ACTIONS(361),
    [anon_sym_while] = ACTIONS(361),
    [anon_sym_is] = ACTIONS(361),
    [anon_sym_SEMI] = ACTIONS(363),
    [anon_sym_COLON] = ACTIONS(361),
    [anon_sym_COLON_COLON] = ACTIONS(363),
    [anon_sym_DOT] = ACTIONS(361),
    [anon_sym_LPAREN] = ACTIONS(363),
    [anon_sym_LBRACK] = ACTIONS(363),
    [anon_sym_LBRACE] = ACTIONS(363),
    [sym_number] = ACTIONS(363),
    [anon_sym_true] = ACTIONS(361),
    [anon_sym_false] = ACTIONS(361),
    [anon_sym_DQUOTE] = ACTIONS(363),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(363),
    [anon_sym_BANG_EQ] = ACTIONS(363),
    [anon_sym_PLUS_EQ] = ACTIONS(363),
    [anon_sym_DASH_EQ] = ACTIONS(363),
    [anon_sym_EQ] = ACTIONS(363),
    [anon_sym_STAR_EQ] = ACTIONS(363),
    [anon_sym_SLASH_EQ] = ACTIONS(363),
    [anon_sym_GT2] = ACTIONS(363),
    [anon_sym_EQ_GT] = ACTIONS(363),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(363),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(363),
    [anon_sym_DOT_DOT] = ACTIONS(361),
    [anon_sym_LT_EQ] = ACTIONS(363),
    [anon_sym_GT_EQ] = ACTIONS(363),
    [anon_sym_PIPE_PIPE] = ACTIONS(363),
    [anon_sym_PIPE_EQ] = ACTIONS(363),
    [anon_sym_AMP_AMP] = ACTIONS(363),
    [anon_sym_AMP_EQ] = ACTIONS(363),
    [anon_sym_TILDE_EQ] = ACTIONS(363),
    [anon_sym_CARET_EQ] = ACTIONS(363),
    [anon_sym_STAR] = ACTIONS(361),
    [anon_sym_PLUS] = ACTIONS(361),
    [anon_sym_DASH] = ACTIONS(361),
    [anon_sym_SLASH] = ACTIONS(361),
    [anon_sym_PERCENT] = ACTIONS(363),
    [anon_sym_DOLLAR] = ACTIONS(363),
    [anon_sym_POUND] = ACTIONS(363),
    [anon_sym_AT] = ACTIONS(363),
    [anon_sym_CARET] = ACTIONS(361),
    [anon_sym_BQUOTE] = ACTIONS(363),
    [anon_sym_SQUOTE] = ACTIONS(363),
    [anon_sym_BANG] = ACTIONS(361),
    [anon_sym_TILDE] = ACTIONS(361),
    [anon_sym_PIPE] = ACTIONS(361),
    [anon_sym_AMP] = ACTIONS(361),
    [anon_sym_EQ2] = ACTIONS(361),
  },
  [80] = {
    [ts_builtin_sym_end] = ACTIONS(359),
    [sym_identifier] = ACTIONS(357),
    [anon_sym_pub] = ACTIONS(357),
    [anon_sym_class] = ACTIONS(357),
    [anon_sym_extension] = ACTIONS(357),
    [anon_sym_for] = ACTIONS(357),
    [anon_sym_interface] = ACTIONS(357),
    [anon_sym_impl] = ACTIONS(357),
    [anon_sym_fn] = ACTIONS(357),
    [anon_sym_DASH_GT] = ACTIONS(359),
    [anon_sym_LT] = ACTIONS(357),
    [anon_sym_COMMA] = ACTIONS(359),
    [anon_sym_GT] = ACTIONS(357),
    [anon_sym_as] = ACTIONS(357),
    [anon_sym_break] = ACTIONS(357),
    [anon_sym_continue] = ACTIONS(357),
    [anon_sym_else] = ACTIONS(357),
    [anon_sym_enum] = ACTIONS(357),
    [anon_sym_if] = ACTIONS(357),
    [anon_sym_import] = ACTIONS(357),
    [anon_sym_in] = ACTIONS(357),
    [anon_sym_let] = ACTIONS(357),
    [anon_sym_loop] = ACTIONS(357),
    [anon_sym_match] = ACTIONS(357),
    [anon_sym_mut] = ACTIONS(357),
    [anon_sym_ref] = ACTIONS(357),
    [anon_sym_return] = ACTIONS(357),
    [anon_sym_self] = ACTIONS(357),
    [anon_sym_while] = ACTIONS(357),
    [anon_sym_is] = ACTIONS(357),
    [anon_sym_SEMI] = ACTIONS(359),
    [anon_sym_COLON] = ACTIONS(357),
    [anon_sym_COLON_COLON] = ACTIONS(359),
    [anon_sym_DOT] = ACTIONS(357),
    [anon_sym_LPAREN] = ACTIONS(359),
    [anon_sym_LBRACK] = ACTIONS(359),
    [anon_sym_LBRACE] = ACTIONS(359),
    [sym_number] = ACTIONS(359),
    [anon_sym_true] = ACTIONS(357),
    [anon_sym_false] = ACTIONS(357),
    [anon_sym_DQUOTE] = ACTIONS(359),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(359),
    [anon_sym_BANG_EQ] = ACTIONS(359),
    [anon_sym_PLUS_EQ] = ACTIONS(359),
    [anon_sym_DASH_EQ] = ACTIONS(359),
    [anon_sym_EQ] = ACTIONS(359),
    [anon_sym_STAR_EQ] = ACTIONS(359),
    [anon_sym_SLASH_EQ] = ACTIONS(359),
    [anon_sym_GT2] = ACTIONS(359),
    [anon_sym_EQ_GT] = ACTIONS(359),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(359),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(359),
    [anon_sym_DOT_DOT] = ACTIONS(357),
    [anon_sym_LT_EQ] = ACTIONS(359),
    [anon_sym_GT_EQ] = ACTIONS(359),
    [anon_sym_PIPE_PIPE] = ACTIONS(359),
    [anon_sym_PIPE_EQ] = ACTIONS(359),
    [anon_sym_AMP_AMP] = ACTIONS(359),
    [anon_sym_AMP_EQ] = ACTIONS(359),
    [anon_sym_TILDE_EQ] = ACTIONS(359),
    [anon_sym_CARET_EQ] = ACTIONS(359),
    [anon_sym_STAR] = ACTIONS(357),
    [anon_sym_PLUS] = ACTIONS(357),
    [anon_sym_DASH] = ACTIONS(357),
    [anon_sym_SLASH] = ACTIONS(357),
    [anon_sym_PERCENT] = ACTIONS(359),
    [anon_sym_DOLLAR] = ACTIONS(359),
    [anon_sym_POUND] = ACTIONS(359),
    [anon_sym_AT] = ACTIONS(359),
    [anon_sym_CARET] = ACTIONS(357),
    [anon_sym_BQUOTE] = ACTIONS(359),
    [anon_sym_SQUOTE] = ACTIONS(359),
    [anon_sym_BANG] = ACTIONS(357),
    [anon_sym_TILDE] = ACTIONS(357),
    [anon_sym_PIPE] = ACTIONS(357),
    [anon_sym_AMP] = ACTIONS(357),
    [anon_sym_EQ2] = ACTIONS(357),
  },
  [81] = {
    [ts_builtin_sym_end] = ACTIONS(355),
    [sym_identifier] = ACTIONS(353),
    [anon_sym_pub] = ACTIONS(353),
    [anon_sym_class] = ACTIONS(353),
    [anon_sym_extension] = ACTIONS(353),
    [anon_sym_for] = ACTIONS(353),
    [anon_sym_interface] = ACTIONS(353),
    [anon_sym_impl] = ACTIONS(353),
    [anon_sym_fn] = ACTIONS(353),
    [anon_sym_DASH_GT] = ACTIONS(355),
    [anon_sym_LT] = ACTIONS(353),
    [anon_sym_COMMA] = ACTIONS(355),
    [anon_sym_GT] = ACTIONS(353),
    [anon_sym_as] = ACTIONS(353),
    [anon_sym_break] = ACTIONS(353),
    [anon_sym_continue] = ACTIONS(353),
    [anon_sym_else] = ACTIONS(353),
    [anon_sym_enum] = ACTIONS(353),
    [anon_sym_if] = ACTIONS(353),
    [anon_sym_import] = ACTIONS(353),
    [anon_sym_in] = ACTIONS(353),
    [anon_sym_let] = ACTIONS(353),
    [anon_sym_loop] = ACTIONS(353),
    [anon_sym_match] = ACTIONS(353),
    [anon_sym_mut] = ACTIONS(353),
    [anon_sym_ref] = ACTIONS(353),
    [anon_sym_return] = ACTIONS(353),
    [anon_sym_self] = ACTIONS(353),
    [anon_sym_while] = ACTIONS(353),
    [anon_sym_is] = ACTIONS(353),
    [anon_sym_SEMI] = ACTIONS(355),
    [anon_sym_COLON] = ACTIONS(353),
    [anon_sym_COLON_COLON] = ACTIONS(355),
    [anon_sym_DOT] = ACTIONS(353),
    [anon_sym_LPAREN] = ACTIONS(355),
    [anon_sym_LBRACK] = ACTIONS(355),
    [anon_sym_LBRACE] = ACTIONS(355),
    [sym_number] = ACTIONS(355),
    [anon_sym_true] = ACTIONS(353),
    [anon_sym_false] = ACTIONS(353),
    [anon_sym_DQUOTE] = ACTIONS(355),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(355),
    [anon_sym_BANG_EQ] = ACTIONS(355),
    [anon_sym_PLUS_EQ] = ACTIONS(355),
    [anon_sym_DASH_EQ] = ACTIONS(355),
    [anon_sym_EQ] = ACTIONS(355),
    [anon_sym_STAR_EQ] = ACTIONS(355),
    [anon_sym_SLASH_EQ] = ACTIONS(355),
    [anon_sym_GT2] = ACTIONS(355),
    [anon_sym_EQ_GT] = ACTIONS(355),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(355),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(355),
    [anon_sym_DOT_DOT] = ACTIONS(353),
    [anon_sym_LT_EQ] = ACTIONS(355),
    [anon_sym_GT_EQ] = ACTIONS(355),
    [anon_sym_PIPE_PIPE] = ACTIONS(355),
    [anon_sym_PIPE_EQ] = ACTIONS(355),
    [anon_sym_AMP_AMP] = ACTIONS(355),
    [anon_sym_AMP_EQ] = ACTIONS(355),
    [anon_sym_TILDE_EQ] = ACTIONS(355),
    [anon_sym_CARET_EQ] = ACTIONS(355),
    [anon_sym_STAR] = ACTIONS(353),
    [anon_sym_PLUS] = ACTIONS(353),
    [anon_sym_DASH] = ACTIONS(353),
    [anon_sym_SLASH] = ACTIONS(353),
    [anon_sym_PERCENT] = ACTIONS(355),
    [anon_sym_DOLLAR] = ACTIONS(355),
    [anon_sym_POUND] = ACTIONS(355),
    [anon_sym_AT] = ACTIONS(355),
    [anon_sym_CARET] = ACTIONS(353),
    [anon_sym_BQUOTE] = ACTIONS(355),
    [anon_sym_SQUOTE] = ACTIONS(355),
    [anon_sym_BANG] = ACTIONS(353),
    [anon_sym_TILDE] = ACTIONS(353),
    [anon_sym_PIPE] = ACTIONS(353),
    [anon_sym_AMP] = ACTIONS(353),
    [anon_sym_EQ2] = ACTIONS(353),
  },
  [82] = {
    [ts_builtin_sym_end] = ACTIONS(347),
    [sym_identifier] = ACTIONS(345),
    [anon_sym_pub] = ACTIONS(345),
    [anon_sym_class] = ACTIONS(345),
    [anon_sym_extension] = ACTIONS(345),
    [anon_sym_for] = ACTIONS(345),
    [anon_sym_interface] = ACTIONS(345),
    [anon_sym_impl] = ACTIONS(345),
    [anon_sym_fn] = ACTIONS(345),
    [anon_sym_DASH_GT] = ACTIONS(347),
    [anon_sym_LT] = ACTIONS(345),
    [anon_sym_COMMA] = ACTIONS(347),
    [anon_sym_GT] = ACTIONS(345),
    [anon_sym_as] = ACTIONS(345),
    [anon_sym_break] = ACTIONS(345),
    [anon_sym_continue] = ACTIONS(345),
    [anon_sym_else] = ACTIONS(345),
    [anon_sym_enum] = ACTIONS(345),
    [anon_sym_if] = ACTIONS(345),
    [anon_sym_import] = ACTIONS(345),
    [anon_sym_in] = ACTIONS(345),
    [anon_sym_let] = ACTIONS(345),
    [anon_sym_loop] = ACTIONS(345),
    [anon_sym_match] = ACTIONS(345),
    [anon_sym_mut] = ACTIONS(345),
    [anon_sym_ref] = ACTIONS(345),
    [anon_sym_return] = ACTIONS(345),
    [anon_sym_self] = ACTIONS(345),
    [anon_sym_while] = ACTIONS(345),
    [anon_sym_is] = ACTIONS(345),
    [anon_sym_SEMI] = ACTIONS(347),
    [anon_sym_COLON] = ACTIONS(345),
    [anon_sym_COLON_COLON] = ACTIONS(347),
    [anon_sym_DOT] = ACTIONS(345),
    [anon_sym_LPAREN] = ACTIONS(347),
    [anon_sym_LBRACK] = ACTIONS(347),
    [anon_sym_LBRACE] = ACTIONS(347),
    [sym_number] = ACTIONS(347),
    [anon_sym_true] = ACTIONS(345),
    [anon_sym_false] = ACTIONS(345),
    [anon_sym_DQUOTE] = ACTIONS(347),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(347),
    [anon_sym_BANG_EQ] = ACTIONS(347),
    [anon_sym_PLUS_EQ] = ACTIONS(347),
    [anon_sym_DASH_EQ] = ACTIONS(347),
    [anon_sym_EQ] = ACTIONS(347),
    [anon_sym_STAR_EQ] = ACTIONS(347),
    [anon_sym_SLASH_EQ] = ACTIONS(347),
    [anon_sym_GT2] = ACTIONS(347),
    [anon_sym_EQ_GT] = ACTIONS(347),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(347),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(347),
    [anon_sym_DOT_DOT] = ACTIONS(345),
    [anon_sym_LT_EQ] = ACTIONS(347),
    [anon_sym_GT_EQ] = ACTIONS(347),
    [anon_sym_PIPE_PIPE] = ACTIONS(347),
    [anon_sym_PIPE_EQ] = ACTIONS(347),
    [anon_sym_AMP_AMP] = ACTIONS(347),
    [anon_sym_AMP_EQ] = ACTIONS(347),
    [anon_sym_TILDE_EQ] = ACTIONS(347),
    [anon_sym_CARET_EQ] = ACTIONS(347),
    [anon_sym_STAR] = ACTIONS(345),
    [anon_sym_PLUS] = ACTIONS(345),
    [anon_sym_DASH] = ACTIONS(345),
    [anon_sym_SLASH] = ACTIONS(345),
    [anon_sym_PERCENT] = ACTIONS(347),
    [anon_sym_DOLLAR] = ACTIONS(347),
    [anon_sym_POUND] = ACTIONS(347),
    [anon_sym_AT] = ACTIONS(347),
    [anon_sym_CARET] = ACTIONS(345),
    [anon_sym_BQUOTE] = ACTIONS(347),
    [anon_sym_SQUOTE] = ACTIONS(347),
    [anon_sym_BANG] = ACTIONS(345),
    [anon_sym_TILDE] = ACTIONS(345),
    [anon_sym_PIPE] = ACTIONS(345),
    [anon_sym_AMP] = ACTIONS(345),
    [anon_sym_EQ2] = ACTIONS(345),
  },
  [83] = {
    [ts_builtin_sym_end] = ACTIONS(297),
    [sym_identifier] = ACTIONS(295),
    [anon_sym_pub] = ACTIONS(295),
    [anon_sym_class] = ACTIONS(295),
    [anon_sym_extension] = ACTIONS(295),
    [anon_sym_for] = ACTIONS(295),
    [anon_sym_interface] = ACTIONS(295),
    [anon_sym_impl] = ACTIONS(295),
    [anon_sym_fn] = ACTIONS(295),
    [anon_sym_DASH_GT] = ACTIONS(297),
    [anon_sym_LT] = ACTIONS(295),
    [anon_sym_COMMA] = ACTIONS(297),
    [anon_sym_GT] = ACTIONS(295),
    [anon_sym_as] = ACTIONS(295),
    [anon_sym_break] = ACTIONS(295),
    [anon_sym_continue] = ACTIONS(295),
    [anon_sym_else] = ACTIONS(295),
    [anon_sym_enum] = ACTIONS(295),
    [anon_sym_if] = ACTIONS(295),
    [anon_sym_import] = ACTIONS(295),
    [anon_sym_in] = ACTIONS(295),
    [anon_sym_let] = ACTIONS(295),
    [anon_sym_loop] = ACTIONS(295),
    [anon_sym_match] = ACTIONS(295),
    [anon_sym_mut] = ACTIONS(295),
    [anon_sym_ref] = ACTIONS(295),
    [anon_sym_return] = ACTIONS(295),
    [anon_sym_self] = ACTIONS(295),
    [anon_sym_while] = ACTIONS(295),
    [anon_sym_is] = ACTIONS(295),
    [anon_sym_SEMI] = ACTIONS(297),
    [anon_sym_COLON] = ACTIONS(295),
    [anon_sym_COLON_COLON] = ACTIONS(297),
    [anon_sym_DOT] = ACTIONS(295),
    [anon_sym_LPAREN] = ACTIONS(297),
    [anon_sym_LBRACK] = ACTIONS(297),
    [anon_sym_LBRACE] = ACTIONS(297),
    [sym_number] = ACTIONS(297),
    [anon_sym_true] = ACTIONS(295),
    [anon_sym_false] = ACTIONS(295),
    [anon_sym_DQUOTE] = ACTIONS(297),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(297),
    [anon_sym_BANG_EQ] = ACTIONS(297),
    [anon_sym_PLUS_EQ] = ACTIONS(297),
    [anon_sym_DASH_EQ] = ACTIONS(297),
    [anon_sym_EQ] = ACTIONS(297),
    [anon_sym_STAR_EQ] = ACTIONS(297),
    [anon_sym_SLASH_EQ] = ACTIONS(297),
    [anon_sym_GT2] = ACTIONS(297),
    [anon_sym_EQ_GT] = ACTIONS(297),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(297),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(297),
    [anon_sym_DOT_DOT] = ACTIONS(295),
    [anon_sym_LT_EQ] = ACTIONS(297),
    [anon_sym_GT_EQ] = ACTIONS(297),
    [anon_sym_PIPE_PIPE] = ACTIONS(297),
    [anon_sym_PIPE_EQ] = ACTIONS(297),
    [anon_sym_AMP_AMP] = ACTIONS(297),
    [anon_sym_AMP_EQ] = ACTIONS(297),
    [anon_sym_TILDE_EQ] = ACTIONS(297),
    [anon_sym_CARET_EQ] = ACTIONS(297),
    [anon_sym_STAR] = ACTIONS(295),
    [anon_sym_PLUS] = ACTIONS(295),
    [anon_sym_DASH] = ACTIONS(295),
    [anon_sym_SLASH] = ACTIONS(295),
    [anon_sym_PERCENT] = ACTIONS(297),
    [anon_sym_DOLLAR] = ACTIONS(297),
    [anon_sym_POUND] = ACTIONS(297),
    [anon_sym_AT] = ACTIONS(297),
    [anon_sym_CARET] = ACTIONS(295),
    [anon_sym_BQUOTE] = ACTIONS(297),
    [anon_sym_SQUOTE] = ACTIONS(297),
    [anon_sym_BANG] = ACTIONS(295),
    [anon_sym_TILDE] = ACTIONS(295),
    [anon_sym_PIPE] = ACTIONS(295),
    [anon_sym_AMP] = ACTIONS(295),
    [anon_sym_EQ2] = ACTIONS(295),
  },
  [84] = {
    [ts_builtin_sym_end] = ACTIONS(327),
    [sym_identifier] = ACTIONS(325),
    [anon_sym_pub] = ACTIONS(325),
    [anon_sym_class] = ACTIONS(325),
    [anon_sym_extension] = ACTIONS(325),
    [anon_sym_for] = ACTIONS(325),
    [anon_sym_interface] = ACTIONS(325),
    [anon_sym_impl] = ACTIONS(325),
    [anon_sym_fn] = ACTIONS(325),
    [anon_sym_DASH_GT] = ACTIONS(327),
    [anon_sym_LT] = ACTIONS(325),
    [anon_sym_COMMA] = ACTIONS(327),
    [anon_sym_GT] = ACTIONS(325),
    [anon_sym_as] = ACTIONS(325),
    [anon_sym_break] = ACTIONS(325),
    [anon_sym_continue] = ACTIONS(325),
    [anon_sym_else] = ACTIONS(325),
    [anon_sym_enum] = ACTIONS(325),
    [anon_sym_if] = ACTIONS(325),
    [anon_sym_import] = ACTIONS(325),
    [anon_sym_in] = ACTIONS(325),
    [anon_sym_let] = ACTIONS(325),
    [anon_sym_loop] = ACTIONS(325),
    [anon_sym_match] = ACTIONS(325),
    [anon_sym_mut] = ACTIONS(325),
    [anon_sym_ref] = ACTIONS(325),
    [anon_sym_return] = ACTIONS(325),
    [anon_sym_self] = ACTIONS(325),
    [anon_sym_while] = ACTIONS(325),
    [anon_sym_is] = ACTIONS(325),
    [anon_sym_SEMI] = ACTIONS(327),
    [anon_sym_COLON] = ACTIONS(325),
    [anon_sym_COLON_COLON] = ACTIONS(327),
    [anon_sym_DOT] = ACTIONS(325),
    [anon_sym_LPAREN] = ACTIONS(327),
    [anon_sym_LBRACK] = ACTIONS(327),
    [anon_sym_LBRACE] = ACTIONS(327),
    [sym_number] = ACTIONS(327),
    [anon_sym_true] = ACTIONS(325),
    [anon_sym_false] = ACTIONS(325),
    [anon_sym_DQUOTE] = ACTIONS(327),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(327),
    [anon_sym_BANG_EQ] = ACTIONS(327),
    [anon_sym_PLUS_EQ] = ACTIONS(327),
    [anon_sym_DASH_EQ] = ACTIONS(327),
    [anon_sym_EQ] = ACTIONS(327),
    [anon_sym_STAR_EQ] = ACTIONS(327),
    [anon_sym_SLASH_EQ] = ACTIONS(327),
    [anon_sym_GT2] = ACTIONS(327),
    [anon_sym_EQ_GT] = ACTIONS(327),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(327),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(327),
    [anon_sym_DOT_DOT] = ACTIONS(325),
    [anon_sym_LT_EQ] = ACTIONS(327),
    [anon_sym_GT_EQ] = ACTIONS(327),
    [anon_sym_PIPE_PIPE] = ACTIONS(327),
    [anon_sym_PIPE_EQ] = ACTIONS(327),
    [anon_sym_AMP_AMP] = ACTIONS(327),
    [anon_sym_AMP_EQ] = ACTIONS(327),
    [anon_sym_TILDE_EQ] = ACTIONS(327),
    [anon_sym_CARET_EQ] = ACTIONS(327),
    [anon_sym_STAR] = ACTIONS(325),
    [anon_sym_PLUS] = ACTIONS(325),
    [anon_sym_DASH] = ACTIONS(325),
    [anon_sym_SLASH] = ACTIONS(325),
    [anon_sym_PERCENT] = ACTIONS(327),
    [anon_sym_DOLLAR] = ACTIONS(327),
    [anon_sym_POUND] = ACTIONS(327),
    [anon_sym_AT] = ACTIONS(327),
    [anon_sym_CARET] = ACTIONS(325),
    [anon_sym_BQUOTE] = ACTIONS(327),
    [anon_sym_SQUOTE] = ACTIONS(327),
    [anon_sym_BANG] = ACTIONS(325),
    [anon_sym_TILDE] = ACTIONS(325),
    [anon_sym_PIPE] = ACTIONS(325),
    [anon_sym_AMP] = ACTIONS(325),
    [anon_sym_EQ2] = ACTIONS(325),
  },
  [85] = {
    [ts_builtin_sym_end] = ACTIONS(379),
    [sym_identifier] = ACTIONS(377),
    [anon_sym_pub] = ACTIONS(377),
    [anon_sym_class] = ACTIONS(377),
    [anon_sym_extension] = ACTIONS(377),
    [anon_sym_for] = ACTIONS(377),
    [anon_sym_interface] = ACTIONS(377),
    [anon_sym_impl] = ACTIONS(377),
    [anon_sym_fn] = ACTIONS(377),
    [anon_sym_DASH_GT] = ACTIONS(379),
    [anon_sym_LT] = ACTIONS(377),
    [anon_sym_COMMA] = ACTIONS(379),
    [anon_sym_GT] = ACTIONS(377),
    [anon_sym_as] = ACTIONS(377),
    [anon_sym_break] = ACTIONS(377),
    [anon_sym_continue] = ACTIONS(377),
    [anon_sym_else] = ACTIONS(377),
    [anon_sym_enum] = ACTIONS(377),
    [anon_sym_if] = ACTIONS(377),
    [anon_sym_import] = ACTIONS(377),
    [anon_sym_in] = ACTIONS(377),
    [anon_sym_let] = ACTIONS(377),
    [anon_sym_loop] = ACTIONS(377),
    [anon_sym_match] = ACTIONS(377),
    [anon_sym_mut] = ACTIONS(377),
    [anon_sym_ref] = ACTIONS(377),
    [anon_sym_return] = ACTIONS(377),
    [anon_sym_self] = ACTIONS(377),
    [anon_sym_while] = ACTIONS(377),
    [anon_sym_is] = ACTIONS(377),
    [anon_sym_SEMI] = ACTIONS(379),
    [anon_sym_COLON] = ACTIONS(377),
    [anon_sym_COLON_COLON] = ACTIONS(379),
    [anon_sym_DOT] = ACTIONS(377),
    [anon_sym_LPAREN] = ACTIONS(379),
    [anon_sym_LBRACK] = ACTIONS(379),
    [anon_sym_LBRACE] = ACTIONS(379),
    [sym_number] = ACTIONS(379),
    [anon_sym_true] = ACTIONS(377),
    [anon_sym_false] = ACTIONS(377),
    [anon_sym_DQUOTE] = ACTIONS(379),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(379),
    [anon_sym_BANG_EQ] = ACTIONS(379),
    [anon_sym_PLUS_EQ] = ACTIONS(379),
    [anon_sym_DASH_EQ] = ACTIONS(379),
    [anon_sym_EQ] = ACTIONS(379),
    [anon_sym_STAR_EQ] = ACTIONS(379),
    [anon_sym_SLASH_EQ] = ACTIONS(379),
    [anon_sym_GT2] = ACTIONS(379),
    [anon_sym_EQ_GT] = ACTIONS(379),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(379),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(379),
    [anon_sym_DOT_DOT] = ACTIONS(377),
    [anon_sym_LT_EQ] = ACTIONS(379),
    [anon_sym_GT_EQ] = ACTIONS(379),
    [anon_sym_PIPE_PIPE] = ACTIONS(379),
    [anon_sym_PIPE_EQ] = ACTIONS(379),
    [anon_sym_AMP_AMP] = ACTIONS(379),
    [anon_sym_AMP_EQ] = ACTIONS(379),
    [anon_sym_TILDE_EQ] = ACTIONS(379),
    [anon_sym_CARET_EQ] = ACTIONS(379),
    [anon_sym_STAR] = ACTIONS(377),
    [anon_sym_PLUS] = ACTIONS(377),
    [anon_sym_DASH] = ACTIONS(377),
    [anon_sym_SLASH] = ACTIONS(377),
    [anon_sym_PERCENT] = ACTIONS(379),
    [anon_sym_DOLLAR] = ACTIONS(379),
    [anon_sym_POUND] = ACTIONS(379),
    [anon_sym_AT] = ACTIONS(379),
    [anon_sym_CARET] = ACTIONS(377),
    [anon_sym_BQUOTE] = ACTIONS(379),
    [anon_sym_SQUOTE] = ACTIONS(379),
    [anon_sym_BANG] = ACTIONS(377),
    [anon_sym_TILDE] = ACTIONS(377),
    [anon_sym_PIPE] = ACTIONS(377),
    [anon_sym_AMP] = ACTIONS(377),
    [anon_sym_EQ2] = ACTIONS(377),
  },
  [86] = {
    [ts_builtin_sym_end] = ACTIONS(335),
    [sym_identifier] = ACTIONS(333),
    [anon_sym_pub] = ACTIONS(333),
    [anon_sym_class] = ACTIONS(333),
    [anon_sym_extension] = ACTIONS(333),
    [anon_sym_for] = ACTIONS(333),
    [anon_sym_interface] = ACTIONS(333),
    [anon_sym_impl] = ACTIONS(333),
    [anon_sym_fn] = ACTIONS(333),
    [anon_sym_DASH_GT] = ACTIONS(335),
    [anon_sym_LT] = ACTIONS(333),
    [anon_sym_COMMA] = ACTIONS(335),
    [anon_sym_GT] = ACTIONS(333),
    [anon_sym_as] = ACTIONS(333),
    [anon_sym_break] = ACTIONS(333),
    [anon_sym_continue] = ACTIONS(333),
    [anon_sym_else] = ACTIONS(333),
    [anon_sym_enum] = ACTIONS(333),
    [anon_sym_if] = ACTIONS(333),
    [anon_sym_import] = ACTIONS(333),
    [anon_sym_in] = ACTIONS(333),
    [anon_sym_let] = ACTIONS(333),
    [anon_sym_loop] = ACTIONS(333),
    [anon_sym_match] = ACTIONS(333),
    [anon_sym_mut] = ACTIONS(333),
    [anon_sym_ref] = ACTIONS(333),
    [anon_sym_return] = ACTIONS(333),
    [anon_sym_self] = ACTIONS(333),
    [anon_sym_while] = ACTIONS(333),
    [anon_sym_is] = ACTIONS(333),
    [anon_sym_SEMI] = ACTIONS(335),
    [anon_sym_COLON] = ACTIONS(333),
    [anon_sym_COLON_COLON] = ACTIONS(335),
    [anon_sym_DOT] = ACTIONS(333),
    [anon_sym_LPAREN] = ACTIONS(335),
    [anon_sym_LBRACK] = ACTIONS(335),
    [anon_sym_LBRACE] = ACTIONS(335),
    [sym_number] = ACTIONS(335),
    [anon_sym_true] = ACTIONS(333),
    [anon_sym_false] = ACTIONS(333),
    [anon_sym_DQUOTE] = ACTIONS(335),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(335),
    [anon_sym_BANG_EQ] = ACTIONS(335),
    [anon_sym_PLUS_EQ] = ACTIONS(335),
    [anon_sym_DASH_EQ] = ACTIONS(335),
    [anon_sym_EQ] = ACTIONS(335),
    [anon_sym_STAR_EQ] = ACTIONS(335),
    [anon_sym_SLASH_EQ] = ACTIONS(335),
    [anon_sym_GT2] = ACTIONS(335),
    [anon_sym_EQ_GT] = ACTIONS(335),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(335),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(335),
    [anon_sym_DOT_DOT] = ACTIONS(333),
    [anon_sym_LT_EQ] = ACTIONS(335),
    [anon_sym_GT_EQ] = ACTIONS(335),
    [anon_sym_PIPE_PIPE] = ACTIONS(335),
    [anon_sym_PIPE_EQ] = ACTIONS(335),
    [anon_sym_AMP_AMP] = ACTIONS(335),
    [anon_sym_AMP_EQ] = ACTIONS(335),
    [anon_sym_TILDE_EQ] = ACTIONS(335),
    [anon_sym_CARET_EQ] = ACTIONS(335),
    [anon_sym_STAR] = ACTIONS(333),
    [anon_sym_PLUS] = ACTIONS(333),
    [anon_sym_DASH] = ACTIONS(333),
    [anon_sym_SLASH] = ACTIONS(333),
    [anon_sym_PERCENT] = ACTIONS(335),
    [anon_sym_DOLLAR] = ACTIONS(335),
    [anon_sym_POUND] = ACTIONS(335),
    [anon_sym_AT] = ACTIONS(335),
    [anon_sym_CARET] = ACTIONS(333),
    [anon_sym_BQUOTE] = ACTIONS(335),
    [anon_sym_SQUOTE] = ACTIONS(335),
    [anon_sym_BANG] = ACTIONS(333),
    [anon_sym_TILDE] = ACTIONS(333),
    [anon_sym_PIPE] = ACTIONS(333),
    [anon_sym_AMP] = ACTIONS(333),
    [anon_sym_EQ2] = ACTIONS(333),
  },
  [87] = {
    [ts_builtin_sym_end] = ACTIONS(293),
    [sym_identifier] = ACTIONS(291),
    [anon_sym_pub] = ACTIONS(291),
    [anon_sym_class] = ACTIONS(291),
    [anon_sym_extension] = ACTIONS(291),
    [anon_sym_for] = ACTIONS(291),
    [anon_sym_interface] = ACTIONS(291),
    [anon_sym_impl] = ACTIONS(291),
    [anon_sym_fn] = ACTIONS(291),
    [anon_sym_DASH_GT] = ACTIONS(293),
    [anon_sym_LT] = ACTIONS(291),
    [anon_sym_COMMA] = ACTIONS(293),
    [anon_sym_GT] = ACTIONS(291),
    [anon_sym_as] = ACTIONS(291),
    [anon_sym_break] = ACTIONS(291),
    [anon_sym_continue] = ACTIONS(291),
    [anon_sym_else] = ACTIONS(291),
    [anon_sym_enum] = ACTIONS(291),
    [anon_sym_if] = ACTIONS(291),
    [anon_sym_import] = ACTIONS(291),
    [anon_sym_in] = ACTIONS(291),
    [anon_sym_let] = ACTIONS(291),
    [anon_sym_loop] = ACTIONS(291),
    [anon_sym_match] = ACTIONS(291),
    [anon_sym_mut] = ACTIONS(291),
    [anon_sym_ref] = ACTIONS(291),
    [anon_sym_return] = ACTIONS(291),
    [anon_sym_self] = ACTIONS(291),
    [anon_sym_while] = ACTIONS(291),
    [anon_sym_is] = ACTIONS(291),
    [anon_sym_SEMI] = ACTIONS(293),
    [anon_sym_COLON] = ACTIONS(291),
    [anon_sym_COLON_COLON] = ACTIONS(293),
    [anon_sym_DOT] = ACTIONS(291),
    [anon_sym_LPAREN] = ACTIONS(293),
    [anon_sym_LBRACK] = ACTIONS(293),
    [anon_sym_LBRACE] = ACTIONS(293),
    [sym_number] = ACTIONS(293),
    [anon_sym_true] = ACTIONS(291),
    [anon_sym_false] = ACTIONS(291),
    [anon_sym_DQUOTE] = ACTIONS(293),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(293),
    [anon_sym_BANG_EQ] = ACTIONS(293),
    [anon_sym_PLUS_EQ] = ACTIONS(293),
    [anon_sym_DASH_EQ] = ACTIONS(293),
    [anon_sym_EQ] = ACTIONS(293),
    [anon_sym_STAR_EQ] = ACTIONS(293),
    [anon_sym_SLASH_EQ] = ACTIONS(293),
    [anon_sym_GT2] = ACTIONS(293),
    [anon_sym_EQ_GT] = ACTIONS(293),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(293),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(293),
    [anon_sym_DOT_DOT] = ACTIONS(291),
    [anon_sym_LT_EQ] = ACTIONS(293),
    [anon_sym_GT_EQ] = ACTIONS(293),
    [anon_sym_PIPE_PIPE] = ACTIONS(293),
    [anon_sym_PIPE_EQ] = ACTIONS(293),
    [anon_sym_AMP_AMP] = ACTIONS(293),
    [anon_sym_AMP_EQ] = ACTIONS(293),
    [anon_sym_TILDE_EQ] = ACTIONS(293),
    [anon_sym_CARET_EQ] = ACTIONS(293),
    [anon_sym_STAR] = ACTIONS(291),
    [anon_sym_PLUS] = ACTIONS(291),
    [anon_sym_DASH] = ACTIONS(291),
    [anon_sym_SLASH] = ACTIONS(291),
    [anon_sym_PERCENT] = ACTIONS(293),
    [anon_sym_DOLLAR] = ACTIONS(293),
    [anon_sym_POUND] = ACTIONS(293),
    [anon_sym_AT] = ACTIONS(293),
    [anon_sym_CARET] = ACTIONS(291),
    [anon_sym_BQUOTE] = ACTIONS(293),
    [anon_sym_SQUOTE] = ACTIONS(293),
    [anon_sym_BANG] = ACTIONS(291),
    [anon_sym_TILDE] = ACTIONS(291),
    [anon_sym_PIPE] = ACTIONS(291),
    [anon_sym_AMP] = ACTIONS(291),
    [anon_sym_EQ2] = ACTIONS(291),
  },
  [88] = {
    [ts_builtin_sym_end] = ACTIONS(245),
    [sym_identifier] = ACTIONS(243),
    [anon_sym_pub] = ACTIONS(243),
    [anon_sym_class] = ACTIONS(243),
    [anon_sym_extension] = ACTIONS(243),
    [anon_sym_for] = ACTIONS(243),
    [anon_sym_interface] = ACTIONS(243),
    [anon_sym_impl] = ACTIONS(243),
    [anon_sym_fn] = ACTIONS(243),
    [anon_sym_DASH_GT] = ACTIONS(245),
    [anon_sym_LT] = ACTIONS(243),
    [anon_sym_COMMA] = ACTIONS(245),
    [anon_sym_GT] = ACTIONS(243),
    [anon_sym_as] = ACTIONS(243),
    [anon_sym_break] = ACTIONS(243),
    [anon_sym_continue] = ACTIONS(243),
    [anon_sym_else] = ACTIONS(243),
    [anon_sym_enum] = ACTIONS(243),
    [anon_sym_if] = ACTIONS(243),
    [anon_sym_import] = ACTIONS(243),
    [anon_sym_in] = ACTIONS(243),
    [anon_sym_let] = ACTIONS(243),
    [anon_sym_loop] = ACTIONS(243),
    [anon_sym_match] = ACTIONS(243),
    [anon_sym_mut] = ACTIONS(243),
    [anon_sym_ref] = ACTIONS(243),
    [anon_sym_return] = ACTIONS(243),
    [anon_sym_self] = ACTIONS(243),
    [anon_sym_while] = ACTIONS(243),
    [anon_sym_is] = ACTIONS(243),
    [anon_sym_SEMI] = ACTIONS(245),
    [anon_sym_COLON] = ACTIONS(243),
    [anon_sym_COLON_COLON] = ACTIONS(245),
    [anon_sym_DOT] = ACTIONS(243),
    [anon_sym_LPAREN] = ACTIONS(245),
    [anon_sym_LBRACK] = ACTIONS(245),
    [anon_sym_LBRACE] = ACTIONS(245),
    [sym_number] = ACTIONS(245),
    [anon_sym_true] = ACTIONS(243),
    [anon_sym_false] = ACTIONS(243),
    [anon_sym_DQUOTE] = ACTIONS(245),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(245),
    [anon_sym_BANG_EQ] = ACTIONS(245),
    [anon_sym_PLUS_EQ] = ACTIONS(245),
    [anon_sym_DASH_EQ] = ACTIONS(245),
    [anon_sym_EQ] = ACTIONS(245),
    [anon_sym_STAR_EQ] = ACTIONS(245),
    [anon_sym_SLASH_EQ] = ACTIONS(245),
    [anon_sym_GT2] = ACTIONS(245),
    [anon_sym_EQ_GT] = ACTIONS(245),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(245),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(245),
    [anon_sym_DOT_DOT] = ACTIONS(243),
    [anon_sym_LT_EQ] = ACTIONS(245),
    [anon_sym_GT_EQ] = ACTIONS(245),
    [anon_sym_PIPE_PIPE] = ACTIONS(245),
    [anon_sym_PIPE_EQ] = ACTIONS(245),
    [anon_sym_AMP_AMP] = ACTIONS(245),
    [anon_sym_AMP_EQ] = ACTIONS(245),
    [anon_sym_TILDE_EQ] = ACTIONS(245),
    [anon_sym_CARET_EQ] = ACTIONS(245),
    [anon_sym_STAR] = ACTIONS(243),
    [anon_sym_PLUS] = ACTIONS(243),
    [anon_sym_DASH] = ACTIONS(243),
    [anon_sym_SLASH] = ACTIONS(243),
    [anon_sym_PERCENT] = ACTIONS(245),
    [anon_sym_DOLLAR] = ACTIONS(245),
    [anon_sym_POUND] = ACTIONS(245),
    [anon_sym_AT] = ACTIONS(245),
    [anon_sym_CARET] = ACTIONS(243),
    [anon_sym_BQUOTE] = ACTIONS(245),
    [anon_sym_SQUOTE] = ACTIONS(245),
    [anon_sym_BANG] = ACTIONS(243),
    [anon_sym_TILDE] = ACTIONS(243),
    [anon_sym_PIPE] = ACTIONS(243),
    [anon_sym_AMP] = ACTIONS(243),
    [anon_sym_EQ2] = ACTIONS(243),
  },
  [89] = {
    [ts_builtin_sym_end] = ACTIONS(257),
    [sym_identifier] = ACTIONS(255),
    [anon_sym_pub] = ACTIONS(255),
    [anon_sym_class] = ACTIONS(255),
    [anon_sym_extension] = ACTIONS(255),
    [anon_sym_for] = ACTIONS(255),
    [anon_sym_interface] = ACTIONS(255),
    [anon_sym_impl] = ACTIONS(255),
    [anon_sym_fn] = ACTIONS(255),
    [anon_sym_DASH_GT] = ACTIONS(257),
    [anon_sym_LT] = ACTIONS(255),
    [anon_sym_COMMA] = ACTIONS(257),
    [anon_sym_GT] = ACTIONS(255),
    [anon_sym_as] = ACTIONS(255),
    [anon_sym_break] = ACTIONS(255),
    [anon_sym_continue] = ACTIONS(255),
    [anon_sym_else] = ACTIONS(255),
    [anon_sym_enum] = ACTIONS(255),
    [anon_sym_if] = ACTIONS(255),
    [anon_sym_import] = ACTIONS(255),
    [anon_sym_in] = ACTIONS(255),
    [anon_sym_let] = ACTIONS(255),
    [anon_sym_loop] = ACTIONS(255),
    [anon_sym_match] = ACTIONS(255),
    [anon_sym_mut] = ACTIONS(255),
    [anon_sym_ref] = ACTIONS(255),
    [anon_sym_return] = ACTIONS(255),
    [anon_sym_self] = ACTIONS(255),
    [anon_sym_while] = ACTIONS(255),
    [anon_sym_is] = ACTIONS(255),
    [anon_sym_SEMI] = ACTIONS(257),
    [anon_sym_COLON] = ACTIONS(255),
    [anon_sym_COLON_COLON] = ACTIONS(257),
    [anon_sym_DOT] = ACTIONS(255),
    [anon_sym_LPAREN] = ACTIONS(257),
    [anon_sym_LBRACK] = ACTIONS(257),
    [anon_sym_LBRACE] = ACTIONS(257),
    [sym_number] = ACTIONS(257),
    [anon_sym_true] = ACTIONS(255),
    [anon_sym_false] = ACTIONS(255),
    [anon_sym_DQUOTE] = ACTIONS(257),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(257),
    [anon_sym_BANG_EQ] = ACTIONS(257),
    [anon_sym_PLUS_EQ] = ACTIONS(257),
    [anon_sym_DASH_EQ] = ACTIONS(257),
    [anon_sym_EQ] = ACTIONS(257),
    [anon_sym_STAR_EQ] = ACTIONS(257),
    [anon_sym_SLASH_EQ] = ACTIONS(257),
    [anon_sym_GT2] = ACTIONS(257),
    [anon_sym_EQ_GT] = ACTIONS(257),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(257),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(257),
    [anon_sym_DOT_DOT] = ACTIONS(255),
    [anon_sym_LT_EQ] = ACTIONS(257),
    [anon_sym_GT_EQ] = ACTIONS(257),
    [anon_sym_PIPE_PIPE] = ACTIONS(257),
    [anon_sym_PIPE_EQ] = ACTIONS(257),
    [anon_sym_AMP_AMP] = ACTIONS(257),
    [anon_sym_AMP_EQ] = ACTIONS(257),
    [anon_sym_TILDE_EQ] = ACTIONS(257),
    [anon_sym_CARET_EQ] = ACTIONS(257),
    [anon_sym_STAR] = ACTIONS(255),
    [anon_sym_PLUS] = ACTIONS(255),
    [anon_sym_DASH] = ACTIONS(255),
    [anon_sym_SLASH] = ACTIONS(255),
    [anon_sym_PERCENT] = ACTIONS(257),
    [anon_sym_DOLLAR] = ACTIONS(257),
    [anon_sym_POUND] = ACTIONS(257),
    [anon_sym_AT] = ACTIONS(257),
    [anon_sym_CARET] = ACTIONS(255),
    [anon_sym_BQUOTE] = ACTIONS(257),
    [anon_sym_SQUOTE] = ACTIONS(257),
    [anon_sym_BANG] = ACTIONS(255),
    [anon_sym_TILDE] = ACTIONS(255),
    [anon_sym_PIPE] = ACTIONS(255),
    [anon_sym_AMP] = ACTIONS(255),
    [anon_sym_EQ2] = ACTIONS(255),
  },
  [90] = {
    [ts_builtin_sym_end] = ACTIONS(339),
    [sym_identifier] = ACTIONS(337),
    [anon_sym_pub] = ACTIONS(337),
    [anon_sym_class] = ACTIONS(337),
    [anon_sym_extension] = ACTIONS(337),
    [anon_sym_for] = ACTIONS(337),
    [anon_sym_interface] = ACTIONS(337),
    [anon_sym_impl] = ACTIONS(337),
    [anon_sym_fn] = ACTIONS(337),
    [anon_sym_DASH_GT] = ACTIONS(339),
    [anon_sym_LT] = ACTIONS(337),
    [anon_sym_COMMA] = ACTIONS(339),
    [anon_sym_GT] = ACTIONS(337),
    [anon_sym_as] = ACTIONS(337),
    [anon_sym_break] = ACTIONS(337),
    [anon_sym_continue] = ACTIONS(337),
    [anon_sym_else] = ACTIONS(337),
    [anon_sym_enum] = ACTIONS(337),
    [anon_sym_if] = ACTIONS(337),
    [anon_sym_import] = ACTIONS(337),
    [anon_sym_in] = ACTIONS(337),
    [anon_sym_let] = ACTIONS(337),
    [anon_sym_loop] = ACTIONS(337),
    [anon_sym_match] = ACTIONS(337),
    [anon_sym_mut] = ACTIONS(337),
    [anon_sym_ref] = ACTIONS(337),
    [anon_sym_return] = ACTIONS(337),
    [anon_sym_self] = ACTIONS(337),
    [anon_sym_while] = ACTIONS(337),
    [anon_sym_is] = ACTIONS(337),
    [anon_sym_SEMI] = ACTIONS(339),
    [anon_sym_COLON] = ACTIONS(337),
    [anon_sym_COLON_COLON] = ACTIONS(339),
    [anon_sym_DOT] = ACTIONS(337),
    [anon_sym_LPAREN] = ACTIONS(339),
    [anon_sym_LBRACK] = ACTIONS(339),
    [anon_sym_LBRACE] = ACTIONS(339),
    [sym_number] = ACTIONS(339),
    [anon_sym_true] = ACTIONS(337),
    [anon_sym_false] = ACTIONS(337),
    [anon_sym_DQUOTE] = ACTIONS(339),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(339),
    [anon_sym_BANG_EQ] = ACTIONS(339),
    [anon_sym_PLUS_EQ] = ACTIONS(339),
    [anon_sym_DASH_EQ] = ACTIONS(339),
    [anon_sym_EQ] = ACTIONS(339),
    [anon_sym_STAR_EQ] = ACTIONS(339),
    [anon_sym_SLASH_EQ] = ACTIONS(339),
    [anon_sym_GT2] = ACTIONS(339),
    [anon_sym_EQ_GT] = ACTIONS(339),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(339),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(339),
    [anon_sym_DOT_DOT] = ACTIONS(337),
    [anon_sym_LT_EQ] = ACTIONS(339),
    [anon_sym_GT_EQ] = ACTIONS(339),
    [anon_sym_PIPE_PIPE] = ACTIONS(339),
    [anon_sym_PIPE_EQ] = ACTIONS(339),
    [anon_sym_AMP_AMP] = ACTIONS(339),
    [anon_sym_AMP_EQ] = ACTIONS(339),
    [anon_sym_TILDE_EQ] = ACTIONS(339),
    [anon_sym_CARET_EQ] = ACTIONS(339),
    [anon_sym_STAR] = ACTIONS(337),
    [anon_sym_PLUS] = ACTIONS(337),
    [anon_sym_DASH] = ACTIONS(337),
    [anon_sym_SLASH] = ACTIONS(337),
    [anon_sym_PERCENT] = ACTIONS(339),
    [anon_sym_DOLLAR] = ACTIONS(339),
    [anon_sym_POUND] = ACTIONS(339),
    [anon_sym_AT] = ACTIONS(339),
    [anon_sym_CARET] = ACTIONS(337),
    [anon_sym_BQUOTE] = ACTIONS(339),
    [anon_sym_SQUOTE] = ACTIONS(339),
    [anon_sym_BANG] = ACTIONS(337),
    [anon_sym_TILDE] = ACTIONS(337),
    [anon_sym_PIPE] = ACTIONS(337),
    [anon_sym_AMP] = ACTIONS(337),
    [anon_sym_EQ2] = ACTIONS(337),
  },
  [91] = {
    [ts_builtin_sym_end] = ACTIONS(281),
    [sym_identifier] = ACTIONS(279),
    [anon_sym_pub] = ACTIONS(279),
    [anon_sym_class] = ACTIONS(279),
    [anon_sym_extension] = ACTIONS(279),
    [anon_sym_for] = ACTIONS(279),
    [anon_sym_interface] = ACTIONS(279),
    [anon_sym_impl] = ACTIONS(279),
    [anon_sym_fn] = ACTIONS(279),
    [anon_sym_DASH_GT] = ACTIONS(281),
    [anon_sym_LT] = ACTIONS(279),
    [anon_sym_COMMA] = ACTIONS(281),
    [anon_sym_GT] = ACTIONS(279),
    [anon_sym_as] = ACTIONS(279),
    [anon_sym_break] = ACTIONS(279),
    [anon_sym_continue] = ACTIONS(279),
    [anon_sym_else] = ACTIONS(279),
    [anon_sym_enum] = ACTIONS(279),
    [anon_sym_if] = ACTIONS(279),
    [anon_sym_import] = ACTIONS(279),
    [anon_sym_in] = ACTIONS(279),
    [anon_sym_let] = ACTIONS(279),
    [anon_sym_loop] = ACTIONS(279),
    [anon_sym_match] = ACTIONS(279),
    [anon_sym_mut] = ACTIONS(279),
    [anon_sym_ref] = ACTIONS(279),
    [anon_sym_return] = ACTIONS(279),
    [anon_sym_self] = ACTIONS(279),
    [anon_sym_while] = ACTIONS(279),
    [anon_sym_is] = ACTIONS(279),
    [anon_sym_SEMI] = ACTIONS(281),
    [anon_sym_COLON] = ACTIONS(279),
    [anon_sym_COLON_COLON] = ACTIONS(281),
    [anon_sym_DOT] = ACTIONS(279),
    [anon_sym_LPAREN] = ACTIONS(281),
    [anon_sym_LBRACK] = ACTIONS(281),
    [anon_sym_LBRACE] = ACTIONS(281),
    [sym_number] = ACTIONS(281),
    [anon_sym_true] = ACTIONS(279),
    [anon_sym_false] = ACTIONS(279),
    [anon_sym_DQUOTE] = ACTIONS(281),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(281),
    [anon_sym_BANG_EQ] = ACTIONS(281),
    [anon_sym_PLUS_EQ] = ACTIONS(281),
    [anon_sym_DASH_EQ] = ACTIONS(281),
    [anon_sym_EQ] = ACTIONS(281),
    [anon_sym_STAR_EQ] = ACTIONS(281),
    [anon_sym_SLASH_EQ] = ACTIONS(281),
    [anon_sym_GT2] = ACTIONS(281),
    [anon_sym_EQ_GT] = ACTIONS(281),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(281),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(281),
    [anon_sym_DOT_DOT] = ACTIONS(279),
    [anon_sym_LT_EQ] = ACTIONS(281),
    [anon_sym_GT_EQ] = ACTIONS(281),
    [anon_sym_PIPE_PIPE] = ACTIONS(281),
    [anon_sym_PIPE_EQ] = ACTIONS(281),
    [anon_sym_AMP_AMP] = ACTIONS(281),
    [anon_sym_AMP_EQ] = ACTIONS(281),
    [anon_sym_TILDE_EQ] = ACTIONS(281),
    [anon_sym_CARET_EQ] = ACTIONS(281),
    [anon_sym_STAR] = ACTIONS(279),
    [anon_sym_PLUS] = ACTIONS(279),
    [anon_sym_DASH] = ACTIONS(279),
    [anon_sym_SLASH] = ACTIONS(279),
    [anon_sym_PERCENT] = ACTIONS(281),
    [anon_sym_DOLLAR] = ACTIONS(281),
    [anon_sym_POUND] = ACTIONS(281),
    [anon_sym_AT] = ACTIONS(281),
    [anon_sym_CARET] = ACTIONS(279),
    [anon_sym_BQUOTE] = ACTIONS(281),
    [anon_sym_SQUOTE] = ACTIONS(281),
    [anon_sym_BANG] = ACTIONS(279),
    [anon_sym_TILDE] = ACTIONS(279),
    [anon_sym_PIPE] = ACTIONS(279),
    [anon_sym_AMP] = ACTIONS(279),
    [anon_sym_EQ2] = ACTIONS(279),
  },
  [92] = {
    [ts_builtin_sym_end] = ACTIONS(253),
    [sym_identifier] = ACTIONS(251),
    [anon_sym_pub] = ACTIONS(251),
    [anon_sym_class] = ACTIONS(251),
    [anon_sym_extension] = ACTIONS(251),
    [anon_sym_for] = ACTIONS(251),
    [anon_sym_interface] = ACTIONS(251),
    [anon_sym_impl] = ACTIONS(251),
    [anon_sym_fn] = ACTIONS(251),
    [anon_sym_DASH_GT] = ACTIONS(253),
    [anon_sym_LT] = ACTIONS(251),
    [anon_sym_COMMA] = ACTIONS(253),
    [anon_sym_GT] = ACTIONS(251),
    [anon_sym_as] = ACTIONS(251),
    [anon_sym_break] = ACTIONS(251),
    [anon_sym_continue] = ACTIONS(251),
    [anon_sym_else] = ACTIONS(251),
    [anon_sym_enum] = ACTIONS(251),
    [anon_sym_if] = ACTIONS(251),
    [anon_sym_import] = ACTIONS(251),
    [anon_sym_in] = ACTIONS(251),
    [anon_sym_let] = ACTIONS(251),
    [anon_sym_loop] = ACTIONS(251),
    [anon_sym_match] = ACTIONS(251),
    [anon_sym_mut] = ACTIONS(251),
    [anon_sym_ref] = ACTIONS(251),
    [anon_sym_return] = ACTIONS(251),
    [anon_sym_self] = ACTIONS(251),
    [anon_sym_while] = ACTIONS(251),
    [anon_sym_is] = ACTIONS(251),
    [anon_sym_SEMI] = ACTIONS(253),
    [anon_sym_COLON] = ACTIONS(251),
    [anon_sym_COLON_COLON] = ACTIONS(253),
    [anon_sym_DOT] = ACTIONS(251),
    [anon_sym_LPAREN] = ACTIONS(253),
    [anon_sym_LBRACK] = ACTIONS(253),
    [anon_sym_LBRACE] = ACTIONS(253),
    [sym_number] = ACTIONS(253),
    [anon_sym_true] = ACTIONS(251),
    [anon_sym_false] = ACTIONS(251),
    [anon_sym_DQUOTE] = ACTIONS(253),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(253),
    [anon_sym_BANG_EQ] = ACTIONS(253),
    [anon_sym_PLUS_EQ] = ACTIONS(253),
    [anon_sym_DASH_EQ] = ACTIONS(253),
    [anon_sym_EQ] = ACTIONS(253),
    [anon_sym_STAR_EQ] = ACTIONS(253),
    [anon_sym_SLASH_EQ] = ACTIONS(253),
    [anon_sym_GT2] = ACTIONS(253),
    [anon_sym_EQ_GT] = ACTIONS(253),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(253),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(253),
    [anon_sym_DOT_DOT] = ACTIONS(251),
    [anon_sym_LT_EQ] = ACTIONS(253),
    [anon_sym_GT_EQ] = ACTIONS(253),
    [anon_sym_PIPE_PIPE] = ACTIONS(253),
    [anon_sym_PIPE_EQ] = ACTIONS(253),
    [anon_sym_AMP_AMP] = ACTIONS(253),
    [anon_sym_AMP_EQ] = ACTIONS(253),
    [anon_sym_TILDE_EQ] = ACTIONS(253),
    [anon_sym_CARET_EQ] = ACTIONS(253),
    [anon_sym_STAR] = ACTIONS(251),
    [anon_sym_PLUS] = ACTIONS(251),
    [anon_sym_DASH] = ACTIONS(251),
    [anon_sym_SLASH] = ACTIONS(251),
    [anon_sym_PERCENT] = ACTIONS(253),
    [anon_sym_DOLLAR] = ACTIONS(253),
    [anon_sym_POUND] = ACTIONS(253),
    [anon_sym_AT] = ACTIONS(253),
    [anon_sym_CARET] = ACTIONS(251),
    [anon_sym_BQUOTE] = ACTIONS(253),
    [anon_sym_SQUOTE] = ACTIONS(253),
    [anon_sym_BANG] = ACTIONS(251),
    [anon_sym_TILDE] = ACTIONS(251),
    [anon_sym_PIPE] = ACTIONS(251),
    [anon_sym_AMP] = ACTIONS(251),
    [anon_sym_EQ2] = ACTIONS(251),
  },
  [93] = {
    [ts_builtin_sym_end] = ACTIONS(389),
    [sym_identifier] = ACTIONS(387),
    [anon_sym_pub] = ACTIONS(387),
    [anon_sym_class] = ACTIONS(387),
    [anon_sym_extension] = ACTIONS(387),
    [anon_sym_for] = ACTIONS(387),
    [anon_sym_interface] = ACTIONS(387),
    [anon_sym_impl] = ACTIONS(387),
    [anon_sym_fn] = ACTIONS(387),
    [anon_sym_DASH_GT] = ACTIONS(389),
    [anon_sym_LT] = ACTIONS(387),
    [anon_sym_COMMA] = ACTIONS(389),
    [anon_sym_GT] = ACTIONS(387),
    [anon_sym_as] = ACTIONS(387),
    [anon_sym_break] = ACTIONS(387),
    [anon_sym_continue] = ACTIONS(387),
    [anon_sym_else] = ACTIONS(387),
    [anon_sym_enum] = ACTIONS(387),
    [anon_sym_if] = ACTIONS(387),
    [anon_sym_import] = ACTIONS(387),
    [anon_sym_in] = ACTIONS(387),
    [anon_sym_let] = ACTIONS(387),
    [anon_sym_loop] = ACTIONS(387),
    [anon_sym_match] = ACTIONS(387),
    [anon_sym_mut] = ACTIONS(387),
    [anon_sym_ref] = ACTIONS(387),
    [anon_sym_return] = ACTIONS(387),
    [anon_sym_self] = ACTIONS(387),
    [anon_sym_while] = ACTIONS(387),
    [anon_sym_is] = ACTIONS(387),
    [anon_sym_SEMI] = ACTIONS(389),
    [anon_sym_COLON] = ACTIONS(387),
    [anon_sym_COLON_COLON] = ACTIONS(389),
    [anon_sym_DOT] = ACTIONS(387),
    [anon_sym_LPAREN] = ACTIONS(389),
    [anon_sym_LBRACK] = ACTIONS(389),
    [anon_sym_LBRACE] = ACTIONS(389),
    [sym_number] = ACTIONS(389),
    [anon_sym_true] = ACTIONS(387),
    [anon_sym_false] = ACTIONS(387),
    [anon_sym_DQUOTE] = ACTIONS(389),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(389),
    [anon_sym_BANG_EQ] = ACTIONS(389),
    [anon_sym_PLUS_EQ] = ACTIONS(389),
    [anon_sym_DASH_EQ] = ACTIONS(389),
    [anon_sym_EQ] = ACTIONS(389),
    [anon_sym_STAR_EQ] = ACTIONS(389),
    [anon_sym_SLASH_EQ] = ACTIONS(389),
    [anon_sym_GT2] = ACTIONS(389),
    [anon_sym_EQ_GT] = ACTIONS(389),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(389),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(389),
    [anon_sym_DOT_DOT] = ACTIONS(387),
    [anon_sym_LT_EQ] = ACTIONS(389),
    [anon_sym_GT_EQ] = ACTIONS(389),
    [anon_sym_PIPE_PIPE] = ACTIONS(389),
    [anon_sym_PIPE_EQ] = ACTIONS(389),
    [anon_sym_AMP_AMP] = ACTIONS(389),
    [anon_sym_AMP_EQ] = ACTIONS(389),
    [anon_sym_TILDE_EQ] = ACTIONS(389),
    [anon_sym_CARET_EQ] = ACTIONS(389),
    [anon_sym_STAR] = ACTIONS(387),
    [anon_sym_PLUS] = ACTIONS(387),
    [anon_sym_DASH] = ACTIONS(387),
    [anon_sym_SLASH] = ACTIONS(387),
    [anon_sym_PERCENT] = ACTIONS(389),
    [anon_sym_DOLLAR] = ACTIONS(389),
    [anon_sym_POUND] = ACTIONS(389),
    [anon_sym_AT] = ACTIONS(389),
    [anon_sym_CARET] = ACTIONS(387),
    [anon_sym_BQUOTE] = ACTIONS(389),
    [anon_sym_SQUOTE] = ACTIONS(389),
    [anon_sym_BANG] = ACTIONS(387),
    [anon_sym_TILDE] = ACTIONS(387),
    [anon_sym_PIPE] = ACTIONS(387),
    [anon_sym_AMP] = ACTIONS(387),
    [anon_sym_EQ2] = ACTIONS(387),
  },
  [94] = {
    [ts_builtin_sym_end] = ACTIONS(277),
    [sym_identifier] = ACTIONS(275),
    [anon_sym_pub] = ACTIONS(275),
    [anon_sym_class] = ACTIONS(275),
    [anon_sym_extension] = ACTIONS(275),
    [anon_sym_for] = ACTIONS(275),
    [anon_sym_interface] = ACTIONS(275),
    [anon_sym_impl] = ACTIONS(275),
    [anon_sym_fn] = ACTIONS(275),
    [anon_sym_DASH_GT] = ACTIONS(277),
    [anon_sym_LT] = ACTIONS(275),
    [anon_sym_COMMA] = ACTIONS(277),
    [anon_sym_GT] = ACTIONS(275),
    [anon_sym_as] = ACTIONS(275),
    [anon_sym_break] = ACTIONS(275),
    [anon_sym_continue] = ACTIONS(275),
    [anon_sym_else] = ACTIONS(275),
    [anon_sym_enum] = ACTIONS(275),
    [anon_sym_if] = ACTIONS(275),
    [anon_sym_import] = ACTIONS(275),
    [anon_sym_in] = ACTIONS(275),
    [anon_sym_let] = ACTIONS(275),
    [anon_sym_loop] = ACTIONS(275),
    [anon_sym_match] = ACTIONS(275),
    [anon_sym_mut] = ACTIONS(275),
    [anon_sym_ref] = ACTIONS(275),
    [anon_sym_return] = ACTIONS(275),
    [anon_sym_self] = ACTIONS(275),
    [anon_sym_while] = ACTIONS(275),
    [anon_sym_is] = ACTIONS(275),
    [anon_sym_SEMI] = ACTIONS(277),
    [anon_sym_COLON] = ACTIONS(275),
    [anon_sym_COLON_COLON] = ACTIONS(277),
    [anon_sym_DOT] = ACTIONS(275),
    [anon_sym_LPAREN] = ACTIONS(277),
    [anon_sym_LBRACK] = ACTIONS(277),
    [anon_sym_LBRACE] = ACTIONS(277),
    [sym_number] = ACTIONS(277),
    [anon_sym_true] = ACTIONS(275),
    [anon_sym_false] = ACTIONS(275),
    [anon_sym_DQUOTE] = ACTIONS(277),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(277),
    [anon_sym_BANG_EQ] = ACTIONS(277),
    [anon_sym_PLUS_EQ] = ACTIONS(277),
    [anon_sym_DASH_EQ] = ACTIONS(277),
    [anon_sym_EQ] = ACTIONS(277),
    [anon_sym_STAR_EQ] = ACTIONS(277),
    [anon_sym_SLASH_EQ] = ACTIONS(277),
    [anon_sym_GT2] = ACTIONS(277),
    [anon_sym_EQ_GT] = ACTIONS(277),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(277),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(277),
    [anon_sym_DOT_DOT] = ACTIONS(275),
    [anon_sym_LT_EQ] = ACTIONS(277),
    [anon_sym_GT_EQ] = ACTIONS(277),
    [anon_sym_PIPE_PIPE] = ACTIONS(277),
    [anon_sym_PIPE_EQ] = ACTIONS(277),
    [anon_sym_AMP_AMP] = ACTIONS(277),
    [anon_sym_AMP_EQ] = ACTIONS(277),
    [anon_sym_TILDE_EQ] = ACTIONS(277),
    [anon_sym_CARET_EQ] = ACTIONS(277),
    [anon_sym_STAR] = ACTIONS(275),
    [anon_sym_PLUS] = ACTIONS(275),
    [anon_sym_DASH] = ACTIONS(275),
    [anon_sym_SLASH] = ACTIONS(275),
    [anon_sym_PERCENT] = ACTIONS(277),
    [anon_sym_DOLLAR] = ACTIONS(277),
    [anon_sym_POUND] = ACTIONS(277),
    [anon_sym_AT] = ACTIONS(277),
    [anon_sym_CARET] = ACTIONS(275),
    [anon_sym_BQUOTE] = ACTIONS(277),
    [anon_sym_SQUOTE] = ACTIONS(277),
    [anon_sym_BANG] = ACTIONS(275),
    [anon_sym_TILDE] = ACTIONS(275),
    [anon_sym_PIPE] = ACTIONS(275),
    [anon_sym_AMP] = ACTIONS(275),
    [anon_sym_EQ2] = ACTIONS(275),
  },
  [95] = {
    [ts_builtin_sym_end] = ACTIONS(273),
    [sym_identifier] = ACTIONS(271),
    [anon_sym_pub] = ACTIONS(271),
    [anon_sym_class] = ACTIONS(271),
    [anon_sym_extension] = ACTIONS(271),
    [anon_sym_for] = ACTIONS(271),
    [anon_sym_interface] = ACTIONS(271),
    [anon_sym_impl] = ACTIONS(271),
    [anon_sym_fn] = ACTIONS(271),
    [anon_sym_DASH_GT] = ACTIONS(273),
    [anon_sym_LT] = ACTIONS(271),
    [anon_sym_COMMA] = ACTIONS(273),
    [anon_sym_GT] = ACTIONS(271),
    [anon_sym_as] = ACTIONS(271),
    [anon_sym_break] = ACTIONS(271),
    [anon_sym_continue] = ACTIONS(271),
    [anon_sym_else] = ACTIONS(271),
    [anon_sym_enum] = ACTIONS(271),
    [anon_sym_if] = ACTIONS(271),
    [anon_sym_import] = ACTIONS(271),
    [anon_sym_in] = ACTIONS(271),
    [anon_sym_let] = ACTIONS(271),
    [anon_sym_loop] = ACTIONS(271),
    [anon_sym_match] = ACTIONS(271),
    [anon_sym_mut] = ACTIONS(271),
    [anon_sym_ref] = ACTIONS(271),
    [anon_sym_return] = ACTIONS(271),
    [anon_sym_self] = ACTIONS(271),
    [anon_sym_while] = ACTIONS(271),
    [anon_sym_is] = ACTIONS(271),
    [anon_sym_SEMI] = ACTIONS(273),
    [anon_sym_COLON] = ACTIONS(271),
    [anon_sym_COLON_COLON] = ACTIONS(273),
    [anon_sym_DOT] = ACTIONS(271),
    [anon_sym_LPAREN] = ACTIONS(273),
    [anon_sym_LBRACK] = ACTIONS(273),
    [anon_sym_LBRACE] = ACTIONS(273),
    [sym_number] = ACTIONS(273),
    [anon_sym_true] = ACTIONS(271),
    [anon_sym_false] = ACTIONS(271),
    [anon_sym_DQUOTE] = ACTIONS(273),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(273),
    [anon_sym_BANG_EQ] = ACTIONS(273),
    [anon_sym_PLUS_EQ] = ACTIONS(273),
    [anon_sym_DASH_EQ] = ACTIONS(273),
    [anon_sym_EQ] = ACTIONS(273),
    [anon_sym_STAR_EQ] = ACTIONS(273),
    [anon_sym_SLASH_EQ] = ACTIONS(273),
    [anon_sym_GT2] = ACTIONS(273),
    [anon_sym_EQ_GT] = ACTIONS(273),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(273),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(273),
    [anon_sym_DOT_DOT] = ACTIONS(271),
    [anon_sym_LT_EQ] = ACTIONS(273),
    [anon_sym_GT_EQ] = ACTIONS(273),
    [anon_sym_PIPE_PIPE] = ACTIONS(273),
    [anon_sym_PIPE_EQ] = ACTIONS(273),
    [anon_sym_AMP_AMP] = ACTIONS(273),
    [anon_sym_AMP_EQ] = ACTIONS(273),
    [anon_sym_TILDE_EQ] = ACTIONS(273),
    [anon_sym_CARET_EQ] = ACTIONS(273),
    [anon_sym_STAR] = ACTIONS(271),
    [anon_sym_PLUS] = ACTIONS(271),
    [anon_sym_DASH] = ACTIONS(271),
    [anon_sym_SLASH] = ACTIONS(271),
    [anon_sym_PERCENT] = ACTIONS(273),
    [anon_sym_DOLLAR] = ACTIONS(273),
    [anon_sym_POUND] = ACTIONS(273),
    [anon_sym_AT] = ACTIONS(273),
    [anon_sym_CARET] = ACTIONS(271),
    [anon_sym_BQUOTE] = ACTIONS(273),
    [anon_sym_SQUOTE] = ACTIONS(273),
    [anon_sym_BANG] = ACTIONS(271),
    [anon_sym_TILDE] = ACTIONS(271),
    [anon_sym_PIPE] = ACTIONS(271),
    [anon_sym_AMP] = ACTIONS(271),
    [anon_sym_EQ2] = ACTIONS(271),
  },
  [96] = {
    [ts_builtin_sym_end] = ACTIONS(395),
    [sym_identifier] = ACTIONS(393),
    [anon_sym_pub] = ACTIONS(393),
    [anon_sym_class] = ACTIONS(393),
    [anon_sym_extension] = ACTIONS(393),
    [anon_sym_for] = ACTIONS(393),
    [anon_sym_interface] = ACTIONS(393),
    [anon_sym_impl] = ACTIONS(393),
    [anon_sym_fn] = ACTIONS(393),
    [anon_sym_DASH_GT] = ACTIONS(395),
    [anon_sym_LT] = ACTIONS(393),
    [anon_sym_COMMA] = ACTIONS(395),
    [anon_sym_GT] = ACTIONS(393),
    [anon_sym_as] = ACTIONS(393),
    [anon_sym_break] = ACTIONS(393),
    [anon_sym_continue] = ACTIONS(393),
    [anon_sym_else] = ACTIONS(393),
    [anon_sym_enum] = ACTIONS(393),
    [anon_sym_if] = ACTIONS(393),
    [anon_sym_import] = ACTIONS(393),
    [anon_sym_in] = ACTIONS(393),
    [anon_sym_let] = ACTIONS(393),
    [anon_sym_loop] = ACTIONS(393),
    [anon_sym_match] = ACTIONS(393),
    [anon_sym_mut] = ACTIONS(393),
    [anon_sym_ref] = ACTIONS(393),
    [anon_sym_return] = ACTIONS(393),
    [anon_sym_self] = ACTIONS(393),
    [anon_sym_while] = ACTIONS(393),
    [anon_sym_is] = ACTIONS(393),
    [anon_sym_SEMI] = ACTIONS(395),
    [anon_sym_COLON] = ACTIONS(393),
    [anon_sym_COLON_COLON] = ACTIONS(395),
    [anon_sym_DOT] = ACTIONS(393),
    [anon_sym_LPAREN] = ACTIONS(395),
    [anon_sym_LBRACK] = ACTIONS(395),
    [anon_sym_LBRACE] = ACTIONS(395),
    [sym_number] = ACTIONS(395),
    [anon_sym_true] = ACTIONS(393),
    [anon_sym_false] = ACTIONS(393),
    [anon_sym_DQUOTE] = ACTIONS(395),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(395),
    [anon_sym_BANG_EQ] = ACTIONS(395),
    [anon_sym_PLUS_EQ] = ACTIONS(395),
    [anon_sym_DASH_EQ] = ACTIONS(395),
    [anon_sym_EQ] = ACTIONS(395),
    [anon_sym_STAR_EQ] = ACTIONS(395),
    [anon_sym_SLASH_EQ] = ACTIONS(395),
    [anon_sym_GT2] = ACTIONS(395),
    [anon_sym_EQ_GT] = ACTIONS(395),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(395),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(395),
    [anon_sym_DOT_DOT] = ACTIONS(393),
    [anon_sym_LT_EQ] = ACTIONS(395),
    [anon_sym_GT_EQ] = ACTIONS(395),
    [anon_sym_PIPE_PIPE] = ACTIONS(395),
    [anon_sym_PIPE_EQ] = ACTIONS(395),
    [anon_sym_AMP_AMP] = ACTIONS(395),
    [anon_sym_AMP_EQ] = ACTIONS(395),
    [anon_sym_TILDE_EQ] = ACTIONS(395),
    [anon_sym_CARET_EQ] = ACTIONS(395),
    [anon_sym_STAR] = ACTIONS(393),
    [anon_sym_PLUS] = ACTIONS(393),
    [anon_sym_DASH] = ACTIONS(393),
    [anon_sym_SLASH] = ACTIONS(393),
    [anon_sym_PERCENT] = ACTIONS(395),
    [anon_sym_DOLLAR] = ACTIONS(395),
    [anon_sym_POUND] = ACTIONS(395),
    [anon_sym_AT] = ACTIONS(395),
    [anon_sym_CARET] = ACTIONS(393),
    [anon_sym_BQUOTE] = ACTIONS(395),
    [anon_sym_SQUOTE] = ACTIONS(395),
    [anon_sym_BANG] = ACTIONS(393),
    [anon_sym_TILDE] = ACTIONS(393),
    [anon_sym_PIPE] = ACTIONS(393),
    [anon_sym_AMP] = ACTIONS(393),
    [anon_sym_EQ2] = ACTIONS(393),
  },
  [97] = {
    [ts_builtin_sym_end] = ACTIONS(265),
    [sym_identifier] = ACTIONS(263),
    [anon_sym_pub] = ACTIONS(263),
    [anon_sym_class] = ACTIONS(263),
    [anon_sym_extension] = ACTIONS(263),
    [anon_sym_for] = ACTIONS(263),
    [anon_sym_interface] = ACTIONS(263),
    [anon_sym_impl] = ACTIONS(263),
    [anon_sym_fn] = ACTIONS(263),
    [anon_sym_DASH_GT] = ACTIONS(265),
    [anon_sym_LT] = ACTIONS(263),
    [anon_sym_COMMA] = ACTIONS(265),
    [anon_sym_GT] = ACTIONS(263),
    [anon_sym_as] = ACTIONS(263),
    [anon_sym_break] = ACTIONS(263),
    [anon_sym_continue] = ACTIONS(263),
    [anon_sym_else] = ACTIONS(263),
    [anon_sym_enum] = ACTIONS(263),
    [anon_sym_if] = ACTIONS(263),
    [anon_sym_import] = ACTIONS(263),
    [anon_sym_in] = ACTIONS(263),
    [anon_sym_let] = ACTIONS(263),
    [anon_sym_loop] = ACTIONS(263),
    [anon_sym_match] = ACTIONS(263),
    [anon_sym_mut] = ACTIONS(263),
    [anon_sym_ref] = ACTIONS(263),
    [anon_sym_return] = ACTIONS(263),
    [anon_sym_self] = ACTIONS(263),
    [anon_sym_while] = ACTIONS(263),
    [anon_sym_is] = ACTIONS(263),
    [anon_sym_SEMI] = ACTIONS(265),
    [anon_sym_COLON] = ACTIONS(263),
    [anon_sym_COLON_COLON] = ACTIONS(265),
    [anon_sym_DOT] = ACTIONS(263),
    [anon_sym_LPAREN] = ACTIONS(265),
    [anon_sym_LBRACK] = ACTIONS(265),
    [anon_sym_LBRACE] = ACTIONS(265),
    [sym_number] = ACTIONS(265),
    [anon_sym_true] = ACTIONS(263),
    [anon_sym_false] = ACTIONS(263),
    [anon_sym_DQUOTE] = ACTIONS(265),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(265),
    [anon_sym_BANG_EQ] = ACTIONS(265),
    [anon_sym_PLUS_EQ] = ACTIONS(265),
    [anon_sym_DASH_EQ] = ACTIONS(265),
    [anon_sym_EQ] = ACTIONS(265),
    [anon_sym_STAR_EQ] = ACTIONS(265),
    [anon_sym_SLASH_EQ] = ACTIONS(265),
    [anon_sym_GT2] = ACTIONS(265),
    [anon_sym_EQ_GT] = ACTIONS(265),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(265),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(265),
    [anon_sym_DOT_DOT] = ACTIONS(263),
    [anon_sym_LT_EQ] = ACTIONS(265),
    [anon_sym_GT_EQ] = ACTIONS(265),
    [anon_sym_PIPE_PIPE] = ACTIONS(265),
    [anon_sym_PIPE_EQ] = ACTIONS(265),
    [anon_sym_AMP_AMP] = ACTIONS(265),
    [anon_sym_AMP_EQ] = ACTIONS(265),
    [anon_sym_TILDE_EQ] = ACTIONS(265),
    [anon_sym_CARET_EQ] = ACTIONS(265),
    [anon_sym_STAR] = ACTIONS(263),
    [anon_sym_PLUS] = ACTIONS(263),
    [anon_sym_DASH] = ACTIONS(263),
    [anon_sym_SLASH] = ACTIONS(263),
    [anon_sym_PERCENT] = ACTIONS(265),
    [anon_sym_DOLLAR] = ACTIONS(265),
    [anon_sym_POUND] = ACTIONS(265),
    [anon_sym_AT] = ACTIONS(265),
    [anon_sym_CARET] = ACTIONS(263),
    [anon_sym_BQUOTE] = ACTIONS(265),
    [anon_sym_SQUOTE] = ACTIONS(265),
    [anon_sym_BANG] = ACTIONS(263),
    [anon_sym_TILDE] = ACTIONS(263),
    [anon_sym_PIPE] = ACTIONS(263),
    [anon_sym_AMP] = ACTIONS(263),
    [anon_sym_EQ2] = ACTIONS(263),
  },
  [98] = {
    [ts_builtin_sym_end] = ACTIONS(237),
    [sym_identifier] = ACTIONS(235),
    [anon_sym_pub] = ACTIONS(235),
    [anon_sym_class] = ACTIONS(409),
    [anon_sym_extension] = ACTIONS(411),
    [anon_sym_for] = ACTIONS(235),
    [anon_sym_interface] = ACTIONS(413),
    [anon_sym_impl] = ACTIONS(235),
    [anon_sym_fn] = ACTIONS(415),
    [anon_sym_DASH_GT] = ACTIONS(237),
    [anon_sym_LT] = ACTIONS(235),
    [anon_sym_COMMA] = ACTIONS(237),
    [anon_sym_GT] = ACTIONS(235),
    [anon_sym_as] = ACTIONS(235),
    [anon_sym_break] = ACTIONS(235),
    [anon_sym_continue] = ACTIONS(235),
    [anon_sym_else] = ACTIONS(235),
    [anon_sym_enum] = ACTIONS(235),
    [anon_sym_if] = ACTIONS(235),
    [anon_sym_import] = ACTIONS(235),
    [anon_sym_in] = ACTIONS(235),
    [anon_sym_let] = ACTIONS(235),
    [anon_sym_loop] = ACTIONS(235),
    [anon_sym_match] = ACTIONS(235),
    [anon_sym_mut] = ACTIONS(235),
    [anon_sym_ref] = ACTIONS(235),
    [anon_sym_return] = ACTIONS(235),
    [anon_sym_self] = ACTIONS(235),
    [anon_sym_while] = ACTIONS(235),
    [anon_sym_is] = ACTIONS(235),
    [anon_sym_SEMI] = ACTIONS(237),
    [anon_sym_COLON] = ACTIONS(235),
    [anon_sym_COLON_COLON] = ACTIONS(237),
    [anon_sym_DOT] = ACTIONS(235),
    [anon_sym_LPAREN] = ACTIONS(237),
    [anon_sym_LBRACK] = ACTIONS(237),
    [anon_sym_LBRACE] = ACTIONS(237),
    [sym_number] = ACTIONS(237),
    [anon_sym_true] = ACTIONS(235),
    [anon_sym_false] = ACTIONS(235),
    [anon_sym_DQUOTE] = ACTIONS(237),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(237),
    [anon_sym_BANG_EQ] = ACTIONS(237),
    [anon_sym_PLUS_EQ] = ACTIONS(237),
    [anon_sym_DASH_EQ] = ACTIONS(237),
    [anon_sym_EQ] = ACTIONS(237),
    [anon_sym_STAR_EQ] = ACTIONS(237),
    [anon_sym_SLASH_EQ] = ACTIONS(237),
    [anon_sym_GT2] = ACTIONS(237),
    [anon_sym_EQ_GT] = ACTIONS(237),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(237),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(237),
    [anon_sym_DOT_DOT] = ACTIONS(235),
    [anon_sym_LT_EQ] = ACTIONS(237),
    [anon_sym_GT_EQ] = ACTIONS(237),
    [anon_sym_PIPE_PIPE] = ACTIONS(237),
    [anon_sym_PIPE_EQ] = ACTIONS(237),
    [anon_sym_AMP_AMP] = ACTIONS(237),
    [anon_sym_AMP_EQ] = ACTIONS(237),
    [anon_sym_TILDE_EQ] = ACTIONS(237),
    [anon_sym_CARET_EQ] = ACTIONS(237),
    [anon_sym_STAR] = ACTIONS(235),
    [anon_sym_PLUS] = ACTIONS(235),
    [anon_sym_DASH] = ACTIONS(235),
    [anon_sym_SLASH] = ACTIONS(235),
    [anon_sym_PERCENT] = ACTIONS(237),
    [anon_sym_DOLLAR] = ACTIONS(237),
    [anon_sym_POUND] = ACTIONS(237),
    [anon_sym_AT] = ACTIONS(237),
    [anon_sym_CARET] = ACTIONS(235),
    [anon_sym_BQUOTE] = ACTIONS(237),
    [anon_sym_SQUOTE] = ACTIONS(237),
    [anon_sym_BANG] = ACTIONS(235),
    [anon_sym_TILDE] = ACTIONS(235),
    [anon_sym_PIPE] = ACTIONS(235),
    [anon_sym_AMP] = ACTIONS(235),
    [anon_sym_EQ2] = ACTIONS(235),
  },
  [99] = {
    [ts_builtin_sym_end] = ACTIONS(351),
    [sym_identifier] = ACTIONS(349),
    [anon_sym_pub] = ACTIONS(349),
    [anon_sym_class] = ACTIONS(349),
    [anon_sym_extension] = ACTIONS(349),
    [anon_sym_for] = ACTIONS(349),
    [anon_sym_interface] = ACTIONS(349),
    [anon_sym_impl] = ACTIONS(349),
    [anon_sym_fn] = ACTIONS(349),
    [anon_sym_DASH_GT] = ACTIONS(351),
    [anon_sym_LT] = ACTIONS(349),
    [anon_sym_COMMA] = ACTIONS(351),
    [anon_sym_GT] = ACTIONS(349),
    [anon_sym_as] = ACTIONS(349),
    [anon_sym_break] = ACTIONS(349),
    [anon_sym_continue] = ACTIONS(349),
    [anon_sym_else] = ACTIONS(349),
    [anon_sym_enum] = ACTIONS(349),
    [anon_sym_if] = ACTIONS(349),
    [anon_sym_import] = ACTIONS(349),
    [anon_sym_in] = ACTIONS(349),
    [anon_sym_let] = ACTIONS(349),
    [anon_sym_loop] = ACTIONS(349),
    [anon_sym_match] = ACTIONS(349),
    [anon_sym_mut] = ACTIONS(349),
    [anon_sym_ref] = ACTIONS(349),
    [anon_sym_return] = ACTIONS(349),
    [anon_sym_self] = ACTIONS(349),
    [anon_sym_while] = ACTIONS(349),
    [anon_sym_is] = ACTIONS(349),
    [anon_sym_SEMI] = ACTIONS(351),
    [anon_sym_COLON] = ACTIONS(349),
    [anon_sym_COLON_COLON] = ACTIONS(351),
    [anon_sym_DOT] = ACTIONS(349),
    [anon_sym_LPAREN] = ACTIONS(351),
    [anon_sym_LBRACK] = ACTIONS(351),
    [anon_sym_LBRACE] = ACTIONS(351),
    [sym_number] = ACTIONS(351),
    [anon_sym_true] = ACTIONS(349),
    [anon_sym_false] = ACTIONS(349),
    [anon_sym_DQUOTE] = ACTIONS(351),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(351),
    [anon_sym_BANG_EQ] = ACTIONS(351),
    [anon_sym_PLUS_EQ] = ACTIONS(351),
    [anon_sym_DASH_EQ] = ACTIONS(351),
    [anon_sym_EQ] = ACTIONS(351),
    [anon_sym_STAR_EQ] = ACTIONS(351),
    [anon_sym_SLASH_EQ] = ACTIONS(351),
    [anon_sym_GT2] = ACTIONS(351),
    [anon_sym_EQ_GT] = ACTIONS(351),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(351),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(351),
    [anon_sym_DOT_DOT] = ACTIONS(349),
    [anon_sym_LT_EQ] = ACTIONS(351),
    [anon_sym_GT_EQ] = ACTIONS(351),
    [anon_sym_PIPE_PIPE] = ACTIONS(351),
    [anon_sym_PIPE_EQ] = ACTIONS(351),
    [anon_sym_AMP_AMP] = ACTIONS(351),
    [anon_sym_AMP_EQ] = ACTIONS(351),
    [anon_sym_TILDE_EQ] = ACTIONS(351),
    [anon_sym_CARET_EQ] = ACTIONS(351),
    [anon_sym_STAR] = ACTIONS(349),
    [anon_sym_PLUS] = ACTIONS(349),
    [anon_sym_DASH] = ACTIONS(349),
    [anon_sym_SLASH] = ACTIONS(349),
    [anon_sym_PERCENT] = ACTIONS(351),
    [anon_sym_DOLLAR] = ACTIONS(351),
    [anon_sym_POUND] = ACTIONS(351),
    [anon_sym_AT] = ACTIONS(351),
    [anon_sym_CARET] = ACTIONS(349),
    [anon_sym_BQUOTE] = ACTIONS(351),
    [anon_sym_SQUOTE] = ACTIONS(351),
    [anon_sym_BANG] = ACTIONS(349),
    [anon_sym_TILDE] = ACTIONS(349),
    [anon_sym_PIPE] = ACTIONS(349),
    [anon_sym_AMP] = ACTIONS(349),
    [anon_sym_EQ2] = ACTIONS(349),
  },
  [100] = {
    [ts_builtin_sym_end] = ACTIONS(343),
    [sym_identifier] = ACTIONS(341),
    [anon_sym_pub] = ACTIONS(341),
    [anon_sym_class] = ACTIONS(341),
    [anon_sym_extension] = ACTIONS(341),
    [anon_sym_for] = ACTIONS(341),
    [anon_sym_interface] = ACTIONS(341),
    [anon_sym_impl] = ACTIONS(341),
    [anon_sym_fn] = ACTIONS(341),
    [anon_sym_DASH_GT] = ACTIONS(343),
    [anon_sym_LT] = ACTIONS(341),
    [anon_sym_COMMA] = ACTIONS(343),
    [anon_sym_GT] = ACTIONS(341),
    [anon_sym_as] = ACTIONS(341),
    [anon_sym_break] = ACTIONS(341),
    [anon_sym_continue] = ACTIONS(341),
    [anon_sym_else] = ACTIONS(341),
    [anon_sym_enum] = ACTIONS(341),
    [anon_sym_if] = ACTIONS(341),
    [anon_sym_import] = ACTIONS(341),
    [anon_sym_in] = ACTIONS(341),
    [anon_sym_let] = ACTIONS(341),
    [anon_sym_loop] = ACTIONS(341),
    [anon_sym_match] = ACTIONS(341),
    [anon_sym_mut] = ACTIONS(341),
    [anon_sym_ref] = ACTIONS(341),
    [anon_sym_return] = ACTIONS(341),
    [anon_sym_self] = ACTIONS(341),
    [anon_sym_while] = ACTIONS(341),
    [anon_sym_is] = ACTIONS(341),
    [anon_sym_SEMI] = ACTIONS(343),
    [anon_sym_COLON] = ACTIONS(341),
    [anon_sym_COLON_COLON] = ACTIONS(343),
    [anon_sym_DOT] = ACTIONS(341),
    [anon_sym_LPAREN] = ACTIONS(343),
    [anon_sym_LBRACK] = ACTIONS(343),
    [anon_sym_LBRACE] = ACTIONS(343),
    [sym_number] = ACTIONS(343),
    [anon_sym_true] = ACTIONS(341),
    [anon_sym_false] = ACTIONS(341),
    [anon_sym_DQUOTE] = ACTIONS(343),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(343),
    [anon_sym_BANG_EQ] = ACTIONS(343),
    [anon_sym_PLUS_EQ] = ACTIONS(343),
    [anon_sym_DASH_EQ] = ACTIONS(343),
    [anon_sym_EQ] = ACTIONS(343),
    [anon_sym_STAR_EQ] = ACTIONS(343),
    [anon_sym_SLASH_EQ] = ACTIONS(343),
    [anon_sym_GT2] = ACTIONS(343),
    [anon_sym_EQ_GT] = ACTIONS(343),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(343),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(343),
    [anon_sym_DOT_DOT] = ACTIONS(341),
    [anon_sym_LT_EQ] = ACTIONS(343),
    [anon_sym_GT_EQ] = ACTIONS(343),
    [anon_sym_PIPE_PIPE] = ACTIONS(343),
    [anon_sym_PIPE_EQ] = ACTIONS(343),
    [anon_sym_AMP_AMP] = ACTIONS(343),
    [anon_sym_AMP_EQ] = ACTIONS(343),
    [anon_sym_TILDE_EQ] = ACTIONS(343),
    [anon_sym_CARET_EQ] = ACTIONS(343),
    [anon_sym_STAR] = ACTIONS(341),
    [anon_sym_PLUS] = ACTIONS(341),
    [anon_sym_DASH] = ACTIONS(341),
    [anon_sym_SLASH] = ACTIONS(341),
    [anon_sym_PERCENT] = ACTIONS(343),
    [anon_sym_DOLLAR] = ACTIONS(343),
    [anon_sym_POUND] = ACTIONS(343),
    [anon_sym_AT] = ACTIONS(343),
    [anon_sym_CARET] = ACTIONS(341),
    [anon_sym_BQUOTE] = ACTIONS(343),
    [anon_sym_SQUOTE] = ACTIONS(343),
    [anon_sym_BANG] = ACTIONS(341),
    [anon_sym_TILDE] = ACTIONS(341),
    [anon_sym_PIPE] = ACTIONS(341),
    [anon_sym_AMP] = ACTIONS(341),
    [anon_sym_EQ2] = ACTIONS(341),
  },
  [101] = {
    [ts_builtin_sym_end] = ACTIONS(269),
    [sym_identifier] = ACTIONS(267),
    [anon_sym_pub] = ACTIONS(267),
    [anon_sym_class] = ACTIONS(267),
    [anon_sym_extension] = ACTIONS(267),
    [anon_sym_for] = ACTIONS(267),
    [anon_sym_interface] = ACTIONS(267),
    [anon_sym_impl] = ACTIONS(267),
    [anon_sym_fn] = ACTIONS(267),
    [anon_sym_DASH_GT] = ACTIONS(269),
    [anon_sym_LT] = ACTIONS(267),
    [anon_sym_COMMA] = ACTIONS(269),
    [anon_sym_GT] = ACTIONS(267),
    [anon_sym_as] = ACTIONS(267),
    [anon_sym_break] = ACTIONS(267),
    [anon_sym_continue] = ACTIONS(267),
    [anon_sym_else] = ACTIONS(267),
    [anon_sym_enum] = ACTIONS(267),
    [anon_sym_if] = ACTIONS(267),
    [anon_sym_import] = ACTIONS(267),
    [anon_sym_in] = ACTIONS(267),
    [anon_sym_let] = ACTIONS(267),
    [anon_sym_loop] = ACTIONS(267),
    [anon_sym_match] = ACTIONS(267),
    [anon_sym_mut] = ACTIONS(267),
    [anon_sym_ref] = ACTIONS(267),
    [anon_sym_return] = ACTIONS(267),
    [anon_sym_self] = ACTIONS(267),
    [anon_sym_while] = ACTIONS(267),
    [anon_sym_is] = ACTIONS(267),
    [anon_sym_SEMI] = ACTIONS(269),
    [anon_sym_COLON] = ACTIONS(267),
    [anon_sym_COLON_COLON] = ACTIONS(269),
    [anon_sym_DOT] = ACTIONS(267),
    [anon_sym_LPAREN] = ACTIONS(269),
    [anon_sym_LBRACK] = ACTIONS(269),
    [anon_sym_LBRACE] = ACTIONS(269),
    [sym_number] = ACTIONS(269),
    [anon_sym_true] = ACTIONS(267),
    [anon_sym_false] = ACTIONS(267),
    [anon_sym_DQUOTE] = ACTIONS(269),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(269),
    [anon_sym_BANG_EQ] = ACTIONS(269),
    [anon_sym_PLUS_EQ] = ACTIONS(269),
    [anon_sym_DASH_EQ] = ACTIONS(269),
    [anon_sym_EQ] = ACTIONS(269),
    [anon_sym_STAR_EQ] = ACTIONS(269),
    [anon_sym_SLASH_EQ] = ACTIONS(269),
    [anon_sym_GT2] = ACTIONS(269),
    [anon_sym_EQ_GT] = ACTIONS(269),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(269),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(269),
    [anon_sym_DOT_DOT] = ACTIONS(267),
    [anon_sym_LT_EQ] = ACTIONS(269),
    [anon_sym_GT_EQ] = ACTIONS(269),
    [anon_sym_PIPE_PIPE] = ACTIONS(269),
    [anon_sym_PIPE_EQ] = ACTIONS(269),
    [anon_sym_AMP_AMP] = ACTIONS(269),
    [anon_sym_AMP_EQ] = ACTIONS(269),
    [anon_sym_TILDE_EQ] = ACTIONS(269),
    [anon_sym_CARET_EQ] = ACTIONS(269),
    [anon_sym_STAR] = ACTIONS(267),
    [anon_sym_PLUS] = ACTIONS(267),
    [anon_sym_DASH] = ACTIONS(267),
    [anon_sym_SLASH] = ACTIONS(267),
    [anon_sym_PERCENT] = ACTIONS(269),
    [anon_sym_DOLLAR] = ACTIONS(269),
    [anon_sym_POUND] = ACTIONS(269),
    [anon_sym_AT] = ACTIONS(269),
    [anon_sym_CARET] = ACTIONS(267),
    [anon_sym_BQUOTE] = ACTIONS(269),
    [anon_sym_SQUOTE] = ACTIONS(269),
    [anon_sym_BANG] = ACTIONS(267),
    [anon_sym_TILDE] = ACTIONS(267),
    [anon_sym_PIPE] = ACTIONS(267),
    [anon_sym_AMP] = ACTIONS(267),
    [anon_sym_EQ2] = ACTIONS(267),
  },
  [102] = {
    [ts_builtin_sym_end] = ACTIONS(315),
    [sym_identifier] = ACTIONS(313),
    [anon_sym_pub] = ACTIONS(313),
    [anon_sym_class] = ACTIONS(313),
    [anon_sym_extension] = ACTIONS(313),
    [anon_sym_for] = ACTIONS(313),
    [anon_sym_interface] = ACTIONS(313),
    [anon_sym_impl] = ACTIONS(313),
    [anon_sym_fn] = ACTIONS(313),
    [anon_sym_DASH_GT] = ACTIONS(315),
    [anon_sym_LT] = ACTIONS(313),
    [anon_sym_COMMA] = ACTIONS(315),
    [anon_sym_GT] = ACTIONS(313),
    [anon_sym_as] = ACTIONS(313),
    [anon_sym_break] = ACTIONS(313),
    [anon_sym_continue] = ACTIONS(313),
    [anon_sym_else] = ACTIONS(313),
    [anon_sym_enum] = ACTIONS(313),
    [anon_sym_if] = ACTIONS(313),
    [anon_sym_import] = ACTIONS(313),
    [anon_sym_in] = ACTIONS(313),
    [anon_sym_let] = ACTIONS(313),
    [anon_sym_loop] = ACTIONS(313),
    [anon_sym_match] = ACTIONS(313),
    [anon_sym_mut] = ACTIONS(313),
    [anon_sym_ref] = ACTIONS(313),
    [anon_sym_return] = ACTIONS(313),
    [anon_sym_self] = ACTIONS(313),
    [anon_sym_while] = ACTIONS(313),
    [anon_sym_is] = ACTIONS(313),
    [anon_sym_SEMI] = ACTIONS(315),
    [anon_sym_COLON] = ACTIONS(313),
    [anon_sym_COLON_COLON] = ACTIONS(315),
    [anon_sym_DOT] = ACTIONS(313),
    [anon_sym_LPAREN] = ACTIONS(315),
    [anon_sym_LBRACK] = ACTIONS(315),
    [anon_sym_LBRACE] = ACTIONS(315),
    [sym_number] = ACTIONS(315),
    [anon_sym_true] = ACTIONS(313),
    [anon_sym_false] = ACTIONS(313),
    [anon_sym_DQUOTE] = ACTIONS(315),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(315),
    [anon_sym_BANG_EQ] = ACTIONS(315),
    [anon_sym_PLUS_EQ] = ACTIONS(315),
    [anon_sym_DASH_EQ] = ACTIONS(315),
    [anon_sym_EQ] = ACTIONS(315),
    [anon_sym_STAR_EQ] = ACTIONS(315),
    [anon_sym_SLASH_EQ] = ACTIONS(315),
    [anon_sym_GT2] = ACTIONS(315),
    [anon_sym_EQ_GT] = ACTIONS(315),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(315),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(315),
    [anon_sym_DOT_DOT] = ACTIONS(313),
    [anon_sym_LT_EQ] = ACTIONS(315),
    [anon_sym_GT_EQ] = ACTIONS(315),
    [anon_sym_PIPE_PIPE] = ACTIONS(315),
    [anon_sym_PIPE_EQ] = ACTIONS(315),
    [anon_sym_AMP_AMP] = ACTIONS(315),
    [anon_sym_AMP_EQ] = ACTIONS(315),
    [anon_sym_TILDE_EQ] = ACTIONS(315),
    [anon_sym_CARET_EQ] = ACTIONS(315),
    [anon_sym_STAR] = ACTIONS(313),
    [anon_sym_PLUS] = ACTIONS(313),
    [anon_sym_DASH] = ACTIONS(313),
    [anon_sym_SLASH] = ACTIONS(313),
    [anon_sym_PERCENT] = ACTIONS(315),
    [anon_sym_DOLLAR] = ACTIONS(315),
    [anon_sym_POUND] = ACTIONS(315),
    [anon_sym_AT] = ACTIONS(315),
    [anon_sym_CARET] = ACTIONS(313),
    [anon_sym_BQUOTE] = ACTIONS(315),
    [anon_sym_SQUOTE] = ACTIONS(315),
    [anon_sym_BANG] = ACTIONS(313),
    [anon_sym_TILDE] = ACTIONS(313),
    [anon_sym_PIPE] = ACTIONS(313),
    [anon_sym_AMP] = ACTIONS(313),
    [anon_sym_EQ2] = ACTIONS(313),
  },
};

static const uint16_t ts_small_parse_table[] = {
  [0] = 7,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(419), 1,
      anon_sym_LT,
    STATE(146), 1,
      sym_type_arguments,
    STATE(224), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(417), 2,
      anon_sym_for,
      anon_sym_LBRACE,
  [24] = 7,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(419), 1,
      anon_sym_LT,
    STATE(114), 1,
      sym_type_arguments,
    STATE(223), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(417), 2,
      anon_sym_COMMA,
      anon_sym_GT,
  [48] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(421), 5,
      anon_sym_for,
      anon_sym_COMMA,
      anon_sym_GT,
      anon_sym_LPAREN,
      anon_sym_LBRACE,
  [63] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(423), 5,
      anon_sym_for,
      anon_sym_COMMA,
      anon_sym_GT,
      anon_sym_LPAREN,
      anon_sym_LBRACE,
  [78] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(425), 5,
      anon_sym_for,
      anon_sym_COMMA,
      anon_sym_GT,
      anon_sym_LPAREN,
      anon_sym_LBRACE,
  [93] = 7,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(427), 1,
      sym_identifier,
    ACTIONS(429), 1,
      anon_sym_GT,
    ACTIONS(431), 1,
      anon_sym_LPAREN,
    STATE(161), 1,
      sym_parentheses,
    STATE(215), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [116] = 7,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(427), 1,
      sym_identifier,
    ACTIONS(431), 1,
      anon_sym_LPAREN,
    ACTIONS(433), 1,
      anon_sym_GT,
    STATE(161), 1,
      sym_parentheses,
    STATE(215), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [139] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(187), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [159] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(427), 1,
      sym_identifier,
    ACTIONS(431), 1,
      anon_sym_LPAREN,
    STATE(161), 1,
      sym_parentheses,
    STATE(173), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [179] = 5,
    ACTIONS(437), 1,
      anon_sym_DQUOTE,
    ACTIONS(439), 1,
      sym_string_content,
    ACTIONS(441), 1,
      sym_escape_sequence,
    STATE(140), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [197] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(200), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [217] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    STATE(227), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(443), 2,
      anon_sym_COMMA,
      anon_sym_GT,
  [235] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(202), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [255] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(188), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [275] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(204), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [295] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(46), 1,
      sym_braces,
    STATE(193), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [315] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(447), 2,
      anon_sym_for,
      sym_identifier,
    ACTIONS(449), 2,
      anon_sym_LPAREN,
      anon_sym_LBRACE,
  [331] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(47), 1,
      sym_braces,
    STATE(192), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [351] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(212), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [371] = 5,
    ACTIONS(451), 1,
      anon_sym_DQUOTE,
    ACTIONS(453), 1,
      sym_string_content,
    ACTIONS(455), 1,
      sym_escape_sequence,
    STATE(112), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [389] = 5,
    ACTIONS(457), 1,
      anon_sym_DQUOTE,
    ACTIONS(459), 1,
      sym_string_content,
    ACTIONS(461), 1,
      sym_escape_sequence,
    STATE(158), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [407] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(136), 1,
      sym_type,
    STATE(161), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [427] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(463), 4,
      anon_sym_for,
      anon_sym_COMMA,
      anon_sym_GT,
      anon_sym_LBRACE,
  [441] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(211), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [461] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(216), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [481] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(210), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [501] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(209), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [521] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(220), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [541] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(208), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [561] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(465), 2,
      anon_sym_for,
      sym_identifier,
    ACTIONS(467), 2,
      anon_sym_LPAREN,
      anon_sym_LBRACE,
  [577] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(185), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [597] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(205), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [617] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(38), 1,
      sym_braces,
    STATE(197), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [637] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(469), 4,
      anon_sym_for,
      anon_sym_COMMA,
      anon_sym_GT,
      anon_sym_LBRACE,
  [651] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(203), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [671] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(201), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [691] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(427), 1,
      sym_identifier,
    ACTIONS(431), 1,
      anon_sym_LPAREN,
    STATE(161), 1,
      sym_parentheses,
    STATE(215), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [711] = 5,
    ACTIONS(471), 1,
      anon_sym_DQUOTE,
    ACTIONS(473), 1,
      sym_string_content,
    ACTIONS(476), 1,
      sym_escape_sequence,
    STATE(140), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [729] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(82), 1,
      sym_braces,
    STATE(206), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [749] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(199), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [769] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(207), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [789] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(100), 1,
      sym_braces,
    STATE(219), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [809] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(163), 1,
      sym_parentheses,
    STATE(218), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [829] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    STATE(230), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(443), 2,
      anon_sym_for,
      anon_sym_LBRACE,
  [847] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(40), 1,
      sym_braces,
    STATE(196), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [867] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(427), 1,
      sym_identifier,
    ACTIONS(431), 1,
      anon_sym_LPAREN,
    STATE(125), 1,
      sym_type,
    STATE(161), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [887] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(164), 1,
      sym_parentheses,
    STATE(221), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [907] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(172), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [927] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(427), 1,
      sym_identifier,
    ACTIONS(431), 1,
      anon_sym_LPAREN,
    STATE(136), 1,
      sym_type,
    STATE(161), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [947] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(191), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [967] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(479), 2,
      anon_sym_for,
      sym_identifier,
    ACTIONS(481), 2,
      anon_sym_LPAREN,
      anon_sym_LBRACE,
  [983] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(183), 1,
      sym_parentheses,
    STATE(213), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1003] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(69), 1,
      sym_braces,
    STATE(186), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1023] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(170), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1043] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(65), 1,
      sym_braces,
    STATE(217), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1063] = 5,
    ACTIONS(439), 1,
      sym_string_content,
    ACTIONS(441), 1,
      sym_escape_sequence,
    ACTIONS(483), 1,
      anon_sym_DQUOTE,
    STATE(140), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [1081] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(161), 1,
      sym_parentheses,
    STATE(198), 1,
      sym_type,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1101] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(435), 1,
      sym_identifier,
    STATE(125), 1,
      sym_type,
    STATE(161), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1121] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(417), 4,
      anon_sym_for,
      anon_sym_COMMA,
      anon_sym_GT,
      anon_sym_LBRACE,
  [1135] = 6,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    ACTIONS(445), 1,
      anon_sym_LT,
    STATE(175), 1,
      sym_parentheses,
    STATE(222), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1155] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(485), 1,
      anon_sym_DASH_GT,
    STATE(30), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1172] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(487), 1,
      anon_sym_DASH_GT,
    STATE(33), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1189] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(489), 1,
      anon_sym_DASH_GT,
    STATE(27), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1206] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(491), 1,
      anon_sym_for,
    STATE(90), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1223] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(445), 1,
      anon_sym_LT,
    ACTIONS(493), 1,
      anon_sym_for,
    STATE(236), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1240] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(495), 1,
      anon_sym_DASH_GT,
    STATE(25), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1257] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(497), 1,
      anon_sym_COMMA,
    ACTIONS(499), 1,
      anon_sym_GT,
    STATE(174), 1,
      aux_sym_type_parameters_repeat1,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1274] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(501), 1,
      anon_sym_for,
    STATE(83), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1291] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(445), 1,
      anon_sym_LT,
    ACTIONS(503), 1,
      anon_sym_for,
    STATE(225), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1308] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(505), 1,
      anon_sym_for,
    STATE(34), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1325] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(507), 1,
      anon_sym_COMMA,
    ACTIONS(509), 1,
      anon_sym_GT,
    STATE(177), 1,
      aux_sym_type_arguments_repeat1,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1342] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(511), 1,
      anon_sym_COMMA,
    ACTIONS(513), 1,
      anon_sym_GT,
    STATE(178), 1,
      aux_sym_type_parameters_repeat1,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1359] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(515), 1,
      anon_sym_DASH_GT,
    STATE(87), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1376] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(517), 1,
      anon_sym_COMMA,
    ACTIONS(520), 1,
      anon_sym_GT,
    STATE(176), 1,
      aux_sym_type_arguments_repeat1,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1393] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(429), 1,
      anon_sym_GT,
    ACTIONS(522), 1,
      anon_sym_COMMA,
    STATE(176), 1,
      aux_sym_type_arguments_repeat1,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1410] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(524), 1,
      anon_sym_COMMA,
    ACTIONS(527), 1,
      anon_sym_GT,
    STATE(178), 1,
      aux_sym_type_parameters_repeat1,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1427] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(445), 1,
      anon_sym_LT,
    ACTIONS(529), 1,
      anon_sym_for,
    STATE(238), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1444] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(445), 1,
      anon_sym_LT,
    ACTIONS(531), 1,
      anon_sym_for,
    STATE(240), 1,
      sym_type_parameters,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1461] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    ACTIONS(533), 1,
      anon_sym_for,
    STATE(45), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1478] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(535), 1,
      anon_sym_DASH_GT,
    STATE(89), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1495] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(537), 1,
      anon_sym_DASH_GT,
    STATE(94), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1512] = 5,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    ACTIONS(539), 1,
      anon_sym_DASH_GT,
    STATE(97), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1529] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(43), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1543] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(91), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1557] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(95), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1571] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(92), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1585] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(367), 2,
      anon_sym_COMMA,
      anon_sym_GT,
  [1597] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(513), 1,
      anon_sym_GT,
    ACTIONS(541), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1611] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(64), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1625] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(37), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1639] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(35), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1653] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(527), 2,
      anon_sym_COMMA,
      anon_sym_GT,
  [1665] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(541), 1,
      sym_identifier,
    ACTIONS(543), 1,
      anon_sym_GT,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1679] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(22), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1693] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(31), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1707] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(66), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1721] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(29), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1735] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(102), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1749] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(28), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1763] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(99), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1777] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(26), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1791] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(85), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1805] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(24), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1819] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(72), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1833] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(101), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1847] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(39), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1861] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(48), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1875] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(55), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1889] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(58), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1903] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(119), 1,
      anon_sym_LBRACE,
    STATE(60), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1917] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    STATE(182), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1931] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(335), 2,
      anon_sym_COMMA,
      anon_sym_GT,
  [1943] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
    ACTIONS(520), 2,
      anon_sym_COMMA,
      anon_sym_GT,
  [1955] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(93), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1969] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(88), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1983] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    STATE(168), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [1997] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(75), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2011] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(35), 1,
      anon_sym_LBRACE,
    STATE(96), 1,
      sym_braces,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2025] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    STATE(165), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2039] = 4,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(31), 1,
      anon_sym_LPAREN,
    STATE(184), 1,
      sym_parentheses,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2053] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(545), 1,
      anon_sym_DASH_GT,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2064] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(547), 1,
      anon_sym_DASH_GT,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2075] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(549), 1,
      anon_sym_for,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2086] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(551), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2097] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(553), 1,
      anon_sym_DASH_GT,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2108] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(555), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2119] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(541), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2130] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(557), 1,
      anon_sym_DASH_GT,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2141] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(559), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2152] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(561), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2163] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(563), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2174] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(565), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2185] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(567), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2196] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(569), 1,
      anon_sym_for,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2207] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(571), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2218] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(573), 1,
      anon_sym_for,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2229] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(575), 1,
      ts_builtin_sym_end,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2240] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(577), 1,
      anon_sym_for,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
  [2251] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(579), 1,
      sym_identifier,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
};

static const uint32_t ts_small_parse_table_map[] = {
  [SMALL_STATE(103)] = 0,
  [SMALL_STATE(104)] = 24,
  [SMALL_STATE(105)] = 48,
  [SMALL_STATE(106)] = 63,
  [SMALL_STATE(107)] = 78,
  [SMALL_STATE(108)] = 93,
  [SMALL_STATE(109)] = 116,
  [SMALL_STATE(110)] = 139,
  [SMALL_STATE(111)] = 159,
  [SMALL_STATE(112)] = 179,
  [SMALL_STATE(113)] = 197,
  [SMALL_STATE(114)] = 217,
  [SMALL_STATE(115)] = 235,
  [SMALL_STATE(116)] = 255,
  [SMALL_STATE(117)] = 275,
  [SMALL_STATE(118)] = 295,
  [SMALL_STATE(119)] = 315,
  [SMALL_STATE(120)] = 331,
  [SMALL_STATE(121)] = 351,
  [SMALL_STATE(122)] = 371,
  [SMALL_STATE(123)] = 389,
  [SMALL_STATE(124)] = 407,
  [SMALL_STATE(125)] = 427,
  [SMALL_STATE(126)] = 441,
  [SMALL_STATE(127)] = 461,
  [SMALL_STATE(128)] = 481,
  [SMALL_STATE(129)] = 501,
  [SMALL_STATE(130)] = 521,
  [SMALL_STATE(131)] = 541,
  [SMALL_STATE(132)] = 561,
  [SMALL_STATE(133)] = 577,
  [SMALL_STATE(134)] = 597,
  [SMALL_STATE(135)] = 617,
  [SMALL_STATE(136)] = 637,
  [SMALL_STATE(137)] = 651,
  [SMALL_STATE(138)] = 671,
  [SMALL_STATE(139)] = 691,
  [SMALL_STATE(140)] = 711,
  [SMALL_STATE(141)] = 729,
  [SMALL_STATE(142)] = 749,
  [SMALL_STATE(143)] = 769,
  [SMALL_STATE(144)] = 789,
  [SMALL_STATE(145)] = 809,
  [SMALL_STATE(146)] = 829,
  [SMALL_STATE(147)] = 847,
  [SMALL_STATE(148)] = 867,
  [SMALL_STATE(149)] = 887,
  [SMALL_STATE(150)] = 907,
  [SMALL_STATE(151)] = 927,
  [SMALL_STATE(152)] = 947,
  [SMALL_STATE(153)] = 967,
  [SMALL_STATE(154)] = 983,
  [SMALL_STATE(155)] = 1003,
  [SMALL_STATE(156)] = 1023,
  [SMALL_STATE(157)] = 1043,
  [SMALL_STATE(158)] = 1063,
  [SMALL_STATE(159)] = 1081,
  [SMALL_STATE(160)] = 1101,
  [SMALL_STATE(161)] = 1121,
  [SMALL_STATE(162)] = 1135,
  [SMALL_STATE(163)] = 1155,
  [SMALL_STATE(164)] = 1172,
  [SMALL_STATE(165)] = 1189,
  [SMALL_STATE(166)] = 1206,
  [SMALL_STATE(167)] = 1223,
  [SMALL_STATE(168)] = 1240,
  [SMALL_STATE(169)] = 1257,
  [SMALL_STATE(170)] = 1274,
  [SMALL_STATE(171)] = 1291,
  [SMALL_STATE(172)] = 1308,
  [SMALL_STATE(173)] = 1325,
  [SMALL_STATE(174)] = 1342,
  [SMALL_STATE(175)] = 1359,
  [SMALL_STATE(176)] = 1376,
  [SMALL_STATE(177)] = 1393,
  [SMALL_STATE(178)] = 1410,
  [SMALL_STATE(179)] = 1427,
  [SMALL_STATE(180)] = 1444,
  [SMALL_STATE(181)] = 1461,
  [SMALL_STATE(182)] = 1478,
  [SMALL_STATE(183)] = 1495,
  [SMALL_STATE(184)] = 1512,
  [SMALL_STATE(185)] = 1529,
  [SMALL_STATE(186)] = 1543,
  [SMALL_STATE(187)] = 1557,
  [SMALL_STATE(188)] = 1571,
  [SMALL_STATE(189)] = 1585,
  [SMALL_STATE(190)] = 1597,
  [SMALL_STATE(191)] = 1611,
  [SMALL_STATE(192)] = 1625,
  [SMALL_STATE(193)] = 1639,
  [SMALL_STATE(194)] = 1653,
  [SMALL_STATE(195)] = 1665,
  [SMALL_STATE(196)] = 1679,
  [SMALL_STATE(197)] = 1693,
  [SMALL_STATE(198)] = 1707,
  [SMALL_STATE(199)] = 1721,
  [SMALL_STATE(200)] = 1735,
  [SMALL_STATE(201)] = 1749,
  [SMALL_STATE(202)] = 1763,
  [SMALL_STATE(203)] = 1777,
  [SMALL_STATE(204)] = 1791,
  [SMALL_STATE(205)] = 1805,
  [SMALL_STATE(206)] = 1819,
  [SMALL_STATE(207)] = 1833,
  [SMALL_STATE(208)] = 1847,
  [SMALL_STATE(209)] = 1861,
  [SMALL_STATE(210)] = 1875,
  [SMALL_STATE(211)] = 1889,
  [SMALL_STATE(212)] = 1903,
  [SMALL_STATE(213)] = 1917,
  [SMALL_STATE(214)] = 1931,
  [SMALL_STATE(215)] = 1943,
  [SMALL_STATE(216)] = 1955,
  [SMALL_STATE(217)] = 1969,
  [SMALL_STATE(218)] = 1983,
  [SMALL_STATE(219)] = 1997,
  [SMALL_STATE(220)] = 2011,
  [SMALL_STATE(221)] = 2025,
  [SMALL_STATE(222)] = 2039,
  [SMALL_STATE(223)] = 2053,
  [SMALL_STATE(224)] = 2064,
  [SMALL_STATE(225)] = 2075,
  [SMALL_STATE(226)] = 2086,
  [SMALL_STATE(227)] = 2097,
  [SMALL_STATE(228)] = 2108,
  [SMALL_STATE(229)] = 2119,
  [SMALL_STATE(230)] = 2130,
  [SMALL_STATE(231)] = 2141,
  [SMALL_STATE(232)] = 2152,
  [SMALL_STATE(233)] = 2163,
  [SMALL_STATE(234)] = 2174,
  [SMALL_STATE(235)] = 2185,
  [SMALL_STATE(236)] = 2196,
  [SMALL_STATE(237)] = 2207,
  [SMALL_STATE(238)] = 2218,
  [SMALL_STATE(239)] = 2229,
  [SMALL_STATE(240)] = 2240,
  [SMALL_STATE(241)] = 2251,
};

static const TSParseActionEntry ts_parse_actions[] = {
  [0] = {.entry = {.count = 0, .reusable = false}},
  [1] = {.entry = {.count = 1, .reusable = false}}, RECOVER(),
  [3] = {.entry = {.count = 1, .reusable = false}}, SHIFT_EXTRA(),
  [5] = {.entry = {.count = 1, .reusable = true}}, SHIFT_EXTRA(),
  [7] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_source_file, 0),
  [9] = {.entry = {.count = 1, .reusable = false}}, SHIFT(14),
  [11] = {.entry = {.count = 1, .reusable = false}}, SHIFT(98),
  [13] = {.entry = {.count = 1, .reusable = false}}, SHIFT(67),
  [15] = {.entry = {.count = 1, .reusable = false}}, SHIFT(68),
  [17] = {.entry = {.count = 1, .reusable = false}}, SHIFT(70),
  [19] = {.entry = {.count = 1, .reusable = false}}, SHIFT(20),
  [21] = {.entry = {.count = 1, .reusable = false}}, SHIFT(71),
  [23] = {.entry = {.count = 1, .reusable = true}}, SHIFT(73),
  [25] = {.entry = {.count = 1, .reusable = false}}, SHIFT(73),
  [27] = {.entry = {.count = 1, .reusable = true}}, SHIFT(14),
  [29] = {.entry = {.count = 1, .reusable = false}}, SHIFT(62),
  [31] = {.entry = {.count = 1, .reusable = true}}, SHIFT(3),
  [33] = {.entry = {.count = 1, .reusable = true}}, SHIFT(10),
  [35] = {.entry = {.count = 1, .reusable = true}}, SHIFT(11),
  [37] = {.entry = {.count = 1, .reusable = false}}, SHIFT(74),
  [39] = {.entry = {.count = 1, .reusable = true}}, SHIFT(123),
  [41] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(2),
  [44] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(32),
  [47] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(36),
  [50] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(61),
  [53] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(59),
  [56] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(19),
  [59] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(57),
  [62] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(56),
  [65] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(56),
  [68] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(2),
  [71] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(21),
  [74] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(13),
  [77] = {.entry = {.count = 1, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2),
  [79] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(12),
  [82] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(8),
  [85] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(54),
  [88] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(122),
  [91] = {.entry = {.count = 1, .reusable = false}}, SHIFT(9),
  [93] = {.entry = {.count = 1, .reusable = false}}, SHIFT(32),
  [95] = {.entry = {.count = 1, .reusable = false}}, SHIFT(36),
  [97] = {.entry = {.count = 1, .reusable = false}}, SHIFT(61),
  [99] = {.entry = {.count = 1, .reusable = false}}, SHIFT(59),
  [101] = {.entry = {.count = 1, .reusable = false}}, SHIFT(19),
  [103] = {.entry = {.count = 1, .reusable = false}}, SHIFT(57),
  [105] = {.entry = {.count = 1, .reusable = true}}, SHIFT(56),
  [107] = {.entry = {.count = 1, .reusable = false}}, SHIFT(56),
  [109] = {.entry = {.count = 1, .reusable = true}}, SHIFT(9),
  [111] = {.entry = {.count = 1, .reusable = false}}, SHIFT(21),
  [113] = {.entry = {.count = 1, .reusable = true}}, SHIFT(13),
  [115] = {.entry = {.count = 1, .reusable = true}}, SHIFT(78),
  [117] = {.entry = {.count = 1, .reusable = true}}, SHIFT(12),
  [119] = {.entry = {.count = 1, .reusable = true}}, SHIFT(8),
  [121] = {.entry = {.count = 1, .reusable = false}}, SHIFT(54),
  [123] = {.entry = {.count = 1, .reusable = true}}, SHIFT(122),
  [125] = {.entry = {.count = 1, .reusable = false}}, SHIFT(15),
  [127] = {.entry = {.count = 1, .reusable = true}}, SHIFT(15),
  [129] = {.entry = {.count = 1, .reusable = true}}, SHIFT(189),
  [131] = {.entry = {.count = 1, .reusable = false}}, SHIFT(2),
  [133] = {.entry = {.count = 1, .reusable = true}}, SHIFT(2),
  [135] = {.entry = {.count = 1, .reusable = true}}, SHIFT(42),
  [137] = {.entry = {.count = 1, .reusable = true}}, SHIFT(23),
  [139] = {.entry = {.count = 1, .reusable = true}}, SHIFT(44),
  [141] = {.entry = {.count = 1, .reusable = false}}, SHIFT(5),
  [143] = {.entry = {.count = 1, .reusable = true}}, SHIFT(5),
  [145] = {.entry = {.count = 1, .reusable = true}}, SHIFT(50),
  [147] = {.entry = {.count = 1, .reusable = true}}, SHIFT(86),
  [149] = {.entry = {.count = 1, .reusable = false}}, SHIFT(18),
  [151] = {.entry = {.count = 1, .reusable = true}}, SHIFT(18),
  [153] = {.entry = {.count = 1, .reusable = true}}, SHIFT(79),
  [155] = {.entry = {.count = 1, .reusable = false}}, SHIFT(17),
  [157] = {.entry = {.count = 1, .reusable = true}}, SHIFT(17),
  [159] = {.entry = {.count = 1, .reusable = true}}, SHIFT(80),
  [161] = {.entry = {.count = 1, .reusable = false}}, SHIFT(6),
  [163] = {.entry = {.count = 1, .reusable = true}}, SHIFT(6),
  [165] = {.entry = {.count = 1, .reusable = true}}, SHIFT(51),
  [167] = {.entry = {.count = 1, .reusable = false}}, SHIFT(7),
  [169] = {.entry = {.count = 1, .reusable = true}}, SHIFT(7),
  [171] = {.entry = {.count = 1, .reusable = true}}, SHIFT(52),
  [173] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_source_file, 1),
  [175] = {.entry = {.count = 1, .reusable = false}}, SHIFT(16),
  [177] = {.entry = {.count = 1, .reusable = true}}, SHIFT(16),
  [179] = {.entry = {.count = 1, .reusable = true}}, SHIFT(214),
  [181] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(16),
  [184] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(98),
  [187] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(67),
  [190] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(68),
  [193] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(70),
  [196] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(20),
  [199] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(71),
  [202] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(73),
  [205] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(73),
  [208] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(16),
  [211] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(62),
  [214] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(3),
  [217] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(10),
  [220] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(11),
  [223] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(74),
  [226] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(123),
  [229] = {.entry = {.count = 1, .reusable = true}}, SHIFT(84),
  [231] = {.entry = {.count = 1, .reusable = true}}, SHIFT(63),
  [233] = {.entry = {.count = 1, .reusable = false}}, SHIFT(103),
  [235] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym__token, 1),
  [237] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym__token, 1),
  [239] = {.entry = {.count = 1, .reusable = false}}, SHIFT(231),
  [241] = {.entry = {.count = 1, .reusable = false}}, SHIFT(53),
  [243] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_class_declaration, 5, .production_id = 8),
  [245] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_class_declaration, 5, .production_id = 8),
  [247] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_brackets, 3),
  [249] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_brackets, 3),
  [251] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_extension_declaration, 6, .production_id = 15),
  [253] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_extension_declaration, 6, .production_id = 15),
  [255] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 6, .production_id = 14),
  [257] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 6, .production_id = 14),
  [259] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_extension_declaration, 6, .production_id = 13),
  [261] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_extension_declaration, 6, .production_id = 13),
  [263] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 5, .production_id = 12),
  [265] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 5, .production_id = 12),
  [267] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_impl_block, 5, .production_id = 11),
  [269] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_impl_block, 5, .production_id = 11),
  [271] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_extension_declaration, 5, .production_id = 10),
  [273] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_extension_declaration, 5, .production_id = 10),
  [275] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 5, .production_id = 9),
  [277] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 5, .production_id = 9),
  [279] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_interface_declaration, 5, .production_id = 8),
  [281] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_interface_declaration, 5, .production_id = 8),
  [283] = {.entry = {.count = 1, .reusable = false}}, SHIFT(228),
  [285] = {.entry = {.count = 1, .reusable = false}}, SHIFT(241),
  [287] = {.entry = {.count = 1, .reusable = false}}, SHIFT(226),
  [289] = {.entry = {.count = 1, .reusable = false}}, SHIFT(234),
  [291] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 4, .production_id = 7),
  [293] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 4, .production_id = 7),
  [295] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_impl_block, 4, .production_id = 6),
  [297] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_impl_block, 4, .production_id = 6),
  [299] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_interface_declaration, 4, .production_id = 5),
  [301] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_interface_declaration, 4, .production_id = 5),
  [303] = {.entry = {.count = 1, .reusable = false}}, SHIFT(120),
  [305] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_class_declaration, 4, .production_id = 5),
  [307] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_class_declaration, 4, .production_id = 5),
  [309] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_interface_declaration, 4, .production_id = 4),
  [311] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_interface_declaration, 4, .production_id = 4),
  [313] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 6, .production_id = 17),
  [315] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 6, .production_id = 17),
  [317] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_class_declaration, 4, .production_id = 4),
  [319] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_class_declaration, 4, .production_id = 4),
  [321] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_string, 3),
  [323] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_string, 3),
  [325] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_braces, 3),
  [327] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_braces, 3),
  [329] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_impl_block, 6, .production_id = 16),
  [331] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_impl_block, 6, .production_id = 16),
  [333] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_parentheses, 3),
  [335] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_parentheses, 3),
  [337] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_impl_block, 3, .production_id = 3),
  [339] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_impl_block, 3, .production_id = 3),
  [341] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_interface_declaration, 3, .production_id = 2),
  [343] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_interface_declaration, 3, .production_id = 2),
  [345] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_class_declaration, 3, .production_id = 2),
  [347] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_class_declaration, 3, .production_id = 2),
  [349] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_extension_declaration, 7, .production_id = 18),
  [351] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_extension_declaration, 7, .production_id = 18),
  [353] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_string, 2),
  [355] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_string, 2),
  [357] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_braces, 2),
  [359] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_braces, 2),
  [361] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_brackets, 2),
  [363] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_brackets, 2),
  [365] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_parentheses, 2),
  [367] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_parentheses, 2),
  [369] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_field, 2, .production_id = 1),
  [371] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_field, 2, .production_id = 1),
  [373] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_boolean, 1),
  [375] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_boolean, 1),
  [377] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 7, .production_id = 19),
  [379] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 7, .production_id = 19),
  [381] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_operator, 1),
  [383] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_operator, 1),
  [385] = {.entry = {.count = 1, .reusable = false}}, SHIFT(149),
  [387] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 7, .production_id = 20),
  [389] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 7, .production_id = 20),
  [391] = {.entry = {.count = 1, .reusable = false}}, SHIFT(118),
  [393] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_function_definition, 8, .production_id = 21),
  [395] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_function_definition, 8, .production_id = 21),
  [397] = {.entry = {.count = 1, .reusable = false}}, SHIFT(179),
  [399] = {.entry = {.count = 1, .reusable = false}}, SHIFT(77),
  [401] = {.entry = {.count = 1, .reusable = false}}, SHIFT(141),
  [403] = {.entry = {.count = 1, .reusable = false}}, SHIFT(171),
  [405] = {.entry = {.count = 1, .reusable = false}}, SHIFT(144),
  [407] = {.entry = {.count = 1, .reusable = false}}, SHIFT(162),
  [409] = {.entry = {.count = 1, .reusable = false}}, SHIFT(237),
  [411] = {.entry = {.count = 1, .reusable = false}}, SHIFT(235),
  [413] = {.entry = {.count = 1, .reusable = false}}, SHIFT(233),
  [415] = {.entry = {.count = 1, .reusable = false}}, SHIFT(232),
  [417] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type, 1),
  [419] = {.entry = {.count = 1, .reusable = true}}, SHIFT(111),
  [421] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type_arguments, 5),
  [423] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type_arguments, 4),
  [425] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type_arguments, 3),
  [427] = {.entry = {.count = 1, .reusable = true}}, SHIFT(104),
  [429] = {.entry = {.count = 1, .reusable = true}}, SHIFT(106),
  [431] = {.entry = {.count = 1, .reusable = true}}, SHIFT(4),
  [433] = {.entry = {.count = 1, .reusable = true}}, SHIFT(105),
  [435] = {.entry = {.count = 1, .reusable = true}}, SHIFT(103),
  [437] = {.entry = {.count = 1, .reusable = false}}, SHIFT(41),
  [439] = {.entry = {.count = 1, .reusable = false}}, SHIFT(140),
  [441] = {.entry = {.count = 1, .reusable = true}}, SHIFT(140),
  [443] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type, 2),
  [445] = {.entry = {.count = 1, .reusable = true}}, SHIFT(231),
  [447] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_type_parameters, 4),
  [449] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type_parameters, 4),
  [451] = {.entry = {.count = 1, .reusable = false}}, SHIFT(49),
  [453] = {.entry = {.count = 1, .reusable = false}}, SHIFT(112),
  [455] = {.entry = {.count = 1, .reusable = true}}, SHIFT(112),
  [457] = {.entry = {.count = 1, .reusable = false}}, SHIFT(81),
  [459] = {.entry = {.count = 1, .reusable = false}}, SHIFT(158),
  [461] = {.entry = {.count = 1, .reusable = true}}, SHIFT(158),
  [463] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type, 4),
  [465] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_type_parameters, 5),
  [467] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type_parameters, 5),
  [469] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type, 5),
  [471] = {.entry = {.count = 1, .reusable = false}}, REDUCE(aux_sym_string_repeat1, 2),
  [473] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_string_repeat1, 2), SHIFT_REPEAT(140),
  [476] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_string_repeat1, 2), SHIFT_REPEAT(140),
  [479] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_type_parameters, 3),
  [481] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_type_parameters, 3),
  [483] = {.entry = {.count = 1, .reusable = false}}, SHIFT(76),
  [485] = {.entry = {.count = 1, .reusable = true}}, SHIFT(128),
  [487] = {.entry = {.count = 1, .reusable = true}}, SHIFT(131),
  [489] = {.entry = {.count = 1, .reusable = true}}, SHIFT(126),
  [491] = {.entry = {.count = 1, .reusable = true}}, SHIFT(143),
  [493] = {.entry = {.count = 1, .reusable = true}}, SHIFT(152),
  [495] = {.entry = {.count = 1, .reusable = true}}, SHIFT(121),
  [497] = {.entry = {.count = 1, .reusable = true}}, SHIFT(190),
  [499] = {.entry = {.count = 1, .reusable = true}}, SHIFT(153),
  [501] = {.entry = {.count = 1, .reusable = true}}, SHIFT(159),
  [503] = {.entry = {.count = 1, .reusable = true}}, SHIFT(110),
  [505] = {.entry = {.count = 1, .reusable = true}}, SHIFT(133),
  [507] = {.entry = {.count = 1, .reusable = true}}, SHIFT(108),
  [509] = {.entry = {.count = 1, .reusable = true}}, SHIFT(107),
  [511] = {.entry = {.count = 1, .reusable = true}}, SHIFT(195),
  [513] = {.entry = {.count = 1, .reusable = true}}, SHIFT(119),
  [515] = {.entry = {.count = 1, .reusable = true}}, SHIFT(113),
  [517] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_type_arguments_repeat1, 2), SHIFT_REPEAT(139),
  [520] = {.entry = {.count = 1, .reusable = true}}, REDUCE(aux_sym_type_arguments_repeat1, 2),
  [522] = {.entry = {.count = 1, .reusable = true}}, SHIFT(109),
  [524] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_type_parameters_repeat1, 2), SHIFT_REPEAT(229),
  [527] = {.entry = {.count = 1, .reusable = true}}, REDUCE(aux_sym_type_parameters_repeat1, 2),
  [529] = {.entry = {.count = 1, .reusable = true}}, SHIFT(142),
  [531] = {.entry = {.count = 1, .reusable = true}}, SHIFT(137),
  [533] = {.entry = {.count = 1, .reusable = true}}, SHIFT(138),
  [535] = {.entry = {.count = 1, .reusable = true}}, SHIFT(130),
  [537] = {.entry = {.count = 1, .reusable = true}}, SHIFT(117),
  [539] = {.entry = {.count = 1, .reusable = true}}, SHIFT(127),
  [541] = {.entry = {.count = 1, .reusable = true}}, SHIFT(194),
  [543] = {.entry = {.count = 1, .reusable = true}}, SHIFT(132),
  [545] = {.entry = {.count = 1, .reusable = true}}, SHIFT(148),
  [547] = {.entry = {.count = 1, .reusable = true}}, SHIFT(160),
  [549] = {.entry = {.count = 1, .reusable = true}}, SHIFT(116),
  [551] = {.entry = {.count = 1, .reusable = true}}, SHIFT(135),
  [553] = {.entry = {.count = 1, .reusable = true}}, SHIFT(151),
  [555] = {.entry = {.count = 1, .reusable = true}}, SHIFT(147),
  [557] = {.entry = {.count = 1, .reusable = true}}, SHIFT(124),
  [559] = {.entry = {.count = 1, .reusable = true}}, SHIFT(169),
  [561] = {.entry = {.count = 1, .reusable = true}}, SHIFT(154),
  [563] = {.entry = {.count = 1, .reusable = true}}, SHIFT(155),
  [565] = {.entry = {.count = 1, .reusable = true}}, SHIFT(145),
  [567] = {.entry = {.count = 1, .reusable = true}}, SHIFT(167),
  [569] = {.entry = {.count = 1, .reusable = true}}, SHIFT(115),
  [571] = {.entry = {.count = 1, .reusable = true}}, SHIFT(157),
  [573] = {.entry = {.count = 1, .reusable = true}}, SHIFT(134),
  [575] = {.entry = {.count = 1, .reusable = true}},  ACCEPT_INPUT(),
  [577] = {.entry = {.count = 1, .reusable = true}}, SHIFT(129),
  [579] = {.entry = {.count = 1, .reusable = true}}, SHIFT(180),
};

#ifdef __cplusplus
extern "C" {
#endif
#ifdef _WIN32
#define extern __declspec(dllexport)
#endif

extern const TSLanguage *tree_sitter_compose(void) {
  static const TSLanguage language = {
    .version = LANGUAGE_VERSION,
    .symbol_count = SYMBOL_COUNT,
    .alias_count = ALIAS_COUNT,
    .token_count = TOKEN_COUNT,
    .external_token_count = EXTERNAL_TOKEN_COUNT,
    .state_count = STATE_COUNT,
    .large_state_count = LARGE_STATE_COUNT,
    .production_id_count = PRODUCTION_ID_COUNT,
    .field_count = FIELD_COUNT,
    .max_alias_sequence_length = MAX_ALIAS_SEQUENCE_LENGTH,
    .parse_table = &ts_parse_table[0][0],
    .small_parse_table = ts_small_parse_table,
    .small_parse_table_map = ts_small_parse_table_map,
    .parse_actions = ts_parse_actions,
    .symbol_names = ts_symbol_names,
    .field_names = ts_field_names,
    .field_map_slices = ts_field_map_slices,
    .field_map_entries = ts_field_map_entries,
    .symbol_metadata = ts_symbol_metadata,
    .public_symbol_map = ts_symbol_map,
    .alias_map = ts_non_terminal_alias_map,
    .alias_sequences = &ts_alias_sequences[0][0],
    .lex_modes = ts_lex_modes,
    .lex_fn = ts_lex,
    .keyword_lex_fn = ts_lex_keywords,
    .keyword_capture_token = sym_identifier,
    .primary_state_ids = ts_primary_state_ids,
  };
  return &language;
}
#ifdef __cplusplus
}
#endif
