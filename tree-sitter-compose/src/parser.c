#include <tree_sitter/parser.h>

#if defined(__GNUC__) || defined(__clang__)
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wmissing-field-initializers"
#endif

#define LANGUAGE_VERSION 14
#define STATE_COUNT 47
#define LARGE_STATE_COUNT 41
#define SYMBOL_COUNT 92
#define ALIAS_COUNT 0
#define TOKEN_COUNT 81
#define EXTERNAL_TOKEN_COUNT 0
#define FIELD_COUNT 1
#define MAX_ALIAS_SEQUENCE_LENGTH 3
#define PRODUCTION_ID_COUNT 2

enum {
  sym_identifier = 1,
  anon_sym_as = 2,
  anon_sym_break = 3,
  anon_sym_continue = 4,
  anon_sym_else = 5,
  anon_sym_enum = 6,
  anon_sym_for = 7,
  anon_sym_if = 8,
  anon_sym_import = 9,
  anon_sym_in = 10,
  anon_sym_let = 11,
  anon_sym_loop = 12,
  anon_sym_mut = 13,
  anon_sym_ref = 14,
  anon_sym_pub = 15,
  anon_sym_return = 16,
  anon_sym_while = 17,
  anon_sym_match = 18,
  anon_sym_is = 19,
  anon_sym_fn = 20,
  anon_sym_COMMA = 21,
  anon_sym_SEMI = 22,
  anon_sym_COLON = 23,
  anon_sym_COLON_COLON = 24,
  anon_sym_DOT = 25,
  anon_sym_LPAREN = 26,
  anon_sym_RPAREN = 27,
  anon_sym_LBRACK = 28,
  anon_sym_RBRACK = 29,
  anon_sym_LBRACE = 30,
  anon_sym_RBRACE = 31,
  aux_sym_field_token1 = 32,
  sym_number = 33,
  anon_sym_true = 34,
  anon_sym_false = 35,
  anon_sym_DQUOTE = 36,
  sym_string_content = 37,
  sym_escape_sequence = 38,
  sym_line_comment = 39,
  sym_doc_comment = 40,
  sym_block_comment = 41,
  anon_sym_EQ_EQ = 42,
  anon_sym_BANG_EQ = 43,
  anon_sym_PLUS_EQ = 44,
  anon_sym_DASH_EQ = 45,
  anon_sym_EQ = 46,
  anon_sym_STAR_EQ = 47,
  anon_sym_SLASH_EQ = 48,
  anon_sym_DASH_GT = 49,
  anon_sym_GT = 50,
  anon_sym_EQ_GT = 51,
  anon_sym_DOT_DOT_DOT = 52,
  anon_sym_DOT_DOT_EQ = 53,
  anon_sym_DOT_DOT = 54,
  anon_sym_LT_EQ = 55,
  anon_sym_GT_EQ = 56,
  anon_sym_PIPE_PIPE = 57,
  anon_sym_PIPE_EQ = 58,
  anon_sym_AMP_AMP = 59,
  anon_sym_AMP_EQ = 60,
  anon_sym_TILDE_EQ = 61,
  anon_sym_CARET_EQ = 62,
  anon_sym_STAR = 63,
  anon_sym_PLUS = 64,
  anon_sym_DASH = 65,
  anon_sym_SLASH = 66,
  anon_sym_PERCENT = 67,
  anon_sym_DOLLAR = 68,
  anon_sym_POUND = 69,
  anon_sym_AT = 70,
  anon_sym_CARET = 71,
  anon_sym_BQUOTE = 72,
  anon_sym_SQUOTE = 73,
  anon_sym_BANG = 74,
  anon_sym_TILDE = 75,
  anon_sym_PIPE = 76,
  anon_sym_AMP = 77,
  anon_sym_GT2 = 78,
  anon_sym_LT = 79,
  anon_sym_EQ2 = 80,
  sym_source_file = 81,
  sym__token = 82,
  sym_parentheses = 83,
  sym_brackets = 84,
  sym_braces = 85,
  sym_field = 86,
  sym_boolean = 87,
  sym_string = 88,
  sym_operator = 89,
  aux_sym_source_file_repeat1 = 90,
  aux_sym_string_repeat1 = 91,
};

static const char * const ts_symbol_names[] = {
  [ts_builtin_sym_end] = "end",
  [sym_identifier] = "identifier",
  [anon_sym_as] = "as",
  [anon_sym_break] = "break",
  [anon_sym_continue] = "continue",
  [anon_sym_else] = "else",
  [anon_sym_enum] = "enum",
  [anon_sym_for] = "for",
  [anon_sym_if] = "if",
  [anon_sym_import] = "import",
  [anon_sym_in] = "in",
  [anon_sym_let] = "let",
  [anon_sym_loop] = "loop",
  [anon_sym_mut] = "mut",
  [anon_sym_ref] = "ref",
  [anon_sym_pub] = "pub",
  [anon_sym_return] = "return",
  [anon_sym_while] = "while",
  [anon_sym_match] = "match",
  [anon_sym_is] = "is",
  [anon_sym_fn] = "fn",
  [anon_sym_COMMA] = ",",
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
  [anon_sym_DASH_GT] = "->",
  [anon_sym_GT] = "−>",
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
  [anon_sym_GT2] = ">",
  [anon_sym_LT] = "<",
  [anon_sym_EQ2] = "=",
  [sym_source_file] = "source_file",
  [sym__token] = "_token",
  [sym_parentheses] = "parentheses",
  [sym_brackets] = "brackets",
  [sym_braces] = "braces",
  [sym_field] = "field",
  [sym_boolean] = "boolean",
  [sym_string] = "string",
  [sym_operator] = "operator",
  [aux_sym_source_file_repeat1] = "source_file_repeat1",
  [aux_sym_string_repeat1] = "string_repeat1",
};

static const TSSymbol ts_symbol_map[] = {
  [ts_builtin_sym_end] = ts_builtin_sym_end,
  [sym_identifier] = sym_identifier,
  [anon_sym_as] = anon_sym_as,
  [anon_sym_break] = anon_sym_break,
  [anon_sym_continue] = anon_sym_continue,
  [anon_sym_else] = anon_sym_else,
  [anon_sym_enum] = anon_sym_enum,
  [anon_sym_for] = anon_sym_for,
  [anon_sym_if] = anon_sym_if,
  [anon_sym_import] = anon_sym_import,
  [anon_sym_in] = anon_sym_in,
  [anon_sym_let] = anon_sym_let,
  [anon_sym_loop] = anon_sym_loop,
  [anon_sym_mut] = anon_sym_mut,
  [anon_sym_ref] = anon_sym_ref,
  [anon_sym_pub] = anon_sym_pub,
  [anon_sym_return] = anon_sym_return,
  [anon_sym_while] = anon_sym_while,
  [anon_sym_match] = anon_sym_match,
  [anon_sym_is] = anon_sym_is,
  [anon_sym_fn] = anon_sym_fn,
  [anon_sym_COMMA] = anon_sym_COMMA,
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
  [anon_sym_DASH_GT] = anon_sym_DASH_GT,
  [anon_sym_GT] = anon_sym_GT,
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
  [anon_sym_GT2] = anon_sym_GT2,
  [anon_sym_LT] = anon_sym_LT,
  [anon_sym_EQ2] = anon_sym_EQ2,
  [sym_source_file] = sym_source_file,
  [sym__token] = sym__token,
  [sym_parentheses] = sym_parentheses,
  [sym_brackets] = sym_brackets,
  [sym_braces] = sym_braces,
  [sym_field] = sym_field,
  [sym_boolean] = sym_boolean,
  [sym_string] = sym_string,
  [sym_operator] = sym_operator,
  [aux_sym_source_file_repeat1] = aux_sym_source_file_repeat1,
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
  [anon_sym_for] = {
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
  [anon_sym_mut] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_ref] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_pub] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_return] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_while] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_match] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_is] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_fn] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_COMMA] = {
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
  [anon_sym_DASH_GT] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_GT] = {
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
  [anon_sym_GT2] = {
    .visible = true,
    .named = false,
  },
  [anon_sym_LT] = {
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
  [aux_sym_string_repeat1] = {
    .visible = false,
    .named = false,
  },
};

enum {
  field_name = 1,
};

static const char * const ts_field_names[] = {
  [0] = NULL,
  [field_name] = "name",
};

static const TSFieldMapSlice ts_field_map_slices[PRODUCTION_ID_COUNT] = {
  [1] = {.index = 0, .length = 1},
};

static const TSFieldMapEntry ts_field_map_entries[] = {
  [0] =
    {field_name, 1},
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
  [4] = 2,
  [5] = 5,
  [6] = 6,
  [7] = 7,
  [8] = 8,
  [9] = 9,
  [10] = 6,
  [11] = 11,
  [12] = 5,
  [13] = 9,
  [14] = 8,
  [15] = 3,
  [16] = 7,
  [17] = 17,
  [18] = 18,
  [19] = 19,
  [20] = 20,
  [21] = 21,
  [22] = 22,
  [23] = 23,
  [24] = 24,
  [25] = 25,
  [26] = 26,
  [27] = 27,
  [28] = 28,
  [29] = 17,
  [30] = 28,
  [31] = 26,
  [32] = 18,
  [33] = 25,
  [34] = 19,
  [35] = 21,
  [36] = 22,
  [37] = 23,
  [38] = 24,
  [39] = 20,
  [40] = 27,
  [41] = 41,
  [42] = 42,
  [43] = 43,
  [44] = 43,
  [45] = 42,
  [46] = 46,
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
      if (eof) ADVANCE(10);
      if (lookahead == '!') ADVANCE(73);
      if (lookahead == '"') ADVANCE(27);
      if (lookahead == '#') ADVANCE(68);
      if (lookahead == '$') ADVANCE(67);
      if (lookahead == '%') ADVANCE(66);
      if (lookahead == '&') ADVANCE(76);
      if (lookahead == '\'') ADVANCE(72);
      if (lookahead == '(') ADVANCE(16);
      if (lookahead == ')') ADVANCE(17);
      if (lookahead == '*') ADVANCE(62);
      if (lookahead == '+') ADVANCE(63);
      if (lookahead == ',') ADVANCE(11);
      if (lookahead == '-') ADVANCE(64);
      if (lookahead == '.') ADVANCE(15);
      if (lookahead == '/') ADVANCE(65);
      if (lookahead == ':') ADVANCE(13);
      if (lookahead == ';') ADVANCE(12);
      if (lookahead == '<') ADVANCE(78);
      if (lookahead == '=') ADVANCE(79);
      if (lookahead == '>') ADVANCE(77);
      if (lookahead == '@') ADVANCE(69);
      if (lookahead == '[') ADVANCE(18);
      if (lookahead == '\\') ADVANCE(8);
      if (lookahead == ']') ADVANCE(19);
      if (lookahead == '^') ADVANCE(70);
      if (lookahead == '`') ADVANCE(71);
      if (lookahead == '{') ADVANCE(20);
      if (lookahead == '|') ADVANCE(75);
      if (lookahead == '}') ADVANCE(21);
      if (lookahead == '~') ADVANCE(74);
      if (lookahead == 8722) ADVANCE(4);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') SKIP(9)
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(24);
      if (aux_sym_field_token1_character_set_1(lookahead)) ADVANCE(22);
      END_STATE();
    case 1:
      if (lookahead == '"') ADVANCE(27);
      if (lookahead == '/') ADVANCE(28);
      if (lookahead == '\\') ADVANCE(8);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') ADVANCE(31);
      if (lookahead != 0) ADVANCE(34);
      END_STATE();
    case 2:
      if (lookahead == '*') ADVANCE(2);
      if (lookahead == '/') ADVANCE(40);
      if (lookahead != 0) ADVANCE(3);
      END_STATE();
    case 3:
      if (lookahead == '*') ADVANCE(2);
      if (lookahead != 0) ADVANCE(3);
      END_STATE();
    case 4:
      if (lookahead == '=') ADVANCE(45);
      if (lookahead == '>') ADVANCE(49);
      END_STATE();
    case 5:
      if (lookahead == '+' ||
          lookahead == '-') ADVANCE(7);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(26);
      END_STATE();
    case 6:
      if (lookahead == 'E' ||
          lookahead == 'e') ADVANCE(5);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(25);
      END_STATE();
    case 7:
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(26);
      END_STATE();
    case 8:
      if (lookahead != 0) ADVANCE(35);
      END_STATE();
    case 9:
      if (eof) ADVANCE(10);
      if (lookahead == '!') ADVANCE(73);
      if (lookahead == '"') ADVANCE(27);
      if (lookahead == '#') ADVANCE(68);
      if (lookahead == '$') ADVANCE(67);
      if (lookahead == '%') ADVANCE(66);
      if (lookahead == '&') ADVANCE(76);
      if (lookahead == '\'') ADVANCE(72);
      if (lookahead == '(') ADVANCE(16);
      if (lookahead == ')') ADVANCE(17);
      if (lookahead == '*') ADVANCE(62);
      if (lookahead == '+') ADVANCE(63);
      if (lookahead == ',') ADVANCE(11);
      if (lookahead == '-') ADVANCE(64);
      if (lookahead == '.') ADVANCE(15);
      if (lookahead == '/') ADVANCE(65);
      if (lookahead == ':') ADVANCE(13);
      if (lookahead == ';') ADVANCE(12);
      if (lookahead == '<') ADVANCE(78);
      if (lookahead == '=') ADVANCE(79);
      if (lookahead == '>') ADVANCE(77);
      if (lookahead == '@') ADVANCE(69);
      if (lookahead == '[') ADVANCE(18);
      if (lookahead == ']') ADVANCE(19);
      if (lookahead == '^') ADVANCE(70);
      if (lookahead == '`') ADVANCE(71);
      if (lookahead == '{') ADVANCE(20);
      if (lookahead == '|') ADVANCE(75);
      if (lookahead == '}') ADVANCE(21);
      if (lookahead == '~') ADVANCE(74);
      if (lookahead == 8722) ADVANCE(4);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') SKIP(9)
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(24);
      if (sym_identifier_character_set_1(lookahead)) ADVANCE(23);
      END_STATE();
    case 10:
      ACCEPT_TOKEN(ts_builtin_sym_end);
      END_STATE();
    case 11:
      ACCEPT_TOKEN(anon_sym_COMMA);
      END_STATE();
    case 12:
      ACCEPT_TOKEN(anon_sym_SEMI);
      END_STATE();
    case 13:
      ACCEPT_TOKEN(anon_sym_COLON);
      if (lookahead == ':') ADVANCE(14);
      END_STATE();
    case 14:
      ACCEPT_TOKEN(anon_sym_COLON_COLON);
      END_STATE();
    case 15:
      ACCEPT_TOKEN(anon_sym_DOT);
      if (lookahead == '.') ADVANCE(53);
      END_STATE();
    case 16:
      ACCEPT_TOKEN(anon_sym_LPAREN);
      END_STATE();
    case 17:
      ACCEPT_TOKEN(anon_sym_RPAREN);
      END_STATE();
    case 18:
      ACCEPT_TOKEN(anon_sym_LBRACK);
      END_STATE();
    case 19:
      ACCEPT_TOKEN(anon_sym_RBRACK);
      END_STATE();
    case 20:
      ACCEPT_TOKEN(anon_sym_LBRACE);
      END_STATE();
    case 21:
      ACCEPT_TOKEN(anon_sym_RBRACE);
      END_STATE();
    case 22:
      ACCEPT_TOKEN(aux_sym_field_token1);
      if (aux_sym_field_token1_character_set_2(lookahead)) ADVANCE(22);
      END_STATE();
    case 23:
      ACCEPT_TOKEN(sym_identifier);
      if (aux_sym_field_token1_character_set_2(lookahead)) ADVANCE(23);
      END_STATE();
    case 24:
      ACCEPT_TOKEN(sym_number);
      if (lookahead == '.') ADVANCE(6);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(24);
      END_STATE();
    case 25:
      ACCEPT_TOKEN(sym_number);
      if (lookahead == 'E' ||
          lookahead == 'e') ADVANCE(5);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(25);
      END_STATE();
    case 26:
      ACCEPT_TOKEN(sym_number);
      if (('0' <= lookahead && lookahead <= '9')) ADVANCE(26);
      END_STATE();
    case 27:
      ACCEPT_TOKEN(anon_sym_DQUOTE);
      END_STATE();
    case 28:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '*') ADVANCE(30);
      if (lookahead == '/') ADVANCE(32);
      if (lookahead != 0 &&
          lookahead != '"' &&
          lookahead != '\\') ADVANCE(34);
      END_STATE();
    case 29:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '*') ADVANCE(29);
      if (lookahead == '/') ADVANCE(34);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(3);
      if (lookahead != 0) ADVANCE(30);
      END_STATE();
    case 30:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '*') ADVANCE(29);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(3);
      if (lookahead != 0) ADVANCE(30);
      END_STATE();
    case 31:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '/') ADVANCE(28);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') ADVANCE(31);
      if (lookahead != 0 &&
          lookahead != '"' &&
          lookahead != '\\') ADVANCE(34);
      END_STATE();
    case 32:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '/') ADVANCE(38);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(37);
      if (('\n' <= lookahead && lookahead <= '\r') ||
          lookahead == 133 ||
          lookahead == 8232 ||
          lookahead == 8233) ADVANCE(34);
      if (lookahead != 0) ADVANCE(33);
      END_STATE();
    case 33:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(37);
      if (('\n' <= lookahead && lookahead <= '\r') ||
          lookahead == 133 ||
          lookahead == 8232 ||
          lookahead == 8233) ADVANCE(34);
      if (lookahead != 0) ADVANCE(33);
      END_STATE();
    case 34:
      ACCEPT_TOKEN(sym_string_content);
      if (lookahead != 0 &&
          lookahead != '"' &&
          lookahead != '\\') ADVANCE(34);
      END_STATE();
    case 35:
      ACCEPT_TOKEN(sym_escape_sequence);
      END_STATE();
    case 36:
      ACCEPT_TOKEN(sym_line_comment);
      if (lookahead == '/') ADVANCE(39);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(37);
      END_STATE();
    case 37:
      ACCEPT_TOKEN(sym_line_comment);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(37);
      END_STATE();
    case 38:
      ACCEPT_TOKEN(sym_doc_comment);
      if (lookahead == '"' ||
          lookahead == '\\') ADVANCE(39);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(38);
      END_STATE();
    case 39:
      ACCEPT_TOKEN(sym_doc_comment);
      if (lookahead != 0 &&
          (lookahead < '\n' || '\r' < lookahead) &&
          lookahead != 133 &&
          lookahead != 8232 &&
          lookahead != 8233) ADVANCE(39);
      END_STATE();
    case 40:
      ACCEPT_TOKEN(sym_block_comment);
      END_STATE();
    case 41:
      ACCEPT_TOKEN(anon_sym_EQ_EQ);
      END_STATE();
    case 42:
      ACCEPT_TOKEN(anon_sym_BANG_EQ);
      END_STATE();
    case 43:
      ACCEPT_TOKEN(anon_sym_PLUS_EQ);
      END_STATE();
    case 44:
      ACCEPT_TOKEN(anon_sym_DASH_EQ);
      END_STATE();
    case 45:
      ACCEPT_TOKEN(anon_sym_EQ);
      END_STATE();
    case 46:
      ACCEPT_TOKEN(anon_sym_STAR_EQ);
      END_STATE();
    case 47:
      ACCEPT_TOKEN(anon_sym_SLASH_EQ);
      END_STATE();
    case 48:
      ACCEPT_TOKEN(anon_sym_DASH_GT);
      END_STATE();
    case 49:
      ACCEPT_TOKEN(anon_sym_GT);
      END_STATE();
    case 50:
      ACCEPT_TOKEN(anon_sym_EQ_GT);
      END_STATE();
    case 51:
      ACCEPT_TOKEN(anon_sym_DOT_DOT_DOT);
      END_STATE();
    case 52:
      ACCEPT_TOKEN(anon_sym_DOT_DOT_EQ);
      END_STATE();
    case 53:
      ACCEPT_TOKEN(anon_sym_DOT_DOT);
      if (lookahead == '.') ADVANCE(51);
      if (lookahead == '=') ADVANCE(52);
      END_STATE();
    case 54:
      ACCEPT_TOKEN(anon_sym_LT_EQ);
      END_STATE();
    case 55:
      ACCEPT_TOKEN(anon_sym_GT_EQ);
      END_STATE();
    case 56:
      ACCEPT_TOKEN(anon_sym_PIPE_PIPE);
      END_STATE();
    case 57:
      ACCEPT_TOKEN(anon_sym_PIPE_EQ);
      END_STATE();
    case 58:
      ACCEPT_TOKEN(anon_sym_AMP_AMP);
      END_STATE();
    case 59:
      ACCEPT_TOKEN(anon_sym_AMP_EQ);
      END_STATE();
    case 60:
      ACCEPT_TOKEN(anon_sym_TILDE_EQ);
      END_STATE();
    case 61:
      ACCEPT_TOKEN(anon_sym_CARET_EQ);
      END_STATE();
    case 62:
      ACCEPT_TOKEN(anon_sym_STAR);
      if (lookahead == '=') ADVANCE(46);
      END_STATE();
    case 63:
      ACCEPT_TOKEN(anon_sym_PLUS);
      if (lookahead == '=') ADVANCE(43);
      END_STATE();
    case 64:
      ACCEPT_TOKEN(anon_sym_DASH);
      if (lookahead == '=') ADVANCE(44);
      if (lookahead == '>') ADVANCE(48);
      END_STATE();
    case 65:
      ACCEPT_TOKEN(anon_sym_SLASH);
      if (lookahead == '*') ADVANCE(3);
      if (lookahead == '/') ADVANCE(36);
      if (lookahead == '=') ADVANCE(47);
      END_STATE();
    case 66:
      ACCEPT_TOKEN(anon_sym_PERCENT);
      END_STATE();
    case 67:
      ACCEPT_TOKEN(anon_sym_DOLLAR);
      END_STATE();
    case 68:
      ACCEPT_TOKEN(anon_sym_POUND);
      END_STATE();
    case 69:
      ACCEPT_TOKEN(anon_sym_AT);
      END_STATE();
    case 70:
      ACCEPT_TOKEN(anon_sym_CARET);
      if (lookahead == '=') ADVANCE(61);
      END_STATE();
    case 71:
      ACCEPT_TOKEN(anon_sym_BQUOTE);
      END_STATE();
    case 72:
      ACCEPT_TOKEN(anon_sym_SQUOTE);
      END_STATE();
    case 73:
      ACCEPT_TOKEN(anon_sym_BANG);
      if (lookahead == '=') ADVANCE(42);
      END_STATE();
    case 74:
      ACCEPT_TOKEN(anon_sym_TILDE);
      if (lookahead == '=') ADVANCE(60);
      END_STATE();
    case 75:
      ACCEPT_TOKEN(anon_sym_PIPE);
      if (lookahead == '=') ADVANCE(57);
      if (lookahead == '|') ADVANCE(56);
      END_STATE();
    case 76:
      ACCEPT_TOKEN(anon_sym_AMP);
      if (lookahead == '&') ADVANCE(58);
      if (lookahead == '=') ADVANCE(59);
      END_STATE();
    case 77:
      ACCEPT_TOKEN(anon_sym_GT2);
      if (lookahead == '=') ADVANCE(55);
      END_STATE();
    case 78:
      ACCEPT_TOKEN(anon_sym_LT);
      if (lookahead == '=') ADVANCE(54);
      END_STATE();
    case 79:
      ACCEPT_TOKEN(anon_sym_EQ2);
      if (lookahead == '=') ADVANCE(41);
      if (lookahead == '>') ADVANCE(50);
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
      if (lookahead == 't') ADVANCE(11);
      if (lookahead == 'w') ADVANCE(12);
      if (('\t' <= lookahead && lookahead <= '\r') ||
          lookahead == ' ') SKIP(0)
      END_STATE();
    case 1:
      if (lookahead == 's') ADVANCE(13);
      END_STATE();
    case 2:
      if (lookahead == 'r') ADVANCE(14);
      END_STATE();
    case 3:
      if (lookahead == 'o') ADVANCE(15);
      END_STATE();
    case 4:
      if (lookahead == 'l') ADVANCE(16);
      if (lookahead == 'n') ADVANCE(17);
      END_STATE();
    case 5:
      if (lookahead == 'a') ADVANCE(18);
      if (lookahead == 'n') ADVANCE(19);
      if (lookahead == 'o') ADVANCE(20);
      END_STATE();
    case 6:
      if (lookahead == 'f') ADVANCE(21);
      if (lookahead == 'm') ADVANCE(22);
      if (lookahead == 'n') ADVANCE(23);
      if (lookahead == 's') ADVANCE(24);
      END_STATE();
    case 7:
      if (lookahead == 'e') ADVANCE(25);
      if (lookahead == 'o') ADVANCE(26);
      END_STATE();
    case 8:
      if (lookahead == 'a') ADVANCE(27);
      if (lookahead == 'u') ADVANCE(28);
      END_STATE();
    case 9:
      if (lookahead == 'u') ADVANCE(29);
      END_STATE();
    case 10:
      if (lookahead == 'e') ADVANCE(30);
      END_STATE();
    case 11:
      if (lookahead == 'r') ADVANCE(31);
      END_STATE();
    case 12:
      if (lookahead == 'h') ADVANCE(32);
      END_STATE();
    case 13:
      ACCEPT_TOKEN(anon_sym_as);
      END_STATE();
    case 14:
      if (lookahead == 'e') ADVANCE(33);
      END_STATE();
    case 15:
      if (lookahead == 'n') ADVANCE(34);
      END_STATE();
    case 16:
      if (lookahead == 's') ADVANCE(35);
      END_STATE();
    case 17:
      if (lookahead == 'u') ADVANCE(36);
      END_STATE();
    case 18:
      if (lookahead == 'l') ADVANCE(37);
      END_STATE();
    case 19:
      ACCEPT_TOKEN(anon_sym_fn);
      END_STATE();
    case 20:
      if (lookahead == 'r') ADVANCE(38);
      END_STATE();
    case 21:
      ACCEPT_TOKEN(anon_sym_if);
      END_STATE();
    case 22:
      if (lookahead == 'p') ADVANCE(39);
      END_STATE();
    case 23:
      ACCEPT_TOKEN(anon_sym_in);
      END_STATE();
    case 24:
      ACCEPT_TOKEN(anon_sym_is);
      END_STATE();
    case 25:
      if (lookahead == 't') ADVANCE(40);
      END_STATE();
    case 26:
      if (lookahead == 'o') ADVANCE(41);
      END_STATE();
    case 27:
      if (lookahead == 't') ADVANCE(42);
      END_STATE();
    case 28:
      if (lookahead == 't') ADVANCE(43);
      END_STATE();
    case 29:
      if (lookahead == 'b') ADVANCE(44);
      END_STATE();
    case 30:
      if (lookahead == 'f') ADVANCE(45);
      if (lookahead == 't') ADVANCE(46);
      END_STATE();
    case 31:
      if (lookahead == 'u') ADVANCE(47);
      END_STATE();
    case 32:
      if (lookahead == 'i') ADVANCE(48);
      END_STATE();
    case 33:
      if (lookahead == 'a') ADVANCE(49);
      END_STATE();
    case 34:
      if (lookahead == 't') ADVANCE(50);
      END_STATE();
    case 35:
      if (lookahead == 'e') ADVANCE(51);
      END_STATE();
    case 36:
      if (lookahead == 'm') ADVANCE(52);
      END_STATE();
    case 37:
      if (lookahead == 's') ADVANCE(53);
      END_STATE();
    case 38:
      ACCEPT_TOKEN(anon_sym_for);
      END_STATE();
    case 39:
      if (lookahead == 'o') ADVANCE(54);
      END_STATE();
    case 40:
      ACCEPT_TOKEN(anon_sym_let);
      END_STATE();
    case 41:
      if (lookahead == 'p') ADVANCE(55);
      END_STATE();
    case 42:
      if (lookahead == 'c') ADVANCE(56);
      END_STATE();
    case 43:
      ACCEPT_TOKEN(anon_sym_mut);
      END_STATE();
    case 44:
      ACCEPT_TOKEN(anon_sym_pub);
      END_STATE();
    case 45:
      ACCEPT_TOKEN(anon_sym_ref);
      END_STATE();
    case 46:
      if (lookahead == 'u') ADVANCE(57);
      END_STATE();
    case 47:
      if (lookahead == 'e') ADVANCE(58);
      END_STATE();
    case 48:
      if (lookahead == 'l') ADVANCE(59);
      END_STATE();
    case 49:
      if (lookahead == 'k') ADVANCE(60);
      END_STATE();
    case 50:
      if (lookahead == 'i') ADVANCE(61);
      END_STATE();
    case 51:
      ACCEPT_TOKEN(anon_sym_else);
      END_STATE();
    case 52:
      ACCEPT_TOKEN(anon_sym_enum);
      END_STATE();
    case 53:
      if (lookahead == 'e') ADVANCE(62);
      END_STATE();
    case 54:
      if (lookahead == 'r') ADVANCE(63);
      END_STATE();
    case 55:
      ACCEPT_TOKEN(anon_sym_loop);
      END_STATE();
    case 56:
      if (lookahead == 'h') ADVANCE(64);
      END_STATE();
    case 57:
      if (lookahead == 'r') ADVANCE(65);
      END_STATE();
    case 58:
      ACCEPT_TOKEN(anon_sym_true);
      END_STATE();
    case 59:
      if (lookahead == 'e') ADVANCE(66);
      END_STATE();
    case 60:
      ACCEPT_TOKEN(anon_sym_break);
      END_STATE();
    case 61:
      if (lookahead == 'n') ADVANCE(67);
      END_STATE();
    case 62:
      ACCEPT_TOKEN(anon_sym_false);
      END_STATE();
    case 63:
      if (lookahead == 't') ADVANCE(68);
      END_STATE();
    case 64:
      ACCEPT_TOKEN(anon_sym_match);
      END_STATE();
    case 65:
      if (lookahead == 'n') ADVANCE(69);
      END_STATE();
    case 66:
      ACCEPT_TOKEN(anon_sym_while);
      END_STATE();
    case 67:
      if (lookahead == 'u') ADVANCE(70);
      END_STATE();
    case 68:
      ACCEPT_TOKEN(anon_sym_import);
      END_STATE();
    case 69:
      ACCEPT_TOKEN(anon_sym_return);
      END_STATE();
    case 70:
      if (lookahead == 'e') ADVANCE(71);
      END_STATE();
    case 71:
      ACCEPT_TOKEN(anon_sym_continue);
      END_STATE();
    default:
      return false;
  }
}

static const TSLexMode ts_lex_modes[STATE_COUNT] = {
  [0] = {.lex_state = 0},
  [1] = {.lex_state = 9},
  [2] = {.lex_state = 9},
  [3] = {.lex_state = 9},
  [4] = {.lex_state = 9},
  [5] = {.lex_state = 9},
  [6] = {.lex_state = 9},
  [7] = {.lex_state = 9},
  [8] = {.lex_state = 9},
  [9] = {.lex_state = 9},
  [10] = {.lex_state = 9},
  [11] = {.lex_state = 9},
  [12] = {.lex_state = 9},
  [13] = {.lex_state = 9},
  [14] = {.lex_state = 9},
  [15] = {.lex_state = 9},
  [16] = {.lex_state = 9},
  [17] = {.lex_state = 0},
  [18] = {.lex_state = 9},
  [19] = {.lex_state = 9},
  [20] = {.lex_state = 9},
  [21] = {.lex_state = 9},
  [22] = {.lex_state = 9},
  [23] = {.lex_state = 9},
  [24] = {.lex_state = 9},
  [25] = {.lex_state = 9},
  [26] = {.lex_state = 9},
  [27] = {.lex_state = 9},
  [28] = {.lex_state = 9},
  [29] = {.lex_state = 0},
  [30] = {.lex_state = 9},
  [31] = {.lex_state = 9},
  [32] = {.lex_state = 9},
  [33] = {.lex_state = 9},
  [34] = {.lex_state = 9},
  [35] = {.lex_state = 9},
  [36] = {.lex_state = 9},
  [37] = {.lex_state = 9},
  [38] = {.lex_state = 9},
  [39] = {.lex_state = 9},
  [40] = {.lex_state = 9},
  [41] = {.lex_state = 1},
  [42] = {.lex_state = 1},
  [43] = {.lex_state = 1},
  [44] = {.lex_state = 1},
  [45] = {.lex_state = 1},
  [46] = {.lex_state = 0},
};

static const uint16_t ts_parse_table[LARGE_STATE_COUNT][SYMBOL_COUNT] = {
  [0] = {
    [ts_builtin_sym_end] = ACTIONS(1),
    [sym_identifier] = ACTIONS(1),
    [anon_sym_as] = ACTIONS(1),
    [anon_sym_break] = ACTIONS(1),
    [anon_sym_continue] = ACTIONS(1),
    [anon_sym_else] = ACTIONS(1),
    [anon_sym_enum] = ACTIONS(1),
    [anon_sym_for] = ACTIONS(1),
    [anon_sym_if] = ACTIONS(1),
    [anon_sym_import] = ACTIONS(1),
    [anon_sym_in] = ACTIONS(1),
    [anon_sym_let] = ACTIONS(1),
    [anon_sym_loop] = ACTIONS(1),
    [anon_sym_mut] = ACTIONS(1),
    [anon_sym_ref] = ACTIONS(1),
    [anon_sym_pub] = ACTIONS(1),
    [anon_sym_return] = ACTIONS(1),
    [anon_sym_while] = ACTIONS(1),
    [anon_sym_match] = ACTIONS(1),
    [anon_sym_is] = ACTIONS(1),
    [anon_sym_fn] = ACTIONS(1),
    [anon_sym_COMMA] = ACTIONS(1),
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
    [anon_sym_DASH_GT] = ACTIONS(1),
    [anon_sym_GT] = ACTIONS(1),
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
    [anon_sym_GT2] = ACTIONS(1),
    [anon_sym_LT] = ACTIONS(1),
    [anon_sym_EQ2] = ACTIONS(1),
  },
  [1] = {
    [sym_source_file] = STATE(46),
    [sym__token] = STATE(11),
    [sym_parentheses] = STATE(11),
    [sym_brackets] = STATE(11),
    [sym_braces] = STATE(11),
    [sym_field] = STATE(11),
    [sym_boolean] = STATE(11),
    [sym_string] = STATE(11),
    [sym_operator] = STATE(11),
    [aux_sym_source_file_repeat1] = STATE(11),
    [ts_builtin_sym_end] = ACTIONS(7),
    [sym_identifier] = ACTIONS(9),
    [anon_sym_as] = ACTIONS(9),
    [anon_sym_break] = ACTIONS(9),
    [anon_sym_continue] = ACTIONS(9),
    [anon_sym_else] = ACTIONS(9),
    [anon_sym_enum] = ACTIONS(9),
    [anon_sym_for] = ACTIONS(9),
    [anon_sym_if] = ACTIONS(9),
    [anon_sym_import] = ACTIONS(9),
    [anon_sym_in] = ACTIONS(9),
    [anon_sym_let] = ACTIONS(9),
    [anon_sym_loop] = ACTIONS(9),
    [anon_sym_mut] = ACTIONS(9),
    [anon_sym_ref] = ACTIONS(9),
    [anon_sym_pub] = ACTIONS(9),
    [anon_sym_return] = ACTIONS(9),
    [anon_sym_while] = ACTIONS(9),
    [anon_sym_match] = ACTIONS(9),
    [anon_sym_is] = ACTIONS(9),
    [anon_sym_fn] = ACTIONS(9),
    [anon_sym_COMMA] = ACTIONS(11),
    [anon_sym_SEMI] = ACTIONS(11),
    [anon_sym_COLON] = ACTIONS(9),
    [anon_sym_COLON_COLON] = ACTIONS(11),
    [anon_sym_DOT] = ACTIONS(13),
    [anon_sym_LPAREN] = ACTIONS(15),
    [anon_sym_LBRACK] = ACTIONS(17),
    [anon_sym_LBRACE] = ACTIONS(19),
    [sym_number] = ACTIONS(11),
    [anon_sym_true] = ACTIONS(21),
    [anon_sym_false] = ACTIONS(21),
    [anon_sym_DQUOTE] = ACTIONS(23),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(25),
    [anon_sym_BANG_EQ] = ACTIONS(25),
    [anon_sym_PLUS_EQ] = ACTIONS(25),
    [anon_sym_DASH_EQ] = ACTIONS(25),
    [anon_sym_EQ] = ACTIONS(25),
    [anon_sym_STAR_EQ] = ACTIONS(25),
    [anon_sym_SLASH_EQ] = ACTIONS(25),
    [anon_sym_DASH_GT] = ACTIONS(25),
    [anon_sym_GT] = ACTIONS(25),
    [anon_sym_EQ_GT] = ACTIONS(25),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(25),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(25),
    [anon_sym_DOT_DOT] = ACTIONS(27),
    [anon_sym_LT_EQ] = ACTIONS(25),
    [anon_sym_GT_EQ] = ACTIONS(25),
    [anon_sym_PIPE_PIPE] = ACTIONS(25),
    [anon_sym_PIPE_EQ] = ACTIONS(25),
    [anon_sym_AMP_AMP] = ACTIONS(25),
    [anon_sym_AMP_EQ] = ACTIONS(25),
    [anon_sym_TILDE_EQ] = ACTIONS(25),
    [anon_sym_CARET_EQ] = ACTIONS(25),
    [anon_sym_STAR] = ACTIONS(27),
    [anon_sym_PLUS] = ACTIONS(27),
    [anon_sym_DASH] = ACTIONS(27),
    [anon_sym_SLASH] = ACTIONS(27),
    [anon_sym_PERCENT] = ACTIONS(25),
    [anon_sym_DOLLAR] = ACTIONS(25),
    [anon_sym_POUND] = ACTIONS(25),
    [anon_sym_AT] = ACTIONS(25),
    [anon_sym_CARET] = ACTIONS(27),
    [anon_sym_BQUOTE] = ACTIONS(25),
    [anon_sym_SQUOTE] = ACTIONS(25),
    [anon_sym_BANG] = ACTIONS(27),
    [anon_sym_TILDE] = ACTIONS(27),
    [anon_sym_PIPE] = ACTIONS(27),
    [anon_sym_AMP] = ACTIONS(27),
    [anon_sym_GT2] = ACTIONS(27),
    [anon_sym_LT] = ACTIONS(27),
    [anon_sym_EQ2] = ACTIONS(27),
  },
  [2] = {
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(29),
    [anon_sym_as] = ACTIONS(29),
    [anon_sym_break] = ACTIONS(29),
    [anon_sym_continue] = ACTIONS(29),
    [anon_sym_else] = ACTIONS(29),
    [anon_sym_enum] = ACTIONS(29),
    [anon_sym_for] = ACTIONS(29),
    [anon_sym_if] = ACTIONS(29),
    [anon_sym_import] = ACTIONS(29),
    [anon_sym_in] = ACTIONS(29),
    [anon_sym_let] = ACTIONS(29),
    [anon_sym_loop] = ACTIONS(29),
    [anon_sym_mut] = ACTIONS(29),
    [anon_sym_ref] = ACTIONS(29),
    [anon_sym_pub] = ACTIONS(29),
    [anon_sym_return] = ACTIONS(29),
    [anon_sym_while] = ACTIONS(29),
    [anon_sym_match] = ACTIONS(29),
    [anon_sym_is] = ACTIONS(29),
    [anon_sym_fn] = ACTIONS(29),
    [anon_sym_COMMA] = ACTIONS(32),
    [anon_sym_SEMI] = ACTIONS(32),
    [anon_sym_COLON] = ACTIONS(29),
    [anon_sym_COLON_COLON] = ACTIONS(32),
    [anon_sym_DOT] = ACTIONS(35),
    [anon_sym_LPAREN] = ACTIONS(38),
    [anon_sym_RPAREN] = ACTIONS(41),
    [anon_sym_LBRACK] = ACTIONS(43),
    [anon_sym_RBRACK] = ACTIONS(41),
    [anon_sym_LBRACE] = ACTIONS(46),
    [anon_sym_RBRACE] = ACTIONS(41),
    [sym_number] = ACTIONS(32),
    [anon_sym_true] = ACTIONS(49),
    [anon_sym_false] = ACTIONS(49),
    [anon_sym_DQUOTE] = ACTIONS(52),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(55),
    [anon_sym_BANG_EQ] = ACTIONS(55),
    [anon_sym_PLUS_EQ] = ACTIONS(55),
    [anon_sym_DASH_EQ] = ACTIONS(55),
    [anon_sym_EQ] = ACTIONS(55),
    [anon_sym_STAR_EQ] = ACTIONS(55),
    [anon_sym_SLASH_EQ] = ACTIONS(55),
    [anon_sym_DASH_GT] = ACTIONS(55),
    [anon_sym_GT] = ACTIONS(55),
    [anon_sym_EQ_GT] = ACTIONS(55),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(55),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(55),
    [anon_sym_DOT_DOT] = ACTIONS(58),
    [anon_sym_LT_EQ] = ACTIONS(55),
    [anon_sym_GT_EQ] = ACTIONS(55),
    [anon_sym_PIPE_PIPE] = ACTIONS(55),
    [anon_sym_PIPE_EQ] = ACTIONS(55),
    [anon_sym_AMP_AMP] = ACTIONS(55),
    [anon_sym_AMP_EQ] = ACTIONS(55),
    [anon_sym_TILDE_EQ] = ACTIONS(55),
    [anon_sym_CARET_EQ] = ACTIONS(55),
    [anon_sym_STAR] = ACTIONS(58),
    [anon_sym_PLUS] = ACTIONS(58),
    [anon_sym_DASH] = ACTIONS(58),
    [anon_sym_SLASH] = ACTIONS(58),
    [anon_sym_PERCENT] = ACTIONS(55),
    [anon_sym_DOLLAR] = ACTIONS(55),
    [anon_sym_POUND] = ACTIONS(55),
    [anon_sym_AT] = ACTIONS(55),
    [anon_sym_CARET] = ACTIONS(58),
    [anon_sym_BQUOTE] = ACTIONS(55),
    [anon_sym_SQUOTE] = ACTIONS(55),
    [anon_sym_BANG] = ACTIONS(58),
    [anon_sym_TILDE] = ACTIONS(58),
    [anon_sym_PIPE] = ACTIONS(58),
    [anon_sym_AMP] = ACTIONS(58),
    [anon_sym_GT2] = ACTIONS(58),
    [anon_sym_LT] = ACTIONS(58),
    [anon_sym_EQ2] = ACTIONS(58),
  },
  [3] = {
    [sym__token] = STATE(9),
    [sym_parentheses] = STATE(9),
    [sym_brackets] = STATE(9),
    [sym_braces] = STATE(9),
    [sym_field] = STATE(9),
    [sym_boolean] = STATE(9),
    [sym_string] = STATE(9),
    [sym_operator] = STATE(9),
    [aux_sym_source_file_repeat1] = STATE(9),
    [sym_identifier] = ACTIONS(61),
    [anon_sym_as] = ACTIONS(61),
    [anon_sym_break] = ACTIONS(61),
    [anon_sym_continue] = ACTIONS(61),
    [anon_sym_else] = ACTIONS(61),
    [anon_sym_enum] = ACTIONS(61),
    [anon_sym_for] = ACTIONS(61),
    [anon_sym_if] = ACTIONS(61),
    [anon_sym_import] = ACTIONS(61),
    [anon_sym_in] = ACTIONS(61),
    [anon_sym_let] = ACTIONS(61),
    [anon_sym_loop] = ACTIONS(61),
    [anon_sym_mut] = ACTIONS(61),
    [anon_sym_ref] = ACTIONS(61),
    [anon_sym_pub] = ACTIONS(61),
    [anon_sym_return] = ACTIONS(61),
    [anon_sym_while] = ACTIONS(61),
    [anon_sym_match] = ACTIONS(61),
    [anon_sym_is] = ACTIONS(61),
    [anon_sym_fn] = ACTIONS(61),
    [anon_sym_COMMA] = ACTIONS(63),
    [anon_sym_SEMI] = ACTIONS(63),
    [anon_sym_COLON] = ACTIONS(61),
    [anon_sym_COLON_COLON] = ACTIONS(63),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_RPAREN] = ACTIONS(69),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(63),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [4] = {
    [sym__token] = STATE(4),
    [sym_parentheses] = STATE(4),
    [sym_brackets] = STATE(4),
    [sym_braces] = STATE(4),
    [sym_field] = STATE(4),
    [sym_boolean] = STATE(4),
    [sym_string] = STATE(4),
    [sym_operator] = STATE(4),
    [aux_sym_source_file_repeat1] = STATE(4),
    [ts_builtin_sym_end] = ACTIONS(41),
    [sym_identifier] = ACTIONS(83),
    [anon_sym_as] = ACTIONS(83),
    [anon_sym_break] = ACTIONS(83),
    [anon_sym_continue] = ACTIONS(83),
    [anon_sym_else] = ACTIONS(83),
    [anon_sym_enum] = ACTIONS(83),
    [anon_sym_for] = ACTIONS(83),
    [anon_sym_if] = ACTIONS(83),
    [anon_sym_import] = ACTIONS(83),
    [anon_sym_in] = ACTIONS(83),
    [anon_sym_let] = ACTIONS(83),
    [anon_sym_loop] = ACTIONS(83),
    [anon_sym_mut] = ACTIONS(83),
    [anon_sym_ref] = ACTIONS(83),
    [anon_sym_pub] = ACTIONS(83),
    [anon_sym_return] = ACTIONS(83),
    [anon_sym_while] = ACTIONS(83),
    [anon_sym_match] = ACTIONS(83),
    [anon_sym_is] = ACTIONS(83),
    [anon_sym_fn] = ACTIONS(83),
    [anon_sym_COMMA] = ACTIONS(86),
    [anon_sym_SEMI] = ACTIONS(86),
    [anon_sym_COLON] = ACTIONS(83),
    [anon_sym_COLON_COLON] = ACTIONS(86),
    [anon_sym_DOT] = ACTIONS(89),
    [anon_sym_LPAREN] = ACTIONS(92),
    [anon_sym_LBRACK] = ACTIONS(95),
    [anon_sym_LBRACE] = ACTIONS(98),
    [sym_number] = ACTIONS(86),
    [anon_sym_true] = ACTIONS(101),
    [anon_sym_false] = ACTIONS(101),
    [anon_sym_DQUOTE] = ACTIONS(104),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(107),
    [anon_sym_BANG_EQ] = ACTIONS(107),
    [anon_sym_PLUS_EQ] = ACTIONS(107),
    [anon_sym_DASH_EQ] = ACTIONS(107),
    [anon_sym_EQ] = ACTIONS(107),
    [anon_sym_STAR_EQ] = ACTIONS(107),
    [anon_sym_SLASH_EQ] = ACTIONS(107),
    [anon_sym_DASH_GT] = ACTIONS(107),
    [anon_sym_GT] = ACTIONS(107),
    [anon_sym_EQ_GT] = ACTIONS(107),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(107),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(107),
    [anon_sym_DOT_DOT] = ACTIONS(110),
    [anon_sym_LT_EQ] = ACTIONS(107),
    [anon_sym_GT_EQ] = ACTIONS(107),
    [anon_sym_PIPE_PIPE] = ACTIONS(107),
    [anon_sym_PIPE_EQ] = ACTIONS(107),
    [anon_sym_AMP_AMP] = ACTIONS(107),
    [anon_sym_AMP_EQ] = ACTIONS(107),
    [anon_sym_TILDE_EQ] = ACTIONS(107),
    [anon_sym_CARET_EQ] = ACTIONS(107),
    [anon_sym_STAR] = ACTIONS(110),
    [anon_sym_PLUS] = ACTIONS(110),
    [anon_sym_DASH] = ACTIONS(110),
    [anon_sym_SLASH] = ACTIONS(110),
    [anon_sym_PERCENT] = ACTIONS(107),
    [anon_sym_DOLLAR] = ACTIONS(107),
    [anon_sym_POUND] = ACTIONS(107),
    [anon_sym_AT] = ACTIONS(107),
    [anon_sym_CARET] = ACTIONS(110),
    [anon_sym_BQUOTE] = ACTIONS(107),
    [anon_sym_SQUOTE] = ACTIONS(107),
    [anon_sym_BANG] = ACTIONS(110),
    [anon_sym_TILDE] = ACTIONS(110),
    [anon_sym_PIPE] = ACTIONS(110),
    [anon_sym_AMP] = ACTIONS(110),
    [anon_sym_GT2] = ACTIONS(110),
    [anon_sym_LT] = ACTIONS(110),
    [anon_sym_EQ2] = ACTIONS(110),
  },
  [5] = {
    [sym__token] = STATE(14),
    [sym_parentheses] = STATE(14),
    [sym_brackets] = STATE(14),
    [sym_braces] = STATE(14),
    [sym_field] = STATE(14),
    [sym_boolean] = STATE(14),
    [sym_string] = STATE(14),
    [sym_operator] = STATE(14),
    [aux_sym_source_file_repeat1] = STATE(14),
    [sym_identifier] = ACTIONS(113),
    [anon_sym_as] = ACTIONS(113),
    [anon_sym_break] = ACTIONS(113),
    [anon_sym_continue] = ACTIONS(113),
    [anon_sym_else] = ACTIONS(113),
    [anon_sym_enum] = ACTIONS(113),
    [anon_sym_for] = ACTIONS(113),
    [anon_sym_if] = ACTIONS(113),
    [anon_sym_import] = ACTIONS(113),
    [anon_sym_in] = ACTIONS(113),
    [anon_sym_let] = ACTIONS(113),
    [anon_sym_loop] = ACTIONS(113),
    [anon_sym_mut] = ACTIONS(113),
    [anon_sym_ref] = ACTIONS(113),
    [anon_sym_pub] = ACTIONS(113),
    [anon_sym_return] = ACTIONS(113),
    [anon_sym_while] = ACTIONS(113),
    [anon_sym_match] = ACTIONS(113),
    [anon_sym_is] = ACTIONS(113),
    [anon_sym_fn] = ACTIONS(113),
    [anon_sym_COMMA] = ACTIONS(115),
    [anon_sym_SEMI] = ACTIONS(115),
    [anon_sym_COLON] = ACTIONS(113),
    [anon_sym_COLON_COLON] = ACTIONS(115),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_RBRACK] = ACTIONS(117),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(115),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [6] = {
    [sym__token] = STATE(16),
    [sym_parentheses] = STATE(16),
    [sym_brackets] = STATE(16),
    [sym_braces] = STATE(16),
    [sym_field] = STATE(16),
    [sym_boolean] = STATE(16),
    [sym_string] = STATE(16),
    [sym_operator] = STATE(16),
    [aux_sym_source_file_repeat1] = STATE(16),
    [sym_identifier] = ACTIONS(119),
    [anon_sym_as] = ACTIONS(119),
    [anon_sym_break] = ACTIONS(119),
    [anon_sym_continue] = ACTIONS(119),
    [anon_sym_else] = ACTIONS(119),
    [anon_sym_enum] = ACTIONS(119),
    [anon_sym_for] = ACTIONS(119),
    [anon_sym_if] = ACTIONS(119),
    [anon_sym_import] = ACTIONS(119),
    [anon_sym_in] = ACTIONS(119),
    [anon_sym_let] = ACTIONS(119),
    [anon_sym_loop] = ACTIONS(119),
    [anon_sym_mut] = ACTIONS(119),
    [anon_sym_ref] = ACTIONS(119),
    [anon_sym_pub] = ACTIONS(119),
    [anon_sym_return] = ACTIONS(119),
    [anon_sym_while] = ACTIONS(119),
    [anon_sym_match] = ACTIONS(119),
    [anon_sym_is] = ACTIONS(119),
    [anon_sym_fn] = ACTIONS(119),
    [anon_sym_COMMA] = ACTIONS(121),
    [anon_sym_SEMI] = ACTIONS(121),
    [anon_sym_COLON] = ACTIONS(119),
    [anon_sym_COLON_COLON] = ACTIONS(121),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [anon_sym_RBRACE] = ACTIONS(123),
    [sym_number] = ACTIONS(121),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [7] = {
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(125),
    [anon_sym_as] = ACTIONS(125),
    [anon_sym_break] = ACTIONS(125),
    [anon_sym_continue] = ACTIONS(125),
    [anon_sym_else] = ACTIONS(125),
    [anon_sym_enum] = ACTIONS(125),
    [anon_sym_for] = ACTIONS(125),
    [anon_sym_if] = ACTIONS(125),
    [anon_sym_import] = ACTIONS(125),
    [anon_sym_in] = ACTIONS(125),
    [anon_sym_let] = ACTIONS(125),
    [anon_sym_loop] = ACTIONS(125),
    [anon_sym_mut] = ACTIONS(125),
    [anon_sym_ref] = ACTIONS(125),
    [anon_sym_pub] = ACTIONS(125),
    [anon_sym_return] = ACTIONS(125),
    [anon_sym_while] = ACTIONS(125),
    [anon_sym_match] = ACTIONS(125),
    [anon_sym_is] = ACTIONS(125),
    [anon_sym_fn] = ACTIONS(125),
    [anon_sym_COMMA] = ACTIONS(127),
    [anon_sym_SEMI] = ACTIONS(127),
    [anon_sym_COLON] = ACTIONS(125),
    [anon_sym_COLON_COLON] = ACTIONS(127),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [anon_sym_RBRACE] = ACTIONS(129),
    [sym_number] = ACTIONS(127),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [8] = {
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(125),
    [anon_sym_as] = ACTIONS(125),
    [anon_sym_break] = ACTIONS(125),
    [anon_sym_continue] = ACTIONS(125),
    [anon_sym_else] = ACTIONS(125),
    [anon_sym_enum] = ACTIONS(125),
    [anon_sym_for] = ACTIONS(125),
    [anon_sym_if] = ACTIONS(125),
    [anon_sym_import] = ACTIONS(125),
    [anon_sym_in] = ACTIONS(125),
    [anon_sym_let] = ACTIONS(125),
    [anon_sym_loop] = ACTIONS(125),
    [anon_sym_mut] = ACTIONS(125),
    [anon_sym_ref] = ACTIONS(125),
    [anon_sym_pub] = ACTIONS(125),
    [anon_sym_return] = ACTIONS(125),
    [anon_sym_while] = ACTIONS(125),
    [anon_sym_match] = ACTIONS(125),
    [anon_sym_is] = ACTIONS(125),
    [anon_sym_fn] = ACTIONS(125),
    [anon_sym_COMMA] = ACTIONS(127),
    [anon_sym_SEMI] = ACTIONS(127),
    [anon_sym_COLON] = ACTIONS(125),
    [anon_sym_COLON_COLON] = ACTIONS(127),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_RBRACK] = ACTIONS(131),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(127),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [9] = {
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(125),
    [anon_sym_as] = ACTIONS(125),
    [anon_sym_break] = ACTIONS(125),
    [anon_sym_continue] = ACTIONS(125),
    [anon_sym_else] = ACTIONS(125),
    [anon_sym_enum] = ACTIONS(125),
    [anon_sym_for] = ACTIONS(125),
    [anon_sym_if] = ACTIONS(125),
    [anon_sym_import] = ACTIONS(125),
    [anon_sym_in] = ACTIONS(125),
    [anon_sym_let] = ACTIONS(125),
    [anon_sym_loop] = ACTIONS(125),
    [anon_sym_mut] = ACTIONS(125),
    [anon_sym_ref] = ACTIONS(125),
    [anon_sym_pub] = ACTIONS(125),
    [anon_sym_return] = ACTIONS(125),
    [anon_sym_while] = ACTIONS(125),
    [anon_sym_match] = ACTIONS(125),
    [anon_sym_is] = ACTIONS(125),
    [anon_sym_fn] = ACTIONS(125),
    [anon_sym_COMMA] = ACTIONS(127),
    [anon_sym_SEMI] = ACTIONS(127),
    [anon_sym_COLON] = ACTIONS(125),
    [anon_sym_COLON_COLON] = ACTIONS(127),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_RPAREN] = ACTIONS(133),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(127),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [10] = {
    [sym__token] = STATE(7),
    [sym_parentheses] = STATE(7),
    [sym_brackets] = STATE(7),
    [sym_braces] = STATE(7),
    [sym_field] = STATE(7),
    [sym_boolean] = STATE(7),
    [sym_string] = STATE(7),
    [sym_operator] = STATE(7),
    [aux_sym_source_file_repeat1] = STATE(7),
    [sym_identifier] = ACTIONS(135),
    [anon_sym_as] = ACTIONS(135),
    [anon_sym_break] = ACTIONS(135),
    [anon_sym_continue] = ACTIONS(135),
    [anon_sym_else] = ACTIONS(135),
    [anon_sym_enum] = ACTIONS(135),
    [anon_sym_for] = ACTIONS(135),
    [anon_sym_if] = ACTIONS(135),
    [anon_sym_import] = ACTIONS(135),
    [anon_sym_in] = ACTIONS(135),
    [anon_sym_let] = ACTIONS(135),
    [anon_sym_loop] = ACTIONS(135),
    [anon_sym_mut] = ACTIONS(135),
    [anon_sym_ref] = ACTIONS(135),
    [anon_sym_pub] = ACTIONS(135),
    [anon_sym_return] = ACTIONS(135),
    [anon_sym_while] = ACTIONS(135),
    [anon_sym_match] = ACTIONS(135),
    [anon_sym_is] = ACTIONS(135),
    [anon_sym_fn] = ACTIONS(135),
    [anon_sym_COMMA] = ACTIONS(137),
    [anon_sym_SEMI] = ACTIONS(137),
    [anon_sym_COLON] = ACTIONS(135),
    [anon_sym_COLON_COLON] = ACTIONS(137),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [anon_sym_RBRACE] = ACTIONS(139),
    [sym_number] = ACTIONS(137),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [11] = {
    [sym__token] = STATE(4),
    [sym_parentheses] = STATE(4),
    [sym_brackets] = STATE(4),
    [sym_braces] = STATE(4),
    [sym_field] = STATE(4),
    [sym_boolean] = STATE(4),
    [sym_string] = STATE(4),
    [sym_operator] = STATE(4),
    [aux_sym_source_file_repeat1] = STATE(4),
    [ts_builtin_sym_end] = ACTIONS(141),
    [sym_identifier] = ACTIONS(143),
    [anon_sym_as] = ACTIONS(143),
    [anon_sym_break] = ACTIONS(143),
    [anon_sym_continue] = ACTIONS(143),
    [anon_sym_else] = ACTIONS(143),
    [anon_sym_enum] = ACTIONS(143),
    [anon_sym_for] = ACTIONS(143),
    [anon_sym_if] = ACTIONS(143),
    [anon_sym_import] = ACTIONS(143),
    [anon_sym_in] = ACTIONS(143),
    [anon_sym_let] = ACTIONS(143),
    [anon_sym_loop] = ACTIONS(143),
    [anon_sym_mut] = ACTIONS(143),
    [anon_sym_ref] = ACTIONS(143),
    [anon_sym_pub] = ACTIONS(143),
    [anon_sym_return] = ACTIONS(143),
    [anon_sym_while] = ACTIONS(143),
    [anon_sym_match] = ACTIONS(143),
    [anon_sym_is] = ACTIONS(143),
    [anon_sym_fn] = ACTIONS(143),
    [anon_sym_COMMA] = ACTIONS(145),
    [anon_sym_SEMI] = ACTIONS(145),
    [anon_sym_COLON] = ACTIONS(143),
    [anon_sym_COLON_COLON] = ACTIONS(145),
    [anon_sym_DOT] = ACTIONS(13),
    [anon_sym_LPAREN] = ACTIONS(15),
    [anon_sym_LBRACK] = ACTIONS(17),
    [anon_sym_LBRACE] = ACTIONS(19),
    [sym_number] = ACTIONS(145),
    [anon_sym_true] = ACTIONS(21),
    [anon_sym_false] = ACTIONS(21),
    [anon_sym_DQUOTE] = ACTIONS(23),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(25),
    [anon_sym_BANG_EQ] = ACTIONS(25),
    [anon_sym_PLUS_EQ] = ACTIONS(25),
    [anon_sym_DASH_EQ] = ACTIONS(25),
    [anon_sym_EQ] = ACTIONS(25),
    [anon_sym_STAR_EQ] = ACTIONS(25),
    [anon_sym_SLASH_EQ] = ACTIONS(25),
    [anon_sym_DASH_GT] = ACTIONS(25),
    [anon_sym_GT] = ACTIONS(25),
    [anon_sym_EQ_GT] = ACTIONS(25),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(25),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(25),
    [anon_sym_DOT_DOT] = ACTIONS(27),
    [anon_sym_LT_EQ] = ACTIONS(25),
    [anon_sym_GT_EQ] = ACTIONS(25),
    [anon_sym_PIPE_PIPE] = ACTIONS(25),
    [anon_sym_PIPE_EQ] = ACTIONS(25),
    [anon_sym_AMP_AMP] = ACTIONS(25),
    [anon_sym_AMP_EQ] = ACTIONS(25),
    [anon_sym_TILDE_EQ] = ACTIONS(25),
    [anon_sym_CARET_EQ] = ACTIONS(25),
    [anon_sym_STAR] = ACTIONS(27),
    [anon_sym_PLUS] = ACTIONS(27),
    [anon_sym_DASH] = ACTIONS(27),
    [anon_sym_SLASH] = ACTIONS(27),
    [anon_sym_PERCENT] = ACTIONS(25),
    [anon_sym_DOLLAR] = ACTIONS(25),
    [anon_sym_POUND] = ACTIONS(25),
    [anon_sym_AT] = ACTIONS(25),
    [anon_sym_CARET] = ACTIONS(27),
    [anon_sym_BQUOTE] = ACTIONS(25),
    [anon_sym_SQUOTE] = ACTIONS(25),
    [anon_sym_BANG] = ACTIONS(27),
    [anon_sym_TILDE] = ACTIONS(27),
    [anon_sym_PIPE] = ACTIONS(27),
    [anon_sym_AMP] = ACTIONS(27),
    [anon_sym_GT2] = ACTIONS(27),
    [anon_sym_LT] = ACTIONS(27),
    [anon_sym_EQ2] = ACTIONS(27),
  },
  [12] = {
    [sym__token] = STATE(8),
    [sym_parentheses] = STATE(8),
    [sym_brackets] = STATE(8),
    [sym_braces] = STATE(8),
    [sym_field] = STATE(8),
    [sym_boolean] = STATE(8),
    [sym_string] = STATE(8),
    [sym_operator] = STATE(8),
    [aux_sym_source_file_repeat1] = STATE(8),
    [sym_identifier] = ACTIONS(147),
    [anon_sym_as] = ACTIONS(147),
    [anon_sym_break] = ACTIONS(147),
    [anon_sym_continue] = ACTIONS(147),
    [anon_sym_else] = ACTIONS(147),
    [anon_sym_enum] = ACTIONS(147),
    [anon_sym_for] = ACTIONS(147),
    [anon_sym_if] = ACTIONS(147),
    [anon_sym_import] = ACTIONS(147),
    [anon_sym_in] = ACTIONS(147),
    [anon_sym_let] = ACTIONS(147),
    [anon_sym_loop] = ACTIONS(147),
    [anon_sym_mut] = ACTIONS(147),
    [anon_sym_ref] = ACTIONS(147),
    [anon_sym_pub] = ACTIONS(147),
    [anon_sym_return] = ACTIONS(147),
    [anon_sym_while] = ACTIONS(147),
    [anon_sym_match] = ACTIONS(147),
    [anon_sym_is] = ACTIONS(147),
    [anon_sym_fn] = ACTIONS(147),
    [anon_sym_COMMA] = ACTIONS(149),
    [anon_sym_SEMI] = ACTIONS(149),
    [anon_sym_COLON] = ACTIONS(147),
    [anon_sym_COLON_COLON] = ACTIONS(149),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_RBRACK] = ACTIONS(151),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(149),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [13] = {
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(125),
    [anon_sym_as] = ACTIONS(125),
    [anon_sym_break] = ACTIONS(125),
    [anon_sym_continue] = ACTIONS(125),
    [anon_sym_else] = ACTIONS(125),
    [anon_sym_enum] = ACTIONS(125),
    [anon_sym_for] = ACTIONS(125),
    [anon_sym_if] = ACTIONS(125),
    [anon_sym_import] = ACTIONS(125),
    [anon_sym_in] = ACTIONS(125),
    [anon_sym_let] = ACTIONS(125),
    [anon_sym_loop] = ACTIONS(125),
    [anon_sym_mut] = ACTIONS(125),
    [anon_sym_ref] = ACTIONS(125),
    [anon_sym_pub] = ACTIONS(125),
    [anon_sym_return] = ACTIONS(125),
    [anon_sym_while] = ACTIONS(125),
    [anon_sym_match] = ACTIONS(125),
    [anon_sym_is] = ACTIONS(125),
    [anon_sym_fn] = ACTIONS(125),
    [anon_sym_COMMA] = ACTIONS(127),
    [anon_sym_SEMI] = ACTIONS(127),
    [anon_sym_COLON] = ACTIONS(125),
    [anon_sym_COLON_COLON] = ACTIONS(127),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_RPAREN] = ACTIONS(153),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(127),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [14] = {
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(125),
    [anon_sym_as] = ACTIONS(125),
    [anon_sym_break] = ACTIONS(125),
    [anon_sym_continue] = ACTIONS(125),
    [anon_sym_else] = ACTIONS(125),
    [anon_sym_enum] = ACTIONS(125),
    [anon_sym_for] = ACTIONS(125),
    [anon_sym_if] = ACTIONS(125),
    [anon_sym_import] = ACTIONS(125),
    [anon_sym_in] = ACTIONS(125),
    [anon_sym_let] = ACTIONS(125),
    [anon_sym_loop] = ACTIONS(125),
    [anon_sym_mut] = ACTIONS(125),
    [anon_sym_ref] = ACTIONS(125),
    [anon_sym_pub] = ACTIONS(125),
    [anon_sym_return] = ACTIONS(125),
    [anon_sym_while] = ACTIONS(125),
    [anon_sym_match] = ACTIONS(125),
    [anon_sym_is] = ACTIONS(125),
    [anon_sym_fn] = ACTIONS(125),
    [anon_sym_COMMA] = ACTIONS(127),
    [anon_sym_SEMI] = ACTIONS(127),
    [anon_sym_COLON] = ACTIONS(125),
    [anon_sym_COLON_COLON] = ACTIONS(127),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_RBRACK] = ACTIONS(155),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(127),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [15] = {
    [sym__token] = STATE(13),
    [sym_parentheses] = STATE(13),
    [sym_brackets] = STATE(13),
    [sym_braces] = STATE(13),
    [sym_field] = STATE(13),
    [sym_boolean] = STATE(13),
    [sym_string] = STATE(13),
    [sym_operator] = STATE(13),
    [aux_sym_source_file_repeat1] = STATE(13),
    [sym_identifier] = ACTIONS(157),
    [anon_sym_as] = ACTIONS(157),
    [anon_sym_break] = ACTIONS(157),
    [anon_sym_continue] = ACTIONS(157),
    [anon_sym_else] = ACTIONS(157),
    [anon_sym_enum] = ACTIONS(157),
    [anon_sym_for] = ACTIONS(157),
    [anon_sym_if] = ACTIONS(157),
    [anon_sym_import] = ACTIONS(157),
    [anon_sym_in] = ACTIONS(157),
    [anon_sym_let] = ACTIONS(157),
    [anon_sym_loop] = ACTIONS(157),
    [anon_sym_mut] = ACTIONS(157),
    [anon_sym_ref] = ACTIONS(157),
    [anon_sym_pub] = ACTIONS(157),
    [anon_sym_return] = ACTIONS(157),
    [anon_sym_while] = ACTIONS(157),
    [anon_sym_match] = ACTIONS(157),
    [anon_sym_is] = ACTIONS(157),
    [anon_sym_fn] = ACTIONS(157),
    [anon_sym_COMMA] = ACTIONS(159),
    [anon_sym_SEMI] = ACTIONS(159),
    [anon_sym_COLON] = ACTIONS(157),
    [anon_sym_COLON_COLON] = ACTIONS(159),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_RPAREN] = ACTIONS(161),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [sym_number] = ACTIONS(159),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [16] = {
    [sym__token] = STATE(2),
    [sym_parentheses] = STATE(2),
    [sym_brackets] = STATE(2),
    [sym_braces] = STATE(2),
    [sym_field] = STATE(2),
    [sym_boolean] = STATE(2),
    [sym_string] = STATE(2),
    [sym_operator] = STATE(2),
    [aux_sym_source_file_repeat1] = STATE(2),
    [sym_identifier] = ACTIONS(125),
    [anon_sym_as] = ACTIONS(125),
    [anon_sym_break] = ACTIONS(125),
    [anon_sym_continue] = ACTIONS(125),
    [anon_sym_else] = ACTIONS(125),
    [anon_sym_enum] = ACTIONS(125),
    [anon_sym_for] = ACTIONS(125),
    [anon_sym_if] = ACTIONS(125),
    [anon_sym_import] = ACTIONS(125),
    [anon_sym_in] = ACTIONS(125),
    [anon_sym_let] = ACTIONS(125),
    [anon_sym_loop] = ACTIONS(125),
    [anon_sym_mut] = ACTIONS(125),
    [anon_sym_ref] = ACTIONS(125),
    [anon_sym_pub] = ACTIONS(125),
    [anon_sym_return] = ACTIONS(125),
    [anon_sym_while] = ACTIONS(125),
    [anon_sym_match] = ACTIONS(125),
    [anon_sym_is] = ACTIONS(125),
    [anon_sym_fn] = ACTIONS(125),
    [anon_sym_COMMA] = ACTIONS(127),
    [anon_sym_SEMI] = ACTIONS(127),
    [anon_sym_COLON] = ACTIONS(125),
    [anon_sym_COLON_COLON] = ACTIONS(127),
    [anon_sym_DOT] = ACTIONS(65),
    [anon_sym_LPAREN] = ACTIONS(67),
    [anon_sym_LBRACK] = ACTIONS(71),
    [anon_sym_LBRACE] = ACTIONS(73),
    [anon_sym_RBRACE] = ACTIONS(163),
    [sym_number] = ACTIONS(127),
    [anon_sym_true] = ACTIONS(75),
    [anon_sym_false] = ACTIONS(75),
    [anon_sym_DQUOTE] = ACTIONS(77),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(79),
    [anon_sym_BANG_EQ] = ACTIONS(79),
    [anon_sym_PLUS_EQ] = ACTIONS(79),
    [anon_sym_DASH_EQ] = ACTIONS(79),
    [anon_sym_EQ] = ACTIONS(79),
    [anon_sym_STAR_EQ] = ACTIONS(79),
    [anon_sym_SLASH_EQ] = ACTIONS(79),
    [anon_sym_DASH_GT] = ACTIONS(79),
    [anon_sym_GT] = ACTIONS(79),
    [anon_sym_EQ_GT] = ACTIONS(79),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(79),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(79),
    [anon_sym_DOT_DOT] = ACTIONS(81),
    [anon_sym_LT_EQ] = ACTIONS(79),
    [anon_sym_GT_EQ] = ACTIONS(79),
    [anon_sym_PIPE_PIPE] = ACTIONS(79),
    [anon_sym_PIPE_EQ] = ACTIONS(79),
    [anon_sym_AMP_AMP] = ACTIONS(79),
    [anon_sym_AMP_EQ] = ACTIONS(79),
    [anon_sym_TILDE_EQ] = ACTIONS(79),
    [anon_sym_CARET_EQ] = ACTIONS(79),
    [anon_sym_STAR] = ACTIONS(81),
    [anon_sym_PLUS] = ACTIONS(81),
    [anon_sym_DASH] = ACTIONS(81),
    [anon_sym_SLASH] = ACTIONS(81),
    [anon_sym_PERCENT] = ACTIONS(79),
    [anon_sym_DOLLAR] = ACTIONS(79),
    [anon_sym_POUND] = ACTIONS(79),
    [anon_sym_AT] = ACTIONS(79),
    [anon_sym_CARET] = ACTIONS(81),
    [anon_sym_BQUOTE] = ACTIONS(79),
    [anon_sym_SQUOTE] = ACTIONS(79),
    [anon_sym_BANG] = ACTIONS(81),
    [anon_sym_TILDE] = ACTIONS(81),
    [anon_sym_PIPE] = ACTIONS(81),
    [anon_sym_AMP] = ACTIONS(81),
    [anon_sym_GT2] = ACTIONS(81),
    [anon_sym_LT] = ACTIONS(81),
    [anon_sym_EQ2] = ACTIONS(81),
  },
  [17] = {
    [sym_identifier] = ACTIONS(165),
    [anon_sym_as] = ACTIONS(165),
    [anon_sym_break] = ACTIONS(165),
    [anon_sym_continue] = ACTIONS(165),
    [anon_sym_else] = ACTIONS(165),
    [anon_sym_enum] = ACTIONS(165),
    [anon_sym_for] = ACTIONS(165),
    [anon_sym_if] = ACTIONS(165),
    [anon_sym_import] = ACTIONS(165),
    [anon_sym_in] = ACTIONS(165),
    [anon_sym_let] = ACTIONS(165),
    [anon_sym_loop] = ACTIONS(165),
    [anon_sym_mut] = ACTIONS(165),
    [anon_sym_ref] = ACTIONS(165),
    [anon_sym_pub] = ACTIONS(165),
    [anon_sym_return] = ACTIONS(165),
    [anon_sym_while] = ACTIONS(165),
    [anon_sym_match] = ACTIONS(165),
    [anon_sym_is] = ACTIONS(165),
    [anon_sym_fn] = ACTIONS(165),
    [anon_sym_COMMA] = ACTIONS(167),
    [anon_sym_SEMI] = ACTIONS(167),
    [anon_sym_COLON] = ACTIONS(165),
    [anon_sym_COLON_COLON] = ACTIONS(167),
    [anon_sym_DOT] = ACTIONS(165),
    [anon_sym_LPAREN] = ACTIONS(167),
    [anon_sym_RPAREN] = ACTIONS(167),
    [anon_sym_LBRACK] = ACTIONS(167),
    [anon_sym_RBRACK] = ACTIONS(167),
    [anon_sym_LBRACE] = ACTIONS(167),
    [anon_sym_RBRACE] = ACTIONS(167),
    [aux_sym_field_token1] = ACTIONS(169),
    [sym_number] = ACTIONS(167),
    [anon_sym_true] = ACTIONS(165),
    [anon_sym_false] = ACTIONS(165),
    [anon_sym_DQUOTE] = ACTIONS(167),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(167),
    [anon_sym_BANG_EQ] = ACTIONS(167),
    [anon_sym_PLUS_EQ] = ACTIONS(167),
    [anon_sym_DASH_EQ] = ACTIONS(167),
    [anon_sym_EQ] = ACTIONS(167),
    [anon_sym_STAR_EQ] = ACTIONS(167),
    [anon_sym_SLASH_EQ] = ACTIONS(167),
    [anon_sym_DASH_GT] = ACTIONS(167),
    [anon_sym_GT] = ACTIONS(167),
    [anon_sym_EQ_GT] = ACTIONS(167),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(167),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(167),
    [anon_sym_DOT_DOT] = ACTIONS(165),
    [anon_sym_LT_EQ] = ACTIONS(167),
    [anon_sym_GT_EQ] = ACTIONS(167),
    [anon_sym_PIPE_PIPE] = ACTIONS(167),
    [anon_sym_PIPE_EQ] = ACTIONS(167),
    [anon_sym_AMP_AMP] = ACTIONS(167),
    [anon_sym_AMP_EQ] = ACTIONS(167),
    [anon_sym_TILDE_EQ] = ACTIONS(167),
    [anon_sym_CARET_EQ] = ACTIONS(167),
    [anon_sym_STAR] = ACTIONS(165),
    [anon_sym_PLUS] = ACTIONS(165),
    [anon_sym_DASH] = ACTIONS(165),
    [anon_sym_SLASH] = ACTIONS(165),
    [anon_sym_PERCENT] = ACTIONS(167),
    [anon_sym_DOLLAR] = ACTIONS(167),
    [anon_sym_POUND] = ACTIONS(167),
    [anon_sym_AT] = ACTIONS(167),
    [anon_sym_CARET] = ACTIONS(165),
    [anon_sym_BQUOTE] = ACTIONS(167),
    [anon_sym_SQUOTE] = ACTIONS(167),
    [anon_sym_BANG] = ACTIONS(165),
    [anon_sym_TILDE] = ACTIONS(165),
    [anon_sym_PIPE] = ACTIONS(165),
    [anon_sym_AMP] = ACTIONS(165),
    [anon_sym_GT2] = ACTIONS(165),
    [anon_sym_LT] = ACTIONS(165),
    [anon_sym_EQ2] = ACTIONS(165),
  },
  [18] = {
    [sym_identifier] = ACTIONS(171),
    [anon_sym_as] = ACTIONS(171),
    [anon_sym_break] = ACTIONS(171),
    [anon_sym_continue] = ACTIONS(171),
    [anon_sym_else] = ACTIONS(171),
    [anon_sym_enum] = ACTIONS(171),
    [anon_sym_for] = ACTIONS(171),
    [anon_sym_if] = ACTIONS(171),
    [anon_sym_import] = ACTIONS(171),
    [anon_sym_in] = ACTIONS(171),
    [anon_sym_let] = ACTIONS(171),
    [anon_sym_loop] = ACTIONS(171),
    [anon_sym_mut] = ACTIONS(171),
    [anon_sym_ref] = ACTIONS(171),
    [anon_sym_pub] = ACTIONS(171),
    [anon_sym_return] = ACTIONS(171),
    [anon_sym_while] = ACTIONS(171),
    [anon_sym_match] = ACTIONS(171),
    [anon_sym_is] = ACTIONS(171),
    [anon_sym_fn] = ACTIONS(171),
    [anon_sym_COMMA] = ACTIONS(173),
    [anon_sym_SEMI] = ACTIONS(173),
    [anon_sym_COLON] = ACTIONS(171),
    [anon_sym_COLON_COLON] = ACTIONS(173),
    [anon_sym_DOT] = ACTIONS(171),
    [anon_sym_LPAREN] = ACTIONS(173),
    [anon_sym_RPAREN] = ACTIONS(173),
    [anon_sym_LBRACK] = ACTIONS(173),
    [anon_sym_RBRACK] = ACTIONS(173),
    [anon_sym_LBRACE] = ACTIONS(173),
    [anon_sym_RBRACE] = ACTIONS(173),
    [sym_number] = ACTIONS(173),
    [anon_sym_true] = ACTIONS(171),
    [anon_sym_false] = ACTIONS(171),
    [anon_sym_DQUOTE] = ACTIONS(173),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(173),
    [anon_sym_BANG_EQ] = ACTIONS(173),
    [anon_sym_PLUS_EQ] = ACTIONS(173),
    [anon_sym_DASH_EQ] = ACTIONS(173),
    [anon_sym_EQ] = ACTIONS(173),
    [anon_sym_STAR_EQ] = ACTIONS(173),
    [anon_sym_SLASH_EQ] = ACTIONS(173),
    [anon_sym_DASH_GT] = ACTIONS(173),
    [anon_sym_GT] = ACTIONS(173),
    [anon_sym_EQ_GT] = ACTIONS(173),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(173),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(173),
    [anon_sym_DOT_DOT] = ACTIONS(171),
    [anon_sym_LT_EQ] = ACTIONS(173),
    [anon_sym_GT_EQ] = ACTIONS(173),
    [anon_sym_PIPE_PIPE] = ACTIONS(173),
    [anon_sym_PIPE_EQ] = ACTIONS(173),
    [anon_sym_AMP_AMP] = ACTIONS(173),
    [anon_sym_AMP_EQ] = ACTIONS(173),
    [anon_sym_TILDE_EQ] = ACTIONS(173),
    [anon_sym_CARET_EQ] = ACTIONS(173),
    [anon_sym_STAR] = ACTIONS(171),
    [anon_sym_PLUS] = ACTIONS(171),
    [anon_sym_DASH] = ACTIONS(171),
    [anon_sym_SLASH] = ACTIONS(171),
    [anon_sym_PERCENT] = ACTIONS(173),
    [anon_sym_DOLLAR] = ACTIONS(173),
    [anon_sym_POUND] = ACTIONS(173),
    [anon_sym_AT] = ACTIONS(173),
    [anon_sym_CARET] = ACTIONS(171),
    [anon_sym_BQUOTE] = ACTIONS(173),
    [anon_sym_SQUOTE] = ACTIONS(173),
    [anon_sym_BANG] = ACTIONS(171),
    [anon_sym_TILDE] = ACTIONS(171),
    [anon_sym_PIPE] = ACTIONS(171),
    [anon_sym_AMP] = ACTIONS(171),
    [anon_sym_GT2] = ACTIONS(171),
    [anon_sym_LT] = ACTIONS(171),
    [anon_sym_EQ2] = ACTIONS(171),
  },
  [19] = {
    [sym_identifier] = ACTIONS(175),
    [anon_sym_as] = ACTIONS(175),
    [anon_sym_break] = ACTIONS(175),
    [anon_sym_continue] = ACTIONS(175),
    [anon_sym_else] = ACTIONS(175),
    [anon_sym_enum] = ACTIONS(175),
    [anon_sym_for] = ACTIONS(175),
    [anon_sym_if] = ACTIONS(175),
    [anon_sym_import] = ACTIONS(175),
    [anon_sym_in] = ACTIONS(175),
    [anon_sym_let] = ACTIONS(175),
    [anon_sym_loop] = ACTIONS(175),
    [anon_sym_mut] = ACTIONS(175),
    [anon_sym_ref] = ACTIONS(175),
    [anon_sym_pub] = ACTIONS(175),
    [anon_sym_return] = ACTIONS(175),
    [anon_sym_while] = ACTIONS(175),
    [anon_sym_match] = ACTIONS(175),
    [anon_sym_is] = ACTIONS(175),
    [anon_sym_fn] = ACTIONS(175),
    [anon_sym_COMMA] = ACTIONS(177),
    [anon_sym_SEMI] = ACTIONS(177),
    [anon_sym_COLON] = ACTIONS(175),
    [anon_sym_COLON_COLON] = ACTIONS(177),
    [anon_sym_DOT] = ACTIONS(175),
    [anon_sym_LPAREN] = ACTIONS(177),
    [anon_sym_RPAREN] = ACTIONS(177),
    [anon_sym_LBRACK] = ACTIONS(177),
    [anon_sym_RBRACK] = ACTIONS(177),
    [anon_sym_LBRACE] = ACTIONS(177),
    [anon_sym_RBRACE] = ACTIONS(177),
    [sym_number] = ACTIONS(177),
    [anon_sym_true] = ACTIONS(175),
    [anon_sym_false] = ACTIONS(175),
    [anon_sym_DQUOTE] = ACTIONS(177),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(177),
    [anon_sym_BANG_EQ] = ACTIONS(177),
    [anon_sym_PLUS_EQ] = ACTIONS(177),
    [anon_sym_DASH_EQ] = ACTIONS(177),
    [anon_sym_EQ] = ACTIONS(177),
    [anon_sym_STAR_EQ] = ACTIONS(177),
    [anon_sym_SLASH_EQ] = ACTIONS(177),
    [anon_sym_DASH_GT] = ACTIONS(177),
    [anon_sym_GT] = ACTIONS(177),
    [anon_sym_EQ_GT] = ACTIONS(177),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(177),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(177),
    [anon_sym_DOT_DOT] = ACTIONS(175),
    [anon_sym_LT_EQ] = ACTIONS(177),
    [anon_sym_GT_EQ] = ACTIONS(177),
    [anon_sym_PIPE_PIPE] = ACTIONS(177),
    [anon_sym_PIPE_EQ] = ACTIONS(177),
    [anon_sym_AMP_AMP] = ACTIONS(177),
    [anon_sym_AMP_EQ] = ACTIONS(177),
    [anon_sym_TILDE_EQ] = ACTIONS(177),
    [anon_sym_CARET_EQ] = ACTIONS(177),
    [anon_sym_STAR] = ACTIONS(175),
    [anon_sym_PLUS] = ACTIONS(175),
    [anon_sym_DASH] = ACTIONS(175),
    [anon_sym_SLASH] = ACTIONS(175),
    [anon_sym_PERCENT] = ACTIONS(177),
    [anon_sym_DOLLAR] = ACTIONS(177),
    [anon_sym_POUND] = ACTIONS(177),
    [anon_sym_AT] = ACTIONS(177),
    [anon_sym_CARET] = ACTIONS(175),
    [anon_sym_BQUOTE] = ACTIONS(177),
    [anon_sym_SQUOTE] = ACTIONS(177),
    [anon_sym_BANG] = ACTIONS(175),
    [anon_sym_TILDE] = ACTIONS(175),
    [anon_sym_PIPE] = ACTIONS(175),
    [anon_sym_AMP] = ACTIONS(175),
    [anon_sym_GT2] = ACTIONS(175),
    [anon_sym_LT] = ACTIONS(175),
    [anon_sym_EQ2] = ACTIONS(175),
  },
  [20] = {
    [sym_identifier] = ACTIONS(179),
    [anon_sym_as] = ACTIONS(179),
    [anon_sym_break] = ACTIONS(179),
    [anon_sym_continue] = ACTIONS(179),
    [anon_sym_else] = ACTIONS(179),
    [anon_sym_enum] = ACTIONS(179),
    [anon_sym_for] = ACTIONS(179),
    [anon_sym_if] = ACTIONS(179),
    [anon_sym_import] = ACTIONS(179),
    [anon_sym_in] = ACTIONS(179),
    [anon_sym_let] = ACTIONS(179),
    [anon_sym_loop] = ACTIONS(179),
    [anon_sym_mut] = ACTIONS(179),
    [anon_sym_ref] = ACTIONS(179),
    [anon_sym_pub] = ACTIONS(179),
    [anon_sym_return] = ACTIONS(179),
    [anon_sym_while] = ACTIONS(179),
    [anon_sym_match] = ACTIONS(179),
    [anon_sym_is] = ACTIONS(179),
    [anon_sym_fn] = ACTIONS(179),
    [anon_sym_COMMA] = ACTIONS(181),
    [anon_sym_SEMI] = ACTIONS(181),
    [anon_sym_COLON] = ACTIONS(179),
    [anon_sym_COLON_COLON] = ACTIONS(181),
    [anon_sym_DOT] = ACTIONS(179),
    [anon_sym_LPAREN] = ACTIONS(181),
    [anon_sym_RPAREN] = ACTIONS(181),
    [anon_sym_LBRACK] = ACTIONS(181),
    [anon_sym_RBRACK] = ACTIONS(181),
    [anon_sym_LBRACE] = ACTIONS(181),
    [anon_sym_RBRACE] = ACTIONS(181),
    [sym_number] = ACTIONS(181),
    [anon_sym_true] = ACTIONS(179),
    [anon_sym_false] = ACTIONS(179),
    [anon_sym_DQUOTE] = ACTIONS(181),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(181),
    [anon_sym_BANG_EQ] = ACTIONS(181),
    [anon_sym_PLUS_EQ] = ACTIONS(181),
    [anon_sym_DASH_EQ] = ACTIONS(181),
    [anon_sym_EQ] = ACTIONS(181),
    [anon_sym_STAR_EQ] = ACTIONS(181),
    [anon_sym_SLASH_EQ] = ACTIONS(181),
    [anon_sym_DASH_GT] = ACTIONS(181),
    [anon_sym_GT] = ACTIONS(181),
    [anon_sym_EQ_GT] = ACTIONS(181),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(181),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(181),
    [anon_sym_DOT_DOT] = ACTIONS(179),
    [anon_sym_LT_EQ] = ACTIONS(181),
    [anon_sym_GT_EQ] = ACTIONS(181),
    [anon_sym_PIPE_PIPE] = ACTIONS(181),
    [anon_sym_PIPE_EQ] = ACTIONS(181),
    [anon_sym_AMP_AMP] = ACTIONS(181),
    [anon_sym_AMP_EQ] = ACTIONS(181),
    [anon_sym_TILDE_EQ] = ACTIONS(181),
    [anon_sym_CARET_EQ] = ACTIONS(181),
    [anon_sym_STAR] = ACTIONS(179),
    [anon_sym_PLUS] = ACTIONS(179),
    [anon_sym_DASH] = ACTIONS(179),
    [anon_sym_SLASH] = ACTIONS(179),
    [anon_sym_PERCENT] = ACTIONS(181),
    [anon_sym_DOLLAR] = ACTIONS(181),
    [anon_sym_POUND] = ACTIONS(181),
    [anon_sym_AT] = ACTIONS(181),
    [anon_sym_CARET] = ACTIONS(179),
    [anon_sym_BQUOTE] = ACTIONS(181),
    [anon_sym_SQUOTE] = ACTIONS(181),
    [anon_sym_BANG] = ACTIONS(179),
    [anon_sym_TILDE] = ACTIONS(179),
    [anon_sym_PIPE] = ACTIONS(179),
    [anon_sym_AMP] = ACTIONS(179),
    [anon_sym_GT2] = ACTIONS(179),
    [anon_sym_LT] = ACTIONS(179),
    [anon_sym_EQ2] = ACTIONS(179),
  },
  [21] = {
    [sym_identifier] = ACTIONS(183),
    [anon_sym_as] = ACTIONS(183),
    [anon_sym_break] = ACTIONS(183),
    [anon_sym_continue] = ACTIONS(183),
    [anon_sym_else] = ACTIONS(183),
    [anon_sym_enum] = ACTIONS(183),
    [anon_sym_for] = ACTIONS(183),
    [anon_sym_if] = ACTIONS(183),
    [anon_sym_import] = ACTIONS(183),
    [anon_sym_in] = ACTIONS(183),
    [anon_sym_let] = ACTIONS(183),
    [anon_sym_loop] = ACTIONS(183),
    [anon_sym_mut] = ACTIONS(183),
    [anon_sym_ref] = ACTIONS(183),
    [anon_sym_pub] = ACTIONS(183),
    [anon_sym_return] = ACTIONS(183),
    [anon_sym_while] = ACTIONS(183),
    [anon_sym_match] = ACTIONS(183),
    [anon_sym_is] = ACTIONS(183),
    [anon_sym_fn] = ACTIONS(183),
    [anon_sym_COMMA] = ACTIONS(185),
    [anon_sym_SEMI] = ACTIONS(185),
    [anon_sym_COLON] = ACTIONS(183),
    [anon_sym_COLON_COLON] = ACTIONS(185),
    [anon_sym_DOT] = ACTIONS(183),
    [anon_sym_LPAREN] = ACTIONS(185),
    [anon_sym_RPAREN] = ACTIONS(185),
    [anon_sym_LBRACK] = ACTIONS(185),
    [anon_sym_RBRACK] = ACTIONS(185),
    [anon_sym_LBRACE] = ACTIONS(185),
    [anon_sym_RBRACE] = ACTIONS(185),
    [sym_number] = ACTIONS(185),
    [anon_sym_true] = ACTIONS(183),
    [anon_sym_false] = ACTIONS(183),
    [anon_sym_DQUOTE] = ACTIONS(185),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(185),
    [anon_sym_BANG_EQ] = ACTIONS(185),
    [anon_sym_PLUS_EQ] = ACTIONS(185),
    [anon_sym_DASH_EQ] = ACTIONS(185),
    [anon_sym_EQ] = ACTIONS(185),
    [anon_sym_STAR_EQ] = ACTIONS(185),
    [anon_sym_SLASH_EQ] = ACTIONS(185),
    [anon_sym_DASH_GT] = ACTIONS(185),
    [anon_sym_GT] = ACTIONS(185),
    [anon_sym_EQ_GT] = ACTIONS(185),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(185),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(185),
    [anon_sym_DOT_DOT] = ACTIONS(183),
    [anon_sym_LT_EQ] = ACTIONS(185),
    [anon_sym_GT_EQ] = ACTIONS(185),
    [anon_sym_PIPE_PIPE] = ACTIONS(185),
    [anon_sym_PIPE_EQ] = ACTIONS(185),
    [anon_sym_AMP_AMP] = ACTIONS(185),
    [anon_sym_AMP_EQ] = ACTIONS(185),
    [anon_sym_TILDE_EQ] = ACTIONS(185),
    [anon_sym_CARET_EQ] = ACTIONS(185),
    [anon_sym_STAR] = ACTIONS(183),
    [anon_sym_PLUS] = ACTIONS(183),
    [anon_sym_DASH] = ACTIONS(183),
    [anon_sym_SLASH] = ACTIONS(183),
    [anon_sym_PERCENT] = ACTIONS(185),
    [anon_sym_DOLLAR] = ACTIONS(185),
    [anon_sym_POUND] = ACTIONS(185),
    [anon_sym_AT] = ACTIONS(185),
    [anon_sym_CARET] = ACTIONS(183),
    [anon_sym_BQUOTE] = ACTIONS(185),
    [anon_sym_SQUOTE] = ACTIONS(185),
    [anon_sym_BANG] = ACTIONS(183),
    [anon_sym_TILDE] = ACTIONS(183),
    [anon_sym_PIPE] = ACTIONS(183),
    [anon_sym_AMP] = ACTIONS(183),
    [anon_sym_GT2] = ACTIONS(183),
    [anon_sym_LT] = ACTIONS(183),
    [anon_sym_EQ2] = ACTIONS(183),
  },
  [22] = {
    [sym_identifier] = ACTIONS(187),
    [anon_sym_as] = ACTIONS(187),
    [anon_sym_break] = ACTIONS(187),
    [anon_sym_continue] = ACTIONS(187),
    [anon_sym_else] = ACTIONS(187),
    [anon_sym_enum] = ACTIONS(187),
    [anon_sym_for] = ACTIONS(187),
    [anon_sym_if] = ACTIONS(187),
    [anon_sym_import] = ACTIONS(187),
    [anon_sym_in] = ACTIONS(187),
    [anon_sym_let] = ACTIONS(187),
    [anon_sym_loop] = ACTIONS(187),
    [anon_sym_mut] = ACTIONS(187),
    [anon_sym_ref] = ACTIONS(187),
    [anon_sym_pub] = ACTIONS(187),
    [anon_sym_return] = ACTIONS(187),
    [anon_sym_while] = ACTIONS(187),
    [anon_sym_match] = ACTIONS(187),
    [anon_sym_is] = ACTIONS(187),
    [anon_sym_fn] = ACTIONS(187),
    [anon_sym_COMMA] = ACTIONS(189),
    [anon_sym_SEMI] = ACTIONS(189),
    [anon_sym_COLON] = ACTIONS(187),
    [anon_sym_COLON_COLON] = ACTIONS(189),
    [anon_sym_DOT] = ACTIONS(187),
    [anon_sym_LPAREN] = ACTIONS(189),
    [anon_sym_RPAREN] = ACTIONS(189),
    [anon_sym_LBRACK] = ACTIONS(189),
    [anon_sym_RBRACK] = ACTIONS(189),
    [anon_sym_LBRACE] = ACTIONS(189),
    [anon_sym_RBRACE] = ACTIONS(189),
    [sym_number] = ACTIONS(189),
    [anon_sym_true] = ACTIONS(187),
    [anon_sym_false] = ACTIONS(187),
    [anon_sym_DQUOTE] = ACTIONS(189),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(189),
    [anon_sym_BANG_EQ] = ACTIONS(189),
    [anon_sym_PLUS_EQ] = ACTIONS(189),
    [anon_sym_DASH_EQ] = ACTIONS(189),
    [anon_sym_EQ] = ACTIONS(189),
    [anon_sym_STAR_EQ] = ACTIONS(189),
    [anon_sym_SLASH_EQ] = ACTIONS(189),
    [anon_sym_DASH_GT] = ACTIONS(189),
    [anon_sym_GT] = ACTIONS(189),
    [anon_sym_EQ_GT] = ACTIONS(189),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(189),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(189),
    [anon_sym_DOT_DOT] = ACTIONS(187),
    [anon_sym_LT_EQ] = ACTIONS(189),
    [anon_sym_GT_EQ] = ACTIONS(189),
    [anon_sym_PIPE_PIPE] = ACTIONS(189),
    [anon_sym_PIPE_EQ] = ACTIONS(189),
    [anon_sym_AMP_AMP] = ACTIONS(189),
    [anon_sym_AMP_EQ] = ACTIONS(189),
    [anon_sym_TILDE_EQ] = ACTIONS(189),
    [anon_sym_CARET_EQ] = ACTIONS(189),
    [anon_sym_STAR] = ACTIONS(187),
    [anon_sym_PLUS] = ACTIONS(187),
    [anon_sym_DASH] = ACTIONS(187),
    [anon_sym_SLASH] = ACTIONS(187),
    [anon_sym_PERCENT] = ACTIONS(189),
    [anon_sym_DOLLAR] = ACTIONS(189),
    [anon_sym_POUND] = ACTIONS(189),
    [anon_sym_AT] = ACTIONS(189),
    [anon_sym_CARET] = ACTIONS(187),
    [anon_sym_BQUOTE] = ACTIONS(189),
    [anon_sym_SQUOTE] = ACTIONS(189),
    [anon_sym_BANG] = ACTIONS(187),
    [anon_sym_TILDE] = ACTIONS(187),
    [anon_sym_PIPE] = ACTIONS(187),
    [anon_sym_AMP] = ACTIONS(187),
    [anon_sym_GT2] = ACTIONS(187),
    [anon_sym_LT] = ACTIONS(187),
    [anon_sym_EQ2] = ACTIONS(187),
  },
  [23] = {
    [sym_identifier] = ACTIONS(191),
    [anon_sym_as] = ACTIONS(191),
    [anon_sym_break] = ACTIONS(191),
    [anon_sym_continue] = ACTIONS(191),
    [anon_sym_else] = ACTIONS(191),
    [anon_sym_enum] = ACTIONS(191),
    [anon_sym_for] = ACTIONS(191),
    [anon_sym_if] = ACTIONS(191),
    [anon_sym_import] = ACTIONS(191),
    [anon_sym_in] = ACTIONS(191),
    [anon_sym_let] = ACTIONS(191),
    [anon_sym_loop] = ACTIONS(191),
    [anon_sym_mut] = ACTIONS(191),
    [anon_sym_ref] = ACTIONS(191),
    [anon_sym_pub] = ACTIONS(191),
    [anon_sym_return] = ACTIONS(191),
    [anon_sym_while] = ACTIONS(191),
    [anon_sym_match] = ACTIONS(191),
    [anon_sym_is] = ACTIONS(191),
    [anon_sym_fn] = ACTIONS(191),
    [anon_sym_COMMA] = ACTIONS(193),
    [anon_sym_SEMI] = ACTIONS(193),
    [anon_sym_COLON] = ACTIONS(191),
    [anon_sym_COLON_COLON] = ACTIONS(193),
    [anon_sym_DOT] = ACTIONS(191),
    [anon_sym_LPAREN] = ACTIONS(193),
    [anon_sym_RPAREN] = ACTIONS(193),
    [anon_sym_LBRACK] = ACTIONS(193),
    [anon_sym_RBRACK] = ACTIONS(193),
    [anon_sym_LBRACE] = ACTIONS(193),
    [anon_sym_RBRACE] = ACTIONS(193),
    [sym_number] = ACTIONS(193),
    [anon_sym_true] = ACTIONS(191),
    [anon_sym_false] = ACTIONS(191),
    [anon_sym_DQUOTE] = ACTIONS(193),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(193),
    [anon_sym_BANG_EQ] = ACTIONS(193),
    [anon_sym_PLUS_EQ] = ACTIONS(193),
    [anon_sym_DASH_EQ] = ACTIONS(193),
    [anon_sym_EQ] = ACTIONS(193),
    [anon_sym_STAR_EQ] = ACTIONS(193),
    [anon_sym_SLASH_EQ] = ACTIONS(193),
    [anon_sym_DASH_GT] = ACTIONS(193),
    [anon_sym_GT] = ACTIONS(193),
    [anon_sym_EQ_GT] = ACTIONS(193),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(193),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(193),
    [anon_sym_DOT_DOT] = ACTIONS(191),
    [anon_sym_LT_EQ] = ACTIONS(193),
    [anon_sym_GT_EQ] = ACTIONS(193),
    [anon_sym_PIPE_PIPE] = ACTIONS(193),
    [anon_sym_PIPE_EQ] = ACTIONS(193),
    [anon_sym_AMP_AMP] = ACTIONS(193),
    [anon_sym_AMP_EQ] = ACTIONS(193),
    [anon_sym_TILDE_EQ] = ACTIONS(193),
    [anon_sym_CARET_EQ] = ACTIONS(193),
    [anon_sym_STAR] = ACTIONS(191),
    [anon_sym_PLUS] = ACTIONS(191),
    [anon_sym_DASH] = ACTIONS(191),
    [anon_sym_SLASH] = ACTIONS(191),
    [anon_sym_PERCENT] = ACTIONS(193),
    [anon_sym_DOLLAR] = ACTIONS(193),
    [anon_sym_POUND] = ACTIONS(193),
    [anon_sym_AT] = ACTIONS(193),
    [anon_sym_CARET] = ACTIONS(191),
    [anon_sym_BQUOTE] = ACTIONS(193),
    [anon_sym_SQUOTE] = ACTIONS(193),
    [anon_sym_BANG] = ACTIONS(191),
    [anon_sym_TILDE] = ACTIONS(191),
    [anon_sym_PIPE] = ACTIONS(191),
    [anon_sym_AMP] = ACTIONS(191),
    [anon_sym_GT2] = ACTIONS(191),
    [anon_sym_LT] = ACTIONS(191),
    [anon_sym_EQ2] = ACTIONS(191),
  },
  [24] = {
    [sym_identifier] = ACTIONS(195),
    [anon_sym_as] = ACTIONS(195),
    [anon_sym_break] = ACTIONS(195),
    [anon_sym_continue] = ACTIONS(195),
    [anon_sym_else] = ACTIONS(195),
    [anon_sym_enum] = ACTIONS(195),
    [anon_sym_for] = ACTIONS(195),
    [anon_sym_if] = ACTIONS(195),
    [anon_sym_import] = ACTIONS(195),
    [anon_sym_in] = ACTIONS(195),
    [anon_sym_let] = ACTIONS(195),
    [anon_sym_loop] = ACTIONS(195),
    [anon_sym_mut] = ACTIONS(195),
    [anon_sym_ref] = ACTIONS(195),
    [anon_sym_pub] = ACTIONS(195),
    [anon_sym_return] = ACTIONS(195),
    [anon_sym_while] = ACTIONS(195),
    [anon_sym_match] = ACTIONS(195),
    [anon_sym_is] = ACTIONS(195),
    [anon_sym_fn] = ACTIONS(195),
    [anon_sym_COMMA] = ACTIONS(197),
    [anon_sym_SEMI] = ACTIONS(197),
    [anon_sym_COLON] = ACTIONS(195),
    [anon_sym_COLON_COLON] = ACTIONS(197),
    [anon_sym_DOT] = ACTIONS(195),
    [anon_sym_LPAREN] = ACTIONS(197),
    [anon_sym_RPAREN] = ACTIONS(197),
    [anon_sym_LBRACK] = ACTIONS(197),
    [anon_sym_RBRACK] = ACTIONS(197),
    [anon_sym_LBRACE] = ACTIONS(197),
    [anon_sym_RBRACE] = ACTIONS(197),
    [sym_number] = ACTIONS(197),
    [anon_sym_true] = ACTIONS(195),
    [anon_sym_false] = ACTIONS(195),
    [anon_sym_DQUOTE] = ACTIONS(197),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(197),
    [anon_sym_BANG_EQ] = ACTIONS(197),
    [anon_sym_PLUS_EQ] = ACTIONS(197),
    [anon_sym_DASH_EQ] = ACTIONS(197),
    [anon_sym_EQ] = ACTIONS(197),
    [anon_sym_STAR_EQ] = ACTIONS(197),
    [anon_sym_SLASH_EQ] = ACTIONS(197),
    [anon_sym_DASH_GT] = ACTIONS(197),
    [anon_sym_GT] = ACTIONS(197),
    [anon_sym_EQ_GT] = ACTIONS(197),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(197),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(197),
    [anon_sym_DOT_DOT] = ACTIONS(195),
    [anon_sym_LT_EQ] = ACTIONS(197),
    [anon_sym_GT_EQ] = ACTIONS(197),
    [anon_sym_PIPE_PIPE] = ACTIONS(197),
    [anon_sym_PIPE_EQ] = ACTIONS(197),
    [anon_sym_AMP_AMP] = ACTIONS(197),
    [anon_sym_AMP_EQ] = ACTIONS(197),
    [anon_sym_TILDE_EQ] = ACTIONS(197),
    [anon_sym_CARET_EQ] = ACTIONS(197),
    [anon_sym_STAR] = ACTIONS(195),
    [anon_sym_PLUS] = ACTIONS(195),
    [anon_sym_DASH] = ACTIONS(195),
    [anon_sym_SLASH] = ACTIONS(195),
    [anon_sym_PERCENT] = ACTIONS(197),
    [anon_sym_DOLLAR] = ACTIONS(197),
    [anon_sym_POUND] = ACTIONS(197),
    [anon_sym_AT] = ACTIONS(197),
    [anon_sym_CARET] = ACTIONS(195),
    [anon_sym_BQUOTE] = ACTIONS(197),
    [anon_sym_SQUOTE] = ACTIONS(197),
    [anon_sym_BANG] = ACTIONS(195),
    [anon_sym_TILDE] = ACTIONS(195),
    [anon_sym_PIPE] = ACTIONS(195),
    [anon_sym_AMP] = ACTIONS(195),
    [anon_sym_GT2] = ACTIONS(195),
    [anon_sym_LT] = ACTIONS(195),
    [anon_sym_EQ2] = ACTIONS(195),
  },
  [25] = {
    [sym_identifier] = ACTIONS(199),
    [anon_sym_as] = ACTIONS(199),
    [anon_sym_break] = ACTIONS(199),
    [anon_sym_continue] = ACTIONS(199),
    [anon_sym_else] = ACTIONS(199),
    [anon_sym_enum] = ACTIONS(199),
    [anon_sym_for] = ACTIONS(199),
    [anon_sym_if] = ACTIONS(199),
    [anon_sym_import] = ACTIONS(199),
    [anon_sym_in] = ACTIONS(199),
    [anon_sym_let] = ACTIONS(199),
    [anon_sym_loop] = ACTIONS(199),
    [anon_sym_mut] = ACTIONS(199),
    [anon_sym_ref] = ACTIONS(199),
    [anon_sym_pub] = ACTIONS(199),
    [anon_sym_return] = ACTIONS(199),
    [anon_sym_while] = ACTIONS(199),
    [anon_sym_match] = ACTIONS(199),
    [anon_sym_is] = ACTIONS(199),
    [anon_sym_fn] = ACTIONS(199),
    [anon_sym_COMMA] = ACTIONS(201),
    [anon_sym_SEMI] = ACTIONS(201),
    [anon_sym_COLON] = ACTIONS(199),
    [anon_sym_COLON_COLON] = ACTIONS(201),
    [anon_sym_DOT] = ACTIONS(199),
    [anon_sym_LPAREN] = ACTIONS(201),
    [anon_sym_RPAREN] = ACTIONS(201),
    [anon_sym_LBRACK] = ACTIONS(201),
    [anon_sym_RBRACK] = ACTIONS(201),
    [anon_sym_LBRACE] = ACTIONS(201),
    [anon_sym_RBRACE] = ACTIONS(201),
    [sym_number] = ACTIONS(201),
    [anon_sym_true] = ACTIONS(199),
    [anon_sym_false] = ACTIONS(199),
    [anon_sym_DQUOTE] = ACTIONS(201),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(201),
    [anon_sym_BANG_EQ] = ACTIONS(201),
    [anon_sym_PLUS_EQ] = ACTIONS(201),
    [anon_sym_DASH_EQ] = ACTIONS(201),
    [anon_sym_EQ] = ACTIONS(201),
    [anon_sym_STAR_EQ] = ACTIONS(201),
    [anon_sym_SLASH_EQ] = ACTIONS(201),
    [anon_sym_DASH_GT] = ACTIONS(201),
    [anon_sym_GT] = ACTIONS(201),
    [anon_sym_EQ_GT] = ACTIONS(201),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(201),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(201),
    [anon_sym_DOT_DOT] = ACTIONS(199),
    [anon_sym_LT_EQ] = ACTIONS(201),
    [anon_sym_GT_EQ] = ACTIONS(201),
    [anon_sym_PIPE_PIPE] = ACTIONS(201),
    [anon_sym_PIPE_EQ] = ACTIONS(201),
    [anon_sym_AMP_AMP] = ACTIONS(201),
    [anon_sym_AMP_EQ] = ACTIONS(201),
    [anon_sym_TILDE_EQ] = ACTIONS(201),
    [anon_sym_CARET_EQ] = ACTIONS(201),
    [anon_sym_STAR] = ACTIONS(199),
    [anon_sym_PLUS] = ACTIONS(199),
    [anon_sym_DASH] = ACTIONS(199),
    [anon_sym_SLASH] = ACTIONS(199),
    [anon_sym_PERCENT] = ACTIONS(201),
    [anon_sym_DOLLAR] = ACTIONS(201),
    [anon_sym_POUND] = ACTIONS(201),
    [anon_sym_AT] = ACTIONS(201),
    [anon_sym_CARET] = ACTIONS(199),
    [anon_sym_BQUOTE] = ACTIONS(201),
    [anon_sym_SQUOTE] = ACTIONS(201),
    [anon_sym_BANG] = ACTIONS(199),
    [anon_sym_TILDE] = ACTIONS(199),
    [anon_sym_PIPE] = ACTIONS(199),
    [anon_sym_AMP] = ACTIONS(199),
    [anon_sym_GT2] = ACTIONS(199),
    [anon_sym_LT] = ACTIONS(199),
    [anon_sym_EQ2] = ACTIONS(199),
  },
  [26] = {
    [sym_identifier] = ACTIONS(203),
    [anon_sym_as] = ACTIONS(203),
    [anon_sym_break] = ACTIONS(203),
    [anon_sym_continue] = ACTIONS(203),
    [anon_sym_else] = ACTIONS(203),
    [anon_sym_enum] = ACTIONS(203),
    [anon_sym_for] = ACTIONS(203),
    [anon_sym_if] = ACTIONS(203),
    [anon_sym_import] = ACTIONS(203),
    [anon_sym_in] = ACTIONS(203),
    [anon_sym_let] = ACTIONS(203),
    [anon_sym_loop] = ACTIONS(203),
    [anon_sym_mut] = ACTIONS(203),
    [anon_sym_ref] = ACTIONS(203),
    [anon_sym_pub] = ACTIONS(203),
    [anon_sym_return] = ACTIONS(203),
    [anon_sym_while] = ACTIONS(203),
    [anon_sym_match] = ACTIONS(203),
    [anon_sym_is] = ACTIONS(203),
    [anon_sym_fn] = ACTIONS(203),
    [anon_sym_COMMA] = ACTIONS(205),
    [anon_sym_SEMI] = ACTIONS(205),
    [anon_sym_COLON] = ACTIONS(203),
    [anon_sym_COLON_COLON] = ACTIONS(205),
    [anon_sym_DOT] = ACTIONS(203),
    [anon_sym_LPAREN] = ACTIONS(205),
    [anon_sym_RPAREN] = ACTIONS(205),
    [anon_sym_LBRACK] = ACTIONS(205),
    [anon_sym_RBRACK] = ACTIONS(205),
    [anon_sym_LBRACE] = ACTIONS(205),
    [anon_sym_RBRACE] = ACTIONS(205),
    [sym_number] = ACTIONS(205),
    [anon_sym_true] = ACTIONS(203),
    [anon_sym_false] = ACTIONS(203),
    [anon_sym_DQUOTE] = ACTIONS(205),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(205),
    [anon_sym_BANG_EQ] = ACTIONS(205),
    [anon_sym_PLUS_EQ] = ACTIONS(205),
    [anon_sym_DASH_EQ] = ACTIONS(205),
    [anon_sym_EQ] = ACTIONS(205),
    [anon_sym_STAR_EQ] = ACTIONS(205),
    [anon_sym_SLASH_EQ] = ACTIONS(205),
    [anon_sym_DASH_GT] = ACTIONS(205),
    [anon_sym_GT] = ACTIONS(205),
    [anon_sym_EQ_GT] = ACTIONS(205),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(205),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(205),
    [anon_sym_DOT_DOT] = ACTIONS(203),
    [anon_sym_LT_EQ] = ACTIONS(205),
    [anon_sym_GT_EQ] = ACTIONS(205),
    [anon_sym_PIPE_PIPE] = ACTIONS(205),
    [anon_sym_PIPE_EQ] = ACTIONS(205),
    [anon_sym_AMP_AMP] = ACTIONS(205),
    [anon_sym_AMP_EQ] = ACTIONS(205),
    [anon_sym_TILDE_EQ] = ACTIONS(205),
    [anon_sym_CARET_EQ] = ACTIONS(205),
    [anon_sym_STAR] = ACTIONS(203),
    [anon_sym_PLUS] = ACTIONS(203),
    [anon_sym_DASH] = ACTIONS(203),
    [anon_sym_SLASH] = ACTIONS(203),
    [anon_sym_PERCENT] = ACTIONS(205),
    [anon_sym_DOLLAR] = ACTIONS(205),
    [anon_sym_POUND] = ACTIONS(205),
    [anon_sym_AT] = ACTIONS(205),
    [anon_sym_CARET] = ACTIONS(203),
    [anon_sym_BQUOTE] = ACTIONS(205),
    [anon_sym_SQUOTE] = ACTIONS(205),
    [anon_sym_BANG] = ACTIONS(203),
    [anon_sym_TILDE] = ACTIONS(203),
    [anon_sym_PIPE] = ACTIONS(203),
    [anon_sym_AMP] = ACTIONS(203),
    [anon_sym_GT2] = ACTIONS(203),
    [anon_sym_LT] = ACTIONS(203),
    [anon_sym_EQ2] = ACTIONS(203),
  },
  [27] = {
    [sym_identifier] = ACTIONS(207),
    [anon_sym_as] = ACTIONS(207),
    [anon_sym_break] = ACTIONS(207),
    [anon_sym_continue] = ACTIONS(207),
    [anon_sym_else] = ACTIONS(207),
    [anon_sym_enum] = ACTIONS(207),
    [anon_sym_for] = ACTIONS(207),
    [anon_sym_if] = ACTIONS(207),
    [anon_sym_import] = ACTIONS(207),
    [anon_sym_in] = ACTIONS(207),
    [anon_sym_let] = ACTIONS(207),
    [anon_sym_loop] = ACTIONS(207),
    [anon_sym_mut] = ACTIONS(207),
    [anon_sym_ref] = ACTIONS(207),
    [anon_sym_pub] = ACTIONS(207),
    [anon_sym_return] = ACTIONS(207),
    [anon_sym_while] = ACTIONS(207),
    [anon_sym_match] = ACTIONS(207),
    [anon_sym_is] = ACTIONS(207),
    [anon_sym_fn] = ACTIONS(207),
    [anon_sym_COMMA] = ACTIONS(209),
    [anon_sym_SEMI] = ACTIONS(209),
    [anon_sym_COLON] = ACTIONS(207),
    [anon_sym_COLON_COLON] = ACTIONS(209),
    [anon_sym_DOT] = ACTIONS(207),
    [anon_sym_LPAREN] = ACTIONS(209),
    [anon_sym_RPAREN] = ACTIONS(209),
    [anon_sym_LBRACK] = ACTIONS(209),
    [anon_sym_RBRACK] = ACTIONS(209),
    [anon_sym_LBRACE] = ACTIONS(209),
    [anon_sym_RBRACE] = ACTIONS(209),
    [sym_number] = ACTIONS(209),
    [anon_sym_true] = ACTIONS(207),
    [anon_sym_false] = ACTIONS(207),
    [anon_sym_DQUOTE] = ACTIONS(209),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(209),
    [anon_sym_BANG_EQ] = ACTIONS(209),
    [anon_sym_PLUS_EQ] = ACTIONS(209),
    [anon_sym_DASH_EQ] = ACTIONS(209),
    [anon_sym_EQ] = ACTIONS(209),
    [anon_sym_STAR_EQ] = ACTIONS(209),
    [anon_sym_SLASH_EQ] = ACTIONS(209),
    [anon_sym_DASH_GT] = ACTIONS(209),
    [anon_sym_GT] = ACTIONS(209),
    [anon_sym_EQ_GT] = ACTIONS(209),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(209),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(209),
    [anon_sym_DOT_DOT] = ACTIONS(207),
    [anon_sym_LT_EQ] = ACTIONS(209),
    [anon_sym_GT_EQ] = ACTIONS(209),
    [anon_sym_PIPE_PIPE] = ACTIONS(209),
    [anon_sym_PIPE_EQ] = ACTIONS(209),
    [anon_sym_AMP_AMP] = ACTIONS(209),
    [anon_sym_AMP_EQ] = ACTIONS(209),
    [anon_sym_TILDE_EQ] = ACTIONS(209),
    [anon_sym_CARET_EQ] = ACTIONS(209),
    [anon_sym_STAR] = ACTIONS(207),
    [anon_sym_PLUS] = ACTIONS(207),
    [anon_sym_DASH] = ACTIONS(207),
    [anon_sym_SLASH] = ACTIONS(207),
    [anon_sym_PERCENT] = ACTIONS(209),
    [anon_sym_DOLLAR] = ACTIONS(209),
    [anon_sym_POUND] = ACTIONS(209),
    [anon_sym_AT] = ACTIONS(209),
    [anon_sym_CARET] = ACTIONS(207),
    [anon_sym_BQUOTE] = ACTIONS(209),
    [anon_sym_SQUOTE] = ACTIONS(209),
    [anon_sym_BANG] = ACTIONS(207),
    [anon_sym_TILDE] = ACTIONS(207),
    [anon_sym_PIPE] = ACTIONS(207),
    [anon_sym_AMP] = ACTIONS(207),
    [anon_sym_GT2] = ACTIONS(207),
    [anon_sym_LT] = ACTIONS(207),
    [anon_sym_EQ2] = ACTIONS(207),
  },
  [28] = {
    [sym_identifier] = ACTIONS(211),
    [anon_sym_as] = ACTIONS(211),
    [anon_sym_break] = ACTIONS(211),
    [anon_sym_continue] = ACTIONS(211),
    [anon_sym_else] = ACTIONS(211),
    [anon_sym_enum] = ACTIONS(211),
    [anon_sym_for] = ACTIONS(211),
    [anon_sym_if] = ACTIONS(211),
    [anon_sym_import] = ACTIONS(211),
    [anon_sym_in] = ACTIONS(211),
    [anon_sym_let] = ACTIONS(211),
    [anon_sym_loop] = ACTIONS(211),
    [anon_sym_mut] = ACTIONS(211),
    [anon_sym_ref] = ACTIONS(211),
    [anon_sym_pub] = ACTIONS(211),
    [anon_sym_return] = ACTIONS(211),
    [anon_sym_while] = ACTIONS(211),
    [anon_sym_match] = ACTIONS(211),
    [anon_sym_is] = ACTIONS(211),
    [anon_sym_fn] = ACTIONS(211),
    [anon_sym_COMMA] = ACTIONS(213),
    [anon_sym_SEMI] = ACTIONS(213),
    [anon_sym_COLON] = ACTIONS(211),
    [anon_sym_COLON_COLON] = ACTIONS(213),
    [anon_sym_DOT] = ACTIONS(211),
    [anon_sym_LPAREN] = ACTIONS(213),
    [anon_sym_RPAREN] = ACTIONS(213),
    [anon_sym_LBRACK] = ACTIONS(213),
    [anon_sym_RBRACK] = ACTIONS(213),
    [anon_sym_LBRACE] = ACTIONS(213),
    [anon_sym_RBRACE] = ACTIONS(213),
    [sym_number] = ACTIONS(213),
    [anon_sym_true] = ACTIONS(211),
    [anon_sym_false] = ACTIONS(211),
    [anon_sym_DQUOTE] = ACTIONS(213),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(213),
    [anon_sym_BANG_EQ] = ACTIONS(213),
    [anon_sym_PLUS_EQ] = ACTIONS(213),
    [anon_sym_DASH_EQ] = ACTIONS(213),
    [anon_sym_EQ] = ACTIONS(213),
    [anon_sym_STAR_EQ] = ACTIONS(213),
    [anon_sym_SLASH_EQ] = ACTIONS(213),
    [anon_sym_DASH_GT] = ACTIONS(213),
    [anon_sym_GT] = ACTIONS(213),
    [anon_sym_EQ_GT] = ACTIONS(213),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(213),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(213),
    [anon_sym_DOT_DOT] = ACTIONS(211),
    [anon_sym_LT_EQ] = ACTIONS(213),
    [anon_sym_GT_EQ] = ACTIONS(213),
    [anon_sym_PIPE_PIPE] = ACTIONS(213),
    [anon_sym_PIPE_EQ] = ACTIONS(213),
    [anon_sym_AMP_AMP] = ACTIONS(213),
    [anon_sym_AMP_EQ] = ACTIONS(213),
    [anon_sym_TILDE_EQ] = ACTIONS(213),
    [anon_sym_CARET_EQ] = ACTIONS(213),
    [anon_sym_STAR] = ACTIONS(211),
    [anon_sym_PLUS] = ACTIONS(211),
    [anon_sym_DASH] = ACTIONS(211),
    [anon_sym_SLASH] = ACTIONS(211),
    [anon_sym_PERCENT] = ACTIONS(213),
    [anon_sym_DOLLAR] = ACTIONS(213),
    [anon_sym_POUND] = ACTIONS(213),
    [anon_sym_AT] = ACTIONS(213),
    [anon_sym_CARET] = ACTIONS(211),
    [anon_sym_BQUOTE] = ACTIONS(213),
    [anon_sym_SQUOTE] = ACTIONS(213),
    [anon_sym_BANG] = ACTIONS(211),
    [anon_sym_TILDE] = ACTIONS(211),
    [anon_sym_PIPE] = ACTIONS(211),
    [anon_sym_AMP] = ACTIONS(211),
    [anon_sym_GT2] = ACTIONS(211),
    [anon_sym_LT] = ACTIONS(211),
    [anon_sym_EQ2] = ACTIONS(211),
  },
  [29] = {
    [ts_builtin_sym_end] = ACTIONS(167),
    [sym_identifier] = ACTIONS(165),
    [anon_sym_as] = ACTIONS(165),
    [anon_sym_break] = ACTIONS(165),
    [anon_sym_continue] = ACTIONS(165),
    [anon_sym_else] = ACTIONS(165),
    [anon_sym_enum] = ACTIONS(165),
    [anon_sym_for] = ACTIONS(165),
    [anon_sym_if] = ACTIONS(165),
    [anon_sym_import] = ACTIONS(165),
    [anon_sym_in] = ACTIONS(165),
    [anon_sym_let] = ACTIONS(165),
    [anon_sym_loop] = ACTIONS(165),
    [anon_sym_mut] = ACTIONS(165),
    [anon_sym_ref] = ACTIONS(165),
    [anon_sym_pub] = ACTIONS(165),
    [anon_sym_return] = ACTIONS(165),
    [anon_sym_while] = ACTIONS(165),
    [anon_sym_match] = ACTIONS(165),
    [anon_sym_is] = ACTIONS(165),
    [anon_sym_fn] = ACTIONS(165),
    [anon_sym_COMMA] = ACTIONS(167),
    [anon_sym_SEMI] = ACTIONS(167),
    [anon_sym_COLON] = ACTIONS(165),
    [anon_sym_COLON_COLON] = ACTIONS(167),
    [anon_sym_DOT] = ACTIONS(165),
    [anon_sym_LPAREN] = ACTIONS(167),
    [anon_sym_LBRACK] = ACTIONS(167),
    [anon_sym_LBRACE] = ACTIONS(167),
    [aux_sym_field_token1] = ACTIONS(215),
    [sym_number] = ACTIONS(167),
    [anon_sym_true] = ACTIONS(165),
    [anon_sym_false] = ACTIONS(165),
    [anon_sym_DQUOTE] = ACTIONS(167),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(167),
    [anon_sym_BANG_EQ] = ACTIONS(167),
    [anon_sym_PLUS_EQ] = ACTIONS(167),
    [anon_sym_DASH_EQ] = ACTIONS(167),
    [anon_sym_EQ] = ACTIONS(167),
    [anon_sym_STAR_EQ] = ACTIONS(167),
    [anon_sym_SLASH_EQ] = ACTIONS(167),
    [anon_sym_DASH_GT] = ACTIONS(167),
    [anon_sym_GT] = ACTIONS(167),
    [anon_sym_EQ_GT] = ACTIONS(167),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(167),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(167),
    [anon_sym_DOT_DOT] = ACTIONS(165),
    [anon_sym_LT_EQ] = ACTIONS(167),
    [anon_sym_GT_EQ] = ACTIONS(167),
    [anon_sym_PIPE_PIPE] = ACTIONS(167),
    [anon_sym_PIPE_EQ] = ACTIONS(167),
    [anon_sym_AMP_AMP] = ACTIONS(167),
    [anon_sym_AMP_EQ] = ACTIONS(167),
    [anon_sym_TILDE_EQ] = ACTIONS(167),
    [anon_sym_CARET_EQ] = ACTIONS(167),
    [anon_sym_STAR] = ACTIONS(165),
    [anon_sym_PLUS] = ACTIONS(165),
    [anon_sym_DASH] = ACTIONS(165),
    [anon_sym_SLASH] = ACTIONS(165),
    [anon_sym_PERCENT] = ACTIONS(167),
    [anon_sym_DOLLAR] = ACTIONS(167),
    [anon_sym_POUND] = ACTIONS(167),
    [anon_sym_AT] = ACTIONS(167),
    [anon_sym_CARET] = ACTIONS(165),
    [anon_sym_BQUOTE] = ACTIONS(167),
    [anon_sym_SQUOTE] = ACTIONS(167),
    [anon_sym_BANG] = ACTIONS(165),
    [anon_sym_TILDE] = ACTIONS(165),
    [anon_sym_PIPE] = ACTIONS(165),
    [anon_sym_AMP] = ACTIONS(165),
    [anon_sym_GT2] = ACTIONS(165),
    [anon_sym_LT] = ACTIONS(165),
    [anon_sym_EQ2] = ACTIONS(165),
  },
  [30] = {
    [ts_builtin_sym_end] = ACTIONS(213),
    [sym_identifier] = ACTIONS(211),
    [anon_sym_as] = ACTIONS(211),
    [anon_sym_break] = ACTIONS(211),
    [anon_sym_continue] = ACTIONS(211),
    [anon_sym_else] = ACTIONS(211),
    [anon_sym_enum] = ACTIONS(211),
    [anon_sym_for] = ACTIONS(211),
    [anon_sym_if] = ACTIONS(211),
    [anon_sym_import] = ACTIONS(211),
    [anon_sym_in] = ACTIONS(211),
    [anon_sym_let] = ACTIONS(211),
    [anon_sym_loop] = ACTIONS(211),
    [anon_sym_mut] = ACTIONS(211),
    [anon_sym_ref] = ACTIONS(211),
    [anon_sym_pub] = ACTIONS(211),
    [anon_sym_return] = ACTIONS(211),
    [anon_sym_while] = ACTIONS(211),
    [anon_sym_match] = ACTIONS(211),
    [anon_sym_is] = ACTIONS(211),
    [anon_sym_fn] = ACTIONS(211),
    [anon_sym_COMMA] = ACTIONS(213),
    [anon_sym_SEMI] = ACTIONS(213),
    [anon_sym_COLON] = ACTIONS(211),
    [anon_sym_COLON_COLON] = ACTIONS(213),
    [anon_sym_DOT] = ACTIONS(211),
    [anon_sym_LPAREN] = ACTIONS(213),
    [anon_sym_LBRACK] = ACTIONS(213),
    [anon_sym_LBRACE] = ACTIONS(213),
    [sym_number] = ACTIONS(213),
    [anon_sym_true] = ACTIONS(211),
    [anon_sym_false] = ACTIONS(211),
    [anon_sym_DQUOTE] = ACTIONS(213),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(213),
    [anon_sym_BANG_EQ] = ACTIONS(213),
    [anon_sym_PLUS_EQ] = ACTIONS(213),
    [anon_sym_DASH_EQ] = ACTIONS(213),
    [anon_sym_EQ] = ACTIONS(213),
    [anon_sym_STAR_EQ] = ACTIONS(213),
    [anon_sym_SLASH_EQ] = ACTIONS(213),
    [anon_sym_DASH_GT] = ACTIONS(213),
    [anon_sym_GT] = ACTIONS(213),
    [anon_sym_EQ_GT] = ACTIONS(213),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(213),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(213),
    [anon_sym_DOT_DOT] = ACTIONS(211),
    [anon_sym_LT_EQ] = ACTIONS(213),
    [anon_sym_GT_EQ] = ACTIONS(213),
    [anon_sym_PIPE_PIPE] = ACTIONS(213),
    [anon_sym_PIPE_EQ] = ACTIONS(213),
    [anon_sym_AMP_AMP] = ACTIONS(213),
    [anon_sym_AMP_EQ] = ACTIONS(213),
    [anon_sym_TILDE_EQ] = ACTIONS(213),
    [anon_sym_CARET_EQ] = ACTIONS(213),
    [anon_sym_STAR] = ACTIONS(211),
    [anon_sym_PLUS] = ACTIONS(211),
    [anon_sym_DASH] = ACTIONS(211),
    [anon_sym_SLASH] = ACTIONS(211),
    [anon_sym_PERCENT] = ACTIONS(213),
    [anon_sym_DOLLAR] = ACTIONS(213),
    [anon_sym_POUND] = ACTIONS(213),
    [anon_sym_AT] = ACTIONS(213),
    [anon_sym_CARET] = ACTIONS(211),
    [anon_sym_BQUOTE] = ACTIONS(213),
    [anon_sym_SQUOTE] = ACTIONS(213),
    [anon_sym_BANG] = ACTIONS(211),
    [anon_sym_TILDE] = ACTIONS(211),
    [anon_sym_PIPE] = ACTIONS(211),
    [anon_sym_AMP] = ACTIONS(211),
    [anon_sym_GT2] = ACTIONS(211),
    [anon_sym_LT] = ACTIONS(211),
    [anon_sym_EQ2] = ACTIONS(211),
  },
  [31] = {
    [ts_builtin_sym_end] = ACTIONS(205),
    [sym_identifier] = ACTIONS(203),
    [anon_sym_as] = ACTIONS(203),
    [anon_sym_break] = ACTIONS(203),
    [anon_sym_continue] = ACTIONS(203),
    [anon_sym_else] = ACTIONS(203),
    [anon_sym_enum] = ACTIONS(203),
    [anon_sym_for] = ACTIONS(203),
    [anon_sym_if] = ACTIONS(203),
    [anon_sym_import] = ACTIONS(203),
    [anon_sym_in] = ACTIONS(203),
    [anon_sym_let] = ACTIONS(203),
    [anon_sym_loop] = ACTIONS(203),
    [anon_sym_mut] = ACTIONS(203),
    [anon_sym_ref] = ACTIONS(203),
    [anon_sym_pub] = ACTIONS(203),
    [anon_sym_return] = ACTIONS(203),
    [anon_sym_while] = ACTIONS(203),
    [anon_sym_match] = ACTIONS(203),
    [anon_sym_is] = ACTIONS(203),
    [anon_sym_fn] = ACTIONS(203),
    [anon_sym_COMMA] = ACTIONS(205),
    [anon_sym_SEMI] = ACTIONS(205),
    [anon_sym_COLON] = ACTIONS(203),
    [anon_sym_COLON_COLON] = ACTIONS(205),
    [anon_sym_DOT] = ACTIONS(203),
    [anon_sym_LPAREN] = ACTIONS(205),
    [anon_sym_LBRACK] = ACTIONS(205),
    [anon_sym_LBRACE] = ACTIONS(205),
    [sym_number] = ACTIONS(205),
    [anon_sym_true] = ACTIONS(203),
    [anon_sym_false] = ACTIONS(203),
    [anon_sym_DQUOTE] = ACTIONS(205),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(205),
    [anon_sym_BANG_EQ] = ACTIONS(205),
    [anon_sym_PLUS_EQ] = ACTIONS(205),
    [anon_sym_DASH_EQ] = ACTIONS(205),
    [anon_sym_EQ] = ACTIONS(205),
    [anon_sym_STAR_EQ] = ACTIONS(205),
    [anon_sym_SLASH_EQ] = ACTIONS(205),
    [anon_sym_DASH_GT] = ACTIONS(205),
    [anon_sym_GT] = ACTIONS(205),
    [anon_sym_EQ_GT] = ACTIONS(205),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(205),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(205),
    [anon_sym_DOT_DOT] = ACTIONS(203),
    [anon_sym_LT_EQ] = ACTIONS(205),
    [anon_sym_GT_EQ] = ACTIONS(205),
    [anon_sym_PIPE_PIPE] = ACTIONS(205),
    [anon_sym_PIPE_EQ] = ACTIONS(205),
    [anon_sym_AMP_AMP] = ACTIONS(205),
    [anon_sym_AMP_EQ] = ACTIONS(205),
    [anon_sym_TILDE_EQ] = ACTIONS(205),
    [anon_sym_CARET_EQ] = ACTIONS(205),
    [anon_sym_STAR] = ACTIONS(203),
    [anon_sym_PLUS] = ACTIONS(203),
    [anon_sym_DASH] = ACTIONS(203),
    [anon_sym_SLASH] = ACTIONS(203),
    [anon_sym_PERCENT] = ACTIONS(205),
    [anon_sym_DOLLAR] = ACTIONS(205),
    [anon_sym_POUND] = ACTIONS(205),
    [anon_sym_AT] = ACTIONS(205),
    [anon_sym_CARET] = ACTIONS(203),
    [anon_sym_BQUOTE] = ACTIONS(205),
    [anon_sym_SQUOTE] = ACTIONS(205),
    [anon_sym_BANG] = ACTIONS(203),
    [anon_sym_TILDE] = ACTIONS(203),
    [anon_sym_PIPE] = ACTIONS(203),
    [anon_sym_AMP] = ACTIONS(203),
    [anon_sym_GT2] = ACTIONS(203),
    [anon_sym_LT] = ACTIONS(203),
    [anon_sym_EQ2] = ACTIONS(203),
  },
  [32] = {
    [ts_builtin_sym_end] = ACTIONS(173),
    [sym_identifier] = ACTIONS(171),
    [anon_sym_as] = ACTIONS(171),
    [anon_sym_break] = ACTIONS(171),
    [anon_sym_continue] = ACTIONS(171),
    [anon_sym_else] = ACTIONS(171),
    [anon_sym_enum] = ACTIONS(171),
    [anon_sym_for] = ACTIONS(171),
    [anon_sym_if] = ACTIONS(171),
    [anon_sym_import] = ACTIONS(171),
    [anon_sym_in] = ACTIONS(171),
    [anon_sym_let] = ACTIONS(171),
    [anon_sym_loop] = ACTIONS(171),
    [anon_sym_mut] = ACTIONS(171),
    [anon_sym_ref] = ACTIONS(171),
    [anon_sym_pub] = ACTIONS(171),
    [anon_sym_return] = ACTIONS(171),
    [anon_sym_while] = ACTIONS(171),
    [anon_sym_match] = ACTIONS(171),
    [anon_sym_is] = ACTIONS(171),
    [anon_sym_fn] = ACTIONS(171),
    [anon_sym_COMMA] = ACTIONS(173),
    [anon_sym_SEMI] = ACTIONS(173),
    [anon_sym_COLON] = ACTIONS(171),
    [anon_sym_COLON_COLON] = ACTIONS(173),
    [anon_sym_DOT] = ACTIONS(171),
    [anon_sym_LPAREN] = ACTIONS(173),
    [anon_sym_LBRACK] = ACTIONS(173),
    [anon_sym_LBRACE] = ACTIONS(173),
    [sym_number] = ACTIONS(173),
    [anon_sym_true] = ACTIONS(171),
    [anon_sym_false] = ACTIONS(171),
    [anon_sym_DQUOTE] = ACTIONS(173),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(173),
    [anon_sym_BANG_EQ] = ACTIONS(173),
    [anon_sym_PLUS_EQ] = ACTIONS(173),
    [anon_sym_DASH_EQ] = ACTIONS(173),
    [anon_sym_EQ] = ACTIONS(173),
    [anon_sym_STAR_EQ] = ACTIONS(173),
    [anon_sym_SLASH_EQ] = ACTIONS(173),
    [anon_sym_DASH_GT] = ACTIONS(173),
    [anon_sym_GT] = ACTIONS(173),
    [anon_sym_EQ_GT] = ACTIONS(173),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(173),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(173),
    [anon_sym_DOT_DOT] = ACTIONS(171),
    [anon_sym_LT_EQ] = ACTIONS(173),
    [anon_sym_GT_EQ] = ACTIONS(173),
    [anon_sym_PIPE_PIPE] = ACTIONS(173),
    [anon_sym_PIPE_EQ] = ACTIONS(173),
    [anon_sym_AMP_AMP] = ACTIONS(173),
    [anon_sym_AMP_EQ] = ACTIONS(173),
    [anon_sym_TILDE_EQ] = ACTIONS(173),
    [anon_sym_CARET_EQ] = ACTIONS(173),
    [anon_sym_STAR] = ACTIONS(171),
    [anon_sym_PLUS] = ACTIONS(171),
    [anon_sym_DASH] = ACTIONS(171),
    [anon_sym_SLASH] = ACTIONS(171),
    [anon_sym_PERCENT] = ACTIONS(173),
    [anon_sym_DOLLAR] = ACTIONS(173),
    [anon_sym_POUND] = ACTIONS(173),
    [anon_sym_AT] = ACTIONS(173),
    [anon_sym_CARET] = ACTIONS(171),
    [anon_sym_BQUOTE] = ACTIONS(173),
    [anon_sym_SQUOTE] = ACTIONS(173),
    [anon_sym_BANG] = ACTIONS(171),
    [anon_sym_TILDE] = ACTIONS(171),
    [anon_sym_PIPE] = ACTIONS(171),
    [anon_sym_AMP] = ACTIONS(171),
    [anon_sym_GT2] = ACTIONS(171),
    [anon_sym_LT] = ACTIONS(171),
    [anon_sym_EQ2] = ACTIONS(171),
  },
  [33] = {
    [ts_builtin_sym_end] = ACTIONS(201),
    [sym_identifier] = ACTIONS(199),
    [anon_sym_as] = ACTIONS(199),
    [anon_sym_break] = ACTIONS(199),
    [anon_sym_continue] = ACTIONS(199),
    [anon_sym_else] = ACTIONS(199),
    [anon_sym_enum] = ACTIONS(199),
    [anon_sym_for] = ACTIONS(199),
    [anon_sym_if] = ACTIONS(199),
    [anon_sym_import] = ACTIONS(199),
    [anon_sym_in] = ACTIONS(199),
    [anon_sym_let] = ACTIONS(199),
    [anon_sym_loop] = ACTIONS(199),
    [anon_sym_mut] = ACTIONS(199),
    [anon_sym_ref] = ACTIONS(199),
    [anon_sym_pub] = ACTIONS(199),
    [anon_sym_return] = ACTIONS(199),
    [anon_sym_while] = ACTIONS(199),
    [anon_sym_match] = ACTIONS(199),
    [anon_sym_is] = ACTIONS(199),
    [anon_sym_fn] = ACTIONS(199),
    [anon_sym_COMMA] = ACTIONS(201),
    [anon_sym_SEMI] = ACTIONS(201),
    [anon_sym_COLON] = ACTIONS(199),
    [anon_sym_COLON_COLON] = ACTIONS(201),
    [anon_sym_DOT] = ACTIONS(199),
    [anon_sym_LPAREN] = ACTIONS(201),
    [anon_sym_LBRACK] = ACTIONS(201),
    [anon_sym_LBRACE] = ACTIONS(201),
    [sym_number] = ACTIONS(201),
    [anon_sym_true] = ACTIONS(199),
    [anon_sym_false] = ACTIONS(199),
    [anon_sym_DQUOTE] = ACTIONS(201),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(201),
    [anon_sym_BANG_EQ] = ACTIONS(201),
    [anon_sym_PLUS_EQ] = ACTIONS(201),
    [anon_sym_DASH_EQ] = ACTIONS(201),
    [anon_sym_EQ] = ACTIONS(201),
    [anon_sym_STAR_EQ] = ACTIONS(201),
    [anon_sym_SLASH_EQ] = ACTIONS(201),
    [anon_sym_DASH_GT] = ACTIONS(201),
    [anon_sym_GT] = ACTIONS(201),
    [anon_sym_EQ_GT] = ACTIONS(201),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(201),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(201),
    [anon_sym_DOT_DOT] = ACTIONS(199),
    [anon_sym_LT_EQ] = ACTIONS(201),
    [anon_sym_GT_EQ] = ACTIONS(201),
    [anon_sym_PIPE_PIPE] = ACTIONS(201),
    [anon_sym_PIPE_EQ] = ACTIONS(201),
    [anon_sym_AMP_AMP] = ACTIONS(201),
    [anon_sym_AMP_EQ] = ACTIONS(201),
    [anon_sym_TILDE_EQ] = ACTIONS(201),
    [anon_sym_CARET_EQ] = ACTIONS(201),
    [anon_sym_STAR] = ACTIONS(199),
    [anon_sym_PLUS] = ACTIONS(199),
    [anon_sym_DASH] = ACTIONS(199),
    [anon_sym_SLASH] = ACTIONS(199),
    [anon_sym_PERCENT] = ACTIONS(201),
    [anon_sym_DOLLAR] = ACTIONS(201),
    [anon_sym_POUND] = ACTIONS(201),
    [anon_sym_AT] = ACTIONS(201),
    [anon_sym_CARET] = ACTIONS(199),
    [anon_sym_BQUOTE] = ACTIONS(201),
    [anon_sym_SQUOTE] = ACTIONS(201),
    [anon_sym_BANG] = ACTIONS(199),
    [anon_sym_TILDE] = ACTIONS(199),
    [anon_sym_PIPE] = ACTIONS(199),
    [anon_sym_AMP] = ACTIONS(199),
    [anon_sym_GT2] = ACTIONS(199),
    [anon_sym_LT] = ACTIONS(199),
    [anon_sym_EQ2] = ACTIONS(199),
  },
  [34] = {
    [ts_builtin_sym_end] = ACTIONS(177),
    [sym_identifier] = ACTIONS(175),
    [anon_sym_as] = ACTIONS(175),
    [anon_sym_break] = ACTIONS(175),
    [anon_sym_continue] = ACTIONS(175),
    [anon_sym_else] = ACTIONS(175),
    [anon_sym_enum] = ACTIONS(175),
    [anon_sym_for] = ACTIONS(175),
    [anon_sym_if] = ACTIONS(175),
    [anon_sym_import] = ACTIONS(175),
    [anon_sym_in] = ACTIONS(175),
    [anon_sym_let] = ACTIONS(175),
    [anon_sym_loop] = ACTIONS(175),
    [anon_sym_mut] = ACTIONS(175),
    [anon_sym_ref] = ACTIONS(175),
    [anon_sym_pub] = ACTIONS(175),
    [anon_sym_return] = ACTIONS(175),
    [anon_sym_while] = ACTIONS(175),
    [anon_sym_match] = ACTIONS(175),
    [anon_sym_is] = ACTIONS(175),
    [anon_sym_fn] = ACTIONS(175),
    [anon_sym_COMMA] = ACTIONS(177),
    [anon_sym_SEMI] = ACTIONS(177),
    [anon_sym_COLON] = ACTIONS(175),
    [anon_sym_COLON_COLON] = ACTIONS(177),
    [anon_sym_DOT] = ACTIONS(175),
    [anon_sym_LPAREN] = ACTIONS(177),
    [anon_sym_LBRACK] = ACTIONS(177),
    [anon_sym_LBRACE] = ACTIONS(177),
    [sym_number] = ACTIONS(177),
    [anon_sym_true] = ACTIONS(175),
    [anon_sym_false] = ACTIONS(175),
    [anon_sym_DQUOTE] = ACTIONS(177),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(177),
    [anon_sym_BANG_EQ] = ACTIONS(177),
    [anon_sym_PLUS_EQ] = ACTIONS(177),
    [anon_sym_DASH_EQ] = ACTIONS(177),
    [anon_sym_EQ] = ACTIONS(177),
    [anon_sym_STAR_EQ] = ACTIONS(177),
    [anon_sym_SLASH_EQ] = ACTIONS(177),
    [anon_sym_DASH_GT] = ACTIONS(177),
    [anon_sym_GT] = ACTIONS(177),
    [anon_sym_EQ_GT] = ACTIONS(177),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(177),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(177),
    [anon_sym_DOT_DOT] = ACTIONS(175),
    [anon_sym_LT_EQ] = ACTIONS(177),
    [anon_sym_GT_EQ] = ACTIONS(177),
    [anon_sym_PIPE_PIPE] = ACTIONS(177),
    [anon_sym_PIPE_EQ] = ACTIONS(177),
    [anon_sym_AMP_AMP] = ACTIONS(177),
    [anon_sym_AMP_EQ] = ACTIONS(177),
    [anon_sym_TILDE_EQ] = ACTIONS(177),
    [anon_sym_CARET_EQ] = ACTIONS(177),
    [anon_sym_STAR] = ACTIONS(175),
    [anon_sym_PLUS] = ACTIONS(175),
    [anon_sym_DASH] = ACTIONS(175),
    [anon_sym_SLASH] = ACTIONS(175),
    [anon_sym_PERCENT] = ACTIONS(177),
    [anon_sym_DOLLAR] = ACTIONS(177),
    [anon_sym_POUND] = ACTIONS(177),
    [anon_sym_AT] = ACTIONS(177),
    [anon_sym_CARET] = ACTIONS(175),
    [anon_sym_BQUOTE] = ACTIONS(177),
    [anon_sym_SQUOTE] = ACTIONS(177),
    [anon_sym_BANG] = ACTIONS(175),
    [anon_sym_TILDE] = ACTIONS(175),
    [anon_sym_PIPE] = ACTIONS(175),
    [anon_sym_AMP] = ACTIONS(175),
    [anon_sym_GT2] = ACTIONS(175),
    [anon_sym_LT] = ACTIONS(175),
    [anon_sym_EQ2] = ACTIONS(175),
  },
  [35] = {
    [ts_builtin_sym_end] = ACTIONS(185),
    [sym_identifier] = ACTIONS(183),
    [anon_sym_as] = ACTIONS(183),
    [anon_sym_break] = ACTIONS(183),
    [anon_sym_continue] = ACTIONS(183),
    [anon_sym_else] = ACTIONS(183),
    [anon_sym_enum] = ACTIONS(183),
    [anon_sym_for] = ACTIONS(183),
    [anon_sym_if] = ACTIONS(183),
    [anon_sym_import] = ACTIONS(183),
    [anon_sym_in] = ACTIONS(183),
    [anon_sym_let] = ACTIONS(183),
    [anon_sym_loop] = ACTIONS(183),
    [anon_sym_mut] = ACTIONS(183),
    [anon_sym_ref] = ACTIONS(183),
    [anon_sym_pub] = ACTIONS(183),
    [anon_sym_return] = ACTIONS(183),
    [anon_sym_while] = ACTIONS(183),
    [anon_sym_match] = ACTIONS(183),
    [anon_sym_is] = ACTIONS(183),
    [anon_sym_fn] = ACTIONS(183),
    [anon_sym_COMMA] = ACTIONS(185),
    [anon_sym_SEMI] = ACTIONS(185),
    [anon_sym_COLON] = ACTIONS(183),
    [anon_sym_COLON_COLON] = ACTIONS(185),
    [anon_sym_DOT] = ACTIONS(183),
    [anon_sym_LPAREN] = ACTIONS(185),
    [anon_sym_LBRACK] = ACTIONS(185),
    [anon_sym_LBRACE] = ACTIONS(185),
    [sym_number] = ACTIONS(185),
    [anon_sym_true] = ACTIONS(183),
    [anon_sym_false] = ACTIONS(183),
    [anon_sym_DQUOTE] = ACTIONS(185),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(185),
    [anon_sym_BANG_EQ] = ACTIONS(185),
    [anon_sym_PLUS_EQ] = ACTIONS(185),
    [anon_sym_DASH_EQ] = ACTIONS(185),
    [anon_sym_EQ] = ACTIONS(185),
    [anon_sym_STAR_EQ] = ACTIONS(185),
    [anon_sym_SLASH_EQ] = ACTIONS(185),
    [anon_sym_DASH_GT] = ACTIONS(185),
    [anon_sym_GT] = ACTIONS(185),
    [anon_sym_EQ_GT] = ACTIONS(185),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(185),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(185),
    [anon_sym_DOT_DOT] = ACTIONS(183),
    [anon_sym_LT_EQ] = ACTIONS(185),
    [anon_sym_GT_EQ] = ACTIONS(185),
    [anon_sym_PIPE_PIPE] = ACTIONS(185),
    [anon_sym_PIPE_EQ] = ACTIONS(185),
    [anon_sym_AMP_AMP] = ACTIONS(185),
    [anon_sym_AMP_EQ] = ACTIONS(185),
    [anon_sym_TILDE_EQ] = ACTIONS(185),
    [anon_sym_CARET_EQ] = ACTIONS(185),
    [anon_sym_STAR] = ACTIONS(183),
    [anon_sym_PLUS] = ACTIONS(183),
    [anon_sym_DASH] = ACTIONS(183),
    [anon_sym_SLASH] = ACTIONS(183),
    [anon_sym_PERCENT] = ACTIONS(185),
    [anon_sym_DOLLAR] = ACTIONS(185),
    [anon_sym_POUND] = ACTIONS(185),
    [anon_sym_AT] = ACTIONS(185),
    [anon_sym_CARET] = ACTIONS(183),
    [anon_sym_BQUOTE] = ACTIONS(185),
    [anon_sym_SQUOTE] = ACTIONS(185),
    [anon_sym_BANG] = ACTIONS(183),
    [anon_sym_TILDE] = ACTIONS(183),
    [anon_sym_PIPE] = ACTIONS(183),
    [anon_sym_AMP] = ACTIONS(183),
    [anon_sym_GT2] = ACTIONS(183),
    [anon_sym_LT] = ACTIONS(183),
    [anon_sym_EQ2] = ACTIONS(183),
  },
  [36] = {
    [ts_builtin_sym_end] = ACTIONS(189),
    [sym_identifier] = ACTIONS(187),
    [anon_sym_as] = ACTIONS(187),
    [anon_sym_break] = ACTIONS(187),
    [anon_sym_continue] = ACTIONS(187),
    [anon_sym_else] = ACTIONS(187),
    [anon_sym_enum] = ACTIONS(187),
    [anon_sym_for] = ACTIONS(187),
    [anon_sym_if] = ACTIONS(187),
    [anon_sym_import] = ACTIONS(187),
    [anon_sym_in] = ACTIONS(187),
    [anon_sym_let] = ACTIONS(187),
    [anon_sym_loop] = ACTIONS(187),
    [anon_sym_mut] = ACTIONS(187),
    [anon_sym_ref] = ACTIONS(187),
    [anon_sym_pub] = ACTIONS(187),
    [anon_sym_return] = ACTIONS(187),
    [anon_sym_while] = ACTIONS(187),
    [anon_sym_match] = ACTIONS(187),
    [anon_sym_is] = ACTIONS(187),
    [anon_sym_fn] = ACTIONS(187),
    [anon_sym_COMMA] = ACTIONS(189),
    [anon_sym_SEMI] = ACTIONS(189),
    [anon_sym_COLON] = ACTIONS(187),
    [anon_sym_COLON_COLON] = ACTIONS(189),
    [anon_sym_DOT] = ACTIONS(187),
    [anon_sym_LPAREN] = ACTIONS(189),
    [anon_sym_LBRACK] = ACTIONS(189),
    [anon_sym_LBRACE] = ACTIONS(189),
    [sym_number] = ACTIONS(189),
    [anon_sym_true] = ACTIONS(187),
    [anon_sym_false] = ACTIONS(187),
    [anon_sym_DQUOTE] = ACTIONS(189),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(189),
    [anon_sym_BANG_EQ] = ACTIONS(189),
    [anon_sym_PLUS_EQ] = ACTIONS(189),
    [anon_sym_DASH_EQ] = ACTIONS(189),
    [anon_sym_EQ] = ACTIONS(189),
    [anon_sym_STAR_EQ] = ACTIONS(189),
    [anon_sym_SLASH_EQ] = ACTIONS(189),
    [anon_sym_DASH_GT] = ACTIONS(189),
    [anon_sym_GT] = ACTIONS(189),
    [anon_sym_EQ_GT] = ACTIONS(189),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(189),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(189),
    [anon_sym_DOT_DOT] = ACTIONS(187),
    [anon_sym_LT_EQ] = ACTIONS(189),
    [anon_sym_GT_EQ] = ACTIONS(189),
    [anon_sym_PIPE_PIPE] = ACTIONS(189),
    [anon_sym_PIPE_EQ] = ACTIONS(189),
    [anon_sym_AMP_AMP] = ACTIONS(189),
    [anon_sym_AMP_EQ] = ACTIONS(189),
    [anon_sym_TILDE_EQ] = ACTIONS(189),
    [anon_sym_CARET_EQ] = ACTIONS(189),
    [anon_sym_STAR] = ACTIONS(187),
    [anon_sym_PLUS] = ACTIONS(187),
    [anon_sym_DASH] = ACTIONS(187),
    [anon_sym_SLASH] = ACTIONS(187),
    [anon_sym_PERCENT] = ACTIONS(189),
    [anon_sym_DOLLAR] = ACTIONS(189),
    [anon_sym_POUND] = ACTIONS(189),
    [anon_sym_AT] = ACTIONS(189),
    [anon_sym_CARET] = ACTIONS(187),
    [anon_sym_BQUOTE] = ACTIONS(189),
    [anon_sym_SQUOTE] = ACTIONS(189),
    [anon_sym_BANG] = ACTIONS(187),
    [anon_sym_TILDE] = ACTIONS(187),
    [anon_sym_PIPE] = ACTIONS(187),
    [anon_sym_AMP] = ACTIONS(187),
    [anon_sym_GT2] = ACTIONS(187),
    [anon_sym_LT] = ACTIONS(187),
    [anon_sym_EQ2] = ACTIONS(187),
  },
  [37] = {
    [ts_builtin_sym_end] = ACTIONS(193),
    [sym_identifier] = ACTIONS(191),
    [anon_sym_as] = ACTIONS(191),
    [anon_sym_break] = ACTIONS(191),
    [anon_sym_continue] = ACTIONS(191),
    [anon_sym_else] = ACTIONS(191),
    [anon_sym_enum] = ACTIONS(191),
    [anon_sym_for] = ACTIONS(191),
    [anon_sym_if] = ACTIONS(191),
    [anon_sym_import] = ACTIONS(191),
    [anon_sym_in] = ACTIONS(191),
    [anon_sym_let] = ACTIONS(191),
    [anon_sym_loop] = ACTIONS(191),
    [anon_sym_mut] = ACTIONS(191),
    [anon_sym_ref] = ACTIONS(191),
    [anon_sym_pub] = ACTIONS(191),
    [anon_sym_return] = ACTIONS(191),
    [anon_sym_while] = ACTIONS(191),
    [anon_sym_match] = ACTIONS(191),
    [anon_sym_is] = ACTIONS(191),
    [anon_sym_fn] = ACTIONS(191),
    [anon_sym_COMMA] = ACTIONS(193),
    [anon_sym_SEMI] = ACTIONS(193),
    [anon_sym_COLON] = ACTIONS(191),
    [anon_sym_COLON_COLON] = ACTIONS(193),
    [anon_sym_DOT] = ACTIONS(191),
    [anon_sym_LPAREN] = ACTIONS(193),
    [anon_sym_LBRACK] = ACTIONS(193),
    [anon_sym_LBRACE] = ACTIONS(193),
    [sym_number] = ACTIONS(193),
    [anon_sym_true] = ACTIONS(191),
    [anon_sym_false] = ACTIONS(191),
    [anon_sym_DQUOTE] = ACTIONS(193),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(193),
    [anon_sym_BANG_EQ] = ACTIONS(193),
    [anon_sym_PLUS_EQ] = ACTIONS(193),
    [anon_sym_DASH_EQ] = ACTIONS(193),
    [anon_sym_EQ] = ACTIONS(193),
    [anon_sym_STAR_EQ] = ACTIONS(193),
    [anon_sym_SLASH_EQ] = ACTIONS(193),
    [anon_sym_DASH_GT] = ACTIONS(193),
    [anon_sym_GT] = ACTIONS(193),
    [anon_sym_EQ_GT] = ACTIONS(193),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(193),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(193),
    [anon_sym_DOT_DOT] = ACTIONS(191),
    [anon_sym_LT_EQ] = ACTIONS(193),
    [anon_sym_GT_EQ] = ACTIONS(193),
    [anon_sym_PIPE_PIPE] = ACTIONS(193),
    [anon_sym_PIPE_EQ] = ACTIONS(193),
    [anon_sym_AMP_AMP] = ACTIONS(193),
    [anon_sym_AMP_EQ] = ACTIONS(193),
    [anon_sym_TILDE_EQ] = ACTIONS(193),
    [anon_sym_CARET_EQ] = ACTIONS(193),
    [anon_sym_STAR] = ACTIONS(191),
    [anon_sym_PLUS] = ACTIONS(191),
    [anon_sym_DASH] = ACTIONS(191),
    [anon_sym_SLASH] = ACTIONS(191),
    [anon_sym_PERCENT] = ACTIONS(193),
    [anon_sym_DOLLAR] = ACTIONS(193),
    [anon_sym_POUND] = ACTIONS(193),
    [anon_sym_AT] = ACTIONS(193),
    [anon_sym_CARET] = ACTIONS(191),
    [anon_sym_BQUOTE] = ACTIONS(193),
    [anon_sym_SQUOTE] = ACTIONS(193),
    [anon_sym_BANG] = ACTIONS(191),
    [anon_sym_TILDE] = ACTIONS(191),
    [anon_sym_PIPE] = ACTIONS(191),
    [anon_sym_AMP] = ACTIONS(191),
    [anon_sym_GT2] = ACTIONS(191),
    [anon_sym_LT] = ACTIONS(191),
    [anon_sym_EQ2] = ACTIONS(191),
  },
  [38] = {
    [ts_builtin_sym_end] = ACTIONS(197),
    [sym_identifier] = ACTIONS(195),
    [anon_sym_as] = ACTIONS(195),
    [anon_sym_break] = ACTIONS(195),
    [anon_sym_continue] = ACTIONS(195),
    [anon_sym_else] = ACTIONS(195),
    [anon_sym_enum] = ACTIONS(195),
    [anon_sym_for] = ACTIONS(195),
    [anon_sym_if] = ACTIONS(195),
    [anon_sym_import] = ACTIONS(195),
    [anon_sym_in] = ACTIONS(195),
    [anon_sym_let] = ACTIONS(195),
    [anon_sym_loop] = ACTIONS(195),
    [anon_sym_mut] = ACTIONS(195),
    [anon_sym_ref] = ACTIONS(195),
    [anon_sym_pub] = ACTIONS(195),
    [anon_sym_return] = ACTIONS(195),
    [anon_sym_while] = ACTIONS(195),
    [anon_sym_match] = ACTIONS(195),
    [anon_sym_is] = ACTIONS(195),
    [anon_sym_fn] = ACTIONS(195),
    [anon_sym_COMMA] = ACTIONS(197),
    [anon_sym_SEMI] = ACTIONS(197),
    [anon_sym_COLON] = ACTIONS(195),
    [anon_sym_COLON_COLON] = ACTIONS(197),
    [anon_sym_DOT] = ACTIONS(195),
    [anon_sym_LPAREN] = ACTIONS(197),
    [anon_sym_LBRACK] = ACTIONS(197),
    [anon_sym_LBRACE] = ACTIONS(197),
    [sym_number] = ACTIONS(197),
    [anon_sym_true] = ACTIONS(195),
    [anon_sym_false] = ACTIONS(195),
    [anon_sym_DQUOTE] = ACTIONS(197),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(197),
    [anon_sym_BANG_EQ] = ACTIONS(197),
    [anon_sym_PLUS_EQ] = ACTIONS(197),
    [anon_sym_DASH_EQ] = ACTIONS(197),
    [anon_sym_EQ] = ACTIONS(197),
    [anon_sym_STAR_EQ] = ACTIONS(197),
    [anon_sym_SLASH_EQ] = ACTIONS(197),
    [anon_sym_DASH_GT] = ACTIONS(197),
    [anon_sym_GT] = ACTIONS(197),
    [anon_sym_EQ_GT] = ACTIONS(197),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(197),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(197),
    [anon_sym_DOT_DOT] = ACTIONS(195),
    [anon_sym_LT_EQ] = ACTIONS(197),
    [anon_sym_GT_EQ] = ACTIONS(197),
    [anon_sym_PIPE_PIPE] = ACTIONS(197),
    [anon_sym_PIPE_EQ] = ACTIONS(197),
    [anon_sym_AMP_AMP] = ACTIONS(197),
    [anon_sym_AMP_EQ] = ACTIONS(197),
    [anon_sym_TILDE_EQ] = ACTIONS(197),
    [anon_sym_CARET_EQ] = ACTIONS(197),
    [anon_sym_STAR] = ACTIONS(195),
    [anon_sym_PLUS] = ACTIONS(195),
    [anon_sym_DASH] = ACTIONS(195),
    [anon_sym_SLASH] = ACTIONS(195),
    [anon_sym_PERCENT] = ACTIONS(197),
    [anon_sym_DOLLAR] = ACTIONS(197),
    [anon_sym_POUND] = ACTIONS(197),
    [anon_sym_AT] = ACTIONS(197),
    [anon_sym_CARET] = ACTIONS(195),
    [anon_sym_BQUOTE] = ACTIONS(197),
    [anon_sym_SQUOTE] = ACTIONS(197),
    [anon_sym_BANG] = ACTIONS(195),
    [anon_sym_TILDE] = ACTIONS(195),
    [anon_sym_PIPE] = ACTIONS(195),
    [anon_sym_AMP] = ACTIONS(195),
    [anon_sym_GT2] = ACTIONS(195),
    [anon_sym_LT] = ACTIONS(195),
    [anon_sym_EQ2] = ACTIONS(195),
  },
  [39] = {
    [ts_builtin_sym_end] = ACTIONS(181),
    [sym_identifier] = ACTIONS(179),
    [anon_sym_as] = ACTIONS(179),
    [anon_sym_break] = ACTIONS(179),
    [anon_sym_continue] = ACTIONS(179),
    [anon_sym_else] = ACTIONS(179),
    [anon_sym_enum] = ACTIONS(179),
    [anon_sym_for] = ACTIONS(179),
    [anon_sym_if] = ACTIONS(179),
    [anon_sym_import] = ACTIONS(179),
    [anon_sym_in] = ACTIONS(179),
    [anon_sym_let] = ACTIONS(179),
    [anon_sym_loop] = ACTIONS(179),
    [anon_sym_mut] = ACTIONS(179),
    [anon_sym_ref] = ACTIONS(179),
    [anon_sym_pub] = ACTIONS(179),
    [anon_sym_return] = ACTIONS(179),
    [anon_sym_while] = ACTIONS(179),
    [anon_sym_match] = ACTIONS(179),
    [anon_sym_is] = ACTIONS(179),
    [anon_sym_fn] = ACTIONS(179),
    [anon_sym_COMMA] = ACTIONS(181),
    [anon_sym_SEMI] = ACTIONS(181),
    [anon_sym_COLON] = ACTIONS(179),
    [anon_sym_COLON_COLON] = ACTIONS(181),
    [anon_sym_DOT] = ACTIONS(179),
    [anon_sym_LPAREN] = ACTIONS(181),
    [anon_sym_LBRACK] = ACTIONS(181),
    [anon_sym_LBRACE] = ACTIONS(181),
    [sym_number] = ACTIONS(181),
    [anon_sym_true] = ACTIONS(179),
    [anon_sym_false] = ACTIONS(179),
    [anon_sym_DQUOTE] = ACTIONS(181),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(181),
    [anon_sym_BANG_EQ] = ACTIONS(181),
    [anon_sym_PLUS_EQ] = ACTIONS(181),
    [anon_sym_DASH_EQ] = ACTIONS(181),
    [anon_sym_EQ] = ACTIONS(181),
    [anon_sym_STAR_EQ] = ACTIONS(181),
    [anon_sym_SLASH_EQ] = ACTIONS(181),
    [anon_sym_DASH_GT] = ACTIONS(181),
    [anon_sym_GT] = ACTIONS(181),
    [anon_sym_EQ_GT] = ACTIONS(181),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(181),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(181),
    [anon_sym_DOT_DOT] = ACTIONS(179),
    [anon_sym_LT_EQ] = ACTIONS(181),
    [anon_sym_GT_EQ] = ACTIONS(181),
    [anon_sym_PIPE_PIPE] = ACTIONS(181),
    [anon_sym_PIPE_EQ] = ACTIONS(181),
    [anon_sym_AMP_AMP] = ACTIONS(181),
    [anon_sym_AMP_EQ] = ACTIONS(181),
    [anon_sym_TILDE_EQ] = ACTIONS(181),
    [anon_sym_CARET_EQ] = ACTIONS(181),
    [anon_sym_STAR] = ACTIONS(179),
    [anon_sym_PLUS] = ACTIONS(179),
    [anon_sym_DASH] = ACTIONS(179),
    [anon_sym_SLASH] = ACTIONS(179),
    [anon_sym_PERCENT] = ACTIONS(181),
    [anon_sym_DOLLAR] = ACTIONS(181),
    [anon_sym_POUND] = ACTIONS(181),
    [anon_sym_AT] = ACTIONS(181),
    [anon_sym_CARET] = ACTIONS(179),
    [anon_sym_BQUOTE] = ACTIONS(181),
    [anon_sym_SQUOTE] = ACTIONS(181),
    [anon_sym_BANG] = ACTIONS(179),
    [anon_sym_TILDE] = ACTIONS(179),
    [anon_sym_PIPE] = ACTIONS(179),
    [anon_sym_AMP] = ACTIONS(179),
    [anon_sym_GT2] = ACTIONS(179),
    [anon_sym_LT] = ACTIONS(179),
    [anon_sym_EQ2] = ACTIONS(179),
  },
  [40] = {
    [ts_builtin_sym_end] = ACTIONS(209),
    [sym_identifier] = ACTIONS(207),
    [anon_sym_as] = ACTIONS(207),
    [anon_sym_break] = ACTIONS(207),
    [anon_sym_continue] = ACTIONS(207),
    [anon_sym_else] = ACTIONS(207),
    [anon_sym_enum] = ACTIONS(207),
    [anon_sym_for] = ACTIONS(207),
    [anon_sym_if] = ACTIONS(207),
    [anon_sym_import] = ACTIONS(207),
    [anon_sym_in] = ACTIONS(207),
    [anon_sym_let] = ACTIONS(207),
    [anon_sym_loop] = ACTIONS(207),
    [anon_sym_mut] = ACTIONS(207),
    [anon_sym_ref] = ACTIONS(207),
    [anon_sym_pub] = ACTIONS(207),
    [anon_sym_return] = ACTIONS(207),
    [anon_sym_while] = ACTIONS(207),
    [anon_sym_match] = ACTIONS(207),
    [anon_sym_is] = ACTIONS(207),
    [anon_sym_fn] = ACTIONS(207),
    [anon_sym_COMMA] = ACTIONS(209),
    [anon_sym_SEMI] = ACTIONS(209),
    [anon_sym_COLON] = ACTIONS(207),
    [anon_sym_COLON_COLON] = ACTIONS(209),
    [anon_sym_DOT] = ACTIONS(207),
    [anon_sym_LPAREN] = ACTIONS(209),
    [anon_sym_LBRACK] = ACTIONS(209),
    [anon_sym_LBRACE] = ACTIONS(209),
    [sym_number] = ACTIONS(209),
    [anon_sym_true] = ACTIONS(207),
    [anon_sym_false] = ACTIONS(207),
    [anon_sym_DQUOTE] = ACTIONS(209),
    [sym_line_comment] = ACTIONS(3),
    [sym_doc_comment] = ACTIONS(5),
    [sym_block_comment] = ACTIONS(5),
    [anon_sym_EQ_EQ] = ACTIONS(209),
    [anon_sym_BANG_EQ] = ACTIONS(209),
    [anon_sym_PLUS_EQ] = ACTIONS(209),
    [anon_sym_DASH_EQ] = ACTIONS(209),
    [anon_sym_EQ] = ACTIONS(209),
    [anon_sym_STAR_EQ] = ACTIONS(209),
    [anon_sym_SLASH_EQ] = ACTIONS(209),
    [anon_sym_DASH_GT] = ACTIONS(209),
    [anon_sym_GT] = ACTIONS(209),
    [anon_sym_EQ_GT] = ACTIONS(209),
    [anon_sym_DOT_DOT_DOT] = ACTIONS(209),
    [anon_sym_DOT_DOT_EQ] = ACTIONS(209),
    [anon_sym_DOT_DOT] = ACTIONS(207),
    [anon_sym_LT_EQ] = ACTIONS(209),
    [anon_sym_GT_EQ] = ACTIONS(209),
    [anon_sym_PIPE_PIPE] = ACTIONS(209),
    [anon_sym_PIPE_EQ] = ACTIONS(209),
    [anon_sym_AMP_AMP] = ACTIONS(209),
    [anon_sym_AMP_EQ] = ACTIONS(209),
    [anon_sym_TILDE_EQ] = ACTIONS(209),
    [anon_sym_CARET_EQ] = ACTIONS(209),
    [anon_sym_STAR] = ACTIONS(207),
    [anon_sym_PLUS] = ACTIONS(207),
    [anon_sym_DASH] = ACTIONS(207),
    [anon_sym_SLASH] = ACTIONS(207),
    [anon_sym_PERCENT] = ACTIONS(209),
    [anon_sym_DOLLAR] = ACTIONS(209),
    [anon_sym_POUND] = ACTIONS(209),
    [anon_sym_AT] = ACTIONS(209),
    [anon_sym_CARET] = ACTIONS(207),
    [anon_sym_BQUOTE] = ACTIONS(209),
    [anon_sym_SQUOTE] = ACTIONS(209),
    [anon_sym_BANG] = ACTIONS(207),
    [anon_sym_TILDE] = ACTIONS(207),
    [anon_sym_PIPE] = ACTIONS(207),
    [anon_sym_AMP] = ACTIONS(207),
    [anon_sym_GT2] = ACTIONS(207),
    [anon_sym_LT] = ACTIONS(207),
    [anon_sym_EQ2] = ACTIONS(207),
  },
};

static const uint16_t ts_small_parse_table[] = {
  [0] = 5,
    ACTIONS(217), 1,
      anon_sym_DQUOTE,
    ACTIONS(219), 1,
      sym_string_content,
    ACTIONS(222), 1,
      sym_escape_sequence,
    STATE(41), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [18] = 5,
    ACTIONS(225), 1,
      anon_sym_DQUOTE,
    ACTIONS(227), 1,
      sym_string_content,
    ACTIONS(229), 1,
      sym_escape_sequence,
    STATE(41), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [36] = 5,
    ACTIONS(231), 1,
      anon_sym_DQUOTE,
    ACTIONS(233), 1,
      sym_string_content,
    ACTIONS(235), 1,
      sym_escape_sequence,
    STATE(45), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [54] = 5,
    ACTIONS(237), 1,
      anon_sym_DQUOTE,
    ACTIONS(239), 1,
      sym_string_content,
    ACTIONS(241), 1,
      sym_escape_sequence,
    STATE(42), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [72] = 5,
    ACTIONS(227), 1,
      sym_string_content,
    ACTIONS(229), 1,
      sym_escape_sequence,
    ACTIONS(243), 1,
      anon_sym_DQUOTE,
    STATE(41), 1,
      aux_sym_string_repeat1,
    ACTIONS(3), 3,
      sym_line_comment,
      sym_doc_comment,
      sym_block_comment,
  [90] = 3,
    ACTIONS(3), 1,
      sym_line_comment,
    ACTIONS(245), 1,
      ts_builtin_sym_end,
    ACTIONS(5), 2,
      sym_doc_comment,
      sym_block_comment,
};

static const uint32_t ts_small_parse_table_map[] = {
  [SMALL_STATE(41)] = 0,
  [SMALL_STATE(42)] = 18,
  [SMALL_STATE(43)] = 36,
  [SMALL_STATE(44)] = 54,
  [SMALL_STATE(45)] = 72,
  [SMALL_STATE(46)] = 90,
};

static const TSParseActionEntry ts_parse_actions[] = {
  [0] = {.entry = {.count = 0, .reusable = false}},
  [1] = {.entry = {.count = 1, .reusable = false}}, RECOVER(),
  [3] = {.entry = {.count = 1, .reusable = false}}, SHIFT_EXTRA(),
  [5] = {.entry = {.count = 1, .reusable = true}}, SHIFT_EXTRA(),
  [7] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_source_file, 0),
  [9] = {.entry = {.count = 1, .reusable = false}}, SHIFT(11),
  [11] = {.entry = {.count = 1, .reusable = true}}, SHIFT(11),
  [13] = {.entry = {.count = 1, .reusable = false}}, SHIFT(29),
  [15] = {.entry = {.count = 1, .reusable = true}}, SHIFT(15),
  [17] = {.entry = {.count = 1, .reusable = true}}, SHIFT(5),
  [19] = {.entry = {.count = 1, .reusable = true}}, SHIFT(6),
  [21] = {.entry = {.count = 1, .reusable = false}}, SHIFT(31),
  [23] = {.entry = {.count = 1, .reusable = true}}, SHIFT(44),
  [25] = {.entry = {.count = 1, .reusable = true}}, SHIFT(40),
  [27] = {.entry = {.count = 1, .reusable = false}}, SHIFT(40),
  [29] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(2),
  [32] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(2),
  [35] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(17),
  [38] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(3),
  [41] = {.entry = {.count = 1, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2),
  [43] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(12),
  [46] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(10),
  [49] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(26),
  [52] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(43),
  [55] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(27),
  [58] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(27),
  [61] = {.entry = {.count = 1, .reusable = false}}, SHIFT(9),
  [63] = {.entry = {.count = 1, .reusable = true}}, SHIFT(9),
  [65] = {.entry = {.count = 1, .reusable = false}}, SHIFT(17),
  [67] = {.entry = {.count = 1, .reusable = true}}, SHIFT(3),
  [69] = {.entry = {.count = 1, .reusable = true}}, SHIFT(20),
  [71] = {.entry = {.count = 1, .reusable = true}}, SHIFT(12),
  [73] = {.entry = {.count = 1, .reusable = true}}, SHIFT(10),
  [75] = {.entry = {.count = 1, .reusable = false}}, SHIFT(26),
  [77] = {.entry = {.count = 1, .reusable = true}}, SHIFT(43),
  [79] = {.entry = {.count = 1, .reusable = true}}, SHIFT(27),
  [81] = {.entry = {.count = 1, .reusable = false}}, SHIFT(27),
  [83] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(4),
  [86] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(4),
  [89] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(29),
  [92] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(15),
  [95] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(5),
  [98] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(6),
  [101] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(31),
  [104] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(44),
  [107] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(40),
  [110] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_source_file_repeat1, 2), SHIFT_REPEAT(40),
  [113] = {.entry = {.count = 1, .reusable = false}}, SHIFT(14),
  [115] = {.entry = {.count = 1, .reusable = true}}, SHIFT(14),
  [117] = {.entry = {.count = 1, .reusable = true}}, SHIFT(38),
  [119] = {.entry = {.count = 1, .reusable = false}}, SHIFT(16),
  [121] = {.entry = {.count = 1, .reusable = true}}, SHIFT(16),
  [123] = {.entry = {.count = 1, .reusable = true}}, SHIFT(37),
  [125] = {.entry = {.count = 1, .reusable = false}}, SHIFT(2),
  [127] = {.entry = {.count = 1, .reusable = true}}, SHIFT(2),
  [129] = {.entry = {.count = 1, .reusable = true}}, SHIFT(25),
  [131] = {.entry = {.count = 1, .reusable = true}}, SHIFT(19),
  [133] = {.entry = {.count = 1, .reusable = true}}, SHIFT(21),
  [135] = {.entry = {.count = 1, .reusable = false}}, SHIFT(7),
  [137] = {.entry = {.count = 1, .reusable = true}}, SHIFT(7),
  [139] = {.entry = {.count = 1, .reusable = true}}, SHIFT(23),
  [141] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_source_file, 1),
  [143] = {.entry = {.count = 1, .reusable = false}}, SHIFT(4),
  [145] = {.entry = {.count = 1, .reusable = true}}, SHIFT(4),
  [147] = {.entry = {.count = 1, .reusable = false}}, SHIFT(8),
  [149] = {.entry = {.count = 1, .reusable = true}}, SHIFT(8),
  [151] = {.entry = {.count = 1, .reusable = true}}, SHIFT(24),
  [153] = {.entry = {.count = 1, .reusable = true}}, SHIFT(35),
  [155] = {.entry = {.count = 1, .reusable = true}}, SHIFT(34),
  [157] = {.entry = {.count = 1, .reusable = false}}, SHIFT(13),
  [159] = {.entry = {.count = 1, .reusable = true}}, SHIFT(13),
  [161] = {.entry = {.count = 1, .reusable = true}}, SHIFT(39),
  [163] = {.entry = {.count = 1, .reusable = true}}, SHIFT(33),
  [165] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym__token, 1),
  [167] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym__token, 1),
  [169] = {.entry = {.count = 1, .reusable = false}}, SHIFT(28),
  [171] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_string, 3),
  [173] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_string, 3),
  [175] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_brackets, 3),
  [177] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_brackets, 3),
  [179] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_parentheses, 2),
  [181] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_parentheses, 2),
  [183] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_parentheses, 3),
  [185] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_parentheses, 3),
  [187] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_string, 2),
  [189] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_string, 2),
  [191] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_braces, 2),
  [193] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_braces, 2),
  [195] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_brackets, 2),
  [197] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_brackets, 2),
  [199] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_braces, 3),
  [201] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_braces, 3),
  [203] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_boolean, 1),
  [205] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_boolean, 1),
  [207] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_operator, 1),
  [209] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_operator, 1),
  [211] = {.entry = {.count = 1, .reusable = false}}, REDUCE(sym_field, 2, .production_id = 1),
  [213] = {.entry = {.count = 1, .reusable = true}}, REDUCE(sym_field, 2, .production_id = 1),
  [215] = {.entry = {.count = 1, .reusable = false}}, SHIFT(30),
  [217] = {.entry = {.count = 1, .reusable = false}}, REDUCE(aux_sym_string_repeat1, 2),
  [219] = {.entry = {.count = 2, .reusable = false}}, REDUCE(aux_sym_string_repeat1, 2), SHIFT_REPEAT(41),
  [222] = {.entry = {.count = 2, .reusable = true}}, REDUCE(aux_sym_string_repeat1, 2), SHIFT_REPEAT(41),
  [225] = {.entry = {.count = 1, .reusable = false}}, SHIFT(32),
  [227] = {.entry = {.count = 1, .reusable = false}}, SHIFT(41),
  [229] = {.entry = {.count = 1, .reusable = true}}, SHIFT(41),
  [231] = {.entry = {.count = 1, .reusable = false}}, SHIFT(22),
  [233] = {.entry = {.count = 1, .reusable = false}}, SHIFT(45),
  [235] = {.entry = {.count = 1, .reusable = true}}, SHIFT(45),
  [237] = {.entry = {.count = 1, .reusable = false}}, SHIFT(36),
  [239] = {.entry = {.count = 1, .reusable = false}}, SHIFT(42),
  [241] = {.entry = {.count = 1, .reusable = true}}, SHIFT(42),
  [243] = {.entry = {.count = 1, .reusable = false}}, SHIFT(18),
  [245] = {.entry = {.count = 1, .reusable = true}},  ACCEPT_INPUT(),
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
