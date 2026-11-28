//! Exhaustive token and concrete-syntax node classification.

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
/// Token and composite-node kinds in the lossless Compose syntax tree.
///
/// Keyword/token variants name their concrete lexeme; composite variants name
/// the grammar production represented by an inner node.
pub enum SyntaxKind {
    Amp,
    AmpAmp,
    AmpersandEq,
    Apostrophe,
    Args,
    ThinArrow,
    Arrow,
    AsKW,
    Assignment,
    At,
    Backtick,
    Bang,
    BangEq,
    Binary,
    Bool,
    BreakKW,
    CodeBlock,
    Colon,
    ColonColon,
    Comma,
    Comment,
    Condition,
    Conditional,
    ConditionalAlternate,
    ConditionalElse,
    ContinueKW,
    DestructureAssignment,
    Destructuring,
    DocComment,
    Dollar,
    Dot,
    Dots,
    DotsEq,
    DoubleQuote,
    Ellipsis,
    ElseKW,
    End,
    EnumKW,
    Eq,
    EqEq,
    Error,
    FieldAccess,
    Float,
    ForKW,
    ForLoop,
    FuncCall,
    Gt,
    GtEq,
    Hash,
    Hat,
    HatEq,
    Ident,
    IfKW,
    ImportKW,
    InKW,
    IndexAccess,
    Int,
    LeftBrace,
    LeftBracket,
    LeftParen,
    LetKW,
    LetBinding,
    LoopKW,
    Lt,
    LtEq,
    Minus,
    MinusEq,
    MutKW,
    Named,
    LineBreak,
    Param,
    Params,
    Parenthesized,
    PathAccess,
    QualifiedType,
    Percent,
    Pipe,
    PipeEq,
    PipePipe,
    Plus,
    PlusEq,
    PubKW,
    RefKW,
    ReturnKW,
    RightBrace,
    RightBracket,
    RightParen,
    Semicolon,
    Slash,
    SlashEq,
    Star,
    StarEq,
    Str,
    Tilde,
    TildeEq,
    Unary,
    Underscore,
    Unit,
    WhileKW,
    WhileLoop,
    Array,
    Range,
    MatchKW,
    BreakStatement,
    ReturnStatement,
    Lambda,
    ImportItem,
    ModuleImport,
    Spread,
    ContinueStatement,
    MatchArm,
    MatchExpression,
    IsKW,
    TypedPattern,
    IsExpression,
    Code,
    NamedType,
    UnitType,
    NeverType,
    FunctionType,
    InferType,
    MissingType,
    FunctionTypeParameter,
    FunctionTypeParameters,
    WhiteSpace,
    FnKW,
    TypeArgs,
    FnItem,
    ClassKW,
    ClassDecl,
    ClassField,
    ClassLiteral,
    ClassLiteralField,
    ExtensionKW,
    ExtensionDecl,
    ImplKW,
    ImplBlock,
    Question,
    WhereKW,
    Bounds,
    Bound,
    InterfaceKW,
    InterfaceDecl,
    ConcreteKW,
    ModKW,
    ModuleDecl,
    UseKW,
    UseDecl,
    UseTreeGroup,
    UseTreeLeaf,
    UseTreePath,
    ModuleContents,
    TypeKW,
    AssociatedTypeDecl,
    BoundRequirement,
    TypeParam,
    TypeParams,
    AssociatedType,
    AssociatedTypeBinding,
    ProjectionType,
}

impl SyntaxKind {
    /// Returns whether this node is trivia retained outside the grammar.
    pub fn is_trivia(&self) -> bool {
        matches!(self, Self::WhiteSpace | Self::Comment | Self::DocComment)
    }
}

impl SyntaxKind {
    /// Returns the only lexeme this token can have, or `None` for tokens with variable text
    /// (identifiers, literals, comments, ...) and for composite nodes.
    ///
    /// Test macros use this so that tokens like `Lt` need not repeat `"<"` at every use.
    pub const fn fixed_text(self) -> Option<&'static str> {
        Some(match self {
            Self::Amp => "&",
            Self::AmpAmp => "&&",
            Self::AmpersandEq => "&=",
            Self::Apostrophe => "'",
            Self::ThinArrow => "->",
            Self::Arrow => "=>",
            Self::At => "@",
            Self::Backtick => "`",
            Self::Bang => "!",
            Self::BangEq => "!=",
            Self::Colon => ":",
            Self::ColonColon => "::",
            Self::Comma => ",",
            Self::Dollar => "$",
            Self::Dot => ".",
            Self::Dots => "..",
            Self::DotsEq => "..=",
            Self::Ellipsis => "...",
            Self::Eq => "=",
            Self::EqEq => "==",
            Self::Gt => ">",
            Self::GtEq => ">=",
            Self::Hash => "#",
            Self::Hat => "^",
            Self::HatEq => "^=",
            Self::LeftBrace => "{",
            Self::LeftBracket => "[",
            Self::LeftParen => "(",
            Self::Lt => "<",
            Self::LtEq => "<=",
            Self::Minus => "-",
            Self::MinusEq => "-=",
            Self::Percent => "%",
            Self::Pipe => "|",
            Self::PipeEq => "|=",
            Self::PipePipe => "||",
            Self::Plus => "+",
            Self::PlusEq => "+=",
            Self::Question => "?",
            Self::RightBrace => "}",
            Self::RightBracket => "]",
            Self::RightParen => ")",
            Self::Semicolon => ";",
            Self::Slash => "/",
            Self::SlashEq => "/=",
            Self::Star => "*",
            Self::StarEq => "*=",
            Self::Tilde => "~",
            Self::TildeEq => "~=",
            Self::Underscore => "_",
            Self::AsKW => "as",
            Self::BreakKW => "break",
            Self::ClassKW => "class",
            Self::ConcreteKW => "concrete",
            Self::ContinueKW => "continue",
            Self::ElseKW => "else",
            Self::EnumKW => "enum",
            Self::ExtensionKW => "extension",
            Self::FnKW => "fn",
            Self::ForKW => "for",
            Self::IfKW => "if",
            Self::ImplKW => "impl",
            Self::ImportKW => "import",
            Self::InKW => "in",
            Self::InterfaceKW => "interface",
            Self::IsKW => "is",
            Self::LetKW => "let",
            Self::LoopKW => "loop",
            Self::MatchKW => "match",
            Self::ModKW => "mod",
            Self::MutKW => "mut",
            Self::PubKW => "pub",
            Self::RefKW => "ref",
            Self::ReturnKW => "return",
            Self::TypeKW => "type",
            Self::UseKW => "use",
            Self::WhereKW => "where",
            Self::WhileKW => "while",
            _ => return None,
        })
    }

    /// Returns whether this token ends the parser's current delimited production.
    pub(crate) fn is_terminator(&self) -> bool {
        crate::set::TERMINATOR.contains(*self)
    }

    /// Returns a user-facing description for parser diagnostics, ready to embed in prose.
    ///
    /// A token written as fixed source text is that text in backticks, such as `` `,` `` or
    /// `` `let` ``; the backtick token itself is spelled out. Any other kind is named in
    /// words, such as `identifier`. Callers add no quoting of their own.
    pub(crate) const fn descriptive_name(&self) -> &'static str {
        match self {
            SyntaxKind::Amp => "`&`",
            SyntaxKind::AmpAmp => "`&&`",
            SyntaxKind::AmpersandEq => "`&=`",
            SyntaxKind::Apostrophe => "`'`",
            SyntaxKind::Args => "argument list",
            SyntaxKind::Array => "array",
            SyntaxKind::ThinArrow => "`->`",
            SyntaxKind::Arrow => "`=>`",
            SyntaxKind::AsKW => "`as`",
            SyntaxKind::Assignment => "assignment",
            SyntaxKind::At => "`@`",
            SyntaxKind::Backtick => "backtick",
            SyntaxKind::Bang => "`!`",
            SyntaxKind::BangEq => "`!=`",
            SyntaxKind::Binary => "binary expression",
            SyntaxKind::Bool => "boolean literal",
            SyntaxKind::BreakKW => "`break`",
            SyntaxKind::BreakStatement => "break statement",
            SyntaxKind::Code => "code",
            SyntaxKind::CodeBlock => "code block",
            SyntaxKind::Colon => "`:`",
            SyntaxKind::ColonColon => "`::`",
            SyntaxKind::Comma => "`,`",
            SyntaxKind::Comment => "comment",
            SyntaxKind::Condition => "condition",
            SyntaxKind::Conditional => "if expression",
            SyntaxKind::ConditionalAlternate => "else if expression",
            SyntaxKind::ConditionalElse => "else expression",
            SyntaxKind::ContinueKW => "`continue`",
            SyntaxKind::ContinueStatement => "continue statement",
            SyntaxKind::DestructureAssignment => "destructuring assignment",
            SyntaxKind::Destructuring => "destructuring",
            SyntaxKind::DocComment => "doc comment",
            SyntaxKind::Dollar => "`$`",
            SyntaxKind::Dot => "`.`",
            SyntaxKind::Dots => "`..`",
            SyntaxKind::DotsEq => "`..=`",
            SyntaxKind::DoubleQuote => "`\"`",
            SyntaxKind::Ellipsis => "`...`",
            SyntaxKind::ElseKW => "`else`",
            SyntaxKind::End => "end of file",
            SyntaxKind::EnumKW => "`enum`",
            SyntaxKind::Eq => "`=`",
            SyntaxKind::EqEq => "`==`",
            SyntaxKind::Error => "error",
            SyntaxKind::FieldAccess => "field access",
            SyntaxKind::Float => "float literal",
            SyntaxKind::ForKW => "`for`",
            SyntaxKind::ForLoop => "for loop",
            SyntaxKind::FuncCall => "function call",
            SyntaxKind::Gt => "`>`",
            SyntaxKind::GtEq => "`>=`",
            SyntaxKind::Hash => "`#`",
            SyntaxKind::Hat => "`^`",
            SyntaxKind::HatEq => "`^=`",
            SyntaxKind::Ident => "identifier",
            SyntaxKind::IfKW => "`if`",
            SyntaxKind::ImportKW => "`import`",
            SyntaxKind::InKW => "`in`",
            SyntaxKind::IndexAccess => "index access",
            SyntaxKind::Int => "integer literal",
            SyntaxKind::IsKW => "`is`",
            SyntaxKind::IsExpression => "is expression",
            SyntaxKind::LeftBrace => "`{`",
            SyntaxKind::LeftBracket => "`[`",
            SyntaxKind::LeftParen => "`(`",
            SyntaxKind::LetKW => "`let`",
            SyntaxKind::LetBinding => "let binding",
            SyntaxKind::LoopKW => "`loop`",
            SyntaxKind::Lt => "`<`",
            SyntaxKind::LtEq => "`<=`",
            SyntaxKind::Minus => "`-`",
            SyntaxKind::MinusEq => "`-=`",
            SyntaxKind::ModuleImport => "module import",
            SyntaxKind::ImportItem => "import item",
            SyntaxKind::MutKW => "`mut`",
            SyntaxKind::Named => "named binding",
            SyntaxKind::LineBreak => "newline",
            SyntaxKind::Param => "parameter",
            SyntaxKind::Params => "parameter list",
            SyntaxKind::Parenthesized => "parenthesized expression",
            SyntaxKind::PathAccess => "path",
            SyntaxKind::QualifiedType => "qualified type",
            SyntaxKind::Percent => "`%`",
            SyntaxKind::Pipe => "`|`",
            SyntaxKind::PipeEq => "`|=`",
            SyntaxKind::PipePipe => "`||`",
            SyntaxKind::Plus => "`+`",
            SyntaxKind::PlusEq => "`+=`",
            SyntaxKind::PubKW => "`pub`",
            SyntaxKind::Range => "range",
            SyntaxKind::RefKW => "`ref`",
            SyntaxKind::ReturnKW => "`return`",
            SyntaxKind::ReturnStatement => "return statement",
            SyntaxKind::RightBrace => "`}`",
            SyntaxKind::RightBracket => "`]`",
            SyntaxKind::RightParen => "`)`",
            SyntaxKind::Semicolon => "`;`",
            SyntaxKind::Slash => "`/`",
            SyntaxKind::SlashEq => "`/=`",
            SyntaxKind::Spread => "`..`",
            SyntaxKind::Star => "`*`",
            SyntaxKind::StarEq => "`*=`",
            SyntaxKind::Str => "string literal",
            SyntaxKind::Tilde => "`~`",
            SyntaxKind::TildeEq => "`~=`",
            SyntaxKind::NamedType => "named type",
            SyntaxKind::UnitType => "unit type",
            SyntaxKind::NeverType => "never type",
            SyntaxKind::FunctionType => "function type",
            SyntaxKind::InferType => "inferred type",
            SyntaxKind::MissingType => "missing type",
            SyntaxKind::FunctionTypeParameter => "function type parameter",
            SyntaxKind::FunctionTypeParameters => "function type parameters",
            SyntaxKind::Lambda => "trailing lambda",
            SyntaxKind::Unary => "unary expression",
            SyntaxKind::Underscore => "`_`",
            SyntaxKind::Unit => "`()`",
            SyntaxKind::WhileKW => "`while`",
            SyntaxKind::WhileLoop => "while loop",
            SyntaxKind::MatchKW => "`match`",
            SyntaxKind::MatchArm => "match arm",
            SyntaxKind::MatchExpression => "match expression",
            SyntaxKind::TypedPattern => "type binding pattern",
            SyntaxKind::WhiteSpace => "whitespace",
            SyntaxKind::FnKW => "`fn`",
            SyntaxKind::TypeArgs => "type params",
            SyntaxKind::FnItem => "function",
            SyntaxKind::ClassKW => "`class`",
            SyntaxKind::ClassDecl => "class declaration",
            SyntaxKind::ClassField => "class field",
            SyntaxKind::ClassLiteral => "class literal",
            SyntaxKind::ClassLiteralField => "class literal field",
            SyntaxKind::ExtensionKW => "`extension`",
            SyntaxKind::ExtensionDecl => "extension declaration",
            SyntaxKind::ImplKW => "`impl`",
            SyntaxKind::ImplBlock => "implementation block",
            SyntaxKind::Question => "`?`",
            SyntaxKind::WhereKW => "`where`",
            SyntaxKind::Bounds => "where bounds",
            SyntaxKind::Bound => "interface bound",
            SyntaxKind::InterfaceKW => "`interface`",
            SyntaxKind::ConcreteKW => "`concrete`",
            SyntaxKind::InterfaceDecl => "interface declaration",
            SyntaxKind::ModKW => "`mod`",
            SyntaxKind::ModuleDecl => "module declaration",
            SyntaxKind::UseKW => "`use`",
            SyntaxKind::UseDecl => "use declaration",
            SyntaxKind::UseTreeGroup => "import group",
            SyntaxKind::UseTreeLeaf => "import item",
            SyntaxKind::UseTreePath => "import path",
            SyntaxKind::ModuleContents => "module contents",
            SyntaxKind::TypeKW => "`type`",
            SyntaxKind::AssociatedTypeDecl => "associated type declaration",
            SyntaxKind::BoundRequirement => "bound requirement",
            SyntaxKind::TypeParam => "type parameter",
            SyntaxKind::TypeParams => "type parameters",
            SyntaxKind::AssociatedType => "associated type",
            SyntaxKind::AssociatedTypeBinding => "associated type binding",
            SyntaxKind::ProjectionType => "qualified associated type",
        }
    }

    /// Returns the matching opening or closing delimiter.
    pub(crate) fn matching_delimiter(&self) -> Option<SyntaxKind> {
        match self {
            Self::LeftBrace => Some(Self::RightBrace),
            Self::LeftParen => Some(Self::RightParen),
            Self::LeftBracket => Some(Self::RightBracket),
            Self::RightBrace => Some(Self::LeftBrace),
            Self::RightParen => Some(Self::LeftParen),
            Self::RightBracket => Some(Self::LeftBracket),
            Self::Pipe => Some(Self::Pipe),
            Self::Gt => Some(Self::Lt),
            Self::Lt => Some(Self::Gt),
            _ => None,
        }
    }

    /// Returns whether this token closes a delimited grammar production.
    pub(crate) fn is_closing_delimiter(&self) -> bool {
        matches!(
            self,
            Self::RightBrace | Self::RightParen | Self::RightBracket | Self::Gt
        )
    }

    /// Returns whether an absent expected token changes delimiter balancing.
    pub(crate) fn is_grouping(&self) -> bool {
        matches!(
            self,
            Self::LeftParen
                | Self::LeftBrace
                | Self::LeftBracket
                | Self::RightBrace
                | Self::RightParen
                | Self::RightBracket
                | Self::Pipe
                | Self::Gt
                | Self::Lt
        )
    }
    /// Returns whether this lexer token is reserved and cannot be an identifier.
    pub(crate) fn is_keyword(&self) -> bool {
        matches!(
            self,
            Self::AsKW
                | Self::BreakKW
                | Self::ContinueKW
                | Self::ElseKW
                | Self::EnumKW
                | Self::ForKW
                | Self::IfKW
                | Self::ImportKW
                | Self::InKW
                | Self::IsKW
                | Self::LetKW
                | Self::LoopKW
                | Self::MutKW
                | Self::RefKW
                | Self::ReturnKW
                | Self::WhileKW
                | Self::PubKW
                | Self::MatchKW
                | Self::FnKW
                | Self::ClassKW
                | Self::ConcreteKW
                | Self::ExtensionKW
                | Self::ImplKW
                | Self::WhereKW
                | Self::InterfaceKW
                | Self::ModKW
                | Self::UseKW
                | Self::TypeKW
        )
    }
}

#[cfg(test)]
mod tests {
    use super::SyntaxKind;

    #[test]
    fn keyword_classification_contains_only_reserved_tokens() {
        assert!(SyntaxKind::IsKW.is_keyword());
        assert!(SyntaxKind::ConcreteKW.is_keyword());
        assert!(!SyntaxKind::LetBinding.is_keyword());
        assert!(!SyntaxKind::Unit.is_keyword());
    }

    #[test]
    fn descriptive_names_quote_fixed_text_and_name_the_rest() {
        assert_eq!(SyntaxKind::Comma.descriptive_name(), "`,`");
        assert_eq!(SyntaxKind::LetKW.descriptive_name(), "`let`");
        assert_eq!(SyntaxKind::Backtick.descriptive_name(), "backtick");
        assert_eq!(SyntaxKind::Ident.descriptive_name(), "identifier");
        assert_eq!(SyntaxKind::End.descriptive_name(), "end of file");
    }
}
