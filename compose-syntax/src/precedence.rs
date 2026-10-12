//! Operator-precedence ordering shared by expression parsing and AST operators.

#[derive(Debug, PartialEq, Clone, PartialOrd, Copy)]
pub enum Precedence {
    Lowest,
    Range,       // .. or ..=
    LogicalOr,   // ||
    LogicalAnd,  // &&
    Is,          // `<expr> is <pattern>`
    Equals,      // ==
    LessGreater, // > or <
    BitwiseOr,   // |
    BitwiseXor,  // ^
    BitwiseAnd,  // &
    Sum,         // + or -
    Product,     // * or /
    Prefix,      // -x or !x
    Index,       // array[index]
    Call,        // myFunction(X)
    Member,      // foo.member
    Path,        // int::parse
}

pub trait PrecedenceTrait {
    fn precedence(&self) -> Precedence;
}
