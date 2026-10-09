//! Syntactic type-expression, generic-argument, and where-bound views.

use crate::SyntaxKind;
use crate::SyntaxNode;
use crate::ast::Ident;
use crate::ast::macros::node;

node! {
    struct Type
}

impl<'a> Type<'a> {
    /// Source tokens of this annotation, excluding surrounding trivia which
    /// the concrete syntax tree may include inside wrapper nodes.
    pub fn annotation_span(self) -> crate::Span {
        fn bounds(node: &SyntaxNode) -> Option<crate::Span> {
            if node.kind().is_trivia() {
                return None;
            }
            let mut children = node.children().filter_map(bounds);
            match children.next() {
                Some(first) => Some(crate::Span::join(
                    first,
                    children.next_back().unwrap_or(first),
                )),
                None => Some(node.span()),
            }
        }
        bounds(self.0).unwrap_or_else(|| self.0.span())
    }

    /// Inspect annotation structure without inventing identifiers for Unit or Fn.
    pub fn form(self) -> TypeForm<'a> {
        if self
            .0
            .children()
            .any(|node| node.kind() == SyntaxKind::Bang)
        {
            return TypeForm::Never;
        }
        if self
            .0
            .children()
            .any(|node| node.kind() == SyntaxKind::Underscore)
        {
            return TypeForm::Infer;
        }
        if self
            .0
            .children()
            .any(|node| node.kind() == SyntaxKind::LeftParen)
        {
            return TypeForm::Unit;
        }
        let Some(name) = self.try_ident() else {
            return TypeForm::Missing;
        };
        let args = self.args();
        if name.as_str() == "Fn"
            && args.is_some_and(|args| {
                args.0
                    .children()
                    .any(|node| node.kind() == SyntaxKind::LeftParen)
            })
        {
            TypeForm::Function {
                parameters: args.expect("function parameters"),
                result: self.0.children().find_map(SyntaxNode::cast),
            }
        } else {
            TypeForm::Named {
                name,
                arguments: args,
            }
        }
    }
    /// Returns the annotation name, using a placeholder if parser recovery omitted it.
    /// Use [`Self::try_ident`] when handling incomplete syntax.
    pub fn ident(self) -> Ident<'a> {
        self.try_ident().unwrap_or_default()
    }

    /// Returns the annotation name, if the parser produced one.
    pub fn try_ident(self) -> Option<Ident<'a>> {
        self.0.children().filter_map(SyntaxNode::cast).next_back()
    }

    pub fn path(self) -> impl DoubleEndedIterator<Item = Ident<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }

    pub fn args(self) -> Option<TypeArgs<'a>> {
        self.0.try_cast_last()
    }
}

/// Syntactic annotation forms, including a recoverable missing name.
#[derive(Debug, Clone, Copy)]
pub enum TypeForm<'a> {
    Named {
        name: Ident<'a>,
        arguments: Option<TypeArgs<'a>>,
    },
    Unit,
    Never,
    Function {
        parameters: TypeArgs<'a>,
        result: Option<Type<'a>>,
    },
    Infer,
    Missing,
}

node! {
    struct TypeArgs
}

impl<'a> TypeArgs<'a> {
    pub fn items(self) -> impl DoubleEndedIterator<Item = Type<'a>> {
        self.0.children().filter_map(|node| {
            node.cast()
                .or_else(|| node.children().find_map(SyntaxNode::cast))
        })
    }

    pub fn function_parameters(self) -> impl Iterator<Item = FunctionTypeParameter<'a>> {
        self.0.children().filter_map(SyntaxNode::cast)
    }
}

node! {
    struct FunctionTypeParameter
}

impl<'a> FunctionTypeParameter<'a> {
    pub fn is_variadic(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::Ellipsis)
    }

    pub fn is_optional(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::Question)
    }
    pub fn name(self) -> Option<Ident<'a>> {
        self.0.children().find_map(SyntaxNode::cast)
    }

    pub fn ty(self) -> Type<'a> {
        self.0.cast_first()
    }

    pub fn is_mut(self) -> bool {
        self.0
            .children()
            .any(|node| node.kind() == SyntaxKind::MutKW)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::assert_ast;
    use crate::ast::LetBinding;

    #[test]
    fn unit_and_function_annotations_parse_without_errors() {
        let source =
            crate::Source::from_string("types.cmps", "fn apply(f: Fn(Int) -> ()) -> () { f(4); }");
        assert!(
            source.root_node().errors().is_empty(),
            "{:#?}",
            source.root_node().errors()
        );
        let function = source
            .root_node()
            .children()
            .find_map(SyntaxNode::cast::<crate::ast::FnItem>)
            .expect("function");
        assert!(matches!(
            function.return_type().expect("return").form(),
            TypeForm::Unit
        ));
        let param = function.params().children().next().expect("parameter");
        let TypeForm::Function { parameters, result } =
            param.type_annotation().expect("annotation").form()
        else {
            panic!("function annotation")
        };
        assert_eq!(parameters.items().count(), 1);
        assert!(matches!(result.expect("result").form(), TypeForm::Unit));
    }

    #[test]
    fn type_annotation() {
        assert_ast!(
            "let xs: Map<Str, Array<Int>> = []",
            binding as LetBinding {
                with ty: Type = binding.type_annotation().unwrap() => {
                    with ident: Ident = ty.ident() => {
                        assert_eq!(ident.get(), "Map");
                    }
                    ty.args().unwrap().items() => [
                        arg as Type {
                            with ident: Ident = arg.ident() => {
                                assert_eq!(ident.get(), "Str");
                            }
                            assert!(arg.args().is_none());
                        }
                        arg as Type {
                            with ident: Ident = arg.ident() => {
                                assert_eq!(ident.get(), "Array");
                            }
                            arg.args().unwrap().items() => [
                                inner as Type {
                                    with ident: Ident = inner.ident() => {
                                        assert_eq!(ident.get(), "Int");
                                    }
                                    assert!(inner.args().is_none());
                                }
                            ]
                        }
                    ]
                }
            }
        )
    }
}
