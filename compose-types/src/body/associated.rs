//! Associated access resolves type and interface qualification before instantiation.
//!
//! Instance methods retain their explicit receiver parameter in an associated
//! reference. Qualification by an implementation type fixes interface `Self`;
//! qualification by an interface leaves `Self` available for contextual inference.

use super::Body;
use crate::declared::{InstantiateDeclaration, LowerDeclared};
use crate::{Completion, OriginKind, Ty, TypeResolver};
use compose_syntax::Span;
use compose_syntax::ast::{AstNode, Expr};
use compose_typeinfo::{FunctionId, TypeParameterId};
use std::collections::BTreeMap;

/// `AssociatedOwner` retains the implementation target and any interface qualification.
struct AssociatedOwner {
    /// Target used to select inherent members and substitute interface `Self`.
    owner: Option<crate::DeclaredType>,
    /// Applied interface restricting selection, including explicit `as` qualification.
    qualifier: Option<crate::DeclaredType>,
}

impl Body<'_, '_> {
    /// `builtin` instantiates a resolved callable and records its selected declaration.
    fn builtin(&mut self, symbol: FunctionId, span: Span) -> Ty {
        self.file
            .expressions
            .select_member(self.file.id(span), symbol.symbol());
        self.file
            .declarations
            .signature(symbol)
            .expect("declared callable")
            .instantiate(
                &mut self.solver,
                &self.file.origin(span, OriginKind::Definition),
            )
    }

    /// `associated` resolves a type member and instantiates its use-site parameters.
    /// An instance method reference retains its explicit receiver parameter.
    /// Missing or invalid qualification produces a diagnostic-backed recovery type.
    pub(super) fn associated(
        &mut self,
        path: compose_syntax::ast::PathAccess<'_>,
        span: Span,
    ) -> Completion {
        if self.file.source.resolution.program().is_some()
            && let Some(symbol) = self.file.function(path.span())
            && self.file.declarations.signature(symbol).is_some()
        {
            let ty = self.builtin(symbol, span);
            self.solver
                .record_expression(self.file.id(span), ty.clone());
            return Completion::Value(ty);
        }
        let associated = self.associated_owner(path);
        let qualifier_is_interface = associated.qualifier.as_ref().is_none_or(|ty| {
            matches!(
                ty,
                crate::DeclaredType::App(identity, _)
                    if self.file.interface.contains(identity)
            )
        });
        if !qualifier_is_interface {
            return Completion::Value(self.error(
                path.target().span(),
                "qualified implementation path requires an interface after `as`",
            ));
        }
        let members = self.associated_candidates(path, span, &associated);
        let [symbol] = members.as_slice() else {
            return Completion::Value(self.error(path.span(), "unsupported associated member"));
        };
        let symbol = *symbol;
        self.file.check_member_access(symbol, path.member().span());
        let substitutions = self.associated_substitutions(symbol, span, &associated);
        let ty = self
            .file
            .declarations
            .signature(symbol)
            .expect("declared callable")
            .instantiate_with(
                &mut self.solver,
                &self.file.origin(span, OriginKind::Definition),
                substitutions,
            );
        self.record_associated_member(path, span, symbol, &ty);
        Completion::Value(ty)
    }

    /// `associated_owner` resolves the target and any applied interface qualification.
    /// Generic targets are accepted only when declared by the current function.
    fn associated_owner(&mut self, path: compose_syntax::ast::PathAccess<'_>) -> AssociatedOwner {
        let owner_symbol = self.file.symbol(path.target().span());
        if let Expr::QualifiedType(qualified) = path.target() {
            let target = self.file.annotation_with_self(
                qualified.target(),
                &self.generics,
                self.self_type.as_ref(),
            );
            let mut qualifier = qualified.interface().map(|interface| {
                self.file
                    .annotation_with_self(interface, &self.generics, self.self_type.as_ref())
            });
            if qualifier.is_none()
                && matches!(&target,crate::DeclaredType::App(identity,_) if self.file.interface.contains(identity))
            {
                qualifier = Some(target.clone());
            }
            return AssociatedOwner {
                owner: Some(target),
                qualifier,
            };
        }
        let owner = self
            .file
            .symbol(path.target().span())
            .and_then(|id| self.file.declarations.types().get(&id))
            .cloned()
            .or_else(|| {
                owner_symbol
                    .and_then(|symbol| {
                        self.file
                            .source
                            .resolution
                            .symbol_table()
                            .type_parameter_id(symbol)
                            .filter(|id| self.generics.contains(id))
                    })
                    .map(crate::DeclaredType::Param)
            });
        AssociatedOwner {
            owner,
            qualifier: None,
        }
    }

    /// `associated_candidates` selects applicable declarations for a qualified path.
    /// Inherent declarations take precedence over applicable interface members.
    fn associated_candidates(
        &self,
        path: compose_syntax::ast::PathAccess<'_>,
        span: Span,
        associated: &AssociatedOwner,
    ) -> Vec<FunctionId> {
        let mut members: Vec<_> = self
            .file
            .declarations
            .members()
            .filter(|member| {
                member.name == path.member().as_str()
                    && member
                        .extension
                        .is_none_or(|provider| self.file.extension_visible(provider, span))
                    && if let Some(crate::DeclaredType::App(identity, _)) = &associated.qualifier {
                        matches!(&member.owner,crate::DeclaredType::App(name,_) if name == identity)
                    } else {
                        match (&associated.owner, &member.owner) {
                            (Some(ty), crate::DeclaredType::App(interface, _))
                                if self.file.interface.contains(interface) =>
                            {
                                let ty = ty.lower(
                                    &mut TypeResolver::new(),
                                    &self.file.origin(span, OriginKind::Annotation),
                                    &BTreeMap::new(),
                                );
                                (self.solver.declares_interface(&ty, interface)
                                    || self.file.interface_visible(interface, span))
                                    && self.solver.supports_interface(&ty, interface)
                            }
                            (
                                Some(crate::DeclaredType::App(a, _)),
                                crate::DeclaredType::App(b, _),
                            ) => a == b,
                            (Some(a), b) => a == b,
                            (None, _) => false,
                        }
                    }
            })
            .map(|member| member.symbol)
            .collect();
        let inherent: Vec<_> = members
            .iter()
            .copied()
            .filter(|symbol| {
                !super::members::is_interface_member(self.file, *symbol)
                    && !super::members::is_extension_member(self.file, *symbol)
            })
            .collect();
        if !inherent.is_empty() {
            members = inherent;
        }
        members
    }

    /// `associated_substitutions` presets interface arguments and concrete `Self`.
    /// An interface-qualified `Self` remains open to use-site inference.
    fn associated_substitutions(
        &mut self,
        symbol: FunctionId,
        span: Span,
        associated: &AssociatedOwner,
    ) -> BTreeMap<TypeParameterId, Ty> {
        let mut substitutions = BTreeMap::new();
        if let Some(member) = self
            .file
            .declarations
            .members()
            .find(|member| member.symbol == symbol)
            && let crate::DeclaredType::App(identity, _) = &member.owner
        {
            if let Some(crate::DeclaredType::App(_, args)) = &associated.qualifier {
                let template =
                    self.file.declarations.types().values().find(
                        |ty| matches!(ty,crate::DeclaredType::App(name,_) if name == identity),
                    );
                if let Some(crate::DeclaredType::App(_, parameters)) = template {
                    for (parameter, argument) in parameters.iter().zip(args) {
                        if let crate::DeclaredType::Param(id) = parameter {
                            substitutions.insert(
                                *id,
                                argument.lower(
                                    &mut self.solver,
                                    &self.file.origin(span, OriginKind::Annotation),
                                    &BTreeMap::new(),
                                ),
                            );
                        }
                    }
                }
            }
            if let Some(self_parameter) = self.file.interface.self_parameter(identity)
                && let Some(owner) = &associated.owner
            {
                // Qualification by an implementation type fixes Self. Qualification
                // by the interface leaves Self for contextual inference.
                if !matches!(owner, crate::DeclaredType::App(name, _) if name == identity) {
                    let ty = owner.lower(
                        &mut self.solver,
                        &self.file.origin(span, OriginKind::Annotation),
                        &BTreeMap::new(),
                    );
                    substitutions.insert(*self_parameter, ty);
                }
            }
        }
        substitutions
    }

    /// `record_associated_member` joins path selections with the instantiated expression type.
    fn record_associated_member(
        &mut self,
        path: compose_syntax::ast::PathAccess<'_>,
        span: Span,
        symbol: FunctionId,
        ty: &Ty,
    ) {
        self.file
            .expressions
            .select_member(self.file.id(path.span()), symbol.symbol());
        self.file
            .expressions
            .select_member(self.file.id(span), symbol.symbol());
        self.file
            .expressions
            .select_member(self.file.id(path.member().span()), symbol.symbol());
        self.solver
            .record_expression(self.file.id(path.span()), ty.clone());
    }
}
