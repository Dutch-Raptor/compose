//! Member checking selects declarations and resolves deferred receiver types.
//!
//! Requests return provisional types immediately. Settlement resolves available
//! receivers and continues through accesses enabled by newly learned types.
//! Lambdas share their enclosing body's pending requests and solver.

use super::{
    AssociatedOwner, BTreeMap, Body, CallArgumentSlot, Completion, Expr, FunctionId,
    MemberObligation, MemberObligationId, MemberObligationKind, OriginKind, Span, Ty, TyVarId,
    TypeParameterId, TypeResolver,
};
use crate::declared::InstantiateDeclaration;
use crate::declared::LowerDeclared;
use compose_syntax::ast::AstNode;

impl Body<'_, '_> {
    pub(super) fn defer_member(
        &mut self,
        receiver: Ty,
        target: Span,
        member: Span,
        name: String,
        access: Span,
        kind: MemberObligationKind,
    ) -> Ty {
        let output = self
            .solver
            .fresh_dependent(&receiver, self.file.origin(access, OriginKind::Definition));
        self.member_obligations.push(MemberObligation {
            receiver,
            output: output.clone(),
            target,
            member,
            name,
            access,
            kind,
            waiting_on: None,
            complete: false,
        });
        output
    }

    /// Requeues member lookups whose inference dependencies have just settled.
    pub(super) fn wake_committed_obligations(&mut self) {
        self.member_obligations
            .wake(self.solver.take_committed_bindings());
    }

    pub(super) fn fail_obligation(
        &mut self,
        id: MemberObligationId,
        span: Span,
        message: impl Into<String>,
    ) {
        let cause = self.file.error(span, message);
        let unknown = self
            .solver
            .import_error(cause, self.file.origin(span, OriginKind::Definition));
        let output = self.member_obligations[id].output.clone();
        self.solver.compatible(
            &output,
            &unknown,
            self.file.origin(span, OriginKind::Definition),
        );
        self.member_obligations[id].complete = true;
    }

    pub(super) fn method_candidates(
        &self,
        name: &str,
        receiver: &Ty,
        access: Span,
    ) -> Vec<FunctionId> {
        let candidates: Vec<_> = self
            .file
            .declarations
            .members()
            .filter(|member| {
                member.name == name
                    && member.receiver != compose_typeinfo::Receiver::Associated
                    && self.method_owner_applies(&member.owner, receiver, access)
            })
            .map(|member| member.symbol)
            .collect();

        let inherent: Vec<_> = candidates
            .iter()
            .copied()
            .filter(|symbol| !self.method_is_interface_member(*symbol))
            .collect();
        if inherent.is_empty() {
            candidates
        } else {
            inherent
        }
    }

    pub(super) fn method_owner_applies(
        &self,
        owner: &crate::DeclaredType,
        receiver: &Ty,
        access: Span,
    ) -> bool {
        match (owner, receiver) {
            (crate::DeclaredType::App(identity, _), _)
                if self.file.interface.contains(identity) =>
            {
                let visible = self.solver.declares_interface(receiver, identity)
                    || self.file.interface_visible(identity, access);
                visible && self.solver.supports_interface(receiver, identity)
            }
            (crate::DeclaredType::App(owner, _), Ty::App(receiver, _)) => owner == receiver,
            (crate::DeclaredType::Str, Ty::Str)
            | (crate::DeclaredType::Int, Ty::Int)
            | (crate::DeclaredType::Bool, Ty::Bool) => true,
            _ => false,
        }
    }

    pub(super) fn method_is_interface_member(&self, symbol: FunctionId) -> bool {
        self.file
            .declarations
            .members()
            .find(|member| member.symbol == symbol)
            .is_some_and(|member| {
                matches!(
                    &member.owner,
                    crate::DeclaredType::App(identity, _)
                        if self.file.interface.contains(identity)
                )
            })
    }

    pub(super) fn interface_evidence_mode(
        &self,
        symbol: FunctionId,
        identity: &compose_typeinfo::TypeName,
    ) -> compose_typeinfo::EvidenceMode {
        self.file
            .declarations
            .signature(symbol)
            .expect("declared callable")
            .bounds
            .iter()
            .find_map(|(subject, interface, mode)| {
                let subject_is_self = matches!(
                    subject,
                    crate::DeclaredType::Param(parameter)
                        if self.file.interface.self_parameter(identity) == Some(parameter)
                );
                let bound_is_owner = matches!(
                    interface,
                    crate::DeclaredType::App(name, _) if name == identity
                );
                (subject_is_self && bound_is_owner).then_some(*mode)
            })
            .unwrap_or(compose_typeinfo::EvidenceMode::Dynamic)
    }

    pub(super) fn method_type_arguments(
        &self,
        symbol: FunctionId,
        receiver: &Ty,
    ) -> BTreeMap<TypeParameterId, Ty> {
        let Some(member) = self
            .file
            .declarations
            .members()
            .find(|member| member.symbol == symbol)
        else {
            return BTreeMap::new();
        };
        let crate::DeclaredType::App(identity, parameters) = &member.owner else {
            return BTreeMap::new();
        };
        if !self.file.interface.contains(identity) {
            return BTreeMap::new();
        }

        let mode = self.interface_evidence_mode(symbol, identity);
        let Some(Ty::App(_, arguments)) = self.solver.known_interface(receiver, identity, mode)
        else {
            return BTreeMap::new();
        };
        parameters
            .iter()
            .zip(arguments)
            .filter_map(|(parameter, argument)| match parameter {
                crate::DeclaredType::Param(id) => Some((*id, argument)),
                _ => None,
            })
            .collect()
    }

    pub(super) fn resolve_member_obligation(&mut self, id: MemberObligationId) {
        let head = self.solver.head(&self.member_obligations[id].receiver);
        match head {
            Ty::Var(variable) => self.wait_for_member_receiver(id, variable),
            Ty::Unknown(unknown) => self.propagate_member_failure(id, unknown),
            head => match self.member_obligations[id].kind {
                MemberObligationKind::Field => self.resolve_field_obligation(id, &head),
                MemberObligationKind::Method => self.resolve_method_obligation(id, &head),
            },
        }
    }

    pub(super) fn wait_for_member_receiver(&mut self, id: MemberObligationId, variable: TyVarId) {
        self.member_obligations.wait_for(id, variable);
    }

    pub(super) fn propagate_member_failure(
        &mut self,
        id: MemberObligationId,
        unknown: crate::Unknown,
    ) {
        let output = self.member_obligations[id].output.clone();
        self.solver.compatible(
            &output,
            &Ty::Unknown(unknown),
            self.file
                .origin(self.member_obligations[id].access, OriginKind::Definition),
        );
        self.member_obligations[id].complete = true;
    }

    pub(super) fn resolve_field_obligation(&mut self, id: MemberObligationId, receiver: &Ty) {
        let Ty::App(identity, arguments) = receiver else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, "unknown field");
            return;
        };
        let Some(class) = self
            .file
            .declarations
            .classes()
            .find(|class| &class.identity == identity)
            .cloned()
        else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, "unknown field");
            return;
        };
        let name = self.member_obligations[id].name.clone();
        let Some(field) = class
            .fields
            .iter()
            .find(|field| field.name == name)
            .cloned()
        else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, format!("unknown field `{name}`"));
            return;
        };
        let substitutions = class
            .parameters
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        let ty = field.ty.lower(
            &mut self.solver,
            &self
                .file
                .origin(self.member_obligations[id].access, OriginKind::Definition),
            &substitutions,
        );
        let member_id = self.file.id(self.member_obligations[id].member);
        self.file
            .check_member_access(field.symbol, self.member_obligations[id].member);
        self.file
            .expressions
            .select_member(member_id, field.symbol.symbol());
        self.solver.record_expression(member_id, ty.clone());
        let output = self.member_obligations[id].output.clone();
        self.solver.compatible(
            &output,
            &ty,
            self.file
                .origin(self.member_obligations[id].access, OriginKind::Definition),
        );
        self.member_obligations[id].complete = true;
    }

    pub(super) fn resolve_method_obligation(&mut self, id: MemberObligationId, receiver_head: &Ty) {
        let name = self.member_obligations[id].name.clone();
        let candidates =
            self.method_candidates(&name, receiver_head, self.member_obligations[id].access);
        let [symbol] = candidates.as_slice() else {
            let span = self.member_obligations[id].member;
            self.fail_obligation(id, span, format!("unknown or ambiguous method `{name}`"));
            return;
        };
        let access = self.member_obligations[id].access;
        self.file
            .expressions
            .select_member(self.file.id(access), symbol.symbol());
        self.file
            .check_member_access(*symbol, self.member_obligations[id].member);
        let preset = self.method_type_arguments(*symbol, receiver_head);
        let Ty::Fn(parameters, result) = self
            .file
            .declarations
            .signature(*symbol)
            .expect("declared callable")
            .instantiate_with(
                &mut self.solver,
                &self.file.origin(access, OriginKind::Definition),
                preset,
            )
        else {
            unreachable!("method signature")
        };
        let mut parameters = parameters.into_iter();
        let Some(expected) = parameters.next() else {
            self.fail_obligation(id, access, "method signature is missing its receiver");
            return;
        };
        let receiver = self.member_obligations[id].receiver.clone();
        self.solver.compatible(
            &expected.ty,
            &receiver,
            self.file.origin(
                self.member_obligations[id].target,
                OriginKind::argument(CallArgumentSlot::from_index(0)),
            ),
        );
        let method_parameters: Vec<_> = parameters.collect();
        let method_result = *result;
        let ty = Ty::function_with_parameters(method_parameters.clone(), method_result.clone());
        let member_id = self.file.id(self.member_obligations[id].member);
        self.file
            .expressions
            .select_member(member_id, symbol.symbol());
        self.constrain_method_output(id, access, &method_parameters, &method_result, &ty);
        self.member_obligations[id].complete = true;
    }

    pub(super) fn constrain_method_output(
        &mut self,
        id: MemberObligationId,
        access: Span,
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        result: &Ty,
        ty: &Ty,
    ) {
        let output = self.member_obligations[id].output.clone();
        let Ty::Fn(supplied, supplied_result) = self.solver.head(&output) else {
            self.solver.equal(
                &output,
                ty,
                self.file.origin(access, OriginKind::Definition),
            );
            return;
        };
        if supplied.len() != parameters.len() {
            self.solver.equal(
                &output,
                ty,
                self.file.origin(access, OriginKind::Definition),
            );
            return;
        }
        for (index, (expected, actual)) in parameters.iter().zip(&supplied).enumerate() {
            let origin = self
                .solver
                .owner_origin(&actual.ty)
                .unwrap_or_else(|| {
                    self.file.origin(
                        access,
                        OriginKind::argument(CallArgumentSlot::from_index(index)),
                    )
                })
                .with_call_site(crate::CallSite {
                    callee: self.member_obligations[id].member,
                    kind: crate::CallableKind::Method,
                });
            self.solver.compatible(&expected.ty, &actual.ty, origin);
        }
        self.solver.compatible(
            result,
            &supplied_result,
            self.file.origin(access, OriginKind::Definition),
        );
    }

    pub(super) fn settle_obligations(&mut self) {
        self.wake_committed_obligations();
        while let Some(id) = self.member_obligations.pop_ready() {
            self.resolve_member_obligation(id);
            self.wake_committed_obligations();
        }
    }

    /// Resolve a type member; instance methods remain unbound with their receiver parameter.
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

    pub(super) fn associated_owner(
        &mut self,
        path: compose_syntax::ast::PathAccess<'_>,
    ) -> AssociatedOwner {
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

    pub(super) fn associated_candidates(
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
            .filter(|symbol| !self.method_is_interface_member(*symbol))
            .collect();
        if !inherent.is_empty() {
            members = inherent;
        }
        members
    }

    pub(super) fn associated_substitutions(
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

    pub(super) fn record_associated_member(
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
