//! Member checking returns provisional field and bound-method types.
//!
//! Requests and settlement must use the same body solver. Call `settle` after
//! constraints may have supplied receiver types; unresolved requests remain pending.

use crate::check::Checker;
use crate::declared::{InstantiateDeclaration, LowerDeclared};
use crate::{CallArgumentSlot, Origin, OriginKind, Ty, TyVarId, TypeResolver};
use compose_syntax::Span;
use compose_syntax::ast::{AstNode, FieldAccess};
use compose_typeinfo::{FunctionId, TypeParameterId};
use compose_utils::id::ScopedIdStore;
use std::collections::{BTreeMap, VecDeque};

compose_utils::define_scoped_id! {
    /// `MemberObligationId` identifies an access within its owning member checker.
    struct MemberObligationId;
}

/// `MemberKind` distinguishes a field's value from a method bound to its receiver.
#[derive(Clone, Copy)]
enum MemberKind {
    Field,
    Method,
}

/// `ObligationState` records whether an access can run, awaits a receiver, or is finished.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ObligationState {
    Ready,
    Waiting(TyVarId),
    Complete,
}

/// `MemberObligation` retains an access and its provisional result until resolution.
struct MemberObligation {
    /// Receiver type, which may acquire structure through later constraints.
    receiver: Ty,
    /// Provisional field value or bound callable shared with surrounding expressions.
    output: Ty,
    /// Receiver expression location used for receiver-parameter diagnostics.
    target: Span,
    /// Authored member name location used for selection and lookup errors.
    member: Span,
    /// Name to select after the receiver's type becomes available.
    name: String,
    /// Whole access location used for inferred member structure.
    access: Span,
    kind: MemberKind,
    state: ObligationState,
}

/// `MemberChecking` retains unresolved accesses and resolves each available receiver.
///
/// Callers request a field or method and use its provisional type immediately.
/// Settlement records selected declarations and constraints, including failures.
/// All requests must belong to the solver and file supplied to settlement.
pub(super) struct MemberChecking {
    /// Accesses retained until their provisional types are no longer needed.
    entries: ScopedIdStore<MemberObligationId, MemberObligation>,
    /// Requests available for another resolution attempt.
    ready: VecDeque<MemberObligationId>,
    /// Requests to reconsider when their unresolved receiver representative is bound.
    watchers: BTreeMap<TyVarId, Vec<MemberObligationId>>,
}

impl MemberChecking {
    /// `new` creates an empty member checker for one inference session.
    pub(super) fn new() -> Self {
        Self {
            entries: ScopedIdStore::new(),
            ready: VecDeque::new(),
            watchers: BTreeMap::new(),
        }
    }

    /// `field` requests a field's type without requiring its receiver to be known.
    pub(super) fn field(
        &mut self,
        solver: &mut TypeResolver,
        receiver: Ty,
        access: FieldAccess<'_>,
        origin: Origin,
    ) -> Ty {
        self.request(solver, receiver, access, origin, MemberKind::Field)
    }

    /// `method` requests a bound callable, excluding its explicit receiver parameter.
    pub(super) fn method(
        &mut self,
        solver: &mut TypeResolver,
        receiver: Ty,
        access: FieldAccess<'_>,
        origin: Origin,
    ) -> Ty {
        self.request(solver, receiver, access, origin, MemberKind::Method)
    }

    /// `request` returns a provisional type and retains the access for settlement.
    fn request(
        &mut self,
        solver: &mut TypeResolver,
        receiver: Ty,
        access: FieldAccess<'_>,
        origin: Origin,
        kind: MemberKind,
    ) -> Ty {
        let output = solver.fresh_dependent(&receiver, origin);
        let id = self.entries.push(MemberObligation {
            receiver,
            output: output.clone(),
            target: access.target().span(),
            member: access.field().span(),
            name: access.field().as_str().to_owned(),
            access: access.span(),
            kind,
            state: ObligationState::Ready,
        });
        self.ready.push_back(id);
        output
    }

    /// `settle` resolves available receivers and accesses enabled by their constraints.
    ///
    /// Unresolved receivers remain pending. Lookup errors retain their source
    /// locations and propagate their causes through the provisional output.
    /// The supplied solver and file must own this checker's requested types.
    pub(super) fn settle(&mut self, solver: &mut TypeResolver, file: &mut Checker<'_>) {
        MemberResolution {
            pending: self,
            solver,
            file,
        }
        .settle_obligations();
    }

    /// `wait_for` suspends a ready access on its receiver's current representative.
    fn wait_for(&mut self, id: MemberObligationId, variable: TyVarId) {
        debug_assert!(self.entries[id].state == ObligationState::Ready);
        self.entries[id].state = ObligationState::Waiting(variable);
        self.watchers.entry(variable).or_default().push(id);
    }

    /// `complete` finishes an access so subsequent notifications cannot retry it.
    fn complete(&mut self, id: MemberObligationId) {
        debug_assert!(self.entries[id].state == ObligationState::Ready);
        self.entries[id].state = ObligationState::Complete;
    }

    /// `wake` makes accesses waiting on committed bindings available for another attempt.
    fn wake(&mut self, variables: impl IntoIterator<Item = TyVarId>) {
        for variable in variables {
            if let Some(waiting) = self.watchers.remove(&variable) {
                for id in waiting {
                    if self.entries[id].state == ObligationState::Waiting(variable) {
                        self.entries[id].state = ObligationState::Ready;
                        self.ready.push_back(id);
                    }
                }
            }
        }
    }

    /// `pop_ready` returns the next unfinished access eligible for resolution.
    fn pop_ready(&mut self) -> Option<MemberObligationId> {
        while let Some(id) = self.ready.pop_front() {
            if self.entries[id].state == ObligationState::Ready {
                return Some(id);
            }
        }
        None
    }
}

/// `MemberResolution` checks accesses against borrowed declarations and inference state.
struct MemberResolution<'a, 'b> {
    pending: &'a mut MemberChecking,
    solver: &'a mut TypeResolver,
    file: &'a mut Checker<'b>,
}

impl MemberResolution<'_, '_> {
    /// `wake_committed_obligations` retries requests enabled by accepted solver bindings.
    fn wake_committed_obligations(&mut self) {
        // Equality rollback also removes tentative binding notifications. Lookup
        // must observe only accepted bindings when choosing a declaration.
        self.pending.wake(self.solver.take_committed_bindings());
    }

    /// `fail_obligation` records a lookup error and finishes its provisional result.
    /// Dependent expressions retain the same cause rather than reporting another lookup error.
    fn fail_obligation(&mut self, id: MemberObligationId, span: Span, message: impl Into<String>) {
        let cause = self.file.error(span, message);
        let unknown = self
            .solver
            .import_error(cause, self.file.origin(span, OriginKind::Definition));
        let output = self.pending.entries[id].output.clone();
        self.solver.compatible(
            &output,
            &unknown,
            self.file.origin(span, OriginKind::Definition),
        );
        self.pending.complete(id);
    }

    /// `method_candidates` selects receiver methods applicable to a known type.
    /// Applicable inherent methods take precedence over interface members.
    /// Interface applicability includes visibility; selected member access is
    /// checked separately before its type is exposed.
    fn method_candidates(&self, name: &str, receiver: &Ty, access: Span) -> Vec<FunctionId> {
        let candidates: Vec<_> = self
            .file
            .declarations
            .members()
            .filter(|member| {
                member.name == name
                    && member.receiver != compose_typeinfo::Receiver::Associated
                    && member
                        .extension
                        .is_none_or(|provider| self.file.extension_visible(provider, access))
                    && self.method_owner_applies(&member.owner, receiver, access)
            })
            .map(|member| member.symbol)
            .collect();

        let inherent: Vec<_> = candidates
            .iter()
            .copied()
            .filter(|symbol| {
                !is_interface_member(self.file, *symbol) && !is_extension_member(self.file, *symbol)
            })
            .collect();
        if inherent.is_empty() {
            candidates
        } else {
            inherent
        }
    }

    /// `method_owner_applies` reports whether the receiver matches a member owner.
    /// Interface owners require both visibility and available evidence.
    fn method_owner_applies(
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

    /// `interface_evidence_mode` selects the method's own interface dispatch requirement.
    /// Methods without an explicit requirement use dynamic evidence.
    fn interface_evidence_mode(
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

    /// `method_type_arguments` presets interface parameters from known receiver evidence.
    fn method_type_arguments(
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

    /// `resolve_member_obligation` resolves an access or waits on its current receiver.
    /// Unavailable receivers propagate their existing cause without another lookup error.
    fn resolve_member_obligation(&mut self, id: MemberObligationId) {
        let head = self.solver.head(&self.pending.entries[id].receiver);
        match head {
            Ty::Var(variable) => self.wait_for_member_receiver(id, variable),
            Ty::Unknown(unknown) => self.propagate_member_failure(id, unknown),
            head => match self.pending.entries[id].kind {
                MemberKind::Field => self.resolve_field_obligation(id, &head),
                MemberKind::Method => self.resolve_method_obligation(id, &head),
            },
        }
    }

    /// `wait_for_member_receiver` suspends an access on its unresolved representative.
    fn wait_for_member_receiver(&mut self, id: MemberObligationId, variable: TyVarId) {
        self.pending.wait_for(id, variable);
    }

    /// `propagate_member_failure` finishes an access with its receiver's existing error cause.
    fn propagate_member_failure(&mut self, id: MemberObligationId, unknown: crate::Unknown) {
        let output = self.pending.entries[id].output.clone();
        self.solver.compatible(
            &output,
            &Ty::Unknown(unknown),
            self.file
                .origin(self.pending.entries[id].access, OriginKind::Definition),
        );
        self.pending.complete(id);
    }

    /// `resolve_field_obligation` selects a nominal field and constrains its provisional type.
    /// Class arguments substitute field parameters before the selected type is recorded.
    fn resolve_field_obligation(&mut self, id: MemberObligationId, receiver: &Ty) {
        let Ty::App(identity, arguments) = receiver else {
            let span = self.pending.entries[id].member;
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
            let span = self.pending.entries[id].member;
            self.fail_obligation(id, span, "unknown field");
            return;
        };
        let name = self.pending.entries[id].name.clone();
        let Some(field) = class
            .fields
            .iter()
            .find(|field| field.name == name)
            .cloned()
        else {
            let span = self.pending.entries[id].member;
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
            self.solver,
            &self
                .file
                .origin(self.pending.entries[id].access, OriginKind::Definition),
            &substitutions,
        );
        let member_id = self.file.id(self.pending.entries[id].member);
        self.file
            .check_member_access(field.symbol, self.pending.entries[id].member);
        self.file
            .expressions
            .select_member(member_id, field.symbol.symbol());
        self.solver.record_expression(member_id, ty.clone());
        let output = self.pending.entries[id].output.clone();
        self.solver.compatible(
            &output,
            &ty,
            self.file
                .origin(self.pending.entries[id].access, OriginKind::Definition),
        );
        self.pending.complete(id);
    }

    /// `resolve_method_obligation` selects one applicable method and binds its receiver.
    /// The remaining parameters and result constrain the provisional callable.
    /// Missing or ambiguous selection finishes the access with a lookup diagnostic.
    fn resolve_method_obligation(&mut self, id: MemberObligationId, receiver_head: &Ty) {
        let name = self.pending.entries[id].name.clone();
        let candidates =
            self.method_candidates(&name, receiver_head, self.pending.entries[id].access);
        let [symbol] = candidates.as_slice() else {
            let span = self.pending.entries[id].member;
            self.fail_obligation(id, span, format!("unknown or ambiguous method `{name}`"));
            return;
        };
        let access = self.pending.entries[id].access;
        self.file
            .expressions
            .select_member(self.file.id(access), symbol.symbol());
        self.file
            .check_member_access(*symbol, self.pending.entries[id].member);
        let preset = self.method_type_arguments(*symbol, receiver_head);
        let Ty::Fn(parameters, result) = self
            .file
            .declarations
            .signature(*symbol)
            .expect("declared callable")
            .instantiate_with(
                self.solver,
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
        let receiver = self.pending.entries[id].receiver.clone();
        self.solver.compatible(
            &expected.ty,
            &receiver,
            self.file.origin(
                self.pending.entries[id].target,
                OriginKind::argument(CallArgumentSlot::from_index(0)),
            ),
        );
        let method_parameters: Vec<_> = parameters.collect();
        let method_result = *result;
        let ty = Ty::function_with_parameters(method_parameters.clone(), method_result.clone());
        let member_id = self.file.id(self.pending.entries[id].member);
        self.file
            .expressions
            .select_member(member_id, symbol.symbol());
        self.constrain_method_output(id, access, &method_parameters, &method_result, &ty);
        self.pending.complete(id);
    }

    /// `constrain_method_output` reconciles a selected method with its provisional callable.
    /// An existing shape is checked per argument and result, retaining argument
    /// origins. Incompatible arities use a whole-callable equality.
    fn constrain_method_output(
        &mut self,
        id: MemberObligationId,
        access: Span,
        parameters: &[compose_typeinfo::FunctionParameter<Ty>],
        result: &Ty,
        ty: &Ty,
    ) {
        let output = self.pending.entries[id].output.clone();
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
                    callee: self.pending.entries[id].member,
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

    /// `settle_obligations` resolves available accesses until no newly enabled work remains.
    fn settle_obligations(&mut self) {
        self.wake_committed_obligations();
        while let Some(id) = self.pending.pop_ready() {
            self.resolve_member_obligation(id);
            self.wake_committed_obligations();
        }
    }
}

/// `is_interface_member` reports whether a callable belongs to an interface declaration.
pub(super) fn is_interface_member(file: &Checker<'_>, symbol: FunctionId) -> bool {
    file.declarations
        .members()
        .find(|member| member.symbol == symbol)
        .is_some_and(|member| {
            matches!(
                &member.owner,
                crate::DeclaredType::App(identity, _)
                    if file.interface.contains(identity)
            )
        })
}

/// `is_extension_member` reports whether a callable belongs to a named extension.
pub(super) fn is_extension_member(file: &Checker<'_>, symbol: FunctionId) -> bool {
    file.declarations
        .members()
        .find(|member| member.symbol == symbol)
        .is_some_and(|member| member.extension.is_some())
}
