//! `interfaces` collects contracts for body checking and read-only member discovery.
//!
//! `InterfaceCollector` registers contracts and coherent implementations, then
//! transfers their indexes together through `finish`. The resulting
//! `InterfaceDeclarations` exposes immutable views and creates isolated solvers
//! that share the same declaration environment. Completion preserves recovery
//! types and does not imply that the source is error-free.

use super::{DeclaredType, LibraryDeclarations};
use compose_syntax::{Span, SyntaxNode};
use compose_typeinfo::{
    AssociatedTypeId, FunctionId, ImplementationId, InterfaceImplementation, TypeName,
    TypeParameterId,
};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::Arc;

/// `Interface` retains one interface's contract and callable lookup surface during collection.
struct Interface {
    /// `self_parameter` identifies the synthetic `Self` binder when one is supplied.
    self_parameter: Option<TypeParameterId>,
    /// `requirement` retains application bounds when defined during source collection.
    requirement: Option<crate::solver::InterfaceRequirement>,
    /// `methods` pairs callable identities with dynamic availability in declaration order.
    methods: Vec<(FunctionId, bool)>,
    /// `parameters` contains application binders, excluding the synthetic receiver binder.
    parameters: Vec<TypeParameterId>,
    /// `library` reports whether this interface is imported for implicit lexical lookup.
    library: bool,
}

/// `Implementations` retains templates, source routes, and overrides under the same identities.
struct Implementations {
    /// `entries` contains coherent templates in implementation identity order.
    entries: Vec<InterfaceImplementation<DeclaredType>>,
    /// `sources` routes source declarations to their allocated implementation identities.
    sources: BTreeMap<Span, ImplementationId>,
    /// `members` contains source overrides selected after establishing an implementation witness.
    members: BTreeMap<(ImplementationId, String), FunctionId>,
    /// `assignments` contains each implementation's associated types, in its own binders.
    assignments: Assignments,
}

/// Associated type assignments keyed by implementation and member declaration.
pub(crate) type Assignments = BTreeMap<(ImplementationId, AssociatedTypeId), DeclaredType>;

/// Interface queries shared by declaration collection and body checking.
///
/// Annotation lowering runs in both phases; it needs interface identities to validate
/// qualified projections and implementation assignments to select shorthand members.
pub(crate) trait InterfaceView {
    /// Reports whether an identity denotes an interface.
    fn is_interface(&self, name: &TypeName) -> bool;
    /// Returns coherent templates in stable implementation identity order.
    fn implementation_templates(&self) -> &[InterfaceImplementation<DeclaredType>];
    /// Returns associated assignments recorded for registered implementations.
    fn assignments(&self) -> &Assignments;
}

/// `InterfaceCollector` registers interface contracts and their implementation indexes.
///
/// `finish` consumes the collector; only the returned declarations can create solvers.
pub(super) struct InterfaceCollector {
    declarations: HashMap<TypeName, Interface>,
    implementations: Implementations,
    /// `prototypes` retains source interface method syntax for contract checking.
    prototypes: BTreeMap<FunctionId, SyntaxNode>,
}

/// `InterfaceDeclarations` exposes completed contracts for checking and read-only discovery.
///
/// Contracts, dispatch layouts, and implementation identities have no mutation
/// interface. Each `new_solver` shares only declaration templates; inference
/// variables, evidence, and diagnostics belong to the returned solver.
pub(crate) struct InterfaceDeclarations {
    /// `environment` contains immutable requirements and coherent implementation templates.
    environment: Arc<crate::solver::InterfaceEnvironment>,
    /// `layouts` contains application binders and stable dynamic dispatch slots.
    layouts: HashMap<TypeName, crate::InterfaceLayout>,
    /// `self_parameters` maps interfaces to their synthetic receiver binders.
    self_parameters: HashMap<TypeName, TypeParameterId>,
    /// `prelude` contains library interfaces participating in implicit lexical lookup.
    prelude: HashSet<TypeName>,
    implementations: Implementations,
    /// `prototypes` retains source interface method syntax for contract checking.
    prototypes: BTreeMap<FunctionId, SyntaxNode>,
}

impl InterfaceCollector {
    /// `new` imports library contracts into a source declaration session.
    ///
    /// # Panics
    /// Panics if a library interface member has no corresponding callable signature.
    pub(super) fn new(library: &LibraryDeclarations) -> Self {
        let declarations = library.interfaces.iter().map(|name| (name.clone(), Interface {
            self_parameter: library.interface_self.get(name).copied(), requirement: None,
            parameters: library.types.values().find_map(|ty| match ty { DeclaredType::App(identity, parameters) if identity == name => Some(parameters.iter().filter_map(|ty| if let DeclaredType::Param(id) = ty { Some(*id) } else { None }).collect()), _ => None }).unwrap_or_default(),
            methods: library.members.iter().filter(|member| matches!(&member.owner, DeclaredType::App(identity, _) if identity == name)).map(|member| {
                let signature = &library.signatures[&member.symbol];
                let dynamic = member.receiver != compose_typeinfo::Receiver::Associated && !signature.bounds.iter().any(|(_, interface, mode)| matches!(interface, DeclaredType::App(identity, _) if identity == name) && *mode == compose_typeinfo::EvidenceMode::Concrete);
                (member.symbol, dynamic)
            }).collect(), library: true,
        })).collect();
        Self {
            declarations,
            implementations: Implementations {
                entries: library.implementations.clone(),
                sources: BTreeMap::new(),
                members: BTreeMap::new(),
                assignments: BTreeMap::new(),
            },
            prototypes: BTreeMap::new(),
        }
    }

    /// `contains` reports whether an identity denotes an interface.
    pub(crate) fn contains(&self, name: &TypeName) -> bool {
        self.declarations.contains_key(name)
    }

    /// `owns` reports whether a source interface owns this identity.
    pub(super) fn owns(&self, name: &TypeName) -> bool {
        self.declarations.get(name).is_some_and(|i| !i.library)
    }

    /// `self_parameter` returns the synthetic `Self` binder of an interface that declares one.
    pub(crate) fn self_parameter(&self, name: &TypeName) -> Option<&TypeParameterId> {
        self.declarations.get(name)?.self_parameter.as_ref()
    }

    /// `prototype` returns a source interface method's declaration syntax.
    pub(crate) fn prototype(&self, id: FunctionId) -> Option<&SyntaxNode> {
        self.prototypes.get(&id)
    }

    /// `owned_identities` iterates source-owned interface identities.
    pub(super) fn owned_identities(&self) -> impl Iterator<Item = &TypeName> {
        self.declarations
            .iter()
            .filter(|(_, i)| !i.library)
            .map(|(name, _)| name)
    }

    /// `implementations` returns coherent templates in stable implementation identity order.
    pub(crate) fn implementations(&self) -> &[InterfaceImplementation<DeclaredType>] {
        &self.implementations.entries
    }

    /// `implementation_at` returns the implementation registered at a source location.
    pub(super) fn implementation_at(&self, span: Span) -> Option<ImplementationId> {
        self.implementations.sources.get(&span).copied()
    }

    /// `declare` registers an interface and its synthetic binder together.
    ///
    /// # Panics
    /// Panics if the interface identity is already registered.
    pub(super) fn declare(&mut self, name: TypeName, self_parameter: TypeParameterId) {
        assert!(
            !self.declarations.contains_key(&name),
            "interface already declared"
        );
        self.declarations.insert(
            name,
            Interface {
                self_parameter: Some(self_parameter),
                parameters: vec![],
                requirement: None,
                methods: vec![],
                library: false,
            },
        );
    }

    /// `define_requirement` replaces the application binders and requirements of an interface.
    ///
    /// # Panics
    /// Panics if the interface identity has not been declared.
    pub(super) fn define_requirement(
        &mut self,
        name: &TypeName,
        requirement: crate::solver::InterfaceRequirement,
    ) {
        let declaration = self
            .declarations
            .get_mut(name)
            .expect("interface must be declared");
        declaration.parameters.clone_from(&requirement.parameters);
        declaration.requirement = Some(requirement);
    }

    /// `define_methods` replaces an interface's callable identities and dynamic availability.
    ///
    /// # Panics
    /// Panics if the interface identity has not been declared.
    pub(super) fn define_methods(&mut self, name: &TypeName, methods: Vec<(FunctionId, bool)>) {
        self.declarations
            .get_mut(name)
            .expect("interface must be declared")
            .methods = methods;
    }

    /// `record_prototype` retains or replaces syntax for an interface callable.
    pub(super) fn record_prototype(&mut self, id: FunctionId, node: SyntaxNode) {
        self.prototypes.insert(id, node);
    }

    /// `register` allocates an implementation identity and records its source route together.
    ///
    /// The implementation must already be coherent with the registered templates.
    ///
    /// # Panics
    /// Panics if the source location already has a registered implementation.
    pub(super) fn register(
        &mut self,
        span: Span,
        implementation: InterfaceImplementation<DeclaredType>,
    ) -> ImplementationId {
        assert!(
            !self.implementations.sources.contains_key(&span),
            "implementation already registered"
        );
        let id = ImplementationId::from_index(self.implementations.entries.len());
        self.implementations.entries.push(implementation);
        self.implementations.sources.insert(span, id);
        id
    }

    /// `record_override` records a member override for a registered implementation.
    /// Repeating the same override has no effect.
    ///
    /// # Panics
    /// Panics if the implementation is unregistered or the member already has a different override.
    pub(super) fn record_override(
        &mut self,
        id: ImplementationId,
        name: String,
        function: FunctionId,
    ) {
        assert!(
            id.index() < self.implementations.entries.len(),
            "implementation must be registered"
        );
        match self.implementations.members.entry((id, name)) {
            std::collections::btree_map::Entry::Occupied(entry) => {
                assert_eq!(
                    *entry.get(),
                    function,
                    "contradictory implementation overrides"
                );
            }
            std::collections::btree_map::Entry::Vacant(entry) => {
                entry.insert(function);
            }
        }
    }

    /// `assign` records or replaces the type a registered implementation assigns to a member.
    ///
    /// Replacement lets validation substitute recovery for a cyclic assignment.
    ///
    /// # Panics
    /// Panics if the implementation is unregistered.
    pub(super) fn assign(
        &mut self,
        id: ImplementationId,
        member: AssociatedTypeId,
        ty: DeclaredType,
    ) {
        assert!(
            id.index() < self.implementations.entries.len(),
            "implementation must be registered"
        );
        self.implementations.assignments.insert((id, member), ty);
    }

    /// `finish` completes collection and transfers contracts and identity indexes together.
    ///
    /// Recovery types retained during collection remain available after completion.
    pub(super) fn finish(self) -> InterfaceDeclarations {
        let requirements = self
            .declarations
            .iter()
            .filter_map(|(name, i)| i.requirement.clone().map(|r| (name.clone(), r)))
            .collect();
        let environment = Arc::new(crate::solver::InterfaceEnvironment::new(
            self.declarations.keys().cloned().collect(),
            self.implementations.entries.clone(),
            self.implementations.assignments.clone(),
            requirements,
        ));
        let layouts = self
            .declarations
            .iter()
            .map(|(name, interface)| {
                (
                    name.clone(),
                    crate::InterfaceLayout {
                        parameters: interface.parameters.clone(),
                        self_parameter: interface.self_parameter,
                        methods: interface.methods.iter().map(|(id, _)| *id).collect(),
                        dynamic_methods: interface
                            .methods
                            .iter()
                            .filter(|(_, dynamic)| *dynamic)
                            .map(|(id, _)| *id)
                            .collect(),
                    },
                )
            })
            .collect();
        let prelude = self
            .declarations
            .iter()
            .filter(|(_, i)| i.library)
            .map(|(n, _)| n.clone())
            .collect();
        let self_parameters = self
            .declarations
            .into_iter()
            .filter_map(|(n, i)| i.self_parameter.map(|p| (n, p)))
            .collect();
        InterfaceDeclarations {
            layouts,
            prelude,
            self_parameters,
            implementations: self.implementations,
            prototypes: self.prototypes,
            environment,
        }
    }
}

impl InterfaceDeclarations {
    /// `new_solver` creates a fresh solver with this collection's interface contracts.
    /// Inference variables, evidence assumptions, and diagnostics are isolated from other solvers.
    pub(crate) fn new_solver(&self) -> crate::TypeResolver {
        crate::TypeResolver::with_environment(Arc::clone(&self.environment))
    }

    /// `contains` reports whether an identity denotes a collected interface.
    pub(crate) fn contains(&self, name: &TypeName) -> bool {
        self.layouts.contains_key(name)
    }

    /// `self_parameter` returns the synthetic `Self` binder of an interface that declares one.
    pub(crate) fn self_parameter(&self, name: &TypeName) -> Option<&TypeParameterId> {
        self.self_parameters.get(name)
    }

    /// `prototype` returns a source interface method's declaration syntax.
    pub(crate) fn prototype(&self, id: FunctionId) -> Option<&SyntaxNode> {
        self.prototypes.get(&id)
    }

    /// `layouts` returns application binders and dispatch layouts without permitting replacement.
    pub(super) const fn layouts(&self) -> &HashMap<TypeName, crate::InterfaceLayout> {
        &self.layouts
    }

    /// `self_parameters` returns synthetic receiver binders indexed by their declaring interfaces.
    pub(super) const fn self_parameters(&self) -> &HashMap<TypeName, TypeParameterId> {
        &self.self_parameters
    }

    /// `prelude` returns library identities participating in implicit lexical lookup.
    pub(super) const fn prelude(&self) -> &HashSet<TypeName> {
        &self.prelude
    }

    /// `implementations` returns coherent templates in stable implementation identity order.
    pub(super) const fn implementations(&self) -> &Vec<InterfaceImplementation<DeclaredType>> {
        &self.implementations.entries
    }

    /// `implementation_sources` returns source routes without permitting identity replacement.
    pub(super) const fn implementation_sources(&self) -> &BTreeMap<Span, ImplementationId> {
        &self.implementations.sources
    }

    /// `implementation_members` returns source overrides tied to their implementation identities.
    pub(super) const fn implementation_members(
        &self,
    ) -> &BTreeMap<(ImplementationId, String), FunctionId> {
        &self.implementations.members
    }
}

impl InterfaceView for InterfaceCollector {
    fn is_interface(&self, name: &TypeName) -> bool {
        self.contains(name)
    }

    fn implementation_templates(&self) -> &[InterfaceImplementation<DeclaredType>] {
        &self.implementations.entries
    }

    fn assignments(&self) -> &Assignments {
        &self.implementations.assignments
    }
}

impl InterfaceView for InterfaceDeclarations {
    fn is_interface(&self, name: &TypeName) -> bool {
        self.contains(name)
    }

    fn implementation_templates(&self) -> &[InterfaceImplementation<DeclaredType>] {
        &self.implementations.entries
    }

    fn assignments(&self) -> &Assignments {
        &self.implementations.assignments
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use compose_resolve::{ExprId, SymbolId};
    use compose_syntax::FileId;
    use compose_typeinfo::EvidenceMode;
    use compose_utils::id::IdAllocator;

    fn library_with_int_implementation(interface: &TypeName) -> LibraryDeclarations {
        LibraryDeclarations {
            binder_groups: vec![],
            types: BTreeMap::new(),
            signatures: BTreeMap::new(),
            members: vec![],
            interface_self: HashMap::new(),
            interfaces: HashSet::from([interface.clone()]),
            implementations: vec![InterfaceImplementation {
                target: DeclaredType::Int,
                interface: DeclaredType::App(interface.clone(), vec![]),
                bounds: vec![],
            }],
            vector: None,
        }
    }

    #[test]
    fn completion_preserves_interface_and_implementation_indexes() {
        let imported = TypeName::new("Imported");
        let source = TypeName::new("Source");
        let mut collector = InterfaceCollector::new(&library_with_int_implementation(&imported));
        let mut ids = IdAllocator::<SymbolId>::new();
        let self_parameter = TypeParameterId::from_symbol(ids.allocate());
        let parameter = TypeParameterId::from_symbol(ids.allocate());
        let dynamic = FunctionId::from_symbol(ids.allocate());
        let concrete = FunctionId::from_symbol(ids.allocate());
        let override_id = FunctionId::from_symbol(ids.allocate());
        collector.declare(source.clone(), self_parameter);
        collector.define_requirement(
            &source,
            crate::solver::InterfaceRequirement {
                parameters: vec![parameter],
                bounds: vec![],
            },
        );
        collector.define_methods(&source, vec![(dynamic, true), (concrete, false)]);
        let span = Span::fake(FileId::fake("interfaces.cmps"), 0..1);
        let implementation = collector.register(
            span,
            InterfaceImplementation {
                target: DeclaredType::Bool,
                interface: DeclaredType::App(source.clone(), vec![DeclaredType::Int]),
                bounds: vec![],
            },
        );
        collector.record_override(implementation, "method".into(), override_id);

        let declarations = collector.finish();
        assert!(declarations.contains(&imported));
        assert!(declarations.contains(&source));
        assert_eq!(declarations.self_parameter(&source), Some(&self_parameter));
        assert_eq!(declarations.prelude(), &HashSet::from([imported]));
        let layout = &declarations.layouts()[&source];
        assert_eq!(layout.parameters, vec![parameter]);
        assert_eq!(layout.self_parameter, Some(self_parameter));
        assert_eq!(layout.methods, vec![dynamic, concrete]);
        assert_eq!(layout.dynamic_methods, vec![dynamic]);
        assert_eq!(declarations.implementations().len(), 2);
        assert_eq!(
            declarations.implementations()[implementation.index()].target,
            DeclaredType::Bool
        );
        assert_eq!(declarations.implementation_sources()[&span], implementation);
        assert_eq!(
            declarations.implementation_members()[&(implementation, "method".into())],
            override_id
        );
    }

    #[test]
    fn new_solvers_share_contracts_without_sharing_inference_or_evidence() {
        let imported = TypeName::new("Imported");
        let bounded = TypeName::new("Bounded");
        let mut collector = InterfaceCollector::new(&library_with_int_implementation(&imported));
        let mut ids = IdAllocator::<SymbolId>::new();
        let self_parameter = TypeParameterId::from_symbol(ids.allocate());
        let parameter = TypeParameterId::from_symbol(ids.allocate());
        collector.declare(bounded.clone(), self_parameter);
        collector.define_requirement(
            &bounded,
            crate::solver::InterfaceRequirement {
                parameters: vec![parameter],
                bounds: vec![(
                    DeclaredType::Param(parameter),
                    DeclaredType::App(imported.clone(), vec![]),
                    EvidenceMode::Concrete,
                )],
            },
        );
        let declarations = collector.finish();
        let expression = ExprId::new(1);
        let origin = crate::Origin::new(
            expression,
            Span::fake(FileId::fake("solvers.cmps"), 0..1),
            crate::OriginKind::Annotation,
        );

        let mut first = declarations.new_solver();
        let first_type = first.fresh(origin.clone());
        first.equal(&first_type, &crate::Ty::Int, origin.clone());
        first.record_expression(expression, first_type);
        first.assume_bound(
            crate::Ty::Str,
            crate::Ty::App(imported, vec![]),
            EvidenceMode::Concrete,
        );
        first.require_well_formed(&bounded, &[crate::Ty::Str], &origin);

        let mut second = declarations.new_solver();
        let second_type = second.fresh(origin.clone());
        second.equal(&second_type, &crate::Ty::Bool, origin.clone());
        second.record_expression(expression, second_type);
        second.require_well_formed(&bounded, &[crate::Ty::Int], &origin);

        let first_result = first.finish();
        let second_result = second.finish();
        assert!(first_result.is_valid());
        assert!(second_result.is_valid());
        assert_eq!(
            first_result.expression_types()[&expression],
            crate::Type::Int
        );
        assert_eq!(
            second_result.expression_types()[&expression],
            crate::Type::Bool
        );

        let mut third = declarations.new_solver();
        third.require_well_formed(&bounded, &[crate::Ty::Str], &origin);
        let third_result = third.finish();
        assert_eq!(third_result.diagnostics().len(), 1);
        assert!(third_result.expression_types().is_empty());
        assert!(declarations.new_solver().finish().is_valid());
    }
}
