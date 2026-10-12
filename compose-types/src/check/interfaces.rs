//! Interface declarations and implementation registration own their identity indexes.

use super::{DeclaredType, LibraryDeclarations};
use compose_syntax::{Span, SyntaxNode};
use compose_typeinfo::{
    FunctionId, ImplementationId, InterfaceImplementation, TypeName, TypeParameterId,
};
use std::collections::{BTreeMap, HashMap, HashSet};

/// One interface's declaration contract and lookup surface.
struct Interface {
    self_parameter: Option<TypeParameterId>,
    requirement: Option<crate::solver::InterfaceRequirement>,
    methods: Vec<(FunctionId, bool)>,
    /// Application binders, excluding the synthetic receiver binder.
    parameters: Vec<TypeParameterId>,
    library: bool,
}

/// Coherent templates with source routes and overrides tied to their allocated IDs.
struct Implementations {
    entries: Vec<InterfaceImplementation<DeclaredType>>,
    sources: BTreeMap<Span, ImplementationId>,
    members: BTreeMap<(ImplementationId, String), FunctionId>,
}

/// Interface contracts with mutations restricted to declaration collection.
pub(crate) struct InterfaceState {
    declarations: HashMap<TypeName, Interface>,
    implementations: Implementations,
    prototypes: BTreeMap<FunctionId, SyntaxNode>,
    /// Shared contracts available only after declaration collection completes.
    environment: Option<std::sync::Arc<crate::solver::InterfaceEnvironment>>,
}

impl InterfaceState {
    /// Imports validated library contracts into a source declaration session.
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
            },
            prototypes: BTreeMap::new(),
            environment: None,
        }
    }

    /// Reports whether an identity denotes an interface.
    pub(crate) fn contains(&self, name: &TypeName) -> bool {
        self.declarations.contains_key(name)
    }

    /// Reports whether a source interface owns this identity.
    pub(super) fn owns(&self, name: &TypeName) -> bool {
        self.declarations.get(name).is_some_and(|i| !i.library)
    }

    /// Returns the synthetic `Self` binder of an interface that declares one.
    pub(crate) fn self_parameter(&self, name: &TypeName) -> Option<&TypeParameterId> {
        self.declarations.get(name)?.self_parameter.as_ref()
    }

    /// Returns a source interface method's declaration syntax.
    pub(crate) fn prototype(&self, id: FunctionId) -> Option<&SyntaxNode> {
        self.prototypes.get(&id)
    }

    /// Iterates source-owned interface identities.
    pub(super) fn owned_identities(&self) -> impl Iterator<Item = &TypeName> {
        self.declarations
            .iter()
            .filter(|(_, i)| !i.library)
            .map(|(name, _)| name)
    }

    /// Returns library identities participating in implicit lexical lookup.
    pub(super) fn prelude(&self) -> HashSet<TypeName> {
        self.declarations
            .iter()
            .filter(|(_, i)| i.library)
            .map(|(name, _)| name.clone())
            .collect()
    }

    /// Returns coherent templates in stable implementation identity order.
    pub(crate) fn implementations(&self) -> &[InterfaceImplementation<DeclaredType>] {
        &self.implementations.entries
    }

    /// Returns source implementation routes without permitting identity replacement.
    pub(super) const fn implementation_sources(&self) -> &BTreeMap<Span, ImplementationId> {
        &self.implementations.sources
    }

    /// Returns the implementation declared at a source location.
    pub(super) fn implementation_at(&self, span: Span) -> Option<ImplementationId> {
        self.implementations.sources.get(&span).copied()
    }

    /// Installs declaration contracts in an isolated solver.
    pub(crate) fn configure(&self, solver: &mut crate::TypeResolver) {
        solver.set_interface_environment(
            self.environment
                .as_ref()
                .expect("declarations must be frozen before body checking")
                .clone(),
        );
    }

    /// Freezes contracts once so each body borrows the same immutable templates.
    pub(super) fn freeze(&mut self) {
        assert!(self.environment.is_none(), "declarations already frozen");
        let requirements = self
            .declarations
            .iter()
            .filter_map(|(name, i)| i.requirement.clone().map(|r| (name.clone(), r)))
            .collect();
        self.environment = Some(std::sync::Arc::new(
            crate::solver::InterfaceEnvironment::new(
                self.declarations.keys().cloned().collect(),
                self.implementations.entries.clone(),
                requirements,
            ),
        ));
    }

    /// Declares an interface and its synthetic binder together.
    pub(super) fn declare(&mut self, name: TypeName, self_parameter: TypeParameterId) {
        assert!(self.environment.is_none(), "declarations are frozen");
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

    /// Defines requirements for an already declared source interface.
    pub(super) fn define_requirement(
        &mut self,
        name: &TypeName,
        requirement: crate::solver::InterfaceRequirement,
    ) {
        assert!(self.environment.is_none(), "declarations are frozen");
        let declaration = self
            .declarations
            .get_mut(name)
            .expect("interface must be declared");
        declaration.parameters.clone_from(&requirement.parameters);
        declaration.requirement = Some(requirement);
    }

    /// Publishes a source interface's collected callable identities.
    pub(super) fn define_methods(&mut self, name: &TypeName, methods: Vec<(FunctionId, bool)>) {
        assert!(self.environment.is_none(), "declarations are frozen");
        self.declarations
            .get_mut(name)
            .expect("interface must be declared")
            .methods = methods;
    }

    /// Retains syntax for a collected interface callable.
    pub(super) fn record_prototype(&mut self, id: FunctionId, node: SyntaxNode) {
        assert!(self.environment.is_none(), "declarations are frozen");
        self.prototypes.insert(id, node);
    }

    /// Registers a source implementation and its source route together.
    pub(super) fn register(
        &mut self,
        span: Span,
        implementation: InterfaceImplementation<DeclaredType>,
    ) -> ImplementationId {
        assert!(self.environment.is_none(), "declarations are frozen");
        assert!(
            !self.implementations.sources.contains_key(&span),
            "implementation already registered"
        );
        let id = ImplementationId::from_index(self.implementations.entries.len());
        self.implementations.entries.push(implementation);
        self.implementations.sources.insert(span, id);
        id
    }

    /// Records a member override only for a registered implementation.
    pub(super) fn record_override(
        &mut self,
        id: ImplementationId,
        name: String,
        function: FunctionId,
    ) {
        assert!(self.environment.is_none(), "declarations are frozen");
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

    /// Transfers portable declaration indexes to the report owner.
    pub(super) fn finish(self) -> super::InterfaceOutput {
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
        super::InterfaceOutput {
            layouts,
            prelude,
            self_parameters,
            implementations: self.implementations.entries,
            sources: self.implementations.sources,
            members: self.implementations.members,
            environment: self
                .environment
                .expect("declarations must be frozen before completion"),
        }
    }
}
