//! Declaration registration keeps callable, member, and field indexes consistent.

use super::{
    DeclaredSignature, DeclaredType, LibraryDeclarations, Member, SourceClass, SourceField,
};
use compose_resolve::SymbolId;
use compose_typeinfo::{FieldId, FunctionId, TypeName};
use std::collections::BTreeMap;

/// A callable and the member contract, if any, that selects it.
struct Callable {
    signature: DeclaredSignature,
    owner: Option<DeclaredType>,
    member: Option<Member>,
    public: bool,
}

/// Portable declarations with registration restricted to declaration collection.
///
/// Bodies can query these declarations but cannot alter signatures or layouts.
pub(crate) struct DeclarationState {
    /// Type symbols and their annotation templates, including library aliases.
    types: BTreeMap<SymbolId, DeclaredType>,
    /// Source classes, whose fields are installed together with the field index.
    classes: BTreeMap<SymbolId, SourceClass>,
    /// Each callable owns its signature, visibility, and member metadata.
    callables: BTreeMap<FunctionId, Callable>,
    /// Field metadata indexed independently of the owning class's ordered layout.
    fields: BTreeMap<FieldId, SourceField>,
    /// Library identity used by vector literals and iteration.
    vector: Option<TypeName>,
    /// Declaring owners are recorded before signatures inherit their parameters.
    binders: super::binders::BinderDeclarations,
    /// Interface associated types and the binder bounds that select shorthand projections.
    associated: super::associated::AssociatedTypes,
}

impl DeclarationState {
    /// Imports portable library declarations without retaining mutable library state.
    pub(super) fn new(library: &LibraryDeclarations) -> Self {
        let callables = library
            .signatures
            .iter()
            .map(|(id, signature)| {
                let member = library
                    .members
                    .iter()
                    .find(|member| member.symbol == *id)
                    .cloned();
                (
                    *id,
                    Callable {
                        signature: signature.clone(),
                        owner: member.as_ref().map(|m| m.owner.clone()),
                        member,
                        public: true,
                    },
                )
            })
            .collect();
        let mut binders = super::binders::BinderDeclarations::default();
        for group in &library.binder_groups {
            binders.import(group);
        }
        Self {
            types: library.types.clone(),
            classes: BTreeMap::new(),
            callables,
            fields: BTreeMap::new(),
            vector: library.vector.clone(),
            binders,
            associated: super::associated::AssociatedTypes::default(),
        }
    }

    /// Returns annotation templates without permitting replacement.
    pub(crate) const fn types(&self) -> &BTreeMap<SymbolId, DeclaredType> {
        &self.types
    }

    /// Returns a source class's complete current declaration.
    pub(crate) fn class(&self, symbol: SymbolId) -> Option<&SourceClass> {
        self.classes.get(&symbol)
    }

    /// Iterates source classes in declaration-identity order.
    pub(crate) fn classes(&self) -> impl Iterator<Item = &SourceClass> {
        self.classes.values()
    }

    /// Returns a callable's portable signature.
    pub(crate) fn signature(&self, id: FunctionId) -> Option<&DeclaredSignature> {
        self.callables.get(&id).map(|c| &c.signature)
    }

    /// Iterates callable identities and signatures in identity order.
    pub(crate) fn signatures(&self) -> impl Iterator<Item = (FunctionId, &DeclaredSignature)> {
        self.callables.iter().map(|(id, c)| (*id, &c.signature))
    }

    /// Iterates registered receiver and associated members.
    pub(crate) fn members(&self) -> impl Iterator<Item = &Member> {
        self.callables.values().filter_map(|c| c.member.as_ref())
    }

    /// Returns the declared receiver type of a method.
    pub(crate) fn method_owner(&self, id: FunctionId) -> Option<&DeclaredType> {
        self.callables.get(&id)?.owner.as_ref()
    }

    /// Reports the effective visibility of a registered field or method.
    pub(crate) fn member_public(&self, id: SymbolId) -> Option<bool> {
        self.callables
            .get(&FunctionId::from_symbol(id))
            .map(|c| c.public)
            .or_else(|| self.fields.get(&FieldId::from_symbol(id)).map(|f| f.public))
    }

    /// Returns the library's vector identity, if declared.
    pub(crate) const fn vector(&self) -> Option<&TypeName> {
        self.vector.as_ref()
    }

    /// Returns associated declarations and binder bounds without permitting replacement.
    pub(crate) const fn associated(&self) -> &super::associated::AssociatedTypes {
        &self.associated
    }

    /// Returns associated declarations for registration during collection.
    pub(super) const fn associated_mut(&mut self) -> &mut super::associated::AssociatedTypes {
        &mut self.associated
    }

    /// Rewrites every callable signature and field type, keeping both field indexes equal.
    ///
    /// Collection uses this to normalize projections once all implementations are known.
    pub(super) fn rewrite_types(&mut self, mut rewrite: impl FnMut(&DeclaredType) -> DeclaredType) {
        for callable in self.callables.values_mut() {
            let signature = &mut callable.signature;
            for parameter in &mut signature.parameters {
                parameter.ty = rewrite(&parameter.ty);
            }
            signature.result = rewrite(&signature.result);
            for (subject, interface, _) in &mut signature.bounds {
                *subject = rewrite(subject);
                *interface = rewrite(interface);
            }
            for binding in &mut signature.bindings {
                binding.projection = binding.projection.map(&mut rewrite);
                binding.ty = rewrite(&binding.ty);
            }
        }
        for class in self.classes.values_mut() {
            for field in &mut class.fields {
                field.ty = rewrite(&field.ty);
                if let Some(indexed) = self.fields.get_mut(&field.symbol) {
                    indexed.ty = field.ty.clone();
                }
            }
        }
    }

    /// Records only a declaration's own binders; inherited binders keep their owners.
    pub(super) fn declare_binders(&mut self, parameters: &[compose_typeinfo::TypeParameterId]) {
        self.binders.declare(parameters);
    }

    /// Registers a type template before its members are defined.
    pub(super) fn declare_type(&mut self, symbol: SymbolId, ty: DeclaredType) {
        assert!(!self.types.contains_key(&symbol), "type already declared");
        self.types.insert(symbol, ty);
    }

    /// Registers a class and its annotation template together.
    pub(super) fn declare_class(&mut self, symbol: SymbolId, class: SourceClass) {
        assert!(
            class.fields.is_empty(),
            "fields must be installed through class definition"
        );
        assert_eq!(
            class.ty,
            DeclaredType::App(
                class.identity.clone(),
                class
                    .parameters
                    .iter()
                    .copied()
                    .map(DeclaredType::Param)
                    .collect()
            ),
            "class template must match its declared binders"
        );
        assert!(
            !self.classes.contains_key(&symbol),
            "class already declared"
        );
        self.types.insert(symbol, class.ty.clone());
        self.classes.insert(symbol, class);
    }

    /// Installs a class layout and its field metadata atomically.
    pub(super) fn define_fields(&mut self, symbol: SymbolId, fields: Vec<SourceField>) {
        let class = self
            .classes
            .get_mut(&symbol)
            .expect("class must be declared before definition");
        let identities: std::collections::BTreeSet<_> =
            fields.iter().map(|field| field.symbol).collect();
        assert_eq!(
            identities.len(),
            fields.len(),
            "field identity appears twice in a layout"
        );
        assert!(
            fields
                .iter()
                .all(|field| !self.fields.contains_key(&field.symbol)
                    || class
                        .fields
                        .iter()
                        .any(|existing| existing.symbol == field.symbol)),
            "field already belongs to another class"
        );
        for field in &class.fields {
            self.fields.remove(&field.symbol);
        }
        for field in &fields {
            self.fields.insert(field.symbol, field.clone());
        }
        class.fields = fields;
    }

    /// Registers a free callable with no receiver-member contract.
    pub(super) fn declare_function(&mut self, id: FunctionId, signature: DeclaredSignature) {
        assert!(
            !self.callables.contains_key(&id),
            "callable already declared"
        );
        self.callables.insert(
            id,
            Callable {
                signature,
                owner: None,
                member: None,
                public: true,
            },
        );
    }

    /// Registers all metadata for a method in one operation.
    pub(super) fn declare_method(
        &mut self,
        id: FunctionId,
        signature: DeclaredSignature,
        owner: DeclaredType,
        public: bool,
        member: Option<Member>,
    ) {
        assert!(
            !self.callables.contains_key(&id),
            "callable already declared"
        );
        assert!(
            member.as_ref().is_none_or(|member| member.symbol == id),
            "member must select its own callable"
        );
        assert!(
            member.as_ref().is_none_or(|member| member.owner == owner),
            "member lookup owner must match the method declaration"
        );
        self.callables.insert(
            id,
            Callable {
                signature,
                owner: Some(owner),
                member,
                public,
            },
        );
    }

    /// Extends a collected method's declaration bounds without exposing its signature mutably.
    pub(super) fn extend_bounds(
        &mut self,
        id: FunctionId,
        bounds: impl IntoIterator<Item = crate::solver::DeclaredBound>,
    ) {
        self.callables
            .get_mut(&id)
            .expect("method must be declared")
            .signature
            .bounds
            .extend(bounds);
    }

    /// Publishes an interface method's lookup contract while retaining its signature.
    pub(super) fn define_interface_member(&mut self, member: Member) {
        let callable = self
            .callables
            .get_mut(&member.symbol)
            .expect("interface method must be declared");
        callable.public = true;
        callable.member = Some(member);
    }

    /// Transfers finalized declaration indexes to the report owner.
    pub(super) fn finish(self) -> super::DeclarationOutput {
        let members = self
            .callables
            .values()
            .filter_map(|c| c.member.clone())
            .collect();
        let signatures = self
            .callables
            .into_iter()
            .map(|(id, c)| (id, c.signature))
            .collect();
        let member_types = self.fields.into_iter().map(|(id, f)| (id, f.ty)).collect();
        let class_layouts = self
            .classes
            .values()
            .map(super::ClassLayout::from_source)
            .collect();
        super::DeclarationOutput {
            types: self.types,
            members,
            signatures,
            member_types,
            class_layouts,
            binders: self.binders.finish(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use compose_utils::id::IdAllocator;

    /// Starts declaration collection without library-provided identities.
    fn declarations() -> DeclarationState {
        DeclarationState::new(&LibraryDeclarations {
            binder_groups: Vec::new(),
            types: BTreeMap::new(),
            signatures: BTreeMap::new(),
            members: Vec::new(),
            interface_self: std::collections::HashMap::new(),
            interfaces: std::collections::HashSet::new(),
            implementations: Vec::new(),
            vector: None,
        })
    }

    /// Creates a nongeneric class awaiting its field definition.
    fn class(name: &str) -> SourceClass {
        let identity = TypeName::new(name);
        SourceClass {
            ty: DeclaredType::App(identity.clone(), Vec::new()),
            identity,
            parameters: Vec::new(),
            fields: Vec::new(),
        }
    }

    #[test]
    fn rejected_field_transfer_preserves_layouts_and_field_index() {
        let mut ids = IdAllocator::<SymbolId>::new();
        let first = ids.allocate();
        let second = ids.allocate();
        let original = SourceField {
            symbol: FieldId::from_symbol(ids.allocate()),
            name: "original".into(),
            ty: DeclaredType::Int,
            public: true,
        };
        let retained = SourceField {
            symbol: FieldId::from_symbol(ids.allocate()),
            name: "retained".into(),
            ty: DeclaredType::Bool,
            public: false,
        };
        let mut state = declarations();
        state.declare_class(first, class("First"));
        state.declare_class(second, class("Second"));
        state.define_fields(first, vec![original.clone()]);
        state.define_fields(second, vec![retained.clone()]);
        let rejected = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            state.define_fields(second, vec![original.clone()]);
        }));
        assert!(rejected.is_err());
        assert_eq!(
            state.class(first).expect("first class").fields[0].symbol,
            original.symbol
        );
        assert_eq!(
            state.class(second).expect("second class").fields[0].symbol,
            retained.symbol
        );
        assert_eq!(state.member_public(retained.symbol.symbol()), Some(false));
        let output = state.finish();
        assert_eq!(output.member_types.len(), 2);
        assert_eq!(output.member_types[&original.symbol], DeclaredType::Int);
        assert_eq!(output.member_types[&retained.symbol], DeclaredType::Bool);
    }

    #[test]
    fn rejected_duplicate_fields_preserve_the_existing_definition() {
        let mut ids = IdAllocator::<SymbolId>::new();
        let owner = ids.allocate();
        let field = SourceField {
            symbol: FieldId::from_symbol(ids.allocate()),
            name: "value".into(),
            ty: DeclaredType::Int,
            public: true,
        };
        let mut state = declarations();
        state.declare_class(owner, class("Holder"));
        state.define_fields(owner, vec![field.clone()]);
        let mut replacement = field.clone();
        replacement.ty = DeclaredType::Bool;
        let rejected = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            state.define_fields(owner, vec![replacement.clone(), replacement]);
        }));
        assert!(rejected.is_err());
        let output = state.finish();
        assert_eq!(output.member_types.len(), 1);
        assert_eq!(output.member_types[&field.symbol], DeclaredType::Int);
        assert_eq!(output.class_layouts[0].fields.len(), 1);
        assert_eq!(output.class_layouts[0].fields[0].ty, DeclaredType::Int);
    }
}
