//! Declaration-owned generic binder identities and positions.

use crate::{GenericBinder, GenericOwnerId};
use compose_typeinfo::{TypeParameterId, TypeParameterSlot};
use compose_utils::id::IdAllocator;
use std::collections::BTreeMap;

/// Assigns one owner per declaring group, independently of later uses.
#[derive(Default)]
pub(super) struct BinderDeclarations {
    owners: IdAllocator<GenericOwnerId>,
    declarations: BTreeMap<TypeParameterId, GenericBinder>,
}

impl BinderDeclarations {
    /// Records declaration order; inherited binders must already have an owner.
    pub(super) fn declare(&mut self, parameters: &[TypeParameterId]) {
        if parameters.is_empty() {
            return;
        }
        assert!(
            parameters
                .iter()
                .all(|id| !self.declarations.contains_key(id)),
            "generic binder already declared"
        );
        let unique: std::collections::BTreeSet<_> = parameters.iter().collect();
        assert_eq!(unique.len(), parameters.len(), "duplicate binder identity");
        let owner = self.owners.allocate();
        for (index, parameter) in parameters.iter().enumerate() {
            self.declarations.insert(
                *parameter,
                GenericBinder {
                    owner,
                    index: TypeParameterSlot::from_index(index),
                },
            );
        }
    }

    /// Imports a library declaring group without redeclaring shared type binders.
    pub(super) fn import(&mut self, parameters: &[TypeParameterId]) {
        let own: Vec<_> = parameters
            .iter()
            .copied()
            .filter(|id| !self.declarations.contains_key(id))
            .collect();
        self.declare(&own);
    }

    /// Transfers the immutable declaration catalog with its original owners.
    pub(super) fn finish(self) -> BTreeMap<TypeParameterId, GenericBinder> {
        self.declarations
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use compose_typeinfo::SymbolId;
    use compose_utils::id::IdAllocator;

    #[test]
    fn inherited_binders_keep_their_declaring_owner_and_position() {
        let mut ids = IdAllocator::<SymbolId>::new();
        let parent = TypeParameterId::from_symbol(ids.allocate());
        let child = TypeParameterId::from_symbol(ids.allocate());
        let mut declarations = BinderDeclarations::default();
        declarations.declare(&[parent]);
        declarations.import(&[parent, child]);
        let result = declarations.finish();
        assert_ne!(result[&parent].owner, result[&child].owner);
        assert_eq!(result[&parent].index, TypeParameterSlot::from_index(0));
        assert_eq!(result[&child].index, TypeParameterSlot::from_index(0));
    }
}
