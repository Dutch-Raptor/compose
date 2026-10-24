//! Expression selections reject contradictory registrations for the same use.

use compose_resolve::{ExprId, SymbolId};
use compose_typeinfo::TypeName;
use std::collections::BTreeMap;

/// Member and operator decisions accumulated across independent bodies.
#[derive(Default)]
pub(crate) struct ExpressionState {
    members: BTreeMap<ExprId, SymbolId>,
    operators: BTreeMap<ExprId, TypeName>,
}

impl ExpressionState {
    /// Records one member choice; repeated registrations must agree.
    pub(crate) fn select_member(&mut self, expression: ExprId, symbol: SymbolId) {
        match self.members.entry(expression) {
            std::collections::btree_map::Entry::Occupied(entry) => {
                assert_eq!(*entry.get(), symbol, "contradictory member selections");
            }
            std::collections::btree_map::Entry::Vacant(entry) => {
                entry.insert(symbol);
            }
        }
    }

    /// Records an operator's selected interface; repeated registrations must agree.
    pub(crate) fn select_operator(&mut self, expression: ExprId, interface: TypeName) {
        match self.operators.entry(expression) {
            std::collections::btree_map::Entry::Occupied(entry) => {
                assert_eq!(*entry.get(), interface, "contradictory operator selections");
            }
            std::collections::btree_map::Entry::Vacant(entry) => {
                entry.insert(interface);
            }
        }
    }

    /// Transfers selections while deriving method dispatch from declaration contracts.
    pub(super) fn finish(
        self,
        declarations: &super::DeclarationState,
        interfaces: &super::InterfaceDeclarations,
        bodies: BTreeMap<ExprId, crate::TypingResult>,
    ) -> super::FileExpressions {
        let mut interface_dispatch: BTreeMap<_, _> = self
            .members
            .iter()
            .filter_map(|(expression, symbol)| {
                let member = declarations
                    .members()
                    .find(|m| m.symbol.symbol() == *symbol)?;
                let crate::DeclaredType::App(interface, _) = &member.owner else {
                    return None;
                };
                interfaces
                    .contains(interface)
                    .then(|| (*expression, interface.clone()))
            })
            .collect();
        interface_dispatch.extend(self.operators);
        super::FileExpressions::new(interface_dispatch, self.members, bodies)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn contradictory_selection_does_not_replace_the_first_choice() {
        let expression = ExprId::new(1);
        let mut ids = compose_utils::id::IdAllocator::<SymbolId>::new();
        let first = ids.allocate();
        let second = ids.allocate();
        let mut state = ExpressionState::default();
        state.select_member(expression, first);
        state.select_member(expression, first);
        let rejected = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            state.select_member(expression, second);
        }));
        assert!(rejected.is_err());
        assert_eq!(state.members.get(&expression), Some(&first));
    }
}
