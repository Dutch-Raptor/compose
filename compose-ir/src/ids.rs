//! Dense identities owned by one IR program.

use serde::{Deserialize, Serialize};

macro_rules! dense_id {
    ($name:ident, $description:literal) => {
        #[doc = $description]
        #[derive(
            Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
        )]
        pub struct $name(u32);

        impl $name {
            /// Creates an identity from its zero-based table index.
            ///
            /// Returns `None` when the index cannot be represented by this IR.
            #[must_use]
            pub fn from_index(index: usize) -> Option<Self> {
                u32::try_from(index).ok().map(Self)
            }

            /// Returns the zero-based index into the identity's owning table.
            #[must_use]
            pub const fn index(self) -> usize {
                self.0 as usize
            }
        }
    };
}

dense_id!(TypeId, "Identity of an interned semantic type.");
dense_id!(
    SourceId,
    "Identity of source provenance attached to an IR item."
);
dense_id!(HirFunctionId, "Identity of a generic HIR function.");
dense_id!(
    RegionId,
    "Identity of a structured HIR region within one function."
);
dense_id!(
    NodeId,
    "Identity of a value-producing HIR node within one function."
);
dense_id!(LocalId, "Identity of a local place within one function.");
dense_id!(
    MirFunctionId,
    "Identity of a monomorphic MIR function instance."
);
dense_id!(
    BlockId,
    "Identity of a MIR basic block within one function."
);
dense_id!(
    ValueId,
    "Identity of a computed MIR value within one function."
);
dense_id!(PlaceId, "Identity of a MIR place within one function.");
dense_id!(
    ExternalInstanceId,
    "Identity of a linked injected function instance."
);
dense_id!(VtableId, "Identity of a concrete interface vtable.");
