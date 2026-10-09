//! Role-specific identities owned by one IR program.

use serde::{Deserialize, Serialize};
use std::num::NonZeroU64;

macro_rules! dense_id {
    ($name:ident, $description:literal) => {
        compose_utils::define_dense_id! {
            #[doc = $description]
            #[derive(Serialize, Deserialize)]
            pub struct $name;
        }
    };
}

macro_rules! allocated_id {
    ($name:ident, $description:literal) => {
        #[doc = $description]
        #[derive(
            Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
        )]
        pub struct $name(NonZeroU64);

        impl From<NonZeroU64> for $name {
            fn from(value: NonZeroU64) -> Self {
                Self(value)
            }
        }
    };
}

dense_id!(TypeId, "Identity of an interned semantic type.");
allocated_id!(
    BinderOwnerId,
    "Identity of a generic declaration that owns type binders."
);
dense_id!(
    BinderIndex,
    "Position of a type binder within its declaration."
);
allocated_id!(
    NominalDeclarationId,
    "Identity of a nominal type declaration."
);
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
    "Identity of a value-producing HIR node within one region."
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
allocated_id!(
    ExternalDeclarationId,
    "Identity of a runtime-provided function declaration."
);
dense_id!(
    ImplementationId,
    "Identity of a coherent interface implementation."
);
dense_id!(FieldSlot, "Position of a field within its class layout.");
dense_id!(
    EvidenceParameterSlot,
    "Position of an evidence parameter within its generic declaration."
);
dense_id!(
    VtableSlot,
    "Position of a method within an interface vtable."
);
dense_id!(VtableId, "Identity of a concrete interface vtable.");
