//! Role-specific identities owned by one IR program.

use serde::{Deserialize, Serialize};

macro_rules! dense_id {
    ($name:ident, $description:literal) => {
        compose_utils::define_dense_id! {
            #[doc = $description]
            #[derive(Serialize, Deserialize)]
            pub struct $name;
        }
    };
}

dense_id!(TypeId, "Identity of an interned semantic type.");
compose_utils::define_id! {
    /// Identity of a generic declaration that owns type binders.
    #[derive(Serialize, Deserialize)]
    pub struct BinderOwnerId;
}
dense_id!(
    BinderIndex,
    "Position of a type binder within its declaration."
);
compose_utils::define_id! {
    /// Identity of a nominal type declaration.
    #[derive(Serialize, Deserialize)]
    pub struct NominalDeclarationId;
}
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
compose_utils::define_dense_id! {
    /// Identity of a runtime-provided function declaration.
    #[derive(Serialize, Deserialize)]
    pub struct ExternalDeclarationId;
}
dense_id!(
    VtableSlot,
    "Position of a method within an interface vtable."
);
dense_id!(VtableId, "Identity of a concrete interface vtable.");
