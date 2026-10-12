//! Stable textual forms for reviews, fixtures, and diagnostics.

use crate::{BlockId, FieldSlot, HirFunctionId, MirFunctionId, NodeId, RegionId, hir, mir};
use std::fmt;

/// Returns a deterministic HIR view. The format is intended for humans and
/// golden tests, not cross-version interchange.
#[must_use]
pub const fn hir(program: &hir::Program) -> Hir<'_> {
    Hir(program)
}

/// Returns a deterministic MIR view. The format is intended for humans and
/// golden tests, not cross-version interchange.
#[must_use]
pub const fn mir(program: &mir::Program) -> Mir<'_> {
    Mir(program)
}

/// Display adapter for generic HIR.
pub struct Hir<'program>(&'program hir::Program);

impl fmt::Display for Hir<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(formatter, "hir {{")?;
        for (id, ty) in self.0.types.iter() {
            writeln!(formatter, "  type t{} = {ty:?}", id.index())?;
        }
        for (index, external) in self.0.externals.iter().enumerate() {
            writeln!(
                formatter,
                "  external e{index} {}: t{} {:?}",
                external.name,
                external.signature.index(),
                external.evidence_parameters
            )?;
        }
        for (index, implementation) in self.0.implementations.iter().enumerate() {
            writeln!(formatter, "  implementation i{index} {implementation:?}")?;
        }
        for (index, interface) in self.0.interfaces.iter().enumerate() {
            writeln!(formatter, "  interface d{index} {interface:?}")?;
        }
        for (index, binders) in self.0.binders.iter().enumerate() {
            writeln!(formatter, "  binders b{index} {binders:?}")?;
        }
        for (index, class) in self.0.classes.iter().enumerate() {
            writeln!(formatter, "  class c{index}: t{} {{", class.ty.index())?;
            for (slot, field) in class.fields.iter().enumerate() {
                let slot = FieldSlot::from_index(slot);
                writeln!(
                    formatter,
                    "    field {slot} {}: t{}",
                    field.name,
                    field.ty.index()
                )?;
            }
            writeln!(formatter, "  }}")?;
        }
        for (index, function) in self.0.functions.iter().enumerate() {
            let function_id = HirFunctionId::from_index(index);
            writeln!(
                formatter,
                "  fn f{function_id} {} -> t{} {{",
                function.name,
                function.result.index()
            )?;
            for (region_index, region) in function.regions.iter().enumerate() {
                let region_id = RegionId::from_index(region_index);
                writeln!(formatter, "    region r{region_id}:")?;
                for (node_index, node) in region.nodes.iter().enumerate() {
                    let node_id = NodeId::from_index(node_index);
                    writeln!(
                        formatter,
                        "      n{node_id}: t{} = {:?}",
                        node.ty.index(),
                        node.kind
                    )?;
                }
                writeln!(formatter, "      -> {:?}", region.terminator)?;
            }
            writeln!(formatter, "  }}")?;
        }
        write!(formatter, "}}")
    }
}

/// Display adapter for monomorphic MIR.
pub struct Mir<'program>(&'program mir::Program);

impl fmt::Display for Mir<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(formatter, "mir {{")?;
        for (id, ty) in self.0.types.iter() {
            writeln!(formatter, "  type t{} = {ty:?}", id.index())?;
        }
        for (index, function) in self.0.functions.iter().enumerate() {
            let function_id = MirFunctionId::from_index(index);
            writeln!(
                formatter,
                "  fn m{function_id} {} -> t{} {{",
                function.name,
                function.result.index()
            )?;
            let mut values = function.value_ids();
            for (block_index, block) in function.blocks.iter().enumerate() {
                let block_id = BlockId::from_index(block_index);
                writeln!(formatter, "    block b{block_id}:")?;
                for (value, operation) in values.by_ref().zip(&block.operations) {
                    writeln!(
                        formatter,
                        "      v{value}: t{} [{:?}] = {:?}",
                        operation.ty.index(),
                        operation.impact,
                        operation.kind
                    )?;
                }
                writeln!(formatter, "      -> {:?}", block.terminator)?;
            }
            writeln!(formatter, "  }}")?;
        }
        write!(formatter, "}}")
    }
}
