//! Stable textual forms for reviews, fixtures, and diagnostics.

use crate::{hir, mir};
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
        for (index, class) in self.0.classes.iter().enumerate() {
            writeln!(formatter, "  class c{index}: t{} {{", class.ty.index())?;
            for (slot, field) in class.fields.iter().enumerate() {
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
            writeln!(
                formatter,
                "  fn f{index} {} -> t{} {{",
                function.name,
                function.result.index()
            )?;
            for (region_index, region) in function.regions.iter().enumerate() {
                writeln!(formatter, "    region r{region_index}:")?;
                for (node_index, node) in region.nodes.iter().enumerate() {
                    writeln!(
                        formatter,
                        "      n{node_index}: t{} = {:?}",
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
            writeln!(
                formatter,
                "  fn m{index} {} -> t{} {{",
                function.name,
                function.result.index()
            )?;
            let mut value = 0;
            for (block_index, block) in function.blocks.iter().enumerate() {
                writeln!(formatter, "    block b{block_index}:")?;
                for operation in &block.operations {
                    writeln!(
                        formatter,
                        "      v{value}: t{} [{:?}] = {:?}",
                        operation.ty.index(),
                        operation.impact,
                        operation.kind
                    )?;
                    value += 1;
                }
                writeln!(formatter, "      -> {:?}", block.terminator)?;
            }
            writeln!(formatter, "  }}")?;
        }
        write!(formatter, "}}")
    }
}
