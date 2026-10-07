//! Structural and type-reference verification for persistent IR.

use crate::{BlockId, NodeId, SourceId, TypeId, ValueId, hir, mir};
use std::fmt;

/// One verifier failure located within a textual IR path.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Error {
    /// Stable human-readable location such as `hir.fn[0].region[1]`.
    pub path: String,
    /// Violated invariant.
    pub message: String,
}

impl Error {
    fn new(path: impl Into<String>, message: impl Into<String>) -> Self {
        Self {
            path: path.into(),
            message: message.into(),
        }
    }
}

impl fmt::Display for Error {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}: {}", self.path, self.message)
    }
}

impl std::error::Error for Error {}

fn type_exists(types: &crate::TypeTable, ty: TypeId, path: &str) -> Result<(), Error> {
    types
        .get(ty)
        .map(|_| ())
        .ok_or_else(|| Error::new(path, format!("type {} is out of range", ty.index())))
}

fn source_exists(
    sources: &crate::source_map::SourceMap,
    source: Option<SourceId>,
    path: &str,
) -> Result<(), Error> {
    if let Some(source) = source
        && sources.get(source).is_none()
    {
        return Err(Error::new(
            path,
            format!("source {} is out of range", source.index()),
        ));
    }
    Ok(())
}

fn verify_types(types: &crate::TypeTable) -> Result<(), Error> {
    for (id, kind) in types.iter() {
        let path = format!("types[{}]", id.index());
        if types
            .iter()
            .take(id.index())
            .any(|(_, prior)| prior == kind)
        {
            return Err(Error::new(path, "duplicate type bypasses interning"));
        }
        match kind {
            crate::TypeKind::Nominal { arguments, .. } => {
                for argument in arguments {
                    type_exists(types, *argument, &path)?;
                }
            }
            crate::TypeKind::Function { parameters, result } => {
                for parameter in parameters {
                    type_exists(types, parameter.ty, &path)?;
                }
                type_exists(types, *result, &path)?;
            }
            crate::TypeKind::Unit
            | crate::TypeKind::Never
            | crate::TypeKind::Bool
            | crate::TypeKind::Int
            | crate::TypeKind::String
            | crate::TypeKind::Parameter { .. } => {}
        }
    }
    Ok(())
}

/// Verifies every HIR identity, operand ordering, type reference, and source map.
pub fn verify_hir(program: &hir::Program) -> Result<(), Error> {
    verify_types(&program.types)?;
    for (function_index, function) in program.functions.iter().enumerate() {
        let path = format!("hir.fn[{function_index}]");
        type_exists(&program.types, function.result, &path)?;
        source_exists(&program.sources, function.source, &path)?;
        if function.entry.index() >= function.regions.len() {
            return Err(Error::new(path, "entry region is out of range"));
        }
        for parameter in &function.parameters {
            if parameter.index() >= function.locals.len() {
                return Err(Error::new(&path, "parameter local is out of range"));
            }
        }
        for (local_index, local) in function.locals.iter().enumerate() {
            let local_path = format!("{path}.local[{local_index}]");
            type_exists(&program.types, local.ty, &local_path)?;
            source_exists(&program.sources, local.source, &local_path)?;
        }
        for parameter in &function.type_parameters {
            if !matches!(
                program.types.get(*parameter),
                Some(crate::TypeKind::Parameter { .. })
            ) {
                return Err(Error::new(&path, "generic binder is not a parameter type"));
            }
        }
        for (region_index, region) in function.regions.iter().enumerate() {
            let region_path = format!("{path}.region[{region_index}]");
            source_exists(&program.sources, region.source, &region_path)?;
            for (node_index, node) in region.nodes.iter().enumerate() {
                let node_path = format!("{region_path}.node[{node_index}]");
                type_exists(&program.types, node.ty, &node_path)?;
                source_exists(&program.sources, node.source, &node_path)?;
                verify_hir_node(program, function, node, node_index, &node_path)?;
            }
            verify_hir_terminator(&region.terminator, region.nodes.len(), &region_path)?;
        }
    }
    Ok(())
}

fn prior_node(id: NodeId, node_index: usize, path: &str) -> Result<(), Error> {
    if id.index() >= node_index {
        Err(Error::new(path, "operand does not name a prior node"))
    } else {
        Ok(())
    }
}

fn verify_hir_node(
    program: &hir::Program,
    function: &hir::Function,
    node: &hir::Node,
    node_index: usize,
    path: &str,
) -> Result<(), Error> {
    let verify_place = |place: &hir::Place| -> Result<(), Error> {
        match place {
            hir::Place::Local(local) if local.index() >= function.locals.len() => {
                Err(Error::new(path, "local place is out of range"))
            }
            hir::Place::Field { receiver, ty, .. } => {
                prior_node(*receiver, node_index, path)?;
                type_exists(&program.types, *ty, path)
            }
            hir::Place::Local(_) => Ok(()),
        }
    };
    match &node.kind {
        hir::NodeKind::Load(place) => verify_place(place)?,
        hir::NodeKind::Initialize { local, value } => {
            if local.index() >= function.locals.len() {
                return Err(Error::new(path, "initialized local is out of range"));
            }
            prior_node(*value, node_index, path)?;
        }
        hir::NodeKind::Store { place, value } => {
            verify_place(place)?;
            if let hir::Place::Local(local) = place
                && !function.locals[local.index()].mutable
            {
                return Err(Error::new(path, "store targets an immutable local"));
            }
            prior_node(*value, node_index, path)?;
        }
        hir::NodeKind::Call {
            target,
            arguments,
            evidence,
        } => {
            if let hir::CallTarget::Function(function) = target
                && function.index() >= program.functions.len()
            {
                return Err(Error::new(path, "call target is out of range"));
            }
            if let hir::CallTarget::Vtable { interface, .. } = target {
                type_exists(&program.types, *interface, path)?;
            }
            for argument in arguments {
                prior_node(*argument, node_index, path)?;
            }
            for plan in evidence {
                verify_evidence(&program.types, plan, node_index, path)?;
            }
        }
        hir::NodeKind::If {
            condition,
            then_region,
            else_region,
        } => {
            prior_node(*condition, node_index, path)?;
            for region in [then_region, else_region] {
                if region.index() >= function.regions.len() {
                    return Err(Error::new(path, "branch region is out of range"));
                }
            }
        }
        hir::NodeKind::Loop { body } if body.index() >= function.regions.len() => {
            return Err(Error::new(path, "loop region is out of range"));
        }
        hir::NodeKind::Closure { function, captures } => {
            if function.index() >= program.functions.len() {
                return Err(Error::new(path, "closure function is out of range"));
            }
            for capture in captures {
                prior_node(*capture, node_index, path)?;
            }
        }
        hir::NodeKind::Unit
        | hir::NodeKind::Bool(_)
        | hir::NodeKind::Int(_)
        | hir::NodeKind::String(_)
        | hir::NodeKind::Loop { .. } => {}
    }
    Ok(())
}

fn verify_evidence(
    types: &crate::TypeTable,
    plan: &hir::EvidencePlan,
    node_index: usize,
    path: &str,
) -> Result<(), Error> {
    match plan {
        hir::EvidencePlan::Static { arguments, .. } => {
            for argument in arguments {
                verify_evidence(types, argument, node_index, path)?;
            }
        }
        hir::EvidencePlan::Dynamic { interface, value } => {
            type_exists(types, *interface, path)?;
            prior_node(*value, node_index, path)?;
        }
    }
    Ok(())
}

fn verify_hir_terminator(
    terminator: &hir::Terminator,
    node_count: usize,
    path: &str,
) -> Result<(), Error> {
    let verify = |value: NodeId| {
        if value.index() < node_count {
            Ok(())
        } else {
            Err(Error::new(path, "terminator value is out of range"))
        }
    };
    match terminator {
        hir::Terminator::Yield(value) => verify(*value),
        hir::Terminator::Return(Some(value)) | hir::Terminator::Break(Some(value)) => {
            verify(*value)
        }
        hir::Terminator::Return(None)
        | hir::Terminator::Break(None)
        | hir::Terminator::Continue
        | hir::Terminator::Unreachable => Ok(()),
    }
}

/// Verifies every MIR identity, operand ordering, type reference, and source map.
pub fn verify_mir(program: &mir::Program) -> Result<(), Error> {
    verify_types(&program.types)?;
    for (function_index, function) in program.functions.iter().enumerate() {
        let path = format!("mir.fn[{function_index}]");
        let total_values = function
            .blocks
            .iter()
            .map(|block| block.operations.len())
            .sum::<usize>();
        type_exists(&program.types, function.result, &path)?;
        source_exists(&program.sources, function.source, &path)?;
        if function.entry.index() >= function.blocks.len() {
            return Err(Error::new(&path, "entry block is out of range"));
        }
        for parameter in &function.parameters {
            if parameter.index() >= function.places.len() {
                return Err(Error::new(&path, "parameter place is out of range"));
            }
        }
        for (place_index, place) in function.places.iter().enumerate() {
            let place_path = format!("{path}.place[{place_index}]");
            type_exists(&program.types, place.ty, &place_path)?;
            if let mir::PlaceKind::Field { receiver, .. } = place.kind
                && receiver.index() >= total_values
            {
                return Err(Error::new(place_path, "field receiver is out of range"));
            }
        }
        let mut value_index = 0;
        for (block_index, block) in function.blocks.iter().enumerate() {
            let block_path = format!("{path}.block[{block_index}]");
            let block_start = value_index;
            source_exists(&program.sources, block.source, &block_path)?;
            for operation in &block.operations {
                type_exists(&program.types, operation.ty, &block_path)?;
                source_exists(&program.sources, operation.source, &block_path)?;
                verify_mir_operation(
                    program,
                    function,
                    operation,
                    block_start,
                    value_index,
                    &block_path,
                )?;
                value_index += 1;
            }
            verify_mir_terminator(
                function,
                &block.terminator,
                block_start,
                value_index,
                &block_path,
            )?;
        }
    }
    for (index, table) in program.vtables.iter().enumerate() {
        let path = format!("mir.vtable[{index}]");
        type_exists(&program.types, table.interface, &path)?;
        type_exists(&program.types, table.payload, &path)?;
        source_exists(&program.sources, table.source, &path)?;
        if table
            .methods
            .iter()
            .any(|method| method.index() >= program.functions.len())
        {
            return Err(Error::new(path, "vtable method is out of range"));
        }
    }
    Ok(())
}

fn prior_value(
    value: ValueId,
    block_start: usize,
    current: usize,
    path: &str,
) -> Result<(), Error> {
    if (block_start..current).contains(&value.index()) {
        Ok(())
    } else {
        Err(Error::new(
            path,
            "operand does not name a prior value in this block",
        ))
    }
}

fn verify_mir_operation(
    program: &mir::Program,
    function: &mir::Function,
    operation: &mir::Operation,
    block_start: usize,
    current: usize,
    path: &str,
) -> Result<(), Error> {
    let required_impact = match &operation.kind {
        mir::OperationKind::Unit
        | mir::OperationKind::Bool(_)
        | mir::OperationKind::Int(_)
        | mir::OperationKind::String(_) => mir::Impact::Pure,
        mir::OperationKind::Load(_) => mir::Impact::Read,
        mir::OperationKind::Initialize { .. } | mir::OperationKind::Store { .. } => {
            mir::Impact::Write
        }
        mir::OperationKind::AllocateClass { .. } | mir::OperationKind::Closure { .. } => {
            mir::Impact::Allocation
        }
        mir::OperationKind::Call {
            target: mir::CallTarget::External(_),
            ..
        } => mir::Impact::External,
        mir::OperationKind::Call { .. } => mir::Impact::Failing,
    };
    if operation.impact != required_impact {
        return Err(Error::new(
            path,
            format!(
                "operation impact is {:?}, expected {required_impact:?}",
                operation.impact
            ),
        ));
    }
    let values: &[ValueId] = match &operation.kind {
        mir::OperationKind::Initialize { value, .. } | mir::OperationKind::Store { value, .. } => {
            std::slice::from_ref(value)
        }
        mir::OperationKind::AllocateClass { fields, .. }
        | mir::OperationKind::Call {
            arguments: fields, ..
        }
        | mir::OperationKind::Closure {
            captures: fields, ..
        } => fields,
        mir::OperationKind::Unit
        | mir::OperationKind::Bool(_)
        | mir::OperationKind::Int(_)
        | mir::OperationKind::String(_)
        | mir::OperationKind::Load(_) => &[],
    };
    for value in values {
        prior_value(*value, block_start, current, path)?;
    }
    match &operation.kind {
        mir::OperationKind::Load(place)
        | mir::OperationKind::Initialize { place, .. }
        | mir::OperationKind::Store { place, .. } => {
            let Some(place) = function.places.get(place.index()) else {
                return Err(Error::new(path, "place is out of range"));
            };
            if let mir::PlaceKind::Field { receiver, .. } = place.kind {
                prior_value(receiver, block_start, current, path)?;
            }
            if matches!(&operation.kind, mir::OperationKind::Store { .. }) && !place.mutable {
                return Err(Error::new(path, "store targets an immutable place"));
            }
            Ok(())
        }
        mir::OperationKind::AllocateClass { ty, .. } => type_exists(&program.types, *ty, path),
        mir::OperationKind::Call { target, .. } => match target {
            mir::CallTarget::Direct(function) if function.index() >= program.functions.len() => {
                Err(Error::new(path, "direct call target is out of range"))
            }
            mir::CallTarget::Vtable { table, .. } if table.index() >= program.vtables.len() => {
                Err(Error::new(path, "vtable call target is out of range"))
            }
            _ => Ok(()),
        },
        mir::OperationKind::Closure { function, .. }
            if function.index() >= program.functions.len() =>
        {
            Err(Error::new(path, "closure function is out of range"))
        }
        _ => Ok(()),
    }
}

fn verify_mir_terminator(
    function: &mir::Function,
    terminator: &mir::Terminator,
    block_start: usize,
    value_count: usize,
    path: &str,
) -> Result<(), Error> {
    let block = |block: BlockId| {
        if block.index() < function.blocks.len() {
            Ok(())
        } else {
            Err(Error::new(path, "successor block is out of range"))
        }
    };
    match terminator {
        mir::Terminator::Goto(target) => block(*target),
        mir::Terminator::Branch {
            condition,
            then_block,
            else_block,
        } => {
            prior_value(*condition, block_start, value_count, path)?;
            block(*then_block)?;
            block(*else_block)
        }
        mir::Terminator::Return(Some(value)) => prior_value(*value, block_start, value_count, path),
        mir::Terminator::Return(None) | mir::Terminator::Unreachable => Ok(()),
    }
}
