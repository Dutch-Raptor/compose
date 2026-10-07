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

fn require_type(actual: TypeId, expected: TypeId, path: &str, subject: &str) -> Result<(), Error> {
    if actual == expected {
        Ok(())
    } else {
        Err(Error::new(
            path,
            format!(
                "{subject} has type {}, expected {}",
                actual.index(),
                expected.index()
            ),
        ))
    }
}

fn require_kind(
    types: &crate::TypeTable,
    actual: TypeId,
    expected: &crate::TypeKind,
    path: &str,
    subject: &str,
) -> Result<(), Error> {
    if types.get(actual) == Some(expected) {
        Ok(())
    } else {
        Err(Error::new(
            path,
            format!("{subject} does not have type {expected:?}"),
        ))
    }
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

fn verify_sources(sources: &crate::source_map::SourceMap) -> Result<(), Error> {
    for (id, origin) in sources.iter() {
        if let Some(range) = &origin.range
            && range.start > range.end
        {
            return Err(Error::new(
                format!("sources[{}]", id.index()),
                "source range starts after it ends",
            ));
        }
    }
    Ok(())
}

/// Verifies every HIR identity, operand ordering, type reference, and source map.
pub fn verify_hir(program: &hir::Program) -> Result<(), Error> {
    verify_types(&program.types)?;
    verify_sources(&program.sources)?;
    for (function_index, function) in program.functions.iter().enumerate() {
        let path = format!("hir.fn[{function_index}]");
        type_exists(&program.types, function.result, &path)?;
        source_exists(&program.sources, function.source, &path)?;
        if function.entry.index() >= function.regions.len() {
            return Err(Error::new(path, "entry region is out of range"));
        }
        let mut parameter_locals = vec![false; function.locals.len()];
        for parameter in &function.parameters {
            if parameter.index() >= function.locals.len() {
                return Err(Error::new(&path, "parameter local is out of range"));
            }
            if std::mem::replace(&mut parameter_locals[parameter.index()], true) {
                return Err(Error::new(&path, "parameter local occurs more than once"));
            }
        }
        for (local_index, local) in function.locals.iter().enumerate() {
            let local_path = format!("{path}.local[{local_index}]");
            type_exists(&program.types, local.ty, &local_path)?;
            source_exists(&program.sources, local.source, &local_path)?;
        }
        for (index, parameter) in function.type_parameters.iter().enumerate() {
            match program.types.get(*parameter) {
                Some(crate::TypeKind::Parameter {
                    index: binder_index,
                    ..
                }) if *binder_index as usize == index => {}
                Some(crate::TypeKind::Parameter { .. }) => {
                    return Err(Error::new(
                        &path,
                        "generic binder index differs from its declaration position",
                    ));
                }
                _ => return Err(Error::new(&path, "generic binder is not a parameter type")),
            }
        }
        for (region_index, region) in function.regions.iter().enumerate() {
            let region_path = format!("{path}.region[{region_index}]");
            source_exists(&program.sources, region.source, &region_path)?;
            for (node_index, node) in region.nodes.iter().enumerate() {
                let node_path = format!("{region_path}.node[{node_index}]");
                type_exists(&program.types, node.ty, &node_path)?;
                source_exists(&program.sources, node.source, &node_path)?;
                verify_hir_node(program, function, region, node, node_index, &node_path)?;
            }
            verify_hir_terminator(&program.types, function, region, &region_path)?;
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
    region: &hir::Region,
    node: &hir::Node,
    node_index: usize,
    path: &str,
) -> Result<(), Error> {
    let node_type = |id: NodeId| region.nodes.get(id.index()).map(|node| node.ty);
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
        hir::NodeKind::Unit => require_kind(
            &program.types,
            node.ty,
            &crate::TypeKind::Unit,
            path,
            "unit literal",
        )?,
        hir::NodeKind::Bool(_) => require_kind(
            &program.types,
            node.ty,
            &crate::TypeKind::Bool,
            path,
            "boolean literal",
        )?,
        hir::NodeKind::Int(_) => require_kind(
            &program.types,
            node.ty,
            &crate::TypeKind::Int,
            path,
            "integer literal",
        )?,
        hir::NodeKind::String(_) => require_kind(
            &program.types,
            node.ty,
            &crate::TypeKind::String,
            path,
            "string literal",
        )?,
        hir::NodeKind::Load(place) => {
            verify_place(place)?;
            let place_ty = match place {
                hir::Place::Local(local) => function.locals[local.index()].ty,
                hir::Place::Field { ty, .. } => *ty,
            };
            require_type(node.ty, place_ty, path, "load result")?;
        }
        hir::NodeKind::Initialize { local, value } => {
            if local.index() >= function.locals.len() {
                return Err(Error::new(path, "initialized local is out of range"));
            }
            prior_node(*value, node_index, path)?;
            require_kind(
                &program.types,
                node.ty,
                &crate::TypeKind::Unit,
                path,
                "initialization result",
            )?;
            require_type(
                node_type(*value).expect("prior nodes exist"),
                function.locals[local.index()].ty,
                path,
                "initializer",
            )?;
        }
        hir::NodeKind::Store { place, value } => {
            verify_place(place)?;
            if let hir::Place::Local(local) = place
                && !function.locals[local.index()].mutable
            {
                return Err(Error::new(path, "store targets an immutable local"));
            }
            prior_node(*value, node_index, path)?;
            require_kind(
                &program.types,
                node.ty,
                &crate::TypeKind::Unit,
                path,
                "store result",
            )?;
            let place_ty = match place {
                hir::Place::Local(local) => function.locals[local.index()].ty,
                hir::Place::Field { ty, .. } => *ty,
            };
            require_type(
                node_type(*value).expect("prior nodes exist"),
                place_ty,
                path,
                "stored value",
            )?;
        }
        hir::NodeKind::Call {
            target,
            arguments,
            evidence,
        } => {
            if let hir::CallTarget::Function(function) = target {
                let Some(callee) = program.functions.get(function.index()) else {
                    return Err(Error::new(path, "call target is out of range"));
                };
                if arguments.len() != callee.parameters.len() {
                    return Err(Error::new(
                        path,
                        "direct call argument count differs from its target",
                    ));
                }
                for (argument, parameter) in arguments.iter().zip(&callee.parameters) {
                    prior_node(*argument, node_index, path)?;
                    let Some(parameter) = callee.locals.get(parameter.index()) else {
                        return Err(Error::new(
                            path,
                            "call target has an invalid parameter local",
                        ));
                    };
                    require_type(
                        node_type(*argument).expect("prior nodes exist"),
                        parameter.ty,
                        path,
                        "call argument",
                    )?;
                }
                require_type(node.ty, callee.result, path, "call result")?;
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
            require_kind(
                &program.types,
                node_type(*condition).expect("prior nodes exist"),
                &crate::TypeKind::Bool,
                path,
                "if condition",
            )?;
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
        hir::NodeKind::Loop { .. } => {}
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
    types: &crate::TypeTable,
    function: &hir::Function,
    region: &hir::Region,
    path: &str,
) -> Result<(), Error> {
    let terminator = &region.terminator;
    let node_count = region.nodes.len();
    let verify = |value: NodeId| {
        if value.index() < node_count {
            Ok(())
        } else {
            Err(Error::new(path, "terminator value is out of range"))
        }
    };
    match terminator {
        hir::Terminator::Yield(value) => verify(*value),
        hir::Terminator::Return(Some(value)) => {
            verify(*value)?;
            require_type(
                region.nodes[value.index()].ty,
                function.result,
                path,
                "return value",
            )
        }
        hir::Terminator::Return(None) => require_kind(
            types,
            function.result,
            &crate::TypeKind::Unit,
            path,
            "empty return",
        ),
        hir::Terminator::Break(Some(value)) => verify(*value),
        hir::Terminator::Break(None) | hir::Terminator::Continue | hir::Terminator::Unreachable => {
            Ok(())
        }
    }
}

/// Verifies every MIR identity, operand ordering, type reference, and source map.
pub fn verify_mir(program: &mir::Program) -> Result<(), Error> {
    verify_types(&program.types)?;
    verify_sources(&program.sources)?;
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
        let mut parameter_places = vec![false; function.places.len()];
        for parameter in &function.parameters {
            if parameter.index() >= function.places.len() {
                return Err(Error::new(&path, "parameter place is out of range"));
            }
            if std::mem::replace(&mut parameter_places[parameter.index()], true) {
                return Err(Error::new(&path, "parameter place occurs more than once"));
            }
            if !matches!(
                function.places[parameter.index()].kind,
                mir::PlaceKind::Local
            ) {
                return Err(Error::new(&path, "parameter does not name local storage"));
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
        let mut value_types = Vec::with_capacity(total_values);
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
                    &value_types,
                    block_start,
                    value_index,
                    &block_path,
                )?;
                value_types.push(operation.ty);
                value_index += 1;
            }
            verify_mir_terminator(
                function,
                &block.terminator,
                &program.types,
                &value_types,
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
    value_types: &[TypeId],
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
        mir::OperationKind::Unit => require_kind(
            &program.types,
            operation.ty,
            &crate::TypeKind::Unit,
            path,
            "unit literal",
        ),
        mir::OperationKind::Bool(_) => require_kind(
            &program.types,
            operation.ty,
            &crate::TypeKind::Bool,
            path,
            "boolean literal",
        ),
        mir::OperationKind::Int(_) => require_kind(
            &program.types,
            operation.ty,
            &crate::TypeKind::Int,
            path,
            "integer literal",
        ),
        mir::OperationKind::String(_) => require_kind(
            &program.types,
            operation.ty,
            &crate::TypeKind::String,
            path,
            "string literal",
        ),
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
            match &operation.kind {
                mir::OperationKind::Load(_) => {
                    require_type(operation.ty, place.ty, path, "load result")?;
                }
                mir::OperationKind::Initialize { value, .. }
                | mir::OperationKind::Store { value, .. } => {
                    require_kind(
                        &program.types,
                        operation.ty,
                        &crate::TypeKind::Unit,
                        path,
                        "write result",
                    )?;
                    require_type(value_types[value.index()], place.ty, path, "written value")?;
                }
                _ => unreachable!("matched place operations only"),
            }
            Ok(())
        }
        mir::OperationKind::AllocateClass { ty, .. } => {
            type_exists(&program.types, *ty, path)?;
            require_type(operation.ty, *ty, path, "allocation result")
        }
        mir::OperationKind::Call { target, arguments } => match target {
            mir::CallTarget::Direct(function) => {
                let Some(callee) = program.functions.get(function.index()) else {
                    return Err(Error::new(path, "direct call target is out of range"));
                };
                if arguments.len() != callee.parameters.len() {
                    return Err(Error::new(
                        path,
                        "direct call argument count differs from its target",
                    ));
                }
                for (argument, parameter) in arguments.iter().zip(&callee.parameters) {
                    let Some(parameter) = callee.places.get(parameter.index()) else {
                        return Err(Error::new(
                            path,
                            "call target has an invalid parameter place",
                        ));
                    };
                    require_type(
                        value_types[argument.index()],
                        parameter.ty,
                        path,
                        "call argument",
                    )?;
                }
                require_type(operation.ty, callee.result, path, "call result")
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
    types: &crate::TypeTable,
    value_types: &[TypeId],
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
            require_kind(
                types,
                value_types[condition.index()],
                &crate::TypeKind::Bool,
                path,
                "branch condition",
            )?;
            block(*then_block)?;
            block(*else_block)
        }
        mir::Terminator::Return(Some(value)) => {
            prior_value(*value, block_start, value_count, path)?;
            require_type(
                value_types[value.index()],
                function.result,
                path,
                "return value",
            )
        }
        mir::Terminator::Return(None) => require_kind(
            types,
            function.result,
            &crate::TypeKind::Unit,
            path,
            "empty return",
        ),
        mir::Terminator::Unreachable => Ok(()),
    }
}
