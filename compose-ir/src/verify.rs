//! Structural and type-reference verification for persistent IR.

mod dispatch;
mod evidence;

use crate::{BlockId, NodeId, SourceId, TypeId, ValueId, hir, mir};
use std::collections::HashSet;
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

fn verify_intrinsic(
    types: &crate::TypeTable,
    operation: crate::Intrinsic,
    arguments: &[TypeId],
    result: TypeId,
    path: &str,
) -> Result<(), Error> {
    if arguments.len() != operation.arity() {
        return Err(Error::new(
            path,
            "intrinsic operand count differs from its operation",
        ));
    }
    let expected = match operation {
        crate::Intrinsic::BoolNot => crate::TypeKind::Bool,
        crate::Intrinsic::IntNeg
        | crate::Intrinsic::IntAdd
        | crate::Intrinsic::IntSub
        | crate::Intrinsic::IntMul
        | crate::Intrinsic::IntDiv
        | crate::Intrinsic::IntRem => crate::TypeKind::Int,
    };
    for argument in arguments {
        require_kind(types, *argument, &expected, path, "intrinsic operand")?;
    }
    require_kind(types, result, &expected, path, "intrinsic result")
}

fn require_substituted_type(
    types: &crate::TypeTable,
    actual: TypeId,
    template: TypeId,
    parameters: &[TypeId],
    arguments: &[TypeId],
    path: &str,
    subject: &str,
) -> Result<(), Error> {
    fn equal(
        types: &crate::TypeTable,
        actual: TypeId,
        template: TypeId,
        parameters: &[TypeId],
        arguments: &[TypeId],
    ) -> bool {
        if let Some(index) = parameters
            .iter()
            .position(|parameter| *parameter == template)
        {
            return arguments.get(index) == Some(&actual);
        }
        match (types.get(actual), types.get(template)) {
            (
                Some(crate::TypeKind::Nominal {
                    declaration: actual_declaration,
                    arguments: actual_arguments,
                    ..
                }),
                Some(crate::TypeKind::Nominal {
                    declaration: template_declaration,
                    arguments: template_arguments,
                    ..
                }),
            ) => {
                actual_declaration == template_declaration
                    && actual_arguments.len() == template_arguments.len()
                    && actual_arguments
                        .iter()
                        .zip(template_arguments)
                        .all(|(actual, template)| {
                            equal(types, *actual, *template, parameters, arguments)
                        })
            }
            (
                Some(crate::TypeKind::Function {
                    parameters: actual_parameters,
                    result: actual_result,
                }),
                Some(crate::TypeKind::Function {
                    parameters: template_parameters,
                    result: template_result,
                }),
            ) => {
                actual_parameters.len() == template_parameters.len()
                    && actual_parameters.iter().zip(template_parameters).all(
                        |(actual, template)| {
                            actual.name == template.name
                                && actual.mode == template.mode
                                && equal(types, actual.ty, template.ty, parameters, arguments)
                        },
                    )
                    && equal(
                        types,
                        *actual_result,
                        *template_result,
                        parameters,
                        arguments,
                    )
            }
            (Some(actual), Some(template)) => actual == template,
            _ => false,
        }
    }

    if equal(types, actual, template, parameters, arguments) {
        Ok(())
    } else {
        Err(Error::new(
            path,
            format!("{subject} does not match its substituted generic type"),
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
                    let canonical_name = match parameter.mode {
                        crate::ParameterMode::OptionalNamed => parameter.name.is_some(),
                        crate::ParameterMode::Positional | crate::ParameterMode::Variadic => {
                            parameter.name.is_none()
                        }
                    };
                    if !canonical_name {
                        return Err(Error::new(
                            &path,
                            "function parameter name is not canonical for its mode",
                        ));
                    }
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
///
/// # Errors
///
/// Returns the first structural invariant violation in stable traversal order.
pub fn verify_hir(program: &hir::Program) -> Result<(), Error> {
    verify_types(&program.types)?;
    verify_sources(&program.sources)?;
    let mut generic_owners = HashSet::new();
    for (index, declaration) in program.binders.iter().enumerate() {
        verify_generic_binders(
            &program.types,
            &declaration.parameters,
            &format!("hir.binder[{index}]"),
            "declaration",
            &mut generic_owners,
        )?;
    }
    for (parameter, kind) in program.types.iter() {
        if matches!(kind, crate::TypeKind::Parameter { .. })
            && !program
                .binders
                .iter()
                .any(|declaration| declaration.parameters.contains(&parameter))
        {
            return Err(Error::new(
                "hir.binders",
                "parameter type has no declaring binder group",
            ));
        }
    }
    dispatch::catalogs(program)?;
    for (index, external) in program.externals.iter().enumerate() {
        let path = format!("hir.external[{index}]");
        if !matches!(
            program.types.get(external.signature),
            Some(crate::TypeKind::Function { .. })
        ) {
            return Err(Error::new(&path, "external declaration is not callable"));
        }
        verify_binder_uses(&program.types, &external.type_parameters, &path)?;
        for requirement in &external.evidence_parameters {
            verify_requirement(&program.types, requirement, &path)?;
        }
    }
    verify_hir_classes(program)?;
    for (function_index, function) in program.functions.iter().enumerate() {
        verify_hir_function(program, function, function_index)?;
    }
    Ok(())
}

/// Verifies class layouts and their references to declared generic binders.
fn verify_hir_classes(program: &hir::Program) -> Result<(), Error> {
    let mut declarations = HashSet::new();
    for (class_index, class) in program.classes.iter().enumerate() {
        let path = format!("hir.class[{class_index}]");
        source_exists(&program.sources, class.source, &path)?;
        let Some(crate::TypeKind::Nominal {
            declaration,
            arguments,
            ..
        }) = program.types.get(class.ty)
        else {
            return Err(Error::new(&path, "class layout type is not nominal"));
        };
        if !declarations.insert(*declaration) {
            return Err(Error::new(
                &path,
                "nominal declaration has more than one class layout",
            ));
        }
        if arguments != &class.type_parameters {
            return Err(Error::new(
                &path,
                "class layout type arguments differ from its binders",
            ));
        }
        verify_binder_uses(&program.types, &class.type_parameters, &path)?;
        for (field_index, field) in class.fields.iter().enumerate() {
            let field_path = format!("{path}.field[{field_index}]");
            type_exists(&program.types, field.ty, &field_path)?;
            source_exists(&program.sources, field.source, &field_path)?;
        }
    }
    Ok(())
}

/// Verifies one HIR function and all storage and regions it owns.
fn verify_hir_function(
    program: &hir::Program,
    function: &hir::Function,
    function_index: usize,
) -> Result<(), Error> {
    let path = format!("hir.fn[{function_index}]");
    type_exists(&program.types, function.result, &path)?;
    source_exists(&program.sources, function.source, &path)?;
    if function.entry.index() >= function.regions.len() {
        return Err(Error::new(&path, "entry region is out of range"));
    }
    verify_hir_parameters(program, function, &path)?;
    for requirement in &function.evidence_parameters {
        verify_requirement(&program.types, requirement, &path)?;
    }
    for (local_index, local) in function.locals.iter().enumerate() {
        let local_path = format!("{path}.local[{local_index}]");
        type_exists(&program.types, local.ty, &local_path)?;
        source_exists(&program.sources, local.source, &local_path)?;
    }
    verify_binder_uses(&program.types, &function.type_parameters, &path)?;
    verify_hir_regions(program, function, &path)
}

/// Verifies a function's parameter-to-local mapping and default regions.
fn verify_hir_parameters(
    program: &hir::Program,
    function: &hir::Function,
    path: &str,
) -> Result<(), Error> {
    let mut parameter_locals = vec![false; function.locals.len()];
    for parameter in &function.parameters {
        type_exists(&program.types, parameter.ty, path)?;
        if parameter.local.index() >= function.locals.len() {
            return Err(Error::new(path, "parameter local is out of range"));
        }
        if std::mem::replace(&mut parameter_locals[parameter.local.index()], true) {
            return Err(Error::new(path, "parameter local occurs more than once"));
        }
        if parameter.mode != crate::ParameterMode::Variadic {
            require_type(
                function.locals[parameter.local.index()].ty,
                parameter.ty,
                path,
                "parameter local",
            )?;
        }
        verify_hir_default(function, parameter, path)?;
    }
    Ok(())
}

/// Verifies one HIR parameter's default-region contract.
fn verify_hir_default(
    function: &hir::Function,
    parameter: &hir::Parameter,
    path: &str,
) -> Result<(), Error> {
    match (parameter.mode, parameter.default) {
        (crate::ParameterMode::OptionalNamed, Some(default))
            if default.index() < function.regions.len() =>
        {
            let region = &function.regions[default.index()];
            match region.terminator {
                hir::Terminator::Yield(value) if value.index() < region.nodes.len() => {
                    require_type(
                        region.nodes[value.index()].ty,
                        parameter.ty,
                        path,
                        "parameter default",
                    )
                }
                hir::Terminator::Unreachable => Ok(()),
                _ => Err(Error::new(path, "parameter default does not yield a value")),
            }
        }
        (crate::ParameterMode::OptionalNamed, Some(_)) => {
            Err(Error::new(path, "parameter default region is out of range"))
        }
        (crate::ParameterMode::OptionalNamed, None) => {
            Err(Error::new(path, "optional parameter has no default region"))
        }
        (_, Some(_)) => Err(Error::new(
            path,
            "non-optional parameter has a default region",
        )),
        (_, None) => Ok(()),
    }
}

/// Verifies ordered binders and reserves their declaration-owned identity domain.
fn verify_generic_binders(
    types: &crate::TypeTable,
    parameters: &[TypeId],
    path: &str,
    subject: &str,
    generic_owners: &mut HashSet<crate::BinderOwnerId>,
) -> Result<(), Error> {
    let mut declaration_owner = None;
    for (index, parameter) in parameters.iter().enumerate() {
        match types.get(*parameter) {
            Some(crate::TypeKind::Parameter {
                owner,
                index: binder_index,
                ..
            }) if declaration_owner.get_or_insert(*owner) == owner
                && binder_index.index() == index => {}
            Some(crate::TypeKind::Parameter { .. }) => {
                return Err(Error::new(
                    path,
                    format!(
                        "{subject} binder owner or index differs from its declaration position"
                    ),
                ));
            }
            _ => {
                return Err(Error::new(
                    path,
                    format!("{subject} binder is not a parameter type"),
                ));
            }
        }
    }
    if let Some(owner) = declaration_owner
        && !generic_owners.insert(owner)
    {
        return Err(Error::new(
            path,
            "generic binder owner is shared by multiple declarations",
        ));
    }
    Ok(())
}

/// Verifies the region graph owned by one HIR function.
fn verify_hir_regions(
    program: &hir::Program,
    function: &hir::Function,
    path: &str,
) -> Result<(), Error> {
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
    Ok(())
}

fn prior_node(id: NodeId, node_index: usize, path: &str) -> Result<(), Error> {
    if id.index() >= node_index {
        Err(Error::new(path, "operand does not name a prior node"))
    } else {
        Ok(())
    }
}

fn hir_class_application(
    program: &hir::Program,
    ty: TypeId,
) -> Option<(&hir::ClassLayout, &[TypeId])> {
    let crate::TypeKind::Nominal {
        declaration,
        arguments,
        ..
    } = program.types.get(ty)?
    else {
        return None;
    };
    let layout = program.classes.iter().find(|layout| {
        matches!(
            program.types.get(layout.ty),
            Some(crate::TypeKind::Nominal {
                declaration: candidate,
                ..
            }) if candidate == declaration
        )
    })?;
    Some((layout, arguments))
}

/// HIR facts shared while validating every argument at one call node.
struct HirCallVerifier<'a> {
    types: &'a crate::TypeTable,
    region: &'a hir::Region,
    node_index: usize,
    path: &'a str,
}

impl HirCallVerifier<'_> {
    /// Verifies a generic callable's slots and result under supplied substitutions.
    fn generic_signature(
        &self,
        arguments: &[hir::CallArgument],
        signature: TypeId,
        binders: &[TypeId],
        substitutions: &[TypeId],
        actual_result: TypeId,
    ) -> Result<(), Error> {
        if binders.len() != substitutions.len() {
            return Err(Error::new(
                self.path,
                "call type argument count differs from its declaration",
            ));
        }
        let Some(crate::TypeKind::Function { parameters, result }) = self.types.get(signature)
        else {
            return Err(Error::new(self.path, "call declaration is not callable"));
        };
        if arguments.len() != parameters.len() {
            return Err(Error::new(
                self.path,
                "call argument count differs from its declaration",
            ));
        }
        for (argument, parameter) in arguments.iter().zip(parameters) {
            let values: &[NodeId] = match (argument, parameter.mode) {
                (
                    hir::CallArgument::Value(value),
                    crate::ParameterMode::Positional | crate::ParameterMode::OptionalNamed,
                ) => std::slice::from_ref(value),
                (hir::CallArgument::Variadic(values), crate::ParameterMode::Variadic) => values,
                (hir::CallArgument::Default, crate::ParameterMode::OptionalNamed) => &[],
                _ => {
                    return Err(Error::new(
                        self.path,
                        "call argument form differs from its parameter mode",
                    ));
                }
            };
            for value in values {
                prior_node(*value, self.node_index, self.path)?;
                require_substituted_type(
                    self.types,
                    self.region.nodes[value.index()].ty,
                    parameter.ty,
                    binders,
                    substitutions,
                    self.path,
                    "call argument",
                )?;
            }
        }
        require_substituted_type(
            self.types,
            actual_result,
            *result,
            binders,
            substitutions,
            self.path,
            "call result",
        )
    }

    /// Verifies one normalized argument against its parameter contract.
    fn argument(
        &self,
        argument: &hir::CallArgument,
        parameter: &crate::FunctionParameter,
        default_available: bool,
    ) -> Result<(), Error> {
        let verify_value = |value: NodeId| {
            prior_node(value, self.node_index, self.path)?;
            require_type(
                self.region.nodes[value.index()].ty,
                parameter.ty,
                self.path,
                "call argument",
            )
        };
        match (parameter.mode, argument) {
            (
                crate::ParameterMode::Positional | crate::ParameterMode::OptionalNamed,
                hir::CallArgument::Value(value),
            ) => verify_value(*value),
            (crate::ParameterMode::Variadic, hir::CallArgument::Variadic(values)) => {
                for value in values {
                    verify_value(*value)?;
                }
                Ok(())
            }
            (crate::ParameterMode::OptionalNamed, hir::CallArgument::Default)
                if default_available =>
            {
                Ok(())
            }
            _ => Err(Error::new(
                self.path,
                "call argument form differs from its parameter mode",
            )),
        }?;
        type_exists(self.types, parameter.ty, self.path)
    }

    /// Verifies normalized arguments and result against one callable signature.
    fn signature(
        &self,
        arguments: &[hir::CallArgument],
        parameters: &[crate::FunctionParameter],
        result: TypeId,
        call_result: TypeId,
    ) -> Result<(), Error> {
        if arguments.len() != parameters.len() {
            return Err(Error::new(
                self.path,
                "call argument count differs from its signature",
            ));
        }
        for (argument, parameter) in arguments.iter().zip(parameters) {
            self.argument(
                argument,
                parameter,
                parameter.mode == crate::ParameterMode::OptionalNamed,
            )?;
        }
        require_type(call_result, result, self.path, "call result")
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "keeping the exhaustive node-kind invariant table together makes coverage auditable"
)]
fn verify_hir_node(
    program: &hir::Program,
    function: &hir::Function,
    region: &hir::Region,
    node: &hir::Node,
    node_index: usize,
    path: &str,
) -> Result<(), Error> {
    let node_type = |id: NodeId| region.nodes.get(id.index()).map(|node| node.ty);
    let call = HirCallVerifier {
        types: &program.types,
        region,
        node_index,
        path,
    };
    let verify_place = |place: &hir::Place| -> Result<(), Error> {
        match place {
            hir::Place::Local(local) if local.index() >= function.locals.len() => {
                Err(Error::new(path, "local place is out of range"))
            }
            hir::Place::Field {
                receiver,
                field,
                ty,
            } => {
                prior_node(*receiver, node_index, path)?;
                type_exists(&program.types, *ty, path)?;
                let receiver_ty = node_type(*receiver).expect("prior nodes exist");
                let Some((layout, arguments)) = hir_class_application(program, receiver_ty) else {
                    return Err(Error::new(path, "field receiver has no class layout"));
                };
                let Some(declared) = layout.fields.get(field.index()) else {
                    return Err(Error::new(path, "field slot is out of range"));
                };
                require_substituted_type(
                    &program.types,
                    *ty,
                    declared.ty,
                    &layout.type_parameters,
                    arguments,
                    path,
                    "field place",
                )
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
        hir::NodeKind::AllocateClass { fields } => {
            let Some((layout, arguments)) = hir_class_application(program, node.ty) else {
                return Err(Error::new(path, "allocation result has no class layout"));
            };
            if fields.len() != layout.fields.len() {
                return Err(Error::new(
                    path,
                    "allocation field count differs from its class layout",
                ));
            }
            for (value, declared) in fields.iter().zip(&layout.fields) {
                prior_node(*value, node_index, path)?;
                require_substituted_type(
                    &program.types,
                    node_type(*value).expect("prior nodes exist"),
                    declared.ty,
                    &layout.type_parameters,
                    arguments,
                    path,
                    "allocation field",
                )?;
            }
        }
        hir::NodeKind::Intrinsic {
            operation,
            arguments,
        } => {
            let argument_types = arguments
                .iter()
                .map(|argument| {
                    prior_node(*argument, node_index, path)?;
                    Ok(node_type(*argument).expect("prior nodes exist"))
                })
                .collect::<Result<Vec<_>, Error>>()?;
            verify_intrinsic(&program.types, *operation, &argument_types, node.ty, path)?;
        }
        hir::NodeKind::PackInterface {
            value,
            evidence: proof,
        } => {
            prior_node(*value, node_index, path)?;
            dispatch::interface(program, node.ty, path)?;
            verify_evidence(program, function, proof, path)?;
            evidence::verify_goal(
                program,
                function,
                proof,
                &hir::EvidenceRequirement {
                    target: region.nodes[value.index()].ty,
                    interface: node.ty,
                    concrete: false,
                },
                &[],
                &[],
                path,
            )?;
        }
        hir::NodeKind::Call {
            target,
            type_arguments,
            arguments,
            evidence,
        } => {
            for argument in type_arguments {
                type_exists(&program.types, *argument, path)?;
            }
            match target {
                hir::CallTarget::Function(function) => {
                    let Some(callee) = program.functions.get(function.index()) else {
                        return Err(Error::new(path, "call target is out of range"));
                    };
                    if arguments.len() != callee.parameters.len() {
                        return Err(Error::new(
                            path,
                            "direct call argument count differs from its target",
                        ));
                    }
                    if type_arguments.len() != callee.type_parameters.len() {
                        return Err(Error::new(
                            path,
                            "direct call type argument count differs from its target",
                        ));
                    }
                    for (argument, parameter) in arguments.iter().zip(&callee.parameters) {
                        let values: &[NodeId] = match argument {
                            hir::CallArgument::Value(value) => std::slice::from_ref(value),
                            hir::CallArgument::Variadic(values) => values,
                            hir::CallArgument::Default if parameter.default.is_some() => &[],
                            hir::CallArgument::Default => {
                                return Err(Error::new(
                                    path,
                                    "call argument form differs from its parameter mode",
                                ));
                            }
                        };
                        let form_matches = matches!(
                            (parameter.mode, argument),
                            (
                                crate::ParameterMode::Positional
                                    | crate::ParameterMode::OptionalNamed,
                                hir::CallArgument::Value(_)
                            ) | (
                                crate::ParameterMode::OptionalNamed,
                                hir::CallArgument::Default
                            ) | (
                                crate::ParameterMode::Variadic,
                                hir::CallArgument::Variadic(_)
                            )
                        );
                        if !form_matches {
                            return Err(Error::new(
                                path,
                                "call argument form differs from its parameter mode",
                            ));
                        }
                        for value in values {
                            prior_node(*value, node_index, path)?;
                            require_substituted_type(
                                &program.types,
                                region.nodes[value.index()].ty,
                                parameter.ty,
                                &callee.type_parameters,
                                type_arguments,
                                path,
                                "call argument",
                            )?;
                        }
                    }
                    require_substituted_type(
                        &program.types,
                        node.ty,
                        callee.result,
                        &callee.type_parameters,
                        type_arguments,
                        path,
                        "call result",
                    )?;
                }
                hir::CallTarget::Indirect(value) => {
                    if !type_arguments.is_empty() {
                        return Err(Error::new(
                            path,
                            "indirect call cannot instantiate generic parameters",
                        ));
                    }
                    prior_node(*value, node_index, path)?;
                    let Some(crate::TypeKind::Function { parameters, result }) = program
                        .types
                        .get(node_type(*value).expect("prior nodes exist"))
                    else {
                        return Err(Error::new(path, "indirect call target is not callable"));
                    };
                    if arguments.len() != parameters.len() {
                        return Err(Error::new(
                            path,
                            "indirect call argument count differs from its target",
                        ));
                    }
                    for (argument, parameter) in arguments.iter().zip(parameters) {
                        call.argument(
                            argument,
                            parameter,
                            parameter.mode == crate::ParameterMode::OptionalNamed,
                        )?;
                    }
                    require_type(node.ty, *result, path, "call result")?;
                }
                hir::CallTarget::Vtable {
                    interface,
                    signature,
                    slot,
                } => {
                    type_exists(&program.types, *interface, path)?;
                    let Some(crate::TypeKind::Nominal {
                        declaration,
                        arguments: interface_arguments,
                        ..
                    }) = program.types.get(*interface)
                    else {
                        return Err(Error::new(path, "vtable interface is not nominal"));
                    };
                    let contract = program.interfaces.iter().find(|contract| matches!(program.types.get(contract.ty), Some(crate::TypeKind::Nominal { declaration: candidate, .. }) if candidate == declaration)).ok_or_else(|| Error::new(path, "vtable interface has no declaration"))?;
                    let method = contract
                        .methods
                        .get(slot.index())
                        .ok_or_else(|| Error::new(path, "vtable slot is out of range"))?;
                    require_substituted_type(
                        &program.types,
                        *signature,
                        *method,
                        &contract.type_parameters,
                        interface_arguments,
                        path,
                        "vtable slot signature",
                    )?;
                    let Some(crate::TypeKind::Function { parameters, result }) =
                        program.types.get(*signature)
                    else {
                        return Err(Error::new(path, "vtable call signature is not callable"));
                    };
                    call.signature(arguments, parameters, *result, node.ty)?;
                }
                hir::CallTarget::Interface { interface, slot } => {
                    let method = dispatch::method(program, *interface, *slot, path)?;
                    call.generic_signature(
                        arguments,
                        method.signature,
                        &method.type_parameters,
                        type_arguments,
                        node.ty,
                    )?;
                    let requirement = &method.evidence_parameters[method.witness.index()];
                    require_substituted_type(
                        &program.types,
                        *interface,
                        requirement.interface,
                        &method.type_parameters,
                        type_arguments,
                        path,
                        "selected interface application",
                    )?;
                }
                hir::CallTarget::External { declaration } => {
                    let callee = program
                        .externals
                        .get(declaration.index())
                        .ok_or_else(|| Error::new(path, "external declaration is out of range"))?;
                    call.generic_signature(
                        arguments,
                        callee.signature,
                        &callee.type_parameters,
                        type_arguments,
                        node.ty,
                    )?;
                }
            }
            let (requirements, parameters): (&[hir::EvidenceRequirement], &[TypeId]) = match target
            {
                hir::CallTarget::Function(id) => (
                    &program.functions[id.index()].evidence_parameters,
                    &program.functions[id.index()].type_parameters,
                ),
                hir::CallTarget::External { declaration } => (
                    &program.externals[declaration.index()].evidence_parameters,
                    &program.externals[declaration.index()].type_parameters,
                ),
                hir::CallTarget::Interface { interface, slot } => {
                    let method = dispatch::method(program, *interface, *slot, path)?;
                    (&method.evidence_parameters, &method.type_parameters)
                }
                hir::CallTarget::Indirect(_) | hir::CallTarget::Vtable { .. } => (&[], &[]),
            };
            if evidence.len() != requirements.len() {
                return Err(Error::new(
                    path,
                    "call evidence count differs from its declaration",
                ));
            }
            for (plan, requirement) in evidence.iter().zip(requirements) {
                evidence::verify_goal(
                    program,
                    function,
                    plan,
                    requirement,
                    parameters,
                    type_arguments,
                    path,
                )?;
            }
            for plan in evidence {
                verify_evidence(program, function, plan, path)?;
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
            let mut yields = false;
            for region_id in [then_region, else_region] {
                if region_id.index() >= function.regions.len() {
                    return Err(Error::new(path, "branch region is out of range"));
                }
                let branch = &function.regions[region_id.index()];
                if let hir::Terminator::Yield(value) = branch.terminator {
                    let Some(value) = branch.nodes.get(value.index()) else {
                        return Err(Error::new(path, "branch yield is out of range"));
                    };
                    require_type(value.ty, node.ty, path, "branch result")?;
                    yields = true;
                }
            }
            if !yields {
                require_kind(
                    &program.types,
                    node.ty,
                    &crate::TypeKind::Never,
                    path,
                    "non-completing conditional",
                )?;
            }
        }
        hir::NodeKind::Loop { body } => {
            let Some(body) = function.regions.get(body.index()) else {
                return Err(Error::new(path, "loop region is out of range"));
            };
            if matches!(body.terminator, hir::Terminator::Yield(_)) {
                return Err(Error::new(path, "loop body yields to its parent region"));
            }
            require_kind(
                &program.types,
                node.ty,
                &crate::TypeKind::Unit,
                path,
                "loop result",
            )?;
        }
        hir::NodeKind::Closure { function, captures } => {
            let Some(callee) = program.functions.get(function.index()) else {
                return Err(Error::new(path, "closure function is out of range"));
            };
            let parameter_locals = callee
                .parameters
                .iter()
                .map(|parameter| parameter.local)
                .collect::<std::collections::HashSet<_>>();
            let mut capture_locals = std::collections::HashSet::new();
            for capture in captures {
                prior_node(capture.value, node_index, path)?;
                let Some(local) = callee.locals.get(capture.local.index()) else {
                    return Err(Error::new(path, "closure capture local is out of range"));
                };
                if parameter_locals.contains(&capture.local) {
                    return Err(Error::new(
                        path,
                        "closure capture targets a parameter local",
                    ));
                }
                if !capture_locals.insert(capture.local) {
                    return Err(Error::new(
                        path,
                        "closure capture local occurs more than once",
                    ));
                }
                require_type(
                    region.nodes[capture.value.index()].ty,
                    local.ty,
                    path,
                    "closure capture",
                )?;
            }
            let expected = crate::TypeKind::Function {
                parameters: callee
                    .parameters
                    .iter()
                    .map(|parameter| crate::FunctionParameter {
                        name: (parameter.mode == crate::ParameterMode::OptionalNamed)
                            .then(|| parameter.name.clone())
                            .flatten(),
                        ty: parameter.ty,
                        mode: parameter.mode,
                    })
                    .collect(),
                result: callee.result,
            };
            require_kind(&program.types, node.ty, &expected, path, "closure result")?;
        }
    }
    Ok(())
}

fn verify_evidence(
    program: &hir::Program,
    function: &hir::Function,
    plan: &hir::EvidencePlan,
    path: &str,
) -> Result<(), Error> {
    match plan {
        hir::EvidencePlan::Static {
            implementation,
            type_arguments,
            arguments,
        } => {
            for argument in type_arguments {
                type_exists(&program.types, *argument, path)?;
            }
            let contract = program
                .implementations
                .get(implementation.index())
                .ok_or_else(|| Error::new(path, "evidence implementation is out of range"))?;
            if type_arguments.len() != contract.type_parameters.len() {
                return Err(Error::new(
                    path,
                    "implementation evidence type argument count differs from its binders",
                ));
            }
            if arguments.len() != contract.requirements.len() {
                return Err(Error::new(
                    path,
                    "implementation evidence count differs from its requirements",
                ));
            }
            for (argument, requirement) in arguments.iter().zip(&contract.requirements) {
                verify_evidence(program, function, argument, path)?;
                evidence::verify_goal(
                    program,
                    function,
                    argument,
                    requirement,
                    &contract.type_parameters,
                    type_arguments,
                    path,
                )?;
            }
        }
        hir::EvidencePlan::Dynamic { interface } => {
            dispatch::interface(program, *interface, path)?;
        }
        hir::EvidencePlan::Parameter {
            index,
            target,
            interface,
        } => {
            let requirement = function
                .evidence_parameters
                .get(index.index())
                .ok_or_else(|| Error::new(path, "evidence parameter is out of range"))?;
            require_type(*target, requirement.target, path, "bound evidence target")?;
            require_type(
                *interface,
                requirement.interface,
                path,
                "bound evidence interface",
            )?;
        }
    }
    Ok(())
}

/// Verifies a portable witness contract's type references.
fn verify_requirement(
    types: &crate::TypeTable,
    requirement: &hir::EvidenceRequirement,
    path: &str,
) -> Result<(), Error> {
    type_exists(types, requirement.target, path)?;
    type_exists(types, requirement.interface, path)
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
        hir::Terminator::Yield(value) | hir::Terminator::Break(Some(value)) => verify(*value),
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
        hir::Terminator::Break(None) | hir::Terminator::Continue | hir::Terminator::Unreachable => {
            Ok(())
        }
    }
}

/// Verifies every MIR identity, operand ordering, type reference, and source map.
///
/// # Errors
///
/// Returns the first structural invariant violation in stable traversal order.
pub fn verify_mir(program: &mir::Program) -> Result<(), Error> {
    verify_types(&program.types)?;
    verify_sources(&program.sources)?;
    for (function_index, function) in program.functions.iter().enumerate() {
        verify_mir_function(program, function, function_index)?;
    }
    verify_mir_vtables(program)
}

/// Verifies one MIR function and all storage and blocks it owns.
fn verify_mir_function(
    program: &mir::Program,
    function: &mir::Function,
    function_index: usize,
) -> Result<(), Error> {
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
    verify_mir_parameters(program, function, &path)?;
    verify_mir_places(program, function, total_values, &path)?;
    verify_mir_blocks(program, function, total_values, &path)
}

/// Verifies a function's parameter-to-place mapping and default functions.
fn verify_mir_parameters(
    program: &mir::Program,
    function: &mir::Function,
    path: &str,
) -> Result<(), Error> {
    let mut parameter_places = vec![false; function.places.len()];
    for parameter in &function.parameters {
        type_exists(&program.types, parameter.ty, path)?;
        if parameter.place.index() >= function.places.len() {
            return Err(Error::new(path, "parameter place is out of range"));
        }
        if std::mem::replace(&mut parameter_places[parameter.place.index()], true) {
            return Err(Error::new(path, "parameter place occurs more than once"));
        }
        if !matches!(
            function.places[parameter.place.index()].kind,
            mir::PlaceKind::Local
        ) {
            return Err(Error::new(path, "parameter does not name local storage"));
        }
        if parameter.mode != crate::ParameterMode::Variadic {
            require_type(
                function.places[parameter.place.index()].ty,
                parameter.ty,
                path,
                "parameter place",
            )?;
        }
        verify_mir_default(program, parameter, path)?;
    }
    Ok(())
}

/// Verifies one MIR parameter's default-function contract.
fn verify_mir_default(
    program: &mir::Program,
    parameter: &mir::Parameter,
    path: &str,
) -> Result<(), Error> {
    match (parameter.mode, parameter.default) {
        (crate::ParameterMode::OptionalNamed, Some(default)) => {
            let Some(default) = program.functions.get(default.index()) else {
                return Err(Error::new(
                    path,
                    "parameter default function is out of range",
                ));
            };
            require_type(default.result, parameter.ty, path, "parameter default")
        }
        (crate::ParameterMode::OptionalNamed, None) => Err(Error::new(
            path,
            "optional parameter has no default function",
        )),
        (_, Some(_)) => Err(Error::new(
            path,
            "non-optional parameter has a default function",
        )),
        (_, None) => Ok(()),
    }
}

/// Verifies the addressable storage declared by one MIR function.
fn verify_mir_places(
    program: &mir::Program,
    function: &mir::Function,
    total_values: usize,
    path: &str,
) -> Result<(), Error> {
    for (place_index, place) in function.places.iter().enumerate() {
        let place_path = format!("{path}.place[{place_index}]");
        type_exists(&program.types, place.ty, &place_path)?;
        if let mir::PlaceKind::Field { receiver, .. } = place.kind
            && receiver.index() >= total_values
        {
            return Err(Error::new(place_path, "field receiver is out of range"));
        }
    }
    Ok(())
}

/// Verifies the ordered block and value graph owned by one MIR function.
fn verify_mir_blocks(
    program: &mir::Program,
    function: &mir::Function,
    total_values: usize,
    path: &str,
) -> Result<(), Error> {
    let mut value_types = Vec::with_capacity(total_values);
    for (block_index, block) in function.blocks.iter().enumerate() {
        let block_path = format!("{path}.block[{block_index}]");
        let block_start = ValueId::from_index(value_types.len());
        source_exists(&program.sources, block.source, &block_path)?;
        for operation in &block.operations {
            let current = ValueId::from_index(value_types.len());
            type_exists(&program.types, operation.ty, &block_path)?;
            source_exists(&program.sources, operation.source, &block_path)?;
            verify_mir_operation(
                program,
                function,
                operation,
                &value_types,
                block_start,
                current,
                &block_path,
            )?;
            value_types.push(operation.ty);
        }
        verify_mir_terminator(
            function,
            &block.terminator,
            &program.types,
            &value_types,
            block_start,
            ValueId::from_index(value_types.len()),
            &block_path,
        )?;
    }
    Ok(())
}

/// Verifies program-wide virtual method tables.
fn verify_mir_vtables(program: &mir::Program) -> Result<(), Error> {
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
    block_start: ValueId,
    current: ValueId,
    path: &str,
) -> Result<(), Error> {
    if (block_start.index()..current.index()).contains(&value.index()) {
        Ok(())
    } else {
        Err(Error::new(
            path,
            "operand does not name a prior value in this block",
        ))
    }
}

/// MIR facts shared while validating every argument at one call operation.
struct MirCallVerifier<'a> {
    types: &'a crate::TypeTable,
    value_types: &'a [TypeId],
    block_start: ValueId,
    current: ValueId,
    path: &'a str,
}

impl MirCallVerifier<'_> {
    /// Verifies one normalized argument against its parameter contract.
    fn argument(
        &self,
        argument: &mir::CallArgument,
        parameter: &crate::FunctionParameter,
        default_available: bool,
    ) -> Result<(), Error> {
        let verify_value = |value: ValueId| {
            prior_value(value, self.block_start, self.current, self.path)?;
            require_type(
                self.value_types[value.index()],
                parameter.ty,
                self.path,
                "call argument",
            )
        };
        match (parameter.mode, argument) {
            (
                crate::ParameterMode::Positional | crate::ParameterMode::OptionalNamed,
                mir::CallArgument::Value(value),
            ) => verify_value(*value),
            (crate::ParameterMode::Variadic, mir::CallArgument::Variadic(values)) => {
                for value in values {
                    verify_value(*value)?;
                }
                Ok(())
            }
            (crate::ParameterMode::OptionalNamed, mir::CallArgument::Default)
                if default_available =>
            {
                Ok(())
            }
            _ => Err(Error::new(
                self.path,
                "call argument form differs from its parameter mode",
            )),
        }
    }

    /// Verifies normalized arguments and result against an interned signature.
    fn signature(
        &self,
        arguments: &[mir::CallArgument],
        signature: TypeId,
        call_result: TypeId,
    ) -> Result<(), Error> {
        let Some(crate::TypeKind::Function { parameters, result }) = self.types.get(signature)
        else {
            return Err(Error::new(self.path, "call signature is not callable"));
        };
        if arguments.len() != parameters.len() {
            return Err(Error::new(
                self.path,
                "call argument count differs from its signature",
            ));
        }
        for (argument, parameter) in arguments.iter().zip(parameters) {
            self.argument(
                argument,
                parameter,
                parameter.mode == crate::ParameterMode::OptionalNamed,
            )?;
        }
        require_type(call_result, *result, self.path, "call result")
    }
}

fn verify_untyped_mir_argument(
    argument: &mir::CallArgument,
    block_start: ValueId,
    current: ValueId,
    path: &str,
) -> Result<(), Error> {
    match argument {
        mir::CallArgument::Value(value) => prior_value(*value, block_start, current, path),
        mir::CallArgument::Variadic(values) => {
            for value in values {
                prior_value(*value, block_start, current, path)?;
            }
            Ok(())
        }
        mir::CallArgument::Default => Ok(()),
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "keeping the exhaustive operation-kind invariant table together makes coverage auditable"
)]
fn verify_mir_operation(
    program: &mir::Program,
    function: &mir::Function,
    operation: &mir::Operation,
    value_types: &[TypeId],
    block_start: ValueId,
    current: ValueId,
    path: &str,
) -> Result<(), Error> {
    let call = MirCallVerifier {
        types: &program.types,
        value_types,
        block_start,
        current,
        path,
    };
    let required_impact = match &operation.kind {
        mir::OperationKind::Intrinsic { operation, .. } if operation.may_fail() => {
            mir::Impact::Failing
        }
        mir::OperationKind::Unit
        | mir::OperationKind::Bool(_)
        | mir::OperationKind::Int(_)
        | mir::OperationKind::String(_)
        | mir::OperationKind::Intrinsic { .. } => mir::Impact::Pure,
        mir::OperationKind::Load(_) => mir::Impact::Read,
        mir::OperationKind::Initialize { .. } | mir::OperationKind::Store { .. } => {
            mir::Impact::Write
        }
        mir::OperationKind::AllocateClass { .. } | mir::OperationKind::Closure { .. } => {
            mir::Impact::Allocation
        }
        mir::OperationKind::Call {
            target: mir::CallTarget::External { .. },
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
    match &operation.kind {
        mir::OperationKind::Initialize { value, .. } | mir::OperationKind::Store { value, .. } => {
            prior_value(*value, block_start, current, path)?;
        }
        mir::OperationKind::AllocateClass { fields, .. }
        | mir::OperationKind::Closure {
            captures: fields, ..
        }
        | mir::OperationKind::Intrinsic {
            arguments: fields, ..
        } => {
            for value in fields {
                prior_value(*value, block_start, current, path)?;
            }
        }
        mir::OperationKind::Call { target, arguments } => {
            if let mir::CallTarget::Indirect(value) = target {
                prior_value(*value, block_start, current, path)?;
            }
            for argument in arguments {
                verify_untyped_mir_argument(argument, block_start, current, path)?;
            }
        }
        mir::OperationKind::Unit
        | mir::OperationKind::Bool(_)
        | mir::OperationKind::Int(_)
        | mir::OperationKind::String(_)
        | mir::OperationKind::Load(_) => {}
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
        mir::OperationKind::Intrinsic {
            operation: intrinsic,
            arguments,
        } => {
            let argument_types = arguments
                .iter()
                .map(|argument| value_types[argument.index()])
                .collect::<Vec<_>>();
            verify_intrinsic(
                &program.types,
                *intrinsic,
                &argument_types,
                operation.ty,
                path,
            )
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
                    call.argument(
                        argument,
                        &crate::FunctionParameter {
                            name: None,
                            ty: parameter.ty,
                            mode: parameter.mode,
                        },
                        parameter.default.is_some(),
                    )?;
                }
                require_type(operation.ty, callee.result, path, "call result")
            }
            mir::CallTarget::Indirect(value) => {
                let Some(crate::TypeKind::Function { parameters, result }) =
                    program.types.get(value_types[value.index()])
                else {
                    return Err(Error::new(path, "indirect call target is not callable"));
                };
                if arguments.len() != parameters.len() {
                    return Err(Error::new(
                        path,
                        "indirect call argument count differs from its target",
                    ));
                }
                for (argument, parameter) in arguments.iter().zip(parameters) {
                    call.argument(
                        argument,
                        parameter,
                        parameter.mode == crate::ParameterMode::OptionalNamed,
                    )?;
                }
                require_type(operation.ty, *result, path, "call result")
            }
            mir::CallTarget::Vtable {
                table, signature, ..
            } => {
                if table.index() >= program.vtables.len() {
                    return Err(Error::new(path, "vtable call target is out of range"));
                }
                call.signature(arguments, *signature, operation.ty)
            }
            mir::CallTarget::External { signature, .. } => {
                call.signature(arguments, *signature, operation.ty)
            }
        },
        mir::OperationKind::Closure { function, .. } => {
            let Some(callee) = program.functions.get(function.index()) else {
                return Err(Error::new(path, "closure function is out of range"));
            };
            let expected = crate::TypeKind::Function {
                parameters: callee
                    .parameters
                    .iter()
                    .map(|parameter| crate::FunctionParameter {
                        name: (parameter.mode == crate::ParameterMode::OptionalNamed)
                            .then(|| parameter.name.clone())
                            .flatten(),
                        ty: parameter.ty,
                        mode: parameter.mode,
                    })
                    .collect(),
                result: callee.result,
            };
            require_kind(
                &program.types,
                operation.ty,
                &expected,
                path,
                "closure result",
            )
        }
    }
}

fn verify_mir_terminator(
    function: &mir::Function,
    terminator: &mir::Terminator,
    types: &crate::TypeTable,
    value_types: &[TypeId],
    block_start: ValueId,
    current: ValueId,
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
            prior_value(*condition, block_start, current, path)?;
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
            prior_value(*value, block_start, current, path)?;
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

/// Checks binder uses without assigning ownership to an inheriting callable.
fn verify_binder_uses(
    types: &crate::TypeTable,
    parameters: &[TypeId],
    path: &str,
) -> Result<(), Error> {
    let mut seen = HashSet::new();
    for parameter in parameters {
        if !matches!(
            types.get(*parameter),
            Some(crate::TypeKind::Parameter { .. })
        ) {
            return Err(Error::new(
                path,
                "generic argument binder is not a parameter type",
            ));
        }
        if !seen.insert(*parameter) {
            return Err(Error::new(
                path,
                "generic binder is repeated in one callable",
            ));
        }
    }
    Ok(())
}
