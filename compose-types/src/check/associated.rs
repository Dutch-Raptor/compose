//! Associated type declarations, shorthand projection scopes, and declared normalization.
//!
//! Interfaces declare members by name and implementations assign them. A shorthand
//! projection such as `T::Item` selects its member through the bounds recorded for
//! `T`, so a declaration's bounds are recorded before the annotations that use them.

use super::DeclaredType;
use super::interfaces::InterfaceView;
use compose_typeinfo::semantic::Projection;
use compose_typeinfo::{AssociatedTypeId, ImplementationId, TypeName, TypeParameterId};
use std::collections::{BTreeMap, HashMap};

/// One associated type declared by an interface.
#[derive(Clone, Debug)]
pub(crate) struct AssociatedMember {
    /// Source spelling used by shorthand and qualified projections.
    pub(crate) name: String,
    /// Declaration identity shared by every implementation's assignment.
    pub(crate) id: AssociatedTypeId,
}

/// Associated declarations and the bounds that make shorthand projections selectable.
#[derive(Default)]
pub(crate) struct AssociatedTypes {
    /// Members of each interface in declaration order; names are unique per interface.
    members: HashMap<TypeName, Vec<AssociatedMember>>,
    /// Distinct interface applications bounding each binder, in declaration order.
    parameter_bounds: BTreeMap<TypeParameterId, Vec<DeclaredType>>,
}

impl AssociatedTypes {
    /// Records the members an interface declares.
    ///
    /// # Panics
    /// Panics if the interface already has members or two members share a name.
    pub(super) fn declare(&mut self, interface: TypeName, members: Vec<AssociatedMember>) {
        let names: std::collections::BTreeSet<_> =
            members.iter().map(|member| &member.name).collect();
        assert_eq!(names.len(), members.len(), "duplicate associated type name");
        assert!(
            self.members.insert(interface, members).is_none(),
            "associated types already declared"
        );
    }

    /// Returns an interface's members in declaration order.
    pub(crate) fn members(&self, interface: &TypeName) -> &[AssociatedMember] {
        self.members.get(interface).map_or(&[], Vec::as_slice)
    }

    /// Finds the member an interface declares under `name`.
    pub(crate) fn member(&self, interface: &TypeName, name: &str) -> Option<AssociatedTypeId> {
        self.members(interface)
            .iter()
            .find(|member| member.name == name)
            .map(|member| member.id)
    }

    /// Records that `parameter` is bounded by an interface application.
    pub(super) fn bound(&mut self, parameter: TypeParameterId, interface: DeclaredType) {
        let bounds = self.parameter_bounds.entry(parameter).or_default();
        if !bounds.contains(&interface) {
            bounds.push(interface);
        }
    }

    /// Returns the interface applications recorded as bounds of `parameter`.
    pub(crate) fn bounds(&self, parameter: TypeParameterId) -> &[DeclaredType] {
        self.parameter_bounds
            .get(&parameter)
            .map_or(&[], Vec::as_slice)
    }
}

/// An implementation's assignment for one member, identified for cycle detection.
type AssignmentKey = (ImplementationId, AssociatedTypeId);

/// Replaces each projection whose implementation is known by that implementation's
/// assignment.
///
/// Projections from rigid binders, projections with no matching implementation, and
/// projections that would re-enter an assignment being expanded are kept unchanged.
pub(crate) fn normalize(ty: &DeclaredType, interfaces: &impl InterfaceView) -> DeclaredType {
    Expansion::new(interfaces).normalize(ty)
}

/// Reports whether expanding an implementation's assignment reaches that assignment again.
pub(super) fn is_cyclic(
    implementation: ImplementationId,
    member: AssociatedTypeId,
    interfaces: &impl InterfaceView,
) -> bool {
    let Some(assignment) = interfaces.assignments().get(&(implementation, member)) else {
        return false;
    };
    let mut expansion = Expansion::new(interfaces);
    expansion.active.push((implementation, member));
    expansion.normalize(assignment);
    expansion.cyclic
}

/// One normalization walk and the assignments it is currently expanding.
struct Expansion<'a, Interfaces> {
    interfaces: &'a Interfaces,
    /// Assignments whose expansion encloses the current position.
    active: Vec<AssignmentKey>,
    /// Whether the walk re-entered the assignment it started from.
    cyclic: bool,
}

impl<'a, Interfaces: InterfaceView> Expansion<'a, Interfaces> {
    const fn new(interfaces: &'a Interfaces) -> Self {
        Self {
            interfaces,
            active: Vec::new(),
            cyclic: false,
        }
    }

    fn normalize(&mut self, ty: &DeclaredType) -> DeclaredType {
        match ty {
            DeclaredType::App(name, arguments) => DeclaredType::App(
                name.clone(),
                arguments
                    .iter()
                    .map(|argument| self.normalize(argument))
                    .collect(),
            ),
            DeclaredType::Fn(parameters, result) => DeclaredType::Fn(
                parameters
                    .iter()
                    .map(|parameter| parameter.map_type(self.normalize(&parameter.ty)))
                    .collect(),
                Box::new(self.normalize(result)),
            ),
            DeclaredType::Projection(projection) => {
                let projection = projection.map(|component| self.normalize(component));
                let Some((key, assignment)) = select(&projection, self.interfaces) else {
                    return DeclaredType::Projection(Box::new(projection));
                };
                if self.active.contains(&key) {
                    // Only re-entering the outermost assignment makes it cyclic; other
                    // cycles it reaches are reported for their own assignments.
                    self.cyclic |= self.active.first() == Some(&key);
                    return DeclaredType::Projection(Box::new(projection));
                }
                self.active.push(key);
                let normalized = self.normalize(&assignment);
                self.active.pop();
                normalized
            }
            DeclaredType::Int
            | DeclaredType::Bool
            | DeclaredType::Str
            | DeclaredType::Unit
            | DeclaredType::Never
            | DeclaredType::Param(_)
            | DeclaredType::Unknown(_)
            | DeclaredType::Var(_) => ty.clone(),
        }
    }
}

/// Selects the implementation whose templates match a projection's target and interface,
/// returning its assignment instantiated for this projection.
fn select(
    projection: &Projection<DeclaredType>,
    interfaces: &impl InterfaceView,
) -> Option<(AssignmentKey, DeclaredType)> {
    let interface = DeclaredType::App(projection.interface.clone(), projection.arguments.clone());
    interfaces
        .implementation_templates()
        .iter()
        .enumerate()
        .find_map(|(index, implementation)| {
            let mut substitutions = BTreeMap::new();
            if !matches_template(
                &implementation.target,
                &projection.target,
                &mut substitutions,
            ) || !matches_template(&implementation.interface, &interface, &mut substitutions)
            {
                return None;
            }
            let key = (ImplementationId::from_index(index), projection.member);
            let assignment = interfaces.assignments().get(&key)?;
            Some((
                key,
                compose_typeinfo::coherence::substitute(assignment, &substitutions),
            ))
        })
}

/// Matches an implementation template against a declared type, binding template binders.
///
/// A rigid binder in `actual` matches only a template binder: an implementation for a
/// concrete type does not apply to every instantiation of a generic declaration.
fn matches_template(
    template: &DeclaredType,
    actual: &DeclaredType,
    substitutions: &mut BTreeMap<TypeParameterId, DeclaredType>,
) -> bool {
    match (template, actual) {
        (DeclaredType::Param(id), _) => {
            if let Some(previous) = substitutions.get(id) {
                previous == actual
            } else {
                substitutions.insert(*id, actual.clone());
                true
            }
        }
        (DeclaredType::Int, DeclaredType::Int)
        | (DeclaredType::Bool, DeclaredType::Bool)
        | (DeclaredType::Str, DeclaredType::Str)
        | (DeclaredType::Unit, DeclaredType::Unit)
        | (DeclaredType::Never, DeclaredType::Never) => true,
        (DeclaredType::App(a, templates), DeclaredType::App(b, actuals)) => {
            a == b
                && templates.len() == actuals.len()
                && templates
                    .iter()
                    .zip(actuals)
                    .all(|(template, actual)| matches_template(template, actual, substitutions))
        }
        (DeclaredType::Fn(parameters, result), DeclaredType::Fn(actuals, actual_result)) => {
            compose_typeinfo::semantic::align_parameters(parameters, actuals).is_some_and(|pairs| {
                pairs
                    .into_iter()
                    .all(|pair| matches_template(&pair.expected.ty, &pair.actual.ty, substitutions))
            }) && matches_template(result, actual_result, substitutions)
        }
        _ => false,
    }
}
