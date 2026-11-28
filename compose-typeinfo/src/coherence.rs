//! Conservative overlap and finite, symbolic reserved-witness analysis.
//!
//! Use [`implementations_overlap`] while registering implementations and
//! [`reserved_conflicts`] after assembling a complete implementation graph. An
//! inconclusive bounded proof is reported separately from a proven conflict so
//! callers can preserve conservative coherence.
use crate::{EvidenceMode, InterfaceImplementation, TypeExpr, TypeParameterId};
use std::collections::BTreeMap;

type Substitutions<V, E> = BTreeMap<TypeParameterId, TypeExpr<V, E>>;

/// A normalized evidence obligation tracked while the proof search is active.
#[derive(Clone, PartialEq, Eq)]
struct ProofGoal<V, E> {
    target: TypeExpr<V, E>,
    interface: TypeExpr<V, E>,
    mode: EvidenceMode,
}

/// A rule whose head matched a goal, ready for its prerequisites to be proved.
struct RuleApplication<V, E> {
    requirements: Vec<ProofGoal<V, E>>,
    bindings: Substitutions<V, E>,
}

/// Maximum number of goals considered while proving one reserved pair.
const SEARCH_BUDGET: usize = 4096;
/// Maximum number of nested, distinct goals in one proof branch.
const MAX_PROOF_DEPTH: usize = 64;

/// Substitute rigid parameters recursively, retaining application identity.
pub fn substitute<V: Clone, E: Clone>(
    ty: &TypeExpr<V, E>,
    bindings: &Substitutions<V, E>,
) -> TypeExpr<V, E> {
    /// Follow substitutions transitively without recursing through a cycle.
    fn walk<V: Clone, E: Clone>(
        ty: &TypeExpr<V, E>,
        bindings: &Substitutions<V, E>,
        active: &mut Vec<TypeParameterId>,
    ) -> TypeExpr<V, E> {
        match ty {
            TypeExpr::Param(id) => {
                let Some(replacement) = bindings.get(id) else {
                    return ty.clone();
                };
                if active.contains(id) {
                    return ty.clone();
                }
                active.push(*id);
                let result = walk(replacement, bindings, active);
                active.pop();
                result
            }
            TypeExpr::App(name, args) => TypeExpr::App(
                name.clone(),
                args.iter().map(|t| walk(t, bindings, active)).collect(),
            ),
            TypeExpr::Fn(args, result) => TypeExpr::Fn(
                args.iter()
                    .map(|p| p.map_type(walk(&p.ty, bindings, active)))
                    .collect(),
                Box::new(walk(result, bindings, active)),
            ),
            TypeExpr::Projection(projection) => TypeExpr::Projection(Box::new(
                projection.map(|component| walk(component, bindings, active)),
            )),
            _ => ty.clone(),
        }
    }
    walk(ty, bindings, &mut Vec::new())
}

/// Visit all binder occurrences, including nested function signatures.
pub fn parameters<V, E>(ty: &TypeExpr<V, E>, visit: &mut impl FnMut(TypeParameterId)) {
    match ty {
        TypeExpr::Param(id) => visit(*id),
        TypeExpr::App(_, args) => {
            for arg in args {
                parameters(arg, visit);
            }
        }
        TypeExpr::Fn(args, result) => {
            for arg in args {
                parameters(&arg.ty, visit);
            }
            parameters(result, visit);
        }
        TypeExpr::Projection(projection) => {
            for component in projection.components() {
                parameters(component, visit);
            }
        }
        _ => {}
    }
}

/// Replace every parameter with a fresh ID, reusing replacements across calls.
///
/// A caller uses one `replacements` map for every part of a rule so repeated
/// parameters retain their identity across its target, interface, and bounds.
fn replace_parameters_with_fresh_ids<V: Clone, E: Clone>(
    ty: &TypeExpr<V, E>,
    replacements: &mut Substitutions<V, E>,
) -> TypeExpr<V, E> {
    parameters(ty, &mut |id| {
        replacements
            .entry(id)
            .or_insert_with(|| TypeExpr::Param(TypeParameterId::fresh()));
    });
    substitute(ty, replacements)
}

/// Unify two types by extending `bindings` with compatible parameter values.
///
/// The strategy substitutes known bindings first, rejects recursive parameter
/// bindings with an occurs check, and then unifies applications and functions
/// structurally. A failed attempt may have extended `bindings`; callers must
/// discard those bindings when this returns `false`.
fn unify<V: Clone + Eq, E: Clone + Eq>(
    a: &TypeExpr<V, E>,
    b: &TypeExpr<V, E>,
    bindings: &mut Substitutions<V, E>,
) -> bool {
    let a = substitute(a, bindings);
    let b = substitute(b, bindings);
    if a == b {
        return true;
    }
    match (&a, &b) {
        (TypeExpr::Param(id), ty) | (ty, TypeExpr::Param(id)) => {
            let mut recursive = false;
            parameters(ty, &mut |p| recursive |= p == *id);
            if recursive {
                return false;
            }
            bindings.insert(*id, ty.clone());
            true
        }
        (TypeExpr::App(a, x), TypeExpr::App(b, y)) => {
            a == b && x.len() == y.len() && x.iter().zip(y).all(|(a, b)| unify(a, b, bindings))
        }
        (TypeExpr::Fn(x, a), TypeExpr::Fn(y, b)) => {
            crate::semantic::align_parameters(x, y).is_some_and(|pairs| {
                pairs
                    .into_iter()
                    .all(|pair| unify(&pair.expected.ty, &pair.actual.ty, bindings))
            }) && unify(a, b, bindings)
        }
        _ => false,
    }
}

/// Match both slots together: a repeated binder has the same value in each slot.
pub fn implementations_overlap<V: Clone + Eq, E: Clone + Eq>(
    a: &InterfaceImplementation<TypeExpr<V, E>>,
    b: &InterfaceImplementation<TypeExpr<V, E>>,
) -> bool {
    let mut replacements = BTreeMap::new();
    let target = replace_parameters_with_fresh_ids(&b.target, &mut replacements);
    let interface = replace_parameters_with_fresh_ids(&b.interface, &mut replacements);
    let mut bindings = BTreeMap::new();
    unify(&a.target, &target, &mut bindings) && unify(&a.interface, &interface, &mut bindings)
}

/// Result of checking all reserved existential forwarding pairs.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReservedConflict<T> {
    /// A finite full witness would override packaged existential behavior.
    Proven(T),
    /// The bounded analysis could not establish coherence.
    Unverified(T),
}

/// Bounded depth-first search for evidence proofs and their substitutions.
struct Search<'a, V, E> {
    rules: &'a [InterfaceImplementation<TypeExpr<V, E>>],
    remaining_steps: usize,
    exhausted: bool,
    active: Vec<ProofGoal<V, E>>,
}

impl<V: Clone + Eq, E: Clone + Eq> Search<'_, V, E> {
    /// Start an independent bounded search over the available evidence rules.
    const fn new(rules: &[InterfaceImplementation<TypeExpr<V, E>>]) -> Search<'_, V, E> {
        Search {
            rules,
            remaining_steps: SEARCH_BUDGET,
            exhausted: false,
            active: Vec::new(),
        }
    }

    /// Prove one evidence goal and return every consistent substitution found.
    ///
    /// The search normalizes and enters the goal, explores the available proof
    /// strategies, and then removes the goal from the active branch.
    fn prove(
        &mut self,
        target: &TypeExpr<V, E>,
        interface: &TypeExpr<V, E>,
        mode: EvidenceMode,
        bindings: &Substitutions<V, E>,
    ) -> Vec<Substitutions<V, E>> {
        let Some(goal) = self.enter_goal(target, interface, mode, bindings) else {
            return Vec::new();
        };

        let solutions = self.prove_active_goal(&goal, bindings);
        self.leave_goal(&goal);
        solutions
    }

    /// Normalize and activate a goal if the branch can still explore it.
    ///
    /// Entering consumes one search step. Budget or depth exhaustion marks the
    /// whole search unverified, while a cycle merely closes the current branch.
    fn enter_goal(
        &mut self,
        target: &TypeExpr<V, E>,
        interface: &TypeExpr<V, E>,
        mode: EvidenceMode,
        bindings: &Substitutions<V, E>,
    ) -> Option<ProofGoal<V, E>> {
        if self.remaining_steps == 0 || self.active.len() >= MAX_PROOF_DEPTH {
            self.exhausted = true;
            return None;
        }
        self.remaining_steps -= 1;

        let goal = ProofGoal {
            target: substitute(target, bindings),
            interface: substitute(interface, bindings),
            mode,
        };
        if self.active.contains(&goal) {
            return None;
        }
        self.active.push(goal.clone());
        Some(goal)
    }

    /// Remove the most recently entered goal after its proof strategies finish.
    fn leave_goal(&mut self, goal: &ProofGoal<V, E>) {
        debug_assert!(self.active.last() == Some(goal));
        self.active.pop();
    }

    /// Combine the built-in forwarding proof with proofs from declared rules.
    fn prove_active_goal(
        &mut self,
        goal: &ProofGoal<V, E>,
        bindings: &Substitutions<V, E>,
    ) -> Vec<Substitutions<V, E>> {
        let mut solutions = Vec::new();
        if let Some(forwarding) = Self::prove_by_forwarding(goal, bindings) {
            solutions.push(forwarding);
        }
        let rules = self.rules;
        for rule in rules {
            solutions.extend(self.prove_with_rule(rule, goal, bindings));
        }
        solutions
    }

    /// Prove dynamic applied-interface evidence by unifying its two type slots.
    fn prove_by_forwarding(
        goal: &ProofGoal<V, E>,
        bindings: &Substitutions<V, E>,
    ) -> Option<Substitutions<V, E>> {
        if goal.mode != EvidenceMode::Dynamic || !matches!(goal.interface, TypeExpr::App(_, _)) {
            return None;
        }

        let mut forwarding = bindings.clone();
        unify(&goal.target, &goal.interface, &mut forwarding).then_some(forwarding)
    }

    /// Match one declared rule and recursively prove all of its prerequisites.
    fn prove_with_rule(
        &mut self,
        rule: &InterfaceImplementation<TypeExpr<V, E>>,
        goal: &ProofGoal<V, E>,
        bindings: &Substitutions<V, E>,
    ) -> Vec<Substitutions<V, E>> {
        let Some(application) = Self::match_rule(rule, goal, bindings) else {
            return Vec::new();
        };
        self.prove_rule_requirements(application)
    }

    /// Instantiate a rule independently and match its head against a goal.
    ///
    /// One replacement map is shared across the entire rule so its parameter
    /// relationships survive instantiation. Matching both head slots then
    /// produces the initial bindings used to prove its prerequisites.
    fn match_rule(
        rule: &InterfaceImplementation<TypeExpr<V, E>>,
        goal: &ProofGoal<V, E>,
        bindings: &Substitutions<V, E>,
    ) -> Option<RuleApplication<V, E>> {
        let mut replacements = BTreeMap::new();
        let rule_target = replace_parameters_with_fresh_ids(&rule.target, &mut replacements);
        let rule_interface = replace_parameters_with_fresh_ids(&rule.interface, &mut replacements);
        let requirements = rule
            .bounds
            .iter()
            .map(|(target, interface, mode)| ProofGoal {
                target: replace_parameters_with_fresh_ids(target, &mut replacements),
                interface: replace_parameters_with_fresh_ids(interface, &mut replacements),
                mode: *mode,
            })
            .collect();
        let mut selected = bindings.clone();
        if !unify(&goal.target, &rule_target, &mut selected)
            || !unify(&goal.interface, &rule_interface, &mut selected)
        {
            return None;
        }
        Some(RuleApplication {
            requirements,
            bindings: selected,
        })
    }

    /// Prove rule prerequisites in order, carrying every partial substitution.
    ///
    /// Each requirement can branch into several substitutions. Those branches
    /// become the inputs to the next requirement; an empty set rejects the rule.
    fn prove_rule_requirements(
        &mut self,
        application: RuleApplication<V, E>,
    ) -> Vec<Substitutions<V, E>> {
        let mut partial = vec![application.bindings];
        for requirement in application.requirements {
            partial = partial
                .into_iter()
                .flat_map(|bindings| {
                    self.prove(
                        &requirement.target,
                        &requirement.interface,
                        requirement.mode,
                        &bindings,
                    )
                })
                .collect();
            if partial.is_empty() {
                break;
            }
        }
        partial
    }
}

/// Reject induced full evidence for `(I<Args>, I<Args>)`, without excluding
/// blanket substitutions or relying on a particular interface's spelling.
pub fn reserved_conflicts<V: Clone + Eq, E: Clone + Eq>(
    interfaces: impl IntoIterator<Item = TypeExpr<V, E>>,
    implementations: &[InterfaceImplementation<TypeExpr<V, E>>],
) -> Vec<ReservedConflict<TypeExpr<V, E>>> {
    let mut conflicts = Vec::new();
    for interface in interfaces {
        let mut search = Search::new(implementations);
        if !search
            .prove(
                &interface,
                &interface,
                EvidenceMode::Concrete,
                &BTreeMap::new(),
            )
            .is_empty()
        {
            conflicts.push(ReservedConflict::Proven(interface));
        } else if search.exhausted {
            conflicts.push(ReservedConflict::Unverified(interface));
        }
    }
    conflicts
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::TypeName;
    use crate::semantic::DeclaredType as T;

    #[test]
    fn identity_conversion_does_not_overlap_distinct_source_target() {
        let p = T::Param(TypeParameterId::fresh());
        let from = TypeName::new("From");
        let identity = InterfaceImplementation {
            target: p.clone(),
            interface: T::App(from.clone(), vec![p]),
            bounds: vec![],
        };
        let other = InterfaceImplementation {
            target: T::Str,
            interface: T::App(from, vec![T::Int]),
            bounds: vec![],
        };
        assert!(!implementations_overlap(&identity, &other));
    }

    #[test]
    fn blanket_induced_reserved_conflict_uses_shared_arguments() {
        let from = TypeName::new("From");
        let into = TypeName::new("Into");
        let t = T::Param(TypeParameterId::fresh());
        let u = T::Param(TypeParameterId::fresh());
        let blanket = InterfaceImplementation {
            target: t.clone(),
            interface: T::App(into.clone(), vec![u.clone()]),
            bounds: vec![(u, T::App(from.clone(), vec![t]), EvidenceMode::Concrete)],
        };
        let reserved = T::App(into.clone(), vec![T::Param(TypeParameterId::fresh())]);
        assert_eq!(
            reserved_conflicts([reserved.clone()], std::slice::from_ref(&blanket)),
            Vec::new()
        );
        let forbidden = InterfaceImplementation {
            target: T::Str,
            interface: T::App(from.clone(), vec![T::App(into.clone(), vec![T::Str])]),
            bounds: vec![],
        };
        assert!(matches!(
            reserved_conflicts([reserved.clone()], &[blanket.clone(), forbidden]).as_slice(),
            [ReservedConflict::Proven(_)]
        ));
        let legal = InterfaceImplementation {
            target: T::Str,
            interface: T::App(from, vec![T::App(into, vec![T::Int])]),
            bounds: vec![],
        };
        assert_eq!(
            reserved_conflicts([reserved], &[blanket, legal]),
            Vec::new()
        );
    }
}
