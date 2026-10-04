//! Conservative overlap and finite, symbolic reserved-witness analysis.
use crate::{EvidenceMode, InterfaceImplementation, TypeExpr, TypeParameterId};
use std::collections::BTreeMap;

type Substitutions<V, E> = BTreeMap<TypeParameterId, TypeExpr<V, E>>;

/// Substitute rigid parameters recursively, retaining application identity.
pub fn substitute<V: Clone, E: Clone>(
    ty: &TypeExpr<V, E>,
    bindings: &Substitutions<V, E>,
) -> TypeExpr<V, E> {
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
        _ => {}
    }
}

fn freshen<V: Clone, E: Clone>(
    ty: &TypeExpr<V, E>,
    names: &mut Substitutions<V, E>,
) -> TypeExpr<V, E> {
    parameters(ty, &mut |id| {
        names
            .entry(id)
            .or_insert_with(|| TypeExpr::Param(TypeParameterId::fresh()));
    });
    substitute(ty, names)
}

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
            x.len() == y.len()
                && x.iter().zip(y).all(|(a, b)| {
                    a.mode == b.mode && a.name == b.name && unify(&a.ty, &b.ty, bindings)
                })
                && unify(a, b, bindings)
        }
        _ => false,
    }
}

/// Match both slots together: a repeated binder has the same value in each slot.
pub fn implementations_overlap<V: Clone + Eq, E: Clone + Eq>(
    a: &InterfaceImplementation<TypeExpr<V, E>>,
    b: &InterfaceImplementation<TypeExpr<V, E>>,
) -> bool {
    let mut names = BTreeMap::new();
    let target = freshen(&b.target, &mut names);
    let interface = freshen(&b.interface, &mut names);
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

struct Search<'a, V, E> {
    rules: &'a [InterfaceImplementation<TypeExpr<V, E>>],
    remaining: usize,
    exhausted: bool,
}

impl<V: Clone + Eq, E: Clone + Eq> Search<'_, V, E> {
    fn prove(
        &mut self,
        target: &TypeExpr<V, E>,
        interface: &TypeExpr<V, E>,
        mode: EvidenceMode,
        bindings: Substitutions<V, E>,
        active: &mut Vec<(TypeExpr<V, E>, TypeExpr<V, E>, EvidenceMode)>,
    ) -> Vec<Substitutions<V, E>> {
        if self.remaining == 0 || active.len() >= 64 {
            self.exhausted = true;
            return vec![];
        }
        self.remaining -= 1;
        let goal_interface = substitute(interface, &bindings);
        let goal_target = substitute(target, &bindings);
        let goal = (goal_target.clone(), goal_interface.clone(), mode);
        if active.contains(&goal) {
            return vec![];
        }
        active.push(goal.clone());
        let mut solutions = Vec::new();
        if mode == EvidenceMode::Dynamic && matches!(goal_interface, TypeExpr::App(_, _)) {
            let mut forwarding = bindings.clone();
            if unify(&goal_target, &goal_interface, &mut forwarding) {
                solutions.push(forwarding);
            }
        }
        for rule in self.rules {
            let mut names = BTreeMap::new();
            let rule_target = freshen(&rule.target, &mut names);
            let rule_interface = freshen(&rule.interface, &mut names);
            let requirements: Vec<_> = rule
                .bounds
                .iter()
                .map(|(t, i, m)| (freshen(t, &mut names), freshen(i, &mut names), *m))
                .collect();
            let mut selected = bindings.clone();
            if !unify(&goal_target, &rule_target, &mut selected)
                || !unify(&goal_interface, &rule_interface, &mut selected)
            {
                continue;
            }
            let mut partial = vec![selected];
            for (t, i, m) in requirements {
                partial = partial
                    .into_iter()
                    .flat_map(|s| self.prove(&t, &i, m, s, active))
                    .collect();
                if partial.is_empty() {
                    break;
                }
            }
            solutions.extend(partial);
        }
        active.pop();
        solutions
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
        let mut search = Search {
            rules: implementations,
            remaining: 4096,
            exhausted: false,
        };
        if !search
            .prove(
                &interface,
                &interface,
                EvidenceMode::Concrete,
                BTreeMap::new(),
                &mut Vec::new(),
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
            bounds: vec![(
                u.clone(),
                T::App(from.clone(), vec![t]),
                EvidenceMode::Concrete,
            )],
        };
        let reserved = T::App(into.clone(), vec![T::Param(TypeParameterId::fresh())]);
        assert!(reserved_conflicts([reserved.clone()], &[blanket.clone()]).is_empty());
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
        assert!(reserved_conflicts([reserved], &[blanket, legal]).is_empty());
    }
}
