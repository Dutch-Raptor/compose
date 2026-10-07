//! Call frames and traced runtime state rooted in each frame.

use crate::Machine;
use compose_library::Library;
use compose_library::foundations::scope::{Binding, Scopes, VariableAccessError};
use compose_library::gc::{Trace, UntypedRef};
use std::fmt::{Debug, Formatter};

#[derive(Clone)]
/// Call-frame stack with one directly accessible current frame.
pub struct StackFrames<'a> {
    pub(crate) top: StackFrame<'a>,
    frames: Vec<StackFrame<'a>>,
    library: Option<&'a Library>,
}

impl Debug for StackFrames<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("StackFrames")
            .field("top", &self.top)
            .field("frames", &self.frames)
            .finish()
    }
}

impl<'a> StackFrames<'a> {
    /// Creates a root frame whose scopes can fall back to `library`.
    pub fn new(library: Option<&'a Library>) -> Self {
        Self {
            top: StackFrame::new(library),
            frames: vec![],
            library,
        }
    }

    /// Pushes the current frame and installs a fresh, isolated frame.
    pub fn enter(&mut self) {
        let new_frame = StackFrame::new(self.library);
        self.frames
            .push(std::mem::replace(&mut self.top, new_frame))
    }

    /// Restores the most recently pushed frame.
    ///
    /// # Panics
    ///
    /// Panics when no matching [`Self::enter`] is active.
    pub fn exit(&mut self) {
        self.top = self.frames.pop().expect("Frame stack underflow");
    }

    /// Looks up a binding in the current frame's scope stack.
    pub fn get(&self, name: &str) -> Result<&Binding, VariableAccessError> {
        self.top.scopes.get(name)
    }

    /// Mutably looks up a binding in the current frame's scope stack.
    pub fn get_mut(&mut self, name: &str) -> Result<&mut Binding, VariableAccessError> {
        self.top.scopes.get_mut(name)
    }
}

impl Trace for StackFrames<'_> {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        self.top.visit_refs(f);
        for frame in &self.frames {
            frame.visit_refs(f);
        }
        if let Some(lib) = self.library {
            lib.visit_refs(f)
        }
    }
}

#[derive(Debug, Clone)]
/// Runtime state isolated to one call frame.
pub struct StackFrame<'a> {
    /// Concrete substitutions for generic binders in this invocation.
    pub type_parameters: std::collections::BTreeMap<
        compose_typeinfo::TypeParameterId,
        compose_typeinfo::semantic::DeclaredType,
    >,
    /// Lexical and flow scopes visible inside the frame.
    pub scopes: Scopes<'a>,
    tracked: Vec<UntypedRef>,
}

impl<'a> StackFrame<'a> {
    fn new(library: Option<&'a Library>) -> StackFrame<'a> {
        Self {
            type_parameters: Default::default(),
            scopes: Scopes::new(library),
            tracked: vec![],
        }
    }
}

#[derive(Debug, Clone, Copy)]
/// Opaque checkpoint into a frame's temporary GC roots.
pub struct TrackMarker(usize);

impl<'a> StackFrame<'a> {
    /// Adds every heap reference reachable from `value` as a temporary GC root.
    pub fn track(&mut self, value: &impl Trace) {
        value.visit_refs(&mut |key| self.tracked.push(key));
    }

    /// Captures the current end of the temporary-root list.
    pub fn marker(&self) -> TrackMarker {
        TrackMarker(self.tracked.len())
    }

    /// Removes roots added after `marker`.
    ///
    /// The marker must originate from this frame.
    pub fn forget(&mut self, marker: TrackMarker) {
        self.tracked.truncate(marker.0);
    }
}

impl Trace for StackFrame<'_> {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for ref_ in &self.tracked {
            f(*ref_);
        }
        self.scopes.visit_refs(f);
    }
}

/// Fluent extension for temporarily rooting a traceable value in a machine.
pub trait Tracked {
    /// Temporarily track this value as a GC Root
    fn track_tmp_root(self, vm: &mut Machine) -> Self;
}

impl<T> Tracked for T
where
    T: Trace,
{
    fn track_tmp_root(self, vm: &mut Machine) -> Self {
        vm.track_tmp_root(&self);
        self
    }
}

/// Applies [`Tracked::track_tmp_root`] to a successful optional/result value.
pub trait TrackedContainer {
    /// Roots the contained success value and preserves the container shape.
    fn track_tmp_root(self, vm: &mut Machine) -> Self;
}

impl<T, E> TrackedContainer for Result<T, E>
where
    T: Tracked,
{
    fn track_tmp_root(self, vm: &mut Machine) -> Self {
        self.map(|x| x.track_tmp_root(vm))
    }
}

impl<T> TrackedContainer for Option<T>
where
    T: Tracked,
{
    fn track_tmp_root(self, vm: &mut Machine) -> Self {
        self.map(|x| x.track_tmp_root(vm))
    }
}
