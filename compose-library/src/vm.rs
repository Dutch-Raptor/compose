use crate::diag::SourceResult;
use compose_library::Value;
use compose_library::engine::Engine;
use compose_library::foundations::args::Args;
use compose_library::foundations::types::Func;
use compose_library::gc::Heap;

pub trait Vm<'a> {
    fn heap(&self) -> &Heap;
    fn heap_mut(&mut self) -> &mut Heap;

    fn engine(&self) -> &Engine<'a>;
    fn engine_mut(&mut self) -> &mut Engine<'a>;

    fn call_func(&mut self, func: &Func, args: Args) -> SourceResult<Value>;
    fn type_argument(
        &self,
        parameter: compose_typeinfo::TypeParameterId,
    ) -> Option<compose_typeinfo::semantic::DeclaredType>;
    fn call_interface(
        &mut self,
        target: &compose_typeinfo::semantic::DeclaredType,
        interface: &compose_typeinfo::semantic::DeclaredType,
        mode: compose_typeinfo::EvidenceMode,
        name: &str,
        args: Args,
    ) -> SourceResult<Value>;

    /// Package a concrete value with a direct interface witness.
    fn coerce_interface(
        &mut self,
        value: Value,
        interface: &str,
        span: compose_syntax::Span,
    ) -> SourceResult<Value>;
}

#[cfg(test)]
mod tests {
    use compose_library::Vm;

    /// Make sure that Vm is dyn compatible.
    #[allow(dead_code)]
    fn dyn_compatible(_vm: &mut dyn Vm) {}
}
