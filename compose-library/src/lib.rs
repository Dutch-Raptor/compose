//! Runtime services and native-library definitions used to host Compose programs.
//!
//! [`Library`] owns the values and checked declarations available to a program.
//! [`World`] supplies sources and I/O, while [`Vm`] is the interface native
//! functions use to allocate values and call Compose code. Embedders normally
//! implement `World`, start with [`Library::default`], and pass both to the static
//! checker or evaluator rather than using the lower-level modules directly.
//!
//! The [`foundations`] module defines built-in values and functions, [`gc`] owns
//! managed allocation, and [`diag`] provides diagnostics suitable for CLI or
//! editor presentation.
//!
//! # Example
//!
//! ```
//! use compose_library::Library;
//!
//! let library = Library::default();
//! assert!(library.type_info.types().next().is_some());
//! ```

// Workaround to refer to self as compose_library instead of crate. Needed for some macros
extern crate self as compose_library;
pub mod diag;
pub mod engine;
pub mod foundations;
pub mod gc;
pub mod interfaces;
pub mod repr;
pub mod sink;
pub mod vm;
pub mod world;

use compose_library::{
    foundations::global_funcs::{assert, panic, print, println},
    foundations::iterator::IterValue,
    foundations::module::Module,
    foundations::scope::Scope,
    foundations::type_info::standard_type_info,
    foundations::types::{Boxed, Func, MapValue, RangeValue, Str, Type, VecValue},
    gc::{Trace, UntypedRef},
};
use compose_typeinfo::TypeInfoRegistry;
pub use diag::{SourceDiagnostic, SourceResult};
pub use foundations::Value;
use std::fmt::Debug;
pub use vm::Vm;
pub use world::World;
mod namespace;
pub use namespace::{GlobalKind, ResolutionEnvironment};

#[derive(Clone)]
pub struct Library {
    implementation_scopes: std::collections::BTreeMap<compose_typeinfo::ImplementationId, Scope>,
    type_owners: std::collections::HashMap<compose_typeinfo::TypeName, String>,
    /// The module containing global functions, types, and values.
    pub global: Module,
    /// Static type metadata for the standard library/runtime surface.
    pub type_info: TypeInfoRegistry,
}

impl Default for Library {
    fn default() -> Self {
        let mut global = Scope::new_lexical();

        global.define_func::<assert>();
        global.define_func::<panic>();
        global.define_func::<print>();
        global.define_func::<println>();
        global.define_type::<i64>();
        global.define_type::<bool>();
        global.define_type::<Type>();
        global.define_type::<IterValue>();
        global.define_type::<Func>();
        global.define_type::<Boxed>();
        global.define_type::<Str>();
        global.define_type::<MapValue>();
        global.define_type::<VecValue>();
        global.define_type::<RangeValue>();
        global.define("Int", Type::of::<i64>());
        global.define("Bool", Type::of::<bool>());
        global.define("Unit", Type::of::<foundations::types::UnitValue>());
        global.define("Display", Type::class("Display".into(), vec![]));

        global.define("std", Module::new("std", global.clone()));

        let type_info = standard_type_info();
        let type_owners = type_info
            .types()
            .map(|(_, t)| (t.definition().identity.clone(), "compose_library".into()))
            .collect();
        let mut library = Library {
            implementation_scopes: Default::default(),
            type_owners,
            global: Module::new("global", global),
            type_info,
        };
        library.type_owners.insert(
            compose_typeinfo::semantic::display_identity(),
            "compose_core".into(),
        );
        interfaces::install_conversions(&mut library);
        interfaces::install_equality(&mut library);
        let standard = Module::new("std", library.global.scope().clone());
        library.global.scope_mut().define("std", standard);
        library
    }
}

impl Library {
    /// Publish one native declaration to both execution and checking.
    pub fn define_native_type<T: foundations::types::NativeType>(&mut self) {
        let definition = T::definition();
        let ty = T::type_expression(&definition);
        self.type_info
            .register_type(T::NAME, definition, ty)
            .expect("native type declaration must be valid");
        self.global.scope_mut().define_type::<T>();
        self.type_owners.insert(
            T::identity(),
            std::any::type_name::<T>()
                .split("::")
                .next()
                .unwrap_or("native")
                .into(),
        );
    }

    /// Runtime-only functions remain explicitly absent from checked signatures.
    pub fn define_native_function<T: foundations::types::func::NativeFunc>(&mut self) {
        let data = T::data();
        if let Some(signature) = data.signature() {
            self.type_info
                .register_function(data.name, signature.clone())
                .expect("native function declaration must be valid");
        }
        self.global.scope_mut().define_func::<T>();
    }

    pub fn empty() -> Self {
        let mut registry = compose_typeinfo::TypeInfoBuilder::new();
        let equality = compose_typeinfo::semantic::partial_eq_definition();
        let application = compose_typeinfo::semantic::DeclaredType::App(
            equality.identity.clone(),
            equality
                .parameters
                .iter()
                .copied()
                .map(compose_typeinfo::semantic::DeclaredType::Param)
                .collect(),
        );
        registry.add_type("PartialEq", equality, application);
        let display = compose_typeinfo::semantic::display_identity();
        let display_type = compose_typeinfo::semantic::DeclaredType::App(display.clone(), vec![]);
        registry.add_type(
            "Display",
            compose_typeinfo::semantic::display_definition(),
            display_type.clone(),
        );
        for target in [
            compose_typeinfo::semantic::DeclaredType::Int,
            compose_typeinfo::semantic::DeclaredType::Bool,
            compose_typeinfo::semantic::DeclaredType::Str,
            compose_typeinfo::semantic::DeclaredType::Unit,
        ] {
            registry.add_implementation(compose_typeinfo::InterfaceImplementation {
                target,
                interface: display_type.clone(),
                bounds: vec![],
            });
        }
        let mut library = Self {
            implementation_scopes: Default::default(),
            type_owners: Default::default(),
            global: Module::new("std", Scope::new_lexical()),
            type_info: registry.finish().expect("core interface declarations"),
        };
        library.type_owners.insert(
            compose_typeinfo::semantic::display_identity(),
            "compose_core".into(),
        );
        library
            .global
            .scope_mut()
            .define("Display", Type::class("Display".into(), vec![]));
        interfaces::install_equality(&mut library);
        library
    }
}

impl Debug for Library {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Library")
    }
}

impl Trace for Library {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for scope in self.implementation_scopes.values() {
            scope.visit_refs(f);
        }
        self.global.visit_refs(f);
    }
}
