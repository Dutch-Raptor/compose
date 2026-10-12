//! Opt-in, thread-indented tracing used while diagnosing compiler behavior.

#![allow(
    clippy::print_stdout,
    reason = "this opt-in tracing facility deliberately writes human-readable events to stdout"
)]
use std::cell::RefCell;
use std::sync::LazyLock;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Instant;

use crate::id::AtomicIdAllocator;

/// Global toggle to enable or disable tracing.
pub static ENABLE_TRACE: LazyLock<AtomicBool> = LazyLock::new(|| AtomicBool::new(false));

thread_local! {
    static INDENT: RefCell<usize> = const { RefCell::new(0) };
}

crate::define_id! {
    /// Correlates one traced function entry with its matching exit event.
    struct TraceCallId;
}

/// Allocates trace-call identities across all threads in this process.
static TRACE_CALL_IDS: AtomicIdAllocator<TraceCallId> = AtomicIdAllocator::new();

/// Formats and prints one trace line using the calling thread's indentation.
///
/// `f` is called even when tracing is globally disabled; callers that need to
/// avoid formatting work should check [`ENABLE_TRACE`] first.
pub fn with_indent<F: FnOnce(usize) -> String>(f: F) {
    INDENT.with(|level| {
        let indent = *level.borrow();
        println!("{}", f(indent));
    });
}

fn indent_inc() {
    INDENT.with(|i| *i.borrow_mut() += 1);
}

fn indent_dec() {
    INDENT.with(|i| *i.borrow_mut() -= 1);
}

/// Guard that logs entry/exit of a function.
pub struct TraceFnGuard {
    name: &'static str,
    enabled: bool,
    start_time: Option<Instant>,
    call_id: TraceCallId,
}

impl TraceFnGuard {
    /// Logs function entry and returns a guard that logs matching exit on drop.
    ///
    /// Whether the guard is active is captured at construction, so changing
    /// [`ENABLE_TRACE`] later cannot unbalance per-thread indentation.
    pub fn new(name: &'static str, message: Option<&str>) -> Self {
        let enabled = ENABLE_TRACE.load(Ordering::Relaxed);
        let start_time = if enabled { Some(Instant::now()) } else { None };
        let call_id = TRACE_CALL_IDS.allocate();

        if enabled {
            with_indent(|i| {
                format!(
                    "{}[#{}]↳ Enter: {} {}",
                    "  ".repeat(i),
                    call_id,
                    name,
                    message.unwrap_or("")
                )
            });
            indent_inc();
        }

        Self {
            name,
            enabled,
            start_time,
            call_id,
        }
    }
}

impl Drop for TraceFnGuard {
    fn drop(&mut self) {
        if self.enabled {
            indent_dec();
            if let Some(start) = self.start_time {
                let duration = start.elapsed();
                with_indent(|i| {
                    format!(
                        "{}[#{}]↳ Exit:  {} (took {:.2?})",
                        "  ".repeat(i),
                        self.call_id,
                        self.name,
                        duration
                    )
                });
            } else {
                with_indent(|i| format!("{}↳ Exit:  {}", "  ".repeat(i), self.name));
            }
        }
    }
}

/// Macro to insert tracing into functions.
#[macro_export]
macro_rules! trace_fn {
    ($name:expr) => {
        let _trace_guard = $crate::TraceFnGuard::new($name, None);
    };
    ($name:expr, $($tt:tt)*) => {
        let _trace_guard = $crate::TraceFnGuard::new($name, Some(&format!($($tt)*)));
    };
}

#[macro_export]
/// Logs a message at the current trace indentation when tracing is enabled.
macro_rules! trace_log {
    ($($tt:tt)*) => {
        if $crate::ENABLE_TRACE.load(std::sync::atomic::Ordering::Relaxed) {
            $crate::with_indent(|i| format!(
                "{}      {}",
                "  ".repeat(i),
                format!($($tt)*),
            ));
        }
    };
}
