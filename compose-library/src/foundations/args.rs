//! Runtime call arguments with source spans and optional names.
//!
//! Build [`Args`] at a call boundary, call [`Args::validate`] before binding,
//! then use its typed accessors to convert values and report argument errors at
//! the authored span.

use crate::{
    Value,
    diag::{At, SourceDiagnostic, SourceResult, Spanned, bail, error},
    foundations::{cast::FromValue, cast::IntoValue},
    gc::{Trace, UntypedRef},
};
use compose_syntax::Span;
use ecow::{EcoVec, eco_vec};

#[derive(Debug, Clone)]
pub struct Args {
    pub span: Span,
    items: EcoVec<Arg>,
}

impl Args {
    pub fn validate(&self) -> SourceResult<()> {
        let mut seen = std::collections::BTreeSet::new();
        let mut named = false;
        for item in &self.items {
            if let Some(name) = &item.name {
                named = true;
                if !seen.insert(name) {
                    bail!(item.value.span, "duplicate named argument `{name}`");
                }
            } else if named {
                bail!(
                    item.value.span,
                    "positional arguments must precede named arguments"
                );
            }
        }
        Ok(())
    }
    pub fn new<T: IntoValue>(span: Span, items: impl IntoIterator<Item = T>) -> Self {
        let items = items
            .into_iter()
            .map(|value| Arg {
                name: None,
                value: Spanned::new(value.into_value(), span),
            })
            .collect();
        Self { span, items }
    }
    pub fn push(&mut self, span: Span, value: Value) {
        self.items.push(Arg {
            name: None,
            value: Spanned::new(value, span),
        });
    }

    pub fn push_named(&mut self, name: impl Into<String>, span: Span, value: Value) {
        self.items.push(Arg {
            name: Some(name.into()),
            value: Spanned::new(value, span),
        });
    }

    pub fn spanned(mut self, span: Span) -> Args {
        if self.span.is_detached() {
            self.span = span;
        }
        self
    }

    pub fn eat<T>(&mut self) -> SourceResult<Option<T>>
    where
        T: FromValue<Spanned<Value>>,
    {
        for (i, item) in self.items.iter().enumerate() {
            if item.name.is_some() {
                // Only return positional args
                continue;
            }
            let value = self.items.remove(i).value;
            let span = value.span;
            return T::from_value(value).at(span).map(Some);
        }
        Ok(None)
    }

    pub fn expect<T>(&mut self, what: &str) -> SourceResult<T>
    where
        T: FromValue<Spanned<Value>>,
    {
        match self.eat()? {
            Some(v) => Ok(v),
            None => bail!(self.missing_argument(what)),
        }
    }

    /// Remove and convert the argument with the given name.
    ///
    /// If no such arg exists, then Ok(None) is returned
    pub fn named<T>(&mut self, name: &str) -> SourceResult<Option<T>>
    where
        T: FromValue<Spanned<Value>>,
    {
        self.validate()?;
        let mut found = None;

        for i in (0..self.items.len()).rev() {
            if self.items[i].name.as_deref() == Some(name) {
                let value = self.items.remove(i).value;
                let span = value.span;
                let casted = T::from_value(value).at(span)?;

                if found.is_none() {
                    found = Some(casted);
                }
            }
        }

        Ok(found)
    }

    /// Find and consume all castable positional arguments
    pub fn all<T>(&mut self) -> SourceResult<Vec<T>>
    where
        T: FromValue<Spanned<Value>>,
    {
        let mut vals = Vec::new();
        let mut errors = eco_vec![];

        self.items.retain(|item| {
            if item.name.is_some() {
                return true;
            }

            let span = item.value.span;
            let spanned = Spanned::new(std::mem::take(&mut item.value.value), span);
            match T::from_value(spanned).at(span) {
                Ok(v) => vals.push(v),
                Err(e) => errors.extend(e),
            }
            false
        });

        if !errors.is_empty() {
            return Err(errors);
        }

        Ok(vals)
    }

    fn missing_argument(&self, what: &str) -> SourceDiagnostic {
        // Missing named and positional parameters share the same contract-level diagnostic.
        error!(self.span, "missing argument `{}`", what)
    }

    /// Take out all arguments into a new instance.
    pub fn take(&mut self) -> Self {
        Self {
            span: self.span,
            items: std::mem::take(&mut self.items),
        }
    }

    /// Return an "unexpected argument" error if there is any remaining
    /// argument.
    pub fn finish(&self) -> SourceResult<()> {
        if let Some(arg) = self.items.first() {
            // Remaining named and positional values are both unexpected at this boundary.
            bail!(arg.value.span, "unexpected argument");
        }
        Ok(())
    }
}

#[derive(Debug, Clone)]
struct Arg {
    name: Option<String>,
    value: Spanned<Value>,
}

impl Trace for Args {
    fn visit_refs(&self, f: &mut dyn FnMut(UntypedRef)) {
        for arg in &self.items {
            arg.value.value.visit_refs(f);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Args;
    use crate::Value;
    use compose_syntax::Span;

    #[test]
    fn named_arguments_are_constructed_and_consumed_through_args() {
        let mut args = Args::new(Span::detached(), [Value::Int(1)]);
        args.push_named("limit", Span::detached(), Value::Int(2));

        assert_eq!(
            args.eat::<Value>().expect("positional argument"),
            Some(Value::Int(1))
        );
        assert_eq!(
            args.named::<Value>("limit").expect("named argument"),
            Some(Value::Int(2))
        );
        assert!(args.finish().is_ok());
    }

    #[test]
    fn validation_rejects_duplicate_names_and_late_positional_arguments() {
        let mut duplicate = Args::new(Span::detached(), [] as [Value; 0]);
        duplicate.push_named("value", Span::detached(), Value::Int(1));
        duplicate.push_named("value", Span::detached(), Value::Int(2));
        assert!(duplicate.validate().is_err());

        let mut late = Args::new(Span::detached(), [] as [Value; 0]);
        late.push_named("value", Span::detached(), Value::Int(1));
        late.push(Span::detached(), Value::Int(2));
        assert!(late.validate().is_err());
    }
}
