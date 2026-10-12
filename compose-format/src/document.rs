//! A small document algebra: groups flatten when they fit, nests indent breaks.
#[derive(Clone)]
pub(crate) enum Doc {
    /// Text that participates in indentation and width accounting.
    Text(String),
    /// Source text copied verbatim from a formatting-disabled region.
    Raw(String),
    /// A conditional break rendered as its text when the enclosing group fits.
    Line(&'static str),
    /// An unconditional line break.
    Hard,
    /// Documents rendered in sequence.
    Concat(Vec<Self>),
    /// A document indented one level whenever it breaks.
    Nest(Box<Self>),
    /// A document flattened when it fits within its width limit.
    Group(Box<Self>, usize),
    /// Text emitted only when the enclosing group breaks.
    Broken(&'static str),
}

impl Doc {
    /// Creates width-accounted text.
    pub(crate) fn text(text: impl Into<String>) -> Self {
        Self::Text(text.into())
    }
    /// Concatenates documents without adding separators.
    pub(crate) fn concat(parts: impl IntoIterator<Item = Self>) -> Self {
        Self::Concat(parts.into_iter().collect())
    }
    /// Indents this document by one level on broken lines.
    pub(crate) fn nest(self) -> Self {
        Self::Nest(Box::new(self))
    }
    /// Selects flat or broken rendering using the supplied width limit.
    pub(crate) fn group(self, width: usize) -> Self {
        Self::Group(Box::new(self), width)
    }

    /// Reports whether every continuation must begin on a new line.
    pub(crate) fn ends_hard(&self) -> bool {
        match self {
            Self::Hard => true,
            Self::Raw(text) => text.ends_with('\n'),
            Self::Concat(parts) => parts.last().is_some_and(Self::ends_hard),
            Self::Nest(doc) | Self::Group(doc, _) => doc.ends_hard(),
            _ => false,
        }
    }

    /// Computes the width of the fully flattened document, if flattening is valid.
    fn flat_width(&self) -> Option<usize> {
        match self {
            Self::Text(text) if !text.contains(['\n', '\r']) => Some(text.chars().count()),
            Self::Text(_) | Self::Raw(_) | Self::Hard => None,
            Self::Line(text) => Some(text.len()),
            Self::Concat(parts) => parts
                .iter()
                .try_fold(0usize, |n, doc| n.checked_add(doc.flat_width()?)),
            Self::Nest(doc) | Self::Group(doc, _) => doc.flat_width(),
            Self::Broken(_) => Some(0),
        }
    }
}

/// Renders a document with the requested page width and newline convention.
pub(crate) fn render(doc: &Doc, width: usize, newline: &str) -> String {
    /// Stateful document writer tracking the current output column.
    struct Writer<'a> {
        /// Rendered output accumulated so far.
        out: String,
        /// Display column after the most recently written character.
        column: usize,
        /// Maximum preferred output width.
        width: usize,
        /// Newline sequence inherited from the source file.
        newline: &'a str,
        /// Whether the next text requires indentation.
        at_start: bool,
    }
    impl Writer<'_> {
        /// Writes text, inserting indentation at the start of a line.
        fn write(&mut self, text: &str, indent: usize) {
            if text.is_empty() {
                return;
            }
            if self.at_start {
                self.out.extend(std::iter::repeat_n(' ', indent));
                self.column = indent;
                self.at_start = false;
            }
            self.out.push_str(text);
            if let Some((_, last)) = text.rsplit_once('\n') {
                self.column = last.chars().count();
                self.at_start = last.is_empty();
            } else {
                self.column += text.chars().count();
            }
        }
        /// Starts a new output line.
        fn line(&mut self) {
            self.out.push_str(self.newline);
            self.column = 0;
            self.at_start = true;
        }
        /// Renders one document recursively in flat or broken mode.
        fn doc(&mut self, doc: &Doc, indent: usize, flat: bool) {
            match doc {
                Doc::Text(text) => self.write(text, indent),
                Doc::Raw(text) => {
                    self.out.push_str(text);
                    self.column = text.rsplit_once('\n').map_or_else(
                        || self.column + text.chars().count(),
                        |(_, last)| last.chars().count(),
                    );
                    self.at_start = text.ends_with('\n');
                }
                Doc::Line(text) if flat => self.write(text, indent),
                Doc::Line(_) | Doc::Hard => self.line(),
                Doc::Concat(parts) => {
                    for part in parts {
                        self.doc(part, indent, flat);
                    }
                }
                Doc::Nest(doc) => self.doc(doc, indent + 4, flat),
                Doc::Group(doc, limit) => {
                    let fits = doc.flat_width().is_some_and(|n| {
                        n + if self.at_start { indent } else { self.column }
                            <= self.width.min(*limit)
                    });
                    self.doc(doc, indent, flat || fits);
                }
                Doc::Broken(text) if !flat => self.write(text, indent),
                Doc::Broken(_) => {}
            }
        }
    }
    let mut writer = Writer {
        out: String::new(),
        column: 0,
        width,
        newline,
        at_start: true,
    };
    writer.doc(doc, 0, false);
    writer.out
}
