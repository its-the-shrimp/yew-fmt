//! Library interface of [`yew-fmt`](https://github.com/schvv31n/yew-fmt), a code formatter for
//! the HTML in [`yew::html!`](https://docs.rs/yew/latest/yew/macro.html.html) and
//! [`yew::html_nested!`](https://docs.rs/yew/latest/yew/macro.html_nested.html).
//!
//! Only the contents of those macros (and the inline CSS in them) are reformatted, the rest of
//! the code is left as is. The command-line tool runs `rustfmt` first; to get the same output,
//! pass code already formatted by `rustfmt` to this library.
//!
//! ```
//! let source = "fn view() -> Html {\n    html! { <div><p>{ \"hi\" }</p></div> }\n}\n";
//! let formatted = yew_fmt::format_file_source(source, &yew_fmt::Config::default()).unwrap();
//! assert_eq!(
//!     formatted,
//!     r#"fn view() -> Html {
//!     html! {
//!         <div>
//!             <p>{ "hi" }</p>
//!         </div>
//!     }
//! }
//! "#
//! );
//! ```
//!
//! To format many files, create one [`Formatter`] and reuse it: it keeps its buffers between
//! calls.

mod config;
mod css;
mod formatter;
mod html;
mod utils;

use std::{fmt, io, path::Path};

pub use codespan_reporting::term::termcolor;
pub use config::{Config, UseSmallHeuristics, YewConfig};
pub use formatter::{FormatResult, Formatter, SyntaxError};
pub use html::HtmlFlavor;

/// An error from [`format_file_source`] or [`format_file`].
#[derive(Debug)]
#[non_exhaustive]
pub enum FormatError {
    /// The file couldn't be read.
    Io(io::Error),
    /// The input isn't valid Rust, or an HTML macro in it has a syntax error.
    Syntax(SyntaxError),
    /// Any other failure.
    Other(anyhow::Error),
}

impl fmt::Display for FormatError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Io(err) => write!(f, "could not read the file: {err}"),
            Self::Syntax(err) => write!(f, "{err}"),
            Self::Other(err) => write!(f, "{err:#}"),
        }
    }
}

impl std::error::Error for FormatError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Io(err) => Some(err),
            Self::Syntax(err) => Some(err),
            Self::Other(err) => Some(err.as_ref()),
        }
    }
}

impl From<io::Error> for FormatError {
    fn from(err: io::Error) -> Self {
        Self::Io(err)
    }
}

impl From<SyntaxError> for FormatError {
    fn from(err: SyntaxError) -> Self {
        Self::Syntax(err)
    }
}

impl From<anyhow::Error> for FormatError {
    fn from(err: anyhow::Error) -> Self {
        match err.downcast::<syn::Error>() {
            Ok(err) => Self::Syntax(SyntaxError::from_syn(&err)),
            Err(err) => Self::Other(err),
        }
    }
}

impl Formatter {
    /// Like [`Formatter::format`], but returns the output as an owned `String` and the errors
    /// as a [`FormatError`].
    pub fn format_to_string(
        &mut self,
        filename: &str,
        source: &str,
    ) -> Result<String, FormatError> {
        Ok(self.format(filename, source)?.into_result()?.to_owned())
    }
}

/// Formats the HTML macros in `source`, the contents of a Rust source file.
pub fn format_file_source(source: &str, config: &Config) -> Result<String, FormatError> {
    Formatter::new(config.clone()).format_to_string("<source>", source)
}

/// Reads the Rust source file at `path` and returns it with its HTML macros formatted.
/// The file itself is not modified.
pub fn format_file(path: &Path, config: &Config) -> Result<String, FormatError> {
    let source = std::fs::read_to_string(path)?;
    Formatter::new(config.clone()).format_to_string(&path.to_string_lossy(), &source)
}
