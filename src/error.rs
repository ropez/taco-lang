use std::{
    error,
    fmt::{self, Display, Write},
    mem, result,
};

use crate::{
    ident::Ident,
    lexer::{Loc, TokenKind},
    parser::{Literal, MatchPattern},
    script_type::{ScriptType, TupleItemType, TupleType},
    script_value::ScriptValue,
};

#[derive(Clone)]
pub struct ParseError {
    pub kind: ParseErrorKind,
    pub(crate) loc: Option<Loc>,
}

#[derive(Clone, Debug)]
pub enum ParseErrorKind {
    UnexpectedToken,
    UnexpectedEndOfInput,
    Expected(String),
    ExpectedKind(TokenKind),
    InvalidNumber,
}

impl ParseError {
    pub fn new(kind: ParseErrorKind) -> Self {
        Self { kind, loc: None }
    }

    pub fn unexpected_token() -> Self {
        Self::new(ParseErrorKind::UnexpectedToken)
    }

    pub fn expected(what: impl Into<String>) -> Self {
        Self::new(ParseErrorKind::Expected(what.into()))
    }

    pub fn expected_kind(kind: TokenKind) -> Self {
        Self::new(ParseErrorKind::ExpectedKind(kind))
    }

    pub(crate) fn at(self, loc: impl Into<Option<Loc>>) -> Self {
        Self {
            loc: self.loc.or(loc.into()),
            ..self
        }
    }

    pub(crate) fn into_source_error(self, source: &str) -> Error {
        let msg = self.message();

        Error::new(msg, None, source, self.loc.unwrap_or(Loc::start()))
    }

    pub(crate) fn message(&self) -> String {
        match &self.kind {
            ParseErrorKind::UnexpectedToken => String::from("Unexpected token"),
            ParseErrorKind::UnexpectedEndOfInput => String::from("Unexpected end of input"),
            ParseErrorKind::Expected(what) => format!("Expected {what}"),
            ParseErrorKind::ExpectedKind(kind) => format!("Expected to find {kind:?} here"),
            ParseErrorKind::InvalidNumber => String::from("Invalid numeric literal"),
        }
    }
}

#[derive(Clone, Debug)]
pub struct TypeError {
    pub message: String,
    pub hint: Option<String>,
    pub(crate) loc: Option<Loc>,
}

impl fmt::Display for TypeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{self:?}") // XXX Display properly
    }
}

// Promote ArgumentError to "Error" below

impl TypeError {
    pub fn new(message: impl ToString) -> Self {
        Self {
            message: message.to_string(),
            hint: None,
            loc: None,
        }
    }

    pub fn with_hint(self, hint: impl Into<String>) -> Self {
        Self {
            hint: Some(hint.into()),
            ..self
        }
    }

    pub fn at(self, loc: impl Into<Option<Loc>>) -> Self {
        Self {
            loc: self.loc.or(loc.into()),
            ..self
        }
    }

    pub fn invalid_argument(expected: impl Display, actual: impl Display) -> Self {
        Self::new(format!(
            "Invalid argument, expected '{}', found '{}'",
            expected, actual
        ))
    }

    pub fn missing_argument(name: Option<&Ident>, expected: impl Display) -> Self {
        let message = if let Some(ident) = name {
            format!("Missing argument '{ident}': Expected '{expected}'")
        } else {
            format!("Missing positional argument: Expected '{expected}'")
        };
        Self::new(message)
    }

    pub fn unexpected_argument(expected: &TupleType) -> Self {
        Self::new(format!("Unexpected argument. Expected {expected}"))
    }

    pub fn invalid_return_type(expected: &ScriptType, actual: impl Display) -> Self {
        let message = if expected.is_never() {
            format!("Unexpected return value: Expected no value, found '{actual}'")
        } else {
            format!("Incompatible return type: Expected '{expected}', found '{actual}'")
        };
        Self::new(message)
    }

    pub fn expected_type(expected: impl Display, actual: impl Display) -> Self {
        Self::new(format!("Expected '{expected}', found '{actual}'"))
    }

    pub fn undefined_reference(ident: impl Display) -> Self {
        Self::new(format!("Undefined reference: {ident}"))
    }

    pub fn type_not_found(ident: impl Display) -> Self {
        Self::new(format!("Type not found: {ident}"))
    }

    pub fn function_already_defined(ident: impl Display) -> Self {
        Self::new(format!("A function named {ident} is already defined"))
    }

    pub fn expected_number(actual: impl Display) -> Self {
        Self::expected_type(ScriptType::Int, actual)
    }

    pub fn expected_bool(actual: impl Display) -> Self {
        Self::expected_type(ScriptType::Bool, actual)
    }

    pub fn invalid_pattern(expected: ScriptType, pattern: &MatchPattern) -> Self {
        let actual = found_pattern_type(pattern);
        Self::new(format!("Invalid pattern for {expected}, found {actual}"))
    }

    pub fn invalid_callable(actual: ScriptType) -> Self {
        Self::new(format!("Expected a callable, found '{actual}'"))
    }

    pub fn pattern_already_exhausted() -> Self {
        Self::new("This pattern is already fully exhausted")
    }

    pub fn pattern_not_fully_exhausted(actual: impl Display) -> Self {
        Self::new(format!(
            "Type not fully exhausted by patterns. Found {actual}"
        ))
    }

    pub fn enum_has_no_values() -> Self {
        Self::new("Enum has no values")
    }

    pub fn try_not_allowed() -> Self {
        Self::new("Question operator not allowed here")
    }

    pub fn self_not_allowed() -> Self {
        Self::new("Self argument not allowed here")
    }

    pub fn type_not_inferred() -> Self {
        Self::new("Type can not be inferred")
    }

    pub fn missing_return_statement() -> Self {
        Self::new("Missing return statement")
    }

    pub fn invalid_static_expression() -> Self {
        Self::new("Expression can not be evaluated statically")
    }

    pub fn expected_expression() -> Self {
        Self::new(format!("Expected expression"))
    }

    pub fn invalid_question(actual: impl Display) -> Self {
        Self::new(format!(
            "Expected fallible or option type, found '{actual}'"
        ))
    }

    pub fn expected_option(actual: impl Display) -> Self {
        Self::new(format!("Expected option type, found '{actual}'"))
    }

    pub fn expected_callable(actual: impl Display) -> Self {
        Self::new(format!("Expected a callable, found '{actual}'"))
    }

    pub fn expected_iterable(actual: impl Display) -> Self {
        Self::new(format!("Expected iterable, found '{actual}'"))
    }

    pub fn invalid_map_to(actual: impl Display) -> Self {
        Self::new(format!("Expected a list of tuples, found '{actual}'"))
    }

    pub fn list_always_empty() -> Self {
        Self::new("List is always empty")
    }

    pub fn variant_not_found(type_name: &Ident, variant_name: &Ident) -> Self {
        Self::new(format!("Variant not found: {variant_name} in {type_name}"))
    }

    pub fn method_not_found(type_name: &Ident, method_name: &Ident) -> Self {
        Self::new(format!("Method not found: '{method_name}' for {type_name}"))
    }

    pub fn attribute_not_found(subject: impl Display, attr_name: &Ident) -> Self {
        Self::new(format!("Attribute not found: '{attr_name}' in {subject}"))
    }

    pub fn invalid_destructure(actual: impl Display) -> Self {
        Self::new(format!(
            "Invalid destructure: Expected a tuple, found '{actual}'"
        ))
    }

    pub fn missing_destructure_argument(name: Option<&Ident>, actual: impl Display) -> Self {
        let message = if let Some(ident) = name {
            format!("Missing value for '{ident}': Found '{actual}'")
        } else {
            format!("Missing value: Found '{actual}'")
        };
        Self::new(message)
    }

    pub fn unexpected_destructure_argument(actual: impl Display) -> Self {
        Self::new(format!("Too many values found. Found {actual}"))
    }

    pub(crate) fn into_source_error(self, source: &str) -> Error {
        Error::new(
            self.message,
            self.hint,
            source,
            self.loc.unwrap_or(Loc::start()),
        )
    }
}

#[derive(Debug, Clone)]
pub struct ScriptError {
    pub kind: ScriptErrorKind,
    loc: Option<Loc>,
}

#[derive(Debug, Clone)]
pub enum ScriptErrorKind {
    NoValue,
    Error(ScriptValue),
    Panic(String),
    AssertionFailed(String),
}

impl ScriptError {
    pub fn new(kind: ScriptErrorKind) -> Self {
        Self { kind, loc: None }
    }

    pub fn no_value() -> Self {
        Self::new(ScriptErrorKind::NoValue)
    }

    pub fn error(value: ScriptValue) -> Self {
        Self::new(ScriptErrorKind::Error(value))
    }

    pub fn panic(error: impl ToString) -> Self {
        Self::new(ScriptErrorKind::Panic(error.to_string()))
    }

    pub fn expected_argument() -> Self {
        Self::panic("Expected argument")
    }

    pub fn at(self, loc: Loc) -> Self {
        // TODO Collect locations into a "stack"?
        Self {
            loc: Some(self.loc.unwrap_or(loc)),
            ..self
        }
    }

    pub(crate) fn into_source_error(self, source: &str) -> Error {
        let msg = match self.kind {
            ScriptErrorKind::NoValue => "No value".into(),
            ScriptErrorKind::Error(err) => format!("Unhandled error: {err}"),
            ScriptErrorKind::Panic(error) => format!("Script panicked: {error}"),
            ScriptErrorKind::AssertionFailed(msg) => format!("Assertion failed: {msg}"),
        };

        Error::new(msg, None, source, self.loc.unwrap_or(Loc::start()))
    }
}

impl<T> From<T> for ScriptError
where
    T: error::Error,
{
    fn from(err: T) -> Self {
        ScriptError::panic(err)
    }
}

pub type TypeResult<T> = result::Result<T, TypeError>;
pub type ScriptResult<T> = result::Result<T, ScriptError>;

#[derive(Debug, Clone)]
pub struct Error {
    pub message: String,
    pub hint: Option<String>,
    pub loc: Loc,
    details: Vec<String>,
}

impl Error {
    pub fn new(message: String, hint: Option<String>, source: &str, loc: Loc) -> Self {
        let details = format_error_details(source, loc).unwrap_or_default();
        Self {
            message,
            hint,
            loc,
            details,
        }
    }
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f)?;
        writeln!(f, "\x1b[31m     {}\x1b[0m", self.message)?;
        writeln!(f)?;

        if let Some(hint) = &self.hint {
            writeln!(f, "\x1b[36m     Hint: {}\x1b[0m", hint)?;
            writeln!(f)?;
        }

        for line in &self.details {
            write!(f, "{}", line)?;
        }

        Ok(())
    }
}

impl error::Error for Error {}

fn format_error_details(source: &str, loc: Loc) -> result::Result<Vec<String>, fmt::Error> {
    let mut ret = Vec::new();

    let first_line = source[..loc.start].lines().count();
    let last_line = source[..loc.end].lines().count();

    let mut pos = 0;
    for (n, line) in source.lines().enumerate() {
        if n + 5 < first_line {
            pos = pos + line.len() + 1;
            continue;
        }
        if n >= last_line + 5 {
            break;
        }

        let mut buf = String::new();

        if loc.start <= pos + line.len() && loc.end >= pos {
            write!(buf, "\x1b[33m")?;
            write!(buf, " >")?;
        } else {
            write!(buf, "  ")?;
        }
        write!(buf, "\x1b[30m")?;
        write!(buf, "{:-5} | ", n + 1)?;

        write!(buf, "\x1b[0m")?;
        writeln!(buf, "{line}")?;
        if loc.start >= pos && loc.start <= pos + line.len() && loc.end <= pos + line.len() {
            write!(buf, "\x1b[33m")?;
            write!(buf, "          ")?;
            writeln!(
                buf,
                "{}{} here",
                " ".repeat(loc.start - pos),
                "^".repeat(loc.end - loc.start)
            )?;
            write!(buf, "\x1b[0m")?;
        }

        ret.push(buf);

        pos = pos + line.len() + 1;
    }

    Ok(ret)
}

fn found_pattern_type(pattern: &MatchPattern) -> ScriptType {
    match pattern {
        MatchPattern::Discard => ScriptType::Unknown,
        MatchPattern::Assignee(_) => ScriptType::Unknown,
        MatchPattern::Literal(literal) => match literal {
            Literal::True => ScriptType::Bool,
            Literal::False => ScriptType::Bool,
            Literal::Int(_) => ScriptType::Int,
            Literal::Char(_) => ScriptType::Char,
            Literal::Str(_) => ScriptType::Str,
        },
        MatchPattern::FallibleOk(src) => {
            ScriptType::fallible_of(found_pattern_type(src), ScriptType::Unknown)
        }
        MatchPattern::FallibleErr(src) => {
            ScriptType::fallible_of(ScriptType::Unknown, found_pattern_type(src))
        }
        MatchPattern::Tuple(items) => ScriptType::Tuple(TupleType::new(
            items
                .iter()
                .map(|src| TupleItemType::new(src.name.clone(), found_pattern_type(&src.pattern)))
                .collect(),
        )),
        MatchPattern::Variant(_, _, _) => ScriptType::Unknown,
    }
}

#[derive(Default)]
pub struct Emitter {
    errors: Vec<TypeError>,
}

impl Emitter {
    pub fn emit(&mut self, err: TypeError) {
        self.errors.push(err);
    }

    pub fn take_errors(&mut self) -> Vec<TypeError> {
        mem::take(&mut self.errors)
    }
}
