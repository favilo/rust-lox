use winnow::{
    error::{AddContext, ContextError, FromExternalError, ParserError},
    stream::Stream,
};

use crate::{
    parser::{Input, Value},
    token::{LexError, SpannedToken},
};

#[derive(Debug, Default)]
pub struct ErrorContext(Vec<String>);

impl std::fmt::Display for ErrorContext {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for context in &self.0 {
            write!(f, "\n  {context}")?;
        }
        Ok(())
    }
}

#[derive(Debug, Clone)]
pub struct ErrorLocation {
    pub token: Option<SpannedToken>,
}

impl ErrorLocation {
    fn new(input: &Input<'_>) -> Self {
        Self {
            token: input.first().cloned(),
        }
    }
}

impl std::fmt::Display for ErrorLocation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let lexeme = self.token.as_ref().and_then(|token| token.token.lexeme());
        match lexeme.as_deref().and_then(|text| text.chars().next()) {
            Some(character) => write!(f, "'{character}'"),
            None => write!(f, "[EOF]"),
        }
    }
}

#[derive(Debug)]
pub struct Error {
    pub kind: ErrorKind,
    pub context: ErrorContext,
}

#[derive(Debug, thiserror::Error)]
pub enum ErrorKind {
    #[error("Winnow error at {location}: {error}")]
    Winnow {
        location: ErrorLocation,
        error: Box<ContextError>,
    },

    #[error("Tokenize error: {0}")]
    Tokenize(#[source] LexError),

    #[error("External error at {location}: {cause}")]
    External {
        #[source]
        cause: Box<dyn std::error::Error + Send + Sync + 'static>,
        location: ErrorLocation,
    },

    #[error("{0}")]
    Parse(ParseError),

    #[error("{0}")]
    Evaluate(#[source] EvaluateError),
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}{}", self.kind, self.context)
    }
}

impl std::error::Error for Error {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.kind.source()
    }
}

impl From<ErrorKind> for Error {
    fn from(kind: ErrorKind) -> Self {
        Self {
            kind,
            context: ErrorContext::default(),
        }
    }
}

impl From<LexError> for Error {
    fn from(error: LexError) -> Self {
        ErrorKind::Tokenize(error).into()
    }
}

#[derive(Debug, thiserror::Error)]
#[error("[line {line}] Error at {location}: {message}")]
pub struct ParseError {
    pub message: String,
    pub location: ErrorLocation,
    pub line: usize,
}

impl ParseError {
    pub fn new(message: String, input: &Input<'_>) -> Self {
        let line = input.first().map(|token| token.span.line).unwrap_or(0);
        Self {
            message,
            location: ErrorLocation::new(input),
            line,
        }
    }
}

impl From<ParseError> for Error {
    fn from(error: ParseError) -> Self {
        ErrorKind::Parse(error).into()
    }
}

impl<S: Stream> From<winnow::error::ParseError<S, Error>> for Error {
    fn from(value: winnow::error::ParseError<S, Error>) -> Self {
        value.into_inner()
    }
}

impl<'s> ParserError<Input<'s>> for Error {
    type Inner = Self;

    fn from_input(input: &Input<'s>) -> Self {
        ErrorKind::Winnow {
            location: ErrorLocation::new(input),
            error: Box::new(<ContextError as ParserError<Input<'s>>>::from_input(input)),
        }
        .into()
    }

    fn append(
        mut self,
        input: &Input<'s>,
        token_start: &<Input<'s> as Stream>::Checkpoint,
    ) -> Self {
        if let ErrorKind::Winnow { error, .. } = &mut self.kind {
            **error = std::mem::take(error.as_mut()).append(input, token_start);
        }
        self
    }

    fn or(self, other: Self) -> Self {
        match (self.kind, other.kind) {
            (
                ErrorKind::Winnow { error: left, .. },
                ErrorKind::Winnow {
                    location,
                    error: right,
                },
            ) => Self {
                kind: ErrorKind::Winnow {
                    location,
                    error: Box::new(<ContextError as ParserError<Input<'s>>>::or(*left, *right)),
                },
                context: other.context,
            },
            (_, kind) => Self {
                kind,
                context: other.context,
            },
        }
    }

    fn into_inner(self) -> winnow::Result<Self::Inner, Self> {
        Ok(self)
    }
}

impl<'s, C: std::fmt::Display> AddContext<Input<'s>, C> for Error
where
    ContextError: AddContext<Input<'s>, C>,
{
    fn add_context(
        mut self,
        input: &Input<'s>,
        token_start: &<Input<'s> as Stream>::Checkpoint,
        context: C,
    ) -> Self {
        match &mut self.kind {
            ErrorKind::Winnow { error, .. } => {
                **error = std::mem::take(error.as_mut()).add_context(input, token_start, context);
            }
            _ => self.context.0.push(context.to_string()),
        }
        self
    }
}

impl<'s, E: std::error::Error + Send + Sync + 'static> FromExternalError<Input<'s>, E> for Error {
    fn from_external_error(input: &Input<'s>, e: E) -> Self {
        ErrorKind::External {
            cause: Box::new(e),
            location: ErrorLocation::new(input),
        }
        .into()
    }
}

#[derive(Debug, thiserror::Error)]
pub enum EvaluateError {
    #[error("Operands must be {expected}")]
    TypeMismatch { expected: String },
    #[error("Undefined variable: '{0}'")]
    UndefinedVariable(String),
    #[error("Cannot assign to reserved word: '{0}'")]
    ReservedWord(String),
    #[error("Agrument mismatch: expected {expected}, found {got}.")]
    ArgumentMismatch { expected: usize, got: usize },
    #[error("Expected callable, found {0:?}.")]
    NotCallable(Value),
    #[error("Returned value: {0}.")]
    Return(Value),
}

impl From<EvaluateError> for Error {
    fn from(error: EvaluateError) -> Self {
        ErrorKind::Evaluate(error).into()
    }
}

#[cfg(test)]
mod tests {
    use winnow::error::StrContext;

    use super::{Error, ErrorKind, ErrorLocation, EvaluateError, ParseError};
    use crate::{
        parser::Value,
        token::{tokenize, Token},
    };
    use std::error::Error as _;
    use winnow::stream::TokenSlice;

    #[test]
    fn winnow_context_accumulates_without_replacing_the_error() {
        use winnow::{error::StrContext, token::one_of, Parser};

        let error = {
            let tokens = tokenize("oops").collect::<Result<Vec<_>, _>>().unwrap();
            let mut input = TokenSlice::new(&tokens);
            let error = one_of(Token::True)
                .context(StrContext::Expected("yes".into()))
                .context(StrContext::Label("answer"))
                .parse_next(&mut input)
                .unwrap_err();
            error
        };
        let error: Error = error;
        let message = error.to_string();
        assert!(message.contains("Winnow error at 'o'"), "{message}");
        assert!(message.contains("expected `yes`"), "{message}");
        assert!(message.contains("invalid answer"), "{message}");
    }

    #[test]
    fn context_preserves_external_errors_and_their_source() {
        use winnow::{error::AddContext, stream::Stream};

        let tokens = tokenize("remaining")
            .collect::<Result<Vec<_>, _>>()
            .unwrap();
        let input = TokenSlice::new(&tokens);
        let checkpoint = input.checkpoint();
        let error = Error::from(ErrorKind::External {
            cause: Box::new(std::io::Error::other("underlying")),
            location: ErrorLocation::new(&input),
        });
        let error = error.add_context(&input, &checkpoint, StrContext::Label("parsing a number"));
        assert!(error.to_string().contains("parsing a number"));
        assert_eq!(error.source().unwrap().to_string(), "underlying");
    }

    #[test]
    fn error_owns_its_token_and_span() {
        use winnow::error::ParserError;

        fn assert_static<T: 'static>() {}
        assert_static::<Error>();
        let error = {
            let tokens = tokenize("\norchid").collect::<Result<Vec<_>, _>>().unwrap();
            let input = TokenSlice::new(&tokens);
            Error::from_input(&input)
        };
        match error.kind {
            ErrorKind::Winnow { location, .. } => {
                let token = location.token.unwrap();
                assert_eq!(token.token, Token::Identifier("orchid".into()));
                assert_eq!(token.span.line, 2);
                assert_eq!(token.span.bytes, 1..7);
            }
            other => panic!("unexpected error kind: {other:?}"),
        }
    }

    #[test]
    fn evaluation_error_messages_are_preserved() {
        let cases = [
            (
                EvaluateError::TypeMismatch {
                    expected: "numbers".into(),
                },
                "Operands must be numbers",
            ),
            (
                EvaluateError::UndefinedVariable("x".into()),
                "Undefined variable: 'x'",
            ),
            (
                EvaluateError::ReservedWord("if".into()),
                "Cannot assign to reserved word: 'if'",
            ),
            (
                EvaluateError::ArgumentMismatch {
                    expected: 2,
                    got: 1,
                },
                "Agrument mismatch: expected 2, found 1.",
            ),
            (
                EvaluateError::NotCallable(Value::Nil),
                "Expected callable, found Nil.",
            ),
            (EvaluateError::Return(Value::Nil), "Returned value: nil."),
        ];
        for (error, expected) in cases {
            assert_eq!(error.to_string(), expected);
        }
    }

    #[test]
    fn parse_error_formats_the_current_character_and_eof() {
        let tokens = tokenize("\n\nhello")
            .collect::<Result<Vec<_>, _>>()
            .unwrap();
        let input = TokenSlice::new(&tokens);
        assert_eq!(
            ParseError::new("message".into(), &input).to_string(),
            "[line 3] Error at 'h': message"
        );
        let input = TokenSlice::new(&tokens[1..]);
        assert_eq!(
            ParseError::new("message".into(), &input).to_string(),
            "[line 3] Error at [EOF]: message"
        );
    }

    #[test]
    fn external_errors_keep_their_source() {
        let error = {
            let tokens = tokenize("remaining")
                .collect::<Result<Vec<_>, _>>()
                .unwrap();
            let input = TokenSlice::new(&tokens);
            Error::from(ErrorKind::External {
                cause: Box::new(std::io::Error::other("underlying")),
                location: ErrorLocation::new(&input),
            })
        };
        assert_eq!(error.to_string(), "External error at 'r': underlying");
        assert_eq!(error.source().unwrap().to_string(), "underlying");
    }
}
