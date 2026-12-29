use std::{
    borrow::Cow,
    fmt,
    hash::Hash,
    mem,
    ops::{self, Range},
    str::FromStr,
};

use line_span::LineSpanExt;
use winnow::{
    ascii::{float, line_ending, Caseless},
    combinator::{alt, eof, opt, preceded, repeat_till},
    error::{ErrMode, StrContext},
    seq,
    stream::{
        AsBStr, AsChar, Compare, CompareResult, ContainsToken, Location, ParseSlice, Stream,
        StreamIsPartial,
    },
    token::{any, take_till, take_while},
    LocatingSlice, ModalResult, Parser,
};

/// Byte offsets are half-open and line numbers are one-based.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Span {
    pub bytes: Range<usize>,
    pub line: usize,
    pub end_line: usize,
}

impl Span {
    #[allow(dead_code)] // Used by consumers that render source context for a span.
    pub fn source_line_range(&self, source: &str) -> Range<usize> {
        source.find_line_range(self.bytes.start)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct SpannedToken {
    pub token: Token,
    pub span: Span,
}

impl Compare<&'_ Token> for SpannedToken {
    fn compare(&self, t: &'_ Token) -> CompareResult {
        if mem::discriminant(&self.token) == mem::discriminant(t) {
            CompareResult::Ok(1)
        } else {
            CompareResult::Error
        }
    }
}

impl Compare<&'_ SpannedToken> for &Token {
    fn compare(&self, t: &'_ SpannedToken) -> CompareResult {
        if mem::discriminant(*self) == mem::discriminant(&t.token) {
            CompareResult::Ok(1)
        } else {
            CompareResult::Error
        }
    }
}

impl ops::Deref for SpannedToken {
    type Target = Token;

    fn deref(&self) -> &Self::Target {
        &self.token
    }
}

impl ops::DerefMut for SpannedToken {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.token
    }
}

impl AsRef<Token> for SpannedToken {
    fn as_ref(&self) -> &Token {
        &self.token
    }
}

impl ContainsToken<&'_ SpannedToken> for Token {
    fn contains_token(&self, token: &'_ SpannedToken) -> bool {
        self == &token.token
    }
}

impl ContainsToken<&'_ SpannedToken> for &'_ [Token] {
    fn contains_token(&self, token: &'_ SpannedToken) -> bool {
        self.contains(&token.token)
    }
}

impl<const N: usize> ContainsToken<&'_ SpannedToken> for &'_ [Token; N] {
    fn contains_token(&self, token: &'_ SpannedToken) -> bool {
        self.contains(&token.token)
    }
}

impl<const N: usize> ContainsToken<&'_ SpannedToken> for [Token; N] {
    fn contains_token(&self, token: &'_ SpannedToken) -> bool {
        self.contains(&token.token)
    }
}

impl fmt::Display for SpannedToken {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{} [{}..{}] (line {}..{})",
            self.token,
            self.span.bytes.start,
            self.span.bytes.end,
            self.span.line,
            self.span.end_line
        )
    }
}

#[derive(Debug, Clone, PartialEq, thiserror::Error)]
#[error("[line {}] Error: {}", .span.line, .kind)]
pub struct LexError {
    pub span: Span,
    pub kind: LexErrorKind,
}

#[derive(Debug, Clone, PartialEq, thiserror::Error)]
pub enum LexErrorKind {
    #[error("Unexpected character: {0}")]
    Unexpected(char),
    #[error("Unterminated string.")]
    Unterminated,
    #[error("Lexer failure: {0}")]
    Parser(String),
}

/// Token represents a single token in the input.
#[derive(Debug, Clone, PartialEq)]
pub enum Token {
    LeftParen,
    RightParen,
    LeftBrace,
    RightBrace,

    Dot,
    Comma,
    Minus,
    Plus,
    Star,
    Slash,
    Semicolon,

    Equal,
    EqualEqual,

    Bang,
    BangEqual,

    Less,
    LessEqual,
    Greater,
    GreaterEqual,

    StringLiteral(String),
    Number(String, f64),
    Identifier(String),

    And,
    Class,
    Else,
    False,
    For,
    Fun,
    If,
    Nil,
    Or,
    Print,
    Return,
    Super,
    This,
    True,
    Var,
    While,

    Newline,
    Unterminated(usize),

    Eof,
}

impl Token {
    /// Return the spelling represented by a token, excluding EOF and errors.
    pub fn lexeme(&self) -> Option<Cow<'_, str>> {
        let text = match self {
            Self::LeftParen => "(",
            Self::RightParen => ")",
            Self::LeftBrace => "{",
            Self::RightBrace => "}",
            Self::Dot => ".",
            Self::Comma => ",",
            Self::Minus => "-",
            Self::Plus => "+",
            Self::Star => "*",
            Self::Slash => "/",
            Self::Semicolon => ";",
            Self::Equal => "=",
            Self::EqualEqual => "==",
            Self::Bang => "!",
            Self::BangEqual => "!=",
            Self::Less => "<",
            Self::LessEqual => "<=",
            Self::Greater => ">",
            Self::GreaterEqual => ">=",
            Self::StringLiteral(value) => return Some(Cow::Owned(format!("\"{value}\""))),
            Self::Number(text, _) | Self::Identifier(text) => text,
            Self::And => "and",
            Self::Class => "class",
            Self::Else => "else",
            Self::False => "false",
            Self::For => "for",
            Self::Fun => "fun",
            Self::If => "if",
            Self::Nil => "nil",
            Self::Or => "or",
            Self::Print => "print",
            Self::Return => "return",
            Self::Super => "super",
            Self::This => "this",
            Self::True => "true",
            Self::Var => "var",
            Self::While => "while",
            Self::Newline | Self::Eof | Self::Unterminated(_) => return None,
        };
        Some(Cow::Borrowed(text))
    }

    fn comment<S>(input: &mut S) -> ModalResult<Self>
    where
        for<'a> S: Stream + StreamIsPartial + Compare<&'a str>,
        S::Slice: Eq + Hash + AsBStr,
        S::Token: AsChar + Clone,
    {
        seq!(
            "//",
            repeat_till::<_, _, (), _, _, _, _>(0.., any, alt((line_ending, eof))),
            opt(line_ending)
        )
        .value(Self::Newline)
        .parse_next(input)
    }

    fn string<S>(input: &mut S) -> ModalResult<Self>
    where
        for<'a> S: Stream + StreamIsPartial + Compare<&'a str>,
        S::Slice: Eq + Hash + AsBStr,
        S::Token: AsChar + Clone,
    {
        preceded("\"", (take_till(0.., '"'), opt("\"")))
            .map(|(s, exits): (S::Slice, Option<_>)| {
                if exits.is_none() {
                    Self::Unterminated(0)
                } else {
                    Self::StringLiteral(std::str::from_utf8(s.as_bstr()).unwrap().to_string())
                }
            })
            .context(StrContext::Expected("string".into()))
            .parse_next(input)
    }

    fn number<S>(input: &mut S) -> ModalResult<Self>
    where
        for<'a> S: Stream + StreamIsPartial + Compare<Caseless<&'a str>> + AsBStr + Compare<char>,
        S::Slice: Eq + Hash + AsBStr + ParseSlice<f64>,
        S::Token: AsChar + Clone,
        S::IterOffsets: Clone,
    {
        float
            .take()
            .map(|s: S::Slice| {
                let s = std::str::from_utf8(s.as_bstr()).unwrap().to_string();
                let number = f64::from_str(&s).unwrap();
                Self::Number(s, number)
            })
            .parse_next(input)
    }

    fn identifier<S>(input: &mut S) -> ModalResult<Self>
    where
        for<'a> S: Stream + StreamIsPartial + Compare<&'a str> + AsBStr,
        S::Slice: Eq + Hash + AsBStr,
        S::Token: AsChar + Clone,
    {
        (
            any.verify(|c: &S::Token| {
                let c = c.clone().as_char();
                c.is_alphabetic() || c == '_'
            }),
            take_while(0.., |c: S::Token| {
                let c = c.as_char();
                c.is_alphanumeric() || c == '_'
            }),
        )
            .take()
            .map(|s: S::Slice| {
                let text = std::str::from_utf8(s.as_bstr()).unwrap();
                Self::keyword
                    .parse(text)
                    .unwrap_or_else(|_| Self::Identifier(text.to_string()))
            })
            .parse_next(input)
    }

    fn keyword<S>(input: &mut S) -> ModalResult<Self>
    where
        for<'a> S: Stream + StreamIsPartial + Compare<&'a str> + AsBStr,
        S::Slice: Eq + Hash + AsBStr,
        S::Token: AsChar + Clone,
    {
        alt((
            // Splitting into two alts since winnow doesn't support so many branches
            alt((
                "and".value(Token::And),
                "class".value(Token::Class),
                "else".value(Token::Else),
                "false".value(Token::False),
                "for".value(Token::For),
                "fun".value(Token::Fun),
                "if".value(Token::If),
                "nil".value(Token::Nil),
            )),
            alt((
                "or".value(Token::Or),
                "print".value(Token::Print),
                "return".value(Token::Return),
                "super".value(Token::Super),
                "this".value(Token::This),
                "true".value(Token::True),
                "var".value(Token::Var),
                "while".value(Token::While),
            )),
        ))
        .parse_next(input)
    }

    fn parser<S>(input: &mut S) -> ModalResult<Self>
    where
        for<'a> S: Stream
            + StreamIsPartial
            + Compare<&'a str>
            + Compare<Caseless<&'a str>>
            + AsBStr
            + Compare<char>,
        S::Slice: Eq + Hash + AsBStr + ParseSlice<f64>,
        S::Token: AsChar + Clone,
        S::IterOffsets: Clone,
    {
        alt((
            Self::comment,
            Self::string,
            Self::identifier,
            // Single character tokens
            alt((
                "(".value(Token::LeftParen),
                ")".value(Token::RightParen),
                "{".value(Token::LeftBrace),
                "}".value(Token::RightBrace),
                ".".value(Token::Dot),
                ",".value(Token::Comma),
                "-".value(Token::Minus),
                "+".value(Token::Plus),
                "*".value(Token::Star),
            )),
            // Single character overflow
            alt(("/".value(Token::Slash), ";".value(Token::Semicolon))),
            alt((
                // Must come before later substring tokens
                "==".value(Token::EqualEqual),
                "!=".value(Token::BangEqual),
                "<=".value(Token::LessEqual),
                ">=".value(Token::GreaterEqual),
                // Must come after the multi-char tokens
                "=".value(Token::Equal),
                "!".value(Token::Bang),
                "<".value(Token::Less),
                ">".value(Token::Greater),
            )),
            Self::number,
            line_ending.value(Token::Newline),
        ))
        .parse_next(input)
    }
}

#[cfg(test)]
mod tests {
    use super::{tokenize, LexErrorKind, Token};

    #[test]
    fn lexes_located_literals_and_keyword_prefix_identifiers() {
        let source = "  var orchid = 12.5;\n\"hé\nthere\" whileLoop";
        let tokens = tokenize(source)
            .collect::<std::result::Result<Vec<_>, _>>()
            .unwrap();
        assert_eq!(tokens[0].token, Token::Var);
        assert_eq!(tokens[0].span.bytes, 2..5);
        assert_eq!(tokens[1].token, Token::Identifier("orchid".into()));
        assert_eq!(
            &source[tokens[1].span.source_line_range(source)],
            "  var orchid = 12.5;"
        );
        assert_eq!(tokens[3].token, Token::Number("12.5".into(), 12.5));
        assert_eq!(tokens[5].token, Token::StringLiteral("hé\nthere".into()));
        assert_eq!((tokens[5].span.line, tokens[5].span.end_line), (2, 3));
        assert_eq!(&source[tokens[5].span.bytes.clone()], "\"hé\nthere\"");
        assert_eq!(tokens[6].token, Token::Identifier("whileLoop".into()));
        assert_eq!(tokens[6].span.line, 3);
        assert_eq!(tokens[7].token, Token::Eof);
        assert_eq!(tokens[7].span.bytes, source.len()..source.len());
        assert_eq!(tokens[7].span.line, 3);
    }

    #[test]
    fn tracks_lines_across_comments_crlf_and_eof() {
        let source = "// comment\r\ntrue\n\nfalse  ";
        let tokens = tokenize(source)
            .collect::<std::result::Result<Vec<_>, _>>()
            .unwrap();
        assert_eq!(tokens[0].token, Token::True);
        assert_eq!(tokens[0].span.line, 2);
        assert_eq!(tokens[1].token, Token::False);
        assert_eq!(tokens[1].span.line, 4);
        assert_eq!(tokens[2].token, Token::Eof);
        assert_eq!(tokens[2].span.bytes, source.len()..source.len());
        assert_eq!(tokens[2].span.line, 4);
        assert_eq!(&source[tokens[2].span.source_line_range(source)], "false  ");
    }

    #[test]
    fn reports_errors_and_continues_after_unexpected_character() {
        let mut tokens = tokenize("@é;\n\"unfinished");
        let error = tokens.next().unwrap().unwrap_err();
        assert_eq!(error.kind, LexErrorKind::Unexpected('@'));
        assert_eq!(error.span.bytes, 0..1);
        assert_eq!(error.span.line, 1);
        assert_eq!(
            tokens.next().unwrap().unwrap().token,
            Token::Identifier("é".into())
        );
        assert_eq!(tokens.next().unwrap().unwrap().token, Token::Semicolon);
        let error = tokens.next().unwrap().unwrap_err();
        assert_eq!(error.kind, LexErrorKind::Unterminated);
        assert_eq!(error.span.line, 2);
        assert_eq!(error.to_string(), "[line 2] Error: Unterminated string.");
        let eof = tokens.next().unwrap().unwrap();
        assert_eq!(eof.token, Token::Eof);
        assert_eq!(eof.span.line, 2);
        assert!(tokens.next().is_none());
    }

    #[test]
    fn parses_keyword_and_punctuation_alternatives() {
        let cases = [
            ("and", Token::And),
            ("class", Token::Class),
            ("else", Token::Else),
            ("false", Token::False),
            ("for", Token::For),
            ("fun", Token::Fun),
            ("if", Token::If),
            ("nil", Token::Nil),
            ("or", Token::Or),
            ("print", Token::Print),
            ("return", Token::Return),
            ("super", Token::Super),
            ("this", Token::This),
            ("true", Token::True),
            ("var", Token::Var),
            ("while", Token::While),
            ("(", Token::LeftParen),
            (")", Token::RightParen),
            ("{", Token::LeftBrace),
            ("}", Token::RightBrace),
            (".", Token::Dot),
            (",", Token::Comma),
            ("-", Token::Minus),
            ("+", Token::Plus),
            ("*", Token::Star),
            ("/", Token::Slash),
            (";", Token::Semicolon),
        ];

        for (source, expected) in cases {
            let mut input = source;
            assert_eq!(Token::parser(&mut input).unwrap(), expected, "{source}");
            assert!(input.is_empty(), "unconsumed input for {source}");
        }
    }
}

impl fmt::Display for Token {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Token::LeftParen => write!(f, "LEFT_PAREN ( null"),
            Token::RightParen => write!(f, "RIGHT_PAREN ) null"),
            Token::LeftBrace => write!(f, "LEFT_BRACE {{ null"),
            Token::RightBrace => write!(f, "RIGHT_BRACE }} null"),
            Token::Dot => write!(f, "DOT . null"),
            Token::Comma => write!(f, "COMMA , null"),
            Token::Minus => write!(f, "MINUS - null"),
            Token::Plus => write!(f, "PLUS + null"),
            Token::Star => write!(f, "STAR * null"),
            Token::Slash => write!(f, "SLASH / null"),
            Token::Semicolon => write!(f, "SEMICOLON ; null"),

            Token::Equal => write!(f, "EQUAL = null"),
            Token::EqualEqual => write!(f, "EQUAL_EQUAL == null"),
            Token::Bang => write!(f, "BANG ! null"),
            Token::BangEqual => write!(f, "BANG_EQUAL != null"),
            Token::Less => write!(f, "LESS < null"),
            Token::LessEqual => write!(f, "LESS_EQUAL <= null"),
            Token::Greater => write!(f, "GREATER > null"),
            Token::GreaterEqual => write!(f, "GREATER_EQUAL >= null"),

            Token::StringLiteral(s) => write!(f, "STRING \"{s}\" {s}"),
            Token::Number(s, n) => write!(f, "NUMBER {s} {n:?}"),
            Token::Identifier(s) => write!(f, "IDENTIFIER {s} null"),

            Token::And => write!(f, "AND and null"),
            Token::Class => write!(f, "CLASS class null"),
            Token::Else => write!(f, "ELSE else null"),
            Token::False => write!(f, "FALSE false null"),
            Token::For => write!(f, "FOR for null"),
            Token::Fun => write!(f, "FUN fun null"),
            Token::If => write!(f, "IF if null"),
            Token::Nil => write!(f, "NIL nil null"),
            Token::Or => write!(f, "OR or null"),
            Token::Print => write!(f, "PRINT print null"),
            Token::Return => write!(f, "RETURN return null"),
            Token::Super => write!(f, "SUPER super null"),
            Token::This => write!(f, "THIS this null"),
            Token::True => write!(f, "TRUE true null"),
            Token::Var => write!(f, "VAR var null"),
            Token::While => write!(f, "WHILE while null"),

            Token::Newline => Ok(()),
            Token::Eof => write!(f, "EOF  null"),
            Token::Unterminated(line) => write!(f, "[line {line}] Error: Unterminated string."),
        }
    }
}

pub fn tokenize(
    source: &str,
) -> impl Iterator<Item = std::result::Result<SpannedToken, LexError>> + '_ {
    let mut input = LocatingSlice::new(source);
    let mut line = 1;
    let mut stopped = false;
    let mut emitted_eof = false;
    std::iter::from_fn(move || loop {
        while matches!(input.peek_token(), Some(' ' | '\t' | '\r')) {
            input.next_token();
        }
        if input.is_empty() || stopped {
            if emitted_eof {
                return None;
            }
            emitted_eof = true;
            let offset = input.current_token_start();
            return Some(Ok(SpannedToken {
                token: Token::Eof,
                span: Span {
                    bytes: offset..offset,
                    line,
                    end_line: line,
                },
            }));
        }
        let start = input.current_token_start();
        let start_line = line;
        let token = match Token::parser.parse_next(&mut input) {
            Ok(Token::Unterminated(_)) => Err(LexErrorKind::Unterminated),
            Ok(token) => Ok(token),
            Err(ErrMode::Backtrack(_)) => {
                let character = input.next_token()?;
                Err(LexErrorKind::Unexpected(character))
            }
            Err(error) => {
                stopped = true;
                Err(LexErrorKind::Parser(format!("{error:?}")))
            }
        };
        let end = input.current_token_start();
        line += source[start..end].bytes().filter(|&b| b == b'\n').count();
        let span = Span {
            bytes: start..end,
            line: start_line,
            end_line: line,
        };
        match token {
            Ok(Token::Newline) => continue,
            Ok(token) => return Some(Ok(SpannedToken { token, span })),
            Err(kind) => return Some(Err(LexError { kind, span })),
        }
    })
}
