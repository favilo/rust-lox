use std::{
    iter::{once, zip},
    sync::Arc,
};
use winnow::{
    combinator::{alt, delimited, empty, fail, opt, preceded, repeat, terminated, trace},
    dispatch,
    error::ParserError,
    stream::{Stream, StreamIsPartial, TokenSlice},
    token::{any, one_of},
    ModalResult, Parser,
};

use crate::{
    error::{Error, EvaluateError},
    interpreter::Context,
    token::{tokenize, SpannedToken, Token},
};

use super::{parse_error, Evaluate, Input, Value};

#[derive(Debug, Clone, PartialEq)]
pub enum Expr {
    Literal(Literal),
    Group(Box<Expr>),
    Unary(Unary),
    Binary(Binary),
    Assignment(String, Box<Expr>),
    FnCall(Box<Expr>, Vec<Expr>),
}

impl Evaluate for Expr {
    fn evaluate<'s, 'ctx>(&'s self, env: &'ctx Context) -> Result<Value, EvaluateError>
    where
        's: 'ctx,
    {
        match self {
            Self::Literal(l) => l.evaluate(env),
            Self::Group(e) => e.evaluate(env),
            Self::Unary(u) => u.evaluate(env),
            Self::Binary(b) => b.evaluate(env),
            Self::Assignment(id, e) => {
                let value = e.evaluate(env)?;
                env.set(id, value.clone());
                Ok(value)
            }
            Self::FnCall(expr, args) => {
                tracing::trace!("Function call: {expr}({args:#?})");
                let args = args
                    .iter()
                    .map(|e| e.evaluate(env))
                    .collect::<Result<Vec<_>, _>>()?;
                let callable = expr.evaluate(env)?;
                tracing::trace!("Callable: {callable}");
                match callable {
                    Value::NativeCallable(n, f) => {
                        // TODO: Add currying
                        if n != args.len() {
                            return Err(EvaluateError::ArgumentMismatch {
                                expected: n,
                                got: args.len(),
                            });
                        }
                        Ok(f(args))
                    }
                    Value::Callable(_name, names, stmt, parent_env) => {
                        // TODO: Add currying
                        if names.len() != args.len() {
                            return Err(EvaluateError::ArgumentMismatch {
                                expected: names.len(),
                                got: args.len(),
                            });
                        }
                        let fn_env = parent_env.child();
                        zip(names.iter(), args.iter())
                            .for_each(|(name, arg)| fn_env.declare(name, arg.clone()));
                        tracing::debug!("Function env: {fn_env:#?}");
                        let stmt = Arc::unwrap_or_clone(stmt);
                        let result = stmt.evaluate(&fn_env);
                        if let Err(EvaluateError::Return(n)) = result {
                            Ok(n)
                        } else {
                            Ok(result?)
                        }
                    }
                    _ => Err(EvaluateError::NotCallable(callable)),
                }
            }
        }
    }
}

impl std::fmt::Display for Expr {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Self::Literal(Literal::Number(n)) => write!(f, "{:?}", n),
            Self::Literal(l) => write!(f, "{}", l),
            Self::Unary(u) => write!(f, "{}", u),
            Self::Binary(b) => write!(f, "{}", b),
            Self::Group(e) => write!(f, "(group {})", e),
            Self::Assignment(id, e) => write!(f, "(= {} {})", id, e),
            Self::FnCall(expr, args) => {
                write!(
                    f,
                    "({} {})",
                    expr,
                    args.iter().map(|e| e.to_string()).collect::<String>()
                )
            }
        }
    }
}

impl Expr {
    pub fn parser<'s>(input: &mut Input<'s>) -> ModalResult<Self, Error> {
        trace("expr", alt((Expr::assignment, Expr::logical_or))).parse_next(input)
    }

    pub fn assignment<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        (
            Literal::identifier.map(|l| match l {
                Literal::Id(id) => id,
                _ => unreachable!(),
            }),
            one_of(Token::Equal).void(),
            Expr::parser,
        )
            .map(|(id, (), e)| Expr::Assignment(id, Box::new(e)))
            .parse_next(input)
    }

    pub fn logical_or<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        let init = trace("First comparison", Expr::logical_and).parse_next(input)?;

        trace(
            "rest of logical_or",
            repeat(
                0..,
                (
                    one_of(Token::Or).void(),
                    alt((Expr::logical_and, parse_error("Expect expression."))),
                ),
            )
            .fold(
                move || init.clone(),
                |acc, ((), val)| Expr::Binary(Binary::Or(Box::new(acc), Box::new(val))),
            ),
        )
        .parse_next(input)
    }

    pub fn logical_and<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        let init = trace("First comparison", Expr::equality).parse_next(input)?;

        trace(
            "rest of logical_and",
            repeat(
                0..,
                (
                    one_of(Token::And).void(),
                    alt((Expr::equality, parse_error("Expect expression."))),
                ),
            )
            .fold(
                move || init.clone(),
                |acc, ((), val)| Expr::Binary(Binary::And(Box::new(acc), Box::new(val))),
            ),
        )
        .parse_next(input)
    }

    pub fn equality<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        let init = trace("First comparison", Expr::comparison).parse_next(input)?;

        trace(
            "rest of equality",
            repeat(
                0..,
                (
                    one_of([Token::EqualEqual, Token::BangEqual]),
                    alt((Expr::comparison, parse_error("Expect expression."))),
                ),
            )
            .fold(
                move || init.clone(),
                |acc, (op, val)| match op.as_ref() {
                    Token::EqualEqual => Expr::Binary(Binary::Equals(Box::new(acc), Box::new(val))),
                    Token::BangEqual => {
                        Expr::Binary(Binary::NotEquals(Box::new(acc), Box::new(val)))
                    }
                    _ => unreachable!(),
                },
            ),
        )
        .parse_next(input)
    }

    pub fn comparison<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        let init = trace("First term", Expr::term).parse_next(input)?;

        trace(
            "rest of comparison",
            repeat(
                0..,
                (
                    one_of([
                        Token::LessEqual,
                        Token::GreaterEqual,
                        Token::Less,
                        Token::Greater,
                    ]),
                    alt((Expr::term, parse_error("Expect expression."))),
                ),
            )
            .fold(
                move || init.clone(),
                |acc, (op, val)| match op.as_ref() {
                    Token::LessEqual => Expr::Binary(Binary::LessEq(Box::new(acc), Box::new(val))),
                    Token::GreaterEqual => {
                        Expr::Binary(Binary::GreaterEq(Box::new(acc), Box::new(val)))
                    }
                    Token::Less => Expr::Binary(Binary::LessThan(Box::new(acc), Box::new(val))),
                    Token::Greater => {
                        Expr::Binary(Binary::GreaterThan(Box::new(acc), Box::new(val)))
                    }
                    _ => unreachable!(),
                },
            ),
        )
        .parse_next(input)
    }

    pub fn term<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        let init = trace("First factor", Expr::factor).parse_next(input)?;

        trace(
            "rest of term",
            repeat(
                0..,
                (
                    one_of([Token::Plus, Token::Minus]),
                    alt((Expr::factor, parse_error("Expect expression."))),
                ),
            )
            .fold(
                move || init.clone(),
                |acc, (op, val): (<Input as Stream>::Token, Expr)| match op.as_ref() {
                    Token::Plus => Expr::Binary(Binary::Add(Box::new(acc), Box::new(val))),
                    Token::Minus => Expr::Binary(Binary::Sub(Box::new(acc), Box::new(val))),
                    _ => unreachable!(),
                },
            ),
        )
        .parse_next(input)
    }

    pub fn factor<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        let init = trace("First unary", Expr::unary).parse_next(input)?;

        trace(
            "rest of factor",
            repeat(
                0..,
                (
                    one_of([Token::Star, Token::Slash]),
                    alt((Expr::unary, parse_error("Expect expression."))),
                ),
            )
            .fold(
                move || init.clone(),
                |acc, (op, val): (<Input as Stream>::Token, Expr)| match op.as_ref() {
                    Token::Star => Expr::Binary(Binary::Mul(Box::new(acc), Box::new(val))),
                    Token::Slash => Expr::Binary(Binary::Div(Box::new(acc), Box::new(val))),
                    _ => unreachable!(),
                },
            ),
        )
        .parse_next(input)
    }

    pub fn unary<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        #[derive(Debug, Clone, Copy)]
        enum Sign {
            Negate,
            Not,
        }

        let operator = trace(
            "operator",
            dispatch! {any.map(|t: &SpannedToken| &t.token);
                Token::Minus => empty.value(Sign::Negate),
                Token::Bang => empty.value(Sign::Not),
                _ => fail,
            },
        );

        alt((
            trace(
                "unary",
                (operator, Expr::unary).map(|(neg, e)| match neg {
                    Sign::Negate => Expr::Unary(Unary::Negate(Box::new(e))),
                    Sign::Not => Expr::Unary(Unary::Not(Box::new(e))),
                }),
            ),
            trace("no unary", Expr::call),
        ))
        .parse_next(input)
    }

    pub fn call<'s>(input: &mut Input<'s>) -> ModalResult<Expr, Error> {
        let init = Expr::primary(input)?;
        trace(
            "function calls",
            repeat(
                0..,
                delimited(
                    one_of(Token::LeftParen),
                    Expr::arguments,
                    one_of(Token::RightParen),
                ),
            )
            .fold(
                move || init.clone(),
                |acc, args: Vec<Expr>| Expr::FnCall(Box::new(acc), args),
            ),
        )
        .parse_next(input)
    }

    fn arguments<'s>(input: &mut Input<'s>) -> ModalResult<Vec<Expr>, Error> {
        let head = trace("first argument", opt(Expr::parser)).parse_next(input)?;
        let Some(head) = head else {
            return Ok(vec![]);
        };

        let rest: Vec<Expr> = trace(
            "rest of arguments",
            repeat(0.., preceded(one_of(Token::Comma), Expr::parser)),
        )
        .parse_next(input)?;
        Ok(once(head).chain(rest).collect::<Vec<Expr>>())
    }

    pub fn primary<'s>(input: &mut Input<'s>) -> ModalResult<Self, Error> {
        trace(
            "primary",
            alt((Expr::parenthesis, Literal::parser.map(Expr::Literal))),
        )
        .parse_next(input)
    }

    fn parenthesis<'s>(input: &mut Input<'s>) -> ModalResult<Self, Error> {
        trace(
            "parenthesis",
            delimited(
                one_of(Token::LeftParen),
                Self::parser,
                alt((one_of(Token::RightParen), parse_error("Expect expression."))),
            ),
        )
        .map(|e| Self::Group(Box::new(e)))
        .parse_next(input)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Unary {
    Negate(Box<Expr>),
    Not(Box<Expr>),
}

impl Evaluate for Unary {
    fn evaluate<'s, 'ctx>(&'s self, env: &'ctx Context) -> Result<Value, EvaluateError>
    where
        's: 'ctx,
    {
        match self {
            Self::Negate(e) => Ok(match e.evaluate(env)? {
                Value::Number(n) => Value::Number(-n),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "number".into(),
                    })
                }
            }),
            Self::Not(e) => Ok(match e.evaluate(env)? {
                Value::Nil => Value::Bool(true),
                Value::Bool(b) => Value::Bool(!b),
                _ => Value::Bool(false),
            }),
        }
    }
}

impl std::fmt::Display for Unary {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Self::Negate(e) => write!(f, "(- {})", e),
            Self::Not(e) => write!(f, "(! {})", e),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Binary {
    Mul(Box<Expr>, Box<Expr>),
    Div(Box<Expr>, Box<Expr>),
    Add(Box<Expr>, Box<Expr>),
    Sub(Box<Expr>, Box<Expr>),
    LessThan(Box<Expr>, Box<Expr>),
    GreaterThan(Box<Expr>, Box<Expr>),
    LessEq(Box<Expr>, Box<Expr>),
    GreaterEq(Box<Expr>, Box<Expr>),
    Equals(Box<Expr>, Box<Expr>),
    NotEquals(Box<Expr>, Box<Expr>),
    Or(Box<Expr>, Box<Expr>),
    And(Box<Expr>, Box<Expr>),
}

impl Evaluate for Binary {
    fn evaluate<'s, 'ctx>(&'s self, env: &'ctx Context) -> Result<Value, EvaluateError>
    where
        's: 'ctx,
    {
        match self {
            Self::Mul(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l * r),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "numbers".into(),
                    })
                }
            }),
            Self::Div(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l / r),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "numbers".into(),
                    })
                }
            }),
            Self::Add(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l + r),
                (Value::String(s), Value::String(t)) => Value::from(format!("{}{}", s, t)),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "two numbers or two strings".into(),
                    })
                }
            }),
            Self::Sub(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l - r),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "numbers".into(),
                    })
                }
            }),
            Self::LessThan(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l < r),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "numbers".into(),
                    })
                }
            }),
            Self::GreaterThan(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l > r),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "numbers".into(),
                    })
                }
            }),
            Self::LessEq(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l <= r),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "numbers".into(),
                    })
                }
            }),
            Self::GreaterEq(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l >= r),
                _ => {
                    return Err(EvaluateError::TypeMismatch {
                        expected: "numbers".into(),
                    })
                }
            }),
            Self::Equals(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l == r),
                (Value::String(s), Value::String(t)) => Value::from(s == t),
                (Value::Nil, Value::Nil) => Value::Bool(true),
                (Value::Bool(true), Value::Bool(true)) => Value::Bool(true),
                (Value::Bool(false), Value::Bool(false)) => Value::Bool(true),
                _ => Value::Bool(false),
            }),
            Self::NotEquals(l, r) => Ok(match (l.evaluate(env)?, r.evaluate(env)?) {
                (Value::Number(l), Value::Number(r)) => Value::from(l != r),
                (Value::String(s), Value::String(t)) => Value::from(s != t),
                (Value::Nil, Value::Nil) => Value::Bool(false),
                (Value::Bool(true), Value::Bool(true)) => Value::Bool(false),
                (Value::Bool(false), Value::Bool(false)) => Value::Bool(false),
                _ => Value::Bool(true),
            }),
            Self::Or(l, r) => {
                let a = l.evaluate(env)?;
                tracing::debug!("Or: {a}");
                Ok(if bool::from(&a) {
                    a
                } else {
                    let b = r.evaluate(env)?;
                    tracing::debug!("Or false: {b}");
                    b
                })
            }
            Self::And(l, r) => {
                let a = l.evaluate(env)?;
                tracing::debug!("And: {a}");
                Ok(if bool::from(&a) {
                    let b = r.evaluate(env)?;
                    tracing::debug!("And true: {b}");
                    b
                } else {
                    a
                })
            }
        }
    }
}

impl std::fmt::Display for Binary {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Self::Mul(l, r) => write!(f, "(* {} {})", l, r),
            Self::Div(l, r) => write!(f, "(/ {} {})", l, r),
            Self::Add(l, r) => write!(f, "(+ {} {})", l, r),
            Self::Sub(l, r) => write!(f, "(- {} {})", l, r),
            Self::LessThan(l, r) => write!(f, "(< {} {})", l, r),
            Self::GreaterThan(l, r) => write!(f, "(> {} {})", l, r),
            Self::LessEq(l, r) => write!(f, "(<= {} {})", l, r),
            Self::GreaterEq(l, r) => write!(f, "(>= {} {})", l, r),
            Self::Equals(l, r) => write!(f, "(== {} {})", l, r),
            Self::NotEquals(l, r) => write!(f, "(!= {} {})", l, r),
            Self::Or(l, r) => write!(f, "(or {} {})", l, r),
            Self::And(l, r) => write!(f, "(and {} {})", l, r),
        }
    }
}

#[derive(Clone)]
pub enum Literal {
    True,
    False,
    Nil,
    Number(f64),
    String(String),
    Id(String),
}

impl Literal {
    pub(crate) fn as_string(self) -> Option<String> {
        match self {
            Self::String(s) => Some(s.to_string()),
            Self::Id(id) => Some(id.to_string()),
            _ => None,
        }
    }
}

impl std::fmt::Debug for Literal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::True => write!(f, "True"),
            Self::False => write!(f, "False"),
            Self::Nil => write!(f, "Nil"),
            Self::Number(n) => f.debug_tuple("Number").field(n).finish(),
            Self::String(s) => f.debug_tuple("String").field(s).finish(),
            Self::Id(id) => f.debug_tuple("Id").field(id).finish(),
        }
    }
}

impl PartialEq for Literal {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Number(l0), Self::Number(r0)) => l0 == r0,
            (Self::String(l0), Self::String(r0)) => l0 == r0,
            (Self::Id(l0), Self::Id(r0)) => l0 == r0,
            _ => core::mem::discriminant(self) == core::mem::discriminant(other),
        }
    }
}

impl From<bool> for Literal {
    fn from(b: bool) -> Self {
        if b {
            Self::True
        } else {
            Self::False
        }
    }
}

impl From<f64> for Literal {
    fn from(n: f64) -> Self {
        Self::Number(n)
    }
}

impl From<&str> for Literal {
    fn from(s: &str) -> Self {
        Self::String(s.to_string())
    }
}

impl From<String> for Literal {
    fn from(s: String) -> Self {
        Self::String(s)
    }
}

impl From<usize> for Literal {
    fn from(n: usize) -> Self {
        Self::Number(n as f64)
    }
}

impl From<Literal> for bool {
    fn from(value: Literal) -> Self {
        matches!(
            value,
            Literal::True | Literal::Number(_) | Literal::String(_)
        )
    }
}

impl From<&Literal> for bool {
    fn from(value: &Literal) -> Self {
        matches!(
            value,
            Literal::True | Literal::Number(_) | Literal::String(_)
        )
    }
}

impl Evaluate for Literal {
    fn evaluate<'s, 'ctx>(&'s self, env: &'ctx Context) -> Result<Value, EvaluateError>
    where
        's: 'ctx,
    {
        Ok(match self {
            Self::Id(s) => env
                .get(s)
                .ok_or_else(|| EvaluateError::UndefinedVariable(s.clone()))?,
            // TODO: might change how we handle literals that are functions.
            Self::Nil => Value::Nil,
            Self::True => Value::Bool(true),
            Self::False => Value::Bool(false),
            Self::Number(n) => Value::Number(*n),
            Self::String(s) => Value::String(s.clone()),
        })
    }
}

impl Literal {
    pub(crate) fn parser<'s>(input: &mut Input<'s>) -> ModalResult<Self, Error> {
        trace(
            "literal",
            alt((
                one_of(Token::True).value(Self::True),
                one_of(Token::False).value(Self::False),
                one_of(Token::Nil).value(Self::Nil),
                Self::number,
                Self::string,
                Self::identifier,
            )),
        )
        .parse_next(input)
    }

    fn number<S, E>(input: &mut S) -> ModalResult<Self, E>
    where
        for<'a> S: Stream + StreamIsPartial,
        S::Token: AsRef<Token> + Clone,
        E: ParserError<S>,
    {
        trace(
            "number",
            any.verify_map(|token: S::Token| match token.as_ref() {
                Token::Number(_, n) => Some(Self::Number(*n)),
                _ => None,
            }),
        )
        .parse_next(input)
    }

    fn string<S, E>(input: &mut S) -> ModalResult<Self, E>
    where
        for<'a> S: Stream + StreamIsPartial,
        for<'a> S::Token: AsRef<Token> + Clone,
        S::IterOffsets: Clone,
        E: ParserError<S>,
    {
        trace(
            "string",
            any.verify_map(|token: S::Token| match token.as_ref() {
                Token::StringLiteral(s) => Some(Self::String(s.clone())),
                _ => None,
            }),
        )
        .parse_next(input)
    }

    pub(crate) fn identifier<'s>(input: &mut Input<'s>) -> ModalResult<Self, Error> {
        trace(
            "identifier",
            any.verify_map(|token: &SpannedToken| match &token.token {
                Token::Identifier(s) => Some(Self::Id(s.clone())),
                _ => None,
            }),
        )
        .parse_next(input)
    }
}

impl std::fmt::Display for Literal {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Self::True => write!(f, "true"),
            Self::False => write!(f, "false"),
            Self::Nil => write!(f, "nil"),
            Self::Number(n) => write!(f, "{n}"),
            Self::String(s) => write!(f, "{s}"),
            Self::Id(s) => write!(f, "{s}"),
        }
    }
}

pub fn parse(input: &str) -> Result<Expr, Error> {
    let input = tokenize(input).collect::<Result<Vec<_>, _>>()?;
    let input = TokenSlice::new(&input);
    let result = terminated(Expr::parser, one_of(Token::Eof))
        .parse(input)
        .map_err(Error::from);
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    use winnow::error::ErrMode;

    #[test]
    fn literal_parser_extracts_each_literal_variant() {
        let cases = [
            ("true", Literal::True),
            ("false", Literal::False),
            ("nil", Literal::Nil),
            ("12.5", Literal::Number(12.5)),
            ("\"hello\"", Literal::String("hello".into())),
            ("orchid", Literal::Id("orchid".into())),
        ];
        for (source, expected) in cases {
            let tokens = tokenize(source).collect::<Result<Vec<_>, _>>().unwrap();
            let mut input = TokenSlice::new(&tokens);
            assert_eq!(Literal::parser(&mut input).unwrap(), expected, "{source}");
            assert!(matches!(input[0].token, Token::Eof));
        }
    }

    #[test]
    fn identifier_extracts_name_and_consumes_one_token() {
        let tokens = tokenize("orchid;").collect::<Result<Vec<_>, _>>().unwrap();
        let mut input = winnow::stream::TokenSlice::new(&tokens);
        assert_eq!(
            Literal::identifier(&mut input).unwrap(),
            Literal::Id("orchid".into())
        );
        assert!(matches!(input[0].token, Token::Semicolon));
    }

    #[test]
    fn identifier_backtracks_without_consuming_non_identifier_or_eof() {
        let tokens = tokenize("var").collect::<Result<Vec<_>, _>>().unwrap();
        for original in [tokens.as_slice(), &tokens[1..], &tokens[tokens.len()..]] {
            let mut input = winnow::stream::TokenSlice::new(original);
            assert!(matches!(
                Literal::identifier(&mut input),
                Err(ErrMode::Backtrack(_))
            ));
            assert_eq!(input.len(), original.len());
        }
    }

    #[test]
    fn test_bool() -> anyhow::Result<()> {
        let input = "true\n";
        let res = parse(input).unwrap();
        assert_eq!(res, Expr::Literal(Literal::True));

        let input = "false   \t";
        let res = parse(input).unwrap();
        assert_eq!(res, Expr::Literal(Literal::False));
        Ok(())
    }

    #[test]
    fn test_nil() -> anyhow::Result<()> {
        let input = "     nil   ";
        let res = parse(input).unwrap();
        assert_eq!(res, Expr::Literal(Literal::Nil));
        Ok(())
    }

    #[test]
    fn test_number() -> anyhow::Result<()> {
        let input = "123.45";
        let res = parse(input).unwrap();
        assert_eq!(res, Expr::Literal(Literal::Number(123.45)));
        Ok(())
    }

    #[test]
    fn test_string() -> anyhow::Result<()> {
        let input = "\n \"hello, world!\"";
        let res = parse(input).unwrap();
        assert_eq!(
            res,
            Expr::Literal(Literal::String("hello, world!".to_string()))
        );
        Ok(())
    }

    #[test]
    fn test_unary() -> anyhow::Result<()> {
        let input = "-123.45    ";
        let res = parse(input).unwrap();
        assert_eq!(
            res,
            Expr::Unary(Unary::Negate(Box::new(Expr::Literal(Literal::Number(
                123.45
            )))))
        );

        Ok(())
    }

    #[test]
    fn test_paren() -> anyhow::Result<()> {
        let input = "  !(  -123.45  )\t\n";
        let res = parse(input).unwrap();
        assert_eq!(
            res,
            Expr::Unary(Unary::Not(Box::new(Expr::Group(Box::new(Expr::Unary(
                Unary::Negate(Box::new(Expr::Literal(Literal::Number(123.45))))
            ))))))
        );

        Ok(())
    }

    #[test]
    fn test_term() -> anyhow::Result<()> {
        let input = "123.45 * 67.89 / 10.11";
        let res = parse(input).unwrap();
        assert_eq!(
            res,
            Expr::Binary(Binary::Div(
                Box::new(Expr::Binary(Binary::Mul(
                    Box::new(Expr::Literal(Literal::Number(123.45))),
                    Box::new(Expr::Literal(Literal::Number(67.89)))
                ))),
                Box::new(Expr::Literal(Literal::Number(10.11)))
            ))
        );

        Ok(())
    }

    #[test]
    fn test_term_codecrafters() -> anyhow::Result<()> {
        let input = "(76 * -50 / (56 * 42))";
        let res = parse(input).unwrap();
        assert_eq!(
            res.to_string(),
            "(group (/ (* 76.0 (- 50.0)) (group (* 56.0 42.0))))",
        );

        Ok(())
    }

    #[test]
    fn test_add_sub_codecrafters() {
        let input = "(72 * -62 / (42 * 98))";
        let res = parse(input).unwrap();
        assert_eq!(
            res.to_string(),
            "(group (/ (* 72.0 (- 62.0)) (group (* 42.0 98.0))))",
        );
    }

    #[test]
    fn test_hello_plus_world() {
        let input = r#""hello" + "world""#;
        let res = parse(input).unwrap();
        assert_eq!(res.to_string(), "(+ hello world)",);
    }

    #[test]
    fn test_comparison() {
        let input = "83 < 99 < 115";
        let res = parse(input).unwrap();
        assert_eq!(res.to_string(), "(< (< 83.0 99.0) 115.0)");
    }

    #[test]
    fn test_parse_error() -> anyhow::Result<()> {
        let input = "(
            72 +
            )";
        let res = parse(input);
        assert!(res.is_err());
        assert_eq!(
            res.unwrap_err().to_string(),
            "[line 3] Error at ')': Expect expression."
        );
        Ok(())
    }
}
