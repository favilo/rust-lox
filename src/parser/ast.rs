use std::iter::once;

use winnow::{
    combinator::{alt, delimited, opt, preceded, repeat, terminated, trace},
    seq,
    stream::TokenSlice,
    token::one_of,
    ModalResult, Parser,
};

use crate::{
    error::{Error, EvaluateError},
    interpreter::Context,
    token::{tokenize, Token},
};

use super::{
    expr::{Expr, Literal},
    parse_error, Evaluate, Input, Run, Value,
};

#[derive(Debug, Clone, PartialEq)]
pub struct Ast {
    statements: Vec<Statement>,
}

impl std::fmt::Display for Ast {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for statement in &self.statements {
            writeln!(f, "{}", statement)?;
        }
        Ok(())
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Statement {
    Expr(Expr),
    Print(Expr),
    Var(String, Expr),
    Block(Vec<Statement>),
    If(Expr, Box<Statement>, Option<Box<Statement>>),
    While(Expr, Box<Statement>),
    For(Option<Box<Statement>>, Expr, Option<Expr>, Box<Statement>),
    Function(String, Vec<String>, Box<Statement>),
    Return(Expr),
}

impl std::fmt::Display for Statement {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Statement::Expr(expr) => write!(f, "{};", expr),
            Statement::Print(expr) => write!(f, "print {};", expr),
            Statement::Var(_, expr) => write!(f, "var = {};", expr),
            Statement::Block(vec) => {
                writeln!(f, "{{")?;
                for stmt in vec {
                    writeln!(f, "{}", stmt)?;
                }
                write!(f, "}}")
            }
            Statement::If(expr, statement, statement1) => write!(
                f,
                "if ({}) {}{}",
                expr,
                statement,
                if let Some(statement1) = statement1 {
                    format!(" else {}", statement1)
                } else {
                    "".to_string()
                }
            ),
            Statement::While(expr, statement) => write!(f, "while ({}) {}", expr, statement),
            Statement::For(init, cond, inc, body) => write!(
                f,
                "for ({}; {}; {}) {}",
                init.as_ref()
                    .map(|stmt| format!("{}", stmt))
                    .unwrap_or("".to_string()),
                cond,
                inc.as_ref()
                    .map(|expr| format!("{}", expr))
                    .unwrap_or("".to_string()),
                body,
            ),
            Statement::Function(name, params, body) => {
                write!(f, "fun {}({}) {}", name, params.join(", "), body)
            }
            Statement::Return(expr) => write!(f, "return {};", expr),
        }
    }
}

impl Evaluate for Ast {
    fn evaluate<'s, 'ctx>(&'s self, env: &'ctx Context) -> Result<Value, EvaluateError>
    where
        's: 'ctx,
    {
        let mut last = Value::Nil;
        for statement in &self.statements {
            let result = statement.evaluate(env);
            if let Err(EvaluateError::Return(value)) = result {
                return Ok(value);
            }
            last = result?;
        }

        Ok(last)
    }
}

impl Evaluate for Statement {
    fn evaluate<'s, 'ctx>(&self, env: &'ctx Context) -> Result<Value, EvaluateError>
    where
        's: 'ctx,
    {
        match self {
            Statement::Expr(expr) => {
                tracing::trace!("evaluate: {}", expr);
                expr.evaluate(env)
            }
            Statement::Print(expr) => {
                tracing::trace!("print: {}", expr);
                println!("{}", expr.evaluate(env)?);
                Ok(Value::Nil)
            }
            Statement::Var(name, expr) => {
                tracing::trace!("var: {} = {}", name, expr);
                let value = expr.evaluate(env)?;
                env.declare(name, value.clone());
                tracing::debug!("define: {} = {:?}", name, value);
                tracing::debug!("environment: {:?}", env);
                Ok(value)
            }
            Statement::Block(statements) => {
                tracing::trace!("block: {:?}", statements);
                let mut last = Value::Nil;
                let block_env = env.child();
                tracing::debug!("block environment: {:?}", block_env);
                for statement in statements {
                    let result = statement.evaluate(&block_env);
                    last = result?;
                }
                Ok(last)
            }
            Statement::If(condition, true_s, false_s) => {
                tracing::trace!("if: {} {} {}", condition, true_s, false_s.is_some());
                let condition = bool::from(condition.evaluate(env)?);
                if condition {
                    true_s.evaluate(env)
                } else if let Some(false_s) = false_s {
                    false_s.evaluate(env)
                } else {
                    Ok(Value::Nil)
                }
            }
            Statement::While(condition, stmt) => {
                tracing::trace!("while: {} {}", condition, stmt);
                let mut last = Value::Nil;
                while bool::from(condition.evaluate(env)?) {
                    last = stmt.evaluate(env)?;
                }
                Ok(last)
            }
            Statement::For(init, condition, increment, body) => {
                tracing::trace!("for: {:?} {:?} {:?} {:?}", init, condition, increment, body);
                let for_env = env.child();
                let mut last = Value::Nil;
                if let Some(init) = init {
                    init.evaluate(&for_env)?;
                }
                while bool::from(condition.evaluate(&for_env)?) {
                    last = body.evaluate(&for_env)?;
                    if let Some(increment) = increment {
                        increment.evaluate(&for_env)?;
                    }
                }
                Ok(last)
            }
            Statement::Return(expr) => {
                tracing::trace!("return: {}", expr);
                Err(EvaluateError::Return(expr.evaluate(env)?))
            }
            Statement::Function(name, params, body) => {
                tracing::trace!("function: {name}({}) {body}", params.join(", "));
                let value = Value::Callable(
                    name.to_string(),
                    params.clone(),
                    body.clone().into(),
                    env.child(),
                );
                tracing::debug!("define: {name} = {value:#?}");
                env.set(name, value.clone());
                tracing::debug!("function definition global env: {env:?}");

                Ok(value)
            }
        }
    }
}

impl Run for Ast {
    fn run(&self) -> Result<(), Error> {
        let env = Context::new();
        self.evaluate(&env)?;
        Ok(())
    }
}

impl Ast {
    fn parser<'s>(input: &mut Input<'s>) -> ModalResult<Self, Error> {
        repeat(0.., Statement::parser)
            .map(|statements| Self { statements })
            .parse_next(input)
    }
}

impl Statement {
    fn parser<'s>(input: &mut Input<'s>) -> ModalResult<Self, Error> {
        Self::declaration.parse_next(input)
    }

    fn declaration<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        alt((Self::function, Self::var, Self::stmt)).parse_next(input)
    }

    fn function<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        (
            one_of(Token::Fun).void(),
            alt((Literal::identifier, parse_error("Expect identifier")))
                .verify_map(Literal::as_string),
            delimited(
                one_of(Token::LeftParen),
                Self::argument_names,
                alt((one_of(Token::RightParen), parse_error("Expect ')'"))),
            ),
            Self::block,
        )
            .map(|((), name, params, body)| Statement::Function(name, params, Box::new(body)))
            .parse_next(input)
    }

    fn argument_names<'s>(input: &mut Input<'s>) -> ModalResult<Vec<String>, Error> {
        let head = trace(
            "first argument",
            opt(Literal::identifier.verify_map(Literal::as_string)),
        )
        .parse_next(input)?;
        let Some(head) = head else {
            return Ok(vec![]);
        };

        let rest: Vec<String> = trace(
            "rest of arguments",
            repeat(
                0..,
                preceded(one_of(Token::Comma), Literal::identifier).verify_map(Literal::as_string),
            ),
        )
        .parse_next(input)?;
        Ok(once(head).chain(rest).collect::<Vec<String>>())
    }

    fn stmt<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        alt((
            Self::block,
            Self::condition,
            Self::while_loop,
            Self::for_loop,
            Self::print,
            Self::return_stmt,
            Self::expr_stmt,
        ))
        .parse_next(input)
    }

    fn for_loop<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        (
            one_of(Token::For).void(),
            alt((one_of(Token::LeftParen), parse_error("Expect '('"))).void(),
            alt((
                alt((Self::var, Self::expr_stmt)).map(Some),
                one_of(Token::Semicolon).map(|_| None),
            )),
            opt(Expr::parser),
            one_of(Token::Semicolon).void(),
            opt(Expr::parser),
            alt((one_of(Token::RightParen), parse_error("Expect ')'"))).void(),
            Self::stmt,
        )
            .map(
                |((), (), init, condition, (), increment, (), body): (
                    (),
                    (),
                    Option<Statement>,
                    Option<Expr>,
                    (),
                    Option<Expr>,
                    (),
                    Statement,
                )| {
                    Statement::For(
                        init.map(Box::new),
                        condition.unwrap_or(Expr::Literal(Literal::from(true))),
                        increment,
                        Box::new(body),
                    )
                },
            )
            .parse_next(input)
    }

    fn while_loop<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        (
            (
                one_of(Token::While),
                alt((one_of(Token::LeftParen), parse_error("Expect '('"))),
            )
                .void(),
            Expr::parser,
            alt((one_of(Token::RightParen), parse_error("Expect ')'"))).void(),
            Self::stmt,
        )
            .map(|((), condition, (), stmt)| Statement::While(condition, Box::new(stmt)))
            .parse_next(input)
    }

    fn condition<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        (
            (
                one_of(Token::If),
                alt((one_of(Token::LeftParen), parse_error("Expect '('"))),
            )
                .void(),
            Expr::parser,
            alt((one_of(Token::RightParen), parse_error("Expect ')'"))).void(),
            Self::stmt,
            opt(preceded(one_of(Token::Else), Self::stmt)),
        )
            .map(|((), condition, (), true_s, false_s)| {
                Statement::If(condition, Box::new(true_s), false_s.map(Box::new))
            })
            .parse_next(input)
    }

    fn block<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        delimited(
            one_of(Token::LeftBrace),
            Ast::parser.map(|ast| Statement::Block(ast.statements)),
            alt((one_of(Token::RightBrace), parse_error("Expect '}'"))),
        )
        .parse_next(input)
    }

    fn var<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        let (id, has_var) = seq! {
            _: one_of(Token::Var).void(),
            alt((Literal::identifier, parse_error("expect identifier.")))
                .verify_map(Literal::as_string),
            opt(one_of(Token::Equal).void()).map(|e| e.is_some())
        }
        .parse_next(input)?;

        let var = if has_var {
            let expr = alt((Expr::parser, parse_error("Expect expression"))).parse_next(input)?;
            Statement::Var(id, expr)
        } else {
            Statement::Var(id, Expr::Literal(Literal::Nil))
        };
        alt((one_of(Token::Semicolon), parse_error("Expect ';'")))
            .void()
            .parse_next(input)?;
        Ok(var)
    }

    fn expr_stmt<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        terminated(
            Expr::parser.map(Statement::Expr),
            alt((one_of(Token::Semicolon), parse_error("Expect ';'"))),
        )
        .parse_next(input)
    }

    fn return_stmt<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        let semicolon = |input: &mut Input<'s>| one_of(Token::Semicolon).void().parse_next(input);
        (
            one_of(Token::Return).void(),
            alt((
                terminated(Expr::parser, semicolon).map(Some),
                semicolon.map(|_| None),
            )),
        )
            .map(|((), expr)| Statement::Return(expr.unwrap_or(Expr::Literal(Literal::Nil))))
            .parse_next(input)
    }

    fn print<'s>(input: &mut Input<'s>) -> ModalResult<Statement, Error> {
        let semicolon = |input: &mut Input<'s>| {
            alt((one_of(Token::Semicolon), parse_error("expect expression")))
                .void()
                .parse_next(input)
        };
        (
            one_of(Token::Print).void(),
            terminated(
                alt((Expr::parser, parse_error("expect expression."))),
                semicolon,
            ),
        )
            .map(|((), expr)| Statement::Print(expr))
            .parse_next(input)
    }
}

pub fn parse(input: &str) -> Result<Ast, Error> {
    let input = tokenize(input).collect::<Result<Vec<_>, _>>()?;
    let input = TokenSlice::new(&input);
    let ast = terminated(Ast::parser, one_of(Token::Eof)).parse(input)?;
    Ok(ast)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_mul_div() {
        let input = "1 / 2 * 3;";
        let ast = parse(input).unwrap();
        let res = ast.evaluate(&Context::new());
        assert!(res.is_ok());
        assert_eq!(res.unwrap(), Value::Number(1.0 / 2.0 * 3.0));
    }

    #[test]
    fn test_print_var() {
        let input = "var a = 1; print a;";
        let ast = parse(input).unwrap();
        let res = ast.run();
        assert!(res.is_ok());
    }

    #[test]
    fn test_print_empty() {
        let input = "print;";
        let ast = parse(input);
        assert!(ast.is_err());
        assert_eq!(
            ast.unwrap_err().to_string(),
            "[line 1] Error at ';': expect expression."
        );
    }

    #[test]
    fn test_print_not_keyword() {
        let input = "
            fun printAndModify() {}
            printAndModify();";
        let ast = parse(input).unwrap();
        let res = ast.run();
        assert!(res.is_ok());
    }

    #[test]
    fn test_var() {
        let input = r#"
// This program tests statements that don't have any side effects
19 - 93 >= -46 * 2 / 46 + 77;
true == true;
("hello" == "bar") == ("baz" != "world");
print true;
"#;
        let ast = parse(input).unwrap();
        let res = ast.run();
        assert!(res.is_ok());
    }

    #[test]
    fn test_block() {
        let input = r#"
            var a = 1;
            {
                var b = 2;
                a = 5;
                b = 3;
                a + b;
            }
        "#;
        let env = Context::new();
        let ast: Ast = parse(input).unwrap();
        let res = ast.evaluate(&env).unwrap();
        assert_eq!(res, Value::Number(8.0));
    }

    #[test]
    fn test_condition() {
        let input = r#"if (true) {3;} else {4;}"#;
        let env = Context::new();
        let ast: Ast = parse(input).unwrap();
        let res = ast.evaluate(&env).unwrap();
        assert_eq!(res, Value::Number(3.0));
    }

    #[test]
    fn test_for_loop() {
        let input = r#"
            var a = 0;
            for (var i = 0; i < 10; i = i + 1) {
                a = a + i;
            }
            a;
        "#;
        let env = Context::new();
        let ast: Ast = parse(input).unwrap();
        let res = ast.evaluate(&env).unwrap();
        assert_eq!(res, Value::Number(45.0));
    }

    #[test]
    fn test_nested_fn() {
        let input = r#"
            fun fib(n) {
              if (n < 2) return n;
              return fib(n - 2) + fib(n - 1);
            }
            fib(10);
        "#;

        let env = Context::new();
        let ast: Ast = parse(input).unwrap();
        let res = ast.evaluate(&env).unwrap();
        assert_eq!(res, Value::Number(55.0));
    }
}
