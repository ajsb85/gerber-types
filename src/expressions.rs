use std::collections::hash_map::Entry;
use std::collections::HashMap;
use std::str::Chars;

use crate::{MacroBoolean, MacroDecimal, MacroInteger};
use thiserror::Error;

/// Gerber spec 2024.05 - 4.5.4.3 - "The undefined variables are 0".
#[derive(Debug, Default)]
pub struct MacroContext {
    variables: HashMap<u32, f64>,
}

impl MacroContext {
    pub fn get(&self, variable: u32) -> f64 {
        self.variables.get(&variable).copied().unwrap_or(0.0)
    }

    pub fn put(&mut self, variable: u32, decimal: f64) -> Result<&mut f64, MacroContextError> {
        match self.variables.entry(variable) {
            Entry::Occupied(_) => Err(MacroContextError::AlreadyDefined(variable)),
            Entry::Vacant(entry) => Ok(entry.insert(decimal)),
        }
    }
}

#[derive(Error, Debug, Clone, PartialEq)]
pub enum MacroContextError {
    /// Gerber spec (2024.05) - 4.5.4.3 - "Macro variables cannot be redefined"
    #[error("Already defined. variable: {0}")]
    AlreadyDefined(u32),
}

#[derive(Error, Debug, Clone, PartialEq)]
pub enum MacroExpressionError {
    #[error("Unexpected character: {0}")]
    UnexpectedChar(char),
    #[error("Unexpected end of input")]
    UnexpectedEnd,
    #[error("Invalid number")]
    InvalidNumber,
    #[error("Empty expression")]
    EmptyExpression,
}

pub fn validate_expression(expr: &str) -> Result<(), MacroExpressionError> {
    let mut parser = Parser::new(expr, None);
    parser.validate()
}

pub fn evaluate_expression(expr: &str, ctx: &MacroContext) -> Result<f64, MacroExpressionError> {
    let mut parser = Parser::new(expr, Some(ctx));
    parser.evaluate()
}

pub fn macro_decimal_to_f64(
    macro_decimal: &MacroDecimal,
    context: &MacroContext,
) -> Result<f64, MacroExpressionError> {
    match macro_decimal {
        MacroDecimal::Value(value) => Ok(*value),
        MacroDecimal::Variable(id) => Ok(context.get(*id)),
        MacroDecimal::Expression(args) => evaluate_expression(args, context),
    }
}

pub fn macro_boolean_to_bool(
    macro_boolean: &MacroBoolean,
    context: &MacroContext,
) -> Result<bool, MacroExpressionError> {
    match macro_boolean {
        MacroBoolean::Value(value) => Ok(*value),
        MacroBoolean::Variable(id) => Ok(context.get(*id) == 1.0),
        MacroBoolean::Expression(args) => {
            evaluate_expression(args, context).map(|value| value != 0.0)
        }
    }
}

pub fn macro_integer_to_u32(
    macro_integer: &MacroInteger,
    context: &MacroContext,
) -> Result<u32, MacroExpressionError> {
    match macro_integer {
        MacroInteger::Value(value) => Ok(*value),
        MacroInteger::Variable(id) => Ok(context.get(*id) as u32),
        MacroInteger::Expression(args) => {
            evaluate_expression(args, context).map(|value| value as u32)
        }
    }
}

pub fn macro_decimal_pair_to_f64(
    input: &(MacroDecimal, MacroDecimal),
    context: &MacroContext,
) -> Result<(f64, f64), MacroExpressionError> {
    let (x, y) = (
        macro_decimal_to_f64(&input.0, context)?,
        macro_decimal_to_f64(&input.1, context)?,
    );
    Ok((x, y))
}

struct Parser<'a> {
    chars: Chars<'a>,
    lookahead: Option<char>,
    ctx: Option<&'a MacroContext>,
}

impl<'a> Parser<'a> {
    fn new(expr: &'a str, ctx: Option<&'a MacroContext>) -> Self {
        let mut chars = expr.chars();
        let lookahead = chars.next();
        Self {
            chars,
            lookahead,
            ctx,
        }
    }

    fn validate(&mut self) -> Result<(), MacroExpressionError> {
        if self.peek().is_none() {
            return Err(MacroExpressionError::EmptyExpression);
        }

        self.parse_expression()?;
        self.eat_whitespace();
        match self.peek() {
            Some(ch) => Err(MacroExpressionError::UnexpectedChar(ch)),
            None => Ok(()),
        }
    }

    fn evaluate(&mut self) -> Result<f64, MacroExpressionError> {
        if self.peek().is_none() {
            return Err(MacroExpressionError::EmptyExpression);
        }

        let result = self.parse_expression()?;
        self.eat_whitespace();
        match self.peek() {
            Some(ch) => Err(MacroExpressionError::UnexpectedChar(ch)),
            None => Ok(result),
        }
    }

    fn peek(&self) -> Option<char> {
        self.lookahead
    }

    fn bump(&mut self) -> Option<char> {
        let current = self.lookahead;
        self.lookahead = self.chars.next();
        current
    }

    fn eat_whitespace(&mut self) {
        while matches!(self.peek(), Some(ch) if ch.is_whitespace()) {
            self.bump();
        }
    }

    fn parse_expression(&mut self) -> Result<f64, MacroExpressionError> {
        let mut value = self.parse_term()?;
        loop {
            self.eat_whitespace();
            match self.peek() {
                Some('+') => {
                    self.bump();
                    value += self.parse_term()?;
                }
                Some('-') => {
                    self.bump();
                    value -= self.parse_term()?;
                }
                _ => break,
            }
        }
        Ok(value)
    }

    fn parse_term(&mut self) -> Result<f64, MacroExpressionError> {
        let mut value = self.parse_unary()?;
        loop {
            self.eat_whitespace();
            match self.peek() {
                Some('/') => {
                    self.bump();
                    value /= self.parse_unary()?;
                }
                Some('x') => {
                    self.bump();
                    value *= self.parse_unary()?;
                }
                _ => break,
            }
        }
        Ok(value)
    }

    fn parse_unary(&mut self) -> Result<f64, MacroExpressionError> {
        self.eat_whitespace();
        match self.peek() {
            Some('+') => {
                self.bump();
                self.parse_unary()
            }
            Some('-') => {
                self.bump();
                self.parse_unary().map(|value| -value)
            }
            _ => self.parse_primary(),
        }
    }

    fn parse_primary(&mut self) -> Result<f64, MacroExpressionError> {
        self.eat_whitespace();
        match self.peek() {
            Some('(') => {
                self.bump();
                let value = self.parse_expression()?;
                self.eat_whitespace();
                match self.bump() {
                    Some(')') => Ok(value),
                    Some(ch) => Err(MacroExpressionError::UnexpectedChar(ch)),
                    None => Err(MacroExpressionError::UnexpectedEnd),
                }
            }
            Some('$') => self.parse_variable(),
            Some(ch) if ch.is_ascii_digit() || ch == '.' => self.parse_number(),
            Some(ch) => Err(MacroExpressionError::UnexpectedChar(ch)),
            None => Err(MacroExpressionError::UnexpectedEnd),
        }
    }

    fn parse_number(&mut self) -> Result<f64, MacroExpressionError> {
        let mut value = String::new();

        while let Some(ch) = self.peek() {
            if ch.is_ascii_digit() || ch == '.' {
                value.push(ch);
                self.bump();
            } else {
                break;
            }
        }

        value
            .parse::<f64>()
            .map_err(|_| MacroExpressionError::InvalidNumber)
    }

    fn parse_variable(&mut self) -> Result<f64, MacroExpressionError> {
        self.bump();
        let mut variable = String::new();

        while let Some(ch) = self.peek() {
            if ch.is_ascii_digit() {
                variable.push(ch);
                self.bump();
            } else {
                break;
            }
        }

        let id = variable
            .parse::<u32>()
            .map_err(|_| MacroExpressionError::InvalidNumber)?;
        Ok(self.ctx.map(|ctx| ctx.get(id)).unwrap_or(0.0))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn evaluate_addition_same_variable() {
        let mut ctx = MacroContext::default();
        ctx.put(1, 5.0).unwrap();

        let result = evaluate_expression("$1+$1", &ctx).unwrap();
        assert_eq!(result, 10.0);
    }

    #[test]
    fn evaluate_division_two_variables() {
        let mut ctx = MacroContext::default();
        ctx.put(1, 5.0).unwrap();
        ctx.put(2, 2.0).unwrap();

        let result = evaluate_expression("$1/$2", &ctx).unwrap();
        assert_eq!(result, 2.5);
    }

    #[test]
    fn evaluate_multiplication_two_variables_using_x() {
        let mut ctx = MacroContext::default();
        ctx.put(1, 5.0).unwrap();
        ctx.put(2, 2.0).unwrap();

        let result = evaluate_expression("$1x$2", &ctx).unwrap();
        assert_eq!(result, 10.0);
    }

    #[test]
    fn evaluate_multiplication_with_literals() {
        let mut ctx = MacroContext::default();
        ctx.put(1, 0.25).unwrap();

        assert_eq!(evaluate_expression("10.0x$1", &ctx).unwrap(), 2.5);
        assert_eq!(evaluate_expression("10x$1", &ctx).unwrap(), 2.5);
    }

    #[test]
    fn evaluate_precedence_and_parentheses() {
        let mut ctx = MacroContext::default();
        ctx.put(1, 5.0).unwrap();
        ctx.put(2, 2.0).unwrap();

        assert_eq!(evaluate_expression("$1-$2/$2", &ctx).unwrap(), 4.0);
        assert_eq!(evaluate_expression("($1-$2)/$2", &ctx).unwrap(), 1.5);
    }

    #[test]
    fn evaluate_unary_signs() {
        let mut ctx = MacroContext::default();
        ctx.put(1, 2.0).unwrap();

        assert_eq!(evaluate_expression("-$1", &ctx).unwrap(), -2.0);
        assert_eq!(evaluate_expression("+$1", &ctx).unwrap(), 2.0);
        assert_eq!(evaluate_expression("-(1+$1)", &ctx).unwrap(), -3.0);
        assert_eq!(evaluate_expression("2x-3", &ctx).unwrap(), -6.0);
    }

    #[test]
    fn undefined_variables_evaluate_to_zero() {
        let ctx = MacroContext::default();
        assert_eq!(evaluate_expression("$99+1", &ctx).unwrap(), 1.0);
    }

    #[test]
    fn validate_accepts_whitespace() {
        assert_eq!(validate_expression(" ( $1 + 2 ) x -3 "), Ok(()));
    }

    #[test]
    fn validate_rejects_empty_expression() {
        assert_eq!(
            validate_expression(""),
            Err(MacroExpressionError::EmptyExpression)
        );
    }

    #[test]
    fn validate_rejects_leftover_tokens() {
        assert_eq!(
            validate_expression("1+2foo"),
            Err(MacroExpressionError::UnexpectedChar('f'))
        );
    }

    #[test]
    fn validate_rejects_invalid_variable() {
        assert_eq!(
            validate_expression("$"),
            Err(MacroExpressionError::InvalidNumber)
        );
    }

    #[test]
    fn validate_rejects_unclosed_parentheses() {
        assert_eq!(
            validate_expression("(1+2"),
            Err(MacroExpressionError::UnexpectedEnd)
        );
    }

    #[test]
    fn validate_rejects_invalid_token() {
        assert_eq!(
            validate_expression("1+sin(0)"),
            Err(MacroExpressionError::UnexpectedChar('s'))
        );
    }

    #[test]
    fn conversion_helpers_use_shared_evaluator() {
        let mut ctx = MacroContext::default();
        ctx.put(1, 4.0).unwrap();
        ctx.put(2, 3.0).unwrap();

        assert_eq!(
            macro_decimal_to_f64(&MacroDecimal::Expression("$1+$2".to_string()), &ctx).unwrap(),
            7.0
        );
        assert!(
            macro_boolean_to_bool(&MacroBoolean::Expression("$1-3".to_string()), &ctx).unwrap()
        );
        assert_eq!(
            macro_integer_to_u32(&MacroInteger::Expression("($1+$2)/2".to_string()), &ctx).unwrap(),
            3
        );
        assert_eq!(
            macro_decimal_pair_to_f64(
                &(
                    MacroDecimal::Expression("$1-1".to_string()),
                    MacroDecimal::Expression("$2+1".to_string())
                ),
                &ctx
            )
            .unwrap(),
            (3.0, 4.0)
        );
    }
}
