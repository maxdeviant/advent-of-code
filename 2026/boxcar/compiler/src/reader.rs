//! Turns Boxcar source text into expressions.
//!
//! - `[f a b]` is a form (a car)
//! - `{1 2 3}` is a list literal
//! - `"..."` is a string, `42` / `-7` are ints, everything else is a symbol
//! - `;` starts a comment that runs to the end of the line

use std::iter::Peekable;
use std::rc::Rc;
use std::str::Chars;

use crate::error::{Error, Result};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Span {
    pub line: usize,
    pub col: usize,
}

#[derive(Debug, Clone)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ExprKind {
    Int(i64),
    Str(Rc<str>),
    Sym(Rc<str>),
    Form(Vec<Expr>),
    List(Vec<Expr>),
}

impl Expr {
    pub fn as_sym(&self) -> Option<&str> {
        match &self.kind {
            ExprKind::Sym(name) => Some(name),
            _ => None,
        }
    }

    /// The name at the head of a form, e.g. `train` for `[train ...]`.
    pub fn head(&self) -> Option<&str> {
        match &self.kind {
            ExprKind::Form(items) => items.first()?.as_sym(),
            _ => None,
        }
    }
}

pub fn read(src: &str) -> Result<Vec<Expr>> {
    let mut reader = Reader {
        chars: src.chars().peekable(),
        line: 1,
        col: 1,
    };
    let mut exprs = Vec::new();
    loop {
        reader.skip_trivia();
        if reader.peek().is_none() {
            return Ok(exprs);
        }
        exprs.push(reader.read_expr()?);
    }
}

struct Reader<'a> {
    chars: Peekable<Chars<'a>>,
    line: usize,
    col: usize,
}

fn is_delimiter(c: char) -> bool {
    c.is_whitespace() || matches!(c, '[' | ']' | '{' | '}' | '"' | ';')
}

impl Reader<'_> {
    fn span(&self) -> Span {
        Span {
            line: self.line,
            col: self.col,
        }
    }

    fn peek(&mut self) -> Option<char> {
        self.chars.peek().copied()
    }

    fn bump(&mut self) -> Option<char> {
        let c = self.chars.next()?;
        if c == '\n' {
            self.line += 1;
            self.col = 1;
        } else {
            self.col += 1;
        }
        Some(c)
    }

    fn skip_trivia(&mut self) {
        while let Some(c) = self.peek() {
            if c.is_whitespace() {
                self.bump();
            } else if c == ';' {
                while let Some(c) = self.bump() {
                    if c == '\n' {
                        break;
                    }
                }
            } else {
                break;
            }
        }
    }

    fn read_expr(&mut self) -> Result<Expr> {
        self.skip_trivia();
        let span = self.span();
        let kind = match self.peek() {
            None => return Err(Error::at(span, "unexpected end of file")),
            Some('[') => {
                self.bump();
                ExprKind::Form(self.read_seq(']', span)?)
            }
            Some('{') => {
                self.bump();
                ExprKind::List(self.read_seq('}', span)?)
            }
            Some(c @ (']' | '}')) => return Err(Error::at(span, format!("unexpected `{c}`"))),
            Some('"') => self.read_string(span)?,
            Some(_) => self.read_atom(),
        };
        Ok(Expr { kind, span })
    }

    fn read_seq(&mut self, close: char, open: Span) -> Result<Vec<Expr>> {
        let mut items = Vec::new();
        loop {
            self.skip_trivia();
            match self.peek() {
                None => {
                    let opener = if close == ']' { '[' } else { '{' };
                    return Err(Error::at(open, format!("unclosed `{opener}`")));
                }
                Some(c) if c == close => {
                    self.bump();
                    return Ok(items);
                }
                Some(c @ (']' | '}')) => {
                    return Err(Error::at(
                        self.span(),
                        format!("expected `{close}`, found `{c}`"),
                    ));
                }
                Some(_) => items.push(self.read_expr()?),
            }
        }
    }

    fn read_string(&mut self, open: Span) -> Result<ExprKind> {
        self.bump();
        let mut s = String::new();
        loop {
            let escape_span = self.span();
            match self.bump() {
                None => return Err(Error::at(open, "unterminated string")),
                Some('"') => return Ok(ExprKind::Str(s.into())),
                Some('\\') => match self.bump() {
                    Some('n') => s.push('\n'),
                    Some('t') => s.push('\t'),
                    Some('\\') => s.push('\\'),
                    Some('"') => s.push('"'),
                    Some(c) => {
                        return Err(Error::at(escape_span, format!("unknown escape `\\{c}`")));
                    }
                    None => return Err(Error::at(open, "unterminated string")),
                },
                Some(c) => s.push(c),
            }
        }
    }

    fn read_atom(&mut self) -> ExprKind {
        let mut text = String::new();
        while let Some(c) = self.peek() {
            if is_delimiter(c) {
                break;
            }
            text.push(c);
            self.bump();
        }
        match text.parse::<i64>() {
            Ok(n) => ExprKind::Int(n),
            Err(_) => ExprKind::Sym(text.into()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_nested_forms() {
        let exprs = read("[train {1 -2} [top 3]] ; comment\n\"a\\nb\"").unwrap();
        assert_eq!(exprs.len(), 2);
        let ExprKind::Form(items) = &exprs[0].kind else {
            panic!("expected form");
        };
        assert_eq!(items[0].as_sym(), Some("train"));
        assert!(
            matches!(&items[1].kind, ExprKind::List(xs) if matches!(xs[1].kind, ExprKind::Int(-2)))
        );
        assert!(matches!(&exprs[1].kind, ExprKind::Str(s) if &**s == "a\nb"));
        assert_eq!(exprs[1].span, Span { line: 2, col: 1 });
    }

    #[test]
    fn reports_unclosed_cars() {
        let err = read("\n  [train [top 3]").unwrap_err();
        assert_eq!(err.to_string(), "2:3: unclosed `[`");
    }
}
