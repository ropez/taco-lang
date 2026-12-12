use std::cmp;
use std::collections::VecDeque;
use std::{fmt, ops, result, sync::Arc};

use crate::{
    error::{ParseError, ParseErrorKind},
    ident::Ident,
};

type Result<T> = result::Result<T, ParseError>;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Loc {
    pub(crate) start: usize,
    pub(crate) end: usize,
}

impl Loc {
    pub const fn start() -> Self {
        Self { start: 0, end: 0 }
    }

    // XXX Same as start
    pub const fn void() -> Self {
        Self { start: 0, end: 0 }
    }

    pub fn new(start: usize, end: usize) -> Self {
        Self { start, end }
    }

    pub fn span(start: Loc, end: Loc) -> Self {
        Self {
            start: cmp::min(start.start, end.start),
            end: cmp::max(start.end, end.end),
        }
    }

    pub fn contains(&self, pos: usize) -> bool {
        self.start <= pos && self.end > pos
    }
}

#[derive(Clone)]
pub struct Src<T> {
    inner: T,
    pub(crate) loc: Loc,
}

impl<T> Src<T>
where
    T: Clone,
{
    pub fn cloned(&self) -> T {
        self.inner.clone()
    }
}

impl<T> Src<T> {
    pub fn into_inner(self) -> T {
        self.inner
    }
}

impl<T> fmt::Debug for Src<T>
where
    T: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.inner, f)
    }
}

impl<T> Src<T> {
    pub(crate) fn new(expr: T, loc: Loc) -> Self {
        Self { inner: expr, loc }
    }

    pub(crate) fn void(expr: impl Into<T>) -> Self {
        Self {
            inner: expr.into(),
            loc: Loc::void(),
        }
    }
}

impl<T> AsRef<T> for Src<T> {
    fn as_ref(&self) -> &T {
        &self.inner
    }
}

impl<T> ops::Deref for Src<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.inner
    }
}

// Add .at() to all types in this crate
pub(crate) trait AtLoc: Sized {
    fn at(self, loc: Loc) -> Src<Self>;
}

impl<T> AtLoc for T {
    fn at(self, loc: Loc) -> Src<Self> {
        Src::new(self, loc)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum QuotationKind {
    DoubleQuote,
    TripleQuotes,
}

#[derive(Debug, Clone, PartialEq)]
pub enum TokenKind {
    Assign,
    LeftParen,
    RightParen,
    LeftBrace,
    RightBrace,
    LeftSquare,
    RightSquare,
    Question,
    Tilde,
    Coalesce,
    Alpha,
    Exclamation,
    Pipe,
    LogicAnd,
    LogicOr,
    Equal,
    NotEqual,
    LessThan,
    GreaterThan,
    LessOrEqual,
    GreaterOrEqual,
    Matches,
    Comma,
    Colon,
    DoubleColon,
    Dot,
    Spread,
    Plus,
    Minus,
    Multiply,
    Divide,
    Modulo,
    Identifier(Ident),

    Quotation(QuotationKind),

    Dollar,
    Escape(char),

    Number(i64),
    Char(char),
    NewLine,
    Comment(Arc<str>),

    // Keywords
    Fun,
    Return,
    Arguments,
    True,
    False,
    If,
    Else,
    While,
    For,
    Break,
    Continue,
    In,
    Rec,
    Union,
    Enum,
    Match,
    Assert,
    Spawn,
}

pub type Token = Src<TokenKind>;

pub struct Tokenizer<'a> {
    src: &'a str,
    loc: Loc,
}

impl<'a> Tokenizer<'a> {
    pub fn new(src: &'a str) -> Self {
        Self {
            src,
            loc: Loc::start(),
        }
    }

    pub(crate) fn next_token(&mut self) -> Result<Option<Token>> {
        self.skip_blanks();

        let token = match self.read_char() {
            None => None,
            Some(c) => match c {
                '#' => {
                    let s = self.take_until(|c| c == '\n').into();
                    Some(self.produce(TokenKind::Comment(s)))
                }
                '=' => {
                    if self.take_if_eq('=') {
                        Some(self.produce(TokenKind::Equal))
                    } else {
                        Some(self.produce(TokenKind::Assign))
                    }
                }
                '.' => {
                    if self.take_if_eq('.') {
                        Some(self.produce(TokenKind::Spread))
                    } else {
                        Some(self.produce(TokenKind::Dot))
                    }
                }
                '+' => Some(self.produce(TokenKind::Plus)),
                '-' => Some(self.produce(TokenKind::Minus)),
                '*' => Some(self.produce(TokenKind::Multiply)),
                '/' => Some(self.produce(TokenKind::Divide)),
                '%' => Some(self.produce(TokenKind::Modulo)),
                '@' => Some(self.produce(TokenKind::Alpha)),
                '!' => {
                    if self.take_if_eq('=') {
                        Some(self.produce(TokenKind::NotEqual))
                    } else {
                        Some(self.produce(TokenKind::Exclamation))
                    }
                }
                '&' => {
                    if self.take_if_eq('&') {
                        Some(self.produce(TokenKind::LogicAnd))
                    } else {
                        return Err(ParseError::unexpected_token().at(self.loc));
                    }
                }
                '|' => {
                    if self.take_if_eq('|') {
                        Some(self.produce(TokenKind::LogicOr))
                    } else {
                        Some(self.produce(TokenKind::Pipe))
                    }
                }
                '(' => Some(self.produce(TokenKind::LeftParen)),
                ')' => Some(self.produce(TokenKind::RightParen)),
                '{' => Some(self.produce(TokenKind::LeftBrace)),
                '}' => Some(self.produce(TokenKind::RightBrace)),
                '[' => Some(self.produce(TokenKind::LeftSquare)),
                ']' => Some(self.produce(TokenKind::RightSquare)),
                '~' => {
                    if self.take_if_eq('=') {
                        Some(self.produce(TokenKind::Matches))
                    } else {
                        Some(self.produce(TokenKind::Tilde))
                    }
                }
                '?' => {
                    if self.take_if_eq('?') {
                        Some(self.produce(TokenKind::Coalesce))
                    } else {
                        Some(self.produce(TokenKind::Question))
                    }
                }
                '<' => {
                    if self.take_if_eq('=') {
                        Some(self.produce(TokenKind::LessOrEqual))
                    } else {
                        Some(self.produce(TokenKind::LessThan))
                    }
                }
                '>' => {
                    if self.take_if_eq('=') {
                        Some(self.produce(TokenKind::GreaterOrEqual))
                    } else {
                        Some(self.produce(TokenKind::GreaterThan))
                    }
                }
                ',' => Some(self.produce(TokenKind::Comma)),
                ':' => {
                    if self.take_if_eq(':') {
                        Some(self.produce(TokenKind::DoubleColon))
                    } else {
                        Some(self.produce(TokenKind::Colon))
                    }
                }
                '\n' => Some(self.produce(TokenKind::NewLine)),
                '"' => {
                    if self.remaining().starts_with(r#""""#) {
                        self.skip(2);
                        Some(self.produce(TokenKind::Quotation(QuotationKind::TripleQuotes)))
                    } else {
                        Some(self.produce(TokenKind::Quotation(QuotationKind::DoubleQuote)))
                    }
                }
                '$' => Some(self.produce(TokenKind::Dollar)),
                '\\' => {
                    let ch = self.expect_char()?;
                    Some(self.produce(TokenKind::Escape(ch)))
                }
                '\'' => {
                    let s = self.find_char()?;
                    Some(self.produce(TokenKind::Char(s)))
                }
                '0'..='9' => {
                    self.untake();
                    let s = self.find_number()?;
                    Some(self.produce(TokenKind::Number(s)))
                }
                'A'..='Z' | 'a'..='z' | '_' => {
                    self.untake();
                    let s = self.find_ident();
                    match s.as_str() {
                        "fun" => Some(self.produce(TokenKind::Fun)),
                        "return" => Some(self.produce(TokenKind::Return)),
                        "arguments" => Some(self.produce(TokenKind::Arguments)),
                        "true" => Some(self.produce(TokenKind::True)),
                        "false" => Some(self.produce(TokenKind::False)),
                        "if" => Some(self.produce(TokenKind::If)),
                        "else" => Some(self.produce(TokenKind::Else)),
                        "while" => Some(self.produce(TokenKind::While)),
                        "for" => Some(self.produce(TokenKind::For)),
                        "break" => Some(self.produce(TokenKind::Break)),
                        "continue" => Some(self.produce(TokenKind::Continue)),
                        "in" => Some(self.produce(TokenKind::In)),
                        "rec" => Some(self.produce(TokenKind::Rec)),
                        "union" => Some(self.produce(TokenKind::Union)),
                        "enum" => Some(self.produce(TokenKind::Enum)),
                        "match" => Some(self.produce(TokenKind::Match)),
                        "assert" => Some(self.produce(TokenKind::Assert)),
                        "spawn" => Some(self.produce(TokenKind::Spawn)),
                        _ => Some(self.produce(TokenKind::Identifier(s))),
                    }
                }
                _ => {
                    return Err(ParseError::unexpected_token().at(self.loc));
                }
            },
        };

        Ok(token)
    }

    // Return literal string characters until an interpolation or end of string is found.
    pub(crate) fn next_string_chars(&mut self, quotation: &QuotationKind) -> Result<Src<&'a str>> {
        let delimiter_str = match quotation {
            QuotationKind::DoubleQuote => r#"""#,
            QuotationKind::TripleQuotes => r#"""""#,
        };

        let s = self.find_inner_str(delimiter_str)?;

        Ok(s.at(self.loc))
    }

    fn skip_blanks(&mut self) {
        let p = self
            .remaining()
            .find(|c| c != ' ')
            .unwrap_or_else(|| self.remaining().len());
        self.skip(p);
    }

    fn remaining(&self) -> &'a str {
        &self.src[self.loc.end..]
    }

    fn peek(&mut self) -> Option<char> {
        self.remaining().chars().next()
    }

    fn expect_char(&mut self) -> Result<char> {
        if let Some(ch) = self.read_char() {
            Ok(ch)
        } else {
            Err(ParseError::new(ParseErrorKind::UnexpectedEndOfInput).at(self.loc))
        }
    }

    fn read_char(&mut self) -> Option<char> {
        match self.peek() {
            Some(ch) => {
                let l = ch.len_utf8();
                self.loc = Loc::new(self.loc.start, self.loc.end + l);
                Some(ch)
            }
            None => None,
        }
    }

    fn untake(&mut self) {
        self.loc = Loc::new(self.loc.start, self.loc.start);
    }

    fn take_if_eq(&mut self, ch: char) -> bool {
        match self.peek() {
            Some(c) => {
                if c == ch {
                    let l = ch.len_utf8();
                    self.loc = Loc::new(self.loc.start, self.loc.end + l);
                    true
                } else {
                    false
                }
            }
            None => false,
        }
    }

    fn skip(&mut self, amount: usize) {
        let end = self.loc.end + amount;
        self.loc = Loc::new(end, end);
    }

    fn produce(&mut self, kind: TokenKind) -> Token {
        let loc = self.loc;
        self.loc = Loc::new(self.loc.end, self.loc.end);
        Token { inner: kind, loc }
    }

    fn find_inner_str(&mut self, delimiter: &str) -> Result<&'a str> {
        let cur = &self.src[self.loc.start..];
        let mut e = 0;
        while e < cur.len() {
            let r = &cur[e..];
            if r.starts_with(delimiter) || r.starts_with('$') || r.starts_with('\\') {
                self.loc.end = self.loc.start + e;
                return Ok(cur[..e].into());
            }

            if let Some(ch) = cur[e..].chars().next() {
                e += ch.len_utf8();
            } else {
                break;
            }
        }
        Err(ParseError::new(ParseErrorKind::UnexpectedEndOfInput).at(self.loc))
    }

    fn find_char(&mut self) -> Result<char> {
        let c = self.expect_char()?;
        let c = if c == '\\' {
            match self.read_char() {
                Some('\\') => '\\',
                Some('n') => '\n',
                Some('r') => '\r',
                _ => return Err(ParseError::unexpected_token().at(self.loc)),
            }
        } else {
            c
        };

        let t = self.expect_char()?;
        if t != '\'' {
            return Err(ParseError::new(ParseErrorKind::UnexpectedToken).at(self.loc));
        }
        Ok(c)
    }

    fn find_ident(&mut self) -> Ident {
        self.take_until(|ch| !is_ident_char(ch)).into()
    }

    fn find_number(&mut self) -> Result<i64> {
        let s = self.take_until(|ch| !ch.is_numeric());

        s.parse()
            .map_err(|_| ParseError::new(ParseErrorKind::InvalidNumber).at(self.loc))
    }

    fn take_until<P>(&mut self, pattern: P) -> &str
    where
        P: FnMut(char) -> bool,
    {
        let cur = &self.src[self.loc.start..];
        if let Some(p) = cur.find(pattern) {
            self.loc.end = self.loc.start + p;
            &cur[..p]
        } else {
            self.loc.end = self.src.len();
            cur
        }
    }
}

pub(crate) fn is_ident_char(ch: char) -> bool {
    ch.is_ascii_alphanumeric() || ch == '_'
}

/// A wrapper type around the Tokenizer that lets the parser peek at the nth next token.
pub struct PeekableTokenizer<'a> {
    iter: Tokenizer<'a>,
    buf: VecDeque<Token>,
}

impl<'a> PeekableTokenizer<'a> {
    pub fn new(iter: Tokenizer<'a>) -> Self {
        Self {
            iter,
            buf: VecDeque::new(),
        }
    }

    pub fn next_token(&mut self) -> Result<Option<Token>> {
        if let Some(token) = self.buf.pop_front() {
            Ok(Some(token))
        } else {
            self.iter.next_token()
        }
    }

    pub fn peek_token(&mut self) -> Result<Option<&Token>> {
        self.peek_nth_token(0)
    }

    pub fn peek_nth_token(&mut self, n: usize) -> Result<Option<&Token>> {
        while n >= self.buf.len() {
            let item = self.iter.next_token()?;
            if let Some(item) = item {
                self.buf.push_back(item);
            } else {
                return Ok(None);
            }
        }
        Ok(Some(&self.buf[n]))
    }

    pub fn peek_kind(&mut self) -> Result<Option<&TokenKind>> {
        self.peek_nth_kind(0)
    }

    pub fn peek_nth_kind(&mut self, n: usize) -> Result<Option<&TokenKind>> {
        Ok(self.peek_nth_token(n)?.map(|t| t.as_ref()))
    }

    pub fn next_string_chars(&mut self, quotation: &QuotationKind) -> Result<Src<&'a str>> {
        if self.buf.is_empty() {
            self.iter.next_string_chars(quotation)
        } else {
            panic!("parser peeked into string");
        }
    }
}
