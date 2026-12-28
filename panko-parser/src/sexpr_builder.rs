use std::borrow::Cow;
use std::byte_str::ByteStr;
use std::fmt;
use std::iter::once;
use std::iter::repeat;
use std::path::Path;

use itertools::Either;
use panko_lex::Token;
use yansi::Paint as _;

use crate::NO_VALUE;
use crate::SEXPR_INDENT;

const EMPTY: &str = "";

pub struct SExpr<'a> {
    name: Cow<'a, str>,
    params: Vec<Param<'a>>,
    parenthesise_if_empty: bool,
    flat: bool,
}

impl<'a> SExpr<'a> {
    pub fn new(s: impl Into<Cow<'a, str>>) -> Self {
        Self {
            name: s.into(),
            params: vec![],
            parenthesise_if_empty: true,
            flat: false,
        }
    }

    pub fn string(s: impl Into<Cow<'a, str>>) -> Self {
        Self {
            name: s.into(),
            params: vec![],
            parenthesise_if_empty: false,
            flat: false,
        }
    }

    fn list() -> Self {
        Self {
            name: "".into(),
            params: vec![],
            parenthesise_if_empty: true,
            flat: false,
        }
    }

    pub fn display(value: &dyn fmt::Display) -> Self {
        Self {
            name: format!("`{value}`").into(),
            params: vec![],
            parenthesise_if_empty: false,
            flat: false,
        }
    }

    pub fn flat() -> Self {
        Self {
            name: "".into(),
            params: vec![],
            parenthesise_if_empty: false,
            flat: true,
        }
    }

    pub fn lines<T>(mut self, params: impl IntoIterator<Item = &'a T>) -> Self
    where
        T: AsSExpr + 'a,
    {
        self.params
            .extend(params.into_iter().map(|param| Param::Line(param)));
        self
    }

    pub fn line<T>(self, param: &'a T) -> Self
    where
        T: AsSExpr + 'a,
    {
        self.lines([param])
    }

    pub fn lines_explicit_empty<T, IntoIter>(mut self, params: IntoIter) -> Self
    where
        IntoIter: IntoIterator<Item = &'a T>,
        IntoIter::IntoIter: ExactSizeIterator,
        T: AsSExpr + 'a,
    {
        let params = params.into_iter();
        if params.len() == 0 {
            self.params.push(Param::Inherit(&()));
        }
        self.lines(params)
    }

    pub fn inherit(mut self, param: &'a dyn AsSExpr) -> Self {
        self.params.push(Param::Inherit(param));
        self
    }

    pub fn inherit_front(mut self, param: &'a dyn AsSExpr) -> Self {
        self.params.insert(0, Param::Inherit(param));
        self
    }

    pub fn inherit_many<T>(mut self, params: impl IntoIterator<Item = &'a T>) -> Self
    where
        T: AsSExpr + 'a,
    {
        self.params
            .extend(params.into_iter().map(|param| Param::Inherit(param)));
        self
    }

    pub(crate) fn inherit_many_explicit_empty<T, IntoIter>(mut self, params: IntoIter) -> Self
    where
        IntoIter: IntoIterator<Item = &'a T>,
        IntoIter::IntoIter: ExactSizeIterator,
        T: AsSExpr + 'a,
    {
        let params = params.into_iter();
        if params.len() == 0 {
            self.params.push(Param::Inherit(&()));
        }
        self.inherit_many(params)
    }

    pub(crate) fn short_inline_explicit_empty<T, IntoIter>(mut self, params: IntoIter) -> Self
    where
        IntoIter: IntoIterator<Item = &'a T>,
        IntoIter::IntoIter: ExactSizeIterator,
        T: AsSExpr + 'a,
    {
        let params = params.into_iter();
        if params.len() == 0 {
            self.params.push(Param::Inherit(&()));
        }
        else {
            let f = if params.len() == 1 {
                Param::Inherit
            }
            else {
                Param::Line
            };
            self.params.extend(params.map(|param| f(param)));
        }
        self
    }

    pub fn inline_string(mut self, string: String) -> Self {
        self.params.push(Param::InlineString(string));
        self
    }

    fn is_multiline(&self) -> bool {
        self.params
            .iter()
            .any(|param| param.run_as_sexpr().is_multiline())
    }

    fn is_empty(&self) -> bool {
        let Self {
            name,
            params,
            parenthesise_if_empty,
            flat: _,
        } = self;
        name.is_empty() && params.is_empty() && !parenthesise_if_empty
    }

    fn fmt(&self, f: &mut fmt::Formatter, indent: usize) -> fmt::Result {
        let should_parenthesise = self.params.is_empty() && !self.parenthesise_if_empty;
        let (open_paren, close_paren) = if self.flat || should_parenthesise {
            ("", "")
        }
        else {
            ("(", ")")
        };

        let indent = match self.flat {
            true => indent.saturating_sub(SEXPR_INDENT),
            false => indent,
        };
        write!(
            f,
            "{EMPTY:indent$}{open_paren}{}",
            self.name
                .bold()
                .whenever(yansi::Condition::cached(!should_parenthesise)),
            indent = match self.flat {
                true => 0,
                false => indent,
            },
        )?;
        let mut has_line_break = false;
        let first_was_preceded = !self.name.is_empty();
        for (param, was_preceded) in self
            .params
            .iter()
            .map(Param::run_as_sexpr)
            .filter(|param| !param.is_empty())
            .zip(once(first_was_preceded).chain(repeat(true)))
        {
            match param {
                ParamSExpr::Inherit(param) if !param.is_multiline() && !has_line_break => {
                    if was_preceded {
                        write!(f, " ")?;
                    }
                    param.fmt(f, 0)?;
                }
                ParamSExpr::Inherit(param) | ParamSExpr::Line(param) => {
                    if was_preceded {
                        writeln!(f)?;
                    }
                    param.fmt(f, indent + SEXPR_INDENT)?;
                    has_line_break = true;
                }
                ParamSExpr::InlineString(s) if !has_line_break => {
                    if was_preceded {
                        write!(f, " ")?;
                    }
                    write!(f, "{s}")?;
                }
                ParamSExpr::InlineString(s) | ParamSExpr::String(s) => {
                    if was_preceded {
                        writeln!(f)?;
                    }
                    write!(f, "{EMPTY:indent$}{s}", indent = indent + SEXPR_INDENT)?;
                    has_line_break = true;
                }
            }
        }
        write!(f, "{close_paren}")
    }
}

impl fmt::Display for SExpr<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        SExpr::fmt(self, f, 0)
    }
}

enum Param<'a> {
    Line(&'a dyn AsSExpr),
    Inherit(&'a dyn AsSExpr),
    InlineString(String),
    #[expect(unused)]
    String(String),
}

impl<'a> Param<'a> {
    fn run_as_sexpr(&'a self) -> ParamSExpr<'a> {
        match self {
            Self::Line(param) => ParamSExpr::Line(param.as_sexpr()),
            Self::Inherit(param) => ParamSExpr::Inherit(param.as_sexpr()),
            Self::InlineString(s) => ParamSExpr::InlineString(s),
            Self::String(s) => ParamSExpr::String(s),
        }
    }
}

enum ParamSExpr<'a> {
    Line(SExpr<'a>),
    Inherit(SExpr<'a>),
    InlineString(&'a str),
    String(&'a str),
}

impl ParamSExpr<'_> {
    fn is_multiline(&self) -> bool {
        match self {
            Self::Line(_) => true,
            Self::Inherit(param) => param.is_multiline(),
            Self::InlineString(_) => false,
            Self::String(_) => true,
        }
    }

    fn is_empty(&self) -> bool {
        match self {
            Self::Line(line) => line.is_empty(),
            Self::Inherit(param) => param.is_empty(),
            Self::InlineString(_) => false,
            Self::String(_) => false,
        }
    }
}

pub trait AsSExpr {
    fn as_sexpr(&self) -> SExpr;
}

impl<T> AsSExpr for &T
where
    T: AsSExpr,
{
    fn as_sexpr(&self) -> SExpr {
        (*self).as_sexpr()
    }
}

impl<T> AsSExpr for Option<T>
where
    T: AsSExpr,
{
    fn as_sexpr(&self) -> SExpr {
        match self {
            None => ().as_sexpr(),
            Some(value) => value.as_sexpr(),
        }
    }
}

impl AsSExpr for () {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(NO_VALUE)
    }
}

impl<T> AsSExpr for &[T]
where
    T: AsSExpr,
{
    fn as_sexpr(&self) -> SExpr {
        SExpr::list().inherit_many_explicit_empty(*self)
    }
}

impl AsSExpr for Token<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(self.slice())
    }
}

impl AsSExpr for &str {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(*self)
    }
}

impl AsSExpr for &ByteStr {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(format!("{self:?}"))
    }
}

impl<T, U> AsSExpr for Either<T, U>
where
    T: AsSExpr,
    U: AsSExpr,
{
    fn as_sexpr(&self) -> SExpr {
        match self {
            Either::Left(left) => left.as_sexpr(),
            Either::Right(right) => right.as_sexpr(),
        }
    }
}

impl AsSExpr for ! {
    fn as_sexpr(&self) -> SExpr {
        match *self {}
    }
}

impl AsSExpr for &Path {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(format!("{self:?}").cyan().bold().to_string())
    }
}
