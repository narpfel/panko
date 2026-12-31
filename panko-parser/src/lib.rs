#![feature(byte_str)]
#![feature(closure_track_caller)]
#![feature(cmp_minmax)]
#![feature(coverage_attribute)]
#![feature(exact_bitshifts)]
#![feature(gen_blocks)]
#![feature(stmt_expr_attributes)]
#![feature(try_blocks)]
#![feature(type_alias_impl_trait)]
#![feature(unqualified_local_imports)]

use std::cell::RefCell;
use std::fmt;
use std::iter::empty;
use std::path::Path;

use ariadne::Color::Blue;
use ariadne::Color::Red;
use ariadne::Fmt as _;
use itertools::Either;
use itertools::Itertools as _;
use lalrpop_util::ParseError;
use panko_lex::LexerHacked;
use panko_lex::Loc;
use panko_lex::Token;
use panko_lex::TokenKind;
use panko_lex::TypedefNames;
pub use panko_report::Report;
use panko_report::Sliced as _;

use crate::ast::FromError;
use crate::ast::IntegralKind;
use crate::ast::ParsedSpecifiers;
use crate::ast::QualifiedType;
use crate::ast::Signedness;
pub use crate::preprocess::preprocess;
use crate::sexpr_builder::AsSExpr as _;

mod as_sexpr;
pub mod ast;
pub mod char_literal;
mod grammar;
pub mod nonempty;
pub mod preprocess;
pub mod sexpr_builder;

const SEXPR_INDENT: usize = 3;
pub const NO_VALUE: &str = "∅";

#[derive(Debug, Clone, Copy, Report)]
#[exit_code(1)]
enum Error<'a> {
    #[error("lexer error")]
    #[diagnostics(at(colour = Red, label = "lexer failed here"))]
    LexerFailed { at: Loc<'a> },

    #[error("unterminated block comment")]
    #[diagnostics(at(colour = Red, label = "comment opened here"))]
    UnterminatedBlockComment { at: Loc<'a> },

    #[error("unterminated string literal")]
    #[diagnostics(at(colour = Red))]
    UnterminatedStringLiteral { at: Loc<'a> },

    #[error("unterminated character constant")]
    #[diagnostics(at(colour = Red))]
    UnterminatedCharConstant { at: Loc<'a> },

    #[error("unexpected token `{slice}` of kind `{kind}`")]
    #[diagnostics(at(colour = Red, label = "expected one of the following token kinds: {expected}"))]
    #[with(
        slice = at.slice().escape_debug(),
        kind = format!("{:?}", at.kind).fg(Red),
    )]
    UnexpectedToken {
        at: Token<'a>,
        expected: Strings<'a>,
    },
}

impl<'a> Error<'a> {
    fn from_lexer_error(kind: panko_lex::ErrorKind, at: Loc<'a>) -> Self {
        match kind {
            panko_lex::ErrorKind::UnterminatedBlockComment => Self::UnterminatedBlockComment { at },
            panko_lex::ErrorKind::Other => Self::LexerFailed { at },
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct Strings<'a>(&'a [&'a str]);

impl Strings<'_> {
    fn slice(&self) -> String {
        format!("[{}]", self.0.iter().join(", "))
    }
}

#[derive(Debug, Report)]
#[exit_code(1)]
enum Diagnostic<'a> {
    #[error("{message}")]
    #[diagnostics(
        specifiers(colour = Blue, label = "previous type"),
        at(colour = Red, label = "cannot combine `{token}` with previous type `{ty}`"),
    )]
    #[with(
        token = at.token,
        ty = ty.fg(Blue),
    )]
    InvalidTypeSpecifierCombination {
        message: &'a str,
        at: TypeSpecifier<'a>,
        specifiers: DeclarationSpecifiers<'a>,
        ty: ast::Type<'a>,
    },

    #[error("default {kind}s are not allowed")]
    #[diagnostics(
        decl_loc(colour = Blue, label = "in the declaration of this {kind}"),
        at(colour = Red, label = "help: remove this initialiser"),
    )]
    InvalidDefaultValue {
        at: Initialiser<'a>,
        decl_loc: Loc<'a>,
        kind: &'a str,
    },
}

#[derive(Debug, Report)]
#[exit_code(1)]
pub enum BitfieldDiagnostic<'a> {
    #[error("bitfields can only be struct or union members, not {kind}s")]
    #[diagnostics(
        at(colour = Blue, label = "bitfields are not allowed here"),
        decl_loc(colour = Red, label = "in this {kind}"),
    )]
    NonStructMemberBitfield {
        at: Expression<'a>,
        decl_loc: Loc<'a>,
        kind: &'a str,
    },
}

#[derive(Debug, Clone, Copy, Report)]
#[exit_code(1)]
pub enum IntegerLiteralDiagnostic<'a> {
    #[error("integer literal too large")]
    #[diagnostics(at(colour = Red, label = "this literal does not fit any integer type"))]
    TooLarge { at: Token<'a> },

    #[error("invalid integer suffix `{suffix}`")]
    #[diagnostics(at(colour = Red, label = "invalid integer suffix"))]
    #[with(
        suffix_len = match at.kind {
            TokenKind::Integer(panko_lex::Integer { suffix_len, .. }) => suffix_len,
            _ => unreachable!(),
        },
        suffix = at.slice()[at.slice().len() - suffix_len..].fg(Red),
    )]
    InvalidSuffix { at: Token<'a> },
}

#[derive(Debug, Report)]
#[exit_code(2)]
pub enum TodoError<'a> {
    #[error("TODO: {msg}")]
    #[diagnostics(at(colour = Red))]
    #[with(msg = yansi::Paint::bold(&msg.fg(Red)).to_string())]
    Error { at: Loc<'a>, msg: &'a str },
}

#[doc(hidden)]
#[track_caller]
pub fn todo_impl(at: Loc, msg: &str) -> ! {
    let error = TodoError::Error { at, msg };
    error.print();
    todo!("{msg}")
}

#[macro_export]
macro_rules! error_todo {
    ($at:expr $(,)?) => {{
        $crate::todo_impl($at.loc(), "unimplemented error")
    }};
    ($at:expr, $msg:literal $(, $param:expr)* $(,)?) => {{
        $crate::todo_impl($at.loc(), &format!(concat!("unimplemented error: ", $msg), $($param,)*))
    }};
}

#[macro_export]
macro_rules! unimplemented_todo {
    ($at:expr $(,)?) => {{
        $crate::todo_impl($at.loc(), "unimplemented feature")
    }};
    ($at:expr, $msg:literal $(, $param:expr)* $(,)?) => {{
        $crate::todo_impl($at.loc(), &format!(concat!("unimplemented feature: ", $msg), $($param,)*))
    }};
}

#[derive(Debug, Clone, Copy)]
pub struct TranslationUnit<'a> {
    filename: &'a Path,
    decls: &'a [ExternalDeclaration<'a>],
}

#[derive(Debug, Clone, Copy)]
pub enum ExternalDeclaration<'a> {
    FunctionDefinition(FunctionDefinition<'a>),
    Declaration(Declaration<'a>),
    StaticAssert(StaticAssert<'a>),
}

impl<'a> From<AnyDeclaration<'a>> for ExternalDeclaration<'a> {
    fn from(value: AnyDeclaration<'a>) -> Self {
        match value {
            AnyDeclaration::Declaration(decl) => Self::Declaration(decl),
            AnyDeclaration::StaticAssert(static_assert) => Self::StaticAssert(static_assert),
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum AnyDeclaration<'a> {
    Declaration(Declaration<'a>),
    StaticAssert(StaticAssert<'a>),
}

#[derive(Debug, Clone, Copy)]
pub struct StaticAssert<'a> {
    pub static_assert: Token<'a>,
    pub expr: Expression<'a>,
    pub msg: Option<&'a [Token<'a>]>,
}

#[derive(Debug, Clone, Copy)]
pub struct Declaration<'a> {
    specifiers: DeclarationSpecifiers<'a>,
    init_declarator_list: &'a [InitDeclarator<'a>],
}

impl<'a> Declaration<'a> {
    fn enum_decl(
        sess: &ast::Session<'a>,
        r#enum: Token<'a>,
        name: Token<'a>,
        fixed_underlying: DeclarationSpecifiers<'a>,
    ) -> Self {
        let specifier =
            DeclarationSpecifier::TypeSpecifierQualifier(TypeSpecifierQualifier::Specifier(
                TypeSpecifier::r#enum(r#enum, Some(name), Some(fixed_underlying), &[]),
            ));
        Self {
            specifiers: DeclarationSpecifiers(sess.alloc([specifier])),
            init_declarator_list: &[],
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct DeclarationSpecifiers<'a>(&'a [DeclarationSpecifier<'a>]);

impl<'a> DeclarationSpecifiers<'a> {
    pub fn loc(&self) -> Loc<'a> {
        match self.0 {
            [] => unreachable!(),
            [specifier] => specifier.loc(),
            [first, .., last] => first.loc().until(last.loc()),
        }
    }

    fn is_typedef(&self) -> bool {
        self.0.iter().any(|specifier| {
            matches!(
                specifier,
                DeclarationSpecifier::StorageClass(StorageClassSpecifier {
                    token: _,
                    kind: StorageClassSpecifierKind::Typedef
                })
            )
        })
    }

    fn until(self, end: usize) -> Self {
        let Self(specifiers) = self;
        Self(&specifiers[..end])
    }
}

#[derive(Debug, Clone, Copy)]
enum DeclarationSpecifier<'a> {
    StorageClass(StorageClassSpecifier<'a>),
    TypeSpecifierQualifier(TypeSpecifierQualifier<'a>),
    FunctionSpecifier(FunctionSpecifier<'a>),
}

impl<'a> DeclarationSpecifier<'a> {
    fn loc(&self) -> Loc<'a> {
        match self {
            DeclarationSpecifier::StorageClass(storage_class) => storage_class.loc(),
            DeclarationSpecifier::TypeSpecifierQualifier(type_specifier_qualifier) =>
                type_specifier_qualifier.loc(),
            DeclarationSpecifier::FunctionSpecifier(function_specifier) => function_specifier.loc(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct StorageClassSpecifier<'a> {
    pub token: Token<'a>,
    pub kind: StorageClassSpecifierKind,
}

impl<'a> StorageClassSpecifier<'a> {
    fn new(token: Token<'a>) -> Self {
        Self {
            token,
            kind: storage_class_specifier_kind(token.kind),
        }
    }

    pub fn loc(&self) -> Loc<'a> {
        self.token.loc()
    }

    pub fn slice(&self) -> &'a str {
        self.token.slice()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StorageClassSpecifierKind {
    Auto,
    Constexpr,
    Extern,
    Register,
    Static,
    ThreadLocal,
    Typedef,
}

fn storage_class_specifier_kind(token_kind: TokenKind) -> StorageClassSpecifierKind {
    match token_kind {
        TokenKind::Auto => StorageClassSpecifierKind::Auto,
        TokenKind::Constexpr => StorageClassSpecifierKind::Constexpr,
        TokenKind::Extern => StorageClassSpecifierKind::Extern,
        TokenKind::Register => StorageClassSpecifierKind::Register,
        TokenKind::Static => StorageClassSpecifierKind::Static,
        TokenKind::ThreadLocal => StorageClassSpecifierKind::ThreadLocal,
        TokenKind::Typedef => StorageClassSpecifierKind::Typedef,
        _ => unreachable!(),
    }
}

#[derive(Debug, Clone, Copy)]
enum TypeSpecifierQualifier<'a> {
    Qualifier(TypeQualifier<'a>),
    Specifier(TypeSpecifier<'a>),
}

impl<'a> TypeSpecifierQualifier<'a> {
    fn loc(&self) -> Loc<'a> {
        match self {
            TypeSpecifierQualifier::Qualifier(qualifier) => qualifier.loc(),
            TypeSpecifierQualifier::Specifier(specifier) => specifier.loc(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct TypeQualifier<'a> {
    token: Token<'a>,
    kind: TypeQualifierKind,
}

impl<'a> TypeQualifier<'a> {
    fn new(token: Token<'a>) -> Self {
        Self {
            token,
            kind: type_qualifier_kind(token.kind),
        }
    }

    pub fn loc(&self) -> Loc<'a> {
        self.token.loc()
    }

    pub fn slice(&self) -> &'a str {
        self.token.slice()
    }
}

#[derive(Debug, Clone, Copy)]
enum TypeQualifierKind {
    Const,
    Restrict,
    Volatile,
    Atomic,
}

fn type_qualifier_kind(token_kind: TokenKind) -> TypeQualifierKind {
    match token_kind {
        TokenKind::Const => TypeQualifierKind::Const,
        TokenKind::Restrict => TypeQualifierKind::Restrict,
        TokenKind::Volatile => TypeQualifierKind::Volatile,
        TokenKind::Atomic => TypeQualifierKind::Atomic,
        _ => unreachable!(),
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum StructKind {
    Struct,
    Union,
}

impl StructKind {
    pub fn str(&self) -> &'static str {
        match self {
            Self::Struct => "struct",
            Self::Union => "union",
        }
    }
}

impl fmt::Display for StructKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.as_sexpr())
    }
}

fn struct_kind(token_kind: TokenKind) -> StructKind {
    match token_kind {
        TokenKind::Struct => StructKind::Struct,
        TokenKind::Union => StructKind::Union,
        _ => unreachable!(),
    }
}

#[derive(Debug, Clone, Copy)]
struct TypeSpecifier<'a> {
    token: Token<'a>,
    kind: TypeSpecifierKind<'a>,
}

impl<'a> TypeSpecifier<'a> {
    fn new(token: Token<'a>) -> Self {
        Self {
            token,
            kind: type_specifier_kind(token.kind),
        }
    }

    fn incomplete_struct(struct_or_union: Token<'a>, name: Token<'a>) -> Self {
        let kind = struct_kind(struct_or_union.kind);
        Self {
            token: struct_or_union,
            kind: TypeSpecifierKind::Struct(Struct::Incomplete { name, kind }),
        }
    }

    fn r#struct(
        struct_or_union: Token<'a>,
        name: Option<Token<'a>>,
        members: &'a [AnyDeclaration<'a>],
    ) -> Self {
        let kind = struct_kind(struct_or_union.kind);
        Self {
            token: struct_or_union,
            kind: TypeSpecifierKind::Struct(Struct::Complete { name, kind, members }),
        }
    }

    fn incomplete_enum(r#enum: Token<'a>, name: Token<'a>) -> Self {
        Self {
            token: r#enum,
            kind: TypeSpecifierKind::Enum(Enum::Incomplete { name }),
        }
    }

    fn r#enum(
        r#enum: Token<'a>,
        name: Option<Token<'a>>,
        fixed_underlying: Option<DeclarationSpecifiers<'a>>,
        enumerators: &'a [Enumerator<'a>],
    ) -> Self {
        Self {
            token: r#enum,
            kind: TypeSpecifierKind::Enum(Enum::Complete { name, fixed_underlying, enumerators }),
        }
    }

    fn loc(&self) -> Loc<'a> {
        match self.kind {
            TypeSpecifierKind::Struct(
                Struct::Incomplete { name: end, kind: _ }
                | Struct::Complete { name: Some(end), kind: _, members: _ },
            )
            | TypeSpecifierKind::Enum(
                Enum::Incomplete { name: end }
                | Enum::Complete {
                    name: Some(end),
                    fixed_underlying: _,
                    enumerators: _,
                },
            )
            | TypeSpecifierKind::Typeof { close_paren: end, .. }
            | TypeSpecifierKind::TypeofTy { close_paren: end, .. } =>
                self.token.loc().until(end.loc()),
            _ => self.token.loc(),
        }
    }

    fn parse(
        &self,
        sess: &ast::Session<'a>,
        specifiers: DeclarationSpecifiers<'a>,
        position: usize,
        ty: ParsedSpecifiers<'a>,
    ) -> ParsedSpecifiers<'a> {
        type Kind<'a> = TypeSpecifierKind<'a>;
        type Parsed<'a> = ParsedSpecifiers<'a>;

        let error_full = #[track_caller]
        |message: &'a str| {
            let () = sess.emit(Diagnostic::InvalidTypeSpecifierCombination {
                message,
                at: *self,
                specifiers: specifiers.until(position),
                ty: ty.into_type(sess, || unreachable!()),
            });
            ty
        };

        let error = #[track_caller]
        || error_full("invalid combination of type specifiers");

        let exclusive = #[track_caller]
        |value| match ty {
            Parsed::None => value,
            _ => error(),
        };

        match self.kind {
            Kind::Void => exclusive(Parsed::Void),
            Kind::Char => match ty {
                Parsed::None => Parsed::Char(None),
                Parsed::Int { kind: None, signedness } => Parsed::Char(signedness),
                _ => error(),
            },
            Kind::Short => match ty {
                Parsed::None => Parsed::Int {
                    kind: Some(IntegralKind::Short),
                    signedness: None,
                },
                Parsed::Int {
                    kind: None | Some(IntegralKind::Int),
                    signedness,
                } => Parsed::Int {
                    kind: Some(IntegralKind::Short),
                    signedness,
                },
                _ => error(),
            },
            Kind::Int => match ty {
                Parsed::None => Parsed::Int {
                    kind: Some(IntegralKind::Int),
                    signedness: None,
                },
                Parsed::Int { kind: None, signedness } => Parsed::Int {
                    kind: Some(IntegralKind::Int),
                    signedness,
                },
                ty @ Parsed::Int {
                    kind: Some(IntegralKind::Short | IntegralKind::Long | IntegralKind::LongLong),
                    signedness: _,
                } => ty,
                _ => error(),
            },
            Kind::Long => match ty {
                Parsed::None => Parsed::Int {
                    kind: Some(IntegralKind::Long),
                    signedness: None,
                },
                Parsed::Int {
                    kind: None | Some(IntegralKind::Int),
                    signedness,
                } => Parsed::Int {
                    kind: Some(IntegralKind::Long),
                    signedness,
                },
                Parsed::Int {
                    kind: Some(IntegralKind::Long),
                    signedness,
                } => Parsed::Int {
                    kind: Some(IntegralKind::LongLong),
                    signedness,
                },
                Parsed::Int {
                    kind: Some(IntegralKind::LongLong),
                    signedness: _,
                } => error_full(sess.alloc_str(&format!(
                    "`{longlonglong}` is too long for {panko}",
                    longlonglong = "long long long".fg(Red),
                    panko = yansi::Paint::bold("panko").fg(ariadne::Color::Rgb(0xaa, 0x22, 0xff)),
                ))),
                _ => error(),
            },
            Kind::Signed => match ty {
                Parsed::None => Parsed::Int {
                    kind: None,
                    signedness: Some(Signedness::Signed),
                },
                Parsed::Char(None) => Parsed::Char(Some(Signedness::Signed)),
                Parsed::Int { kind, signedness: None } => Parsed::Int {
                    kind,
                    signedness: Some(Signedness::Signed),
                },
                _ => error(),
            },
            Kind::Unsigned => match ty {
                Parsed::None => Parsed::Int {
                    kind: None,
                    signedness: Some(Signedness::Unsigned),
                },
                Parsed::Char(None) => Parsed::Char(Some(Signedness::Unsigned)),
                Parsed::Int { kind, signedness: None } => Parsed::Int {
                    kind,
                    signedness: Some(Signedness::Unsigned),
                },
                _ => error(),
            },
            Kind::TypedefName => exclusive(Parsed::Typedef(self.token)),
            Kind::Bool => exclusive(Parsed::Int {
                signedness: Some(Signedness::Unsigned),
                kind: Some(IntegralKind::Bool),
            }),
            Kind::Typeof { unqual, expr, close_paren: _ } =>
                exclusive(Parsed::Typeof { unqual, expr }),
            Kind::TypeofTy { unqual, ty, close_paren: _ } =>
                exclusive(Parsed::TypeofTy { unqual, ty }),
            Kind::Struct(r#struct) => exclusive(Parsed::Struct(r#struct)),
            Kind::Enum(r#enum) => exclusive(Parsed::Enum(r#enum)),
            _ => unimplemented_todo!(self, "unimplemented type specifier: {:#?}", self),
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum Struct<'a> {
    Incomplete {
        name: Token<'a>,
        kind: StructKind,
    },
    Complete {
        name: Option<Token<'a>>,
        kind: StructKind,
        members: &'a [AnyDeclaration<'a>],
    },
}

#[derive(Debug, Clone, Copy)]
enum Enum<'a> {
    Incomplete {
        name: Token<'a>,
    },
    Complete {
        name: Option<Token<'a>>,
        fixed_underlying: Option<DeclarationSpecifiers<'a>>,
        enumerators: &'a [Enumerator<'a>],
    },
}

#[derive(Debug, Clone, Copy)]
pub struct Enumerator<'a> {
    pub name: Token<'a>,
    pub value: Option<Expression<'a>>,
}

#[derive(Debug, Clone, Copy)]
enum TypeSpecifierKind<'a> {
    Void,
    Char,
    Short,
    Int,
    Long,
    Float,
    Double,
    Signed,
    Unsigned,
    #[expect(unused)]
    BitInt {
        open_paren: Token<'a>,
        size: u64,
        close_paren: Token<'a>,
    },
    Bool,
    Complex,
    Decimal32,
    Decimal64,
    Decimal128,
    // atomic-type-specifier
    // struct-or-union-specifier
    Struct(Struct<'a>),
    Enum(Enum<'a>),
    TypedefName,
    Typeof {
        unqual: bool,
        expr: &'a Expression<'a>,
        close_paren: Token<'a>,
    },
    TypeofTy {
        unqual: bool,
        ty: &'a TypeName<'a>,
        close_paren: Token<'a>,
    },
}

fn type_specifier_kind(token_kind: TokenKind) -> TypeSpecifierKind<'static> {
    match token_kind {
        TokenKind::Void => TypeSpecifierKind::Void,
        TokenKind::Char => TypeSpecifierKind::Char,
        TokenKind::Short => TypeSpecifierKind::Short,
        TokenKind::Int => TypeSpecifierKind::Int,
        TokenKind::Long => TypeSpecifierKind::Long,
        TokenKind::Float => TypeSpecifierKind::Float,
        TokenKind::Double => TypeSpecifierKind::Double,
        TokenKind::Signed => TypeSpecifierKind::Signed,
        TokenKind::Unsigned => TypeSpecifierKind::Unsigned,
        TokenKind::Bool => TypeSpecifierKind::Bool,
        TokenKind::Complex => TypeSpecifierKind::Complex,
        TokenKind::Decimal32 => TypeSpecifierKind::Decimal32,
        TokenKind::Decimal64 => TypeSpecifierKind::Decimal64,
        TokenKind::Decimal128 => TypeSpecifierKind::Decimal128,
        TokenKind::TypeIdentifier => TypeSpecifierKind::TypedefName,
        _ => unreachable!(),
    }
}

#[derive(Debug, Clone, Copy)]
pub struct FunctionSpecifier<'a> {
    token: Token<'a>,
    kind: FunctionSpecifierKind,
}

impl<'a> FunctionSpecifier<'a> {
    fn new(token: Token<'a>) -> Self {
        Self {
            token,
            kind: function_specifier_kind(token.kind),
        }
    }

    pub fn slice(&self) -> &'a str {
        self.token.slice()
    }

    pub fn loc(&self) -> Loc<'a> {
        self.token.loc()
    }
}

#[derive(Debug, Clone, Copy)]
enum FunctionSpecifierKind {
    Inline,
    Noreturn,
}

fn function_specifier_kind(token_kind: TokenKind) -> FunctionSpecifierKind {
    match token_kind {
        TokenKind::Inline => FunctionSpecifierKind::Inline,
        TokenKind::Noreturn => FunctionSpecifierKind::Noreturn,
        _ => unreachable!(),
    }
}

#[derive(Debug, Clone, Copy)]
pub struct InitDeclarator<'a> {
    pub declarator: Declarator<'a>,
    pub bitfield_width: Option<Expression<'a>>,
    pub initialiser: Option<Initialiser<'a>>,
}

#[derive(Debug, Clone, Copy)]
pub enum Initialiser<'a> {
    Braced {
        open_brace: Token<'a>,
        initialiser_list: &'a [DesignatedInitialiser<'a>],
        close_brace: Token<'a>,
    },
    Expression(Expression<'a>),
}

impl<'a> Initialiser<'a> {
    pub fn loc(&self) -> Loc<'a> {
        match self {
            Self::Braced {
                open_brace,
                initialiser_list: _,
                close_brace,
            } => open_brace.loc().until(close_brace.loc()),
            Self::Expression(expr) => expr.loc(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct DesignatedInitialiser<'a> {
    pub designation: Option<Designation<'a>>,
    pub initialiser: &'a Initialiser<'a>,
}

#[derive(Debug, Clone, Copy)]
pub struct Designation<'a>(pub &'a [Designator<'a>]);

#[derive(Debug, Clone, Copy)]
pub enum Designator<'a> {
    Bracketed {
        open_bracket: Token<'a>,
        index: Expression<'a>,
        close_bracket: Token<'a>,
    },
    Identifier {
        dot: Token<'a>,
        ident: Token<'a>,
    },
}

#[derive(Debug, Clone, Copy)]
pub struct TypeName<'a> {
    pub ty: QualifiedType<'a>,
    pub declarator: Option<&'a Declarator<'a>>,
}

#[derive(Debug, Clone, Copy)]
pub struct Declarator<'a> {
    pub pointers: Option<&'a [Pointer<'a>]>,
    pub direct_declarator: DirectDeclarator<'a>,
}

impl<'a> Declarator<'a> {
    fn loc_with(&self, declaration_specifiers: DeclarationSpecifiers<'a>) -> Loc<'a> {
        let Self { pointers, direct_declarator } = self;
        let loc = declaration_specifiers.loc();
        match direct_declarator.maybe_end_loc() {
            Some(end) => loc.until(end),
            None => match pointers {
                Some(pointers) => loc.until(pointers_loc(pointers)),
                None => loc,
            },
        }
    }

    fn reinterpret_as_concrete(&self, sess: &ast::Session<'a>) -> Option<(Token<'a>, Self)> {
        let Self { pointers, direct_declarator } = *self;
        let (name, direct_declarator) = direct_declarator.reinterpret_as_concrete(sess)?;
        Some((name, Self { pointers, direct_declarator }))
    }
}

fn pointers_loc<'a>(pointers: &[Pointer<'a>]) -> Loc<'a> {
    match pointers {
        [] => unreachable!(),
        [pointer] => pointer.loc(),
        [first, .., last] => first.loc().until(last.loc()),
    }
}

#[derive(Debug, Clone, Copy)]
pub struct Pointer<'a> {
    pub star: Token<'a>,
    pub qualifiers: &'a [TypeQualifier<'a>],
}

impl<'a> Pointer<'a> {
    pub fn loc(&self) -> Loc<'a> {
        let Self { star, qualifiers } = self;
        let loc = star.loc();
        match qualifiers.last() {
            Some(qualifier) => loc.until(qualifier.loc()),
            None => loc,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum DirectDeclarator<'a> {
    Abstract,
    Identifier(Token<'a>),
    Parenthesised {
        declarator: &'a Declarator<'a>,
        close_paren: Token<'a>,
    },
    ArrayDeclarator(ArrayDeclarator<'a>),
    FunctionDeclarator(FunctionDeclarator<'a>),
}

impl<'a> DirectDeclarator<'a> {
    pub fn with_name(&self, sess: &ast::Session<'a>, name: Token<'a>) -> Option<Self> {
        match self {
            DirectDeclarator::Abstract => Some(Self::Identifier(name)),
            DirectDeclarator::Identifier(_) => None,
            DirectDeclarator::Parenthesised { declarator: _, close_paren: _ } => None,
            DirectDeclarator::ArrayDeclarator(array_declarator) =>
                Some(Self::ArrayDeclarator(ArrayDeclarator {
                    direct_declarator: sess
                        .alloc(array_declarator.direct_declarator.with_name(sess, name)?),
                    ..*array_declarator
                })),
            DirectDeclarator::FunctionDeclarator(function_declarator) =>
                Some(Self::FunctionDeclarator(FunctionDeclarator {
                    direct_declarator: sess.alloc(
                        function_declarator
                            .direct_declarator
                            .with_name(sess, name)?,
                    ),
                    ..*function_declarator
                })),
        }
    }

    fn name(&self) -> Option<&Token<'a>> {
        match self {
            DirectDeclarator::Abstract => None,
            DirectDeclarator::Identifier(token) => Some(token),
            DirectDeclarator::Parenthesised { declarator, close_paren: _ } =>
                declarator.direct_declarator.name(),
            DirectDeclarator::ArrayDeclarator(array_declarator) =>
                array_declarator.direct_declarator.name(),
            DirectDeclarator::FunctionDeclarator(function_declarator) =>
                function_declarator.direct_declarator.name(),
        }
    }

    fn parameter_names(&self) -> impl Iterator<Item = (&'a str, TokenKind)> {
        match self {
            DirectDeclarator::Abstract => Either::Left(empty()),
            DirectDeclarator::Identifier(_token) => Either::Left(empty()),
            DirectDeclarator::Parenthesised { declarator, close_paren: _ } =>
                declarator.direct_declarator.parameter_names(),
            DirectDeclarator::ArrayDeclarator(_array_declarator) => Either::Left(empty()),
            DirectDeclarator::FunctionDeclarator(function_declarator) => Either::Right(
                function_declarator
                    .parameter_type_list
                    .parameter_list
                    .iter()
                    .filter_map(|param| {
                        let kind = if param.declaration_specifiers.is_typedef() {
                            TokenKind::TypeIdentifier
                        }
                        else {
                            TokenKind::Identifier
                        };
                        Some((param.declarator?.direct_declarator.name()?.slice(), kind))
                    }),
            ),
        }
    }

    fn reinterpret_as_concrete(&self, sess: &ast::Session<'a>) -> Option<(Token<'a>, Self)> {
        match *self {
            Self::Abstract => None,
            Self::Identifier(_) => None,
            Self::Parenthesised { declarator, close_paren } => {
                let (name, declarator) = declarator.reinterpret_as_concrete(sess)?;
                Some((
                    name,
                    Self::Parenthesised {
                        declarator: sess.alloc(declarator),
                        close_paren,
                    },
                ))
            }
            Self::ArrayDeclarator(ArrayDeclarator {
                direct_declarator,
                type_qualifiers,
                length,
                close_bracket,
            }) => {
                let (name, direct_declarator) = direct_declarator.reinterpret_as_concrete(sess)?;
                let direct_declarator = Self::ArrayDeclarator(ArrayDeclarator {
                    direct_declarator: sess.alloc(direct_declarator),
                    type_qualifiers,
                    length,
                    close_bracket,
                });
                Some((name, direct_declarator))
            }
            Self::FunctionDeclarator(FunctionDeclarator {
                direct_declarator: Self::Abstract,
                parameter_type_list,
                close_paren: _,
            }) if let ParameterTypeList { parameter_list, is_varargs: false } =
                parameter_type_list
                && let [param] = parameter_list
                && let ParameterDeclaration { declaration_specifiers, declarator } = param
                && let DeclarationSpecifiers([specifier]) = declaration_specifiers
                && let DeclarationSpecifier::TypeSpecifierQualifier(
                    TypeSpecifierQualifier::Specifier(specifier),
                ) = specifier
                && let name = specifier.token
                && matches!(name.kind, TokenKind::TypeIdentifier) =>
                match *declarator {
                    Some(Declarator { pointers: Some(_), direct_declarator: _ }) => None,
                    Some(Declarator { pointers: None, direct_declarator }) =>
                        Some((name, direct_declarator.with_name(sess, name)?)),
                    None => Some((name, Self::Identifier(name))),
                },
            Self::FunctionDeclarator(FunctionDeclarator {
                direct_declarator,
                parameter_type_list,
                close_paren,
            }) => {
                let (name, direct_declarator) = direct_declarator.reinterpret_as_concrete(sess)?;
                let direct_declarator = Self::FunctionDeclarator(FunctionDeclarator {
                    direct_declarator: sess.alloc(direct_declarator),
                    parameter_type_list,
                    close_paren,
                });
                Some((name, direct_declarator))
            }
        }
    }

    pub fn maybe_end_loc(&self) -> Option<Loc<'a>> {
        Some(match self {
            Self::Abstract => return None,
            Self::Identifier(token) => token.loc(),
            Self::Parenthesised { declarator: _, close_paren } => close_paren.loc(),
            Self::ArrayDeclarator(array_declarator) => array_declarator.close_bracket.loc(),
            Self::FunctionDeclarator(function_declarator) => function_declarator.close_paren.loc(),
        })
    }

    fn unwrap_parens(&self) -> &Self {
        match self {
            Self::Parenthesised {
                declarator: Declarator { pointers: None, direct_declarator },
                close_paren: _,
            } => direct_declarator.unwrap_parens(),
            _ => self,
        }
    }

    pub fn is_outermost(&self) -> bool {
        matches!(self.unwrap_parens(), Self::Abstract | Self::Identifier(_))
    }
}

#[derive(Debug, Clone, Copy)]
pub struct ArrayDeclarator<'a> {
    pub direct_declarator: &'a DirectDeclarator<'a>,
    pub type_qualifiers: &'a [TypeQualifier<'a>],
    pub length: Option<Expression<'a>>,
    pub close_bracket: Token<'a>,
}

#[derive(Debug, Clone, Copy)]
pub struct FunctionDeclarator<'a> {
    pub direct_declarator: &'a DirectDeclarator<'a>,
    pub parameter_type_list: ParameterTypeList<'a>,
    pub close_paren: Token<'a>,
}

#[derive(Debug, Clone, Copy)]
pub struct ParameterTypeList<'a> {
    pub parameter_list: &'a [ParameterDeclaration<'a>],
    pub is_varargs: bool,
}

#[derive(Debug, Clone, Copy)]
pub struct ParameterDeclaration<'a> {
    pub declaration_specifiers: DeclarationSpecifiers<'a>,
    pub declarator: Option<Declarator<'a>>,
}

#[derive(Debug, Clone, Copy)]
pub struct FunctionDefinition<'a> {
    declaration_specifiers: DeclarationSpecifiers<'a>,
    declarator: Declarator<'a>,
    body: CompoundStatement<'a>,
}

#[derive(Debug, Clone, Copy)]
struct CompoundStatement<'a>(&'a [BlockItem<'a>]);

#[derive(Debug, Clone, Copy)]
enum BlockItem<'a> {
    Declaration(Declaration<'a>),
    StaticAssert(StaticAssert<'a>),
    UnlabeledStatement(UnlabeledStatement<'a>),
}

impl<'a> From<AnyDeclaration<'a>> for BlockItem<'a> {
    fn from(value: AnyDeclaration<'a>) -> Self {
        match value {
            AnyDeclaration::Declaration(decl) => Self::Declaration(decl),
            AnyDeclaration::StaticAssert(static_assert) => Self::StaticAssert(static_assert),
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum UnlabeledStatement<'a> {
    ExpressionStatement(ExpressionStatement<'a>),
    PrimaryBlock(PrimaryBlock<'a>),
    JumpStatement(JumpStatement<'a>),
}

#[derive(Debug, Clone, Copy)]
struct ExpressionStatement<'a>(Option<Expression<'a>>);

#[derive(Debug, Clone, Copy)]
#[expect(clippy::enum_variant_names)]
enum PrimaryBlock<'a> {
    CompoundStatement(CompoundStatement<'a>),
    SelectionStatement(SelectionStatement<'a>),
    IterationStatement(IterationStatement<'a>),
}

#[derive(Debug, Clone, Copy)]
enum SelectionStatement<'a> {
    If {
        r#if: Token<'a>,
        condition: Expression<'a>,
        then: CompoundStatement<'a>,
        or_else: Option<CompoundStatement<'a>>,
    },
}

#[derive(Debug, Clone, Copy)]
enum ForInit<'a> {
    Empty,
    Declaration(AnyDeclaration<'a>),
    Expression(Expression<'a>),
}

#[derive(Debug, Clone, Copy)]
enum IterationStatement<'a> {
    While {
        r#while: Token<'a>,
        condition: Expression<'a>,
        block: CompoundStatement<'a>,
    },
    DoWhile {
        r#do: Token<'a>,
        condition: Expression<'a>,
        block: CompoundStatement<'a>,
    },
    For {
        r#for: Token<'a>,
        init: ForInit<'a>,
        condition: Option<Expression<'a>>,
        update: Option<Expression<'a>>,
        block: CompoundStatement<'a>,
    },
}

#[derive(Debug, Clone, Copy)]
enum JumpStatement<'a> {
    Return {
        return_: Token<'a>,
        expr: Option<Expression<'a>>,
    },
}

#[derive(Debug, Clone, Copy)]
pub enum Expression<'a> {
    Error(&'a dyn Report),
    Name(Token<'a>),
    Integer(Token<'a>),
    CharConstant(Token<'a>),
    String(&'a [Token<'a>]),
    Nullptr(Token<'a>),
    Parenthesised {
        open_paren: Token<'a>,
        expr: &'a Expression<'a>,
        close_paren: Token<'a>,
    },
    Assign {
        target: &'a Expression<'a>,
        value: &'a Expression<'a>,
    },
    CompoundAssign {
        target: &'a Expression<'a>,
        op: BinOp<'a>,
        value: &'a Expression<'a>,
    },
    BinOp {
        lhs: &'a Expression<'a>,
        op: BinOp<'a>,
        rhs: &'a Expression<'a>,
    },
    UnaryOp {
        operator: UnaryOp<'a>,
        operand: &'a Expression<'a>,
    },
    Call {
        callee: &'a Expression<'a>,
        args: &'a [Expression<'a>],
        close_paren: Token<'a>,
    },
    Sizeof {
        sizeof: Token<'a>,
        ty: TypeName<'a>,
        close_paren: Token<'a>,
    },
    Lengthof {
        lengthof: Token<'a>,
        ty: TypeName<'a>,
        close_paren: Token<'a>,
    },
    Alignof {
        alignof: Token<'a>,
        ty: TypeName<'a>,
        close_paren: Token<'a>,
    },
    Cast {
        open_paren: Token<'a>,
        ty: TypeName<'a>,
        expr: &'a Expression<'a>,
    },
    Subscript {
        lhs: &'a Expression<'a>,
        rhs: &'a Expression<'a>,
        close_bracket: Token<'a>,
    },
    Generic {
        generic: Token<'a>,
        selector: &'a Expression<'a>,
        assocs: GenericAssocList<'a>,
        close_paren: Token<'a>,
    },
    Logical {
        lhs: &'a Expression<'a>,
        op: LogicalOp<'a>,
        rhs: &'a Expression<'a>,
    },
    Conditional {
        condition: &'a Expression<'a>,
        question_mark: Token<'a>,
        then: &'a Expression<'a>,
        or_else: &'a Expression<'a>,
    },
    Comma {
        lhs: &'a Expression<'a>,
        rhs: &'a Expression<'a>,
    },
    Increment {
        operator: IncrementOp<'a>,
        operand: &'a Expression<'a>,
        fixity: IncrementFixity,
    },
    MemberAccess {
        lhs: &'a Expression<'a>,
        op: MemberAccessOp<'a>,
        member: Token<'a>,
    },
    BuiltinOffsetof {
        builtin_offsetof: Token<'a>,
        ty: TypeName<'a>,
        member_designator: MemberDesignator<'a, Self>,
        close_paren: Token<'a>,
    },
    CompoundLiteral {
        open_paren: Token<'a>,
        storage_class_specifiers: &'a [StorageClassSpecifier<'a>],
        ty: TypeName<'a>,
        initialiser: &'a Initialiser<'a>,
    },
}

impl<'a> Expression<'a> {
    pub fn loc(&self) -> Loc<'a> {
        match self {
            Self::Error(report) => report.location(),
            Self::Name(token) => token.loc(),
            Self::Integer(token) => token.loc(),
            Self::CharConstant(token) => token.loc(),
            Self::String(tokens) => preprocess::tokens_loc(tokens),
            Self::Nullptr(token) => token.loc(),
            Self::Parenthesised { open_paren, expr: _, close_paren } =>
                open_paren.loc().until(close_paren.loc()),
            Self::Assign { target, value } => target.loc().until(value.loc()),
            Self::CompoundAssign { target, op: _, value } => target.loc().until(value.loc()),
            Self::BinOp { lhs, op: _, rhs } => lhs.loc().until(rhs.loc()),
            Self::UnaryOp { operator, operand } => operator.loc().until(operand.loc()),
            Self::Call { callee, args: _, close_paren } => callee.loc().until(close_paren.loc()),
            Self::Sizeof { sizeof, ty: _, close_paren } => sizeof.loc().until(close_paren.loc()),
            Self::Lengthof { lengthof, ty: _, close_paren } =>
                lengthof.loc().until(close_paren.loc()),
            Self::Alignof { alignof, ty: _, close_paren } => alignof.loc().until(close_paren.loc()),
            Self::Cast { open_paren, ty: _, expr } => open_paren.loc().until(expr.loc()),
            Self::Subscript { lhs, rhs: _, close_bracket } => lhs.loc().until(close_bracket.loc()),
            Self::Generic {
                generic,
                selector: _,
                assocs: _,
                close_paren,
            } => generic.loc().until(close_paren.loc()),
            Self::Logical { lhs, op: _, rhs } => lhs.loc().until(rhs.loc()),
            Self::Conditional {
                condition,
                question_mark: _,
                then: _,
                or_else,
            } => condition.loc().until(or_else.loc()),
            Self::Comma { lhs, rhs } => lhs.loc().until(rhs.loc()),
            Self::Increment { operator, operand, fixity: _ } => operator.loc().until(operand.loc()),
            Self::MemberAccess { lhs, op: _, member } => lhs.loc().until(member.loc()),
            Self::BuiltinOffsetof {
                builtin_offsetof,
                ty: _,
                member_designator: _,
                close_paren,
            } => builtin_offsetof.loc().until(close_paren.loc()),
            Self::CompoundLiteral {
                open_paren,
                storage_class_specifiers: _,
                ty: _,
                initialiser,
            } => open_paren.loc().until(initialiser.loc()),
        }
    }
}

impl<'a> FromError<'a> for Expression<'a> {
    fn from_error(_sess: &ast::Session<'a>, error: &'a dyn Report) -> Self {
        Self::Error(error)
    }
}

#[derive(Debug, Clone, Copy)]
pub enum Comparison {
    Equal,
    NotEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
}

impl Comparison {
    pub fn str(self) -> &'static str {
        match self {
            Self::Equal => "equal",
            Self::NotEqual => "not-equal",
            Self::Less => "less",
            Self::LessEqual => "less-equal",
            Self::Greater => "greater",
            Self::GreaterEqual => "greater-equal",
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum BinOpKind {
    Multiply,
    Divide,
    Modulo,
    Add,
    Subtract,
    LeftShift,
    RightShift,
    BitAnd,
    BitXor,
    BitOr,
    Comparison(Comparison),
}

impl BinOpKind {
    fn str(self) -> &'static str {
        match self {
            BinOpKind::Multiply => "multiply",
            BinOpKind::Divide => "divide",
            BinOpKind::Modulo => "modulo",
            BinOpKind::Add => "add",
            BinOpKind::Subtract => "subtract",
            BinOpKind::LeftShift => "left-shift",
            BinOpKind::RightShift => "right-shift",
            BinOpKind::BitAnd => "bit-and",
            BinOpKind::BitXor => "bit-xor",
            BinOpKind::BitOr => "bit-or",
            BinOpKind::Comparison(cmp) => cmp.str(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct BinOp<'a> {
    pub kind: BinOpKind,
    pub token: Token<'a>,
}

impl<'a> BinOp<'a> {
    pub fn str(&self) -> &'static str {
        self.kind.str()
    }

    pub fn loc(&self) -> Loc<'a> {
        self.token.loc()
    }
}

#[derive(Debug, Clone, Copy)]
pub struct UnaryOp<'a> {
    pub kind: UnaryOpKind,
    pub token: Token<'a>,
}

#[derive(Debug, Clone, Copy)]
pub enum UnaryOpKind {
    Addressof,
    Deref,
    Plus,
    Negate,
    Compl,
    Not,
    Sizeof,
    Lengthof,
}

impl<'a> UnaryOp<'a> {
    pub fn str(&self) -> &'static str {
        match self.kind {
            UnaryOpKind::Addressof => "addressof",
            UnaryOpKind::Deref => "deref",
            UnaryOpKind::Plus => "plus",
            UnaryOpKind::Negate => "negate",
            UnaryOpKind::Compl => "compl",
            UnaryOpKind::Not => "not",
            UnaryOpKind::Sizeof => "sizeof",
            UnaryOpKind::Lengthof => "lengthof",
        }
    }

    pub fn loc(&self) -> Loc<'a> {
        self.token.loc()
    }
}

#[derive(Debug, Clone, Copy)]
pub struct GenericAssocList<'a>(pub &'a [GenericAssociation<'a>]);

#[derive(Debug, Clone, Copy)]
pub enum GenericAssociation<'a> {
    Ty {
        ty: TypeName<'a>,
        expr: Expression<'a>,
    },
    Default {
        default: Token<'a>,
        expr: Expression<'a>,
    },
}

#[derive(Debug, Clone, Copy)]
pub struct LogicalOp<'a> {
    kind: LogicalOpKind,
    token: Token<'a>,
}

#[derive(Debug, Clone, Copy)]
pub enum LogicalOpKind {
    And,
    Or,
}

impl<'a> LogicalOp<'a> {
    pub fn kind(&self) -> LogicalOpKind {
        self.kind
    }

    pub fn str(&self) -> &'static str {
        match self.kind {
            LogicalOpKind::And => "and",
            LogicalOpKind::Or => "or",
        }
    }

    pub fn loc(&self) -> Loc<'a> {
        self.token.loc()
    }
}

#[derive(Debug, Clone, Copy)]
pub struct IncrementOp<'a> {
    kind: IncrementOpKind,
    token: Token<'a>,
}

#[derive(Debug, Clone, Copy)]
pub enum IncrementOpKind {
    Increment,
    Decrement,
}

impl<'a> IncrementOp<'a> {
    pub fn str(&self) -> &'static str {
        match self.kind {
            IncrementOpKind::Increment => "increment",
            IncrementOpKind::Decrement => "decrement",
        }
    }

    pub fn loc(&self) -> Loc<'a> {
        self.token.loc()
    }

    pub fn kind(&self) -> IncrementOpKind {
        self.kind
    }

    pub fn token(&self) -> Token<'a> {
        self.token
    }
}

#[derive(Debug, Clone, Copy)]
pub enum IncrementFixity {
    Prefix,
    Postfix,
}

impl IncrementFixity {
    pub fn str(&self) -> &'static str {
        match self {
            IncrementFixity::Prefix => "pre",
            IncrementFixity::Postfix => "post",
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum MemberAccessOpKind {
    Dot,
    Arrow,
}

#[derive(Debug, Clone, Copy)]
pub struct MemberAccessOp<'a> {
    pub kind: MemberAccessOpKind,
    pub token: Token<'a>,
}

#[derive(Debug, Clone, Copy)]
pub struct MemberDesignator<'a, Expr> {
    pub member: Token<'a>,
    pub designators: &'a [OffsetofDesignator<'a, Expr>],
}

#[derive(Debug, Clone, Copy)]
pub enum OffsetofDesignator<'a, Expr> {
    Subscript {
        index: Expr,
    },
    MemberAccess {
        op: MemberAccessOp<'a>,
        member: Token<'a>,
    },
}

#[derive(Debug, Clone, Copy)]
enum AbstractDeclaratorAllowed {
    Yes,
    No,
}

fn handle_parse_error<'a, T: FromError<'a>>(
    sess: &ast::Session<'a>,
) -> impl FnOnce(ParseError<(), Token<'a>, &'a Error<'a>>) -> T {
    move |err| {
        let err = match err {
            ParseError::UnrecognizedToken {
                token: ((), token @ Token { kind: TokenKind::Error(error), .. }, ()),
                expected: _,
            } => Error::from_lexer_error(error, token.loc()),
            ParseError::UnrecognizedToken { token, expected } => Error::UnexpectedToken {
                at: token.1,
                expected: Strings(
                    sess.alloc_slice_fill_iter(expected.iter().map(|s| sess.alloc_str(s))),
                ),
            },
            ParseError::User { error } => *error,
            err => todo!("{err:#?}"),
        };
        sess.emit(err)
    }
}

struct TypedefTracker<'a, 'b> {
    typedef_names: &'b RefCell<TypedefNames<'a>>,
    is_in_typedef: nonempty::Vec<bool>,
}

impl<'a, 'b> TypedefTracker<'a, 'b> {
    fn declare_name(&mut self, name: Token<'a>) {
        let kind = match self.is_in_typedef.last() {
            true => TokenKind::TypeIdentifier,
            false => TokenKind::Identifier,
        };
        self.typedef_names.borrow_mut().insert(name.slice(), kind);
    }

    fn is_in_typedef(&mut self) {
        *self.is_in_typedef.last_mut() = true;
    }

    fn is_not_in_typedef(&mut self) {
        *self.is_in_typedef.last_mut() = false;
    }

    fn push_is_in_typedef(&mut self, is_in_typedef: bool) {
        self.is_in_typedef.push(is_in_typedef)
    }

    fn pop_is_in_typedef(&mut self) {
        self.is_in_typedef
            .pop()
            .expect("should be correctly paired with a `push`");
    }

    fn push_scope(&mut self) {
        self.typedef_names.borrow_mut().push_scope();
    }

    fn pop_scope(&mut self) {
        self.typedef_names.borrow_mut().pop_scope();
    }

    fn enter_function(&mut self, declarator: &Declarator<'a>) {
        self.push_scope();
        // Parsing a function declarator pushes and then pops a typedef scope for the parameter
        // list. We have to copy the identifier kinds from the parameter list’s scope to the body’s
        // scope here so that parameter decls correctly shadow outer decls in the body.
        let mut typedef_names = self.typedef_names.borrow_mut();
        for (name, kind) in declarator.direct_declarator.parameter_names() {
            typedef_names.insert(name, kind);
        }
    }
}

pub fn parse<'a>(
    sess: &ast::Session<'a>,
    filename: &'a Path,
    typedef_names: &'a RefCell<TypedefNames<'a>>,
    tokens: LexerHacked<'a, impl Iterator<Item = Token<'a>>>,
) -> Option<ast::TranslationUnit<'a>> {
    let parser = grammar::grammar::TranslationUnitParser::new();
    let typedef_tracker = &mut TypedefTracker {
        typedef_names,
        is_in_typedef: nonempty::Vec::default(),
    };
    let parse_tree = parser
        .parse(sess, typedef_tracker, filename, tokens)
        .map_err(handle_parse_error::<()>(sess))
        .ok()?;
    Some(ast::from_parse_tree(sess, parse_tree))
}
