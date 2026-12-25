use std::assert_matches;
use std::byte_str::ByteStr;
use std::cmp::Ordering;
use std::collections::HashMap;
use std::collections::hash_map::Entry;
use std::fmt;
use std::hash::Hash;
use std::marker::PhantomData;
use std::path::Path;

use indexmap::IndexMap;
use itertools::Either;
use itertools::EitherOrBoth;
use itertools::Itertools as _;
use panko_lex::Integer;
use panko_lex::IntegerSuffix;
use panko_lex::Loc;
use panko_lex::Token;
use panko_lex::TokenKind;
use panko_parser as cst;
use panko_parser::BinOp;
use panko_parser::BinOpKind;
use panko_parser::Comparison;
use panko_parser::IncrementOpKind;
use panko_parser::LogicalOp;
use panko_parser::MemberAccessOp;
use panko_parser::MemberAccessOpKind;
use panko_parser::MemberDesignator;
use panko_parser::OffsetofDesignator;
use panko_parser::StructKind;
use panko_parser::UnaryOp;
use panko_parser::UnaryOpKind;
use panko_parser::ast;
use panko_parser::ast::FromError;
use panko_parser::ast::FunctionSpecifiers;
use panko_parser::ast::Integral;
use panko_parser::ast::IntegralKind;
use panko_parser::ast::Qualifiers;
use panko_parser::ast::Session;
use panko_parser::ast::Signedness;
use panko_parser::ast::StorageClasses;
use panko_parser::ast::reject_function_specifiers;
use panko_parser::error_todo;
use panko_parser::unimplemented_todo;
use panko_report::Report;

use crate::fake_trait_impls::HashEqIgnored;
use crate::fake_trait_impls::NoHashEq;
use crate::scope;
use crate::scope::BitfieldWidth;
use crate::scope::BuiltinName;
use crate::scope::BuiltinNameKind;
use crate::scope::Declarator;
use crate::scope::Declarators;
use crate::scope::DesignatedInitialiser;
use crate::scope::Designation;
use crate::scope::Designator;
use crate::scope::EnumeratorValue;
use crate::scope::GenericAssociation;
use crate::scope::Id;
use crate::scope::IncrementFixity;
use crate::scope::IsInGlobalScope;
use crate::scope::IsParameter;
use crate::scope::Linkage;
use crate::scope::MemberDeclaration;
use crate::scope::Redeclared;
use crate::scope::RefInitialiser;
use crate::scope::RefKind;
use crate::scope::StorageDuration;
use crate::ty;
use crate::ty::ArrayType;
use crate::ty::Class;
use crate::ty::Complete;
use crate::ty::CompleteEnum;
use crate::ty::Enum;
use crate::ty::FunctionType;
use crate::ty::ParameterDeclaration;
use crate::ty::Struct;
use crate::ty::subobjects::AllowExplicit;
use crate::ty::subobjects::Subobject;
use crate::ty::subobjects::SubobjectIterator;
use crate::ty::subobjects::SubobjectKey;
use crate::ty::subobjects::Subobjects;
pub use crate::typecheck::constexpr::Chunk;
pub use crate::typecheck::constexpr::PersistedTarget as Target;
pub use crate::typecheck::constexpr::PersistedValue as Value;
use crate::typecheck::diagnostics::Diagnostic;
use crate::typecheck::literal::StringLiteral;
use crate::typecheck::literal::grow_to_fit;
pub(crate) use crate::typecheck::ptr::PtrAddOrder;

mod as_sexpr;
mod constexpr;
mod diagnostics;
mod literal;
mod ptr;
#[cfg(test)]
mod tests;

#[derive(Debug, Clone, Copy)]
pub enum ArrayLength<Expression> {
    Constant(u64),
    Variable(Expression),
    Unknown,
}

impl<Expression> ArrayLength<Expression> {
    pub(crate) fn is_known(&self) -> bool {
        !matches!(self, Self::Unknown)
    }
}

impl<'a> TryFrom<&'a TypedExpression<'a>> for ArrayLength<&'a TypedExpression<'a>> {
    type Error = Box<Either<impl Report, impl Iterator<Item = impl Report>>>;

    fn try_from(expr: &'a TypedExpression<'a>) -> Result<Self, Self::Error> {
        match constexpr::eval(expr).into_unsigned() {
            Ok(Ok(length)) => Ok(Self::Constant(length)),
            Ok(Err(length)) => Err(Either::Left(Diagnostic::ArrayLengthNegative {
                at: *expr,
                length,
            }))?,
            Err(errors) => Err(Either::Right(errors.into_iter().filter_map(Either::left)))?,
        }
    }
}

impl<Expression> PartialEq for ArrayLength<Expression> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (ArrayLength::Constant(self_length), ArrayLength::Constant(other_length)) =>
                self_length == other_length,
            (ArrayLength::Unknown, _) | (_, ArrayLength::Unknown) => true,
            (ArrayLength::Variable(_), _) | (_, ArrayLength::Variable(_)) =>
                todo!("type compatibility involving variably-modified types not implemented"),
        }
    }
}

impl<Expression> Eq for ArrayLength<Expression> {}

impl<Expression> Hash for ArrayLength<Expression> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        match self {
            ArrayLength::Constant(length) => length.hash(state),
            ArrayLength::Variable(_) =>
                todo!("type compatibility involving variably-modified types not implemented"),
            ArrayLength::Unknown =>
                unreachable!("arrays of unknown length are not allowed in `_Generic`"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Bitfield {
    pub offset: u64,
    pub width: u64,
}

impl fmt::Display for Bitfield {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { offset, width } = *self;
        write!(f, "{offset}:{}", offset.strict_add(width))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MemberKind {
    Normal,
    Bitfield(Bitfield),
}

impl<'a> FromError<'a> for MemberKind {
    fn from_error(_error: &'a dyn Report) -> Self {
        Self::Normal
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Member<'a, T: ty::Step> {
    pub(crate) name: &'a str,
    pub(crate) loc: HashEqIgnored<Loc<'a>>,
    pub ty: ty::QualifiedType<'a, T>,
    pub offset: u64,
    pub kind: MemberKind,
}

impl<'a, T: ty::Step> Member<'a, T> {
    fn loc(&self) -> Loc<'a> {
        let HashEqIgnored(loc) = self.loc;
        loc
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum Typeck {}

impl ty::Step for Typeck {
    type ArrayLength<'a> = ArrayLength<&'a TypedExpression<'a>>;
    type Enumerators<'a> = HashEqIgnored<Enumerators<'a, Self>>;
    type Member<'a> = Member<'a, Self>;
    type TypeofExpr<'a> = !;
}

pub(crate) type Type<'a> = ty::Type<'a, Typeck>;
pub(crate) type QualifiedType<'a> = ty::QualifiedType<'a, Typeck>;

#[derive(Debug, Clone, Copy)]
pub struct TranslationUnit<'a> {
    pub(crate) filename: &'a Path,
    pub(crate) decls: &'a [ExternalDeclaration<'a>],
}

#[derive(Debug, Clone, Copy)]
pub(crate) enum ExternalDeclaration<'a> {
    StructDecl(Complete<'a, Typeck>),
    EnumDecl(CompleteEnum<'a, Typeck>),
    FunctionDefinition(FunctionDefinition<'a>),
    Declaration(Declaration<'a>),
    StaticAssert(StaticAssert<'a>),
    Typedef(Typedef<'a>),
    ProvideExternalDefinitionForInlineFunction(&'a str),
    Error(&'a dyn Report),
}

impl<'a> FromError<'a> for ExternalDeclaration<'a> {
    fn from_error(error: &'a dyn Report) -> Self {
        Self::Error(error)
    }
}

#[derive(Debug, Clone, Copy)]
pub struct Typedef<'a> {
    ty: QualifiedType<'a>,
    name: Token<'a>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct Declaration<'a> {
    pub(crate) reference: Reference<'a>,
    pub(crate) initialiser: Option<Initialiser<'a>>,
}

#[derive(Debug, Clone, Copy)]
pub struct InitialiserRef<'a>(pub(crate) &'a Initialiser<'a>);

#[derive(Debug, Clone, Copy)]
pub(crate) enum Initialiser<'a> {
    Braced {
        subobject_initialisers: &'a [SubobjectInitialiser<'a>],
        close_brace: Token<'a>,
    },
    Expression(TypedExpression<'a>),
    Static {
        initialiser: InitialiserRef<'a>,
        value: Value<'a, Reference<'a>>,
    },
}

impl<'a> Initialiser<'a> {
    fn end_loc(&self) -> Loc<'a> {
        match self {
            Self::Braced { subobject_initialisers: _, close_brace } => close_brace.loc(),
            Self::Expression(expr) => expr.loc(),
            Self::Static { initialiser, value: _ } => initialiser.0.end_loc(),
        }
    }

    fn array_length(&self, element_ty: &Type) -> Option<u64> {
        match self {
            Self::Braced {
                subobject_initialisers:
                    [
                        SubobjectInitialiser {
                            subobject: _,
                            initialiser:
                                TypedExpression {
                                    ty: _,
                                    expr: Expression::String(value),
                                    from: _,
                                },
                        },
                    ],
                close_brace: _,
            } => Some(value.len()),
            Self::Braced { subobject_initialisers, close_brace: _ } => Some(
                subobject_initialisers
                    .iter()
                    .map(|initialiser| initialiser.subobject.offset)
                    .max()
                    .map_or(0, |max_offset| {
                        (max_offset / element_ty.size()).strict_add(1)
                    }),
            ),
            Self::Expression(TypedExpression {
                ty: _,
                expr: Expression::String(value),
                from: _,
            }) => Some(value.len()),
            Self::Expression(_) => None,
            Self::Static { .. } =>
                unreachable!("only called on initialisers before constexpr evaluation"),
        }
    }
}

impl<'a> FromError<'a> for Initialiser<'a> {
    fn from_error(error: &'a dyn Report) -> Self {
        Self::Expression(FromError::from_error(error))
    }
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct SubobjectInitialiser<'a> {
    pub(crate) subobject: Subobject<'a>,
    pub(crate) initialiser: TypedExpression<'a>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct FunctionDefinition<'a> {
    pub(crate) reference: Reference<'a>,
    pub(crate) return_slot: Return<'a>,
    pub(crate) params: ParamRefs<'a>,
    pub(crate) inline: Option<cst::FunctionSpecifier<'a>>,
    pub(crate) noreturn: Option<cst::FunctionSpecifier<'a>>,
    pub(crate) varargs: Option<Varargs<'a>>,
    pub(crate) body: CompoundStatement<'a>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct StaticAssert<'a> {
    pub(crate) expr: TypedExpression<'a>,
    pub(crate) msg: Option<&'a ByteStr>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) enum Return<'a> {
    Void,
    InRegisters(Class),
    OnStack(Reference<'a>),
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct ParamRefs<'a>(pub(crate) &'a [Reference<'a>]);

#[derive(Debug, Clone, Copy)]
pub(crate) struct Varargs<'a> {
    pub(crate) reg_save_area: Reference<'a>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct CompoundStatement<'a>(pub(crate) &'a [Statement<'a>]);

#[derive(Debug, Clone, Copy)]
pub(crate) enum Statement<'a> {
    StructDecl(Complete<'a, Typeck>),
    EnumDecl(CompleteEnum<'a, Typeck>),
    Declaration(Declaration<'a>),
    StaticAssert(StaticAssert<'a>),
    Typedef(Typedef<'a>),
    Expression(Option<TypedExpression<'a>>),
    Compound(CompoundStatement<'a>),
    Return(Option<TypedExpression<'a>>),
    HoistedCompoundLiteral(Declaration<'a>),
}

impl<'a> FromError<'a> for Statement<'a> {
    fn from_error(error: &'a dyn Report) -> Self {
        Self::Expression(Some(TypedExpression::from_error(error)))
    }
}

// TODO: add a field for the `scope::Expression` that `expr` is created from; use that to compute
// `loc`
#[derive(Debug, Clone, Copy)]
pub(crate) struct TypedExpression<'a> {
    pub(crate) ty: QualifiedType<'a>,
    pub(crate) expr: Expression<'a>,
    pub(crate) from: &'a scope::Expression<'a>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) enum Expression<'a> {
    Error(&'a dyn Report),
    Name(Reference<'a>),
    Integer {
        value: u64,
        token: Token<'a>,
    },
    String(StringLiteral<'a>),
    Nullptr(Token<'a>),
    NoopTypeConversion(&'a TypedExpression<'a>),
    // TODO: `Truncate`, `SignExtend`, `ZeroExtend` and `VoidCast` lose location information when
    // representing an explicit cast. They should take an optional location (or better:
    // `TypedExpression` should have a `loc`).
    Truncate(&'a TypedExpression<'a>),
    SignExtend(&'a TypedExpression<'a>),
    ZeroExtend(&'a TypedExpression<'a>),
    VoidCast(&'a TypedExpression<'a>),
    BoolCast(&'a TypedExpression<'a>),
    Parenthesised {
        open_paren: Token<'a>,
        expr: &'a TypedExpression<'a>,
        close_paren: Token<'a>,
    },
    Assign {
        target: &'a TypedExpression<'a>,
        value: &'a TypedExpression<'a>,
    },
    IntegralBinOp {
        ty: Integral,
        lhs: &'a TypedExpression<'a>,
        op: BinOp<'a>,
        rhs: &'a TypedExpression<'a>,
    },
    PtrAdd {
        pointer: &'a TypedExpression<'a>,
        integral: &'a TypedExpression<'a>,
        pointee_size: u64,
        order: PtrAddOrder,
    },
    PtrSub {
        pointer: &'a TypedExpression<'a>,
        integral: &'a TypedExpression<'a>,
        pointee_size: u64,
    },
    PtrDiff {
        lhs: &'a TypedExpression<'a>,
        rhs: &'a TypedExpression<'a>,
        pointee_size: u64,
    },
    PtrCmp {
        lhs: &'a TypedExpression<'a>,
        kind: Comparison,
        rhs: &'a TypedExpression<'a>,
    },
    Addressof {
        ampersand: Token<'a>,
        operand: &'a TypedExpression<'a>,
    },
    Deref {
        star: Token<'a>,
        operand: &'a TypedExpression<'a>,
    },
    Call {
        callee: &'a TypedExpression<'a>,
        args: &'a [TypedExpression<'a>],
        is_varargs: bool,
        close_paren: Token<'a>,
    },
    Negate {
        minus: Token<'a>,
        operand: &'a TypedExpression<'a>,
    },
    Compl {
        compl: Token<'a>,
        operand: &'a TypedExpression<'a>,
    },
    Not {
        not: Token<'a>,
        operand: &'a TypedExpression<'a>,
    },
    Sizeof {
        sizeof: Token<'a>,
        operand: &'a TypedExpression<'a>,
        size: u64,
    },
    Lengthof {
        lengthof: Token<'a>,
        operand: &'a TypedExpression<'a>,
        length: u64,
    },
    SizeofTy {
        sizeof: Token<'a>,
        ty: QualifiedType<'a>,
        size: u64,
        close_paren: Token<'a>,
    },
    LengthofTy {
        lengthof: Token<'a>,
        ty: QualifiedType<'a>,
        length: u64,
        close_paren: Token<'a>,
    },
    Alignof {
        alignof: Token<'a>,
        ty: QualifiedType<'a>,
        align: u64,
        close_paren: Token<'a>,
    },
    Combine {
        first: &'a TypedExpression<'a>,
        second: &'a TypedExpression<'a>,
    },
    Logical {
        lhs: &'a TypedExpression<'a>,
        op: LogicalOp<'a>,
        rhs: &'a TypedExpression<'a>,
    },
    Conditional {
        condition: &'a TypedExpression<'a>,
        then: &'a TypedExpression<'a>,
        or_else: &'a TypedExpression<'a>,
    },
    MemberAccess {
        lhs: &'a TypedExpression<'a>,
        member: Member<'a, Typeck>,
        member_loc: Loc<'a>,
    },
    BuiltinName(BuiltinName<'a>),
    CompoundLiteral {
        open_paren: Token<'a>,
        decl: &'a Declaration<'a>,
    },
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct UnderlyingType<'a, T: ty::Step>(pub(crate) &'a ty::Type<'a, T>);

#[derive(Debug, Clone, Copy)]
pub(crate) struct MemberType<'a, T: ty::Step>(pub(crate) &'a ty::Type<'a, T>);

#[derive(Debug, Clone, Copy)]
pub struct Enumerators<'a, T: ty::Step> {
    pub(crate) underlying_ty: UnderlyingType<'a, T>,
    pub(crate) member_ty: MemberType<'a, T>,
    pub(crate) enumerators: &'a [Enumerator<'a, T>],
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct Enumerator<'a, T: ty::Step> {
    pub(crate) name: &'a str,
    pub(crate) loc: Loc<'a>,
    pub(crate) id: Id,
    pub(crate) ty: ty::Type<'a, T>,
    pub(crate) index: usize,
    // TODO: use an `Expression`/`Result<Integral, &'a dyn Report>` here for error propagation?
    pub(crate) value: constexpr::Integral,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct Reference<'a> {
    pub(crate) name: &'a str,
    pub(crate) decl_loc: Loc<'a>,
    pub(crate) ty: QualifiedType<'a>,
    pub(crate) id: Id,
    pub(crate) usage_loc: Loc<'a>,
    pub(crate) kind: RefKind,
    pub(crate) storage_duration: StorageDuration<Linkage>,
}

impl<'a> Reference<'a> {
    pub(crate) fn name(&self) -> &'a str {
        self.name
    }

    pub(crate) fn unique_name(&self) -> String {
        format!("{}~{}", self.name, self.id.0)
    }

    pub(crate) fn loc(&self) -> Loc<'a> {
        self.usage_loc
    }

    pub(crate) fn slice(&self) -> &'a str {
        self.name
    }

    pub(crate) fn kind(&self) -> RefKind {
        self.kind
    }

    fn at(&self, usage_loc: Loc<'a>) -> Self {
        Self { usage_loc, ..*self }
    }

    pub(crate) fn at_decl(&self) -> Self {
        self.at(self.decl_loc)
    }

    fn linkage_staticness_as_str(&self) -> &'static str {
        match self.storage_duration {
            StorageDuration::Automatic => "local",
            StorageDuration::Static(Linkage::External) => "extern",
            StorageDuration::Static(Linkage::Internal | Linkage::None) => "static",
            StorageDuration::Static(Linkage::Inline) => "inline",
        }
    }

    pub(crate) fn linkage(&self) -> Linkage {
        match self.storage_duration {
            StorageDuration::Static(linkage) => linkage,
            StorageDuration::Automatic => Linkage::None,
        }
    }
}

impl BuiltinNameKind<'_> {
    fn is_lvalue(self) -> bool {
        match self {
            Self::GpOffset | Self::OverflowArgArea => false,
            Self::Func(_) => true,
        }
    }
}

impl<'a> TypedExpression<'a> {
    pub(crate) fn loc(&self) -> Loc<'a> {
        self.expr.loc()
    }

    fn is_modifiable_lvalue(&self) -> bool {
        self.is_lvalue() && self.is_modifiable()
    }

    fn is_lvalue(&self) -> bool {
        match self.expr {
            Expression::Error(_error) => false,
            Expression::Name(reference) =>
                reference.ty.ty.is_object() && !matches!(reference.ty.ty, Type::Void),
            Expression::Parenthesised { open_paren: _, expr, close_paren: _ } => expr.is_lvalue(),
            Expression::Deref { .. } => self.ty.ty.is_object() && !matches!(self.ty.ty, Type::Void),
            Expression::String(_) => true,
            Expression::MemberAccess { lhs, member: _, member_loc: _ } => lhs.is_lvalue(),
            Expression::Nullptr(_)
            | Expression::Integer { .. }
            | Expression::NoopTypeConversion(_)
            | Expression::Truncate(_)
            | Expression::SignExtend(_)
            | Expression::ZeroExtend(_)
            | Expression::VoidCast(_)
            | Expression::BoolCast(_)
            | Expression::Assign { .. }
            | Expression::IntegralBinOp { .. }
            | Expression::PtrAdd { .. }
            | Expression::PtrSub { .. }
            | Expression::PtrDiff { .. }
            | Expression::PtrCmp { .. }
            | Expression::Addressof { .. }
            | Expression::Call { .. }
            | Expression::Negate { .. }
            | Expression::Compl { .. }
            | Expression::Not { .. }
            | Expression::Sizeof { .. }
            | Expression::Lengthof { .. }
            | Expression::SizeofTy { .. }
            | Expression::LengthofTy { .. }
            | Expression::Alignof { .. }
            | Expression::Combine { .. }
            | Expression::Logical { .. }
            | Expression::Conditional { .. } => false,
            Expression::BuiltinName(BuiltinName { kind, loc: _ }) => kind.is_lvalue(),
            Expression::CompoundLiteral { .. } => true,
        }
    }

    fn is_bitfield(&self) -> bool {
        matches!(
            self.expr,
            Expression::MemberAccess { member, .. }
            if matches!(member.kind, MemberKind::Bitfield { .. }),
        )
    }

    fn is_modifiable(&self) -> bool {
        self.ty.is_modifiable()
    }
}

impl<'a> Expression<'a> {
    fn loc(&self) -> Loc<'a> {
        match self {
            // TODO: this uses the location of the `Diagnostic`’s `at` member, which is confusing
            // because it typically isn’t the whole `loc` of the erroring expression
            Expression::Error(error) => error.location(),
            Expression::Name(reference) => reference.loc(),
            Expression::Integer { value: _, token } => token.loc(),
            Expression::String(string) => string.loc(),
            Expression::Nullptr(nullptr) => nullptr.loc(),
            Expression::NoopTypeConversion(inner)
            | Expression::Truncate(inner)
            | Expression::SignExtend(inner)
            | Expression::ZeroExtend(inner)
            | Expression::VoidCast(inner)
            | Expression::BoolCast(inner) => inner.loc(),
            Expression::Assign { target, value } => target.loc().until(value.loc()),
            Expression::Parenthesised { open_paren, expr: _, close_paren } =>
                open_paren.loc().until(close_paren.loc()),
            Expression::IntegralBinOp { ty: _, lhs, op: _, rhs } => lhs.loc().until(rhs.loc()),
            Expression::PtrAdd {
                pointer,
                integral,
                pointee_size: _,
                order,
            } => {
                let (lhs, rhs) = order.select(pointer, integral);
                lhs.loc().until(rhs.loc())
            }
            Expression::PtrSub { pointer, integral, pointee_size: _ } =>
                pointer.loc().until(integral.loc()),
            Expression::PtrDiff { lhs, rhs, pointee_size: _ } => lhs.loc().until(rhs.loc()),
            Expression::PtrCmp { lhs, kind: _, rhs } => lhs.loc().until(rhs.loc()),
            Expression::Addressof { ampersand, operand } => ampersand.loc().until(operand.loc()),
            Expression::Deref { star, operand } => star.loc().until(operand.loc()),
            Expression::Call {
                callee,
                args: _,
                is_varargs: _,
                close_paren,
            } => callee.loc().until(close_paren.loc()),
            Expression::Negate { minus, operand } => minus.loc().until(operand.loc()),
            Expression::Compl { compl, operand } => compl.loc().until(operand.loc()),
            Expression::Not { not, operand } => not.loc().until(operand.loc()),
            Expression::Sizeof { sizeof, operand, size: _ } => sizeof.loc().until(operand.loc()),
            Expression::Lengthof { lengthof, operand, length: _ } =>
                lengthof.loc().until(operand.loc()),
            Expression::SizeofTy { sizeof, ty: _, size: _, close_paren } =>
                sizeof.loc().until(close_paren.loc()),
            Expression::LengthofTy { lengthof, ty: _, length: _, close_paren } =>
                lengthof.loc().until(close_paren.loc()),
            Expression::Alignof { alignof, ty: _, align: _, close_paren } =>
                alignof.loc().until(close_paren.loc()),
            Expression::Combine { first, second } => first.loc().until(second.loc()),
            Expression::Logical { lhs, op: _, rhs } => lhs.loc().until(rhs.loc()),
            Expression::Conditional { condition, then: _, or_else } =>
                condition.loc().until(or_else.loc()),
            Expression::MemberAccess { lhs, member: _, member_loc } => lhs.loc().until(*member_loc),
            Expression::BuiltinName(BuiltinName { kind: _, loc }) => *loc,
            Expression::CompoundLiteral { open_paren, decl } =>
                open_paren.loc().until(decl.initialiser.unwrap().end_loc()),
        }
    }

    fn unwrap_parens(&self) -> &Self {
        match self {
            Expression::Parenthesised { open_paren: _, expr, close_paren: _ } =>
                expr.expr.unwrap_parens(),
            _ => self,
        }
    }
}

impl<'a> FromError<'a> for TypedExpression<'a> {
    fn from_error(error: &'a dyn Report) -> Self {
        Self {
            // TODO: this should by `Type::Error`
            ty: Type::Void.unqualified(),
            expr: Expression::from_error(error),
            from: const {
                &scope::Expression::Name(scope::Reference {
                    name: "error",
                    decl_loc: Loc::synthesised(),
                    ty: ty::QualifiedType {
                        qualifiers: Qualifiers::none(),
                        ty: ty::Type::Void,
                        loc: HashEqIgnored(Loc::synthesised()),
                    },
                    id: Id(u64::MAX),
                    usage_loc: Loc::synthesised(),
                    storage_class: None,
                    storage_duration: StorageDuration::Automatic,
                    previous_definition: None,
                    is_parameter: IsParameter::No,
                    is_in_global_scope: IsInGlobalScope::No,
                    initialiser: None,
                })
            },
        }
    }
}

impl<'a> FromError<'a> for Expression<'a> {
    fn from_error(error: &'a dyn Report) -> Self {
        Self::Error(error)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum ConversionKind {
    Implicit,
    Explicit,
}

impl fmt::Display for ConversionKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let s = match self {
            Self::Implicit => "implicit",
            Self::Explicit => "explicit",
        };
        write!(f, "{s}")
    }
}

fn typeck_array_ty<'a>(
    sess: &Session<'a>,
    qualifiers: Qualifiers,
    ty: scope::ArrayType<'a>,
    is_parameter: IsParameter,
    reference: Option<&scope::Reference<'a>>,
) -> (Qualifiers, Type<'a>) {
    let ArrayType { ty, length: NoHashEq(length), loc } = ty;
    let ty = sess.alloc(typeck_ty(sess, *ty, IsParameter::No).with_merged_qualifiers(qualifiers));
    if !ty.ty.is_complete() {
        // TODO: this should be `Type::Error`
        // TODO: this generates a new error for each *usage* of this ty, including usages
        // of variables with this ty.
        sess.emit(Diagnostic::ArrayWithIncompleteType { at: *ty })
    }
    if ty.ty.is_function() {
        // TODO: this should be `Type::Error`
        sess.emit(Diagnostic::ArrayOfFunctions { at: *ty })
    }
    let scope::ArrayLength { qualifiers, expr: length } = length;
    let length = try {
        ArrayLength::try_from(sess.alloc(typeck_expression(sess, length?, Context::Default)))
            .unwrap_or_else(|error| {
                match *error {
                    Either::Left(error) => sess.emit(error),
                    Either::Right(errors) => sess.emit_many(errors),
                }
                ArrayLength::Unknown
            })
    }
    .unwrap_or(ArrayLength::Unknown);
    let length = if let Some(reference) = reference
        && let Some(RefInitialiser::Initialiser(initialiser)) = reference.initialiser
        && let ArrayLength::Unknown = length
        && let reference = typeck_reference(sess, *reference, NeedsInitialiser::No)
        && let initialiser = typeck_initialiser(sess, initialiser, &reference)
        && let Some(length) = initialiser.array_length(&ty.ty)
    {
        ArrayLength::Constant(length)
    }
    else {
        length
    };
    let ty = match is_parameter {
        IsParameter::Yes => {
            if matches!(length, ArrayLength::Variable(_)) {
                unimplemented_todo!(loc.0, "variably-modified type as function parameter");
            }
            Type::Pointer(ty)
        }
        IsParameter::No => {
            assert_matches!(qualifiers, Qualifiers::UNQUALIFIED);
            Type::Array(ArrayType { ty, length, loc })
        }
    };
    (qualifiers, ty)
}

fn typeck_function_ty<'a>(
    sess: &Session<'a>,
    ty: scope::FunctionType<'a>,
    is_parameter: IsParameter,
) -> Type<'a> {
    let FunctionType { params, return_type, is_varargs } = ty;
    let return_type = sess.alloc(typeck_ty(sess, *return_type, IsParameter::No));
    match return_type.ty {
        Type::Arithmetic(ty::Arithmetic::Integral(_) | ty::Arithmetic::Enum(Enum::Complete(_)))
        | Type::Pointer(_)
        | Type::Void
        | Type::Nullptr
        | Type::Struct(Struct::Complete(_)) => (),
        Type::Array(_)
        | Type::Function(_)
        | Type::Struct(Struct::Incomplete { name: _, id: _, kind: _ })
        | Type::Arithmetic(ty::Arithmetic::Enum(Enum::Incomplete { .. })) =>
            sess.emit(Diagnostic::InvalidFunctionReturnType { at: *return_type }),
        Type::Typeof { expr, unqual: _, allow_bitfields: _ } => match expr {},
    }
    let params = sess.alloc_slice_fill_iter(params.iter().map(
        |&ParameterDeclaration { loc, ty, name }| {
            let ty = typeck_ty(sess, ty, IsParameter::Yes);
            ParameterDeclaration { loc, ty, name }
        },
    ));
    let params = match params {
        [ParameterDeclaration { loc: _, ty, name: None }]
            if !is_varargs
                && let QualifiedType {
                    qualifiers: Qualifiers::UNQUALIFIED,
                    ty: Type::Void,
                    loc: _,
                } = ty =>
            &[],
        params => params,
    };
    for param in params {
        if !param.ty.ty.is_complete() {
            // TODO: use this error
            sess.emit(Diagnostic::ParameterWithIncompleteType { at: *param })
        }
    }

    let function_ty = Type::Function(FunctionType { params, return_type, is_varargs });
    match is_parameter {
        IsParameter::Yes => Type::Pointer(sess.alloc(function_ty.unqualified())),
        IsParameter::No => function_ty,
    }
}

fn eval_bitfield_width<'a>(
    sess: &Session<'a>,
    bitfield_width: Option<&'a BitfieldWidth<'a>>,
) -> Option<(TypedExpression<'a>, u64)> {
    let BitfieldWidth { width: expr } = bitfield_width?;
    let expr = typeck_expression(sess, expr, Context::Default);
    match constexpr::eval(&expr).into_unsigned() {
        Ok(Ok(width)) => Some((expr, width)),
        Ok(Err(width)) => sess.emit(Diagnostic::BitfieldWidthNegative { at: expr, width }),
        Err(errors) => errors.emit(sess),
    }
}

fn typeck_struct_members<'a>(
    sess: &Session<'a>,
    kind: StructKind,
    members: &'a [NoHashEq<MemberDeclaration<'a>>],
) -> &'a [Member<'a, Typeck>] {
    let mut size = 0_u64;
    let members = gen {
        for member in members {
            let member = match member {
                NoHashEq(MemberDeclaration::Member(member)) => member,
                NoHashEq(MemberDeclaration::StaticAssert(static_assert)) => {
                    // TODO: use the `StaticAssert` so that the sexpr repr shows it
                    let _: Option<StaticAssert<'a>> = typeck_static_assert(sess, static_assert);
                    continue;
                }
            };
            let scope::Member { name, bitfield_width, ty } = member;
            let bitfield_width = eval_bitfield_width(sess, bitfield_width.as_ref());
            // TODO: when `ty` is incomplete or a function, `ty` should be `Type::Error` (for
            // better error recovery due to trying to compute the size and align of incomplete
            // types when using this struct)
            let ty = typeck_ty(sess, *ty, IsParameter::No);
            let (ty_size, align) = match ty.ty.is_complete() && ty.ty.is_object() {
                true => (ty.ty.size() * 8, ty.ty.align() * 8),
                false => {
                    let at = *member;
                    let () = sess.emit(Diagnostic::IncompleteOrNonObjectStructMember { at, ty });
                    (8, 8)
                }
            };
            let width = try { bitfield_width?.1 }.unwrap_or(ty_size);
            if size + width > size.next_multiple_of(ty_size) {
                size = size.next_multiple_of(align);
            }
            let offset = match kind {
                StructKind::Struct => size / align * align / 8,
                StructKind::Union => 0,
            };
            let kind = match bitfield_width {
                Some((width, _)) if !ty.ty.is_valid_for_bitfield() =>
                    sess.emit(Diagnostic::NonintegralBitfield { at: *member, ty, width }),
                Some((width, 0)) => {
                    if let Some(name) = name {
                        sess.emit(Diagnostic::NamedZeroWidthBitfield { at: *name, width })
                    }
                    size = size.next_multiple_of(align);
                    continue;
                }
                Some((at, width)) => {
                    let max_size = ty.ty.max_bitfield_size();
                    if width > max_size {
                        sess.emit(Diagnostic::BitfieldTooWide { at, width, ty, name: *member })
                    }
                    let width = width.min(max_size);
                    MemberKind::Bitfield(Bitfield { offset: size % ty_size, width })
                }
                None => MemberKind::Normal,
            };
            size += width;
            match name {
                Some(name) =>
                    yield Member {
                        name: name.slice(),
                        loc: HashEqIgnored(name.loc()),
                        ty,
                        offset,
                        kind,
                    },
                None if let Type::Struct(Struct::Complete(complete)) = ty.ty
                    && let Complete { name: None, id: _, kind: _, members } = complete =>
                    for &member in members {
                        let Member {
                            name,
                            loc,
                            ty: m_ty,
                            offset: m_offset,
                            kind,
                        } = member;
                        let ty = m_ty.merge_qualifiers(&ty);
                        let offset = offset + m_offset;
                        yield Member { name, loc, ty, offset, kind };
                    },
                None => match kind {
                    MemberKind::Normal =>
                        sess.emit(Diagnostic::MemberWithAbstractDeclarator { at: ty }),
                    MemberKind::Bitfield(_) => (),
                },
            }
        }
    };

    let mut decls = HashMap::new();
    let members = members.filter_map(|member| {
        match decls.entry(member.name) {
            // TODO: use this error
            Entry::Occupied(entry) =>
                sess.emit(Diagnostic::MemberRedeclared { at: member, previous_decl: *entry.get() }),
            Entry::Vacant(entry) => Some(*entry.insert(member)),
        }
    });

    sess.alloc_slice_collect(members)
}

fn typeck_complete_struct<'a>(
    sess: &Session<'a>,
    complete: &Complete<'a, scope::Scope>,
) -> Complete<'a, Typeck> {
    let Complete { name, id, kind, members } = *complete;
    let members = typeck_struct_members(sess, kind, members);
    Complete { name, id, kind, members }
}

fn find_underlying_ty<'a>(values: impl IntoIterator<Item = constexpr::Integral>) -> Arithmetic<'a> {
    use constexpr::Integral::Signed;
    use itertools::MinMaxResult::*;

    let integral = match values.into_iter().minmax() {
        NoElements => unreachable!(),
        OneElement(value) => literal::enumeration_ty(value),
        MinMax(smallest, largest) => match smallest < Signed(0) && largest > Signed(i64::MAX) {
            true => todo!("error: no type can represent all enumerator values"),
            false => {
                let [
                    Integral { signedness, kind },
                    Integral {
                        signedness: rhs_signedness,
                        kind: rhs_kind,
                    },
                ] = [smallest, largest].map(literal::enumeration_ty);
                Integral {
                    signedness: signedness.min(rhs_signedness),
                    kind: kind.max(rhs_kind),
                }
            }
        },
    };

    Arithmetic::Integral(integral)
}

fn typeck_fixed_underlying_ty<'a>(
    sess: &Session<'a>,
    r#enum: &Enum<'a, scope::Scope>,
) -> Option<&'a Type<'a>> {
    let ty = match r#enum {
        Enum::Incomplete { .. } => None?,
        Enum::Complete(CompleteEnum { enumerators, .. }) => enumerators.0.fixed_underlying?,
    };
    match typeck_ty(sess, *ty, IsParameter::No).ty {
        ty @ Type::Arithmetic(ty::Arithmetic::Integral(_)) => Some(sess.alloc(ty)),
        checked_ty => {
            // TODO: `enum`s are integral, so the error message should be changed when
            // `checked_ty` is an `enum`
            let () = sess.emit(Diagnostic::NonintegralUnderlyingType { at: ty, ty: checked_ty });
            // TODO: should be `Type::Error`
            Some(&Type::INT)
        }
    }
}

fn typeck_complete_enum<'a>(
    sess: &Session<'a>,
    complete: &CompleteEnum<'a, scope::Scope>,
) -> CompleteEnum<'a, Typeck> {
    let CompleteEnum { name, id, enumerators } = *complete;
    let NoHashEq(scope::Enumerators { fixed_underlying: _, enumerators }) = enumerators;
    let r#enum = &Enum::Complete(*complete);
    let fixed_underlying = typeck_fixed_underlying_ty(sess, r#enum);
    let mut enumerator_values: IndexMap<Id, Enumerator<'_, Typeck>> = IndexMap::default();
    for enumerator in enumerators {
        let enumerator = typeck_enumerator(sess, r#enum, fixed_underlying, enumerator, || {
            let Enumerator { ty, value, .. } = enumerator_values.last()?.1;
            Some((*ty, value.succ()))
        });
        let was_present = enumerator_values.insert(enumerator.id, enumerator);
        assert_matches!(was_present, None);
    }
    let enumerators = sess.alloc_slice_fill_iter(enumerator_values.into_values());
    let values = || enumerators.iter().map(|enumerator| enumerator.value);
    let underlying_ty = fixed_underlying
        .unwrap_or_else(|| sess.alloc(Type::Arithmetic(find_underlying_ty(values()).into())));
    let member_ty =
        match fixed_underlying.is_none() && values().all(|value| Type::INT.can_represent(value)) {
            true => Type::INT,
            false => {
                let enumerators = HashEqIgnored(Enumerators {
                    underlying_ty: UnderlyingType(underlying_ty),
                    member_ty: MemberType(underlying_ty),
                    enumerators: &[],
                });
                Type::from(CompleteEnum { name, id, enumerators })
            }
        };
    let underlying_ty = UnderlyingType(underlying_ty);
    let member_ty = MemberType(sess.alloc(member_ty));
    let enumerators = HashEqIgnored(Enumerators { underlying_ty, member_ty, enumerators });
    CompleteEnum { name, id, enumerators }
}

fn typeck_enumerator<'a>(
    sess: &Session<'a>,
    r#enum: &Enum<'a, scope::Scope>,
    fixed_underlying: Option<&'a Type<'a>>,
    enumerator: &'a scope::Enumerator<'a>,
    implicit_value: impl FnOnce() -> Option<(Type<'a>, constexpr::Integral)>,
) -> Enumerator<'a, Typeck> {
    let scope::Enumerator {
        name,
        loc,
        id,
        ty: _,
        state: _,
        index,
        value,
    } = enumerator;
    let ty = fixed_underlying.map(|underlying_ty| {
        let name = r#enum.name();
        let id = r#enum.id();
        let enumerators = HashEqIgnored(Enumerators {
            underlying_ty: UnderlyingType(underlying_ty),
            member_ty: MemberType(underlying_ty),
            enumerators: &[],
        });
        Type::from(CompleteEnum { name, id, enumerators })
    });
    let value = try {
        let value = typeck_expression(sess, value.get_explicit()?, Context::Default);
        let ty = value.ty.ty;
        let value = constexpr::eval(&value)
            .into_integral()
            .unwrap_or_else(|errors| {
                let () = errors.emit(sess);
                0.into()
            });
        (ty, value)
    };

    let implicit_value = || implicit_value().unwrap_or((Type::INT, 0.into()));
    let (ty, value) = match (ty, value) {
        (None, Some((_, value))) if Type::INT.can_represent(value) => (Type::INT, value),
        (Some(ty), Some((_, value))) | (None, Some((ty, value))) => (ty, value),
        (None, None) => {
            let (ty, value) = implicit_value();
            let ty::Arithmetic::Integral(ty) = match ty {
                ty::Type::Arithmetic(arithmetic) => arithmetic.resolve_enums(),
                _ => unreachable!(),
            };
            let ty = grow_to_fit(ty.signedness, ty.kind, 10, value);
            (ty::Type::Arithmetic(ty::Arithmetic::Integral(ty)), value)
        }
        (Some(ty), None) => (ty, implicit_value().1),
    };
    let value = match value {
        value if ty.can_represent(value) => value,
        value => {
            let () =
                sess.emit(Diagnostic::EnumeratorValueOutOfRange { at: *enumerator, value, ty });
            0.into()
        }
    };
    Enumerator {
        name,
        loc: *loc,
        id: *id,
        ty,
        index: *index,
        value,
    }
}

fn typeck_ty_with_initialiser<'a>(
    sess: &Session<'a>,
    ty: scope::QualifiedType<'a>,
    is_parameter: IsParameter,
    reference: Option<&scope::Reference<'a>>,
) -> QualifiedType<'a> {
    let scope::QualifiedType { qualifiers, ty, loc } = ty;
    let ty = match ty {
        ty::Type::Arithmetic(ty::Arithmetic::Integral(integral)) =>
            Type::Arithmetic(ty::Arithmetic::Integral(integral)),
        ty::Type::Arithmetic(ty::Arithmetic::Enum(Enum::Incomplete { name, id, enable })) =>
            Type::from(Enum::Incomplete { name, id, enable }),
        ty::Type::Arithmetic(ty::Arithmetic::Enum(Enum::Complete(complete))) =>
            Type::from(typeck_complete_enum(sess, &complete)),
        ty::Type::Pointer(pointee) =>
            Type::Pointer(sess.alloc(typeck_ty(sess, *pointee, IsParameter::No))),
        ty::Type::Array(ty) => {
            let (qualifiers, ty) = typeck_array_ty(sess, qualifiers, ty, is_parameter, reference);
            return QualifiedType { qualifiers, ty, loc };
        }
        ty::Type::Function(ty) => typeck_function_ty(sess, ty, is_parameter),
        ty::Type::Void => Type::Void,
        ty::Type::Typeof {
            expr: NoHashEq(expr),
            unqual,
            allow_bitfields,
        } => {
            let ty = match expr {
                scope::Typeof::Infer => {
                    assert!(allow_bitfields);
                    assert!(!unqual);
                    assert_matches!(reference, Some(_));
                    let ty = try {
                        let initialiser = match reference?.initialiser? {
                            RefInitialiser::Initialiser(scope::Initialiser::Braced { .. }) =>
                                error_todo!(
                                    reference.unwrap(),
                                    "`auto` type inference with branced initialisation",
                                ),
                            RefInitialiser::Initialiser(scope::Initialiser::Expression(expr)) =>
                                expr,
                            RefInitialiser::FunctionBody =>
                                unreachable!("type inference cannot be used with functions"),
                        };
                        let initialiser = typeck_expression(sess, initialiser, Context::Default);
                        let ty = initialiser.ty.make_unqualified();
                        ty.with_merged_qualifiers(qualifiers)
                    };
                    match ty {
                        Some(ty) => ty,
                        None => error_todo!(
                            loc.0,
                            "`auto` type inference on variable without initialiser",
                        ),
                    }
                }
                scope::Typeof::Expr(expr) => {
                    let expr = typeck_expression(sess, expr, Context::Typeof);
                    if !allow_bitfields && expr.is_bitfield() {
                        sess.emit(Diagnostic::TypeofOfBitfield { at: expr, unqual })
                    }
                    expr.ty.with_merged_qualifiers(qualifiers)
                }
                scope::Typeof::Ty(ty) =>
                    typeck_ty(sess, ty.with_merged_qualifiers(qualifiers), is_parameter),
            };
            match unqual {
                true => ty.ty,
                false => return ty,
            }
        }
        ty::Type::Nullptr => Type::Nullptr,
        ty::Type::Struct(Struct::Incomplete { name, id, kind }) =>
            Type::Struct(Struct::Incomplete { name, id, kind }),
        ty::Type::Struct(Struct::Complete(complete)) =>
            Type::Struct(Struct::Complete(typeck_complete_struct(sess, &complete))),
    };
    QualifiedType { qualifiers, ty, loc }
}

fn typeck_ty<'a>(
    sess: &Session<'a>,
    ty: scope::QualifiedType<'a>,
    is_parameter: IsParameter,
) -> QualifiedType<'a> {
    typeck_ty_with_initialiser(sess, ty, is_parameter, None)
}

#[derive(Debug, Clone, Copy)]
enum NeedsInitialiser {
    No,
    Yes,
}

fn typeck_reference<'a>(
    sess: &Session<'a>,
    reference: scope::Reference<'a>,
    needs_initialiser: NeedsInitialiser,
) -> Reference<'a> {
    let scope::Reference {
        name,
        decl_loc,
        ty,
        id,
        usage_loc,
        storage_class: _,
        storage_duration,
        previous_definition,
        is_parameter,
        is_in_global_scope,
        initialiser,
    } = reference;

    // TODO: this should be replaced by a more ECS-ish approach to avoid re-typechecking the
    // initialiser for every usage of references to arrays with unknown length.
    let ty = typeck_ty_with_initialiser(
        sess,
        ty,
        is_parameter,
        matches!(needs_initialiser, NeedsInitialiser::Yes).then_some(&reference),
    );
    let linkage = reference.linkage();
    let (ty, linkage) = match previous_definition {
        Some(previous_definition) => {
            // TODO: this is quadratic in the number of previous decls for this name
            let previous_definition =
                typeck_reference(sess, *previous_definition, needs_initialiser);
            let previous_linkage = previous_definition.linkage();
            let previous_ty = previous_definition.ty;
            let composite_ty = ty.composite_ty(sess.bump(), &previous_ty).unwrap_or(ty);
            let linkage = linkage.or(composite_ty.ty.is_function().then_some(Linkage::External));
            let linkage = match (linkage, previous_linkage) {
                (Some(Linkage::Inline), previous_linkage) => Some(previous_linkage),
                (linkage, Linkage::Inline) => linkage,
                (Some(Linkage::None), Linkage::None) => Some(Linkage::None),
                (Some(Linkage::External), Linkage::External) => Some(Linkage::External),
                (Some(Linkage::External), Linkage::Internal) => Some(Linkage::Internal),
                (Some(Linkage::Internal), Linkage::Internal) => Some(Linkage::Internal),
                (None, _) => None,
                // cause a `RedeclaredWithDifferentLinkage` diagnostic to be emitted in
                // `typeck_reference_declaration`
                (Some(Linkage::External | Linkage::Internal), Linkage::None) => linkage,
                (Some(Linkage::Internal | Linkage::None), Linkage::External) => linkage,
                (Some(Linkage::None), Linkage::Internal) => unreachable!(
                    "internal linkage implies file scope, no linkage implies block scope, \
                    so this kind of redeclaration is impossible",
                ),
            };
            (composite_ty, linkage)
        }
        None => (ty, linkage),
    };

    let kind = if initialiser.is_some() {
        RefKind::Definition
    }
    else {
        match ty.ty {
            Type::Function(_) => RefKind::Declaration,
            _ => match (is_in_global_scope, linkage) {
                (IsInGlobalScope::Yes, None | Some(Linkage::Internal)) =>
                    RefKind::TentativeDefinition,
                (IsInGlobalScope::Yes, Some(Linkage::External)) => RefKind::Declaration,
                (IsInGlobalScope::Yes, Some(Linkage::None)) =>
                    unreachable!("global variables always have external or internal linkage"),
                (IsInGlobalScope::No, Some(Linkage::Internal)) =>
                    unreachable!("block-scope variables can’t have internal linkage"),
                (IsInGlobalScope::No, Some(Linkage::External)) => RefKind::Declaration,
                (IsInGlobalScope::No, None | Some(Linkage::None)) => RefKind::Definition,
                (IsInGlobalScope::No | IsInGlobalScope::Yes, Some(Linkage::Inline)) =>
                    unreachable!("only functions can be `inline`"),
            },
        }
    };
    let linkage = linkage.unwrap_or(match ty.ty {
        Type::Function(_) => Linkage::External,
        _ => match is_in_global_scope {
            IsInGlobalScope::No => Linkage::None,
            IsInGlobalScope::Yes => Linkage::External,
        },
    });
    let storage_duration = match ty.ty {
        Type::Function(_) => StorageDuration::Static(linkage),
        _ => match linkage {
            Linkage::External => StorageDuration::Static(linkage),
            Linkage::Internal => StorageDuration::Static(linkage),
            Linkage::None => match storage_duration {
                StorageDuration::Static(Some(linkage)) => StorageDuration::Static(linkage),
                StorageDuration::Static(None) => unreachable!(),
                StorageDuration::Automatic => StorageDuration::Automatic,
            },
            Linkage::Inline => unreachable!("only functions can be `inline`"),
        },
    };

    Reference {
        name,
        decl_loc,
        ty,
        id,
        usage_loc,
        kind,
        storage_duration,
    }
}

fn convert<'a>(
    sess: &Session<'a>,
    target: QualifiedType<'a>,
    expr: TypedExpression<'a>,
    kind: ConversionKind,
) -> TypedExpression<'a> {
    let from = expr.from;
    // TODO: forbid ptr <=> float
    let target_ty = target.ty;
    let expr_ty = expr.ty.ty;
    let extend = || match expr_ty {
        Type::Arithmetic(arithmetic) => match arithmetic.resolve_enums().signedness() {
            Signedness::Signed => Expression::SignExtend,
            Signedness::Unsigned => Expression::ZeroExtend,
        },
        _ => Expression::ZeroExtend,
    };
    let convert = || {
        let cast = match (target_ty, target_ty.size().cmp(&expr_ty.size())) {
            (Type::Arithmetic(arithmetic), _)
                if let ty::Type::BOOL = ty::Type::Arithmetic(arithmetic.resolve_enums()) =>
                Expression::BoolCast,
            (_, Ordering::Less) => Expression::Truncate,
            (_, Ordering::Equal) => Expression::NoopTypeConversion,
            (_, Ordering::Greater) => extend(),
        };
        cast(sess.alloc(expr))
    };
    let invalid = #[track_caller]
    || {
        sess.emit(Diagnostic::InvalidConversion {
            at: expr,
            from_ty: expr_ty,
            to_ty: target_ty,
            kind,
        })
    };

    let expr = match (target_ty, expr_ty) {
        _ if kind == ConversionKind::Explicit
            && !(target_ty == Type::Void || target_ty.is_scalar()) =>
            sess.emit(Diagnostic::NonScalarCast {
                at: expr,
                from_ty: expr_ty,
                target_ty: target,
            }),

        (Type::Void, Type::Void) => return expr,
        (Type::Void, _) if kind == ConversionKind::Explicit =>
            Expression::VoidCast(sess.alloc(expr)),

        (Type::Pointer(target_pointee), Type::Pointer(expr_pointee)) => match kind {
            ConversionKind::Explicit => convert(),
            ConversionKind::Implicit if target_pointee == expr_pointee => return expr,
            ConversionKind::Implicit
                // TODO: should check for type compatibility, not exact equality
                if (target_pointee.ty == expr_pointee.ty
                    || (target_pointee.ty == Type::Void && expr_pointee.ty.is_object())
                    || (target_pointee.ty.is_object() && expr_pointee.ty == Type::Void)) =>
                match &target_pointee.merge_qualifiers(expr_pointee) == target_pointee {
                    true => convert(),
                    false => sess.emit(Diagnostic::ImplicitConversionDropsQualifiers {
                        at: expr,
                        from_ty: expr_ty,
                        to_ty: target_ty,
                    }),
                },
            ConversionKind::Implicit => invalid(),
        },

        (Type::Arithmetic(_), Type::Arithmetic(_)) | (Type::Nullptr, Type::Nullptr) =>
            match kind == ConversionKind::Implicit && target_ty == expr_ty {
                true => return expr,
                false => convert(),
            },

        (Type::Pointer(_) | Type::Nullptr, _) if ptr::is_nullptr_constant(expr) => convert(),

        // TODO: clang (but not gcc) allows implicitly converting `Type::Function(_)` to
        // `Type::Pointer(_)` (with a warning).
        (Type::Function(_), _) =>
            sess.emit(Diagnostic::IllegalInitialiserForFunction { at: expr, ty: target }),

        (Type::Arithmetic(arithmetic), Type::Pointer(_) | Type::Nullptr)
            if let ty::Type::BOOL = ty::Type::Arithmetic(arithmetic.resolve_enums()) =>
            convert(),

        (Type::Pointer(_), Type::Nullptr) => convert(),

        (Type::Arithmetic(arithmetic), Type::Pointer(_))
        | (Type::Pointer(_), Type::Arithmetic(arithmetic))
            if kind == ConversionKind::Explicit =>
        {
            let Arithmetic::Integral(_) = arithmetic.resolve_enums();
            convert()
        }

        (Type::Struct(lhs), Type::Struct(rhs)) if lhs.id() == rhs.id() => {
            assert_eq!(lhs.kind(), rhs.kind());
            return expr;
        }

        _ => invalid(),
    };
    TypedExpression {
        ty: target.make_unqualified(),
        expr,
        from,
    }
}

fn convert_as_if_by_assignment<'a>(
    sess: &Session<'a>,
    target: QualifiedType<'a>,
    expr: TypedExpression<'a>,
) -> TypedExpression<'a> {
    convert(sess, target, expr, ConversionKind::Implicit)
}

fn typeck_function_definition<'a>(
    sess: &Session<'a>,
    definition: &scope::FunctionDefinition<'a>,
) -> FunctionDefinition<'a> {
    let scope::FunctionDefinition {
        reference,
        return_slot,
        params,
        inline,
        noreturn,
        varargs,
        body,
    } = *definition;

    let reference = typeck_reference_declaration(sess, reference, NeedsInitialiser::No);

    let Type::Function(ty) = reference.ty.ty
    else {
        unreachable!()
    };

    let return_slot = match ty.return_type.ty.try_classify() {
        None => Return::Void,
        Some(class @ (Class::Integer | Class::Pair(_))) => Return::InRegisters(class),
        Some(Class::Memory) =>
            Return::OnStack(typeck_reference(sess, return_slot, NeedsInitialiser::No)),
    };

    let params = match ty.params {
        [] => &[],
        _ => sess.alloc_slice_fill_iter(
            params
                .0
                .iter()
                .map(|&param| typeck_reference(sess, param, NeedsInitialiser::No)),
        ),
    };

    let varargs = try {
        let scope::Varargs { reg_save_area } = varargs?;
        let reg_save_area = typeck_reference(sess, reg_save_area, NeedsInitialiser::No);
        Varargs { reg_save_area }
    };

    FunctionDefinition {
        reference,
        return_slot,
        params: ParamRefs(params),
        inline,
        noreturn,
        varargs,
        body: typeck_compound_statement(sess, &body, definition),
    }
}

fn typeck_array_initialisation_with_string<'a>(
    sess: &Session<'a>,
    reference: &Reference<'a>,
    array_ty: &ArrayType<'a, Typeck>,
    initialiser: &'a scope::Expression<'a>,
) -> Option<TypedExpression<'a>> {
    // TODO: adjust this check for prefixed string literals
    // TODO: what about arrays with element type `enum: char`?
    if let Type::Arithmetic(ty::Arithmetic::Integral(integral)) = array_ty.ty.ty
        && let IntegralKind::Char | IntegralKind::PlainChar = integral.kind
    {
        let expr = typeck_expression(sess, initialiser, Context::ArrayInitialisationByString);
        let Type::Array(string_ty) = expr.ty.ty
        else {
            unreachable!()
        };
        match (array_ty.length, string_ty.length) {
            (_, ArrayLength::Variable(_) | ArrayLength::Unknown) =>
                unreachable!("string literals have constant length"),
            (ArrayLength::Variable(_), _) =>
                unreachable!("VLAs cannot be initialised with string literals"),
            (ArrayLength::Constant(space), ArrayLength::Constant(literal_length))
                if space < literal_length =>
                Some(sess.emit(Diagnostic::ExcessInitialiser {
                    at: scope::Initialiser::Expression(*initialiser),
                    reference: *reference,
                    iterator: SubobjectIterator::Array {
                        ty: *array_ty,
                        index: literal_length,
                        offset: 0,
                    },
                })),
            (ArrayLength::Constant(_) | ArrayLength::Unknown, ArrayLength::Constant(_)) =>
                Some(expr),
        }
    }
    else {
        None
    }
}

fn typeck_initialiser_list<'a>(
    sess: &Session<'a>,
    reference: &Reference<'a>,
    subobject_initialisers: &mut IndexMap<SubobjectKey, SubobjectInitialiser<'a>>,
    subobjects: &mut Subobjects<'a>,
    initialiser_list: &[DesignatedInitialiser<'a>],
    emit_nested_excess_initialiser_errors: bool,
) {
    if let [
        DesignatedInitialiser {
            designation: None,
            initialiser: scope::Initialiser::Expression(initialiser @ scope::Expression::String(_)),
        },
    ] = initialiser_list
    {
        let typed_initialiser = typeck_expression(sess, initialiser, Context::Default);
        // workaround for `char const* s = {"abc"};` and similarly: we have to compute `next`
        // to check whether we are initialising an array, and reset to the initial state when
        // it’s not an array
        let subobjects_clone = subobjects.clone();
        if let Ok(_) = subobjects.next(&typed_initialiser.ty.ty)
            && let Some(subobject) = subobjects.parent()
            && let Type::Array(array_ty) = subobject.ty
            && let Some(initialiser) =
                typeck_array_initialisation_with_string(sess, reference, &array_ty, initialiser)
        {
            subobject_initialisers.insert(
                subobject.key(),
                SubobjectInitialiser { subobject, initialiser },
            );
            let _ = subobjects.try_leave_subobject(AllowExplicit::No);
            return;
        }
        *subobjects = subobjects_clone;
    }

    for DesignatedInitialiser { designation, initialiser } in initialiser_list {
        match designation {
            Some(Designation([])) => unreachable!(),
            Some(Designation([designator, rest @ ..])) => {
                let apply = |subobjects: &mut Subobjects<'a>, designator: &'a _| {
                    match designator {
                        Designator::Bracketed { open_bracket: _, index, close_bracket: _ } => {
                            let index = typeck_expression(sess, index, Context::Default);
                            let index = match constexpr::eval(&index).into_unsigned() {
                                Ok(Ok(index)) => index,
                                Ok(Err(index)) =>
                                    return sess.emit(Diagnostic::NegativeSubobjectIndex {
                                        at: *designator,
                                        index,
                                    }),
                                Err(errors) => return errors.emit(sess),
                            };
                            subobjects.goto_index(index)
                        }
                        Designator::Identifier { dot: _, ident } =>
                            subobjects.goto_member(ident.slice()),
                    }
                    .unwrap_or_else(|iterator| {
                        sess.emit(Diagnostic::NoSuchSubobject {
                            at: *designator,
                            reference: *reference,
                            iterator,
                        })
                    })
                };

                while subobjects.try_leave_subobject(AllowExplicit::No) {}
                apply(subobjects, designator);
                for designator in rest {
                    subobjects.enter_subobject_implicit().1.unwrap_or_else(|_| {
                        unreachable!("only reachable for nested braced initialisation")
                    });
                    apply(subobjects, designator);
                }
            }
            None => (),
        }
        match initialiser {
            scope::Initialiser::Braced {
                open_brace: _,
                initialiser_list,
                close_brace: _,
            } => {
                let (depth, enter_result) = subobjects.enter_subobject();
                let emit_nested_errors = match enter_result {
                    Ok(()) => true,
                    Err(iterator) => {
                        if emit_nested_excess_initialiser_errors {
                            // TODO: use this error
                            sess.emit(Diagnostic::ExcessInitialiser {
                                at: **initialiser,
                                reference: *reference,
                                iterator,
                            })
                        }
                        false
                    }
                };
                typeck_initialiser_list(
                    sess,
                    reference,
                    subobject_initialisers,
                    subobjects,
                    initialiser_list,
                    emit_nested_errors,
                );
                let left = subobjects.try_leave_subobject(AllowExplicit::Yes(depth));
                assert!(left);
            }
            scope::Initialiser::Expression(expr) => {
                let typed_expr = typeck_expression(sess, expr, Context::Default);
                match subobjects.next(&typed_expr.ty.ty) {
                    Ok(subobject) => {
                        let subobject_initialiser = if let scope::Expression::String(_) = expr
                            && let Some(subobject) = subobjects.parent()
                            && let Type::Array(array_ty) = subobject.ty
                            && subobjects.try_leave_subobject(AllowExplicit::No)
                            // TODO: this duplicates typechecking `expr`: disentangle
                            // `typeck_expression` so that the `Constext` can be applied
                            // independently from typechecking
                            && let Some(initialiser) = typeck_array_initialisation_with_string(
                                sess, reference, &array_ty, expr,
                            ) {
                            SubobjectInitialiser { subobject, initialiser }
                        }
                        else {
                            SubobjectInitialiser {
                                subobject,
                                initialiser: convert_as_if_by_assignment(
                                    sess,
                                    subobject.ty.unqualified(),
                                    typed_expr,
                                ),
                            }
                        };
                        subobject_initialisers
                            .insert(subobject_initialiser.subobject.key(), subobject_initialiser);
                    }
                    Err(iterator) =>
                        if emit_nested_excess_initialiser_errors {
                            // TODO: use this error (implement `FromError` for `SubobjectInitialiser`)
                            sess.emit(Diagnostic::ExcessInitialiser {
                                at: **initialiser,
                                reference: *reference,
                                iterator,
                            })
                        },
                }
            }
        }
    }
}

fn typeck_initialiser<'a>(
    sess: &Session<'a>,
    initialiser: &'a scope::Initialiser<'a>,
    reference: &Reference<'a>,
) -> Initialiser<'a> {
    match initialiser {
        scope::Initialiser::Braced {
            open_brace: _,
            initialiser_list,
            close_brace,
        } => {
            let subobjects = &mut match Subobjects::new(reference.ty) {
                Ok(subobjects) => subobjects,
                Err(()) => {
                    return sess.emit(Diagnostic::BracedInitOfInvalidType {
                        at: *initialiser,
                        reference: *reference,
                    });
                }
            };
            let subobject_initialisers = &mut IndexMap::new();
            typeck_initialiser_list(
                sess,
                reference,
                subobject_initialisers,
                subobjects,
                initialiser_list,
                true,
            );
            subobject_initialisers.sort_unstable_keys();
            Initialiser::Braced {
                subobject_initialisers: sess
                    .alloc_slice_fill_iter(subobject_initialisers.values().copied()),
                close_brace: *close_brace,
            }
        }
        scope::Initialiser::Expression(initialiser) => Initialiser::Expression(match initialiser {
            scope::Expression::String(_) if let Type::Array(array_ty) = reference.ty.ty =>
                typeck_array_initialisation_with_string(sess, reference, &array_ty, initialiser)
                    .unwrap_or_else(|| {
                        sess.emit(Diagnostic::ArrayInitialisationByStringLiteralTypeMismatch {
                            at: *initialiser,
                            expected_tys: const { &[Type::char(), Type::uchar(), Type::schar()] },
                            actual_ty: array_ty,
                            kind: "character",
                        })
                    }),
            _ => convert_as_if_by_assignment(
                sess,
                reference.ty,
                typeck_expression(sess, initialiser, Context::Default),
            ),
        }),
    }
}

fn typeck_reference_declaration<'a>(
    sess: &Session<'a>,
    reference: scope::Reference<'a>,
    needs_initialiser: NeedsInitialiser,
) -> Reference<'a> {
    let scope::Reference {
        storage_class,
        previous_definition,
        is_in_global_scope,
        initialiser,
        ..
    } = reference;
    let reference = typeck_reference(sess, reference, needs_initialiser);

    if let Some(RefInitialiser::Initialiser(initialiser)) = initialiser
        && let linkage = reference.linkage()
        && linkage != Linkage::None
        && is_in_global_scope == IsInGlobalScope::No
    {
        let storage_class_loc = match storage_class {
            Some(storage_class) => storage_class.loc(),
            None => reference.decl_loc,
        };
        // TODO: use this error
        sess.emit(Diagnostic::BlockScopeVariableWithLinkageAndInitialiser {
            at: reference,
            initialiser,
            linkage,
            storage_class_loc,
        })
    }

    if let Type::Function(_) = reference.ty.ty
        && reference.linkage() != Linkage::External
        && is_in_global_scope == IsInGlobalScope::No
    {
        // TODO: use this error and/or adjust the linkage to `extern`
        sess.emit(Diagnostic::BlockScopeFunctionWithInvalidStorageClass {
            at: reference,
            storage_class: storage_class.expect("`None` implies external linkage"),
        })
    }

    if let Some(previous_definition) = previous_definition {
        // TODO: this is quadratic in the number of previous decls for this name
        let previous_definition = typeck_reference(sess, *previous_definition, needs_initialiser);
        if previous_definition.storage_duration != StorageDuration::Static(Linkage::Inline)
            && previous_definition.storage_duration != reference.storage_duration
        {
            sess.emit(Diagnostic::RedeclaredWithDifferentLinkage {
                at: reference,
                previous_definition,
            })
        }
        else if matches!(reference.kind, RefKind::Definition)
            && matches!(previous_definition.kind, RefKind::Definition)
        {
            sess.emit(scope::Diagnostic::AlreadyDefined {
                at: reference.loc(),
                previous_definition: previous_definition.decl_loc,
            })
        }
        else {
            // TODO: this re-computes the composite type (see `typeck_reference`)
            if reference
                .ty
                .composite_ty(sess.bump(), &previous_definition.ty)
                .is_none()
            {
                // TODO: use this error to generate a `Type::Error`
                sess.emit(Diagnostic::AlreadyDefinedWithDifferentType {
                    at: reference,
                    previous_definition,
                })
            }
        }
    }

    reference
}

fn typeck_declaration<'a>(
    sess: &Session<'a>,
    declaration: &scope::Declaration<'a>,
) -> Declaration<'a> {
    let scope::Declaration {
        storage_classes,
        function_specifiers,
        reference: scoped_reference,
        initialiser,
    } = *declaration;
    let reference = typeck_reference_declaration(sess, scoped_reference, NeedsInitialiser::Yes);
    let initialiser = try {
        let initialiser = typeck_initialiser(sess, initialiser?, &reference);
        match reference.storage_duration {
            StorageDuration::Static(_) => {
                let expr = sess.alloc(scope::Expression::Name(scoped_reference));
                constexpr::run_static_initialiser(sess, expr, &reference, sess.alloc(initialiser))
            }
            StorageDuration::Automatic => initialiser,
        }
    };
    let reference =
        if matches!(reference.kind, RefKind::Definition) && !reference.ty.ty.is_complete() {
            // TODO: use this error
            let () = sess.emit(Diagnostic::VariableWithIncompleteType { at: reference });
            reference
        }
        else {
            reference
        };

    if let Type::Array(ArrayType {
        ty: _,
        length: ArrayLength::Constant(0),
        loc: _,
    }) = reference.ty.ty
    {
        // TODO: use this error
        sess.emit(Diagnostic::EmptyArray { at: reference.ty })
    }

    match reference.ty.ty.is_function() {
        true if let StorageClasses { auto: Some(auto), .. } = storage_classes => sess.emit(
            scope::Diagnostic::InvalidStorageClassForFunctionDefinition {
                at: auto.token,
                function: reference.decl_loc,
                kind: "declaration",
            },
        ),
        true => (),
        false =>
            reject_function_specifiers(sess, &function_specifiers, reference.loc(), "non-function"),
    }

    Declaration { reference, initialiser }
}

impl<'a> From<StaticAssert<'a>> for ExternalDeclaration<'a> {
    fn from(static_assert: StaticAssert<'a>) -> Self {
        Self::StaticAssert(static_assert)
    }
}

impl<'a> From<StaticAssert<'a>> for Statement<'a> {
    fn from(static_assert: StaticAssert<'a>) -> Self {
        Self::StaticAssert(static_assert)
    }
}

fn typeck_static_assert<'a, T: From<StaticAssert<'a>> + FromError<'a>>(
    sess: &Session<'a>,
    static_assert: &'a scope::StaticAssert<'a>,
) -> T {
    let scope::StaticAssert { static_assert, expr, msg } = static_assert;
    let msg = try {
        let bytes = literal::parse_string_literal(sess, msg.as_ref()?).value();
        ByteStr::new(bytes.trim_suffix(b"\0"))
    };
    let expr = typeck_expression(sess, expr, Context::Default);
    let bool = Type::bool().unqualified();
    let condition = convert(sess, bool, expr, ConversionKind::Implicit);
    let value = constexpr::eval(&condition);
    match value.into_unsigned() {
        Ok(Ok(0)) => sess.emit(Diagnostic::StaticAssertionFailed {
            at: expr,
            static_assert: *static_assert,
            msg,
        }),
        Ok(Ok(1)) => StaticAssert { expr, msg }.into(),
        Ok(Ok(_) | Err(_)) => unreachable!("`bool`s are either 0 or 1"),
        Err(errors) => errors.emit(sess),
    }
}

fn typeck_compound_statement<'a>(
    sess: &Session<'a>,
    stmt: &scope::CompoundStatement<'a>,
    function: &scope::FunctionDefinition<'a>,
) -> CompoundStatement<'a> {
    CompoundStatement(
        sess.alloc_slice_collect(
            stmt.0
                .iter()
                .flat_map(|stmt| typeck_statement(sess, stmt, function)),
        ),
    )
}

gen fn typeck_statement<'a>(
    sess: &Session<'a>,
    stmt: &'a scope::Statement<'a>,
    function: &scope::FunctionDefinition<'a>,
) -> Statement<'a> {
    yield match stmt {
        scope::Statement::Declaration(Declarators { ty, unresolved_ty, declarators }) => {
            if let ty::Type::Struct(Struct::Complete(complete)) = &ty.ty
                && let ast::Type::Struct(ast::Struct::Complete { .. }) = unresolved_ty.ty
            {
                yield Statement::StructDecl(typeck_complete_struct(sess, complete))
            }

            if let ty::Type::Arithmetic(ty::Arithmetic::Enum(Enum::Complete(complete))) = &ty.ty
                && let ast::Type::Enum(ast::Enum::Complete { .. }) = unresolved_ty.ty
            {
                yield Statement::EnumDecl(typeck_complete_enum(sess, complete))
            }

            for decl in *declarators {
                yield match decl {
                    Declarator::Typedef(typedef) =>
                        Statement::Typedef(typeck_typedef(sess, typedef)),
                    Declarator::Declaration(decl) =>
                        Statement::Declaration(typeck_declaration(sess, decl)),
                    Declarator::Redeclared(redeclared) =>
                        typeck_redeclaration_error(sess, redeclared),
                    Declarator::Error(error) => Statement::from_error(*error),
                }
            }
            return;
        }
        scope::Statement::StaticAssert(static_assert) => typeck_static_assert(sess, static_assert),
        scope::Statement::Expression(expr) =>
            Statement::Expression(try { typeck_expression(sess, expr.as_ref()?, Context::Default) }),
        scope::Statement::Compound(stmt) =>
            Statement::Compound(typeck_compound_statement(sess, stmt, function)),
        scope::Statement::Return { return_, expr } => {
            // TODO: why are we re-typechecking the return type for each return stmt?
            let return_ty = typeck_ty(sess, *function.return_ty(), IsParameter::No);
            let expr = expr
                .as_ref()
                .map(|expr| typeck_expression(sess, expr, Context::Default));
            let expr = match expr {
                Some(expr) => Some(convert_as_if_by_assignment(sess, return_ty, expr)),
                None => match return_ty.ty {
                    Type::Void => None,
                    _ => Some(sess.emit(Diagnostic::ReturnWithoutValueInNonVoidFunction {
                        at: *return_,
                        function: *function,
                    })),
                },
            };
            match function.noreturn {
                Some(noreturn) =>
                    Statement::from_error(sess.alloc(Diagnostic::ReturnFromNoreturnFunction {
                        at: *return_,
                        noreturn,
                        function: function.reference,
                    })),
                None => Statement::Return(expr),
            }
        }
        scope::Statement::HoistedCompoundLiteral(reference) => {
            let initialiser = match reference.initialiser {
                Some(RefInitialiser::Initialiser(initialiser)) => Some(initialiser),
                Some(RefInitialiser::FunctionBody) | None =>
                    unreachable!("compound literals always have braced initialisers"),
            };
            let declaration = scope::Declaration {
                storage_classes: StorageClasses::default(),
                function_specifiers: FunctionSpecifiers::default(),
                reference: *reference,
                initialiser,
            };
            Statement::HoistedCompoundLiteral(typeck_declaration(sess, &declaration))
        }
    }
}

fn typeck_redeclaration_error<'a, Error>(sess: &Session<'a>, redeclared: &Redeclared<'a>) -> Error
where
    Error: FromError<'a>,
{
    let kind = try {
        let ty = typeck_ty(sess, *redeclared.ty()?, IsParameter::No);
        match ty.ty.is_function() {
            true => "function",
            false => "value",
        }
    };
    redeclared.into_diagnostic(sess, kind.unwrap_or("enumerator"))
}

fn compare_by_size_with_unsigned_as_tie_breaker(ty: &Arithmetic) -> impl Ord + use<> {
    (ty.conversion_rank(), ty.signedness())
}

fn integral_promote(ty: Arithmetic) -> Arithmetic {
    match ty {
        Arithmetic::Integral(int) => match int.kind {
            IntegralKind::Bool
            | IntegralKind::PlainChar
            | IntegralKind::Char
            | IntegralKind::Short => Arithmetic::Integral(Integral {
                signedness: Signedness::Signed,
                kind: IntegralKind::Int,
            }),
            IntegralKind::Int | IntegralKind::Long | IntegralKind::LongLong => ty,
        },
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct EnumsResolved<T: ty::Step>(!, PhantomData<T>);

impl<T: ty::Step> ty::Step for EnumsResolved<T> {
    type ArrayLength<'a> = T::ArrayLength<'a>;
    type Enumerators<'a> = !;
    type Member<'a> = T::Member<'a>;
    type TypeofExpr<'a> = T::TypeofExpr<'a>;
}

type Arithmetic<'a> = ty::Arithmetic<'a, EnumsResolved<Typeck>>;

impl<S: ty::Step> ty::Arithmetic<'_, EnumsResolved<S>> {
    fn on_underlying<T>(self, f: impl FnOnce(&ast::Arithmetic) -> T) -> T {
        match self {
            Self::Integral(integral) => f(&ast::Arithmetic::Integral(integral)),
        }
    }

    fn conversion_rank(self) -> u64 {
        self.on_underlying(ast::Arithmetic::conversion_rank)
    }

    fn signedness(self) -> Signedness {
        self.on_underlying(ast::Arithmetic::signedness)
    }

    pub(crate) fn size(self) -> u64 {
        self.on_underlying(ast::Arithmetic::size)
    }
}

impl From<Arithmetic<'_>> for ty::Arithmetic<'_, Typeck> {
    fn from(value: Arithmetic<'_>) -> Self {
        match value {
            Arithmetic::Integral(integral) => Self::Integral(integral),
        }
    }
}

impl<'a, T> ty::Arithmetic<'a, T>
where
    T: ty::Step<Enumerators<'a> = HashEqIgnored<Enumerators<'a, T>>> + 'a,
{
    pub fn resolve_enums<'any>(&self) -> ty::Arithmetic<'any, EnumsResolved<T>> {
        match self {
            Self::Integral(integral) => ty::Arithmetic::Integral(*integral),
            Self::Enum(Enum::Incomplete { .. }) => unreachable!(),
            Self::Enum(Enum::Complete(complete_enum)) =>
                match complete_enum.enumerators.0.underlying_ty.0 {
                    ty::Type::Arithmetic(arithmetic) => arithmetic.resolve_enums(),
                    _ => unreachable!(),
                },
        }
    }
}

fn perform_usual_arithmetic_conversions<'a>(
    lhs_ty: ty::Arithmetic<'a, Typeck>,
    rhs_ty: ty::Arithmetic<'a, Typeck>,
) -> Arithmetic<'a> {
    // TODO: handle floats

    let lhs_ty = lhs_ty.resolve_enums();
    let rhs_ty = rhs_ty.resolve_enums();

    let lhs_ty = integral_promote(lhs_ty);
    let rhs_ty = integral_promote(rhs_ty);

    if lhs_ty == rhs_ty {
        lhs_ty
    }
    else if lhs_ty.signedness() == rhs_ty.signedness() {
        std::cmp::max_by_key(lhs_ty, rhs_ty, |ty| ty.conversion_rank())
    }
    else {
        let [smaller_ty, larger_ty] =
            std::cmp::minmax_by_key(lhs_ty, rhs_ty, compare_by_size_with_unsigned_as_tie_breaker);

        if matches!(larger_ty.signedness(), Signedness::Unsigned) {
            larger_ty
        }
        else if larger_ty.size() > smaller_ty.size() {
            assert_matches!(larger_ty.signedness(), Signedness::Signed);
            larger_ty
        }
        else {
            assert_matches!(larger_ty.signedness(), Signedness::Signed);
            let Arithmetic::Integral(Integral { signedness: _, kind }) = larger_ty;
            Arithmetic::Integral(Integral { signedness: Signedness::Unsigned, kind })
        }
    }
}

fn typeck_binop<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    lhs: TypedExpression<'a>,
    op: &BinOp<'a>,
    rhs: TypedExpression<'a>,
) -> TypedExpression<'a> {
    type Kind = BinOpKind;
    match (op.kind, (lhs.ty.ty, rhs.ty.ty)) {
        (_, (Type::Arithmetic(lhs_ty), Type::Arithmetic(rhs_ty))) =>
            typeck_arithmetic_binop(sess, expr, *op, lhs, rhs, lhs_ty, rhs_ty),
        (Kind::Add, (Type::Arithmetic(arithmetic), Type::Pointer(ty))) => {
            let Arithmetic::Integral(_) = arithmetic.resolve_enums();
            ptr::typeck_ptradd(sess, expr, op, rhs, ty, lhs, PtrAddOrder::IntegralFirst)
        }
        (Kind::Add, (Type::Pointer(pointee_ty), Type::Arithmetic(arithmetic))) => {
            let Arithmetic::Integral(_) = arithmetic.resolve_enums();
            ptr::typeck_ptradd(sess, expr, op, lhs, pointee_ty, rhs, PtrAddOrder::PtrFirst)
        }
        (Kind::Subtract, (Type::Pointer(pointee_ty), Type::Arithmetic(arithmetic))) => {
            let Arithmetic::Integral(_) = arithmetic.resolve_enums();
            ptr::typeck_ptrsub(sess, expr, op, lhs, pointee_ty, rhs)
        }
        (Kind::Subtract, (Type::Pointer(lhs_pointee_ty), Type::Pointer(rhs_pointee_ty))) =>
            ptr::typeck_ptrdiff(sess, expr, op, lhs, lhs_pointee_ty, rhs, rhs_pointee_ty),
        (Kind::Comparison(kind @ (Comparison::Equal | Comparison::NotEqual)), (_, _))
            if let Some(expr) = ptr::typeck_equality(sess, expr, lhs, op, rhs, kind) =>
            expr,
        (
            Kind::Comparison(
                cmp @ (Comparison::Less
                | Comparison::LessEqual
                | Comparison::Greater
                | Comparison::GreaterEqual),
            ),
            (Type::Pointer(lhs_ty), Type::Pointer(rhs_ty)),
        ) => ptr::typeck_relational(sess, expr, lhs, lhs_ty, cmp, &op.token, rhs, rhs_ty),
        _ => sess.emit(Diagnostic::InvalidOperandsForBinaryOperator { at: *op, lhs, rhs }),
    }
}

fn typeck_unary_op<'a>(
    sess: &Session<'a>,
    scoped_expr: &'a scope::Expression<'a>,
    context: Context,
    operator: &UnaryOp<'a>,
    operand: &'a scope::Expression<'a>,
) -> TypedExpression<'a> {
    let operand = typeck_expression(sess, operand, Context::from(operator.kind));
    match operator.kind {
        UnaryOpKind::Addressof => {
            let is_function_designator = operand.ty.ty.is_function();
            // requirement “the result of a [] or unary * operator” is checked by
            // `is_lvalue`.
            let is_lvalue = operand.is_lvalue()
                // TODO
                /* && !operand.has_register_storage_class() */;
            let error = |reason| sess.emit(Diagnostic::CannotTakeAddress { at: operand, reason });
            // TODO: update error message for `register` storage class
            let expr = match () {
                () if !(is_function_designator || is_lvalue) => error("not an lvalue"),
                () if operand.is_bitfield() => error("a bitfield member"),
                () => Expression::Addressof {
                    ampersand: operator.token,
                    operand: sess.alloc(operand),
                },
            };
            let ty = Type::Pointer(sess.alloc(operand.ty)).unqualified();
            TypedExpression { ty, expr, from: scoped_expr }
        }
        UnaryOpKind::Deref => match operand.ty.ty {
            Type::Pointer(pointee_ty) => {
                let can_deref = pointee_ty.ty.is_complete()
                    || pointee_ty.ty.is_array()
                    || matches!(context, Context::Addressof | Context::Typeof);
                let operand = match can_deref {
                    true => operand,
                    // TODO: this ICEs in `--defer-type-errors` mode
                    false => sess.emit(Diagnostic::DerefOfPointerToIncompleteType {
                        at: operand,
                        pointee_ty: *pointee_ty,
                    }),
                };
                TypedExpression {
                    ty: *pointee_ty,
                    expr: Expression::Deref {
                        star: operator.token,
                        operand: sess.alloc(operand),
                    },
                    from: scoped_expr,
                }
            }
            _ => {
                let expr = sess.emit(Diagnostic::CannotDeref { at: *scoped_expr, operand });
                // TODO: should be `Type::Error`
                TypedExpression { ty: operand.ty, expr, from: scoped_expr }
            }
        },
        UnaryOpKind::Plus => match operand.ty.ty {
            Type::Arithmetic(arithmetic) => {
                let arithmetic = integral_promote(arithmetic.resolve_enums()).into();
                let result_ty = Type::Arithmetic(arithmetic).unqualified();
                convert_as_if_by_assignment(sess, result_ty, operand)
            }
            _ => TypedExpression {
                // TODO: should be `Type::Error`
                ty: operand.ty,
                expr: sess.emit(Diagnostic::InvalidOperandForUnaryOperator {
                    at: *scoped_expr,
                    ty: operand.ty,
                    operator_name: "unary plus",
                    expected_ty: "arithmetic",
                }),
                from: scoped_expr,
            },
        },
        UnaryOpKind::Negate => match operand.ty.ty {
            Type::Arithmetic(arithmetic) => {
                let arithmetic = integral_promote(arithmetic.resolve_enums()).into();
                let result_ty = Type::Arithmetic(arithmetic).unqualified();
                let operand = convert_as_if_by_assignment(sess, result_ty, operand);
                TypedExpression {
                    ty: result_ty,
                    expr: Expression::Negate {
                        minus: operator.token,
                        operand: sess.alloc(operand),
                    },
                    from: scoped_expr,
                }
            }
            _ => TypedExpression {
                // TODO: should be `Type::Error`
                ty: operand.ty,
                expr: sess.emit(Diagnostic::InvalidOperandForUnaryOperator {
                    at: *scoped_expr,
                    ty: operand.ty,
                    operator_name: "unary minus",
                    expected_ty: "arithmetic",
                }),
                from: scoped_expr,
            },
        },
        UnaryOpKind::Compl => match operand.ty.ty {
            Type::Arithmetic(arithmetic) => {
                let arithmetic @ Arithmetic::Integral(_) = arithmetic.resolve_enums();
                let result_ty = Type::Arithmetic(integral_promote(arithmetic).into()).unqualified();
                let operand = convert_as_if_by_assignment(sess, result_ty, operand);
                TypedExpression {
                    ty: result_ty,
                    expr: Expression::Compl {
                        compl: operator.token,
                        operand: sess.alloc(operand),
                    },
                    from: scoped_expr,
                }
            }
            _ => TypedExpression {
                // TODO: should be `Type::Error`
                ty: operand.ty,
                expr: sess.emit(Diagnostic::InvalidOperandForUnaryOperator {
                    at: *scoped_expr,
                    ty: operand.ty,
                    operator_name: "bitwise complement",
                    expected_ty: "integral",
                }),
                from: scoped_expr,
            },
        },
        UnaryOpKind::Not =>
            if operand.ty.ty.is_scalar() {
                TypedExpression {
                    ty: Type::int().unqualified(),
                    expr: Expression::Not {
                        not: operator.token,
                        operand: sess.alloc(operand),
                    },
                    from: scoped_expr,
                }
            }
            else {
                sess.emit(Diagnostic::ScalarExpected {
                    at: operand,
                    expr: *scoped_expr,
                    kind: "unary not",
                })
            },
        UnaryOpKind::Sizeof => {
            let ty = check_ty_can_sizeof(sess, &operand.ty, scoped_expr, &operator.token);
            TypedExpression {
                ty: Type::size_t().unqualified(),
                expr: Expression::Sizeof {
                    sizeof: operator.token,
                    operand: sess.alloc(operand),
                    size: ty.ty.size(),
                },
                from: scoped_expr,
            }
        }
        UnaryOpKind::Lengthof => {
            let expr = match operand.ty.ty {
                Type::Array(ArrayType { ty: _, length, loc: _ }) => match length {
                    ArrayLength::Constant(length) => Expression::Lengthof {
                        lengthof: operator.token,
                        operand: sess.alloc(operand),
                        length,
                    },
                    ArrayLength::Variable(_) =>
                        unimplemented_todo!(scoped_expr, "`_Lengthof` of a variably-modified type"),
                    ArrayLength::Unknown => sess.emit(Diagnostic::LengthofOfArrayOfUnknownLength {
                        op: operator.token,
                        at: operand,
                    }),
                },
                _ => sess.emit(Diagnostic::InvalidLengthof { op: operator.token, at: operand }),
            };
            TypedExpression {
                ty: Type::size_t().unqualified(),
                expr,
                from: scoped_expr,
            }
        }
    }
}

fn check_assignable<'a>(
    sess: &Session<'a>,
    target: &'a TypedExpression<'a>,
) -> &'a TypedExpression<'a> {
    if !target.is_modifiable_lvalue() {
        let error = if !target.is_lvalue() {
            sess.emit(Diagnostic::AssignmentToNonLValue { at: &target.expr })
        }
        else {
            assert!(!target.is_modifiable());
            // TODO: give a reason why `target` is not assignable (e. g. “because it is declared
            // `const`” or “because it has a member declared `const`”)
            match target.expr.unwrap_parens() {
                Expression::Name(reference) => sess.emit(Diagnostic::AssignmentToConstName {
                    at: &target.expr,
                    decl: reference.at_decl(),
                }),
                Expression::Deref { .. } | Expression::MemberAccess { .. } =>
                    sess.emit(Diagnostic::AssignmentToConst { at: target.expr }),
                _ => unreachable!("other expression kinds are not lvalues"),
            }
        };
        sess.alloc(TypedExpression {
            ty: target.ty,
            expr: error,
            from: target.from,
        })
    }
    else {
        target
    }
}

fn typeck_assign<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    target: &'a TypedExpression<'a>,
    typeck_value: impl FnOnce() -> TypedExpression<'a>,
) -> TypedExpression<'a> {
    let target = check_assignable(sess, target);
    let value = typeck_value();
    let value = sess.alloc(convert_as_if_by_assignment(sess, target.ty, value));
    TypedExpression {
        // TODO: `ty` is the type that `target` would have after lvalue conversion, so it
        // might be necessary to add a `NoopTypeConversion` here
        ty: target.ty,
        expr: Expression::Assign { target, value },
        from: expr,
    }
}

fn typeck_arithmetic_binop<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    op: BinOp<'a>,
    lhs: TypedExpression<'a>,
    rhs: TypedExpression<'a>,
    lhs_ty: ty::Arithmetic<'a, Typeck>,
    rhs_ty: ty::Arithmetic<'a, Typeck>,
) -> TypedExpression<'a> {
    let Arithmetic::Integral(integral_ty) = perform_usual_arithmetic_conversions(lhs_ty, rhs_ty);
    let common_ty = Type::Arithmetic(ty::Arithmetic::Integral(integral_ty)).unqualified();
    let ty = match op.kind {
        BinOpKind::Multiply
        | BinOpKind::Divide
        | BinOpKind::Modulo
        | BinOpKind::Add
        | BinOpKind::Subtract
        | BinOpKind::BitAnd
        | BinOpKind::BitXor
        | BinOpKind::BitOr => common_ty,
        BinOpKind::LeftShift | BinOpKind::RightShift =>
            return typeck_integral_shift(sess, expr, op, lhs, rhs, lhs_ty, rhs_ty),
        BinOpKind::Comparison(_) => Type::int().unqualified(),
    };
    let lhs = convert_as_if_by_assignment(sess, common_ty, lhs);
    let rhs = convert_as_if_by_assignment(sess, common_ty, rhs);
    TypedExpression {
        ty,
        expr: Expression::IntegralBinOp {
            ty: integral_ty,
            lhs: sess.alloc(lhs),
            op,
            rhs: sess.alloc(rhs),
        },
        from: expr,
    }
}

fn typeck_integral_shift<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    op: BinOp<'a>,
    lhs: TypedExpression<'a>,
    rhs: TypedExpression<'a>,
    lhs_ty: ty::Arithmetic<'a, Typeck>,
    rhs_ty: ty::Arithmetic<'a, Typeck>,
) -> TypedExpression<'a> {
    assert_matches!(op.kind, BinOpKind::LeftShift | BinOpKind::RightShift);
    let lhs_ty @ Arithmetic::Integral(lhs_integral) = integral_promote(lhs_ty.resolve_enums());
    let lhs_ty = Type::Arithmetic(lhs_ty.into()).unqualified();
    let rhs_ty = Type::Arithmetic(integral_promote(rhs_ty.resolve_enums()).into()).unqualified();
    let lhs = convert_as_if_by_assignment(sess, lhs_ty, lhs);
    let rhs = convert_as_if_by_assignment(sess, rhs_ty, rhs);
    TypedExpression {
        ty: lhs_ty,
        expr: Expression::IntegralBinOp {
            ty: lhs_integral,
            lhs: sess.alloc(lhs),
            op,
            rhs: sess.alloc(rhs),
        },
        from: expr,
    }
}

fn check_ty_can_sizeof<'a>(
    sess: &Session<'a>,
    ty: &QualifiedType<'a>,
    at: &scope::Expression<'a>,
    op: &Token<'a>,
) -> QualifiedType<'a> {
    // TODO: the error cases should return `Type::Error`
    if !ty.ty.is_complete() {
        let () = sess.emit(Diagnostic::InvalidSizeofOrAlignof {
            op: *op,
            at: *at,
            kind: "incomplete type",
            ty: *ty,
        });
        Type::int().unqualified()
    }
    else if ty.ty.is_function() {
        let () = sess.emit(Diagnostic::InvalidSizeofOrAlignof {
            op: *op,
            at: *at,
            kind: "function type",
            ty: *ty,
        });
        Type::int().unqualified()
    }
    else {
        *ty
    }
}

fn desugar_postfix_increment<'a>(
    sess: &Session<'a>,
    op: BinOp<'a>,
    operand: &'a scope::Expression<'a>,
    reference: &scope::Reference<'a>,
    member: Option<&Token<'a>>,
    pointer: &scope::Reference<'a>,
    copy: &scope::Reference<'a>,
) -> scope::Expression<'a> {
    // `x++` is mostly equivalent to the following expression, so we use that as a desugaring:
    // __pointer = &x, __copy = *__pointer, *__pointer += 1, __copy

    let token = op.token;

    let pointer = sess.alloc(scope::Expression::Name(*pointer));
    let copy = sess.alloc(scope::Expression::Name(*copy));

    let target = sess.alloc(scope::Expression::UnaryOp {
        operator: UnaryOp { kind: UnaryOpKind::Deref, token },
        operand: pointer,
    });
    let target = match member {
        Some(&member) => sess.alloc(scope::Expression::MemberAccess {
            lhs: target,
            op: MemberAccessOp { kind: MemberAccessOpKind::Dot, token },
            member,
        }),
        _ => target,
    };

    scope::Expression::Comma {
        lhs: sess.alloc(scope::Expression::Comma {
            lhs: sess.alloc(scope::Expression::Comma {
                // pointer = &operand
                lhs: sess.alloc(scope::Expression::Assign {
                    target: pointer,
                    value: sess.alloc(scope::Expression::UnaryOp {
                        operator: UnaryOp { kind: UnaryOpKind::Addressof, token },
                        operand,
                    }),
                }),
                // copy = *pointer
                rhs: sess.alloc(scope::Expression::Assign { target: copy, value: target }),
            }),
            // *pointer <op>= 1
            rhs: sess.alloc(scope::Expression::CompoundAssign {
                target,
                target_temporary: *reference,
                op,
                value: sess.alloc(scope::Expression::Integer {
                    value: "1",
                    token: Token::synthesised(
                        TokenKind::Integer(Integer {
                            suffix: IntegerSuffix::None,
                            suffix_len: 0,
                            base: 10,
                            prefix_len: 0,
                        }),
                        token.loc(),
                    ),
                }),
            }),
        }),
        rhs: copy,
    }
}

fn lookup_member<'a, Error>(
    sess: &Session<'a>,
    ty: &QualifiedType<'a>,
    member: &Token<'a>,
    loc: impl FnOnce() -> Loc<'a>,
) -> Either<Error, Member<'a, Typeck>>
where
    Error: FromError<'a>,
{
    let name = member.slice();
    match ty.ty {
        Type::Struct(Struct::Complete(Complete { name: _, id: _, kind, members })) => members
            .iter()
            .find(|member| member.name == name)
            .copied()
            .map(Either::Right)
            .unwrap_or_else(|| {
                sess.emit(Diagnostic::NoSuchMember { at: *member, lhs: loc(), ty: *ty, kind })
            }),
        _ => sess.emit(Diagnostic::MemberAccessOnIncompleteOrNonStruct {
            at: loc(),
            ty: *ty,
            member: *member,
            kind: match ty.ty {
                Type::Struct(r#struct) =>
                    sess.alloc_str(&format!("incomplete {}", r#struct.kind())),
                _ => "non-struct-or-union",
            },
        }),
    }
}

fn compute_offset<'a>(
    sess: &Session<'a>,
    ty: &QualifiedType<'a>,
    member_designator: &MemberDesignator<'a, scope::Expression<'a>>,
) -> Result<u64, Box<Expression<'a>>> {
    let compute_member_offset = |ty, member_tok| -> Result<_, Box<_>> {
        let member = Result::from(lookup_member::<Box<_>>(sess, &ty, member_tok, || ty.loc()))?;
        match member.kind {
            MemberKind::Normal => Ok((member.ty, member.offset)),
            MemberKind::Bitfield(_) =>
                Err(sess.emit(Diagnostic::OffsetofBitfield { at: *member_tok, ty })),
        }
    };

    let non_array_subscript =
        |at, ty, kind| Err(sess.emit(Diagnostic::OffsetofNonArraySubscript { at, ty, kind }));

    let compute_designator = |(ty, offset), designator: &'a _| match designator {
        OffsetofDesignator::Subscript { index } => {
            let index_expr = typeck_expression(sess, index, Context::Default);
            let out_of_bounds =
                || Err(sess.emit(Diagnostic::OffsetofOutOfBounds { at: index_expr, ty }));
            match constexpr::eval(&index_expr).into_unsigned() {
                Ok(Ok(index)) => match ty.ty {
                    Type::Array(ArrayType { ty: element, length, loc: _ }) => {
                        let ok = || Ok((*element, offset + element.ty.size() * index));
                        match length {
                            ArrayLength::Unknown => ok(),
                            // TODO: one-past-end should only be allowed as last
                            // `designator` (any further offsetting is out-of-bounds)
                            ArrayLength::Constant(length) if index <= length => ok(),
                            ArrayLength::Constant(_) => out_of_bounds(),
                            ArrayLength::Variable(_) =>
                                unreachable!("VMTs are not allowed as struct members"),
                        }
                    }
                    _ => non_array_subscript(index_expr.loc(), ty, "subscript"),
                },
                Ok(Err(_)) => out_of_bounds(),
                Err(errors) => Err(errors.emit(sess)),
            }
        }
        OffsetofDesignator::MemberAccess { op, member } => match (op.kind, &ty) {
            (MemberAccessOpKind::Dot, ty)
            | (
                MemberAccessOpKind::Arrow,
                &QualifiedType {
                    ty: Type::Array(ArrayType { ty, length: _, loc: _ }),
                    ..
                },
            ) => compute_member_offset(*ty, member)
                .map(|(ty, additional_offset)| (ty, offset + additional_offset)),
            (MemberAccessOpKind::Arrow, _) => non_array_subscript(op.token.loc(), ty, "arrow"),
        },
    };

    let MemberDesignator { member, designators } = member_designator;
    let base = compute_member_offset(*ty, member)?;
    // TODO: this should not short-circuit
    let (_, offset) = designators.iter().try_fold(base, compute_designator)?;
    Ok(offset)
}

#[derive(Debug, Clone, Copy)]
enum Context {
    Default,
    Addressof,
    Sizeof,
    Typeof,
    ArrayInitialisationByString,
}

impl From<UnaryOpKind> for Context {
    fn from(operator_kind: UnaryOpKind) -> Self {
        match operator_kind {
            UnaryOpKind::Addressof => Self::Addressof,
            UnaryOpKind::Sizeof => Self::Sizeof,
            UnaryOpKind::Lengthof => Self::Sizeof,
            _ => Self::Default,
        }
    }
}

fn typeck_expression<'a>(
    sess: &Session<'a>,
    scoped_expr: &'a scope::Expression<'a>,
    context: Context,
) -> TypedExpression<'a> {
    let expr = match scoped_expr {
        scope::Expression::Error(error) => TypedExpression::from_error(*error),
        scope::Expression::Name(reference) => {
            let reference = typeck_reference(sess, *reference, NeedsInitialiser::Yes);
            TypedExpression {
                ty: reference.ty,
                expr: Expression::Name(reference),
                from: scoped_expr,
            }
        }
        scope::Expression::Integer { value, token } => match token.kind {
            TokenKind::Integer(int) =>
                literal::typeck_integer_literal(sess, scoped_expr, token, int, value),
            TokenKind::True | TokenKind::False => literal::typeck_bool_literal(scoped_expr, token),
            _ => unreachable!(),
        },
        scope::Expression::CharConstant(char) =>
            literal::parse_char_literal(sess, scoped_expr, char),
        scope::Expression::String(tokens) =>
            literal::typeck_string_literal(sess, scoped_expr, tokens),
        scope::Expression::Nullptr(nullptr) => TypedExpression {
            ty: Type::Nullptr.unqualified(),
            expr: Expression::Nullptr(*nullptr),
            from: scoped_expr,
        },
        scope::Expression::Parenthesised { open_paren, expr, close_paren } => {
            let expr = sess.alloc(typeck_expression(sess, expr, context));
            TypedExpression {
                ty: expr.ty,
                expr: Expression::Parenthesised {
                    open_paren: *open_paren,
                    expr,
                    close_paren: *close_paren,
                },
                from: scoped_expr,
            }
        }
        scope::Expression::Assign { target, value } => {
            let target = sess.alloc(typeck_expression(sess, target, Context::Default));
            typeck_assign(sess, scoped_expr, target, || {
                typeck_expression(sess, value, Context::Default)
            })
        }
        scope::Expression::CompoundAssign { target, target_temporary, op, value } => {
            let target = sess.alloc(typeck_expression(sess, target, Context::Default));
            let target = check_assignable(sess, target);
            let TypedExpression { ty, expr: target_expr, from } = *target;
            let target = match target_expr {
                Expression::MemberAccess { lhs, .. } => lhs,
                _ => target,
            };
            let target = sess.alloc(TypedExpression {
                ty: Type::Pointer(&target.ty).unqualified(),
                // TODO: `op.token` should not be included in the synthesised expr’s location
                expr: Expression::Addressof { ampersand: op.token, operand: target },
                from,
            });
            let target_temporary = typeck_reference(sess, *target_temporary, NeedsInitialiser::No);
            let target_addr = sess.alloc(TypedExpression {
                ty: target.ty,
                expr: Expression::Name(Reference { ty: target.ty, ..target_temporary }),
                from,
            });
            // TODO: `op.token` should not be included in the synthesised expr’s location
            let expr = Expression::Deref { star: op.token, operand: target_addr };
            let expr = match target_expr {
                Expression::MemberAccess { lhs, member, member_loc } => Expression::MemberAccess {
                    lhs: sess.alloc(TypedExpression { ty: lhs.ty, expr, from }),
                    member,
                    member_loc,
                },
                _ => expr,
            };
            let deref_target_addr = sess.alloc(TypedExpression { ty, expr, from });
            let first = TypedExpression {
                ty: target.ty,
                expr: Expression::Assign { target: target_addr, value: target },
                from: scoped_expr,
            };
            // TODO: when `target` is `const` this emits a duplicate “cannot assign to `const`”
            // error because we already check that `target` is assignable
            let second = typeck_assign(sess, scoped_expr, deref_target_addr, || {
                let value = typeck_expression(sess, value, Context::Default);
                typeck_binop(sess, scoped_expr, *deref_target_addr, op, value)
            });
            TypedExpression {
                // TODO: `ty` is the type that `target` would have after lvalue conversion, so it
                // might be necessary to add a `NoopTypeConversion` here
                ty,
                expr: Expression::Combine {
                    first: sess.alloc(first),
                    second: sess.alloc(second),
                },
                from: scoped_expr,
            }
        }
        scope::Expression::BinOp { lhs, op, rhs } => {
            let lhs = typeck_expression(sess, lhs, Context::Default);
            let rhs = typeck_expression(sess, rhs, Context::Default);
            typeck_binop(sess, scoped_expr, lhs, op, rhs)
        }
        scope::Expression::UnaryOp { operator, operand } =>
            typeck_unary_op(sess, scoped_expr, context, operator, operand),
        scope::Expression::Call { callee, args, close_paren } => {
            let callee = typeck_expression(sess, callee, Context::Default);

            let Type::Pointer(&QualifiedType {
                qualifiers: _,
                ty: Type::Function(FunctionType { params, return_type, is_varargs }),
                loc: _,
            }) = callee.ty.ty
            else {
                // TODO: this has the wrong location (the argument list is missing)
                return sess.emit(Diagnostic::Uncallable { at: callee });
            };

            let has_arity_mismatch = match is_varargs {
                true => params.len() > args.len(),
                false => params.len() != args.len(),
            };
            if has_arity_mismatch {
                // TODO: this has the wrong location (the argument list is missing)
                return sess.emit(Diagnostic::ArityMismatch {
                    at: callee,
                    expected: params.len(),
                    actual: args.len(),
                    is_varargs,
                });
            }

            let default_argument_promote = |arg: TypedExpression<'a>| match arg.ty.ty {
                // TODO: `float` => `double`
                Type::Arithmetic(arithmetic) => {
                    let arithmetic @ Arithmetic::Integral(_) = arithmetic.resolve_enums();
                    Type::Arithmetic(integral_promote(arithmetic).into())
                }
                ty => ty,
            };

            let args = args
                .iter()
                .zip_longest(params)
                .map(|arg_param| match arg_param {
                    EitherOrBoth::Both(arg, param) => {
                        let arg = typeck_expression(sess, arg, Context::Default);
                        convert_as_if_by_assignment(sess, param.ty, arg)
                    }
                    EitherOrBoth::Left(arg) => {
                        let arg = typeck_expression(sess, arg, Context::Default);
                        let ty = default_argument_promote(arg).unqualified();
                        convert_as_if_by_assignment(sess, ty, arg)
                    }
                    EitherOrBoth::Right(_param) => unreachable!(),
                });

            TypedExpression {
                ty: *return_type,
                expr: Expression::Call {
                    callee: sess.alloc(callee),
                    args: sess.alloc_slice_fill_iter(args),
                    is_varargs,
                    close_paren: *close_paren,
                },
                from: scoped_expr,
            }
        }
        scope::Expression::Sizeof { sizeof, ty, close_paren } => {
            let ty = typeck_ty(sess, *ty, IsParameter::No);
            let ty = check_ty_can_sizeof(sess, &ty, scoped_expr, sizeof);
            TypedExpression {
                ty: Type::size_t().unqualified(),
                expr: Expression::SizeofTy {
                    sizeof: *sizeof,
                    ty,
                    size: ty.ty.size(),
                    close_paren: *close_paren,
                },
                from: scoped_expr,
            }
        }
        scope::Expression::Lengthof { lengthof, ty, close_paren } => {
            let ty = typeck_ty(sess, *ty, IsParameter::No);
            let expr = match ty.ty {
                Type::Array(ArrayType { ty: _, length, loc: _ }) => match length {
                    ArrayLength::Constant(length) => Expression::LengthofTy {
                        lengthof: *lengthof,
                        ty,
                        length,
                        close_paren: *close_paren,
                    },
                    ArrayLength::Variable(_) =>
                        unimplemented_todo!(scoped_expr, "_Lengthof of a variably-modified type"),
                    ArrayLength::Unknown =>
                        sess.emit(Diagnostic::LengthofOfArrayTyOfUnknownLength {
                            op: *lengthof,
                            at: ty,
                        }),
                },
                _ => sess.emit(Diagnostic::InvalidLengthofTy { op: *lengthof, at: ty }),
            };
            TypedExpression {
                ty: Type::size_t().unqualified(),
                expr,
                from: scoped_expr,
            }
        }
        scope::Expression::Alignof { alignof, ty, close_paren } => {
            let ty = typeck_ty(sess, *ty, IsParameter::No);
            let ty = check_ty_can_sizeof(sess, &ty, scoped_expr, alignof);
            TypedExpression {
                ty: Type::size_t().unqualified(),
                expr: Expression::Alignof {
                    alignof: *alignof,
                    ty,
                    align: ty.ty.align(),
                    close_paren: *close_paren,
                },
                from: scoped_expr,
            }
        }
        scope::Expression::Cast { open_paren: _, ty, expr } => {
            let expr = typeck_expression(sess, expr, Context::Default);
            let ty = typeck_ty(sess, ty.make_unqualified(), IsParameter::No);
            convert(sess, ty, expr, ConversionKind::Explicit)
        }
        scope::Expression::Subscript { lhs, rhs, close_bracket } => typeck_expression(
            sess,
            sess.alloc(scope::Expression::UnaryOp {
                operator: UnaryOp {
                    kind: UnaryOpKind::Deref,
                    // TODO: Is this cheating?
                    token: *close_bracket,
                },
                operand: sess.alloc(scope::Expression::BinOp {
                    lhs,
                    op: BinOp {
                        kind: BinOpKind::Add,
                        // TODO: Also cheating? (Also, this produces a weird “invalid operands to
                        // binary operator `]`” error message when the `Add` has a type error.)
                        token: *close_bracket,
                    },
                    rhs,
                }),
            }),
            context,
        ),
        scope::Expression::Generic {
            generic,
            selector,
            assocs,
            close_paren: _,
        } => {
            let selector = typeck_expression(sess, selector, Context::Default);
            let selector_ty = selector.ty.make_unqualified();
            let default = assocs
                .0
                .iter()
                .filter_map(|assoc| match assoc {
                    GenericAssociation::Ty { ty: _, expr: _ } => None,
                    GenericAssociation::Default { default, expr } =>
                        Some((default, typeck_expression(sess, expr, context))),
                })
                .at_most_one()
                .unwrap_or_else(|mut duplicate_defaults| {
                    let first = duplicate_defaults.next();
                    for (default, _) in duplicate_defaults {
                        sess.emit(Diagnostic::GenericWithDuplicateDefault {
                            at: *default,
                            previous_default: *first.unwrap().0,
                            generic: *generic,
                        })
                    }
                    first
                })
                .map(|(_default_token, expr)| expr);

            // TODO: this should use type compatibility, not exact equality

            let assocs = assocs
                .0
                .iter()
                .filter_map(|assoc| match assoc {
                    GenericAssociation::Ty { ty, expr } => {
                        let ty = typeck_ty(sess, *ty, IsParameter::No);
                        // TODO: `ty` shall not be a variably modified type.
                        if !(ty.ty.is_object() && ty.ty.is_complete()) {
                            sess.emit(Diagnostic::GenericWithInvalidType {
                                at: ty,
                                generic: *generic,
                            })
                        }
                        Some((ty, typeck_expression(sess, expr, context)))
                    }
                    GenericAssociation::Default { default: _, expr: _ } => None,
                })
                .into_grouping_map_by(|(ty, _expr)| *ty)
                .reduce(|first, _ty, duplicate| {
                    // intentionally ignored because we can continue translation with first
                    // duplicate
                    let () = sess.emit(Diagnostic::GenericWithDuplicateType {
                        at: duplicate.0,
                        previous: first.0,
                        generic: *generic,
                    });
                    first
                });

            assocs
                .get(&selector_ty)
                .map(|(_ty, expr)| *expr)
                .or(default)
                .unwrap_or_else(|| {
                    // TODO: should be `Type::Error`
                    TypedExpression {
                        ty: Type::int().unqualified(),
                        expr: sess.emit(Diagnostic::GenericWithoutMatch {
                            at: selector,
                            expr: *scoped_expr,
                        }),
                        from: scoped_expr,
                    }
                })
        }
        scope::Expression::Logical { lhs, op, rhs } => {
            let check_scalar = |operand: TypedExpression<'a>| {
                if operand.ty.ty.is_scalar() {
                    operand
                }
                else {
                    let kind = sess.alloc_str(&format!("logical {}", op.str()));
                    sess.emit(Diagnostic::ScalarExpected { at: operand, expr: *scoped_expr, kind })
                }
            };
            let lhs = check_scalar(typeck_expression(sess, lhs, Context::Default));
            let rhs = check_scalar(typeck_expression(sess, rhs, Context::Default));
            TypedExpression {
                ty: Type::int().unqualified(),
                expr: Expression::Logical {
                    lhs: sess.alloc(lhs),
                    op: *op,
                    rhs: sess.alloc(rhs),
                },
                from: scoped_expr,
            }
        }
        scope::Expression::Conditional { condition, question_mark, then, or_else } => {
            let condition = typeck_expression(sess, condition, Context::Default);
            let condition = match condition.ty.ty.is_scalar() {
                true => condition,
                false => sess.emit(Diagnostic::ScalarExpected {
                    at: condition,
                    expr: *scoped_expr,
                    kind: "ternary",
                }),
            };
            let then = typeck_expression(sess, then, Context::Default);
            let or_else = typeck_expression(sess, or_else, Context::Default);
            // TODO: some rules are unimplemented
            let result_ty = match (then.ty.ty, or_else.ty.ty) {
                (Type::Arithmetic(then_ty), Type::Arithmetic(or_else_ty)) => Type::Arithmetic(
                    perform_usual_arithmetic_conversions(then_ty, or_else_ty).into(),
                ),

                (Type::Void, Type::Void) => Type::Void,

                (Type::Pointer(_), _) if ptr::is_nullptr_constant(or_else) => then.ty.ty,
                (_, Type::Pointer(_)) if ptr::is_nullptr_constant(then) => or_else.ty.ty,

                (Type::Pointer(then_pointee), Type::Pointer(or_else_pointee))
                    if then_pointee.ty == or_else_pointee.ty
                        || then_pointee.ty == Type::Void
                        || or_else_pointee.ty == Type::Void =>
                    Type::Pointer(sess.alloc(QualifiedType {
                        qualifiers: then_pointee.qualifiers | or_else_pointee.qualifiers,
                        ty: match (then_pointee.ty, or_else_pointee.ty) {
                            (Type::Void, _) | (_, Type::Void) => Type::Void,
                            _ => then_pointee.ty,
                        },
                        // TODO: this should use the `loc` of one of `then.ty` or `or_else.ty`;
                        // if they’re equal, it doesn’t matter, otherwise it should be the `ty`’s
                        // `loc` that’s equal to `return_ty`
                        loc: HashEqIgnored(Loc::synthesised()),
                    })),

                (Type::Pointer(_), Type::Pointer(_)) => {
                    // TODO: use this error
                    let () = sess.emit(Diagnostic::ConditionalExprOperandTypesIncompatible {
                        at: *question_mark,
                        note: Some("(pointers are compatible if they point to compatible types)"),
                        then,
                        or_else,
                    });
                    then.ty.ty
                }

                (Type::Array(_), _) | (_, Type::Array(_)) => unreachable!(),

                (Type::Function(_), _) | (_, Type::Function(_)) => unreachable!(),

                (Type::Arithmetic(_), Type::Pointer(_) | Type::Void | Type::Nullptr)
                | (Type::Pointer(_), Type::Arithmetic(_) | Type::Void)
                | (Type::Void, _)
                | (Type::Nullptr, Type::Arithmetic(_) | Type::Void) => {
                    // TODO: use this error
                    let () = sess.emit(Diagnostic::ConditionalExprOperandTypesIncompatible {
                        at: *question_mark,
                        note: None,
                        then,
                        or_else,
                    });
                    then.ty.ty
                }

                (Type::Nullptr, ty @ (Type::Pointer(_) | Type::Nullptr))
                | (ty @ Type::Pointer(_), Type::Nullptr) => ty,

                (Type::Struct(Struct::Incomplete { name: _, id: _, kind: _ }), _)
                | (_, Type::Struct(Struct::Incomplete { name: _, id: _, kind: _ })) =>
                // TODO: this is used in error recovery, should this also emit an error?
                    then.ty.ty,

                (
                    Type::Struct(Struct::Complete(Complete {
                        name: _,
                        id: lhs_id,
                        kind: lhs_kind,
                        members: _,
                    })),
                    Type::Struct(Struct::Complete(Complete {
                        name: _,
                        id: rhs_id,
                        kind: rhs_kind,
                        members: _,
                    })),
                ) if lhs_id == rhs_id => {
                    assert_eq!(lhs_kind, rhs_kind);
                    then.ty.ty
                }

                (Type::Struct(Struct::Complete(_)), _)
                | (_, ty::Type::Struct(Struct::Complete(_))) => {
                    // TODO: use this error
                    let () = sess.emit(Diagnostic::ConditionalExprOperandTypesIncompatible {
                        at: *question_mark,
                        note: None,
                        then,
                        or_else,
                    });
                    then.ty.ty
                }
            };
            let result_ty = result_ty.unqualified();
            TypedExpression {
                ty: result_ty,
                expr: Expression::Conditional {
                    condition: sess.alloc(condition),
                    then: sess.alloc(convert_as_if_by_assignment(sess, result_ty, then)),
                    or_else: sess.alloc(convert_as_if_by_assignment(sess, result_ty, or_else)),
                },
                from: scoped_expr,
            }
        }
        scope::Expression::Comma { lhs, rhs } => {
            let lhs = typeck_expression(sess, lhs, Context::Default);
            let rhs = typeck_expression(sess, rhs, Context::Default);
            TypedExpression {
                ty: rhs.ty,
                expr: Expression::Combine {
                    first: sess.alloc(lhs),
                    second: sess.alloc(rhs),
                },
                from: scoped_expr,
            }
        }
        scope::Expression::Increment { operator, operand, fixity, reference } => {
            let kind = match operator.kind() {
                IncrementOpKind::Increment => BinOpKind::Add,
                IncrementOpKind::Decrement => BinOpKind::Subtract,
            };
            let op = BinOp { kind, token: operator.token() };
            let expr = match fixity {
                IncrementFixity::Prefix => scope::Expression::CompoundAssign {
                    target: operand,
                    target_temporary: *reference,
                    op,
                    value: sess.alloc(scope::Expression::Integer {
                        value: "1",
                        token: Token::synthesised(
                            TokenKind::Integer(Integer {
                                suffix: IntegerSuffix::None,
                                suffix_len: 0,
                                base: 10,
                                prefix_len: 0,
                            }),
                            operator.token().loc(),
                        ),
                    }),
                },
                IncrementFixity::Postfix { member, pointer, copy } =>
                    desugar_postfix_increment(sess, op, operand, reference, *member, pointer, copy),
            };
            typeck_expression(sess, sess.alloc(expr), Context::Default)
        }
        scope::Expression::MemberAccess { lhs, op, member: member_tok } => {
            let MemberAccessOp { kind, token } = *op;
            let lhs = match kind {
                MemberAccessOpKind::Dot => lhs,
                // TODO: this leads to a weird `loc` for `lhs`
                MemberAccessOpKind::Arrow => sess.alloc(scope::Expression::UnaryOp {
                    operator: UnaryOp { kind: UnaryOpKind::Deref, token },
                    operand: lhs,
                }),
            };
            let lhs = sess.alloc(typeck_expression(sess, lhs, Context::Default));
            lookup_member(sess, &lhs.ty, member_tok, || lhs.loc())
                .map_right(|member| TypedExpression {
                    ty: member.ty.merge_qualifiers(&lhs.ty),
                    expr: Expression::MemberAccess {
                        lhs,
                        member,
                        member_loc: member_tok.loc(),
                    },
                    from: scoped_expr,
                })
                .into_inner()
        }
        scope::Expression::BuiltinOffsetof {
            builtin_offsetof,
            ty,
            member_designator,
            close_paren: _,
        } => {
            let ty = typeck_ty(sess, *ty, IsParameter::No);
            let expr = match compute_offset(sess, &ty, member_designator) {
                Ok(value) => Expression::Integer {
                    value,
                    // TODO: this shows `__builtin_offsetof` as the `Integer` expr’s value in
                    // the typeck sexpr repr
                    token: *builtin_offsetof,
                },
                Err(expr) => *expr,
            };
            TypedExpression {
                ty: Type::size_t().unqualified(),
                expr,
                from: scoped_expr,
            }
        }
        scope::Expression::BuiltinName(name @ BuiltinName { kind, loc }) => {
            let ty = match kind {
                BuiltinNameKind::GpOffset => Type::size_t().as_const(),
                BuiltinNameKind::OverflowArgArea =>
                    Type::Pointer(const { &Type::Void.unqualified() }).as_const(),
                BuiltinNameKind::Func(func) => Type::Array(ArrayType {
                    ty: const { &Type::char().as_const() },
                    length: ArrayLength::Constant(u64::try_from(func.len()).unwrap() + 1),
                    loc: HashEqIgnored(*loc),
                })
                .unqualified(),
            };
            TypedExpression {
                ty,
                expr: Expression::BuiltinName(*name),
                from: scoped_expr,
            }
        }
        scope::Expression::CompoundLiteral { open_paren, decl } => {
            let decl = typeck_declaration(sess, decl);
            let expr = Expression::CompoundLiteral {
                open_paren: *open_paren,
                decl: sess.alloc(decl),
            };
            TypedExpression {
                ty: decl.reference.ty,
                expr,
                from: scoped_expr,
            }
        }
        scope::Expression::Enumerator(enumerator) => {
            let scope::Enumerator {
                name: _,
                loc,
                id: _,
                ty,
                state,
                index,
                value,
            } = enumerator;

            let (ty, Enumerator { value, .. }) = match state {
                scope::EnumeratorState::InEnumeratorList => {
                    let fixed_underlying = typeck_fixed_underlying_ty(sess, ty);
                    let implicit_value = || match value {
                        EnumeratorValue::Explicit(_) => unreachable!(),
                        EnumeratorValue::Implicit(enumerator) => {
                            let enumerator = scope::Expression::Enumerator(**enumerator);
                            let expr =
                                typeck_expression(sess, sess.alloc(enumerator), Context::Default);
                            Some((
                                expr.ty.ty,
                                constexpr::eval(&expr).into_integral().unwrap().succ(),
                            ))
                        }
                        EnumeratorValue::Zero => None,
                    };
                    let enumerator =
                        typeck_enumerator(sess, ty, fixed_underlying, enumerator, implicit_value);
                    (enumerator.ty, enumerator)
                }
                scope::EnumeratorState::EnumerationComplete => match ty {
                    Enum::Incomplete { .. } => unreachable!(),
                    Enum::Complete(complete) => {
                        let CompleteEnum { name: _, id: _, enumerators } =
                            typeck_complete_enum(sess, complete);
                        let HashEqIgnored(Enumerators { underlying_ty: _, member_ty, enumerators }) =
                            enumerators;
                        (*member_ty.0, enumerators[*index])
                    }
                },
            };
            let value = value.cast_unsigned();
            let token = Token::synthesised(TokenKind::Identifier, *loc);
            TypedExpression {
                ty: ty.unqualified(),
                expr: Expression::Integer { value, token },
                from: scoped_expr,
            }
        }
    };

    match context {
        Context::ArrayInitialisationByString if let Expression::String(_) = expr.expr => expr,
        Context::Default | Context::ArrayInitialisationByString => match expr.ty.ty {
            ty @ Type::Function(_) => TypedExpression {
                ty: Type::Pointer(sess.alloc(ty.unqualified())).unqualified(),
                expr: Expression::Addressof {
                    ampersand: Token::synthesised(TokenKind::And, expr.loc()),
                    operand: sess.alloc(expr),
                },
                from: expr.from,
            },
            ty @ Type::Array(array_type) => TypedExpression {
                ty: Type::Pointer(array_type.ty).unqualified(),
                expr: Expression::NoopTypeConversion(sess.alloc(TypedExpression {
                    ty: Type::Pointer(sess.alloc(ty.unqualified())).unqualified(),
                    expr: Expression::Addressof {
                        ampersand: Token::synthesised(TokenKind::And, expr.loc()),
                        operand: sess.alloc(expr),
                    },
                    from: expr.from,
                })),
                from: expr.from,
            },
            _ => expr,
        },
        Context::Sizeof | Context::Addressof | Context::Typeof => expr,
    }
}

fn typeck_typedef<'a>(sess: &Session<'a>, typedef: &scope::Typedef<'a>) -> Typedef<'a> {
    let scope::Typedef { ty, name, previously_declared_as } = *typedef;
    let ty = typeck_ty(sess, ty, IsParameter::No);
    if let Some(previously_declared_as) = previously_declared_as {
        let previous_ty = typeck_ty(sess, previously_declared_as, IsParameter::No);
        if ty != previous_ty {
            // this error is not fatal
            let () =
                sess.emit(Diagnostic::TypedefRedeclared { at: *typedef, previously_declared_as });
        }
        // TODO: when continuing after this error, `previous_ty` should be returned
    }
    Typedef { ty, name }
}

fn typeck_declaration_in_global_scope<'a>(
    sess: &Session<'a>,
    declaration: &scope::Declaration<'a>,
) -> ExternalDeclaration<'a> {
    let decl = typeck_declaration(sess, declaration);
    match decl.reference.ty.ty {
        Type::Function(_)
            if (matches!(
                declaration.reference.storage_duration,
                StorageDuration::Static(Some(Linkage::External)),
            ) || declaration.function_specifiers.inline.is_none())
                && let Some(previous_definition) = declaration.reference.previous_definition
                && let previous_definition =
                    typeck_reference(sess, *previous_definition, NeedsInitialiser::Yes)
                && let StorageDuration::Static(Linkage::Inline) =
                    previous_definition.storage_duration =>
            ExternalDeclaration::ProvideExternalDefinitionForInlineFunction(decl.reference.name()),
        _ => ExternalDeclaration::Declaration(decl),
    }
}

pub fn resolve_types<'a>(
    sess: &Session<'a>,
    translation_unit: scope::TranslationUnit<'a>,
) -> TranslationUnit<'a> {
    let scope::TranslationUnit { filename, decls } = translation_unit;
    TranslationUnit {
        filename,
        decls: sess.alloc_slice_collect(decls.iter().flat_map(|decl| gen {
            yield match decl {
                scope::ExternalDeclaration::FunctionDefinition(def) =>
                    ExternalDeclaration::FunctionDefinition(typeck_function_definition(sess, def)),
                scope::ExternalDeclaration::Declaration(Declarators {
                    ty,
                    unresolved_ty,
                    declarators,
                }) => {
                    if let ty::Type::Struct(Struct::Complete(complete)) = &ty.ty
                        && let ast::Type::Struct(ast::Struct::Complete { .. }) = unresolved_ty.ty
                    {
                        yield ExternalDeclaration::StructDecl(typeck_complete_struct(
                            sess, complete,
                        ))
                    }

                    if let ty::Type::Arithmetic(ty::Arithmetic::Enum(Enum::Complete(complete))) =
                        &ty.ty
                        && let ast::Type::Enum(ast::Enum::Complete { .. }) = unresolved_ty.ty
                    {
                        yield ExternalDeclaration::EnumDecl(typeck_complete_enum(sess, complete))
                    }

                    for decl in *declarators {
                        yield match decl {
                            Declarator::Typedef(typedef) =>
                                ExternalDeclaration::Typedef(typeck_typedef(sess, typedef)),
                            Declarator::Declaration(decl) =>
                                typeck_declaration_in_global_scope(sess, decl),
                            Declarator::Redeclared(redeclared) =>
                                typeck_redeclaration_error(sess, redeclared),
                            Declarator::Error(error) => ExternalDeclaration::from_error(*error),
                        }
                    }
                    return;
                }
                scope::ExternalDeclaration::StaticAssert(static_assert) =>
                    typeck_static_assert(sess, static_assert),
                scope::ExternalDeclaration::Error(error) => ExternalDeclaration::Error(*error),
            }
        })),
    }
}
