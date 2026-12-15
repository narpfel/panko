use std::borrow::Cow;
use std::fmt;
use std::hash::Hash;
use std::hash::Hasher;

use itertools::Itertools as _;
use panko_lex::Bump;
use panko_lex::EncodingPrefix;
use panko_lex::Loc;
use panko_lex::Token;
use panko_parser::NO_VALUE;
use panko_parser::StructKind;
use panko_parser::ast::Integral;
use panko_parser::ast::IntegralKind;
use panko_parser::ast::Qualifiers;
use panko_parser::ast::Signedness;
use panko_parser::sexpr_builder::AsSExpr;
use panko_parser::sexpr_builder::SExpr;
use yansi::Paint as _;

use crate::fake_trait_impls::HashEqIgnored;
use crate::fake_trait_impls::NoHashEq;
use crate::scope;
use crate::scope::Id;
use crate::typecheck;
use crate::typecheck::ArrayLength;
use crate::typecheck::Enumerators;
use crate::typecheck::Typeck;

pub(crate) mod subobjects;

pub trait StepDependent = Copy + Eq + Hash + fmt::Debug + AsSExpr;

pub trait Step {
    type TypeofExpr<'a>: StepDependent;
    type ArrayLength<'a>: StepDependent;
    type Member<'a>: StepDependent;
    type Enumerators<'a>: StepDependent + NeverIffNever;
}

#[derive(Debug, Clone, Copy)]
pub struct ParameterDeclaration<'a, T: Step> {
    pub loc: Loc<'a>,
    pub ty: QualifiedType<'a, T>,
    pub name: Option<Token<'a>>,
}

impl<'a, T: Step> ParameterDeclaration<'a, T> {
    pub(crate) fn loc(&self) -> Loc<'a> {
        self.loc
    }

    pub(crate) fn slice(&self) -> Cow<'a, str> {
        self.name
            .map(|name| Cow::Borrowed(name.slice()))
            .unwrap_or_else(|| Cow::Owned(format!("<unnamed parameter of type `{}`>", self.ty)))
    }
}

impl<T: Step> PartialEq for ParameterDeclaration<'_, T>
where
    T: PartialEq,
{
    fn eq(&self, other: &Self) -> bool {
        self.ty.ty == other.ty.ty
    }
}

impl<T: Step> Eq for ParameterDeclaration<'_, T> where T: Eq {}

impl<T: Step> Hash for ParameterDeclaration<'_, T>
where
    T: Hash,
{
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.ty.ty.hash(state)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ArrayType<'a, T: Step> {
    pub ty: &'a QualifiedType<'a, T>,
    pub length: T::ArrayLength<'a>,
    pub loc: HashEqIgnored<Loc<'a>>,
}

impl<'a, T: Step> ArrayType<'a, T> {
    pub(crate) fn loc(&self) -> Loc<'a> {
        self.loc.0
    }
}

impl<T: Step> fmt::Display for ArrayType<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { ty, length, loc: _ } = self;
        write!(f, "array<{ty}; {length}>", length = length.as_sexpr())
    }
}

impl<T: Step> AsSExpr for ArrayType<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::display(self)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FunctionType<'a, T: Step> {
    pub params: &'a [ParameterDeclaration<'a, T>],
    pub return_type: &'a QualifiedType<'a, T>,
    pub is_varargs: bool,
}

impl<T: Step> fmt::Display for FunctionType<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { params, return_type, is_varargs } = *self;
        let maybe_ellipsis = match (is_varargs, params.is_empty()) {
            (true, true) => "...",
            (true, false) => ", ...",
            _ => "",
        };
        write!(
            f,
            "fn({}{}) -> {}",
            params.iter().format_with(", ", |param, f| f(&format_args!(
                "{}: {}",
                param.name.map_or(NO_VALUE, |name| name.slice()),
                // TODO: this shows qualifiers from array brackets even though they’re not part of
                // the function’s type
                param.ty.ty,
            ))),
            maybe_ellipsis,
            return_type,
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Complete<'a, T: Step> {
    pub name: Option<&'a str>,
    pub id: Id,
    pub kind: StructKind,
    pub members: &'a [T::Member<'a>],
}

impl<T: Step> AsSExpr for Complete<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let Self { name, id, kind, members } = self;
        kind.as_sexpr()
            .inline_string(format!("{name}~{id}", name = name.as_sexpr(), id = id.0))
            .lines_explicit_empty(*members)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Struct<'a, T: Step> {
    Incomplete {
        name: &'a str,
        id: Id,
        kind: StructKind,
    },
    Complete(Complete<'a, T>),
}

impl<T: Step> Struct<'_, T> {
    pub(crate) fn id(&self) -> Id {
        match self {
            Self::Incomplete { name: _, id, kind: _ }
            | Self::Complete(Complete { name: _, id, kind: _, members: _ }) => *id,
        }
    }

    pub(crate) fn kind(&self) -> StructKind {
        match self {
            Self::Incomplete { name: _, id: _, kind }
            | Self::Complete(Complete { name: _, id: _, kind, members: _ }) => *kind,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CompleteEnum<'a, T: Step> {
    pub name: Option<&'a str>,
    pub id: Id,
    pub enumerators: T::Enumerators<'a>,
}

impl<T: Step> AsSExpr for CompleteEnum<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let Self { name, id, enumerators } = self;
        SExpr::new("enum")
            .inline_string(format!("{name}~{id}", name = name.as_sexpr(), id = id.0))
            .inherit(enumerators)
    }
}

impl<'a, T: Step> From<Enum<'a, T>> for Type<'a, T> {
    fn from(r#enum: Enum<'a, T>) -> Self {
        Self::Arithmetic(Arithmetic::Enum(r#enum))
    }
}

impl<'a, T: Step> From<CompleteEnum<'a, T>> for Type<'a, T> {
    fn from(complete: CompleteEnum<'a, T>) -> Self {
        Self::Arithmetic(Arithmetic::Enum(Enum::Complete(complete)))
    }
}

pub trait NeverIffNever {
    type Type: Copy + Eq + Hash + fmt::Debug;
}

impl NeverIffNever for ! {
    type Type = !;
}

impl NeverIffNever for NoHashEq<scope::Enumerators<'_>> {
    type Type = ();
}

impl<T: Step> NeverIffNever for HashEqIgnored<Enumerators<'_, T>> {
    type Type = ();
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Enum<'a, T: Step> {
    Incomplete {
        name: Option<&'a str>,
        id: Id,
        enable: <T::Enumerators<'a> as NeverIffNever>::Type,
    },
    Complete(CompleteEnum<'a, T>),
}

impl<'a, T: Step> Enum<'a, T> {
    pub(crate) fn name(&self) -> Option<&'a str> {
        let (Self::Incomplete { name, .. } | Self::Complete(CompleteEnum { name, .. })) = self;
        *name
    }

    pub(crate) fn id(&self) -> Id {
        match self {
            Self::Incomplete { name: _, id, enable: _ }
            | Self::Complete(CompleteEnum { name: _, id, enumerators: _ }) => *id,
        }
    }
}

impl<T: Step> AsSExpr for Enum<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let s = match self {
            Enum::Incomplete { name, id, enable: _ } =>
                format!("enum {name}~{id}", name = name.as_sexpr(), id = id.0),
            // TODO: include the underlying type if it is fixed
            Enum::Complete(CompleteEnum { name, id, enumerators: _ }) =>
                format!("enum {}~{} complete", name.as_sexpr(), id.0),
        };
        SExpr::string(s)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Arithmetic<'a, T: Step> {
    Integral(Integral),
    Enum(Enum<'a, T>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Type<'a, T: Step> {
    Arithmetic(Arithmetic<'a, T>),
    Pointer(&'a QualifiedType<'a, T>),
    Array(ArrayType<'a, T>),
    Function(FunctionType<'a, T>),
    Void,
    Typeof {
        expr: T::TypeofExpr<'a>,
        unqual: bool,
        allow_bitfields: bool,
    },
    Nullptr,
    Struct(Struct<'a, T>),
    // TODO
}

// `Type` is generic, so matching on `Type::BOOL` is not possible in all contexts. This macro
// avoids duplicating the definition between `Type::bool` and `Type::is_bool`.
macro_rules! bool_type {
    () => {
        Type::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::Bool,
        }))
    };
}

impl<'a, T: Step> Type<'a, T> {
    pub(crate) const BOOL: Self = Self::bool();
    pub(crate) const INT: Self = Self::int();
    pub(crate) const LLONG: Self = Self::llong();
    pub(crate) const LONG: Self = Self::long();
    pub(crate) const UINT: Self = Self::uint();
    pub(crate) const ULLONG: Self = Self::ullong();
    pub(crate) const ULONG: Self = Self::ulong();

    pub(crate) const fn bool() -> Self {
        bool_type!()
    }

    pub const fn char() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::PlainChar,
        }))
    }

    pub const fn uchar() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::Char,
        }))
    }

    pub const fn schar() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::Char,
        }))
    }

    pub const fn ushort() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::Short,
        }))
    }

    pub const fn uint() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::Int,
        }))
    }

    pub const fn int() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::Int,
        }))
    }

    pub fn ptrdiff_t() -> Self {
        // TODO: this is platform dependent
        Self::long()
    }

    pub const fn size_t() -> Self {
        // TODO: this is platform dependent
        Self::ulong()
    }

    const fn long() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::Long,
        }))
    }

    const fn ulong() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::Long,
        }))
    }

    const fn llong() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::LongLong,
        }))
    }

    const fn ullong() -> Self {
        Self::Arithmetic(Arithmetic::Integral(Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::LongLong,
        }))
    }

    pub(crate) const fn char_constant_ty(encoding_prefix: EncodingPrefix) -> Self {
        match encoding_prefix {
            EncodingPrefix::None => Self::int(),
            EncodingPrefix::Utf8 => Self::char8_t(),
            EncodingPrefix::Utf16 => Self::char16_t(),
            EncodingPrefix::Utf32 => Self::char32_t(),
            EncodingPrefix::Wchar => Self::wchar_t(),
        }
    }

    pub(crate) fn escape_sequence_ty(encoding_prefix: EncodingPrefix) -> Self {
        match encoding_prefix {
            EncodingPrefix::None => Type::uchar(),
            EncodingPrefix::Utf8 => Type::char8_t(),
            EncodingPrefix::Utf16 => Type::char16_t(),
            EncodingPrefix::Utf32 => Type::char32_t(),
            EncodingPrefix::Wchar => Type::wchar_t().make_unsigned(),
        }
    }

    pub(crate) const fn char8_t() -> Self {
        Self::uchar()
    }

    pub(crate) const fn char16_t() -> Self {
        Self::ushort()
    }

    pub(crate) const fn char32_t() -> Self {
        Self::uint()
    }

    pub(crate) const fn wchar_t() -> Self {
        Self::int()
    }

    // TODO: this ICE’s for `typeof`, but is only called in `Self::escape_sequence_ty`
    pub(crate) const fn make_unsigned(&self) -> Self {
        match self {
            Self::Arithmetic(Arithmetic::Integral(Integral { signedness: _, kind })) =>
                Self::Arithmetic(Arithmetic::Integral(Integral {
                    signedness: Signedness::Unsigned,
                    kind: *kind,
                })),
            _ => panic!("cannot make self unsigned (not an integral type)"),
        }
    }

    pub const fn unqualified(&self) -> QualifiedType<'a, T>
    where
        T: Copy,
    {
        QualifiedType {
            qualifiers: Qualifiers::none(),
            ty: *self,
            loc: HashEqIgnored(Loc::synthesised()),
        }
    }

    pub(crate) const fn as_const(&self) -> QualifiedType<'a, T>
    where
        T: Copy,
    {
        QualifiedType {
            qualifiers: Qualifiers { is_const: true, is_volatile: false },
            ..self.unqualified()
        }
    }

    // TODO: this is a temporary hack until the `Report` derive macro handles stringification
    // better
    pub fn slice(&self) -> String {
        self.to_string()
    }
}

impl<'a, S> Type<'a, S>
where
    S: Step<TypeofExpr<'a> = !>,
{
    fn is_bool(&self) -> bool {
        matches!(self, bool_type!())
    }
}

impl<'a, S, E> Type<'a, S>
where
    S: Step<
            TypeofExpr<'a> = !,
            ArrayLength<'a> = ArrayLength<E>,
            Member<'a> = typecheck::Member<'a, S>,
            Enumerators<'a> = HashEqIgnored<Enumerators<'a, S>>,
        >,
{
    pub fn is_object(&self) -> bool {
        !self.is_function()
    }

    pub(crate) fn is_function(&self) -> bool {
        matches!(self, Type::Function(_))
    }

    pub(crate) fn is_scalar(&self) -> bool {
        matches!(self, Type::Arithmetic(_) | Type::Pointer(_) | Type::Nullptr)
    }

    pub fn is_array(&self) -> bool {
        matches!(self, Type::Array(_))
    }

    pub fn size(&self) -> u64 {
        match self {
            Type::Arithmetic(arithmetic) => arithmetic.resolve_enums().size(),
            Type::Pointer(_) => Self::size_t().size(),
            Type::Array(ArrayType { ty, length, loc: _ }) => {
                let elem_size = ty.ty.size();
                let length = match length {
                    ArrayLength::Constant(length) => *length,
                    ArrayLength::Variable(_) => todo!("`sizeof` of variable length array"),
                    ArrayLength::Unknown => unreachable!(
                        "arrays without a length are incomplete types and don’t have a size"
                    ),
                };
                elem_size
                    .checked_mul(length)
                    .unwrap_or_else(|| todo!("type is too large"))
            }
            Type::Function(_) => unreachable!("functions are not objects and don’t have a size"),
            Type::Void => unreachable!("void is not an object and doesn’t have a size"),
            Type::Typeof { expr, unqual: _, allow_bitfields: _ } => match *expr {},
            Type::Nullptr => Self::size_t().size(),
            Type::Struct(Struct::Incomplete { name: _, id: _, kind: _ }) =>
                unreachable!("incomplete"),
            Type::Struct(Struct::Complete(Complete { name: _, id: _, kind, members })) => {
                let member = match kind {
                    StructKind::Struct => members.last(),
                    StructKind::Union => members.iter().max_by_key(|member| member.ty.ty.size()),
                };
                let member = member.unwrap_or_else(|| panic!("empty {kind}s are not allowed"));
                (member.offset + member.ty.ty.size()).next_multiple_of(self.align())
            }
        }
    }

    pub fn align(&self) -> u64 {
        match self {
            Type::Arithmetic(arithmetic) => arithmetic.resolve_enums().size(),
            Type::Pointer(_) => Self::size_t().align(),
            Type::Array(array_type) => array_type.ty.ty.align(),
            Type::Function(_) =>
                unreachable!("functions are not objects and don’t have an alignment"),
            Type::Void => unreachable!("void is not an object and doesn’t have an alignment"),
            Type::Typeof { expr, unqual: _, allow_bitfields: _ } => match *expr {},
            Type::Nullptr => Self::size_t().align(),
            Type::Struct(Struct::Incomplete { name: _, id: _, kind: _ }) =>
                unreachable!("incomplete"),
            Type::Struct(Struct::Complete(Complete { name: _, id: _, kind, members })) => members
                .iter()
                .map(|member| member.ty.ty.align())
                .max()
                .unwrap_or_else(|| panic!("empty {kind}s are not allowed")),
        }
    }

    pub(crate) fn is_slot_compatible<'b, S2, E2>(&self, ty: &Type<'b, S2>) -> bool
    where
        S2: Step<
                TypeofExpr<'b> = !,
                ArrayLength<'b> = ArrayLength<E2>,
                Member<'b> = typecheck::Member<'b, S2>,
                Enumerators<'b> = HashEqIgnored<Enumerators<'b, S2>>,
            >,
    {
        // TODO: This is more restrictive than necessary.
        self.size() == ty.size() && self.align() == ty.align()
    }

    pub(crate) fn is_complete(&self) -> bool {
        match self {
            Type::Arithmetic(Arithmetic::Integral(_) | Arithmetic::Enum(Enum::Complete(_)))
            | Type::Pointer(_)
            | Type::Function(_) => true,
            Type::Array(ArrayType { ty, length, loc: _ }) =>
                length.is_known() && ty.ty.is_complete(),
            Type::Void => false,
            Type::Typeof { expr, unqual: _, allow_bitfields: _ } => match *expr {},
            Type::Nullptr => true,
            Type::Struct(Struct::Incomplete { name: _, id: _, kind: _ }) => false,
            Type::Struct(Struct::Complete(_)) => true,
            Type::Arithmetic(Arithmetic::Enum(Enum::Incomplete { .. })) => false,
        }
    }

    pub(crate) fn can_represent<T>(&self, value: T) -> bool
    where
        i8: TryFrom<T>,
        i16: TryFrom<T>,
        i32: TryFrom<T>,
        i64: TryFrom<T>,
        u8: TryFrom<T>,
        u16: TryFrom<T>,
        u32: TryFrom<T>,
        u64: TryFrom<T>,
    {
        match self {
            Self::Arithmetic(arithmetic) => {
                let Arithmetic::Integral(integral) = arithmetic.resolve_enums();
                integral.can_represent(value)
            }
            _ => false,
        }
    }

    pub fn eightbyte_size(&self) -> u64 {
        self.size().div_ceil(8)
    }

    pub fn try_classify(&self) -> Option<Class> {
        match self {
            Self::Arithmetic(Arithmetic::Integral(_) | Arithmetic::Enum(Enum::Complete(_))) =>
                Some(Class::Integer),
            Self::Arithmetic(Arithmetic::Enum(Enum::Incomplete { .. })) => None,
            Self::Pointer(_) => Some(Class::Integer),
            Self::Array(_) => None,
            Self::Function(_) => None,
            Self::Void => None,
            Self::Typeof { expr, unqual: _, allow_bitfields: _ } => match *expr {},
            Self::Nullptr => Some(Class::Integer),
            Self::Struct(Struct::Incomplete { .. }) => None,
            ty @ Self::Struct(Struct::Complete(_)) => match ty.eightbyte_size() {
                0 => unreachable!("structs are nonempty"),
                1 => Some(Class::Integer),
                2 => Some(Class::Pair(PairKind::Integer)),
                3.. => Some(Class::Memory),
            },
        }
    }

    pub fn classify(&self) -> Class {
        self.try_classify().unwrap()
    }

    pub(crate) fn is_valid_for_bitfield(&self) -> bool {
        match self {
            Self::Arithmetic(arithmetic) =>
                matches!(arithmetic.resolve_enums(), Arithmetic::Integral(_)),
            _ => false,
        }
    }

    pub(crate) fn max_bitfield_size(&self) -> u64 {
        match self {
            Self::Arithmetic(arithmetic)
                if Type::Arithmetic(arithmetic.resolve_enums()).is_bool() =>
                1,
            _ => self.size() * 8,
        }
    }
}

impl<T: Step> fmt::Display for Type<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Type::Arithmetic(Arithmetic::Integral(integral)) => write!(f, "{integral}"),
            Type::Arithmetic(Arithmetic::Enum(r#enum)) => write!(f, "{}", r#enum.as_sexpr()),
            Type::Pointer(pointee) => write!(f, "ptr<{pointee}>"),
            Type::Array(array) => write!(f, "{array}"),
            Type::Function(function) => write!(f, "{function}"),
            Type::Void => write!(f, "void"),
            Type::Typeof { expr, unqual, allow_bitfields: _ } => write!(
                f,
                "typeof{}({})",
                if *unqual { "_unqual" } else { "" },
                expr.as_sexpr(),
            ),
            Type::Nullptr => write!(f, "nullptr_t"),
            Type::Struct(Struct::Incomplete { name, id, kind }) =>
                write!(f, "{kind} {name}~{id}", id = id.0),
            Type::Struct(Struct::Complete(Complete { name, id, kind, members: _ })) =>
                write!(f, "{kind} {}~{} complete", name.as_sexpr(), id.0),
        }
    }
}

impl<T: Step> AsSExpr for Type<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::display(&self.italic())
    }
}

// TODO: arrays can‘t be qualified and should propagate their qualifiers to their element type
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct QualifiedType<'a, T: Step> {
    pub(crate) qualifiers: Qualifiers,
    pub ty: Type<'a, T>,
    pub(crate) loc: HashEqIgnored<Loc<'a>>,
}

impl<'a, T: Step> QualifiedType<'a, T> {
    pub fn make_unqualified(&self) -> Self
    where
        T: Copy,
    {
        QualifiedType {
            qualifiers: Qualifiers::none(),
            ty: self.ty,
            loc: self.loc,
        }
    }

    // TODO: this is a temporary hack until the `Report` derive macro handles stringification
    // better
    pub(crate) fn slice(&self) -> String {
        self.to_string()
    }

    pub fn loc(&self) -> Loc<'a> {
        self.loc.0
    }

    pub(crate) fn merge_qualifiers(&self, other: &Self) -> Self
    where
        T: Copy,
    {
        let Self { qualifiers, ty, loc } = *self;
        let Self {
            qualifiers: other_qualifiers,
            ty: _,
            loc: _,
        } = other;
        Self {
            qualifiers: qualifiers | *other_qualifiers,
            ty,
            loc,
        }
    }

    pub(crate) fn with_merged_qualifiers(self, other_qualifiers: Qualifiers) -> Self {
        let Self { qualifiers, ty, loc } = self;
        let qualifiers = qualifiers | other_qualifiers;
        Self { qualifiers, ty, loc }
    }
}

impl<'a> QualifiedType<'a, Typeck> {
    pub(crate) fn composite_ty(&self, bump: &'a Bump, other: &Self) -> Option<Self> {
        let Self { qualifiers, ty, loc } = self;
        let Self {
            qualifiers: other_qualifiers,
            ty: other_ty,
            loc: _,
        } = other;

        if qualifiers != other_qualifiers {
            return None;
        }

        let ty = match (ty, other_ty) {
            (
                Type::Array(ArrayType { ty, length, loc }),
                Type::Array(ArrayType {
                    ty: other_ty,
                    length: other_length,
                    loc: _,
                }),
            ) => {
                let ty = bump.alloc(ty.composite_ty(bump, other_ty)?);
                let length = match (length, other_length) {
                    (ArrayLength::Constant(length), ArrayLength::Constant(other_length))
                        if length != other_length =>
                        return None,
                    (ArrayLength::Constant(length), _) | (_, ArrayLength::Constant(length)) =>
                        ArrayLength::Constant(*length),
                    (ArrayLength::Variable(length), _) | (_, ArrayLength::Variable(length)) =>
                        ArrayLength::Variable(*length),
                    (ArrayLength::Unknown, ArrayLength::Unknown) => ArrayLength::Unknown,
                };
                Type::Array(ArrayType { ty, length, loc: *loc })
            }
            _ if ty == other_ty => *ty,
            _ => return None,
        };

        Some(Self { qualifiers: *qualifiers, ty, loc: *loc })
    }

    pub(crate) fn is_modifiable(&self) -> bool {
        let Self { qualifiers, ty, loc: _ } = self;
        let aggregate_members_are_modifiable = || match ty {
            Type::Typeof { expr, unqual: _, allow_bitfields: _ } => match *expr {},
            Type::Arithmetic(_)
            | Type::Pointer(_)
            | Type::Array(_)
            | Type::Function(_)
            | Type::Void
            | Type::Nullptr
            | Type::Struct(Struct::Incomplete { .. }) => true,
            Type::Struct(Struct::Complete(Complete { name: _, id: _, kind: _, members })) =>
                members.iter().all(|member| member.ty.is_modifiable()),
        };
        !qualifiers.is_const && aggregate_members_are_modifiable()
    }
}

impl<T: Step> fmt::Display for QualifiedType<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { qualifiers, ty, loc: _ } = self;
        let Qualifiers { is_const, is_volatile } = *qualifiers;
        ty.fmt(f)?;
        if is_const {
            write!(f, " const")?;
        }
        if is_volatile {
            write!(f, " volatile")?;
        }
        Ok(())
    }
}

impl<T: Step> AsSExpr for QualifiedType<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::display(&self.italic())
    }
}

#[derive(Debug, Clone, Copy)]
pub enum PairKind {
    Integer,
    // TODO:
    // Sse,
}

#[derive(Debug, Clone, Copy)]
pub enum Class {
    Integer,
    Memory,
    Pair(PairKind),
}
