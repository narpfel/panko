use std::byte_str::ByteStr;
use std::fmt::Display;
use std::num::IntErrorKind;

use panko_lex::EncodingPrefix;
use panko_lex::Integer;
use panko_lex::IntegerSuffix;
use panko_lex::Loc;
use panko_lex::Token;
use panko_lex::TokenKind;
use panko_parser::IntegerLiteralDiagnostic;
use panko_parser::ast::Integral;
use panko_parser::ast::IntegralKind;
use panko_parser::ast::Session;
use panko_parser::ast::Signedness;
use panko_parser::char_literal::Char;
use panko_parser::char_literal::parse_char_literal;
use panko_parser::char_literal::parse_escape_sequences;

use super::ArrayLength;
use super::ArrayType;
use super::Expression;
use super::Type;
use super::TypedExpression;
use crate::fake_trait_impls::HashEqIgnored;
use crate::scope;
use crate::ty::Arithmetic;
use crate::typecheck::constexpr;

#[derive(Debug, Clone, Copy)]
pub(crate) struct StringLiteral<'a> {
    value: &'a ByteStr,
    loc: Loc<'a>,
}

impl<'a> StringLiteral<'a> {
    pub(crate) fn value(&self) -> &'a ByteStr {
        self.value
    }

    pub(super) fn len(&self) -> u64 {
        u64::try_from(self.value.len()).unwrap()
    }

    pub(super) fn loc(&self) -> Loc<'a> {
        self.loc
    }
}

fn char_from_escape_sequence<'a>(encoding_prefix: EncodingPrefix) -> impl Fn(u32) -> Char<'a> {
    move |value| {
        let escape_sequence_ty = Type::escape_sequence_ty(encoding_prefix);
        let codepoint = if escape_sequence_ty.can_represent(value) {
            match encoding_prefix {
                EncodingPrefix::None => i32::from(
                    u8::try_from(value)
                        .unwrap_or_else(|_| unreachable!())
                        .cast_signed(),
                )
                .cast_unsigned(),
                EncodingPrefix::Utf8
                | EncodingPrefix::Utf16
                | EncodingPrefix::Utf32
                | EncodingPrefix::Wchar => value,
            }
        }
        else {
            todo!(
                "error message: escape sequence value {value} out of range for type `{escape_sequence_ty}` of {encoding_prefix:?}-prefixed literal",
            );
        };
        Char::EscapeSequence(codepoint)
    }
}

pub(super) fn parse_char_literal_expr<'a>(
    sess: &Session<'a>,
    scoped_expr: &'a scope::Expression<'a>,
    char: &Token<'a>,
) -> TypedExpression<'a> {
    let TokenKind::CharConstant(encoding_prefix) = char.kind
    else {
        unreachable!()
    };
    let expr = parse_char_literal(
        sess,
        char,
        encoding_prefix,
        char_from_escape_sequence(encoding_prefix),
        |value| Expression::Integer { value, token: *char },
    );
    TypedExpression {
        ty: Type::char_constant_ty(encoding_prefix).unqualified(),
        expr,
        from: scoped_expr,
    }
}

pub(super) fn parse_string_literal<'a>(
    sess: &Session<'a>,
    tokens: &[Token<'a>],
) -> StringLiteral<'a> {
    let value = tokens
        .iter()
        .flat_map(|token| {
            parse_escape_sequences(
                token.slice()[1..token.slice().len() - 1].chars(),
                char_from_escape_sequence(EncodingPrefix::None),
            )
        })
        .chain(std::iter::once(Char::Codepoint('\0')))
        .flat_map(|c| c.encode_utf8());
    StringLiteral {
        value: ByteStr::new(sess.alloc_slice_collect(value)),
        loc: tokens
            .first()
            .unwrap()
            .loc()
            .until(tokens.last().unwrap().loc()),
    }
}

pub(super) fn typeck_string_literal<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    tokens: &[Token<'a>],
) -> TypedExpression<'a> {
    let string = parse_string_literal(sess, tokens);
    TypedExpression {
        ty: Type::Array(ArrayType {
            ty: const { &Type::char().unqualified() },
            length: ArrayLength::Constant(string.len()),
            loc: HashEqIgnored(string.loc()),
        })
        .unqualified(),
        expr: Expression::String(string),
        from: expr,
    }
}

pub(super) fn typeck_bool_literal<'a>(
    expr: &'a scope::Expression<'a>,
    token: &Token<'a>,
) -> TypedExpression<'a> {
    let value = match token.kind {
        TokenKind::False => 0,
        TokenKind::True => 1,
        _ => unreachable!(),
    };
    TypedExpression {
        ty: Type::bool().unqualified(),
        expr: Expression::Integer { value, token: *token },
        from: expr,
    }
}

pub(super) fn grow_to_fit<T>(
    signedness: Signedness,
    kind: IntegralKind,
    base: u32,
    value: T,
) -> Integral
where
    T: Copy + Display,
    i8: TryFrom<T>,
    i16: TryFrom<T>,
    i32: TryFrom<T>,
    i64: TryFrom<T>,
    u8: TryFrom<T>,
    u16: TryFrom<T>,
    u32: TryFrom<T>,
    u64: TryFrom<T>,
{
    const POSSIBLE_TYS: [Integral; 6] = [
        Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::Int,
        },
        Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::Int,
        },
        Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::Long,
        },
        Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::Long,
        },
        Integral {
            signedness: Signedness::Signed,
            kind: IntegralKind::LongLong,
        },
        Integral {
            signedness: Signedness::Unsigned,
            kind: IntegralKind::LongLong,
        },
    ];
    POSSIBLE_TYS
        .into_iter()
        .filter(|ty| {
            (base != 10 && signedness == Signedness::Signed) || ty.signedness == signedness
        })
        .filter(|ty| ty.kind >= kind)
        .find(|ty| ty.can_represent(value))
        .unwrap_or_else(|| todo!("emit error: integer constant cannot be represented: {value}"))
}

pub(super) fn typeck_integer_literal<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    token: &Token<'a>,
    int: Integer,
    value: &str,
) -> TypedExpression<'a> {
    let Integer { suffix, suffix_len, base, prefix_len } = int;
    let number = &value[prefix_len..value.len() - suffix_len];
    let number: String = number.chars().filter(|&c| c != '\'').collect();
    let (signedness, kind) = match suffix {
        IntegerSuffix::None => (Signedness::Signed, IntegralKind::Int),
        IntegerSuffix::Unsigned => (Signedness::Unsigned, IntegralKind::Int),
        IntegerSuffix::UnsignedLong => (Signedness::Unsigned, IntegralKind::Long),
        IntegerSuffix::UnsignedLongLong => (Signedness::Unsigned, IntegralKind::LongLong),
        IntegerSuffix::Long => (Signedness::Signed, IntegralKind::Long),
        IntegerSuffix::LongLong => (Signedness::Signed, IntegralKind::LongLong),
        IntegerSuffix::BitInt => todo!("unimplemented: `_BitInt`"),
        IntegerSuffix::UnsignedBitInt => todo!("unimplemented: `unsigned _BitInt`"),
        IntegerSuffix::Invalid => {
            // TODO: use the error
            let () = sess.emit(IntegerLiteralDiagnostic::InvalidSuffix { at: *token });
            (Signedness::Signed, IntegralKind::Int)
        }
    };
    match u64::from_str_radix(&number, base) {
        Ok(parsed_value) => {
            let integral_ty = grow_to_fit(signedness, kind, base, parsed_value);
            TypedExpression {
                ty: Type::Arithmetic(Arithmetic::Integral(integral_ty)).unqualified(),
                expr: Expression::Integer { value: parsed_value, token: *token },
                from: expr,
            }
        }
        Err(error) => match error.kind() {
            IntErrorKind::PosOverflow =>
                sess.emit(IntegerLiteralDiagnostic::TooLarge { at: *token }),
            _ => unreachable!(),
        },
    }
}

pub(super) fn enumeration_ty(value: constexpr::Integral) -> Integral {
    use constexpr::Integral::*;
    match value {
        Signed(value) if value < 0 => grow_to_fit(Signedness::Signed, IntegralKind::Int, 10, value),
        Signed(value) => grow_to_fit(Signedness::Unsigned, IntegralKind::Int, 10, value),
        Unsigned(value) => grow_to_fit(Signedness::Unsigned, IntegralKind::Int, 10, value),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::typecheck::constexpr::Integral::*;

    #[test]
    fn test_enumeration_ty_nonnegative() {
        assert_eq!(
            Type::UINT,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Unsigned(0)))),
        );
        assert_eq!(
            Type::UINT,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Unsigned(1)))),
        );
        assert_eq!(
            Type::UINT,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Unsigned(
                u32::MAX.into(),
            )))),
        );
        assert_eq!(
            Type::UINT,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Signed(1)))),
        );
        assert_eq!(
            Type::ULONG,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Signed(0x1_0000_0000)))),
        );
        assert_eq!(
            Type::ULONG,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Unsigned(
                0x1_0000_0000,
            )))),
        );
    }

    #[test]
    fn test_enumeration_ty_negative() {
        assert_eq!(
            Type::INT,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Signed(-1)))),
        );
        assert_eq!(
            Type::LONG,
            Type::Arithmetic(Arithmetic::Integral(enumeration_ty(Signed(-0x1_0000_0000)))),
        );
    }
}
