use std::assert_matches;

use panko_lex::Token;
use panko_parser::BinOp;
use panko_parser::Comparison;
use panko_parser::ast::Qualifiers;
use panko_parser::ast::Session;

use super::Expression;
use super::QualifiedType;
use super::Type;
use super::TypedExpression;
use super::convert_as_if_by_assignment;
use crate::scope;
use crate::ty::Arithmetic;
use crate::typecheck::constexpr;
use crate::typecheck::constexpr::Pointer;
use crate::typecheck::diagnostics::Diagnostic;

#[derive(Debug, Clone, Copy)]
pub enum PtrAddOrder {
    PtrFirst,
    IntegralFirst,
}

impl PtrAddOrder {
    pub fn select<T>(self, pointer: T, integral: T) -> (T, T) {
        match self {
            Self::PtrFirst => (pointer, integral),
            Self::IntegralFirst => (integral, pointer),
        }
    }
}

pub(super) fn typeck_ptradd<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    op: &BinOp<'a>,
    pointer: TypedExpression<'a>,
    pointee_ty: &QualifiedType<'a>,
    integral: TypedExpression<'a>,
    order: PtrAddOrder,
) -> TypedExpression<'a> {
    assert_matches!(pointer.ty.ty, Type::Pointer(_));
    assert_matches!(
        integral.ty.ty,
        Type::Arithmetic(arithmetic)
        if matches!(arithmetic.resolve_enums(), Arithmetic::Integral(_)),
    );
    if pointee_ty.ty.is_complete() {
        let integral = convert_as_if_by_assignment(sess, Type::ptrdiff_t().unqualified(), integral);
        TypedExpression {
            ty: pointer.ty.make_unqualified(),
            expr: Expression::PtrAdd {
                pointer: sess.alloc(pointer),
                integral: sess.alloc(integral),
                pointee_size: pointee_ty.ty.size(),
                order,
            },
            from: expr,
        }
    }
    else {
        let (lhs, rhs) = order.select(pointer, integral);
        sess.emit(Diagnostic::PointerArithmeticWithIncompletePointee {
            at: *op,
            pointee_ty: *pointee_ty,
            lhs,
            rhs,
        })
    }
}

pub(super) fn typeck_ptrsub<'a>(
    sess: &Session<'a>,
    expr: &'a scope::Expression<'a>,
    op: &BinOp<'a>,
    pointer: TypedExpression<'a>,
    pointee_ty: &QualifiedType<'a>,
    integral: TypedExpression<'a>,
) -> TypedExpression<'a> {
    assert_matches!(pointer.ty.ty, Type::Pointer(_));
    assert_matches!(
        integral.ty.ty,
        Type::Arithmetic(arithmetic)
        if matches!(arithmetic.resolve_enums(), Arithmetic::Integral(_)),
    );
    if pointee_ty.ty.is_complete() {
        let integral = convert_as_if_by_assignment(sess, Type::ptrdiff_t().unqualified(), integral);
        TypedExpression {
            ty: pointer.ty.make_unqualified(),
            expr: Expression::PtrSub {
                pointer: sess.alloc(pointer),
                integral: sess.alloc(integral),
                pointee_size: pointee_ty.ty.size(),
            },
            from: expr,
        }
    }
    else {
        sess.emit(Diagnostic::PointerArithmeticWithIncompletePointee {
            at: *op,
            pointee_ty: *pointee_ty,
            lhs: pointer,
            rhs: integral,
        })
    }
}

pub(super) fn typeck_equality<'a>(
    sess: &Session<'a>,
    scoped_expr: &'a scope::Expression<'a>,
    lhs: TypedExpression<'a>,
    op: &BinOp<'a>,
    rhs: TypedExpression<'a>,
    kind: Comparison,
) -> Option<TypedExpression<'a>> {
    let ptrcmp = |lhs, rhs| Expression::PtrCmp {
        lhs: sess.alloc(lhs),
        kind,
        rhs: sess.alloc(rhs),
    };
    let expr = match (lhs.ty.ty, rhs.ty.ty) {
        (Type::Nullptr | Type::Pointer(_), _) if is_nullptr_constant(rhs) => {
            let rhs = convert_as_if_by_assignment(sess, Type::Nullptr.unqualified(), rhs);
            ptrcmp(lhs, rhs)
        }
        (_, Type::Nullptr | Type::Pointer(_)) if is_nullptr_constant(lhs) => {
            let lhs = convert_as_if_by_assignment(sess, Type::Nullptr.unqualified(), lhs);
            ptrcmp(lhs, rhs)
        }
        (Type::Nullptr, Type::Nullptr | Type::Pointer(_)) | (Type::Pointer(_), Type::Nullptr) => {
            // TODO: this will generate `PtrCmp` operations with different parameter types, maybe
            // insert some `NoopTypeConversion`s?
            ptrcmp(lhs, rhs)
        }
        (Type::Pointer(lhs_pointee_ty), Type::Pointer(rhs_pointee_ty)) => {
            // TODO: should check for type compatibility, not exact equality
            match (lhs_pointee_ty.ty == rhs_pointee_ty.ty)
                || (lhs_pointee_ty.ty.is_object() && rhs_pointee_ty.ty == Type::Void)
                || (lhs_pointee_ty.ty == Type::Void && rhs_pointee_ty.ty.is_object())
            {
                // TODO: this will generate `PtrCmp` operations with different parameter types,
                // maybe insert some `NoopTypeConversion`s?
                true => ptrcmp(lhs, rhs),
                false =>
                    sess.emit(Diagnostic::IncompatibleTypesInPtrCmp { at: op.token, lhs, rhs }),
            }
        }
        _ => return None,
    };
    Some(TypedExpression {
        ty: Type::int().unqualified(),
        expr,
        from: scoped_expr,
    })
}

#[expect(clippy::too_many_arguments)]
pub(super) fn typeck_relational<'a>(
    sess: &Session<'a>,
    scoped_expr: &'a scope::Expression<'a>,
    lhs: TypedExpression<'a>,
    lhs_pointee_ty: &QualifiedType<'a>,
    kind: Comparison,
    op_token: &Token<'a>,
    rhs: TypedExpression<'a>,
    rhs_pointee_ty: &QualifiedType<'a>,
) -> TypedExpression<'a> {
    // TODO: should check for type compatibility, not exact equality
    let expr = match lhs.ty.ty == rhs.ty.ty {
        true => match lhs_pointee_ty.ty.is_object() && rhs_pointee_ty.ty.is_object() {
            true => Expression::PtrCmp {
                lhs: sess.alloc(lhs),
                kind,
                rhs: sess.alloc(rhs),
            },
            false => sess.emit(Diagnostic::RelationalPtrCmpWithPointerToNonObject {
                lhs,
                at: *op_token,
                rhs,
            }),
        },
        false => sess.emit(Diagnostic::IncompatibleTypesInPtrCmp { at: *op_token, lhs, rhs }),
    };
    TypedExpression {
        ty: Type::int().unqualified(),
        expr,
        from: scoped_expr,
    }
}

pub(super) fn typeck_ptrdiff<'a>(
    sess: &Session<'a>,
    scoped_expr: &'a scope::Expression<'a>,
    op: &BinOp<'a>,
    lhs: TypedExpression<'a>,
    lhs_pointee_ty: &QualifiedType<'a>,
    rhs: TypedExpression<'a>,
    rhs_pointee_ty: &QualifiedType<'a>,
) -> TypedExpression<'a> {
    // TODO: should be able to emit multiple errors, i. e. when the pointee types are both
    // different and incomplete
    let expr = match () {
        // TODO: should check for type compatibility, not exact equality
        () if lhs_pointee_ty.ty != rhs_pointee_ty.ty =>
            sess.emit(Diagnostic::PtrDiffIncompatiblePointeeTypes { at: op.token, lhs, rhs }),
        () if lhs_pointee_ty.ty.is_complete() && rhs_pointee_ty.ty.is_complete() =>
            Expression::PtrDiff {
                lhs: sess.alloc(lhs),
                rhs: sess.alloc(rhs),
                pointee_size: lhs_pointee_ty.ty.size(),
            },
        () => sess.emit(Diagnostic::PointerArithmeticWithIncompletePointee {
            at: *op,
            pointee_ty: *lhs_pointee_ty,
            lhs,
            rhs,
        }),
    };

    TypedExpression {
        ty: Type::ptrdiff_t().unqualified(),
        expr,
        from: scoped_expr,
    }
}

pub(super) fn is_nullptr_constant(expr: TypedExpression) -> bool {
    try {
        match expr.ty.ty {
            Type::Arithmetic(arithmetic) => {
                let Arithmetic::Integral(_) = arithmetic.resolve_enums();
                constexpr::eval(&expr).into_unsigned().ok()?.ok()? == 0
            }
            Type::Nullptr
            | Type::Pointer(QualifiedType {
                qualifiers: Qualifiers::UNQUALIFIED,
                ty: Type::Void,
                loc: _,
            }) => match constexpr::eval(&expr).into_pointer() {
                Pointer::FromInt(int) => int.ok()? == 0,
                Pointer::Address(_) => false,
            },
            _ => false,
        }
    }
    .unwrap_or_default()
}
