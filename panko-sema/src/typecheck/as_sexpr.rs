use std::iter;

use itertools::Either;
use panko_parser::NO_VALUE;
use panko_parser::sexpr_builder::AsSExpr;
use panko_parser::sexpr_builder::SExpr;

use super::ArrayLength;
use super::CompoundStatement;
use super::Declaration;
use super::Expression;
use super::ExternalDeclaration;
use super::FunctionDefinition;
use super::Initialiser;
use super::ParamRefs;
use super::Reference;
use super::Statement;
use super::SubobjectInitialiser;
use super::TranslationUnit;
use super::TypedExpression;
use super::Typedef;
use crate::ty::Step;
use crate::ty::subobjects::Subobject;
use crate::typecheck::Enumerator;
use crate::typecheck::Enumerators;
use crate::typecheck::Member;
use crate::typecheck::MemberKind;
use crate::typecheck::MemberType;
use crate::typecheck::StaticAssert;
use crate::typecheck::UnderlyingType;

impl<Expression> AsSExpr for ArrayLength<Expression>
where
    Expression: AsSExpr,
{
    fn as_sexpr(&self) -> SExpr {
        match self {
            ArrayLength::Constant(length) => SExpr::string(length.to_string()),
            ArrayLength::Variable(length) => SExpr::new("variable").inherit(length),
            ArrayLength::Unknown => SExpr::string(NO_VALUE),
        }
    }
}

impl<'a, T: Step> Member<'a, T> {
    pub(crate) fn as_sexpr_without_ty(&self, offset_sign: &str) -> SExpr {
        let Self { name, loc: _, ty: _, offset, kind } = self;
        SExpr::new("member")
            .inherit(name)
            .inline_string(match kind {
                MemberKind::Normal => format!("{offset_sign}{offset}"),
                MemberKind::Bitfield(bitfield) => format!("{offset_sign}{offset}[{bitfield}]"),
            })
    }
}

impl<T: Step> AsSExpr for Member<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let Self { name: _, loc: _, ty, offset: _, kind: _ } = self;
        self.as_sexpr_without_ty("@").inherit(ty)
    }
}

impl AsSExpr for TranslationUnit<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { filename, decls } = self;
        SExpr::new("translation-unit")
            .inherit(filename)
            .lines(*decls)
    }
}

impl AsSExpr for ExternalDeclaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            ExternalDeclaration::StructDecl(decl) => decl.as_sexpr(),
            ExternalDeclaration::EnumDecl(decl) => decl.as_sexpr(),
            ExternalDeclaration::FunctionDefinition(def) => def.as_sexpr(),
            ExternalDeclaration::Declaration(decl) => decl.as_sexpr(),
            ExternalDeclaration::StaticAssert(static_assert) => static_assert.as_sexpr(),
            ExternalDeclaration::Typedef(typedef) => typedef.as_sexpr(),
            ExternalDeclaration::ProvideExternalDefinitionForInlineFunction(name) =>
                SExpr::new("provide-external-definition").inline_string(name.to_string()),
            ExternalDeclaration::Error(_error) => SExpr::new("error"),
        }
    }
}

impl AsSExpr for Typedef<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { ty, name } = self;
        SExpr::new("typedef")
            .inline_string(name.slice().to_owned())
            .inherit(ty)
    }
}

impl AsSExpr for FunctionDefinition<'_> {
    fn as_sexpr(&self) -> SExpr {
        self.reference
            .linkage()
            .in_sexpr(SExpr::new("function-definition"))
            .line(&self.reference)
            .lines(if self.params.0.is_empty() {
                Either::Left(iter::empty())
            }
            else {
                Either::Right(iter::once(&self.params))
            })
            .line(&self.body)
    }
}

impl AsSExpr for ParamRefs<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("params").lines(self.0)
    }
}

impl AsSExpr for StaticAssert<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { expr, msg } = self;
        SExpr::new("static-assert").inherit(msg).inherit(expr)
    }
}

impl AsSExpr for Declaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        self.reference
            .linkage()
            .in_sexpr(SExpr::new(self.reference.kind().str()))
            .inherit(&self.reference)
            .inherit(&self.initialiser)
    }
}

impl AsSExpr for Initialiser<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Braced { subobject_initialisers } =>
                SExpr::new("braced").lines_explicit_empty(*subobject_initialisers),
            Self::Expression(expr) => expr.as_sexpr(),
            Self::Static { initialiser, value: _ } => initialiser.0.as_sexpr(),
        }
    }
}

impl AsSExpr for SubobjectInitialiser<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { subobject, initialiser } = self;
        let Subobject { ty: _, offset, kind } = subobject;
        SExpr::new("subobject")
            .inline_string(match kind {
                MemberKind::Normal => format!("+{offset}"),
                MemberKind::Bitfield(bitfield) => format!("+{offset}[{bitfield}]"),
            })
            .inherit(initialiser)
    }
}

impl AsSExpr for CompoundStatement<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("compound-statement").lines(self.0)
    }
}

impl AsSExpr for Statement<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Statement::StructDecl(decl) => decl.as_sexpr(),
            Statement::EnumDecl(decl) => decl.as_sexpr(),
            Statement::Declaration(decl) => decl.as_sexpr(),
            Statement::StaticAssert(static_assert) => static_assert.as_sexpr(),
            Statement::Typedef(typedef) => typedef.as_sexpr(),
            Statement::Expression(expr) => SExpr::new("expression").inherit(expr),
            Statement::Compound(compound_statement) => compound_statement.as_sexpr(),
            Statement::If { condition, then, or_else } =>
                SExpr::new("if").line(condition).line(then).line(or_else),
            Statement::While { id: _, condition, block } =>
                SExpr::new("while").line(condition).line(block),
            Statement::DoWhile { id: _, condition, block } =>
                SExpr::new("do-while").line(condition).line(block),
            Statement::For { id: _, init, condition, update, block } => SExpr::new("for")
                .line(init)
                .lines([condition, update])
                .line(block),
            Statement::Return(expr) => SExpr::new("return").inherit(expr),
            Statement::HoistedCompoundLiteral(decl) =>
                SExpr::new("hoisted-compound-literal").inherit(&decl.reference),
        }
    }
}

impl AsSExpr for TypedExpression<'_> {
    fn as_sexpr(&self) -> SExpr {
        self.expr.as_sexpr().inherit_front(&self.ty)
    }
}

impl AsSExpr for Expression<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Expression::Error(_error) => SExpr::new("error"),
            Expression::Name(reference) => SExpr::string(reference.unique_name()),
            Expression::Integer { value: _, token } => SExpr::string(token.slice()),
            Expression::String(string) =>
                SExpr::new("string").inline_string(format!("{:?}", string.value())),
            Expression::Nullptr => SExpr::string("nullptr"),
            Expression::NoopTypeConversion(expr) =>
                SExpr::new("noop-type-conversion").inherit(expr),
            Expression::Truncate(truncate) => SExpr::new("truncate").inherit(truncate),
            Expression::SignExtend(sign_extend) => SExpr::new("sign-extend").inherit(sign_extend),
            Expression::ZeroExtend(zero_extend) => SExpr::new("zero-extend").inherit(zero_extend),
            Expression::VoidCast(expr) => SExpr::new("void-cast").inherit(expr),
            Expression::BoolCast(expr) => SExpr::new("bool-cast").inherit(expr),
            Expression::Parenthesised { expr } => expr.expr.as_sexpr(),
            Expression::Assign { target, value } =>
                SExpr::new("assign").inherit(target).inherit(value),
            Expression::IntegralBinOp { ty: _, lhs, op, rhs } =>
                SExpr::new(op.str()).inherit(lhs).inherit(rhs),
            Expression::PtrAdd {
                pointer,
                integral,
                pointee_size: _,
                order,
            } => {
                let (lhs, rhs) = order.select(pointer, integral);
                SExpr::new("ptr-add").inherit(lhs).inherit(rhs)
            }
            Expression::PtrSub { pointer, integral, pointee_size: _ } =>
                SExpr::new("ptr-sub").inherit(pointer).inherit(integral),
            Expression::PtrDiff { lhs, rhs, pointee_size: _ } =>
                SExpr::new("ptr-diff").inherit(lhs).inherit(rhs),
            Expression::PtrCmp { lhs, kind, rhs } => SExpr::new(format!("ptr-{}", kind.str()))
                .inherit(lhs)
                .inherit(rhs),
            Expression::Addressof { operand } => SExpr::new("addressof").line(operand),
            Expression::Deref { operand } => SExpr::new("deref").inherit(operand),
            Expression::Call {
                callee,
                args,
                #[expect(unused)]
                is_varargs,
            } => SExpr::new("call").inherit(callee).lines(*args),
            Expression::Negate { operand } => SExpr::new("negate").inherit(operand),
            Expression::Compl { operand } => SExpr::new("compl").inherit(operand),
            Expression::Not { operand } => SExpr::new("not").inherit(operand),
            Expression::Sizeof { operand, size } => SExpr::new("sizeof")
                .inline_string(size.to_string())
                .inherit(operand),
            Expression::Lengthof { operand, length } => SExpr::new("lengthof")
                .inline_string(length.to_string())
                .inherit(operand),
            Expression::SizeofTy { ty, size } => SExpr::new("sizeof")
                .inline_string(size.to_string())
                .inherit(ty),
            Expression::LengthofTy { ty, length } => SExpr::new("lengthof")
                .inline_string(length.to_string())
                .inherit(ty),
            Expression::Alignof { ty, align } => SExpr::new("alignof")
                .inline_string(align.to_string())
                .inherit(ty),
            Expression::Combine { first, second } => SExpr::new("combine").lines([first, second]),
            Expression::Logical { lhs, op, rhs } =>
                SExpr::new(format!("logical-{}", op.str())).lines([lhs, rhs]),
            Expression::Conditional { condition, then, or_else } =>
                SExpr::new("conditional").lines([condition, then, or_else]),
            Expression::MemberAccess { lhs, member } => member.as_sexpr_without_ty("+").line(lhs),
            Expression::BuiltinName(builtin_name) => builtin_name.as_sexpr(),
            Expression::CompoundLiteral { decl } => SExpr::new("compound-literal").inherit(decl),
        }
    }
}

impl<T: Step> AsSExpr for UnderlyingType<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let Self(value) = *self;
        SExpr::new("underlying-type").inherit(value)
    }
}

impl<T: Step> AsSExpr for MemberType<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let Self(value) = *self;
        SExpr::new("member-type").inherit(value)
    }
}

impl<T: Step> AsSExpr for Enumerators<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let Self { underlying_ty, member_ty, enumerators } = self;
        SExpr::new("enumerators")
            .line(underlying_ty)
            .line(member_ty)
            .lines(*enumerators)
    }
}

impl<T: Step> AsSExpr for Enumerator<'_, T> {
    fn as_sexpr(&self) -> SExpr {
        let Self { name, loc: _, id, ty, index, value } = self;
        SExpr::new("enumerator")
            .inline_string(format!("{name}~{}", id.0))
            .inline_string(index.to_string())
            .inherit(ty)
            .inline_string(value.to_string())
    }
}

impl AsSExpr for Reference<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(format!("{} `{}`", self.unique_name(), self.ty))
    }
}
