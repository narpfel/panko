use std::borrow::Cow;
use std::iter;

use itertools::Either;
use panko_parser::ast;
use panko_parser::sexpr_builder::AsSExpr;
use panko_parser::sexpr_builder::SExpr;

use super::CompoundStatement;
use super::Declaration;
use super::DesignatedInitialiser;
use super::Designation;
use super::Designator;
use super::Expression;
use super::ExternalDeclaration;
use super::FunctionDefinition;
use super::GenericAssociation;
use super::Initialiser;
use super::ParamRefs;
use super::Redeclared;
use super::Reference;
use super::Statement;
use super::TranslationUnit;
use super::Typedef;
use super::Typeof;
use crate::scope::ArrayLength;
use crate::scope::BitfieldWidth;
use crate::scope::BuiltinName;
use crate::scope::Declarator;
use crate::scope::Declarators;
use crate::scope::Enumerator;
use crate::scope::Enumerators;
use crate::scope::Member;
use crate::scope::MemberDeclaration;
use crate::scope::StaticAssert;
use crate::scope::Type;
use crate::ty::Arithmetic;
use crate::ty::Enum;
use crate::ty::Struct;

impl AsSExpr for MemberDeclaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            MemberDeclaration::Member(member) => member.as_sexpr(),
            MemberDeclaration::StaticAssert(static_assert) => static_assert.as_sexpr(),
        }
    }
}

impl AsSExpr for Member<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { name, bitfield_width, ty } = self;
        SExpr::new("member")
            .inherit(name)
            .inherit_many(bitfield_width)
            .inherit(ty)
    }
}

impl AsSExpr for BitfieldWidth<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { width } = self;
        SExpr::new("bitfield-width").inherit(width)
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
            ExternalDeclaration::FunctionDefinition(def) => def.as_sexpr(),
            ExternalDeclaration::Declaration(decl) => decl.as_sexpr(),
            ExternalDeclaration::StaticAssert(static_assert) => static_assert.as_sexpr(),
            ExternalDeclaration::Error(_error) => SExpr::new("error"),
        }
    }
}

impl AsSExpr for Redeclared<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("redeclared").inline_string(self.name().to_owned())
    }
}

impl AsSExpr for StaticAssert<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { static_assert: _, expr, msg } = self;
        SExpr::new("static-assert").inherit(msg).inherit(expr)
    }
}

impl AsSExpr for FunctionDefinition<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("function-definition")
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

impl AsSExpr for Declarator<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Typedef(typedef) => typedef.as_sexpr(),
            Self::Declaration(decl) => decl.as_sexpr(),
            Self::Redeclared(redeclared) => redeclared.as_sexpr(),
            Self::Error(_) => SExpr::new("error"),
        }
    }
}

impl AsSExpr for Declarators<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { ty, unresolved_ty, declarators } = self;
        // TODO: this is not really an accurate representation of the AST, but it has the same
        // format as the remaining `Step`s and is generally shorter
        let sexpr = match &ty.ty {
            Type::Struct(Struct::Complete(complete))
                if let ast::Type::Struct(ast::Struct::Complete { .. }) = unresolved_ty.ty =>
                SExpr::flat().line(complete),
            Type::Arithmetic(Arithmetic::Enum(Enum::Complete(complete)))
                if let ast::Type::Enum(ast::Enum::Complete { .. }) = unresolved_ty.ty =>
                SExpr::flat().line(complete),
            _ => SExpr::flat(),
        };
        sexpr.lines(*declarators)
    }
}

impl AsSExpr for Declaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("declaration")
            .inherit(&self.reference)
            .inherit(&self.initialiser)
    }
}

impl AsSExpr for Typedef<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { ty, name, previously_declared_as: _ } = self;
        SExpr::new("typedef")
            .inline_string(name.slice().to_owned())
            .inherit(ty)
    }
}

impl AsSExpr for Initialiser<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Braced {
                open_brace: _,
                initialiser_list,
                close_brace: _,
            } => SExpr::new("braced").lines_explicit_empty(*initialiser_list),
            Self::Expression(expr) => expr.as_sexpr(),
        }
    }
}

impl AsSExpr for DesignatedInitialiser<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { designation, initialiser } = self;
        match designation {
            Some(designation) => designation.as_sexpr().inherit(initialiser),
            None => initialiser.as_sexpr(),
        }
    }
}

impl AsSExpr for Designation<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self(designators) = self;
        SExpr::new("designation").inherit(designators)
    }
}

impl AsSExpr for Designator<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Bracketed { open_bracket: _, index, close_bracket: _ } =>
                SExpr::new("index").inherit(index),
            Self::Identifier { dot: _, ident } => SExpr::new("member").inherit(ident),
        }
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
            Statement::Declaration(decl) => decl.as_sexpr(),
            Statement::StaticAssert(static_assert) => static_assert.as_sexpr(),
            Statement::Expression(expr) => SExpr::new("expression").inherit(expr),
            Statement::Compound(compound_statement) => compound_statement.as_sexpr(),
            Statement::If { r#if: _, condition, then, or_else } =>
                SExpr::new("if").line(condition).line(then).line(or_else),
            Statement::While { r#while: _, id: _, condition, block } =>
                SExpr::new("while").line(condition).line(block),
            Statement::DoWhile { r#do: _, id: _, condition, block } =>
                SExpr::new("do-while").line(condition).line(block),
            Statement::For {
                r#for: _,
                id: _,
                init,
                condition,
                update,
                block,
            } => SExpr::new("for")
                .line(init)
                .lines([condition, update])
                .line(block),
            Statement::Return { return_: _, expr } => SExpr::new("return").inherit(expr),
            Statement::HoistedCompoundLiteral(reference) =>
                SExpr::new("hoisted-compound-literal").inherit(reference),
        }
    }
}

impl AsSExpr for Expression<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Expression::Error(_error) => SExpr::new("error"),
            Expression::Name(name) => SExpr::new("name").inherit(name),
            Expression::Integer { value, token: _ } => SExpr::string(Cow::Borrowed(*value)),
            Expression::CharConstant(char) => SExpr::string(char.slice()),
            Expression::String(tokens) => SExpr::new("string").inherit_many(*tokens),
            Expression::Nullptr(nullptr) => SExpr::string(nullptr.slice()),
            Expression::Parenthesised { open_paren: _, expr, close_paren: _ } => expr.as_sexpr(),
            Expression::Assign { target, value } =>
                SExpr::new("assign").inherit(target).inherit(value),
            Expression::CompoundAssign { target, target_temporary: _, op, value } =>
                SExpr::new(format!("{}-assign", op.str()))
                    .inherit(target)
                    .inherit(value),
            Expression::BinOp { lhs, op, rhs } => SExpr::new(op.str()).inherit(lhs).inherit(rhs),
            Expression::UnaryOp { operator, operand } =>
                SExpr::new(operator.str()).inherit(operand),
            Expression::Call { callee, args, close_paren: _ } =>
                SExpr::new("call").inherit(callee).lines(*args),
            Expression::Sizeof { sizeof: _, ty, close_paren: _ } =>
                SExpr::new("sizeof").inherit(ty),
            Expression::Lengthof { lengthof: _, ty, close_paren: _ } =>
                SExpr::new("lengthof").inherit(ty),
            Expression::Alignof { alignof: _, ty, close_paren: _ } =>
                SExpr::new("alignof").inherit(ty),
            Expression::Cast { open_paren: _, ty, expr } =>
                SExpr::new("cast").inherit(ty).inherit(expr),
            Expression::Subscript { lhs, rhs, close_bracket: _ } =>
                SExpr::new("subscript").inherit(lhs).inherit(rhs),
            Expression::Generic {
                generic: _,
                selector,
                assocs,
                close_paren: _,
            } => SExpr::new("generic").line(selector).lines(assocs.0),
            Expression::Logical { lhs, op, rhs } =>
                SExpr::new(format!("logical-{}", op.str())).lines([lhs, rhs]),
            Expression::Conditional {
                condition,
                question_mark: _,
                then,
                or_else,
            } => SExpr::new("conditional").lines([condition, then, or_else]),
            Expression::Comma { lhs, rhs } => SExpr::new("comma").lines([lhs, rhs]),
            // TODO: this does not show the member when `operand` is a `MemberAccess` expr
            Expression::Increment { operator, operand, fixity, reference: _ } =>
                SExpr::new(format!("{}-{}", fixity.str(), operator.str())).inherit(operand),
            Expression::MemberAccess { lhs, op, member } => op
                .as_sexpr()
                .inline_string(member.slice().to_owned())
                .line(lhs),
            Expression::BuiltinOffsetof {
                builtin_offsetof: _,
                ty,
                member_designator,
                close_paren: _,
            } => SExpr::new("offsetof")
                .inherit(ty)
                .inherit(member_designator),
            Expression::BuiltinName(builtin_name) => builtin_name.as_sexpr(),
            Expression::CompoundLiteral { open_paren: _, decl } =>
                SExpr::new("compound-literal").inherit(decl),
            Expression::Enumerator(enumerator) => enumerator.as_sexpr(),
        }
    }
}

impl AsSExpr for Reference<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(format!("{} `{}`", self.unique_name(), self.ty))
    }
}

impl AsSExpr for GenericAssociation<'_> {
    fn as_sexpr(&self) -> SExpr {
        let (ty, expr): (&dyn AsSExpr, _) = match self {
            GenericAssociation::Ty { ty, expr } => (ty, expr),
            GenericAssociation::Default { default, expr } => (default, expr),
        };
        SExpr::new("assoc").inherit(ty).inherit(expr)
    }
}

impl AsSExpr for Typeof<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Infer => SExpr::string("auto"),
            Self::Expr(expr) => expr.as_sexpr(),
            Self::Ty(ty) => ty.as_sexpr(),
        }
    }
}

impl AsSExpr for BuiltinName<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { kind, loc: _ } = self;
        SExpr::new("builtin-name").inline_string(kind.to_string())
    }
}

impl AsSExpr for Enumerator<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self {
            name,
            loc: _,
            id,
            ty,
            state: _,
            index,
            value,
        } = self;
        SExpr::new("enumerator")
            .inline_string(format!("{name}~{}", id.0))
            .inline_string(format!("{}.{index}", Type::from(*ty).as_sexpr()))
            .lines_explicit_empty(value.get_explicit())
    }
}

impl AsSExpr for Enumerators<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { fixed_underlying, enumerators } = self;
        SExpr::new("enumerators")
            .inherit(fixed_underlying)
            .lines_explicit_empty(*enumerators)
    }
}

impl AsSExpr for ArrayLength<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { qualifiers, expr } = self;
        SExpr::flat().inherit(expr).inherit(qualifiers)
    }
}
