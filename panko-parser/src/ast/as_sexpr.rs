#![coverage(off)]

use super::Type;
use crate::ast::CompoundStatement;
use crate::ast::Declaration;
use crate::ast::ExternalDeclaration;
use crate::ast::FunctionDefinition;
use crate::ast::Member;
use crate::ast::MemberDeclaration;
use crate::ast::QualifiedType;
use crate::ast::Qualifiers;
use crate::ast::Statement;
use crate::ast::Struct;
use crate::ast::TranslationUnit;
use crate::sexpr_builder::AsSExpr;
use crate::sexpr_builder::SExpr;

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
        }
    }
}

impl AsSExpr for FunctionDefinition<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("function-definition")
            .inherit(&self.declarator)
            .line(&self.ty)
            .line(&self.body)
    }
}

impl<T> AsSExpr for Declaration<'_, T>
where
    T: AsSExpr,
{
    fn as_sexpr(&self) -> SExpr {
        let Self {
            storage_classes: _,
            storage_class: _,
            function_specifiers: _,
            ty,
            declarators,
        } = self;
        SExpr::new("declaration").inherit(ty).lines(*declarators)
    }
}

impl AsSExpr for QualifiedType<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::display(self)
    }
}

impl AsSExpr for Type<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::display(self)
    }
}

impl AsSExpr for Struct<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Incomplete { name, kind } => kind.as_sexpr().inherit(name),
            Self::Complete { name, kind, members } =>
                kind.as_sexpr().inherit(name).lines_explicit_empty(*members),
        }
    }
}

impl AsSExpr for MemberDeclaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Member(decl) => decl.as_sexpr(),
            Self::StaticAssert(static_assert) => static_assert.as_sexpr(),
        }
    }
}

impl AsSExpr for Member<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { declarator, bitfield_width } = self;
        SExpr::new("member")
            .inherit(declarator)
            .inherit(bitfield_width)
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
            Statement::While { r#while: _, condition, block } =>
                SExpr::new("while").line(condition).line(block),
            Statement::DoWhile { r#do: _, condition, block } =>
                SExpr::new("do-while").line(condition).line(block),
            Statement::For { r#for: _, init, condition, update, block } => SExpr::new("for")
                .line(init)
                .lines([condition, update])
                .line(block),
            Statement::Return { return_: _, expr } => SExpr::new("return").inherit(expr),
        }
    }
}

impl AsSExpr for Qualifiers {
    fn as_sexpr(&self) -> SExpr {
        let s = match self {
            Self { is_const: true, is_volatile: true } => "const volatile",
            Self { is_const: true, is_volatile: false } => "const",
            Self { is_const: false, is_volatile: true } => "volatile",
            Self { is_const: false, is_volatile: false } => "",
        };
        SExpr::string(s)
    }
}
