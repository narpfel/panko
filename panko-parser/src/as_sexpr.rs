#![coverage(off)]

use crate::AnyDeclaration;
use crate::ArrayDeclarator;
use crate::BlockItem;
use crate::CompoundStatement;
use crate::Declaration;
use crate::DeclarationSpecifier;
use crate::DeclarationSpecifiers;
use crate::Declarator;
use crate::DesignatedInitialiser;
use crate::Designation;
use crate::Designator;
use crate::DirectDeclarator;
use crate::Expression;
use crate::ExpressionStatement;
use crate::ExternalDeclaration;
use crate::ForInit;
use crate::FunctionDeclarator;
use crate::FunctionDefinition;
use crate::FunctionSpecifier;
use crate::GenericAssociation;
use crate::InitDeclarator;
use crate::Initialiser;
use crate::IterationStatement;
use crate::JumpStatement;
use crate::MemberAccessOp;
use crate::MemberAccessOpKind;
use crate::MemberDesignator;
use crate::OffsetofDesignator;
use crate::ParameterDeclaration;
use crate::Pointer;
use crate::PrimaryBlock;
use crate::SelectionStatement;
use crate::StaticAssert;
use crate::StorageClassSpecifier;
use crate::StructKind;
use crate::TranslationUnit;
use crate::TypeName;
use crate::TypeQualifier;
use crate::TypeSpecifier;
use crate::TypeSpecifierQualifier;
use crate::UnlabeledStatement;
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

impl AsSExpr for AnyDeclaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            AnyDeclaration::Declaration(decl) => decl.as_sexpr(),
            AnyDeclaration::StaticAssert(static_assert) => static_assert.as_sexpr(),
        }
    }
}

impl AsSExpr for StaticAssert<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { static_assert: _, expr, msg } = self;
        SExpr::new("static-assert").inherit(msg).inherit(expr)
    }
}

impl AsSExpr for Declaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("declaration")
            .inherit(&self.specifiers)
            .short_inline_explicit_empty(self.init_declarator_list)
    }
}

impl AsSExpr for DeclarationSpecifiers<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("declaration-specifiers").inherit_many_explicit_empty(self.0)
    }
}

impl AsSExpr for DeclarationSpecifier<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            DeclarationSpecifier::StorageClass(storage_class) => storage_class.as_sexpr(),
            DeclarationSpecifier::TypeSpecifierQualifier(type_specifier_qualifier) =>
                type_specifier_qualifier.as_sexpr(),
            DeclarationSpecifier::FunctionSpecifier(function_specifier) =>
                function_specifier.as_sexpr(),
        }
    }
}

impl AsSExpr for StorageClassSpecifier<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(self.token.slice())
    }
}

impl AsSExpr for TypeSpecifierQualifier<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            TypeSpecifierQualifier::Qualifier(qualifier) => qualifier.as_sexpr(),
            TypeSpecifierQualifier::Specifier(specifier) => specifier.as_sexpr(),
        }
    }
}

impl AsSExpr for TypeQualifier<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(self.token.slice())
    }
}

impl AsSExpr for TypeSpecifier<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(self.token.slice())
    }
}

impl AsSExpr for StructKind {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(self.str())
    }
}

impl AsSExpr for FunctionSpecifier<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::string(self.token.slice())
    }
}

impl AsSExpr for InitDeclarator<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("init-declarator")
            .inherit(&self.declarator)
            .inherit(&self.initialiser)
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
        SExpr::new("designated").inherit(designators)
    }
}

impl AsSExpr for Designator<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Designator::Bracketed { open_bracket: _, index, close_bracket: _ } =>
                SExpr::new("index").inherit(index),
            Designator::Identifier { dot: _, ident } => SExpr::new("member").inherit(ident),
        }
    }
}

impl AsSExpr for TypeName<'_> {
    fn as_sexpr(&self) -> SExpr {
        let Self { ty, declarator } = self;
        SExpr::new("type-name").inherit(ty).inherit(declarator)
    }
}

impl AsSExpr for Declarator<'_> {
    fn as_sexpr(&self) -> SExpr {
        match &self.pointers {
            None => self.direct_declarator.as_sexpr(),
            Some(pointers) => pointers.as_sexpr().inherit(&self.direct_declarator),
        }
    }
}

impl AsSExpr for Pointer<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("pointer").inherit_many(self.qualifiers)
    }
}

impl AsSExpr for DirectDeclarator<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            DirectDeclarator::Abstract => ().as_sexpr(),
            DirectDeclarator::Identifier(ident) => SExpr::string(ident.slice()),
            DirectDeclarator::Parenthesised { declarator, close_paren: _ } => declarator.as_sexpr(),
            DirectDeclarator::ArrayDeclarator(array_declarator) => array_declarator.as_sexpr(),
            DirectDeclarator::FunctionDeclarator(function_declarator) =>
                function_declarator.as_sexpr(),
        }
    }
}

impl AsSExpr for ArrayDeclarator<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("array-declarator")
            .inherit(&self.length)
            .inherit(self.direct_declarator)
    }
}

impl AsSExpr for FunctionDeclarator<'_> {
    fn as_sexpr(&self) -> SExpr {
        let sexpr = SExpr::new("function-declarator").inherit(self.direct_declarator);
        let sexpr = if self.parameter_type_list.is_varargs {
            sexpr.inherit(&"varargs")
        }
        else {
            sexpr
        };
        sexpr.lines(self.parameter_type_list.parameter_list)
    }
}

impl AsSExpr for ParameterDeclaration<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("param")
            .inherit(&self.declaration_specifiers)
            .inherit(&self.declarator)
    }
}

impl AsSExpr for FunctionDefinition<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("function-definition")
            .inherit(&self.declaration_specifiers)
            .inherit(&self.declarator)
            .inherit(&self.body)
    }
}

impl AsSExpr for CompoundStatement<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("compound-statement").lines(self.0)
    }
}

impl AsSExpr for BlockItem<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            BlockItem::Declaration(decl) => decl.as_sexpr(),
            BlockItem::StaticAssert(static_assert) => static_assert.as_sexpr(),
            BlockItem::UnlabeledStatement(unlabeled_statement) => unlabeled_statement.as_sexpr(),
        }
    }
}

impl AsSExpr for UnlabeledStatement<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            UnlabeledStatement::ExpressionStatement(stmt) => stmt.as_sexpr(),
            UnlabeledStatement::PrimaryBlock(block) => block.as_sexpr(),
            UnlabeledStatement::JumpStatement(jump) => jump.as_sexpr(),
        }
    }
}

impl AsSExpr for ExpressionStatement<'_> {
    fn as_sexpr(&self) -> SExpr {
        SExpr::new("expression").inherit(&self.0)
    }
}

impl AsSExpr for PrimaryBlock<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            PrimaryBlock::CompoundStatement(stmt) => SExpr::new("primary-block").inherit(stmt),
            PrimaryBlock::SelectionStatement(stmt) => stmt.as_sexpr(),
            PrimaryBlock::IterationStatement(stmt) => stmt.as_sexpr(),
        }
    }
}

impl AsSExpr for SelectionStatement<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            SelectionStatement::If { r#if: _, condition, then, or_else } =>
                SExpr::new("if").line(condition).line(then).line(or_else),
        }
    }
}

impl AsSExpr for IterationStatement<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            IterationStatement::While { r#while: _, condition, block } =>
                SExpr::new("while").line(condition).line(block),
            IterationStatement::DoWhile { r#do: _, condition, block } =>
                SExpr::new("do-while").line(condition).line(block),
            IterationStatement::For { r#for: _, init, condition, update, block } =>
                SExpr::new("for")
                    .line(init)
                    .lines([condition, update])
                    .line(block),
        }
    }
}

impl AsSExpr for ForInit<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            ForInit::Empty => SExpr::new("empty"),
            ForInit::Declaration(decl) => decl.as_sexpr(),
            ForInit::Expression(expr) => expr.as_sexpr(),
        }
    }
}

impl AsSExpr for JumpStatement<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            JumpStatement::Return { return_: _, expr } => SExpr::new("return").inherit(expr),
        }
    }
}

impl AsSExpr for Expression<'_> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Expression::Error(_error) => SExpr::new("error"),
            Expression::Name(name) => SExpr::new("name").inline_string(name.slice().to_owned()),
            Expression::Integer(int) => SExpr::string(int.slice()),
            Expression::CharConstant(char) => SExpr::string(char.slice()),
            Expression::String(tokens) => SExpr::new("string").inherit_many(*tokens),
            Expression::Nullptr(nullptr) => SExpr::string(nullptr.slice()),
            Expression::Parenthesised { open_paren: _, expr, close_paren: _ } => expr.as_sexpr(),
            Expression::Assign { target, value } =>
                SExpr::new("assign").inherit(target).inherit(value),
            Expression::CompoundAssign { target, op, value } =>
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
            Expression::Increment { operator, operand, fixity } =>
                SExpr::new(format!("{}-{}", fixity.str(), operator.str())).inherit(operand),
            Expression::MemberAccess { lhs, op, member } => op
                .as_sexpr()
                .inline_string(member.slice().to_owned())
                .inherit(lhs),
            Expression::BuiltinOffsetof {
                builtin_offsetof: _,
                ty,
                member_designator,
                close_paren: _,
            } => SExpr::new("offsetof")
                .inherit(ty)
                .inherit(member_designator),
            Expression::CompoundLiteral {
                open_paren: _,
                storage_class_specifiers,
                ty,
                initialiser,
            } => SExpr::new("compound-literal")
                .inherit_many(*storage_class_specifiers)
                .line(ty)
                .line(initialiser),
        }
    }
}

impl AsSExpr for GenericAssociation<'_> {
    fn as_sexpr(&self) -> SExpr {
        let (ty, expr): (&dyn AsSExpr, _) = match self {
            Self::Ty { ty, expr } => (ty, expr),
            Self::Default { default, expr } => (default, expr),
        };
        SExpr::new("assoc").inherit(ty).inherit(expr)
    }
}

impl AsSExpr for MemberAccessOp<'_> {
    fn as_sexpr(&self) -> SExpr {
        let s = match self.kind {
            MemberAccessOpKind::Dot => "dot",
            MemberAccessOpKind::Arrow => "arrow",
        };
        SExpr::new(s)
    }
}

impl<Expr: AsSExpr> AsSExpr for MemberDesignator<'_, Expr> {
    fn as_sexpr(&self) -> SExpr {
        let Self { member, designators } = self;
        match designators {
            [] => SExpr::string(member.slice()),
            _ => SExpr::new("dot").inherit(member).lines(*designators),
        }
    }
}

impl<Expr: AsSExpr> AsSExpr for OffsetofDesignator<'_, Expr> {
    fn as_sexpr(&self) -> SExpr {
        match self {
            Self::Subscript { index } => SExpr::new("subscript").inherit(index),
            Self::MemberAccess { op, member } =>
                op.as_sexpr().inline_string(member.slice().to_owned()),
        }
    }
}
