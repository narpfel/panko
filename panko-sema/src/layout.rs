use std::byte_str::ByteStr;
use std::path::Path;

use panko_lex::Bump;
use panko_lex::Loc;
use panko_parser as cst;
use panko_parser::BinOp;
use panko_parser::Comparison;
use panko_parser::LogicalOp;
use panko_parser::ast::Integral;
use panko_report::Report;

use crate::fake_trait_impls::HashEqIgnored;
use crate::layout::stack::Stack;
use crate::scope::BuiltinName;
use crate::scope::Id;
use crate::scope::Linkage;
use crate::scope::RefKind;
use crate::scope::StorageDuration;
use crate::ty;
use crate::ty::Arithmetic;
use crate::ty::ArrayType;
use crate::ty::Class;
use crate::ty::Complete;
use crate::ty::CompleteEnum;
use crate::ty::Enum;
use crate::ty::FunctionType;
use crate::ty::ParameterDeclaration;
use crate::ty::Struct;
use crate::typecheck;
use crate::typecheck::Enumerator;
use crate::typecheck::Enumerators;
use crate::typecheck::Member;
use crate::typecheck::MemberKind;
use crate::typecheck::MemberType;
use crate::typecheck::PtrAddOrder;
use crate::typecheck::Typeck;
use crate::typecheck::Typedef;
use crate::typecheck::UnderlyingType;
use crate::typecheck::Value;

mod as_sexpr;
mod stack;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Layout;

impl ty::Step for Layout {
    type ArrayLength<'a> = ArrayLength<'a>;
    type Enumerators<'a> = HashEqIgnored<Enumerators<'a, Self>>;
    type Member<'a> = Member<'a, Self>;
    type TypeofExpr<'a> = !;
}

type ArrayLength<'a> = typecheck::ArrayLength<&'a LayoutedExpression<'a>>;
pub type Type<'a> = ty::Type<'a, Layout>;
type QualifiedType<'a> = ty::QualifiedType<'a, Layout>;

#[derive(Debug, Clone, Copy)]
pub struct TranslationUnit<'a> {
    filename: &'a Path,
    pub decls: &'a [ExternalDeclaration<'a>],
}

#[derive(Debug, Clone, Copy)]
pub enum ExternalDeclaration<'a> {
    StructDecl(Complete<'a, Layout>),
    EnumDecl(CompleteEnum<'a, Layout>),
    FunctionDefinition(FunctionDefinition<'a>),
    Declaration(Declaration<'a>),
    StaticAssert(StaticAssert<'a>),
    Typedef(Typedef<'a>),
    ProvideExternalDefinitionForInlineFunction(&'a str),
    Error(&'a dyn Report),
}

#[derive(Debug, Clone, Copy)]
pub struct Declaration<'a> {
    pub reference: Reference<'a>,
    pub initialiser: Option<Initialiser<'a>>,
}

#[derive(Debug, Clone, Copy)]
pub enum Initialiser<'a> {
    Braced {
        subobject_initialisers: &'a [SubobjectInitialiser<'a, LayoutedExpression<'a>>],
    },
    Expression(LayoutedExpression<'a>),
    Static {
        initialiser: typecheck::InitialiserRef<'a>,
        value: Value<'a, Reference<'a>>,
    },
}

#[derive(Debug, Clone, Copy)]
pub struct SubobjectInitialiser<'a, Expression> {
    pub subobject: Subobject<'a>,
    pub initialiser: Expression,
}

#[derive(Debug, Clone, Copy)]
pub struct Subobject<'a> {
    pub ty: Type<'a>,
    pub offset: u64,
    pub kind: MemberKind,
}

#[derive(Debug, Clone, Copy)]
pub struct Varargs<'a> {
    pub reg_save_area: Reference<'a>,
}

#[derive(Debug, Clone, Copy)]
pub struct FunctionDefinition<'a> {
    pub reference: Reference<'a>,
    pub return_slot: Return<'a>,
    pub params: ParamRefs<'a>,
    #[expect(unused)]
    inline: Option<cst::FunctionSpecifier<'a>>,
    pub noreturn: Option<cst::FunctionSpecifier<'a>>,
    pub varargs: Option<Varargs<'a>>,
    pub stack_size: u64,
    pub argument_area_size: u64,
    pub body: CompoundStatement<'a>,
}

#[derive(Debug, Clone, Copy)]
pub struct StaticAssert<'a> {
    pub expr: LayoutedExpression<'a>,
    pub msg: Option<&'a ByteStr>,
}

#[derive(Debug, Clone, Copy)]
pub enum Return<'a> {
    Void,
    InRegisters(Class),
    OnStack(Reference<'a>),
}

#[derive(Debug, Clone, Copy)]
pub struct ParamRefs<'a>(pub &'a [Reference<'a>]);

#[derive(Debug, Clone, Copy)]
pub struct CompoundStatement<'a>(pub &'a [Statement<'a>]);

#[derive(Debug, Clone, Copy)]
pub enum Statement<'a> {
    StructDecl(Complete<'a, Layout>),
    EnumDecl(CompleteEnum<'a, Layout>),
    Declaration(Declaration<'a>),
    StaticAssert(StaticAssert<'a>),
    Typedef(Typedef<'a>),
    Expression(Option<LayoutedExpression<'a>>),
    Compound(CompoundStatement<'a>),
    If {
        condition: LayoutedExpression<'a>,
        then: CompoundStatement<'a>,
        or_else: Option<CompoundStatement<'a>>,
    },
    While {
        id: Id,
        condition: LayoutedExpression<'a>,
        block: CompoundStatement<'a>,
    },
    DoWhile {
        id: Id,
        condition: LayoutedExpression<'a>,
        block: CompoundStatement<'a>,
    },
    For {
        id: Id,
        init: CompoundStatement<'a>,
        condition: Option<LayoutedExpression<'a>>,
        update: Option<LayoutedExpression<'a>>,
        block: CompoundStatement<'a>,
    },
    Return(Option<LayoutedExpression<'a>>),
}

#[derive(Debug, Clone, Copy)]
pub struct LayoutedExpression<'a> {
    pub ty: QualifiedType<'a>,
    pub slot: Slot<'a>,
    pub expr: Expression<'a>,
    pub loc: Loc<'a>,
}

#[derive(Debug, Clone, Copy)]
pub enum Expression<'a> {
    Error(&'a dyn Report),
    Name(Reference<'a>),
    Integer(u64),
    String(&'a ByteStr),
    Nullptr,
    NoopTypeConversion(&'a LayoutedExpression<'a>),
    Truncate(&'a LayoutedExpression<'a>),
    SignExtend(&'a LayoutedExpression<'a>),
    ZeroExtend(&'a LayoutedExpression<'a>),
    VoidCast(&'a LayoutedExpression<'a>),
    BoolCast(&'a LayoutedExpression<'a>),
    Assign {
        target: &'a LayoutedExpression<'a>,
        value: &'a LayoutedExpression<'a>,
    },
    IntegralBinOp {
        ty: Integral,
        lhs: &'a LayoutedExpression<'a>,
        op: BinOp<'a>,
        rhs: &'a LayoutedExpression<'a>,
    },
    PtrAdd {
        pointer: &'a LayoutedExpression<'a>,
        integral: &'a LayoutedExpression<'a>,
        pointee_size: u64,
        order: PtrAddOrder,
    },
    PtrSub {
        pointer: &'a LayoutedExpression<'a>,
        integral: &'a LayoutedExpression<'a>,
        pointee_size: u64,
    },
    PtrDiff {
        lhs: &'a LayoutedExpression<'a>,
        rhs: &'a LayoutedExpression<'a>,
        pointee_size: u64,
    },
    PtrCmp {
        lhs: &'a LayoutedExpression<'a>,
        kind: Comparison,
        rhs: &'a LayoutedExpression<'a>,
    },
    Addressof(&'a LayoutedExpression<'a>),
    Deref(&'a LayoutedExpression<'a>),
    Call {
        callee: &'a LayoutedExpression<'a>,
        args: &'a [LayoutedExpression<'a>],
        is_varargs: bool,
    },
    Negate(&'a LayoutedExpression<'a>),
    Compl(&'a LayoutedExpression<'a>),
    Not(&'a LayoutedExpression<'a>),
    Combine {
        first: &'a LayoutedExpression<'a>,
        second: &'a LayoutedExpression<'a>,
    },
    Logical {
        lhs: &'a LayoutedExpression<'a>,
        op: LogicalOp<'a>,
        rhs: &'a LayoutedExpression<'a>,
    },
    Conditional {
        condition: &'a LayoutedExpression<'a>,
        then: &'a LayoutedExpression<'a>,
        or_else: &'a LayoutedExpression<'a>,
    },
    MemberAccess {
        lhs: &'a LayoutedExpression<'a>,
        member: Member<'a, Layout>,
    },
    BuiltinName(BuiltinName<'a>),
    CompoundLiteral {
        decl: &'a Declaration<'a>,
    },
}

#[derive(Debug, Clone, Copy)]
pub struct Reference<'a> {
    name: &'a str,
    pub ty: QualifiedType<'a>,
    id: Id,
    kind: RefKind,
    slot: Slot<'a>,
    linkage: Linkage,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Slot<'a> {
    Static(&'a str),
    Automatic(u64),
    Void,
}

impl<'a> Slot<'a> {
    pub fn offset(&self, offset: u64) -> Slot<'a> {
        match self {
            Slot::Static(_name) => unreachable!(
                "`static` slots have static initialisers, which don’t use slots for subobjects",
            ),
            Slot::Automatic(slot) => Self::Automatic(slot + offset),
            Slot::Void => unreachable!("`void` slots have no subobjects"),
        }
    }
}

impl<'a> FunctionDefinition<'a> {
    pub fn is_main(&self) -> bool {
        self.name() == "main"
    }

    pub fn name(&self) -> &'a str {
        self.reference.name()
    }
}

impl<'a> Reference<'a> {
    pub fn name(&self) -> &'a str {
        self.name
    }

    fn unique_name(&self) -> String {
        format!("{}~{}", self.name, self.id.0)
    }

    pub fn kind(&self) -> RefKind {
        self.kind
    }

    pub fn slot(&self) -> Slot<'a> {
        self.slot
    }

    pub fn linkage(&self) -> Linkage {
        self.linkage
    }
}

fn layout_arithmetic<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    arithmetic: Arithmetic<'a, Typeck>,
) -> Type<'a> {
    match arithmetic {
        Arithmetic::Integral(integral) => Type::Arithmetic(Arithmetic::Integral(integral)),
        Arithmetic::Enum(Enum::Incomplete { name, id, enable }) =>
            Type::from(Enum::Incomplete { name, id, enable }),
        Arithmetic::Enum(Enum::Complete(complete)) =>
            Type::from(layout_complete_enum(stack, bump, complete)),
    }
}

fn layout_array_length<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    length: typecheck::ArrayLength<&'a typecheck::TypedExpression<'a>>,
) -> ArrayLength<'a> {
    match length {
        typecheck::ArrayLength::Constant(length) => ArrayLength::Constant(length),
        typecheck::ArrayLength::Variable(length) =>
            ArrayLength::Variable(bump.alloc(layout_expression(stack, bump, length))),
        typecheck::ArrayLength::Unknown => ArrayLength::Unknown,
    }
}

fn layout_member<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    member: &Member<'a, Typeck>,
) -> Member<'a, Layout> {
    let Member { name, loc, ty, offset, kind } = *member;
    let ty = layout_ty(stack, bump, ty);
    Member { name, loc, ty, offset, kind }
}

fn layout_complete_struct<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    complete: &Complete<'a, Typeck>,
) -> Complete<'a, Layout> {
    let Complete { name, id, kind, members } = *complete;
    let members = members.iter().map(|m| layout_member(stack, bump, m));
    let members = bump.alloc_slice_fill_iter(members);
    Complete { name, id, kind, members }
}

fn layout_complete_enum<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    complete: CompleteEnum<'a, Typeck>,
) -> CompleteEnum<'a, Layout> {
    let CompleteEnum { name, id, enumerators } = complete;
    let HashEqIgnored(Enumerators { underlying_ty, member_ty, enumerators }) = enumerators;
    let underlying_ty = UnderlyingType(bump.alloc(layout_ty_unqual(stack, bump, *underlying_ty.0)));
    let member_ty = MemberType(bump.alloc(layout_ty_unqual(stack, bump, *member_ty.0)));
    let enumerators = bump.alloc_slice_fill_iter(enumerators.iter().map(|enumerator| {
        let Enumerator { name, loc, id, ty, index, value } = *enumerator;
        let ty = layout_ty_unqual(stack, bump, ty);
        Enumerator { name, loc, id, ty, index, value }
    }));
    let enumerators = HashEqIgnored(Enumerators { underlying_ty, member_ty, enumerators });
    CompleteEnum { name, id, enumerators }
}

fn layout_ty_unqual<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    ty: typecheck::Type<'a>,
) -> Type<'a> {
    match ty {
        ty::Type::Arithmetic(arithmetic) => layout_arithmetic(stack, bump, arithmetic),
        ty::Type::Pointer(pointee) => Type::Pointer(bump.alloc(layout_ty(stack, bump, *pointee))),
        ty::Type::Array(ArrayType { ty, length, loc }) => Type::Array(ArrayType {
            ty: bump.alloc(layout_ty(stack, bump, *ty)),
            length: layout_array_length(stack, bump, length),
            loc,
        }),
        ty::Type::Function(FunctionType { params, return_type, is_varargs }) =>
            Type::Function(FunctionType {
                params: bump.alloc_slice_fill_iter(params.iter().map(
                    |&ParameterDeclaration { loc, ty, name }| ParameterDeclaration {
                        loc,
                        ty: layout_ty(stack, bump, ty),
                        name,
                    },
                )),
                return_type: bump.alloc(layout_ty(stack, bump, *return_type)),
                is_varargs,
            }),
        ty::Type::Void => Type::Void,
        ty::Type::Nullptr => Type::Nullptr,
        ty::Type::Struct(Struct::Incomplete { name, id, kind }) =>
            Type::Struct(Struct::Incomplete { name, id, kind }),
        ty::Type::Struct(Struct::Complete(complete)) => {
            let complete = layout_complete_struct(stack, bump, &complete);
            Type::Struct(Struct::Complete(complete))
        }
    }
}

fn layout_ty<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    ty: typecheck::QualifiedType<'a>,
) -> QualifiedType<'a> {
    let typecheck::QualifiedType { qualifiers, ty, loc } = ty;
    let ty = layout_ty_unqual(stack, bump, ty);
    QualifiedType { qualifiers, ty, loc }
}

fn layout_function_definition<'a>(
    bump: &'a Bump,
    def: &typecheck::FunctionDefinition<'a>,
) -> FunctionDefinition<'a> {
    let mut stack = Stack::default();
    let typecheck::FunctionDefinition {
        reference,
        return_slot,
        params,
        inline,
        noreturn,
        varargs,
        body,
    } = *def;
    let reference = stack.add(bump, reference);
    let return_slot = match return_slot {
        typecheck::Return::Void => Return::Void,
        typecheck::Return::InRegisters(class) => Return::InRegisters(class),
        typecheck::Return::OnStack(reference) => Return::OnStack(stack.add(bump, reference)),
    };
    let varargs = try {
        let typecheck::Varargs { reg_save_area } = varargs?;
        let reg_save_area = stack.add(bump, reg_save_area);
        Varargs { reg_save_area }
    };
    let params =
        ParamRefs(bump.alloc_slice_fill_iter(params.0.iter().map(|&param| stack.add(bump, param))));
    let body = layout_compound_statement(&mut stack, bump, body);
    // TODO: This depends on the ABI
    // unsure if this is correct, for now we check for correct alignment in the function prologue
    let argument_area_size = stack.argument_area_size();
    let stack_size = (stack.size() + argument_area_size).next_multiple_of(16) + 8;
    FunctionDefinition {
        reference,
        return_slot,
        params,
        inline,
        noreturn,
        stack_size,
        argument_area_size,
        varargs,
        body,
    }
}

fn layout_declaration<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    decl: &typecheck::Declaration<'a>,
) -> Declaration<'a> {
    let typecheck::Declaration { reference, initialiser } = *decl;
    let reference = stack.add(bump, reference);
    let slot = reference.slot();
    let initialiser = stack.with_block(|stack| try {
        match initialiser? {
            typecheck::Initialiser::Braced { subobject_initialisers } => {
                let subobject_initialisers = bump.alloc_slice_fill_iter(
                    subobject_initialisers.iter().map(|subobject_initialiser| {
                        let typecheck::SubobjectInitialiser {
                            subobject: ty::subobjects::Subobject { ty, offset, kind },
                            initialiser,
                        } = *subobject_initialiser;
                        SubobjectInitialiser {
                            subobject: Subobject {
                                ty: layout_ty_unqual(stack, bump, ty),
                                offset,
                                kind,
                            },
                            initialiser: stack.with_block(|stack| {
                                layout_expression_in_slot(
                                    stack,
                                    bump,
                                    &initialiser,
                                    match kind {
                                        MemberKind::Normal => Some(slot.offset(offset)),
                                        MemberKind::Bitfield(_) => None,
                                    },
                                )
                            }),
                        }
                    }),
                );
                Initialiser::Braced { subobject_initialisers }
            }
            typecheck::Initialiser::Expression(initialiser) => Initialiser::Expression(
                layout_expression_in_slot(stack, bump, &initialiser, Some(reference.slot)),
            ),
            typecheck::Initialiser::Static { initialiser, value } => {
                let value = match value {
                    Value::Chunks { chunks } => {
                        let chunks = chunks.iter().map(|chunk| chunk.map(|r| stack.add(bump, r)));
                        let chunks = bump.alloc_slice_fill_iter(chunks);
                        Value::Chunks { chunks }
                    }
                    Value::Error(reports) => Value::Error(reports),
                };
                Initialiser::Static { initialiser, value }
            }
        }
    });
    Declaration { reference, initialiser }
}

fn layout_static_assert<'a>(
    bump: &'a Bump,
    static_assert: &typecheck::StaticAssert<'a>,
) -> StaticAssert<'a> {
    let typecheck::StaticAssert { expr, msg } = *static_assert;
    // TODO: declarations in the global scope should not get a stack
    let expr = layout_expression(&mut Stack::default(), bump, &expr);
    StaticAssert { expr, msg }
}

fn layout_compound_statement<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    stmts: typecheck::CompoundStatement<'a>,
) -> CompoundStatement<'a> {
    let stmts = stack.with_block(|stack| {
        bump.alloc_slice_collect(
            stmts
                .0
                .iter()
                .filter_map(|stmt| layout_statement(stack, bump, stmt)),
        )
    });
    CompoundStatement(stmts)
}

fn layout_statement<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    stmt: &typecheck::Statement<'a>,
) -> Option<Statement<'a>> {
    Some(match stmt {
        typecheck::Statement::StructDecl(complete) =>
            Statement::StructDecl(layout_complete_struct(stack, bump, complete)),
        typecheck::Statement::EnumDecl(complete) =>
            Statement::EnumDecl(layout_complete_enum(stack, bump, *complete)),
        typecheck::Statement::Declaration(decl) =>
            Statement::Declaration(layout_declaration(stack, bump, decl)),
        typecheck::Statement::StaticAssert(static_assert) =>
            Statement::StaticAssert(layout_static_assert(bump, static_assert)),
        typecheck::Statement::Typedef(typedef) => Statement::Typedef(*typedef),
        typecheck::Statement::Expression(expr) => stack.with_block(|stack| {
            Statement::Expression(try { layout_expression(stack, bump, expr.as_ref()?) })
        }),
        typecheck::Statement::Compound(stmts) =>
            Statement::Compound(layout_compound_statement(stack, bump, *stmts)),
        typecheck::Statement::If { condition, then, or_else } => Statement::If {
            condition: stack.with_block(|stack| layout_expression(stack, bump, condition)),
            then: layout_compound_statement(stack, bump, *then),
            or_else: try { layout_compound_statement(stack, bump, *or_else.as_ref()?) },
        },
        typecheck::Statement::While { id, condition, block } => Statement::While {
            id: *id,
            condition: stack.with_block(|stack| layout_expression(stack, bump, condition)),
            block: layout_compound_statement(stack, bump, *block),
        },
        typecheck::Statement::DoWhile { id, condition, block } => Statement::DoWhile {
            id: *id,
            condition: stack.with_block(|stack| layout_expression(stack, bump, condition)),
            block: layout_compound_statement(stack, bump, *block),
        },
        typecheck::Statement::For { id, init, condition, update, block } =>
            stack.with_block(|stack| {
                let init = bump.alloc_slice_collect(
                    init.0
                        .iter()
                        .filter_map(|stmt| layout_statement(stack, bump, stmt)),
                );
                Statement::For {
                    id: *id,
                    init: CompoundStatement(init),
                    condition: stack.with_block(|stack| try {
                        layout_expression(stack, bump, condition.as_ref()?)
                    }),
                    update: stack.with_block(|stack| try {
                        layout_expression(stack, bump, update.as_ref()?)
                    }),
                    block: layout_compound_statement(stack, bump, *block),
                }
            }),
        typecheck::Statement::Return(expr) => stack.with_block(|stack| {
            Statement::Return(try { layout_expression(stack, bump, expr.as_ref()?) })
        }),
        typecheck::Statement::HoistedCompoundLiteral(decl) => {
            let storage_duration = decl.reference.storage_duration;
            let decl = layout_declaration(stack, bump, decl);
            match storage_duration {
                StorageDuration::Static(_) => Statement::Declaration(decl),
                StorageDuration::Automatic => return None,
            }
        }
    })
}

fn layout_expression<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    expr: &typecheck::TypedExpression<'a>,
) -> LayoutedExpression<'a> {
    layout_expression_in_slot(stack, bump, expr, None)
}

fn layout_expression_in_slot<'a>(
    stack: &mut Stack<'a>,
    bump: &'a Bump,
    expr: &typecheck::TypedExpression<'a>,
    target_slot: Option<Slot<'a>>,
) -> LayoutedExpression<'a> {
    let loc = expr.loc();
    let typecheck::TypedExpression { ty, expr, from: _ } = *expr;
    let ty = layout_ty(stack, bump, ty);
    let make_slot_noborrow =
        |stack: &mut Stack<'a>| target_slot.unwrap_or_else(|| stack.temporary(ty.ty));
    let mut make_slot = || make_slot_noborrow(stack);
    let make_non_void_slot = |stack: &mut Stack<'a>| {
        target_slot
            .filter(|slot| !matches!(slot, Slot::Void))
            .unwrap_or_else(|| stack.temporary(ty.ty))
    };
    let (slot, expr) = match expr {
        typecheck::Expression::Error(error) => (make_slot(), Expression::Error(error)),
        typecheck::Expression::Name(name) => {
            let reference = stack.add(bump, name);
            (reference.slot(), Expression::Name(reference))
        }
        typecheck::Expression::Integer { value, token: _ } =>
            (make_slot(), Expression::Integer(value)),
        typecheck::Expression::String(string) => (
            stack.temporary(Type::Void),
            Expression::String(string.value()),
        ),
        typecheck::Expression::Nullptr => (make_slot(), Expression::Nullptr),
        typecheck::Expression::NoopTypeConversion(expr) => {
            let expr = layout_expression_in_slot(stack, bump, expr, target_slot);
            (expr.slot, Expression::NoopTypeConversion(bump.alloc(expr)))
        }
        typecheck::Expression::Truncate(truncate) => (
            make_slot(),
            Expression::Truncate(bump.alloc(layout_expression(stack, bump, truncate))),
        ),
        typecheck::Expression::SignExtend(sign_extend) => (
            make_slot(),
            Expression::SignExtend(bump.alloc(layout_expression(stack, bump, sign_extend))),
        ),
        typecheck::Expression::ZeroExtend(zero_extend) => (
            make_slot(),
            Expression::ZeroExtend(bump.alloc(layout_expression(stack, bump, zero_extend))),
        ),
        typecheck::Expression::VoidCast(expr) => (
            make_slot(),
            Expression::VoidCast(bump.alloc(layout_expression(stack, bump, expr))),
        ),
        typecheck::Expression::BoolCast(expr) => (
            make_slot(),
            Expression::BoolCast(bump.alloc(layout_expression(stack, bump, expr))),
        ),
        typecheck::Expression::Parenthesised { expr } =>
            return layout_expression_in_slot(stack, bump, expr, target_slot),
        typecheck::Expression::Assign { target, value } => {
            let target = bump.alloc(layout_expression(stack, bump, target));
            let value_slot = match target.expr {
                // `Deref` exprs need a slot to store the pointer, so we assign a new slot to the
                // value.
                Expression::Deref(operand) => Some(stack.temporary(operand.ty.ty)),
                // For `Name` exprs, we can assign directly into the name’s slot.
                Expression::Name(_) => Some(target.slot),
                Expression::MemberAccess { .. } => Some(target.slot),
                _ => unreachable!("not assignable because this expr is not an lvalue"),
            };
            let value = layout_expression_in_slot(stack, bump, value, value_slot);
            let value = bump.alloc(value);
            (target.slot, Expression::Assign { target, value })
        }
        typecheck::Expression::IntegralBinOp { ty: int, lhs, op, rhs } => {
            let slot = make_slot();
            let lhs_slot = ty.ty.is_slot_compatible(&lhs.ty.ty).then_some(slot);
            let lhs = bump.alloc(layout_expression_in_slot(stack, bump, lhs, lhs_slot));
            let rhs = bump.alloc(stack.with_block(|stack| layout_expression(stack, bump, rhs)));
            (slot, Expression::IntegralBinOp { ty: int, lhs, op, rhs })
        }
        typecheck::Expression::PtrAdd { pointer, integral, pointee_size, order } => {
            let (lhs, rhs) = order.select(pointer, integral);
            let slot = make_slot();
            let lhs = bump.alloc(layout_expression_in_slot(stack, bump, lhs, Some(slot)));
            let rhs = bump.alloc(stack.with_block(|stack| layout_expression(stack, bump, rhs)));
            let (pointer, integral) = order.select(lhs, rhs);
            (
                slot,
                Expression::PtrAdd { pointer, integral, pointee_size, order },
            )
        }
        typecheck::Expression::PtrSub { pointer, integral, pointee_size } => {
            let slot = make_slot();
            let pointer = bump.alloc(layout_expression_in_slot(stack, bump, pointer, Some(slot)));
            let integral =
                bump.alloc(stack.with_block(|stack| layout_expression(stack, bump, integral)));
            (slot, Expression::PtrSub { pointer, integral, pointee_size })
        }
        typecheck::Expression::PtrDiff { lhs, rhs, pointee_size } => {
            let slot = make_slot();
            let lhs = bump.alloc(layout_expression_in_slot(stack, bump, lhs, Some(slot)));
            let rhs = bump.alloc(stack.with_block(|stack| layout_expression(stack, bump, rhs)));
            (slot, Expression::PtrDiff { lhs, rhs, pointee_size })
        }
        typecheck::Expression::PtrCmp { lhs, kind, rhs } => {
            let slot = make_slot();
            let lhs = bump.alloc(layout_expression(stack, bump, lhs));
            let rhs = bump.alloc(stack.with_block(|stack| layout_expression(stack, bump, rhs)));
            (slot, Expression::PtrCmp { lhs, kind, rhs })
        }
        typecheck::Expression::Addressof { operand } => {
            let slot = make_slot();
            // TODO: This feels iffy because this layouts the operand with type `T` into our slot
            // that should hold `ptr<T>`. Could this lead to an overlap when `T` is smaller than
            // `ptr<T>`? What happens if `T` is larger? This *should* be fine because codegen
            // doesn’t actually generate any code for the operand? Can this lead to unaligned slots
            // in child nodes of `operand`?
            let operand = bump.alloc(layout_expression_in_slot(stack, bump, operand, Some(slot)));
            (slot, Expression::Addressof(operand))
        }
        typecheck::Expression::Deref { operand } => {
            let slot = make_slot();
            let operand = bump.alloc(layout_expression(stack, bump, operand));
            (slot, Expression::Deref(operand))
        }
        typecheck::Expression::Call { callee, args, is_varargs } => {
            let slot = make_non_void_slot(stack);
            let callee = bump.alloc(layout_expression(stack, bump, callee));
            let args = bump
                .alloc_slice_fill_iter(args.iter().map(|arg| layout_expression(stack, bump, arg)));
            stack.function_arguments(ty.ty, args);
            (slot, Expression::Call { callee, args, is_varargs })
        }
        typecheck::Expression::Negate { operand } => {
            let slot = make_slot();
            let operand = bump.alloc(layout_expression_in_slot(stack, bump, operand, Some(slot)));
            (slot, Expression::Negate(operand))
        }
        typecheck::Expression::Compl { operand } => {
            let slot = make_slot();
            let operand = bump.alloc(layout_expression_in_slot(stack, bump, operand, Some(slot)));
            (slot, Expression::Compl(operand))
        }
        typecheck::Expression::Not { operand } => {
            let slot = make_slot();
            let operand_slot = ty.ty.is_slot_compatible(&operand.ty.ty).then_some(slot);
            let operand = layout_expression_in_slot(stack, bump, operand, operand_slot);
            (slot, Expression::Not(bump.alloc(operand)))
        }
        typecheck::Expression::Sizeof { operand: _, size: value }
        | typecheck::Expression::Lengthof { operand: _, length: value }
        | typecheck::Expression::SizeofTy { ty: _, size: value }
        | typecheck::Expression::LengthofTy { ty: _, length: value }
        | typecheck::Expression::Alignof { ty: _, align: value } =>
            (make_slot(), Expression::Integer(value)),
        typecheck::Expression::Combine { first, second } => {
            let second = bump.alloc(layout_expression_in_slot(stack, bump, second, target_slot));
            let first = bump.alloc(layout_expression(stack, bump, first));
            (second.slot, Expression::Combine { first, second })
        }
        typecheck::Expression::Logical { lhs, op, rhs } => {
            let slot = make_slot();
            let lhs_slot = ty.ty.is_slot_compatible(&lhs.ty.ty).then_some(slot);
            let lhs = bump.alloc(layout_expression_in_slot(stack, bump, lhs, lhs_slot));
            let rhs = bump.alloc(stack.with_block(|stack| layout_expression(stack, bump, rhs)));
            (slot, Expression::Logical { lhs, op, rhs })
        }
        typecheck::Expression::Conditional { condition, then, or_else } => {
            let slot = make_non_void_slot(stack);
            let then = bump.alloc(layout_expression_in_slot(stack, bump, then, Some(slot)));
            let or_else = bump.alloc(layout_expression_in_slot(stack, bump, or_else, Some(slot)));
            let condition =
                bump.alloc(stack.with_block(|stack| layout_expression(stack, bump, condition)));
            (slot, Expression::Conditional { condition, then, or_else })
        }
        typecheck::Expression::MemberAccess { lhs, member } => {
            let lhs_slot = Some(Slot::Void);
            let lhs = bump.alloc(layout_expression_in_slot(stack, bump, lhs, lhs_slot));
            let slot = match lhs.slot {
                slot @ Slot::Automatic(_) if let MemberKind::Normal = member.kind =>
                    slot.offset(member.offset),
                _ => make_slot_noborrow(stack),
            };
            let member = layout_member(stack, bump, &member);
            (slot, Expression::MemberAccess { lhs, member })
        }
        typecheck::Expression::BuiltinName(builtin_name) =>
            (make_slot(), Expression::BuiltinName(builtin_name)),
        typecheck::Expression::CompoundLiteral { decl } => {
            let decl = bump.alloc(layout_declaration(stack, bump, decl));
            (decl.reference.slot(), Expression::CompoundLiteral { decl })
        }
    };
    LayoutedExpression { ty, slot, expr, loc }
}

pub fn layout<'a>(
    bump: &'a Bump,
    translation_unit: typecheck::TranslationUnit<'a>,
) -> TranslationUnit<'a> {
    let typecheck::TranslationUnit { filename, decls } = translation_unit;
    TranslationUnit {
        filename,
        decls: bump.alloc_slice_fill_iter(decls.iter().map(|decl| match decl {
            // TODO: declarations in the global scope should not get a stack
            typecheck::ExternalDeclaration::StructDecl(complete) =>
                ExternalDeclaration::StructDecl(layout_complete_struct(
                    &mut Stack::default(),
                    bump,
                    complete,
                )),
            typecheck::ExternalDeclaration::EnumDecl(complete) => {
                let complete = layout_complete_enum(&mut Stack::default(), bump, *complete);
                ExternalDeclaration::EnumDecl(complete)
            }
            typecheck::ExternalDeclaration::FunctionDefinition(def) =>
                ExternalDeclaration::FunctionDefinition(layout_function_definition(bump, def)),
            typecheck::ExternalDeclaration::Declaration(decl) =>
            // TODO: declarations in the global scope should not get a stack
                ExternalDeclaration::Declaration(layout_declaration(
                    &mut Stack::default(),
                    bump,
                    decl,
                )),
            typecheck::ExternalDeclaration::StaticAssert(static_assert) =>
                ExternalDeclaration::StaticAssert(layout_static_assert(bump, static_assert)),
            typecheck::ExternalDeclaration::Typedef(typedef) =>
                ExternalDeclaration::Typedef(*typedef),
            typecheck::ExternalDeclaration::ProvideExternalDefinitionForInlineFunction(name) =>
                ExternalDeclaration::ProvideExternalDefinitionForInlineFunction(name),
            typecheck::ExternalDeclaration::Error(error) => ExternalDeclaration::Error(*error),
        })),
    }
}
