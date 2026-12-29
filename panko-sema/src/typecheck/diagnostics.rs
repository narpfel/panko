use std::byte_str::ByteStr;

use ariadne::Color::Blue;
use ariadne::Color::Green;
use ariadne::Color::Magenta;
use ariadne::Color::Red;
use ariadne::Fmt as _;
use panko_lex::EncodingPrefix;
use panko_lex::Loc;
use panko_lex::Token;
use panko_parser as cst;
use panko_parser::BinOp;
use panko_parser::StorageClassSpecifier;
use panko_parser::StructKind;
use panko_report::Report;
use panko_report::Sliced as _;

use super::ConversionKind;
use super::QualifiedType;
use super::Reference;
use super::Type;
use super::Typeck;
use super::TypedExpression;
use crate::ItertoolsExt as _;
use crate::scope;
use crate::scope::Designator;
use crate::scope::Linkage;
use crate::ty::ArrayType;
use crate::ty::ParameterDeclaration;
use crate::ty::Struct;
use crate::ty::subobjects::SubobjectIterator;
use crate::typecheck::Member;
use crate::typecheck::constexpr;

#[derive(Debug, Report)]
#[exit_code(1)]
pub(super) enum Diagnostic<'a> {
    #[error("redeclaration of `{at}` with different type: `{original_ty}` vs. `{new_ty}`")]
    #[with(original_ty = previous_definition.ty, new_ty = at.ty)]
    #[diagnostics(
        previous_definition(colour = Blue, label = "previously declared here with type `{original_ty}`"),
        at(colour = Red, label = "new declaration with different type `{new_ty}`"),
    )]
    AlreadyDefinedWithDifferentType {
        at: Reference<'a>,
        previous_definition: Reference<'a>,
    },

    #[error("cannot declare variable `{at}` with incomplete type `{ty}`")]
    #[with(ty = at.ty)]
    #[diagnostics(at(colour = Red, label = "declared here"))]
    VariableWithIncompleteType { at: Reference<'a> },

    #[error("cannot declare function parameter `{at}` with incomplete type `{ty}`")]
    #[with(ty = at.ty)]
    #[diagnostics(at(colour = Red, label = "parameter declared here"))]
    ParameterWithIncompleteType {
        at: ParameterDeclaration<'a, Typeck>,
    },

    #[error("array with incomplete element type `{at}`")]
    #[diagnostics(at(colour = Red, label = "array element types must be complete"))]
    ArrayWithIncompleteType { at: QualifiedType<'a> },

    #[error("arrays of functions are not allowed")]
    #[diagnostics(at(colour = Red, label = "element type is `{at}`"))]
    ArrayOfFunctions { at: QualifiedType<'a> },

    #[error("invalid function return type `{at}`")]
    #[diagnostics(at(colour = Red, label = "declaration here"))]
    InvalidFunctionReturnType { at: QualifiedType<'a> },

    // TODO: types should be printed in C syntax, not in their SExpr debug repr
    #[error("invalid {kind} conversion from `{from_ty}` to `{to_ty}`")]
    #[diagnostics(at(colour = Red, label = "this is of type `{from_ty}`, which cannot be {kind}ly converted to `{to_ty}`"))]
    #[with(from_ty = from_ty.fg(Blue), to_ty = to_ty.fg(Magenta))]
    InvalidConversion {
        at: TypedExpression<'a>,
        from_ty: Type<'a>,
        to_ty: Type<'a>,
        kind: ConversionKind,
    },

    #[error("implicit conversion from `{from_ty}` to `{to_ty}` drops qualifiers")]
    #[diagnostics(at(colour = Red, label = "this is of type `{from_ty}`, which is more qualified than `{to_ty}`"))]
    #[with(from_ty = from_ty.fg(Blue), to_ty = to_ty.fg(Magenta))]
    ImplicitConversionDropsQualifiers {
        at: TypedExpression<'a>,
        from_ty: Type<'a>,
        to_ty: Type<'a>,
    },

    #[error("invalid non-scalar cast from `{from_ty}` to `{target_ty}`")]
    #[diagnostics(
        at(colour = Blue, label = "this is of type `{from_ty}`"),
        target_ty(colour = Red, label = "type `{target_ty}` is not a scalar or `void`"),
    )]
    #[with(from_ty = from_ty.fg(Blue))]
    NonScalarCast {
        at: TypedExpression<'a>,
        from_ty: Type<'a>,
        target_ty: QualifiedType<'a>,
    },

    #[error(
        "`{at}` statement without value in non-`void` function `{name}` returning `{return_ty}`"
    )]
    #[diagnostics(
        at(colour = Red, label = "`{at}` statement here"),
        function(colour = Blue, label = "function `{name}` declared here"),
    )]
    #[with(
        name = function.reference,
        return_ty = function.return_ty(),
    )]
    ReturnWithoutValueInNonVoidFunction {
        at: Token<'a>,
        function: scope::FunctionDefinition<'a>,
    },

    #[error("cannot assign to `{const_}` value `{decl}`")]
    #[diagnostics(
        at(colour = Red, label = "this value is `{const_}`"),
        decl(colour = Blue, label = "note: `{decl}` declared here")
    )]
    #[with(const_ = "const".fg(Red))]
    AssignmentToConstName {
        at: &'a TypedExpression<'a>,
        decl: Reference<'a>,
    },

    #[error("cannot assign to `{const_}` expression")]
    #[diagnostics(
        at(colour = Red, label = "this value is `{const_}`"),
    )]
    #[with(const_ = "const".fg(Red))]
    AssignmentToConst { at: &'a TypedExpression<'a> },

    #[error("cannot assign to this expression because it is not an lvalue")]
    #[diagnostics(at(colour = Red, label = "this expression is not an lvalue"))]
    AssignmentToNonLValue { at: &'a TypedExpression<'a> },

    #[error("dereference of pointer to incomplete type `{pointee_ty}`")]
    #[diagnostics(at(colour = Red, label = "this expression has type `{ty}`"))]
    #[with(ty = at.ty.ty, pointee_ty = pointee_ty.fg(Red))]
    DerefOfPointerToIncompleteType {
        at: TypedExpression<'a>,
        pointee_ty: QualifiedType<'a>,
    },

    #[error("invalid application of `{op}` to {kind} `{ty}`")]
    #[diagnostics(
        op(colour = Red),
        at(colour = Red, label = "in this expression"),
    )]
    #[with(ty = ty.fg(Blue))]
    InvalidSizeofOrAlignof {
        op: Token<'a>,
        at: scope::Expression<'a>,
        kind: &'static str,
        ty: QualifiedType<'a>,
    },

    #[error("cannot take address of this expression because it is {reason}")]
    #[diagnostics(at(colour = Red, label = "this expression is {reason}"))]
    #[with(reason = reason.fg(Red))]
    CannotTakeAddress {
        at: TypedExpression<'a>,
        reason: &'a str,
    },

    #[error("cannot dereference this expression of type `{ty}` (pointer or array type required)")]
    #[diagnostics(operand(colour = Red, label = "in this expression"), at(colour = Blue))]
    #[with(ty = operand.ty)]
    CannotDeref {
        at: scope::Expression<'a>,
        operand: TypedExpression<'a>,
    },

    #[error(
        "cannot apply {operator_name} operator to expression with type `{ty}` ({expected_ty} type required)"
    )]
    #[diagnostics(at(colour = Red, label = "in this expression"))]
    #[with(
        ty = ty.fg(Red),
        operator_name = operator_name.fg(Red),
        expected_ty = expected_ty.fg(Blue),
    )]
    InvalidOperandForUnaryOperator {
        at: scope::Expression<'a>,
        ty: QualifiedType<'a>,
        operator_name: &'a str,
        expected_ty: &'a str,
    },

    #[error("duplicate `{at}` association in {generic} selection")]
    #[diagnostics(
        generic(colour = Green, label = "in this {generic} selection"),
        previous_default(colour = Blue, label = "first `{previous_default}` here"),
        at(colour = Red, label = "duplicate `{at}`"),
    )]
    GenericWithDuplicateDefault {
        at: Token<'a>,
        previous_default: Token<'a>,
        generic: Token<'a>,
    },

    #[error("duplicate association for type `{at}` in {generic} selection")]
    #[diagnostics(
        generic(colour = Green, label = "in this {generic} selection"),
        previous(colour = Blue, label = "previous association for `{previous}` here"),
        at(colour = Red, label = "this type is duplicated in this {generic} selection"),
    )]
    GenericWithDuplicateType {
        at: QualifiedType<'a>,
        previous: QualifiedType<'a>,
        generic: Token<'a>,
    },

    #[error("controlling expression does not match any type in this {generic} selection")]
    #[diagnostics(
        at(colour = Red, label = "controlling expression has type `{ty}`"),
        expr(colour = Blue, label = "in this {generic} selection"),
    )]
    #[with(ty = at.ty.ty, generic = "_Generic".fg(Blue))]
    GenericWithoutMatch {
        at: TypedExpression<'a>,
        expr: scope::Expression<'a>,
    },

    #[error(
        "the type of a {generic} association shall be a complete object type other than a variably modified type"
    )]
    #[diagnostics(
        generic(colour = Green, label = "in this {generic} selection"),
        at(colour = Red, label = "this type is not allowed in a {generic} association"),
    )]
    GenericWithInvalidType {
        at: QualifiedType<'a>,
        generic: Token<'a>,
    },

    #[error("subtraction between pointers of incompatible types `{lhs_ty}` and `{rhs_ty}`")]
    #[diagnostics(
        lhs(colour = Blue, label = "this is of type `{lhs_ty}`"),
        at(colour = Red),
        rhs(colour = Magenta, label = "this is of type `{rhs_ty}`"),
    )]
    #[with(lhs_ty = lhs.ty, rhs_ty = rhs.ty)]
    PtrDiffIncompatiblePointeeTypes {
        at: Token<'a>,
        lhs: TypedExpression<'a>,
        rhs: TypedExpression<'a>,
    },

    #[error("{kind} operator expects a scalar value as operand")]
    #[diagnostics(at(colour = Red, label = "this is of type `{ty}`"), expr(colour = Blue))]
    #[with(ty = at.ty, kind = kind.fg(Blue))]
    ScalarExpected {
        at: TypedExpression<'a>,
        expr: scope::Expression<'a>,
        kind: &'a str,
    },

    #[error("`{introducer}` statement requires a scalar value as condition")]
    #[diagnostics(
        at(colour = Red, label = "this is of type `{ty}`"),
        introducer(colour = Blue, label = "in this `{introducer}` statement"),
    )]
    #[with(ty = at.ty)]
    ScalarExpectedInStmt {
        at: TypedExpression<'a>,
        introducer: &'a Token<'a>,
    },

    #[error("invalid operands to binary operator `{op_token}`")]
    #[diagnostics(
        lhs(colour = Blue, label = "this is of type `{lhs_ty}`"),
        // TODO: include message showing what was expected
        at(colour = Red),
        rhs(colour = Magenta, label = "this is of type `{rhs_ty}`"),
    )]
    #[with(op_token = at.token, lhs_ty = lhs.ty, rhs_ty = rhs.ty)]
    InvalidOperandsForBinaryOperator {
        at: BinOp<'a>,
        lhs: TypedExpression<'a>,
        rhs: TypedExpression<'a>,
    },

    #[error(
        "invalid pointer arithmetic `{op_token}` on a pointer to incomplete type `{pointee_ty}`"
    )]
    #[diagnostics(
        lhs(colour = Blue, label = "this is of type `{lhs_ty}`"),
        at(colour = Red),
        rhs(colour = Magenta, label = "this is of type `{rhs_ty}`"),
    )]
    #[with(op_token = at.token, lhs_ty = lhs.ty, rhs_ty = rhs.ty, pointee_ty = pointee_ty.fg(Red))]
    PointerArithmeticWithIncompletePointee {
        at: BinOp<'a>,
        pointee_ty: QualifiedType<'a>,
        lhs: TypedExpression<'a>,
        rhs: TypedExpression<'a>,
    },

    #[error("functions must have a body, not an initialiser")]
    #[diagnostics(
        ty(colour = Blue, label = "in this function definition"),
        at(colour = Red, label = "functions must have a body (or remove this to declare the function)"),
    )]
    IllegalInitialiserForFunction {
        at: TypedExpression<'a>,
        ty: QualifiedType<'a>,
    },

    #[error("comparison of pointers to incompatible types")]
    #[diagnostics(
        lhs(colour = Blue, label = "this is of type `{lhs_ty}`"),
        at(colour = Red, label = "pointer comparisons are only allowed between pointers to compatible types"),
        rhs(colour = Magenta, label = "this is of type `{rhs_ty}`"),
    )]
    #[with(lhs_ty = lhs.ty.ty, rhs_ty = rhs.ty.ty)]
    IncompatibleTypesInPtrCmp {
        lhs: TypedExpression<'a>,
        at: Token<'a>,
        rhs: TypedExpression<'a>,
    },

    #[error("pointers to non-object types cannot be compared with `{at}`")]
    #[diagnostics(
        lhs(colour = Blue, label = "this is of type `{lhs_ty}`"),
        at(colour = Red, label = "relational pointer comparisons are only allowed between pointers to object types"),
        rhs(colour = Magenta, label = "this is of type `{rhs_ty}`"),
    )]
    #[with(lhs_ty = lhs.ty.ty, rhs_ty = rhs.ty.ty)]
    RelationalPtrCmpWithPointerToNonObject {
        lhs: TypedExpression<'a>,
        at: Token<'a>,
        rhs: TypedExpression<'a>,
    },

    #[error("`{op}` can only be applied to arrays, not `{ty}`")]
    #[diagnostics(
        op(colour = Blue),
        at(colour = Red, label = "this expression is of type `{ty}`"),
    )]
    #[with(ty = at.ty)]
    InvalidLengthof {
        op: Token<'a>,
        at: TypedExpression<'a>,
    },

    #[error("`{op}` can only be applied to arrays, not `{at}`")]
    #[diagnostics(
        op(colour = Blue),
        at(colour = Red, label = "this type is `{at}`"),
    )]
    InvalidLengthofTy {
        op: Token<'a>,
        at: QualifiedType<'a>,
    },

    #[error(
        "`{op}` can only be applied to arrays of known length, but the operand has type `{ty}`"
    )]
    #[diagnostics(
        op(colour = Blue),
        at(colour = Red, label = "the type of this is `{ty}`, which has unknown length"),
    )]
    #[with(ty = at.ty)]
    LengthofOfArrayOfUnknownLength {
        op: Token<'a>,
        at: TypedExpression<'a>,
    },

    #[error("`{op}` can only be applied to arrays of known length")]
    #[diagnostics(
        op(colour = Blue),
        at(colour = Red, label = "`{at}` has unknown length"),
    )]
    LengthofOfArrayTyOfUnknownLength {
        op: Token<'a>,
        at: QualifiedType<'a>,
    },

    #[error(
        "argument count mismatch: too {determiner} arguments to function call (expected {at_least}{expected} but got {actual})"
    )]
    #[diagnostics(
        at(colour = Red, label = "this callee expects {at_least}{expected} argument{maybe_plural_s}"),
    )]
    #[with(
        at_least = if *is_varargs { "at least " } else { "" },
        determiner = if expected > actual { "few" } else { "many" },
        maybe_plural_s = if *expected != 1 { "s" } else { "" },
        expected = expected.fg(Blue),
        actual = actual.fg(Red),
    )]
    ArityMismatch {
        at: TypedExpression<'a>,
        expected: usize,
        actual: usize,
        is_varargs: bool,
    },

    #[error(
        "value of type `{ty}` is not callable because it is not a function or function pointer"
    )]
    #[diagnostics(at(colour = Red, label = "this is not callable because it is of type `{ty}`"))]
    #[with(ty = at.ty)]
    Uncallable { at: TypedExpression<'a> },

    #[error("empty arrays are not allowed")]
    #[diagnostics(
        at(colour = Red, label = "this array is declared as empty"),
    )]
    EmptyArray { at: QualifiedType<'a> },

    #[error("array with negative length")]
    #[diagnostics(at(colour = Red, label = "this length is negative: `{length}`"))]
    #[with(length = length.fg(Red))]
    ArrayLengthNegative {
        at: TypedExpression<'a>,
        length: i64,
    },

    #[error("excess element in {kind} initialiser")]
    #[with(
        name = reference.name.fg(Blue),
        ty = reference.ty.fg(Blue),
        kind = iterator.kind(),
        help = match iterator {
            SubobjectIterator::Scalar { .. } => format!("`{name}`’s type `{ty}` is scalar"),
            SubobjectIterator::Array { ty, index, offset: _ } => {
                let ty = ty.fg(Blue);
                // trying to get the non-existing element increments the index, so we undo this
                // here
                let index = index.strict_sub(1).fg(Red);
                format!("trying to initialise element at index {index} for `{ty}`")
            }
            SubobjectIterator::Struct { ty, index, offset: _, is_empty: _ } => {
                let ty = Type::Struct(Struct::Complete(*ty)).fg(Blue);
                // trying to get the non-existing element increments the index, so we undo this
                // here
                let index = index.strict_sub(1).fg(Red);
                format!("trying to initialise element at index {index} for `{ty}`")
            }
        },
    )]
    #[diagnostics(
        reference(colour = Blue, label = "while initialising this variable"),
        at(colour = Red, label = "{help}"),
    )]
    ExcessInitialiser {
        at: scope::Initialiser<'a>,
        reference: Reference<'a>,
        iterator: SubobjectIterator<'a>,
    },

    #[error("no such subobject while initialising object of type `{ty}`")]
    #[diagnostics(
        reference(colour = Blue, label = "while initialising this variable"),
        at(colour = Red, label = "no such subobject"),
    )]
    #[with(
        ty = match iterator {
            SubobjectIterator::Scalar { ty, .. } => *ty,
            SubobjectIterator::Array { .. } => unreachable!(),
            SubobjectIterator::Struct { ty, .. } => Type::Struct(Struct::Complete(*ty)),
        }.fg(Blue),
    )]
    NoSuchSubobject {
        at: Designator<'a>,
        reference: Reference<'a>,
        iterator: SubobjectIterator<'a>,
    },

    #[error("negative index in designated initialiser")]
    #[diagnostics(at(colour = Red, label = "this index expression evaluates to `{index}`"))]
    #[with(index = index.fg(Red))]
    NegativeSubobjectIndex { at: Designator<'a>, index: i64 },

    #[error("empty character constant")]
    #[diagnostics(at(colour = Red, label = "this character constant is empty"))]
    EmptyCharConstant { at: Token<'a> },

    #[error("{kind} character constant may not contain multiple characters")]
    #[diagnostics(at(colour = Red, label = "this character constant contains {len} characters"))]
    #[with(
        kind = prefix.encoding(),
        len = len.fg(Red),
    )]
    UnicodeCharConstantWithMoreThanOneCharacter {
        at: Token<'a>,
        prefix: EncodingPrefix,
        len: usize,
    },

    #[error(
        "{kind} character constant contains character that is not encodable in a single {kind} code unit"
    )]
    #[diagnostics(
        at(
            colour = Red,
            label = "`{char}` (U+{codepoint:X}) is encoded as {len} code units in {kind}",
        ),
    )]
    #[with(
        kind = prefix.encoding(),
        codepoint = u32::from(*char),
        char = char.fg(Red),
        len = len.fg(Red),
    )]
    UnicodeCharLiteralNotEncodableInSingleCodeUnit {
        at: Token<'a>,
        char: char,
        len: usize,
        prefix: EncodingPrefix,
    },

    #[error("array of inappropriate type `{actual_ty}` initialised by string literal")]
    #[diagnostics(
        actual_ty(colour = Red, label = "this is an array of `{element_ty}`"),
        at(
            colour = Red,
            label = "this is a {kind} string literal, which can only initialise arrays of {expected_tys}",
        ),
    )]
    #[with(
        expected_tys = expected_tys.iter().map(|ty| format!("`{}`", ty.fg(Blue))).join_end(", ", " or "),
        element_ty = actual_ty.ty.ty,
    )]
    ArrayInitialisationByStringLiteralTypeMismatch {
        at: scope::Expression<'a>,
        kind: &'a str,
        expected_tys: &'a [Type<'a>],
        actual_ty: ArrayType<'a, Typeck>,
    },

    #[error("cannot initialise variable of {kind} type `{ty}`")]
    #[diagnostics(
        ty(colour = Blue, label = "`{ty}` is {article}{kind}{specifier}"),
        at(colour = Red, label = "cannot initialise variable of {kind} type"),
        reference(colour = Magenta, label = "while defining this variable"),
    )]
    #[with(
        ty = &reference.ty,
        (article, kind, specifier) = describe_ty_completeness(ty),
    )]
    BracedInitOfInvalidType {
        at: scope::Initialiser<'a>,
        reference: Reference<'a>,
    },

    #[error("incompatible operand types in conditional expression{note}")]
    #[diagnostics(
        at(colour = Blue),
        then(colour = Red, label = "this is of type `{then_ty}`"),
        or_else(colour = Magenta, label = "this is of type `{or_else_ty}`"),
    )]
    #[with(
        then_ty = then.ty.ty,
        or_else_ty = or_else.ty.ty,
        note = match note {
            Some(note) => format!(" {note}"),
            None => String::from(""),
        },
    )]
    ConditionalExprOperandTypesIncompatible {
        at: Token<'a>,
        note: Option<&'a str>,
        then: TypedExpression<'a>,
        or_else: TypedExpression<'a>,
    },

    #[error("redeclaration of type alias `{name}` with different type")]
    #[with(
        ty = at.ty,
        name = at.name,
    )]
    #[diagnostics(
        previously_declared_as(
            colour = Blue,
            label = "previously declared as `{previously_declared_as}` here",
        ),
        at(colour = Red, label = "redeclared as different type `{ty}` here"),
    )]
    TypedefRedeclared {
        at: scope::Typedef<'a>,
        previously_declared_as: scope::QualifiedType<'a>,
    },

    #[error(
        "declaration of `{at}` at block scope with {linkage} linkage cannot have an initialiser"
    )]
    #[diagnostics(
        initialiser(colour = Red, label = "the declaration of `{at}` has an initialiser ..."),
        storage_class_loc(colour = Magenta, label = "... and linkage"),
        at(colour = Blue),
    )]
    #[with(linkage = linkage.str().unwrap_or_default().fg(Magenta))]
    BlockScopeVariableWithLinkageAndInitialiser {
        at: Reference<'a>,
        initialiser: &'a scope::Initialiser<'a>,
        linkage: Linkage,
        storage_class_loc: Loc<'a>,
    },

    #[error("function declared at block scope cannot have a storage class other than `extern`")]
    #[diagnostics(
        at(colour = Blue, label = "in the declaration of `{at}`"),
        storage_class(colour = Red, label = "help: remove this `{storage_class}`"),
    )]
    BlockScopeFunctionWithInvalidStorageClass {
        at: Reference<'a>,
        storage_class: StorageClassSpecifier<'a>,
    },

    #[error("`{name}` redeclared as {new_linkage} but was originally declared as {old_linkage}")]
    #[diagnostics(
        previous_definition(colour = Blue, label = "previously declared here as {old_linkage}"),
        at(colour = Red, label = "{new_linkage} declaration here"),
    )]
    #[with(
        name = previous_definition.name,
        old_linkage = previous_definition.linkage_staticness_as_str(),
        new_linkage = at.linkage_staticness_as_str(),
    )]
    RedeclaredWithDifferentLinkage {
        at: Reference<'a>,
        previous_definition: Reference<'a>,
    },

    #[error("control flow returned from function `{function}` declared `{noreturn}`")]
    #[diagnostics(
        at(colour = Red, label = "this `{at}` statement was executed"),
        noreturn(colour = Magenta, label = "declared as `{noreturn}` here"),
        function(colour = Blue, label = "in function `{function}`")
    )]
    ReturnFromNoreturnFunction {
        at: Token<'a>,
        noreturn: cst::FunctionSpecifier<'a>,
        function: scope::Reference<'a>,
    },

    #[error("{kind} struct member `{at}` of type `{ty}`")]
    #[diagnostics(
        ty(colour = Red, label = "`{ty}` is {article}{kind}, but members must be of complete object type"),
        at(colour = Blue, label = "in this member declaration"),
    )]
    #[with(
        (article, kind, _) = describe_ty_completeness(ty),
        kind = kind.fg(Red),
    )]
    IncompleteOrNonObjectStructMember {
        at: scope::Member<'a>,
        ty: QualifiedType<'a>,
    },

    #[error("member access on {kind} type `{ty}`")]
    #[with(ty = ty.fg(Red))]
    #[diagnostics(
        at(colour = Red, label = "this expression has {kind} type `{ty}`"),
        member(colour = Blue),
    )]
    MemberAccessOnIncompleteOrNonStruct {
        at: Loc<'a>,
        ty: QualifiedType<'a>,
        member: Token<'a>,
        kind: &'a str,
    },

    #[error("`typeof{unqual}` cannot be applied to bitfields")]
    #[diagnostics(
        at(colour = Red, label = "this expression designates a bitfield"),
    )]
    #[with(unqual = unqual.then_some("_unqual").unwrap_or_default())]
    TypeofOfBitfield {
        at: TypedExpression<'a>,
        unqual: bool,
    },

    #[error("bitfields must have integral type, not `{ty}`")]
    #[diagnostics(
        at(colour = Magenta, label = "in this member declaration"),
        ty(colour = Red, label = "`{ty}` is not an integral type"),
        width(colour = Blue, label = "bitfield declaration here"),
    )]
    NonintegralBitfield {
        at: scope::Member<'a>,
        ty: QualifiedType<'a>,
        width: TypedExpression<'a>,
    },

    #[error("bitfield of {width} bits does not fit in type `{ty}` of size {ty_size} bits")]
    #[diagnostics(
        at(colour = Red, label = "too large for type `{ty}`"),
        name(colour = Blue),
        ty(colour = Magenta, label = "this has size `{ty_size}` bits"),
    )]
    #[with(
        ty_size = ty.ty.max_bitfield_size(),
        width = width.fg(Red),
    )]
    BitfieldTooWide {
        at: TypedExpression<'a>,
        width: u64,
        ty: QualifiedType<'a>,
        name: scope::Member<'a>,
    },

    #[error("negative bitfield width")]
    #[diagnostics(at(colour = Red, label = "this width is negative: `{width}`"))]
    #[with(width = width.fg(Red))]
    BitfieldWidthNegative { at: TypedExpression<'a>, width: i64 },

    #[error("zero-width bitfields must be unnamed")]
    #[diagnostics(
        at(colour = Red, label = "this bitfield must not have a name"),
        width(colour = Blue, label = "declared as zero-width here"),
    )]
    NamedZeroWidthBitfield {
        at: Token<'a>,
        width: TypedExpression<'a>,
    },

    #[error("struct member declared with an abstract declarator")]
    #[diagnostics(at(colour = Red, label = "in this declaration"))]
    MemberWithAbstractDeclarator { at: QualifiedType<'a> },

    #[error("duplicate member declaration for `{name}`")]
    #[diagnostics(
        at(colour = Red, label = "duplicate declaration"),
        previous_decl(colour = Blue, label = "previously declared here"),
    )]
    #[with(name = at.name)]
    MemberRedeclared {
        at: Member<'a, Typeck>,
        previous_decl: Member<'a, Typeck>,
    },

    #[error("cannot apply `{offsetof}` to bitfield member `{at}`")]
    #[diagnostics(
        at(colour = Red, label = "`{at}` is a bitfield member of `{ty}`"),
        ty(colour = Magenta),
    )]
    #[with(offsetof = "offsetof".fg(Blue))]
    OffsetofBitfield {
        at: Token<'a>,
        ty: QualifiedType<'a>,
    },

    #[error("index `{index}` is out of bounds for array of type `{ty}`")]
    #[diagnostics(at(colour = Red, label = "this evaluates to `{index}`"), ty(colour = Blue))]
    #[with(index = constexpr::eval(at).into_integral().unwrap().fg(Red))]
    OffsetofOutOfBounds {
        at: TypedExpression<'a>,
        ty: QualifiedType<'a>,
    },

    #[error("cannot use {kind} operator on non-array type `{ty}`")]
    #[diagnostics(
        at(colour = Red, label = "{kind} operator used here"),
        ty(colour = Blue, label = "`{ty}` is not an array"),
    )]
    #[with(kind = kind.fg(Red))]
    OffsetofNonArraySubscript {
        at: Loc<'a>,
        ty: QualifiedType<'a>,
        kind: &'a str,
    },

    #[error("{kind} type `{ty}` does not have a member named `{at}`")]
    #[diagnostics(
        at(colour = Red, label = "this member does not exist"),
        lhs(colour = Blue, label = "this expression has type `{ty}`"),
    )]
    #[with(ty = ty.fg(Blue))]
    NoSuchMember {
        at: Token<'a>,
        lhs: Loc<'a>,
        ty: QualifiedType<'a>,
        kind: StructKind,
    },

    // TODO: include `enum` definition
    #[error("nonintegral fixed underlying type `{ty}`")]
    #[diagnostics(
        at(colour = Red, label = "this type `{ty}` is not integral"),
    )]
    #[with(ty = ty.fg(Red))]
    NonintegralUnderlyingType {
        at: &'a scope::QualifiedType<'a>,
        ty: Type<'a>,
    },

    #[error("enumerator value `{value}` is out of range for type `{ty}`")]
    #[diagnostics(at(colour = Red, label = "in the definition of enumerator `{name}`"))]
    #[with(value = value.fg(Red), ty = ty.fg(Blue), name = at.name)]
    EnumeratorValueOutOfRange {
        at: scope::Enumerator<'a>,
        value: constexpr::Integral,
        ty: Type<'a>,
    },

    #[error("static assertion failed{msg}")]
    #[diagnostics(at(colour = Red, label = "this assertion failed"), static_assert(colour = Blue))]
    #[with(msg = msg.map_or_default(|msg| format!(": {msg}")))]
    StaticAssertionFailed {
        at: TypedExpression<'a>,
        static_assert: Token<'a>,
        msg: Option<&'a ByteStr>,
    },

    #[error("cannot infer type of variable without initialiser")]
    #[diagnostics(
        at(colour = Red, label = "type inferred here"),
        reference(colour = Blue, label = "in the declaration of `{reference}`"),
    )]
    TypeInferenceWithoutInitialiser {
        at: Loc<'a>,
        reference: scope::Reference<'a>,
    },

    #[error("cannot infer type of variable with braced initialisation")]
    #[diagnostics(
        at(colour = Magenta, label = "type inferred here"),
        reference(colour = Blue, label = "in the declaration of `{reference}`"),
        initialiser(colour = Red, label = "braced initialisation here"),
    )]
    TypeInferenceWithBracedInitialiser {
        at: Loc<'a>,
        reference: scope::Reference<'a>,
        initialiser: &'a scope::Initialiser<'a>,
    },

    #[error("cannot use `{at}` in its own initialiser with `{auto}` type inference")]
    #[diagnostics(
        at(colour = Red, label = "`{at}` used here in its own initialiser"),
        decl_loc(colour = Blue, label = "in the declaration of `{decl_loc}`"),
        auto(colour = Magenta, label = "type inferred here"),
    )]
    TypeInferenceUseOfDeclaredVariable {
        at: scope::Reference<'a>,
        decl_loc: Loc<'a>,
        auto: Loc<'a>,
    },
}

fn describe_ty_completeness(ty: &QualifiedType) -> (&'static str, &'static str, &'static str) {
    match ty.ty {
        ty if !ty.is_complete() => ("", "incomplete", ""),
        Type::Function(_) => ("a ", "function", " type"),
        _ => unreachable!(),
    }
}
