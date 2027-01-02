#![feature(byte_str)]
#![feature(impl_trait_in_assoc_type)]
#![feature(try_blocks)]
#![feature(unqualified_local_imports)]

use std::borrow::Cow;
use std::byte_str::ByteStr;
use std::byte_str::ByteString;
use std::fmt;
use std::fmt::Display;
use std::fmt::Write as _;
use std::mem;
use std::ops::ControlFlow;

use indexmap::IndexMap;
use indexmap::IndexSet;
use itertools::Itertools as _;
use panko_lex::Loc;
use panko_parser::BinOpKind;
use panko_parser::Comparison;
use panko_parser::LogicalOpKind;
use panko_parser::ast::Signedness;
use panko_report::Report;
use panko_sema::layout::CompoundStatement;
use panko_sema::layout::Declaration;
use panko_sema::layout::Expression;
use panko_sema::layout::ExternalDeclaration;
use panko_sema::layout::FunctionDefinition;
use panko_sema::layout::Initialiser;
use panko_sema::layout::Layout;
use panko_sema::layout::LayoutedExpression;
use panko_sema::layout::Reference;
use panko_sema::layout::Return;
use panko_sema::layout::Slot;
use panko_sema::layout::Statement;
use panko_sema::layout::Subobject;
use panko_sema::layout::SubobjectInitialiser;
use panko_sema::layout::TranslationUnit;
use panko_sema::layout::Type;
use panko_sema::layout::Varargs;
use panko_sema::scope::BuiltinName;
use panko_sema::scope::BuiltinNameKind;
use panko_sema::scope::Linkage;
use panko_sema::scope::RefKind;
use panko_sema::ty::Arithmetic;
use panko_sema::ty::ArrayType;
use panko_sema::ty::Class;
use panko_sema::ty::Complete;
use panko_sema::ty::PairKind;
use panko_sema::ty::Struct;
use panko_sema::typecheck::ArrayLength;
use panko_sema::typecheck::Bitfield;
use panko_sema::typecheck::Chunk;
use panko_sema::typecheck::Member;
use panko_sema::typecheck::MemberKind;
use panko_sema::typecheck::Target;
use panko_sema::typecheck::Value;

use crate::Register::*;
use crate::lineno::Linenos;
use crate::operand::AsOperand;
use crate::operand::Index;
use crate::operand::Memory;
use crate::operand::Offset;
use crate::operand::Operand;

mod lineno;
mod operand;

const MAX_IMUL_IMMEDIATE: u64 = 2_u64.pow(31);
#[expect(
    clippy::as_conversions,
    reason = "conversion using `From` not allowed in `const`"
)]
const MAX_ADDRESS_OFFSET: u64 = u32::MAX as _;
const ARGUMENT_REGISTERS: [Register; 6] = [Rdi, Rsi, Rdx, Rcx, R8, R9];

struct ByValue<T>(T);

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
#[repr(u8)]
enum Register {
    Rax,
    Rcx,
    Rsp,
    Rdi,
    Rsi,
    Rdx,
    R8,
    R9,
    R10,
    R11,
    Rip,
}

impl Display for Register {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = match self {
            Rax => "rax",
            Rcx => "rcx",
            Rsp => "rsp",
            Rdi => "rdi",
            Rsi => "rsi",
            Rdx => "rdx",
            R8 => "r8",
            R9 => "r9",
            R10 => "r10",
            R11 => "r11",
            Rip => "rip",
        };
        write!(f, "{s}")
    }
}

#[derive(Debug, Copy, Clone)]
struct TypedRegister<'a, 'b> {
    ty: &'b Type<'a>,
    register: Register,
}

impl Register {
    const fn byte<'a, 'b>(self) -> TypedRegister<'a, 'b> {
        self.with_size(1)
    }

    fn with_ty<'a, 'b>(self, ty: &'b Type<'a>) -> TypedRegister<'a, 'b> {
        TypedRegister { ty, register: self }
    }

    fn typed<'a, 'b>(self, expr: &'b LayoutedExpression<'a>) -> TypedRegister<'a, 'b> {
        TypedRegister { ty: &expr.ty.ty, register: self }
    }

    const fn with_size<'a, 'b>(self, size: u64) -> TypedRegister<'a, 'b> {
        let ty = match size {
            1 => const { &Type::uchar() },
            2 => const { &Type::ushort() },
            4 => const { &Type::uint() },
            8 => const { &Type::size_t() },
            _ => unreachable!(),
        };
        TypedRegister { ty, register: self }
    }
}

impl Display for TypedRegister<'_, '_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let names = match self.register {
            Rax => ["al", "ax", "eax", "rax"],
            Rcx => ["cl", "cx", "ecx", "rcx"],
            Rsp => ["spl", "sp", "esp", "rsp"],
            Rdi => ["dil", "di", "edi", "rdi"],
            Rsi => ["sil", "si", "esi", "rsi"],
            Rdx => ["dl", "dx", "edx", "rdx"],
            R8 => ["r8b", "r8w", "r8d", "r8"],
            R9 => ["r9b", "r9w", "r9d", "r9"],
            R10 => ["r10b", "r10w", "r10d", "r10"],
            R11 => ["r11b", "r11w", "r11d", "r11"],
            Rip => ["there_is_no_8_bit_version_of_rip", "ip", "eip", "rip"],
        };
        let index = match self.ty.size() {
            1 => 0,
            2 => 1,
            4 => 2,
            8 => 3,
            _ => unreachable!(),
        };
        write!(f, "{}", names[index])
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct StaticId(u64);

impl Display for StaticId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, ".L.static.{}", self.0)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct LabelId(u64);

impl Display for LabelId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, ".L.{}", self.0)
    }
}

struct SubobjectAtReference<'a> {
    reference: Reference<'a>,
    subobject: Subobject<'a>,
}

impl<'a> SubobjectAtReference<'a> {
    fn slot(&self) -> Slot<'a> {
        self.reference.slot().offset(self.subobject.offset)
    }
}

#[derive(Debug)]
struct StaticInitialiser<'a>(Value<'a, Reference<'a>>);

impl<'a> From<&Initialiser<'a>> for StaticInitialiser<'a> {
    fn from(initialiser: &Initialiser<'a>) -> Self {
        match initialiser {
            Initialiser::Static { initialiser: _, value } => Self(*value),
            Initialiser::Braced { subobject_initialisers: _ } | Initialiser::Expression(_) =>
                unreachable!(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum ShouldZero {
    No,
    Yes,
}

trait HasType<'a> {
    fn ty(&self) -> &Type<'a>;
}

impl<'a> HasType<'a> for LayoutedExpression<'a> {
    fn ty(&self) -> &Type<'a> {
        &self.ty.ty
    }
}

impl<'a> HasType<'a> for Reference<'a> {
    fn ty(&self) -> &Type<'a> {
        &self.ty.ty
    }
}

struct InRegisters<'a, T> {
    item: &'a T,
    registers: &'static [Register],
}

struct OnStack<'a, T> {
    item: &'a T,
    eightbyte_index: u64,
}

fn compute_call_abi<'a, T>(
    return_ty: &Type,
    items: &'a [T],
) -> (Vec<InRegisters<'a, T>>, Vec<OnStack<'a, T>>)
where
    T: HasType<'a>,
{
    let argument_registers_used = match return_ty.try_classify() {
        Some(Class::Integer | Class::Pair(PairKind::Integer)) | None => 0,
        Some(Class::Memory) => 1,
    };
    let registers = &mut &ARGUMENT_REGISTERS[argument_registers_used..];
    let mut stack_eightbytes_used = 0;
    items
        .iter()
        .map(|item| {
            let mut pass_on_stack = || {
                let eightbyte_size = item.ty().eightbyte_size();
                let eightbyte_index = stack_eightbytes_used;
                stack_eightbytes_used += eightbyte_size;
                Err(OnStack { item, eightbyte_index })
            };

            let mut pass_in_registers = |register_count| {
                let registers = registers.split_off(..register_count)?;
                Some(Ok(InRegisters { item, registers }))
            };

            match item.ty().classify() {
                Class::Integer => pass_in_registers(1).unwrap_or_else(pass_on_stack),
                Class::Memory => pass_on_stack(),
                Class::Pair(PairKind::Integer) =>
                    pass_in_registers(2).unwrap_or_else(pass_on_stack),
            }
        })
        .partition_result()
}

struct TypedSlot<'a> {
    slot: Slot<'a>,
    ty: Type<'a>,
}

fn typed<'a>(slot: Slot<'a>, ty: Type<'a>) -> TypedSlot<'a> {
    TypedSlot { slot, ty }
}

#[derive(Debug, Default)]
struct Codegen<'a> {
    deferred_definitions: IndexMap<&'a str, (Linkage, Type<'a>, Option<StaticInitialiser<'a>>)>,
    defined: IndexSet<&'a str>,
    current_function: Option<&'a FunctionDefinition<'a>>,
    current_function_gp_offset: Option<u64>,
    code: String,
    strings: IndexMap<Cow<'a, ByteStr>, StaticId>,
    next_label_id: u64,
    debug: bool,
    linenos: Linenos<'a>,
    global_errors: Vec<&'a dyn Report>,
    inline_functions: IndexMap<&'a str, &'a FunctionDefinition<'a>>,
}

impl<'a> Codegen<'a> {
    fn block(&mut self, count: u64) {
        for _ in 0..count {
            self.code.push('\n');
        }
    }

    fn at(&mut self, loc: Loc<'a>) {
        if self.debug {
            let (file, line, column) = self.linenos.lookup(loc);
            self.directive_with_sep("loc", " ", &[&file, &line, &column]);
        }
    }

    fn directive(&mut self, name: &str, args: &[&dyn Display]) {
        self.directive_with_sep(name, ", ", args)
    }

    fn directive_with_sep(&mut self, name: &str, sep: &str, args: &[&dyn Display]) {
        // TODO: this leaves trailing spaces when the directive does not have args
        writeln!(
            self.code,
            ".{name:7}{}{}",
            if args.is_empty() { "" } else { " " },
            args.iter().format(sep),
        )
        .unwrap();
    }

    fn label(&mut self, name: impl Display) {
        writeln!(self.code, "{name}:").unwrap();
    }

    fn zero(&mut self, size: u64) {
        writeln!(self.code, "    .zero {size}").unwrap();
    }

    fn constant(&mut self, constant: &[u8]) {
        writeln!(self.code, "    .byte {}", constant.iter().format(", ")).unwrap();
    }

    fn string(&mut self, s: Cow<'a, ByteStr>) -> StaticId {
        let id = StaticId(self.strings.len().try_into().unwrap());
        *self.strings.entry(s).or_insert(id)
    }

    fn new_label(&mut self) -> LabelId {
        let id = self.next_label_id;
        self.next_label_id += 1;
        LabelId(id)
    }

    fn emit(&mut self, instr: &str) {
        writeln!(self.code, "    {instr}").unwrap();
    }

    fn emit_args(&mut self, instr: &str, operands: &[&dyn AsOperand]) {
        writeln!(
            self.code,
            "    {instr}{}{}",
            if operands.is_empty() { "" } else { " " },
            operands
                .iter()
                .map(|op| op.as_operand(try { self.current_function?.argument_area_size }))
                .format(", "),
        )
        .unwrap();
    }

    fn copy<'b>(&mut self, tgt: &dyn AsOperand<'b>, src: &dyn AsOperand<'b>) {
        let tgt = tgt.as_operand(try { self.current_function?.argument_area_size });
        let src = src.as_operand(try { self.current_function?.argument_area_size });
        let ty = tgt.ty();
        assert_eq!(ty, src.ty());
        if tgt == src {
            return;
        }
        match ty {
            Type::Arithmetic(_) | Type::Pointer(_) | Type::Nullptr => {
                self.emit_args("mov", &[&Rax.with_ty(ty), &src]);
                self.emit_args("mov", &[&tgt, &Rax.with_ty(ty)]);
            }
            Type::Array(_) | Type::Function(_) | Type::Void => unreachable!(),
            Type::Typeof { expr, unqual: _, allow_bitfields: _ } => match *expr {},
            Type::Struct(Struct::Incomplete { name: _, id: _, kind: _ }) =>
                unreachable!("incomplete"),
            Type::Struct(Struct::Complete(Complete { name: _, id: _, kind: _, members: _ })) =>
                self.memcpy(&tgt, &src, ty.size()),
        }
    }

    fn emit_pointer_offset(
        &mut self,
        operation: &str,
        pointee_size: u64,
        integral: &LayoutedExpression,
    ) {
        assert_eq!(integral.ty.ty, Type::ptrdiff_t());
        if pointee_size < MAX_IMUL_IMMEDIATE {
            self.emit_args("imul", &[&R10, integral, &pointee_size]);
        }
        else {
            self.emit_args("movabs", &[&R10, &pointee_size]);
            self.emit_args("imul", &[&R10, integral]);
        }
        self.emit_args(operation, &[&Rax, &R10]);
    }

    fn emit_error_output(&mut self, error: &dyn Report) {
        let id = self.string(ByteString(error.to_string().into_bytes()).into());
        self.emit_args("lea", &[&Rdi, &id]);
        self.emit("mov rsi, qword ptr [rip + stderr@gotpcrel]");
        self.emit("mov rsi, [rsi]");
        self.emit("call fputs@plt");
    }

    fn function_definition(
        &mut self,
        def: &'a FunctionDefinition<'a>,
        if_inline: impl FnOnce(&mut Self) -> ControlFlow<(), &'static str>,
    ) {
        let visibility = match def.reference.linkage() {
            Linkage::External => "globl",
            Linkage::Internal => "local",
            Linkage::None => unreachable!("functions always have linkage"),
            Linkage::Inline => match if_inline(self) {
                ControlFlow::Break(()) => return,
                ControlFlow::Continue(linkage) => linkage,
            },
        };
        self.block(2);
        self.directive("text", &[]);
        self.directive(visibility, &[&def.name()]);
        self.directive("type", &[&def.name(), &"@function"]);
        self.label(def.name());

        // TODO: should use the `def`’s `loc`
        self.at(def.reference.ty.loc());

        // check that rsp is correctly aligned
        self.emit("lea r10, [rsp + 8]");
        self.emit("and r10, 0xf");
        self.emit(&format!("jnz .L.{}.entry.sp_unaligned", def.name()));

        self.block(1);
        self.emit_args("sub", &[&Rsp, &def.stack_size]);
        self.current_function = Some(def);

        let return_ty = match def.reference.ty.ty {
            Type::Function(function_ty) => &function_ty.return_type.ty,
            _ => unreachable!(),
        };
        let (register_parameters, memory_parameters) = compute_call_abi(return_ty, def.params.0);

        let gp_registers_used = register_parameters
            .iter()
            .map(|InRegisters { item: _, registers }| registers.len())
            .sum::<usize>();
        let gp_offset = 8 * u64::try_from(gp_registers_used).unwrap();
        self.current_function_gp_offset = Some(gp_offset);

        match def.return_slot {
            Return::Void | Return::InRegisters(_) => (),
            Return::OnStack(reference) => self.emit_args("mov", &[&reference, &Rdi]),
        }

        if let Some(Varargs { reg_save_area }) = def.varargs {
            for (i, register) in ARGUMENT_REGISTERS.iter().enumerate() {
                let slot = reg_save_area.slot().offset(u64::try_from(i).unwrap() * 8);
                self.emit_args("mov", &[&typed(slot, Type::size_t()), register]);
            }
        }

        // Store the register-passed arguments first because copying the stack-passed ones clobbers
        // `rdi`, `rsi` and `rcx`.
        for InRegisters { item: param, registers } in register_parameters {
            self.store_from_registers(param.slot(), &param.ty.ty, registers);
        }

        for OnStack { item: param, eightbyte_index } in memory_parameters {
            let src =
                &Operand::stack_parameter_eightbyte(param.ty.ty, eightbyte_index, def.stack_size);
            self.copy(param, src)
        }

        self.compound_statement(def.body);
        assert_eq!(
            self.current_function.take().map(std::ptr::from_ref),
            Some(std::ptr::from_ref(def)),
            "`current_function` is not changed",
        );
        match def.noreturn {
            Some(_) => {
                // TODO: include error message like in explicit `return`
                self.emit("ud2");
            }
            None => {
                self.emit_args("add", &[&Rsp, &def.stack_size]);
                if def.is_main() {
                    self.emit("xor eax, eax");
                }
                self.emit("ret");
            }
        }

        self.block(1);
        self.label(format!(".L.{}.entry.sp_unaligned", def.name()));
        self.emit("int3");
        self.directive("size", &[&def.name(), &format!(".-{}", def.name())])
    }

    fn object_definition(
        &mut self,
        name: &str,
        linkage: Linkage,
        ty: Type,
        initialiser: Option<StaticInitialiser<'a>>,
    ) {
        let size = match ty {
            // TODO: assert that this only happens in tentative definitions
            // TODO: gcc and clang warn in this case
            Type::Array(ArrayType { ty, length: ArrayLength::Unknown, loc: _ }) => ty.ty.size(),
            _ => ty.size(),
        };

        let visibility = match linkage {
            Linkage::External => "globl",
            Linkage::Internal => "local",
            Linkage::None => "local",
            Linkage::Inline => unreachable!("only functions can be `inline`"),
        };
        self.block(2);
        self.directive(visibility, &[&name]);
        self.directive("data", &[]);
        self.directive("type", &[&name, &"@object"]);
        self.directive("size", &[&name, &size]);
        self.directive("align", &[&ty.align()]);
        self.label(name);
        match initialiser {
            Some(StaticInitialiser(Value::Chunks { chunks })) =>
                for chunk in chunks {
                    match chunk {
                        Chunk::Literal(bytes) => match bytes.iter().all(|&b| b == 0) {
                            true => self.zero(bytes.len().try_into().unwrap()),
                            false => self.constant(bytes),
                        },
                        Chunk::Address { target, offset } => match target {
                            Target::Reference(reference) => match reference.slot() {
                                Slot::Static(name) =>
                                    writeln!(self.code, "    .quad {name} + {offset}").unwrap(),
                                Slot::Automatic(_) | Slot::Void => unreachable!(),
                            },
                            Target::String(string) => {
                                let id = self.string(Cow::Borrowed(string));
                                write!(self.code, "    .quad {id} + {offset}").unwrap()
                            }
                        },
                    }
                },
            Some(StaticInitialiser(Value::Error(errors))) =>
                self.global_errors.extend_from_slice(errors),
            None => self.zero(size),
        }
    }

    fn string_literal_definition(&mut self, id: StaticId, value: &ByteStr) {
        // `.asciz` adds a null terminator, so we can optionally remove one here
        let value = value.strip_suffix(b"\0").unwrap_or(value);

        self.block(2);
        self.directive("local", &[&id]);
        self.directive("data", &[]);
        self.directive("type", &[&id, &"@object"]);
        self.directive("size", &[&id, &(value.len() + 1)]);
        self.directive("align", &[&1]);
        self.label(id);
        self.code.push_str(".asciz \"");
        for &byte in value {
            if byte.is_ascii_graphic() || b" \n\r\t".contains(&byte) {
                write!(&mut self.code, "{}", char::from(byte).escape_default()).unwrap();
            }
            else {
                write!(&mut self.code, "\\{byte:03o}").unwrap();
            }
        }
        self.code.push_str("\"\n");
    }

    fn external_declaration(&mut self, decl: &'a Declaration<'a>) {
        let Declaration { reference, initialiser } = decl;
        let name = reference.name();
        let linkage = reference.linkage();
        let ty = reference.ty.ty;
        match reference.kind() {
            RefKind::Declaration => (),
            RefKind::TentativeDefinition =>
                if !self.defined.contains(name) {
                    self.deferred_definitions.insert(name, (linkage, ty, None));
                },
            RefKind::Definition => {
                self.deferred_definitions.shift_remove(name);
                self.defined.insert(name);
                let initialiser = try { StaticInitialiser::from(initialiser.as_ref()?) };
                self.object_definition(name, linkage, ty, initialiser)
            }
        }
    }

    fn declaration(&mut self, decl: &'a Declaration<'a>) {
        let Declaration { reference, initialiser } = decl;
        match reference.slot() {
            Slot::Automatic(_) => self.initialise(reference, initialiser.as_ref()),
            Slot::Static(name)
                if reference.ty.ty.is_object()
                    && !matches!(reference.kind(), RefKind::Declaration) =>
            {
                let initialiser = try { StaticInitialiser::from(initialiser.as_ref()?) };
                let deferred = (reference.linkage(), reference.ty.ty, initialiser);
                self.deferred_definitions.insert(name, deferred);
            }
            Slot::Static(_) => (),
            Slot::Void => unreachable!(),
        }
    }

    fn compound_statement(&mut self, stmts: CompoundStatement<'a>) {
        for stmt in stmts.0 {
            self.stmt(stmt);
        }
    }

    fn stmt(&mut self, stmt: &'a Statement<'a>) {
        match stmt {
            Statement::StructDecl(_) | Statement::EnumDecl(_) => {
                // struct and enum decls don’t generate code (they don’t contain VMT refs)
                // TODO: enum decls can contain errors which should be emitted here
            }
            Statement::Declaration(decl) => self.declaration(decl),
            Statement::StaticAssert(_) => {
                // `static_assert` doesn’t generate any code
            }
            Statement::Typedef(_) => {
                // TODO: emit the type in case of a VMT
            }
            Statement::Expression(expr) =>
                if let Some(expr) = expr.as_ref() {
                    self.expr(expr);
                },
            Statement::Compound(stmts) => self.compound_statement(*stmts),
            Statement::If { condition, then, or_else } => {
                self.expr(condition);
                self.emit_args("cmp", &[condition, &0]);
                let condition_false = self.new_label();
                self.emit_args("je", &[&condition_false]);
                self.compound_statement(*then);
                match or_else {
                    None => self.label(condition_false),
                    Some(or_else) => {
                        let merge = self.new_label();
                        self.emit_args("jmp", &[&merge]);
                        self.label(condition_false);
                        self.compound_statement(*or_else);
                        self.label(merge);
                    }
                }
            }
            Statement::While { id: _, condition, block } => {
                let enter = self.new_label();
                self.emit_args("jmp", &[&enter]);
                let loop_body = self.new_label();
                self.label(loop_body);
                self.compound_statement(*block);
                self.label(enter);
                self.expr(condition);
                self.emit_args("cmp", &[condition, &0]);
                self.emit_args("jne", &[&loop_body]);
            }
            Statement::DoWhile { id: _, condition, block } => {
                let loop_body = self.new_label();
                self.label(loop_body);
                self.compound_statement(*block);
                self.expr(condition);
                self.emit_args("cmp", &[condition, &0]);
                self.emit_args("jne", &[&loop_body]);
            }
            Statement::For { id: _, init, condition, update, block } => {
                self.compound_statement(*init);

                let enter = self.new_label();
                self.emit_args("jmp", &[&enter]);
                let loop_body = self.new_label();
                self.label(loop_body);
                self.compound_statement(*block);

                if let Some(update) = update {
                    self.expr(update)
                }

                self.label(enter);
                match condition {
                    Some(condition) => {
                        self.expr(condition);
                        self.emit_args("cmp", &[condition, &0]);
                        self.emit_args("jne", &[&loop_body]);
                    }
                    None => self.emit_args("jmp", &[&loop_body]),
                }
            }
            Statement::Return(expr) => {
                let function = self.current_function.unwrap();
                if let Some(expr) = expr.as_ref() {
                    self.expr(expr);
                    match &function.return_slot {
                        Return::Void => (),
                        Return::InRegisters(class) => {
                            self.load_into_register(expr, 0, &Rax);
                            match class {
                                Class::Integer => (),
                                Class::Memory => unreachable!(),
                                Class::Pair(PairKind::Integer) =>
                                    self.load_into_register(expr, 8, &Rdx),
                            }
                        }
                        Return::OnStack(return_slot) => {
                            let ty = &return_slot.ty.ty;
                            self.emit_args("mov", &[&R10.with_ty(ty), return_slot]);
                            self.copy(&Operand::pointer(R10, ty), expr);
                        }
                    }
                }
                self.emit_args("add", &[&Rsp, &function.stack_size]);
                self.emit("ret");
            }
        }
    }

    fn memset_zero(&mut self, target: &dyn AsOperand) {
        self.emit("xor eax, eax");
        match target.size() {
            size @ (1 | 2 | 4 | 8) => {
                self.emit_args("mov", &[&ByValue(target), &Rax.with_size(size)]);
            }
            size => {
                self.emit_args("lea", &[&Rdi, target]);
                self.emit_args("movabs", &[&Rcx, &size]);
                self.emit("rep stosb");
            }
        }
    }

    fn memcpy<'b>(&mut self, target: &dyn AsOperand<'b>, src: &dyn AsOperand<'b>, byte_count: u64) {
        self.emit_args("lea", &[&Rdi, target]);
        self.emit_args("lea", &[&Rsi, src]);
        self.emit_args("movabs", &[&Rcx, &byte_count]);
        self.emit("rep movsb");
    }

    fn initialise(&mut self, reference: &Reference<'a>, initialiser: Option<&Initialiser<'a>>) {
        match initialiser {
            Some(Initialiser::Expression(LayoutedExpression {
                expr: Expression::String(string),
                ..
            })) if reference.ty.ty.is_array() => {
                self.initialise_with_string(reference, ShouldZero::Yes, string);
            }
            Some(Initialiser::Expression(initialiser)) => {
                self.expr(initialiser);
                if reference.slot() != initialiser.slot {
                    self.copy(reference, initialiser);
                }
            }
            Some(Initialiser::Braced { subobject_initialisers }) => {
                self.memset_zero(reference);

                subobject_initialisers.iter().for_each(
                    |SubobjectInitialiser { subobject, initialiser }| {
                        let target = SubobjectAtReference {
                            reference: *reference,
                            subobject: *subobject,
                        };

                        if let Expression::String(string) = initialiser.expr {
                            self.initialise_with_string(&target, ShouldZero::No, string);
                        }
                        else {
                            self.expr(initialiser);

                            match subobject.kind {
                                MemberKind::Normal =>
                                    if target.slot() != initialiser.slot {
                                        self.copy(&target, initialiser);
                                    },
                                MemberKind::Bitfield(bitfield) =>
                                    self.store_bitfield_member(&target, initialiser, bitfield),
                            }
                        }
                    },
                );
            }
            Some(Initialiser::Static { initialiser: _, value: _ }) => todo!(),
            None => (),
        }
    }

    fn initialise_with_string(
        &mut self,
        target: &dyn AsOperand,
        should_zero: ShouldZero,
        string: &'a ByteStr,
    ) {
        let target_size = target.size();
        let string_len = u64::try_from(string.len()).unwrap();
        let id = self.string(Cow::Borrowed(string));
        if let ShouldZero::Yes = should_zero
            && string_len < target_size
        {
            self.memset_zero(target);
        }
        self.memcpy(target, &id, target_size.min(string_len));
    }

    fn expr(&mut self, expr: &LayoutedExpression<'a>) {
        self.at(expr.loc);
        match expr.expr {
            Expression::Error(error) => {
                self.emit_error_output(error);
                self.emit("ud2");
            }
            Expression::Name(_reference) => (), // already in memory
            Expression::Integer(value) => {
                self.emit_args("movabs", &[&Rax, &value]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::String(_string) => unreachable!(
                "strings are either used as array initialisers or as operands to addressof operators, but never separately",
            ),
            Expression::Nullptr => {
                self.emit("xor eax, eax");
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::NoopTypeConversion(inner) => {
                assert_eq!(expr.ty.ty.size(), inner.ty.ty.size());
                assert_eq!(expr.slot, inner.slot);
                self.expr(inner);
            }
            Expression::Truncate(truncate) => {
                self.expr(truncate);
                self.emit_args("mov", &[&Rax.typed(truncate), truncate]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::SignExtend(sign_extend) => {
                self.expr(sign_extend);
                self.emit_args("movsx", &[&Rax.typed(expr), sign_extend]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::ZeroExtend(zero_extend) => {
                self.expr(zero_extend);
                match zero_extend.ty.ty.size() {
                    1 | 2 => self.emit_args("movzx", &[&Rax.typed(expr), zero_extend]),
                    4 => self.emit_args("mov", &[&Rax.typed(zero_extend), zero_extend]),
                    _ => unreachable!(),
                }
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::VoidCast(expr) => self.expr(expr),
            Expression::BoolCast(inner) => {
                self.expr(inner);
                self.emit_args("cmp", &[inner, &0]);
                self.emit("setne al");
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::Assign { target, value } => match target.expr {
                Expression::Name(_) => {
                    self.expr(target);
                    self.expr(value);
                    // TODO: this does not work for `volatile` self-assignment
                    if target.slot != value.slot {
                        self.copy(target, value);
                    }
                }
                Expression::Deref(operand) => {
                    self.expr(operand);
                    self.expr(value);
                    self.emit_args("mov", &[&R10.typed(operand), operand]);
                    self.copy(&Operand::pointer(R10, &operand.ty.ty), value);
                    if expr.slot != value.slot {
                        self.copy(expr, value);
                    }
                }
                Expression::MemberAccess { lhs, member } => {
                    let kind = member.kind;
                    let member = self.member_access_lvalue(lhs, member);
                    self.expr(value);
                    let member = self.member_pointer(member);
                    match kind {
                        MemberKind::Normal => self.copy(&*member, value),
                        MemberKind::Bitfield(bitfield @ Bitfield { offset: _, width }) => {
                            self.bitfield_sign_extend(value, Bitfield { offset: 0, width });
                            self.store_bitfield_member(&*member, value, bitfield);
                        }
                    }
                    if expr.slot != value.slot {
                        self.copy(expr, value);
                    }
                }
                _ => unreachable!(),
            },
            Expression::IntegralBinOp { ty, lhs, op, rhs } => {
                if !matches!(op.kind, BinOpKind::LeftShift | BinOpKind::RightShift) {
                    // TODO: at this point, `lhs.ty` and `rhs.ty` should both be unqualified due to
                    // lvalue conversion. However, we don’t represent lvalue conversions in the
                    // Ast. This should probably be fixed at some point.
                    assert_eq!(lhs.ty.ty, rhs.ty.ty);
                }
                assert_eq!(lhs.ty.ty, Type::Arithmetic(Arithmetic::Integral(ty)));

                let emit_arithmetic = |cg: &mut Self, operation| {
                    cg.emit_args(operation, &[&Rax.typed(lhs), rhs]);
                };
                let emit_sign_dependent_arithmetic =
                    |cg: &mut Self, operation_if_signed, operation_if_unsigned| {
                        let operation = match ty.signedness {
                            Signedness::Signed => operation_if_signed,
                            Signedness::Unsigned => operation_if_unsigned,
                        };
                        emit_arithmetic(cg, operation);
                    };
                let emit_shift = |cg: &mut Self, operation_if_signed, operation_if_unsigned| {
                    let operation = match ty.signedness {
                        Signedness::Signed => operation_if_signed,
                        Signedness::Unsigned => operation_if_unsigned,
                    };
                    cg.emit_args("mov", &[&Rcx.typed(rhs), rhs]);
                    cg.emit_args(operation, &[&Rax.typed(lhs), &Rcx.byte()]);
                };
                let emit_comparison = |cg: &mut Self, operation| {
                    emit_arithmetic(cg, "cmp");
                    cg.emit_args(operation, &[&Rax.byte()]);
                    cg.emit_args("movzx", &[&Rax.typed(expr), &Rax.byte()]);
                };
                let emit_sign_dependent_comparison =
                    |cg: &mut Self, operation_if_signed, operation_if_unsigned| {
                        let operation = match ty.signedness {
                            Signedness::Signed => operation_if_signed,
                            Signedness::Unsigned => operation_if_unsigned,
                        };
                        emit_comparison(cg, operation);
                    };

                self.expr(lhs);
                self.expr(rhs);

                self.at(lhs.loc);
                self.emit_args("mov", &[&Rax.typed(lhs), lhs]);

                self.at(op.token.loc());
                match op.kind {
                    BinOpKind::Multiply => emit_arithmetic(self, "imul"),
                    BinOpKind::Divide | BinOpKind::Modulo => {
                        let prepare_upper_half = match ty.signedness {
                            Signedness::Signed => match ty.size() {
                                1 => "movsx ax, al",
                                2 => "cwd",
                                4 => "cdq",
                                8 => "cqo",
                                _ => unreachable!(),
                            },
                            Signedness::Unsigned => match ty.size() {
                                1 => "movzx ax, al",
                                2 | 4 | 8 => "xor edx, edx",
                                _ => unreachable!(),
                            },
                        };
                        self.emit(prepare_upper_half);
                        emit_sign_dependent_arithmetic(self, "idiv", "div");
                        if matches!(op.kind, BinOpKind::Modulo) {
                            match ty.size() {
                                1 => self.emit("mov al, ah"),
                                2 | 4 | 8 => self.emit_args("mov", &[&Rax, &Rdx]),
                                _ => unreachable!(),
                            }
                        }
                    }
                    BinOpKind::Add => emit_arithmetic(self, "add"),
                    BinOpKind::Subtract => emit_arithmetic(self, "sub"),
                    BinOpKind::Comparison(cmp) => match cmp {
                        Comparison::Equal => emit_comparison(self, "sete"),
                        Comparison::NotEqual => emit_comparison(self, "setne"),
                        Comparison::Less => emit_sign_dependent_comparison(self, "setl", "setb"),
                        Comparison::LessEqual =>
                            emit_sign_dependent_comparison(self, "setle", "setbe"),
                        Comparison::Greater => emit_sign_dependent_comparison(self, "setg", "seta"),
                        Comparison::GreaterEqual =>
                            emit_sign_dependent_comparison(self, "setge", "setae"),
                    },
                    BinOpKind::LeftShift => emit_shift(self, "shl", "shl"),
                    BinOpKind::RightShift => emit_shift(self, "sar", "shr"),
                    BinOpKind::BitAnd => emit_arithmetic(self, "and"),
                    BinOpKind::BitXor => emit_arithmetic(self, "xor"),
                    BinOpKind::BitOr => emit_arithmetic(self, "or"),
                };

                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::PtrAdd { pointer, integral, pointee_size, order } => {
                assert_eq!(integral.ty.ty, Type::ptrdiff_t());
                let (lhs, rhs) = order.select(pointer, integral);
                self.expr(lhs);
                self.expr(rhs);
                self.emit_args("mov", &[&Rax.typed(pointer), pointer]);
                match pointee_size {
                    size @ (1 | 2 | 4 | 8) => {
                        self.emit_args("mov", &[&R10, integral]);
                        self.emit_args(
                            "lea",
                            &[
                                &Rax.typed(pointer),
                                &Memory {
                                    pointer: Rax,
                                    index: Some(Index { register: R10, size }),
                                    offset: Offset::Immediate(0),
                                },
                            ],
                        );
                    }
                    size => self.emit_pointer_offset("add", size, integral),
                }
                self.emit_args("mov", &[expr, &Rax.typed(pointer)]);
            }
            Expression::PtrSub { pointer, integral, pointee_size } => {
                self.expr(pointer);
                self.expr(integral);
                self.emit_args("mov", &[&Rax.typed(pointer), pointer]);
                self.emit_pointer_offset("sub", pointee_size, integral);
                self.emit_args("mov", &[expr, &Rax.typed(pointer)]);
            }
            Expression::PtrDiff { lhs, rhs, pointee_size } => {
                self.expr(lhs);
                self.expr(rhs);
                self.emit_args("mov", &[&Rax.typed(lhs), lhs]);
                self.emit_args("sub", &[&Rax.typed(lhs), rhs]);
                self.emit("cqo");
                self.emit_args("movabs", &[&Rcx, &pointee_size]);
                self.emit_args("idiv", &[&Rax, &Rcx]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::PtrCmp { lhs, kind, rhs } => {
                self.expr(lhs);
                self.expr(rhs);
                self.emit_args("mov", &[&Rax.typed(lhs), lhs]);
                self.emit_args("cmp", &[&Rax.typed(lhs), rhs]);
                let operation = match kind {
                    Comparison::Equal => "sete",
                    Comparison::NotEqual => "setne",
                    Comparison::Less => "setb",
                    Comparison::LessEqual => "setbe",
                    Comparison::Greater => "seta",
                    Comparison::GreaterEqual => "setae",
                };
                self.emit_args(operation, &[&Rax.byte()]);
                self.emit_args("movzx", &[&Rax.typed(expr), &Rax.byte()]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::Addressof(operand) => {
                match operand.expr {
                    Expression::Name(_) | Expression::CompoundLiteral { decl: _ } => {
                        self.expr(operand);
                        self.emit_args("lea", &[&Rax, operand]);
                    }
                    Expression::Deref(operand) => {
                        self.expr(operand);
                        self.emit_args("mov", &[&Rax.typed(operand), operand]);
                    }
                    Expression::String(string)
                    | Expression::BuiltinName(BuiltinName {
                        kind: BuiltinNameKind::Func(string),
                        loc: _,
                    }) => {
                        let id = self.string(Cow::Borrowed(string));
                        self.emit_args("lea", &[&Rax, &id]);
                    }
                    Expression::MemberAccess { lhs, member } => {
                        assert!(!matches!(member.kind, MemberKind::Bitfield { .. }));
                        let member = self.member_access_lvalue(lhs, member);
                        let member = self.member_pointer(member);
                        self.emit_args("lea", &[&Rax, &*member]);
                    }
                    _ => unreachable!(),
                }
                self.emit_args("mov", &[expr, &Rax]);
            }
            Expression::Deref(operand) => {
                self.expr(operand);
                self.emit_args("mov", &[&R10.typed(operand), operand]);
                self.copy(expr, &Operand::pointer(R10, &operand.ty.ty));
            }
            Expression::Call { callee, args, is_varargs } => {
                self.expr(callee);

                for arg in args {
                    self.expr(arg);
                }

                let (register_arguments, memory_arguments) = compute_call_abi(&expr.ty.ty, args);

                // We have to copy the stack-passed args before loading the register-passed args
                // because `memcpy` clobbers `rdi`, `rsi` and `rcx`.
                for OnStack { item: arg, eightbyte_index } in memory_arguments {
                    let tgt = &Operand::stack_argument_eightbyte(arg.ty.ty, eightbyte_index);
                    self.copy(tgt, arg)
                }

                let class = expr.ty.ty.try_classify();
                match class {
                    Some(Class::Memory) => self.emit_args("lea", &[&Rdi, expr]),
                    Some(Class::Integer | Class::Pair(PairKind::Integer)) | None => (),
                }

                for InRegisters { item: arg, registers } in register_arguments {
                    let size = arg.ty.ty.size();
                    match registers {
                        [register] => match size.is_power_of_two() {
                            true => self.emit_args("mov", &[&register.typed(arg), &ByValue(arg)]),
                            false => self.load_into_register(arg, 0, register),
                        },
                        [first, second] => {
                            self.emit_args("mov", &[first, arg]);
                            self.load_into_register(arg, 8, second);
                        }
                        _ => unreachable!(),
                    }
                }

                if is_varargs {
                    // varargs functions pass an upper bound <= 8 of the number of vector registers
                    // in `al`.
                    self.emit("xor eax, eax");
                }

                self.emit_args("call", &[callee]);

                match class {
                    None => (),
                    Some(Class::Integer) =>
                        self.store_from_registers(expr.slot, &expr.ty.ty, &[Rax]),
                    Some(Class::Pair(PairKind::Integer)) =>
                        self.store_from_registers(expr.slot, &expr.ty.ty, &[Rax, Rdx]),
                    Some(Class::Memory) => (),
                }
            }
            Expression::Negate(operand) => {
                self.expr(operand);
                self.emit_args("mov", &[&Rax.typed(operand), operand]);
                self.emit_args("neg", &[&Rax.typed(operand)]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::Compl(operand) => {
                self.expr(operand);
                self.emit_args("mov", &[&Rax.typed(operand), operand]);
                self.emit_args("not", &[&Rax.typed(operand)]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::Not(operand) => {
                self.expr(operand);
                self.emit_args("cmp", &[operand, &0]);
                self.emit_args("sete", &[&Rax.byte()]);
                self.emit_args("movzx", &[&Rax.typed(expr), &Rax.byte()]);
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::Combine { first, second } => {
                self.expr(first);
                self.expr(second);
                assert_eq!(expr.slot, second.slot);
            }
            Expression::Logical { lhs, op, rhs } => {
                self.expr(lhs);
                self.emit_args("cmp", &[lhs, &0]);
                let label = self.new_label();
                let operation = match op.kind() {
                    LogicalOpKind::And => "je",
                    LogicalOpKind::Or => "jne",
                };
                self.emit_args(operation, &[&label]);
                self.expr(rhs);
                self.emit_args("cmp", &[rhs, &0]);
                self.label(label);
                self.emit("setne al");
                self.emit("movzx eax, al");
                self.emit_args("mov", &[expr, &Rax.typed(expr)]);
            }
            Expression::Conditional { condition, then, or_else } => {
                self.expr(condition);
                self.emit_args("cmp", &[condition, &0]);
                let condition_false = self.new_label();
                self.emit_args("je", &[&condition_false]);
                self.expr(then);
                if then.slot != expr.slot {
                    self.copy(expr, then);
                }
                let merge = self.new_label();
                self.emit_args("jmp", &[&merge]);
                self.label(condition_false);
                self.expr(or_else);
                if or_else.slot != expr.slot {
                    self.copy(expr, or_else);
                }
                self.label(merge);
            }
            Expression::MemberAccess { lhs, member } => {
                let kind = member.kind;
                let member = self.member_access_lvalue(lhs, member);
                let member = self.member_pointer(member);
                self.copy(expr, &*member);
                match kind {
                    MemberKind::Normal => (),
                    MemberKind::Bitfield(bitfield) => self.bitfield_sign_extend(expr, bitfield),
                }
            }
            Expression::BuiltinName(BuiltinName { kind, loc: _ }) => match kind {
                BuiltinNameKind::GpOffset =>
                    self.emit_args("mov", &[expr, &self.current_function_gp_offset.unwrap()]),
                BuiltinNameKind::OverflowArgArea => {
                    let stack_size = self.current_function.unwrap().stack_size;
                    let first_param_passed_on_stack =
                        Operand::stack_parameter_eightbyte(Type::size_t(), 0, stack_size);
                    self.emit_args("lea", &[&Rax, &first_param_passed_on_stack]);
                    self.emit_args("mov", &[expr, &Rax]);
                }
                BuiltinNameKind::Func(_func) => unreachable!(),
            },
            Expression::CompoundLiteral { decl } => self.declaration(decl),
        }
    }

    fn load_into_register(&mut self, from: &LayoutedExpression, offset: u64, register: &Register) {
        debug_assert_ne!(*register, R10);
        debug_assert_ne!(*register, R11);
        let size = from.ty.ty.size().strict_sub(offset);
        self.emit_args("lea", &[&R10, from]);
        let from = Operand::lvalue(R10, from.ty.ty);
        self.emit_args("xor", &[register, register]);
        for i in (0..size).rev() {
            self.emit_args("shl", &[register, &8]);
            let from = from.offset(offset + i);
            self.emit_args("movzx", &[&R11.with_ty(&Type::size_t()), &from]);
            self.emit_args("or", &[register, &R11]);
        }
    }

    fn store_from_registers(&mut self, slot: Slot<'a>, ty: &Type<'a>, registers: &[Register]) {
        let typed_slot = typed(slot, *ty);
        match registers {
            [register] => match ty.size().is_power_of_two() {
                true => self.emit_args("mov", &[&ByValue(&typed_slot), &register.with_ty(ty)]),
                false => self.store_from_register(slot, ty, 0, *register),
            },
            [first, second] => {
                self.emit_args("mov", &[&typed_slot, first]);
                self.store_from_register(slot, ty, 8, *second);
            }
            _ => unreachable!(),
        }
    }

    fn store_from_register(&mut self, slot: Slot, ty: &Type, offset: u64, register: Register) {
        let slot = slot.offset(offset);
        for i in 0..ty.size() - offset {
            let slot = typed(slot.offset(i), Type::char());
            self.emit_args("mov", &[&slot, &register.with_ty(&Type::char())]);
            self.emit_args("shr", &[&register, &8]);
        }
    }

    fn member_access_lvalue(
        &mut self,
        lhs: &'a LayoutedExpression<'a>,
        member: Member<'a, Layout>,
    ) -> MemberPointer<'a> {
        let ty = lhs.ty.ty;
        let pointer = match lhs.expr {
            Expression::MemberAccess { lhs, member } => self.member_access_lvalue(lhs, member),
            Expression::Deref(operand) => {
                self.expr(operand);
                MemberPointer::Pointer {
                    pointer: PointerBase::Pointer(operand),
                    offset: 0,
                    ty,
                }
            }
            _ => {
                self.expr(lhs);
                match lhs.slot {
                    Slot::Static(_) => MemberPointer::Pointer {
                        pointer: PointerBase::Static(lhs),
                        offset: 0,
                        ty,
                    },
                    Slot::Automatic(_) => MemberPointer::Stack(PointerIntoStackWithOffset {
                        object: lhs,
                        offset: 0,
                        ty,
                    }),
                    Slot::Void => unreachable!("structs don’t have `void` slots"),
                }
            }
        };
        pointer.member(member)
    }

    fn member_pointer(&mut self, member: MemberPointer<'a>) -> Box<dyn AsOperand<'a> + 'a> {
        match member {
            MemberPointer::Stack(pointer) => Box::new(pointer),
            MemberPointer::Pointer { pointer, offset, ty } => {
                let (op, pointer) = match pointer {
                    PointerBase::Pointer(expr) => ("mov", expr),
                    PointerBase::Static(expr) => ("lea", expr),
                };
                self.emit_args(op, &[&R10, pointer]);
                self.emit_args("add", &[&R10, &offset]);
                Box::new(Operand::lvalue(R10, ty))
            }
        }
    }

    fn bitfield_sign_extend(
        &mut self,
        value: &LayoutedExpression,
        Bitfield { offset, width }: Bitfield,
    ) {
        let size = value.ty.ty.size() * 8;
        self.emit_args("shl", &[value, &size.strict_sub(width).strict_sub(offset)]);
        let right_shift = match value.ty.ty {
            Type::Arithmetic(arithmetic) => {
                let Arithmetic::Integral(integral) = arithmetic.resolve_enums();
                match integral.signedness {
                    Signedness::Signed => "sar",
                    Signedness::Unsigned => "shr",
                }
            }
            _ => unreachable!("nonintegral bitfield"),
        };
        self.emit_args(right_shift, &[value, &size.strict_sub(width)]);
    }

    fn store_bitfield_member(
        &mut self,
        member: &dyn AsOperand,
        value: &LayoutedExpression,
        Bitfield { offset, width }: Bitfield,
    ) {
        let value_mask = 2_u64.pow(u32::try_from(width).unwrap()).strict_sub(1);
        let member_mask = !value_mask.strict_shl(u32::try_from(offset).unwrap());
        self.emit_args("movabs", &[&R11, &member_mask]);
        self.emit_args("and", &[member, &R11.with_ty(&member.ty())]);
        self.emit_args("mov", &[&Rax.typed(value), value]);
        self.emit_args("movabs", &[&R11, &value_mask]);
        self.emit_args("and", &[&Rax, &R11]);
        self.emit_args("shl", &[&Rax, &offset]);
        self.emit_args("or", &[member, &Rax.with_ty(&member.ty())]);
    }
}

struct PointerIntoStackWithOffset<'a> {
    object: &'a LayoutedExpression<'a>,
    offset: u64,
    ty: Type<'a>,
}

#[derive(Clone, Copy)]
enum PointerBase<'a> {
    Pointer(&'a LayoutedExpression<'a>),
    Static(&'a LayoutedExpression<'a>),
}

enum MemberPointer<'a> {
    Stack(PointerIntoStackWithOffset<'a>),
    Pointer {
        pointer: PointerBase<'a>,
        offset: u64,
        ty: Type<'a>,
    },
}

impl<'a> MemberPointer<'a> {
    fn member(&self, member: Member<'a, Layout>) -> Self {
        let Member { ty, offset: additional_offset, .. } = member;
        let ty = ty.ty;
        match *self {
            Self::Stack(PointerIntoStackWithOffset { object, offset, ty: _ }) =>
                Self::Stack(PointerIntoStackWithOffset {
                    object,
                    offset: offset.strict_add(additional_offset),
                    ty,
                }),
            Self::Pointer { pointer, offset, ty: _ } => Self::Pointer {
                pointer,
                offset: offset.strict_add(additional_offset),
                ty,
            },
        }
    }
}

pub fn emit(translation_unit: TranslationUnit, with_debug_info: bool) -> (String, String) {
    let mut cg = Codegen {
        debug: with_debug_info,
        ..Codegen::default()
    };

    for decl in translation_unit.decls {
        match decl {
            ExternalDeclaration::StructDecl(_) | ExternalDeclaration::EnumDecl(_) => {
                // struct and enum decls don’t generate code (they don’t contain VMT refs)
                // TODO: enum decls can contain errors which should be emitted here
            }
            ExternalDeclaration::FunctionDefinition(def) => cg.function_definition(def, |cg| {
                cg.inline_functions.entry(def.name()).or_insert(def);
                ControlFlow::Break(())
            }),
            ExternalDeclaration::Declaration(decl) => cg.external_declaration(decl),
            ExternalDeclaration::StaticAssert(_) => {
                // `static_assert` doesn’t generate any code
            }
            ExternalDeclaration::Typedef(_) => {
                // TODO: check that the type is not a VMT
            }
            ExternalDeclaration::ProvideExternalDefinitionForInlineFunction(name) => {
                let def = cg.inline_functions[name];
                cg.function_definition(def, |_| ControlFlow::Continue("globl"))
            }
            ExternalDeclaration::Error(error) => cg.global_errors.push(*error),
        }
    }

    for (name, (linkage, ty, initialiser)) in mem::take(&mut cg.deferred_definitions) {
        assert!(!cg.defined.contains(&name));
        cg.object_definition(name, linkage, ty, initialiser);
    }

    if !cg.global_errors.is_empty() {
        let name = "__panko_emit_global_errors";

        cg.block(2);
        cg.directive("globl", &[&name]);
        cg.directive("text", &[]);
        cg.directive("type", &[&name, &"@function"]);
        cg.label(name);
        for error in mem::take(&mut cg.global_errors) {
            cg.emit_error_output(error);
        }
        cg.emit("int3");

        cg.block(2);
        cg.directive("section", &[&".init_array", &r#""aw""#]);
        cg.directive("align", &[&8]);
        cg.directive("quad", &[&name]);
    }

    for (value, id) in mem::take(&mut cg.strings) {
        cg.string_literal_definition(id, &value);
    }

    let code = mem::take(&mut cg.code);

    cg.directive("intel_syntax", &[&"noprefix"]);
    for (fileno, path) in &mem::take(&mut cg.linenos) {
        // TODO: properly escape `path`
        cg.directive_with_sep("file", " ", &[&fileno, &format!("\"{}\"", path.display())]);
    }

    (cg.code, code)
}
