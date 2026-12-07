#![allow(dead_code)]
#![allow(unused)]
#![allow(clippy::new_without_default)]

pub mod ast;

use self::Cell::*;
use self::Mode::{Read, Write};
use self::Register::*;
use self::Store::*;
use self::ast::*;
use env_logger;
use lalrpop_util::lalrpop_mod;
use log::Level::*;
use log::{Level, debug, error, info, trace, warn};
use std::cmp::Ordering;
use std::collections::hash_set::Iter;
use std::collections::{HashMap, HashSet};
use std::fmt::{Debug, Display, Formatter};
use std::hash::Hash;

lalrpop_mod!(pub parser);

type HeapAddress = usize;
type Address = usize;

#[derive(Debug, Clone, Copy, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub enum Register {
    X(usize),
    Y(usize),
}

type FunctorArity = usize;
type FunctorName = String;
// the "global stack"
type Heap = Vec<Cell>;
type RegisterMap = HashMap<Register, Term>;
type TermSet = HashSet<Term>;
type Instructions = Vec<Instruction>;
type Bindings = HashMap<Term, Term>;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Instruction {
    PutStructure(Functor, Register),
    GetStructure(Functor, Register),
    SetVariable(Register),
    UnifyVariable(Register),
    SetValue(Register),
    UnifyValue(Register),
    PutVariable(Register, Register),
    PutValue(Register, Register),
    GetValue(Register, Register),
    GetVariable(Register, Register),
    Allocate(usize),
    Deallocate,
    Call(Functor),
    Proceed,
}

pub struct TermMap {
    map: HashMap<Term, Register>,
}

impl std::ops::Deref for TermMap {
    type Target = HashMap<Term, Register>;
    fn deref(&self) -> &Self::Target {
        &self.map
    }
}

impl std::ops::DerefMut for TermMap {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.map
    }
}

impl TermMap {
    fn new() -> Self {
        Self {
            map: HashMap::new(),
        }
    }

    fn insert_structure(&mut self, s: &Structure, x: &mut usize) {
        for t in &s.args {
            self.entry(t.clone()).or_insert_with(|| {
                let reg = X(*x);
                *x += 1;
                reg
            });
        }
    }
}

#[derive(Debug, Clone, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub struct Functor(pub FunctorName, pub FunctorArity);

#[derive(Debug, Clone, Eq, PartialEq, Hash, PartialOrd, Ord)]
pub enum Cell {
    Str(HeapAddress),
    Ref(HeapAddress),
    Func(Functor),
}

#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub enum Store {
    HeapAddr(HeapAddress),
    Register(Register),
}

#[derive(Debug, Copy, Clone, Eq, PartialEq)]
enum Mode {
    Read,
    Write,
}

#[derive(Debug, Clone, Eq, PartialEq, Hash)]
enum CodeType {
    Query(Functor),
    Fact(Functor),
}

#[derive(Debug, Clone, Eq, PartialEq)]
struct Code {
    code_area: Instructions,
    code_address: HashMap<CodeType, usize>,
}

// Environment stack frames
#[derive(Debug, Clone, Eq, PartialEq)]
enum Frame {
    Code(Address),
    Cell(Cell),
}

#[derive(Debug, Clone, Eq, PartialEq)]
struct Registers {
    h: HeapAddress,       // heap pointer
    x: Vec<Option<Cell>>, // variable registers (x0, x1, ..., xn)
    s: Address,
    p: Address,
    cp: Address,
    e: Address,
}

#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Machine {
    heap: Heap,
    pdl: Vec<Store>,
    code: Code,
    stack: Vec<Option<Frame>>,
    registers: Registers,
    mode: Mode,
    fail: bool,
}

impl Display for Cell {
    fn fmt(&self, f: &mut Formatter) -> Result<(), std::fmt::Error> {
        match self {
            Ref(a) => Ok(write!(f, "{:?}", Ref(*a))?),
            Str(a) => Ok(write!(f, "{:?}", Str(*a))?),
            Func(f1) => Ok(write!(f, "Functor({})", f1)?),
        }
    }
}

impl Display for Functor {
    fn fmt(&self, f: &mut Formatter) -> Result<(), std::fmt::Error> {
        Ok(write!(f, "{}/{}", self.name(), self.arity())?)
    }
}

impl From<&str> for Functor {
    fn from(s: &str) -> Functor {
        let v: Vec<&str> = s.split('/').collect();
        assert_eq!(v.len(), 2);
        Functor(String::from(v[0]), String::from(v[1]).parse().unwrap())
    }
}

impl From<&str> for Cell {
    fn from(s: &str) -> Cell {
        Func(Functor::from(s))
    }
}

impl Functor {
    pub fn name(&self) -> &str {
        &self.0
    }

    pub fn arity(&self) -> usize {
        self.1
    }
}

impl Machine {
    pub fn new() -> Machine {
        Machine {
            heap: Heap::new(),
            pdl: Vec::new(),
            code: Code::new(),
            stack: Vec::new(),
            registers: Registers::new(),
            mode: Read,
            fail: false,
        }
    }

    fn execute_instruction(&mut self, instruction: &Instruction) {
        match instruction {
            Instruction::PutStructure(f, x) => self.put_structure(f.clone(), *x),
            Instruction::GetStructure(f, x) => self.get_structure(f.clone(), *x),
            Instruction::SetValue(x) => self.set_value(*x),
            Instruction::UnifyValue(x) => self.unify_value(*x),
            Instruction::SetVariable(x) => self.set_variable(*x),
            Instruction::UnifyVariable(x) => self.unify_variable(*x),
            Instruction::PutVariable(x, a) => self.put_variable(*x, *a),
            Instruction::PutValue(x, a) => self.put_value(*x, *a),
            Instruction::GetValue(x, a) => self.get_value(*x, *a),
            Instruction::GetVariable(x, a) => self.get_variable(*x, *a),
            Instruction::Allocate(n) => self.allocate(*n),
            Instruction::Deallocate => self.deallocate(),
            Instruction::Call(f) => self.call(&CodeType::Fact(f.clone())),
            Instruction::Proceed => self.proceed(),
        }
    }

    fn execute(&mut self, code: &CodeType) {
        match code {
            c @ CodeType::Query(_) => {
                let a = *self.code.code_address.get(c).unwrap();
                let instructions = self.code.code_area.clone();

                for instruction in &instructions[a..] {
                    if let Instruction::Call(_) = instruction {
                        self.execute_instruction(instruction);
                        break;
                    } else {
                        self.execute_instruction(instruction);
                    }
                }
            }
            c @ CodeType::Fact(_) => {
                let a = *self.code.code_address.get(c).unwrap();
                let instructions = self.code.code_area.clone();

                for instruction in &instructions[a..] {
                    if let Instruction::Proceed = instruction {
                        self.execute_instruction(instruction);
                        break;
                    } else {
                        self.execute_instruction(instruction);
                    }
                }
            }
        }
    }

    fn push_instruction(&mut self, instruction: Instruction) {
        self.code.code_area.push(instruction);
    }

    fn push_instructions(&mut self, code: &CodeType, instructions: &[Instruction]) {
        self.push_code_address(code);
        for instruction in instructions {
            self.push_instruction(instruction.clone());
        }
    }

    fn push_code_address(&mut self, code: &CodeType) {
        let a = self.code.code_area.len();
        self.code.code_address.insert(code.clone(), a);
    }

    fn get_code_address(&self, code: &CodeType) -> usize {
        *self.code.code_address.get(code).unwrap()
    }

    pub fn allocate(&mut self, n: usize) {}

    pub fn deallocate(&mut self) {}

    pub fn get_register(&self, register: Register) -> Option<&Cell> {
        match register {
            X(xi) => self.get_x(xi),
            Y(yi) => self.get_y(yi),
        }
    }

    pub fn get_x(&self, xi: usize) -> Option<&Cell> {
        self.registers.x[xi - 1].as_ref()
    }

    pub fn get_y(&self, yi: usize) -> Option<&Cell> {
        let offset = self.registers.e + 2;
        let stack = &self.stack;

        match &stack[offset + yi] {
            Some(Frame::Cell(c)) => Some(c),
            _ => panic!("error retrieving cell-data from permanent register"),
        }
    }

    fn insert_register(&mut self, register: Register, cell: Cell) {
        match register {
            X(xi) => self.insert_x(xi, cell),
            Y(yi) => self.insert_y(yi, cell),
        }
    }

    fn insert_y(&mut self, yi: usize, cell: Cell) {
        let offset = self.registers.e + 2;
        self.stack[offset + yi] = Some(Frame::Cell(cell));
    }

    fn insert_x(&mut self, xi: usize, cell: Cell) {
        if xi > self.registers.x.len() {
            self.registers.x.resize(xi, None);
        }

        self.registers.x[xi - 1] = Some(cell);
    }

    fn put_structure(&mut self, f: Functor, xi: Register) {
        let h = self.registers.h;
        self.heap.push(Str(h + 1));
        self.heap.push(Func(f));
        self.insert_register(xi, Str(h + 1));
        self.registers.h += 2;
    }

    fn put_variable(&mut self, xn: Register, ai: Register) {
        let h = self.registers.h;
        self.heap.push(Ref(h));
        self.insert_register(xn, Ref(h));
        self.insert_register(ai, Ref(h));
        self.registers.h += 1;
    }

    fn put_value(&mut self, xn: Register, ai: Register) {
        self.insert_register(ai, self.get_register(xn).cloned().unwrap());
    }

    fn set_variable(&mut self, xi: Register) {
        let h = self.registers.h;
        self.heap.push(Ref(h));
        self.insert_register(xi, Ref(h));
        self.registers.h += 1;
    }

    fn set_value(&mut self, xi: Register) {
        self.heap.push(self.get_register(xi).cloned().unwrap());
        self.registers.h += 1;
    }

    fn deref(&self, address: Store) -> Store {
        let mut address = address;

        loop {
            let (cell, a, is_reg) = match address {
                HeapAddr(addr) => (&self.heap[addr], addr, false),
                Register(r) => {
                    let addr = r.address();
                    let e = &format!("Illegal access: register {:?}, does not exist", addr);
                    let c = self.get_register(r).expect(e);

                    (c, addr, true)
                }
            };

            match cell {
                // keep following the reference chain
                Ref(value) if is_reg || *value != a => address = HeapAddr(*value),
                Ref(_) | Str(_) | Func(_) => return address,
            }
        }
    }

    fn call(&mut self, f: &CodeType) {
        let a = self.get_code_address(f);
        let p = self.registers.p;
        self.registers.cp = p + 1;
        self.registers.p = a;
    }

    fn proceed(&mut self) {
        let cp = self.registers.cp;
        self.registers.p = cp;
    }

    fn get_variable(&mut self, xn: Register, ai: Register) {
        self.insert_register(xn, self.get_register(ai).cloned().unwrap());
    }

    fn get_value(&mut self, xn: Register, ai: Register) {
        self.unify(Register(xn), Register(ai));
    }

    fn get_structure(&mut self, f: Functor, xi: Register) {
        let (cell, address) = match self.deref(Register(xi)) {
            HeapAddr(addr) => (&self.heap[addr], addr),
            Register(r) => (self.get_register(xi).unwrap(), r.address()),
        };

        match cell {
            Ref(_) => {
                let h = self.registers.h;
                self.heap.push(Str(h + 1));
                self.heap.push(Func(f.clone()));
                self.bind(HeapAddr(address), HeapAddr(h));
                self.registers.h += 2;
                self.mode = Write;
            }
            Str(a) => match self.heap[*a] {
                Func(ref functor) if *functor == f => {
                    self.registers.s = a + 1;
                    self.mode = Read;
                }
                Func(_) => self.fail = true,
                _ => panic!("Invalid structure cell pointing to non-functor cell"),
            },
            Func(_) => self.fail = true,
        }
    }

    fn unify_variable(&mut self, xi: Register) {
        match self.mode {
            Read => {
                let s = self.registers.s;
                self.insert_register(xi, self.heap[s].clone());
            }
            Write => {
                let h = self.registers.h;
                self.heap.push(Ref(h));
                self.insert_register(xi, Ref(h));
                self.registers.h += 1;
            }
        }

        self.registers.s += 1;
    }

    fn unify_value(&mut self, xi: Register) {
        match self.mode {
            Read => {
                let s = self.registers.s;
                self.unify(Register(xi), HeapAddr(s))
            }
            Write => {
                self.heap.push(self.get_register(xi).cloned().unwrap());
                self.registers.h += 1;
            }
        }

        self.registers.s += 1;
    }

    pub fn unify(&mut self, a1: Store, a2: Store) {
        self.pdl.push(a1);
        self.pdl.push(a2);
        self.fail = false;

        while !(self.pdl.is_empty() || self.fail) {
            let (a1, a2) = (self.pdl.pop().unwrap(), self.pdl.pop().unwrap());

            let d1 = self.deref(a1);
            let d2 = self.deref(a2);

            if d1 != d2 {
                let c1 = self.get_store_cell(d1);
                let c2 = self.get_store_cell(d2);

                if c1.is_ref() || c2.is_ref() {
                    self.bind(d1, d2);
                } else {
                    let (v1, v2) = (c1.address().unwrap(), c2.address().unwrap());
                    let (f1, f2) = (self.get_functor(c1), self.get_functor(c2));

                    if f1 == f2 {
                        for i in 1..=f1.arity() {
                            self.pdl.push(HeapAddr(v1 + i));
                            self.pdl.push(HeapAddr(v2 + i));
                        }
                    } else {
                        self.fail = true;
                    }
                }
            }
        }
    }

    // extracts functor only if cell is a structure or a functor cell
    fn get_functor<'a>(&'a self, cell: &'a Cell) -> &'a Functor {
        match cell {
            Str(addr) => {
                if let Func(f) = &self.heap[*addr] {
                    &f
                } else {
                    panic!("invalid cell: structure cell pointing to non-functor data")
                }
            }
            Func(f) => panic!("accessing a functor from a functor-cell"),
            Ref(_) => panic!("invalid cell-type for functor retrieval used"),
        }
    }

    fn get_store_cell(&self, address: Store) -> &Cell {
        match address {
            HeapAddr(addr) => &self.heap[addr],
            Register(r) => self.get_register(r).unwrap(),
        }
    }

    fn bind(&mut self, a1: Store, a2: Store) {
        let (c1, c2) = (self.get_store_cell(a1), self.get_store_cell(a2));
        let (a1, a2) = (c1.address().unwrap(), c2.address().unwrap());

        if c1.is_ref() && (!c2.is_ref() || a2 < a1) {
            self.heap[a1] = c2.clone();
        } else {
            self.heap[a2] = c1.clone();
        }
    }
}

impl Register {
    fn is_x(&self) -> bool {
        if let X(_) = self {
            return true;
        }

        false
    }

    fn address(&self) -> usize {
        match self {
            X(a) => *a,
            Y(a) => *a,
        }
    }
}

impl Registers {
    fn new() -> Registers {
        Registers {
            h: 0,
            x: Vec::new(),
            s: 0,
            p: 0,
            cp: 0,
            e: 0,
        }
    }
}

impl Cell {
    fn is_ref(&self) -> bool {
        if let Ref(_) = self {
            return true;
        }

        false
    }

    pub fn address(&self) -> Option<HeapAddress> {
        match self {
            Str(addr) => Some(*addr),
            Ref(addr) => Some(*addr),
            Func(_) => None,
        }
    }
}

impl Store {
    fn address(&self) -> usize {
        match self {
            HeapAddr(addr) => *addr,
            Register(r) => r.address(),
        }
    }
}

impl Code {
    fn new() -> Self {
        Code {
            code_area: Vec::new(),
            code_address: HashMap::new(),
        }
    }
}

fn allocate_query_registers(
    structure: &Structure,
    x: &mut usize,
    m: &mut TermMap,
    structures: &mut Vec<Structure>,
) {
    let term = Term::Structure(structure.clone());

    m.entry(term).or_insert_with(|| {
        let reg = X(*x);
        *x += 1;
        reg
    });

    m.insert_structure(structure, x);

    for t in &structure.args {
        if let Term::Structure(s) = t {
            allocate_query_registers(s, x, m, structures);
        }
    }

    structures.push(structure.clone());
}

fn emit_query_instructions(
    structures: &mut Vec<Structure>,
    m: &mut TermMap,
    seen: &mut TermSet,
    instructions: &mut Instructions,
) {
    for structure in structures {
        let f = Functor(structure.name.clone(), structure.arity);
        let t = Term::Structure(structure.clone());

        instructions.push(Instruction::PutStructure(f, *m.get(&t).unwrap()));
        seen.insert(t);

        for t in &structure.args {
            if seen.insert(t.clone()) {
                instructions.push(Instruction::SetVariable(*m.get(t).unwrap()));
                continue;
            }

            instructions.push(Instruction::SetValue(*m.get(t).unwrap()));
        }
    }
}

fn compile_query(term: &Structure, m: &mut TermMap, seen: &mut TermSet) -> Instructions {
    let mut structures = Vec::new();
    let mut instructions = Vec::new();
    let mut x = 1;

    allocate_query_registers(term, &mut x, m, &mut structures);
    emit_query_instructions(&mut structures, m, seen, &mut instructions);

    instructions
}

fn compile_fact(term: &Structure, m: &mut TermMap, seen: &mut TermSet) -> Instructions {
    let mut structures = Vec::new();
    let mut instructions = Vec::new();
    let mut x = 1;

    allocate_program_registers(term, &mut x, m, &mut structures);
    emit_program_instructions(&mut structures, m, seen, &mut instructions);

    instructions
}

fn allocate_program_registers(
    structure: &Structure,
    x: &mut usize,
    m: &mut TermMap,
    structures: &mut Vec<Structure>,
) {
    let term = Term::Structure(structure.clone());
    structures.push(structure.clone());

    m.entry(term).or_insert_with(|| {
        let reg = X(*x);
        *x += 1;
        reg
    });

    m.insert_structure(structure, x);

    for t in &structure.args {
        if let Term::Structure(s) = t {
            allocate_program_registers(s, x, m, structures);
        }
    }
}

fn emit_program_instructions(
    structures: &mut Vec<Structure>,
    m: &mut TermMap,
    seen: &mut TermSet,
    instructions: &mut Instructions,
) {
    for structure in structures {
        let f = Functor(structure.name.clone(), structure.arity);
        let t = Term::Structure(structure.clone());

        instructions.push(Instruction::GetStructure(f, *m.get(&t).unwrap()));
        seen.insert(t);

        for t in &structure.args {
            if seen.insert(t.clone()) {
                instructions.push(Instruction::UnifyVariable(*m.get(t).unwrap()));
                continue;
            }

            instructions.push(Instruction::UnifyValue(*m.get(t).unwrap()));
        }
    }
}

fn find_variables(term: &Term, vars: &mut Vec<Var>) {
    if let Term::Structure(s) = term {
        for arg in &s.args {
            if let Term::Var(v) = arg {
                vars.push(v.clone());
            } else if let Term::Structure(Structure { name, arity, .. }) = arg {
                if *arity > 0 {
                    find_variables(arg, vars);
                }
            }
        }
    }
}

fn find_variable_positions(all_vars: &[Var]) -> Vec<Term> {
    let mut perm_vars = Vec::new();

    for var in all_vars {
        let t = Term::Var(var.clone());
        if !perm_vars.contains(&t) {
            perm_vars.push(t);
        }
    }

    perm_vars
}

fn collect_permanent_variables(rule: &Rule) -> TermMap {
    let Rule { head, body } = rule;
    let mut vars = Vec::new();
    let mut all_vars = Vec::new();
    let head = Term::Structure(head.structuralize().unwrap());
    let mut counts = HashMap::new();

    find_variables(&head, &mut vars);
    find_variables(&Term::Structure(body[0].clone()), &mut vars);

    for head_var in &vars {
        counts.insert(head_var.clone(), 1);
    }

    vars.clear();

    for body_term in &body[1..] {
        find_variables(&Term::Structure(body_term.clone()), &mut vars);
    }

    for body_var in &vars {
        match counts.get(body_var).cloned() {
            Some(c) => counts.insert(body_var.clone(), c + 1),
            None => counts.insert(body_var.clone(), 1),
        };
    }

    let vars: Vec<Term> = counts
        .iter()
        .filter(|(v, c)| **c > 1)
        .map(|(v, c)| Term::Var(v.clone()))
        .collect();

    find_variables(&head, &mut all_vars);

    for body_term in body {
        find_variables(&Term::Structure(body_term.clone()), &mut all_vars);
    }

    let mut perm_vars = find_variable_positions(&all_vars);
    let mut temp = Vec::new();

    for term in &perm_vars {
        if vars.contains(term) && !temp.contains(term) {
            temp.push(term.clone());
        }
    }

    let mut vars = TermMap::new();

    for (i, term) in temp.iter().enumerate() {
        vars.insert(term.clone(), Y(i + 1));
    }

    vars
}

// fn compile_rule(rule: &Rule, m: &mut TermMap, seen: &mut TermSet) -> Instructions {
//     let mut body_instructions = Vec::new();
//     let y_map = collect_permanent_variables(rule);
//     let n = y_map.len();
//
//     m.extend(y_map);
//
//     let Rule { head: term, body } = rule;
//     let head = Term::Structure(term.clone());
//     let head_instructions = compile_fact(&head, m, seen);
//     let head_slice = &head_instructions[..head_instructions.len() - 1];
//
//     let mut head_instructions = vec![Instruction::Allocate(n)];
//     head_instructions.extend_from_slice(head_slice);
//
//     for body_term in body {
//         let body_term_instructions = compile_query(body_term, m, seen);
//         body_instructions.extend(body_term_instructions);
//     }
//
//     body_instructions.push(Instruction::Deallocate);
//     head_instructions.extend(body_instructions);
//
//     head_instructions
// }

pub fn compare_terms(
    solvent_term: &Term,
    other_term: &Term,
    mappings: &mut Bindings,
    unbound: &mut Bindings,
) {
    match (solvent_term, other_term) {
        (q @ Term::Var(_), p @ Term::Var(_)) => {
            if unbound.contains_key(p) {
                unbound.insert(unbound.get(p).cloned().unwrap(), q.clone());
            }
            unbound.insert(p.clone(), q.clone());
        }
        (q @ Term::Var(_), p @ Term::Structure(_)) => {
            mappings.insert(q.clone(), p.clone());
        }
        (q @ Term::Structure(_), p @ Term::Var(_)) => (),
        (Term::Structure(q), Term::Structure(p)) => {
            let q_args = q.args.iter();
            let p_args = p.args.iter();
            let arg_pairs = q_args.zip(p_args);

            for (q_arg, p_arg) in arg_pairs {
                compare_terms(q_arg, p_arg, mappings, unbound);
            }
        }
        _ => panic!("unsupported term comparison"),
    };
}

pub fn find_solutions(solvent_args: &[Term], other_args: &[Term]) -> Bindings {
    let solvent_terms = solvent_args.iter();
    let other_terms = other_args.iter();
    let terms = solvent_terms.zip(other_terms);

    let internal_var = |t: &Term| -> bool {
        if let Term::Var(Var(v)) = t {
            let mut chars: Vec<_> = v.chars().take(3).collect();

            return if chars.len() < 3 {
                false
            } else {
                chars[0] == '_' && chars[1] == 'H' && chars[2].is_ascii_digit()
            };
        }

        false
    };

    let mut mappings = HashMap::new();
    let mut unbound = HashMap::new();

    for (solvent_term, other_term) in terms {
        compare_terms(&solvent_term, &other_term, &mut mappings, &mut unbound);
    }

    let mut mappings: HashMap<_, _> = mappings
        .iter()
        .map(|(k, v)| (k.clone(), label(v.clone(), &unbound)))
        .collect();

    for (k, v) in unbound {
        mappings.insert(k, v);
    }

    mappings
        .iter()
        .filter(|(k, v)| k != v && !(internal_var(k) || internal_var(v)))
        .map(|(k, v)| (k.clone(), v.clone()))
        .collect()
}

fn show_cell(machine: &Machine, address: Store) -> String {
    let d = machine.get_store_cell(machine.deref(address));

    match d {
        Ref(a) => match &machine.heap[*a] {
            Ref(v) if *v == *a => format!("_H{}", v),
            r @ Ref(_) => show_cell(machine, HeapAddr(*a)),
            _ => show_cell(machine, HeapAddr(*a)),
        },
        Str(a) => {
            let cell = Str(*a);
            let Functor(name, arity) = machine.get_functor(&cell).clone();

            if arity == 0 {
                name
            } else {
                let mut s = format!("{}(", name);

                for i in 1..arity {
                    let t = show_cell(machine, HeapAddr(a + i));
                    s.push_str(&format!("{}, ", t));
                }

                let t = show_cell(machine, HeapAddr(a + arity));
                s.push_str(&format!("{})", t));

                s
            }
        }
        Func(_) => panic!("Attempted to render a functor, when a ref or str cell was expected"),
    }
}

fn label(term: Term, unbound: &HashMap<Term, Term>) -> Term {
    match term {
        v @ Term::Var(_) => {
            if unbound.contains_key(&v) {
                unbound.get(&v).cloned().unwrap()
            } else {
                v
            }
        }
        Term::Structure(mut s) => {
            let mut new_structure = Structure {
                name: s.name,
                arity: s.arity,
                args: Vec::new(),
            };
            let mut args = s.args;

            for arg in args {
                let new_arg = label(arg, unbound);
                new_structure.args.push(new_arg);
            }

            Term::Structure(new_structure)
        }
        t => t,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_exercise_2_1() {
        let mut machine = Machine::new();

        for instruction in &figure_2_3_instructions() {
            machine.execute_instruction(instruction);
        }

        assert!(!machine.fail);
        assert_eq!(
            "p(_H2, h(_H2, _H3), f(_H3))",
            show_cell(&machine, HeapAddr(7))
        );
        assert_eq!(machine.heap, figure_2_1_heap_representation())
    }

    #[test]
    fn test_exercise_2_2() {
        let mut machine = Machine::new();
        machine.heap = exercise_2_2_heap_representation();
        machine.unify(HeapAddr(6), HeapAddr(12));

        assert!(!machine.fail);
        assert_eq!(machine.heap, exercise_2_2_mutated_heap_representation());

        // Exercise 2.2: dereferenced bindings from aX (HEAP[4]) and aY (HEAP[15]).
        let x = format!("X = {}", show_cell(&machine, HeapAddr(4)));
        let y = format!("Y = {}", show_cell(&machine, HeapAddr(15)));

        assert_eq!("X = b", x);
        assert_eq!("Y = g(b, a)", y);
    }

    #[test]
    fn test_exercise_2_3() {
        let mut machine = Machine::new();

        for instruction in &figure_2_3_instructions() {
            machine.execute_instruction(instruction);
        }

        let w = machine.deref(Register(X(5)));
        let z = machine.deref(Register(X(2)));

        for instruction in &figure_2_4_instructions() {
            machine.execute_instruction(instruction);
        }

        let x = machine.deref(Register(X(5)));
        let y = machine.deref(Register(X(4)));
        let show = |store| show_cell(&machine, store);

        assert!(!machine.fail);
        assert_eq!("W = f(a)", format!("W = {}", show(w)));
        assert_eq!("X = f(a)", format!("X = {}", show(x)));
        assert_eq!("Y = f(f(a))", format!("Y = {}", show(y)));
        assert_eq!("Z = f(f(a))", format!("Z = {}", show(z)));
    }

    #[test]
    fn test_exercise_2_4() {
        let parser = parser::ExpressionParser::new();
        let query = parser.parse("p(f(X), h(Y, f(a)), Y).").unwrap();
        let program = parser.parse("p(Z, h(Z, W), f(W)).").unwrap();

        let mut query_allocation = TermMap::new();
        let mut query_set = TermSet::new();
        let mut program_allocation = TermMap::new();
        let mut program_set = TermSet::new();

        let query_instructions = compile_query(
            &query.structuralize().unwrap(),
            &mut query_allocation,
            &mut query_set,
        );
        let program_instructions = compile_fact(
            &program.structuralize().unwrap(),
            &mut program_allocation,
            &mut program_set,
        );

        let expected_query_instructions = vec![
            Instruction::PutStructure(Functor::from("f/1"), X(2)),
            Instruction::SetVariable(X(5)),
            Instruction::PutStructure(Functor::from("a/0"), X(7)),
            Instruction::PutStructure(Functor::from("f/1"), X(6)),
            Instruction::SetValue(X(7)),
            Instruction::PutStructure(Functor::from("h/2"), X(3)),
            Instruction::SetVariable(X(4)),
            Instruction::SetValue(X(6)),
            Instruction::PutStructure(Functor::from("p/3"), X(1)),
            Instruction::SetValue(X(2)),
            Instruction::SetValue(X(3)),
            Instruction::SetValue(X(4)),
        ];

        assert_eq!(query_instructions, expected_query_instructions);

        let expected_program_instructions = vec![
            Instruction::GetStructure(Functor::from("p/3"), X(1)),
            Instruction::UnifyVariable(X(2)),
            Instruction::UnifyVariable(X(3)),
            Instruction::UnifyVariable(X(4)),
            Instruction::GetStructure(Functor::from("h/2"), X(3)),
            Instruction::UnifyValue(X(2)),
            Instruction::UnifyVariable(X(5)),
            Instruction::GetStructure(Functor::from("f/1"), X(4)),
            Instruction::UnifyValue(X(5)),
        ];

        assert_eq!(program_instructions, expected_program_instructions);
    }

    #[test]
    fn test_exercise_2_5() {
        let (failed, bindings) = run_compiled_query_then_fact(
            "p(f(X), h(Y, f(a)), Y).",
            "p(Z, h(Z, W), f(W)).",
            &["X", "Y"],
            &["Z", "W"],
        );

        // Exercise 2.5: the MGU of Exercise 2.3 must be reproduced.
        assert!(!failed);
        assert_eq!(bindings, exercise_2_3_mgu());
    }

    #[test]
    fn test_exercise_2_6() {
        let mut machine = Machine::new();
        let instructions = figure_2_9_instructions();
        let (call, building) = instructions.split_last().unwrap();

        assert_eq!(*call, Instruction::Call(Functor::from("p/3")));

        for instruction in building {
            machine.execute_instruction(instruction);
        }

        assert!(!machine.fail);
        assert_eq!(machine.heap, figure_2_9_heap_representation());
        assert_eq!(machine.registers.h, 8);

        // Exercise 2.6: the same representation as the M0 code of Figure 2.3 (Figure 2.1),
        // minus the outer p/3, which L1 passes in argument registers instead. The layout
        // differs from Figure 2.1, so compare the terms A1-A3 hold: Z, h(Z, W), f(W).
        let show = |i| show_cell(&machine, Register(X(i)));

        assert_eq!("_H0", show(1));
        assert_eq!("h(_H0, _H4)", show(2));
        assert_eq!("f(_H4)", show(3));
    }

    #[test]
    fn test_exercise_2_7() {
        let mut machine = Machine::new();
        let query = CodeType::Query(Functor::from("p/3"));
        let fact = CodeType::Fact(Functor::from("p/3"));

        machine.push_instructions(&query, &figure_2_9_instructions());
        machine.push_instructions(&fact, &figure_2_10_instructions());
        machine.execute(&query);

        // Z and W live in X4 and X5, which the fact code reuses for X and Y.
        let z = machine.deref(Register(X(4)));
        let w = machine.deref(Register(X(5)));

        machine.execute(&fact);

        let x = machine.deref(Register(X(4)));
        let y = machine.deref(Register(X(5)));
        let show = |store| show_cell(&machine, store);

        // Hand trace of Figure 2.10 after Figure 2.9 (heap as in test_exercise_2_6, H = 8):
        //   get_structure f/1 A1  A1 -> heap[0] unbound: heap[8] = STR 9, heap[9] = f/1,
        //                         bind heap[0] = STR 9; write mode
        //   unify_variable X4     heap[10] = REF 10; X4 = REF 10                  (X)
        //   get_structure h/2 A2  A2 = STR 2 matches h/2: S = 3; read mode
        //   unify_variable X5     X5 = heap[3] = REF 0                            (Y)
        //   unify_variable X6     X6 = heap[4] = REF 4
        //   get_value X5 A3       unify heap[0] = f(heap[10]) with STR 6 = f(heap[7]):
        //                         heap[10] and heap[4] are unbound, bind heap[10] = REF 4
        //   get_structure f/1 X6  X6 -> heap[4] unbound: heap[11] = STR 12, heap[12] = f/1,
        //                         bind heap[4] = STR 12; write mode
        //   unify_variable X7     heap[13] = REF 13; X7 = REF 13
        //   get_structure a/0 X7  X7 -> heap[13] unbound: heap[14] = STR 15, heap[15] = a/0,
        //                         bind heap[13] = STR 15
        // So W = heap[4] = f(a), X = heap[10] -> heap[4] = f(a),
        // Z = heap[0] = f(heap[10]) = f(f(a)), Y = heap[0] = f(f(a)).
        assert!(!machine.fail);
        assert_eq!("W = f(a)", format!("W = {}", show(w)));
        assert_eq!("X = f(a)", format!("X = {}", show(x)));
        assert_eq!("Y = f(f(a))", format!("Y = {}", show(y)));
        assert_eq!("Z = f(f(a))", format!("Z = {}", show(z)));
    }

    #[test]
    fn test_exercise_2_8() {
        let parser = parser::ExpressionParser::new();
        let q = parser.parse("p(f(X), h(Y, f(a)), Y).").unwrap();
        let p = parser.parse("p(Z, h(Z, W), f(W)).").unwrap();
        let mut query_allocation = TermMap::new();
        let mut program_allocation = TermMap::new();
        let mut query_set = TermSet::new();
        let mut program_set = TermSet::new();

        let query_instructions = compile_query(
            &q.structuralize().unwrap(),
            &mut query_allocation,
            &mut query_set,
        );
        let program_instructions = compile_fact(
            &p.structuralize().unwrap(),
            &mut program_allocation,
            &mut program_set,
        );

        let expected_query_instructions = vec![
            Instruction::PutStructure(Functor::from("f/1"), X(1)),
            Instruction::SetVariable(X(4)),
            Instruction::PutStructure(Functor::from("a/0"), X(7)),
            Instruction::PutStructure(Functor::from("f/1"), X(6)),
            Instruction::SetValue(X(7)),
            Instruction::PutStructure(Functor::from("h/2"), X(2)),
            Instruction::SetVariable(X(5)),
            Instruction::SetValue(X(6)),
            Instruction::PutValue(X(5), X(3)),
            Instruction::Call(Functor::from("p/3")),
        ];

        let expected_program_instructions = vec![
            Instruction::GetVariable(X(4), X(1)),
            Instruction::GetStructure(Functor::from("h/2"), X(2)),
            Instruction::UnifyValue(X(4)),
            Instruction::UnifyVariable(X(5)),
            Instruction::GetStructure(Functor::from("f/1"), X(3)),
            Instruction::UnifyValue(X(5)),
            Instruction::Proceed,
        ];

        assert_eq!(&query_instructions, &expected_query_instructions);
        assert_eq!(&program_instructions, &expected_program_instructions);
    }

    // TODO: this currently runs the L0 code emitted by compile_query/compile_fact.
    // Once compile_query emits L1 code, it must run the Exercise 2.8 (L1) code via
    // `call` instead, which also means loading the fact before the query executes.
    #[test]
    fn test_exercise_2_9() {
        let (failed, bindings) = run_compiled_query_then_fact(
            "p(f(X), h(Y, f(a)), Y).",
            "p(Z, h(Z, W), f(W)).",
            &["X", "Y"],
            &["Z", "W"],
        );

        assert!(!failed);
        assert_eq!(bindings, exercise_2_3_mgu());
    }

    // Figure 2.5: deref must always follow a REF held in a register. A register is never
    // itself an unbound variable; only a heap cell <REF a> stored at address a is. Figure 2.3
    // leaves X2 = <REF 2> (Z at HEAP[2]), so register index and heap address coincide.
    #[test]
    fn test_deref_follows_register_ref_matching_register_index() {
        let mut machine = Machine::new();

        for instruction in &figure_2_3_instructions() {
            machine.execute_instruction(instruction);
        }

        assert_eq!(machine.get_x(2), Some(&Ref(2)));
        assert_eq!(machine.deref(Register(X(2))), HeapAddr(2));

        // Bind Z = a, then match b/0 against Z: Figure 2.6's get_structure must fail.
        machine.execute_instruction(&Instruction::GetStructure(Functor::from("a/0"), X(2)));
        assert!(!machine.fail);
        assert_eq!(machine.deref(Register(X(2))), HeapAddr(2));

        machine.execute_instruction(&Instruction::GetStructure(Functor::from("b/0"), X(2)));
        assert!(machine.fail);
    }

    // utility test functions

    // Compiles an L0 query and fact, runs them, and renders the bindings of
    // `query_vars` (read after the query) and `fact_vars` (read after the fact).
    // Returns whether the machine failed, and the bindings in argument order.
    fn run_compiled_query_then_fact(
        query: &str,
        fact: &str,
        query_vars: &[&str],
        fact_vars: &[&str],
    ) -> (bool, Vec<String>) {
        let parser = parser::ExpressionParser::new();
        let query = parser.parse(query).unwrap().structuralize().unwrap();
        let fact = parser.parse(fact).unwrap().structuralize().unwrap();
        let functor = Functor(query.name.clone(), query.arity);
        let mut query_allocation = TermMap::new();
        let mut program_allocation = TermMap::new();
        let query_instructions = compile_query(&query, &mut query_allocation, &mut TermSet::new());
        let program_instructions =
            compile_fact(&fact, &mut program_allocation, &mut TermSet::new());
        let mut machine = Machine::new();

        // L0 code has no call/proceed, so execute runs to the end of the code area.
        // Loading the fact only after the query has run keeps the two apart.
        machine.push_instructions(&CodeType::Query(functor.clone()), &query_instructions);
        machine.execute(&CodeType::Query(functor.clone()));

        // The fact code overwrites X registers, so deref the query variables first.
        let query_bindings = deref_vars(&machine, &query_allocation, query_vars);

        machine.push_instructions(&CodeType::Fact(functor.clone()), &program_instructions);
        machine.execute(&CodeType::Fact(functor));

        let fact_bindings = deref_vars(&machine, &program_allocation, fact_vars);
        let bindings = query_bindings
            .into_iter()
            .chain(fact_bindings)
            .map(|(var, store)| format!("{} = {}", var, show_cell(&machine, store)))
            .collect();

        (machine.fail, bindings)
    }

    // Derefs the register allocated to each named variable.
    fn deref_vars<'a>(
        machine: &Machine,
        allocation: &TermMap,
        vars: &[&'a str],
    ) -> Vec<(&'a str, Store)> {
        vars.iter()
            .map(|&var| {
                let register = allocation[&Term::Var(Var(var.to_string()))];
                (var, machine.deref(Register(register)))
            })
            .collect()
    }

    // Exercise 2.3: MGU of p(Z, h(Z, W), f(W)) and p(f(X), h(Y, f(a)), Y).
    fn exercise_2_3_mgu() -> Vec<&'static str> {
        vec!["X = f(a)", "Y = f(f(a))", "Z = f(f(a))", "W = f(a)"]
    }

    // Figure 2.9: Argument registers for L1 query ?- p(Z, h(Z, W), f(W)).
    fn figure_2_9_instructions() -> Instructions {
        vec![
            Instruction::PutVariable(X(4), X(1)),
            Instruction::PutStructure(Functor::from("h/2"), X(2)),
            Instruction::SetValue(X(4)),
            Instruction::SetVariable(X(5)),
            Instruction::PutStructure(Functor::from("f/1"), X(3)),
            Instruction::SetValue(X(5)),
            Instruction::Call(Functor::from("p/3")),
        ]
    }

    // Figure 2.10: Argument registers for L1 fact p(f(X), h(Y, f(a)), Y).
    fn figure_2_10_instructions() -> Instructions {
        vec![
            Instruction::GetStructure(Functor::from("f/1"), X(1)),
            Instruction::UnifyVariable(X(4)),
            Instruction::GetStructure(Functor::from("h/2"), X(2)),
            Instruction::UnifyVariable(X(5)),
            Instruction::UnifyVariable(X(6)),
            Instruction::GetValue(X(5), X(3)),
            Instruction::GetStructure(Functor::from("f/1"), X(6)),
            Instruction::UnifyVariable(X(7)),
            Instruction::GetStructure(Functor::from("a/0"), X(7)),
            Instruction::Proceed,
        ]
    }

    // Figure 2.3: Compiled code for L0 query ?- p(Z, h(Z, W), f(W)).
    fn figure_2_3_instructions() -> Instructions {
        vec![
            Instruction::PutStructure(Functor::from("h/2"), X(3)),
            Instruction::SetVariable(X(2)),
            Instruction::SetVariable(X(5)),
            Instruction::PutStructure(Functor::from("f/1"), X(4)),
            Instruction::SetValue(X(5)),
            Instruction::PutStructure(Functor::from("p/3"), X(1)),
            Instruction::SetValue(X(2)),
            Instruction::SetValue(X(3)),
            Instruction::SetValue(X(4)),
        ]
    }

    // Figure 2.4: Compiled code for L0 program p(f(X), h(Y, f(a)), Y).
    fn figure_2_4_instructions() -> Instructions {
        vec![
            Instruction::GetStructure(Functor::from("p/3"), X(1)),
            Instruction::UnifyVariable(X(2)),
            Instruction::UnifyVariable(X(3)),
            Instruction::UnifyVariable(X(4)),
            Instruction::GetStructure(Functor::from("f/1"), X(2)),
            Instruction::UnifyVariable(X(5)),
            Instruction::GetStructure(Functor::from("h/2"), X(3)),
            Instruction::UnifyValue(X(4)),
            Instruction::UnifyVariable(X(6)),
            Instruction::GetStructure(Functor::from("f/1"), X(6)),
            Instruction::UnifyVariable(X(7)),
            Instruction::GetStructure(Functor::from("a/0"), X(7)),
        ]
    }

    // Exercise 2.2: Heap representations for f(X, g(X, a)) and f(b, Y).
    fn exercise_2_2_heap_representation() -> Vec<Cell> {
        vec![
            Str(1),
            Func(Functor::from("a/0")),
            Str(3),
            Func(Functor::from("g/2")),
            Ref(4),
            Str(1),
            Str(7),
            Func(Functor::from("f/2")),
            Ref(4),
            Str(3),
            Str(11),
            Func(Functor::from("b/0")),
            Str(13),
            Func(Functor::from("f/2")),
            Str(11),
            Ref(15),
        ]
    }

    // Exercise 2.2: Heap representations for f(X, g(X, a)) and f(b, Y), post-unification.
    fn exercise_2_2_mutated_heap_representation() -> Vec<Cell> {
        vec![
            Str(1),
            Func(Functor::from("a/0")),
            Str(3),
            Func(Functor::from("g/2")),
            Str(11),
            Str(1),
            Str(7),
            Func(Functor::from("f/2")),
            Ref(4),
            Str(3),
            Str(11),
            Func(Functor::from("b/0")),
            Str(13),
            Func(Functor::from("f/2")),
            Str(11),
            Str(3),
        ]
    }

    fn figure_2_1_heap_representation() -> Vec<Cell> {
        vec![
            Str(1),
            Func(Functor::from("h/2")),
            Ref(2),
            Ref(3),
            Str(5),
            Func(Functor::from("f/1")),
            Ref(3),
            Str(8),
            Func(Functor::from("p/3")),
            Ref(2),
            Str(1),
            Str(5),
        ]
    }

    // Figure 2.9: Heap after the L1 query ?- p(Z, h(Z, W), f(W)), H starting at 0.
    // Hand-traced with the semantics of Figure 2.8 (put_variable) and Figure 2.2:
    //   put_variable X4 A1    heap[0] = REF 0;                 X4 = A1 = REF 0
    //   put_structure h/2 A2  heap[1] = STR 2, heap[2] = h/2;  A2 = STR 2
    //   set_value X4          heap[3] = REF 0
    //   set_variable X5       heap[4] = REF 4;                 X5 = REF 4
    //   put_structure f/1 A3  heap[5] = STR 6, heap[6] = f/1;  A3 = STR 6
    //   set_value X5          heap[7] = REF 4
    fn figure_2_9_heap_representation() -> Vec<Cell> {
        vec![
            Ref(0),
            Str(2),
            Func(Functor::from("h/2")),
            Ref(0),
            Ref(4),
            Str(6),
            Func(Functor::from("f/1")),
            Ref(4),
        ]
    }
}
