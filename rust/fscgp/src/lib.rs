#![doc = include_str!("../README.md")]
pub mod checkpoint;
pub mod rng;
pub mod run;
pub mod variation;
pub use rng::RandomSource;
use serde::{Deserialize, Serialize};
use std::collections::HashSet;
use std::sync::Arc;

pub type Operation<T> = Arc<dyn Fn(&[T]) -> T + Send + Sync>;
pub struct Primitive<T> {
    pub key: String,
    pub description: String,
    pub arity: usize,
    pub apply: Operation<T>,
}
impl<T> Primitive<T> {
    pub fn new(key: &str, arity: usize, apply: impl Fn(&[T]) -> T + Send + Sync + 'static) -> Self {
        Self {
            key: key.into(),
            description: key.into(),
            arity,
            apply: Arc::new(apply),
        }
    }
}
pub type Generator<T> = Box<dyn Fn(&mut RandomSource) -> T + Send + Sync>;
pub type Evolution<T> = Box<dyn Fn(&mut RandomSource, &T) -> T + Send + Sync>;
pub type Equality<T> = Box<dyn Fn(&T, &T) -> bool + Send + Sync>;
pub struct Constants<T> {
    pub count: usize,
    pub generate: Generator<T>,
    pub evolve: Evolution<T>,
    pub equal: Equality<T>,
}
impl Constants<f64> {
    pub fn floats(count: usize, max: f64) -> Self {
        assert!(count > 0 && max >= 0.0);
        Self {
            count,
            generate: Box::new(move |r| (r.unit() * 2.0 - 1.0) * max),
            evolve: Box::new(|r, x| x + (r.unit() * 2.0 - 1.0)),
            equal: Box::new(|a, b| a == b),
        }
    }
}
impl Constants<i32> {
    pub fn integers(count: usize, max: i32) -> Self {
        assert!(count > 0 && max >= 0);
        Self {
            count,
            generate: Box::new(move |r| (r.index(2 * max as usize + 1) as i64 - max as i64) as i32),
            evolve: Box::new(|r, x| {
                if r.unit() < 0.5 {
                    x.wrapping_sub(1)
                } else {
                    x.wrapping_add(1)
                }
            }),
            equal: Box::new(|a, b| a == b),
        }
    }
}
#[derive(Clone, Debug, Serialize, Deserialize, PartialEq)]
#[serde(rename_all = "PascalCase")]
pub struct Genome<T> {
    genes: Vec<usize>,
    constants: Vec<T>,
}
impl<T> Genome<T> {
    pub fn genes(&self) -> &[usize] {
        &self.genes
    }
    pub fn constants(&self) -> &[T] {
        &self.constants
    }
}
pub struct Spec<T> {
    inputs: usize,
    outputs: usize,
    nodes: usize,
    back: Option<usize>,
    ops: Vec<Primitive<T>>,
    constants: Option<Constants<T>>,
    stride: usize,
}
impl<T> Spec<T> {
    pub fn new(
        inputs: usize,
        outputs: usize,
        nodes: usize,
        back: Option<usize>,
        ops: Vec<Primitive<T>>,
        constants: Option<Constants<T>>,
    ) -> Result<Self, String> {
        let mut keys = HashSet::new();
        if inputs == 0
            || outputs == 0
            || nodes == 0
            || ops.is_empty()
            || constants.as_ref().is_some_and(|c| c.count == 0)
            || ops.iter().any(|op| {
                op.key.trim().is_empty()
                    || !keys.insert(&op.key)
                    || (constants.is_some() && op.key == "const")
            })
        {
            return Err("invalid topology or primitive table".into());
        }
        let stride = ops
            .iter()
            .map(|op| op.arity)
            .max()
            .unwrap()
            .max(constants.is_some() as usize)
            .checked_add(1)
            .ok_or("arity overflow")?;
        nodes
            .checked_mul(stride)
            .and_then(|x| x.checked_add(outputs))
            .ok_or("genome size overflow")?;
        inputs.checked_add(nodes).ok_or("reference overflow")?;
        Ok(Self {
            inputs,
            outputs,
            nodes,
            back,
            ops,
            constants,
            stride,
        })
    }
    pub fn input_count(&self) -> usize {
        self.inputs
    }
    pub fn output_count(&self) -> usize {
        self.outputs
    }
    pub fn node_count(&self) -> usize {
        self.nodes
    }
    pub fn node_len(&self) -> usize {
        self.stride
    }
    pub fn output_offset(&self) -> usize {
        self.nodes * self.stride
    }
    pub fn references(&self) -> usize {
        self.inputs + self.nodes
    }
    fn op_count(&self) -> usize {
        self.ops.len() + self.constants.is_some() as usize
    }
    pub fn constant_count(&self) -> usize {
        self.constants.as_ref().map_or(0, |c| c.count)
    }
    fn op(&self, id: usize) -> Option<&Primitive<T>> {
        id.checked_sub(self.constants.is_some() as usize)
            .map(|i| &self.ops[i])
    }
    pub fn is_input(&self, id: usize) -> bool {
        id < self.inputs
    }
    pub fn is_output_gene(&self, index: usize) -> bool {
        index >= self.output_offset()
    }
    pub fn is_function_gene(&self, index: usize) -> bool {
        index < self.output_offset() && index.is_multiple_of(self.stride)
    }
    pub fn genome_offset(&self, node_id: usize) -> usize {
        (node_id - self.inputs) * self.stride
    }
    pub fn node_id_for_gene(&self, index: usize) -> usize {
        self.inputs + index / self.stride
    }
    pub fn is_constant(&self, function_id: usize) -> bool {
        self.constants.is_some() && function_id == 0
    }
    pub fn primitives(&self) -> &[Primitive<T>] {
        &self.ops
    }
    pub fn back_level(&self) -> Option<usize> {
        self.back
    }
    /// Accepts the zero-based computational node index, excluding the inputs.
    pub fn connection_sources(&self, node: usize) -> Vec<usize> {
        (0..self.inputs)
            .chain(
                self.inputs + node.saturating_sub(self.back.unwrap_or(self.nodes))
                    ..self.inputs + node,
            )
            .collect()
    }
    pub fn genome(&self, genes: Vec<usize>, constants: Vec<T>) -> Result<Genome<T>, String> {
        let g = Genome { genes, constants };
        self.validate(&g)?;
        Ok(g)
    }
    pub fn validate(&self, g: &Genome<T>) -> Result<(), String> {
        if g.genes.len() != self.output_offset() + self.outputs
            || g.constants.len() != self.constant_count()
        {
            return Err("wrong genome length".into());
        }
        for (n, block) in g.genes[..self.output_offset()]
            .chunks_exact(self.stride)
            .enumerate()
        {
            if block[0] >= self.op_count() {
                return Err("unknown primitive".into());
            }
            for (j, &v) in block[1..].iter().enumerate() {
                let valid = if j == 0 && self.op(block[0]).is_none() {
                    v < self.constant_count()
                } else {
                    v < self.inputs
                        || (v < self.inputs + n
                            && v >= self.inputs + n.saturating_sub(self.back.unwrap_or(self.nodes)))
                };
                if !valid {
                    return Err("invalid node operand".into());
                }
            }
        }
        if g.genes[self.output_offset()..]
            .iter()
            .any(|&v| v >= self.references())
        {
            return Err("invalid output".into());
        }
        Ok(())
    }
    fn draw_node(&self, n: usize, r: &mut RandomSource, block: &mut [usize]) {
        let sources = self.connection_sources(n);
        let id = r.index(self.op_count());
        block[0] = id;
        for (i, v) in block[1..].iter_mut().enumerate() {
            *v = if i == 0 && self.op(id).is_none() {
                r.index(self.constant_count())
            } else {
                sources[r.index(sources.len())]
            }
        }
    }
    pub fn random(&self, r: &mut RandomSource) -> Genome<T> {
        let constants = self
            .constants
            .iter()
            .flat_map(|c| (0..c.count).map(|_| (c.generate)(r)).collect::<Vec<_>>())
            .collect();
        let mut genes = vec![0; self.output_offset() + self.outputs];
        for (n, block) in genes[..self.output_offset()]
            .chunks_mut(self.stride)
            .enumerate()
        {
            self.draw_node(n, r, block)
        }
        for v in &mut genes[self.output_offset()..] {
            *v = r.index(self.references())
        }
        Genome { genes, constants }
    }
    pub fn masks(&self, g: &Genome<T>) -> Result<(Vec<bool>, Vec<bool>), String> {
        self.validate(g)?;
        let mut genes = vec![false; g.genes.len()];
        let mut constants = vec![false; g.constants.len()];
        genes[self.output_offset()..].fill(true);
        let mut stack = g.genes[self.output_offset()..].to_vec();
        while let Some(id) = stack.pop() {
            if id < self.inputs {
                continue;
            }
            let off = (id - self.inputs) * self.stride;
            if genes[off] {
                continue;
            }
            genes[off] = true;
            if let Some(op) = self.op(g.genes[off]) {
                genes[off + 1..off + 1 + op.arity].fill(true);
                stack.extend_from_slice(&g.genes[off + 1..off + 1 + op.arity])
            } else {
                genes[off + 1] = true;
                constants[g.genes[off + 1]] = true
            }
        }
        Ok((genes, constants))
    }
}
enum Instruction<'a, T> {
    Constant(usize, T),
    Call(usize, &'a Primitive<T>, Vec<usize>),
}
pub struct Evaluator<'a, T> {
    inputs: usize,
    registers: Vec<Option<T>>,
    scratch: Vec<T>,
    program: Vec<Instruction<'a, T>>,
    outputs: Vec<usize>,
}
impl<T: Clone> Spec<T> {
    pub fn evaluator<'a>(&'a self, g: &Genome<T>) -> Result<Evaluator<'a, T>, String> {
        self.validate(g)?;
        let mut seen = vec![false; self.references()];
        let mut program = vec![];
        // F# compiles first-use depth-first order, including shared calls only once.
        let outputs = g.genes[self.output_offset()..].to_vec();
        let mut stack: Vec<_> = outputs.iter().rev().map(|&id| (id, false)).collect();
        while let Some((id, emit)) = stack.pop() {
            if id < self.inputs {
                continue;
            }
            let off = (id - self.inputs) * self.stride;
            if emit {
                if let Some(op) = self.op(g.genes[off]) {
                    program.push(Instruction::Call(
                        id,
                        op,
                        g.genes[off + 1..off + 1 + op.arity].to_vec(),
                    ))
                } else {
                    program.push(Instruction::Constant(
                        id,
                        g.constants[g.genes[off + 1]].clone(),
                    ))
                }
            } else if !seen[id] {
                seen[id] = true;
                stack.push((id, true));
                if let Some(op) = self.op(g.genes[off]) {
                    stack.extend(
                        g.genes[off + 1..off + 1 + op.arity]
                            .iter()
                            .rev()
                            .map(|&i| (i, false)),
                    )
                }
            }
        }
        Ok(Evaluator {
            inputs: self.inputs,
            registers: vec![None; self.nodes],
            scratch: Vec::with_capacity(self.stride - 1),
            program,
            outputs,
        })
    }
}
impl<T: Clone> Evaluator<'_, T> {
    pub fn evaluate_into(&mut self, row: &[T], out: &mut Vec<T>) -> Result<(), String> {
        if row.len() != self.inputs {
            return Err("input width mismatch".into());
        }
        let read = |i: usize, regs: &[Option<T>]| {
            if i < self.inputs {
                row[i].clone()
            } else {
                regs[i - self.inputs].as_ref().unwrap().clone()
            }
        };
        for instruction in &self.program {
            let (id, value) = match instruction {
                Instruction::Constant(id, v) => (*id, v.clone()),
                Instruction::Call(id, op, args) => {
                    self.scratch.clear();
                    self.scratch
                        .extend(args.iter().map(|&i| read(i, &self.registers)));
                    (*id, (op.apply)(&self.scratch))
                }
            };
            self.registers[id - self.inputs] = Some(value)
        }
        out.clear();
        out.extend(self.outputs.iter().map(|&i| read(i, &self.registers)));
        Ok(())
    }
    pub fn evaluate(&mut self, row: &[T]) -> Result<Vec<T>, String> {
        let mut out = Vec::new();
        self.evaluate_into(row, &mut out)?;
        Ok(out)
    }
    pub fn batch(&mut self, rows: &[T], out: &mut Vec<T>) -> Result<(), String> {
        if !rows.len().is_multiple_of(self.inputs) {
            return Err("partial input row".into());
        }
        let mut row_out = Vec::new();
        out.clear();
        for row in rows.chunks_exact(self.inputs) {
            self.evaluate_into(row, &mut row_out)?;
            out.extend_from_slice(&row_out)
        }
        Ok(())
    }
}

pub mod graph;
pub mod numeric;
pub mod observable;
mod sort;
