use crate::{Genome, Spec};
use std::fmt::{Display, Write};
#[derive(Clone, Debug, PartialEq)]
pub enum Source<T> {
    Input(usize),
    Constant(T),
    Call(usize),
}
pub struct Call<'a, T> {
    pub id: usize,
    pub primitive: &'a crate::Primitive<T>,
    pub operands: Vec<Source<T>>,
}
pub struct Graph<'a, T> {
    pub calls: Vec<Call<'a, T>>,
    pub outputs: Vec<Source<T>>,
}
impl<T: Clone> Spec<T> {
    pub fn active_nodes(&self, g: &Genome<T>) -> Result<Vec<bool>, String> {
        let (mask, _) = self.masks(g)?;
        Ok((0..self.nodes).map(|n| mask[n * self.stride]).collect())
    }
    pub fn graph<'a>(&'a self, g: &Genome<T>) -> Result<Graph<'a, T>, String> {
        let active = self.active_nodes(g)?;
        let source = |id: usize| {
            if id < self.inputs {
                return Source::Input(id);
            }
            let off = (id - self.inputs) * self.stride;
            if self.op(g.genes[off]).is_none() {
                Source::Constant(g.constants[g.genes[off + 1]].clone())
            } else {
                Source::Call(id)
            }
        };
        let mut calls = vec![];
        for (n, on) in active.into_iter().enumerate() {
            let off = n * self.stride;
            if on && let Some(op) = self.op(g.genes[off]) {
                calls.push(Call {
                    id: n + self.inputs,
                    primitive: op,
                    operands: g.genes[off + 1..off + 1 + op.arity]
                        .iter()
                        .copied()
                        .map(source)
                        .collect(),
                })
            }
        }
        Ok(Graph {
            calls,
            outputs: g.genes[self.output_offset()..]
                .iter()
                .copied()
                .map(source)
                .collect(),
        })
    }
    pub fn evaluate_reference(&self, g: &Genome<T>, input: &[T]) -> Result<Vec<T>, String> {
        self.validate(g)?;
        if input.len() != self.inputs {
            return Err("input width mismatch".into());
        }
        fn visit<T: Clone>(
            s: &Spec<T>,
            g: &Genome<T>,
            row: &[T],
            cache: &mut [Option<T>],
            id: usize,
        ) -> T {
            if id < s.inputs {
                return row[id].clone();
            }
            let n = id - s.inputs;
            if let Some(v) = &cache[n] {
                return v.clone();
            }
            let off = n * s.stride;
            let v = if let Some(op) = s.op(g.genes[off]) {
                let args = g.genes[off + 1..off + 1 + op.arity]
                    .iter()
                    .map(|&id| visit(s, g, row, cache, id))
                    .collect::<Vec<_>>();
                (op.apply)(&args)
            } else {
                g.constants[g.genes[off + 1]].clone()
            };
            cache[n] = Some(v.clone());
            v
        }
        let mut cache = vec![None; self.nodes];
        Ok(g.genes[self.output_offset()..]
            .iter()
            .map(|&i| visit(self, g, input, &mut cache, i))
            .collect())
    }
}
impl<T: Display> Display for Source<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Input(i) => write!(f, "input[{i}]"),
            Self::Constant(x) => write!(f, "{x}"),
            Self::Call(id) => write!(f, "n{id}"),
        }
    }
}
impl<T: Display> Display for Graph<'_, T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for c in &self.calls {
            write!(f, "let n{} = {} ", c.id, c.primitive.description)?;
            for arg in &c.operands {
                write!(f, "{arg} ")?
            }
            f.write_char('\n')?
        }
        for (i, arg) in self.outputs.iter().enumerate() {
            writeln!(f, "o{i} = {arg}")?
        }
        Ok(())
    }
}
impl<T: Display> Display for Genome<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let join = |v: Vec<String>| v.join("; ");
        write!(
            f,
            "{{ Genes = [|{}|]; Constants = [|{}|] }}",
            join(self.genes.iter().map(ToString::to_string).collect()),
            join(self.constants.iter().map(ToString::to_string).collect())
        )
    }
}
