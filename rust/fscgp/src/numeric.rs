//! Register-based evaluator for caller-supplied scalar primitives.
use crate::{Genome, Spec};
#[derive(Clone, Copy)]
pub enum Scalar {
    Nullary(fn() -> f64),
    Unary(fn(f64) -> f64),
    Binary(fn(f64, f64) -> f64),
}
impl Scalar {
    fn arity(self) -> usize {
        match self {
            Self::Nullary(_) => 0,
            Self::Unary(_) => 1,
            Self::Binary(_) => 2,
        }
    }
}
enum Step {
    Const(f64),
    Op(Scalar, usize, usize),
}
pub struct Numeric {
    width: usize,
    program: Vec<(usize, Step)>,
    values: Vec<f64>,
    outputs: Vec<usize>,
}
impl Spec<f64> {
    /// Scalar functions are supplied in the same order as the specification's primitives.
    pub fn numeric(&self, g: &Genome<f64>, ops: &[Scalar]) -> Result<Numeric, String> {
        if ops.len() != self.ops.len()
            || ops.iter().zip(&self.ops).any(|(a, b)| a.arity() != b.arity)
        {
            return Err("scalar table differs from specification".into());
        }
        let eval = self.evaluator(g)?;
        let mut program = vec![];
        for inst in eval.program {
            match inst {
                super::Instruction::Constant(i, v) => program.push((i, Step::Const(v))),
                super::Instruction::Call(i, _, args) => {
                    let id = g.genes[(i - self.inputs) * self.stride]
                        - self.constants.is_some() as usize;
                    program.push((
                        i,
                        Step::Op(
                            ops[id],
                            args.first().copied().unwrap_or(0),
                            args.get(1).copied().unwrap_or(0),
                        ),
                    ))
                }
            }
        }
        Ok(Numeric {
            width: self.inputs,
            program,
            values: vec![0.; self.nodes],
            outputs: eval.outputs,
        })
    }
}
impl Numeric {
    pub fn evaluate_into(&mut self, row: &[f64], out: &mut [f64]) -> Result<(), String> {
        if row.len() != self.width || out.len() != self.outputs.len() {
            return Err("wrong numeric row dimensions".into());
        }
        let get = |i: usize, values: &[f64]| {
            if i < row.len() {
                row[i]
            } else {
                values[i - row.len()]
            }
        };
        for (i, step) in &self.program {
            let value = match *step {
                Step::Const(c) => c,
                Step::Op(Scalar::Nullary(f), _, _) => f(),
                Step::Op(Scalar::Unary(f), a, _) => f(get(a, &self.values)),
                Step::Op(Scalar::Binary(f), a, b) => f(get(a, &self.values), get(b, &self.values)),
            };
            self.values[*i - self.width] = value
        }
        for (v, &i) in out.iter_mut().zip(&self.outputs) {
            *v = get(i, &self.values)
        }
        Ok(())
    }
}
