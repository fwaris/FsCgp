use crate::{Genome, RandomSource, Spec, rng::probability};
#[derive(Clone, Copy)]
pub enum Mutation {
    Point(f64),
    SingleActive,
    WholeNode(f64),
}
#[derive(Clone, Copy)]
pub enum Crossover {
    MutationOnly,
    NodeOnePoint(f64),
    Subgraph(f64),
}
fn different(r: &mut RandomSource, old: usize, options: &[usize]) -> Option<usize> {
    let count = options.iter().filter(|&&x| x != old).count();
    if count == 0 {
        return None;
    }
    options
        .iter()
        .copied()
        .filter(|&x| x != old)
        .nth(r.index(count))
}
impl<T: Clone> Spec<T> {
    fn change(&self, g: &mut Genome<T>, i: usize, r: &mut RandomSource) -> bool {
        if i >= g.genes.len() {
            let k = i - g.genes.len();
            let spec = self.constants.as_ref().unwrap();
            for _ in 0..16 {
                let x = (spec.evolve)(r, &g.constants[k]);
                if !(spec.equal)(&g.constants[k], &x) {
                    g.constants[k] = x;
                    return true;
                }
            }
            return false;
        }
        let old = g.genes[i];
        let next = if i >= self.output_offset() {
            different(r, old, &(0..self.references()).collect::<Vec<_>>())
        } else {
            let n = i / self.stride;
            let local = i % self.stride;
            let off = n * self.stride;
            let sources = self.connection_sources(n);
            if local == 0 {
                let Some(id) = different(r, old, &(0..self.op_count()).collect::<Vec<_>>()) else {
                    return false;
                };
                for j in 1..self.stride {
                    if j == 1 && self.op(id).is_none() {
                        g.genes[off + j] = r.index(self.constant_count())
                    } else if !sources.contains(&g.genes[off + j]) {
                        g.genes[off + j] = sources[r.index(sources.len())]
                    }
                }
                Some(id)
            } else if local == 1 && self.op(g.genes[off]).is_none() {
                different(r, old, &(0..self.constant_count()).collect::<Vec<_>>())
            } else {
                different(r, old, &sources)
            }
        };
        if let Some(v) = next {
            g.genes[i] = v;
            true
        } else {
            false
        }
    }
    pub fn mutate(
        &self,
        g: &Genome<T>,
        r: &mut RandomSource,
        policy: Mutation,
    ) -> Result<Genome<T>, String> {
        self.validate(g)?;
        let mut child = g.clone();
        let loci = g.genes.len() + g.constants.len();
        match policy {
            Mutation::Point(rate) => {
                probability(rate)?;
                for i in 0..loci {
                    if r.unit() < rate {
                        self.change(&mut child, i, r);
                    }
                }
            }
            Mutation::WholeNode(rate) => {
                probability(rate)?;
                for n in 0..self.nodes {
                    if r.unit() < rate {
                        let range = n * self.stride..(n + 1) * self.stride;
                        for _ in 0..16 {
                            self.draw_node(n, r, &mut child.genes[range.clone()]);
                            if child.genes[range.clone()] != g.genes[range.clone()] {
                                break;
                            }
                        }
                    }
                }
                for i in self.output_offset()..loci {
                    if r.unit() < rate {
                        self.change(&mut child, i, r);
                    }
                }
            }
            Mutation::SingleActive => {
                let (mut active, constants) = self.masks(g)?;
                active.extend(constants);
                for _ in 0..16.max(loci * 4) {
                    let i = r.index(loci);
                    if self.change(&mut child, i, r) && active[i] {
                        return Ok(child);
                    }
                }
                let mut remaining: Vec<_> = (0..loci).filter(|&i| active[i]).collect();
                r.shuffle(&mut remaining);
                for i in remaining {
                    if self.change(&mut child, i, r) {
                        return Ok(child);
                    }
                }
                return Err("no mutable active locus".into());
            }
        }
        Ok(child)
    }
    pub fn crossover(
        &self,
        a: &Genome<T>,
        b: &Genome<T>,
        r: &mut RandomSource,
        policy: Crossover,
    ) -> Result<Genome<T>, String> {
        self.validate(a)?;
        self.validate(b)?;
        let mut child = a.clone();
        let rate = match policy {
            Crossover::MutationOnly => return Ok(child),
            Crossover::NodeOnePoint(p) | Crossover::Subgraph(p) => p,
        };
        probability(rate)?;
        if r.unit() >= rate {
            return Ok(child);
        }
        if matches!(policy, Crossover::Subgraph(_)) {
            let (mask, _) = self.masks(b)?;
            let active: Vec<_> = (0..self.nodes).filter(|&n| mask[n * self.stride]).collect();
            if !active.is_empty() {
                let root = self.inputs + active[r.index(active.len())];
                let mut pending = vec![root];
                let mut seen = vec![false; self.nodes];
                while let Some(id) = pending.pop() {
                    if id < self.inputs || seen[id - self.inputs] {
                        continue;
                    }
                    seen[id - self.inputs] = true;
                    let off = (id - self.inputs) * self.stride;
                    let block = &b.genes[off..off + self.stride];
                    child.genes[off..off + self.stride].copy_from_slice(block);
                    if let Some(op) = self.op(block[0]) {
                        pending.extend_from_slice(&block[1..1 + op.arity])
                    }
                }
                child.genes[self.output_offset() + r.index(self.outputs)] = root;
                child.constants.clone_from(&b.constants);
                return Ok(child);
            }
        }
        if self.nodes > 1 {
            let start = (1 + r.index(self.nodes - 1)) * self.stride;
            child.genes[start..self.output_offset()]
                .copy_from_slice(&b.genes[start..self.output_offset()])
        }
        if r.unit() < 0.5 {
            child.genes[self.output_offset()..].copy_from_slice(&b.genes[self.output_offset()..])
        }
        if !child.constants.is_empty() && r.unit() < 0.5 {
            child.constants.clone_from(&b.constants)
        }
        Ok(child)
    }
}
