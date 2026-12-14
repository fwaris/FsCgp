use crate::{
    Genome, RandomSource, Spec,
    checkpoint::{Checkpoint, Individual},
    variation::{Crossover, Mutation},
};
use std::{
    cmp::Ordering,
    future::Future,
    pin::Pin,
    sync::atomic::{AtomicBool, Ordering as AtomicOrdering},
};
#[derive(Clone, Copy)]
pub enum Dataset {
    Full,
    Dropout { fraction: f64, every: usize },
}
#[derive(Clone, Copy)]
pub enum Replacement {
    Plus,
    Comma,
}
#[derive(Clone, Copy)]
pub enum Selection {
    Loss,
    Pareto,
}
pub struct Config {
    pub mu: usize,
    pub lambda: usize,
    pub immigrants: usize,
    pub replacement: Replacement,
    pub mutation: Mutation,
    pub crossover: Crossover,
    pub dataset: Dataset,
    pub selection: Selection,
    pub seed: i32,
    pub workers: usize,
    pub generations: usize,
}
impl Config {
    pub fn new(seed: i32) -> Self {
        Self {
            mu: 1,
            lambda: 4,
            immigrants: 0,
            replacement: Replacement::Plus,
            mutation: Mutation::SingleActive,
            crossover: Crossover::MutationOnly,
            dataset: Dataset::Full,
            selection: Selection::Loss,
            seed,
            workers: std::thread::available_parallelism().map_or(1, usize::from),
            generations: 10000,
        }
    }
}
#[derive(Debug, PartialEq)]
pub enum Status {
    Completed,
    Cancelled,
    Terminated,
}
pub struct Outcome<T> {
    pub status: Status,
    pub evaluations: usize,
    pub checkpoint: Checkpoint<T>,
}
impl<T> Outcome<T> {
    pub fn best(&self) -> &Individual<T> {
        best(&self.checkpoint.population)
    }
}
pub struct Stats {
    pub generation: usize,
    pub evaluations: usize,
    pub dataset_size: usize,
    pub best_loss: f64,
    pub best_complexity: usize,
    pub median_loss: f64,
}
pub struct Generation<'a, T> {
    pub parents: &'a [Individual<T>],
    pub offspring: &'a [Individual<T>],
    pub survivors: &'a [Individual<T>],
}
pub struct Context<'a, T> {
    pub generation: usize,
    pub parents: &'a [Individual<T>],
    pub seeds: &'a [i32],
    pub cancelled: &'a AtomicBool,
}
pub type BatchFuture<'a, T> = Pin<Box<dyn Future<Output = Result<Vec<Genome<T>>, String>> + 'a>>;
pub type Provider<'a, T> = dyn for<'b> FnMut(Context<'b, T>) -> BatchFuture<'b, T> + 'a;
fn cmp(a: f64, b: f64) -> Ordering {
    a.partial_cmp(&b)
        .unwrap_or_else(|| b.is_nan().cmp(&a.is_nan()))
}
fn best<T>(p: &[Individual<T>]) -> &Individual<T> {
    p.iter()
        .min_by(|a, b| cmp(a.loss, b.loss).then(a.complexity.cmp(&b.complexity)))
        .unwrap()
}
fn select<T: Clone>(
    p: &[Individual<T>],
    children: &[Individual<T>],
    cfg: &Config,
) -> Vec<Individual<T>> {
    let mut v = Vec::new();
    if matches!(cfg.replacement, Replacement::Plus) {
        v.extend(p.iter().map(|i| (i, 1)))
    }
    v.extend(children.iter().map(|i| (i, 0)));
    let mut out = vec![];
    while out.len() < cfg.mu {
        let (mut front, rest): (Vec<_>, Vec<_>) = v.iter().copied().partition(|(a, _)| {
            matches!(cfg.selection, Selection::Loss)
                || !v.iter().any(|(b, _)| {
                    b.loss <= a.loss
                        && b.complexity <= a.complexity
                        && (b.loss < a.loss || b.complexity < a.complexity)
                })
        });
        crate::sort::sort(&mut front, |(a, pa), (b, pb)| {
            cmp(a.loss, b.loss).then_with(|| match cfg.selection {
                Selection::Loss => (pa, a.complexity).cmp(&(pb, b.complexity)),
                Selection::Pareto => (a.complexity, pa).cmp(&(b.complexity, pb)),
            })
        });
        out.extend(
            front
                .into_iter()
                .take(cfg.mu - out.len())
                .map(|(i, _)| i.clone()),
        );
        v = rest
    }
    out
}
pub fn finite_loss(v: f64) -> f64 {
    if v.is_finite() { v } else { f64::MAX }
}
pub fn mean_loss<T: Clone>(
    s: &Spec<T>,
    g: &Genome<T>,
    cases: &[(Vec<T>, Vec<T>)],
    loss: impl Fn(&[T], &[T]) -> f64,
) -> Result<f64, String> {
    if cases.is_empty() {
        return Err("empty dataset".into());
    }
    let mut eval = s.evaluator(g)?;
    let mut pred = vec![];
    let mut sum = 0.0;
    for (row, expected) in cases {
        eval.evaluate_into(row, &mut pred)?;
        sum += finite_loss(loss(expected, &pred))
    }
    Ok(finite_loss(sum / cases.len() as f64))
}
impl<T: Clone + Send + Sync> Spec<T> {
    /// The observer receives the ordered generation and returns true to terminate.
    pub async fn run_async<D: Clone + Sync>(
        &self,
        cfg: &Config,
        all: &[D],
        initial: Option<&Genome<T>>,
        resume: Option<&Checkpoint<T>>,
        cancel: &AtomicBool,
        score: impl Fn(&[D], &Genome<T>) -> Result<f64, String> + Sync,
        mut provider: Option<&mut Provider<'_, T>>,
        mut observe: impl FnMut(&Stats, Generation<'_, T>) -> bool,
    ) -> Result<Outcome<T>, String> {
        if all.is_empty()
            || cfg.mu == 0
            || cfg.lambda == 0
            || cfg.workers == 0
            || cfg.generations == 0
            || (matches!(cfg.replacement, Replacement::Comma)
                && cfg.mu > cfg.lambda + cfg.immigrants)
            || (provider.is_some() && cfg.immigrants != 0)
        {
            return Err("invalid run configuration".into());
        }
        if let Dataset::Dropout { fraction, every } = cfg.dataset {
            if every == 0 || fraction <= 0.0 || resume.is_some() {
                return Err("invalid dropout configuration or resume".into());
            }
            crate::rng::probability(fraction)?
        }
        if let Some(g) = initial {
            self.validate(g)?
        }
        let mut master = RandomSource::new(cfg.seed);
        let sample = |r: &mut RandomSource| match cfg.dataset {
            Dataset::Full => Ok(std::borrow::Cow::Borrowed(all)),
            Dataset::Dropout { fraction, .. } => {
                r.sample(all, fraction).map(std::borrow::Cow::Owned)
            }
        };
        let mut data = sample(&mut master)?;
        let evaluate =
            |genomes: Vec<Genome<T>>, data: &[D]| -> Result<Vec<Individual<T>>, String> {
                let one = |g: Genome<T>| {
                    let (mask, _) = self.masks(&g)?;
                    let complexity = (0..self.nodes).filter(|i| mask[i * self.stride]).count();
                    Ok(Individual {
                        loss: score(data, &g)?,
                        genome: g,
                        complexity,
                    })
                };
                let n = genomes.len();
                if cfg.workers == 1 || n <= 1 {
                    return genomes.into_iter().map(one).collect();
                }
                let chunk = n.div_ceil(cfg.workers);
                std::thread::scope(|scope| {
                    let mut tasks = vec![];
                    let mut it = genomes.into_iter();
                    while it.len() > 0 {
                        let batch = it.by_ref().take(chunk).collect::<Vec<_>>();
                        tasks.push(scope.spawn(move || {
                            batch
                                .into_iter()
                                .map(one)
                                .collect::<Result<Vec<_>, String>>()
                        }))
                    }
                    let mut out = vec![];
                    for task in tasks {
                        out.extend(task.join().map_err(|_| "scorer thread failed")??)
                    }
                    Ok(out)
                })
            };
        let (mut parents, mut evaluations, mut gen_no) = if let Some(c) = resume {
            self.check_checkpoint(c)?;
            if c.population.len() != cfg.mu {
                return Err("wrong checkpoint population size".into());
            }
            master.0 = c.random_state;
            (c.population.clone(), 0, c.generation)
        } else {
            let p = (0..cfg.mu)
                .map(|i| {
                    if i == 0 && initial.is_some() {
                        initial.unwrap().clone()
                    } else {
                        self.random(&mut master)
                    }
                })
                .collect();
            (evaluate(p, &data)?, cfg.mu, 0)
        };
        let status = loop {
            if cancel.load(AtomicOrdering::Relaxed) {
                break Status::Cancelled;
            }
            if gen_no >= cfg.generations {
                break Status::Completed;
            }
            gen_no += 1;
            if matches!(cfg.dataset,Dataset::Dropout{every,..} if gen_no%every==0) {
                data = sample(&mut master)?;
                parents = evaluate(parents.into_iter().map(|i| i.genome).collect(), &data)?;
                evaluations += parents.len()
            }
            let seeds = (0..cfg.lambda)
                .map(|_| master.index(i32::MAX as usize) as i32)
                .collect::<Vec<_>>();
            let mut batch = if let Some(f) = provider.as_mut() {
                let v = f(Context {
                    generation: gen_no,
                    parents: &parents,
                    seeds: &seeds,
                    cancelled: cancel,
                })
                .await?;
                if v.len() != cfg.lambda {
                    return Err("wrong offspring batch size".into());
                }
                v
            } else {
                let mut children = vec![];
                for seed in seeds {
                    let mut r = RandomSource::new(seed);
                    let a = r.index(parents.len());
                    let mut b = a;
                    if parents.len() > 1 {
                        while b == a {
                            b = r.index(parents.len())
                        }
                    }
                    let child = self.crossover(
                        &parents[a].genome,
                        &parents[b].genome,
                        &mut r,
                        cfg.crossover,
                    )?;
                    children.push(self.mutate(&child, &mut r, cfg.mutation)?)
                }
                children
            };
            batch.extend((0..cfg.immigrants).map(|_| self.random(&mut master)));
            let offspring = evaluate(batch, &data)?;
            evaluations += offspring.len();
            let survivors = select(&parents, &offspring, cfg);
            let mut losses = survivors.iter().map(|i| i.loss).collect::<Vec<_>>();
            losses.sort_by(|a, b| cmp(*a, *b));
            let mid = losses.len() / 2;
            let median = if losses.len() % 2 == 1 {
                losses[mid]
            } else {
                (losses[mid - 1] + losses[mid]) / 2.0
            };
            let b = best(&survivors);
            let stop = observe(
                &Stats {
                    generation: gen_no,
                    evaluations,
                    dataset_size: data.len(),
                    best_loss: b.loss,
                    best_complexity: b.complexity,
                    median_loss: median,
                },
                Generation {
                    parents: &parents,
                    offspring: &offspring,
                    survivors: &survivors,
                },
            );
            parents = survivors;
            if stop {
                break Status::Terminated;
            }
        };
        Ok(Outcome {
            status,
            evaluations,
            checkpoint: Checkpoint {
                schema_version: 1,
                spec_fingerprint: self.fingerprint(),
                generation: gen_no,
                random_state: master.0,
                population: parents,
            },
        })
    }
    pub fn run<D: Clone + Sync>(
        &self,
        cfg: &Config,
        data: &[D],
        initial: Option<&Genome<T>>,
        resume: Option<&Checkpoint<T>>,
        cancel: &AtomicBool,
        score: impl Fn(&[D], &Genome<T>) -> Result<f64, String> + Sync,
        observe: impl FnMut(&Stats, Generation<'_, T>) -> bool,
    ) -> Result<Outcome<T>, String> {
        // Without an external provider the future completes on its first poll.
        let mut f = std::pin::pin!(
            self.run_async(cfg, data, initial, resume, cancel, score, None, observe)
        );
        match f
            .as_mut()
            .poll(&mut std::task::Context::from_waker(std::task::Waker::noop()))
        {
            std::task::Poll::Ready(r) => r,
            std::task::Poll::Pending => unreachable!(),
        }
    }
}
