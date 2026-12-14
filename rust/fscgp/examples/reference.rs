use fscgp::{run::*, variation::*, *};
use std::{fs::File, path::PathBuf, sync::atomic::AtomicBool, time::Instant};
fn main() -> Result<(), String> {
    let args: Vec<_> = std::env::args().collect();
    let root = PathBuf::from(&args[1]);
    let s = Spec::new(
        2,
        2,
        24,
        Some(8),
        vec![
            Primitive::new("add", 2, |x: &[f64]| x[0] + x[1]),
            Primitive::new("sub", 2, |x: &[f64]| x[0] - x[1]),
            Primitive::new("mul", 2, |x: &[f64]| x[0] * x[1]),
        ],
        Some(Constants::floats(3, 10.)),
    )?;
    let cases = (0..256)
        .map(|i| {
            let x = (i % 31 - 15) as f64 / 16.;
            let y = (i % 13 - 6) as f64 / 8.;
            (vec![x, y], vec![x * x + y, x - y])
        })
        .collect::<Vec<_>>();
    let config = |mode, workers, generations| Config {
        mu: 6,
        lambda: 16,
        immigrants: 2,
        workers,
        generations,
        mutation: match mode {
            0 => Mutation::SingleActive,
            1 => Mutation::Point(0.07),
            _ => Mutation::WholeNode(0.12),
        },
        crossover: match mode {
            0 => Crossover::MutationOnly,
            1 => Crossover::Subgraph(0.7),
            _ => Crossover::NodeOnePoint(0.6),
        },
        dataset: if mode == 2 {
            Dataset::Dropout {
                fraction: 0.4,
                every: 3,
            }
        } else {
            Dataset::Full
        },
        replacement: if mode == 2 {
            Replacement::Comma
        } else {
            Replacement::Plus
        },
        selection: if mode == 1 {
            Selection::Pareto
        } else {
            Selection::Loss
        },
        ..Config::new(731)
    };
    let score = |d: &[(Vec<f64>, Vec<f64>)], g: &Genome<f64>| {
        mean_loss(&s, g, d, |y, p| {
            let a = y[0] - p[0];
            let b = y[1] - p[1];
            a * a + b * b
        })
    };
    let cancel = AtomicBool::new(false);
    let load = |name: String| s.load(File::open(root.join(name)).map_err(|e| e.to_string())?);
    if args[2] == "bench" {
        let workers = args[3].parse().unwrap();
        let repeats = args[4].parse().unwrap();
        for _ in 0..12 {
            s.run(
                &config(1, workers, 60),
                &cases,
                None,
                None,
                &cancel,
                score,
                |_, _| false,
            )?;
        }
        let start = Instant::now();
        for _ in 0..repeats {
            std::hint::black_box(s.run(
                &config(1, workers, 60),
                &cases,
                None,
                None,
                &cancel,
                score,
                |_, _| false,
            )?);
        }
        println!("{}", start.elapsed().as_secs_f64() * 1000.);
        return Ok(());
    }
    if args[2] == "finish" {
        let hop = load("fsharp-hop.json".into())?;
        let gold = load("fsharp-1-30.json".into())?;
        let out = s.run(
            &config(1, 4, 30),
            &cases,
            None,
            Some(&hop),
            &cancel,
            score,
            |_, _| false,
        )?;
        assert_eq!(out.checkpoint.population, gold.population);
        assert_eq!(out.checkpoint.random_state, gold.random_state);
        return Ok(());
    }
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Probe {
        genes: Vec<usize>,
        constants: Vec<f64>,
        mask: Vec<bool>,
        constant_mask: Vec<bool>,
        outputs: Vec<f64>,
        state: u64,
    }
    let probes: Vec<Probe> =
        serde_json::from_reader(File::open(root.join("operators.json")).unwrap()).unwrap();
    let mut stream = RandomSource::new(-199);
    for (i, want) in probes.into_iter().enumerate() {
        let left = s.random(&mut stream);
        let right = s.random(&mut stream);
        let cfg = config(i % 3, 1, 1);
        let crossed = s.crossover(&left, &right, &mut stream, cfg.crossover)?;
        let child = s.mutate(&crossed, &mut stream, cfg.mutation)?;
        assert_eq!(child.genes(), want.genes);
        assert_eq!(child.constants(), want.constants);
        assert_eq!(s.masks(&child)?, (want.mask, want.constant_mask));
        assert_eq!(s.evaluator(&child)?.evaluate(&cases[i].0)?, want.outputs);
        assert_eq!(stream.state(), want.state);
    }
    for workers in [1, 4] {
        for mode in 0..3 {
            let gold = (1..=30)
                .map(|i| load(format!("fsharp-{mode}-{i:02}.json")))
                .collect::<Result<Vec<_>, _>>()?;
            let outcome = s.run(
                &config(mode, workers, 30),
                &cases,
                None,
                None,
                &cancel,
                score,
                |stats, evaluated| {
                    assert_eq!(
                        evaluated.survivors,
                        gold[stats.generation - 1].population,
                        "mode {mode}, generation {}",
                        stats.generation
                    );
                    false
                },
            )?;
            assert_eq!(outcome.checkpoint.random_state, gold[29].random_state);
            if mode == 1 {
                let resumed = s.run(
                    &config(mode, workers, 30),
                    &cases,
                    None,
                    Some(&gold[14]),
                    &cancel,
                    score,
                    |_, _| false,
                )?;
                assert_eq!(resumed.checkpoint.population, gold[29].population);
                assert_eq!(resumed.checkpoint.random_state, gold[29].random_state);
                let hop = s.run(
                    &config(mode, workers, 20),
                    &cases,
                    None,
                    Some(&gold[14]),
                    &cancel,
                    score,
                    |_, _| false,
                )?;
                s.save(
                    File::create(root.join("rust-hop.json")).unwrap(),
                    &hop.checkpoint,
                )?;
                let half = s.run(
                    &config(mode, workers, 15),
                    &cases,
                    None,
                    None,
                    &cancel,
                    score,
                    |_, _| false,
                )?;
                s.save(
                    File::create(root.join("rust-half.json")).unwrap(),
                    &half.checkpoint,
                )?;
            }
        }
    }
    println!("PASS 180 ordered survivor populations and bidirectional-compatible checkpoints");
    Ok(())
}
