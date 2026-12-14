use fscgp::{numeric::Scalar, run::*, variation::*, *};
use std::{
    future::Future,
    sync::{Arc, atomic::AtomicBool, mpsc},
    task::{Context as TaskContext, Poll, Wake, Waker},
    thread,
    time::Duration,
};
fn spec() -> Spec<f64> {
    Spec::new(
        2,
        2,
        8,
        Some(1),
        vec![
            Primitive::new("sum", 2, |x: &[f64]| x[0] + x[1]),
            Primitive::new("neg", 1, |x: &[f64]| -x[0]),
        ],
        Some(Constants::floats(2, 1.)),
    )
    .unwrap()
}
#[test]
fn generic_reference_masks_and_numeric_batch() {
    let s = spec();
    let mut r = RandomSource::new(-105);
    for _ in 0..100 {
        let g = s.random(&mut r);
        let mut a = s.evaluator(&g).unwrap();
        let mut b = s
            .numeric(&g, &[Scalar::Binary(|x, y| x + y), Scalar::Unary(|x| -x)])
            .unwrap();
        let rows = [2., 3., -1., 7., 0., 0.];
        let mut batch = vec![];
        a.batch(&rows, &mut batch).unwrap();
        for (i, row) in rows.chunks_exact(2).enumerate() {
            let expected = s.evaluate_reference(&g, row).unwrap();
            let mut out = [0.; 2];
            b.evaluate_into(row, &mut out).unwrap();
            assert_eq!(out.as_slice(), expected);
            assert_eq!(expected, batch[i * 2..i * 2 + 2]);
        }
        let graph = s.graph(&g).unwrap();
        assert_eq!(graph.outputs.len(), 2);
        assert_eq!(s.active_nodes(&g).unwrap().len(), 8);
        assert!(a.batch(&[2.], &mut batch).is_err())
    }
}
#[test]
fn arbitrary_primitives_and_shared_nodes() {
    let s = Spec::new(
        1,
        2,
        2,
        None,
        vec![
            Primitive::new("join", 3, |x: &[String]| x.join("")),
            Primitive::new("empty", 0, |_| String::new()),
        ],
        None,
    )
    .unwrap();
    let g = s
        .genome(vec![0, 0, 0, 0, 0, 1, 1, 1, 1, 2], vec![])
        .unwrap();
    assert_eq!(
        s.evaluator(&g).unwrap().evaluate(&["x".into()]).unwrap(),
        ["xxx", "xxxxxxxxx"]
    );
    assert_eq!(s.graph(&g).unwrap().calls.len(), 2);
}
#[test]
fn topology_validation_and_genome_interchange() {
    let s = spec();
    assert!(s.genome(vec![], vec![]).is_err());
    assert!(Spec::<i32>::new(0, 1, 2, None, vec![], None).is_err());
    assert!(
        Spec::new(
            1,
            1,
            2,
            None,
            vec![Primitive::new("const", 1, |v: &[i32]| v[0])],
            Some(Constants::integers(1, 2))
        )
        .is_err()
    );
    assert_eq!(s.connection_sources(5), [0, 1, 6]);
    let mut r = RandomSource::new(3);
    let g = s.random(&mut r);
    let mut out = vec![];
    s.save_genome(&mut out, &g).unwrap();
    assert_eq!(g, s.load_genome(&*out).unwrap());
    let mut doc: serde_json::Value = serde_json::from_slice(&out).unwrap();
    doc["SpecFingerprint"] = "different".into();
    assert!(s.load(doc.to_string().as_bytes()).is_err());
    let mut genes = g.genes().to_vec();
    genes[1] = 400;
    assert!(s.genome(genes, g.constants().to_vec()).is_err());
}
#[test]
fn mutation_crossover_and_sampling() {
    let s = spec();
    let mut r = RandomSource::new(15);
    let p = s.random(&mut r);
    assert_eq!(p, s.mutate(&p, &mut r, Mutation::Point(0.)).unwrap());
    let q = s.random(&mut r);
    let (mask, constants) = s.masks(&p).unwrap();
    for _ in 0..100 {
        let g = s.mutate(&p, &mut r, Mutation::SingleActive).unwrap();
        assert!(
            mask.iter()
                .enumerate()
                .any(|(i, on)| *on && p.genes()[i] != g.genes()[i])
                || constants
                    .iter()
                    .enumerate()
                    .any(|(i, on)| *on && p.constants()[i] != g.constants()[i])
        );
        for policy in [Crossover::Subgraph(1.), Crossover::NodeOnePoint(1.)] {
            s.validate(&s.crossover(&p, &q, &mut r, policy).unwrap())
                .unwrap()
        }
    }
    assert!(s.mutate(&p, &mut r, Mutation::Point(f64::NAN)).is_err());
    assert_eq!(r.sample(&[1, 2], 0.01).unwrap().len(), 1);
}
struct ThreadWake(thread::Thread);
impl Wake for ThreadWake {
    fn wake(self: Arc<Self>) {
        self.0.unpark()
    }
}
fn wait<F: Future>(f: F) -> F::Output {
    let mut f = std::pin::pin!(f);
    let w = Waker::from(Arc::new(ThreadWake(thread::current())));
    loop {
        if let Poll::Ready(v) = f.as_mut().poll(&mut TaskContext::from_waker(&w)) {
            return v;
        }
        thread::park()
    }
}
#[test]
fn provider_and_observer() {
    let s = spec();
    let cfg = Config {
        mu: 3,
        lambda: 4,
        workers: 2,
        generations: 3,
        ..Config::new(11)
    };
    let cancel = AtomicBool::new(false);
    let mut observations = 0;
    fn provider(c: Context<'_, f64>) -> BatchFuture<'_, f64> {
        Box::pin(async move {
            Ok(c.seeds
                .iter()
                .map(|_| c.parents[0].genome.clone())
                .collect())
        })
    }
    let outcome = wait(s.run_async(
        &cfg,
        &[1],
        None,
        None,
        &cancel,
        |_, _| Ok(0.),
        Some(&mut provider),
        |stats, e| {
            assert_eq!(e.offspring.len(), 4);
            assert_eq!(e.survivors.len(), 3);
            observations += 1;
            stats.generation == 2
        },
    ))
    .unwrap();
    assert_eq!(observations, 2);
    assert_eq!(outcome.status, Status::Terminated);
    assert_eq!(outcome.evaluations, 11);
    fn short(_: Context<'_, f64>) -> BatchFuture<'_, f64> {
        Box::pin(async { Ok(vec![]) })
    }
    assert!(
        wait(s.run_async(
            &cfg,
            &[1],
            None,
            None,
            &cancel,
            |_, _| Ok(0.),
            Some(&mut short),
            |_, _| false
        ))
        .is_err()
    );
    let cancelled = s
        .run(
            &cfg,
            &[1],
            None,
            None,
            &AtomicBool::new(true),
            |_, _| Ok(0.),
            |_, _| false,
        )
        .unwrap();
    assert_eq!(cancelled.status, Status::Cancelled);
    assert_eq!(cancelled.checkpoint.generation, 0);
}
#[test]
fn dropout_and_nonfinite() {
    let s = spec();
    let mut cfg = Config {
        mu: 2,
        lambda: 3,
        generations: 4,
        workers: 1,
        dataset: Dataset::Dropout {
            fraction: 0.5,
            every: 2,
        },
        ..Config::new(4)
    };
    let cancel = AtomicBool::new(false);
    let run = s
        .run(
            &cfg,
            &[1, 2, 3, 4],
            None,
            None,
            &cancel,
            |d, _| {
                assert_eq!(d.len(), 2);
                Ok(1.)
            },
            |_, _| false,
        )
        .unwrap();
    assert_eq!(run.evaluations, 18);
    assert!(
        s.run(
            &cfg,
            &[1],
            None,
            Some(&run.checkpoint),
            &cancel,
            |_, _| Ok(0.),
            |_, _| false
        )
        .is_err()
    );
    let g = &run.best().genome;
    assert_eq!(
        mean_loss(&s, g, &[(vec![0., 1.], vec![0., 0.])], |_, _| f64::NAN).unwrap(),
        f64::MAX
    );
    cfg.replacement = Replacement::Comma;
    cfg.mu = 4;
    assert!(
        s.run(&cfg, &[1], None, None, &cancel, |_, _| Ok(0.), |_, _| false)
            .is_err()
    );
}
#[test]
fn observable_order_and_completion() {
    let (obs, pub_) = observable::channel(Some(2));
    let (tx, rx) = mpsc::channel();
    let (done, closed) = mpsc::channel();
    let _sub = obs
        .max()
        .indexed()
        .subscribe(move |x| tx.send(x).unwrap(), move || done.send(()).unwrap())
        .unwrap();
    for x in [2, 1, 3] {
        pub_.post(x).unwrap()
    }
    assert_eq!(rx.recv_timeout(Duration::from_secs(3)).unwrap(), (1, 2));
    assert_eq!(rx.recv_timeout(Duration::from_secs(3)).unwrap(), (2, 3));
    pub_.complete();
    closed.recv_timeout(Duration::from_secs(3)).unwrap();
    assert!(obs.subscribe(|_| {}, || {}).is_err());
}
#[test]
fn invalid_numeric_checkpoint_is_rejected_before_writing() {
    let s = spec();
    let g = s.random(&mut RandomSource::new(9));
    let g = s
        .genome(g.genes().to_vec(), vec![f64::INFINITY, f64::NAN])
        .unwrap();
    let mut output = Vec::new();
    assert!(s.save_genome(&mut output, &g).is_err());
    assert!(output.is_empty());
}
#[test]
fn paired_stream_completes_after_both_sources() {
    let (left, a) = observable::channel::<i32>(None);
    let (right, b) = observable::channel::<i32>(None);
    let stream = observable::together(left, right);
    let (events, rx) = mpsc::channel();
    let finished = events.clone();
    let _sub = stream
        .subscribe(
            move |pair| events.send(Some(pair)).unwrap(),
            move || finished.send(None).unwrap(),
        )
        .unwrap();
    a.post(3).unwrap();
    assert_eq!(
        rx.recv_timeout(Duration::from_secs(3)).unwrap(),
        Some((Some(3), None))
    );
    a.complete();
    b.post(4).unwrap();
    assert_eq!(
        rx.recv_timeout(Duration::from_secs(3)).unwrap(),
        Some((Some(3), Some(4)))
    );
    b.complete();
    assert_eq!(rx.recv_timeout(Duration::from_secs(3)).unwrap(), None);
}
