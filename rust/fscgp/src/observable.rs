//! Ordered subscriptions and the stream transformations provided by FsCgp.
use std::{
    collections::BTreeMap,
    sync::{
        Arc, Mutex,
        atomic::{AtomicUsize, Ordering},
        mpsc,
    },
    thread,
};
type Next<T> = Arc<dyn Fn(T) + Send + Sync>;
type Done = Arc<dyn Fn() + Send + Sync>;
pub struct Subscription(Option<Box<dyn FnOnce() + Send + Sync>>);
impl Drop for Subscription {
    fn drop(&mut self) {
        if let Some(f) = self.0.take() {
            f()
        }
    }
}
type Subscribe<T> = dyn Fn(Next<T>, Done) -> Result<Subscription, String> + Send + Sync;
pub struct Observable<T>(Arc<Subscribe<T>>);
impl<T> Clone for Observable<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}
impl<T: 'static> Observable<T> {
    pub fn subscribe(
        &self,
        next: impl Fn(T) + Send + Sync + 'static,
        done: impl Fn() + Send + Sync + 'static,
    ) -> Result<Subscription, String> {
        (self.0)(Arc::new(next), Arc::new(done))
    }
    fn filter_map<U: 'static>(
        &self,
        f: impl Fn(T) -> Option<U> + Send + Sync + 'static,
    ) -> Observable<U> {
        let source = self.clone();
        let f = Arc::new(f);
        Observable(Arc::new(move |next, done| {
            let f = f.clone();
            (source.0)(
                Arc::new(move |x| {
                    if let Some(y) = f(x) {
                        next(y)
                    }
                }),
                done,
            )
        }))
    }
    pub fn indexed(&self) -> Observable<(usize, T)> {
        let index = AtomicUsize::new(0);
        self.filter_map(move |x| Some((index.fetch_add(1, Ordering::Relaxed) + 1, x)))
    }
}
impl<T: Default + Clone + PartialOrd + Send + 'static> Observable<T> {
    fn extreme(&self, smaller: bool) -> Self {
        let last = Mutex::new(T::default());
        self.filter_map(move |x| {
            let mut v = last.lock().unwrap();
            if *v == T::default() || (smaller && x < *v) || (!smaller && x > *v) {
                *v = x.clone();
                Some(x)
            } else {
                None
            }
        })
    }
    pub fn min(&self) -> Self {
        self.extreme(true)
    }
    pub fn max(&self) -> Self {
        self.extreme(false)
    }
}
impl<A: Clone + Send + 'static, B: Clone + Send + 'static> Observable<(Option<A>, Option<B>)> {
    pub fn separate(&self) -> (Observable<A>, Observable<B>) {
        (self.filter_map(|(a, _)| a), self.filter_map(|(_, b)| b))
    }
}
pub type Pair<A, B> = (Option<A>, Option<B>);
pub fn together<A: Clone + Send + 'static, B: Clone + Send + 'static>(
    a: Observable<A>,
    b: Observable<B>,
) -> Observable<Pair<A, B>> {
    let state = Arc::new(Mutex::new((None, None)));
    Observable(Arc::new(move |next, done| {
        let remaining = AtomicUsize::new(2);
        let done: Done = Arc::new(move || {
            if remaining.fetch_sub(1, Ordering::AcqRel) == 1 {
                done()
            }
        });
        let s = state.clone();
        let n = next.clone();
        let a = (a.0)(
            Arc::new(move |x| {
                let value = {
                    let mut p = s.lock().unwrap();
                    p.0 = Some(x);
                    p.clone()
                };
                n(value)
            }),
            done.clone(),
        )?;
        let s = state.clone();
        let b = (b.0)(
            Arc::new(move |x| {
                let value = {
                    let mut p = s.lock().unwrap();
                    p.1 = Some(x);
                    p.clone()
                };
                next(value)
            }),
            done,
        )?;
        Ok(Subscription(Some(Box::new(move || drop((a, b))))))
    }))
}
type List<T> = BTreeMap<usize, (Next<T>, Done)>;
enum Event<T> {
    Value(T),
    Complete(Vec<Done>),
}
pub struct Publisher<T> {
    sender: mpsc::Sender<Event<T>>,
    listeners: Arc<Mutex<Option<List<T>>>>,
    pending: Arc<AtomicUsize>,
    depth: Option<usize>,
}
impl<T> Publisher<T> {
    pub fn post(&self, value: T) -> Result<(), String> {
        let listeners = self.listeners.lock().unwrap();
        if listeners.is_none() {
            return Err("completed observable".into());
        }
        let len = self.pending.fetch_add(1, Ordering::Relaxed);
        if self.depth.is_some_and(|d| len > d) {
            thread::yield_now()
        }
        self.sender
            .send(Event::Value(value))
            .map_err(|_| "observable worker has stopped".into())
    }
    pub fn complete(&self) {
        let all = self.listeners.lock().unwrap().take();
        if let Some(all) = all {
            let callbacks = all.into_values().map(|(_, done)| done).collect();
            let _ = self.sender.send(Event::Complete(callbacks));
        }
    }
}
impl<T> Drop for Publisher<T> {
    fn drop(&mut self) {
        self.complete()
    }
}
pub fn channel<T: Clone + Send + 'static>(depth: Option<usize>) -> (Observable<T>, Publisher<T>) {
    let listeners = Arc::new(Mutex::new(Some(List::<T>::new())));
    let state = listeners.clone();
    let next_id = AtomicUsize::new(0);
    let obs = Observable(Arc::new(move |next, done| {
        let mut guard = state.lock().unwrap();
        let entries = guard.as_mut().ok_or("completed observable")?;
        let id = next_id.fetch_add(1, Ordering::Relaxed);
        entries.insert(id, (next, done));
        let state = state.clone();
        Ok(Subscription(Some(Box::new(move || {
            if let Some(v) = state.lock().unwrap().as_mut() {
                v.remove(&id);
            }
        }))))
    }));
    let (sender, rx) = mpsc::channel::<Event<T>>();
    let pending = Arc::new(AtomicUsize::new(0));
    let q = pending.clone();
    let state = listeners.clone();
    thread::spawn(move || {
        for event in rx {
            let msg = match event {
                Event::Complete(callbacks) => {
                    for done in callbacks {
                        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| done()));
                    }
                    return;
                }
                Event::Value(msg) => msg,
            };
            q.fetch_sub(1, Ordering::Relaxed);
            let list = state
                .lock()
                .unwrap()
                .as_ref()
                .map(|x| x.values().cloned().collect::<Vec<_>>());
            let Some(list) = list else { continue };
            for (next, _) in list {
                let _ =
                    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| next(msg.clone())));
            }
        }
    });
    (
        obs,
        Publisher {
            sender,
            listeners,
            pending,
            depth,
        },
    )
}
