const STEP: u64 = 0x9e3779b97f4a7c15;
#[derive(Clone, Debug)]
pub struct RandomSource(pub u64);
impl RandomSource {
    pub fn new(seed: i32) -> Self {
        Self((seed as u64).wrapping_add(STEP))
    }
    pub fn next_u64(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(STEP);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d049bb133111eb);
        z ^ (z >> 31)
    }
    pub fn unit(&mut self) -> f64 {
        (self.next_u64() >> 11) as f64 / 9007199254740992.0
    }
    pub fn index(&mut self, n: usize) -> usize {
        assert!(n > 0);
        let bound = n as u64;
        let limit = u64::MAX - u64::MAX % bound;
        loop {
            let x = self.next_u64();
            if x < limit {
                return (x % bound) as usize;
            }
        }
    }
    pub fn range(&mut self, min: i32, max: i32) -> i32 {
        assert!(min < max);
        (i64::from(min) + self.index((i64::from(max) - i64::from(min)) as usize) as i64) as i32
    }
    pub fn state(&self) -> u64 {
        self.0
    }
    pub fn restore(&mut self, state: u64) {
        self.0 = state
    }
    pub fn shuffle<T>(&mut self, v: &mut [T]) {
        for i in 0..v.len().saturating_sub(1) {
            let j = i + self.index(v.len() - i);
            v.swap(i, j)
        }
    }
    pub fn sample<T: Clone>(&mut self, items: &[T], fraction: f64) -> Result<Vec<T>, String> {
        probability(fraction)?;
        if fraction == 0.0 || items.is_empty() {
            return Ok(vec![]);
        }
        let mut v = items.to_vec();
        if fraction != 1.0 {
            let n = ((v.len() as f64 * fraction) as usize).max(1);
            for i in 0..n {
                let j = i + self.index(v.len() - i);
                v.swap(i, j)
            }
            v.truncate(n)
        }
        Ok(v)
    }
}
pub fn probability(x: f64) -> Result<(), String> {
    if (0.0..=1.0).contains(&x) {
        Ok(())
    } else {
        Err("invalid probability".into())
    }
}
