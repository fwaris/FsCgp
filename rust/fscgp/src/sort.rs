//! FsCgp selection uses FSharp.Core Array.sortBy, whose equal-key ordering
//! follows .NET's introsort. Stable sorting changes future parents on plateaus.
use std::cmp::Ordering;
pub(crate) fn sort<T: Copy>(v: &mut [T], cmp: impl Fn(&T, &T) -> Ordering) {
    fn swap_if<T>(v: &mut [T], a: usize, b: usize, cmp: &impl Fn(&T, &T) -> Ordering) {
        if a != b && cmp(&v[a], &v[b]).is_gt() {
            v.swap(a, b)
        }
    }
    fn down<T: Copy>(v: &mut [T], mut i: usize, n: usize, cmp: &impl Fn(&T, &T) -> Ordering) {
        let value = v[i - 1];
        while i <= n / 2 {
            let mut child = 2 * i;
            if child < n && cmp(&v[child - 1], &v[child]).is_lt() {
                child += 1
            }
            if !cmp(&value, &v[child - 1]).is_lt() {
                break;
            }
            v[i - 1] = v[child - 1];
            i = child
        }
        v[i - 1] = value
    }
    fn intro<T: Copy>(mut v: &mut [T], mut depth: u32, cmp: &impl Fn(&T, &T) -> Ordering) {
        while v.len() > 1 {
            let n = v.len();
            if n <= 16 {
                if n == 2 {
                    swap_if(v, 0, 1, cmp)
                } else if n == 3 {
                    swap_if(v, 0, 1, cmp);
                    swap_if(v, 0, 2, cmp);
                    swap_if(v, 1, 2, cmp)
                } else {
                    for i in 1..n {
                        let t = v[i];
                        let mut j = i;
                        while j > 0 && cmp(&t, &v[j - 1]).is_lt() {
                            v[j] = v[j - 1];
                            j -= 1
                        }
                        v[j] = t
                    }
                }
                return;
            }
            if depth == 0 {
                for i in (1..=n / 2).rev() {
                    down(v, i, n, cmp)
                }
                for i in (2..=n).rev() {
                    v.swap(0, i - 1);
                    down(v, 1, i - 1, cmp)
                }
                return;
            }
            depth -= 1;
            let mid = (n - 1) / 2;
            swap_if(v, 0, mid, cmp);
            swap_if(v, 0, n - 1, cmp);
            swap_if(v, mid, n - 1, cmp);
            let pivot = v[mid];
            v.swap(mid, n - 2);
            let (mut l, mut r) = (0, n - 2);
            loop {
                l += 1;
                while cmp(&v[l], &pivot).is_lt() {
                    l += 1
                }
                r -= 1;
                while cmp(&pivot, &v[r]).is_lt() {
                    r -= 1
                }
                if l >= r {
                    break;
                }
                v.swap(l, r)
            }
            v.swap(l, n - 2);
            let (left, right) = v.split_at_mut(l);
            intro(&mut right[1..], depth, cmp);
            v = left
        }
    }
    if !v.is_empty() {
        intro(v, 2 * (v.len().ilog2() + 1), &cmp)
    }
}
