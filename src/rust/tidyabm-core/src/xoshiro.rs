//! tidyABM's own random number generator, used by the run loop under
//! `tidyABM.rng = "fast"` (dev/adr/0006): xoshiro256++, seeded by the bridge from R's
//! stream.

/// Draws per bulk call from which the four-lane generator is used.
pub const LANES_MIN: usize = 64;

/// xoshiro256++ (Blackman and Vigna, "Scrambled linear pseudorandom number
/// generators", 2021), written from the paper.
#[derive(Clone, Copy)]
pub struct Xoshiro([u64; 4]);

fn splitmix64(x: &mut u64) -> u64 {
    *x = x.wrapping_add(0x9E37_79B9_7F4A_7C15);
    let mut z = *x;
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    z ^ (z >> 31)
}

impl Xoshiro {
    pub fn seeded(a: u64, b: u64) -> Self {
        let mut x = a;
        let s = [
            splitmix64(&mut x),
            splitmix64(&mut x) ^ b,
            splitmix64(&mut x),
            splitmix64(&mut x) ^ b.rotate_left(32),
        ];
        // an all-zero state would stay zero
        Xoshiro(if s == [0; 4] { [1, 0, 0, 0] } else { s })
    }

    #[inline]
    pub fn next_u64(&mut self) -> u64 {
        let s = &mut self.0;
        let r = s[0].wrapping_add(s[3]).rotate_left(23).wrapping_add(s[0]);
        let t = s[1] << 17;
        s[2] ^= s[0];
        s[3] ^= s[1];
        s[1] ^= s[2];
        s[0] ^= s[3];
        s[2] ^= t;
        s[3] = s[3].rotate_left(45);
        r
    }

    /// Four lanes seeded from this generator (it advances by four draws).
    pub fn lanes(&mut self) -> Lanes {
        let mut s = [[0u64; 4]; 4];
        for l in 0..4 {
            let mut x = self.next_u64();
            let g = Xoshiro::seeded(splitmix64(&mut x), splitmix64(&mut x));
            for (row, w) in s.iter_mut().zip(g.0) {
                row[l] = w;
            }
        }
        Lanes { s }
    }

    /// A uniform in the open interval (0, 1), as R's `unif_rand()` promises.
    #[inline]
    pub fn unif(&mut self) -> f64 {
        ((self.next_u64() >> 11) as f64 + 0.5) * (1.0 / 9_007_199_254_740_992.0)
    }

    /// [`Xoshiro::unif`] into every element of `out`.
    #[inline(never)]
    pub fn fill_unif(&mut self, out: &mut [f64]) {
        let mut g = *self; // a local copy stays in registers
        out.iter_mut().for_each(|o| *o = g.unif());
        *self = g;
    }

    /// A uniform integer in `0..n` (`n >= 1`), unbiased (Lemire's multiply-shift with
    /// rejection).
    #[inline]
    pub fn index(&mut self, n: u64) -> u64 {
        let mut m = u128::from(self.next_u64()) * u128::from(n);
        if (m as u64) < n {
            let floor = n.wrapping_neg() % n;
            while (m as u64) < floor {
                m = u128::from(self.next_u64()) * u128::from(n);
            }
        }
        (m >> 64) as u64
    }

    /// A standard normal (the ziggurat method, [`Zig`]).
    #[inline]
    pub fn norm(&mut self) -> f64 {
        self.norm_from(&ZIG)
    }

    #[inline]
    fn norm_from(&mut self, z: &Zig) -> f64 {
        loop {
            // (the layer from the low bits, the place in it from the 53 high ones)
            let w = self.next_u64();
            let i = (w & 127) as usize;
            let u = ((w >> 11) as f64 + 0.5) * (2.0 / 9_007_199_254_740_992.0) - 1.0;
            if u.abs() < z.ratio[i] {
                return u * z.x[i];
            }
            if i == 0 {
                loop {
                    let x = -self.unif().ln() / ZIG_R;
                    if -2.0 * self.unif().ln() >= x * x {
                        return if u < 0.0 { -ZIG_R - x } else { ZIG_R + x };
                    }
                }
            }
            let x = u * z.x[i];
            let f = |e: f64| (-0.5 * (e * e - x * x)).exp();
            let (f0, f1) = (f(z.x[i]), f(z.x[i + 1]));
            if f1 + self.unif() * (f0 - f1) < 1.0 {
                return x;
            }
        }
    }

    /// Standard normals into `out`.
    pub fn fill_norm(&mut self, out: &mut [f64]) {
        let z = &*ZIG;
        out.iter_mut().for_each(|o| *o = self.norm_from(z));
    }
}

/// The normal density in 128 layers of equal area (Marsaglia and Tsang, "The ziggurat
/// method for generating random variables", 2000; in doubles and with separate bits for
/// the layer, Doornik, "An improved ziggurat method", 2005). Written from the papers.
struct Zig {
    x: [f64; 129],
    ratio: [f64; 128],
}

/// where the tail starts, and the area of a layer
const ZIG_R: f64 = 3.442_619_855_899;
const ZIG_V: f64 = 9.912_563_035_262_17e-3;

static ZIG: std::sync::LazyLock<Zig> = std::sync::LazyLock::new(|| {
    let mut x = [0.0; 129];
    let mut f = (-0.5 * ZIG_R * ZIG_R).exp();
    x[0] = ZIG_V / f;
    x[1] = ZIG_R;
    for i in 2..128 {
        x[i] = (-2.0 * (ZIG_V / x[i - 1] + f).ln()).sqrt();
        f = (-0.5 * x[i] * x[i]).exp();
    }
    Zig {
        x,
        ratio: std::array::from_fn(|i| x[i + 1] / x[i]),
    }
});

/// Four independent xoshiro256++ states stored word by word, so one step of all four
/// is a straight-line loop LLVM can interleave or vectorise. Output `4 * i + l` of a
/// bulk fill is lane `l`'s `i`-th draw.
pub struct Lanes {
    s: [[u64; 4]; 4],
}

impl Lanes {
    #[inline]
    fn step(&mut self) -> [u64; 4] {
        let s = &mut self.s;
        let mut r = [0u64; 4];
        for l in 0..4 {
            r[l] = s[0][l]
                .wrapping_add(s[3][l])
                .rotate_left(23)
                .wrapping_add(s[0][l]);
            let t = s[1][l] << 17;
            s[2][l] ^= s[0][l];
            s[3][l] ^= s[1][l];
            s[1][l] ^= s[2][l];
            s[0][l] ^= s[3][l];
            s[2][l] ^= t;
            s[3][l] = s[3][l].rotate_left(45);
        }
        r
    }

    fn lane(&self, l: usize) -> Xoshiro {
        Xoshiro([self.s[0][l], self.s[1][l], self.s[2][l], self.s[3][l]])
    }

    fn set_lane(&mut self, l: usize, g: Xoshiro) {
        for k in 0..4 {
            self.s[k][l] = g.0[k];
        }
    }

    /// Fill `out` with raw 64-bit draws; a partial last step drops its unused words.
    pub fn fill_u64(&mut self, out: &mut [u64]) {
        let mut ch = out.chunks_exact_mut(4);
        for c in &mut ch {
            c.copy_from_slice(&self.step());
        }
        let t = ch.into_remainder();
        if !t.is_empty() {
            let r = self.step();
            t.copy_from_slice(&r[..t.len()]);
        }
    }

    /// Uniforms in the open interval (0, 1), as [`Xoshiro::unif`].
    pub fn fill_unif(&mut self, out: &mut [f64]) {
        const K: f64 = 1.0 / 9_007_199_254_740_992.0;
        let mut ch = out.chunks_exact_mut(4);
        for c in &mut ch {
            let r = self.step();
            for l in 0..4 {
                c[l] = ((r[l] >> 11) as f64 + 0.5) * K;
            }
        }
        let t = ch.into_remainder();
        if !t.is_empty() {
            let r = self.step();
            for (o, x) in t.iter_mut().zip(r) {
                *o = ((x >> 11) as f64 + 0.5) * K;
            }
        }
    }

    /// Uniform integers in `0..n` (`n >= 1`) as doubles, unbiased: a rejected draw is
    /// redrawn from the same lane.
    pub fn fill_index(&mut self, out: &mut [f64], n: u64) {
        let floor = n.wrapping_neg() % n;
        let one = |lanes: &mut Lanes, l: usize, x: u64| {
            let mut m = u128::from(x) * u128::from(n);
            if (m as u64) < floor {
                let mut g = lanes.lane(l);
                while (m as u64) < floor {
                    m = u128::from(g.next_u64()) * u128::from(n);
                }
                lanes.set_lane(l, g);
            }
            ((m >> 64) as u64) as f64
        };
        let mut i = 0;
        while i < out.len() {
            let r = self.step();
            for l in 0..4.min(out.len() - i) {
                out[i + l] = one(self, l, r[l]);
            }
            i += 4;
        }
    }
    /// Uniform integers in `0..n` (`n >= 1`) as `u32`, unbiased (32-bit Lemire
    /// multiply-shift with rejection, two draws per 64-bit word).
    pub fn fill_index_u32(&mut self, out: &mut [u32], n: u32) {
        if n <= 1 {
            out.fill(0);
            return;
        }
        let n64 = u64::from(n);
        let floor = n.wrapping_neg() % n;
        let one = |lanes: &mut Lanes, l: usize, x: u32| -> u32 {
            let mut m = u64::from(x) * n64;
            if (m as u32) < n && (m as u32) < floor {
                let mut g = lanes.lane(l);
                while (m as u32) < floor {
                    m = u64::from(g.next_u64() as u32) * n64;
                }
                lanes.set_lane(l, g);
            }
            (m >> 32) as u32
        };
        let mut i = 0;
        let len = out.len();
        while i + 8 <= len {
            let r = self.step();
            for l in 0..4 {
                let w = r[l];
                out[i + 2 * l] = one(self, l, w as u32);
                out[i + 2 * l + 1] = one(self, l, (w >> 32) as u32);
            }
            i += 8;
        }
        if i < len {
            let r = self.step();
            let mut k = 0;
            while i < len {
                let l = k >> 1;
                let w = if k & 1 == 0 {
                    r[l] as u32
                } else {
                    (r[l] >> 32) as u32
                };
                out[i] = one(self, l, w);
                i += 1;
                k += 1;
            }
        }
    }
}

/// `sample(x)` in place from the fast generator: unbiased Fisher-Yates shuffle using
/// 32-bit halves of buffered four-lane xoshiro blocks (Lemire's multiply-shift with
/// rejection). Short slices and lengths beyond 32 bits use the single generator.
pub fn shuffle(g: &mut Xoshiro, x: &mut [i32]) {
    if x.len() <= 1 {
        return;
    }
    if x.len() < LANES_MIN || x.len() as u64 >= 1 << 32 {
        for k in (2..=x.len()).rev() {
            x.swap(g.index(k as u64) as usize, k - 1);
        }
        return;
    }
    const BLOCK: usize = 256;
    let mut lanes = g.lanes();
    let mut buf = [0u64; BLOCK];
    let mut idx = BLOCK;
    let mut next_u64 = || -> u64 {
        if idx == BLOCK {
            lanes.fill_u64(&mut buf);
            idx = 0;
        }
        let w = buf[idx];
        idx += 1;
        w
    };
    let mut extra = 0u32;
    let mut has_extra = false;
    let mut k = x.len() as u32;
    while k >= 3 {
        let w = next_u64();
        // first swap for k using low 32 bits
        let mut m1 = u64::from(w as u32) * u64::from(k);
        if (m1 as u32) < k {
            let floor = k.wrapping_neg() % k;
            while (m1 as u32) < floor {
                let h = if has_extra {
                    has_extra = false;
                    extra
                } else {
                    let nw = next_u64();
                    extra = (nw >> 32) as u32;
                    has_extra = true;
                    nw as u32
                };
                m1 = u64::from(h) * u64::from(k);
            }
        }
        x.swap((m1 >> 32) as usize, (k - 1) as usize);
        k -= 1;
        // second swap for k using high 32 bits
        let mut m2 = u64::from((w >> 32) as u32) * u64::from(k);
        if (m2 as u32) < k {
            let floor = k.wrapping_neg() % k;
            while (m2 as u32) < floor {
                let h = if has_extra {
                    has_extra = false;
                    extra
                } else {
                    let nw = next_u64();
                    extra = (nw >> 32) as u32;
                    has_extra = true;
                    nw as u32
                };
                m2 = u64::from(h) * u64::from(k);
            }
        }
        x.swap((m2 >> 32) as usize, (k - 1) as usize);
        k -= 1;
    }
    if k == 2 {
        let w = if has_extra { extra } else { next_u64() as u32 };
        // 2 divides 2^32, so no rejection is possible
        x.swap((w >> 31) as usize, 1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn index_stays_in_range_and_covers_it() {
        let mut g = Xoshiro::seeded(1, 2);
        let mut seen = [0u32; 7];
        for _ in 0..70_000 {
            seen[g.index(7) as usize] += 1;
        }
        assert!(
            seen.iter().all(|&c| (9_000..11_000).contains(&c)),
            "{seen:?}"
        );
        assert_eq!(g.index(1), 0);
    }

    #[test]
    fn unif_is_open_and_centred() {
        let mut g = Xoshiro::seeded(3, 4);
        let v: Vec<f64> = (0..100_000).map(|_| g.unif()).collect();
        assert!(v.iter().all(|&u| u > 0.0 && u < 1.0));
        let m = v.iter().sum::<f64>() / v.len() as f64;
        assert!((m - 0.5).abs() < 0.005, "{m}");
    }

    #[test]
    fn norm_has_unit_variance() {
        let mut g = Xoshiro::seeded(5, 6);
        let v: Vec<f64> = (0..100_000).map(|_| g.norm()).collect();
        let m = v.iter().sum::<f64>() / v.len() as f64;
        let var = v.iter().map(|x| (x - m) * (x - m)).sum::<f64>() / v.len() as f64;
        assert!(m.abs() < 0.02 && (var - 1.0).abs() < 0.02, "{m} {var}");
    }

    #[test]
    fn the_same_seed_gives_the_same_stream() {
        let (mut a, mut b) = (Xoshiro::seeded(9, 9), Xoshiro::seeded(9, 9));
        assert!((0..100).all(|_| a.next_u64() == b.next_u64()));
        assert_ne!(
            Xoshiro::seeded(9, 9).next_u64(),
            Xoshiro::seeded(9, 10).next_u64()
        );
    }

    #[test]
    fn lanes_are_deterministic_distinct_and_uniform() {
        let draw = |seed| {
            let mut g = Xoshiro::seeded(seed, 1);
            let mut l = g.lanes();
            let (mut u, mut ix) = (vec![0.0; 100_003], vec![0.0; 100_003]);
            l.fill_unif(&mut u);
            l.fill_index(&mut ix, 10);
            (u, ix, g.next_u64())
        };
        let (u, ix, next) = draw(7);
        let (u2, ix2, next2) = draw(7);
        assert!(u == u2 && ix == ix2 && next == next2);
        assert!(u != draw(8).0);
        assert!(u.iter().all(|&x| x > 0.0 && x < 1.0));
        let m = u.iter().sum::<f64>() / u.len() as f64;
        assert!((m - 0.5).abs() < 0.005, "{m}");
        let mut seen = [0u32; 10];
        ix.iter().for_each(|&k| seen[k as usize] += 1);
        let e = ix.len() as f64 / 10.0;
        let chi: f64 = seen.iter().map(|&c| (c as f64 - e).powi(2) / e).sum();
        assert!(chi < 27.9, "chi2 {chi} {seen:?}"); // 9 df, p = 0.001
        assert!(u[0] != u[1] && u[1] != u[2] && u[2] != u[3]);
        assert!((0..4).all(|l| u[l] != u[l + 4]));
        let mut one = vec![0.0; 5];
        Xoshiro::seeded(1, 1).lanes().fill_index(&mut one, 1);
        assert!(one.iter().all(|&k| k == 0.0));
    }

    #[test]
    fn lanes_index_is_unbiased_for_a_large_modulus() {
        let mut l = Xoshiro::seeded(2, 2).lanes();
        let n = (1u64 << 63) + 12_345;
        let mut v = vec![0.0; 4_000];
        l.fill_index(&mut v, n);
        assert!(v.iter().all(|&k| k < n as f64));
        let top = v.iter().filter(|&&k| k >= (n / 2) as f64).count();
        assert!((1_800..2_200).contains(&top), "{top}");
    }

    #[test]
    fn shuffle_is_a_uniform_permutation_and_deterministic() {
        // 4 elements through the single generator, 70 through the lanes (position 0 uniform)
        let mut g = Xoshiro::seeded(11, 12);
        let mut count = std::collections::HashMap::new();
        for _ in 0..240_000 {
            let mut x = [0, 1, 2, 3];
            shuffle(&mut g, &mut x);
            *count.entry(x).or_insert(0u32) += 1;
        }
        assert_eq!(count.len(), 24);
        assert!(
            count.values().all(|&c| (9_400..10_600).contains(&c)),
            "{count:?}"
        );
        let mut first = [0u32; 70];
        for _ in 0..70_000 {
            let mut x: Vec<i32> = (0..70).collect();
            shuffle(&mut g, &mut x);
            first[x[0] as usize] += 1;
            if first.iter().sum::<u32>() == 1 {
                let mut y = x.clone();
                y.sort();
                assert!(y == (0..70).collect::<Vec<_>>());
            }
        }
        assert!(
            first.iter().all(|&c| (800..1_200).contains(&c)),
            "{first:?}"
        );
        let run = || {
            let mut g = Xoshiro::seeded(5, 5);
            let mut x: Vec<i32> = (0..1_000).collect();
            shuffle(&mut g, &mut x);
            (x, g.next_u64())
        };
        assert!(run() == run());
    }

    #[test]
    fn lanes_index_u32_is_deterministic_and_uniform() {
        let mut g1 = Xoshiro::seeded(13, 14);
        let mut g2 = Xoshiro::seeded(13, 14);
        let (mut a, mut b) = (vec![0u32; 100_005], vec![0u32; 100_005]);
        g1.lanes().fill_index_u32(&mut a, 10);
        g2.lanes().fill_index_u32(&mut b, 10);
        assert_eq!(a, b);
        let mut seen = [0u32; 10];
        for &k in &a {
            assert!(k < 10);
            seen[k as usize] += 1;
        }
        let e = a.len() as f64 / 10.0;
        let chi: f64 = seen.iter().map(|&c| (c as f64 - e).powi(2) / e).sum();
        assert!(chi < 27.9, "chi2 {chi} {seen:?}");
        let mut one = vec![9u32; 11];
        g1.lanes().fill_index_u32(&mut one, 1);
        assert!(one.iter().all(|&k| k == 0));
    }
}
