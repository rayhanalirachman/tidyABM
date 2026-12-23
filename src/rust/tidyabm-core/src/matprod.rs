//! Matrix products that add in the order of the reference BLAS R comes with, several
//! columns at a time: the same numbers, without a load and a store for each term.

/// `a * b + c` as the compiler of R's BLAS makes it: fused where the machine always can.
#[inline(always)]
fn madd(a: f64, b: f64, c: f64) -> f64 {
    if cfg!(target_arch = "aarch64") {
        a.mul_add(b, c)
    } else {
        a * b + c
    }
}

/// `a %*% x`, added to `y`: `a` by column, `y.len()` rows.
pub fn mat_vec(a: &[f64], x: &[f64], y: &mut [f64]) {
    let r = y.len();
    assert_eq!(a.len(), r * x.len());
    if r == 0 {
        return;
    }
    let mut cols = a.chunks_exact(8 * r);
    let mut xs = x.chunks_exact(8);
    for (a, x) in (&mut cols).zip(&mut xs) {
        let c: [&[f64]; 8] = std::array::from_fn(|k| &a[k * r..(k + 1) * r]);
        for (i, y) in y.iter_mut().enumerate() {
            let mut t = *y;
            for k in 0..8 {
                t = madd(c[k][i], x[k], t);
            }
            *y = t;
        }
    }
    for (a, &x) in cols.remainder().chunks_exact(r).zip(xs.remainder()) {
        for (y, &a) in y.iter_mut().zip(a) {
            *y = madd(a, x, *y);
        }
    }
}

/// `crossprod(a, x)`: a sum per column of `a`, `x.len()` rows.
pub fn cross_vec(a: &[f64], x: &[f64], out: &mut [f64]) {
    let r = x.len();
    assert_eq!(a.len(), r * out.len());
    if r == 0 {
        out.fill(0.0);
        return;
    }
    let (a, out) = sum_cols::<16>(a, x, out);
    let (a, out) = sum_cols::<4>(a, x, out);
    for (a, out) in a.chunks_exact(r).zip(out) {
        *out = a.iter().zip(x).fold(0.0, |t, (&a, &x)| madd(a, x, t));
    }
}

/// [`cross_vec`] of the first columns, `K` at a time; what is left.
fn sum_cols<'a, 'b, const K: usize>(
    a: &'a [f64],
    x: &[f64],
    out: &'b mut [f64],
) -> (&'a [f64], &'b mut [f64]) {
    let mut cols = a.chunks_exact(K * x.len());
    let mut outs = out.chunks_exact_mut(K);
    for (a, out) in (&mut cols).zip(&mut outs) {
        out.copy_from_slice(&col_sums::<K>(a, x));
    }
    (cols.remainder(), outs.into_remainder())
}

/// The sums of `K` (even) columns of `a` times `x`: two rows of two columns are turned at
/// a time, so that a vector holds the terms of two sums.
#[inline(never)]
fn col_sums<const K: usize>(a: &[f64], x: &[f64]) -> [f64; K] {
    let r = x.len();
    let c: [&[f64]; K] = std::array::from_fn(|k| &a[k * r..(k + 1) * r]);
    let mut t = [0.0; K];
    let pairs = r / 2;
    for i in 0..pairs {
        let i = 2 * i;
        for k in (0..K).step_by(2) {
            let (p, q) = (&c[k][i..i + 2], &c[k + 1][i..i + 2]);
            for j in 0..2 {
                t[k] = madd(p[j], x[i + j], t[k]);
                t[k + 1] = madd(q[j], x[i + j], t[k + 1]);
            }
        }
    }
    if r % 2 == 1 {
        for k in 0..K {
            t[k] = madd(c[k][r - 1], x[r - 1], t[k]);
        }
    }
    t
}

/// Columns of the left matrix summed at once by [`cross`].
const W: usize = 8;

/// The sums of the packed columns `p` times each column of `b`.
#[inline(never)]
fn panel_sums<const M: usize>(p: &[[f64; W]], b: [&[f64]; M]) -> [[f64; W]; M] {
    let b: [&[f64]; M] = std::array::from_fn(|j| &b[j][..p.len()]);
    let mut t = [[0.0; W]; M];
    for (i, p) in p.iter().enumerate() {
        for j in 0..M {
            let x = b[j][i];
            for k in 0..W {
                t[j][k] = madd(p[k], x, t[j][k]);
            }
        }
    }
    t
}

/// `crossprod(a)` of `r` rows.
pub fn cross(a: &[f64], r: usize) -> Vec<f64> {
    let n = a.len().checked_div(r).unwrap_or(0);
    let mut out = vec![0.0; n * n];
    let col = |j: usize| &a[j * r..(j + 1) * r];
    let mut p = vec![[0.0; W]; r];
    for i in (0..n).step_by(W) {
        let w = W.min(n - i);
        for k in 0..w {
            for (p, &v) in p.iter_mut().zip(col(i + k)) {
                p[k] = v;
            }
        }
        let mut j = i;
        while j < n {
            let (t, m) = if j + 4 <= n {
                (panel_sums(&p, std::array::from_fn(|q| col(j + q))), 4)
            } else {
                let [t] = panel_sums(&p, [col(j)]);
                ([t; 4], 1)
            };
            for t in &t[..m] {
                out[j * n + i..j * n + i + w].copy_from_slice(&t[..w]);
                j += 1;
            }
        }
    }
    for j in 0..n {
        for i in 0..j {
            out[i * n + j] = out[j * n + i];
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn products_are_the_plain_sums() {
        for (r, c) in [(1, 1), (3, 5), (7, 19), (20, 16), (5, 40)] {
            let a: Vec<f64> = (0..r * c)
                .map(|i| ((i * 7919) % 101) as f64 / 7.0 - 5.0)
                .collect();
            let x: Vec<f64> = (0..c).map(|i| i as f64 / 3.0 - 1.0).collect();
            let z: Vec<f64> = (0..r).map(|i| 2.0 - i as f64 / 9.0).collect();
            let mut y = vec![0.0; r];
            mat_vec(&a, &x, &mut y);
            for i in 0..r {
                let want = (0..c).fold(0.0, |t, j| madd(a[i + r * j], x[j], t));
                assert_eq!(y[i].to_bits(), want.to_bits());
            }
            let mut t = vec![0.0; c];
            cross_vec(&a, &z, &mut t);
            let g = cross(&a, r);
            for j in 0..c {
                let want = (0..r).fold(0.0, |t, i| madd(a[i + r * j], z[i], t));
                assert_eq!(t[j].to_bits(), want.to_bits());
                for k in 0..c {
                    let want = (0..r).fold(0.0, |t, i| madd(a[i + r * j], a[i + r * k], t));
                    assert_eq!(g[j + c * k].to_bits(), want.to_bits());
                }
            }
        }
    }
}
