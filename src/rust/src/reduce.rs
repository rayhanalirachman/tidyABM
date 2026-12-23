//! Safe wrappers over tidyABM's long-double C helper `src/reduce.c`: double sums,
//! means and cumulative sums accumulated as R documents for `sum()` and `mean()`. The C
//! code is pure computation (no R API), so these may run on any thread.

use crate::rapi;

/// `sizeof(long double)` of the C compiler that built the package.
pub fn ld_bytes() -> i32 {
    // SAFETY: pure function without arguments.
    unsafe { rapi::tidyabm_ld_bytes() }
}

/// `sum(x, na.rm = na_rm)` for a double vector.
#[inline]
pub fn sum(x: &[f64], na_rm: bool) -> f64 {
    #[cfg(any(target_arch = "aarch64", target_os = "windows"))]
    {
        let mut s = 0.0f64;
        if !na_rm {
            for &v in x {
                s += v;
            }
        } else {
            for &v in x {
                if !v.is_nan() {
                    s += v;
                }
            }
        }
        s
    }
    #[cfg(not(any(target_arch = "aarch64", target_os = "windows")))]
    {
        // SAFETY: the pointer and length describe `x`, which the C code only reads.
        unsafe { rapi::tidyabm_ld_sum(x.as_ptr(), x.len() as isize, na_rm as i32) }
    }
}

/// `mean(x)` for a double vector (NA removal, if wanted, is done by the caller as
/// `mean.default()` does). An empty vector gives the C helper's run-time `0/0`,
/// whose NaN sign bit is the hardware's, as in R (no `f64::NAN` constant: its sign
/// bit is clear, R's is set on x86_64).
#[inline]
pub fn mean(x: &[f64]) -> f64 {
    #[cfg(any(target_arch = "aarch64", target_os = "windows"))]
    {
        if x.is_empty() {
            // SAFETY: delegates empty 0/0 NaN sign bit to the C helper.
            return unsafe { rapi::tidyabm_ld_mean(x.as_ptr(), 0) };
        }
        let n = x.len() as f64;
        let mut s = 0.0f64;
        for &v in x {
            s += v;
        }
        s /= n;
        if s.is_finite() {
            let mut t = 0.0f64;
            for &v in x {
                t += v - s;
            }
            return s + t / n;
        }
        let mut s2 = 0.0f64;
        for &v in x {
            s2 += v / n;
        }
        if s2.is_finite() {
            let mut t = 0.0f64;
            for &v in x {
                t += (v - s2) / n;
            }
            s2 += t;
        }
        s2
    }
    #[cfg(not(any(target_arch = "aarch64", target_os = "windows")))]
    {
        // SAFETY: as for `sum`.
        unsafe { rapi::tidyabm_ld_mean(x.as_ptr(), x.len() as isize) }
    }
}

/// `mean(x)` for an integer vector without NA; empty as in [`mean`].
pub fn mean_int(x: &[i32]) -> f64 {
    // SAFETY: as for `sum` (the C code reads nothing when the length is 0).
    unsafe { rapi::tidyabm_ld_mean_int(x.as_ptr(), x.len() as isize) }
}

/// `prod(x, na.rm = na_rm)` for a double vector.
#[inline]
pub fn prod(x: &[f64], na_rm: bool) -> f64 {
    #[cfg(any(target_arch = "aarch64", target_os = "windows"))]
    {
        let mut s = 1.0f64;
        if !na_rm {
            for &v in x {
                s *= v;
            }
        } else {
            for &v in x {
                if !v.is_nan() {
                    s *= v;
                }
            }
        }
        s
    }
    #[cfg(not(any(target_arch = "aarch64", target_os = "windows")))]
    {
        // SAFETY: as for `sum`.
        unsafe { rapi::tidyabm_ld_prod(x.as_ptr(), x.len() as isize, na_rm as i32) }
    }
}

/// `cumsum(x)` for a double vector.
pub fn cumsum(x: &[f64]) -> Vec<f64> {
    let mut out = vec![0.0; x.len()];
    // SAFETY: `x` is read and `out` written, both of length `x.len()`.
    unsafe { rapi::tidyabm_ld_cumsum(x.as_ptr(), out.as_mut_ptr(), x.len() as isize) };
    out
}

/// `cumprod(x)` for a double vector.
pub fn cumprod(x: &[f64]) -> Vec<f64> {
    let mut out = vec![0.0; x.len()];
    // SAFETY: as for `cumsum`.
    unsafe { rapi::tidyabm_ld_cumprod(x.as_ptr(), out.as_mut_ptr(), x.len() as isize) };
    out
}

/// The sample covariance of two vectors of one length (at least 2, no `NaN`).
pub fn cov(x: &[f64], y: &[f64]) -> f64 {
    assert_eq!(x.len(), y.len());
    // SAFETY: both pointers are read for `x.len()` elements.
    unsafe { rapi::tidyabm_ld_cov(x.as_ptr(), y.as_ptr(), x.len() as isize) }
}

/// `var(x, na.rm = TRUE)` of a vector with at least 2 values that are not `NaN`.
pub fn cov_narm(x: &[f64]) -> f64 {
    assert!(x.iter().filter(|v| !v.is_nan()).take(2).count() == 2);
    // SAFETY: `x` is read for `x.len()` elements.
    unsafe { rapi::tidyabm_ld_cov_narm(x.as_ptr(), x.len() as isize) }
}

/// The standard deviations of `x` and of `y`, and [`cov`]: one length, at least 2, no `NaN`.
pub fn cov3(x: &[f64], y: &[f64]) -> [f64; 3] {
    assert!(x.len() == y.len() && x.len() >= 2);
    let mut out = [0.0; 3];
    // SAFETY: both pointers are read for `x.len()` elements, `out` written for 3.
    unsafe { rapi::tidyabm_ld_cor(x.as_ptr(), y.as_ptr(), x.len() as isize, out.as_mut_ptr()) };
    out
}

/// `x %% y`, or `x %/% y` (`div`), over `m` rows, operands of length 1 or `m`;
/// `None` where R warns of a loss of accuracy.
pub fn modulus(x: &[f64], y: &[f64], m: usize, div: bool) -> Option<Vec<f64>> {
    assert!(m == 0 || [x.len(), y.len()].iter().all(|&l| l == 1 || l == m));
    let mut out = vec![0.0; m];
    // SAFETY: the C code reads `x` and `y` at 0 (length 1) or below `m`, and writes
    // `m` elements of `out`.
    let warns = unsafe {
        rapi::tidyabm_mod(
            x.as_ptr(),
            x.len() as isize,
            y.as_ptr(),
            y.len() as isize,
            out.as_mut_ptr(),
            m as isize,
            i32::from(div),
        )
    };
    (warns == 0).then_some(out)
}

/// Per-group sums, group `k` summed like `sum(x[g == k])`; `g` holds codes in
/// `1..=ngroups`.
pub fn group_sum(x: &[f64], g: &[i32], ngroups: usize, na_rm: bool) -> Result<Vec<f64>, String> {
    if x.len() != g.len() {
        return Err(format!("`x` has length {} but `g` {}", x.len(), g.len()));
    }
    let k = i32::try_from(ngroups).map_err(|_| "too many groups".to_string())?;
    let mut out = vec![0.0; ngroups];
    // SAFETY: `x` and `g` are read for `x.len()` elements, `out` written for
    // `ngroups`; the C code checks every code against `ngroups` before using it.
    let rc = unsafe {
        rapi::tidyabm_ld_group_sum(
            x.as_ptr(),
            g.as_ptr(),
            x.len() as isize,
            out.as_mut_ptr(),
            k,
            na_rm as i32,
        )
    };
    match rc {
        0 => Ok(out),
        -1 => Err("out of memory".into()),
        _ => Err(format!("group codes must be in 1..{ngroups}")),
    }
}

/// `sum()` per segment of several columns over the same segments: what [`seg_agg()`] gives
/// each of them, in one pass (their sums do not wait for each other).
pub fn seg_sums(cols: &mut [(&[f64], &mut [f64])], seg_agent: &[usize], seg_end: &[usize]) {
    #[allow(clippy::needless_range_loop)] // row by row, across the columns
    fn pass<const N: usize>(
        cols: &mut [(&[f64], &mut [f64])],
        seg_agent: &[usize],
        seg_end: &[usize],
    ) {
        let mut a = 0;
        for (&dst, &b) in seg_agent.iter().zip(seg_end) {
            let xs: [&[f64]; N] = std::array::from_fn(|c| &cols[c].0[a..b]);
            let mut s = [0.0f64; N];
            for i in 0..b - a {
                for c in 0..N {
                    s[c] += xs[c][i];
                }
            }
            for c in 0..N {
                cols[c].1[dst] = s[c];
            }
            a = b;
        }
    }
    assert_eq!(seg_agent.len(), seg_end.len());
    let (sixes, rest) = cols.split_at_mut(cols.len() / 6 * 6);
    let (twos, ones) = rest.split_at_mut(rest.len() / 2 * 2);
    sixes
        .chunks_mut(6)
        .for_each(|c| pass::<6>(c, seg_agent, seg_end));
    twos.chunks_mut(2)
        .for_each(|c| pass::<2>(c, seg_agent, seg_end));
    ones.chunks_mut(1)
        .for_each(|c| pass::<1>(c, seg_agent, seg_end));
}

/// Batched per-segment `sum` (`is_mean == false`) or `mean` (`is_mean == true`)
/// of `x`, writing `out[seg_agent[s]]` for each segment `seg_end`.
///
/// Accumulates in `f64`, not long double: the R engine reduces neighbour pair
/// summaries with a double accumulator, so a long double here differs from it in the
/// last bit on x86_64 (and on Windows worker threads start with the x87 unit at
/// double precision, so a long double would also depend on the thread count).
pub fn seg_agg(
    x: &[f64],
    seg_agent: &[usize],
    seg_end: &[usize],
    out: &mut [f64],
    na_rm: bool,
    is_mean: bool,
) {
    assert_eq!(seg_agent.len(), seg_end.len());
    if !is_mean && !na_rm {
        let mut a = 0;
        for (&dst, &b) in seg_agent.iter().zip(seg_end) {
            let mut s = 0.0f64;
            for &e in &x[a..b] {
                s += e;
            }
            out[dst] = s;
            a = b;
        }
        return;
    }
    let empty = if is_mean { mean(&[]) } else { 0.0 };
    let mut a = 0;
    for (&dst, &b) in seg_agent.iter().zip(seg_end) {
        let seg = &x[a..b];
        let (mut s, mut cnt) = (0.0f64, 0u32);
        for &e in seg {
            if !(na_rm && e.is_nan()) {
                s += e;
                cnt += 1;
            }
        }
        out[dst] = if !is_mean {
            s
        } else if cnt == 0 {
            empty
        } else {
            let mut m = s / f64::from(cnt);
            if m.is_finite() {
                let mut resid = 0.0f64;
                for &e in seg {
                    if !(na_rm && e.is_nan()) {
                        resid += e - m;
                    }
                }
                m += resid / f64::from(cnt);
            }
            m
        };
        a = b;
    }
}
