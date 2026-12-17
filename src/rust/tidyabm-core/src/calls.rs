//! The base functions of two or more arguments or of a whole vector (`^`, `%%`,
//! `round()`, `cumsum()`, `median()`, `var()`, `quantile()`, `rank()`, ...), written
//! from R's documentation and pinned down by differential tests against R. A decline
//! means R would warn or error, or the case is left to R.

use std::borrow::Cow;
use std::cmp::Ordering;

use crate::expr::{
    any_of, as_dbl, common_len, order_rows, pick_rows, vec2, Decline, Host, Vals, Vec1,
};
use crate::more::{self, More};
use crate::sample::NA_INT;

type R<T> = Result<T, Decline>;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Fun {
    Pow,
    /// `%%` (`false`) / `%/%` (`true`)
    Mod(bool),
    /// `round(x, digits)` (`false`) / `signif(x, digits)` (`true`)
    Round(bool),
    /// `log(x, base)` with a base that is not a literal
    LogBase,
    CumSum,
    CumProd,
    /// `cummin()` (`false`) / `cummax()` (`true`)
    CumExtreme(bool),
    /// `median()`, `na.rm` in the flag; the same for the three after it
    Median(bool),
    Var(bool),
    Sd(bool),
    /// `quantile(x, probs, names = FALSE)`
    Quantile(bool),
    /// `max(table(x))`
    MaxTable,
    Which,
    /// `which.min()` (`false`) / `which.max()` (`true`)
    WhichExtreme(bool),
    Unique,
    IsTrue,
    BitwAnd,
    /// `rank()`, ties: 0 average, 1 first, 2 min, 3 max
    Rank(u8),
    /// `atan2()` (0), `beta()`, `lbeta()`, `choose()`, `lchoose()` (4)
    MathTwo(u8),
    /// `gamma()` (0), `lgamma()`, `digamma()` (2)
    Gamma(u8),
    /// Rmath's distribution function `kind`, `lower.tail`, `log`/`log.p`
    Dist(u8, bool, bool),
    More(More),
}

fn dbl(v: Vec<f64>) -> Vals<'static> {
    Vals::Dbl(Cow::Owned(v))
}

fn int(v: Vec<i32>) -> Vals<'static> {
    Vals::Int(Cow::Owned(v))
}

fn lgl(v: Vec<i32>) -> Vals<'static> {
    Vals::Lgl(Cow::Owned(v))
}

/// `which()`: the positions of `TRUE`, written without a branch.
fn which(v: &[i32]) -> R<Vec<i32>> {
    let n = i32::try_from(v.len()).map_err(|_| Decline("a long vector"))?;
    let mut out = vec![0; v.len()];
    let mut k = 0;
    for (i, &e) in (1..=n).zip(v) {
        out[k] = i;
        k += usize::from(e == 1);
    }
    out.truncate(k);
    Ok(out)
}

/// The length of a result of two operands: nothing when either is empty.
fn len2(a: usize, b: usize) -> R<usize> {
    if a == 0 || b == 0 {
        Ok(0)
    } else {
        common_len(&[a, b])
    }
}

fn ints<'v>(v: &'v Vals) -> Option<&'v [i32]> {
    match v {
        Vals::Int(x) | Vals::Lgl(x) => Some(x),
        _ => None,
    }
}

/// `%%` and `%/%` of integers: the sign of the divisor, `NA` for a zero divisor.
fn int_mod(a: i32, b: i32, div: bool) -> i32 {
    if a == NA_INT || b == NA_INT || b == 0 {
        return NA_INT;
    }
    // (`a` is never `i32::MIN`, so nothing overflows)
    let (mut q, mut m) = (a / b, a % b);
    if m != 0 && (m < 0) != (b < 0) {
        q -= 1;
        m += b;
    }
    if div {
        q
    } else {
        m
    }
}

/// Is the `NaN` R's `NA_real_` (quietened or not)?
fn is_na(v: f64, na: f64) -> bool {
    v.is_nan() && (v.to_bits() & 0xFFFF_FFFF) == (na.to_bits() & 0xFFFF_FFFF)
}

/// What `round()`, `signif()` and `log(x, base)` give for a `NaN` operand: `NA` if
/// either is `NA`, else `NaN`.
pub(crate) fn missing2(a: f64, b: f64, h: &dyn Host) -> f64 {
    let na = h.na_real();
    if is_na(a, na) || is_na(b, na) {
        na
    } else {
        h.nan()
    }
}

/// A cumulative result from the first `NaN` of its input on: `NaN`, and `NA` from
/// the first `NA` on.
fn spread_missing(x: &[f64], mut out: Vec<f64>, h: &dyn Host) -> Vec<f64> {
    if let Some(from) = x.iter().position(|v| v.is_nan()) {
        let na = h.na_real();
        let mut fill = h.nan();
        for (o, &v) in out[from..].iter_mut().zip(&x[from..]) {
            if is_na(v, na) {
                fill = na;
            }
            *o = fill;
        }
    }
    out
}

/// The values at the sorted positions `at` (ascending, distinct), by selection.
fn select(v: &mut [f64], at: &[usize]) -> Vec<f64> {
    let mut done = 0;
    at.iter()
        .map(|&k| {
            let (_, &mut x, _) = v[done..].select_nth_unstable_by(k - done, |a, b| {
                a.partial_cmp(b).unwrap_or(Ordering::Equal)
            });
            done = k;
            x
        })
        .collect()
}

/// A zero picked out of `v` has the sign R's sort would give it only when `v` holds
/// one kind of zero.
fn zero_sign_open(v: &[f64], picked: &[f64]) -> bool {
    picked.contains(&0.0) && any_of(v, |e| e == 0.0 && e.is_sign_negative())
}

fn median<'a>(x: Vals<'a>, na_rm: bool, h: &dyn Host) -> R<Vals<'a>> {
    let na = h.na_real();
    match x {
        Vals::Dbl(v) => {
            let mut v: Vec<f64> = v.into_owned();
            if na_rm {
                v.retain(|e| !e.is_nan());
            }
            let n = v.len();
            if n == 0 || (!na_rm && any_of(&v, f64::is_nan)) {
                return Ok(dbl(vec![na]));
            }
            if n % 2 == 1 {
                let m = select(&mut v, &[n / 2]);
                if zero_sign_open(&v, &m) {
                    return Err(Decline("median() of both zeros"));
                }
                Ok(dbl(m))
            } else {
                let m = select(&mut v, &[n / 2 - 1, n / 2]);
                Ok(dbl(vec![h.mean(&m)]))
            }
        }
        Vals::Int(_) | Vals::Lgl(_) => {
            let logical = matches!(x, Vals::Lgl(_));
            let mut v: Vec<i32> = ints(&x).unwrap_or(&[]).to_vec();
            if na_rm {
                v.retain(|&e| e != NA_INT);
            }
            let n = v.len();
            let missing = n == 0 || (!na_rm && v.contains(&NA_INT));
            let one = if missing {
                NA_INT
            } else {
                let (_, &mut hi, _) = v.select_nth_unstable(n / 2);
                if n % 2 == 0 {
                    let lo = *v[..n / 2].iter().max().expect("n is at least 2");
                    return Ok(dbl(vec![h.mean_int(&[lo, hi])]));
                }
                hi
            };
            Ok(if logical {
                lgl(vec![one])
            } else {
                int(vec![one])
            })
        }
        Vals::Str(_) => Err(Decline("median() of strings")),
    }
}

/// `var(x)`, `var(x, y)` (the sample covariance).
fn var(vals: Vec<Vals>, na_rm: bool, h: &dyn Host) -> R<f64> {
    let mut cols = Vec::with_capacity(vals.len());
    for v in vals {
        cols.push(as_dbl(v, h.na_real())?);
    }
    let x = &cols[0];
    if na_rm {
        let left = x.iter().filter(|v| !v.is_nan()).take(2).count();
        return Ok(if left < 2 { h.na_real() } else { h.cov_narm(x) });
    }
    let two = cols.len() > 1;
    let y = cols.last().expect("one or two operands");
    if x.len() != y.len() {
        return Err(Decline("var() of different lengths (R errs)"));
    }
    if x.len() < 2 || any_of(x, f64::is_nan) || (two && any_of(y, f64::is_nan)) {
        return Ok(h.na_real());
    }
    Ok(h.cov(x, y))
}

/// `quantile()`'s default (type 7, `?quantile`): linear between the order
/// statistics around `1 + (n - 1) p`.
fn quantile<'a>(mut vals: Vec<Vals<'a>>, na_rm: bool, h: &dyn Host) -> R<Vals<'a>> {
    let probs = if vals.len() > 1 {
        let p = vals.pop().expect("two operands");
        if matches!(&p, Vals::Str(_))
            || matches!(&p, Vals::Lgl(v) if v.iter().any(|&e| e != NA_INT))
        {
            return Err(Decline("quantile() probabilities that are not numbers"));
        }
        as_dbl(p, h.na_real())?.into_owned()
    } else {
        vec![0.0, 0.25, 0.5, 0.75, 1.0]
    };
    if any_of(&probs, |p| !p.is_nan() && !(0.0..=1.0).contains(&p)) {
        return Err(Decline("quantile() outside [0,1]"));
    }
    let x = vals.pop().expect("x");
    if matches!(x, Vals::Lgl(_)) {
        return Err(Decline("quantile() of logicals"));
    }
    let mut v = as_dbl(x, h.na_real())?.into_owned();
    if na_rm {
        v.retain(|e| !e.is_nan());
    } else if any_of(&v, f64::is_nan) {
        return Err(Decline("quantile() of missing values (R errs)"));
    }
    let n = v.len();
    if n == 0 {
        let na = h.na_real();
        return Ok(dbl(probs
            .iter()
            .map(|&p| if p.is_nan() { p } else { na })
            .collect()));
    }
    let index = |p: f64| 1.0 + (n - 1) as f64 * p;
    let mut at: Vec<usize> = probs
        .iter()
        .filter(|p| !p.is_nan())
        .flat_map(|&p| [index(p).floor(), index(p).ceil()])
        .map(|i| (i as usize).clamp(1, n) - 1)
        .collect();
    at.sort_unstable();
    at.dedup();
    let picked = select(&mut v, &at);
    if zero_sign_open(&v, &picked) {
        return Err(Decline("quantile() of both zeros"));
    }
    let value = |i: f64| {
        let k = (i as usize).clamp(1, n) - 1;
        picked[at.binary_search(&k).expect("selected above")]
    };
    Ok(dbl(probs
        .iter()
        .map(|&p| {
            if p.is_nan() {
                return p;
            }
            let i = index(p);
            let (lo, q) = (i.floor(), value(i.floor()));
            let above = value(i.ceil());
            if i > lo && above != q {
                let w = i - lo;
                (1.0 - w) * q + w * above
            } else {
                q
            }
        })
        .collect()))
}

/// The count of the commonest value, `NA`s left out.
fn max_table<'a>(x: &Vals) -> R<Vals<'a>> {
    let mut v: Vec<f64> = match x {
        Vals::Int(v) | Vals::Lgl(v) => v
            .iter()
            .filter(|&&e| e != NA_INT)
            .map(|&e| f64::from(e))
            .collect(),
        Vals::Dbl(v) => v.iter().copied().filter(|e| !e.is_nan()).collect(),
        Vals::Str(_) => return Err(Decline("table() of strings")),
    };
    if v.is_empty() {
        return Err(Decline("max() of an empty table (R warns)"));
    }
    v.sort_unstable_by(|a, b| a.partial_cmp(b).unwrap_or(Ordering::Equal));
    // `table()` counts doubles by their 15 digit labels: left to R where two
    // different values are near enough to share one
    if v.windows(2)
        .any(|w| w[0] != w[1] && w[1] - w[0] <= 2e-14 * w[0].abs().max(w[1].abs()))
    {
        return Err(Decline("table() of nearly equal numbers"));
    }
    let (mut most, mut run) = (1i32, 1i32);
    for w in v.windows(2) {
        run = if w[0] == w[1] {
            run.checked_add(1).ok_or(Decline("a long vector"))?
        } else {
            1
        };
        most = most.max(run);
    }
    Ok(int(vec![most]))
}

/// The first row no other beats, among those holding a value.
fn first_extreme<T: Copy + PartialOrd>(
    v: &[T],
    want_max: bool,
    holds: impl Fn(T) -> bool,
) -> Option<usize> {
    let mut at = v.iter().position(|&e| holds(e))?;
    let mut best = v[at];
    for (i, &e) in v.iter().enumerate().skip(at + 1) {
        // (a `NaN` never wins a comparison; an integer `NA` is the smallest value)
        let wins = if want_max {
            e > best
        } else {
            e < best && holds(e)
        };
        if wins {
            best = e;
            at = i;
        }
    }
    Some(at)
}

pub(crate) fn rank<'a>(x: &Vals, ties: u8) -> R<Vals<'a>> {
    // ascending and stable, missing values last in their own order
    let o = order_rows(x, false, 1)?;
    let n = o.len();
    let same = |a: usize, b: usize| match x {
        Vals::Dbl(v) => v[a] == v[b],
        Vals::Int(v) | Vals::Lgl(v) => v[a] != NA_INT && v[a] == v[b],
        Vals::Str(_) => false,
    };
    let mut whole = vec![0i32; if ties == 0 { 0 } else { n }];
    let mut mean = vec![0.0; if ties == 0 { n } else { 0 }];
    if i32::try_from(n).is_err() {
        return Err(Decline("rank() of a long vector"));
    }
    let mut from = 0;
    while from < n {
        let mut to = from + 1;
        while ties != 1 && to < n && same(o[from], o[to]) {
            to += 1;
        }
        for &i in &o[from..to] {
            match ties {
                0 => mean[i] = (from + 1 + to) as f64 / 2.0,
                3 => whole[i] = to as i32,
                _ => whole[i] = from as i32 + 1,
            }
        }
        from = to;
    }
    Ok(if ties == 0 { dbl(mean) } else { int(whole) })
}

/// `bitwAnd()`'s operands: integers, or doubles cut to integers.
fn bits(v: Vals) -> R<Cow<[i32]>> {
    match v {
        Vals::Int(x) => Ok(x),
        Vals::Dbl(x) => x
            .iter()
            .map(|&e| {
                if e.is_nan() {
                    Ok(NA_INT)
                } else if (-2147483647.0..=2147483647.0).contains(&e.trunc()) {
                    Ok(e.trunc() as i32)
                } else {
                    Err(Decline("bitwAnd() out of range (R warns)"))
                }
            })
            .collect::<R<Vec<_>>>()
            .map(Cow::Owned),
        _ => Err(Decline("bitwAnd() of other than numbers")),
    }
}

/// `f` over evaluated arguments, `x` first.
pub(crate) fn call<'a>(f: Fun, mut vals: Vec<Vals<'a>>, h: &mut dyn Host) -> R<Vals<'a>> {
    let na = h.na_real();
    match f {
        Fun::More(f) => more::call(f, vals, h),
        Fun::Dist(kind, lower, log) => more::dist(kind, lower, log, vals, h),
        Fun::MathTwo(which) => {
            let b = vals.pop().ok_or(Decline("a missing operand"))?;
            let a = vals.pop().ok_or(Decline("a missing operand"))?;
            more::math_two(which, a, b, h)
        }
        Fun::Gamma(which) => {
            let x = vals.pop().ok_or(Decline("a missing operand"))?;
            more::gamma(which, x, h)
        }
        Fun::Pow | Fun::Mod(_) | Fun::Round(_) | Fun::LogBase | Fun::BitwAnd => {
            let b = vals.pop().ok_or(Decline("a missing operand"))?;
            let a = vals.pop().ok_or(Decline("a missing operand"))?;
            let m = len2(a.len(), b.len())?;
            let row = |len: usize, i: usize| if len == 1 { 0 } else { i };
            if let Fun::Mod(div) = f {
                if let (Some(x), Some(y)) = (ints(&a), ints(&b)) {
                    return Ok(int((0..m)
                        .map(|i| int_mod(x[row(x.len(), i)], y[row(y.len(), i)], div))
                        .collect()));
                }
            }
            if f == Fun::BitwAnd {
                let (x, y) = (bits(a)?, bits(b)?);
                return Ok(int((0..m)
                    .map(|i| {
                        let (p, q) = (x[row(x.len(), i)], y[row(y.len(), i)]);
                        if p == NA_INT || q == NA_INT {
                            NA_INT
                        } else {
                            p & q
                        }
                    })
                    .collect()));
            }
            let whole = ints(&a).is_some() && ints(&b).is_some();
            let (x, y) = (as_dbl(a, na)?, as_dbl(b, na)?);
            let mut out = match f {
                // `x^2` is `x * x`, without a call into R
                Fun::Pow if m > 0 && y.len() == 1 && y[0] == 2.0 => {
                    x.iter().map(|&v| v * v).collect()
                }
                Fun::Pow => {
                    // R warns for `-Inf` to a huge power, and only then
                    if any_of(&x, |e| e == f64::NEG_INFINITY)
                        && any_of(&y, |e| e.abs() > 4503599627370496.0)
                    {
                        return Err(Decline("^ of -Inf to a huge power (R warns)"));
                    }
                    // one base to small whole powers (`(1 - beta)^n_infected`): each power once
                    let small = |v: f64| (0.0..256.0).contains(&v) && v.fract() == 0.0;
                    if x.len() == 1 && m >= 64 && y.iter().fold(true, |ok, &v| ok & small(v)) {
                        let top = y.iter().fold(0.0, |a: f64, &v| a.max(v)) as usize;
                        let powers: Vec<f64> = (0..=top).map(|k| k as f64).collect();
                        let t = h.math2(0, &x, &powers, top + 1)?;
                        y.iter().map(|&v| t[v as usize]).collect()
                    } else {
                        h.math2(0, &x, &y, m)?
                    }
                }
                Fun::Round(_) if y.is_empty() => {
                    return Err(Decline("round() without digits (R errs)"))
                }
                // `round(x)` goes to the even neighbour on a .5 (?Round), without a
                // call into R (each call there costs more than the rounding)
                Fun::Round(false) if y.len() == 1 && y[0] == 0.0 => {
                    if !any_of(&x, f64::is_nan) {
                        x.iter().map(|&v| v.round_ties_even()).collect()
                    } else {
                        x.iter()
                            .map(|&v| {
                                if v.is_nan() {
                                    missing2(v, 0.0, h)
                                } else {
                                    v.round_ties_even()
                                }
                            })
                            .collect()
                    }
                }
                Fun::Round(signif) => {
                    let mut out = h.math2(1 + u8::from(signif), &x, &y, m)?;
                    for (i, o) in out.iter_mut().enumerate() {
                        let (v, d) = (x[row(x.len(), i)], y[row(y.len(), i)]);
                        if v.is_nan() || d.is_nan() {
                            *o = missing2(v, d, h);
                        }
                    }
                    out
                }
                Fun::Mod(div) => h.modulus(&x, &y, m, div)?,
                _ => {
                    if any_of(&x, |v| v < 0.0) || any_of(&y, |v| v < 0.0) {
                        return Err(Decline("log() of a negative number or base warns"));
                    }
                    let mut out = Vec::with_capacity(m);
                    for i in 0..m {
                        let (v, b) = (x[row(x.len(), i)], y[row(y.len(), i)]);
                        out.push(if v.is_nan() || b.is_nan() {
                            missing2(v, b, h)
                        } else {
                            let l = if b == 2.0 {
                                v.log2()
                            } else if b == 10.0 {
                                v.log10()
                            } else {
                                v.ln() / b.ln()
                            };
                            if l.is_nan() {
                                return Err(Decline("log() made NaN (R warns)"));
                            }
                            l
                        });
                    }
                    out
                }
            };
            // `^` of two integers: an `NA` operand gives `NA` itself
            if f == Fun::Pow && whole {
                for o in out.iter_mut().filter(|o| o.is_nan()) {
                    *o = na;
                }
            }
            Ok(dbl(out))
        }
        Fun::Var(na_rm) => Ok(dbl(vec![var(vals, na_rm, h)?])),
        Fun::Sd(na_rm) => {
            // (the root of an `NA` stays that `NA`)
            let v = var(vals, na_rm, h)?;
            Ok(dbl(vec![if v.is_nan() { v } else { v.sqrt() }]))
        }
        Fun::Quantile(na_rm) => quantile(vals, na_rm, h),
        _ => {
            let x = vals.pop().ok_or(Decline("a missing operand"))?;
            one(f, x, h)
        }
    }
}

/// The functions of one vector.
fn one<'a>(f: Fun, x: Vals<'a>, h: &mut dyn Host) -> R<Vals<'a>> {
    let na = h.na_real();
    if matches!(x, Vals::Str(_)) && !matches!(f, Fun::Unique | Fun::IsTrue) {
        return Err(Decline("a string where a number is needed"));
    }
    Ok(match f {
        Fun::CumSum => match ints(&x) {
            Some(v) => {
                int(crate::reduce::cumsum_int(v).ok_or(Decline("cumsum() overflows (R warns)"))?)
            }
            None => {
                let v = as_dbl(x, na)?;
                dbl(spread_missing(&v, h.cum(false, &v), h))
            }
        },
        Fun::CumProd => {
            let v = as_dbl(x, na)?;
            dbl(spread_missing(&v, h.cum(true, &v), h))
        }
        Fun::CumExtreme(want_max) => match ints(&x) {
            Some(v) => {
                let mut m = if want_max { -i32::MAX } else { i32::MAX };
                let mut missing = false;
                int(v
                    .iter()
                    .map(|&e| {
                        missing |= e == NA_INT;
                        if missing {
                            return NA_INT;
                        }
                        m = if want_max { m.max(e) } else { m.min(e) };
                        m
                    })
                    .collect())
            }
            None => {
                let v = as_dbl(x, na)?;
                // of equal values (the two zeros) the newer one
                let mut m = if want_max {
                    f64::NEG_INFINITY
                } else {
                    f64::INFINITY
                };
                let out = v
                    .iter()
                    .map(|&e| {
                        let keep = if want_max { m > e } else { m < e };
                        if !keep {
                            m = e;
                        }
                        m
                    })
                    .collect();
                dbl(spread_missing(&v, out, h))
            }
        },
        Fun::Median(na_rm) => median(x, na_rm, h)?,
        Fun::MaxTable => max_table(&x)?,
        Fun::Which => {
            let Vals::Lgl(v) = x else {
                return Err(Decline("which() of other than logicals (R errs)"));
            };
            int(which(&v)?)
        }
        Fun::WhichExtreme(want_max) => {
            let at = match &x {
                Vals::Dbl(v) => first_extreme(v, want_max, |e| !e.is_nan()),
                Vals::Int(v) | Vals::Lgl(v) => first_extreme(v, want_max, |e| e != NA_INT),
                Vals::Str(_) => None,
            };
            match at {
                Some(i) => int(vec![
                    i32::try_from(i + 1).map_err(|_| Decline("a long vector"))?
                ]),
                None => int(Vec::new()),
            }
        }
        Fun::Unique => {
            let Vals::Lgl(seen) = vec2(Vec1::Duplicated(false), vec![x.clone()], h)? else {
                return Err(Decline("unique()"));
            };
            pick_rows(&x, (0..x.len()).filter(|&i| seen[i] == 0))
        }
        Fun::IsTrue => lgl(vec![i32::from(
            matches!(&x, Vals::Lgl(v) if v.len() == 1 && v[0] == 1),
        )]),
        Fun::Rank(ties) => rank(&x, ties)?,
        _ => return Err(Decline("a function without its arguments")),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    struct TestHost;
    impl Host for TestHost {
        fn na_real(&self) -> f64 {
            f64::from_bits(0x7ff0_0000_0000_07a2)
        }
        fn na_str(&self) -> usize {
            0
        }
        fn str_ascii(&self, _s: usize) -> bool {
            true
        }
        fn runif(&mut self, _n: usize) -> R<Vec<f64>> {
            unreachable!()
        }
        fn math2(&mut self, _kind: u8, _x: &[f64], _y: &[f64], _m: usize) -> R<Vec<f64>> {
            unreachable!("round(x, 0) must not call Host::math2")
        }
        fn modulus(&self, _x: &[f64], _y: &[f64], _m: usize, _div: bool) -> R<Vec<f64>> {
            unreachable!()
        }
        fn cum(&self, _product: bool, _x: &[f64]) -> Vec<f64> {
            unreachable!()
        }
        fn cov(&self, _x: &[f64], _y: &[f64]) -> f64 {
            unreachable!()
        }
        fn cov_narm(&self, _x: &[f64]) -> f64 {
            unreachable!()
        }
        fn sum(&self, _x: &[f64]) -> f64 {
            unreachable!()
        }
        fn mean(&self, _x: &[f64]) -> f64 {
            unreachable!()
        }
        fn mean_int(&self, _x: &[i32]) -> f64 {
            unreachable!()
        }
        fn prod(&self, _x: &[f64], _na_rm: bool) -> f64 {
            unreachable!()
        }
        fn rand2(&mut self, _norm: bool, _a: f64, _b: f64, _n: usize) -> R<Vec<f64>> {
            unreachable!()
        }
        fn unif_index(&mut self, _dn: f64, _n: usize) -> R<Vec<i32>> {
            unreachable!()
        }
        fn sample_int(&mut self, _n: usize, _size: usize, _replace: bool) -> R<Vec<i32>> {
            unreachable!()
        }
        fn sample_int_prob(
            &mut self,
            _n: usize,
            _size: usize,
            _replace: bool,
            _prob: &[f64],
        ) -> R<Vec<i32>> {
            unreachable!()
        }
        fn rdist(&mut self, _kind: u8, _a: &[f64], _b: &[f64], _n: usize) -> R<Vals<'static>> {
            unreachable!()
        }
        fn nan(&self) -> f64 {
            f64::NAN
        }
        fn dist(
            &mut self,
            _kind: u8,
            _x: &[f64],
            _a: &[f64],
            _b: &[f64],
            _m: usize,
            _lower: bool,
            _log: bool,
        ) -> R<Vec<f64>> {
            unreachable!()
        }
    }

    #[test]
    fn round_zero_matches_ieee754_and_r_missing_bits() {
        let mut h = TestHost;
        let na = h.na_real();
        let big_even = 4503599627370496.0_f64; // 2^52
        let half_below = 2251799813685248.5_f64; // 2^51 + 0.5 -> 2^51
        let inputs = vec![
            -0.0,
            -0.5,
            0.5,
            1.5,
            2.5,
            -1.5,
            -2.5,
            big_even + 0.5,
            half_below,
            1e300,
            f64::INFINITY,
            f64::NEG_INFINITY,
        ];
        let expect_bits = [
            (-0.0_f64).to_bits(),
            (-0.0_f64).to_bits(),
            0.0_f64.to_bits(),
            2.0_f64.to_bits(),
            2.0_f64.to_bits(),
            (-2.0_f64).to_bits(),
            (-2.0_f64).to_bits(),
            big_even.to_bits(),
            2251799813685248.0_f64.to_bits(),
            1e300_f64.to_bits(),
            f64::INFINITY.to_bits(),
            f64::NEG_INFINITY.to_bits(),
        ];
        // Fast path (no NaN)
        let Vals::Dbl(res) = call(
            Fun::Round(false),
            vec![dbl(inputs.clone()), dbl(vec![0.0])],
            &mut h,
        )
        .unwrap() else {
            panic!()
        };
        let got_bits: Vec<u64> = res.iter().map(|v| v.to_bits()).collect();
        assert_eq!(got_bits, expect_bits);

        // Slow path (with NA_real_ and NaN)
        let mut with_na = inputs;
        with_na.push(na);
        with_na.push(f64::NAN);
        let Vals::Dbl(res_na) = call(
            Fun::Round(false),
            vec![dbl(with_na), dbl(vec![0.0])],
            &mut h,
        )
        .unwrap() else {
            panic!()
        };
        let got_na_bits: Vec<u64> = res_na.iter().map(|v| v.to_bits()).collect();
        assert_eq!(&got_na_bits[..expect_bits.len()], &expect_bits);
        assert_eq!(got_na_bits[expect_bits.len()], na.to_bits());
        assert_eq!(got_na_bits[expect_bits.len() + 1], f64::NAN.to_bits());
    }
}
