//! Further functions the compiler takes (`:`, `seq()`, `cor()`, dplyr's `lag()`
//! and ranking functions, Rmath's distributions, ...), written from the functions'
//! documentation and pinned down by differential tests against R. A decline means R
//! would warn or error, or the case is left to R.

use std::borrow::Cow;

use crate::calls::{missing2, rank};
use crate::expr::{
    any_of, as_dbl, common_len, order_rows, try_vec, vec2, Decline, Host, Vals, Vec1,
};
use crate::sample::NA_INT;

type R<T> = Result<T, Decline>;

fn dbl(v: Vec<f64>) -> Vals<'static> {
    Vals::Dbl(Cow::Owned(v))
}

fn int(v: Vec<i32>) -> Vals<'static> {
    Vals::Int(Cow::Owned(v))
}

fn lgl(v: Vec<i32>) -> Vals<'static> {
    Vals::Lgl(Cow::Owned(v))
}

fn row(len: usize, i: usize) -> usize {
    if len == 1 {
        0
    } else {
        i
    }
}

/// One number that is not `NA`.
fn number(v: &Vals) -> R<f64> {
    match v {
        Vals::Dbl(x) if x.len() == 1 && !x[0].is_nan() => Ok(x[0]),
        Vals::Int(x) | Vals::Lgl(x) if x.len() == 1 && x[0] != NA_INT => Ok(f64::from(x[0])),
        _ => Err(Decline("an argument that is not one number")),
    }
}

/// Is `v` a whole number, as Rmath's integer arguments are judged (more strictly
/// than it does: R warns past this).
fn whole(v: f64) -> bool {
    !v.is_finite() || (v - v.round()).abs() <= 1e-9
}

/// `from:to` (`?Colon`): integers when `from` is whole and both ends fit.
pub(crate) fn colon(from: f64, to: f64) -> R<Vals<'static>> {
    if !from.is_finite() || !to.is_finite() {
        return Err(Decline("`:` of an infinite end (R errs)"));
    }
    // a last step short by up to a single float's rounding is still taken
    let n = ((to - from).abs() + 1.0 + f64::from(f32::EPSILON)).floor();
    if n > f64::from(i32::MAX) {
        return Err(Decline("`:` giving a long vector"));
    }
    // R keeps whole numbers in a row compact and sums them by formula, which rounds
    // differently from adding them up once the total can pass 2^53
    if from == from.trunc() && (from.abs() + n) * n > 9_007_199_254_740_992.0 {
        return Err(Decline("`:` over numbers too large to add exactly"));
    }
    let n = n as usize;
    let step = if from <= to { 1.0 } else { -1.0 };
    let at = |i: usize| from + step * i as f64;
    let fits = |v: f64| v > f64::from(i32::MIN) && v <= f64::from(i32::MAX);
    if from == from.trunc() && fits(from) && fits(at(n - 1)) {
        let mut v = try_vec(n)?;
        v.extend((0..n).map(|i| at(i) as i32));
        Ok(int(v))
    } else {
        let mut v = try_vec(n)?;
        v.extend((0..n).map(at));
        Ok(dbl(v))
    }
}

/// `seq(from, to, by)`.
fn seq_by<'a>(from: Vals<'a>, to: Vals<'a>, by: Vals<'a>) -> R<Vals<'a>> {
    if [&from, &to, &by]
        .iter()
        .any(|v| matches!(v, Vals::Lgl(_) | Vals::Str(_)))
    {
        return Err(Decline("seq() of other than numbers"));
    }
    let (a, b, d) = (number(&from)?, number(&to)?, number(&by)?);
    if !a.is_finite() || !b.is_finite() {
        return Err(Decline("seq() of an infinite end (R errs)"));
    }
    let del = b - a;
    if del == 0.0 && b == 0.0 {
        return Ok(to);
    }
    let n = del / d;
    if !n.is_finite() {
        return if d == 0.0 && del == 0.0 {
            Ok(from)
        } else {
            Err(Decline("seq() with a `by` R rejects"))
        };
    }
    if n < 0.0 || n > f64::from(i32::MAX) {
        return Err(Decline("seq() with a `by` R rejects"));
    }
    if del.abs() / b.abs().max(a.abs()) < 100.0 * f64::EPSILON {
        return Ok(from);
    }
    if [&from, &to, &by].iter().all(|v| matches!(v, Vals::Int(_))) {
        let m = n as usize;
        let mut v = try_vec(m + 1)?;
        v.extend((0..=m).map(|i| (a + i as f64 * d) as i32));
        return Ok(int(v));
    }
    let m = (n + 1e-10).floor() as usize;
    let mut v = try_vec(m + 1)?;
    v.extend((0..=m).map(|i| a + i as f64 * d));
    if let Some(last) = v.last_mut() {
        if (d > 0.0 && *last > b) || (d < 0.0 && *last < b) {
            *last = b;
        }
    }
    Ok(dbl(v))
}

/// `seq(from, to, length.out =)`.
fn seq_out<'a>(from: Vals<'a>, to: Vals<'a>, len: &Vals) -> R<Vals<'a>> {
    if matches!(from, Vals::Lgl(_)) || matches!(to, Vals::Lgl(_)) {
        return Err(Decline("seq() of logicals"));
    }
    let (a, b, l) = (number(&from)?, number(&to)?, number(len)?.ceil());
    if !a.is_finite() || !b.is_finite() || !(0.0..=f64::from(i32::MAX)).contains(&l) {
        return Err(Decline("seq() with ends or a length R rejects"));
    }
    let l = l as usize;
    match l {
        0 => Ok(int(Vec::new())),
        // one value is `from`, an integer only between two integers
        1 if matches!(to, Vals::Int(_)) => Ok(from),
        1 => Ok(dbl(vec![a])),
        // equal ends repeat `from`, the sign of a zero included (two values are
        // always the two ends)
        _ if a == b && l > 2 => {
            if matches!(from, Vals::Int(_)) {
                let mut v = try_vec(l)?;
                v.resize(l, a as i32);
                return Ok(int(v));
            }
            let mut v = try_vec(l)?;
            v.resize(l, a);
            Ok(dbl(v))
        }
        // integers stay integers for two values, and for a whole step asked for with
        // an integer length
        _ if matches!((&from, &to), (Vals::Int(_), Vals::Int(_)))
            && (l == 2 || (matches!(len, Vals::Int(_)) && (b - a) % (l - 1) as f64 == 0.0)) =>
        {
            let step = (b - a) / (l - 1) as f64;
            let mut v = try_vec(l)?;
            v.extend((0..l).map(|i| (a + i as f64 * step) as i32));
            Ok(int(v))
        }
        _ => {
            let del = (b - a) / (l - 1) as f64;
            if !del.is_finite() {
                return Err(Decline("seq() over too wide a range"));
            }
            let mut v = try_vec(l)?;
            v.extend((0..l).map(|i| a + i as f64 * del));
            v[0] = a;
            v[l - 1] = b;
            Ok(dbl(v))
        }
    }
}

fn range<'a>(x: &Vals, na_rm: bool, h: &dyn Host) -> R<Vals<'a>> {
    let empty = Decline("range() of nothing (R warns)");
    match x {
        Vals::Dbl(v) => {
            let na_low = h.na_real().to_bits() & 0xFFFF_FFFF;
            let is_na = |e: f64| e.is_nan() && (e.to_bits() & 0xFFFF_FFFF) == na_low;
            let end = |want_max| crate::reduce::extreme_f64(v, want_max, na_rm, is_na).ok_or(empty);
            Ok(dbl(vec![end(false)?, end(true)?]))
        }
        Vals::Int(v) | Vals::Lgl(v) => {
            let end = |want_max| crate::reduce::extreme_int(v, want_max, na_rm).ok_or(empty);
            Ok(int(vec![end(false)?, end(true)?]))
        }
        Vals::Str(_) => Err(Decline("range() of strings")),
    }
}

/// `cor(x, y)`: Pearson's, of every row.
fn cor<'a>(x: Vals<'a>, y: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    let (x, y) = (as_dbl(x, h.na_real())?, as_dbl(y, h.na_real())?);
    if x.len() != y.len() {
        return Err(Decline("cor() of different lengths (R errs)"));
    }
    if x.len() < 2 || any_of(&x, f64::is_nan) || any_of(&y, f64::is_nan) {
        return Ok(dbl(vec![h.na_real()]));
    }
    let (vx, vy) = (h.cov_narm(&x), h.cov_narm(&y));
    if vx == 0.0 || vy == 0.0 {
        return Err(Decline("cor() with a zero standard deviation (R warns)"));
    }
    let r = h.cov(&x, &y) / (vx.sqrt() * vy.sqrt());
    // (`clamp()` passes a `NaN` through)
    Ok(dbl(vec![r.clamp(-1.0, 1.0)]))
}

/// `weighted.mean(x, w, na.rm =)`: rows of zero weight left out of the sum of
/// products (`?weighted.mean`).
fn weighted_mean<'a>(x: Vals<'a>, w: Vals<'a>, na_rm: bool, h: &dyn Host) -> R<Vals<'a>> {
    let integers = !matches!(x, Vals::Dbl(_)) && !matches!(w, Vals::Dbl(_));
    let na = h.na_real();
    let (x, w) = (as_dbl(x, na)?, as_dbl(w, na)?);
    if x.len() != w.len() {
        return Err(Decline("weighted.mean() of different lengths (R errs)"));
    }
    let mut products = Vec::with_capacity(x.len());
    let mut weights = Vec::with_capacity(x.len());
    for (&v, &k) in x.iter().zip(w.iter()) {
        if na_rm && v.is_nan() {
            continue;
        }
        weights.push(k);
        if k.is_nan() {
            products.push(na);
        } else if k != 0.0 {
            products.push(v * k);
        }
    }
    let (top, bottom) = (h.sum(&products), h.sum(&weights));
    if integers {
        // integer arithmetic in R: it warns on overflow, and `NA` stays `NA`
        let big = |v: f64| v.abs() > f64::from(i32::MAX);
        if any_of(&products, big) || big(top) || big(bottom) {
            return Err(Decline("weighted.mean() overflows integers"));
        }
        if top.is_nan() || bottom.is_nan() {
            return Ok(dbl(vec![na]));
        }
    }
    Ok(dbl(vec![top / bottom]))
}

/// dplyr's `cumany()` (`any`) / `cumall()`: decided once a deciding value is met,
/// else `NA` from the first `NA` on.
fn cum_logic<'a>(x: &Vals, any: bool) -> R<Vals<'a>> {
    let values: Vec<Option<bool>> = match x {
        Vals::Dbl(v) => v
            .iter()
            .map(|&e| (!e.is_nan()).then_some(e != 0.0))
            .collect(),
        Vals::Int(v) | Vals::Lgl(v) => v.iter().map(|&e| (e != NA_INT).then_some(e != 0)).collect(),
        Vals::Str(_) => return Err(Decline("cumany()/cumall() of strings")),
    };
    let (mut decided, mut missing) = (false, false);
    Ok(lgl(values
        .into_iter()
        .map(|v| {
            match v {
                Some(b) => decided |= b == any,
                None => missing = true,
            }
            if decided {
                i32::from(any)
            } else if missing {
                NA_INT
            } else {
                i32::from(!any)
            }
        })
        .collect()))
}

fn shift<T: Copy>(v: &[T], n: usize, fill: T, lead: bool) -> Vec<T> {
    let len = v.len();
    let n = n.min(len);
    let gap = std::iter::repeat(fill).take(n);
    if lead {
        v[n..].iter().copied().chain(gap).collect()
    } else {
        gap.chain(v[..len - n].iter().copied()).collect()
    }
}

/// dplyr's `lag()` / `lead()` (`lead`).
fn lag<'a>(mut vals: Vec<Vals<'a>>, lead: bool, h: &dyn Host) -> R<Vals<'a>> {
    let default = (vals.len() > 2).then(|| vals.pop().expect("three operands"));
    let n = number(&vals.pop().ok_or(Decline("a missing operand"))?)?;
    let x = vals.pop().ok_or(Decline("a missing operand"))?;
    if n < 0.0 || n != n.trunc() {
        return Err(Decline("lag()/lead() by other than a whole number"));
    }
    let n = n.min(x.len() as f64) as usize;
    if default.as_ref().is_some_and(|d| d.len() != 1) {
        return Err(Decline("lag()/lead() with a default that is not one value"));
    }
    // the default cast to `x`'s type, where nothing is lost
    let bad = Decline("lag()/lead() with a default of another type");
    Ok(match x {
        Vals::Dbl(v) => {
            let fill = match default {
                None => h.na_real(),
                Some(d) => as_dbl(d, h.na_real())?[0],
            };
            dbl(shift(&v, n, fill, lead))
        }
        Vals::Int(v) => {
            let fill = match default {
                None => NA_INT,
                Some(Vals::Int(d) | Vals::Lgl(d)) => d[0],
                Some(Vals::Dbl(d)) if d[0] == d[0].trunc() && d[0].abs() <= 2147483647.0 => {
                    d[0] as i32
                }
                _ => return Err(bad),
            };
            int(shift(&v, n, fill, lead))
        }
        Vals::Lgl(v) => {
            let fill = match default {
                None => NA_INT,
                Some(Vals::Lgl(d)) => d[0],
                _ => return Err(bad),
            };
            lgl(shift(&v, n, fill, lead))
        }
        Vals::Str(v) => {
            if default.is_some() {
                return Err(bad);
            }
            Vals::Str(Cow::Owned(shift(&v, n, h.na_str(), lead)))
        }
    })
}

/// dplyr's `nth(x, n)` (`first()` is `n = 1`, `last()` `n = -1`): `NA` past either
/// end.
fn nth<'a>(x: &Vals, k: &Vals, h: &dyn Host) -> R<Vals<'a>> {
    let k = number(k)?;
    if k != k.trunc() {
        return Err(Decline("nth() of a position that is not whole (R errs)"));
    }
    let len = x.len() as f64;
    let at = if k > 0.0 { k - 1.0 } else { len + k };
    let at = (k != 0.0 && at >= 0.0 && at < len).then_some(at as usize);
    Ok(match x {
        Vals::Dbl(v) => dbl(vec![at.map_or(h.na_real(), |i| v[i])]),
        Vals::Int(v) => int(vec![at.map_or(NA_INT, |i| v[i])]),
        Vals::Lgl(v) => lgl(vec![at.map_or(NA_INT, |i| v[i])]),
        Vals::Str(v) => Vals::Str(Cow::Owned(vec![at.map_or(h.na_str(), |i| v[i])])),
    })
}

/// dplyr's ranking functions: 0 `row_number()`, 1 `min_rank()`, 2 `dense_rank()`,
/// 3 `percent_rank()`, 4 `cume_dist()`; a missing value ranks `NA`.
fn row_rank<'a>(x: &Vals, kind: u8, h: &dyn Host) -> R<Vals<'a>> {
    let missing = |i: usize| match x {
        Vals::Dbl(v) => v[i].is_nan(),
        Vals::Int(v) | Vals::Lgl(v) => v[i] == NA_INT,
        Vals::Str(_) => false,
    };
    if matches!(x, Vals::Str(_)) {
        return Err(Decline("ranking strings (locale collation)"));
    }
    let len = x.len();
    if kind == 2 {
        let order = order_rows(x, false, 2)?;
        let mut out = vec![NA_INT; len];
        let mut level = 0;
        let mut before: Option<usize> = None;
        for i in order {
            let new = before.map_or(true, |b| match x {
                Vals::Dbl(v) => v[b] != v[i],
                Vals::Int(v) | Vals::Lgl(v) => v[b] != v[i],
                Vals::Str(_) => true,
            });
            level += i32::from(new);
            out[i] = level;
            before = Some(i);
        }
        return Ok(int(out));
    }
    let ties = match kind {
        0 => 1,
        4 => 3,
        _ => 2,
    };
    let Vals::Int(ranks) = rank(x, ties)? else {
        return Err(Decline("a rank that is not whole"));
    };
    let held = (0..len).filter(|&i| !missing(i)).count();
    let na = h.na_real();
    Ok(match kind {
        0 | 1 => int((0..len)
            .map(|i| if missing(i) { NA_INT } else { ranks[i] })
            .collect()),
        _ => dbl((0..len)
            .map(|i| {
                if missing(i) {
                    // (`percent_rank()`'s has been through arithmetic: quietened)
                    if kind == 3 {
                        na + 0.0
                    } else {
                        na
                    }
                } else if kind == 3 {
                    f64::from(ranks[i] - 1) / (held as f64 - 1.0)
                } else {
                    f64::from(ranks[i]) / held as f64
                }
            })
            .collect()),
    })
}

/// dplyr's `na_if(x, y)`: `NA` where `x` equals `y`, in `x`'s type.
fn na_if<'a>(x: Vals<'a>, y: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    let (n, m) = (x.len(), y.len());
    if m != n && m != 1 {
        return Err(Decline("na_if() with `y` of another length (R errs)"));
    }
    let na = h.na_real();
    let na_low = na.to_bits() & 0xFFFF_FFFF;
    // equal as vctrs compares: `NA` with `NA`, `NaN` with `NaN`
    let same = |a: f64, b: f64| {
        a == b
            || (a.is_nan()
                && b.is_nan()
                && ((a.to_bits() & 0xFFFF_FFFF) == na_low)
                    == ((b.to_bits() & 0xFFFF_FFFF) == na_low))
    };
    Ok(match (x, y) {
        (Vals::Dbl(x), y) => {
            let y = as_dbl(y, na)?;
            dbl((0..n)
                .map(|i| if same(x[i], y[row(m, i)]) { na } else { x[i] })
                .collect())
        }
        (Vals::Int(x), Vals::Int(y) | Vals::Lgl(y)) => int((0..n)
            .map(|i| if x[i] == y[row(m, i)] { NA_INT } else { x[i] })
            .collect()),
        (Vals::Int(x), Vals::Dbl(y)) => {
            if any_of(&y, |e| !e.is_nan() && e != e.trunc()) {
                return Err(Decline("na_if() losing precision (R errs)"));
            }
            int((0..n)
                .map(|i| {
                    if f64::from(x[i]) == y[row(m, i)] {
                        NA_INT
                    } else {
                        x[i]
                    }
                })
                .collect())
        }
        (Vals::Lgl(x), Vals::Lgl(y)) => lgl((0..n)
            .map(|i| if x[i] == y[row(m, i)] { NA_INT } else { x[i] })
            .collect()),
        _ => return Err(Decline("na_if() of these types")),
    })
}

/// `findInterval(x, vec)`: how many of the sorted `vec` are at most `x`.
fn find_interval<'a>(x: Vals<'a>, vec: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    let (x, v) = (as_dbl(x, h.na_real())?, as_dbl(vec, h.na_real())?);
    if any_of(&v, f64::is_nan) || v.windows(2).any(|w| w[0] > w[1]) {
        return Err(Decline("findInterval() breaks not sorted (R errs)"));
    }
    if i32::try_from(v.len()).is_err() {
        return Err(Decline("a long vector"));
    }
    Ok(int(x
        .iter()
        .map(|&e| {
            if e.is_nan() {
                NA_INT
            } else {
                v.partition_point(|&b| b <= e) as i32
            }
        })
        .collect()))
}

/// Rmath's distribution function `kind` (`Host::dist()`) at `(x, a, b)`.
pub(crate) fn dist<'a>(
    kind: u8,
    lower: bool,
    log: bool,
    mut vals: Vec<Vals<'a>>,
    h: &mut dyn Host,
) -> R<Vals<'a>> {
    let na = h.na_real();
    let b = as_dbl(vals.pop().ok_or(Decline("a missing operand"))?, na)?;
    let a = as_dbl(vals.pop().ok_or(Decline("a missing operand"))?, na)?;
    let x = as_dbl(vals.pop().ok_or(Decline("a missing operand"))?, na)?;
    if x.is_empty() || a.is_empty() || b.is_empty() {
        return Ok(dbl(Vec::new()));
    }
    let m = common_len(&[x.len(), a.len(), b.len()])?;
    // arguments Rmath itself warns about (non-integers, no convergence)
    let moderate = |v: f64| v.is_nan() || (1e-8..=1e8).contains(&v);
    let warns = match kind {
        // dbinom, dpois, dgeom
        11 => any_of(&x, |v| !whole(v)) || any_of(&a, |v| !whole(v) || v > 1e15),
        14 | 17 => any_of(&x, |v| !whole(v)),
        // pbinom, qbinom
        12 | 13 => any_of(&a, |v| !whole(v) || v > 1e8),
        // pbeta
        24 => any_of(&a, |v| !moderate(v)) || any_of(&b, |v| !moderate(v)),
        // pgamma, qgamma
        27 | 28 => any_of(&a, |v| !moderate(v)),
        _ => false,
    };
    if warns {
        return Err(Decline("a distribution function where R may warn"));
    }
    let mut out = h.dist(kind, &x, &a, &b, m, lower, log)?;
    for (i, o) in out.iter_mut().enumerate() {
        let (p, q, r) = (x[row(x.len(), i)], a[row(a.len(), i)], b[row(b.len(), i)]);
        if p.is_nan() || q.is_nan() || r.is_nan() {
            // an `NA` anywhere gives `NA`, else `NaN`
            let first = missing2(p, q, h);
            *o = if missing2(first, r, h).to_bits() == na.to_bits() {
                na
            } else {
                h.nan()
            };
        } else if o.is_nan() {
            return Err(Decline("a distribution function made NaN (R warns)"));
        }
    }
    Ok(dbl(out))
}

/// `atan2()` (0), `beta()` (1), `lbeta()` (2), `choose()` (3), `lchoose()` (4).
pub(crate) fn math_two<'a>(which: u8, a: Vals<'a>, b: Vals<'a>, h: &mut dyn Host) -> R<Vals<'a>> {
    let na = h.na_real();
    let (x, y) = (as_dbl(a, na)?, as_dbl(b, na)?);
    if x.is_empty() || y.is_empty() {
        return Ok(dbl(Vec::new()));
    }
    let m = common_len(&[x.len(), y.len()])?;
    let warns = match which {
        1 | 2 => any_of(&x, |v| v < 1e-300) || any_of(&y, |v| v < 1e-300),
        // (a fractional `n` next to a whole number loses precision in R's `lgamma()`)
        3 | 4 => any_of(&y, |v| !whole(v)) || any_of(&x, |v| !whole(v) || v.abs() > 1e15),
        _ => false,
    };
    if warns {
        return Err(Decline("beta()/choose() where R may warn"));
    }
    let mut out = if which == 0 {
        (0..m)
            .map(|i| x[row(x.len(), i)].atan2(y[row(y.len(), i)]))
            .collect()
    } else {
        h.math2(2 + which, &x, &y, m)?
    };
    for (i, o) in out.iter_mut().enumerate() {
        let (p, q) = (x[row(x.len(), i)], y[row(y.len(), i)]);
        if p.is_nan() || q.is_nan() {
            *o = missing2(p, q, h);
        } else if o.is_nan() {
            return Err(Decline("beta()/choose() made NaN (R warns)"));
        }
    }
    Ok(dbl(out))
}

/// `gamma()` (0), `lgamma()` (1), `digamma()` (2), by Rmath.
pub(crate) fn gamma<'a>(which: u8, x: Vals<'a>, h: &mut dyn Host) -> R<Vals<'a>> {
    let x = as_dbl(x, h.na_real())?;
    if x.is_empty() {
        return Ok(dbl(Vec::new()));
    }
    // zero, negative and tiny arguments are where R warns
    if any_of(&x, |v| v < 1e-300) {
        return Err(Decline("gamma() where R may warn"));
    }
    let mut out = h.math2(7 + which, &x, &[0.0], x.len())?;
    for (o, &v) in out.iter_mut().zip(x.iter()) {
        if v.is_nan() {
            *o = v;
        } else if o.is_nan() {
            return Err(Decline("gamma() made NaN (R warns)"));
        }
    }
    Ok(dbl(out))
}

/// The functions on vectors, `x` first.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum More {
    Colon,
    /// `seq(x)` of one argument
    Seq1,
    SeqBy,
    SeqOut,
    /// `range()`, `na.rm` in the flag
    Range(bool),
    Cor,
    WeightedMean(bool),
    AnyDuplicated,
    /// `cumany()` (`true`) / `cumall()`
    CumLogic(bool),
    CumMean,
    /// `lag()` (`false`) / `lead()`
    Lag(bool),
    Nth,
    RowRank(u8),
    NaIf,
    FindInterval,
}

pub(crate) fn call<'a>(f: More, mut vals: Vec<Vals<'a>>, h: &mut dyn Host) -> R<Vals<'a>> {
    if let More::Lag(lead) = f {
        return lag(vals, lead, h);
    }
    let missing = Decline("a missing operand");
    let want = match f {
        More::SeqBy | More::SeqOut => 3,
        More::Colon
        | More::Cor
        | More::WeightedMean(_)
        | More::Nth
        | More::NaIf
        | More::FindInterval => 2,
        _ => 1,
    };
    if vals.len() != want {
        return Err(missing);
    }
    let third = (want == 3).then(|| vals.pop()).flatten();
    let second = (want >= 2).then(|| vals.pop()).flatten();
    let x = vals.pop().ok_or(missing)?;
    let y = move || second.ok_or(missing);
    match f {
        More::Colon => colon(number(&x)?, number(&y()?)?),
        More::Seq1 => {
            if x.len() == 1 {
                colon(1.0, number(&x)?)
            } else {
                let n = i32::try_from(x.len()).map_err(|_| Decline("a long vector"))?;
                Ok(int((1..=n).collect()))
            }
        }
        More::SeqBy => seq_by(x, y()?, third.ok_or(missing)?),
        More::SeqOut => seq_out(x, y()?, &third.ok_or(missing)?),
        More::Range(na_rm) => range(&x, na_rm, h),
        More::Cor => cor(x, y()?, h),
        More::WeightedMean(na_rm) => weighted_mean(x, y()?, na_rm, h),
        More::AnyDuplicated => {
            let Vals::Lgl(seen) = vec2(Vec1::Duplicated(false), vec![x], h)? else {
                return Err(Decline("anyDuplicated()"));
            };
            let at = seen.iter().position(|&s| s != 0).map_or(0, |i| i + 1);
            Ok(int(vec![
                i32::try_from(at).map_err(|_| Decline("a long vector"))?
            ]))
        }
        More::CumLogic(any) => cum_logic(&x, any),
        More::CumMean => {
            let v = as_dbl(x, h.na_real())?;
            // which of two missing values a sum keeps is the processor's rule
            if let Some(nan) = v.iter().find(|e| e.is_nan()).map(|e| e.to_bits()) {
                if v.iter().any(|e| !e.is_finite() && e.to_bits() != nan) {
                    return Err(Decline("cummean() of two kinds of missing value"));
                }
            }
            let mut s = 0.0_f64;
            Ok(dbl(v
                .iter()
                .enumerate()
                .map(|(i, &e)| {
                    s += e;
                    s / (i + 1) as f64
                })
                .collect()))
        }
        More::Nth => nth(&x, &y()?, h),
        More::RowRank(kind) => row_rank(&x, kind, h),
        More::NaIf => na_if(x, y()?, h),
        More::FindInterval => find_interval(x, y()?, h),
        More::Lag(_) => Err(missing),
    }
}
