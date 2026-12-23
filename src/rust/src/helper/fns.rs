//! More of R's functions for the interpreter: draws, sets, statistics, matrix products,
//! and the shapes `sapply()` and `cbind()` give their results.

use super::*;
use tidyabm_core::matprod;

/// What R's result keeps of its arguments' names and attributes.
pub(super) enum Keeps {
    Nothing,
    /// those of the first argument
    First,
    /// something not followed here
    Unknown,
}

pub(super) fn attributes(g: F, first: &V) -> Keeps {
    use F::*;
    match g {
        Min | Max | PminInt | PmaxInt | Order | Sum | Prod | Any | All | Mean | Length | Nrow
        | Ncol | Dim | Numeric | Integer | Logical | SeqLen | SeqAlong | AsInteger | AsNumeric
        | AsVector | IsNull | Tabulate | Duplicated | Match | In | Matrix | Colon | Var | Sd
        | Rowsum | RowGroups | IsTrue | IsFalse | Row | Col | MaxCol | SetDiff | Union | Range => {
            Keeps::Nothing
        }
        RowSums | RowMeans if matches!(first.tag(), Tag::Cols(_) | Tag::None) => Keeps::Nothing,
        Abs | Sqrt | Exp | Log | Floor | Ceiling | Round | Not | IsNa | Plogis | Sign | Trunc
        | Sin | Cos | Tanh | Log1p | Expm1 | Log2 | Log10 => Keeps::First,
        _ => Keeps::Unknown,
    }
}

/// `c()` of vectors.
pub(super) fn cat(mut a: Vec<V>) -> R<V> {
    pure(F::C, &mut a, 1)
}

/// The shape `sapply()` and the others give the values of their calls.
pub(super) fn simplify(kind: MapKind, out: Vec<V>, like: Option<&V>) -> R<V> {
    let n = out.len();
    let as_list = |out: Vec<V>| {
        let l = out.into_iter().map(|v| (String::new(), v)).collect();
        Ok(V::List(Rc::new(l)))
    };
    if kind == MapKind::Vapply {
        let like = like.ok_or(Bail)?;
        let k = like.len();
        if k == 0 || like.nrow().is_some() || !(like.is_dbl() || like.ints().is_ok()) {
            return Err(Bail);
        }
        if n == 0 {
            return if k == 1 {
                like.pick(&[], None)
            } else {
                Err(Bail)
            };
        }
        let rank = |v: &V| u8::from(!v.is_lgl()) + u8::from(v.is_dbl());
        let fits =
            |v: &V| v.len() == k && v.nrow().is_none() && v.dbl().is_ok() && rank(v) <= rank(like);
        if !out.iter().all(fits) {
            return Err(Bail);
        }
        let nrow = (k > 1).then_some(k as u32);
        let all = cat(out)?;
        return Ok(match rank(like) {
            2 => dv(all.dbl()?.into_owned(), nrow),
            1 => iv(all.ints()?.to_vec(), nrow),
            _ => lv(all.ints()?.to_vec(), nrow),
        });
    }
    if n == 0 {
        return as_list(out);
    }
    if out
        .iter()
        .any(|v| v.nrow().is_some() || matches!(v, V::S(_)))
    {
        return Err(Bail);
    }
    let k = out[0].len();
    if out.iter().any(|v| matches!(v, V::List(_) | V::Null)) || out.iter().any(|v| v.len() != k) {
        return as_list(out);
    }
    match k {
        0 => as_list(out),
        1 => cat(out),
        _ => cat(out)?.shaped(Some(k as u32)),
    }
}

/// `cbind()`, or `rbind()` (`rows`). `names`: what each argument is called if it is a
/// vector.
pub(super) fn bind(rows: bool, names: &[String], args: &[V]) -> R<V> {
    if rows {
        // (only of vectors, and of matrices without names)
        let turn = |v: &V| match v.nrow() {
            Some(_) if matches!(v.tag(), Tag::None) => pure(F::T, &mut [v.clone()], 1),
            Some(_) => Err(Bail),
            None => Ok(v.clone()),
        };
        let args = args.iter().map(turn).collect::<R<Vec<_>>>()?;
        let out = bind(false, names, &args)?;
        let named = !matches!(out.tag(), Tag::None);
        let out = pure(F::T, &mut [out.with(Tag::None)], 1)?;
        return Ok(if named { out.with(Tag::Lost) } else { out });
    }
    let args: Vec<(&V, &String)> = args
        .iter()
        .zip(names)
        .filter(|a| !matches!(a.0, V::Null))
        .collect();
    let of_matrix = args.iter().find_map(|a| a.0.nrow());
    let r = match of_matrix {
        Some(r) => r as usize,
        None => args.iter().map(|a| a.0.len()).max().ok_or(Bail)?,
    };
    if r == 0 {
        return Err(Bail);
    }
    let (mut parts, mut cols) = (vec![], vec![]);
    let had = args.iter().any(|a| matches!(a.0.tag(), Tag::Cols(_)));
    for (v, name) in args {
        if let Some(rows) = v.nrow() {
            if rows as usize != r {
                return Err(Bail);
            }
            match v.tag() {
                Tag::Cols(names) => cols.extend(names.iter().cloned()),
                Tag::None => cols.resize(cols.len() + v.len() / r, String::new()),
                _ => return Err(Bail),
            }
            parts.push(v.shaped(None)?);
        } else {
            if v.len() == 0 || r % v.len() != 0 {
                return Err(Bail);
            }
            cols.push(name.clone());
            parts.push(v.pick_by(r, |i| i % v.len(), None)?);
        }
    }
    let out = cat(parts)?.shaped(Some(r as u32))?;
    Ok(if !had && cols.iter().all(String::is_empty) {
        out
    } else {
        out.with(Tag::Cols(Rc::new(cols)))
    })
}

unsafe extern "C" fn pois(mu: f64, _: f64) -> f64 {
    // SAFETY: called where `Rf_rpois` may be.
    unsafe { rapi::Rf_rpois(mu) }
}
unsafe extern "C" fn expo(scale: f64, _: f64) -> f64 {
    // SAFETY: called where `Rf_rexp` may be.
    unsafe { rapi::Rf_rexp(scale) }
}

/// `sample()`, `rnorm()`, `rexp()`, `rpois()`, `rbinom()`; `None`: another function.
pub(super) fn draw(rng: &mut RRng, g: F, a: &[V], given: u32) -> R<Option<V>> {
    let has = |k: usize| given & (1 << k) != 0;
    if g == F::Sample {
        if !has(0) {
            return Err(Bail);
        }
        let x = &a[0];
        let upto = matches!(x, V::D(_) | V::I(_)) && x.num()?.is_finite() && x.num()? >= 1.0;
        let n = if upto { x.count()? } else { x.len() };
        // (R's own `size` for `sample(2.5)` is 2.5, cut to 2 as well)
        let size = if has(1) { a[1].count()? } else { n };
        let replace = has(2) && a[2].truth()?;
        if n > 10_000_000 {
            return Err(Bail);
        }
        let at = if has(3) && !matches!(a[3], V::Null) {
            sample::sample_int_prob(rng, n, size, replace, &a[3].dbl()?)
        } else {
            sample::sample_int(rng, n, size, replace)
        }
        .map_err(|_| Bail)?;
        if upto {
            return Ok(Some(iv(at, None)));
        }
        if x.is_one() {
            return Err(Bail); // (a flag, or a number below 1: rare, and easily named)
        }
        let at: Vec<usize> = at.iter().map(|&i| i as usize - 1).collect();
        let out = x.pick(&at, None)?;
        return Ok(Some(match x.tag() {
            Tag::None => out,
            _ => return Err(Bail),
        }));
    }
    let (f, params, whole): (rng::Rmath2, usize, bool) = match g {
        F::Rnorm => (rapi::Rf_rnorm, 2, false),
        F::Rlnorm => (rapi::Rf_rlnorm, 2, false),
        F::Rbeta => (rapi::Rf_rbeta, 2, false),
        F::Rexp => (expo, 1, false),
        F::Rpois => (pois, 1, true),
        F::Rbinom => (rapi::Rf_rbinom, 2, true),
        _ => return Ok(None),
    };
    // (the rest have defaults)
    let all = whole || g == F::Rbeta;
    if !has(0) || (all && (1..=params).any(|k| !has(k))) {
        return Err(Bail);
    }
    let n = if a[0].len() == 1 {
        a[0].count()?
    } else {
        a[0].len()
    };
    let par = |k: usize, default: f64| -> R<Vec<f64>> {
        if k > params || !has(k) {
            return Ok(vec![default]);
        }
        let x = a[k].dbl()?;
        if x.is_empty() || x.iter().any(|x| !x.is_finite()) {
            return Err(Bail);
        }
        Ok(x.into_owned())
    };
    let mut p = par(1, if g == F::Rexp { 1.0 } else { 0.0 })?;
    if g == F::Rexp {
        p.iter_mut().for_each(|x| *x = 1.0 / *x);
    }
    let q = par(2, 1.0)?;
    let mut out = vec![0.0; n];
    rng.fill_vec(&mut out, f, &p, &q).map_err(raised)?;
    if out.iter().any(|x| x.is_nan() || (whole && *x > 2e9)) {
        return Err(Bail);
    }
    Ok(Some(if whole {
        iv(out.into_iter().map(|x| x as i32).collect(), None)
    } else {
        dv(out, None)
    }))
}

/// The first number put under each key (no more than `n` keys), by open addressing.
pub(super) struct Table {
    at: Vec<(u64, u32)>,
    shift: u32,
}
const FREE: u32 = u32::MAX;
impl Table {
    pub(super) fn new(n: usize) -> Table {
        let size = (2 * n).next_power_of_two().max(8);
        Table {
            at: vec![(0, FREE); size],
            shift: 64 - size.trailing_zeros(),
        }
    }
    /// where the key is, or the free place for it
    #[inline]
    fn place(&self, key: u64) -> usize {
        let mut i = (key.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> self.shift) as usize;
        while self.at[i].1 != FREE && self.at[i].0 != key {
            i = (i + 1) & (self.at.len() - 1);
        }
        i
    }
    #[inline]
    pub(super) fn get(&self, key: u64) -> Option<u32> {
        let at = self.at[self.place(key)].1;
        (at != FREE).then_some(at)
    }
    /// the number already there, or `None`: now it is `value`
    #[inline]
    pub(super) fn put(&mut self, key: u64, value: u32) -> Option<u32> {
        let i = self.place(key);
        if self.at[i].1 != FREE {
            return Some(self.at[i].1);
        }
        self.at[i] = (key, value);
        None
    }
}

/// Each element's group, by the whole numbers `k`, and the groups' numbers: ascending
/// if `sorted`, else as they come.
fn grouped(k: &V, sorted: bool) -> R<(Vec<usize>, Vec<i32>)> {
    let k = k.dbl()?;
    if k.is_empty() || !k.iter().all(|k| k.fract() == 0.0 && k.abs() < 1e9) {
        return Err(Bail);
    }
    let mut at = Table::new(k.len());
    let mut groups: Vec<i32> = vec![];
    let mut of: Vec<usize> = k
        .iter()
        .map(|&k| {
            let next = groups.len() as u32;
            let group = at.put(k as i32 as u64, next);
            if group.is_none() {
                groups.push(k as i32);
            }
            group.unwrap_or(next) as usize
        })
        .collect();
    if sorted {
        let mut o: Vec<usize> = (0..groups.len()).collect();
        o.sort_by_key(|&i| groups[i]);
        let mut place = vec![0; o.len()];
        o.iter().enumerate().for_each(|(p, &i)| place[i] = p);
        of.iter_mut().for_each(|g| *g = place[*g]);
        groups.sort_unstable();
    }
    Ok((of, groups))
}

/// `order()` by keys of one length without `NaN`s.
pub(super) fn order(keys: &[Cow<'_, [f64]>]) -> Vec<i32> {
    let mut at: Vec<u32> = (0..keys[0].len() as u32).collect();
    order_by(keys, &mut at, &mut vec![], &mut vec![]);
    at.into_iter().map(|i| i as i32 + 1).collect()
}

/// Sort the ascending rows `at` by `keys`, ties in the order they are in. Each row is
/// sorted as one word, the leading 32 bits of its key's distance from the smallest over
/// its number; rows alike in those are sorted by the rest after.
fn order_by(keys: &[Cow<'_, [f64]>], at: &mut [u32], w: &mut Vec<u64>, spare: &mut Vec<u64>) {
    let Some((key, more)) = keys.split_first() else {
        return;
    };
    // (a double's bits in the order of its value; `-0` is `0`)
    let bits = |i: u32| {
        let b = (key[i as usize] + 0.0).to_bits();
        b ^ ((((b as i64) >> 63) as u64) | 1 << 63)
    };
    let ends = |(lo, hi): (u64, u64), &i: &u32| (lo.min(bits(i)), hi.max(bits(i)));
    let (lo, hi) = at.iter().fold((u64::MAX, 0), ends);
    if lo < hi {
        let shift = 32 - (hi - lo).leading_zeros().min(32);
        w.clear();
        let mut cut = 0; // (what the shift drops of the keys)
        w.extend(at.iter().map(|&i| {
            let b = bits(i) - lo;
            cut |= b & ((1 << shift) - 1);
            b >> shift << 32 | u64::from(i)
        }));
        if w.len() < 128 {
            w.sort_unstable();
        } else {
            radix(w, spare);
        }
        at.iter_mut().zip(&*w).for_each(|(a, &w)| *a = w as u32);
        if cut > 0 {
            for run in w.chunk_by(|a, b| a >> 32 == b >> 32) {
                if run.len() > 1 {
                    // (`chunk_by()` gives slices of `w`: their place in it is that in `at`)
                    let from = (run.as_ptr() as usize - w.as_ptr() as usize) / 8;
                    at[from..from + run.len()].sort_unstable_by_key(|&i| (bits(i), i));
                }
            }
        }
    }
    if !more.is_empty() {
        for run in at.chunk_by_mut(|&a, &b| bits(a) == bits(b)) {
            if run.len() > 1 {
                order_by(more, run, w, spare);
            }
        }
    }
}

/// Sort by the upper 32 bits, stably, a byte at a time from the lowest.
fn radix(w: &mut Vec<u64>, spare: &mut Vec<u64>) {
    let mut counts = [[0u32; 256]; 4];
    for &x in &*w {
        for (d, c) in counts.iter_mut().enumerate() {
            c[(x >> (32 + 8 * d)) as usize & 255] += 1;
        }
    }
    spare.resize(w.len(), 0);
    for (d, c) in counts.iter_mut().enumerate() {
        let digit = |x: u64| (x >> (32 + 8 * d)) as usize & 255;
        if c[digit(w[0])] as usize == w.len() {
            continue;
        }
        let mut from = 0;
        for c in c.iter_mut() {
            from += std::mem::replace(c, from);
        }
        for &x in &*w {
            let to = &mut c[digit(x)];
            spare[*to as usize] = x;
            *to += 1;
        }
        std::mem::swap(w, spare);
    }
}

/// A vector's elements by value; `-0` is `0`.
fn keys(v: &V) -> R<Vec<u64>> {
    if v.nrow().is_some() {
        return Err(Bail);
    }
    let x = v.dbl()?;
    if x.iter().any(|x| x.is_nan()) {
        return Err(Bail);
    }
    Ok(x.iter().map(|x| (x + 0.0).to_bits()).collect())
}
fn firsts(keys: &[u64]) -> Vec<usize> {
    let mut seen = Table::new(keys.len());
    (0..keys.len())
        .filter(|&i| seen.put(keys[i], 0).is_none())
        .collect()
}

/// `(rows, columns, elements)` of an operand; a vector is one column.
fn matrix(v: &V) -> R<(usize, usize, Cow<'_, [f64]>)> {
    let x = v.dbl()?;
    if x.is_empty() {
        return Err(Bail);
    }
    let r = v.nrow().map_or(x.len(), |r| r as usize);
    Ok((r, x.len() / r, x))
}

/// A product, unless a term was not finite: R then adds another way. (Each element of
/// the operands is in some sum, which it would leave `Inf` or `NaN`.)
fn product(v: Vec<f64>, nrow: usize) -> R<V> {
    if v.iter().fold(true, |ok, x| ok & x.is_finite()) {
        Ok(dv(v, Some(nrow as u32)))
    } else {
        Err(Bail)
    }
}

pub(super) fn more(g: F, a: &[V], given: u32) -> R<V> {
    let has = |k: usize| given & (1 << k) != 0;
    let need = match g {
        F::In
        | F::SetDiff
        | F::Union
        | F::Intersect
        | F::MatProd
        | F::RepLen
        | F::Rowsum
        | F::Split => 2,
        F::IfElse2 | F::Hist => 3,
        _ => 1,
    };
    if (0..need).any(|k| !has(k)) {
        return Err(Bail);
    }
    let x = &a[0];
    let clean = |ok: fn(f64) -> bool| -> R<Cow<'_, [f64]>> {
        let v = x.dbl()?;
        if v.iter().all(|&x| ok(x)) {
            Ok(v)
        } else {
            Err(Bail)
        }
    };
    let each = |f: fn(f64) -> f64, ok: fn(f64) -> bool| -> R<V> {
        Ok(dv(clean(ok)?.iter().map(|&x| f(x)).collect(), x.nrow()))
    };
    let finite = |x: f64| x.is_finite();
    match g {
        F::AsVector => x.shaped(None),
        F::Sin => each(f64::sin, finite),
        F::Cos => each(f64::cos, finite),
        F::Tanh => each(f64::tanh, finite),
        F::Expm1 => each(f64::exp_m1, finite),
        F::Log1p => each(f64::ln_1p, |x| x > -1.0 && x.is_finite()),
        F::Log2 => each(f64::log2, |x| x > 0.0 && x.is_finite()),
        F::Log10 => each(f64::log10, |x| x > 0.0 && x.is_finite()),
        F::Trunc if x.is_dbl() => each(f64::trunc, |x| !x.is_nan()),
        F::Sign if x.is_dbl() => each(
            |x| {
                if x == 0.0 {
                    0.0
                } else {
                    x.signum()
                }
            },
            |x| !x.is_nan(),
        ),
        F::IsFinite => Ok(lv(
            x.dbl()?.iter().map(|x| i32::from(x.is_finite())).collect(),
            x.nrow(),
        )),
        F::Prod => Ok(V::D(reduce::prod(&clean(|x| !x.is_nan())?, false))),
        F::Var | F::Sd => {
            let v = clean(finite)?;
            if v.len() < 2 || x.nrow().is_some() {
                return Err(Bail);
            }
            let s = reduce::cov(&v, &v);
            Ok(V::D(if g == F::Sd { s.sqrt() } else { s }))
        }
        F::Median => {
            let mut v = clean(|x| !x.is_nan())?.into_owned();
            if v.is_empty() || x.nrow().is_some() || x.is_lgl() {
                return Err(Bail);
            }
            v.sort_by(|a, b| a.total_cmp(b));
            let half = v.len() / 2;
            Ok(if v.len() % 2 == 1 {
                if x.is_dbl() {
                    V::D(v[half])
                } else {
                    V::I(v[half] as i32)
                }
            } else if x.is_dbl() {
                V::D(reduce::mean(&v[half - 1..=half]))
            } else {
                V::D(reduce::mean_int(&[v[half - 1] as i32, v[half] as i32]))
            })
        }
        F::Range => {
            let one = |g| pure(g, &mut [x.clone()], 1);
            cat(vec![one(F::Min)?, one(F::Max)?])
        }
        F::Diff => {
            let n = x.len();
            if x.nrow().is_some() || n < 2 {
                return Err(Bail);
            }
            let from = |k: usize| x.pick_by(n - 1, |i| i + k, None);
            binary(Op::Sub, &from(1)?, &from(0)?)
        }
        F::Drop => match x.nrow() {
            Some(r) if r != 1 && x.len() != r as usize => Ok(x.clone()),
            _ => x.shaped(None),
        },
        F::MatProd => {
            // (a vector on the left of a matrix is a row)
            let (mut r, mut k, u) = matrix(x)?;
            let (m, c, w) = matrix(&a[1])?;
            if x.nrow().is_none() && (a[1].nrow().is_some() || r == m) {
                (r, k) = (1, r);
            }
            if k != m || (a[1].nrow().is_none() && x.nrow().is_none() && r != 1) {
                return Err(Bail);
            }
            let mut out = vec![0.0; r * c];
            if r == 1 {
                matprod::cross_vec(&w, &u, &mut out);
            } else {
                for (out, w) in out.chunks_exact_mut(r).zip(w.chunks_exact(m)) {
                    matprod::mat_vec(&u, w, out);
                }
            }
            product(out, r)
        }
        F::CrossProd => {
            let (r, k, u) = matrix(x)?;
            if !has(1) {
                return product(matprod::cross(&u, r), k);
            }
            let (m, c, w) = matrix(&a[1])?;
            if m != r {
                return Err(Bail);
            }
            let mut out = vec![0.0; k * c];
            for (out, w) in out.chunks_exact_mut(k).zip(w.chunks_exact(m)) {
                matprod::cross_vec(&u, w, out);
            }
            product(out, k)
        }
        F::In if matches!(x, V::S(_)) => {
            let V::S(s) = x else {
                return Err(Bail);
            };
            let hit = match &a[1] {
                V::S(t) => s == t,
                V::List(l) if l.iter().all(|e| matches!(e.1, V::S(_))) => {
                    l.iter().any(|e| matches!(&e.1, V::S(t) if s == t))
                }
                _ => return Err(Bail),
            };
            Ok(V::L(i32::from(hit)))
        }
        F::In | F::SetDiff | F::Union | F::Intersect => {
            let (u, w) = (keys(x)?, keys(&a[1])?);
            let mut there = Table::new(w.len());
            for &k in &w {
                there.put(k, 0);
            }
            if g == F::In {
                let hits = u.iter().map(|&k| i32::from(there.get(k).is_some()));
                return Ok(lv(hits.collect(), None));
            }
            if u.is_empty()
                || w.is_empty()
                || x.is_dbl() != a[1].is_dbl()
                || x.is_lgl()
                || a[1].is_lgl()
            {
                return Err(Bail); // (the type of the result is a matter of versions)
            }
            if g == F::Union {
                let all = cat(vec![x.clone(), a[1].clone()])?;
                return all.pick(&firsts(&keys(&all)?), None);
            }
            let mut at = firsts(&u);
            at.retain(|&i| there.get(u[i]).is_some() == (g == F::Intersect));
            x.pick(&at, None)
        }
        F::Unique => x.pick(&firsts(&keys(x)?), None),
        F::Sort => {
            let v = x.dbl()?;
            if v.iter().any(|x| x.is_nan()) || x.nrow().is_some() {
                return Err(Bail);
            }
            let mut v = v.into_owned();
            // (stable, for `0` and `-0`)
            let up = |a: &f64, b: &f64| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal);
            if has(1) && a[1].truth()? {
                v.sort_by(|a, b| up(b, a));
            } else {
                v.sort_by(up);
            }
            Ok(if x.is_dbl() {
                dv(v, None)
            } else if x.is_lgl() {
                lv(v.into_iter().map(|x| x as i32).collect(), None)
            } else {
                iv(v.into_iter().map(|x| x as i32).collect(), None)
            })
        }
        F::RowMeans | F::ColMeans => {
            let r = x.nrow().ok_or(Bail)?;
            let sums = if g == F::RowMeans {
                F::RowSums
            } else {
                F::ColSums
            };
            let n = if g == F::RowMeans {
                x.len().checked_div(r as usize).ok_or(Bail)?
            } else {
                r as usize
            };
            // (R divides before it leaves the long double)
            if reduce::ld_bytes() > 8 {
                return Err(Bail);
            }
            binary(Op::Div, &pure(sums, &mut [x.clone()], 1)?, &V::D(n as f64))
        }
        F::Row | F::Col => {
            let r = x.nrow().ok_or(Bail)? as usize;
            let at = |i: usize| if g == F::Row { i % r } else { i / r } as i32 + 1;
            Ok(iv((0..x.len()).map(at).collect(), Some(r as u32)))
        }
        F::MaxCol => {
            let r = x.nrow().ok_or(Bail)? as usize;
            if !has(1) || !matches!(&a[1], V::S(s) if **s == *"first") || r == 0 {
                return Err(Bail);
            }
            let v = clean(|x| !x.is_nan())?;
            let mut best: Vec<(f64, i32)> =
                v.get(..r).ok_or(Bail)?.iter().map(|&x| (x, 1)).collect();
            for (j, col) in v.chunks_exact(r).enumerate().skip(1) {
                for (b, &x) in best.iter_mut().zip(col) {
                    if x > b.0 {
                        *b = (x, j as i32 + 1);
                    }
                }
            }
            Ok(iv(best.into_iter().map(|b| b.1).collect(), None))
        }
        F::Head | F::Tail => {
            let n = if has(1) { a[1].count()? } else { 6 };
            if x.nrow().is_some() || matches!(x, V::Null) {
                return Err(Bail);
            }
            let (len, n) = (x.len(), n.min(x.len()));
            let from = if g == F::Head { 0 } else { len - n };
            x.pick_by(n, |i| from + i, None)
        }
        F::Seq => {
            let whole = |k: usize| matches!(a[k], V::I(_));
            if !has(1) && !has(2) && !has(3) {
                return match x.len() {
                    1 if x.is_lgl() => Err(Bail),
                    1 => pure(F::Colon, &mut [V::I(1), x.clone()], 3),
                    n => Ok(iv((1..=n as i32).collect(), None)),
                };
            }
            if !has(1) || (has(2) && has(3)) {
                return Err(Bail);
            }
            let (from, to) = (x.num()?, a[1].num()?);
            let del = to - from;
            if has(3) {
                let n = a[3].count()?;
                if (whole(0) && whole(1)) || n < 3 || del == 0.0 || !del.is_finite() {
                    return Err(Bail);
                }
                let by = del / (n - 1) as f64;
                let at = |i: usize| match i {
                    0 => from,
                    i if i == n - 1 => to,
                    i => from + i as f64 * by,
                };
                return Ok(dv((0..n).map(at).collect(), None));
            }
            if !has(2) {
                return pure(F::Colon, &mut [x.clone(), a[1].clone()], 3);
            }
            let by = a[2].num()?;
            let n = del / by;
            let close = del.abs() / to.abs().max(from.abs()) < 1e-13;
            if !n.is_finite() || !(0.0..1e8).contains(&n) || del == 0.0 || close {
                return Err(Bail);
            }
            if whole(0) && whole(1) && whole(2) {
                let (from, by) = (from as i32, by as i32);
                return Ok(iv((0..=n as i32).map(|k| from + k * by).collect(), None));
            }
            let at = |k: i32| {
                let v = from + f64::from(k) * by;
                if by > 0.0 {
                    v.min(to)
                } else {
                    v.max(to)
                }
            };
            Ok(dv((0..=(n + 1e-10) as i32).map(at).collect(), None))
        }
        F::Unlist => match x {
            V::List(l) if l.iter().all(|e| e.0.is_empty()) => {
                if l.iter().any(|e| e.1.nrow().is_some()) {
                    return Err(Bail);
                }
                cat(l.iter().map(|e| e.1.clone()).collect())
            }
            V::List(_) | V::Null => Err(Bail),
            x => Ok(x.clone()),
        },
        F::Lengths => match x {
            V::List(l) if !l.is_empty() && l.iter().all(|e| e.0.is_empty()) => {
                Ok(iv(l.iter().map(|e| e.1.len() as i32).collect(), None))
            }
            _ => Err(Bail),
        },
        F::Vector => {
            let V::S(mode) = x else {
                return Err(Bail);
            };
            let n = if has(1) { a[1].count()? } else { 0 };
            Ok(match &**mode {
                "list" => V::List(Rc::new(vec![(String::new(), V::Null); n])),
                "numeric" | "double" => dv(vec![0.0; n], None),
                "integer" => iv(vec![0; n], None),
                "logical" => lv(vec![0; n], None),
                _ => return Err(Bail),
            })
        }
        F::IsTrue | F::IsFalse => Ok(V::L(i32::from(
            matches!(x, V::L(v) if *v == i32::from(g == F::IsTrue)),
        ))),
        F::Rowsum => {
            let k = &a[1];
            let shaped = x.nrow().or(k.nrow()).is_some();
            if shaped || x.len() != k.len() || k.is_lgl() || x.is_lgl() {
                return Err(Bail);
            }
            let (of, groups) = grouped(k, !has(2) || a[2].truth()?)?;
            let n = Some(groups.len() as u32);
            let out = if x.is_dbl() {
                let mut s = vec![0.0; groups.len()];
                let v = clean(|x| !x.is_nan())?;
                of.iter().zip(v.iter()).for_each(|(&g, x)| s[g] += x);
                dv(s, n)
            } else {
                let mut s = vec![0i64; groups.len()];
                for (&g, &x) in of.iter().zip(x.ints()?) {
                    if x == NA_INT {
                        return Err(Bail);
                    }
                    s[g] += i64::from(x);
                }
                let s: Result<Vec<i32>, _> = s.into_iter().map(i32::try_from).collect();
                iv(s.map_err(|_| Bail)?, n)
            };
            Ok(out.with(Tag::Groups(Rc::new(groups))))
        }
        // `hist(x, breaks, plot = FALSE)`: the number in each bin `(a, b]`, the first with
        // its left end; the edges are moved by 1e-7 of the median width (`?hist`)
        F::Hist => {
            let (v, b) = (clean(finite)?, a[1].dbl()?);
            let up = b.windows(2).all(|w| w[0] < w[1]);
            if v.is_empty()
                || x.is_lgl()
                || a[1].is_lgl()
                || b.len() < 7
                || !up
                || !b.iter().all(|&b| finite(b))
                || a[2].truth()?
            {
                return Err(Bail);
            }
            let mut width: Vec<f64> = b.windows(2).map(|w| w[1] - w[0]).collect();
            let bins = width.len();
            width.sort_by(f64::total_cmp);
            let half = bins / 2;
            let middle = if bins % 2 == 1 {
                width[half]
            } else {
                reduce::mean(&width[half - 1..=half])
            };
            let fuzz = 1e-7 * middle;
            let mut edge: Vec<f64> = b.iter().map(|b| b + fuzz).collect();
            edge[0] = b[0] - fuzz;
            let mut counts = vec![0; bins];
            for &x in v.iter() {
                if x < edge[0] || x > edge[bins] {
                    return Err(Bail);
                }
                // (where it is if the bins are alike, then a step at a time)
                let mut k = (((x - b[0]) / middle) as usize).min(bins - 1);
                while k > 0 && x <= edge[k] {
                    k -= 1;
                }
                while k + 1 < bins && x > edge[k + 1] {
                    k += 1;
                }
                counts[k] += 1;
            }
            let mids = b.windows(2).map(|w| 0.5 * (w[0] + w[1])).collect();
            // (the parts not made here may not be asked for, and so not the whole)
            let list = [
                ("breaks", a[1].clone()),
                ("counts", iv(counts, None)),
                ("density", V::Fn(0, 0)),
                ("mids", dv(mids, None)),
                ("xname", V::Fn(0, 0)),
                ("equidist", V::Fn(0, 0)),
            ];
            Ok(V::List(Rc::new(
                list.into_iter().map(|(n, v)| (n.to_string(), v)).collect(),
            )))
        }
        // (gone through by `for`, which does not see the names)
        F::Split => {
            let k = &a[1];
            if x.tagged() || k.tagged() || k.nrow().is_some() || x.len() != k.len() {
                return Err(Bail);
            }
            let (of, groups) = grouped(k, true)?;
            let mut rows = vec![vec![]; groups.len()];
            of.iter().enumerate().for_each(|(i, &g)| rows[g].push(i));
            let part = |rows: &Vec<usize>| Ok((String::new(), x.pick(rows, None)?));
            Ok(V::List(Rc::new(
                rows.iter().map(part).collect::<R<Vec<_>>>()?,
            )))
        }
        F::RowGroups => match x.tag() {
            Tag::Groups(g) => Ok(iv(g.to_vec(), None)),
            _ => Err(Bail),
        },
        F::Dim => match x.nrow() {
            Some(r) if r > 0 => Ok(iv(vec![r as i32, (x.len() / r as usize) as i32], None)),
            None if !matches!(x, V::List(_) | V::Fn(..)) => Ok(V::Null),
            _ => Err(Bail),
        },
        F::RepLen => {
            let n = a[1].count()?;
            if x.len() == 0 {
                return Err(Bail);
            }
            x.pick_by(n, |i| i % x.len(), None)
        }
        F::IfElse2 => {
            let l = x.lgls()?;
            let (y, n) = (&a[1], &a[2]);
            let fits = |v: &V| v.nrow().is_none() && (v.len() == 1 || v.len() == l.len());
            if l.contains(&NA_INT) || x.nrow().is_some() || !fits(y) || !fits(n) {
                return Err(Bail);
            }
            let at = |v: &V, i: usize| if v.len() == 1 { 0 } else { i };
            let pick = |i: usize| {
                if l[i] != 0 {
                    (0, at(y, i))
                } else {
                    (1, at(n, i))
                }
            };
            if y.is_dbl() || n.is_dbl() {
                let v = [y.dbl()?, n.dbl()?];
                let of = |i| {
                    let (arm, k) = pick(i);
                    v[arm][k]
                };
                return Ok(dv((0..l.len()).map(of).collect(), None));
            }
            let v = [y.ints()?, n.ints()?];
            let of = |i| {
                let (arm, k) = pick(i);
                v[arm][k]
            };
            let out = (0..l.len()).map(of).collect();
            Ok(if y.is_lgl() && n.is_lgl() {
                lv(out, None)
            } else {
                iv(out, None)
            })
        }
        _ => Err(Bail),
    }
}
