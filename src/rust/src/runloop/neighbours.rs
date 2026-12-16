use super::*;

/// Commit prepared per-group target columns (`(group_idx, target_name, val, sz)`)
/// after all evaluations and `.default` checks succeeded without declining.
fn commit_nb_cols(
    st: SEXP,
    gi: usize,
    groups: SEXP,
    writes: Vec<(usize, SEXP, Vals<'static>, usize)>,
) -> savvy::Result<H> {
    let mut cur: Option<H> = None;
    for (g, t, col, sz) in writes {
        let gs = cur.as_ref().map_or(groups, |h| h.get());
        let base = elt(gs, g);
        if let Some(g2) = commit_group_col(base, t, &col, sz)? {
            // SAFETY: reading a static of R's (unused name: `g` is in range).
            let gs2 = with_elt(gs, g, g2.get(), unsafe { rapi::R_BlankString })?;
            private_insert_list(gs2.get());
            cur = Some(gs2);
        }
    }
    match cur {
        // SAFETY: as above.
        Some(gs) => {
            let s2 = with_elt(st, gi, gs.get(), unsafe { rapi::R_BlankString })?;
            private_insert_list(s2.get());
            Ok(s2)
        }
        None => keep(st),
    }
}

/// `abm_neighbours(within = <col> == own_<col> [& rest])` natively, as
/// [nb_one()] answers it: each focal agent's one candidate (its `<col>` matched
/// against the candidates' distinct values), kept where the rest holds there,
/// and each rule's argument read off at that candidate; written to every group,
/// `NA` (`0` for a bare `n()`) for an agent without one.
pub(super) fn exec_nb1(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let nb = plan.nb1.as_ref().ok_or_else(|| bad("no nb1"))?;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let ng = len(groups);
    let mut sizes = Vec::with_capacity(ng);
    for k in 0..ng {
        match rows(elt(groups, k)) {
            Some(r) => sizes.push(r),
            None => return decline("a group without columns"),
        }
    }
    let n: usize = sizes.iter().sum();
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let (Some(Vals::Int(focal)), Some(Vals::Int(cand))) = (
        stacked_pad(groups, nb.focal, &sizes)?,
        stacked_pad(groups, nb.cand, &sizes)?,
    ) else {
        return decline("join columns that are not integers");
    };
    // detect whether non-NA candidate keys repeat (`nb_one` vs `equijoin_view`)
    let mut at: std::collections::HashMap<i32, usize> = std::collections::HashMap::with_capacity(n);
    let mut has_dup = false;
    for (j, &c) in cand.iter().enumerate() {
        if at.insert(c, j).is_some() && !nb.cand_is_id && c != NA_INT {
            has_dup = true;
            break;
        }
    }
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len());
    for &c in &gp.cols {
        match stacked_pad(groups, c, &sizes)? {
            Some(v) => ins.push(v),
            None => return decline("a column of another kind"),
        }
    }
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let res = match prog.compute(ins, n, n)? {
        Ok(r) => r,
        Err(d) => {
            expr::note_decline(&d);
            return Ok(None);
        }
    };
    let pick = |v: &Vals, i: usize| -> usize {
        if v.len() == 1 {
            0
        } else {
            i
        }
    };
    // SAFETY: reading a static of R's (its NA_real_).
    let na_real = unsafe { rapi::R_NaReal };
    if has_dup {
        // multi-match equijoin: matches equijoin_view() (skips NA_INT, ascending candidate rows)
        let mut by_key: std::collections::HashMap<i32, Vec<usize>> =
            std::collections::HashMap::new();
        for (j, &c) in cand.iter().enumerate() {
            if c != NA_INT {
                by_key.entry(c).or_default().push(j);
            }
        }
        let mut next = 0;
        let keep_cand: Option<Vec<bool>> = if nb.rest {
            let Vals::Lgl(k) = &res[0] else {
                return decline("a `within` condition that is not logical");
            };
            next = 1;
            Some((0..n).map(|j| k[pick(&res[0], j)] == 1).collect())
        } else {
            None
        };
        let mut offsets = Vec::with_capacity(n + 1);
        let mut flat = Vec::new();
        offsets.push(0usize);
        for &f in focal.iter() {
            if f != NA_INT {
                if let Some(js) = by_key.get(&f) {
                    if let Some(ref kc) = keep_cand {
                        flat.extend(js.iter().copied().filter(|&j| kc[j]));
                    } else {
                        flat.extend_from_slice(js);
                    }
                }
            }
            offsets.push(flat.len());
        }
        if flat.is_empty() {
            return decline("nobody with a candidate");
        }
        let mut full_outs: Vec<Vals> = Vec::with_capacity(nb.fns.len());
        let mut buf_i: Vec<i32> = Vec::new();
        for &f in &nb.fns {
            let v = match f {
                3 => Vals::Int(Cow::Owned(
                    (0..n)
                        .map(|i| (offsets[i + 1] - offsets[i]) as i32)
                        .collect(),
                )),
                _ => {
                    let x = &res[next];
                    next += 1;
                    match (f, x) {
                        (0 | 1, Vals::Lgl(a)) => {
                            let mut out = Vec::with_capacity(n);
                            for i in 0..n {
                                let s = &flat[offsets[i]..offsets[i + 1]];
                                if s.is_empty() {
                                    out.push(NA_INT);
                                } else {
                                    buf_i.clear();
                                    buf_i.extend(s.iter().map(|&j| a[pick(x, j)]));
                                    out.push(tidyabm_core::reduce::any_all(&buf_i, f == 0, false));
                                }
                            }
                            Vals::Lgl(Cow::Owned(out))
                        }
                        (0 | 1, _) => return decline("any()/all() of a value that is not logical"),
                        (_, Vals::Dbl(a)) => {
                            if (0..n).any(|i| offsets[i + 1] - offsets[i] > 1) {
                                return decline("a multi-match sum() of doubles (rowsum())");
                            }
                            let out = (0..n)
                                .map(|i| {
                                    let s = &flat[offsets[i]..offsets[i + 1]];
                                    if s.is_empty() {
                                        na_real
                                    } else {
                                        0.0 + a[pick(x, s[0])]
                                    }
                                })
                                .collect();
                            Vals::Dbl(Cow::Owned(out))
                        }
                        (_, Vals::Int(a) | Vals::Lgl(a)) => {
                            let mut out = Vec::with_capacity(n);
                            for i in 0..n {
                                let s = &flat[offsets[i]..offsets[i + 1]];
                                if s.is_empty() {
                                    out.push(NA_INT);
                                } else {
                                    buf_i.clear();
                                    buf_i.extend(s.iter().map(|&j| a[pick(x, j)]));
                                    let Some(sum) = tidyabm_core::reduce::sum_int(&buf_i, false)
                                    else {
                                        return decline("an integer sum outside the range");
                                    };
                                    out.push(sum);
                                }
                            }
                            Vals::Int(Cow::Owned(out))
                        }
                        _ => return decline("sum() of strings"),
                    }
                }
            };
            full_outs.push(v);
        }
        let mut writes = Vec::with_capacity(full_outs.len() * sizes.len());
        for (r, v) in full_outs.iter().enumerate() {
            let t = gp.targets[r];
            let mut start = 0;
            for (g, &sz) in sizes.iter().enumerate() {
                let end = start + sz;
                let range = start..end;
                start = end;
                if sz == 0 {
                    continue;
                }
                let col = match v {
                    Vals::Lgl(a) => Vals::Lgl(Cow::Owned(a[range.clone()].to_vec())),
                    Vals::Int(a) => Vals::Int(Cow::Owned(a[range.clone()].to_vec())),
                    Vals::Dbl(a) => Vals::Dbl(Cow::Owned(a[range.clone()].to_vec())),
                    Vals::Str(_) => return Err(bad("a string neighbour value")),
                };
                let miss_g: Vec<bool> = range.map(|i| offsets[i + 1] == offsets[i]).collect();
                let Some(col) = apply_nb_default(col, &miss_g, plan.nb_default)? else {
                    return decline("a .default that cannot be applied natively");
                };
                writes.push((g, t, col, sz));
            }
        }
        return Ok(Some(commit_nb_cols(st, gi, groups, writes)?));
    }
    // keep the first of a repeated value (match() semantics)
    for (j, &c) in cand.iter().enumerate().rev() {
        at.insert(c, j);
    }
    // the focal rows with a candidate (where the rest holds there), in row order
    let mut pairs: Vec<(usize, usize)> = Vec::new();
    for (i, f) in focal.iter().enumerate() {
        if let Some(&j) = at.get(f) {
            pairs.push((i, j));
        }
    }
    let mut next = 0;
    if nb.rest {
        let Vals::Lgl(k) = &res[0] else {
            return decline("a `within` condition that is not logical");
        };
        pairs.retain(|&(_, j)| k[pick(&res[0], j)] == 1);
        next = 1;
    }
    if pairs.is_empty() {
        return decline("nobody with a candidate");
    }
    // per rule: the value at each focal row (`None` = no candidate)
    let mut slot = vec![usize::MAX; n];
    for (p, &(i, _)) in pairs.iter().enumerate() {
        slot[i] = p;
    }
    let mut outs: Vec<Vals> = Vec::with_capacity(nb.fns.len());
    for (r, &f) in nb.fns.iter().enumerate() {
        let v = match f {
            3 => Vals::Int(Cow::Owned(vec![1; pairs.len()])),
            _ => {
                let x = &res[next];
                next += 1;
                match (f, x) {
                    (0 | 1, Vals::Lgl(a)) => Vals::Lgl(Cow::Owned(
                        pairs.iter().map(|&(_, j)| a[pick(x, j)]).collect(),
                    )),
                    (0 | 1, _) => return decline("any()/all() of a value that is not logical"),
                    (_, Vals::Dbl(a)) => Vals::Dbl(Cow::Owned(
                        pairs.iter().map(|&(_, j)| 0.0 + a[pick(x, j)]).collect(),
                    )),
                    (_, Vals::Int(a) | Vals::Lgl(a)) => Vals::Int(Cow::Owned(
                        pairs.iter().map(|&(_, j)| a[pick(x, j)]).collect(),
                    )),
                    _ => return decline("sum() of strings"),
                }
            }
        };
        let _ = r;
        outs.push(v);
    }
    let mut writes = Vec::with_capacity(outs.len() * sizes.len());
    for (r, v) in outs.iter().enumerate() {
        let t = gp.targets[r];
        let miss_zero = nb.counts[r];
        let mut start = 0;
        for (g, &sz) in sizes.iter().enumerate() {
            let rows_g = start..start + sz;
            start += sz;
            if sz == 0 {
                continue;
            }
            let col = match v {
                Vals::Lgl(a) => Vals::Lgl(Cow::Owned(
                    rows_g
                        .clone()
                        .map(|i| {
                            if slot[i] == usize::MAX {
                                NA_INT
                            } else {
                                a[slot[i]]
                            }
                        })
                        .collect(),
                )),
                Vals::Int(a) => Vals::Int(Cow::Owned(
                    rows_g
                        .clone()
                        .map(|i| match slot[i] {
                            usize::MAX if miss_zero && plan.nb_default.is_none() => 0,
                            usize::MAX => NA_INT,
                            p => a[p],
                        })
                        .collect(),
                )),
                Vals::Dbl(a) => Vals::Dbl(Cow::Owned(
                    rows_g
                        .clone()
                        .map(|i| {
                            if slot[i] == usize::MAX {
                                na_real
                            } else {
                                a[slot[i]]
                            }
                        })
                        .collect(),
                )),
                Vals::Str(_) => return Err(bad("a string neighbour value")),
            };
            let miss_g: Vec<bool> = rows_g.map(|i| slot[i] == usize::MAX).collect();
            let Some(col) = apply_nb_default(col, &miss_g, plan.nb_default)? else {
                return decline("a .default that cannot be applied natively");
            };
            writes.push((g, t, col, sz));
        }
    }
    Ok(Some(commit_nb_cols(st, gi, groups, writes)?))
}

/// `abm_neighbours(.where = )` natively ([directional_view()] then
/// [neighbour_aggregate()] over neighbourhoods of one): a wired cell's own id,
/// else a mover's `.cell`, looked up in the direction's table, the candidate
/// the agent with that id; each rule's argument evaluated over the (focal,
/// candidate) pairs, `own_<col>` from the focal agent; `NA` for an agent
/// without a neighbour there.
pub(super) fn exec_nbw(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let nb = plan.nbw.as_ref().ok_or_else(|| bad("no nbw"))?;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    match find_str(st, b"lattice")? {
        Some(li) if elt(st, li) == nb.lattice => {}
        _ => return decline("the lattice changed"),
    }
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let ng = len(groups);
    let mut sizes = Vec::with_capacity(ng);
    for k in 0..ng {
        match rows(elt(groups, k)) {
            Some(r) => sizes.push(r),
            None => return decline("a group without columns"),
        }
    }
    let n: usize = sizes.iter().sum();
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let id_name = names_of(elt(groups, 0))?
        .first()
        .copied()
        .ok_or_else(|| bad("no .id"))?;
    let (Some(Vals::Int(ids)), Some(Vals::Str(grp))) = (
        stacked_pad(groups, id_name, &sizes)?,
        stacked_col_named(groups, b".group", &sizes)?,
    ) else {
        return decline("ids or groups of another kind");
    };
    if bytes(id_name) != b".id" {
        return decline("a group whose first column is not .id");
    }
    let cell = stacked_col_named(groups, b".cell", &sizes)?;
    let cell: Option<Cow<[i32]>> = match cell {
        None => None,
        Some(Vals::Int(c)) => Some(c),
        Some(_) => return decline("a .cell that is not integer"),
    };
    let dir = store::numbers_of::<i32>(nb.dir, INTSXP)?.ok_or_else(|| bad("nbw dir"))?;
    let on = bytes(nb.on);
    let at = IdIndex::new(&ids);
    let mut pairs: Vec<(usize, usize)> = Vec::new();
    for i in 0..n {
        let wired = grp[i] as SEXP == nb.on || bytes(grp[i] as SEXP) == on;
        let fc = if wired {
            ids[i]
        } else {
            cell.as_ref().map_or(NA_INT, |c| c[i])
        };
        if fc == NA_INT || fc < 1 || fc as usize > dir.len() {
            if fc != NA_INT && (fc < 1 || fc as usize > dir.len()) {
                return decline("a cell outside the lattice");
            }
            continue;
        }
        let nc = dir[fc as usize - 1];
        if nc == NA_INT {
            continue;
        }
        if let Some(j) = at.get(nc) {
            pairs.push((i, j));
        }
    }
    let m = pairs.len();
    if m == 0 {
        return decline("nobody with a neighbour there");
    }
    // inputs over the pairs: a column from the candidate, `own_<col>` from the
    // focal agent; then globals and formula-environment values (one value each)
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
    for &c in &gp.cols {
        let b = bytes(c);
        let (name, own) = match b.strip_prefix(b"own_") {
            Some(rest) => (rest, true),
            None => (b, false),
        };
        let Some(v) = stacked_col_named(groups, name, &sizes)? else {
            return decline("a column of another kind");
        };
        let rows: Vec<usize> = pairs
            .iter()
            .map(|&(i, j)| if own { i } else { j })
            .collect();
        ins.push(tidyabm_core::expr::take(&v, &rows));
    }
    let mut xs = Vec::new();
    if !read_globals(st, &gp.globs, &mut xs)? {
        return decline("a global not found");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    if !read_scope(&svals, &gp.scope, &mut xs)? {
        return decline("a formula-environment value not found");
    }
    let Some(more) = inputs(&xs)? else {
        return decline("a global or scope value of an unsupported type");
    };
    if more.iter().any(|v| v.len() != 1) {
        return decline("a global or scope value of more than one element");
    }
    ins.extend(more);
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let res = match prog.compute(ins, m, m)? {
        Ok(r) => r,
        Err(d) => {
            expr::note_decline(&d);
            return Ok(None);
        }
    };
    // SAFETY: reading a static of R's (its NA_real_).
    let na_real = unsafe { rapi::R_NaReal };
    let at_ = |v: &Vals, p: usize| if v.len() == 1 { 0 } else { p };
    let mut next = 0;
    let mut outs: Vec<Vals> = Vec::with_capacity(nb.fns.len());
    for &f in &nb.fns {
        if f == 3 {
            outs.push(Vals::Int(Cow::Owned(vec![1; m])));
            continue;
        }
        let x = &res[next];
        next += 1;
        outs.push(match (f, x) {
            (0 | 1, Vals::Lgl(a)) => Vals::Lgl(Cow::Owned((0..m).map(|p| a[at_(x, p)]).collect())),
            (0 | 1, _) => return decline("any()/all() of a value that is not logical"),
            (_, Vals::Dbl(a)) => {
                Vals::Dbl(Cow::Owned((0..m).map(|p| 0.0 + a[at_(x, p)]).collect()))
            }
            (2, Vals::Int(a) | Vals::Lgl(a)) => {
                Vals::Int(Cow::Owned((0..m).map(|p| a[at_(x, p)]).collect()))
            }
            (_, Vals::Int(a) | Vals::Lgl(a)) => Vals::Dbl(Cow::Owned(
                (0..m)
                    .map(|p| {
                        let v = a[at_(x, p)];
                        if v == NA_INT {
                            na_real
                        } else {
                            f64::from(v)
                        }
                    })
                    .collect(),
            )),
            _ => return decline("sum()/mean() of strings"),
        });
    }
    let mut slot = vec![usize::MAX; n];
    for (p, &(i, _)) in pairs.iter().enumerate() {
        slot[i] = p;
    }
    let mut writes = Vec::with_capacity(outs.len() * sizes.len());
    for (r, v) in outs.iter().enumerate() {
        let t = gp.targets[r];
        let mut start = 0;
        for (g, &sz) in sizes.iter().enumerate() {
            let rows_g = start..start + sz;
            start += sz;
            if sz == 0 {
                continue;
            }
            let col = match v {
                Vals::Lgl(a) => Vals::Lgl(Cow::Owned(
                    rows_g
                        .clone()
                        .map(|i| {
                            if slot[i] == usize::MAX {
                                NA_INT
                            } else {
                                a[slot[i]]
                            }
                        })
                        .collect(),
                )),
                Vals::Int(a) => Vals::Int(Cow::Owned(
                    rows_g
                        .clone()
                        .map(|i| {
                            if slot[i] == usize::MAX {
                                NA_INT
                            } else {
                                a[slot[i]]
                            }
                        })
                        .collect(),
                )),
                Vals::Dbl(a) => Vals::Dbl(Cow::Owned(
                    rows_g
                        .clone()
                        .map(|i| {
                            if slot[i] == usize::MAX {
                                na_real
                            } else {
                                a[slot[i]]
                            }
                        })
                        .collect(),
                )),
                Vals::Str(_) => return Err(bad("a string neighbour value")),
            };
            let miss_g: Vec<bool> = rows_g.map(|i| slot[i] == usize::MAX).collect();
            let Some(col) = apply_nb_default(col, &miss_g, plan.nb_default)? else {
                return decline("a .default that cannot be applied natively");
            };
            writes.push((g, t, col, sz));
        }
    }
    Ok(Some(commit_nb_cols(st, gi, groups, writes)?))
}

/// One block of focal agents with its slice of the output and of `seen`.
struct EqBlk<'a> {
    start: usize,
    out: OutBlk<'a>,
    seen: &'a mut [bool],
}

enum OutBlk<'a> {
    Int(&'a mut [i32]),
    Dbl(&'a mut [f64]),
}

/// Worker threads: the R option `tidyABM.threads` (default: the cores, at most 8; `1`
/// turns threading off), read on the main thread.
fn thread_count() -> usize {
    // SAFETY: Rf_install and Rf_GetOption1 are called on R's main thread; they only
    // look up a symbol and an option.
    let v = unsafe { rapi::Rf_GetOption1(rapi::Rf_install(c"tidyABM.threads".as_ptr())) };
    let asked = match Sexp(v).into_typed() {
        savvy::TypedSexp::Integer(x) => x.iter().next().map(|&k| i64::from(k)),
        savvy::TypedSexp::Real(x) => x.iter().next().filter(|k| k.is_finite()).map(|&k| k as i64),
        _ => None,
    };
    match asked {
        Some(k) if k > i64::from(i32::MIN) => k.clamp(1, 64) as usize,
        _ => std::thread::available_parallelism()
            .map_or(1, |p| p.get())
            .min(8),
    }
}

/// Estimated pairs per step below which one thread is faster (a spawn costs
/// 10-20 us); `TIDYABM_THREAD_MIN_PAIRS` overrides it.
fn min_pairs() -> usize {
    std::env::var("TIDYABM_THREAD_MIN_PAIRS")
        .ok()
        .and_then(|v| v.trim().parse().ok())
        .unwrap_or(THREAD_MIN_PAIRS)
}

const THREAD_MIN_PAIRS: usize = 15_000;

/// `(threads, agents per block)` for a step of `n` focal agents and `est` pairs.
fn block_plan(n: usize, est: usize) -> (usize, usize) {
    let nth = thread_count();
    if nth <= 1 || n < 2 || est < min_pairs() {
        return (1, n.max(1));
    }
    (nth, n.div_ceil(nth * 8).max(16).min(n))
}

struct Slot<T>(std::cell::UnsafeCell<T>);
// SAFETY: each slot index `k` is claimed by at most one thread via atomic fetch_add.
unsafe impl<T: Send> Sync for Slot<T> {}

struct PoolState {
    gen: u64,
    active: usize,
    remaining: usize,
    run_one: fn(*const (), usize),
    ctx: *const (),
    nb: usize,
    next: *const std::sync::atomic::AtomicUsize,
    panic: Option<Box<dyn std::any::Any + Send>>,
}

// SAFETY: `PoolState` pointers (`ctx`, `next`) point into `run_blocks`'s stack frame,
// which blocks on `done_cv` until `remaining == 0` before returning.
unsafe impl Send for PoolState {}

struct WorkerPool {
    state: std::sync::Mutex<PoolState>,
    work_cv: std::sync::Condvar,
    done_cv: std::sync::Condvar,
    n_workers: std::sync::atomic::AtomicUsize,
}

fn noop_run(_: *const (), _: usize) {}

impl WorkerPool {
    fn new() -> Self {
        Self {
            state: std::sync::Mutex::new(PoolState {
                gen: 0,
                active: 0,
                remaining: 0,
                run_one: noop_run,
                ctx: std::ptr::null(),
                nb: 0,
                next: std::ptr::null(),
                panic: None,
            }),
            work_cv: std::sync::Condvar::new(),
            done_cv: std::sync::Condvar::new(),
            n_workers: std::sync::atomic::AtomicUsize::new(0),
        }
    }

    fn ensure_workers(pool: &std::sync::Arc<Self>, need: usize) {
        let cur = pool.n_workers.load(std::sync::atomic::Ordering::Relaxed);
        if cur >= need {
            return;
        }
        for wid in cur..need {
            let p = std::sync::Arc::clone(pool);
            std::thread::spawn(move || {
                let mut seen = 0u64;
                loop {
                    let (run_one, ctx, nb, next_ptr) = {
                        let mut st = p.state.lock().unwrap_or_else(|e| e.into_inner());
                        while st.gen == seen {
                            st = p.work_cv.wait(st).unwrap_or_else(|e| e.into_inner());
                        }
                        seen = st.gen;
                        if wid >= st.active {
                            continue;
                        }
                        (st.run_one, st.ctx, st.nb, st.next)
                    };
                    let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                        // SAFETY: `next_ptr` stays valid until `remaining` reaches 0 below.
                        let next = unsafe { &*next_ptr };
                        loop {
                            let k = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                            if k >= nb {
                                break;
                            }
                            run_one(ctx, k);
                        }
                    }));
                    let mut st = p.state.lock().unwrap_or_else(|e| e.into_inner());
                    if let Err(err) = res {
                        // SAFETY: `next_ptr` is still valid while `remaining > 0`.
                        unsafe { &*next_ptr }.store(nb, std::sync::atomic::Ordering::Relaxed);
                        if st.panic.is_none() {
                            st.panic = Some(err);
                        }
                    }
                    st.remaining -= 1;
                    if st.remaining == 0 {
                        p.done_cv.notify_one();
                    }
                }
            });
            pool.n_workers
                .store(wid + 1, std::sync::atomic::Ordering::Relaxed);
        }
    }
}

static WORKER_POOL: std::sync::Mutex<(u32, Option<std::sync::Arc<WorkerPool>>)> =
    std::sync::Mutex::new((0, None));

/// Runs `work` on every block, claimed one by one by `nth` threads (the caller's
/// included), reusing persistent worker threads across steps and ticks.
fn run_blocks<T: Send, F: Fn(&mut T) + Sync>(blocks: Vec<T>, nth: usize, work: F) {
    let nb = blocks.len();
    if nth <= 1 || nb <= 1 {
        blocks.into_iter().for_each(|mut b| work(&mut b));
        return;
    }
    let slots: Vec<Slot<T>> = blocks
        .into_iter()
        .map(|b| Slot(std::cell::UnsafeCell::new(b)))
        .collect();
    struct Ctx<'a, T, F> {
        slots: &'a [Slot<T>],
        work: &'a F,
    }
    fn run_one<T, F: Fn(&mut T)>(ctx: *const (), k: usize) {
        // SAFETY: `ctx` is `&Ctx<T, F>` alive until all workers finish, and `k` is unique.
        let c = unsafe { &*(ctx as *const Ctx<'_, T, F>) };
        // SAFETY: each `k` is claimed once via atomic `fetch_add`.
        let b = unsafe { &mut *c.slots[k].0.get() };
        (c.work)(b);
    }
    let ctx = Ctx {
        slots: &slots,
        work: &work,
    };
    let next = std::sync::atomic::AtomicUsize::new(0);
    let n_helpers = nth.min(nb) - 1;
    let pid = std::process::id();
    let pool = {
        let mut guard = WORKER_POOL.lock().unwrap_or_else(|e| e.into_inner());
        if guard.0 != pid || guard.1.is_none() {
            // After `fork()` (`mclapply`), pre-fork worker threads do not exist in the child.
            guard.0 = pid;
            guard.1 = Some(std::sync::Arc::new(WorkerPool::new()));
        }
        let p = std::sync::Arc::clone(guard.1.as_ref().expect("pool initialized"));
        WorkerPool::ensure_workers(&p, n_helpers);
        p
    };
    {
        let mut st = pool.state.lock().unwrap_or_else(|e| e.into_inner());
        st.run_one = run_one::<T, F>;
        st.ctx = (&ctx as *const Ctx<'_, T, F>).cast();
        st.nb = nb;
        st.next = &next;
        st.active = n_helpers;
        st.remaining = n_helpers;
        st.panic = None;
        st.gen = st.gen.wrapping_add(1);
        pool.work_cv.notify_all();
    }
    let main_res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| loop {
        let k = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        if k >= nb {
            break;
        }
        run_one::<T, F>((&ctx as *const Ctx<'_, T, F>).cast(), k);
    }));
    if main_res.is_err() {
        next.store(nb, std::sync::atomic::Ordering::Relaxed);
    }
    let worker_panic = {
        let mut st = pool.state.lock().unwrap_or_else(|e| e.into_inner());
        while st.remaining > 0 {
            st = pool.done_cv.wait(st).unwrap_or_else(|e| e.into_inner());
        }
        st.active = 0;
        st.ctx = std::ptr::null();
        st.next = std::ptr::null();
        st.panic.take()
    };
    if let Err(err) = main_res {
        std::panic::resume_unwind(err);
    }
    if let Some(err) = worker_panic {
        std::panic::resume_unwind(err);
    }
}

/// Everything the threaded symmetric-CSR evaluation reads: plain slices only.
struct CsrIn<'a> {
    cand: &'a [Option<Vals<'a>>],
    own: &'a [Option<Vals<'a>>],
    rest: &'a [Vals<'a>],
    fns: &'a [u8],
    narm: &'a [bool],
    need_dist: bool,
    offsets: &'a [usize],
    sorted_j: &'a [u32],
    sorted_d: &'a [f64],
    na_real: f64,
    nan: f64,
}

struct CsrBlk<'a> {
    start: usize,
    outs: Vec<&'a mut [f64]>,
    seen: &'a mut [bool],
}

/// Per-rule double columns (`None` for a bare `n()`) of the fast program evaluated over
/// the CSR in blocks of focal agents on `nth` threads, marking `seen`; `None` when the
/// program or a value type does not qualify (the caller then redoes the step serially).
fn csr_threaded(
    prog: &RxProgram,
    inp: &CsrIn,
    seen: &mut [bool],
    n: usize,
    nth: usize,
    bsz: usize,
) -> Option<Vec<Option<Vec<f64>>>> {
    let n_expr = inp.fns.iter().filter(|&&f| f != 0).count();
    prog.with_fast_prog(1, 1 + n_expr, |fp| {
        let fp = fp?;
        let mut cols: Vec<Option<Vec<f64>>> = inp
            .fns
            .iter()
            .map(|&f| (f != 0).then(|| vec![inp.na_real; n]))
            .collect();
        let mut its: Vec<_> = cols
            .iter_mut()
            .flatten()
            .map(|c| c.chunks_mut(bsz))
            .collect();
        let blocks: Vec<CsrBlk> = seen
            .chunks_mut(bsz)
            .enumerate()
            .map(|(b, sn)| CsrBlk {
                start: b * bsz,
                outs: its.iter_mut().filter_map(Iterator::next).collect(),
                seen: sn,
            })
            .collect();
        let bail = std::sync::atomic::AtomicBool::new(false);
        run_blocks(blocks, nth, |blk| {
            if !csr_block(fp, inp, blk) {
                bail.store(true, std::sync::atomic::Ordering::Relaxed);
            }
        });
        drop(its);
        (!bail.load(std::sync::atomic::Ordering::Relaxed)).then_some(cols)
    })
}

#[derive(Default)]
struct CsrBlkScratch {
    seg_agent: Vec<usize>,
    seg_end: Vec<usize>,
    bufs: Vec<Vec<f64>>,
    fast: tidyabm_core::expr::FastScratch,
    recycle: Vec<f64>,
}

thread_local! {
    static CSR_BLK_SCRATCH: std::cell::RefCell<CsrBlkScratch> =
        std::cell::RefCell::new(CsrBlkScratch::default());
}

/// One block of focal agents; `false` when the program cannot run on these inputs.
fn csr_block(fp: &tidyabm_core::expr::FastDblProg, inp: &CsrIn, blk: &mut CsrBlk) -> bool {
    use std::borrow::Cow;
    let a = blk.start;
    let b = a + blk.seen.len();
    let (s0, s1) = (inp.offsets[a], inp.offsets[b]);
    if s0 == s1 {
        return true;
    }
    let np = s1 - s0;
    let js = &inp.sorted_j[s0..s1];
    CSR_BLK_SCRATCH.with(|cell| {
        let mut sc = cell.borrow_mut();
        let CsrBlkScratch {
            seg_agent,
            seg_end,
            bufs,
            fast,
            recycle,
        } = &mut *sc;
        seg_agent.clear();
        seg_end.clear();
        for f in a..b {
            if inp.offsets[f] != inp.offsets[f + 1] {
                blk.seen[f - a] = true;
                seg_agent.push(f - a);
                seg_end.push(inp.offsets[f + 1] - s0);
            }
        }
        if bufs.len() < inp.cand.len() {
            bufs.resize_with(inp.cand.len(), Vec::new);
        }
        for ((buf, c), o) in bufs.iter_mut().zip(inp.cand).zip(inp.own) {
            buf.clear();
            match (c, o) {
                (Some(Vals::Dbl(v)), _) => {
                    if v.len() == 1 {
                        buf.resize(np, v[0]);
                    } else {
                        buf.extend(js.iter().map(|&j| v[j as usize]));
                    }
                }
                (None, Some(Vals::Dbl(v))) => {
                    buf.reserve(np);
                    for (&f, &e) in seg_agent.iter().zip(seg_end.iter()) {
                        buf.resize(e, v[if v.len() == 1 { 0 } else { a + f }]);
                    }
                }
                _ => {}
            }
        }
        let zero = [0.0];
        let mut ins: Vec<Vals> = Vec::with_capacity(inp.cand.len() + inp.rest.len());
        for ((buf, c), o) in bufs[..inp.cand.len()].iter().zip(inp.cand).zip(inp.own) {
            ins.push(match (c, o) {
                (Some(Vals::Dbl(_)), _) | (None, Some(Vals::Dbl(_))) => {
                    Vals::Dbl(Cow::Borrowed(&buf[..]))
                }
                (None, None) if inp.need_dist => Vals::Dbl(Cow::Borrowed(&inp.sorted_d[s0..s1])),
                // a column of another type: the program does not read it, or cannot run
                _ => Vals::Dbl(Cow::Borrowed(&zero[..])),
            });
        }
        ins.extend(inp.rest.iter().cloned());
        if !fp.can_run(&ins, np) {
            return false;
        }
        if fp.eval(&ins, inp.na_real, inp.nan, fast).is_err() {
            return false;
        }
        let mut k = 0;
        for (r, &f) in inp.fns.iter().enumerate() {
            if f == 0 {
                continue;
            }
            let Vals::Dbl(x) = fp.outputs()[k].as_vals(&ins, fast) else {
                return false;
            };
            let xs: &[f64] = if x.len() == 1 && np > 1 {
                recycle.clear();
                recycle.resize(np, x[0]);
                recycle
            } else {
                &x[..]
            };
            crate::reduce::seg_agg(xs, seg_agent, seg_end, blk.outs[k], inp.narm[r], f == 2);
            k += 1;
        }
        true
    })
}

/// The plain geometry of a cross step that the candidate scans read.
#[derive(Clone, Copy)]
struct Geo {
    strict: bool,
    tx: bool,
    ty: bool,
    w: f64,
    h: f64,
}

#[derive(Default)]
struct SymPairScratch {
    u_vec: Vec<u32>,
    v_vec: Vec<u32>,
    d_vec: Vec<f64>,
    deg: Vec<u32>,
    offsets: Vec<usize>,
    cur: Vec<usize>,
    tmp_j: Vec<u32>,
    tmp_d: Vec<f64>,
    sorted_j: Vec<u32>,
    sorted_d: Vec<f64>,
}

thread_local! {
    static SYM_SCRATCH: std::cell::RefCell<SymPairScratch> =
        std::cell::RefCell::new(SymPairScratch::default());
}

/// The cross-product `within` natively ([attribute_view()] then
/// [neighbour_aggregate()] or `summarise()`): for each focal agent, `within`
/// over every candidate (or exact integer grid CSR / torus-aware spatial cell
/// buckets when `.dist <= r` / `.dist < r`), then each rule over the candidates
/// kept.
pub(super) fn exec_cross(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let cp = plan.cross.as_ref().ok_or_else(|| bad("no cross"))?;
    let fns = &cp.fns;
    let narm = &cp.narm;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let ng = len(groups);
    let mut sizes = Vec::with_capacity(ng);
    for k in 0..ng {
        match rows(elt(groups, k)) {
            Some(r) => sizes.push(r),
            None => return decline("a group without columns"),
        }
    }
    let n: usize = sizes.iter().sum();
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    #[derive(Copy, Clone, PartialEq, Eq)]
    enum GeoVar {
        None,
        Dist,
        Dx,
        Dy,
    }
    // candidate columns, `own_<col>`, and `.dist` / `.dx` / `.dy` (both None)
    let mut cand: Vec<Option<Vals>> = Vec::with_capacity(gp.cols.len());
    let mut own: Vec<Option<Vals>> = Vec::with_capacity(gp.cols.len());
    let mut geo_vars: Vec<GeoVar> = Vec::with_capacity(gp.cols.len());
    for &c in &gp.cols {
        let b = bytes(c);
        if b == b".dist" || b == b".dx" || b == b".dy" {
            cand.push(None);
            own.push(None);
            geo_vars.push(match b {
                b".dx" => GeoVar::Dx,
                b".dy" => GeoVar::Dy,
                _ => GeoVar::Dist,
            });
            continue;
        }
        geo_vars.push(GeoVar::None);
        let (name, is_own) = match b.strip_prefix(b"own_") {
            Some(x) => (x, true),
            None => (b, false),
        };
        let Some(v) = stacked_col_named(groups, name, &sizes)? else {
            return decline("a column of another kind");
        };
        if is_own {
            own.push(Some(v));
            cand.push(None);
        } else {
            cand.push(Some(v));
            own.push(None);
        }
    }
    let raw_xy: Option<(Vals<'_>, Option<Vals<'_>>)> = if cp.has_dist {
        let Some(vx) = stacked_col_named(groups, b".x", &sizes)? else {
            return decline("no .x for .dist");
        };
        if matches!(vx, Vals::Str(_)) {
            return decline(".x not numeric for .dist");
        }
        let vy = if cp.dims.len() >= 2 {
            match stacked_col_named(groups, b".y", &sizes)? {
                Some(vy) => {
                    if matches!(vy, Vals::Str(_)) {
                        return decline(".y not numeric for .dist");
                    }
                    Some(vy)
                }
                None => None,
            }
        } else {
            None
        };
        Some((vx, vy))
    } else {
        None
    };
    let mut xs = Vec::new();
    if !read_globals(st, &gp.globs, &mut xs)? {
        return decline("a global not found");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    if !read_scope(&svals, &gp.scope, &mut xs)? {
        return decline("a formula-environment value not found");
    }
    let Some(rest) = inputs(&xs)? else {
        return decline("a global or scope value of an unsupported type");
    };
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let geo = Geo {
        strict: cp.dist_strict,
        tx: cp.torus.first().copied().unwrap_or(false),
        ty: cp.torus.get(1).copied().unwrap_or(false),
        w: cp.dims.first().copied().unwrap_or(0.0),
        h: cp.dims.get(1).copied().unwrap_or(0.0),
    };

    struct GridCsr {
        w: usize,
        h: usize,
        is_2d: bool,
        gx: Vec<u32>,
        gy: Vec<u32>,
        cell_start: Vec<u32>,
        cell_items: Vec<u32>,
        offsets: Vec<(isize, isize, f64)>,
        /// Per-`dy` contiguous `dx` half-width `(dy, dx_max)` for fast distance-free scanning.
        row_spans: Vec<(isize, isize)>,
    }
    struct Buckets {
        r: f64,
        nx_b: usize,
        ny_b: usize,
        is_2d: bool,
        all_finite: bool,
        fbx: Vec<Option<usize>>,
        fby: Vec<Option<usize>>,
        // the candidates per bucket, ascending: bucket k is cell_j[start[k]..start[k + 1]]
        start: Vec<usize>,
        cell_j: Vec<u32>,
        cell_x: Vec<f64>,
        cell_y: Vec<f64>,
    }
    enum SpatialIndex {
        None,
        Grid(GridCsr),
        Buckets(Buckets),
    }

    fn extract_grid_coords(v: &Vals, max_dim: usize) -> Option<Vec<u32>> {
        let max_i = i32::try_from(max_dim).ok()?;
        match v {
            Vals::Int(xs) => {
                let mut out = Vec::with_capacity(xs.len());
                for &x in xs.iter() {
                    if x == NA_INT || x < 1 || x > max_i {
                        return None;
                    }
                    out.push((x - 1) as u32);
                }
                Some(out)
            }
            Vals::Dbl(xs) => {
                let max_f = max_dim as f64;
                let mut out = Vec::with_capacity(xs.len());
                for &x in xs.iter() {
                    if !x.is_finite() || x < 1.0 || x > max_f || x.fract() != 0.0 {
                        return None;
                    }
                    out.push((x as usize - 1) as u32);
                }
                Some(out)
            }
            _ => None,
        }
    }

    let mut spatial = SpatialIndex::None;
    let mut cand_mask: Option<Vec<bool>> = None;
    let mut coord_xy: Option<(Vec<f64>, Option<Vec<f64>>)> = None;
    let mut neg_radius = false;
    if cp.dist_bucket && n > 64 && (!cp.dist_cand_rest || rest.iter().all(|v| v.len() == 1)) {
        if let Some((ref vx, ref vy)) = raw_xy {
            let rad_idx = 1 + fns.iter().filter(|&&f| f != 0).count();
            let mut rins: Vec<Vals> = Vec::with_capacity(cand.len() + rest.len());
            for _ in 0..cand.len() {
                rins.push(Vals::Dbl(Cow::Borrowed(&[0.0])));
            }
            rins.extend(rest.iter().cloned());
            if let Ok(rv) = prog.compute_one(rad_idx, &rins, 1)? {
                let rad_opt: Option<f64> = match &rv {
                    Vals::Dbl(v) if v.len() == 1 && v[0].is_finite() => Some(v[0]),
                    Vals::Int(v) if v.len() == 1 && v[0] != NA_INT => Some(f64::from(v[0])),
                    _ => None,
                };
                if let Some(r) = rad_opt {
                    if r < 0.0 {
                        neg_radius = true;
                    } else if !cp.dims.is_empty() {
                        let is_2d = cp.dims.len() >= 2 && vy.is_some();
                        cand_mask = if cp.dist_cand_rest {
                            let mut cins: Vec<Vals> = Vec::with_capacity(cand.len() + rest.len());
                            for c in &cand {
                                cins.push(match c {
                                    Some(v) => match v {
                                        Vals::Lgl(x) => Vals::Lgl(Cow::Borrowed(&x[..])),
                                        Vals::Int(x) => Vals::Int(Cow::Borrowed(&x[..])),
                                        Vals::Dbl(x) => Vals::Dbl(Cow::Borrowed(&x[..])),
                                        Vals::Str(x) => Vals::Str(Cow::Borrowed(&x[..])),
                                    },
                                    None => Vals::Dbl(Cow::Borrowed(&[0.0])),
                                });
                            }
                            cins.extend(rest.iter().cloned());
                            let cr = match prog.compute_one(rad_idx + 1, &cins, n)? {
                                Ok(v) => v,
                                Err(d) => {
                                    expr::note_decline(&d);
                                    return Ok(None);
                                }
                            };
                            match &cr {
                                Vals::Lgl(x) if x.len() == n => {
                                    Some(x.iter().map(|&v| v == 1).collect())
                                }
                                Vals::Lgl(x) if x.len() == 1 => Some(vec![x[0] == 1; n]),
                                _ => {
                                    return decline("a within that is not a condition (R's error)");
                                }
                            }
                        } else {
                            None
                        };

                        // 1. Exact integer grid CSR indexing (shift == 1.0 discrete grids/lines)
                        let mut grid_done = false;
                        if cp.shift == 1.0
                            && cp.dims[0] >= 1.0
                            && cp.dims[0].fract() == 0.0
                            && cp.dims[0] <= 2_000_000.0
                            && (!is_2d
                                || (cp.dims[1] >= 1.0
                                    && cp.dims[1].fract() == 0.0
                                    && cp.dims[1] <= 2_000_000.0))
                        {
                            let w = cp.dims[0] as usize;
                            let h = if is_2d { cp.dims[1] as usize } else { 1 };
                            if let Some(ncell) = w.checked_mul(h) {
                                let ri_f = r.floor();
                                let tx = cp.torus.first().copied().unwrap_or(false);
                                let ty = cp.torus.get(1).copied().unwrap_or(false);
                                let span_f = 2.0 * ri_f + 1.0;
                                let stencil_ok = ncell <= 2_000_000
                                    && (if tx {
                                        span_f < w as f64
                                    } else {
                                        ri_f <= w as f64
                                    })
                                    && (!is_2d
                                        || if ty {
                                            span_f < h as f64
                                        } else {
                                            ri_f <= h as f64
                                        })
                                    && (span_f * if is_2d { span_f } else { 1.0 })
                                        <= (4 * n).max(256) as f64;
                                if stencil_ok {
                                    if let Some(gx) = extract_grid_coords(vx, w) {
                                        let gy_opt = if is_2d {
                                            vy.as_ref().and_then(|y| extract_grid_coords(y, h))
                                        } else {
                                            Some(Vec::new())
                                        };
                                        if let Some(gy) = gy_opt {
                                            let ri = ri_f as isize;
                                            let mut offsets = if is_2d {
                                                Vec::with_capacity(
                                                    ((2 * ri + 1) * (2 * ri + 1)) as usize,
                                                )
                                            } else {
                                                Vec::with_capacity((2 * ri + 1) as usize)
                                            };
                                            let mut row_spans = Vec::with_capacity(if is_2d {
                                                (2 * ri + 1) as usize
                                            } else {
                                                1
                                            });
                                            if is_2d {
                                                for dy in -ri..=ri {
                                                    let dyf = dy.abs() as f64;
                                                    let dy2 = dyf * dyf;
                                                    let mut dx_max = -1isize;
                                                    for dx in -ri..=ri {
                                                        let dxf = dx.abs() as f64;
                                                        let d = (dxf * dxf + dy2).sqrt();
                                                        let hit = if cp.dist_strict {
                                                            d < r
                                                        } else {
                                                            d <= r
                                                        };
                                                        if hit {
                                                            offsets.push((dx, dy, d));
                                                            if dx > dx_max {
                                                                dx_max = dx;
                                                            }
                                                        }
                                                    }
                                                    if dx_max >= 0 {
                                                        row_spans.push((dy, dx_max));
                                                    }
                                                }
                                            } else {
                                                let mut dx_max = -1isize;
                                                for dx in -ri..=ri {
                                                    let d = dx.abs() as f64;
                                                    let hit =
                                                        if cp.dist_strict { d < r } else { d <= r };
                                                    if hit {
                                                        offsets.push((dx, 0, d));
                                                        if dx > dx_max {
                                                            dx_max = dx;
                                                        }
                                                    }
                                                }
                                                if dx_max >= 0 {
                                                    row_spans.push((0, dx_max));
                                                }
                                            }
                                            if offsets.is_empty() {
                                                return decline("nobody has a neighbour");
                                            }
                                            let mut cell_start = vec![0u32; ncell + 1];
                                            for j in 0..n {
                                                if cand_mask.as_ref().is_some_and(|m| !m[j]) {
                                                    continue;
                                                }
                                                let c = gx[j] as usize
                                                    + if is_2d { gy[j] as usize * w } else { 0 };
                                                cell_start[c + 1] += 1;
                                            }
                                            for c in 0..ncell {
                                                cell_start[c + 1] += cell_start[c];
                                            }
                                            let mut fill = cell_start.clone();
                                            let mut cell_items =
                                                vec![0u32; cell_start[ncell] as usize];
                                            for j in 0..n {
                                                if cand_mask.as_ref().is_some_and(|m| !m[j]) {
                                                    continue;
                                                }
                                                let c = gx[j] as usize
                                                    + if is_2d { gy[j] as usize * w } else { 0 };
                                                let pos = fill[c] as usize;
                                                cell_items[pos] = j as u32;
                                                fill[c] = (pos + 1) as u32;
                                            }
                                            spatial = SpatialIndex::Grid(GridCsr {
                                                w,
                                                h,
                                                is_2d,
                                                gx,
                                                gy,
                                                cell_start,
                                                cell_items,
                                                offsets,
                                                row_spans,
                                            });
                                            grid_done = true;
                                        }
                                    }
                                }
                            }
                        }

                        // 2. General spatial cell buckets
                        if !grid_done {
                            let cell_w = r.max(1e-9);
                            let nx_f = (cp.dims[0] / cell_w).floor();
                            let ny_f = if is_2d {
                                (cp.dims[1] / cell_w).floor()
                            } else {
                                1.0
                            };
                            if nx_f >= 3.0 && (!is_2d || ny_f >= 3.0) {
                                let cx = vals_as_f64(vx, na_real).ok_or_else(|| bad("bucket x"))?;
                                let cy = match vy {
                                    Some(y) => Some(
                                        vals_as_f64(y, na_real).ok_or_else(|| bad("bucket y"))?,
                                    ),
                                    None => None,
                                };
                                let nx_b = nx_f.min(256.0) as usize;
                                let ny_b = if is_2d { ny_f.min(256.0) as usize } else { 1 };
                                let bx_w = cp.dims[0] / nx_b as f64;
                                let by_w = if is_2d { cp.dims[1] / ny_b as f64 } else { 1.0 };
                                let b1d = |v: f64, w: f64, nb: usize| -> Option<usize> {
                                    if v.is_nan() {
                                        None
                                    } else {
                                        let b = ((v - cp.shift) / w).floor();
                                        Some((b.clamp(0.0, (nb - 1) as f64)) as usize)
                                    }
                                };
                                let fbx: Vec<Option<usize>> =
                                    cx.iter().map(|&v| b1d(v, bx_w, nx_b)).collect();
                                let fby: Vec<Option<usize>> = if is_2d {
                                    let cy_v = cy.as_ref().ok_or_else(|| bad("bucket y"))?;
                                    cy_v.iter().map(|&v| b1d(v, by_w, ny_b)).collect()
                                } else {
                                    Vec::new()
                                };
                                let bucket_of: Vec<Option<usize>> = (0..n)
                                    .map(|j| {
                                        if cand_mask.as_ref().is_some_and(|m| !m[j]) {
                                            return None;
                                        }
                                        let bx = fbx[j]?;
                                        if is_2d {
                                            fby[j].map(|by| bx + by * nx_b)
                                        } else {
                                            Some(bx)
                                        }
                                    })
                                    .collect();
                                let mut start = vec![0usize; nx_b * ny_b + 1];
                                for k in bucket_of.iter().flatten() {
                                    start[k + 1] += 1;
                                }
                                for k in 0..nx_b * ny_b {
                                    start[k + 1] += start[k];
                                }
                                let total_items = start[nx_b * ny_b];
                                let mut fill = start.clone();
                                let mut cell_j = vec![0u32; total_items];
                                let mut cell_x = vec![0.0f64; total_items];
                                let mut cell_y = if is_2d {
                                    vec![0.0f64; total_items]
                                } else {
                                    Vec::new()
                                };
                                for (j, k) in bucket_of.iter().enumerate() {
                                    if let Some(k) = *k {
                                        let pos = fill[k];
                                        cell_j[pos] = j as u32;
                                        cell_x[pos] = cx[j];
                                        if let Some(ref cy_v) = cy {
                                            cell_y[pos] = cy_v[j];
                                        }
                                        fill[k] = pos + 1;
                                    }
                                }
                                let all_finite = cx.iter().all(|v| v.is_finite())
                                    && cy
                                        .as_ref()
                                        .map_or(true, |y| y.iter().all(|v| v.is_finite()));
                                coord_xy = Some((cx, cy));
                                spatial = SpatialIndex::Buckets(Buckets {
                                    r,
                                    nx_b,
                                    ny_b,
                                    is_2d,
                                    all_finite,
                                    fbx,
                                    fby,
                                    start,
                                    cell_j,
                                    cell_x,
                                    cell_y,
                                });
                            }
                        }
                    }
                }
            }
        }
    }
    if neg_radius {
        return decline("nobody has a neighbour");
    }
    let has_cand_mask = cand_mask.is_some();
    let ensure_coord_xy = |cxy: &mut Option<(Vec<f64>, Option<Vec<f64>>)>| -> savvy::Result<()> {
        if cxy.is_none() {
            if let Some((ref vx, ref vy)) = raw_xy {
                let cx = vals_as_f64(vx, na_real).ok_or_else(|| bad("coord x"))?;
                let cy = match vy {
                    Some(y) => Some(vals_as_f64(y, na_real).ok_or_else(|| bad("coord y"))?),
                    None => None,
                };
                *cxy = Some((cx, cy));
            }
        }
        Ok(())
    };
    let excl_ids: Option<Vec<i32>> = if cp.dist_excl_self {
        if ids_are_rows(groups)?.is_some() {
            None
        } else {
            let Some(Vals::Int(v)) = stacked_col_named(groups, b".id", &sizes)? else {
                return decline(".id not integer");
            };
            Some(v.into_owned())
        }
    } else {
        None
    };
    // (a fn, not a closure, so it inlines into the candidate loops)
    #[inline(always)]
    fn self_excl(on: bool, ids: Option<&[i32]>, i: usize, j: usize) -> bool {
        on && match ids {
            None => j == i,
            Some(ids) => ids[j] == NA_INT || ids[i] == NA_INT || ids[j] == ids[i],
        }
    }
    #[inline(always)]
    #[allow(clippy::too_many_arguments)]
    fn visit_spatial_i<F: FnMut(usize, f64)>(
        spatial: &SpatialIndex,
        coord_xy: Option<&(Vec<f64>, Option<Vec<f64>>)>,
        geo: &Geo,
        need_d: bool,
        i: usize,
        excl_on: bool,
        excl_ref: Option<&[i32]>,
        mut on_hit: F,
    ) {
        match spatial {
            SpatialIndex::None => {}
            SpatialIndex::Grid(g) => {
                let tx = geo.tx;
                let ty = geo.ty;
                let fx = g.gx[i] as isize;
                let fy = if g.is_2d { g.gy[i] as isize } else { 0 };
                let w_i = g.w as isize;
                let h_i = g.h as isize;
                if !need_d {
                    for &(dy, dx_max) in &g.row_spans {
                        let uy = if g.is_2d {
                            let vy = fy + dy;
                            if ty {
                                vy.rem_euclid(h_i) as usize
                            } else if vy >= 0 && vy < h_i {
                                vy as usize
                            } else {
                                continue;
                            }
                        } else {
                            0
                        };
                        let base = uy * g.w;
                        let x_lo = fx - dx_max;
                        let x_hi = fx + dx_max;
                        if !tx || (x_lo >= 0 && x_hi < w_i) {
                            let ux_lo = x_lo.max(0) as usize;
                            let ux_hi = x_hi.min(w_i - 1) as usize;
                            if ux_lo <= ux_hi {
                                let s = g.cell_start[base + ux_lo] as usize;
                                let e = g.cell_start[base + ux_hi + 1] as usize;
                                for &ju in &g.cell_items[s..e] {
                                    let j = ju as usize;
                                    if !self_excl(excl_on, excl_ref, i, j) {
                                        on_hit(j, 0.0);
                                    }
                                }
                            }
                        } else if x_lo < 0 {
                            let s1 = g.cell_start[base] as usize;
                            let e1 = g.cell_start[base + x_hi as usize + 1] as usize;
                            for &ju in &g.cell_items[s1..e1] {
                                let j = ju as usize;
                                if !self_excl(excl_on, excl_ref, i, j) {
                                    on_hit(j, 0.0);
                                }
                            }
                            let s2 = g.cell_start[base + (x_lo + w_i) as usize] as usize;
                            let e2 = g.cell_start[base + g.w] as usize;
                            for &ju in &g.cell_items[s2..e2] {
                                let j = ju as usize;
                                if !self_excl(excl_on, excl_ref, i, j) {
                                    on_hit(j, 0.0);
                                }
                            }
                        } else {
                            let s1 = g.cell_start[base + x_lo as usize] as usize;
                            let e1 = g.cell_start[base + g.w] as usize;
                            for &ju in &g.cell_items[s1..e1] {
                                let j = ju as usize;
                                if !self_excl(excl_on, excl_ref, i, j) {
                                    on_hit(j, 0.0);
                                }
                            }
                            let s2 = g.cell_start[base] as usize;
                            let e2 = g.cell_start[base + (x_hi - w_i) as usize + 1] as usize;
                            for &ju in &g.cell_items[s2..e2] {
                                let j = ju as usize;
                                if !self_excl(excl_on, excl_ref, i, j) {
                                    on_hit(j, 0.0);
                                }
                            }
                        }
                    }
                } else {
                    for &(dx, dy, d) in &g.offsets {
                        let vx = fx + dx;
                        let ux = if tx {
                            vx.rem_euclid(w_i) as usize
                        } else if vx >= 0 && vx < w_i {
                            vx as usize
                        } else {
                            continue;
                        };
                        let uy = if g.is_2d {
                            let vy = fy + dy;
                            if ty {
                                vy.rem_euclid(h_i) as usize
                            } else if vy >= 0 && vy < h_i {
                                vy as usize
                            } else {
                                continue;
                            }
                        } else {
                            0
                        };
                        let c = ux + uy * g.w;
                        let s = g.cell_start[c] as usize;
                        let e = g.cell_start[c + 1] as usize;
                        for &ju in &g.cell_items[s..e] {
                            let j = ju as usize;
                            if self_excl(excl_on, excl_ref, i, j) {
                                continue;
                            }
                            on_hit(j, d);
                        }
                    }
                }
            }
            SpatialIndex::Buckets(b) => {
                let Some((cx, cy)) = coord_xy else { return };
                let valid = b.fbx[i].is_some() && (!b.is_2d || b.fby[i].is_some());
                if !valid {
                    return;
                }
                let bx0 = b.fbx[i].unwrap_or(0) as isize;
                let nx_b = b.nx_b as isize;
                let tx = geo.tx;
                let mut bxs = [0usize; 3];
                let mut nbx = 0;
                for d in -1..=1 {
                    let v = bx0 + d;
                    let u = if tx {
                        Some(v.rem_euclid(nx_b) as usize)
                    } else if v >= 0 && v < nx_b {
                        Some(v as usize)
                    } else {
                        None
                    };
                    if let Some(u) = u {
                        bxs[nbx] = u;
                        nbx += 1;
                    }
                }
                let fx = cx[i];
                let r = b.r;
                let r2 = r * r;
                let r2_hi = r2 * (1.0 + 1e-13);
                let r2_lo = r2 * (1.0 - 1e-13);
                if b.is_2d {
                    let cy = cy.as_deref().expect("2d bucket y");
                    let fy = cy[i];
                    let by0 = b.fby[i].unwrap_or(0) as isize;
                    let ny_b = b.ny_b as isize;
                    let ty = geo.ty;
                    let w_dim = geo.w;
                    let h_dim = geo.h;
                    for dy in -1..=1 {
                        let vy = by0 + dy;
                        let uy = if ty {
                            Some(vy.rem_euclid(ny_b) as usize)
                        } else if vy >= 0 && vy < ny_b {
                            Some(vy as usize)
                        } else {
                            None
                        };
                        let Some(uy) = uy else { continue };
                        for &ux in &bxs[..nbx] {
                            let c = ux + uy * b.nx_b;
                            let (s, e) = (b.start[c], b.start[c + 1]);
                            for p in s..e {
                                let j = b.cell_j[p] as usize;
                                if self_excl(excl_on, excl_ref, i, j) {
                                    continue;
                                }
                                let mut dx = (b.cell_x[p] - fx).abs();
                                if tx && !dx.is_nan() {
                                    dx = dx.min(w_dim - dx);
                                }
                                let mut dyv = (b.cell_y[p] - fy).abs();
                                if ty && !dyv.is_nan() {
                                    dyv = dyv.min(h_dim - dyv);
                                }
                                let d2 = dx * dx + dyv * dyv;
                                if d2 > r2_hi {
                                    continue;
                                }
                                if d2 < r2_lo && !need_d {
                                    on_hit(j, 0.0);
                                } else {
                                    let d = d2.sqrt();
                                    let hit =
                                        !d.is_nan() && if geo.strict { d < r } else { d <= r };
                                    if hit {
                                        on_hit(j, d);
                                    }
                                }
                            }
                        }
                    }
                } else {
                    let w_dim = geo.w;
                    for &ux in &bxs[..nbx] {
                        let (s, e) = (b.start[ux], b.start[ux + 1]);
                        for p in s..e {
                            let j = b.cell_j[p] as usize;
                            if self_excl(excl_on, excl_ref, i, j) {
                                continue;
                            }
                            let mut dx = (b.cell_x[p] - fx).abs();
                            if tx && !dx.is_nan() {
                                dx = dx.min(w_dim - dx);
                            }
                            let hit = !dx.is_nan() && if geo.strict { dx < r } else { dx <= r };
                            if hit {
                                on_hit(j, dx);
                            }
                        }
                    }
                }
            }
        }
    }

    let excl_on = cp.dist_excl_self;
    let excl_ref = excl_ids.as_deref();
    let nr = fns.len();
    let empty_nan_dbl = crate::reduce::mean(&[]);
    let empty_nan_int = crate::reduce::mean_int(&[]);
    enum OutCol {
        Int(Vec<i32>),
        Lgl(Vec<i32>),
        Dbl(Vec<f64>),
    }
    impl OutCol {
        fn into_vals(self) -> Vals<'static> {
            match self {
                OutCol::Int(v) => Vals::Int(Cow::Owned(v)),
                OutCol::Lgl(v) => Vals::Lgl(Cow::Owned(v)),
                OutCol::Dbl(v) => Vals::Dbl(Cow::Owned(v)),
            }
        }
    }
    enum GridRule<'a> {
        Count,
        SumInt { col: &'a [i32], narm: bool },
        MeanInt { col: &'a [i32], narm: bool },
        AnyLgl { col: &'a [i32], narm: bool },
        AllLgl { col: &'a [i32], narm: bool },
    }
    #[inline]
    fn grid_prefix_worth(g: &GridCsr, n: usize) -> bool {
        let ncell = g.w * g.h;
        let est_visits = n.saturating_mul(g.offsets.len())
            + ((n as u128 * g.offsets.len() as u128 * g.cell_items.len() as u128) / ncell as u128)
                as usize;
        ncell <= est_visits / 2
    }
    #[inline(always)]
    fn for_grid_row_spans(
        g: &GridCsr,
        geo: &Geo,
        fx: isize,
        fy: isize,
        mut f: impl FnMut(usize, usize, usize),
    ) {
        let w_i = g.w as isize;
        let h_i = g.h as isize;
        let stride = g.w + 1;
        for &(dy, dx_max) in &g.row_spans {
            let uy = if g.is_2d {
                let vy = fy + dy;
                if geo.ty {
                    vy.rem_euclid(h_i) as usize
                } else if vy >= 0 && vy < h_i {
                    vy as usize
                } else {
                    continue;
                }
            } else {
                0
            };
            let base = uy * stride;
            let x_lo = fx - dx_max;
            let x_hi = fx + dx_max;
            if !geo.tx || (x_lo >= 0 && x_hi < w_i) {
                let ux_lo = x_lo.max(0) as usize;
                let ux_hi = x_hi.min(w_i - 1) as usize;
                if ux_lo <= ux_hi {
                    f(base, ux_lo, ux_hi + 1);
                }
            } else if x_lo < 0 {
                f(base, 0, x_hi as usize + 1);
                f(base, (x_lo + w_i) as usize, g.w);
            } else {
                f(base, x_lo as usize, g.w);
                f(base, 0, (x_hi - w_i) as usize + 1);
            }
        }
    }
    type GridPrefixOut = (Vec<Vals<'static>>, Vec<bool>);

    #[allow(clippy::too_many_arguments)]
    fn grid_prefix_agg(
        g: &GridCsr,
        geo: &Geo,
        n: usize,
        excl_on: bool,
        cand_mask: Option<&[bool]>,
        rules: &[GridRule<'_>],
        na_real: f64,
        empty_nan_int: f64,
    ) -> Result<Option<GridPrefixOut>, &'static str> {
        let nr = rules.len();
        let stride = g.w + 1;
        let plen = g.h * stride;
        let mut pref_total = vec![0u32; plen];
        for uy in 0..g.h {
            let cbase = uy * g.w;
            let pbase = uy * stride;
            let mut acc = 0u32;
            for ux in 0..g.w {
                let c = cbase + ux;
                acc += g.cell_start[c + 1] - g.cell_start[c];
                pref_total[pbase + ux + 1] = acc;
            }
        }
        struct RulePref {
            sum: Vec<i64>,
            na: Option<Vec<u32>>,
        }
        let mut rule_prefs: Vec<Option<RulePref>> = Vec::with_capacity(nr);
        let mut outs: Vec<OutCol> = Vec::with_capacity(nr);
        for rule in rules {
            match *rule {
                GridRule::Count => {
                    rule_prefs.push(None);
                    outs.push(OutCol::Int(vec![0i32; n]));
                }
                GridRule::SumInt { col, .. } | GridRule::MeanInt { col, .. } => {
                    let has_na = col.contains(&NA_INT);
                    let mut pref_sum = vec![0i64; plen];
                    let mut pref_na = has_na.then(|| vec![0u32; plen]);
                    for uy in 0..g.h {
                        let cbase = uy * g.w;
                        let pbase = uy * stride;
                        let mut s_acc = 0i64;
                        let mut na_acc = 0u32;
                        for ux in 0..g.w {
                            let c = cbase + ux;
                            let s = g.cell_start[c] as usize;
                            let e = g.cell_start[c + 1] as usize;
                            for &ju in &g.cell_items[s..e] {
                                let v = col[ju as usize];
                                if v == NA_INT {
                                    na_acc += 1;
                                } else {
                                    s_acc += i64::from(v);
                                }
                            }
                            pref_sum[pbase + ux + 1] = s_acc;
                            if let Some(ref mut na_p) = pref_na {
                                na_p[pbase + ux + 1] = na_acc;
                            }
                        }
                    }
                    rule_prefs.push(Some(RulePref {
                        sum: pref_sum,
                        na: pref_na,
                    }));
                    outs.push(if matches!(*rule, GridRule::SumInt { .. }) {
                        OutCol::Int(vec![NA_INT; n])
                    } else {
                        OutCol::Dbl(vec![na_real; n])
                    });
                }
                GridRule::AnyLgl { col, .. } | GridRule::AllLgl { col, .. } => {
                    let want = if matches!(*rule, GridRule::AnyLgl { .. }) {
                        1
                    } else {
                        0
                    };
                    let has_na = col.contains(&NA_INT);
                    let mut pref_sum = vec![0i64; plen];
                    let mut pref_na = has_na.then(|| vec![0u32; plen]);
                    for uy in 0..g.h {
                        let cbase = uy * g.w;
                        let pbase = uy * stride;
                        let mut h_acc = 0i64;
                        let mut na_acc = 0u32;
                        for ux in 0..g.w {
                            let c = cbase + ux;
                            let s = g.cell_start[c] as usize;
                            let e = g.cell_start[c + 1] as usize;
                            for &ju in &g.cell_items[s..e] {
                                let v = col[ju as usize];
                                if v == want {
                                    h_acc += 1;
                                } else if v == NA_INT {
                                    na_acc += 1;
                                }
                            }
                            pref_sum[pbase + ux + 1] = h_acc;
                            if let Some(ref mut na_p) = pref_na {
                                na_p[pbase + ux + 1] = na_acc;
                            }
                        }
                    }
                    rule_prefs.push(Some(RulePref {
                        sum: pref_sum,
                        na: pref_na,
                    }));
                    outs.push(OutCol::Lgl(vec![NA_INT; n]));
                }
            }
        }
        let self_in_stencil = g.row_spans.iter().any(|&(dy, _)| dy == 0);
        let mut seen = vec![false; n];
        let mut any_rows = false;
        let mut rule_sums = vec![0i64; nr];
        let mut rule_nas = vec![0u32; nr];
        for i in 0..n {
            let fx = g.gx[i] as isize;
            let fy = if g.is_2d { g.gy[i] as isize } else { 0 };
            let mut total_cnt: u32 = 0;
            rule_sums.fill(0);
            rule_nas.fill(0);
            for_grid_row_spans(g, geo, fx, fy, |base, lo, hi| {
                total_cnt += pref_total[base + hi] - pref_total[base + lo];
                for (r, rp) in rule_prefs.iter().enumerate() {
                    if let Some(rp) = rp {
                        rule_sums[r] += rp.sum[base + hi] - rp.sum[base + lo];
                        if let Some(ref na_p) = rp.na {
                            rule_nas[r] += na_p[base + hi] - na_p[base + lo];
                        }
                    }
                }
            });
            let self_present = excl_on && self_in_stencil && cand_mask.map_or(true, |m| m[i]);
            if self_present {
                total_cnt -= 1;
            }
            if total_cnt == 0 {
                continue;
            }
            seen[i] = true;
            any_rows = true;
            for (r, rule) in rules.iter().enumerate() {
                match *rule {
                    GridRule::Count => {
                        if let OutCol::Int(ref mut v) = outs[r] {
                            v[i] = total_cnt as i32;
                        }
                    }
                    GridRule::SumInt { col, narm } => {
                        let mut s = rule_sums[r];
                        let mut na_c = rule_nas[r];
                        if self_present {
                            let e = col[i];
                            if e == NA_INT {
                                na_c -= 1;
                            } else {
                                s -= i64::from(e);
                            }
                        }
                        let val = if !narm && na_c > 0 {
                            NA_INT
                        } else {
                            if s.abs() > i64::from(i32::MAX) {
                                return Err("an integer sum outside the range");
                            }
                            s as i32
                        };
                        if let OutCol::Int(ref mut v) = outs[r] {
                            v[i] = val;
                        }
                    }
                    GridRule::MeanInt { col, narm } => {
                        let mut s = rule_sums[r];
                        let mut na_c = rule_nas[r];
                        if self_present {
                            let e = col[i];
                            if e == NA_INT {
                                na_c -= 1;
                            } else {
                                s -= i64::from(e);
                            }
                        }
                        let cnt = total_cnt - na_c;
                        let val = if !narm && na_c > 0 {
                            na_real
                        } else if cnt == 0 {
                            empty_nan_int
                        } else {
                            s as f64 / f64::from(cnt)
                        };
                        if let OutCol::Dbl(ref mut v) = outs[r] {
                            v[i] = val;
                        }
                    }
                    GridRule::AnyLgl { col, narm } | GridRule::AllLgl { col, narm } => {
                        let is_any = matches!(*rule, GridRule::AnyLgl { .. });
                        let want = if is_any { 1 } else { 0 };
                        let mut hits = rule_sums[r];
                        let mut na_c = rule_nas[r];
                        if self_present {
                            let e = col[i];
                            if e == want {
                                hits -= 1;
                            } else if e == NA_INT {
                                na_c -= 1;
                            }
                        }
                        let hit = hits > 0;
                        let o = if is_any { hit } else { !hit };
                        let val = if !narm && !hit && na_c > 0 {
                            NA_INT
                        } else {
                            i32::from(o)
                        };
                        if let OutCol::Lgl(ref mut v) = outs[r] {
                            v[i] = val;
                        }
                    }
                }
            }
        }
        if !any_rows {
            return Ok(None);
        }
        Ok(Some((
            outs.into_iter().map(OutCol::into_vals).collect(),
            seen,
        )))
    }

    let has_dx_dy = geo_vars
        .iter()
        .any(|&g| matches!(g, GeoVar::Dx | GeoVar::Dy));
    #[inline]
    fn space_disp_pair(a: f64, b: f64, dim: f64, is_torus: bool) -> f64 {
        let mut d = a - b;
        if is_torus {
            let half = 0.5 * dim;
            if d > half {
                d -= dim;
            } else if d < -half {
                d += dim;
            }
        }
        d
    }
    let build_at = |i: usize,
                    rows: Option<&[usize]>,
                    dists: Option<&[f64]>,
                    cxy: &Option<(Vec<f64>, Option<Vec<f64>>)>|
     -> Vec<Vals> {
        let mut ins = Vec::with_capacity(cand.len() + rest.len());
        for (col_k, (c, o)) in cand.iter().zip(&own).enumerate() {
            ins.push(match (c, o) {
                (Some(v), _) => match rows {
                    None => match v {
                        Vals::Lgl(x) => Vals::Lgl(Cow::Borrowed(&x[..])),
                        Vals::Int(x) => Vals::Int(Cow::Borrowed(&x[..])),
                        Vals::Dbl(x) => Vals::Dbl(Cow::Borrowed(&x[..])),
                        Vals::Str(x) => Vals::Str(Cow::Borrowed(&x[..])),
                    },
                    Some(r) => tidyabm_core::expr::take(v, r),
                },
                (None, Some(v)) => tidyabm_core::expr::take(v, &[i]),
                (None, None) => match geo_vars[col_k] {
                    GeoVar::Dx => {
                        let (cx, _) = cxy.as_ref().expect("has_dx");
                        let fx = cx[i];
                        let dv: Vec<f64> = match rows {
                            None => (0..n)
                                .map(|j| space_disp_pair(cx[j], fx, geo.w, geo.tx))
                                .collect(),
                            Some(rs) => rs
                                .iter()
                                .map(|&j| space_disp_pair(cx[j], fx, geo.w, geo.tx))
                                .collect(),
                        };
                        Vals::Dbl(Cow::Owned(dv))
                    }
                    GeoVar::Dy => {
                        let (_, cy) = cxy.as_ref().expect("has_dy");
                        let cy = cy.as_ref().expect("has_dy_y");
                        let fy = cy[i];
                        let dv: Vec<f64> = match rows {
                            None => (0..n)
                                .map(|j| space_disp_pair(cy[j], fy, geo.h, geo.ty))
                                .collect(),
                            Some(rs) => rs
                                .iter()
                                .map(|&j| space_disp_pair(cy[j], fy, geo.h, geo.ty))
                                .collect(),
                        };
                        Vals::Dbl(Cow::Owned(dv))
                    }
                    _ => {
                        if let Some(d) = dists {
                            Vals::Dbl(Cow::Owned(d.to_vec()))
                        } else if cxy.is_none() && !cp.rules_need_dist {
                            // Only the rules' inputs arrive without distances or coordinates
                            // (a grid index measures `.dist` from cells, not `.x` / `.y`), and
                            // then only `within` reads `.dist`, never the rules.
                            Vals::Dbl(Cow::Borrowed(&[0.0]))
                        } else {
                            // `.dist` is read here, so the caller passed distances (a spatial
                            // index) or ensured the coordinates (no index).
                            let (cx, cy) = cxy.as_ref().expect("has_dist");
                            let fy = cy.as_ref().map(|y| y[i]);
                            let dv: Vec<f64> = match rows {
                                None => (0..n)
                                    .map(|j| {
                                        space_dist_pair(
                                            cx[j],
                                            cy.as_ref().map(|y| y[j]),
                                            cx[i],
                                            fy,
                                            &cp.dims,
                                            &cp.torus,
                                        )
                                    })
                                    .collect(),
                                Some(rs) => rs
                                    .iter()
                                    .map(|&j| {
                                        space_dist_pair(
                                            cx[j],
                                            cy.as_ref().map(|y| y[j]),
                                            cx[i],
                                            fy,
                                            &cp.dims,
                                            &cp.torus,
                                        )
                                    })
                                    .collect(),
                            };
                            Vals::Dbl(Cow::Owned(dv))
                        }
                    }
                },
            });
        }
        ins.extend(rest.iter().cloned());
        ins
    };

    // Check if every rule can run via direct fused pair reductions (zero pj/pfocal/pd,
    // zero sort_unstable, zero RxProgram calls) inside the spatial loop.
    enum FusedCol<'a> {
        Int(&'a [i32]),
        Dbl(&'a [f64]),
        Str(&'a [usize]),
    }
    enum FusedOp<'a> {
        Count,
        ColInt {
            fn_code: u8,
            narm: bool,
            col: &'a [i32],
        },
        EqOwn {
            fn_code: u8,
            narm: bool,
            eq: bool,
            col: FusedCol<'a>,
        },
    }
    fn all_ascii_strs(xs: &[usize], na_str: usize) -> bool {
        let mut seen: Vec<usize> = Vec::new();
        for &p in xs {
            if p == na_str || seen.contains(&p) {
                continue;
            }
            // SAFETY: `p` is the address of a live CHARSXP from the input column;
            // `R_CHAR` returns its NUL-terminated bytes without allocating.
            let ascii = unsafe { std::ffi::CStr::from_ptr(rapi::R_CHAR(p as SEXP)) }
                .to_bytes()
                .is_ascii();
            if !ascii {
                return false;
            }
            if seen.len() < 32 {
                seen.push(p);
            }
        }
        true
    }
    let mut fused_rules: Option<Vec<FusedOp>> = if !matches!(spatial, SpatialIndex::None)
        && !cp.dist_has_rest
        && cp.fused_ops.len() == nr
        && cp.fused_ops.iter().all(|&op| op >= 0)
    {
        let mut ops = Vec::with_capacity(nr);
        let mut ok = true;
        for (r, &op) in cp.fused_ops.iter().enumerate() {
            let fn_code = fns[r];
            if op == 0 {
                ops.push(FusedOp::Count);
                continue;
            }
            let Some(&col_sexp) = cp.fused_cols.get(r) else {
                ok = false;
                break;
            };
            let cname = bytes(col_sexp);
            let Some(v) = gp
                .cols
                .iter()
                .zip(&cand)
                .find_map(|(&c, cv)| (bytes(c) == cname).then_some(cv.as_ref()))
                .flatten()
            else {
                ok = false;
                break;
            };
            if op == 1 {
                match (fn_code, v) {
                    (1 | 2, Vals::Int(x) | Vals::Lgl(x)) => ops.push(FusedOp::ColInt {
                        fn_code,
                        narm: narm[r],
                        col: &x[..],
                    }),
                    (3 | 4, Vals::Lgl(x)) => ops.push(FusedOp::ColInt {
                        fn_code,
                        narm: narm[r],
                        col: &x[..],
                    }),
                    (1 | 2, Vals::Str(_)) => return decline("a summary of strings"),
                    (3 | 4, _) => return decline("any()/all() of other than logicals"),
                    // f64 sum/mean depends on ascending candidate order -> use fast_cand
                    _ => {
                        ok = false;
                        break;
                    }
                }
            } else {
                let eq = op == 2;
                let fc = match v {
                    Vals::Int(x) | Vals::Lgl(x) => FusedCol::Int(&x[..]),
                    Vals::Dbl(x) => FusedCol::Dbl(&x[..]),
                    Vals::Str(x) => {
                        if !all_ascii_strs(&x[..], na_str) {
                            ok = false;
                            break;
                        }
                        FusedCol::Str(&x[..])
                    }
                };
                ops.push(FusedOp::EqOwn {
                    fn_code,
                    narm: narm[r],
                    eq,
                    col: fc,
                });
            }
        }
        if ok {
            Some(ops)
        } else {
            None
        }
    } else {
        None
    };

    let fast_cand = fused_rules.is_none()
        && cp.cand_only.iter().all(|&b| b)
        && rest.iter().all(|v| v.len() == 1);

    let (mut cols_out, seen_all): (Vec<Vals<'static>>, Vec<bool>) = if let Some(ref ops) =
        fused_rules.take()
    {
        let grid_pre = if let SpatialIndex::Grid(ref g) = spatial {
            excl_ref.is_none()
                && ops
                    .iter()
                    .all(|op| matches!(op, FusedOp::Count | FusedOp::ColInt { .. }))
                && grid_prefix_worth(g, n)
        } else {
            false
        };
        if let (SpatialIndex::Grid(ref g), true) = (&spatial, grid_pre) {
            let rules: Vec<GridRule> = ops
                .iter()
                .map(|op| match *op {
                    FusedOp::Count => GridRule::Count,
                    FusedOp::ColInt {
                        fn_code: 1,
                        narm,
                        col,
                    } => GridRule::SumInt { col, narm },
                    FusedOp::ColInt {
                        fn_code: 2,
                        narm,
                        col,
                    } => GridRule::MeanInt { col, narm },
                    FusedOp::ColInt {
                        fn_code: 3,
                        narm,
                        col,
                    } => GridRule::AnyLgl { col, narm },
                    FusedOp::ColInt {
                        fn_code: 4,
                        narm,
                        col,
                    } => GridRule::AllLgl { col, narm },
                    _ => unreachable!(),
                })
                .collect();
            match grid_prefix_agg(
                g,
                &geo,
                n,
                excl_on,
                cand_mask.as_deref(),
                &rules,
                na_real,
                empty_nan_int,
            ) {
                Ok(Some(res)) => res,
                Ok(None) => return decline("nobody has a neighbour"),
                Err(why) => return decline(why),
            }
        } else {
            #[derive(Clone, Copy, Default)]
            struct Acc {
                s: i64,
                cnt: i64,
                has_na: bool,
                hit: bool,
            }
            let mut outs: Vec<OutCol> = Vec::with_capacity(nr);
            for &f in fns.iter() {
                outs.push(match f {
                    0 | 1 => OutCol::Int(vec![if f == 0 { 0 } else { NA_INT }; n]),
                    2 => OutCol::Dbl(vec![na_real; n]),
                    3 | 4 => OutCol::Lgl(vec![NA_INT; n]),
                    _ => return Err(bad("fused cross fn")),
                });
            }
            let mut seen = vec![false; n];
            let mut any_rows = false;
            if ops.len() == 1
                && matches!(
                    ops[0],
                    FusedOp::EqOwn {
                        fn_code: 1 | 2,
                        col: FusedCol::Int(_),
                        ..
                    }
                )
            {
                let FusedOp::EqOwn {
                    fn_code,
                    narm,
                    eq,
                    col: FusedCol::Int(col),
                } = ops[0]
                else {
                    unreachable!();
                };
                if let (SpatialIndex::Grid(ref g), true) = (
                    &spatial,
                    !has_cand_mask && excl_ref.is_none() && !col.contains(&NA_INT),
                ) {
                    let cell_vals: Vec<i32> =
                        g.cell_items.iter().map(|&j| col[j as usize]).collect();
                    let tx = cp.torus.first().copied().unwrap_or(false);
                    let ty = cp.torus.get(1).copied().unwrap_or(false);
                    let w_i = g.w as isize;
                    let h_i = g.h as isize;
                    let self_in_stencil = g.row_spans.iter().any(|&(dy, _)| dy == 0);
                    #[inline(always)]
                    fn scan_slice(sl: &[i32], q: i32, eq: bool, cnt: &mut u32, hit: &mut u32) {
                        *cnt += sl.len() as u32;
                        let mut m: u32 = 0;
                        for &p in sl {
                            m += u32::from((p == q) == eq);
                        }
                        *hit += m;
                    }
                    let scan_block = |blk: &mut EqBlk| -> bool {
                        let mut any = false;
                        for k in 0..blk.seen.len() {
                            let i = blk.start + k;
                            let q = col[i];
                            let fx = g.gx[i] as isize;
                            let fy = if g.is_2d { g.gy[i] as isize } else { 0 };
                            let mut s_cnt: u32 = 0;
                            let mut match_cnt: u32 = 0;
                            for &(dy, dx_max) in &g.row_spans {
                                let uy = if g.is_2d {
                                    let vy = fy + dy;
                                    if ty {
                                        vy.rem_euclid(h_i) as usize
                                    } else if vy >= 0 && vy < h_i {
                                        vy as usize
                                    } else {
                                        continue;
                                    }
                                } else {
                                    0
                                };
                                let base = uy * g.w;
                                let x_lo = fx - dx_max;
                                let x_hi = fx + dx_max;
                                if !tx || (x_lo >= 0 && x_hi < w_i) {
                                    let ux_lo = x_lo.max(0) as usize;
                                    let ux_hi = x_hi.min(w_i - 1) as usize;
                                    if ux_lo <= ux_hi {
                                        let s = g.cell_start[base + ux_lo] as usize;
                                        let e = g.cell_start[base + ux_hi + 1] as usize;
                                        scan_slice(
                                            &cell_vals[s..e],
                                            q,
                                            eq,
                                            &mut s_cnt,
                                            &mut match_cnt,
                                        );
                                    }
                                } else if x_lo < 0 {
                                    let s1 = g.cell_start[base] as usize;
                                    let e1 = g.cell_start[base + x_hi as usize + 1] as usize;
                                    scan_slice(
                                        &cell_vals[s1..e1],
                                        q,
                                        eq,
                                        &mut s_cnt,
                                        &mut match_cnt,
                                    );
                                    let s2 = g.cell_start[base + (x_lo + w_i) as usize] as usize;
                                    let e2 = g.cell_start[base + g.w] as usize;
                                    scan_slice(
                                        &cell_vals[s2..e2],
                                        q,
                                        eq,
                                        &mut s_cnt,
                                        &mut match_cnt,
                                    );
                                } else {
                                    let s1 = g.cell_start[base + x_lo as usize] as usize;
                                    let e1 = g.cell_start[base + g.w] as usize;
                                    scan_slice(
                                        &cell_vals[s1..e1],
                                        q,
                                        eq,
                                        &mut s_cnt,
                                        &mut match_cnt,
                                    );
                                    let s2 = g.cell_start[base] as usize;
                                    let e2 =
                                        g.cell_start[base + (x_hi - w_i) as usize + 1] as usize;
                                    scan_slice(
                                        &cell_vals[s2..e2],
                                        q,
                                        eq,
                                        &mut s_cnt,
                                        &mut match_cnt,
                                    );
                                }
                            }
                            if excl_on && self_in_stencil {
                                s_cnt -= 1;
                                if eq {
                                    match_cnt -= 1;
                                }
                            }
                            if s_cnt == 0 {
                                continue;
                            }
                            blk.seen[k] = true;
                            any = true;
                            match &mut blk.out {
                                OutBlk::Int(v) => v[k] = match_cnt as i32,
                                OutBlk::Dbl(v) => v[k] = f64::from(match_cnt) / f64::from(s_cnt),
                            }
                        }
                        any
                    };
                    let est = (n as f64 * g.offsets.len() as f64 * g.cell_items.len() as f64
                        / (g.w * g.h) as f64) as usize;
                    let (nth, bsz) = block_plan(n, est);
                    let any_rows_a = std::sync::atomic::AtomicBool::new(false);
                    {
                        let (OutCol::Int(_) | OutCol::Dbl(_)) = &outs[0] else {
                            return Err(bad("fused cross out"));
                        };
                        let outs_b: Vec<OutBlk> = match &mut outs[0] {
                            OutCol::Int(v) => v.chunks_mut(bsz).map(OutBlk::Int).collect(),
                            OutCol::Dbl(v) => v.chunks_mut(bsz).map(OutBlk::Dbl).collect(),
                            OutCol::Lgl(_) => return Err(bad("fused cross out")),
                        };
                        let blocks: Vec<EqBlk> = outs_b
                            .into_iter()
                            .zip(seen.chunks_mut(bsz))
                            .enumerate()
                            .map(|(b, (out, seen))| EqBlk {
                                start: b * bsz,
                                out,
                                seen,
                            })
                            .collect();
                        run_blocks(blocks, nth, |blk| {
                            if scan_block(blk) {
                                any_rows_a.store(true, std::sync::atomic::Ordering::Relaxed);
                            }
                        });
                    }
                    any_rows |= any_rows_a.load(std::sync::atomic::Ordering::Relaxed);
                } else {
                    for i in 0..n {
                        let q = col[i];
                        let mut n_hits = 0usize;
                        let mut s: i64 = 0;
                        let mut cnt: i64 = 0;
                        let mut has_na = false;
                        visit_spatial_i(
                            &spatial,
                            coord_xy.as_ref(),
                            &geo,
                            false,
                            i,
                            excl_on,
                            excl_ref,
                            |j, _| {
                                n_hits += 1;
                                let p = col[j];
                                if q == NA_INT || p == NA_INT {
                                    if !narm {
                                        has_na = true;
                                    }
                                } else {
                                    s += i64::from((p == q) == eq);
                                    cnt += 1;
                                }
                            },
                        );
                        if n_hits == 0 {
                            continue;
                        }
                        seen[i] = true;
                        any_rows = true;
                        if fn_code == 1 {
                            let val = if has_na {
                                NA_INT
                            } else {
                                if s.abs() > i64::from(i32::MAX) {
                                    return decline("an integer sum outside the range");
                                }
                                s as i32
                            };
                            if let OutCol::Int(ref mut v) = outs[0] {
                                v[i] = val;
                            }
                        } else {
                            let val = if has_na {
                                na_real
                            } else if cnt == 0 {
                                empty_nan_int
                            } else {
                                s as f64 / cnt as f64
                            };
                            if let OutCol::Dbl(ref mut v) = outs[0] {
                                v[i] = val;
                            }
                        }
                    }
                }
            } else {
                let mut accs = vec![Acc::default(); nr];
                for i in 0..n {
                    for a in &mut accs {
                        *a = Acc::default();
                    }
                    let mut n_hits = 0usize;
                    visit_spatial_i(
                        &spatial,
                        coord_xy.as_ref(),
                        &geo,
                        false,
                        i,
                        excl_on,
                        excl_ref,
                        |j, _| {
                            n_hits += 1;
                            for (r, op) in ops.iter().enumerate() {
                                let a = &mut accs[r];
                                match op {
                                    FusedOp::Count => {}
                                    FusedOp::ColInt { fn_code, narm, col } => {
                                        let e = col[j];
                                        if *fn_code <= 2 {
                                            if e == NA_INT {
                                                if !*narm {
                                                    a.has_na = true;
                                                }
                                            } else {
                                                a.s += i64::from(e);
                                                a.cnt += 1;
                                            }
                                        } else if !a.hit {
                                            let want = if *fn_code == 3 { 1 } else { 0 };
                                            if e == want {
                                                a.hit = true;
                                            } else if e == NA_INT {
                                                a.has_na = true;
                                            }
                                        }
                                    }
                                    FusedOp::EqOwn {
                                        fn_code,
                                        narm,
                                        eq,
                                        col,
                                    } => {
                                        let cmp = match col {
                                            FusedCol::Int(x) => {
                                                let p = x[j];
                                                let q = x[i];
                                                if p == NA_INT || q == NA_INT {
                                                    NA_INT
                                                } else {
                                                    i32::from((p == q) == *eq)
                                                }
                                            }
                                            FusedCol::Dbl(x) => {
                                                let p = x[j];
                                                let q = x[i];
                                                if p.is_nan() || q.is_nan() {
                                                    NA_INT
                                                } else {
                                                    i32::from((p == q) == *eq)
                                                }
                                            }
                                            FusedCol::Str(x) => {
                                                let p = x[j];
                                                let q = x[i];
                                                if p == na_str || q == na_str {
                                                    NA_INT
                                                } else {
                                                    i32::from((p == q) == *eq)
                                                }
                                            }
                                        };
                                        if *fn_code <= 2 {
                                            if cmp == NA_INT {
                                                if !*narm {
                                                    a.has_na = true;
                                                }
                                            } else {
                                                a.s += i64::from(cmp);
                                                a.cnt += 1;
                                            }
                                        } else if !a.hit {
                                            let want = if *fn_code == 3 { 1 } else { 0 };
                                            if cmp == want {
                                                a.hit = true;
                                            } else if cmp == NA_INT {
                                                a.has_na = true;
                                            }
                                        }
                                    }
                                }
                            }
                        },
                    );
                    if n_hits == 0 {
                        continue;
                    }
                    seen[i] = true;
                    any_rows = true;
                    for (r, &f) in fns.iter().enumerate() {
                        let a = accs[r];
                        match f {
                            0 => {
                                if let OutCol::Int(ref mut v) = outs[r] {
                                    v[i] = n_hits as i32;
                                }
                            }
                            1 => {
                                let val = if a.has_na {
                                    NA_INT
                                } else {
                                    if a.s.abs() > i64::from(i32::MAX) {
                                        return decline("an integer sum outside the range");
                                    }
                                    a.s as i32
                                };
                                if let OutCol::Int(ref mut v) = outs[r] {
                                    v[i] = val;
                                }
                            }
                            2 => {
                                let val = if a.has_na {
                                    na_real
                                } else if a.cnt == 0 {
                                    empty_nan_int
                                } else {
                                    a.s as f64 / a.cnt as f64
                                };
                                if let OutCol::Dbl(ref mut v) = outs[r] {
                                    v[i] = val;
                                }
                            }
                            3 | 4 => {
                                let o = if f == 3 { a.hit } else { !a.hit };
                                let val = if !narm[r] && !a.hit && a.has_na {
                                    NA_INT
                                } else {
                                    i32::from(o)
                                };
                                if let OutCol::Lgl(ref mut v) = outs[r] {
                                    v[i] = val;
                                }
                            }
                            _ => return Err(bad("fused cross fn")),
                        }
                    }
                }
            }
            if !any_rows {
                return decline("nobody has a neighbour");
            }
            (outs.into_iter().map(OutCol::into_vals).collect(), seen)
        }
    } else if fast_cand {
        // Pre-evaluate every candidate-only rule ONCE over 0..n, then reduce directly
        // into flat per-agent buffers without per-agent gather/compute/allocations.
        let mut cand_ins: Vec<Vals> = Vec::with_capacity(cand.len() + rest.len());
        for c in &cand {
            cand_ins.push(match c {
                Some(v) => match v {
                    Vals::Lgl(x) => Vals::Lgl(Cow::Borrowed(&x[..])),
                    Vals::Int(x) => Vals::Int(Cow::Borrowed(&x[..])),
                    Vals::Dbl(x) => Vals::Dbl(Cow::Borrowed(&x[..])),
                    Vals::Str(x) => Vals::Str(Cow::Borrowed(&x[..])),
                },
                None => Vals::Dbl(Cow::Borrowed(&[0.0])),
            });
        }
        cand_ins.extend(rest.iter().cloned());
        let mut cand_vals: Vec<Option<Vals<'static>>> = Vec::with_capacity(nr);
        let mut p = 1;
        for &f in fns.iter() {
            if f == 0 {
                cand_vals.push(None);
                continue;
            }
            let v = match prog.compute_one(p, &cand_ins, n)? {
                Ok(v) => expr::owned(recycle(v, n)),
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            };
            p += 1;
            match f {
                1 | 2 if matches!(v, Vals::Str(_)) => return decline("a summary of strings"),
                3 | 4 if !matches!(v, Vals::Lgl(_)) => {
                    return decline("any()/all() of other than logicals");
                }
                _ => {}
            }
            cand_vals.push(Some(v));
        }
        let grid_rules: Option<Vec<GridRule>> = if let SpatialIndex::Grid(ref g) = spatial {
            if !cp.dist_has_rest && excl_ref.is_none() && grid_prefix_worth(g, n) {
                let mut rs = Vec::with_capacity(nr);
                let mut ok = true;
                for (r, &f) in fns.iter().enumerate() {
                    match (f, cand_vals[r].as_ref()) {
                        (0, _) => rs.push(GridRule::Count),
                        (1, Some(Vals::Int(x) | Vals::Lgl(x))) => rs.push(GridRule::SumInt {
                            col: &x[..],
                            narm: narm[r],
                        }),
                        (2, Some(Vals::Int(x) | Vals::Lgl(x))) => rs.push(GridRule::MeanInt {
                            col: &x[..],
                            narm: narm[r],
                        }),
                        (3, Some(Vals::Lgl(x))) => rs.push(GridRule::AnyLgl {
                            col: &x[..],
                            narm: narm[r],
                        }),
                        (4, Some(Vals::Lgl(x))) => rs.push(GridRule::AllLgl {
                            col: &x[..],
                            narm: narm[r],
                        }),
                        _ => {
                            ok = false;
                            break;
                        }
                    }
                }
                ok.then_some(rs)
            } else {
                None
            }
        } else {
            None
        };
        if let (SpatialIndex::Grid(ref g), Some(ref rules)) = (&spatial, grid_rules) {
            match grid_prefix_agg(
                g,
                &geo,
                n,
                excl_on,
                cand_mask.as_deref(),
                rules,
                na_real,
                empty_nan_int,
            ) {
                Ok(Some(res)) => res,
                Ok(None) => return decline("nobody has a neighbour"),
                Err(why) => return decline(why),
            }
        } else {
            let mut outs: Vec<OutCol> = Vec::with_capacity(nr);
            for (r, &f) in fns.iter().enumerate() {
                let col = match f {
                    0 => OutCol::Int(vec![0i32; n]),
                    1 => match cand_vals[r].as_ref() {
                        Some(Vals::Dbl(_)) => OutCol::Dbl(vec![na_real; n]),
                        _ => OutCol::Int(vec![NA_INT; n]),
                    },
                    2 => OutCol::Dbl(vec![na_real; n]),
                    3 | 4 => OutCol::Lgl(vec![NA_INT; n]),
                    _ => return Err(bad("fast cross fn")),
                };
                outs.push(col);
            }
            // Only floating-point reductions depend on ascending candidate order.
            let need_sort = cand_vals.iter().any(|v| matches!(v, Some(Vals::Dbl(_))));
            if matches!(spatial, SpatialIndex::None) && cp.has_dist {
                ensure_coord_xy(&mut coord_xy)?;
            }
            let mut seen = vec![false; n];
            let mut any_rows = false;
            let mut kept: Vec<usize> = Vec::new();
            let mut kd: Vec<f64> = Vec::new();
            let mut kept_kd: Vec<(usize, f64)> = Vec::new();
            for i in 0..n {
                kept.clear();
                kd.clear();
                kept_kd.clear();
                if !matches!(spatial, SpatialIndex::None) {
                    if need_sort && cp.dist_has_rest {
                        visit_spatial_i(
                            &spatial,
                            coord_xy.as_ref(),
                            &geo,
                            true,
                            i,
                            excl_on,
                            excl_ref,
                            |j, d| kept_kd.push((j, d)),
                        );
                        kept_kd.sort_unstable_by_key(|&(j, _)| j);
                        for &(j, d) in &kept_kd {
                            kept.push(j);
                            kd.push(d);
                        }
                    } else if need_sort {
                        visit_spatial_i(
                            &spatial,
                            coord_xy.as_ref(),
                            &geo,
                            false,
                            i,
                            excl_on,
                            excl_ref,
                            |j, _| kept.push(j),
                        );
                        kept.sort_unstable();
                    } else {
                        visit_spatial_i(
                            &spatial,
                            coord_xy.as_ref(),
                            &geo,
                            cp.dist_has_rest,
                            i,
                            excl_on,
                            excl_ref,
                            |j, d| {
                                kept.push(j);
                                if cp.dist_has_rest {
                                    kd.push(d);
                                }
                            },
                        );
                    }
                    if !kept.is_empty() && cp.dist_has_rest {
                        let kn = kept.len();
                        let keep = match prog.compute_one(
                            0,
                            &build_at(i, Some(&kept), Some(&kd), &coord_xy),
                            kn,
                        )? {
                            Ok(v) => v,
                            Err(d) => {
                                expr::note_decline(&d);
                                return Ok(None);
                            }
                        };
                        match &keep {
                            Vals::Lgl(x) if x.len() == kn => {
                                let mut w = 0;
                                for idx in 0..kn {
                                    if x[idx] == 1 {
                                        kept[w] = kept[idx];
                                        w += 1;
                                    }
                                }
                                kept.truncate(w);
                            }
                            Vals::Lgl(x) if x.len() == 1 => {
                                if x[0] != 1 {
                                    kept.clear();
                                }
                            }
                            _ => {
                                return decline("a within that is not a condition (R's error)");
                            }
                        }
                    }
                } else {
                    let keep = match prog.compute_one(0, &build_at(i, None, None, &coord_xy), n)? {
                        Ok(v) => v,
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    };
                    match &keep {
                        Vals::Lgl(x) if x.len() == n => {
                            for (j, &flag) in x.iter().enumerate() {
                                if flag == 1 {
                                    kept.push(j);
                                }
                            }
                        }
                        Vals::Lgl(x) if x.len() == 1 => {
                            if x[0] == 1 {
                                kept.extend(0..n);
                            }
                        }
                        _ => return decline("a within that is not a condition (R's error)"),
                    }
                }
                if kept.is_empty() {
                    continue;
                }
                seen[i] = true;
                any_rows = true;
                let m = kept.len();
                for (r, &f) in fns.iter().enumerate() {
                    if f == 0 {
                        if let OutCol::Int(ref mut v) = outs[r] {
                            v[i] = m as i32;
                        }
                        continue;
                    }
                    let cv = cand_vals[r].as_ref().ok_or_else(|| bad("cand val"))?;
                    match f {
                        1 | 2 => match cv {
                            Vals::Dbl(x) => {
                                let mut s = 0.0f64;
                                let mut cnt = 0i32;
                                for &j in &kept {
                                    let e = x[j];
                                    if e.is_nan() {
                                        if !narm[r] {
                                            s += e;
                                            cnt += 1;
                                        }
                                    } else {
                                        s += e;
                                        cnt += 1;
                                    }
                                }
                                let val = if f == 1 {
                                    s
                                } else if cnt == 0 {
                                    empty_nan_dbl
                                } else {
                                    let mut mean = s / f64::from(cnt);
                                    if mean.is_finite() {
                                        let mut resid = 0.0f64;
                                        for &j in &kept {
                                            let e = x[j];
                                            if !(narm[r] && e.is_nan()) {
                                                resid += e - mean;
                                            }
                                        }
                                        mean += resid / f64::from(cnt);
                                    }
                                    mean
                                };
                                if let OutCol::Dbl(ref mut out) = outs[r] {
                                    out[i] = val;
                                }
                            }
                            Vals::Lgl(x) | Vals::Int(x) => {
                                let mut s: i64 = 0;
                                let mut cnt: i64 = 0;
                                let mut has_na = false;
                                for &j in &kept {
                                    let e = x[j];
                                    if e == NA_INT {
                                        if !narm[r] {
                                            has_na = true;
                                        }
                                    } else {
                                        s += i64::from(e);
                                        cnt += 1;
                                    }
                                }
                                if f == 1 {
                                    let val = if has_na {
                                        NA_INT
                                    } else {
                                        if s.abs() > i64::from(i32::MAX) {
                                            return decline("an integer sum outside the range");
                                        }
                                        s as i32
                                    };
                                    if let OutCol::Int(ref mut out) = outs[r] {
                                        out[i] = val;
                                    }
                                } else {
                                    let val = if has_na {
                                        na_real
                                    } else if cnt == 0 {
                                        empty_nan_int
                                    } else {
                                        s as f64 / cnt as f64
                                    };
                                    if let OutCol::Dbl(ref mut out) = outs[r] {
                                        out[i] = val;
                                    }
                                }
                            }
                            Vals::Str(_) => return decline("a summary of strings"),
                        },
                        3 | 4 => {
                            let Vals::Lgl(x) = cv else {
                                return decline("any()/all() of other than logicals");
                            };
                            let want = if f == 3 { 1 } else { 0 };
                            let mut hit = false;
                            let mut na = false;
                            for &j in &kept {
                                let e = x[j];
                                if e == want {
                                    hit = true;
                                    break;
                                }
                                if e == NA_INT {
                                    na = true;
                                }
                            }
                            let o = if f == 3 { hit } else { !hit };
                            let val = if !narm[r] && !hit && na {
                                NA_INT
                            } else {
                                o as i32
                            };
                            if let OutCol::Lgl(ref mut out) = outs[r] {
                                out[i] = val;
                            }
                        }
                        _ => return Err(bad("fast cross fn")),
                    }
                }
            }
            if !any_rows {
                return decline("nobody has a neighbour");
            }
            (outs.into_iter().map(OutCol::into_vals).collect(), seen)
        }
    } else {
        if (matches!(spatial, SpatialIndex::None) && cp.has_dist) || has_dx_dy {
            ensure_coord_xy(&mut coord_xy)?;
        }
        // Pair mode: every rule an aggregate of an elementwise argument (or `n()`)
        // and every other input one value, so the arguments can be evaluated over
        // L1-sized chunks of (focal, candidate) pairs in one multi-rule call.
        let pair_mode = fns.iter().all(|&f| f < 5) && rest.iter().all(|v| v.len() == 1);
        let need_d = cp.rules_need_dist || cp.dist_has_rest;
        let need_sort = cp.dist_has_rest
            || fns.iter().enumerate().any(|(r, &f)| {
                f == 5
                    || ((f == 1 || f == 2) && !matches!(cp.fused_ops.get(r).copied(), Some(2 | 3)))
            });
        let has_spatial = !matches!(spatial, SpatialIndex::None);
        let n_expr_rules = fns.iter().filter(|&&f| f != 0).count();
        let mut out_cols: Vec<Option<OutCol>> = if pair_mode {
            (0..nr)
                .map(|r| (fns[r] == 0).then(|| OutCol::Int(vec![0i32; n])))
                .collect()
        } else {
            Vec::new()
        };
        let mut seen = if pair_mode {
            vec![false; n]
        } else {
            Vec::new()
        };
        let mut vals: Vec<Vec<Option<Vals<'static>>>> = if pair_mode {
            Vec::new()
        } else {
            vec![Vec::with_capacity(n); nr]
        };
        let mut any_rows = false;
        let (mut seg_agent, mut seg_end) = (Vec::new(), Vec::new());
        let (mut pj, mut pd) = (Vec::new(), Vec::<f64>::new());
        let (mut kept, mut kd): (Vec<usize>, Vec<f64>) = (Vec::new(), Vec::new());
        let mut kept_kd: Vec<(usize, f64)> = Vec::new();
        let expr_to_rule: Vec<usize> = fns
            .iter()
            .enumerate()
            .filter_map(|(r, &f)| (f != 0).then_some(r))
            .collect();
        let mut gather_bufs: Vec<Option<Vals<'static>>> = if pair_mode {
            cand.iter()
                .zip(&own)
                .enumerate()
                .map(|(col_k, (c, o))| match (c, o) {
                    (Some(v), _) | (None, Some(v)) => Some(match v {
                        Vals::Dbl(_) => Vals::Dbl(Cow::Owned(Vec::with_capacity(512))),
                        Vals::Int(_) => Vals::Int(Cow::Owned(Vec::with_capacity(512))),
                        Vals::Lgl(_) => Vals::Lgl(Cow::Owned(Vec::with_capacity(512))),
                        Vals::Str(_) => Vals::Str(Cow::Owned(Vec::with_capacity(512))),
                    }),
                    (None, None) => match geo_vars[col_k] {
                        GeoVar::Dx | GeoVar::Dy => {
                            Some(Vals::Dbl(Cow::Owned(Vec::with_capacity(512))))
                        }
                        _ => None,
                    },
                })
                .collect()
        } else {
            Vec::new()
        };
        let mut fast_scratch = tidyabm_core::expr::FastScratch::default();
        let mut dbl_recycle: Vec<f64> = Vec::new();

        let gather_into = |src: &Vals, idx: &[usize], dst: &mut Vals<'static>| {
            fn copy_slice<T: Copy>(s: &[T], idx: &[usize], d: &mut Vec<T>) {
                d.clear();
                d.reserve(idx.len());
                if s.len() == 1 {
                    d.resize(idx.len(), s[0]);
                } else {
                    d.extend(idx.iter().map(|&i| s[i]));
                }
            }
            match (src, dst) {
                (Vals::Dbl(s), Vals::Dbl(Cow::Owned(d))) => copy_slice(s, idx, d),
                (Vals::Int(s), Vals::Int(Cow::Owned(d))) => copy_slice(s, idx, d),
                (Vals::Lgl(s), Vals::Lgl(Cow::Owned(d))) => copy_slice(s, idx, d),
                (Vals::Str(s), Vals::Str(Cow::Owned(d))) => copy_slice(s, idx, d),
                _ => unreachable!("gather_into type mismatch"),
            }
        };

        // each focal agent's own value, repeated over its segment of pairs
        let fill_own = |src: &Vals, agents: &[usize], ends: &[usize], dst: &mut Vals<'static>| {
            fn rep<T: Copy>(s: &[T], agents: &[usize], ends: &[usize], d: &mut Vec<T>) {
                d.clear();
                for (&i, &e) in agents.iter().zip(ends) {
                    d.resize(e, s[if s.len() == 1 { 0 } else { i }]);
                }
            }
            match (src, dst) {
                (Vals::Dbl(s), Vals::Dbl(Cow::Owned(d))) => rep(s, agents, ends, d),
                (Vals::Int(s), Vals::Int(Cow::Owned(d))) => rep(s, agents, ends, d),
                (Vals::Lgl(s), Vals::Lgl(Cow::Owned(d))) => rep(s, agents, ends, d),
                (Vals::Str(s), Vals::Str(Cow::Owned(d))) => rep(s, agents, ends, d),
                _ => unreachable!("fill_own type mismatch"),
            }
        };

        let mut flush_chunk = |pj: &mut Vec<usize>,
                               pd: &mut Vec<f64>,
                               seg_agent: &mut Vec<usize>,
                               seg_end: &mut Vec<usize>,
                               out_cols: &mut Vec<Option<OutCol>>|
         -> savvy::Result<Option<()>> {
            let np = pj.len();
            if np == 0 {
                return Ok(Some(()));
            }
            {
                for (col_k, ((c, o), buf)) in cand
                    .iter()
                    .zip(&own)
                    .zip(gather_bufs.iter_mut())
                    .enumerate()
                {
                    match (c, o, buf.as_mut()) {
                        (Some(v), _, Some(b)) => gather_into(v, pj, b),
                        (None, Some(v), Some(b)) => fill_own(v, seg_agent, seg_end, b),
                        (None, None, Some(Vals::Dbl(Cow::Owned(d)))) => {
                            d.clear();
                            d.reserve(np);
                            match geo_vars[col_k] {
                                GeoVar::Dx => {
                                    let (cx, _) = coord_xy.as_ref().expect("has_dx");
                                    let mut a = 0;
                                    for (&i, &b) in seg_agent.iter().zip(seg_end.iter()) {
                                        let fx = cx[i];
                                        for &j in &pj[a..b] {
                                            d.push(space_disp_pair(cx[j], fx, geo.w, geo.tx));
                                        }
                                        a = b;
                                    }
                                }
                                GeoVar::Dy => {
                                    let (_, cy) = coord_xy.as_ref().expect("has_dy");
                                    let cy = cy.as_ref().expect("has_dy_y");
                                    let mut a = 0;
                                    for (&i, &b) in seg_agent.iter().zip(seg_end.iter()) {
                                        let fy = cy[i];
                                        for &j in &pj[a..b] {
                                            d.push(space_disp_pair(cy[j], fy, geo.h, geo.ty));
                                        }
                                        a = b;
                                    }
                                }
                                _ => {}
                            }
                        }
                        _ => {}
                    }
                }
                let mut pair_ins: Vec<Vals> = Vec::with_capacity(cand.len() + rest.len());
                for buf in &gather_bufs {
                    pair_ins.push(match buf {
                        Some(Vals::Dbl(d)) => Vals::Dbl(Cow::Borrowed(&d[..])),
                        Some(Vals::Int(d)) => Vals::Int(Cow::Borrowed(&d[..])),
                        Some(Vals::Lgl(d)) => Vals::Lgl(Cow::Borrowed(&d[..])),
                        Some(Vals::Str(d)) => Vals::Str(Cow::Borrowed(&d[..])),
                        None => {
                            if cp.rules_need_dist {
                                Vals::Dbl(Cow::Borrowed(&pd[..]))
                            } else {
                                Vals::Dbl(Cow::Borrowed(&[0.0]))
                            }
                        }
                    });
                }
                pair_ins.extend(rest.iter().cloned());
                for (r, &f) in fns.iter().enumerate() {
                    if f == 0 {
                        let Some(OutCol::Int(ref mut out)) = out_cols[r] else {
                            return Err(bad("pair count col"));
                        };
                        let mut a = 0;
                        for (&i, &b) in seg_agent.iter().zip(seg_end.iter()) {
                            out[i] = (b - a) as i32;
                            a = b;
                        }
                    }
                }
                if n_expr_rules > 0 {
                    match prog.eval_range_with_scratch(
                        1,
                        1 + n_expr_rules,
                        &pair_ins,
                        np,
                        &mut fast_scratch,
                        |expr_idx, v| {
                            let r = expr_to_rule[expr_idx];
                            let f = fns[r];
                            match (f, &v) {
                                (1 | 2, Vals::Dbl(x)) => {
                                    if out_cols[r].is_none() {
                                        out_cols[r] = Some(OutCol::Dbl(vec![na_real; n]));
                                    }
                                    let Some(OutCol::Dbl(ref mut out)) = out_cols[r] else {
                                        return Ok(Err(Decline("summaries of different types")));
                                    };
                                    let xs: &[f64] = if x.len() == 1 && np > 1 {
                                        dbl_recycle.clear();
                                        dbl_recycle.resize(np, x[0]);
                                        &dbl_recycle
                                    } else {
                                        &x[..]
                                    };
                                    crate::reduce::seg_agg(
                                        xs,
                                        seg_agent,
                                        seg_end,
                                        out,
                                        narm[r],
                                        f == 2,
                                    );
                                }
                                (1, Vals::Int(x) | Vals::Lgl(x)) => {
                                    if out_cols[r].is_none() {
                                        out_cols[r] = Some(OutCol::Int(vec![NA_INT; n]));
                                    }
                                    let Some(OutCol::Int(ref mut out)) = out_cols[r] else {
                                        return Ok(Err(Decline("summaries of different types")));
                                    };
                                    let nr = narm[r];
                                    let mut a = 0;
                                    for (&i, &b) in seg_agent.iter().zip(seg_end.iter()) {
                                        let mut s = 0i64;
                                        let mut has_na = false;
                                        if x.len() == 1 {
                                            let e = x[0];
                                            if e == NA_INT {
                                                has_na = !nr && b > a;
                                            } else {
                                                s = i64::from(e) * ((b - a) as i64);
                                            }
                                        } else {
                                            for &e in &x[a..b] {
                                                if e == NA_INT {
                                                    has_na |= !nr;
                                                } else {
                                                    s += i64::from(e);
                                                }
                                            }
                                        }
                                        if has_na {
                                            out[i] = NA_INT;
                                        } else if s.abs() > i64::from(i32::MAX) {
                                            return Ok(Err(Decline(
                                                "an integer sum outside the range",
                                            )));
                                        } else {
                                            out[i] = s as i32;
                                        }
                                        a = b;
                                    }
                                }
                                (2, Vals::Int(x) | Vals::Lgl(x)) => {
                                    if out_cols[r].is_none() {
                                        out_cols[r] = Some(OutCol::Dbl(vec![na_real; n]));
                                    }
                                    let Some(OutCol::Dbl(ref mut out)) = out_cols[r] else {
                                        return Ok(Err(Decline("summaries of different types")));
                                    };
                                    let nr = narm[r];
                                    let mut a = 0;
                                    for (&i, &b) in seg_agent.iter().zip(seg_end.iter()) {
                                        let (mut s, mut cnt, mut has_na) = (0i64, 0i64, false);
                                        if x.len() == 1 {
                                            let e = x[0];
                                            if e == NA_INT {
                                                has_na = !nr && b > a;
                                            } else {
                                                cnt = (b - a) as i64;
                                                s = i64::from(e) * cnt;
                                            }
                                        } else {
                                            for &e in &x[a..b] {
                                                if e == NA_INT {
                                                    has_na |= !nr;
                                                } else {
                                                    s += i64::from(e);
                                                    cnt += 1;
                                                }
                                            }
                                        }
                                        out[i] = if has_na {
                                            na_real
                                        } else if cnt == 0 {
                                            empty_nan_int
                                        } else {
                                            s as f64 / cnt as f64
                                        };
                                        a = b;
                                    }
                                }
                                (3 | 4, Vals::Lgl(x)) => {
                                    if out_cols[r].is_none() {
                                        out_cols[r] = Some(OutCol::Lgl(vec![NA_INT; n]));
                                    }
                                    let Some(OutCol::Lgl(ref mut out)) = out_cols[r] else {
                                        return Ok(Err(Decline("summaries of different types")));
                                    };
                                    let want = if f == 3 { 1 } else { 0 };
                                    let nr = narm[r];
                                    let mut a = 0;
                                    for (&i, &b) in seg_agent.iter().zip(seg_end.iter()) {
                                        let (hit, na) = if x.len() == 1 {
                                            let e = x[0];
                                            (b > a && e == want, b > a && e == NA_INT)
                                        } else {
                                            let seg = &x[a..b];
                                            (seg.contains(&want), seg.contains(&NA_INT))
                                        };
                                        let o = if f == 3 { hit } else { !hit };
                                        out[i] = if !nr && !hit && na {
                                            NA_INT
                                        } else {
                                            i32::from(o)
                                        };
                                        a = b;
                                    }
                                }
                                (_, Vals::Str(_)) => {
                                    return Ok(Err(Decline("a summary of strings")));
                                }
                                (3 | 4, _) => {
                                    return Ok(Err(Decline("any()/all() of other than logicals")));
                                }
                                _ => return Err(bad("pair summary fn")),
                            }
                            Ok(Ok(()))
                        },
                    )? {
                        Ok(()) => {}
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    }
                }
            }
            pj.clear();
            pd.clear();
            seg_agent.clear();
            seg_end.clear();
            Ok(Some(()))
        };

        /// Every within-radius pair of the cell buckets once, then as a CSR of ascending
        /// candidates per focal row in `scr.offsets` / `sorted_j` / `sorted_d`; the number of
        /// directed pairs.
        fn sym_csr(
            b: &Buckets,
            geo: &Geo,
            need_d: bool,
            need_pair_d: bool,
            n: usize,
            scr: &mut SymPairScratch,
        ) -> usize {
            let SymPairScratch {
                u_vec,
                v_vec,
                d_vec,
                deg,
                offsets,
                cur,
                tmp_j,
                tmp_d,
                sorted_j,
                sorted_d,
            } = scr;
            u_vec.clear();
            v_vec.clear();
            d_vec.clear();
            deg.clear();
            deg.resize(n, 0);
            let r = b.r;
            let r2 = r * r;
            let r2_hi = r2 * (1.0 + 1e-13);
            let r2_lo = r2 * (1.0 - 1e-13);
            let strict = geo.strict;
            let tx = geo.tx;
            let w_dim = geo.w;
            let nx_b = b.nx_b as isize;
            if b.is_2d {
                let ty = geo.ty;
                let h_dim = geo.h;
                let ny_b = b.ny_b as isize;
                let mut scan = |i: u32, fx: f64, fy: f64, js: &[u32], xs: &[f64], ys: &[f64]| {
                    let mut ci = 0u32;
                    for ((&j, &qx), &qy) in js.iter().zip(xs).zip(ys) {
                        let mut dx = (qx - fx).abs();
                        if tx {
                            dx = dx.min(w_dim - dx);
                        }
                        let mut dyv = (qy - fy).abs();
                        if ty {
                            dyv = dyv.min(h_dim - dyv);
                        }
                        let d2 = dx * dx + dyv * dyv;
                        if d2 > r2_hi {
                            continue;
                        }
                        let d = if !need_d && d2 < r2_lo {
                            0.0
                        } else {
                            let d = d2.sqrt();
                            if !(if strict { d < r } else { d <= r }) {
                                continue;
                            }
                            d
                        };
                        u_vec.push(i);
                        v_vec.push(j);
                        if need_pair_d {
                            d_vec.push(d);
                        }
                        deg[j as usize] += 1;
                        ci += 1;
                    }
                    deg[i as usize] += ci;
                };
                for by in 0..b.ny_b {
                    for bx in 0..b.nx_b {
                        let c1 = bx + by * b.nx_b;
                        let (s1, e1) = (b.start[c1], b.start[c1 + 1]);
                        if s1 == e1 {
                            continue;
                        }
                        for p in s1..e1 {
                            let i = b.cell_j[p];
                            let fx = b.cell_x[p];
                            let fy = b.cell_y[p];
                            scan(
                                i,
                                fx,
                                fy,
                                &b.cell_j[p + 1..e1],
                                &b.cell_x[p + 1..e1],
                                &b.cell_y[p + 1..e1],
                            );
                        }
                        for &(dcx, dcy) in &[(1isize, 0isize), (-1, 1), (0, 1), (1, 1)] {
                            let vx = bx as isize + dcx;
                            let ux = if tx {
                                vx.rem_euclid(nx_b) as usize
                            } else if vx >= 0 && vx < nx_b {
                                vx as usize
                            } else {
                                continue;
                            };
                            let vy = by as isize + dcy;
                            let uy = if ty {
                                vy.rem_euclid(ny_b) as usize
                            } else if vy >= 0 && vy < ny_b {
                                vy as usize
                            } else {
                                continue;
                            };
                            let c2 = ux + uy * b.nx_b;
                            let (s2, e2) = (b.start[c2], b.start[c2 + 1]);
                            if s2 == e2 {
                                continue;
                            }
                            for p in s1..e1 {
                                let i = b.cell_j[p];
                                let fx = b.cell_x[p];
                                let fy = b.cell_y[p];
                                scan(
                                    i,
                                    fx,
                                    fy,
                                    &b.cell_j[s2..e2],
                                    &b.cell_x[s2..e2],
                                    &b.cell_y[s2..e2],
                                );
                            }
                        }
                    }
                }
            } else {
                for bx in 0..b.nx_b {
                    let (s1, e1) = (b.start[bx], b.start[bx + 1]);
                    if s1 == e1 {
                        continue;
                    }
                    for p in s1..e1 {
                        let i = b.cell_j[p];
                        let fx = b.cell_x[p];
                        for q in (p + 1)..e1 {
                            let mut dx = (b.cell_x[q] - fx).abs();
                            if tx {
                                dx = dx.min(w_dim - dx);
                            }
                            if !(if strict { dx < r } else { dx <= r }) {
                                continue;
                            }
                            let j = b.cell_j[q];
                            u_vec.push(i);
                            v_vec.push(j);
                            if need_pair_d {
                                d_vec.push(dx);
                            }
                            deg[i as usize] += 1;
                            deg[j as usize] += 1;
                        }
                    }
                    let vx = bx as isize + 1;
                    let ux = if tx {
                        Some(vx.rem_euclid(nx_b) as usize)
                    } else if vx < nx_b {
                        Some(vx as usize)
                    } else {
                        None
                    };
                    if let Some(ux) = ux {
                        let (s2, e2) = (b.start[ux], b.start[ux + 1]);
                        if s2 < e2 {
                            for p in s1..e1 {
                                let i = b.cell_j[p];
                                let fx = b.cell_x[p];
                                for q in s2..e2 {
                                    let mut dx = (b.cell_x[q] - fx).abs();
                                    if tx {
                                        dx = dx.min(w_dim - dx);
                                    }
                                    if !(if strict { dx < r } else { dx <= r }) {
                                        continue;
                                    }
                                    let j = b.cell_j[q];
                                    u_vec.push(i);
                                    v_vec.push(j);
                                    if need_pair_d {
                                        d_vec.push(dx);
                                    }
                                    deg[i as usize] += 1;
                                    deg[j as usize] += 1;
                                }
                            }
                        }
                    }
                }
            }

            offsets.clear();
            offsets.resize(n + 1, 0);
            for i in 0..n {
                offsets[i + 1] = offsets[i] + deg[i] as usize;
            }
            let total = offsets[n];
            if total == 0 {
                return 0;
            }

            // Pass A: scatter undirected edges into tmp CSR.
            cur.clear();
            cur.extend_from_slice(&offsets[..n]);
            tmp_j.clear();
            tmp_j.resize(total, 0);
            sorted_j.clear();
            sorted_j.resize(total, 0);
            if need_pair_d {
                tmp_d.clear();
                tmp_d.resize(total, 0.0);
                sorted_d.clear();
                sorted_d.resize(total, 0.0);
            }
            for (k, (&u, &v)) in u_vec.iter().zip(v_vec.iter()).enumerate() {
                let (ui, vi) = (u as usize, v as usize);
                let du = cur[ui];
                cur[ui] = du + 1;
                tmp_j[du] = v;
                let dv = cur[vi];
                cur[vi] = dv + 1;
                tmp_j[dv] = u;
                if need_pair_d {
                    let d = d_vec[k];
                    tmp_d[du] = d;
                    tmp_d[dv] = d;
                }
            }

            // Pass B: single CSR transpose yields ascending candidate indices per focal row.
            cur.copy_from_slice(&offsets[..n]);
            for i in 0..n {
                let iu = i as u32;
                for p in offsets[i]..offsets[i + 1] {
                    let j = tmp_j[p] as usize;
                    let dst = cur[j];
                    cur[j] = dst + 1;
                    sorted_j[dst] = iu;
                    if need_pair_d {
                        sorted_d[dst] = tmp_d[p];
                    }
                }
            }

            total
        }

        let sym_buckets = if pair_mode
            && !has_dx_dy
            && excl_on
            && excl_ref.is_none()
            && !cp.dist_has_rest
            && !has_cand_mask
            && n <= u32::MAX as usize
        {
            match &spatial {
                SpatialIndex::Buckets(b)
                    if b.all_finite && b.nx_b >= 3 && (!b.is_2d || b.ny_b >= 3) =>
                {
                    Some(b)
                }
                _ => None,
            }
        } else {
            None
        };

        if let Some(b) = sym_buckets {
            let need_pair_d = cp.rules_need_dist;
            let res: savvy::Result<Option<()>> = SYM_SCRATCH.with(|cell| {
                let mut scr = cell.borrow_mut();
                let total = sym_csr(b, &geo, need_d, need_pair_d, n, &mut scr);
                if total == 0 {
                    return Ok(None);
                }
                any_rows = true;
                let SymPairScratch {
                    offsets,
                    sorted_j,
                    sorted_d,
                    ..
                } = &mut *scr;
                let (nth, bsz) = block_plan(n, total);
                if nth > 1 && n_expr_rules > 0 && fns.iter().all(|&f| f <= 2) {
                    // SAFETY: reading a static of R's (R_NaN).
                    let nan = unsafe { rapi::R_NaN };
                    let inp = CsrIn {
                        cand: &cand,
                        own: &own,
                        rest: &rest,
                        fns,
                        narm,
                        need_dist: need_pair_d,
                        offsets,
                        sorted_j,
                        sorted_d,
                        na_real,
                        nan,
                    };
                    if let Some(cols) = csr_threaded(prog, &inp, &mut seen, n, nth, bsz) {
                        for (r, c) in cols.into_iter().enumerate() {
                            if let Some(c) = c {
                                out_cols[r] = Some(OutCol::Dbl(c));
                            } else if let Some(OutCol::Int(ref mut o)) = out_cols[r] {
                                for (f, w) in offsets.windows(2).enumerate() {
                                    o[f] = (w[1] - w[0]) as i32;
                                }
                            }
                        }
                        return Ok(Some(()));
                    }
                    seen.fill(false);
                }
                for f in 0..n {
                    let (s, e) = (offsets[f], offsets[f + 1]);
                    if s == e {
                        continue;
                    }
                    seen[f] = true;
                    seg_agent.push(f);
                    if need_pair_d {
                        pd.extend_from_slice(&sorted_d[s..e]);
                    }
                    pj.extend(sorted_j[s..e].iter().map(|&j| j as usize));
                    seg_end.push(pj.len());
                    if pj.len() >= 512
                        && flush_chunk(
                            &mut pj,
                            &mut pd,
                            &mut seg_agent,
                            &mut seg_end,
                            &mut out_cols,
                        )?
                        .is_none()
                    {
                        return Ok(None);
                    }
                }
                Ok(Some(()))
            });
            if res?.is_none() {
                if !any_rows {
                    return decline("nobody has a neighbour");
                }
                return Ok(None);
            }
        } else {
            for i in 0..n {
                kept.clear();
                kd.clear();
                kept_kd.clear();
                if has_spatial {
                    if need_sort && need_d {
                        visit_spatial_i(
                            &spatial,
                            coord_xy.as_ref(),
                            &geo,
                            true,
                            i,
                            excl_on,
                            excl_ref,
                            |j, d| kept_kd.push((j, d)),
                        );
                        kept_kd.sort_unstable_by_key(|&(j, _)| j);
                        for &(j, d) in &kept_kd {
                            kept.push(j);
                            kd.push(d);
                        }
                    } else if need_sort {
                        visit_spatial_i(
                            &spatial,
                            coord_xy.as_ref(),
                            &geo,
                            false,
                            i,
                            excl_on,
                            excl_ref,
                            |j, _| kept.push(j),
                        );
                        kept.sort_unstable();
                    } else {
                        visit_spatial_i(
                            &spatial,
                            coord_xy.as_ref(),
                            &geo,
                            need_d,
                            i,
                            excl_on,
                            excl_ref,
                            |j, d| {
                                kept.push(j);
                                if need_d {
                                    kd.push(d);
                                }
                            },
                        );
                    }
                    if !kept.is_empty() && cp.dist_has_rest {
                        let kn = kept.len();
                        let keep = match prog.compute_one(
                            0,
                            &build_at(i, Some(&kept), Some(&kd), &coord_xy),
                            kn,
                        )? {
                            Ok(v) => v,
                            Err(d) => {
                                expr::note_decline(&d);
                                return Ok(None);
                            }
                        };
                        match &keep {
                            Vals::Lgl(x) if x.len() == kn => {
                                let mut w = 0;
                                for idx in 0..kn {
                                    if x[idx] == 1 {
                                        kept[w] = kept[idx];
                                        if need_d {
                                            kd[w] = kd[idx];
                                        }
                                        w += 1;
                                    }
                                }
                                kept.truncate(w);
                                if need_d {
                                    kd.truncate(w);
                                }
                            }
                            Vals::Lgl(x) if x.len() == 1 => {
                                if x[0] != 1 {
                                    kept.clear();
                                    kd.clear();
                                }
                            }
                            _ => return decline("a within that is not a condition (R's error)"),
                        }
                    }
                } else {
                    let keep = match prog.compute_one(0, &build_at(i, None, None, &coord_xy), n)? {
                        Ok(v) => v,
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    };
                    match &keep {
                        Vals::Lgl(x) if x.len() == n => kept.extend((0..n).filter(|&j| x[j] == 1)),
                        Vals::Lgl(x) if x.len() == 1 => {
                            if x[0] == 1 {
                                kept.extend(0..n);
                            }
                        }
                        _ => return decline("a within that is not a condition (R's error)"),
                    }
                }
                if kept.is_empty() {
                    if !pair_mode {
                        for v in vals.iter_mut() {
                            v.push(None);
                        }
                    }
                    continue;
                }
                any_rows = true;
                if pair_mode {
                    seen[i] = true;
                    seg_agent.push(i);
                    if cp.rules_need_dist {
                        if has_spatial {
                            pd.extend_from_slice(&kd);
                        } else {
                            let (cx, cy) = coord_xy.as_ref().ok_or_else(|| bad("pair xy"))?;
                            let fy = cy.as_ref().map(|y| y[i]);
                            pd.extend(kept.iter().map(|&j| {
                                let yj = cy.as_ref().map(|y| y[j]);
                                space_dist_pair(cx[j], yj, cx[i], fy, &cp.dims, &cp.torus)
                            }));
                        }
                    }
                    pj.extend_from_slice(&kept);
                    seg_end.push(pj.len());
                    if pj.len() >= 512
                        && flush_chunk(
                            &mut pj,
                            &mut pd,
                            &mut seg_agent,
                            &mut seg_end,
                            &mut out_cols,
                        )?
                        .is_none()
                    {
                        return Ok(None);
                    }
                    continue;
                }
                let dists_arg = if has_spatial && need_d {
                    Some(&kd[..])
                } else {
                    None
                };
                let ins = build_at(i, Some(&kept), dists_arg, &coord_xy);
                let m = kept.len();
                let mut p = 1;
                for (r, &f) in fns.iter().enumerate() {
                    if f == 0 {
                        vals[r].push(Some(Vals::Int(Cow::Owned(vec![m as i32]))));
                        continue;
                    }
                    let v = match prog.compute_one(p, &ins, m)? {
                        // an aggregate's argument is elementwise (a summary: as it is)
                        Ok(v) if f < 5 => recycle(v, m),
                        Ok(v) => v,
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    };
                    p += 1;
                    let out: Vals<'static> = if f < 5 {
                        match summarise(f, narm[r], &v, 0, m, na_real, empty_nan_dbl, empty_nan_int)
                        {
                            Ok(o) => o.vals(),
                            Err(why) => return decline(why),
                        }
                    } else {
                        if v.len() != 1 {
                            return decline("a summary of other than one value");
                        }
                        expr::owned(v)
                    };
                    vals[r].push(Some(out));
                }
            }
        }
        if !any_rows {
            return decline("nobody has a neighbour");
        }
        if pair_mode {
            if flush_chunk(
                &mut pj,
                &mut pd,
                &mut seg_agent,
                &mut seg_end,
                &mut out_cols,
            )?
            .is_none()
            {
                return Ok(None);
            }
            let cols = out_cols
                .into_iter()
                .map(|o| o.ok_or_else(|| bad("pair values")).map(OutCol::into_vals))
                .collect::<savvy::Result<Vec<_>>>()?;
            (cols, seen)
        } else {
            // each rule's values, `NA` where nobody was kept (0 for a bare `n()`)
            let mut cols_out: Vec<Vals<'static>> = Vec::with_capacity(nr);
            for (r, vs) in vals.iter().enumerate() {
                let first = vs
                    .iter()
                    .flatten()
                    .next()
                    .ok_or_else(|| bad("cross values"))?;
                let rk = rank(first);
                if vs.iter().flatten().any(|v| rank(v) != rk) {
                    return decline("summaries of different types");
                }
                let col = match first {
                    Vals::Lgl(_) | Vals::Int(_) => {
                        let fill = if fns[r] == 0 { 0 } else { NA_INT };
                        let d: Vec<i32> = vs
                            .iter()
                            .map(|v| match v {
                                Some(Vals::Lgl(x) | Vals::Int(x)) => x[0],
                                _ => fill,
                            })
                            .collect();
                        if matches!(first, Vals::Lgl(_)) {
                            Vals::Lgl(Cow::Owned(d))
                        } else {
                            Vals::Int(Cow::Owned(d))
                        }
                    }
                    Vals::Dbl(_) => Vals::Dbl(Cow::Owned(
                        vs.iter()
                            .map(|v| match v {
                                Some(Vals::Dbl(x)) => x[0],
                                _ => na_real,
                            })
                            .collect(),
                    )),
                    Vals::Str(_) => Vals::Str(Cow::Owned(
                        vs.iter()
                            .map(|v| match v {
                                Some(Vals::Str(x)) => x[0],
                                _ => na_str,
                            })
                            .collect(),
                    )),
                };
                cols_out.push(col);
            }
            let seen = vals[0].iter().map(Option::is_some).collect();
            (cols_out, seen)
        }
    };
    for (r, v) in cols_out.iter_mut().enumerate() {
        if let Some(c) = cp.post_add.get(r).copied().flatten() {
            match v {
                Vals::Dbl(x) => {
                    let sl = x.to_mut();
                    for (i, e) in sl.iter_mut().enumerate() {
                        if seen_all[i] && !e.is_nan() {
                            *e += c;
                        }
                    }
                }
                Vals::Int(x) | Vals::Lgl(x) => {
                    let mut d = vec![na_real; n];
                    for i in 0..n {
                        if seen_all[i] && x[i] != NA_INT {
                            d[i] = f64::from(x[i]) + c;
                        }
                    }
                    *v = Vals::Dbl(Cow::Owned(d));
                }
                Vals::Str(_) => return decline("numeric offset on string summary"),
            }
        }
    }
    let single = sizes.len() == 1;
    let mut writes = Vec::with_capacity(cols_out.len() * sizes.len());
    for (r, v) in cols_out.into_iter().enumerate() {
        let t = gp.targets[r];
        let mut start = 0;
        let mut v_opt = Some(v);
        for (g, &sz) in sizes.iter().enumerate() {
            if sz == 0 {
                continue;
            }
            let col = if single {
                v_opt.take().unwrap()
            } else {
                let rows_g: Vec<usize> = (start..start + sz).collect();
                expr::owned(tidyabm_core::expr::take(v_opt.as_ref().unwrap(), &rows_g))
            };
            let miss_g: Vec<bool> = if plan.nb_default.is_some() {
                (start..start + sz).map(|i| !seen_all[i]).collect()
            } else {
                Vec::new()
            };
            start += sz;
            let Some(col) = apply_nb_default(col, &miss_g, plan.nb_default)? else {
                return decline("a .default that cannot be applied natively");
            };
            writes.push((g, t, col, sz));
        }
    }
    Ok(Some(commit_nb_cols(st, gi, groups, writes)?))
}

/// One agent's summary: a double, an integer or a logical (R's int coding)
#[derive(Clone, Copy)]
enum One {
    D(f64),
    I(i32),
    L(i32),
}

impl One {
    fn vals(self) -> Vals<'static> {
        use std::borrow::Cow;
        match self {
            One::D(x) => Vals::Dbl(Cow::Owned(vec![x])),
            One::I(x) => Vals::Int(Cow::Owned(vec![x])),
            One::L(x) => Vals::Lgl(Cow::Owned(vec![x])),
        }
    }
}

/// One focal agent's summary (`f`: 1 `sum`, 2 `mean`, 3 `any`, 4 `all`) of the
/// elementwise values `v[a..b]` over its neighbours, as R gives it; `Err` is why
/// the step declines.
#[allow(clippy::too_many_arguments)]
fn summarise(
    f: u8,
    narm: bool,
    v: &Vals,
    a: usize,
    b: usize,
    na_real: f64,
    empty_nan_dbl: f64,
    empty_nan_int: f64,
) -> Result<One, &'static str> {
    use tidyabm_core::sample::NA_INT;
    Ok(match f {
        1 | 2 => match v {
            Vals::Dbl(x) => {
                let x = &x[a..b];
                let mut s = 0.0f64;
                let mut cnt = 0i32;
                for &e in x {
                    if !(narm && e.is_nan()) {
                        s += e;
                        cnt += 1;
                    }
                }
                if f == 1 {
                    One::D(s)
                } else if cnt == 0 {
                    One::D(empty_nan_dbl)
                } else {
                    let mut mean = s / f64::from(cnt);
                    if mean.is_finite() {
                        let mut resid = 0.0f64;
                        for &e in x {
                            if !(narm && e.is_nan()) {
                                resid += e - mean;
                            }
                        }
                        mean += resid / f64::from(cnt);
                    }
                    One::D(mean)
                }
            }
            Vals::Lgl(x) | Vals::Int(x) => {
                let (mut s, mut cnt, mut has_na) = (0i64, 0i64, false);
                for &e in &x[a..b] {
                    if e == NA_INT {
                        has_na |= !narm;
                    } else {
                        s += i64::from(e);
                        cnt += 1;
                    }
                }
                if f == 1 {
                    if has_na {
                        One::I(NA_INT)
                    } else if s.abs() > i64::from(i32::MAX) {
                        return Err("an integer sum outside the range");
                    } else {
                        One::I(s as i32)
                    }
                } else if has_na {
                    One::D(na_real)
                } else if cnt == 0 {
                    One::D(empty_nan_int)
                } else {
                    One::D(s as f64 / cnt as f64)
                }
            }
            Vals::Str(_) => return Err("a summary of strings"),
        },
        _ => {
            let Vals::Lgl(x) = v else {
                return Err("any()/all() of other than logicals");
            };
            let x = &x[a..b];
            let want = if f == 3 { 1 } else { 0 };
            let hit = x.contains(&want);
            let na = x.contains(&NA_INT);
            let o = if f == 3 { hit } else { !hit };
            One::L(if !narm && !hit && na {
                NA_INT
            } else {
                o as i32
            })
        }
    })
}

/// Network `any()`/`all()` natively ([network_view()] then
/// [neighbour_aggregate()]): each agent's neighbours read from
/// `state$nb_cache$nb` when the cache is the current edges' (else R builds
/// it); `NA` for an agent with none. The cache is left as it is, as R leaves a
/// current one.
fn exec_nb_anyall(plan: &Plan, nb: &NbPlan, st: SEXP) -> savvy::Result<Option<H>> {
    use tidyabm_core::sample::NA_INT;
    // SAFETY: reading a static of R's.
    let nil = unsafe { rapi::R_NilValue };
    let ef_bytes = if nb.efield == nil {
        b"edges".as_slice()
    } else {
        bytes(nb.efield)
    };
    let cn_bytes = bytes(nb.cache_name);
    if cn_bytes == b"nb_cache" {
        if let Some(si) = find_str(st, b"stale_draws")? {
            if elt(st, si) != nil {
                return decline("stale draws");
            }
        }
    }
    let Some(e) = find_str(st, ef_bytes)?.map(|i| elt(st, i)) else {
        return decline("no network (R's error)");
    };
    if e == nil || len(e) != 2 {
        return decline("edges with columns besides from and to");
    }
    let en = names_of(e)?;
    if bytes(en[0]) != b"from" || bytes(en[1]) != b"to" {
        return decline("edges with columns besides from and to");
    }
    let (ec_f, ec_t) = (elt(e, 0), elt(e, 1));
    if !st_all_bare(&[ec_f, ec_t])? {
        return decline("edges with attributes");
    }
    let (Some(ef), Some(et)) = (
        store::numbers_of::<i32>(ec_f, INTSXP)?,
        store::numbers_of::<i32>(ec_t, INTSXP)?,
    ) else {
        return decline("edges that are not integers");
    };
    if ef.len() != et.len() {
        return decline("malformed edges");
    }
    let cache_state = check_nb_cache(st, cn_bytes, e, ec_f, ec_t, ef, et)?;
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    // the agents' ids stacked over the groups (after a birth or a death they
    // are no longer the row numbers)
    let mut ids: Vec<&[i32]> = Vec::with_capacity(len(groups));
    for k in 0..len(groups) {
        let g = elt(groups, k);
        let Some(j) = find_str(g, b".id")? else {
            return decline("a group without ids");
        };
        let Some(x) = store::numbers_of::<i32>(elt(g, j), INTSXP)? else {
            return decline("ids that are not integers");
        };
        ids.push(x);
    }
    let all_ids: Vec<i32> = ids.concat();
    let n = all_ids.len();
    let at = IdIndex::new(&all_ids);
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
    for &c in &gp.cols {
        match stacked_col(groups, c)? {
            Some(v) => ins.push(v),
            None => return decline("a column of another kind"),
        }
    }
    let mut xs = Vec::new();
    if !read_globals(st, &gp.globs, &mut xs)? {
        return decline("a global not found");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    if !read_scope(&svals, &gp.scope, &mut xs)? {
        return decline("a formula-environment value not found");
    }
    let Some(more) = inputs(&xs)? else {
        return decline("a global or scope value of an unsupported type");
    };
    if more.iter().any(|v| v.len() != 1) {
        return decline("a global or scope value of more than one element");
    }
    ins.extend(more);
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let res = match prog.compute(ins, n, n)? {
        Ok(r) => r,
        Err(d) => {
            expr::note_decline(&d);
            return Ok(None);
        }
    };
    // both endpoints among the agents, as row positions; every edge counts both ways
    let (rf, rt) = (at.rows_of(ef), at.rows_of(et));
    let mut seen_any = vec![false; n];
    for (&f, &t) in rf.iter().zip(&rt) {
        if f != NO_ROW && t != NO_ROW {
            seen_any[f as usize] = true;
            seen_any[t as usize] = true;
        }
    }
    let mut vals: Vec<Vals> = Vec::with_capacity(res.len());
    for (r, x) in res.into_iter().enumerate() {
        let x = recycle(x, n);
        let Vals::Lgl(x) = &x else {
            return decline("any()/all() of other than logicals");
        };
        let want = if nb.anyall[r] == 1 { 1 } else { 0 };
        // what an agent tells its neighbours: 1 the value sought, 2 `NA`
        let says: Vec<u8> = x
            .iter()
            .map(|&v| u8::from(v == want) | (u8::from(v == NA_INT) << 1))
            .collect();
        let mut heard = vec![0u8; n];
        for (&f, &t) in rf.iter().zip(&rt) {
            if f != NO_ROW && t != NO_ROW {
                heard[f as usize] |= says[t as usize];
                heard[t as usize] |= says[f as usize];
            }
        }
        let out: Vec<i32> = (0..n)
            .map(|i| {
                let hit = heard[i] & 1 != 0;
                if !seen_any[i] || (!nb.narm[r] && !hit && heard[i] & 2 != 0) {
                    NA_INT
                } else {
                    i32::from(hit == (want == 1))
                }
            })
            .collect();
        vals.push(Vals::Lgl(std::borrow::Cow::Owned(out)));
    }
    let mut writes = Vec::with_capacity(nb.targets.len() * ids.len());
    let mut start = 0;
    for (k, gids) in ids.iter().enumerate() {
        if gids.is_empty() {
            continue;
        }
        let span = start..start + gids.len();
        start = span.end;
        let miss_g: Vec<bool> = seen_any[span.clone()].iter().map(|&s| !s).collect();
        for (r, &t) in nb.targets.iter().enumerate() {
            let Vals::Lgl(d) = &vals[r] else {
                return Err(bad("an any/all value"));
            };
            let v = Vals::Lgl(std::borrow::Cow::Owned(d[span.clone()].to_vec()));
            let Some(v) = apply_nb_default(v, &miss_g, plan.nb_default)? else {
                return decline("a .default that cannot be applied natively");
            };
            writes.push((k, t, v, gids.len()));
        }
    }
    let st2 = commit_nb_cols(st, gi, groups, writes)?;
    let cache = match cache_state {
        NbCacheState::Current => return Ok(Some(st2)),
        NbCacheState::ReuseNb(nb_s) => nb_cache_wrap(e, nb_s)?,
        NbCacheState::Rebuild => nb_cache_of(e, &[ef, et].concat(), &[et, ef].concat(), ef.len())?,
    };
    private_remove(e);
    Ok(Some(set_named(st2.get(), nb.cache_name, cache.get())?))
}

enum NbCacheState {
    /// `state[[cname]]$edges` is identical to `e`: leave the cache untouched.
    Current,
    /// `edges` changed (e.g. `.draw_*` columns) while `(from, to)` stayed
    /// identical: reuse `state[[cname]]$nb` inside a fresh `list(edges, nb)`.
    ReuseNb(SEXP),
    /// Build both `nb` and `list(edges, nb)`.
    Rebuild,
}

/// Inspect `state[[cn_bytes]]` against bare integer edge columns `(ec_f, ec_t)`.
fn check_nb_cache(
    st: SEXP,
    cn_bytes: &[u8],
    e: SEXP,
    ec_f: SEXP,
    ec_t: SEXP,
    ef: &[i32],
    et: &[i32],
) -> savvy::Result<NbCacheState> {
    let nil = rapi_nil();
    let Some(ci) = find_str(st, cn_bytes)? else {
        return Ok(NbCacheState::Rebuild);
    };
    let c = elt(st, ci);
    if c == nil {
        return Ok(NbCacheState::Rebuild);
    }
    let Some(ce) = find_str(c, b"edges")?.map(|j| elt(c, j)) else {
        return Ok(NbCacheState::Rebuild);
    };
    if ce == e {
        return Ok(NbCacheState::Current);
    }
    // SAFETY: main thread; both `ce` and `e` are protected by `st`.
    let same = unsafe { rapi::protect_value(0, move || rapi::R_compute_identical(ce, e, 16)) }?;
    if same != 0 {
        return Ok(NbCacheState::Current);
    }
    let Some(nb_s) = find_str(c, b"nb")?.map(|j| elt(c, j)) else {
        return Ok(NbCacheState::Rebuild);
    };
    if nb_s == nil || ce == nil {
        return Ok(NbCacheState::Rebuild);
    }
    // SAFETY: reading type tags of protected SEXPs `nb_s` and `ce`.
    let (nb_tp, ce_tp) = unsafe { (rapi::TYPEOF(nb_s), rapi::TYPEOF(ce)) };
    if nb_tp != VECSXP || ce_tp != VECSXP {
        return Ok(NbCacheState::Rebuild);
    }
    let m = ef.len();
    let want_cols = if m == 0 { 2 } else { 4 };
    if len(nb_s) != want_cols || rows(nb_s) != Some(2 * m) {
        return Ok(NbCacheState::Rebuild);
    }
    let (Some(cfi), Some(cti)) = (find_str(ce, b"from")?, find_str(ce, b"to")?) else {
        return Ok(NbCacheState::Rebuild);
    };
    let (cf, ct) = (elt(ce, cfi), elt(ce, cti));
    if cf == ec_f && ct == ec_t {
        return Ok(NbCacheState::ReuseNb(nb_s));
    }
    if st_all_bare(&[cf, ct])?
        && store::numbers_of::<i32>(cf, INTSXP)? == Some(ef)
        && store::numbers_of::<i32>(ct, INTSXP)? == Some(et)
    {
        return Ok(NbCacheState::ReuseNb(nb_s));
    }
    Ok(NbCacheState::Rebuild)
}

/// `list(edges = e, nb = nb)`.
fn nb_cache_wrap(e: SEXP, nb: SEXP) -> savvy::Result<H> {
    // SAFETY: main thread; `e` and `nb` are protected by the caller; the list
    // and its names are protected while built.
    unsafe {
        build(move || {
            let l = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, 2));
            rapi::SET_VECTOR_ELT(l, 0, e);
            rapi::SET_VECTOR_ELT(l, 1, nb);
            let nm = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 2));
            rapi::SET_STRING_ELT(nm, 0, rapi::Rf_mkChar(c"edges".as_ptr()));
            rapi::SET_STRING_ELT(nm, 1, rapi::Rf_mkChar(c"nb".as_ptr()));
            rapi::Rf_setAttrib(l, rapi::R_NamesSymbol, nm);
            rapi::Rf_unprotect(2);
            l
        })
    }
}

/// `list(edges = e, nb = neighbour_table(e))`: the table `.id`, `.neighbour`
/// (every edge both ways round), `.edge` and `.forward`, or just the first two
/// for no edges, as `tibble::new_tibble()` makes it.
fn nb_cache_of(e: SEXP, focal: &[i32], nbr: &[i32], m: usize) -> savvy::Result<H> {
    use std::borrow::Cow;
    let n2 = focal.len();
    let ncol = if m == 0 { 2 } else { 4 };
    let mut hold = OwnedListSexp::new(ncol, false)?;
    hold.set_value(0, expr::to_r(&Vals::Int(Cow::Borrowed(focal)), n2)?)?;
    hold.set_value(1, expr::to_r(&Vals::Int(Cow::Borrowed(nbr)), n2)?)?;
    if m > 0 {
        let edge: Vec<i32> = (1..=m as i32).chain(1..=m as i32).collect();
        let fwd: Vec<i32> = std::iter::repeat(1)
            .take(m)
            .chain(std::iter::repeat(0).take(m))
            .collect();
        hold.set_value(2, expr::to_r(&Vals::Int(Cow::Owned(edge)), n2)?)?;
        hold.set_value(3, expr::to_r(&Vals::Lgl(Cow::Owned(fwd)), n2)?)?;
    }
    let names: [&std::ffi::CStr; 4] = [c".id", c".neighbour", c".edge", c".forward"];
    let tbl = tbl_frame_named(hold.inner(), &names[..ncol], n2)?;
    let tp = tbl.get();
    if n2 == 0 {
        // a tibble of no rows has the row names `integer(0)`
        // SAFETY: main thread; `tp` is kept by `tbl`; the new vector is
        // protected until set.
        unsafe {
            rapi::protect(move || {
                let rn = rapi::Rf_protect(rapi::Rf_allocVector(INTSXP, 0));
                rapi::Rf_setAttrib(tp, rapi::Rf_install(c"row.names".as_ptr()), rn);
                rapi::Rf_unprotect(1);
            })
        }?;
    }
    nb_cache_wrap(e, tp)
}

/// `abm_neighbours()` over a network natively:
/// each rule's column stacked over the groups, folded over each agent's
/// neighbours in `nb_fold()`'s order, written to every group (by `.id` when
/// there are several), and `state$nb_cache` set as R sets it.
pub(super) fn exec_nb(plan: &Plan, nb: &NbPlan, st: SEXP) -> savvy::Result<Option<H>> {
    if nb.anyall.iter().any(|&a| a != 0) {
        return exec_nb_anyall(plan, nb, st);
    }
    // SAFETY: reading a static of R's.
    let nil = unsafe { rapi::R_NilValue };
    if let Some(ri) = find_str(st, b"relations")? {
        if len(elt(st, ri)) > 0 {
            return decline("a relation");
        }
    }
    if let Some(si) = find_str(st, b"stale_draws")? {
        if elt(st, si) != nil {
            return decline("stale draws");
        }
    }
    match find_str(st, b"edges")? {
        Some(ei) if elt(st, ei) == nb.edges => {}
        _ => return decline("edges changed"),
    }
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let ng = len(groups);
    let Some((n, ids)) = ids_are_rows(groups)? else {
        return decline("ids that are not the row numbers");
    };
    if n == 0 || n != nb.n {
        return decline("a population of another size");
    }
    let mut cols: Vec<&[i32]> = Vec::with_capacity(nb.cols.len());
    for &c in &nb.cols {
        cols.push(store::numbers_of::<i32>(c, INTSXP)?.ok_or_else(|| bad("nb index"))?);
    }
    let cnt = store::numbers_of::<i32>(nb.cnt, INTSXP)?.ok_or_else(|| bad("nb counts"))?;
    // SAFETY: reading a static of R's (its NA_real_, not a Rust constant).
    let na = unsafe { rapi::R_NaReal };
    // each rule's argument over the agents (columns stacked, one-value globals
    // and formula-environment values), as `neighbour_fast()` evaluates it
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
    for &c in &gp.cols {
        match stacked_col(groups, c)? {
            Some(v) => ins.push(v),
            None => return decline("a column of another kind"),
        }
    }
    let mut xs = Vec::new();
    if !read_globals(st, &gp.globs, &mut xs)? {
        return decline("a global not found");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    if !read_scope(&svals, &gp.scope, &mut xs)? {
        return decline("a formula-environment value not found");
    }
    let Some(more) = inputs(&xs)? else {
        return decline("a global or scope value of an unsupported type");
    };
    if more.iter().any(|v| v.len() != 1) {
        return decline("a global or scope value of more than one element");
    }
    ins.extend(more);
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let res = match prog.compute(ins, n, n)? {
        Ok(r) => r,
        Err(d) => {
            expr::note_decline(&d);
            return Ok(None);
        }
    };
    let mut vals: Vec<Vals<'static>> = Vec::with_capacity(res.len());
    for (r, x) in res.into_iter().enumerate() {
        // a one-value argument stands for every agent (`rep(x, n)`)
        let x = if x.len() == 1 && n != 1 {
            tidyabm_core::expr::take(&x, &vec![0; n])
        } else {
            x
        };
        let x = Some(x);
        let folded = match x {
            Some(Vals::Dbl(x)) => tidyabm_core::neighbours::nb_fold(nb.mean[r], &x, &cols, cnt, na)
                .map(|v| Vals::Dbl(std::borrow::Cow::Owned(v))),
            Some(Vals::Int(x) | Vals::Lgl(x)) => {
                tidyabm_core::neighbours::nb_fold_int(nb.mean[r], &x, &cols, cnt, na).map(|v| {
                    match v {
                        Ok(s) => Vals::Int(std::borrow::Cow::Owned(s)),
                        Err(m) => Vals::Dbl(std::borrow::Cow::Owned(m)),
                    }
                })
            }
            _ => return decline("a column that is not a number"),
        };
        let miss_all: Vec<bool> = if plan.nb_default.is_some() {
            cnt.iter().map(|&c| c == 0).collect()
        } else {
            Vec::new()
        };
        match folded {
            Some(v) => {
                let v = if plan.nb_default.is_some() {
                    match apply_nb_default(v, &miss_all, plan.nb_default)? {
                        Some(v2) => v2,
                        None => return decline("a .default that cannot be applied natively"),
                    }
                } else {
                    v
                };
                vals.push(v);
            }
            None => return decline("a neighbourhood that meets NA or NaN"),
        }
    }
    // commit
    let mut writes = Vec::with_capacity(nb.targets.len() * ids.len());
    if ng == 1 {
        let sz = ids[0].len();
        if sz > 0 {
            for (v, &t) in vals.into_iter().zip(&nb.targets) {
                writes.push((0, t, v, sz));
            }
        }
    } else {
        for (k, gids) in ids.iter().enumerate() {
            if gids.is_empty() {
                continue;
            }
            for (r, &t) in nb.targets.iter().enumerate() {
                let pick = |id: &i32| *id as usize - 1;
                let v = match &vals[r] {
                    Vals::Dbl(d) => Vals::Dbl(std::borrow::Cow::Owned(
                        gids.iter().map(|id| d[pick(id)]).collect(),
                    )),
                    Vals::Int(d) => Vals::Int(std::borrow::Cow::Owned(
                        gids.iter().map(|id| d[pick(id)]).collect(),
                    )),
                    Vals::Lgl(d) => Vals::Lgl(std::borrow::Cow::Owned(
                        gids.iter().map(|id| d[pick(id)]).collect(),
                    )),
                    Vals::Str(_) => return Err(bad("a string fold")),
                };
                writes.push((k, t, v, gids.len()));
            }
        }
    }
    let st2 = commit_nb_cols(st, gi, groups, writes)?;
    Ok(Some(set_named(st2.get(), nb.cache_name, nb.cache)?))
}

/// Network `abm_neighbours()` over the `(focal, neighbour)` view
/// `own_<col>`, edge-draw columns `<name>`/`<name>_back`, `na.rm`, mixed
/// `n()`/`sum()`/`mean()`/`any()`/`all()`, [network_view()] + [neighbour_aggregate()]).
pub(super) fn exec_nb_view(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let nbv = plan.nbv.as_ref().ok_or_else(|| bad("no nbv"))?;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let nil = rapi_nil();
    let ef_bytes = if nbv.efield == nil {
        b"edges".as_slice()
    } else {
        bytes(nbv.efield)
    };
    let cn_bytes = if nbv.cache_name == nil {
        b"nb_cache".as_slice()
    } else {
        bytes(nbv.cache_name)
    };
    let is_rel = nbv.rel_name.is_some();
    if !is_rel && cn_bytes == b"nb_cache" {
        if let Some(si) = find_str(st, b"stale_draws")? {
            if elt(st, si) != nil {
                return decline("stale draws");
            }
        }
    }
    let e = if let Some(rn) = nbv.rel_name {
        let Some(ri) = find_str(st, b"relations")? else {
            return decline("no relations");
        };
        let rels_s = elt(st, ri);
        if rels_s == nil {
            return decline("no relations");
        }
        let Some(rk) = find(names_of(rels_s)?, rn) else {
            return decline("relation not found");
        };
        let rel = elt(rels_s, rk);
        let Some(ei) = find_str(rel, b"edges")? else {
            return decline("relation without edges");
        };
        elt(rel, ei)
    } else {
        let Some(e) = find_str(st, ef_bytes)?.map(|i| elt(st, i)) else {
            return decline("no network (R's error)");
        };
        if e == nil {
            return decline("no network (R's error)");
        }
        e
    };
    let (Some(fi_col), Some(ti_col)) = (find_str(e, b"from")?, find_str(e, b"to")?) else {
        return decline("edges without from/to");
    };
    let (ec_f, ec_t) = (elt(e, fi_col), elt(e, ti_col));
    if !st_all_bare(&[ec_f, ec_t])? {
        return decline("edges with attributes");
    }
    let (Some(ef), Some(et)) = (
        store::numbers_of::<i32>(ec_f, INTSXP)?,
        store::numbers_of::<i32>(ec_t, INTSXP)?,
    ) else {
        return decline("edges that are not integers");
    };
    if ef.len() != et.len() {
        return decline("malformed edges");
    }
    let m = ef.len();
    // if any global/scope symbol is now shadowed by a drawn edge column, decline
    if !is_rel && !gp.all_targets.is_empty() {
        let enms = names_of(e)?;
        for &en in enms {
            if let Some(base) = bytes(en).strip_prefix(b".draw_") {
                for &nv in &gp.all_targets {
                    let b = bytes(nv);
                    if b == base || b.strip_suffix(b"_back") == Some(base) {
                        return decline("a drawn column shadows a global or scope name");
                    }
                }
            }
        }
    }
    let cache_state = if is_rel {
        NbCacheState::Current
    } else {
        check_nb_cache(st, cn_bytes, e, ec_f, ec_t, ef, et)?
    };
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let ng = len(groups);
    let mut sizes = Vec::with_capacity(ng);
    for k in 0..ng {
        match rows(elt(groups, k)) {
            Some(r) => sizes.push(r),
            None => return decline("a group without columns"),
        }
    }
    let n: usize = sizes.iter().sum();
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let mut xs = Vec::new();
    if !read_globals(st, &gp.globs, &mut xs)? {
        return decline("a global not found");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    if !read_scope(&svals, &gp.scope, &mut xs)? {
        return decline("a formula-environment value not found");
    }
    let Some(more) = inputs(&xs)? else {
        return decline("a global or scope value of an unsupported type");
    };
    // SAFETY: reading a static of R's (its NA_real_, not a Rust constant).
    let na_real = unsafe { rapi::R_NaReal };
    // Zero-allocation min/max and argmax/argmin folds over (focal, src) pairs
    let fold_minmax = |x: &Vals,
                       is_max: bool,
                       narm: bool,
                       n: usize,
                       na_real: f64,
                       iter: &mut dyn Iterator<Item = (usize, usize)>|
     -> Option<Vals<'static>> {
        match x {
            Vals::Dbl(xs) => {
                let mut best = vec![na_real; n];
                let mut has_val = vec![false; n];
                let mut has_na = vec![false; n];
                let mut seen = vec![false; n];
                for (fl, src) in iter {
                    seen[fl] = true;
                    let v = xs[src];
                    if v.is_nan() {
                        if !narm {
                            has_na[fl] = true;
                        }
                    } else if !has_val[fl] || (if is_max { v > best[fl] } else { v < best[fl] }) {
                        best[fl] = v;
                        has_val[fl] = true;
                    }
                }
                for i in 0..n {
                    if seen[i] && narm && !has_val[i] {
                        return None;
                    }
                    if !seen[i] || has_na[i] {
                        best[i] = na_real;
                    }
                }
                Some(Vals::Dbl(Cow::Owned(best)))
            }
            Vals::Int(xs) | Vals::Lgl(xs) => {
                let mut best = vec![NA_INT; n];
                let mut has_val = vec![false; n];
                let mut has_na = vec![false; n];
                let mut seen = vec![false; n];
                for (fl, src) in iter {
                    seen[fl] = true;
                    let v = xs[src];
                    if v == NA_INT {
                        if !narm {
                            has_na[fl] = true;
                        }
                    } else if !has_val[fl] || (if is_max { v > best[fl] } else { v < best[fl] }) {
                        best[fl] = v;
                        has_val[fl] = true;
                    }
                }
                for i in 0..n {
                    if seen[i] && narm && !has_val[i] {
                        return None;
                    }
                    if !seen[i] || has_na[i] {
                        best[i] = NA_INT;
                    }
                }
                Some(Vals::Int(Cow::Owned(best)))
            }
            Vals::Str(_) => None,
        }
    };
    let fold_argext = |key: &Vals,
                       val: &Vals,
                       is_max: bool,
                       n: usize,
                       na_real: f64,
                       na_str: usize,
                       iter: &mut dyn Iterator<Item = (usize, usize)>|
     -> Option<Vals<'static>> {
        let mut best_idx = vec![usize::MAX; n];
        let mut seen = vec![false; n];
        match key {
            Vals::Dbl(ks) => {
                let mut best_k = vec![0.0f64; n];
                for (fl, src) in iter {
                    seen[fl] = true;
                    let k = ks[src];
                    if k.is_nan() {
                        continue;
                    }
                    if best_idx[fl] == usize::MAX
                        || (if is_max {
                            k > best_k[fl]
                        } else {
                            k < best_k[fl]
                        })
                    {
                        best_k[fl] = k;
                        best_idx[fl] = src;
                    }
                }
            }
            Vals::Int(ks) | Vals::Lgl(ks) => {
                let mut best_k = vec![0i32; n];
                for (fl, src) in iter {
                    seen[fl] = true;
                    let k = ks[src];
                    if k == NA_INT {
                        continue;
                    }
                    if best_idx[fl] == usize::MAX
                        || (if is_max {
                            k > best_k[fl]
                        } else {
                            k < best_k[fl]
                        })
                    {
                        best_k[fl] = k;
                        best_idx[fl] = src;
                    }
                }
            }
            Vals::Str(_) => return None,
        }
        for i in 0..n {
            if seen[i] && best_idx[i] == usize::MAX {
                return None;
            }
        }
        Some(match val {
            Vals::Lgl(vs) => Vals::Lgl(Cow::Owned(
                (0..n)
                    .map(|i| {
                        if best_idx[i] == usize::MAX {
                            NA_INT
                        } else {
                            vs[best_idx[i]]
                        }
                    })
                    .collect(),
            )),
            Vals::Int(vs) => Vals::Int(Cow::Owned(
                (0..n)
                    .map(|i| {
                        if best_idx[i] == usize::MAX {
                            NA_INT
                        } else {
                            vs[best_idx[i]]
                        }
                    })
                    .collect(),
            )),
            Vals::Dbl(vs) => Vals::Dbl(Cow::Owned(
                (0..n)
                    .map(|i| {
                        if best_idx[i] == usize::MAX {
                            na_real
                        } else {
                            vs[best_idx[i]]
                        }
                    })
                    .collect(),
            )),
            Vals::Str(vs) => Vals::Str(Cow::Owned(
                (0..n)
                    .map(|i| {
                        if best_idx[i] == usize::MAX {
                            na_str
                        } else {
                            vs[best_idx[i]]
                        }
                    })
                    .collect(),
            )),
        })
    };
    let na_str = unsafe { rapi::R_NaString as usize };
    let has_expr = nbv.fns.contains(&5);
    let fast_cand = !has_expr
        && !is_rel
        && !nbv.vkind.iter().any(|&vk| vk != 0)
        && ids_are_rows(groups)?.is_some()
        && more.iter().all(|v| v.len() == 1);
    let (vals, seen_any) = if fast_cand {
        // Candidate-only network/space view with dense 1..=n ids: evaluate each rule
        // once over 0..n and fold directly across (ef, et) then (et, ef).
        for r in 0..m {
            let f = ef[r];
            let b = et[r];
            if f < 1 || (f as usize) > n || b < 1 || (b as usize) > n {
                return decline("an edge endpoint outside 1..n");
            }
        }
        let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + more.len());
        for &col_nm in gp.cols.iter().take(nbv.vkind.len()) {
            let Some(col) = stacked_pad(groups, col_nm, &sizes)? else {
                return decline("a candidate column of another kind");
            };
            ins.push(col);
        }
        ins.extend(more);
        let res: Vec<Vals> = if !gp.prog.is_null() {
            // SAFETY: the program is kept alive by the plan's descriptor.
            let prog = unsafe { &*gp.prog };
            match prog.compute(ins, n, n)? {
                Ok(r) => r,
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            }
        } else {
            Vec::new()
        };
        let mut vals: Vec<Vals<'static>> = Vec::with_capacity(nbv.fns.len());
        let mut pi = 0;
        for (r, &f) in nbv.fns.iter().enumerate() {
            if f == 0 {
                let mut cnt = vec![0i32; n];
                for j in 0..m {
                    cnt[ef[j] as usize - 1] += 1;
                    cnt[et[j] as usize - 1] += 1;
                }
                vals.push(Vals::Int(Cow::Owned(cnt)));
                continue;
            }
            let x = recycle(res[pi].clone(), n);
            pi += 1;
            let out = match f {
                1 | 2 => {
                    let narm = nbv.narm[r];
                    match &x {
                        Vals::Dbl(xs) => {
                            let mut sum = vec![0.0f64; n];
                            let mut cnt = vec![0i32; n];
                            let mut seen = vec![false; n];
                            for (a, b) in [(ef, et), (et, ef)] {
                                for j in 0..m {
                                    let fl = a[j] as usize - 1;
                                    let cr = b[j] as usize - 1;
                                    seen[fl] = true;
                                    let v = xs[cr];
                                    if v.is_nan() {
                                        if !narm {
                                            sum[fl] += v;
                                            cnt[fl] += 1;
                                        }
                                    } else {
                                        sum[fl] += v;
                                        cnt[fl] += 1;
                                    }
                                }
                            }
                            if f == 1 {
                                Vals::Dbl(Cow::Owned(
                                    (0..n)
                                        .map(|i| if !seen[i] { na_real } else { sum[i] })
                                        .collect(),
                                ))
                            } else {
                                let empty_nan = crate::reduce::mean(&[]);
                                let mut out: Vec<f64> = (0..n)
                                    .map(|i| {
                                        if !seen[i] {
                                            na_real
                                        } else if cnt[i] == 0 {
                                            empty_nan
                                        } else {
                                            sum[i] / f64::from(cnt[i])
                                        }
                                    })
                                    .collect();
                                if out.iter().any(|v| v.is_finite()) {
                                    let mut resid = vec![0.0f64; n];
                                    for (a, b) in [(ef, et), (et, ef)] {
                                        for j in 0..m {
                                            let fl = a[j] as usize - 1;
                                            if !out[fl].is_finite() {
                                                continue;
                                            }
                                            let v = xs[b[j] as usize - 1];
                                            if !(narm && v.is_nan()) {
                                                resid[fl] += v - out[fl];
                                            }
                                        }
                                    }
                                    for i in 0..n {
                                        if out[i].is_finite() {
                                            out[i] += resid[i] / f64::from(cnt[i]);
                                        }
                                    }
                                }
                                Vals::Dbl(Cow::Owned(out))
                            }
                        }
                        Vals::Int(xs) | Vals::Lgl(xs) => {
                            let mut sum = vec![0i64; n];
                            let mut cnt = vec![0i32; n];
                            let mut has_na = vec![false; n];
                            let mut seen = vec![false; n];
                            let mut ovf = vec![false; n];
                            for (a, b) in [(ef, et), (et, ef)] {
                                for j in 0..m {
                                    let fl = a[j] as usize - 1;
                                    let cr = b[j] as usize - 1;
                                    seen[fl] = true;
                                    let v = xs[cr];
                                    if v == NA_INT {
                                        if !narm {
                                            has_na[fl] = true;
                                        }
                                    } else {
                                        sum[fl] += i64::from(v);
                                        if sum[fl].abs() > i64::from(i32::MAX) {
                                            ovf[fl] = true;
                                        }
                                        cnt[fl] += 1;
                                    }
                                }
                            }
                            for i in 0..n {
                                if seen[i] && !has_na[i] && ovf[i] {
                                    return decline("an integer sum outside the range");
                                }
                            }
                            if f == 1 {
                                Vals::Int(Cow::Owned(
                                    (0..n)
                                        .map(|i| {
                                            if !seen[i] || has_na[i] {
                                                NA_INT
                                            } else {
                                                sum[i] as i32
                                            }
                                        })
                                        .collect(),
                                ))
                            } else {
                                let empty_nan = crate::reduce::mean_int(&[]);
                                Vals::Dbl(Cow::Owned(
                                    (0..n)
                                        .map(|i| {
                                            if !seen[i] || has_na[i] {
                                                na_real
                                            } else if cnt[i] == 0 {
                                                empty_nan
                                            } else {
                                                sum[i] as f64 / f64::from(cnt[i])
                                            }
                                        })
                                        .collect(),
                                ))
                            }
                        }
                        _ => return decline("a view aggregate of strings"),
                    }
                }
                3 | 4 => {
                    let Vals::Lgl(xs) = &x else {
                        return decline("any()/all() of other than logicals");
                    };
                    let want = if f == 3 { 1 } else { 0 };
                    let narm = nbv.narm[r];
                    let mut seen = vec![false; n];
                    let mut hit = vec![false; n];
                    let mut na = vec![false; n];
                    for (a, b) in [(ef, et), (et, ef)] {
                        for j in 0..m {
                            let fl = a[j] as usize - 1;
                            let v = xs[b[j] as usize - 1];
                            seen[fl] = true;
                            hit[fl] |= v == want;
                            na[fl] |= v == NA_INT;
                        }
                    }
                    Vals::Lgl(Cow::Owned(
                        (0..n)
                            .map(|i| {
                                if !seen[i] || (!narm && !hit[i] && na[i]) {
                                    NA_INT
                                } else {
                                    i32::from(if want == 1 { hit[i] } else { !hit[i] })
                                }
                            })
                            .collect(),
                    ))
                }
                6 | 7 => {
                    let mut it = (0..m)
                        .map(|j| (ef[j] as usize - 1, et[j] as usize - 1))
                        .chain((0..m).map(|j| (et[j] as usize - 1, ef[j] as usize - 1)));
                    match fold_minmax(&x, f == 7, nbv.narm[r], n, na_real, &mut it) {
                        Some(v) => v,
                        None => return decline("min/max over strings or all-NA with na.rm"),
                    }
                }
                8 | 9 => {
                    let y = recycle(res[pi].clone(), n);
                    pi += 1;
                    let mut it = (0..m)
                        .map(|j| (ef[j] as usize - 1, et[j] as usize - 1))
                        .chain((0..m).map(|j| (et[j] as usize - 1, ef[j] as usize - 1)));
                    match fold_argext(&x, &y, f == 8, n, na_real, na_str, &mut it) {
                        Some(v) => v,
                        None => return decline("argmax/argmin over strings or all-NA keys"),
                    }
                }
                _ => return Err(bad("nbv fn")),
            };
            vals.push(out);
        }
        let mut seen_any = vec![false; n];
        for j in 0..m {
            seen_any[ef[j] as usize - 1] = true;
            seen_any[et[j] as usize - 1] = true;
        }
        (vals, seen_any)
    } else {
        let total_rows = if is_rel { m } else { 2 * m };
        // map endpoints to stacked row indices 0..n
        let mut fi: Vec<usize> = Vec::with_capacity(total_rows);
        let mut ci: Vec<usize> = Vec::with_capacity(total_rows);
        let mut ei_v: Vec<usize> = Vec::with_capacity(total_rows);
        let mut fwd_v: Vec<bool> = Vec::with_capacity(total_rows);
        let mut all_ids_owned: Vec<i32> = Vec::new();
        let need_of = nbv.vkind.contains(&4);
        if !is_rel && ids_are_rows(groups)?.is_some() {
            for (pass, (a, b)) in [(ef, et), (et, ef)].into_iter().enumerate() {
                let fwd = pass == 0;
                for r in 0..m {
                    let f = a[r];
                    let t = b[r];
                    if f < 1 || (f as usize) > n || t < 1 || (t as usize) > n {
                        return decline("an edge endpoint outside 1..n");
                    }
                    fi.push(f as usize - 1);
                    ci.push(t as usize - 1);
                    ei_v.push(r);
                    fwd_v.push(fwd);
                }
            }
            if need_of {
                all_ids_owned = (1..=n as i32).collect();
            }
        } else {
            let Some(Vals::Int(ids)) = stacked_col_named(groups, b".id", &sizes)? else {
                return decline(".id not integer");
            };
            let idx = IdIndex::new(&ids);
            if is_rel {
                let (a, b) = if nbv.rel_back { (et, ef) } else { (ef, et) };
                for r in 0..m {
                    if let (Some(fr), Some(cr)) = (idx.get(a[r]), idx.get(b[r])) {
                        fi.push(fr);
                        ci.push(cr);
                        ei_v.push(r);
                        fwd_v.push(true);
                    }
                }
            } else {
                for (pass, (a, b)) in [(ef, et), (et, ef)].into_iter().enumerate() {
                    let fwd = pass == 0;
                    for r in 0..m {
                        if let (Some(fr), Some(cr)) = (idx.get(a[r]), idx.get(b[r])) {
                            fi.push(fr);
                            ci.push(cr);
                            ei_v.push(r);
                            fwd_v.push(fwd);
                        }
                    }
                }
            }
            if need_of {
                all_ids_owned = ids.into_owned();
            }
        }
        let nv = fi.len();
        if is_rel && nv == 0 && nbv.fns.iter().any(|&f| f != 0) {
            return decline("empty relation view");
        }
        let enms = names_of(e)?;
        let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + more.len());
        for (idx, &vk) in nbv.vkind.iter().enumerate() {
            match vk {
                0 => {
                    let Some(col) = stacked_pad(groups, gp.cols[idx], &sizes)? else {
                        return decline("a candidate column of another kind");
                    };
                    ins.push(tidyabm_core::expr::take(&col, &ci));
                }
                1 => {
                    let Some(col) = stacked_pad(groups, gp.cols[idx], &sizes)? else {
                        return decline("an own_ column of another kind");
                    };
                    ins.push(tidyabm_core::expr::take(&col, &fi));
                }
                2 | 3 => {
                    let (Some(di), Some(bi)) =
                        (find(enms, gp.cols[idx]), find(enms, nbv.vback[idx]))
                    else {
                        return decline("a drawn edge column not found");
                    };
                    let (dc, bc) = (elt(e, di), elt(e, bi));
                    if !st_all_bare(&[dc, bc])? || len(dc) != m || len(bc) != m {
                        return decline("a drawn edge column with attributes or wrong length");
                    }
                    let (Some(dv), Some(bv)) =
                        (expr::vals_of(dc, false)?, expr::vals_of(bc, false)?)
                    else {
                        return decline("a drawn edge column of another type");
                    };
                    let is_fwd = vk == 2;
                    let picked = match (&dv, &bv) {
                        (Vals::Dbl(d), Vals::Dbl(b)) => Vals::Dbl(Cow::Owned(
                            (0..nv)
                                .map(|r| {
                                    if fwd_v[r] == is_fwd {
                                        d[ei_v[r]]
                                    } else {
                                        b[ei_v[r]]
                                    }
                                })
                                .collect(),
                        )),
                        (Vals::Int(d), Vals::Int(b)) => Vals::Int(Cow::Owned(
                            (0..nv)
                                .map(|r| {
                                    if fwd_v[r] == is_fwd {
                                        d[ei_v[r]]
                                    } else {
                                        b[ei_v[r]]
                                    }
                                })
                                .collect(),
                        )),
                        (Vals::Lgl(d), Vals::Lgl(b)) => Vals::Lgl(Cow::Owned(
                            (0..nv)
                                .map(|r| {
                                    if fwd_v[r] == is_fwd {
                                        d[ei_v[r]]
                                    } else {
                                        b[ei_v[r]]
                                    }
                                })
                                .collect(),
                        )),
                        (Vals::Str(d), Vals::Str(b)) => Vals::Str(Cow::Owned(
                            (0..nv)
                                .map(|r| {
                                    if fwd_v[r] == is_fwd {
                                        d[ei_v[r]]
                                    } else {
                                        b[ei_v[r]]
                                    }
                                })
                                .collect(),
                        )),
                        _ => return decline("drawn forward and back columns of different types"),
                    };
                    ins.push(picked);
                }
                4 => {
                    ins.push(Vals::Int(Cow::Owned(
                        fi.iter().map(|&r| all_ids_owned[r]).collect(),
                    )));
                }
                5 => {
                    let Some(ci_col) = find(enms, gp.cols[idx]) else {
                        return decline("a relation column not found");
                    };
                    let csexp = elt(e, ci_col);
                    if !st_all_bare(&[csexp])? || len(csexp) != m {
                        return decline("a relation column with attributes or wrong length");
                    }
                    let Some(cv) = expr::vals_of(csexp, false)? else {
                        return decline("a relation column of another type");
                    };
                    ins.push(tidyabm_core::expr::take(&cv, &ei_v));
                }
                6 => {
                    ins.push(Vals::Lgl(Cow::Owned(vec![1i32; nv])));
                }
                _ => return Err(bad("nbv input kind")),
            }
        }
        ins.extend(more);
        let prog_opt: Option<&expr::RxProgram> = if !gp.prog.is_null() {
            // SAFETY: the program is kept alive by the plan's descriptor.
            Some(unsafe { &*gp.prog })
        } else {
            None
        };
        let res: Vec<Vals> = if !has_expr {
            if let Some(prog) = prog_opt {
                match prog.compute(ins.clone(), nv, nv)? {
                    Ok(r) => r,
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                }
            } else {
                Vec::new()
            }
        } else {
            Vec::new()
        };
        let (csr_head, csr_perm) = if has_expr {
            let mut cnt = vec![0usize; n + 1];
            for &fl in &fi {
                cnt[fl + 1] += 1;
            }
            for i in 1..=n {
                cnt[i] += cnt[i - 1];
            }
            let mut cur = cnt[..n].to_vec();
            let mut perm = vec![0usize; nv];
            for (j, &fl) in fi.iter().enumerate() {
                perm[cur[fl]] = j;
                cur[fl] += 1;
            }
            (cnt, perm)
        } else {
            (Vec::new(), Vec::new())
        };
        let n_col_ins = nbv.vkind.len();
        let mut vals: Vec<Vals<'static>> = Vec::with_capacity(nbv.fns.len());
        let mut pi = 0;
        for (r, &f) in nbv.fns.iter().enumerate() {
            if f == 0 {
                let mut cnt = vec![0i32; n];
                for &fl in &fi {
                    cnt[fl] += 1;
                }
                vals.push(Vals::Int(Cow::Owned(cnt)));
                continue;
            }
            if f == 5 {
                let prog = prog_opt.ok_or_else(|| bad("no program for expr rule"))?;
                let na_str = unsafe { rapi::R_NaString as usize };
                let mut out_col: Option<Vals<'static>> = None;
                let mut slice_ins: Vec<Vals> = Vec::with_capacity(ins.len());
                for i in 0..n {
                    let s0 = csr_head[i];
                    let s1 = csr_head[i + 1];
                    let deg = s1 - s0;
                    if deg == 0 {
                        continue;
                    }
                    let rows_i = &csr_perm[s0..s1];
                    slice_ins.clear();
                    for v in &ins[..n_col_ins] {
                        slice_ins.push(tidyabm_core::expr::take(v, rows_i));
                    }
                    slice_ins.extend(ins[n_col_ins..].iter().cloned());
                    let rv = match prog.compute_one(pi, &slice_ins, deg)? {
                        Ok(v) => v,
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    };
                    if rv.len() != 1 {
                        return decline("neighbour expression did not return length 1");
                    }
                    let oc = out_col.get_or_insert_with(|| match &rv {
                        Vals::Lgl(_) => Vals::Lgl(Cow::Owned(vec![NA_INT; n])),
                        Vals::Int(_) => Vals::Int(Cow::Owned(vec![NA_INT; n])),
                        Vals::Dbl(_) => Vals::Dbl(Cow::Owned(vec![na_real; n])),
                        Vals::Str(_) => Vals::Str(Cow::Owned(vec![na_str; n])),
                    });
                    match (oc, &rv) {
                        (Vals::Lgl(Cow::Owned(dst)), Vals::Lgl(src)) => dst[i] = src[0],
                        (Vals::Int(Cow::Owned(dst)), Vals::Int(src)) => dst[i] = src[0],
                        (Vals::Dbl(Cow::Owned(dst)), Vals::Dbl(src)) => dst[i] = src[0],
                        (Vals::Str(Cow::Owned(dst)), Vals::Str(src)) => dst[i] = src[0],
                        _ => return decline("neighbour expression changed type across agents"),
                    }
                }
                pi += 1;
                let Some(oc) = out_col else {
                    return decline("no neighbours for expr rule");
                };
                vals.push(oc);
                continue;
            }
            let x = if !has_expr {
                recycle(res[pi].clone(), nv)
            } else {
                let prog = prog_opt.ok_or_else(|| bad("no program"))?;
                match prog.compute_one(pi, &ins, nv)? {
                    Ok(v) => recycle(v, nv),
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                }
            };
            pi += 1;
            let out = match f {
                1 | 2 => {
                    let narm = nbv.narm[r];
                    match &x {
                        Vals::Dbl(xs) => {
                            let mut sum = vec![0.0f64; n];
                            let mut cnt = vec![0i32; n];
                            let mut seen = vec![false; n];
                            for j in 0..nv {
                                let fl = fi[j];
                                seen[fl] = true;
                                let v = xs[j];
                                if v.is_nan() {
                                    if !narm {
                                        sum[fl] += v;
                                        cnt[fl] += 1;
                                    }
                                } else {
                                    sum[fl] += v;
                                    cnt[fl] += 1;
                                }
                            }
                            if f == 1 {
                                Vals::Dbl(Cow::Owned(
                                    (0..n)
                                        .map(|i| if !seen[i] { na_real } else { sum[i] })
                                        .collect(),
                                ))
                            } else {
                                let empty_nan = crate::reduce::mean(&[]);
                                let mut out: Vec<f64> = (0..n)
                                    .map(|i| {
                                        if !seen[i] {
                                            na_real
                                        } else if cnt[i] == 0 {
                                            empty_nan
                                        } else {
                                            sum[i] / f64::from(cnt[i])
                                        }
                                    })
                                    .collect();
                                // Base R's two-pass mean() residual correction, matching neighbour_aggregate()
                                if out.iter().any(|v| v.is_finite()) {
                                    let mut resid = vec![0.0f64; n];
                                    for j in 0..nv {
                                        let fl = fi[j];
                                        if !out[fl].is_finite() {
                                            continue;
                                        }
                                        let v = xs[j];
                                        if !(narm && v.is_nan()) {
                                            resid[fl] += v - out[fl];
                                        }
                                    }
                                    for i in 0..n {
                                        if out[i].is_finite() {
                                            out[i] += resid[i] / f64::from(cnt[i]);
                                        }
                                    }
                                }
                                Vals::Dbl(Cow::Owned(out))
                            }
                        }
                        Vals::Int(xs) | Vals::Lgl(xs) => {
                            let mut sum = vec![0i64; n];
                            let mut cnt = vec![0i32; n];
                            let mut has_na = vec![false; n];
                            let mut seen = vec![false; n];
                            let mut ovf = vec![false; n];
                            for j in 0..nv {
                                let fl = fi[j];
                                seen[fl] = true;
                                let v = xs[j];
                                if v == NA_INT {
                                    if !narm {
                                        has_na[fl] = true;
                                    }
                                } else {
                                    sum[fl] += i64::from(v);
                                    if sum[fl].abs() > i64::from(i32::MAX) {
                                        ovf[fl] = true;
                                    }
                                    cnt[fl] += 1;
                                }
                            }
                            for i in 0..n {
                                if seen[i] && !has_na[i] && ovf[i] {
                                    return decline("an integer sum outside the range");
                                }
                            }
                            if f == 1 {
                                Vals::Int(Cow::Owned(
                                    (0..n)
                                        .map(|i| {
                                            if !seen[i] || has_na[i] {
                                                NA_INT
                                            } else {
                                                sum[i] as i32
                                            }
                                        })
                                        .collect(),
                                ))
                            } else {
                                let empty_nan = crate::reduce::mean_int(&[]);
                                Vals::Dbl(Cow::Owned(
                                    (0..n)
                                        .map(|i| {
                                            if !seen[i] || has_na[i] {
                                                na_real
                                            } else if cnt[i] == 0 {
                                                empty_nan
                                            } else {
                                                sum[i] as f64 / f64::from(cnt[i])
                                            }
                                        })
                                        .collect(),
                                ))
                            }
                        }
                        _ => return decline("a view aggregate of strings"),
                    }
                }
                3 | 4 => {
                    let Vals::Lgl(xs) = &x else {
                        return decline("any()/all() of other than logicals");
                    };
                    let want = if f == 3 { 1 } else { 0 };
                    let narm = nbv.narm[r];
                    let mut seen = vec![false; n];
                    let mut hit = vec![false; n];
                    let mut na = vec![false; n];
                    for j in 0..nv {
                        let fl = fi[j];
                        seen[fl] = true;
                        hit[fl] |= xs[j] == want;
                        na[fl] |= xs[j] == NA_INT;
                    }
                    Vals::Lgl(Cow::Owned(
                        (0..n)
                            .map(|i| {
                                if !seen[i] || (!narm && !hit[i] && na[i]) {
                                    NA_INT
                                } else {
                                    i32::from(if want == 1 { hit[i] } else { !hit[i] })
                                }
                            })
                            .collect(),
                    ))
                }
                6 | 7 => {
                    let mut it = (0..nv).map(|j| (fi[j], j));
                    match fold_minmax(&x, f == 7, nbv.narm[r], n, na_real, &mut it) {
                        Some(v) => v,
                        None => return decline("min/max over strings or all-NA with na.rm"),
                    }
                }
                8 | 9 => {
                    let y = if !has_expr {
                        recycle(res[pi].clone(), nv)
                    } else {
                        let prog = prog_opt.ok_or_else(|| bad("no program"))?;
                        match prog.compute_one(pi, &ins, nv)? {
                            Ok(v) => recycle(v, nv),
                            Err(d) => {
                                expr::note_decline(&d);
                                return Ok(None);
                            }
                        }
                    };
                    pi += 1;
                    let mut it = (0..nv).map(|j| (fi[j], j));
                    match fold_argext(&x, &y, f == 8, n, na_real, na_str, &mut it) {
                        Some(v) => v,
                        None => return decline("argmax/argmin over strings or all-NA keys"),
                    }
                }
                _ => return Err(bad("nbv fn")),
            };
            vals.push(out);
        }
        let mut seen_any = vec![false; n];
        for &fl in &fi {
            seen_any[fl] = true;
        }
        (vals, seen_any)
    };
    let mut writes = Vec::with_capacity(vals.len() * sizes.len());
    for (r, v) in vals.iter().enumerate() {
        let t = gp.targets[r];
        let mut start = 0;
        for (g, &sz) in sizes.iter().enumerate() {
            let rows_g: Vec<usize> = (start..start + sz).collect();
            start += sz;
            if sz == 0 {
                continue;
            }
            let col = expr::owned(tidyabm_core::expr::take(v, &rows_g));
            let miss_g: Vec<bool> = rows_g.iter().map(|&i| !seen_any[i]).collect();
            let Some(col) = apply_nb_default(col, &miss_g, plan.nb_default)? else {
                return decline("a .default that cannot be applied natively");
            };
            writes.push((g, t, col, sz));
        }
    }
    let st2 = commit_nb_cols(st, gi, groups, writes)?;
    let cache = match cache_state {
        NbCacheState::Current => return Ok(Some(st2)),
        NbCacheState::ReuseNb(nb_s) => nb_cache_wrap(e, nb_s)?,
        NbCacheState::Rebuild => {
            let focal = [ef, et].concat();
            let nbr = [et, ef].concat();
            nb_cache_of(e, &focal, &nbr, m)?
        }
    };
    private_remove(e);
    let key = if nbv.cache_name == nil {
        // SAFETY: making the CHARSXP may allocate; kept at once.
        Some(unsafe { build(|| rapi::Rf_mkChar(c"nb_cache".as_ptr())) }?)
    } else {
        None
    };
    let key_s = key.as_ref().map_or(nbv.cache_name, |h| h.get());
    Ok(Some(set_named(st2.get(), key_s, cache.get())?))
}
