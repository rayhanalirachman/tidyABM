use super::*;

type NbWrite = (usize, SEXP, Vals<'static>, usize);
type GroupInfo = (usize, SEXP, Vec<usize>, usize);

/// Commit prepared per-group target columns (`(group_idx, target_name, val, sz)`)
/// after all evaluations and `.default` checks succeeded without declining.
fn commit_nb_cols(st: SEXP, gi: usize, groups: SEXP, writes: Vec<NbWrite>) -> savvy::Result<H> {
    let mut cur: Option<H> = None;
    for (g, t, col, sz) in writes {
        let gs = cur.as_ref().map_or(groups, |h| h.get());
        let base = elt(gs, g);
        if let Some(g2) = commit_group_col(base, t, &col, sz)? {
            let gs2 = replace_elt(gs, g, g2.get())?;
            private_insert_list(gs2.get());
            cur = Some(gs2);
        }
    }
    match cur {
        Some(gs) => {
            let s2 = replace_elt(st, gi, gs.get())?;
            private_insert_list(s2.get());
            Ok(s2)
        }
        None => keep(st),
    }
}

/// Extract `(groups_idx, groups, per_group_sizes, total_n)` from `st`, declining if
/// any group has no columns.
fn load_groups_and_sizes(st: SEXP) -> savvy::Result<Option<GroupInfo>> {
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
    Ok(Some((gi, groups, sizes, n)))
}

/// Read globals and formula-environment scope values for `gp` as evaluator inputs.
fn load_globals_and_scope(
    plan: &Plan,
    st: SEXP,
    gp: &GroupPlan,
    scalar_only: bool,
) -> savvy::Result<Option<Vec<Vals<'static>>>> {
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
    if scalar_only && more.iter().any(|v| v.len() != 1) {
        return decline("a global or scope value of more than one element");
    }
    Ok(Some(more.into_iter().map(expr::owned).collect()))
}

/// Whether the agents stand in the order of their `.id`.
fn ids_ascend(groups: SEXP, sizes: &[usize]) -> savvy::Result<bool> {
    if ids_are_rows(groups)?.is_some() {
        return Ok(true);
    }
    Ok(match stacked_col_named(groups, b".id", sizes)? {
        Some(Vals::Int(v)) => v.windows(2).all(|w| w[0] < w[1]),
        _ => false,
    })
}

/// Slice full-population output columns `vals` per group, applying `nb_default`
/// wherever `is_miss(i)` holds; moves without copy when there is only one group.
fn slice_nb_writes(
    vals: Vec<Vals<'static>>,
    sizes: &[usize],
    targets: &[SEXP],
    is_miss: impl Fn(usize) -> bool,
    nb_default: Option<SEXP>,
) -> savvy::Result<Option<Vec<NbWrite>>> {
    use std::borrow::Cow;
    let single = sizes.len() == 1;
    let mut writes = Vec::with_capacity(vals.len() * sizes.len());
    let miss: Vec<bool> = match nb_default {
        Some(_) => (0..sizes.iter().sum()).map(is_miss).collect(),
        None => Vec::new(),
    };
    for (r, v) in vals.into_iter().enumerate() {
        let t = targets[r];
        let mut start = 0;
        let mut v_opt = Some(v);
        for (g, &sz) in sizes.iter().enumerate() {
            if sz == 0 {
                continue;
            }
            let col = if single {
                v_opt.take().unwrap()
            } else {
                let end = start + sz;
                match v_opt.as_ref().unwrap() {
                    Vals::Lgl(x) => Vals::Lgl(Cow::Owned(x[start..end].to_vec())),
                    Vals::Int(x) => Vals::Int(Cow::Owned(x[start..end].to_vec())),
                    Vals::Dbl(x) => Vals::Dbl(Cow::Owned(x[start..end].to_vec())),
                    Vals::Str(x) => Vals::Str(Cow::Owned(x[start..end].to_vec())),
                }
            };
            let miss_g = miss.get(start..start + sz).unwrap_or(&[]);
            start += sz;
            let Some(col) = apply_nb_default(col, miss_g, nb_default)? else {
                return decline("a .default that cannot be applied natively");
            };
            writes.push((g, t, col, sz));
        }
    }
    Ok(Some(writes))
}

/// Gather slot-indexed per-pair output columns `outs` into per-group writes
/// (`slot[i] == usize::MAX` -> `0` when `miss_zero(r) && nb_default.is_none()`, else `NA`).
#[allow(clippy::too_many_arguments)]
fn slice_slot_writes(
    outs: &[Vals<'_>],
    slot: &[usize],
    sizes: &[usize],
    targets: &[SEXP],
    miss_zero: impl Fn(usize) -> bool,
    na_real: f64,
    nb_default: Option<SEXP>,
) -> savvy::Result<Option<Vec<NbWrite>>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    fn gather_slot<T: Copy>(
        a: &[T],
        slot: &[usize],
        rows: std::ops::Range<usize>,
        fill: T,
    ) -> Vec<T> {
        rows.map(|i| {
            if slot[i] == usize::MAX {
                fill
            } else {
                a[slot[i]]
            }
        })
        .collect()
    }
    let mut writes = Vec::with_capacity(outs.len() * sizes.len());
    for (r, v) in outs.iter().enumerate() {
        let t = targets[r];
        let int_fill = if miss_zero(r) && nb_default.is_none() {
            0
        } else {
            NA_INT
        };
        let mut start = 0;
        for (g, &sz) in sizes.iter().enumerate() {
            let rows_g = start..start + sz;
            start += sz;
            if sz == 0 {
                continue;
            }
            let col = match v {
                Vals::Lgl(a) => Vals::Lgl(Cow::Owned(gather_slot(a, slot, rows_g.clone(), NA_INT))),
                Vals::Int(a) => {
                    Vals::Int(Cow::Owned(gather_slot(a, slot, rows_g.clone(), int_fill)))
                }
                Vals::Dbl(a) => {
                    Vals::Dbl(Cow::Owned(gather_slot(a, slot, rows_g.clone(), na_real)))
                }
                Vals::Str(_) => return Err(bad("a string neighbour value")),
            };
            let miss_g: Vec<bool> = if nb_default.is_some() {
                rows_g.map(|i| slot[i] == usize::MAX).collect()
            } else {
                Vec::new()
            };
            let Some(col) = apply_nb_default(col, &miss_g, nb_default)? else {
                return decline("a .default that cannot be applied natively");
            };
            writes.push((g, t, col, sz));
        }
    }
    Ok(Some(writes))
}

/// Update `st2[[cache_name]]` according to `cache_state` (defaulting to `"nb_cache"` when `NIL`).
fn finish_nb_cache(
    st2: H,
    cache_state: NbCacheState,
    e: SEXP,
    ef: &[i32],
    et: &[i32],
    cache_name: SEXP,
) -> savvy::Result<H> {
    let cache = match cache_state {
        NbCacheState::Current => return Ok(st2),
        NbCacheState::ReuseNb(nb_s) => nb_cache_wrap(e, nb_s)?,
        NbCacheState::Rebuild => nb_cache_of(e, &[ef, et].concat(), &[et, ef].concat(), ef.len())?,
    };
    private_remove(e);
    let key = if cache_name == rapi_nil() {
        // SAFETY: making the CHARSXP may allocate; kept at once.
        Some(unsafe { build(|| rapi::Rf_mkChar(c"nb_cache".as_ptr())) }?)
    } else {
        None
    };
    let key_s = key.as_ref().map_or(cache_name, |h| h.get());
    set_named(st2.get(), key_s, cache.get())
}

#[inline]
fn finalize_int_sum(s: i64, has_na: bool) -> Result<i32, &'static str> {
    use tidyabm_core::sample::NA_INT;
    if has_na {
        Ok(NA_INT)
    } else if s.abs() > i64::from(i32::MAX) {
        Err("an integer sum outside the range")
    } else {
        Ok(s as i32)
    }
}

#[inline]
fn finalize_int_mean(s: i64, cnt: i64, has_na: bool, na_real: f64, empty_nan: f64) -> f64 {
    if has_na {
        na_real
    } else if cnt == 0 {
        empty_nan
    } else {
        s as f64 / cnt as f64
    }
}

#[inline]
fn finalize_anyall(is_any: bool, hit: bool, has_na: bool, narm: bool) -> i32 {
    use tidyabm_core::sample::NA_INT;
    if !narm && !hit && has_na {
        NA_INT
    } else {
        i32::from(if is_any { hit } else { !hit })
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
    let Some((gi, groups, sizes, n)) = load_groups_and_sizes(st)? else {
        return Ok(None);
    };
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let key = |name| -> savvy::Result<Option<Vals>> {
        let v = stacked_pad(groups, name, &sizes)?;
        Ok(v.map(|v| tidyabm_core::expr::whole_key(&v).unwrap_or(v)))
    };
    let (Some(Vals::Int(focal)), Some(Vals::Int(cand))) = (key(nb.focal)?, key(nb.cand)?) else {
        return decline("join columns that are not whole numbers");
    };
    // detect whether non-NA candidate keys repeat (`nb_one` vs `equijoin_view`);
    // when candidate key is `.id` (unique non-NA), use O(1) `IdIndex` instead of hashing
    let id_idx = (nb.cand_is_id && !cand.contains(&NA_INT)).then(|| IdIndex::new(&cand));
    let mut at: std::collections::HashMap<i32, usize> = if id_idx.is_none() {
        std::collections::HashMap::with_capacity(n)
    } else {
        std::collections::HashMap::new()
    };
    let mut has_dup = false;
    if id_idx.is_none() {
        for (j, &c) in cand.iter().enumerate() {
            if at.insert(c, j).is_some() && !nb.cand_is_id && c != NA_INT {
                has_dup = true;
                break;
            }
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
        let Some(writes) = slice_nb_writes(
            full_outs,
            &sizes,
            &gp.targets,
            |i| offsets[i + 1] == offsets[i],
            plan.nb_default,
        )?
        else {
            return Ok(None);
        };
        return Ok(Some(commit_nb_cols(st, gi, groups, writes)?));
    }
    // the focal rows with a candidate (where the rest holds there), in row order
    let mut pairs: Vec<(usize, usize)> = Vec::with_capacity(n);
    if let Some(ref ix) = id_idx {
        match *ix {
            IdIndex::Shift { min, len } => {
                for (i, &f) in focal.iter().enumerate() {
                    if f != NA_INT {
                        let j = f.wrapping_sub(min) as u32 as usize;
                        if j < len {
                            pairs.push((i, j));
                        }
                    }
                }
            }
            _ => {
                for (i, &f) in focal.iter().enumerate() {
                    if let Some(j) = ix.get(f) {
                        pairs.push((i, j));
                    }
                }
            }
        }
    } else {
        // keep the first of a repeated value (match() semantics)
        for (j, &c) in cand.iter().enumerate().rev() {
            at.insert(c, j);
        }
        for (i, f) in focal.iter().enumerate() {
            if let Some(&j) = at.get(f) {
                pairs.push((i, j));
            }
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
    let Some(writes) = slice_slot_writes(
        &outs,
        &slot,
        &sizes,
        &gp.targets,
        |r| nb.counts[r],
        na_real,
        plan.nb_default,
    )?
    else {
        return Ok(None);
    };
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
    let Some((gi, groups, sizes, n)) = load_groups_and_sizes(st)? else {
        return Ok(None);
    };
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
    let Some(more) = load_globals_and_scope(plan, st, gp, true)? else {
        return Ok(None);
    };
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
    let Some(writes) = slice_slot_writes(
        &outs,
        &slot,
        &sizes,
        &gp.targets,
        |_| false,
        na_real,
        plan.nb_default,
    )?
    else {
        return Ok(None);
    };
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

/// Worker threads: the R option `tidyABM.threads` (default: two, the most
/// CRAN allows a package to use; `1` turns threading off), read on the main thread.
fn thread_count() -> usize {
    static CORES: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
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
        // (a system call, some 0.5 us)
        _ => *CORES
            .get_or_init(|| std::thread::available_parallelism().map_or(1, |p| p.get().min(2))),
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

/// Everything the block-wise symmetric-CSR evaluation reads: plain slices only.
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
}

struct CsrBlk<'a> {
    start: usize,
    outs: Vec<&'a mut [f64]>,
    seen: &'a mut [bool],
}

/// Per-rule double columns (`None` for a bare `n()`) of the fast program evaluated over
/// the CSR in blocks of focal agents on `nth` threads, marking `seen`; `None` when the
/// program or a value type does not qualify (the caller then redoes the step serially).
fn csr_blocks(
    prog: &RxProgram,
    inp: &CsrIn,
    seen: &mut [bool],
    n: usize,
    nth: usize,
    bsz: usize,
) -> Option<Vec<Option<Vec<f64>>>> {
    let n_expr = inp.fns.iter().filter(|&&f| f != 0).count();
    let ins = csr_shape(inp);
    let fp = prog.fused_prog(1, 1 + n_expr, &ins)?;
    let fp = fp.as_ref();
    // a column of another type is not gathered; strings need R
    let dbl = |v: &Option<Vals>| matches!(v, None | Some(Vals::Dbl(_)));
    let other = |(k, (c, o))| !(dbl(c) && dbl(o)) && fp.reads(k);
    if inp.cand.iter().zip(inp.own).enumerate().any(other)
        || inp.rest.iter().any(|v| matches!(v, Vals::Str(_)))
    {
        return None;
    }
    {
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
            if !bail.load(std::sync::atomic::Ordering::Relaxed) && !csr_block(fp, inp, blk) {
                bail.store(true, std::sync::atomic::Ordering::Relaxed);
            }
        });
        drop(its);
        (!bail.load(std::sync::atomic::Ordering::Relaxed)).then_some(cols)
    }
}

/// Inputs of the kinds and shapes every block of `inp` has (two rows).
fn csr_shape<'a>(inp: &CsrIn<'a>) -> Vec<Vals<'a>> {
    let col = |d: &'static [f64]| Vals::Dbl(std::borrow::Cow::Borrowed(d));
    let cols = inp.cand.iter().zip(inp.own).map(|(c, o)| match (c, o) {
        (Some(Vals::Dbl(_)), _) | (None, Some(Vals::Dbl(_))) => col(&[0.0, 0.0]),
        (None, None) if inp.need_dist => col(&[0.0, 0.0]),
        _ => col(&[0.0]),
    });
    cols.chain(inp.rest.iter().cloned()).collect()
}

#[derive(Default)]
struct CsrBlkScratch {
    seg_agent: Vec<usize>,
    seg_end: Vec<usize>,
    bufs: Vec<Vec<f64>>,
    fused: tidyabm_core::fused::FusedScratch,
    recycle: Vec<f64>,
}

thread_local! {
    static CSR_BLK_SCRATCH: std::cell::RefCell<CsrBlkScratch> =
        std::cell::RefCell::new(CsrBlkScratch::default());
}

/// The values of `N` columns of one length at rows `js`.
#[inline(never)]
fn take_rows<const N: usize>(cols: &mut [(&[f64], &mut [f64])], js: &[u32]) {
    let n = cols[0].0.len();
    let from: [&[f64]; N] = std::array::from_fn(|c| &cols[c].0[..n]);
    let mut to = cols.iter_mut().map(|c| &mut c.1[..js.len()]);
    let to: [&mut [f64]; N] = std::array::from_fn(|_| to.next().expect("N columns"));
    for (k, &j) in js.iter().enumerate() {
        for c in 0..N {
            to[c][k] = from[c][j as usize];
        }
    }
}

/// One block of focal agents; `false` when the program cannot run on these inputs.
fn csr_block(fp: &tidyabm_core::fused::FusedProg, inp: &CsrIn, blk: &mut CsrBlk) -> bool {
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
            fused,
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
        let mut by_row: Vec<(&[f64], &mut [f64])> = Vec::with_capacity(inp.cand.len());
        for ((buf, c), o) in bufs.iter_mut().zip(inp.cand).zip(inp.own) {
            if buf.len() < np {
                buf.resize(np, 0.0);
            }
            match (c, o) {
                (Some(Vals::Dbl(v)), _) if v.len() == 1 => buf[..np].fill(v[0]),
                (Some(Vals::Dbl(v)), _) => by_row.push((&v[..], &mut buf[..np])),
                (None, Some(Vals::Dbl(v))) => {
                    let mut s = 0;
                    for (&f, &e) in seg_agent.iter().zip(seg_end.iter()) {
                        buf[s..e].fill(v[if v.len() == 1 { 0 } else { a + f }]);
                        s = e;
                    }
                }
                _ => {}
            }
        }
        let fours = by_row.len() / 4 * 4;
        let (fours, ones) = by_row.split_at_mut(fours);
        fours.chunks_mut(4).for_each(|c| take_rows::<4>(c, js));
        ones.chunks_mut(1).for_each(|c| take_rows::<1>(c, js));
        let zero = [0.0];
        let mut ins: Vec<Vals> = Vec::with_capacity(inp.cand.len() + inp.rest.len());
        for ((buf, c), o) in bufs[..inp.cand.len()].iter().zip(inp.cand).zip(inp.own) {
            ins.push(match (c, o) {
                (Some(Vals::Dbl(_)), _) | (None, Some(Vals::Dbl(_))) => {
                    Vals::Dbl(Cow::Borrowed(&buf[..np]))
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
        let ok = expr::with_host(|h| {
            fp.eval_into_scratch(&ins, np, h, fused, |res| {
                let rules = inp.fns.iter().zip(inp.narm).filter(|(&f, _)| f != 0);
                let mut sums: Vec<(&[f64], &mut [f64])> = Vec::with_capacity(res.len());
                for (((&f, &narm), x), out) in rules.zip(res).zip(blk.outs.iter_mut()) {
                    let Vals::Dbl(x) = x else {
                        return false;
                    };
                    if x.len() == np && f != 2 && !narm {
                        sums.push((&x[..], &mut out[..]));
                        continue;
                    }
                    let xs: &[f64] = if x.len() == 1 && np > 1 {
                        recycle.clear();
                        recycle.resize(np, x[0]);
                        recycle
                    } else {
                        &x[..]
                    };
                    crate::reduce::seg_agg(xs, seg_agent, seg_end, out, narm, f == 2);
                }
                crate::reduce::seg_sums(&mut sums, seg_agent, seg_end);
                true
            })
        });
        matches!(ok, Ok(true))
    })
}

/// The plain geometry of a cross step that the candidate scans read.
#[derive(Clone, Copy)]
struct Geo {
    tx: bool,
    ty: bool,
    w: f64,
    h: f64,
}

#[derive(Default)]
struct SymPairScratch {
    /// each run of `v_vec` / `d_vec`: the agent the candidates are near, and its end
    runs: Vec<(u32, usize)>,
    /// per agent, its run
    ahead: Vec<(usize, usize)>,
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
    let Some((gi, groups, sizes, n)) = load_groups_and_sizes(st)? else {
        return Ok(None);
    };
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
    let Some(rest) = load_globals_and_scope(plan, st, gp, false)? else {
        return Ok(None);
    };
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    if (1..=fns.iter().filter(|&&f| f != 0).count()).any(|k| prog.draws_rule(k))
        && !ids_ascend(groups, &sizes)?
    {
        return decline("draws over agents not in the order of .id");
    }
    let geo = Geo {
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
        /// The largest squared distance whose root passes `within`.
        lim: f64,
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
    struct Band1D {
        vals: Vec<f64>,
        order: Vec<(f64, u32)>,
        bound: f64,
        strict: bool,
    }
    /// The candidates of each key, ascending: key k has `items[start[k]..start[k + 1]]`.
    struct Keys {
        /// each focal agent's key, `NO_ROW` for a missing one or one no candidate has
        of: Vec<u32>,
        start: Vec<usize>,
        items: Vec<u32>,
    }
    enum SpatialIndex {
        None,
        Grid(GridCsr),
        Buckets(Buckets),
        Band(Band1D),
        Keys(Keys),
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
    let rad_idx = 1 + fns.iter().filter(|&&f| f != 0).count();
    // rule `k`: the conditions on the candidate alone
    let eval_cand_mask = |k: usize| -> savvy::Result<Option<Option<Vec<bool>>>> {
        if !cp.dist_cand_rest {
            return Ok(Some(None));
        }
        let mut cins: Vec<Vals> = Vec::with_capacity(cand.len() + rest.len());
        for c in &cand {
            cins.push(match c {
                Some(v) => tidyabm_core::expr::lend(v, None),
                None => Vals::Dbl(Cow::Borrowed(&[0.0])),
            });
        }
        cins.extend(rest.iter().cloned());
        let cr = match prog.compute_one(k, &cins, n)? {
            Ok(v) => v,
            Err(d) => {
                expr::note_decline(&d);
                return Ok(None);
            }
        };
        match &cr {
            Vals::Lgl(x) if x.len() == n => Ok(Some(Some(x.iter().map(|&v| v == 1).collect()))),
            Vals::Lgl(x) if x.len() == 1 => Ok(Some(Some(vec![x[0] == 1; n]))),
            _ => decline("a within that is not a condition (R's error)"),
        }
    };
    if let Some((focal, by)) = cp
        .key
        .filter(|_| !cp.dist_cand_rest || rest.iter().all(|v| v.len() == 1))
    {
        let (Some(f), Some(c)) = (
            stacked_pad(groups, focal, &sizes)?,
            stacked_pad(groups, by, &sizes)?,
        ) else {
            return decline("a key column of another kind");
        };
        let Some((of_focal, of_cand, nk)) = join_keys(&f, &c) else {
            return decline("keys that Rust does not join");
        };
        let Some(cm) = eval_cand_mask(rad_idx)? else {
            return Ok(None);
        };
        let kept = |j: usize| of_cand[j] != NO_ROW && cm.as_ref().map_or(true, |m| m[j]);
        let mut start = vec![0usize; nk + 1];
        for j in (0..n).filter(|&j| kept(j)) {
            start[of_cand[j] as usize + 1] += 1;
        }
        for k in 0..nk {
            start[k + 1] += start[k];
        }
        let mut at = start.clone();
        let mut items = vec![0u32; start[nk]];
        for j in (0..n).filter(|&j| kept(j)) {
            let a = &mut at[of_cand[j] as usize];
            items[*a] = j as u32;
            *a += 1;
        }
        cand_mask = cm;
        spatial = SpatialIndex::Keys(Keys {
            of: of_focal,
            start,
            items,
        });
    }
    if cp.dist_bucket
        && n > 64
        && (!cp.dist_cand_rest || rest.iter().all(|v| v.len() == 1))
        && (cp.band_col.is_some() || raw_xy.is_some())
    {
        let mut rins: Vec<Vals> = Vec::with_capacity(cand.len() + rest.len());
        rins.resize_with(cand.len(), || Vals::Dbl(Cow::Borrowed(&[0.0])));
        rins.extend(rest.iter().cloned());
        let rad_opt: Option<f64> = if let Ok(rv) = prog.compute_one(rad_idx, &rins, 1)? {
            match &rv {
                Vals::Dbl(v) if v.len() == 1 && v[0].is_finite() => Some(v[0]),
                Vals::Int(v) if v.len() == 1 && v[0] != NA_INT => Some(f64::from(v[0])),
                _ => None,
            }
        } else {
            None
        };
        let eval_cand_mask = || eval_cand_mask(rad_idx + 1);
        if let Some(r) = rad_opt {
            if r < 0.0 {
                neg_radius = true;
            } else if let Some(bcol) = cp.band_col {
                if let Some(bval) = stacked_pad(groups, bcol, &sizes)? {
                    let bvals_opt: Option<Vec<f64>> = match bval {
                        Vals::Dbl(xs) if xs.len() == n => Some(xs.into_owned()),
                        Vals::Int(xs) if xs.len() == n => Some(
                            xs.iter()
                                .map(|&v| if v == NA_INT { f64::NAN } else { f64::from(v) })
                                .collect(),
                        ),
                        _ => None,
                    };
                    if let Some(bvals) = bvals_opt {
                        let Some(cm) = eval_cand_mask()? else {
                            return Ok(None);
                        };
                        cand_mask = cm;
                        let mut order: Vec<(f64, u32)> = Vec::with_capacity(n);
                        for (j, &v) in bvals.iter().enumerate() {
                            if v.is_finite() && cand_mask.as_ref().map_or(true, |m| m[j]) {
                                order.push((v, j as u32));
                            }
                        }
                        order.sort_by(|a, b| a.0.total_cmp(&b.0));
                        spatial = SpatialIndex::Band(Band1D {
                            vals: bvals,
                            order,
                            bound: r,
                            strict: cp.dist_strict,
                        });
                    }
                }
            } else if let Some((ref vx, ref vy)) = raw_xy {
                if !cp.dims.is_empty() {
                    let is_2d = cp.dims.len() >= 2 && vy.is_some();
                    let Some(cm) = eval_cand_mask()? else {
                        return Ok(None);
                    };
                    cand_mask = cm;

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
                                        let span = (2 * ri + 1) as usize;
                                        let mut offsets = Vec::with_capacity(if is_2d {
                                            span * span
                                        } else {
                                            span
                                        });
                                        let mut row_spans =
                                            Vec::with_capacity(if is_2d { span } else { 1 });
                                        let dy_range = if is_2d { -ri..=ri } else { 0..=0 };
                                        for dy in dy_range {
                                            let dy2 = (dy.abs() as f64).powi(2);
                                            let mut dx_max = -1isize;
                                            for dx in -ri..=ri {
                                                let d = if is_2d {
                                                    ((dx.abs() as f64).powi(2) + dy2).sqrt()
                                                } else {
                                                    dx.abs() as f64
                                                };
                                                let hit =
                                                    if cp.dist_strict { d < r } else { d <= r };
                                                if hit {
                                                    offsets.push((dx, dy, d));
                                                    dx_max = dx_max.max(dx);
                                                }
                                            }
                                            if dx_max >= 0 {
                                                row_spans.push((dy, dx_max));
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
                                        let mut cell_items = vec![0u32; cell_start[ncell] as usize];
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
                                Some(y) => {
                                    Some(vals_as_f64(y, na_real).ok_or_else(|| bad("bucket y"))?)
                                }
                                None => None,
                            };
                            let most = (n as f64).sqrt().max(256.0);
                            let nx_b = nx_f.min(most) as usize;
                            let ny_b = if is_2d { ny_f.min(most) as usize } else { 1 };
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
                            let mut cell_y = vec![0.0f64; total_items];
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
                            let passes = |d2: f64| {
                                let d = d2.sqrt();
                                if cp.dist_strict {
                                    d < r
                                } else {
                                    d <= r
                                }
                            };
                            let mut lim = r * r;
                            while lim < f64::MAX && passes(lim) {
                                lim = f64::from_bits(lim.to_bits() + 1);
                            }
                            while lim > 0.0 && !passes(lim) {
                                lim = f64::from_bits(lim.to_bits() - 1);
                            }
                            if !passes(lim) {
                                lim = -1.0;
                            }
                            spatial = SpatialIndex::Buckets(Buckets {
                                lim,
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
    fn for_grid_row_spans(
        g: &GridCsr,
        geo: &Geo,
        fx: isize,
        fy: isize,
        stride: usize,
        mut f: impl FnMut(usize, usize, usize),
    ) {
        let w_i = g.w as isize;
        let h_i = g.h as isize;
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
                    for_grid_row_spans(g, geo, fx, fy, g.w, |base, lo, hi| {
                        let (s, e) = (g.cell_start[base + lo], g.cell_start[base + hi]);
                        for &ju in &g.cell_items[s as usize..e as usize] {
                            let j = ju as usize;
                            if !self_excl(excl_on, excl_ref, i, j) {
                                on_hit(j, 0.0);
                            }
                        }
                    });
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
                let Some(bx) = b.fbx[i] else { return };
                let (by, fy) = match (b.is_2d, cy) {
                    (true, Some(cy)) => match b.fby[i] {
                        Some(by) => (by, cy[i]),
                        None => return,
                    },
                    _ => (0, 0.0),
                };
                let (fx, nx) = (cx[i], b.nx_b);
                let ty = b.is_2d && geo.ty;
                for dy in -1isize..=1 {
                    let vy = by as isize + dy;
                    let uy = if ty {
                        vy.rem_euclid(b.ny_b as isize) as usize
                    } else if vy >= 0 && vy < b.ny_b as isize {
                        vy as usize
                    } else {
                        continue;
                    };
                    // three cells in a row are one run of candidates, two where x wraps
                    let wrapped = match bx {
                        0 if geo.tx => nx - 1..nx,
                        _ if geo.tx && bx + 1 == nx => 0..1,
                        _ => 0..0,
                    };
                    for c in [bx.saturating_sub(1)..(bx + 2).min(nx), wrapped] {
                        let (s, e) = (b.start[uy * nx + c.start], b.start[uy * nx + c.end]);
                        let mut at = s;
                        // hits picked out without a branch, some at a time, then visited
                        while at < e {
                            let m = (e - at).min(64);
                            let mut hits = [0u8; 64];
                            let mut nh = 0;
                            for (k, (&qx, &qy)) in b.cell_x[at..at + m]
                                .iter()
                                .zip(&b.cell_y[at..at + m])
                                .enumerate()
                            {
                                hits[nh & 63] = k as u8;
                                nh += usize::from(dist2(geo, ty, qx - fx, qy - fy) <= b.lim);
                            }
                            for &k in &hits[..nh] {
                                let p = at + k as usize;
                                let j = b.cell_j[p] as usize;
                                if !self_excl(excl_on, excl_ref, i, j) {
                                    let d = if need_d {
                                        dist2(geo, ty, b.cell_x[p] - fx, b.cell_y[p] - fy).sqrt()
                                    } else {
                                        0.0
                                    };
                                    on_hit(j, d);
                                }
                            }
                            at += m;
                        }
                    }
                }
            }
            SpatialIndex::Band(b) => {
                let vi = b.vals[i];
                if !vi.is_finite() {
                    return;
                }
                let pad = b.bound.abs() * 1e-12 + 1e-12;
                let lo = (vi - b.bound) - pad;
                let hi = (vi + b.bound) + pad;
                let start = b.order.partition_point(|&(v, _)| v < lo);
                let end = b.order.partition_point(|&(v, _)| v <= hi);
                for &(_, ju) in &b.order[start..end] {
                    let j = ju as usize;
                    if excl_on {
                        if let Some(ex) = excl_ref {
                            if ex[j] == ex[i] {
                                continue;
                            }
                        } else if j == i {
                            continue;
                        }
                    }
                    let diff = (b.vals[j] - vi).abs();
                    let ok = if b.strict {
                        diff < b.bound
                    } else {
                        diff <= b.bound
                    };
                    if ok {
                        on_hit(j, pair_d(coord_xy, geo, need_d, i, j));
                    }
                }
            }
            SpatialIndex::Keys(k) => {
                if k.of[i] == NO_ROW {
                    return;
                }
                let k0 = k.of[i] as usize;
                for &ju in &k.items[k.start[k0]..k.start[k0 + 1]] {
                    let j = ju as usize;
                    if !self_excl(excl_on, excl_ref, i, j) {
                        on_hit(j, pair_d(coord_xy, geo, need_d, i, j));
                    }
                }
            }
        }
    }
    /// The distance of a pair, 0 without a space (no formula reads it then).
    #[inline(always)]
    fn pair_d(
        coord_xy: Option<&(Vec<f64>, Option<Vec<f64>>)>,
        geo: &Geo,
        need_d: bool,
        i: usize,
        j: usize,
    ) -> f64 {
        let (true, Some((cx, cy))) = (need_d, coord_xy) else {
            return 0.0;
        };
        let dy = cy.as_ref().map_or(0.0, |y| y[j] - y[i]);
        dist2(geo, cy.is_some() && geo.ty, cx[j] - cx[i], dy).sqrt()
    }
    #[inline(always)]
    fn dist2(geo: &Geo, ty: bool, dx: f64, dy: f64) -> f64 {
        let (mut dx, mut dy) = (dx.abs(), dy.abs());
        if geo.tx {
            dx = dx.min(geo.w - dx);
        }
        if ty {
            dy = dy.min(geo.h - dy);
        }
        dx * dx + dy * dy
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
        let ncell = g.w * g.h;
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
        // Convolve a prefix-sum grid once per cell with a branchless SIMD-friendly interior loop.
        macro_rules! convolve_grid {
            ($T:ty, $pref:expr) => {{
                let w = g.w;
                let h = g.h;
                let stride = w + 1;
                let mut out: Vec<$T> = vec![0 as $T; w * h];
                let pref: &[$T] = $pref;
                for fy in 0..h {
                    let row_out = &mut out[fy * w..(fy + 1) * w];
                    for &(dy, dx_max) in &g.row_spans {
                        let vy = fy as isize + dy;
                        let uy = if geo.ty {
                            vy.rem_euclid(h as isize) as usize
                        } else if vy >= 0 && vy < h as isize {
                            vy as usize
                        } else {
                            continue;
                        };
                        let p = &pref[uy * stride..(uy + 1) * stride];
                        let d = dx_max as usize;
                        if 2 * d + 1 >= w {
                            let tot = p[w];
                            for v in row_out.iter_mut() {
                                *v += tot;
                            }
                        } else {
                            for fx in 0..d {
                                row_out[fx] += if geo.tx {
                                    p[fx + d + 1] + (p[w] - p[w + fx - d])
                                } else {
                                    p[fx + d + 1]
                                };
                            }
                            let mid_lo = &p[0..w - 2 * d];
                            let mid_hi = &p[2 * d + 1..w + 1];
                            let mid_out = &mut row_out[d..w - d];
                            for ((o, &hi), &lo) in mid_out.iter_mut().zip(mid_hi).zip(mid_lo) {
                                *o += hi - lo;
                            }
                            for fx in (w - d)..w {
                                row_out[fx] += if geo.tx {
                                    (p[w] - p[fx - d]) + p[fx + d + 1 - w]
                                } else {
                                    p[w] - p[fx - d]
                                };
                            }
                        }
                    }
                }
                out
            }};
        }
        // Fast u32 direct-scatter path when all rules are NA-free `Count` / `SumInt` on
        // 0/1 indicators (e.g. Rebellion): avoids `g.cell_items` indirection, uses 32-bit
        // prefix sums (2x cache density, 4-wide NEON SIMD convolution), and skips i64 casts.
        let all_small_sum = ncell <= n
            && n < 1_000_000
            && rules.iter().all(|rule| match *rule {
                GridRule::Count => true,
                GridRule::SumInt { col, .. } => col.iter().all(|&v| v == 0 || v == 1),
                _ => false,
            });
        let self_in_stencil = g.row_spans.iter().any(|&(dy, _)| dy == 0);
        if all_small_sum {
            let cell_total = convolve_grid!(u32, &pref_total);
            let mut pref_buf = vec![0u32; plen];
            let mut cell_sums: Vec<Option<Vec<u32>>> = Vec::with_capacity(nr);
            let mut outs: Vec<OutCol> = Vec::with_capacity(nr);
            for rule in rules {
                match *rule {
                    GridRule::Count => {
                        cell_sums.push(None);
                        outs.push(OutCol::Int(vec![0i32; n]));
                    }
                    GridRule::SumInt { col, .. } => {
                        pref_buf.fill(0);
                        for j in 0..n {
                            if col[j] != 0 && cand_mask.as_ref().map_or(true, |m| m[j]) {
                                let base = if g.is_2d {
                                    g.gy[j] as usize * stride
                                } else {
                                    0
                                };
                                pref_buf[base + g.gx[j] as usize + 1] += 1;
                            }
                        }
                        for uy in 0..g.h {
                            let row = &mut pref_buf[uy * stride..(uy + 1) * stride];
                            let mut acc = 0u32;
                            for v in row.iter_mut().skip(1) {
                                acc += *v;
                                *v = acc;
                            }
                        }
                        cell_sums.push(Some(convolve_grid!(u32, &pref_buf)));
                        outs.push(OutCol::Int(vec![NA_INT; n]));
                    }
                    _ => unreachable!(),
                }
            }
            let mut seen = vec![false; n];
            let mut any_rows = false;
            for i in 0..n {
                let c = g.gx[i] as usize + if g.is_2d { g.gy[i] as usize * g.w } else { 0 };
                let excl_self =
                    excl_on && self_in_stencil && cand_mask.as_ref().map_or(true, |m| m[i]);
                let tot = cell_total[c] - u32::from(excl_self);
                if tot == 0 {
                    continue;
                }
                seen[i] = true;
                any_rows = true;
                for (r, rule) in rules.iter().enumerate() {
                    let OutCol::Int(ref mut v) = outs[r] else {
                        unreachable!();
                    };
                    match *rule {
                        GridRule::Count => v[i] = tot as i32,
                        GridRule::SumInt { col, .. } => {
                            let s = cell_sums[r].as_ref().unwrap()[c]
                                - if excl_self { col[i] as u32 } else { 0 };
                            v[i] = s as i32;
                        }
                        _ => unreachable!(),
                    }
                }
            }
            if !any_rows {
                return Ok(None);
            }
            return Ok(Some((
                outs.into_iter().map(OutCol::into_vals).collect(),
                seen,
            )));
        }
        struct RulePref {
            sum: Vec<i64>,
            na: Option<Vec<u32>>,
        }
        let build_pref = |col: &[i32], want: Option<i32>| -> RulePref {
            let has_na = col.contains(&NA_INT);
            let mut pref_sum = vec![0i64; plen];
            let mut pref_na = has_na.then(|| vec![0u32; plen]);
            for uy in 0..g.h {
                let cbase = uy * g.w;
                let pbase = uy * stride;
                let mut acc = 0i64;
                let mut na_acc = 0u32;
                for ux in 0..g.w {
                    let c = cbase + ux;
                    let s = g.cell_start[c] as usize;
                    let e = g.cell_start[c + 1] as usize;
                    for &ju in &g.cell_items[s..e] {
                        let v = col[ju as usize];
                        if let Some(w) = want {
                            if v == w {
                                acc += 1;
                            } else if v == NA_INT {
                                na_acc += 1;
                            }
                        } else if v == NA_INT {
                            na_acc += 1;
                        } else {
                            acc += i64::from(v);
                        }
                    }
                    pref_sum[pbase + ux + 1] = acc;
                    if let Some(ref mut na_p) = pref_na {
                        na_p[pbase + ux + 1] = na_acc;
                    }
                }
            }
            RulePref {
                sum: pref_sum,
                na: pref_na,
            }
        };
        let mut rule_prefs: Vec<Option<RulePref>> = Vec::with_capacity(nr);
        let mut outs: Vec<OutCol> = Vec::with_capacity(nr);
        for rule in rules {
            match *rule {
                GridRule::Count => {
                    rule_prefs.push(None);
                    outs.push(OutCol::Int(vec![0i32; n]));
                }
                GridRule::SumInt { col, .. } | GridRule::MeanInt { col, .. } => {
                    rule_prefs.push(Some(build_pref(col, None)));
                    outs.push(if matches!(*rule, GridRule::SumInt { .. }) {
                        OutCol::Int(vec![NA_INT; n])
                    } else {
                        OutCol::Dbl(vec![na_real; n])
                    });
                }
                GridRule::AnyLgl { col, .. } | GridRule::AllLgl { col, .. } => {
                    let want = i32::from(matches!(*rule, GridRule::AnyLgl { .. }));
                    rule_prefs.push(Some(build_pref(col, Some(want))));
                    outs.push(OutCol::Lgl(vec![NA_INT; n]));
                }
            }
        }
        let mut seen = vec![false; n];
        let mut any_rows = false;
        let use_cell_conv = ncell <= n;
        let cell_total: Vec<u32> = if use_cell_conv {
            convolve_grid!(u32, &pref_total)
        } else {
            Vec::new()
        };
        let cell_sums: Vec<Option<Vec<i64>>> = if use_cell_conv {
            rule_prefs
                .iter()
                .map(|rp| rp.as_ref().map(|p| convolve_grid!(i64, &p.sum)))
                .collect()
        } else {
            Vec::new()
        };
        let cell_nas: Vec<Option<Vec<u32>>> = if use_cell_conv {
            rule_prefs
                .iter()
                .map(|rp| {
                    rp.as_ref()
                        .and_then(|p| p.na.as_ref().map(|na| convolve_grid!(u32, na)))
                })
                .collect()
        } else {
            Vec::new()
        };
        let mut rule_sums = vec![0i64; nr];
        let mut rule_nas = vec![0u32; nr];
        for i in 0..n {
            let mut total_cnt: u32 = 0;
            if use_cell_conv {
                let c = g.gx[i] as usize + if g.is_2d { g.gy[i] as usize * g.w } else { 0 };
                total_cnt = cell_total[c];
                for r in 0..nr {
                    rule_sums[r] = cell_sums[r].as_ref().map_or(0, |v| v[c]);
                    rule_nas[r] = cell_nas[r].as_ref().map_or(0, |v| v[c]);
                }
            } else {
                let fx = g.gx[i] as isize;
                let fy = if g.is_2d { g.gy[i] as isize } else { 0 };
                rule_sums.fill(0);
                rule_nas.fill(0);
                for_grid_row_spans(g, geo, fx, fy, g.w + 1, |base, lo, hi| {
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
            }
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
                    GridRule::SumInt { col, narm } | GridRule::MeanInt { col, narm } => {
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
                        let has_na = !narm && na_c > 0;
                        match &mut outs[r] {
                            OutCol::Int(v) => v[i] = finalize_int_sum(s, has_na)?,
                            OutCol::Dbl(v) => {
                                v[i] = finalize_int_mean(
                                    s,
                                    i64::from(total_cnt - na_c),
                                    has_na,
                                    na_real,
                                    empty_nan_int,
                                );
                            }
                            _ => {}
                        }
                    }
                    GridRule::AnyLgl { col, narm } | GridRule::AllLgl { col, narm } => {
                        let is_any = matches!(*rule, GridRule::AnyLgl { .. });
                        let want = i32::from(is_any);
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
                        if let OutCol::Lgl(ref mut v) = outs[r] {
                            v[i] = finalize_anyall(is_any, hits > 0, na_c > 0, narm);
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
        let map_rows = |f: &dyn Fn(usize) -> f64| -> Vec<f64> {
            match rows {
                None => (0..n).map(f).collect(),
                Some(rs) => rs.iter().copied().map(f).collect(),
            }
        };
        let mut ins = Vec::with_capacity(cand.len() + rest.len());
        for (col_k, (c, o)) in cand.iter().zip(&own).enumerate() {
            ins.push(match (c, o) {
                (Some(v), _) => match rows {
                    None => tidyabm_core::expr::lend(v, None),
                    Some(r) => tidyabm_core::expr::take(v, r),
                },
                (None, Some(v)) => tidyabm_core::expr::take(v, &[i]),
                (None, None) => match geo_vars[col_k] {
                    GeoVar::Dx | GeoVar::Dy => {
                        let is_y = geo_vars[col_k] == GeoVar::Dy;
                        let (cx, cy) = cxy.as_ref().expect("has_dx_dy");
                        let (coord, dim, torus) = if is_y {
                            (cy.as_ref().expect("has_dy_y").as_slice(), geo.h, geo.ty)
                        } else {
                            (cx.as_slice(), geo.w, geo.tx)
                        };
                        let fi = coord[i];
                        Vals::Dbl(Cow::Owned(map_rows(&|j| {
                            space_disp_pair(coord[j], fi, dim, torus)
                        })))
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
                            Vals::Dbl(Cow::Owned(map_rows(&|j| {
                                space_dist_pair(
                                    cx[j],
                                    cy.as_ref().map(|y| y[j]),
                                    cx[i],
                                    fy,
                                    &cp.dims,
                                    &cp.torus,
                                )
                            })))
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
    // every focal agent with the same key gets the same values: computed for the first
    let once_per_key = match &spatial {
        SpatialIndex::Keys(k)
            if !cp.dist_excl_self && !cp.dist_has_rest && cp.cand_only.iter().all(|&b| b) =>
        {
            Some(k)
        }
        _ => None,
    };
    let mut first_of_key = vec![usize::MAX; once_per_key.map_or(0, |k| k.start.len())];
    let mut fused_rules: Option<Vec<FusedOp>> = if !matches!(spatial, SpatialIndex::None)
        && once_per_key.is_none()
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
        && fns.iter().all(|&f| f < 5)
        && rest.iter().all(|v| v.len() == 1);

    /// The pairs of the agent `(u, x, y)` with the candidates within `lim`, which go to the
    /// front of `out`; how many. Every candidate is written, a hit moves on to the next
    /// place: about one in two hits, which a branch cannot foresee.
    #[inline(never)]
    fn sym_scan(
        geo: &Geo,
        ty: bool,
        lim: f64,
        (u, x, y): (u32, f64, f64),
        (js, xs, ys): (&[u32], &[f64], &[f64]),
        (vs, ds): (&mut [u32], &mut [f64]),
        deg: &mut [u32],
    ) -> usize {
        let m = js.len();
        let (xs, ys, vs, ds) = (&xs[..m], &ys[..m], &mut vs[..m], &mut ds[..m]);
        let geo = *geo;
        let mut k = 0;
        for c in 0..m {
            let d2 = dist2(&geo, ty, xs[c] - x, ys[c] - y);
            // `k` counts the hits before this candidate, so it is below `m`
            (vs[k], ds[k]) = (js[c], d2);
            let hit = d2 <= lim;
            deg[js[c] as usize] += u32::from(hit);
            k += usize::from(hit);
        }
        deg[u as usize] += k as u32;
        k
    }

    /// Every within-radius pair of the cell buckets once, then as a CSR of ascending
    /// candidates per focal row in `scr.offsets` / `sorted_j` / `sorted_d`; the number of
    /// directed pairs.
    fn sym_csr(
        b: &Buckets,
        geo: &Geo,
        need_pair_d: bool,
        with_self: bool,
        n: usize,
        scr: &mut SymPairScratch,
    ) -> usize {
        let SymPairScratch {
            runs,
            ahead: own_run,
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
        runs.clear();
        v_vec.clear();
        d_vec.clear();
        deg.clear();
        deg.resize(n, 0);
        let ty = b.is_2d && geo.ty;
        let (nx, ny) = (b.nx_b, b.ny_b);
        let mut hits = 0usize;
        let mut scan = |p: usize, q: std::ops::Range<usize>| {
            let end = hits + q.len();
            if v_vec.len() < end {
                let to = end.max(2 * v_vec.len()).max(1024);
                v_vec.resize(to, 0);
                d_vec.resize(to, 0.0);
            }
            let k = sym_scan(
                geo,
                ty,
                b.lim,
                (b.cell_j[p], b.cell_x[p], b.cell_y[p]),
                (&b.cell_j[q.clone()], &b.cell_x[q.clone()], &b.cell_y[q]),
                (&mut v_vec[hits..end], &mut d_vec[hits..end]),
                deg,
            );
            hits += k;
            match runs.last_mut() {
                Some(r) if r.0 == b.cell_j[p] => r.1 = hits,
                _ => runs.push((b.cell_j[p], hits)),
            }
        };
        for by in 0..ny {
            // the row of cells ahead
            let ahead = match by + 1 {
                y if y < ny => Some(y * nx),
                _ if ty => Some(0),
                _ => None,
            };
            for bx in 0..nx {
                let c1 = bx + by * nx;
                let (s1, e1) = (b.start[c1], b.start[c1 + 1]);
                if s1 == e1 {
                    continue;
                }
                let last = bx + 1 == nx;
                let cells =
                    |r: usize, x: std::ops::Range<usize>| b.start[r + x.start]..b.start[r + x.end];
                // the rest of its own cell and the next one, then the three cells ahead:
                // side by side they are one run of candidates, two where x wraps
                let own_end = b.start[c1 + if last { 1 } else { 2 }];
                let mut more = [0..0, 0..0, 0..0];
                if last && geo.tx {
                    more[0] = cells(by * nx, 0..1);
                }
                if let Some(r) = ahead {
                    more[1] = cells(r, bx.saturating_sub(1)..(bx + 2).min(nx));
                    if geo.tx && bx == 0 {
                        more[2] = cells(r, nx - 1..nx);
                    } else if geo.tx && last {
                        more[2] = cells(r, 0..1);
                    }
                }
                for p in s1..e1 {
                    scan(p, p + 1..own_end);
                    for q in more.iter().filter(|q| !q.is_empty()) {
                        scan(p, q.clone());
                    }
                }
            }
        }

        d_vec.truncate(hits);
        if need_pair_d {
            d_vec.iter_mut().for_each(|d| *d = d.sqrt());
        }
        if with_self {
            deg.iter_mut().for_each(|d| *d += 1);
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

        sorted_j.resize(total, 0);
        if need_pair_d {
            sorted_d.resize(total, 0.0);
        }
        own_run.clear();
        own_run.resize(n, (0, 0));
        let mut a = 0;
        for &(u, e) in runs.iter() {
            own_run[u as usize] = (a, e);
            a = e;
        }
        // Pass A: for each agent, the agents that have it in their run.
        cur.clear();
        let mut at = 0;
        for (&d, &(a, e)) in deg.iter().zip(own_run.iter()) {
            cur.push(at);
            at += d as usize - (e - a) - usize::from(with_self);
        }
        tmp_j.resize(hits, 0);
        if need_pair_d {
            tmp_d.resize(hits, 0.0);
        }
        // slices held here: through the scratch, their addresses are read again per pair
        let (cur, offsets) = (&mut cur[..], &mut offsets[..]);
        let (tmp_j, tmp_d) = (&mut tmp_j[..], &mut tmp_d[..]);
        let (sorted_j, sorted_d) = (&mut sorted_j[..], &mut sorted_d[..]);
        // `i` with its distance goes to the next place of each row `vs`
        #[inline(always)]
        fn put(
            i: u32,
            vs: &[u32],
            ds: Option<&[f64]>,
            next: &mut [usize],
            to: (&mut [u32], &mut [f64]),
        ) {
            if let Some(ds) = ds {
                for (&v, &d) in vs.iter().zip(ds) {
                    let dst = next[v as usize];
                    next[v as usize] = dst + 1;
                    (to.0[dst], to.1[dst]) = (i, d);
                }
            } else {
                for &v in vs {
                    let dst = next[v as usize];
                    next[v as usize] = dst + 1;
                    to.0[dst] = i;
                }
            }
        }
        for &(u, e) in runs.iter() {
            let a = own_run[u as usize].0;
            let ds = need_pair_d.then(|| &d_vec[a..e]);
            put(u, &v_vec[a..e], ds, cur, (tmp_j, tmp_d));
        }
        // Pass B: agent by agent into the rows of its neighbours, so each row lists its
        // candidates in ascending order (`cur` holds where each list of pass A ends).
        let mut from = 0;
        for i in 0..n {
            let (a, e) = own_run[i];
            let ds = need_pair_d.then(|| &d_vec[a..e]);
            put(i as u32, &v_vec[a..e], ds, offsets, (sorted_j, sorted_d));
            let ds = need_pair_d.then(|| &tmp_d[from..cur[i]]);
            put(
                i as u32,
                &tmp_j[from..cur[i]],
                ds,
                offsets,
                (sorted_j, sorted_d),
            );
            from = cur[i];
            if with_self {
                put(
                    i as u32,
                    &[i as u32],
                    need_pair_d.then_some(&[0.0][..]),
                    offsets,
                    (sorted_j, sorted_d),
                );
            }
        }
        // each row's place moved on to where the next one starts
        offsets.copy_within(0..n, 1);
        offsets[0] = 0;

        total
    }

    /// What [`sym_csr()`] lists, each focal agent's row by itself on `nth` threads.
    #[allow(clippy::too_many_arguments)]
    fn csr_by_rows(
        spatial: &SpatialIndex,
        coord_xy: Option<&(Vec<f64>, Option<Vec<f64>>)>,
        geo: &Geo,
        need_pair_d: bool,
        excl_on: bool,
        n: usize,
        (nth, bsz): (usize, usize),
        scr: &mut SymPairScratch,
    ) -> usize {
        #[derive(Default)]
        struct Rows {
            start: usize,
            j: Vec<u32>,
            d: Vec<f64>,
            ends: Vec<usize>,
        }
        let mut parts: Vec<Rows> = (0..n)
            .step_by(bsz)
            .map(|start| Rows {
                start,
                ..Rows::default()
            })
            .collect();
        run_blocks(parts.iter_mut().collect(), nth, |part: &mut &mut Rows| {
            let mut row: Vec<(u32, f64)> = Vec::new();
            for i in part.start..(part.start + bsz).min(n) {
                row.clear();
                visit_spatial_i(
                    spatial,
                    coord_xy,
                    geo,
                    need_pair_d,
                    i,
                    excl_on,
                    None,
                    |j, d| row.push((j as u32, d)),
                );
                row.sort_unstable_by_key(|&(j, _)| j);
                part.j.extend(row.iter().map(|r| r.0));
                if need_pair_d {
                    part.d.extend(row.iter().map(|r| r.1));
                }
                let end = part.j.len();
                part.ends.push(end);
            }
        });
        scr.offsets.clear();
        scr.offsets.push(0);
        scr.sorted_j.clear();
        scr.sorted_d.clear();
        for p in &parts {
            let base = scr.sorted_j.len();
            scr.offsets.extend(p.ends.iter().map(|e| base + e));
            scr.sorted_j.extend_from_slice(&p.j);
            scr.sorted_d.extend_from_slice(&p.d);
        }
        scr.sorted_j.len()
    }

    // (the pair scan lists every agent once, itself too where `within` keeps it)
    let sym_buckets = match &spatial {
        SpatialIndex::Buckets(b)
            if b.all_finite
                && !has_cand_mask
                && !cp.dist_has_rest
                && excl_ref.is_none()
                && n <= u32::MAX as usize =>
        {
            Some(b)
        }
        _ => None,
    };

    let list_pairs = |b: &Buckets,
                      xy: Option<&(Vec<f64>, Option<Vec<f64>>)>,
                      need_pair_d: bool,
                      scr: &mut SymPairScratch| {
        let est = 3 * n * n / (b.nx_b * b.ny_b);
        let by = block_plan(n, est);
        if by.0 > 1 {
            csr_by_rows(&spatial, xy, &geo, need_pair_d, excl_on, n, by, scr)
        } else {
            sym_csr(b, &geo, need_pair_d, !excl_on, n, scr)
        }
    };

    let collect_kept_i = |i: usize,
                          need_sort: bool,
                          need_d: bool,
                          cxy: &Option<(Vec<f64>, Option<Vec<f64>>)>,
                          kept: &mut Vec<usize>,
                          kd: &mut Vec<f64>,
                          kept_kd: &mut Vec<(usize, f64)>|
     -> savvy::Result<Option<()>> {
        if !matches!(spatial, SpatialIndex::None) {
            if need_sort && need_d {
                visit_spatial_i(
                    &spatial,
                    cxy.as_ref(),
                    &geo,
                    true,
                    i,
                    excl_on,
                    excl_ref,
                    |j, d| kept_kd.push((j, d)),
                );
                kept_kd.sort_unstable_by_key(|&(j, _)| j);
                for &(j, d) in kept_kd.iter() {
                    kept.push(j);
                    kd.push(d);
                }
            } else if need_sort {
                visit_spatial_i(
                    &spatial,
                    cxy.as_ref(),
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
                    cxy.as_ref(),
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
                let keep = match prog.compute_one(0, &build_at(i, Some(kept), Some(kd), cxy), kn)? {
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
            let keep = match prog.compute_one(0, &build_at(i, None, None, cxy), n)? {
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
        Ok(Some(()))
    };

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
            impl Acc {
                #[inline]
                fn push(&mut self, fn_code: u8, narm: bool, e: i32) {
                    if fn_code <= 2 {
                        if e == NA_INT {
                            if !narm {
                                self.has_na = true;
                            }
                        } else {
                            self.s += i64::from(e);
                            self.cnt += 1;
                        }
                    } else if !self.hit {
                        let want = i32::from(fn_code == 3);
                        if e == want {
                            self.hit = true;
                        } else if e == NA_INT {
                            self.has_na = true;
                        }
                    }
                }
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
                    let self_in_stencil = g.row_spans.iter().any(|&(dy, _)| dy == 0);
                    let scan_block = |blk: &mut EqBlk| -> bool {
                        let mut any = false;
                        for k in 0..blk.seen.len() {
                            let i = blk.start + k;
                            let q = col[i];
                            let fx = g.gx[i] as isize;
                            let fy = if g.is_2d { g.gy[i] as isize } else { 0 };
                            let mut s_cnt: u32 = 0;
                            let mut match_cnt: u32 = 0;
                            for_grid_row_spans(g, &geo, fx, fy, g.w, |base, lo, hi| {
                                let (s, e) = (g.cell_start[base + lo], g.cell_start[base + hi]);
                                let sl = &cell_vals[s as usize..e as usize];
                                s_cnt += sl.len() as u32;
                                match_cnt +=
                                    sl.iter().map(|&p| u32::from((p == q) == eq)).sum::<u32>();
                            });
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
                            let val = match finalize_int_sum(s, has_na) {
                                Ok(v) => v,
                                Err(why) => return decline(why),
                            };
                            if let OutCol::Int(ref mut v) = outs[0] {
                                v[i] = val;
                            }
                        } else if let OutCol::Dbl(ref mut v) = outs[0] {
                            v[i] = finalize_int_mean(s, cnt, has_na, na_real, empty_nan_int);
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
                                        a.push(*fn_code, *narm, col[j]);
                                    }
                                    FusedOp::EqOwn {
                                        fn_code,
                                        narm,
                                        eq,
                                        col,
                                    } => {
                                        let cmp = match col {
                                            FusedCol::Int(x) => {
                                                let (p, q) = (x[j], x[i]);
                                                if p == NA_INT || q == NA_INT {
                                                    NA_INT
                                                } else {
                                                    i32::from((p == q) == *eq)
                                                }
                                            }
                                            FusedCol::Dbl(x) => {
                                                let (p, q) = (x[j], x[i]);
                                                if p.is_nan() || q.is_nan() {
                                                    NA_INT
                                                } else {
                                                    i32::from((p == q) == *eq)
                                                }
                                            }
                                            FusedCol::Str(x) => {
                                                let (p, q) = (x[j], x[i]);
                                                if p == na_str || q == na_str {
                                                    NA_INT
                                                } else {
                                                    i32::from((p == q) == *eq)
                                                }
                                            }
                                        };
                                        a.push(*fn_code, *narm, cmp);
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
                                let val = match finalize_int_sum(a.s, a.has_na) {
                                    Ok(v) => v,
                                    Err(why) => return decline(why),
                                };
                                if let OutCol::Int(ref mut v) = outs[r] {
                                    v[i] = val;
                                }
                            }
                            2 => {
                                if let OutCol::Dbl(ref mut v) = outs[r] {
                                    v[i] = finalize_int_mean(
                                        a.s,
                                        a.cnt,
                                        a.has_na,
                                        na_real,
                                        empty_nan_int,
                                    );
                                }
                            }
                            3 | 4 => {
                                if let OutCol::Lgl(ref mut v) = outs[r] {
                                    v[i] = finalize_anyall(f == 3, a.hit, a.has_na, narm[r]);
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
                Some(v) => tidyabm_core::expr::lend(v, None),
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
        // decimals add up in another order than R's: only under the default generator
        let side = cp.side.filter(|_| {
            (!cp.dist_excl_self || cp.side.is_some_and(|s| s.1 % 2 == 1))
                && !cp.dist_has_rest
                && (crate::rng::is_fast_active()
                    || !cand_vals.iter().any(|v| matches!(v, Some(Vals::Dbl(_)))))
        });
        let side_vals = match side {
            Some((c, op)) => match stacked_pad(groups, c, &sizes)? {
                Some(v @ (Vals::Dbl(_) | Vals::Int(_))) => {
                    vals_as_f64(&v, f64::NAN).map(|v| (v, op))
                }
                _ => None,
            },
            None => None,
        };
        if let Some((x, op)) = side_vals {
            let Some(mask) = eval_cand_mask(rad_idx)? else {
                return Ok(None);
            };
            match side_agg(
                &x,
                op,
                mask.as_deref(),
                fns,
                narm,
                &cand_vals,
                na_real,
                [empty_nan_int, empty_nan_dbl],
            ) {
                Ok(Some(res)) => res,
                Ok(None) => return decline("nobody has a neighbour"),
                Err(why) => return decline(why),
            }
        } else if let (SpatialIndex::Grid(ref g), Some(ref rules)) = (&spatial, grid_rules) {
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
            if !matches!(spatial, SpatialIndex::Grid(_) | SpatialIndex::Buckets(_)) && cp.has_dist {
                ensure_coord_xy(&mut coord_xy)?;
            }
            let mut seen = vec![false; n];
            let mut any_rows = false;
            let mut kept: Vec<usize> = Vec::new();
            let mut kd: Vec<f64> = Vec::new();
            let mut kept_kd: Vec<(usize, f64)> = Vec::new();
            // only where the order counts: a count of hits needs no list
            let lists = sym_buckets.filter(|_| need_sort).map(|b| {
                let mut scr = SymPairScratch::default();
                list_pairs(b, coord_xy.as_ref(), false, &mut scr);
                scr
            });
            for i in 0..n {
                if let Some(k) = once_per_key.filter(|k| k.of[i] != NO_ROW) {
                    let first = &mut first_of_key[k.of[i] as usize];
                    if *first != usize::MAX {
                        for o in &mut outs {
                            match o {
                                OutCol::Int(v) | OutCol::Lgl(v) => v[i] = v[*first],
                                OutCol::Dbl(v) => v[i] = v[*first],
                            }
                        }
                        seen[i] = seen[*first];
                        continue;
                    }
                    *first = i;
                }
                kept.clear();
                kd.clear();
                kept_kd.clear();
                if let Some(l) = &lists {
                    if !l.sorted_j.is_empty() {
                        let row = &l.sorted_j[l.offsets[i]..l.offsets[i + 1]];
                        kept.extend(row.iter().map(|&j| j as usize));
                    }
                } else if collect_kept_i(
                    i,
                    need_sort,
                    cp.dist_has_rest,
                    &coord_xy,
                    &mut kept,
                    &mut kd,
                    &mut kept_kd,
                )?
                .is_none()
                {
                    return Ok(None);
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
                                    let val = match finalize_int_sum(s, has_na) {
                                        Ok(v) => v,
                                        Err(why) => return decline(why),
                                    };
                                    if let OutCol::Int(ref mut out) = outs[r] {
                                        out[i] = val;
                                    }
                                } else if let OutCol::Dbl(ref mut out) = outs[r] {
                                    out[i] =
                                        finalize_int_mean(s, cnt, has_na, na_real, empty_nan_int);
                                }
                            }
                            Vals::Str(_) => return decline("a summary of strings"),
                        },
                        3 | 4 => {
                            let Vals::Lgl(x) = cv else {
                                return decline("any()/all() of other than logicals");
                            };
                            let want = i32::from(f == 3);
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
                            if let OutCol::Lgl(ref mut out) = outs[r] {
                                out[i] = finalize_anyall(f == 3, hit, na, narm[r]);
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
        if (!matches!(spatial, SpatialIndex::Grid(_) | SpatialIndex::Buckets(_)) && cp.has_dist)
            || has_dx_dy
        {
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
        let mut seen = vec![false; n];
        // the other formulas: their columns, the pairs taken at a time (an agent's where
        // a value is not one per pair), and the agents that repeat another's values
        let mut vals: Vec<Option<Vals<'static>>> = vec![None; nr];
        let chunk = if rest.iter().all(|v| v.len() == 1) {
            4096
        } else {
            1
        };
        let mut same_as: Vec<(usize, usize)> = Vec::new();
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
        let mut gather_bufs: Vec<Option<Vals<'static>>> = cand
            .iter()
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
                    GeoVar::Dx | GeoVar::Dy => Some(Vals::Dbl(Cow::Owned(Vec::with_capacity(512)))),
                    _ => None,
                },
            })
            .collect();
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

        let pair_rows: Vec<bool> = (0..cand.len() + rest.len())
            .map(|k| k < cand.len() && (geo_vars[k] != GeoVar::Dist || cp.rules_need_dist))
            .collect();
        let mut flush_chunk = |pj: &mut Vec<usize>,
                               pd: &mut Vec<f64>,
                               seg_agent: &mut Vec<usize>,
                               seg_end: &mut Vec<usize>,
                               out_cols: &mut Vec<Option<OutCol>>,
                               vals: &mut Vec<Option<Vals<'static>>>|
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
                        Some(v) => tidyabm_core::expr::lend(v, None),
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
                if !pair_mode {
                    let sizes: Vec<usize> = (0..seg_end.len())
                        .map(|k| seg_end[k] - if k == 0 { 0 } else { seg_end[k - 1] })
                        .collect();
                    let mut p = 1;
                    for (r, &f) in fns.iter().enumerate() {
                        if f == 5 {
                            if one_per_group(
                                prog,
                                p,
                                &pair_ins,
                                &pair_rows,
                                &sizes,
                                seg_agent,
                                &mut vals[r],
                                n,
                            )?
                            .is_none()
                            {
                                return Ok(None);
                            }
                            p += 1;
                            continue;
                        }
                        // an aggregate's argument is elementwise
                        let v = if f == 0 {
                            None
                        } else {
                            p += 1;
                            match prog.compute_one(p - 1, &pair_ins, np)? {
                                Ok(v) => Some(recycle(v, np)),
                                Err(d) => {
                                    expr::note_decline(&d);
                                    return Ok(None);
                                }
                            }
                        };
                        let mut a = 0;
                        for (&i, &b) in seg_agent.iter().zip(seg_end.iter()) {
                            let one = match &v {
                                None => One::I((b - a) as i32),
                                Some(v) => match summarise(
                                    f,
                                    narm[r],
                                    v,
                                    a,
                                    b,
                                    na_real,
                                    empty_nan_dbl,
                                    empty_nan_int,
                                ) {
                                    Ok(o) => o,
                                    Err(why) => return decline(why),
                                },
                            }
                            .vals();
                            let o = vals[r].get_or_insert_with(|| match f {
                                0 => Vals::Int(Cow::Owned(vec![0; n])),
                                _ => na_like(&one, n),
                            });
                            if !put_at(o, &one, 1, |_| i, |_| 0) {
                                return decline("summaries of different types");
                            }
                            a = b;
                        }
                    }
                    pj.clear();
                    pd.clear();
                    seg_agent.clear();
                    seg_end.clear();
                    return Ok(Some(()));
                }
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
                    let mut each =
                        |expr_idx: usize, v: Vals| -> savvy::Result<Result<(), Decline>> {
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
                                (1 | 2, Vals::Int(x) | Vals::Lgl(x)) => {
                                    if out_cols[r].is_none() {
                                        out_cols[r] = Some(if f == 1 {
                                            OutCol::Int(vec![NA_INT; n])
                                        } else {
                                            OutCol::Dbl(vec![na_real; n])
                                        });
                                    }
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
                                        match out_cols[r] {
                                            Some(OutCol::Int(ref mut out)) if f == 1 => {
                                                match finalize_int_sum(s, has_na) {
                                                    Ok(v) => out[i] = v,
                                                    Err(why) => return Ok(Err(Decline(why))),
                                                }
                                            }
                                            Some(OutCol::Dbl(ref mut out)) if f == 2 => {
                                                out[i] = finalize_int_mean(
                                                    s,
                                                    cnt,
                                                    has_na,
                                                    na_real,
                                                    empty_nan_int,
                                                );
                                            }
                                            _ => {
                                                return Ok(Err(Decline(
                                                    "summaries of different types",
                                                )));
                                            }
                                        }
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
                                    let want = i32::from(f == 3);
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
                                        out[i] = finalize_anyall(f == 3, hit, na, nr);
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
                        };
                    let done = match prog.try_compute_range_scratch(
                        1,
                        1 + n_expr_rules,
                        &pair_ins,
                        np,
                        |vals| {
                            for (k, v) in vals.iter().enumerate() {
                                if let Err(d) = each(k, tidyabm_core::expr::lend(v, None))? {
                                    return Ok(Err(d));
                                }
                            }
                            Ok(Ok(()))
                        },
                    )? {
                        Some(r) => r,
                        None => {
                            let mut d = prog.compute_range(1, 1 + n_expr_rules, &pair_ins, np)?;
                            match &mut d {
                                Ok(res) => {
                                    let mut out = Ok(());
                                    for (k, v) in std::mem::take(res).into_iter().enumerate() {
                                        if let Err(dec) = each(k, v)? {
                                            out = Err(dec);
                                            break;
                                        }
                                    }
                                    out
                                }
                                Err(dec) => Err(*dec),
                            }
                        }
                    };
                    match done {
                        Ok(_) => {}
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

        if let Some(b) = sym_buckets.filter(|_| pair_mode) {
            let need_pair_d = cp.rules_need_dist;
            let res: savvy::Result<Option<()>> = SYM_SCRATCH.with(|cell| {
                let mut scr = cell.borrow_mut();
                let total = list_pairs(b, coord_xy.as_ref(), need_pair_d, &mut scr);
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
                let (nth, bsz) = match block_plan(n, total) {
                    // one thread: blocks of some 1,000 pairs, which stay in the cache
                    (1, _) => (1, (n * 1024 / total).clamp(1, n)),
                    by => by,
                };
                if !has_dx_dy && n_expr_rules > 0 && fns.iter().all(|&f| f <= 2) {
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
                    };
                    if let Some(cols) = csr_blocks(prog, &inp, &mut seen, n, nth, bsz) {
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
                            &mut vals,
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
                if let Some(k) = once_per_key.filter(|k| k.of[i] != NO_ROW) {
                    let first = &mut first_of_key[k.of[i] as usize];
                    if *first != usize::MAX {
                        same_as.push((i, *first));
                        continue;
                    }
                    *first = i;
                }
                kept.clear();
                kd.clear();
                kept_kd.clear();
                if collect_kept_i(
                    i,
                    need_sort,
                    need_d,
                    &coord_xy,
                    &mut kept,
                    &mut kd,
                    &mut kept_kd,
                )?
                .is_none()
                {
                    return Ok(None);
                }
                if kept.is_empty() {
                    continue;
                }
                any_rows = true;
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
                if pj.len() >= if pair_mode { 512 } else { chunk }
                    && flush_chunk(
                        &mut pj,
                        &mut pd,
                        &mut seg_agent,
                        &mut seg_end,
                        &mut out_cols,
                        &mut vals,
                    )?
                    .is_none()
                {
                    return Ok(None);
                }
            }
        }
        if !any_rows {
            return decline("nobody has a neighbour");
        }
        if flush_chunk(
            &mut pj,
            &mut pd,
            &mut seg_agent,
            &mut seg_end,
            &mut out_cols,
            &mut vals,
        )?
        .is_none()
        {
            return Ok(None);
        }
        let cols = if pair_mode {
            out_cols
                .into_iter()
                .map(|o| o.ok_or_else(|| bad("pair values")).map(OutCol::into_vals))
                .collect::<savvy::Result<Vec<_>>>()?
        } else {
            vals.into_iter()
                .map(|v| {
                    let mut v = v.ok_or_else(|| bad("cross values"))?;
                    let from = v.clone();
                    put_at(
                        &mut v,
                        &from,
                        same_as.len(),
                        |k| same_as[k].0,
                        |k| same_as[k].1,
                    );
                    Ok(v)
                })
                .collect::<savvy::Result<Vec<_>>>()?
        };
        for &(i, first) in &same_as {
            seen[i] = seen[first];
        }
        (cols, seen)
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
    let Some(writes) = slice_nb_writes(
        cols_out,
        &sizes,
        &gp.targets,
        |i| !seen_all[i],
        plan.nb_default,
    )?
    else {
        return Ok(None);
    };
    Ok(Some(commit_nb_cols(st, gi, groups, writes)?))
}

/// `sum`/`mean`/`any`/`all`/`n()` of the candidates on one side of each agent's own value
/// (`x[j] <op> x[i]`, see [`CrossPlan::side`]): running totals over the candidates in
/// order. `Ok(None)` where nobody has a neighbour.
#[allow(clippy::too_many_arguments, clippy::type_complexity)]
fn side_agg(
    x: &[f64],
    op: i32,
    mask: Option<&[bool]>,
    fns: &[u8],
    narm: &[bool],
    cand_vals: &[Option<Vals>],
    na_real: f64,
    [empty_int, empty_dbl]: [f64; 2],
) -> Result<Option<(Vec<Vals<'static>>, Vec<bool>)>, &'static str> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let n = x.len();
    let mut order: Vec<u32> = (0..n as u32)
        .filter(|&j| !x[j as usize].is_nan() && mask.map_or(true, |m| m[j as usize]))
        .collect();
    let sign = if op <= 2 { 1.0 } else { -1.0 };
    order.sort_unstable_by(|&a, &b| {
        (sign * x[a as usize])
            .partial_cmp(&(sign * x[b as usize]))
            .expect("no NaN")
    });
    // how many of `order` each agent has
    let count: Vec<usize> = x
        .iter()
        .map(|&v| {
            let v = sign * v;
            if op % 2 == 1 {
                order.partition_point(|&j| sign * x[j as usize] < v)
            } else {
                order.partition_point(|&j| sign * x[j as usize] <= v)
            }
        })
        .collect();
    let seen: Vec<bool> = count.iter().map(|&k| k > 0).collect();
    if !seen.contains(&true) {
        return Ok(None);
    }
    let mut out = Vec::with_capacity(fns.len());
    for ((&f, &narm), v) in fns.iter().zip(narm).zip(cand_vals) {
        let col = match v {
            None => Vals::Int(Cow::Owned(count.iter().map(|&k| k as i32).collect())),
            Some(Vals::Dbl(e)) => {
                // each total with what its rounding lost
                let (mut s, mut lost, mut cnt) = (0.0f64, 0.0f64, 0i32);
                let mut at = Vec::with_capacity(order.len() + 1);
                at.push((s, cnt));
                for &j in &order {
                    let e = e[j as usize];
                    if !(narm && e.is_nan()) {
                        let t = s + e;
                        if t.is_finite() {
                            let b = t - s;
                            lost += (s - (t - b)) + (e - b);
                        }
                        s = t;
                        cnt += 1;
                    }
                    at.push((if s.is_finite() { s + lost } else { s }, cnt));
                }
                let one = |k: usize| match at[k] {
                    _ if k == 0 => na_real,
                    (s, _) if f == 1 => s,
                    (_, 0) => empty_dbl,
                    (s, c) => s / f64::from(c),
                };
                Vals::Dbl(Cow::Owned(count.iter().map(|&k| one(k)).collect()))
            }
            Some(Vals::Int(e) | Vals::Lgl(e)) => {
                let (mut s, mut cnt, mut na, mut hit) = (0i64, 0i64, false, false);
                let mut at = Vec::with_capacity(order.len() + 1);
                at.push((s, cnt, na, hit));
                for &j in &order {
                    let e = e[j as usize];
                    if e == NA_INT {
                        na |= !narm;
                    } else {
                        s += i64::from(e);
                        cnt += 1;
                        hit |= e == i32::from(f == 3);
                    }
                    at.push((s, cnt, na, hit));
                }
                let int = |g: &dyn Fn(usize) -> Result<i32, &'static str>| {
                    count
                        .iter()
                        .map(|&k| if k == 0 { Ok(NA_INT) } else { g(k) })
                        .collect::<Result<Vec<i32>, _>>()
                };
                match f {
                    1 => Vals::Int(Cow::Owned(int(&|k| finalize_int_sum(at[k].0, at[k].2))?)),
                    2 => Vals::Dbl(Cow::Owned(
                        count
                            .iter()
                            .map(|&k| match at[k] {
                                _ if k == 0 => na_real,
                                (s, c, na, _) => finalize_int_mean(s, c, na, na_real, empty_int),
                            })
                            .collect(),
                    )),
                    _ => Vals::Lgl(Cow::Owned(int(&|k| {
                        Ok(finalize_anyall(f == 3, at[k].3, at[k].2, narm))
                    })?)),
                }
            }
            Some(Vals::Str(_)) => return Err("a summary of strings"),
        };
        out.push(col);
    }
    Ok(Some((out, seen)))
}

/// Keys `0..nk` for two columns joined by `==`: `NO_ROW` where missing, or for a focal
/// value that no candidate has. `None` where the types differ or strings are not ASCII.
pub(super) fn join_keys(focal: &Vals, cand: &Vals) -> Option<(Vec<u32>, Vec<u32>, usize)> {
    use tidyabm_core::{expr::whole_key, sample::NA_INT};
    fn code<T: Copy>(
        f: &[T],
        c: &[T],
        key: impl Fn(T) -> Option<u64>,
    ) -> (Vec<u32>, Vec<u32>, usize) {
        let mut ix: FastMap<u64, u32> = FastMap::default();
        let of_c: Vec<u32> = c
            .iter()
            .map(|&x| {
                let next = ix.len() as u32;
                key(x).map_or(NO_ROW, |k| *ix.entry(k).or_insert(next))
            })
            .collect();
        let of_f = if std::ptr::eq(f, c) {
            of_c.clone()
        } else {
            f.iter()
                .map(|&x| key(x).and_then(|k| ix.get(&k).copied()).unwrap_or(NO_ROW))
                .collect()
        };
        (of_f, of_c, ix.len())
    }
    // the same of whole numbers close together (ids), by a table
    fn code_table(f: &[i32], c: &[i32]) -> Option<(Vec<u32>, Vec<u32>, usize)> {
        let known = || c.iter().copied().filter(|&x| x != NA_INT);
        let (min, max) = (known().min()?, known().max()?);
        let span = i64::from(max) - i64::from(min) + 1;
        if span > 4 * (f.len() + c.len()) as i64 + 256 {
            return None;
        }
        // (below `min` the difference wraps to more than any span here)
        let at = |x: i32| x.wrapping_sub(min) as u32 as usize;
        let mut key = vec![NO_ROW; span as usize];
        let mut nk = 0;
        let of_c: Vec<u32> = (c.iter())
            .map(|&x| {
                if x == NA_INT {
                    return NO_ROW;
                }
                let k = &mut key[at(x)];
                if *k == NO_ROW {
                    *k = nk;
                    nk += 1;
                }
                *k
            })
            .collect();
        let find = |&x: &i32| match key.get(at(x)) {
            Some(&k) if x != NA_INT => k,
            _ => NO_ROW,
        };
        Some((f.iter().map(find).collect(), of_c, nk as usize))
    }
    let ints = |v: &[i32]| -> Vec<f64> {
        v.iter()
            .map(|&x| if x == NA_INT { f64::NAN } else { f64::from(x) })
            .collect()
    };
    // (`+ 0.0`: -0 equals 0)
    let dbl = |x: f64| (!x.is_nan()).then(|| (x + 0.0).to_bits());
    let (wf, wc) = (whole_key(focal), whole_key(cand));
    let (focal, cand) = (wf.as_ref().unwrap_or(focal), wc.as_ref().unwrap_or(cand));
    Some(match (focal, cand) {
        (Vals::Int(f) | Vals::Lgl(f), Vals::Int(c) | Vals::Lgl(c)) => code_table(f, c)
            .unwrap_or_else(|| code(f, c, |x| (x != NA_INT).then_some(x as u32 as u64))),
        (Vals::Dbl(f), Vals::Dbl(c)) => code(f, c, dbl),
        (Vals::Dbl(f), Vals::Int(c) | Vals::Lgl(c)) => code(f, &ints(c), dbl),
        (Vals::Int(f) | Vals::Lgl(f), Vals::Dbl(c)) => code(&ints(f), c, dbl),
        (Vals::Str(f), Vals::Str(c)) => {
            // SAFETY: reading a static of R's; the addresses are of live CHARSXPs.
            let na = unsafe { rapi::R_NaString as usize };
            let mut last = 0;
            let ascii = f.iter().chain(c.iter()).all(|&p| {
                p == last || p == na || {
                    last = p;
                    bytes(p as SEXP).is_ascii()
                }
            });
            if !ascii {
                return None;
            }
            code(f, c, |x| (x != na).then_some(x as u64))
        }
        _ => return None,
    })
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
                    One::I(finalize_int_sum(s, has_na)?)
                } else {
                    One::D(finalize_int_mean(s, cnt, has_na, na_real, empty_nan_int))
                }
            }
            Vals::Str(_) => return Err("a summary of strings"),
        },
        _ => {
            let Vals::Lgl(x) = v else {
                return Err("any()/all() of other than logicals");
            };
            let x = &x[a..b];
            let want = i32::from(f == 3);
            One::L(finalize_anyall(
                f == 3,
                x.contains(&want),
                x.contains(&NA_INT),
                narm,
            ))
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
    let ng = len(groups);
    let fast_ids = ids_are_rows(groups)?;
    let (n, ids, all_ids_opt): (usize, Vec<&[i32]>, Option<Vec<i32>>) =
        if let Some((n_fast, ids_fast)) = fast_ids {
            (n_fast, ids_fast, None)
        } else {
            let mut ids: Vec<&[i32]> = Vec::with_capacity(ng);
            for k in 0..ng {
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
            (n, ids, Some(all_ids))
        };
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let grid_info = if all_ids_opt.is_none() {
        grid_stencil_info(st, ef_bytes, ec_f, ec_t, ef, et, n)?
    } else {
        None
    };
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
    for &c in &gp.cols {
        match stacked_col(groups, c)? {
            Some(v) => ins.push(v),
            None => return decline("a column of another kind"),
        }
    }
    let Some(more) = load_globals_and_scope(plan, st, gp, true)? else {
        return Ok(None);
    };
    ins.extend(more);
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    // one `any(col == k)` on a grid: straight into the column
    if let (Some(gs), 1, 1, None) = (grid_info, ng, prog.rules().len(), plan.nb_default) {
        let g0 = elt(groups, 0);
        if let Some(j) = find(names_of(g0)?, nb.targets[0]) {
            let dst = elt(g0, j);
            let f = if nb.anyall[0] == 1 { 3u8 } else { 4u8 };
            if private_contains(dst)
                && len(dst) == n
                && st_all_bare(&[dst])?
                && try_fused_grid_cmp(f, &prog.rules()[0], &ins, gs, dst)
            {
                return Ok(Some(finish_nb_cache(
                    keep(st)?,
                    cache_state,
                    e,
                    ef,
                    et,
                    nb.cache_name,
                )?));
            }
        }
    }
    let res = match prog.compute(ins, n, n)? {
        Ok(r) => r,
        Err(d) => {
            expr::note_decline(&d);
            return Ok(None);
        }
    };
    // Fast 2-D grid stencil path when all rules are NA-free logicals on a regular grid.
    let mut vals: Vec<Vals> = Vec::with_capacity(res.len());
    let mut grid_ok = grid_info.is_some();
    if let Some(gs) = grid_info {
        for (r, x) in res.iter().enumerate() {
            let x = recycle(x.clone(), n);
            let f = if nb.anyall[r] == 1 { 3u8 } else { 4u8 };
            if let Some(out) = grid_stencil_agg(f, &x, gs) {
                vals.push(out);
            } else {
                vals.clear();
                grid_ok = false;
                break;
            }
        }
    }
    let seen_any = if grid_ok {
        vec![true; n]
    } else {
        let all_ids = all_ids_opt.unwrap_or_else(|| (1..=n as i32).collect());
        let at = IdIndex::new(&all_ids);
        // both endpoints among the agents, as row positions; every edge counts both ways
        let (rf, rt) = (at.rows_of(ef), at.rows_of(et));
        let mut seen_any = vec![false; n];
        for (&f, &t) in rf.iter().zip(&rt) {
            if f != NO_ROW && t != NO_ROW {
                seen_any[f as usize] = true;
                seen_any[t as usize] = true;
            }
        }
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
        seen_any
    };
    let sizes: Vec<usize> = ids.iter().map(|g| g.len()).collect();
    let Some(writes) =
        slice_nb_writes(vals, &sizes, &nb.targets, |i| !seen_any[i], plan.nb_default)?
    else {
        return Ok(None);
    };
    let st2 = commit_nb_cols(st, gi, groups, writes)?;
    Ok(Some(finish_nb_cache(
        st2,
        cache_state,
        e,
        ef,
        et,
        nb.cache_name,
    )?))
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
    let mut hold = List::new(ncol)?;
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
    let Some(more) = load_globals_and_scope(plan, st, gp, true)? else {
        return Ok(None);
    };
    ins.extend(more);
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let g0 = if ng == 1 { elt(groups, 0) } else { rapi_nil() };
    let g0_names = if ng == 1 { Some(names_of(g0)?) } else { None };
    // each rule's own column, where no rule reads it: that one may be written at once
    let mut own: Vec<Option<SEXP>> = Vec::with_capacity(nb.targets.len());
    for &t in &nb.targets {
        let j = g0_names.filter(|_| plan.nb_default.is_none());
        own.push(match j.and_then(|ns| find(ns, t)).map(|j| elt(g0, j)) {
            Some(d) if !reads_col(&ins, d) && st_all_bare(&[d])? => Some(d),
            _ => None,
        });
    }
    let all_bare_in = !prog.rules().is_empty()
        && prog
            .rules()
            .iter()
            .all(|r| matches!(r, tidyabm_core::expr::Node::Input(j) if *j < ins.len()));
    let res: Vec<Vals<'_>> = if all_bare_in {
        prog.rules()
            .iter()
            .map(|r| match *r {
                tidyabm_core::expr::Node::Input(j) => tidyabm_core::expr::lend(&ins[j], None),
                _ => unreachable!("checked bare input"),
            })
            .collect()
    } else {
        match prog.compute(ins, n, n)? {
            Ok(r) => r,
            Err(d) => {
                expr::note_decline(&d);
                return Ok(None);
            }
        }
    };
    let grid_info = if len(nb.edges) >= 2 {
        let (ec_f, ec_t) = (elt(nb.edges, 0), elt(nb.edges, 1));
        if let (Some(ef), Some(et)) = (
            store::numbers_of::<i32>(ec_f, INTSXP)?,
            store::numbers_of::<i32>(ec_t, INTSXP)?,
        ) {
            grid_stencil_info(st, b"edges", ec_f, ec_t, ef, et, n)?
        } else {
            None
        }
    } else {
        None
    };
    // Direct in-place grid stencil write for single-group private bare columns (zero alloc/copy).
    let mut direct_done: Vec<bool> = vec![false; res.len()];
    let mut vals: Vec<Option<Vals<'static>>> = Vec::with_capacity(res.len());
    for (r, x) in res.into_iter().enumerate() {
        // a one-value argument stands for every agent (`rep(x, n)`)
        let x = if x.len() == 1 && n != 1 {
            tidyabm_core::expr::take(&x, &vec![0; n])
        } else {
            x
        };
        if let Some(gs) = grid_info {
            let f = if nb.mean[r] { 2u8 } else { 1u8 };
            if own[r].is_some_and(|d| {
                private_contains(d) && len(d) == n && grid_stencil_into(f, &x, gs, d)
            }) {
                direct_done[r] = true;
                vals.push(None);
                continue;
            }
            if let Some(v) = grid_stencil_agg(f, &x, gs) {
                vals.push(Some(v));
                continue;
            }
        }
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
                vals.push(Some(v));
            }
            None => return decline("a neighbourhood that meets NA or NaN"),
        }
    }
    // commit
    let mut writes = Vec::with_capacity(nb.targets.len() * ids.len());
    if ng == 1 {
        let sz = ids[0].len();
        if sz > 0 {
            for ((v, &t), &done) in vals.into_iter().zip(&nb.targets).zip(&direct_done) {
                if !done {
                    writes.push((0, t, v.expect("non-direct value"), sz));
                }
            }
        }
    } else {
        for (k, gids) in ids.iter().enumerate() {
            if gids.is_empty() {
                continue;
            }
            for (r, &t) in nb.targets.iter().enumerate() {
                let pick = |id: &i32| *id as usize - 1;
                let v = match vals[r].as_ref().expect("multi-group value") {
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
    let st2 = if writes.is_empty() {
        keep(st)?
    } else {
        commit_nb_cols(st, gi, groups, writes)?
    };
    if find(names_of(st2.get())?, nb.cache_name).is_some_and(|ci| elt(st2.get(), ci) == nb.cache) {
        return Ok(Some(st2));
    }
    Ok(Some(set_named(st2.get(), nb.cache_name, nb.cache)?))
}

/// Network `abm_neighbours()` over the `(focal, neighbour)` view
/// `own_<col>`, edge-draw columns `<name>`/`<name>_back`, `na.rm`, mixed
/// `n()`/`sum()`/`mean()`/`any()`/`all()`, [network_view()] + [neighbour_aggregate()]).
/// Zero-allocation min/max fold over `(focal, src)` pairs (monomorphised per iterator).
fn fold_minmax<I: Iterator<Item = (usize, usize)>>(
    x: &Vals,
    is_max: bool,
    narm: bool,
    n: usize,
    na_real: f64,
    iter: I,
) -> Option<Vals<'static>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    fn run<T: Copy + PartialOrd>(
        xs: &[T],
        na: T,
        is_na: fn(T) -> bool,
        is_max: bool,
        narm: bool,
        n: usize,
        iter: impl Iterator<Item = (usize, usize)>,
    ) -> Option<Vec<T>> {
        let mut best = vec![na; n];
        let mut has_val = vec![false; n];
        let mut has_na = vec![false; n];
        let mut seen = vec![false; n];
        for (fl, src) in iter {
            seen[fl] = true;
            let v = xs[src];
            if is_na(v) {
                if !narm {
                    has_na[fl] = true;
                }
            } else if !has_val[fl] || if is_max { v > best[fl] } else { v < best[fl] } {
                best[fl] = v;
                has_val[fl] = true;
            }
        }
        for i in 0..n {
            if seen[i] && narm && !has_val[i] {
                return None;
            }
            if !seen[i] || has_na[i] {
                best[i] = na;
            }
        }
        Some(best)
    }
    match x {
        Vals::Dbl(xs) => {
            run(xs, na_real, f64::is_nan, is_max, narm, n, iter).map(|v| Vals::Dbl(Cow::Owned(v)))
        }
        Vals::Int(xs) | Vals::Lgl(xs) => run(xs, NA_INT, |v| v == NA_INT, is_max, narm, n, iter)
            .map(|v| Vals::Int(Cow::Owned(v))),
        Vals::Str(_) => None,
    }
}

/// Zero-allocation argmax/argmin fold over `(focal, src)` pairs (monomorphised per iterator).
fn fold_argext<I: Iterator<Item = (usize, usize)>>(
    key: &Vals,
    val: &Vals,
    is_max: bool,
    n: usize,
    iter: I,
) -> Option<Vals<'static>> {
    use tidyabm_core::sample::NA_INT;
    fn best_rows<T: Copy + Default + PartialOrd>(
        ks: &[T],
        is_na: fn(T) -> bool,
        is_max: bool,
        n: usize,
        iter: impl Iterator<Item = (usize, usize)>,
    ) -> Option<Vec<u32>> {
        let mut best_idx = vec![NO_ROW; n];
        let mut best_k = vec![T::default(); n];
        let mut seen = vec![false; n];
        for (fl, src) in iter {
            seen[fl] = true;
            let k = ks[src];
            if is_na(k) {
                continue;
            }
            if best_idx[fl] == NO_ROW
                || if is_max {
                    k > best_k[fl]
                } else {
                    k < best_k[fl]
                }
            {
                best_k[fl] = k;
                best_idx[fl] = src as u32;
            }
        }
        for i in 0..n {
            if seen[i] && best_idx[i] == NO_ROW {
                return None;
            }
        }
        Some(best_idx)
    }
    let best_idx = match key {
        Vals::Dbl(ks) => best_rows(ks, f64::is_nan, is_max, n, iter)?,
        Vals::Int(ks) | Vals::Lgl(ks) => best_rows(ks, |v| v == NA_INT, is_max, n, iter)?,
        Vals::Str(_) => return None,
    };
    Some(gather_vals_or_na(val, &best_idx))
}

/// Shared view aggregate dispatcher (`f` in `1|2|3|4|6|7|8|9`) over `(focal, src)` pairs.
#[allow(clippy::too_many_arguments)]
fn fold_view_fn<I: Iterator<Item = (usize, usize)> + Clone>(
    f: u8,
    narm: bool,
    x: &Vals,
    y: Option<&Vals>,
    n: usize,
    na_real: f64,
    iter: I,
) -> savvy::Result<Option<Vals<'static>>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let out = match f {
        1 | 2 => match x {
            Vals::Dbl(xs) => {
                let mut sum = vec![0.0f64; n];
                let mut cnt = vec![0i32; n];
                let mut seen = vec![false; n];
                for (fl, src) in iter.clone() {
                    seen[fl] = true;
                    let v = xs[src];
                    if !(narm && v.is_nan()) {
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
                        for (fl, src) in iter {
                            if !out[fl].is_finite() {
                                continue;
                            }
                            let v = xs[src];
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
                for (fl, src) in iter {
                    seen[fl] = true;
                    let v = xs[src];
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
                                if !seen[i] {
                                    na_real
                                } else {
                                    finalize_int_mean(
                                        sum[i],
                                        i64::from(cnt[i]),
                                        has_na[i],
                                        na_real,
                                        empty_nan,
                                    )
                                }
                            })
                            .collect(),
                    ))
                }
            }
            _ => return decline("a view aggregate of strings"),
        },
        3 | 4 => {
            let Vals::Lgl(xs) = x else {
                return decline("any()/all() of other than logicals");
            };
            let want = i32::from(f == 3);
            let mut seen = vec![false; n];
            let mut hit = vec![false; n];
            let mut na = vec![false; n];
            for (fl, src) in iter {
                let v = xs[src];
                seen[fl] = true;
                hit[fl] |= v == want;
                na[fl] |= v == NA_INT;
            }
            Vals::Lgl(Cow::Owned(
                (0..n)
                    .map(|i| {
                        if !seen[i] {
                            NA_INT
                        } else {
                            finalize_anyall(f == 3, hit[i], na[i], narm)
                        }
                    })
                    .collect(),
            ))
        }
        6 | 7 => match fold_minmax(x, f == 7, narm, n, na_real, iter) {
            Some(v) => v,
            None => return decline("min/max over strings or all-NA with na.rm"),
        },
        8 | 9 => match fold_argext(x, y.ok_or_else(|| bad("nbv argext val"))?, f == 8, n, iter) {
            Some(v) => v,
            None => return decline("argmax/argmin over strings or all-NA keys"),
        },
        _ => return Err(bad("nbv fn")),
    };
    Ok(Some(out))
}

#[derive(Clone, Copy)]
struct GridSpec {
    w: usize,
    h: usize,
    tx: bool,
    ty: bool,
    diag: bool,
}

impl GridSpec {
    #[inline]
    fn degree(self, x: usize, y: usize) -> usize {
        let nx = usize::from(x > 0 || self.tx) + usize::from(x + 1 < self.w || self.tx);
        let ny = usize::from(y > 0 || self.ty) + usize::from(y + 1 < self.h || self.ty);
        nx + ny + if self.diag { nx * ny } else { 0 }
    }
}

/// Returns `GridSpec` when `e` (`ef`, `et`) is the regular 2-D
/// grid lattice covering all `n = w * h` agents (`w >= 3, h >= 3`).
/// Verified once per `(ec_f, ec_t)` pointer pair (exact edge-set match) and cached
/// in a thread-local so subsequent ticks pay only an O(1) pointer check.
fn grid_stencil_info(
    st: SEXP,
    ef_bytes: &[u8],
    ec_f: SEXP,
    ec_t: SEXP,
    ef: &[i32],
    et: &[i32],
    n: usize,
) -> savvy::Result<Option<GridSpec>> {
    use std::cell::Cell;
    thread_local! {
        static VERIFIED_GRID: Cell<(usize, usize, usize, GridSpec)> = const {
            Cell::new((0, 0, 0, GridSpec { w: 0, h: 0, tx: false, ty: false, diag: false }))
        };
    }
    if ef_bytes != b"space_edges" && ef_bytes != b"edges" {
        return Ok(None);
    }
    let m = ef.len();
    let (pf, pt) = (ec_f as usize, ec_t as usize);
    let hit = VERIFIED_GRID.with(|c| {
        let (cf, ct, cn, gs) = c.get();
        if cf == pf && ct == pt && cn == n && gs.w >= 3 && gs.h >= 3 {
            Some(gs)
        } else {
            None
        }
    });
    if hit.is_some() {
        return Ok(hit);
    }
    if ef_bytes == b"edges" {
        if let Some(sei) = find_str(st, b"space_edges")? {
            if elt(st, sei) != rapi_nil() {
                return Ok(None);
            }
        }
    }
    let Some(li) = find_str(st, b"lattice")? else {
        return Ok(None);
    };
    let lat = elt(st, li);
    if lat == rapi_nil() {
        return Ok(None);
    }
    let Some(ti) = find_str(lat, b"type")? else {
        return Ok(None);
    };
    let ty_s = elt(lat, ti);
    // SAFETY: reading type tag and string element of a 1-element character vector.
    let is_grid = unsafe {
        rapi::TYPEOF(ty_s) == STRSXP
            && len(ty_s) == 1
            && bytes(rapi::STRING_ELT(ty_s, 0)) == b"grid"
    };
    if !is_grid {
        return Ok(None);
    }
    let Some(di) = find_str(lat, b"dims")? else {
        return Ok(None);
    };
    let ds = elt(lat, di);
    let (w, h) = match unsafe { rapi::TYPEOF(ds) } {
        INTSXP if len(ds) == 2 => {
            let Some(p) = store::numbers_of::<i32>(ds, INTSXP)? else {
                return Ok(None);
            };
            if p[0] < 3 || p[1] < 3 {
                return Ok(None);
            }
            (p[0] as usize, p[1] as usize)
        }
        rapi::REALSXP if len(ds) == 2 => {
            let Some(p) = store::numbers_of::<f64>(ds, rapi::REALSXP)? else {
                return Ok(None);
            };
            if p[0] < 3.0 || p[1] < 3.0 || p[0].fract() != 0.0 || p[1].fract() != 0.0 {
                return Ok(None);
            }
            (p[0] as usize, p[1] as usize)
        }
        _ => return Ok(None),
    };
    if w.checked_mul(h) != Some(n) {
        return Ok(None);
    }
    let Some(tri) = find_str(lat, b"torus")? else {
        return Ok(None);
    };
    let trs = elt(lat, tri);
    let Some(tr) = store::numbers_of::<i32>(trs, rapi::LGLSXP)? else {
        return Ok(None);
    };
    let (tx, ty) = match tr.len() {
        1 if tr[0] != tidyabm_core::sample::NA_INT => (tr[0] == 1, tr[0] == 1),
        2 if tr[0] != tidyabm_core::sample::NA_INT && tr[1] != tidyabm_core::sample::NA_INT => {
            (tr[0] == 1, tr[1] == 1)
        }
        _ => return Ok(None),
    };
    let Some(dgi) = find_str(lat, b"diagonals")? else {
        return Ok(None);
    };
    let dgs = elt(lat, dgi);
    let Some(dg) = store::numbers_of::<i32>(dgs, rapi::LGLSXP)? else {
        return Ok(None);
    };
    if dg.len() != 1 || dg[0] == tidyabm_core::sample::NA_INT {
        return Ok(None);
    }
    let diag = dg[0] == 1;
    let hx = if tx { w } else { w - 1 };
    let hy = if ty { h } else { h - 1 };
    let expected_m = h * hx + w * hy + if diag { 2 * hx * hy } else { 0 };
    if m != expected_m {
        return Ok(None);
    }
    // Verify once that every edge (ef[j], et[j]) is a distinct grid edge (by degree count + adjacency).
    let mut deg = vec![0u8; n];
    for j in 0..m {
        let (a, b) = (ef[j], et[j]);
        if a < 1 || (a as usize) > n || b < 1 || (b as usize) > n || a == b {
            return Ok(None);
        }
        let (u, v) = (a as usize - 1, b as usize - 1);
        let (ux, uy) = (u % w, u / w);
        let (vx, vy) = (v % w, v / w);
        let dx = ux.abs_diff(vx);
        let dy = uy.abs_diff(vy);
        let adj_x = dx == 0 || dx == 1 || (tx && dx == w - 1);
        let adj_y = dy == 0 || dy == 1 || (ty && dy == h - 1);
        if !adj_x || !adj_y || (!diag && dx != 0 && dy != 0) {
            return Ok(None);
        }
        deg[u] = deg[u].saturating_add(1);
        deg[v] = deg[v].saturating_add(1);
    }
    let gs = GridSpec { w, h, tx, ty, diag };
    for y in 0..h {
        for x in 0..w {
            if deg[y * w + x] != gs.degree(x, y) as u8 {
                return Ok(None);
            }
        }
    }
    VERIFIED_GRID.with(|c| c.set((pf, pt, n, gs)));
    Ok(Some(gs))
}

/// Whether one of `ins` is the column `col` itself, not a copy.
fn reads_col(ins: &[Vals], col: SEXP) -> bool {
    // SAFETY: only the address is used, on the main thread.
    let p = unsafe { rapi::DATAPTR_OR_NULL(col) };
    ins.iter().any(|v| match v {
        Vals::Int(x) | Vals::Lgl(x) => std::ptr::eq(x.as_ptr().cast(), p),
        Vals::Dbl(x) => std::ptr::eq(x.as_ptr().cast(), p),
        Vals::Str(_) => false,
    })
}

/// Whether `bad` holds for some value. Looks at some 1,000 values at a time without a
/// branch, which vectorises.
fn any_of<T: Copy>(xs: &[T], bad: impl Fn(T) -> bool) -> bool {
    xs.chunks(1024)
        .any(|c| c.iter().fold(false, |a, &v| a | bad(v)))
}

/// Row `row` of a grid as `m` maps it into `b[1..=w]`, with its neighbour across the
/// seam (or `id` where there is none) at either end.
#[inline(never)]
fn stencil_row<X: Copy, T: Copy>(row: &[X], wrap: bool, id: T, m: impl Fn(X) -> T, b: &mut [T]) {
    let w = row.len();
    for (d, &x) in b[1..=w].iter_mut().zip(row) {
        *d = m(x);
    }
    (b[0], b[w + 1]) = if wrap { (b[w], b[1]) } else { (id, id) };
}

/// The four cells around each cell of a row, the rows as [`stencil_row()`] gives them.
#[inline(never)]
fn stencil_cross<T: Copy, O>(
    [dn, cur, up]: [&[T]; 3],
    dst: &mut [O],
    op: impl Fn(T, T) -> T,
    fin: impl Fn(T) -> O,
) {
    let w = dst.len();
    let (l, r) = (&cur[..w], &cur[2..][..w]);
    let (dn, up) = (&dn[1..][..w], &up[1..][..w]);
    for x in 0..w {
        dst[x] = fin(op(op(l[x], r[x]), op(dn[x], up[x])));
    }
}

/// The eight cells around each: `v` the ones above and below, `t` with the middle one,
/// so that a cell's are `t` to its left and right and its own `v`.
#[inline(never)]
fn stencil_square<T: Copy, O>(
    [dn, cur, up]: [&[T]; 3],
    v: &mut [T],
    t: &mut [T],
    dst: &mut [O],
    op: impl Fn(T, T) -> T,
    fin: impl Fn(T) -> O,
) {
    let (w, n) = (dst.len(), cur.len());
    let (dn, up, v, t) = (&dn[..n], &up[..n], &mut v[..n], &mut t[..n]);
    for x in 0..n {
        v[x] = op(dn[x], up[x]);
        t[x] = op(v[x], cur[x]);
    }
    let (l, r, v) = (&t[..w], &t[2..][..w], &v[1..][..w]);
    for x in 0..w {
        dst[x] = fin(op(op(l[x], r[x]), v[x]));
    }
}

/// Apply an associative, commutative 2-D grid stencil (von Neumann-4 or Moore-8)
/// over `xs` (`len == w * h`, `w >= 3, h >= 3`), writing directly into `out`.
/// `op(id, x)` is `x`.
fn stencil_2d_into<X: Copy, T: Copy, O>(
    xs: &[X],
    out: &mut [O],
    gs: GridSpec,
    id: T,
    m: impl Fn(X) -> T + Copy,
    op: impl Fn(T, T) -> T + Copy,
    fin: impl Fn(T) -> O + Copy,
) {
    let GridSpec { w, h, tx, ty, diag } = gs;
    let mut buf = vec![id; 5 * (w + 2)];
    let mut parts = buf.chunks_exact_mut(w + 2);
    let mut part = || parts.next().expect("five rows");
    let (mut dn, mut cur, mut up, v, t) = (part(), part(), part(), part(), part());
    let row = |y: usize| &xs[y * w..][..w];
    if ty {
        stencil_row(row(h - 1), tx, id, m, dn);
    }
    stencil_row(row(0), tx, id, m, cur);
    for (y, dst) in out.chunks_exact_mut(w).take(h).enumerate() {
        if y + 1 < h || ty {
            stencil_row(row((y + 1) % h), tx, id, m, up);
        } else {
            up.fill(id);
        }
        if diag {
            stencil_square([dn, cur, up], v, t, dst, op, fin);
        } else {
            stencil_cross([dn, cur, up], dst, op, fin);
        }
        (dn, cur, up) = (cur, up, dn);
    }
}

fn stencil_2d<T: Copy>(xs: &[T], gs: GridSpec, id: T, op: impl Fn(T, T) -> T + Copy) -> Vec<T> {
    let mut out = vec![id; gs.w * gs.h];
    stencil_2d_into(xs, &mut out, gs, id, |v| v, op, |v| v);
    out
}

/// Write a 2-D grid stencil aggregate (`f` in `1, 3, 4, 6, 7`) directly into a private bare R
/// target column `dst_s` (`len == w * h`, non-aliasing `x`), returning `true` when written.
fn grid_stencil_into(f: u8, x: &Vals, gs: GridSpec, dst_s: SEXP) -> bool {
    use tidyabm_core::sample::NA_INT;
    let n = gs.w * gs.h;
    // SAFETY: reading type tag and writable data pointer of verified private bare SEXP.
    let ty = unsafe { rapi::TYPEOF(dst_s) };
    match (f, x, ty) {
        (1, Vals::Int(xs) | Vals::Lgl(xs), INTSXP) => {
            if any_of(xs, |v| v <= -268_435_455 || v >= 268_435_455) {
                return false;
            }
            let p = unsafe { rapi::DATAPTR_OR_NULL(dst_s) as *mut i32 };
            if p.is_null() || std::ptr::eq(p as *const i32, xs.as_ptr()) {
                return false;
            }
            let out = unsafe { std::slice::from_raw_parts_mut(p, n) };
            stencil_2d_into(xs, out, gs, 0i32, |v| v, |a, b| a + b, |v| v);
            true
        }
        (2, Vals::Int(xs) | Vals::Lgl(xs), rapi::REALSXP) => {
            if any_of(xs, |v| v <= -268_435_455 || v >= 268_435_455) {
                return false;
            }
            let p = unsafe { rapi::DATAPTR_OR_NULL(dst_s) as *mut f64 };
            if p.is_null() {
                return false;
            }
            let out = unsafe { std::slice::from_raw_parts_mut(p, n) };
            if gs.tx && gs.ty {
                let inv = if gs.diag { 0.125 } else { 0.25 };
                stencil_2d_into(
                    xs,
                    out,
                    gs,
                    0i32,
                    |v| v,
                    |a, b| a + b,
                    |s| f64::from(s) * inv,
                );
            } else {
                stencil_2d_into(xs, out, gs, 0i32, |v| v, |a, b| a + b, f64::from);
                for y in 0..gs.h {
                    for ix in 0..gs.w {
                        out[y * gs.w + ix] /= gs.degree(ix, y) as f64;
                    }
                }
            }
            true
        }
        (3 | 4, Vals::Lgl(xs), rapi::LGLSXP) => {
            if any_of(xs, |v| v == NA_INT) {
                return false;
            }
            let p = unsafe { rapi::DATAPTR_OR_NULL(dst_s) as *mut i32 };
            if p.is_null() || std::ptr::eq(p as *const i32, xs.as_ptr()) {
                return false;
            }
            let out = unsafe { std::slice::from_raw_parts_mut(p, n) };
            if f == 3 {
                stencil_2d_into(xs, out, gs, 0i32, |v| v, |a, b| a | b, |v| v);
            } else {
                stencil_2d_into(xs, out, gs, 1i32, |v| v, |a, b| a & b, |v| v);
            }
            true
        }
        (6 | 7, Vals::Dbl(xs), rapi::REALSXP) => {
            if any_of(xs, f64::is_nan) {
                return false;
            }
            let p = unsafe { rapi::DATAPTR_OR_NULL(dst_s) as *mut f64 };
            if p.is_null() || std::ptr::eq(p as *const f64, xs.as_ptr()) {
                return false;
            }
            let out = unsafe { std::slice::from_raw_parts_mut(p, n) };
            if f == 7 {
                stencil_2d_into(xs, out, gs, f64::NEG_INFINITY, |v| v, f64::max, |v| v);
            } else {
                stencil_2d_into(xs, out, gs, f64::INFINITY, |v| v, f64::min, |v| v);
            }
            true
        }
        (6 | 7, Vals::Int(xs) | Vals::Lgl(xs), INTSXP) => {
            if any_of(xs, |v| v == NA_INT) {
                return false;
            }
            let p = unsafe { rapi::DATAPTR_OR_NULL(dst_s) as *mut i32 };
            if p.is_null() || std::ptr::eq(p as *const i32, xs.as_ptr()) {
                return false;
            }
            let out = unsafe { std::slice::from_raw_parts_mut(p, n) };
            if f == 7 {
                stencil_2d_into(xs, out, gs, i32::MIN, |v| v, i32::max, |v| v);
            } else {
                stencil_2d_into(xs, out, gs, i32::MAX, |v| v, i32::min, |v| v);
            }
            true
        }
        _ => false,
    }
}

/// Zero-allocation fused 2-D grid `sum`/`mean`/`any`/`all` of `col == k` or `col != k`
/// directly into a private bare target column `dst_s` (`Fire`, `sp-27`, `Voter`, etc.).
fn try_fused_grid_cmp(
    f: u8,
    rule: &tidyabm_core::expr::Node,
    ins: &[Vals<'_>],
    gs: GridSpec,
    dst_s: SEXP,
) -> bool {
    use tidyabm_core::expr::{Bin, Konst, Node};
    use tidyabm_core::sample::NA_INT;
    let ty = unsafe { rapi::TYPEOF(dst_s) };
    let ty_ok = matches!(
        (f, ty),
        (1, INTSXP) | (2, rapi::REALSXP) | (3 | 4, rapi::LGLSXP)
    );
    if !ty_ok {
        return false;
    }
    let mut r = rule;
    while let Node::Cse(_, _, inner) = r {
        r = inner;
    }
    let Node::Bin(op @ (Bin::Eq | Bin::Ne), a, b) = r else {
        return false;
    };
    let (idx, c) = match (a.as_ref(), b.as_ref()) {
        (Node::Input(j), Node::Const(c)) | (Node::Const(c), Node::Input(j)) => (*j, *c),
        _ => return false,
    };
    let n = gs.w * gs.h;
    let p_raw = unsafe { rapi::DATAPTR_OR_NULL(dst_s) };
    if p_raw.is_null() {
        return false;
    }
    let is_eq = *op == Bin::Eq;

    fn apply<X: Copy>(
        xs: &[X],
        gs: GridSpec,
        f: u8,
        p_raw: *const std::os::raw::c_void,
        m_fn: impl Fn(X) -> u8 + Copy,
    ) {
        let n = gs.w * gs.h;
        match f {
            1 => {
                let out = unsafe { std::slice::from_raw_parts_mut(p_raw as *mut i32, n) };
                stencil_2d_into(xs, out, gs, 0u8, m_fn, |a, b| a + b, i32::from);
            }
            2 => {
                let out = unsafe { std::slice::from_raw_parts_mut(p_raw as *mut f64, n) };
                if gs.tx && gs.ty {
                    let inv = if gs.diag { 0.125 } else { 0.25 };
                    stencil_2d_into(xs, out, gs, 0u8, m_fn, |a, b| a + b, |s| f64::from(s) * inv);
                } else {
                    stencil_2d_into(xs, out, gs, 0u8, m_fn, |a, b| a + b, f64::from);
                    for y in 0..gs.h {
                        for ix in 0..gs.w {
                            out[y * gs.w + ix] /= gs.degree(ix, y) as f64;
                        }
                    }
                }
            }
            3 => {
                let out = unsafe { std::slice::from_raw_parts_mut(p_raw as *mut i32, n) };
                stencil_2d_into(xs, out, gs, 0u8, m_fn, |a, b| a | b, i32::from);
            }
            _ => {
                let out = unsafe { std::slice::from_raw_parts_mut(p_raw as *mut i32, n) };
                stencil_2d_into(xs, out, gs, 1u8, m_fn, |a, b| a & b, i32::from);
            }
        }
    }

    match (ins.get(idx), c) {
        (Some(Vals::Int(xs) | Vals::Lgl(xs)), Konst::Int(k) | Konst::Lgl(k)) if k != NA_INT => {
            if xs.len() != n
                || std::ptr::eq(p_raw as *const i32, xs.as_ptr())
                || any_of(xs, |v| v == NA_INT)
            {
                return false;
            }
            if is_eq {
                apply(xs, gs, f, p_raw, |v| u8::from(v == k));
            } else {
                apply(xs, gs, f, p_raw, |v| u8::from(v != k));
            }
            true
        }
        (Some(Vals::Str(xs)), Konst::Str(k)) => {
            let na_str = unsafe { rapi::R_NaString } as usize;
            if k == na_str || xs.len() != n || any_of(xs, |v| v == na_str) {
                return false;
            }
            if is_eq {
                apply(xs, gs, f, p_raw, |v| u8::from(v == k));
            } else {
                apply(xs, gs, f, p_raw, |v| u8::from(v != k));
            }
            true
        }
        _ => false,
    }
}

/// 2-D grid stencil for focal-vs-neighbour `sum`/`mean`/`any`/`all` of `col == own_col` or
/// `col != own_col` over an NA-free bare column (`Int`/`Lgl`/`Dbl`/`Str`). Writes straight
/// into `dst_opt` when private (returning `Some(None)`), or allocates the `n`-element output
/// `Vals` (`Some(Some(vals))`) without expanding the `2 * m` edge view.
fn eval_grid_own_cmp(
    f: u8,
    rule: &tidyabm_core::expr::Node,
    vkind: &[i32],
    cols: &[SEXP],
    groups: SEXP,
    gs: GridSpec,
    dst_opt: Option<SEXP>,
) -> savvy::Result<Option<Option<Vals<'static>>>> {
    use std::borrow::Cow;
    use tidyabm_core::expr::{Bin, Node};
    use tidyabm_core::sample::NA_INT;
    if !matches!(f, 1..=4) {
        return Ok(None);
    }
    let mut r = rule;
    while let Node::Cse(_, _, inner) = r {
        r = inner;
    }
    let Node::Bin(op @ (Bin::Eq | Bin::Ne), a, b) = r else {
        return Ok(None);
    };
    let (Node::Input(ia), Node::Input(ib)) = (a.as_ref(), b.as_ref()) else {
        return Ok(None);
    };
    let (Some(&vka), Some(&vkb)) = (vkind.get(*ia), vkind.get(*ib)) else {
        return Ok(None);
    };
    if !matches!((vka, vkb), (0, 1) | (1, 0)) || cols.get(*ia) != cols.get(*ib) {
        return Ok(None);
    }
    let n = gs.w * gs.h;
    let Some(col) = stacked_pad(groups, cols[*ia], &[n])? else {
        return Ok(None);
    };
    if col.len() != n {
        return Ok(None);
    }
    let is_ne = *op == Bin::Ne;

    fn count_matches<T: Copy + PartialEq>(
        xs: &[T],
        gs: GridSpec,
        is_ne: bool,
        mut emit: impl FnMut(usize, u8, u8),
    ) {
        let GridSpec { w, h, tx, ty, diag } = gs;
        let cmp = |a: T, b: T| u8::from((a != b) == is_ne);
        for y in 0..h {
            let row = &xs[y * w..(y + 1) * w];
            let dn = if y > 0 {
                Some(&xs[(y - 1) * w..y * w])
            } else if ty {
                Some(&xs[(h - 1) * w..h * w])
            } else {
                None
            };
            let up = if y + 1 < h {
                Some(&xs[(y + 1) * w..(y + 2) * w])
            } else if ty {
                Some(&xs[0..w])
            } else {
                None
            };
            let cell_edge = |x: usize| -> (u8, u8) {
                let me = row[x];
                let xl = if x > 0 {
                    Some(x - 1)
                } else if tx {
                    Some(w - 1)
                } else {
                    None
                };
                let xr = if x + 1 < w {
                    Some(x + 1)
                } else if tx {
                    Some(0)
                } else {
                    None
                };
                let mut c = 0u8;
                let mut d = 0u8;
                if let Some(l) = xl {
                    c += cmp(row[l], me);
                    d += 1;
                }
                if let Some(r) = xr {
                    c += cmp(row[r], me);
                    d += 1;
                }
                for nb_row in [dn, up].into_iter().flatten() {
                    c += cmp(nb_row[x], me);
                    d += 1;
                    if diag {
                        if let Some(l) = xl {
                            c += cmp(nb_row[l], me);
                            d += 1;
                        }
                        if let Some(r) = xr {
                            c += cmp(nb_row[r], me);
                            d += 1;
                        }
                    }
                }
                (c, d)
            };
            let base = y * w;
            let (c0, d0) = cell_edge(0);
            emit(base, c0, d0);
            let deg_mid = 2
                + u8::from(dn.is_some()) * (1 + 2 * u8::from(diag))
                + u8::from(up.is_some()) * (1 + 2 * u8::from(diag));
            match (diag, dn, up) {
                (false, Some(d), Some(u)) => {
                    for x in 1..w - 1 {
                        let me = row[x];
                        let c = cmp(row[x - 1], me)
                            + cmp(row[x + 1], me)
                            + cmp(d[x], me)
                            + cmp(u[x], me);
                        emit(base + x, c, 4);
                    }
                }
                (true, Some(d), Some(u)) => {
                    for x in 1..w - 1 {
                        let me = row[x];
                        let c = cmp(row[x - 1], me)
                            + cmp(row[x + 1], me)
                            + cmp(d[x - 1], me)
                            + cmp(d[x], me)
                            + cmp(d[x + 1], me)
                            + cmp(u[x - 1], me)
                            + cmp(u[x], me)
                            + cmp(u[x + 1], me);
                        emit(base + x, c, 8);
                    }
                }
                _ => {
                    for x in 1..w - 1 {
                        let me = row[x];
                        let mut c = cmp(row[x - 1], me) + cmp(row[x + 1], me);
                        for nb_row in [dn, up].into_iter().flatten() {
                            c += cmp(nb_row[x], me);
                            if diag {
                                c += cmp(nb_row[x - 1], me) + cmp(nb_row[x + 1], me);
                            }
                        }
                        emit(base + x, c, deg_mid);
                    }
                }
            }
            let (cw, dw) = cell_edge(w - 1);
            emit(base + w - 1, cw, dw);
        }
    }

    fn run_typed<T: Copy + PartialEq>(
        xs: &[T],
        src_ptr: *const u8,
        gs: GridSpec,
        f: u8,
        is_ne: bool,
        dst_opt: Option<SEXP>,
    ) -> Option<Vals<'static>> {
        let n = gs.w * gs.h;
        if let Some(d) = dst_opt {
            let ty = unsafe { rapi::TYPEOF(d) };
            let p = unsafe { rapi::DATAPTR_OR_NULL(d) };
            if !p.is_null() && !std::ptr::eq(p as *const u8, src_ptr) {
                match (f, ty) {
                    (1, INTSXP) => {
                        let out = unsafe { std::slice::from_raw_parts_mut(p as *mut i32, n) };
                        count_matches(xs, gs, is_ne, |i, c, _| out[i] = i32::from(c));
                        return None;
                    }
                    (2, rapi::REALSXP) => {
                        let out = unsafe { std::slice::from_raw_parts_mut(p as *mut f64, n) };
                        count_matches(xs, gs, is_ne, |i, c, deg| {
                            out[i] = f64::from(c) / f64::from(deg);
                        });
                        return None;
                    }
                    (3, rapi::LGLSXP) => {
                        let out = unsafe { std::slice::from_raw_parts_mut(p as *mut i32, n) };
                        count_matches(xs, gs, is_ne, |i, c, _| out[i] = i32::from(c > 0));
                        return None;
                    }
                    (4, rapi::LGLSXP) => {
                        let out = unsafe { std::slice::from_raw_parts_mut(p as *mut i32, n) };
                        count_matches(xs, gs, is_ne, |i, c, deg| out[i] = i32::from(c == deg));
                        return None;
                    }
                    _ => {}
                }
            }
        }
        Some(match f {
            1 => {
                let mut out = vec![0i32; n];
                count_matches(xs, gs, is_ne, |i, c, _| out[i] = i32::from(c));
                Vals::Int(Cow::Owned(out))
            }
            2 => {
                let mut out = vec![0.0f64; n];
                count_matches(xs, gs, is_ne, |i, c, deg| {
                    out[i] = f64::from(c) / f64::from(deg);
                });
                Vals::Dbl(Cow::Owned(out))
            }
            3 => {
                let mut out = vec![0i32; n];
                count_matches(xs, gs, is_ne, |i, c, _| out[i] = i32::from(c > 0));
                Vals::Lgl(Cow::Owned(out))
            }
            _ => {
                let mut out = vec![0i32; n];
                count_matches(xs, gs, is_ne, |i, c, deg| out[i] = i32::from(c == deg));
                Vals::Lgl(Cow::Owned(out))
            }
        })
    }

    let out = match &col {
        Vals::Int(xs) | Vals::Lgl(xs) => {
            if any_of(xs, |v| v == NA_INT) {
                return Ok(None);
            }
            run_typed(xs, xs.as_ptr().cast(), gs, f, is_ne, dst_opt)
        }
        Vals::Dbl(xs) => {
            if any_of(xs, f64::is_nan) {
                return Ok(None);
            }
            run_typed(xs, xs.as_ptr().cast(), gs, f, is_ne, dst_opt)
        }
        Vals::Str(xs) => {
            let na_str = unsafe { rapi::R_NaString } as usize;
            if any_of(xs, |v| v == na_str) {
                return Ok(None);
            }
            run_typed(xs, std::ptr::null(), gs, f, is_ne, dst_opt)
        }
    };
    Ok(Some(out))
}

/// Fast 2-D grid stencil for NA-free commutative/associative aggregates in `exec_nb_view`.
fn grid_stencil_agg(f: u8, x: &Vals, gs: GridSpec) -> Option<Vals<'static>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let GridSpec { w, h, .. } = gs;
    match (f, x) {
        (1 | 2, Vals::Int(xs) | Vals::Lgl(xs)) => {
            // Guarantees no NA_INT (i32::MIN) and no i32 overflow for up to 8 neighbours.
            if any_of(xs, |v| v <= -268_435_455 || v >= 268_435_455) {
                return None;
            }
            let sum = stencil_2d(xs, gs, 0i32, |a, b| a + b);
            if f == 1 {
                Some(Vals::Int(Cow::Owned(sum)))
            } else {
                let mut out = Vec::with_capacity(w * h);
                for y in 0..h {
                    for ix in 0..w {
                        out.push(f64::from(sum[y * w + ix]) / (gs.degree(ix, y) as f64));
                    }
                }
                Some(Vals::Dbl(Cow::Owned(out)))
            }
        }
        (3 | 4, Vals::Lgl(xs)) => {
            if any_of(xs, |v| v == NA_INT) {
                return None;
            }
            let out = if f == 3 {
                stencil_2d(xs, gs, 0i32, |a, b| a | b)
            } else {
                stencil_2d(xs, gs, 1i32, |a, b| a & b)
            };
            Some(Vals::Lgl(Cow::Owned(out)))
        }
        (6 | 7, Vals::Dbl(xs)) => {
            if any_of(xs, f64::is_nan) {
                return None;
            }
            let out = if f == 7 {
                stencil_2d(xs, gs, f64::NEG_INFINITY, f64::max)
            } else {
                stencil_2d(xs, gs, f64::INFINITY, f64::min)
            };
            Some(Vals::Dbl(Cow::Owned(out)))
        }
        (6 | 7, Vals::Int(xs) | Vals::Lgl(xs)) => {
            if any_of(xs, |v| v == NA_INT) {
                return None;
            }
            let out = if f == 7 {
                stencil_2d(xs, gs, i32::MIN, i32::max)
            } else {
                stencil_2d(xs, gs, i32::MAX, i32::min)
            };
            Some(Vals::Int(Cow::Owned(out)))
        }
        _ => None,
    }
}

pub(super) fn exec_nb_view(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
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
        let Some(e) = find_relation_edges(st, None, rn)? else {
            return decline("relation or edges not found");
        };
        e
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
    let Some((gi, groups, sizes, n)) = load_groups_and_sizes(st)? else {
        return Ok(None);
    };
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let Some(more) = load_globals_and_scope(plan, st, gp, false)? else {
        return Ok(None);
    };
    // SAFETY: reading a static of R's (its NA_real_, not a Rust constant).
    let na_real = unsafe { rapi::R_NaReal };
    let has_expr = nbv.fns.contains(&5);
    let fast_cand = !has_expr
        && !is_rel
        && !nbv.vkind.iter().any(|&vk| vk != 0)
        && ids_are_rows(groups)?.is_some()
        && more.iter().all(|v| v.len() == 1);
    let (vals, seen_any) = if fast_cand {
        // Candidate-only network/space view with dense 1..=n ids: evaluate each rule
        // once over 0..n and fold directly (using a 2-D grid stencil when applicable).
        let grid_info = grid_stencil_info(st, ef_bytes, ec_f, ec_t, ef, et, n)?;
        if grid_info.is_none() {
            for r in 0..m {
                let f = ef[r];
                let b = et[r];
                if f < 1 || (f as usize) > n || b < 1 || (b as usize) > n {
                    return decline("an edge endpoint outside 1..n");
                }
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
        // grid stencils straight into the group's own columns, none of which a rule reads
        // (e.g. Fire `hot ~ any(state == 2L)`, SpatialPD `best ~ max(payoff)`)
        if let (Some(gs), 1, None, false) =
            (grid_info, sizes.len(), plan.nb_default, gp.prog.is_null())
        {
            // SAFETY: program kept alive by plan descriptor.
            let rules = unsafe { &*gp.prog }.rules();
            let g0 = elt(groups, 0);
            let nms = names_of(g0)?;
            let mut dsts = Vec::with_capacity(nbv.fns.len());
            for &t in &gp.targets {
                match find(nms, t).map(|j| elt(g0, j)) {
                    Some(d)
                        if private_contains(d)
                            && len(d) == n
                            && st_all_bare(&[d])?
                            && !reads_col(&ins, d) =>
                    {
                        dsts.push(d);
                    }
                    _ => break,
                }
            }
            if dsts.len() == nbv.fns.len()
                && rules.len() == dsts.len()
                && nbv.fns.iter().zip(rules).zip(&dsts).all(|((&f, r), &d)| {
                    try_fused_grid_cmp(f, r, &ins, gs, d)
                        || matches!(r, tidyabm_core::expr::Node::Input(k)
                            if ins.get(*k).is_some_and(|x| grid_stencil_into(f, x, gs, d)))
                })
            {
                return Ok(Some(finish_nb_cache(
                    keep(st)?,
                    cache_state,
                    e,
                    ef,
                    et,
                    nbv.cache_name,
                )?));
            }
        }
        let res: Vec<Vals> = if !gp.prog.is_null() {
            // SAFETY: the program is kept alive by the plan's descriptor.
            let prog = unsafe { &*gp.prog };
            let bare_inputs = prog
                .rules()
                .iter()
                .all(|r| matches!(r, tidyabm_core::expr::Node::Input(j) if *j < ins.len()));
            if bare_inputs {
                prog.rules()
                    .iter()
                    .map(|r| match *r {
                        tidyabm_core::expr::Node::Input(j) => {
                            tidyabm_core::expr::lend(&ins[j], None)
                        }
                        _ => unreachable!(),
                    })
                    .collect()
            } else {
                match prog.compute(ins, n, n)? {
                    Ok(r) => r,
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                }
            }
        } else {
            Vec::new()
        };
        let mut vals: Vec<Vals<'static>> = Vec::with_capacity(nbv.fns.len());
        let mut res_it = res.into_iter();
        for (r, &f) in nbv.fns.iter().enumerate() {
            if f == 0 {
                if let Some(gs) = grid_info {
                    let mut cnt = Vec::with_capacity(n);
                    for y in 0..gs.h {
                        for ix in 0..gs.w {
                            cnt.push(gs.degree(ix, y) as i32);
                        }
                    }
                    vals.push(Vals::Int(Cow::Owned(cnt)));
                } else {
                    let mut cnt = vec![0i32; n];
                    for j in 0..m {
                        cnt[ef[j] as usize - 1] += 1;
                        cnt[et[j] as usize - 1] += 1;
                    }
                    vals.push(Vals::Int(Cow::Owned(cnt)));
                }
                continue;
            }
            let x = recycle(res_it.next().ok_or_else(|| bad("nbv rule val"))?, n);
            if let Some(gs) = grid_info {
                if let Some(out) = grid_stencil_agg(f, &x, gs) {
                    vals.push(out);
                    continue;
                }
            }
            let y = if matches!(f, 8 | 9) {
                Some(recycle(
                    res_it.next().ok_or_else(|| bad("nbv argext val"))?,
                    n,
                ))
            } else {
                None
            };
            let it = (0..m)
                .map(|j| (ef[j] as usize - 1, et[j] as usize - 1))
                .chain((0..m).map(|j| (et[j] as usize - 1, ef[j] as usize - 1)));
            let Some(out) = fold_view_fn(f, nbv.narm[r], &x, y.as_ref(), n, na_real, it)? else {
                return Ok(None);
            };
            vals.push(out);
        }
        let seen_any = if grid_info.is_some() {
            Vec::new()
        } else {
            let mut s = vec![false; n];
            for j in 0..m {
                s[ef[j] as usize - 1] = true;
                s[et[j] as usize - 1] = true;
            }
            s
        };
        (vals, seen_any)
    } else {
        if !has_expr
            && !is_rel
            && !gp.prog.is_null()
            && plan.nb_default.is_none()
            && sizes.len() == 1
            && nbv.vkind.iter().all(|&vk| vk <= 1)
            && ids_are_rows(groups)?.is_some()
            && more.iter().all(|v| v.len() == 1)
        {
            if let Some(gs) = grid_stencil_info(st, ef_bytes, ec_f, ec_t, ef, et, n)? {
                let rules = unsafe { &*gp.prog }.rules();
                if rules.len() == nbv.fns.len() {
                    let g0 = elt(groups, 0);
                    let nms = names_of(g0)?;
                    // Only attempt in-place writes when no later rule reads an earlier rule's target.
                    let can_inplace = gp.targets.iter().all(|t| !gp.cols.contains(t));
                    let mut out_writes = Vec::new();
                    let mut all_ok = true;
                    for (idx_r, (&f, r)) in nbv.fns.iter().zip(rules).enumerate() {
                        let t = gp.targets[idx_r];
                        let dst_opt = if can_inplace && !gp.targets[..idx_r].contains(&t) {
                            find(nms, t).map(|j| elt(g0, j)).filter(|&d| {
                                private_contains(d)
                                    && len(d) == n
                                    && st_all_bare(&[d]).unwrap_or(false)
                            })
                        } else {
                            None
                        };
                        match eval_grid_own_cmp(f, r, &nbv.vkind, &gp.cols, groups, gs, dst_opt)? {
                            Some(None) => {}
                            Some(Some(v)) => out_writes.push((0usize, t, v, n)),
                            None => {
                                all_ok = false;
                                break;
                            }
                        }
                    }
                    if all_ok {
                        let st2 = if out_writes.is_empty() {
                            keep(st)?
                        } else {
                            commit_nb_cols(st, gi, groups, out_writes)?
                        };
                        return Ok(Some(finish_nb_cache(
                            st2,
                            cache_state,
                            e,
                            ef,
                            et,
                            nbv.cache_name,
                        )?));
                    }
                }
            }
        }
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
                    fn pick_dir<T: Copy>(
                        d: &[T],
                        b: &[T],
                        ei: &[usize],
                        fwd: &[bool],
                        is_fwd: bool,
                    ) -> Vec<T> {
                        (0..ei.len())
                            .map(|r| if fwd[r] == is_fwd { d[ei[r]] } else { b[ei[r]] })
                            .collect()
                    }
                    let picked = match (&dv, &bv) {
                        (Vals::Dbl(d), Vals::Dbl(b)) => {
                            Vals::Dbl(Cow::Owned(pick_dir(d, b, &ei_v, &fwd_v, is_fwd)))
                        }
                        (Vals::Int(d), Vals::Int(b)) => {
                            Vals::Int(Cow::Owned(pick_dir(d, b, &ei_v, &fwd_v, is_fwd)))
                        }
                        (Vals::Lgl(d), Vals::Lgl(b)) => {
                            Vals::Lgl(Cow::Owned(pick_dir(d, b, &ei_v, &fwd_v, is_fwd)))
                        }
                        (Vals::Str(d), Vals::Str(b)) => {
                            Vals::Str(Cow::Owned(pick_dir(d, b, &ei_v, &fwd_v, is_fwd)))
                        }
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
        // for the other formulas: the inputs laid out neighbourhood after neighbourhood
        let laid_rows: Vec<bool> = (0..ins.len()).map(|j| j < nbv.vkind.len()).collect();
        let (mut laid, mut csr_sizes, mut csr_agents) = (Vec::new(), Vec::new(), Vec::new());
        if has_expr {
            let mut head = vec![0usize; n + 1];
            for &fl in &fi {
                head[fl + 1] += 1;
            }
            for i in 0..n {
                if head[i + 1] > 0 {
                    csr_agents.push(i);
                    csr_sizes.push(head[i + 1]);
                }
                head[i + 1] += head[i];
            }
            if csr_sizes.is_empty() {
                return decline("no neighbours for expr rule");
            }
            let mut perm = vec![0usize; nv];
            for (j, &fl) in fi.iter().enumerate() {
                perm[head[fl]] = j;
                head[fl] += 1;
            }
            // R draws in the order of `.id`
            if (0..nbv.fns.iter().filter(|&&f| f != 0).count())
                .any(|k| prog_opt.is_some_and(|p| p.draws_rule(k)))
                && !ids_ascend(groups, &sizes)?
            {
                return decline("draws over agents not in the order of .id");
            }
            laid.extend(ins.iter().zip(&laid_rows).map(|(v, &r)| {
                if r {
                    tidyabm_core::expr::take(v, &perm)
                } else {
                    tidyabm_core::expr::lend(v, None)
                }
            }));
        }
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
                let mut out_col = None;
                if one_per_group(
                    prog,
                    pi,
                    &laid,
                    &laid_rows,
                    &csr_sizes,
                    &csr_agents,
                    &mut out_col,
                    n,
                )?
                .is_none()
                {
                    return Ok(None);
                }
                pi += 1;
                let Some(oc) = out_col else {
                    return decline("no neighbours for expr rule");
                };
                vals.push(oc);
                continue;
            }
            let eval_arg = |pi: &mut usize| -> savvy::Result<Option<Vals<'_>>> {
                let idx = *pi;
                *pi += 1;
                if !has_expr {
                    Ok(Some(recycle(res[idx].clone(), nv)))
                } else {
                    let prog = prog_opt.ok_or_else(|| bad("no program"))?;
                    match prog.compute_one(idx, &ins, nv)? {
                        Ok(v) => Ok(Some(recycle(v, nv))),
                        Err(d) => {
                            expr::note_decline(&d);
                            Ok(None)
                        }
                    }
                }
            };
            let Some(x) = eval_arg(&mut pi)? else {
                return Ok(None);
            };
            let y = if matches!(f, 8 | 9) {
                let Some(yv) = eval_arg(&mut pi)? else {
                    return Ok(None);
                };
                Some(yv)
            } else {
                None
            };
            let it = (0..nv).map(|j| (fi[j], j));
            let Some(out) = fold_view_fn(f, nbv.narm[r], &x, y.as_ref(), n, na_real, it)? else {
                return Ok(None);
            };
            vals.push(out);
        }
        let mut seen_any = vec![false; n];
        for &fl in &fi {
            seen_any[fl] = true;
        }
        (vals, seen_any)
    };
    let Some(writes) = slice_nb_writes(
        vals,
        &sizes,
        &gp.targets,
        |i| !seen_any.is_empty() && !seen_any[i],
        plan.nb_default,
    )?
    else {
        return Ok(None);
    };
    let st2 = commit_nb_cols(st, gi, groups, writes)?;
    Ok(Some(finish_nb_cache(
        st2,
        cache_state,
        e,
        ef,
        et,
        nbv.cache_name,
    )?))
}
