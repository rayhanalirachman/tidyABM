use super::*;

/// Rule `k` once per group of `order`/`sizes` (as `group_csr()` gives them), the
/// values put back at their rows of `n`. The columns `per_row(j)` are laid out
/// group after group once, so each group reads its own run of them in place.
/// `None` = declined (noted).
fn eval_per_group(
    prog: &expr::RxProgram,
    k: usize,
    ins: &[Vals],
    per_row: impl Fn(usize) -> bool,
    order: &[usize],
    sizes: &[usize],
    n: usize,
) -> savvy::Result<Option<Vals<'static>>> {
    use tidyabm_core::expr as ce;
    let laid: Vec<Vals> = ins
        .iter()
        .enumerate()
        .map(|(j, v)| {
            if per_row(j) {
                ce::take(v, order)
            } else {
                ce::lend(v, None)
            }
        })
        .collect();
    let rows: Vec<bool> = (0..ins.len()).map(&per_row).collect();
    let whole =
        |rng: Option<&mut crate::rng::RRng>| prog.compute_groups(k, &laid, &rows, sizes, n, rng);
    let w = if prog.draws_rule(k) {
        crate::rng::with_rng(|r| whole(Some(r)))?
    } else {
        whole(None)?
    };
    match w {
        Some(Ok(v)) => return Ok(Some(tidyabm_core::segment::scatter(v, order))),
        Some(Err(d)) => {
            expr::note_decline(&d);
            return Ok(None);
        }
        None => {}
    }
    match group_parts(prog, k, &laid, &rows, sizes)?
        .and_then(|p| expr::with_host(|h| ce::unchop(p, order, sizes, n, h)))
    {
        Ok(v) => Ok(Some(v)),
        Err(d) => {
            expr::note_decline(&d);
            Ok(None)
        }
    }
}

/// Rule `k` group by group, over inputs laid out as in [`eval_per_group`].
fn group_parts(
    prog: &expr::RxProgram,
    k: usize,
    laid: &[Vals],
    rows: &[bool],
    sizes: &[usize],
) -> savvy::Result<Result<Vec<Vals<'static>>, Decline>> {
    use tidyabm_core::expr as ce;
    let run = |mut rng: Option<&mut crate::rng::RRng>| -> savvy::Result<Result<Vec<Vals<'static>>, Decline>> {
        let mut parts = Vec::with_capacity(sizes.len());
        let mut sliced = Vec::with_capacity(laid.len());
        let mut at = 0;
        for &ng in sizes {
            sliced.clear();
            sliced.extend(
                laid.iter()
                    .enumerate()
                    .map(|(j, v)| ce::lend(v, rows[j].then_some(at..at + ng))),
            );
            at += ng;
            let v = match rng.as_deref_mut() {
                Some(r) => prog.compute_one_rng(k, &sliced, ng, r)?,
                None => prog.compute_one(k, &sliced, ng)?,
            };
            match v {
                Ok(v) => parts.push(expr::owned(v)),
                Err(d) => return Ok(Err(d)),
            }
        }
        Ok(Ok(parts))
    };
    // a drawing rule loads the generator once for all groups
    if prog.draws_rule(k) {
        crate::rng::with_rng(|r| run(Some(r)))
    } else {
        run(None)
    }
}

/// A column of `n` missing values of the type of `v`.
pub(super) fn na_like(v: &Vals, n: usize) -> Vals<'static> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    match v {
        Vals::Lgl(_) => Vals::Lgl(Cow::Owned(vec![NA_INT; n])),
        Vals::Int(_) => Vals::Int(Cow::Owned(vec![NA_INT; n])),
        Vals::Dbl(_) => Vals::Dbl(Cow::Owned(vec![na_real; n])),
        Vals::Str(_) => Vals::Str(Cow::Owned(vec![na_str; n])),
    }
}

/// `dst[at(i)] = v[from(i)]` for `i` in `0..m`; `false` where the types differ.
pub(super) fn put_at(
    dst: &mut Vals<'static>,
    v: &Vals,
    m: usize,
    at: impl Fn(usize) -> usize,
    from: impl Fn(usize) -> usize,
) -> bool {
    match (dst, v) {
        (Vals::Lgl(d), Vals::Lgl(s)) | (Vals::Int(d), Vals::Int(s)) => {
            let d = d.to_mut();
            (0..m).for_each(|i| d[at(i)] = s[from(i)]);
        }
        (Vals::Dbl(d), Vals::Dbl(s)) => {
            let d = d.to_mut();
            (0..m).for_each(|i| d[at(i)] = s[from(i)]);
        }
        (Vals::Str(d), Vals::Str(s)) => {
            let d = d.to_mut();
            (0..m).for_each(|i| d[at(i)] = s[from(i)]);
        }
        _ => return false,
    }
    true
}

/// Rule `k`'s one value for each group (a neighbourhood's summary) into `out[agents[g]]`,
/// over inputs laid out group after group; `out` starts as `n_out` missing values.
/// `None` = declined (noted), also where a group's value is not one value: R's error.
#[allow(clippy::too_many_arguments)]
pub(super) fn one_per_group(
    prog: &expr::RxProgram,
    k: usize,
    laid: &[Vals],
    rows: &[bool],
    sizes: &[usize],
    agents: &[usize],
    out: &mut Option<Vals<'static>>,
    n_out: usize,
) -> savvy::Result<Option<()>> {
    let n = sizes.iter().sum();
    let whole = if prog.draws_rule(k) {
        crate::rng::with_rng(|r| prog.compute_groups(k, laid, rows, sizes, n, Some(r)))?
    } else {
        prog.compute_groups(k, laid, rows, sizes, n, None)?
    };
    let same = match whole {
        Some(Err(d)) => {
            expr::note_decline(&d);
            return Ok(None);
        }
        Some(Ok(v)) => {
            if prog.grouped_by_row(k) && sizes.iter().any(|&s| s != 1) {
                return decline("neighbour expression did not return length 1");
            }
            let mut starts = Vec::with_capacity(sizes.len());
            let mut at = 0;
            for &s in sizes {
                starts.push(if v.len() == 1 { 0 } else { at });
                at += s;
            }
            let o = out.get_or_insert_with(|| na_like(&v, n_out));
            put_at(o, &v, sizes.len(), |g| agents[g], |g| starts[g])
        }
        None => match group_parts(prog, k, laid, rows, sizes)? {
            Err(d) => {
                expr::note_decline(&d);
                return Ok(None);
            }
            Ok(parts) => {
                if parts.iter().any(|p| p.len() != 1) {
                    return decline("neighbour expression did not return length 1");
                }
                parts.iter().zip(agents).all(|(p, &a)| {
                    let o = out.get_or_insert_with(|| na_like(p, n_out));
                    put_at(o, p, 1, |_| a, |_| 0)
                })
            }
        },
    };
    if !same {
        return decline("neighbour expression changed type across agents");
    }
    Ok(Some(()))
}

/// Write one relation target column from `exec_rules()` into `rels_s`, matching
/// `write_relation_rule()` + `write_relation()`. Returns `Ok(None)` to decline.
#[allow(clippy::too_many_arguments)]
fn write_rel_rule_col(
    rels_s: SEXP,
    g: SEXP,
    sr: &SeqRel,
    val: &Vals,
    mask: Option<&[bool]>,
    spread_rows: Option<&[usize]>,
    mv: Option<&MatchView<'_>>,
    match_rows: Option<&[u32]>,
) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    if bytes(sr.col).is_empty() || rels_s == rapi_nil() {
        return Ok(None);
    }
    let Some(mv) = mv else {
        return Ok(None);
    };
    if mv.size != 2 {
        return Ok(None);
    }
    let Some(gidi) = find_str(g, b".id")? else {
        return Ok(None);
    };
    let Some(gids) = store::numbers_of::<i32>(elt(g, gidi), INTSXP)? else {
        return Ok(None);
    };
    let mut writes: Vec<(i32, i32, usize)> = Vec::new();
    for (i, &id) in gids.iter().enumerate() {
        if let Some(mk) = mask {
            if !mk[i] {
                continue;
            }
        }
        let mr = match match_rows {
            Some(mr) => (mr[i] != NO_ROW).then(|| mr[i] as usize),
            None => mv.index.get(id),
        };
        let pt = mr.map_or(NA_INT, |r| mv.partner[r]);
        if pt == NA_INT {
            continue;
        }
        let (fr, to) = if sr.back { (pt, id) } else { (id, pt) };
        let vi = if val.len() == 1 {
            0
        } else if let Some(srows) = spread_rows {
            srows[i]
        } else {
            i
        };
        writes.push((fr, to, vi));
    }
    if writes.is_empty() {
        return Ok(Some(keep(rels_s)?));
    }
    let Some(rk) = find(names_of(rels_s)?, sr.rel) else {
        return Ok(None);
    };
    let rel = elt(rels_s, rk);
    let Some(ei) = find_str(rel, b"edges")? else {
        return Ok(None);
    };
    let edges = elt(rel, ei);
    let Some(ci) = find(names_of(edges)?, sr.col) else {
        return Ok(None);
    };
    let Some((ef, et)) = read_edge_from_to(edges)? else {
        return Ok(None);
    };
    let mut rmap: std::collections::HashMap<(i32, i32), usize> =
        std::collections::HashMap::with_capacity(ef.len());
    for (r, (&f, &t)) in ef.iter().zip(et).enumerate() {
        rmap.entry((f, t)).or_insert(r);
    }
    let mut erows = Vec::with_capacity(writes.len());
    for &(fr, to, _) in &writes {
        let Some(&er) = rmap.get(&(fr, to)) else {
            return Ok(None);
        };
        erows.push(er);
    }
    let csexp = elt(edges, ci);
    if !st_all_bare(&[csexp])? {
        return Ok(None);
    }
    let Some(old) = expr::vals_of(csexp, false)? else {
        return Ok(None);
    };
    // Promote `old` and `val` to their vctrs common type, then apply writes in order
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    fn scatter_rel<T: Copy>(
        mut a: Vec<T>,
        b: &[T],
        erows: &[usize],
        writes: &[(i32, i32, usize)],
    ) -> Vec<T> {
        for (&er, &(_, _, vi)) in erows.iter().zip(writes) {
            a[er] = b[vi];
        }
        a
    }
    let promote_int = |v: &Vals| match v {
        Vals::Int(x) | Vals::Lgl(x) => Some(x.to_vec()),
        _ => None,
    };
    let new_col: Vals<'static> = match (&old, val) {
        (Vals::Dbl(_), _) | (_, Vals::Dbl(_)) => {
            let (Some(a), Some(b)) = (vals_as_f64(&old, na_real), vals_as_f64(val, na_real)) else {
                return Ok(None);
            };
            Vals::Dbl(Cow::Owned(scatter_rel(a, &b, &erows, &writes)))
        }
        (Vals::Int(_), Vals::Int(_) | Vals::Lgl(_)) | (Vals::Lgl(_), Vals::Int(_)) => {
            let (Some(a), Some(b)) = (promote_int(&old), promote_int(val)) else {
                return Ok(None);
            };
            Vals::Int(Cow::Owned(scatter_rel(a, &b, &erows, &writes)))
        }
        (Vals::Lgl(x), Vals::Lgl(b)) => {
            Vals::Lgl(Cow::Owned(scatter_rel(x.to_vec(), b, &erows, &writes)))
        }
        (Vals::Str(x), Vals::Str(b)) => {
            Vals::Str(Cow::Owned(scatter_rel(x.to_vec(), b, &erows, &writes)))
        }
        (Vals::Str(x), Vals::Lgl(b)) if b.iter().all(|&e| e == NA_INT) => {
            let mut a = x.to_vec();
            for &er in &erows {
                a[er] = na_str;
            }
            Vals::Str(Cow::Owned(a))
        }
        _ => return Ok(None),
    };
    let mut hold = List::new(1)?;
    hold.set_value(0, expr::to_r(&new_col, ef.len())?)?;
    let e2 = replace_elt(edges, ci, elt(hold.inner(), 0))?;
    let r2 = replace_elt(rel, ei, e2.get())?;
    Ok(Some(replace_elt(rels_s, rk, r2.get())?))
}

/// Try evaluating `prog` directly in-place into private bare atomic target columns of `g`.
fn try_direct_inplace_rules(
    g: SEXP,
    cn: &[SEXP],
    gp: &GroupPlan,
    prog: &expr::RxProgram,
    ins: &mut [Vals<'_>],
    mask: Option<&[bool]>,
    n: usize,
) -> savvy::Result<bool> {
    let mut dst_sexps: Vec<SEXP> = Vec::with_capacity(gp.targets.len());
    let mut target_ins: Vec<Option<usize>> = Vec::with_capacity(gp.targets.len());
    for &t in &gp.targets {
        let Some(j) = find(cn, t) else {
            return Ok(false);
        };
        let c = elt(g, j);
        // SAFETY: reading type tag of protected SEXP `c`.
        let ty = unsafe { rapi::TYPEOF(c) };
        if !private_contains(c)
            || len(c) != n
            || !matches!(ty, rapi::REALSXP | INTSXP | rapi::LGLSXP)
            || !st_all_bare(&[c])?
        {
            return Ok(false);
        }
        dst_sexps.push(c);
        target_ins.push(find(&gp.cols, t));
    }
    prog.try_eval_into_cols(ins, &target_ins, &dst_sexps, mask, n)
}

/// Build base inputs (group columns + globals + scope) for one rule/when group plan.
fn load_group_base_inputs<'a>(
    st: SEXP,
    g: SEXP,
    cn: &[SEXP],
    gp: &GroupPlan,
    svals: &Option<H>,
) -> savvy::Result<Option<Vec<Vals<'a>>>> {
    let mut xs = Vec::with_capacity(gp.cols.len());
    for &c in &gp.cols {
        let Some(j) = find(cn, c) else {
            return decline("a column not found");
        };
        xs.push(elt(g, j));
    }
    let Some(mut ins) = inputs(&xs)? else {
        return decline("an input that is not a bare vector");
    };
    if !read_globals_vals(st, &gp.globs, &mut ins)? {
        return decline("a global not found");
    }
    let mut sxs = Vec::with_capacity(gp.scope.len());
    if !read_scope(svals, &gp.scope, &mut sxs)? {
        return decline("a formula-environment value not found");
    }
    let Some(sv) = inputs(&sxs)? else {
        return decline("an input that is not a bare vector");
    };
    ins.extend(sv);
    Ok(Some(ins))
}

/// `abm_rules()` natively: every group's
/// rules from the start-of-step columns, then the writes. `None` = declined.
pub(super) fn exec_rules(
    plan: &Plan,
    st: SEXP,
    cur_match: Option<&NativeMatch>,
) -> savvy::Result<Option<H>> {
    // a standing match with pairs narrows a match-scope step to the agents it
    // placed (`run_rules()`: rows `!is.na(.group_id)`); elementwise rules give
    // the same values over the whole group, others go to R
    let mv_opt: Option<MatchView<'_>> = if plan.scope_match {
        match read_match_view(st, cur_match)? {
            None => None,
            Some(None) => return decline("a match table of another shape"),
            Some(Some(mv)) => {
                if mv.empty {
                    // Empty standing match with match scope writes nobody.
                    return Ok(Some(keep(st)?));
                }
                // a rule that is not elementwise runs once per pair or group
                // (below); one R evaluates would need R's grouping: declined
                let r_grouped = plan
                    .groups
                    .iter()
                    .any(|g| g.order.iter().zip(&g.rew).any(|(&o, &e)| o < 0 && !e));
                if r_grouped
                    || plan
                        .groups
                        .iter()
                        .any(|g| !g.ew && g.rew.len() != g.order.len())
                {
                    return decline("a rule that is not elementwise under a standing match");
                }
                Some(mv)
            }
        }
    } else if !plan.rules_rels.is_empty()
        || plan
            .groups
            .iter()
            .any(|g| g.when_partner || g.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_")))
    {
        match read_match_view(st, cur_match)? {
            Some(Some(mv)) => Some(mv),
            _ => None,
        }
    } else {
        None
    };
    let placed_active = plan.scope_match && mv_opt.is_some();
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let gnames = names_of(groups)?;
    enum RuleWrite {
        Direct {
            target: SEXP,
            val: Vals<'static>,
        },
        /// only the rows a conditional update changes
        Sparse {
            target: SEXP,
            rows: Vec<u32>,
            val: Vals<'static>,
        },
        Alloc {
            target: SEXP,
            out_idx: usize,
        },
        Raw {
            target: SEXP,
            col: H,
        },
    }
    struct GroupCommit {
        k: usize,
        n: usize,
        active: Option<Vec<usize>>,
        mask: Option<Vec<bool>>,
        out: Option<List>,
        writes: Vec<RuleWrite>,
    }
    let mut results: Vec<GroupCommit> = Vec::new();
    let mut cur_rels: Option<H> = None;
    let mut applied = false;
    // a step mixing R and Rust rules: an R rule has run / the rest is R's
    let (mut r_ran, mut r_mode) = (false, false);
    for (gp_idx, gp) in plan.groups.iter().enumerate() {
        if gp.part == 5 {
            continue;
        }
        let is_last_gp = plan.groups[gp_idx + 1..].iter().all(|e| e.part == 5);
        let Some(k) = find(gnames, gp.name) else {
            return decline("a group not found");
        };
        let g = elt(groups, k);
        let Some(n) = rows(g) else {
            return decline("a group without columns");
        };
        if n == 0 {
            continue;
        }
        applied = true;
        let when_gp = plan
            .groups
            .iter()
            .find(|w| w.part == 5 && w.name == gp.name);
        let gp_needs_match = !plan.rules_rels.is_empty()
            || gp.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_"))
            || (placed_active && gp.rew.iter().any(|&e| !e));
        let need_match_rows = mv_opt.is_some()
            && (gp_needs_match
                || (placed_active && !when_gp.is_some_and(|w| w.when_partner))
                || when_gp.is_some_and(|w| {
                    !w.when_partner && w.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_"))
                }));
        let mut all_placed = false;
        let match_rows: Option<std::borrow::Cow<'_, [u32]>> = if need_match_rows {
            let mv = mv_opt.as_ref().expect("mv_opt");
            let Some(j) = find_str(g, b".id")? else {
                return decline("a group without ids");
            };
            let Some(ids) = store::numbers_of::<i32>(elt(g, j), INTSXP)? else {
                return decline("ids that are not integers");
            };
            Some(match mv.agent {
                Some((ai, am, placed, _, _)) if !ai.is_empty() && same_ids(ai, ids) => {
                    all_placed = placed;
                    std::borrow::Cow::Borrowed(am)
                }
                _ => std::borrow::Cow::Owned(mv.index.rows_of(ids)),
            })
        } else {
            None
        };
        // the rows placed by a standing match (if any)
        let placed_mask: Option<Vec<bool>> = if need_match_rows && placed_active && !all_placed {
            let mv = mv_opt.as_ref().expect("mv_opt");
            let mr = match_rows.as_ref().expect("match_rows");
            let m: Vec<bool> = if cur_match.is_some() {
                // native matches always emit non-NA group ids
                mr.iter().map(|&r| r != NO_ROW).collect()
            } else {
                mr.iter()
                    .map(|&r| r != NO_ROW && mv.gid[r as usize] != tidyabm_core::sample::NA_INT)
                    .collect()
            };
            if m.iter().all(|&b| b) {
                None
            } else {
                Some(m)
            }
        } else {
            None
        };
        // optional row-level `when =`: evaluate over the full group, intersect
        // with `placed_mask`, skip if empty, narrow inputs when partial
        let narrowed: Option<(Vec<bool>, Vec<usize>)> = if let Some(wgp) = when_gp {
            if wgp.when_partner {
                let (comb, hits) = if let Some(mr) = match_rows.as_deref() {
                    let Some(mv) = mv_opt.as_ref() else {
                        continue;
                    };
                    if mv.empty || mv.size != 2 {
                        continue;
                    }
                    let mut comb = vec![false; n];
                    let mut hits = 0usize;
                    let trust_all = cur_match.is_some() && mv.size == 2;
                    for (i, r) in mr.iter().enumerate() {
                        if *r != NO_ROW {
                            let r = *r as usize;
                            if trust_all
                                || (mv.partner[r] != tidyabm_core::sample::NA_INT
                                    && (!placed_active
                                        || mv.gid[r] != tidyabm_core::sample::NA_INT))
                            {
                                comb[i] = true;
                                hits += 1;
                            }
                        }
                    }
                    (comb, hits)
                } else {
                    let Some(res) = partner_active_mask(
                        g,
                        n,
                        mv_opt.as_ref(),
                        cur_match.is_some(),
                        placed_active,
                    )?
                    else {
                        return decline("ids that are not integers");
                    };
                    res
                };
                if hits == 0 {
                    continue;
                }
                if hits < n {
                    let active = true_rows(&comb);
                    Some((comb, active))
                } else {
                    None
                }
            } else {
                let wins = if !plan.rules_rels.is_empty() && !wgp.mcols.is_empty() {
                    let cn_w = names_of(g)?;
                    let Some(mut ins_w) = load_group_base_inputs(st, g, cn_w, wgp, &svals)? else {
                        return Ok(None);
                    };
                    let mnames: Vec<&[u8]> = wgp.mcols.iter().map(|&c| bytes(c)).collect();
                    match match_inputs_rel(
                        st,
                        groups,
                        g,
                        &mnames,
                        &plan.rules_rels,
                        cur_rels.as_ref().map(|h| h.get()),
                        mv_opt.as_ref(),
                        match_rows.as_deref(),
                    )? {
                        Some(v) => ins_w.extend(v),
                        None => {
                            return decline("when relation inputs that cannot be built natively")
                        }
                    }
                    ins_w
                } else {
                    let Some(wins) = entry_inputs_mv(
                        st,
                        groups,
                        g,
                        wgp,
                        &svals,
                        None,
                        mv_opt.as_ref(),
                        match_rows.as_deref(),
                    )?
                    else {
                        return decline("when inputs that cannot be built natively");
                    };
                    wins
                };
                // SAFETY: the program is kept alive by the plan's descriptor.
                let wprog = unsafe { &*wgp.prog };
                let wres = match wprog.compute(wins, n, n)? {
                    Ok(r) => r,
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                };
                let Some(wmask) = condition(&wres[0], n) else {
                    return decline("a when condition that is not logical");
                };
                let comb: Vec<bool> = match &placed_mask {
                    Some(pm) => pm.iter().zip(&wmask).map(|(&a, &b)| a && b).collect(),
                    None => wmask,
                };
                if !comb.iter().any(|&b| b) {
                    continue;
                }
                if comb.iter().all(|&b| b) {
                    None
                } else {
                    Some((comb, Vec::new()))
                }
            }
        } else if plan.has_when {
            if let Some(pm) = &placed_mask {
                if !pm.iter().any(|&b| b) {
                    continue;
                }
                if pm.iter().all(|&b| b) {
                    None
                } else {
                    Some((pm.clone(), Vec::new()))
                }
            } else {
                None
            }
        } else {
            None
        };
        let cn = names_of(g)?;
        let Some(mut ins) = load_group_base_inputs(st, g, cn, gp, &svals)? else {
            return Ok(None);
        };
        if !gp.mcols.is_empty() {
            let mnames: Vec<&[u8]> = gp.mcols.iter().map(|&c| bytes(c)).collect();
            match match_inputs_rel(
                st,
                groups,
                g,
                &mnames,
                &plan.rules_rels,
                cur_rels.as_ref().map(|h| h.get()),
                mv_opt.as_ref(),
                match_rows.as_deref(),
            )? {
                Some(v) => ins.extend(v),
                None => return decline("match columns that cannot be built natively"),
            }
        }
        // SAFETY: the program is kept alive by the plan's descriptor.
        let prog = unsafe { &*gp.prog };
        // under a standing match, a rule that is not elementwise runs once per
        // `.group_id` (`run_rules()`'s grouped evaluation, as `eval_by_key()`)
        let pairs_mode = placed_active && gp.rew.iter().any(|&e| !e);
        // Masked in-place fast path for infallible non-drawing rules with `when = ...`
        // on the last active group (cannot decline after mutating; avoids `take` gather,
        // output allocation, and scatter write-back, e.g. SIR `sick_for` and Gross `hh`).
        if is_last_gp
            && !r_ran
            && narrowed.is_some()
            && !prog.draws_any()
            && !pairs_mode
            && plan.mixed.is_none()
            && plan.rules_rels.is_empty()
            && !gp.targets.is_empty()
            && try_direct_inplace_rules(
                g,
                cn,
                gp,
                prog,
                &mut ins,
                narrowed.as_ref().map(|(comb, _)| comb.as_slice()),
                n,
            )?
        {
            continue;
        }
        let mut narrowed = narrowed;
        let n_eval = if let Some((ref comb, ref mut active)) = narrowed {
            if plan.mixed.is_some() && !plan.r_step() {
                return decline("a mixed step with when");
            }
            if active.is_empty() {
                *active = true_rows(comb);
            }
            let (nc, nm, ni) = (gp.cols.len(), gp.mcols.len(), ins.len());
            ins = ins
                .into_iter()
                .enumerate()
                .map(|(j, v)| {
                    if j < nc || j >= ni - nm {
                        tidyabm_core::expr::take(&v, active)
                    } else {
                        v
                    }
                })
                .collect();
            active.len()
        } else {
            n
        };
        // R values of R-evaluated rules, kept while they are read
        let mut held: Vec<H> = Vec::new();
        if pairs_mode && plan.mixed.is_some() {
            return decline("a mixed step under a standing match");
        }
        let mut sparse: Vec<Option<tidyabm_core::fused::Sparse>> = Vec::new();
        let mut raw_vals: Vec<Option<H>> = Vec::new();
        // the input a rule updates when it is `x ~ if_else(cond, new, x)` of a column no
        // other rule of the step writes (only the changed rows are built); the target is
        // applied at the commit, after every rule has read it. Such a rule may draw for
        // fewer rows, so this must depend on the model alone, never on whether the
        // column is private now (a compile or an earlier run changes that):
        // `changes_of()` looks at that, once the draws are made.
        let cond_ok = plan.mixed.is_none() && (narrowed.is_none() || placed_mask.is_none());
        let cond_target = |pos: usize| -> savvy::Result<Option<usize>> {
            let Some(&t) = gp.targets.get(pos).filter(|_| cond_ok) else {
                return Ok(None);
            };
            let once = gp
                .targets
                .iter()
                .filter(|&&u| find(&[u], t).is_some())
                .count()
                == 1;
            if !once || plan.rules_rels.iter().any(|x| x.name == t) {
                return Ok(None);
            }
            let (Some(j), Some(tj)) = (find(cn, t), find(&gp.cols, t)) else {
                return Ok(None);
            };
            let c = elt(g, j);
            Ok((len(c) == n && st_all_bare(&[c])?).then_some(tj))
        };
        // the changes `sp` of input `tj`, the target of rule `pos`: as they are for a
        // column that can be written in place, else the whole column
        let changes_of = |pos: usize,
                          sp: tidyabm_core::fused::Sparse,
                          ins: &[Vals]|
         -> savvy::Result<expr::RuleOut<'static>> {
            let t = gp.targets[pos];
            let (j, tj) = (find(cn, t), find(&gp.cols, t));
            let (Some(j), Some(tj)) = (j, tj) else {
                return Err(bad("the target of a conditional update"));
            };
            Ok(if can_write_sparse(elt(g, j), n)? {
                expr::RuleOut::Sparse(sp)
            } else {
                expr::RuleOut::Full(sp.expand(&ins[tj]))
            })
        };
        let (res, targets): (Vec<Vals>, &[SEXP]) = if pairs_mode {
            let (nc, nm, ni) = (gp.cols.len(), gp.mcols.len(), ins.len());
            // rules with the same distribution without the groups, a draw per row
            let whole = |k: usize| {
                (nc..ni - nm).all(|j| ins[j].len() == 1)
                    && prog.whole_draws(k, &|j| j >= nc && j < ni - nm)
            };
            let grouped =
                (gp.order.iter().zip(&gp.rew)).any(|(&o, &rew)| !rew && !whole(o as usize));
            let mut gid = Vals::Int(std::borrow::Cow::Borrowed(&[]));
            if grouped {
                let Some(v) = match_inputs_rel(
                    st,
                    groups,
                    g,
                    &[b".group_id"],
                    &[],
                    None,
                    mv_opt.as_ref(),
                    match_rows.as_deref(),
                )?
                .and_then(|mut v| v.pop()) else {
                    return decline("no .group_id for a grouped rule");
                };
                gid = v;
            }
            if let (true, Some((_, active))) = (grouped, &narrowed) {
                gid = tidyabm_core::expr::take(&gid, active);
            }
            // grouped once, before any rule runs (so a key kind that cannot be
            // grouped declines before a draw); the per-group row lists below
            // are only built if a rule needs them
            let single = !grouped || (gid.len() == n_eval && tidyabm_core::expr::singletons(&gid));
            let csr: std::cell::OnceCell<(Vec<usize>, Vec<usize>)> = std::cell::OnceCell::new();
            if !single {
                let Some(c) = tidyabm_core::expr::group_csr(&gid) else {
                    return decline("a .group_id of another kind");
                };
                let _ = csr.set(c);
            }
            // only reached for integer keys, which `group_csr` always groups
            let csr_of =
                || csr.get_or_init(|| tidyabm_core::expr::group_csr(&gid).expect("integer key"));
            let mut vals = Vec::with_capacity(gp.order.len());
            for (pos, &o) in gp.order.iter().enumerate() {
                let k = o as usize;
                if gp.rew[pos] {
                    match prog.compute_one(k, &ins, n_eval)? {
                        Ok(v) => vals.push(v),
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    }
                    continue;
                }
                if whole(k) {
                    if let Some(t) = cond_target(pos)? {
                        if let Some(sp) = prog.try_eval_cond_gated_one(k, t, &ins, n_eval)? {
                            match changes_of(pos, sp, &ins)? {
                                expr::RuleOut::Full(v) => vals.push(v),
                                expr::RuleOut::Sparse(sp) => {
                                    sparse.resize_with(vals.len(), || None);
                                    sparse.push(Some(sp));
                                    vals.push(Vals::Lgl(std::borrow::Cow::Owned(Vec::new())));
                                }
                            }
                            continue;
                        }
                    }
                    match prog.compute_one(k, &ins, n_eval)? {
                        Ok(v) => vals.push(v),
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    }
                    continue;
                }
                // a rule whose only non-elementwise part is `runif(n())`: one
                // whole-vector evaluation, the draws laid out group-major and
                // site-minor as the per-group evaluation would take them. A decline
                // after the draws is final (R replays the step from the saved seed).
                let solo = single || csr_of().1.len() == n_eval;
                if let Some(d) = prog.runif_sites(k, solo) {
                    if (nc..ni - nm).all(|j| ins[j].len() == 1) {
                        // every group of one row in row order: the tape is the
                        // sites, interleaved (and the only site, for d == 1)
                        let ident = single || {
                            let (order, sizes) = csr_of();
                            sizes.len() == n_eval && order.iter().enumerate().all(|(i, &r)| i == r)
                        };
                        // Fast RNG: try gated `runif` directly without allocating a full tape.
                        if ident && d == 1 {
                            if let Some(t) = cond_target(pos)? {
                                if let Some(sp) =
                                    prog.try_eval_cond_gated_one(k, t, &ins, n_eval)?
                                {
                                    match changes_of(pos, sp, &ins)? {
                                        expr::RuleOut::Full(v) => vals.push(v),
                                        expr::RuleOut::Sparse(sp) => {
                                            sparse.resize_with(vals.len(), || None);
                                            sparse.push(Some(sp));
                                            vals.push(Vals::Lgl(std::borrow::Cow::Owned(
                                                Vec::new(),
                                            )));
                                        }
                                    }
                                    continue;
                                }
                            }
                        }
                        let mut tape = vec![0.0; d * n_eval];
                        if d > 0 {
                            crate::rng::with_rng(|r| {
                                r.fill(
                                    &mut tape,
                                    crate::rng::Draw::Rmath2(rapi::Rf_runif, 0.0, 1.0),
                                )
                            })?;
                        }
                        let sites = if ident && d == 1 {
                            vec![tape]
                        } else if ident {
                            let mut sites = vec![vec![0.0; n_eval]; d];
                            for (s, site) in sites.iter_mut().enumerate() {
                                for (i, x) in site.iter_mut().enumerate() {
                                    *x = tape[i * d + s];
                                }
                            }
                            sites
                        } else {
                            let mut sites = vec![vec![0.0; n_eval]; d];
                            let (order, sizes) = csr_of();
                            let mut at = 0;
                            for &ng in sizes {
                                let rows_g = &order[at..at + ng];
                                for (s, site) in sites.iter_mut().enumerate() {
                                    for (j, &row) in rows_g.iter().enumerate() {
                                        site[row] = tape[d * at + s * ng + j];
                                    }
                                }
                                at += ng;
                            }
                            sites
                        };
                        let mut out =
                            prog.compute_one_taped(k, cond_target(pos)?, &ins, n_eval, sites)?;
                        if let Ok(expr::RuleOut::Sparse(sp)) = out {
                            out = Ok(changes_of(pos, sp, &ins)?);
                        }
                        match out {
                            Ok(expr::RuleOut::Full(v)) => vals.push(v),
                            Ok(expr::RuleOut::Sparse(sp)) => {
                                sparse.resize_with(vals.len(), || None);
                                sparse.push(Some(sp));
                                vals.push(Vals::Lgl(std::borrow::Cow::Owned(Vec::new())));
                            }
                            Err(d) => {
                                expr::note_decline(&d);
                                return Ok(None);
                            }
                        }
                        continue;
                    }
                }
                let (order, sizes) = csr_of();
                let per_row = |j| j < nc || j >= ni - nm;
                match eval_per_group(prog, k, &ins, per_row, order, sizes, n_eval)? {
                    Some(v) => vals.push(v),
                    None => return Ok(None),
                }
            }
            (vals, &gp.targets)
        } else {
            match &plan.mixed {
                Some(mx) if gp.order.iter().any(|&o| o < 0) || r_ran => {
                    let multi = i32::from(gp.order.len() > 1);
                    let mut vals = Vec::with_capacity(gp.order.len());
                    for (pos, &o) in gp.order.iter().enumerate() {
                        if o >= 0 && !r_mode {
                            let k = o as usize;
                            let save = r_ran && prog.draws_rule(k);
                            if save {
                                call0(mx.rng_save)?;
                            }
                            match prog.compute_one(k, &ins, n_eval)? {
                                Ok(v) => {
                                    vals.push(v);
                                    continue;
                                }
                                Err(d) if !r_ran => {
                                    expr::note_decline(&d);
                                    return Ok(None);
                                }
                                Err(_) => {
                                    // an R rule has run (its effects stay): this rule
                                    // and the rest are R's, from the stream before it
                                    if save {
                                        call0(mx.rng_restore)?;
                                    }
                                    r_mode = true;
                                }
                            }
                        }
                        let gl = find_str(st, b"globals")?.map_or_else(rapi_nil, |i| elt(st, i));
                        let direct = gp.direct.get(pos).and_then(Option::as_ref);
                        let v = if let Some(d) = direct {
                            let mut vars = Vec::with_capacity(d.cols.len() + d.globs.len());
                            if !(direct_vars(g, &d.cols, &mut vars)?
                                && direct_vars(gl, &d.globs, &mut vars)?)
                            {
                                return decline("a name a rule reads is gone");
                            }
                            if let Some((_, active)) = &narrowed {
                                // the columns' rows that take part
                                for var in &mut vars[..d.cols.len()] {
                                    let col = if st_all_bare(&[var.1])? {
                                        expr::vals_of(var.1, false)?
                                    } else {
                                        None
                                    };
                                    let Some(col) = col else {
                                        return decline("a column to narrow of another kind");
                                    };
                                    let col = tidyabm_core::expr::take(&col, active);
                                    held.push(keep(expr::to_r(&col, n_eval)?.0)?);
                                    var.1 = held[held.len() - 1].get();
                                }
                            }
                            eval_direct(d, &vars, n_eval, tick_of(st)?)?
                        } else {
                            private_remove_tree(g);
                            private_remove_tree(gl);
                            call_rule(mx.rule_fn, g, gl, gp.ridx[pos], multi, tick_of(st)?)?
                        };
                        r_ran = true;
                        // a bare column written whole is taken as it is: a list
                        // (`members ~ vector("list", n())`), or any value of a direct
                        // rule (R's own mark that it is sorted stays on it)
                        // SAFETY: reading type tag of protected SEXP `v`.
                        let ty = unsafe { rapi::TYPEOF(v.get()) };
                        let whole = placed_mask.is_none() && narrowed.is_none();
                        let raw = if whole
                            && len(v.get()) == n
                            && (ty == VECSXP || direct.is_some() && is_atomic_sexp(ty))
                            && all_bare(&[v.get()])?
                        {
                            v
                        } else if let Some(x) = r_value(v.get(), n_eval)? {
                            vals.push(x);
                            held.push(v);
                            continue;
                        } else if let (Some(d), true) = (direct, whole) {
                            let col = call_fix(d.fix, v.get(), Some(n))?;
                            if col.get() == rapi_nil() {
                                return decline("an R-evaluated rule of the wrong size");
                            }
                            KNOWN_BARE.set(false);
                            col
                        } else {
                            return decline("an R-evaluated rule gave another kind of value");
                        };
                        raw_vals.resize_with(vals.len(), || None);
                        raw_vals.push(Some(raw));
                        vals.push(Vals::Lgl(std::borrow::Cow::Borrowed(&[])));
                    }
                    (vals, &gp.all_targets)
                }
                _ => {
                    // Direct in-place fused write on the last active group for infallible
                    // non-string updates of private bare atomic columns (zero output alloc, zero copy).
                    if is_last_gp
                        && !r_ran
                        && !gp.targets.is_empty()
                        && narrowed.is_none()
                        && plan.rules_rels.is_empty()
                    {
                        if placed_mask.is_none() && gp.targets.len() == 1 {
                            if let (Some(j), Some(tj)) =
                                (find(cn, gp.targets[0]), find(&gp.cols, gp.targets[0]))
                            {
                                let c = elt(g, j);
                                if private_contains(c)
                                    && len(c) == n
                                    && st_all_bare(&[c])?
                                    && prog.try_eval_cond_gated_into_col(0, tj, &mut ins, c, n)?
                                {
                                    continue;
                                }
                            }
                        }
                        let skip_for_gate = gp.targets.len() == 1
                            && find(&gp.cols, gp.targets[0])
                                .is_some_and(|tj| prog.has_gated_cond(0, tj, &ins, n));
                        if !skip_for_gate
                            && try_direct_inplace_rules(
                                g,
                                cn,
                                gp,
                                prog,
                                &mut ins,
                                placed_mask.as_deref(),
                                n,
                            )?
                        {
                            continue;
                        }
                    }
                    // `x ~ if_else(cond, new, x)` of a private column: only the rows it
                    // changes are built (no other rule of the step writes `x`)
                    let mut conds: Vec<Option<usize>> = Vec::new();
                    if prog.can_cond() {
                        for r in 0..gp.targets.len() {
                            conds.push(cond_target(r)?);
                        }
                    }
                    if conds.iter().any(Option::is_some) {
                        match prog.compute_cond(&ins, n_eval, n_eval, &conds)? {
                            Ok(outs) => {
                                let mut full = Vec::with_capacity(outs.len());
                                for (r, o) in outs.into_iter().enumerate() {
                                    let o = match o {
                                        expr::RuleOut::Sparse(sp) => changes_of(r, sp, &ins)?,
                                        full => full,
                                    };
                                    match o {
                                        expr::RuleOut::Full(v) => {
                                            full.push(v);
                                            sparse.push(None);
                                        }
                                        expr::RuleOut::Sparse(sp) => {
                                            full.push(Vals::Lgl(std::borrow::Cow::Owned(
                                                Vec::new(),
                                            )));
                                            sparse.push(Some(sp));
                                        }
                                    }
                                }
                                (full, &gp.targets)
                            }
                            Err(d) => {
                                expr::note_decline(&d);
                                return Ok(None);
                            }
                        }
                    } else {
                        match prog.compute(ins, n_eval, n_eval)? {
                            Ok(r) => (r, &gp.targets),
                            Err(d) => {
                                expr::note_decline(&d);
                                return Ok(None);
                            }
                        }
                    }
                }
            }
        };
        let has_rel_writes = targets
            .iter()
            .any(|t| plan.rules_rels.iter().any(|r| r.name == *t));
        let mut spread_rows: Option<Vec<usize>> = if has_rel_writes {
            narrowed.as_ref().map(|(_, active)| {
                let mut sr = vec![0usize; n];
                for (q, &row) in active.iter().enumerate() {
                    sr[row] = q;
                }
                sr
            })
        } else {
            None
        };
        let mask: Option<&[bool]> = match &narrowed {
            Some((comb, _)) => Some(comb.as_slice()),
            None => placed_mask.as_deref(),
        };
        let active_rows = narrowed.as_ref().map(|(_, a)| a.as_slice());
        let mut group_targets: Vec<SEXP> = Vec::with_capacity(res.len());
        let mut group_vals: Vec<Vals> = Vec::with_capacity(res.len());
        let mut group_sparse: Vec<Option<tidyabm_core::fused::Sparse>> =
            Vec::with_capacity(res.len());
        let mut group_raw: Vec<Option<H>> = Vec::with_capacity(res.len());
        for (i, v) in res.into_iter().enumerate() {
            if let Some(sr) = plan.rules_rels.iter().find(|r| r.name == targets[i]) {
                let rels_s = match &cur_rels {
                    Some(h) => h.get(),
                    None => match find_str(st, b"relations")? {
                        Some(ri) => elt(st, ri),
                        None => return decline("no relations"),
                    },
                };
                match write_rel_rule_col(
                    rels_s,
                    g,
                    sr,
                    &v,
                    mask,
                    spread_rows.as_deref(),
                    mv_opt.as_ref(),
                    match_rows.as_deref(),
                )? {
                    Some(h) => cur_rels = Some(h),
                    None => return decline("relation rule write declined"),
                }
            } else {
                group_targets.push(targets[i]);
                group_vals.push(v);
                group_sparse.push(sparse.get_mut(i).and_then(Option::take));
                group_raw.push(raw_vals.get_mut(i).and_then(Option::take));
            }
        }
        let total_targets = group_vals.len();
        let mut writes: Vec<RuleWrite> = Vec::with_capacity(total_targets);
        let mut out: Option<List> = None;
        let mut out_len = 0usize;
        for (i, v) in group_vals.into_iter().enumerate() {
            let t = group_targets[i];
            if let Some(col) = group_raw[i].take() {
                writes.push(RuleWrite::Raw { target: t, col });
                continue;
            }
            if let Some(sp) = group_sparse[i].take() {
                writes.push(RuleWrite::Sparse {
                    target: t,
                    rows: sp.rows,
                    val: sp.vals,
                });
                continue;
            }
            let existing = find(cn, t).map(|j| elt(g, j));
            let direct_ok = match existing {
                Some(c) => {
                    let act = if active_rows.is_some() && placed_mask.is_none() {
                        active_rows
                    } else {
                        None
                    };
                    let msk = if act.is_none() { mask } else { None };
                    can_write_in_place(c, &v, act, msk, n)?
                }
                None => false,
            };
            if direct_ok {
                writes.push(RuleWrite::Direct {
                    target: t,
                    val: expr::owned(v),
                });
                continue;
            }
            if out.is_none() {
                out = Some(List::new(total_targets - i)?);
            }
            let list = out.as_mut().expect("out allocated");
            let col_sexp = match mask {
                None => expr::to_r(&v, n)?,
                Some(m) => {
                    let old = match existing {
                        Some(c) => {
                            if !st_all_bare(&[c])? {
                                return decline("a target column with attributes");
                            }
                            match expr::vals_of(c, false)? {
                                Some(ov) => Some(ov),
                                None => return decline("a target column of another type"),
                            }
                        }
                        None => None,
                    };
                    let spread;
                    let val = if let Some((_, active)) = &narrowed {
                        if v.len() != 1 {
                            let sr = spread_rows.get_or_insert_with(|| {
                                let mut s = vec![0usize; n];
                                for (q, &row) in active.iter().enumerate() {
                                    s[row] = q;
                                }
                                s
                            });
                            spread = tidyabm_core::expr::take(&v, sr);
                            &spread
                        } else {
                            &v
                        }
                    } else {
                        &v
                    };
                    match expr::assign_rows(old, val, m)? {
                        Ok(col) => expr::to_r(&col, n)?,
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    }
                }
            };
            let out_idx = out_len;
            list.set_value(out_idx, col_sexp)?;
            out_len += 1;
            writes.push(RuleWrite::Alloc { target: t, out_idx });
        }
        drop(held);
        if !writes.is_empty() {
            let mask_vec = if placed_mask.is_some() || narrowed.is_none() {
                mask.map(|m| m.to_vec())
            } else {
                None
            };
            results.push(GroupCommit {
                k,
                n,
                active: if placed_mask.is_none() {
                    narrowed.map(|(_, a)| a)
                } else {
                    None
                },
                mask: mask_vec,
                out,
                writes,
            });
        }
    }
    if !applied && !plan.has_when && (0..len(groups)).any(|k| rows(elt(groups, k)).unwrap_or(0) > 0)
    {
        // nobody to apply the rules to: the R engine's error to raise
        return decline("no group to apply the rules to");
    }
    // commit (all evaluations succeeded; safe to mutate PrivateSexps in-place)
    let mut cur: Option<H> = None;
    for gc in &results {
        let gs = cur.as_ref().map_or(groups, |h| h.get());
        let mut g: Option<H> = None;
        for w in &gc.writes {
            let base = g.as_ref().map_or_else(|| elt(gs, gc.k), |h| h.get());
            match w {
                RuleWrite::Direct { target, val } => {
                    let j = find(names_of(base)?, *target).ok_or_else(|| bad("direct target"))?;
                    let c = elt(base, j);
                    let ok = write_col_in_place(
                        c,
                        val,
                        gc.active.as_deref(),
                        if gc.active.is_some() {
                            None
                        } else {
                            gc.mask.as_deref()
                        },
                        gc.n,
                    )?;
                    if !ok {
                        return Err(bad("in-place write failed after compatibility check"));
                    }
                }
                RuleWrite::Sparse { target, rows, val } => {
                    let j = find(names_of(base)?, *target).ok_or_else(|| bad("sparse target"))?;
                    let ok = write_rows_in_place(
                        elt(base, j),
                        rows,
                        val,
                        gc.active.as_deref(),
                        if gc.active.is_some() {
                            None
                        } else {
                            gc.mask.as_deref()
                        },
                    )?;
                    if !ok {
                        return Err(bad(
                            "in-place sparse write failed after compatibility check",
                        ));
                    }
                }
                RuleWrite::Alloc { target, out_idx } => {
                    let out = gc.out.as_ref().ok_or_else(|| bad("missing out list"))?;
                    let col_sexp = elt(out.inner(), *out_idx);
                    let g2 = set_named(base, *target, col_sexp)?;
                    private_insert_atomic(col_sexp);
                    private_insert_list(g2.get());
                    g = Some(g2);
                }
                RuleWrite::Raw { target, col } => {
                    let g2 = set_named(base, *target, col.get())?;
                    private_insert_list(g2.get());
                    g = Some(g2);
                }
            }
        }
        if let Some(g) = g {
            let gs2 = replace_elt(gs, gc.k, g.get())?;
            private_insert_list(gs2.get());
            cur = Some(gs2);
        }
    }
    let mut out_st = match cur {
        Some(gs) => {
            let s2 = replace_elt(st, gi, gs.get())?;
            private_insert_list(s2.get());
            s2
        }
        None => keep(st)?,
    };
    if let Some(cr) = &cur_rels {
        let ri = find_str(out_st.get(), b"relations")?.ok_or_else(|| bad("relations"))?;
        out_st = replace_elt(out_st.get(), ri, cr.get())?;
    }
    Ok(Some(out_st))
}

/// Evaluate a global-level `RxProgram` over stacked groups + globals + scope,
/// returning `(globals_idx, globals_sexp, results)`.
fn eval_global_prog(
    plan: &Plan,
    st: SEXP,
    out_len: usize,
) -> savvy::Result<Option<(usize, SEXP, Vec<Vals<'static>>)>> {
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let li = find_str(st, b"globals")?.ok_or_else(|| bad("no globals"))?;
    let groups = elt(st, gi);
    let gl = elt(st, li);
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(gl) } != VECSXP {
        return decline("globals that are not a list");
    }
    let ng = len(groups);
    let mut sizes = Vec::with_capacity(ng);
    let mut n = 0;
    for k in 0..ng {
        match rows(elt(groups, k)) {
            Some(r) => {
                sizes.push(r);
                n += r;
            }
            None => return decline("a group without columns"),
        }
    }
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len() + gp.scope.len());
    if ng == 1 {
        let g = elt(groups, 0);
        let gnms = names_of(g)?;
        let mut xs = Vec::with_capacity(gp.cols.len());
        for &c in &gp.cols {
            let Some(j) = find(gnms, c) else {
                return decline("a column some group lacks");
            };
            xs.push(elt(g, j));
        }
        if !st_all_bare(&xs)? {
            return decline("an input that is not a bare vector");
        }
        for &x in &xs {
            match expr::vals_of(x, false)? {
                Some(v) => ins.push(v),
                None => return decline("an input of an unsupported type"),
            }
        }
    }
    if !read_globals_vals(st, &gp.globs, &mut ins)? {
        return decline("a global not found");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    let mut sxs = Vec::with_capacity(gp.scope.len());
    if !read_scope(&svals, &gp.scope, &mut sxs)? {
        return decline("a formula-environment value not found");
    }
    let Some(sv) = inputs(&sxs)? else {
        return decline("a global or scope value of an unsupported type");
    };
    ins.extend(sv);
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let win = if ng > 1 {
        let Some(w) = stack_cols(prog, groups, &gp.cols, &sizes, n, &mut ins)? else {
            return decline("a column of another kind");
        };
        Some(w)
    } else {
        None
    };
    match prog.compute_win(ins, n, out_len, win)? {
        Ok(r) => Ok(Some((li, gl, r.into_iter().map(expr::owned).collect()))),
        Err(d) => {
            expr::note_decline(&d);
            Ok(None)
        }
    }
}

/// Zero-allocation scalar `until` evaluator: returns `Ok(Some(b))` when `plan`
/// evaluates to a single logical value (`true` iff `1`, `NA` -> `false`), or
/// `Ok(None)` to fall back to the R callback.
pub(super) fn exec_global_bool(plan: &Plan, st: SEXP) -> savvy::Result<Option<bool>> {
    let Some((_, _, res)) = eval_global_prog(plan, st, 1)? else {
        return Ok(None);
    };
    if res.len() == 1 {
        if let Vals::Lgl(v) = &res[0] {
            if v.len() == 1 {
                return Ok(Some(v[0] == 1));
            }
        }
    }
    Ok(None)
}

/// The columns `cols` of several groups stacked and put before the values in `ins`, with
/// the rows each is known in; a column only read there holds no other row.
fn stack_cols(
    prog: &expr::RxProgram,
    groups: SEXP,
    cols: &[SEXP],
    sizes: &[usize],
    n: usize,
    ins: &mut Vec<Vals>,
) -> savvy::Result<Option<Box<tidyabm_core::window::Windows>>> {
    use tidyabm_core::window::{Col, Windows};
    let ng = sizes.len();
    let starts: Vec<usize> = std::iter::once(0)
        .chain(sizes.iter().scan(0, |s, &x| {
            *s += x;
            Some(*s)
        }))
        .collect();
    let gnames = names_of(groups)?;
    let mut spans = Vec::with_capacity(cols.len());
    let mut win = Windows {
        n,
        cols: Vec::with_capacity(cols.len()),
    };
    for &c in cols {
        let (mut first, mut last) = (ng, 0);
        for g in 0..ng {
            if find(names_of(elt(groups, g))?, c).is_some() {
                first = first.min(g);
                last = g + 1;
            }
        }
        if first >= last {
            (first, last) = (0, ng);
        }
        let runs = if bytes(c) == b".group" && gnames.len() == ng {
            (0..ng)
                .map(|g| (gnames[g] as usize, (starts[g], starts[g + 1])))
                .collect()
        } else {
            Vec::new()
        };
        win.cols.push(Col {
            rows: (starts[first], starts[last]),
            compact: false,
            runs,
        });
        spans.push(first..last);
    }
    // the values stand where they will once the columns are put before them
    let mut all: Vec<Vals> = cols
        .iter()
        .map(|_| Vals::Lgl(std::borrow::Cow::Borrowed(&[])))
        .collect();
    all.append(ins);
    let mut full = vec![false; cols.len()];
    let mut used: Vec<Option<(usize, usize)>> = vec![None; cols.len()];
    for r in prog.rules() {
        win.mark_full(r, &all, &mut full);
        win.mark_used(r, &all, &mut used);
    }
    for (k, &c) in cols.iter().enumerate() {
        let of = if full[k] {
            0..ng
        } else if let Some((lo, hi)) = used[k] {
            let mut g0 = spans[k].start;
            while g0 + 1 < spans[k].end && starts[g0 + 1] <= lo {
                g0 += 1;
            }
            let mut g1 = spans[k].end;
            while g1 > g0 + 1 && starts[g1 - 1] >= hi {
                g1 -= 1;
            }
            g0..g1
        } else {
            spans[k].start..(spans[k].start + 1).min(ng)
        };
        win.cols[k].rows = (starts[of.start], starts[of.end]);
        win.cols[k].compact = of != (0..ng);
        match stacked_pad_of(groups, c, sizes, of)? {
            Some(v) => all[k] = v,
            None => return Ok(None),
        }
    }
    *ins = all;
    Ok(Some(Box::new(win)))
}

/// `state$tick`, an integer.
fn tick_of(st: SEXP) -> savvy::Result<i32> {
    let Some(i) = find_str(st, b"tick")? else {
        return Ok(0);
    };
    let t = store::numbers_of::<i32>(elt(st, i), INTSXP)?;
    Ok(t.and_then(|s| s.first().copied()).unwrap_or(0))
}

/// `abm_global()` whose rules R evaluates one by one, each seeing the globals
/// written before it ([run_global()]).
fn exec_global_direct(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    let gp = &plan.groups[0];
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let li = find_str(st, b"globals")?.ok_or_else(|| bad("no globals"))?;
    let groups = elt(st, gi);
    let sizes = group_sizes(groups);
    let n = sizes.iter().sum();
    // every column any rule reads, stacked before the first rule runs
    let mut stacked: Vec<(SEXP, H)> = Vec::new();
    if sizes.len() != 1 {
        for &(name, sym) in gp.direct.iter().flatten().flat_map(|d| &d.cols) {
            if stacked.iter().any(|s| s.0 == sym) {
                continue;
            }
            let Some(v) = stacked_pad_of(groups, name, &sizes, 0..sizes.len())? else {
                return decline("a column of another kind");
            };
            stacked.push((sym, keep(expr::to_r(&v, n)?.0)?));
        }
    }
    let mut cur = keep(elt(st, li))?;
    if gp.direct.len() > 1 {
        // (a later rule may decline: the state must stay as it was)
        private_remove(cur.get());
    }
    for (d, &t) in gp.direct.iter().flatten().zip(&gp.targets) {
        let mut vars = Vec::with_capacity(d.cols.len() + d.globs.len());
        let found = if sizes.len() == 1 {
            direct_vars(elt(groups, 0), &d.cols, &mut vars)?
        } else {
            let of = |sym| stacked.iter().find(|s| s.0 == sym).map(|s| s.1.get());
            vars.extend(d.cols.iter().filter_map(|&(_, sym)| Some((sym, of(sym)?))));
            true
        };
        if !found || !direct_vars(cur.get(), &d.globs, &mut vars)? {
            return decline("a name a rule reads is gone");
        }
        let mut v = eval_direct(d, &vars, n, tick_of(st)?)?;
        if !all_bare(&[v.get()])? {
            let fixed = call_fix(d.fix_global, v.get(), None)?;
            if fixed.get() == rapi_nil() {
                return decline("a result of the wrong length");
            }
            v = keep(elt(fixed.get(), 0))?;
            KNOWN_BARE.set(false);
        } else if len(v.get()) != 1 {
            return decline("a result of the wrong length");
        }
        cur = set_named(cur.get(), t, v.get())?;
        private_insert_list(cur.get());
    }
    Ok(Some(replace_elt(st, li, cur.get())?))
}

/// Value-only global program (`measures`, `checks`, `until`) returning raw `Vals`
/// without allocating R `SEXP`s on every tick.
pub(super) fn eval_tick_vals(
    plan: &Plan,
    st: SEXP,
) -> savvy::Result<Option<(Vec<Vals<'static>>, Vec<i32>)>> {
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    if !gp.direct.is_empty() {
        return Ok(None);
    }
    let Some((_, _, res)) = eval_global_prog(plan, st, usize::from(gp.boxed.is_empty()))? else {
        return Ok(None);
    };
    for (i, v) in res.iter().enumerate() {
        if gp.boxed.get(i) != Some(&1) && v.len() != 1 {
            return decline("a result of the wrong length");
        }
    }
    Ok(Some((res, gp.boxed.clone())))
}

pub(super) fn tick_vals_to_r_list(res: &[Vals<'static>], boxed: &[i32]) -> savvy::Result<H> {
    let mut out = List::new(res.len())?;
    for (i, v) in res.iter().enumerate() {
        if boxed.get(i) == Some(&1) {
            let mut one = List::new(1)?;
            one.set_value(0, expr::to_r(v, v.len())?)?;
            out.set_value(i, savvy::Sexp(one.inner()))?;
        } else {
            out.set_value(i, expr::to_r(v, 1)?)?;
        }
    }
    keep(out.inner())
}

/// `abm_global()` natively (also for one group): each
/// rule over all groups stacked, the later rules seeing the earlier writes.
pub(super) fn exec_global(plan: &Plan, st: SEXP, values_only: bool) -> savvy::Result<Option<H>> {
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    if !gp.direct.is_empty() {
        return exec_global_direct(plan, st);
    }
    let Some((li, gl, res)) = eval_global_prog(plan, st, usize::from(gp.boxed.is_empty()))? else {
        return Ok(None);
    };
    if values_only {
        let mut out = List::new(res.len())?;
        for (i, v) in res.iter().enumerate() {
            if gp.boxed.get(i) == Some(&1) {
                let mut one = List::new(1)?;
                one.set_value(0, expr::to_r(v, v.len())?)?;
                out.set_value(i, savvy::Sexp(one.inner()))?;
                continue;
            }
            if v.len() != 1 {
                return decline("a result of the wrong length");
            }
            out.set_value(i, expr::to_r(v, 1)?)?;
        }
        // measures and checks: the values, nothing committed
        return Ok(Some(keep(out.inner())?));
    }
    // Validate result lengths before mutating globals.
    for (i, v) in res.iter().enumerate() {
        if gp.boxed.get(i) != Some(&1) && v.len() != 1 {
            return decline("a result of the wrong length");
        }
    }
    let mut cur: Option<H> = None;
    for (i, &t) in gp.targets.iter().enumerate() {
        let v = &res[i];
        let base = cur.as_ref().map_or(gl, |h| h.get());
        // Overwrite a private 1-element scalar global in place (zero R alloc / SET_VECTOR_ELT).
        if gp.boxed.get(i) != Some(&1) && private_contains(base) {
            if let Some(idx) = find(names_of(base)?, t) {
                if write_col_in_place(elt(base, idx), v, None, None, 1)? {
                    continue;
                }
            }
        }
        let val = if gp.boxed.get(i) == Some(&1) {
            let mut one = List::new(1)?;
            one.set_value(0, expr::to_r(v, v.len())?)?;
            keep(one.inner())?
        } else {
            let h = keep(expr::to_r(v, 1)?.0)?;
            private_insert_atomic(h.get());
            h
        };
        let g = set_named(base, t, val.get())?;
        private_insert_list(g.get());
        cur = Some(g);
    }
    match cur {
        Some(g) => Ok(Some(replace_elt(st, li, g.get())?)),
        None => Ok(Some(keep(st)?)),
    }
}

/// `abm_global(.by = <name>)` natively ([run_global_by()]): rule by rule, key
/// by key, the rule's program over the groups stacked with the target bound to
/// the key's current value (`NA` for a key the global does not name) and
/// `.key` to the key; the values gathered into a named vector as `out[[key]] <-
/// val` gathers them (types promoted as `[[<-` promotes them). Keys must be
/// integers or strings (`as.character()` of a double is R's formatting).
pub(super) fn exec_global_by(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let (by, by_src) = plan.gby.ok_or_else(|| bad("no gby"))?;
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let li = find_str(st, b"globals")?.ok_or_else(|| bad("no globals"))?;
    let groups = elt(st, gi);
    let gl0 = elt(st, li);
    let tick = find_str(st, b"tick")?.map(|i| elt(st, i));
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(gl0) } != VECSXP {
        return decline("globals that are not a list");
    }
    let ng = len(groups);
    let mut n = 0;
    for k in 0..ng {
        match rows(elt(groups, k)) {
            Some(r) => n += r,
            None => return decline("a group without columns"),
        }
    }
    if n == 0 {
        return decline("no agents");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    let keys_sexp = if by_src == 2 {
        let Some(j) = find(names_of(gl0)?, by) else {
            return decline("the keys' global not found");
        };
        elt(gl0, j)
    } else {
        let holder = plan
            .groups
            .iter()
            .find(|g| g.part == 4)
            .ok_or_else(|| bad("gby scope"))?;
        let mut xs = Vec::new();
        if !read_scope(&svals, &holder.scope, &mut xs)? || xs.len() != 1 {
            return decline("the keys' value not found");
        }
        xs[0]
    };
    if !st_all_bare(&[keys_sexp])? {
        return decline("keys with attributes");
    }
    let keys = match expr::vals_of(keys_sexp, false)? {
        Some(v @ Vals::Int(_)) | Some(v @ Vals::Str(_)) => expr::owned(v),
        _ => return decline("keys that are not integers or strings"),
    };
    // SAFETY: reading a static of R's.
    let na_str = unsafe { rapi::R_NaString } as usize;
    let n_keys = keys.len();
    if n_keys == 0 {
        return decline("no keys (R's error)");
    }
    // each key as a CHARSXP (`as.character(k)`), held in a list
    let mut key_chr = List::new(1)?;
    {
        // `as.character()` of each integer key, made before entering R
        let digits: Vec<std::ffi::CString> = match &keys {
            Vals::Int(x) => x
                .iter()
                .map(|v| std::ffi::CString::new(v.to_string()).unwrap_or_default())
                .collect(),
            _ => Vec::new(),
        };
        let strs: Vec<usize> = match &keys {
            Vals::Str(x) => x.to_vec(),
            _ => Vec::new(),
        };
        let ints: Vec<i32> = match &keys {
            Vals::Int(x) => x.to_vec(),
            _ => Vec::new(),
        };
        let (dp, sp, ip) = (digits.as_ptr(), strs.as_ptr(), ints.as_ptr());
        let is_str = !strs.is_empty();
        // SAFETY: main thread; the new string vector is protected while filled
        // and stored at once into `key_chr`; `dp`/`sp`/`ip` point at `n_keys`
        // elements of vectors alive across the call; mkChar of ASCII digits.
        let v = unsafe {
            rapi::protect_value(rapi::R_NilValue, move || {
                let out = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, n_keys as isize));
                for i in 0..n_keys {
                    let c = if is_str {
                        *sp.add(i) as SEXP
                    } else if *ip.add(i) != NA_INT {
                        rapi::Rf_mkChar((*dp.add(i)).as_ptr())
                    } else {
                        rapi::R_NaString
                    };
                    rapi::SET_STRING_ELT(out, i as isize, c);
                }
                rapi::Rf_unprotect(1);
                out
            })
        }?;
        key_chr.set_value(0, Sexp(v))?;
    }
    let kc: Vec<SEXP> = store::chars_of(elt(key_chr.inner(), 0))?.to_vec();
    if kc.iter().any(|&c| c as usize == na_str) {
        return decline("an NA key");
    }
    let mut gl: Option<H> = None;
    for gp in plan.groups.iter().filter(|g| g.part != 4) {
        let glv = gl.as_ref().map_or(gl0, |h| h.get());
        let target = *gp.targets.first().ok_or_else(|| bad("gby target"))?;
        let gnames = names_of(glv)?;
        let current = find(gnames, target).map(|j| elt(glv, j));
        // the current value: its values and names
        let mut cur_vals: Option<Vals<'static>> = None;
        let mut cur_names: Option<Vec<SEXP>> = None;
        if let Some(c) = current {
            if c != rapi_nil() {
                if !bare_except_names(c)? {
                    return decline("a target with attributes");
                }
                let Some(v) = expr::vals_of(c, false)? else {
                    return decline("a target of another type");
                };
                // SAFETY: reading an attribute of a protected vector.
                let nm = unsafe { rapi::Rf_getAttrib(c, rapi::R_NamesSymbol) };
                // SAFETY: reading a type tag.
                if unsafe { rapi::TYPEOF(nm) } == STRSXP {
                    cur_names = Some(store::chars_of(nm)?.to_vec());
                } else if v.len() > 1 {
                    return decline("a target of several unnamed values (R's error)");
                }
                cur_vals = Some(expr::owned(v));
            }
        }
        // the inputs that do not depend on the key
        let mut base: Vec<Vals> = Vec::new();
        for &c in &gp.cols {
            match stacked_col(groups, c)? {
                Some(v) => base.push(v),
                None => return decline("a column of another kind"),
            }
        }
        let mut xs = Vec::new();
        if !read_globals_in(glv, &gp.globs, tick, &mut xs)? {
            return decline("a global not found");
        }
        if !read_scope(&svals, &gp.scope, &mut xs)? {
            return decline("a formula-environment value not found");
        }
        // names allowed: the value is one element, stored by `out[[key]] <- val`
        let Some(more) = inputs_named(&xs)? else {
            return decline("a global or scope value of an unsupported type");
        };
        base.extend(more);
        // SAFETY: the program is kept alive by the plan's descriptor.
        let prog = unsafe { &*gp.prog };
        let same = |a: SEXP, b: SEXP| a == b || bytes(a) == bytes(b);
        let mut out: Option<(Vals<'static>, Vec<SEXP>)> = match (&cur_vals, &cur_names) {
            (Some(v), Some(nm)) => Some((v.clone(), nm.clone())),
            _ => None,
        };
        for (q, &kq) in kc.iter().enumerate() {
            let here: Vals = match (&cur_vals, &cur_names) {
                (Some(v), Some(nm)) => match nm.iter().position(|&c| same(c, kq)) {
                    Some(p) => one_at(v, p),
                    None => Vals::Lgl(Cow::Owned(vec![NA_INT])),
                },
                (Some(v), None) if v.len() == 1 => v.clone(),
                _ => Vals::Lgl(Cow::Owned(vec![NA_INT])),
            };
            let mut ins = base.clone();
            for &m in &gp.mcols {
                ins.push(if bytes(m) == b".key" {
                    one_at(&keys, q)
                } else {
                    here.clone()
                });
            }
            let val = match prog.compute(ins, n, 1)? {
                Ok(mut r) if r.len() == 1 && r[0].len() == 1 => expr::owned(r.remove(0)),
                Ok(_) => return decline("a value of other than one element (R's error)"),
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            };
            out = Some(match out {
                None => (val, vec![kq]),
                Some((v, mut nm)) => {
                    let Some(v) = gby_assign(v, &val, nm.iter().position(|&c| same(c, kq))) else {
                        return decline("values of types `[[<-` cannot join natively");
                    };
                    if v.len() > nm.len() {
                        nm.push(kq);
                    }
                    (v, nm)
                }
            });
        }
        let (vals, nm) = out.ok_or_else(|| bad("gby no keys"))?;
        let k = vals.len();
        let mut hold = List::new(2)?;
        hold.set_value(0, expr::to_r(&vals, k)?)?;
        {
            let (np, nl) = (nm.as_ptr(), nm.len());
            // SAFETY: main thread; the new string vector is protected while
            // filled and stored at once in `hold`; `np` points at `nl` live
            // CHARSXPs (the keys' list or the global's names).
            let names = unsafe {
                rapi::protect_value(rapi::R_NilValue, move || {
                    let out = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, nl as isize));
                    for i in 0..nl {
                        rapi::SET_STRING_ELT(out, i as isize, *np.add(i));
                    }
                    rapi::Rf_unprotect(1);
                    out
                })
            }?;
            hold.set_value(1, Sexp(names))?;
        }
        let (v, names) = (elt(hold.inner(), 0), elt(hold.inner(), 1));
        // SAFETY: main thread; both are protected by `hold`; setting the names
        // attribute of a fresh vector of the same length.
        unsafe {
            rapi::protect(move || {
                rapi::Rf_setAttrib(v, rapi::R_NamesSymbol, names);
            })
        }?;
        gl = Some(set_named(glv, target, v)?);
    }
    match gl {
        Some(g) => Ok(Some(replace_elt(st, li, g.get())?)),
        None => Ok(Some(keep(st)?)),
    }
}

/// `out[[i]] <- val` (`i` `None`: appended) on a vector of one type: both
/// promoted to the higher of logical < integer < double; strings only with
/// strings. `None` where that is not how `[[<-` would combine them natively.
fn gby_assign(out: Vals<'static>, val: &Vals, i: Option<usize>) -> Option<Vals<'static>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    // SAFETY: reading a static of R's.
    let na = unsafe { rapi::R_NaReal };
    let rank = |v: &Vals| match v {
        Vals::Lgl(_) => 0,
        Vals::Int(_) => 1,
        Vals::Dbl(_) => 2,
        Vals::Str(_) => 3,
    };
    let (ro, rv) = (rank(&out), rank(val));
    if (ro == 3) != (rv == 3) {
        return None;
    }
    let to_dbl = |v: &[i32]| -> Vec<f64> {
        v.iter()
            .map(|&x| if x == NA_INT { na } else { f64::from(x) })
            .collect()
    };
    let r = ro.max(rv);
    let mut o: Vals<'static> = match (&out, r) {
        (Vals::Lgl(x), 1) => Vals::Int(Cow::Owned(x.to_vec())),
        (Vals::Lgl(x) | Vals::Int(x), 2) => Vals::Dbl(Cow::Owned(to_dbl(x))),
        _ => out,
    };
    let v: Vals = match (val, r) {
        (Vals::Lgl(x), 1) => Vals::Int(Cow::Owned(x.to_vec())),
        (Vals::Lgl(x) | Vals::Int(x), 2) => Vals::Dbl(Cow::Owned(to_dbl(x))),
        _ => val.clone(),
    };
    match (&mut o, &v) {
        (Vals::Lgl(a), Vals::Lgl(b)) | (Vals::Int(a), Vals::Int(b)) => match i {
            Some(i) => a.to_mut()[i] = b[0],
            None => a.to_mut().push(b[0]),
        },
        (Vals::Dbl(a), Vals::Dbl(b)) => match i {
            Some(i) => a.to_mut()[i] = b[0],
            None => a.to_mut().push(b[0]),
        },
        (Vals::Str(a), Vals::Str(b)) => match i {
            Some(i) => a.to_mut()[i] = b[0],
            None => a.to_mut().push(b[0]),
        },
        _ => return None,
    }
    Some(o)
}

/// [`read_globals`] from a globals list itself (`.tick`: `tick`, `None` when
/// the state has none).
fn read_globals_in(
    gl: SEXP,
    globs: &[SEXP],
    tick: Option<SEXP>,
    ins: &mut Vec<SEXP>,
) -> savvy::Result<bool> {
    if globs.is_empty() {
        return Ok(true);
    }
    let names = names_of(gl)?;
    for &g in globs {
        if bytes(g) == b".tick" {
            let Some(t) = tick else {
                return Ok(false);
            };
            ins.push(t);
            continue;
        }
        let Some(j) = find(names, g) else {
            return Ok(false);
        };
        ins.push(elt(gl, j));
    }
    Ok(true)
}

/// `abm_rules(.by = )` natively ([run_rules_by()]): the groups stacked, each rule
/// evaluated once per value of the key in `group_by()`'s order (`NA` too, its
/// rows then keeping their old value), the later rules reading what the earlier
/// wrote, then each value written back to every group.
pub(super) fn exec_by(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use tidyabm_core::expr as ce;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let by = plan.by.ok_or_else(|| bad("no key"))?;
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
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    // narrow to the contiguous span of groups that hold the `.by` column when no rule
    // writes `.by` or draws (groups lacking `.by` are all-NA and untouched by commit)
    let has_draws = (0..gp.targets.len()).any(|k| prog.draws_rule(k));
    let g_span = if ng > 1 && !has_draws && !gp.targets.contains(&by) {
        let mut first = ng;
        let mut last = 0;
        for g in 0..ng {
            if find(names_of(elt(groups, g))?, by).is_some() {
                first = first.min(g);
                last = g + 1;
            }
        }
        if first < last {
            first..last
        } else {
            return Ok(Some(keep(st)?));
        }
    } else {
        0..ng
    };
    let n: usize = sizes[g_span.clone()].iter().sum();
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
    for &c in &gp.cols {
        match stacked_pad_of(groups, c, &sizes, g_span.clone())? {
            Some(v) => ins.push(v),
            None => return decline("a column of another kind"),
        }
    }
    let n_cols = ins.len();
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
    ins.extend(more);
    let Some(key0) = stacked_pad_of(groups, by, &sizes, g_span.clone())? else {
        return decline("a key of another kind");
    };
    let taking: Vec<bool> = match &key0 {
        Vals::Int(v) | Vals::Lgl(v) => v
            .iter()
            .map(|&x| x != tidyabm_core::sample::NA_INT)
            .collect(),
        Vals::Dbl(v) => v.iter().map(|x| !x.is_nan()).collect(),
        Vals::Str(_) => return decline("a string key"),
    };
    let all_taking = taking.iter().all(|&t| t);
    let mut values: Vec<Vals> = Vec::with_capacity(gp.targets.len());
    let per_row_flags: Vec<bool> = (0..ins.len()).map(|j| j < n_cols).collect();
    for (k, &t) in gp.targets.iter().enumerate() {
        // what the rules before this one wrote to a column (their keys and old values)
        let written = |c: SEXP| gp.targets[..k].iter().rposition(|&w| w == c);
        let key = written(by).map_or(&key0, |i| &values[i]);
        let mut fast_val: Option<Vals<'static>> = None;
        if !prog.draws_rule(k) {
            if let Some(gs) = tidyabm_core::segment::groups_of(key) {
                match prog.compute_groups_unpermuted(k, &ins, &per_row_flags, &gs, n)? {
                    Some(Ok(v)) => fast_val = Some(v),
                    Some(Err(d)) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                    None => {}
                }
            }
        } else if all_taking
            && ins[n_cols..].iter().all(|v| v.len() == 1)
            && prog.whole_draws(k, &|j| j >= n_cols)
        {
            // the same distribution without the groups, a draw per row
            match prog.compute_one(k, &ins, n)? {
                Ok(v) => fast_val = Some(expr::owned(v)),
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            }
        }
        let value = match fast_val {
            Some(v) => v,
            None => {
                let Some((order, runs)) = ce::group_csr(key) else {
                    return decline("a key of another kind");
                };
                let Some(v) = eval_per_group(prog, k, &ins, |j| j < n_cols, &order, &runs, n)?
                else {
                    return Ok(None);
                };
                v
            }
        };
        let value = if all_taking {
            value
        } else {
            let old_w = written(t).map(|i| values[i].clone());
            let old = match old_w {
                Some(v) => Some(v),
                None => {
                    let present = g_span
                        .clone()
                        .filter(|&g| find(names_of(elt(groups, g)).unwrap_or(&[]), t).is_some())
                        .count();
                    if present == 0 {
                        None
                    } else {
                        match stacked_pad_of(groups, t, &sizes, g_span.clone())? {
                            Some(v) => Some(v),
                            None => return decline("an old target of another kind"),
                        }
                    }
                }
            };
            match expr::with_host(|h| ce::keep_old(value, old.as_ref(), &taking, h)) {
                Ok(v) => expr::owned(v),
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            }
        };
        if let Some(w) = prog.write_of(k) {
            if w >= ins.len() {
                return Err(bad("write target out of range"));
            }
            ins[w] = value.clone();
        }
        values.push(value);
    }
    // commit: rule by rule, group by group (a group's rows are a run of the stack)
    let mut cur: Option<H> = None;
    for (k, &t) in gp.targets.iter().enumerate() {
        let mut start = 0;
        for (g, &sz) in sizes.iter().enumerate() {
            let in_span = g_span.contains(&g);
            let rows_start = start;
            if in_span {
                start += sz;
            }
            if sz == 0 {
                continue;
            }
            let gs = cur.as_ref().map_or(groups, |h| h.get());
            let base = elt(gs, g);
            let tp_opt = in_span.then(|| &taking[rows_start..rows_start + sz]);
            let any_take = tp_opt.is_some_and(|tp| tp.iter().any(|&b| b));
            if !any_take && find(names_of(base)?, t).is_some() {
                continue;
            }
            let existing = find(names_of(base)?, t).map(|j| elt(base, j));
            // In-place direct slice commit when all rows of `g` are taken and the
            // target column is already private (avoids `rows_g` + `take` + R alloc, e.g. Gross).
            if tp_opt.is_some_and(|tp| tp.iter().all(|&b| b)) {
                let slice_v = if values[k].len() == 1 {
                    ce::lend(&values[k], None)
                } else {
                    ce::lend(&values[k], Some(rows_start..rows_start + sz))
                };
                if let Some(c) = existing {
                    if can_write_in_place(c, &slice_v, None, None, sz)? {
                        write_col_in_place(c, &slice_v, None, None, sz)?;
                        continue;
                    }
                }
                let mut hold = List::new(1)?;
                let col = expr::to_r(&slice_v, sz)?;
                hold.set_value(0, col)?;
                let col_s = elt(hold.inner(), 0);
                let g2 = set_named(base, t, col_s)?;
                private_insert_atomic(col_s);
                private_insert_list(g2.get());
                let gs2 = replace_elt(gs, g, g2.get())?;
                private_insert_list(gs2.get());
                cur = Some(gs2);
                continue;
            }
            // the new column is held here from the moment it exists (`to_r()`
            // returns it unprotected; anything allocating after it could free it)
            let mut hold = List::new(1)?;
            let col = if !any_take {
                // new target column on an untouched group: typed all-NA vector of length `sz`
                let na_v = match &values[k] {
                    Vals::Lgl(_) => Vals::Lgl(std::borrow::Cow::Owned(vec![
                        tidyabm_core::sample::NA_INT;
                        sz
                    ])),
                    Vals::Int(_) => Vals::Int(std::borrow::Cow::Owned(vec![
                        tidyabm_core::sample::NA_INT;
                        sz
                    ])),
                    Vals::Dbl(_) => {
                        // SAFETY: reading a static of R's (R_NaReal).
                        let na = unsafe { rapi::R_NaReal };
                        Vals::Dbl(std::borrow::Cow::Owned(vec![na; sz]))
                    }
                    Vals::Str(_) => {
                        // SAFETY: reading a static of R's (R_NaString).
                        let na = unsafe { rapi::R_NaString as usize };
                        Vals::Str(std::borrow::Cow::Owned(vec![na; sz]))
                    }
                };
                expr::to_r(&na_v, sz)?
            } else {
                let v = if values[k].len() == 1 {
                    ce::lend(&values[k], None)
                } else {
                    ce::lend(&values[k], Some(rows_start..rows_start + sz))
                };
                let tp = tp_opt.expect("any_take implies in_span");
                let old = match existing {
                    Some(c) => {
                        if !st_all_bare(&[c])? {
                            return decline("a target column with attributes");
                        }
                        match expr::vals_of(c, false)? {
                            Some(v) => Some(v),
                            None => return decline("a target column of another type"),
                        }
                    }
                    None => None,
                };
                match expr::assign_rows(old, &v, tp)? {
                    Ok(c) => expr::to_r(&c, sz)?,
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                }
            };
            hold.set_value(0, col)?;
            let col_s = elt(hold.inner(), 0);
            let g2 = set_named(base, t, col_s)?;
            private_insert_atomic(col_s);
            private_insert_list(g2.get());
            let gs2 = replace_elt(gs, g, g2.get())?;
            private_insert_list(gs2.get());
            cur = Some(gs2);
        }
    }
    match cur {
        Some(gs) => Ok(Some(replace_elt(st, gi, gs.get())?)),
        None => Ok(Some(keep(st)?)),
    }
}
