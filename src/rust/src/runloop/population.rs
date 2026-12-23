use super::*;

/// `abm_death(when =)` natively ([run_death()]): the condition over each group it
/// applies to (with the standing match's columns where read), the rows where it
/// holds removed, pruning dead endpoints from `state$edges` and `state$relations`.
pub(super) fn exec_death(
    plan: &Plan,
    st: SEXP,
    cur_match: Option<&NativeMatch>,
) -> savvy::Result<Option<H>> {
    let (prune, wired) = plan.death.unwrap_or((true, None));
    let mv_opt: Option<MatchView<'_>> = if plan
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
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let gnames = names_of(groups)?;
    // the groups change once no step below can decline
    let mut dying: Vec<(usize, &[i32], Vec<bool>)> = Vec::new();
    for gp in &plan.groups {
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
        let dead = if gp.when_partner {
            let Some((d, hits)) =
                partner_active_mask(g, n, mv_opt.as_ref(), cur_match.is_some(), false)?
            else {
                return decline("ids that are not integers");
            };
            if hits == 0 {
                continue;
            }
            d
        } else {
            let Some(ins) =
                entry_inputs_mv(st, groups, g, gp, &svals, None, mv_opt.as_ref(), None)?
            else {
                return decline("death inputs that cannot be built natively");
            };
            // SAFETY: the program is kept alive by the plan's descriptor.
            let prog = unsafe { &*gp.prog };
            let res = match prog.compute(ins, n, n)? {
                Ok(r) => r,
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            };
            let Some(dead) = condition(&res[0], n) else {
                return decline("a condition that is not logical");
            };
            if !dead.iter().any(|&d| d) {
                continue;
            }
            dead
        };
        if wired.is_some_and(|w| w == gp.name || bytes(w) == bytes(gp.name)) {
            return decline("cannot kill wired patches (R's error)");
        }
        let Some(ii) = find_str(g, b".id")? else {
            return decline("a group without ids");
        };
        let Some(ids) = store::numbers_of::<i32>(elt(g, ii), INTSXP)? else {
            return decline("ids that are not integers");
        };
        if !bare_columns(g, n, true)? {
            return decline("a column that cannot be sliced natively");
        }
        dying.push((k, ids, dead));
    }
    let mut cur_st: Option<H> = None;
    // who died, asked only when edges may touch them
    let dead_idx = std::cell::OnceCell::new();
    let prune_edges = |e: SEXP, fv: &[i32], tv: &[i32]| -> savvy::Result<Option<Option<H>>> {
        let dead = dead_idx.get_or_init(|| {
            let ids = dying.iter().flat_map(|(_, ids, dead)| ids.iter().zip(dead));
            IdIndex::new(
                &ids.filter(|(_, &d)| d)
                    .map(|(&id, _)| id)
                    .collect::<Vec<_>>(),
            )
        });
        let keep: Vec<bool> = fv
            .iter()
            .zip(tv)
            .map(|(f, t)| dead.get(*f).is_none() && dead.get(*t).is_none())
            .collect();
        if keep.iter().all(|&k| k) {
            return Ok(Some(None));
        }
        match slice_tibble(e, &keep)? {
            Some(h) => Ok(Some(Some(h))),
            None => Ok(None),
        }
    };
    // edges: `edge_max` kept as R keeps it; the dead's edges dropped
    let mut pruned: Option<H> = None;
    if !dying.is_empty() && prune {
        if let Some(ei) = find_str(st, b"edges")? {
            let e = elt(st, ei);
            if let Some((fv, tv)) = read_edge_from_to(e)? {
                if !fv.is_empty() {
                    let reuse = match find_str(st, b"edge_max")? {
                        Some(mi) => {
                            let em = elt(st, mi);
                            find_str(em, b"edges")?.map(|j| elt(em, j)) == Some(e)
                        }
                        None => false,
                    };
                    let mx = if reuse {
                        let em = elt(
                            st,
                            find_str(st, b"edge_max")?.ok_or_else(|| bad("edge_max"))?,
                        );
                        // a max taken over these very edges: `NA` when one of them is
                        // (R's `max()`), and then R's `if()` errors
                        match find_str(em, b"max")?.map(|j| elt(em, j)) {
                            Some(v) => match store::numbers_of::<i32>(v, INTSXP)? {
                                Some(x) if x.len() == 1 && x[0] == tidyabm_core::sample::NA_INT => {
                                    return decline("edges with NA");
                                }
                                Some(x) if x.len() == 1 => x[0],
                                _ => return decline("an edge_max of another kind"),
                            },
                            None => return decline("an edge_max without max"),
                        }
                    } else {
                        if fv.contains(&tidyabm_core::sample::NA_INT)
                            || tv.contains(&tidyabm_core::sample::NA_INT)
                        {
                            return decline("edges with NA");
                        }
                        let mx = fv
                            .iter()
                            .chain(tv.iter())
                            .copied()
                            .max()
                            .unwrap_or(i32::MIN);
                        // state$edge_max <- list(edges = <edges>, max = <max>)
                        // SAFETY: main thread; `e` is protected by the state; the
                        // list, its names and the scalar are protected while built.
                        let em = unsafe {
                            build(move || {
                                let l = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, 2));
                                rapi::SET_VECTOR_ELT(l, 0, e);
                                rapi::SET_VECTOR_ELT(l, 1, rapi::Rf_ScalarInteger(mx));
                                let nm = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 2));
                                rapi::SET_STRING_ELT(nm, 0, rapi::Rf_mkChar(c"edges".as_ptr()));
                                rapi::SET_STRING_ELT(nm, 1, rapi::Rf_mkChar(c"max".as_ptr()));
                                rapi::Rf_setAttrib(l, rapi::R_NamesSymbol, nm);
                                rapi::Rf_unprotect(2);
                                l
                            })
                        }?;
                        // SAFETY: as above.
                        let key = unsafe { build(|| rapi::Rf_mkChar(c"edge_max".as_ptr())) }?;
                        cur_st = Some(set_named(st, key.get(), em.get())?);
                        mx
                    };
                    // (a pass over all the ids tells most often that no edge is touched)
                    let touches = dying.iter().any(|(_, ids, dead)| {
                        ids.iter().fold(i32::MAX, |a, &id| a.min(id)) <= mx
                            && ids.iter().zip(dead).any(|(&id, &d)| d && id <= mx)
                    });
                    if touches {
                        match prune_edges(e, fv, tv)? {
                            Some(h) => pruned = h,
                            None => return decline("edges that cannot be sliced natively"),
                        }
                    }
                }
            } else if find_str(e, b"from")?.is_some_and(|j| len(elt(e, j)) > 0) {
                return decline("edges that are not integers");
            }
        }
    }
    // relations: drop every row touching a removed agent (`prune_relations()`)
    let mut pruned_rels: Option<H> = None;
    if !dying.is_empty() {
        if let Some(ri) = find_str(st, b"relations")? {
            let rels = elt(st, ri);
            if rels != rapi_nil() && len(rels) > 0 {
                let mut cur_rels: Option<H> = None;
                for k in 0..len(rels) {
                    let r = elt(rels, k);
                    let Some(ei) = find_str(r, b"edges")? else {
                        return decline("a relation without edges");
                    };
                    let e = elt(r, ei);
                    let Some((fv, tv)) = read_edge_from_to(e)? else {
                        return decline("relation edges without integer from/to");
                    };
                    if fv.is_empty() {
                        continue;
                    }
                    let Some(sliced_opt) = prune_edges(e, fv, tv)? else {
                        return decline("relation edges that cannot be sliced natively");
                    };
                    if let Some(sliced) = sliced_opt {
                        let r2 = replace_elt(r, ei, sliced.get())?;
                        let base_r = cur_rels.as_ref().map_or(rels, |h| h.get());
                        cur_rels = Some(replace_elt(base_r, k, r2.get())?);
                    }
                }
                pruned_rels = cur_rels;
            }
        }
    }
    // commit
    let base_st = cur_st.as_ref().map_or(st, |h| h.get());
    let mut gs: Option<H> = None;
    for (k, _, dead) in &dying {
        let cur = gs.as_ref().map_or(groups, |x| x.get());
        let h = drop_rows(elt(groups, *k), dead, true)?;
        register_group_frame(h.get());
        let gs2 = replace_elt(cur, *k, h.get())?;
        private_insert_list(gs2.get());
        gs = Some(gs2);
    }
    let mut out = match &gs {
        Some(g) => {
            let s2 = replace_elt(base_st, gi, g.get())?;
            private_insert_list(s2.get());
            s2
        }
        None => keep(base_st)?,
    };
    if let Some(pe) = &pruned {
        let ei = find_str(out.get(), b"edges")?.ok_or_else(|| bad("edges"))?;
        out = replace_elt(out.get(), ei, pe.get())?;
    }
    if let Some(pr) = &pruned_rels {
        let ri = find_str(out.get(), b"relations")?.ok_or_else(|| bad("relations"))?;
        out = replace_elt(out.get(), ri, pr.get())?;
    }
    // `state$relations <- prune_relations(NULL, ...)`: a NULL element is dropped
    if let Some(ri) = find_str(out.get(), b"relations")? {
        if elt(out.get(), ri) == rapi_nil() {
            out = without(out.get(), b"relations")?;
        }
    }
    Ok(Some(out))
}

/// The rows [`add_rows`] appends to group number `k`, and what they change.
struct Births<'a> {
    k: usize,
    cn: Vec<SEXP>,
    /// the group's columns; an owned one (widened by a cost) replaces the column
    gcols: Vec<Vals<'a>>,
    /// each newborn's parent row, and its values where they are not the parent's
    kid_rows: Vec<usize>,
    kcols: Vec<Option<Vals<'static>>>,
    /// `(column, the parents' new values)`, of the column's type, and the parents' rows
    costs: Vec<(usize, Vals<'static>)>,
    prows: Vec<u32>,
}

impl Births<'_> {
    /// Are the newborns' own values of their columns' types?
    fn fits(&self) -> bool {
        self.gcols
            .iter()
            .zip(&self.kcols)
            .all(|(a, b)| b.as_ref().map_or(true, |b| rank(a) == rank(b)))
    }
}

/// Group frame `x` with the rows of `b` (which [`Births::fits`]) appended: `x` itself when
/// it is private, else a new tibble. Its private columns with room for them get the rows
/// in place, the others are new ones, with room for more.
fn add_rows(x: SEXP, b: &Births<'_>) -> savvy::Result<H> {
    let (n, ncol, total) = (b.gcols[0].len(), b.cn.len(), b.kid_rows.len());
    let all_n = n + total;
    // the result has a tibble's names, row names and class, and no other attribute
    // SAFETY: counts the attributes of a protected list.
    let own = private_contains(x) && unsafe { rapi::tidyabm_attr_count(x) } == 3 && is_tibble(x)?;
    let data = |v: &Vals<'_>| -> *const std::ffi::c_void {
        match v {
            Vals::Lgl(x) | Vals::Int(x) => x.as_ptr().cast(),
            Vals::Dbl(x) => x.as_ptr().cast(),
            Vals::Str(x) => x.as_ptr().cast(),
        }
    };
    let mut cols = rows_cols(x, own, all_n)?;
    for (c, v) in cols.iter_mut().zip(&b.gcols) {
        let ty = [rapi::LGLSXP, INTSXP, rapi::REALSXP, STRSXP][rank(v) as usize];
        if ty != c.ty {
            (c.ty, c.src, c.in_place) = (ty, data(v), false);
        }
    }
    let kids: Vec<_> = b
        .kcols
        .iter()
        .map(|k| k.as_ref().map_or(std::ptr::null(), data))
        .collect();
    let out = if own {
        keep(x)?
    } else {
        tbl_frame(x, &b.cn, n)?
    };
    let (y, cp, kp, rp) = (out.get(), cols.as_ptr(), kids.as_ptr(), b.kid_rows.as_ptr());
    let rn_sym = cached_sym(|s| s.row_names_sym.get(), c"row.names")?;
    let rns = rn_sym.get();
    /// `n` elements of `src` into `dst` (maybe `src` itself), then `total` newborns':
    /// `kids`, or those of the `rows` in `src` when it is null.
    unsafe fn append<T: Copy>(
        src: *const T,
        dst: *mut T,
        n: usize,
        kids: *const T,
        rows: *const usize,
        total: usize,
    ) {
        if src != dst.cast_const() {
            std::ptr::copy_nonoverlapping(src, dst, n);
        }
        if !kids.is_null() {
            return std::ptr::copy_nonoverlapping(kids, dst.add(n), total);
        }
        for q in 0..total {
            *dst.add(n + q) = *src.add(*rows.add(q));
        }
    }
    // SAFETY: main thread; `y` is kept; `cp`, `kp` point at `ncol` columns and overrides,
    // `rp` at `total` rows below `n`, all alive for the call, with the types and lengths
    // checked. A new column is protected while it is filled, from a column `y` still
    // holds. One changed in place is private and has room for `all_n` elements.
    unsafe {
        rapi::protect(move || {
            for j in 0..ncol {
                let (c, kids) = (*cp.add(j), *kp.add(j));
                let v = if c.in_place {
                    rapi::tidyabm_set_length(c.col, all_n as isize);
                    c.col
                } else {
                    rapi::tidyabm_alloc_room(c.ty, all_n as isize, (all_n + all_n / 4 + 8) as isize)
                };
                rapi::Rf_protect(v);
                let dst = rapi::DATAPTR_OR_NULL(v).cast_mut();
                match c.ty {
                    rapi::REALSXP => {
                        append::<f64>(c.src.cast(), dst.cast(), n, kids.cast(), rp, total);
                    }
                    STRSXP => {
                        let (src, kids) = (c.src.cast::<SEXP>(), kids.cast::<SEXP>());
                        if !c.in_place {
                            for i in 0..n {
                                rapi::SET_STRING_ELT(v, i as isize, *src.add(i));
                            }
                        }
                        for q in 0..total {
                            let s = if kids.is_null() {
                                *src.add(*rp.add(q))
                            } else {
                                *kids.add(q)
                            };
                            rapi::SET_STRING_ELT(v, (n + q) as isize, s);
                        }
                    }
                    _ => append::<i32>(c.src.cast(), dst.cast(), n, kids.cast(), rp, total),
                }
                if !c.in_place {
                    rapi::SET_VECTOR_ELT(y, j as isize, v);
                }
                rapi::Rf_unprotect(1);
            }
            set_compact_row_names(y, rns, all_n);
        })
    }?;
    if own {
        register_rows(y, &cols);
    }
    for (j, v) in &b.costs {
        write_rows_in_place(elt(y, *j), &b.prows, v, None, None)?;
    }
    Ok(out)
}

type BirthGroupCols<'a> = (Vec<SEXP>, Vec<Vals<'a>>, usize);

fn read_next_id(st: SEXP) -> savvy::Result<Option<i32>> {
    use tidyabm_core::sample::NA_INT;
    let Some(ni) = find_str(st, b"next_id")? else {
        return decline("no next_id");
    };
    match store::numbers_of::<i32>(elt(st, ni), INTSXP)? {
        Some(v) if v.len() == 1 && v[0] != NA_INT => Ok(Some(v[0])),
        _ => decline("a next_id that is not one integer"),
    }
}

fn read_existing_ids(groups: SEXP, need: bool) -> savvy::Result<Option<Vec<i32>>> {
    if !need {
        return Ok(Some(Vec::new()));
    }
    let sizes = group_sizes(groups);
    match stacked_col_named(groups, b".id", &sizes)? {
        Some(Vals::Int(v)) => Ok(Some(v.to_vec())),
        _ => decline("ids that are not integers"),
    }
}

fn load_birth_group_cols<'a>(g: SEXP, n: usize) -> savvy::Result<Option<BirthGroupCols<'a>>> {
    let cn: Vec<SEXP> = names_of(g)?.to_vec();
    let cols: Vec<SEXP> = (0..len(g)).map(|j| elt(g, j)).collect();
    if !st_all_bare(&cols)? {
        return decline("a column with attributes");
    }
    let mut gcols: Vec<Vals> = Vec::with_capacity(cols.len());
    for &c in &cols {
        match expr::vals_of(c, false)? {
            Some(v) if v.len() == n => gcols.push(v),
            _ => return decline("a column that is not a bare atomic vector"),
        }
    }
    let idj = cn
        .iter()
        .position(|&c| bytes(c) == b".id")
        .ok_or_else(|| bad("no .id"))?;
    if !matches!(gcols[idj], Vals::Int(_)) {
        return decline("ids that are not integers");
    }
    Ok(Some((cn, gcols, idj)))
}

fn commit_birth_state(
    st: SEXP,
    gi: usize,
    groups: SEXP,
    births: &[Births<'_>],
    next_id: i32,
    new_edges: Option<H>,
) -> savvy::Result<H> {
    let mut gs: Option<H> = None;
    for b in births {
        let h = add_rows(elt(groups, b.k), b)?;
        register_group_frame(h.get());
        let cur = gs.as_ref().map_or(groups, |x| x.get());
        let gs2 = replace_elt(cur, b.k, h.get())?;
        private_insert_list(gs2.get());
        gs = Some(gs2);
    }
    let gsv = gs.ok_or_else(|| bad("births without groups"))?;
    let s1 = replace_elt(st, gi, gsv.get())?;
    private_insert_list(s1.get());
    // SAFETY: main thread; the scalar is kept before anything else allocates.
    let nid = unsafe { build(move || rapi::Rf_ScalarInteger(next_id)) }?;
    private_insert_atomic(nid.get());
    let s1g = s1.get();
    let ni2 = find_str(s1g, b"next_id")?.ok_or_else(|| bad("next_id"))?;
    let s2 = replace_elt(s1g, ni2, nid.get())?;
    private_insert_list(s2.get());
    match new_edges {
        None => Ok(s2),
        Some(e) => {
            let ei = find_str(s2.get(), b"edges")?.ok_or_else(|| bad("edges"))?;
            replace_elt(s2.get(), ei, e.get())
        }
    }
}

/// `abm_birth(when =)` natively ([birth_by_condition()], no `attach_via`): per
/// group the parents (`when`), their offspring counts (`times`, through R's own
/// `as.integer(round())`), the parents' `cost` and the offspring's `inherit`,
/// each evaluated in R's order over the rows R evaluates it over; offspring
/// appended with new ids from `state$next_id`.
pub(super) fn exec_birth(
    plan: &Plan,
    st: SEXP,
    cur_match: Option<&NativeMatch>,
) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let round_prog = plan.birth.ok_or_else(|| bad("no birth"))?;
    if let Some(c) = plan.count {
        return exec_birth_count(plan, st, c);
    }
    let mv_opt: Option<MatchView<'_>> = if plan
        .groups
        .iter()
        .any(|g| g.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_")))
    {
        match read_match_view(st, cur_match)? {
            Some(Some(mv)) => Some(mv),
            _ => None,
        }
    } else {
        None
    };
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let gnames = names_of(groups)?;
    let Some(mut next_id) = read_next_id(st)? else {
        return Ok(None);
    };
    let start_id = next_id;
    // each newborn's id and its parent's, in the order R makes them
    let mut born: Vec<(i32, i32)> = Vec::new();
    // the agents before the births, stacked (`attach_newborns()`'s `existing`)
    let Some(existing) = read_existing_ids(groups, plan.attach.is_some())? else {
        return Ok(None);
    };
    // the groups change once no step below can decline
    let mut births: Vec<Births<'_>> = Vec::new();
    let mut k0 = 0;
    while k0 < plan.groups.len() {
        // this group's programs: when, then times / cost / inherit
        let name = plan.groups[k0].name;
        let mut k1 = k0;
        while k1 < plan.groups.len() && plan.groups[k1].name == name {
            k1 += 1;
        }
        let entries = &plan.groups[k0..k1];
        k0 = k1;
        let part = |p: u8| entries.iter().find(|e| e.part == p);
        let Some(k) = find(gnames, name) else {
            return decline("a group not found");
        };
        let g = elt(groups, k);
        let Some(n) = rows(g) else {
            return decline("a group without columns");
        };
        if n == 0 {
            continue;
        }
        if let Some(ru) = part(6) {
            use tidyabm_core::sample::RDraws;
            if !ru.globs.is_empty() || !ru.scope.is_empty() {
                let mut xs = Vec::with_capacity(ru.globs.len() + ru.scope.len());
                if !read_globals(st, &ru.globs, &mut xs)? {
                    return decline("a birth global not found");
                }
                if !read_scope(&svals, &ru.scope, &mut xs)? {
                    return decline("a birth scope value not found");
                }
                if !st_all_bare(&xs)? {
                    return decline("a birth threshold that is not bare");
                }
                for &v in &xs {
                    // SAFETY: reading type tag of protected R object.
                    let t = unsafe { rapi::TYPEOF(v) };
                    let vn = len(v);
                    if !matches!(t, rapi::LGLSXP | INTSXP | rapi::REALSXP) || (vn != 1 && vn != n) {
                        return decline("a birth threshold of another type or length");
                    }
                }
            }
            crate::rng::with_rng(|r| {
                // fast generator: the unused draws are not made (an empty bit fill says which)
                if !r.fill_bits(&mut []) {
                    for _ in 0..n {
                        let _ = r.unif();
                    }
                }
                Ok(())
            })?;
            continue;
        }
        let eval = |gp: &GroupPlan,
                    rows: Option<&[usize]>,
                    m: usize|
         -> savvy::Result<Option<Vec<Vals<'static>>>> {
            if gp.prog.is_null() {
                // a part that does not fit this group, reached: R's error
                expr::note_decline(&Decline("a birth formula that does not fit the group"));
                return Ok(None);
            }
            let Some(ins) =
                entry_inputs_mv(st, groups, g, gp, &svals, rows, mv_opt.as_ref(), None)?
            else {
                return Ok(None);
            };
            // SAFETY: the program is kept alive by the plan's descriptor.
            let prog = unsafe { &*gp.prog };
            match prog.compute(ins, m, m)? {
                Ok(r) => Ok(Some(
                    r.into_iter().map(|v| expr::owned(recycle(v, m))).collect(),
                )),
                Err(d) => {
                    expr::note_decline(&d);
                    Ok(None)
                }
            }
        };
        let w = part(0).ok_or_else(|| bad("birth without when"))?;
        let Some(wv) = eval(w, None, n)? else {
            return Ok(None);
        };
        let Some(parents) = condition(&wv[0], n) else {
            return decline("a condition that is not logical");
        };
        let prows = true_rows(&parents);
        if prows.is_empty() {
            continue;
        }
        if plan
            .birth_wired
            .is_some_and(|w| w == name || bytes(w) == bytes(name))
        {
            return decline("cannot clone wired patches (R's error)");
        }
        let m = prows.len();
        let reps: Vec<usize> = match part(1) {
            None => vec![1; m],
            Some(t) => {
                let Some(tv) = eval(t, Some(&prows), m)? else {
                    return Ok(None);
                };
                let v = tv.into_iter().next().ok_or_else(|| bad("times"))?;
                if !matches!(v, Vals::Int(_) | Vals::Dbl(_)) {
                    return decline("times that are not numbers");
                }
                // SAFETY: kept alive by the descriptor.
                let rp = unsafe { &*round_prog };
                let r = match rp.compute(vec![v], m, m)? {
                    Ok(mut r) => r.remove(0),
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                };
                let Vals::Int(r) = recycle(r, m) else {
                    return decline("counts that are not integers");
                };
                r.iter()
                    .map(|&c| if c == NA_INT || c < 0 { 0 } else { c as usize })
                    .collect()
            }
        };
        let total: usize = reps.iter().sum();
        if total == 0 {
            continue;
        }
        let kid_rows: Vec<usize> = prows
            .iter()
            .zip(&reps)
            .flat_map(|(&r, &c)| std::iter::repeat(r).take(c))
            .collect();
        // the group's columns (bare atomic only: R appends them with `c()`)
        let Some((cn, mut gcols, idj)) = load_birth_group_cols(g, n)? else {
            return Ok(None);
        };
        let mut kcols: Vec<Option<Vals<'static>>> = vec![None; gcols.len()];
        let Some(last) = next_id.checked_add(total as i32) else {
            return decline("ids past the integer range");
        };
        kcols[idj] = Some(Vals::Int(Cow::Owned((next_id..last).collect())));
        if plan.attach.is_some() {
            if let Vals::Int(pid) = &gcols[idj] {
                for (q, &r) in kid_rows.iter().enumerate() {
                    born.push((next_id + q as i32, pid[r]));
                }
            }
        }
        next_id = last;
        // cost: over the parents, written to the parents and given to each offspring
        let mut costs: Vec<(usize, Vals<'static>)> = Vec::new();
        if let Some(c) = part(2) {
            let Some(vals) = eval(c, Some(&prows), m)? else {
                return Ok(None);
            };
            let per_kid: Vec<usize> = (0..m)
                .flat_map(|q| std::iter::repeat(q).take(reps[q]))
                .collect();
            for (r, v) in vals.into_iter().enumerate() {
                let Some(j) = find(&cn, c.targets[r]) else {
                    return decline("a cost target that is not a column");
                };
                if rank(&v) < rank(&gcols[j]) || (rank(&v) == 3) != (rank(&gcols[j]) == 3) {
                    return decline("a cost of another type than its column");
                }
                if rank(&v) > rank(&gcols[j]) {
                    match expr::with_host(|h| {
                        tidyabm_core::expr::cast(gcols[j].clone(), rank(&v), h)
                    }) {
                        Ok(x) => gcols[j] = expr::owned(x),
                        Err(d) => {
                            expr::note_decline(&d);
                            return Ok(None);
                        }
                    }
                }
                kcols[j] = Some(tidyabm_core::expr::take(&v, &per_kid));
                // the last cost of a column stands
                costs.retain(|c| c.0 != j);
                costs.push((j, v));
            }
        }
        // inherit: over one row per offspring (the group as it was), to the offspring
        if let Some(ih) = part(3) {
            let Some(vals) = eval(ih, Some(&kid_rows), total)? else {
                return Ok(None);
            };
            for (r, v) in vals.into_iter().enumerate() {
                let Some(j) = find(&cn, ih.targets[r]) else {
                    return decline("an inherit target that is not a column");
                };
                kcols[j] = Some(v);
            }
        }
        let b = Births {
            k,
            cn,
            gcols,
            kid_rows,
            kcols,
            costs,
            prows: prows.iter().map(|&p| p as u32).collect(),
        };
        if !b.fits() {
            return decline("offspring columns of another type");
        }
        births.push(b);
    }
    if next_id == start_id {
        return Ok(Some(keep(st)?));
    }
    // `attach_newborns()`: the new edges, drawn after every group's births
    let new_edges = match plan.attach {
        Some((mode, links)) => match attach_draws(st, mode, links, &born, &existing)? {
            Some(e) => e,
            None => return Ok(None),
        },
        None => None,
    };
    // commit: the groups, then `state$next_id`
    Ok(Some(commit_birth_state(
        st, gi, groups, &births, next_id, new_edges,
    )?))
}

/// `attach_newborns()` natively (no `random_edge`): per newborn, its parent and
/// up to `links - 1` of the parent's neighbours (mode 1), or `links` distinct
/// agents drawn from those there before the births (mode 2); the edges the
/// state then holds (`vec_rbind(edges, edge_tbl(from, to))`), `Ok(Some(None))`
/// when none was added, `Ok(None)` (decline) for edges the step cannot extend.
#[allow(clippy::type_complexity)]
fn attach_draws(
    st: SEXP,
    mode: u8,
    links: usize,
    born: &[(i32, i32)],
    existing: &[i32],
) -> savvy::Result<Option<Option<H>>> {
    use tidyabm_core::sample::NA_INT;
    if born.is_empty() {
        return Ok(Some(None));
    }
    let Some(ei) = find_str(st, b"edges")? else {
        return Ok(None);
    };
    let edges = elt(st, ei);
    // SAFETY: reading a type tag.
    if edges == rapi_nil() || unsafe { rapi::TYPEOF(edges) } != VECSXP || len(edges) != 2 {
        expr::note_decline(&Decline("edges the step cannot extend"));
        return Ok(None);
    }
    let en = names_of(edges)?;
    if bytes(en[0]) != b"from"
        || bytes(en[1]) != b"to"
        || !st_all_bare(&[elt(edges, 0), elt(edges, 1)])?
    {
        expr::note_decline(&Decline("edges the step cannot extend"));
        return Ok(None);
    }
    let (Some(ef), Some(et)) = (
        store::numbers_of::<i32>(elt(edges, 0), INTSXP)?,
        store::numbers_of::<i32>(elt(edges, 1), INTSXP)?,
    ) else {
        expr::note_decline(&Decline("edges that are not integers"));
        return Ok(None);
    };
    let newborn = IdIndex::new(&born.iter().map(|b| b.0).collect::<Vec<_>>());
    // mode 1: each parent's neighbours, `c(to[from == parent], from[to == parent])`
    let mut parents = IdIndex::new(&[]);
    let mut nb_of: Vec<Vec<i32>> = Vec::new();
    if mode == 1 && links > 1 {
        parents = IdIndex::new(&born.iter().map(|b| b.1).collect::<Vec<_>>());
        nb_of.resize(born.len(), Vec::new());
        for (a, b) in [(ef, et), (et, ef)] {
            for (&x, &y) in a.iter().zip(b) {
                if let Some(p) = parents.get(x) {
                    nb_of[p].push(y);
                }
            }
        }
    }
    let mut nf: Vec<i32> = Vec::new();
    let mut nt: Vec<i32> = Vec::new();
    let mut cur_f: Vec<i32> = if mode == 3 { ef.to_vec() } else { Vec::new() };
    let mut cur_t: Vec<i32> = if mode == 3 { et.to_vec() } else { Vec::new() };
    let res = crate::rng::with_rng(|r| -> savvy::Result<()> {
        use tidyabm_core::sample::RDraws;
        let draw = |r: &mut crate::rng::RRng, n: usize, k: usize| -> savvy::Result<Vec<i32>> {
            tidyabm_core::sample::sample_int(r, n, k, false)
                .map_err(|e| bad(&format!("attach: {e}")))
        };
        for &(id, parent) in born {
            let mut targets: Vec<i32> = Vec::new();
            if mode == 1 {
                targets.push(parent);
                let k = links.saturating_sub(1);
                if k > 0 && parent != NA_INT {
                    // unique, without the parent, the newborn and its cohort
                    let mut nb = parents.get(parent).map_or(Vec::new(), |p| nb_of[p].clone());
                    let mut seen = FastSet::default();
                    nb.retain(|&v| {
                        seen.insert(v) && v != parent && v != id && newborn.get(v).is_none()
                    });
                    if !nb.is_empty() {
                        let m = k.min(nb.len());
                        for i in draw(r, nb.len(), m)? {
                            targets.push(nb[i as usize - 1]);
                        }
                    }
                }
            } else if mode == 3 {
                // `from = "random_edge"`: preferential attachment over live-growing edges
                let mut attempts = 0;
                while targets.len() < links && attempts < 10 * links {
                    attempts += 1;
                    let hit = if !cur_f.is_empty() {
                        let e = draw(r, cur_f.len(), 1)?[0] as usize - 1;
                        if r.unif() < 0.5 {
                            cur_f[e]
                        } else {
                            cur_t[e]
                        }
                    } else {
                        let pool: Vec<i32> = existing
                            .iter()
                            .copied()
                            .filter(|v| !targets.contains(v))
                            .collect();
                        if pool.is_empty() {
                            NA_INT
                        } else {
                            pool[draw(r, pool.len(), 1)?[0] as usize - 1]
                        }
                    };
                    if hit == NA_INT || targets.contains(&hit) {
                        continue;
                    }
                    targets.push(hit);
                }
            } else {
                // attach_targets(): one draw per target from those not chosen yet
                // shortcut: assumes `existing` holds distinct non-NA ids (true for all normal states);
                // decline to R if hand-crafted duplicate/NA ids ever need retry-loop parity.
                let mut taken: Vec<usize> = Vec::new();
                while taken.len() < links.min(existing.len()) {
                    let mut at = draw(r, existing.len() - taken.len(), 1)?[0] as usize - 1;
                    for &q in &taken {
                        at += usize::from(q <= at);
                    }
                    taken.insert(taken.partition_point(|&q| q < at), at);
                    targets.push(existing[at]);
                }
            }
            // (distinct already, but for an `NA` parent)
            for t in targets.into_iter().filter(|&v| v != NA_INT) {
                nf.push(id);
                nt.push(t);
                if mode == 3 {
                    cur_f.push(id);
                    cur_t.push(t);
                }
            }
        }
        Ok(())
    });
    res?;
    if nf.is_empty() {
        return Ok(Some(None));
    }
    let from: Vec<i32> = [ef, &nf[..]].concat();
    let to: Vec<i32> = [et, &nt[..]].concat();
    let n = from.len();
    let mut hold = List::new(2)?;
    hold.set_value(0, expr::to_r(&Vals::Int(std::borrow::Cow::Owned(from)), n)?)?;
    hold.set_value(1, expr::to_r(&Vals::Int(std::borrow::Cow::Owned(to)), n)?)?;
    let hp = hold.inner();
    // SAFETY: main thread; `edges` (protected by the state) donates its
    // attributes, then the row names are set to the compact `c(NA, -n)`; the new
    // list and row names are protected while built; the columns are kept by
    // `hold`, `rns` is kept.
    let rn_sym = cached_sym(|s| s.row_names_sym.get(), c"row.names")?;
    let rns = rn_sym.get();
    let out = unsafe {
        build(move || {
            let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, 2));
            rapi::SET_VECTOR_ELT(y, 0, rapi::VECTOR_ELT(hp, 0));
            rapi::SET_VECTOR_ELT(y, 1, rapi::VECTOR_ELT(hp, 1));
            rapi::SHALLOW_DUPLICATE_ATTRIB(y, edges);
            set_compact_row_names(y, rns, n);
            rapi::Rf_unprotect(1);
            y
        })
    }?;
    Ok(Some(Some(out)))
}

/// `abm_birth(n =)` natively ([birth_by_count()]): `n` rows of the first group
/// drawn with replacement as templates, new ids, each `cost`/`inherit` rule
/// over the template rows (no rule reads what an earlier one wrote, an id or a
/// group: checked by `rl_birth_ok()`), appended; then `attach_via`.
fn exec_birth_count(plan: &Plan, st: SEXP, count: usize) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    if count == 0 {
        return Ok(Some(keep(st)?));
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    if len(groups) == 0 {
        return decline("no groups");
    }
    let tg_idx = match plan.birth_group {
        Some(bg) => match find(names_of(groups)?, bg) {
            Some(idx) => idx,
            None => return decline("birth target group not found"),
        },
        None => 0,
    };
    let g = elt(groups, tg_idx);
    let Some(n) = rows(g) else {
        return decline("a group without columns");
    };
    if n == 0 {
        return decline("an empty group (R's error)");
    }
    let Some(next_id) = read_next_id(st)? else {
        return Ok(None);
    };
    let Some(last) = next_id.checked_add(count as i32) else {
        return decline("ids past the integer range");
    };
    let Some(existing) = read_existing_ids(groups, plan.attach.is_some())? else {
        return Ok(None);
    };
    let Some((cn, gcols, idj)) = load_birth_group_cols(g, n)? else {
        return Ok(None);
    };
    // g[sample.int(nrow(g), n, replace = TRUE), ]
    let picks = crate::rng::with_rng(|r| {
        tidyabm_core::sample::sample_int(r, n, count, true).map_err(|e| bad(&format!("birth: {e}")))
    })?;
    let trows: Vec<usize> = picks.iter().map(|&i| i as usize - 1).collect();
    let mut kcols: Vec<Option<Vals<'static>>> = vec![None; gcols.len()];
    kcols[idj] = Some(Vals::Int(Cow::Owned((next_id..last).collect())));
    let g0 = plan.groups.iter().filter(|e| e.part == 2 || e.part == 3);
    for gp in g0 {
        if gp.prog.is_null() {
            return decline("a birth formula that does not fit the group");
        }
        let Some(ins) = entry_inputs(st, groups, g, gp, &svals, Some(&trows))? else {
            return Ok(None);
        };
        // SAFETY: the program is kept alive by the plan's descriptor.
        let prog = unsafe { &*gp.prog };
        let vals = match prog.compute(ins, count, count)? {
            Ok(r) => r,
            Err(d) => {
                expr::note_decline(&d);
                return Ok(None);
            }
        };
        for (r, v) in vals.into_iter().enumerate() {
            let Some(j) = find(&cn, gp.targets[r]) else {
                return decline("a target that is not a column");
            };
            kcols[j] = Some(expr::owned(recycle(v, count)));
        }
    }
    let births = Births {
        k: tg_idx,
        cn,
        gcols,
        kid_rows: trows,
        kcols,
        costs: Vec::new(),
        prows: Vec::new(),
    };
    if !births.fits() {
        return decline("offspring columns of another type");
    }
    let born: Vec<(i32, i32)> = (next_id..last).map(|id| (id, NA_INT)).collect();
    let new_edges = match plan.attach {
        Some((mode, links)) => match attach_draws(st, mode, links, &born, &existing)? {
            Some(e) => e,
            None => return Ok(None),
        },
        None => None,
    };
    Ok(Some(commit_birth_state(
        st,
        gi,
        groups,
        &[births],
        last,
        new_edges,
    )?))
}
