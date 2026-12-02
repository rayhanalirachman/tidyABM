use super::*;

/// `x` reordered by `sample(x)` (R's `shuffle()`: a vector of one or none is
/// left alone): `sample.int(n)` without replacement drawn from R's generator.
pub(super) fn shuffle(r: &mut crate::rng::RRng, x: &mut Vec<i32>) -> savvy::Result<()> {
    if x.len() <= 1 {
        return Ok(());
    }
    let idx = tidyabm_core::sample::sample_int(r, x.len(), x.len(), false)
        .map_err(|e| bad(&format!("shuffle: {e}")))?;
    *x = idx.iter().map(|&k| x[k as usize - 1]).collect();
    Ok(())
}

/// `new_match(id, partner, role = NA, group_id)`: the tibble `.id`, `.partner`,
/// `.role`, `.group_id` (`vctrs::new_data_frame(class = c("tbl_df", "tbl"))`).
pub(super) fn match_table(
    id: &[i32],
    partner: &[i32],
    role: &[SEXP],
    gid: &[i32],
    cost: Option<&[f64]>,
) -> savvy::Result<H> {
    let n = id.len();
    let (ip, pp, gp) = (id.as_ptr(), partner.as_ptr(), gid.as_ptr());
    let rp = role.as_ptr();
    let has_role = role.len() == n;
    let has_cost = n > 0 && cost.is_some_and(|c| c.len() == n);
    let cp = cost.map_or(std::ptr::null(), |c| c.as_ptr());
    let ncol: isize = if has_cost { 5 } else { 4 };
    let id_ch = cached_char(|s| s.id_ch.get(), c".id")?;
    let pt_ch = cached_char(|s| s.partner_ch.get(), c".partner")?;
    let rl_ch = cached_char(|s| s.role_ch.get(), c".role")?;
    let gd_ch = cached_char(|s| s.gid_ch.get(), c".group_id")?;
    let cs_ch = cached_char(|s| s.cost_ch.get(), c".cost")?;
    let ch_ptrs = [
        id_ch.get(),
        pt_ch.get(),
        rl_ch.get(),
        gd_ch.get(),
        cs_ch.get(),
    ];
    let rn_sym = cached_sym(|s| s.row_names_sym.get(), c"row.names")?;
    let cl_sym = cached_sym(|s| s.class_sym.get(), c"class")?;
    let cl_vec = if let Some(c) = active_sym(|s| s.tbl_class.get()) {
        Sexps::Borrowed(c)
    } else {
        // SAFETY: main thread; `cl` protected while filled and kept immediately.
        Sexps::Owned(unsafe {
            build(|| {
                let cl = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 3));
                for (q, s) in [c"tbl_df", c"tbl", c"data.frame"].iter().enumerate() {
                    rapi::SET_STRING_ELT(cl, q as isize, rapi::Rf_mkChar(s.as_ptr()));
                }
                rapi::Rf_unprotect(1);
                cl
            })
        }?)
    };
    let (rns, cls, clv) = (rn_sym.get(), cl_sym.get(), cl_vec.get());
    // SAFETY: main thread; every vector is protected from its allocation until
    // it is stored in the protected list; `ip`/`pp`/`gp`/`cp` point at `n` elements
    // each, alive for this call; `ch_ptrs`/`rns`/`cls`/`clv` are kept alive;
    // the list is kept before anything else allocates.
    unsafe {
        build(move || {
            let x = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, ncol));
            for (k, src) in [ip, pp].iter().enumerate() {
                let v = rapi::Rf_allocVector(INTSXP, n as isize);
                rapi::SET_VECTOR_ELT(x, k as isize, v);
                std::ptr::copy_nonoverlapping(*src, rapi::DATAPTR_OR_NULL(v) as *mut i32, n);
            }
            let role = rapi::Rf_allocVector(STRSXP, n as isize);
            rapi::SET_VECTOR_ELT(x, 2, role);
            for i in 0..n {
                let r = if has_role {
                    *rp.add(i)
                } else {
                    rapi::R_NaString
                };
                rapi::SET_STRING_ELT(role, i as isize, r);
            }
            let g = rapi::Rf_allocVector(INTSXP, n as isize);
            rapi::SET_VECTOR_ELT(x, 3, g);
            std::ptr::copy_nonoverlapping(gp, rapi::DATAPTR_OR_NULL(g) as *mut i32, n);
            if has_cost {
                let cv = rapi::Rf_allocVector(rapi::REALSXP, n as isize);
                rapi::SET_VECTOR_ELT(x, 4, cv);
                std::ptr::copy_nonoverlapping(cp, rapi::DATAPTR_OR_NULL(cv) as *mut f64, n);
            }
            let nm = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, ncol));
            for (k, &ch) in ch_ptrs[..ncol as usize].iter().enumerate() {
                rapi::SET_STRING_ELT(nm, k as isize, ch);
            }
            rapi::Rf_setAttrib(x, rapi::R_NamesSymbol, nm);
            let rn = rapi::Rf_protect(rapi::Rf_allocVector(INTSXP, 2));
            let rp = rapi::DATAPTR_OR_NULL(rn) as *mut i32;
            *rp = tidyabm_core::sample::NA_INT;
            *rp.add(1) = -(n as i32);
            rapi::Rf_setAttrib(x, rns, rn);
            rapi::Rf_setAttrib(x, cls, clv);
            rapi::Rf_unprotect(3);
            x
        })
    }
}

/// Two distinct side values in `sort()` order, or `None` (decline) where the
/// order could depend on the locale or the values are not two.
fn two_sides(vals: &[Side]) -> Option<Option<(Side, Side)>> {
    let mut u: Vec<Side> = Vec::new();
    for &v in vals {
        let same = |a: &Side| match (a, v) {
            (Side::D(p), Side::D(q)) => *p == q,
            (p, q) => *p == q,
        };
        if !u.iter().any(same) {
            u.push(v);
        }
    }
    if u.len() > 2 {
        return None;
    }
    if u.len() < 2 {
        return Some(None);
    }
    let key = |s: &Side| -> Option<Vec<u8>> {
        match s {
            Side::S(c) => {
                let b = bytes(*c as SEXP);
                b.iter().all(|c| c.is_ascii_lowercase()).then(|| b.to_vec())
            }
            _ => Some(Vec::new()),
        }
    };
    let (a, b) = (u[0], u[1]);
    let a_first = match (a, b) {
        (Side::I(p), Side::I(q)) => p < q,
        (Side::D(p), Side::D(q)) => p < q,
        (Side::S(_), Side::S(_)) => key(&a)? < key(&b)?,
        _ => return None,
    };
    Some(Some(if a_first { (a, b) } else { (b, a) }))
}

enum TwoGroupOutcome {
    Done(NativeMatch),
    Fallback,
    Decline(&'static str),
}

enum GroupElig<'a> {
    AlwaysTrue,
    Lgl(&'a [i32]),
    Bool(Vec<bool>),
}

impl GroupElig<'_> {
    #[inline(always)]
    fn at(&self, i: usize) -> bool {
        match self {
            GroupElig::AlwaysTrue => true,
            GroupElig::Lgl(s) => s[i] == 1,
            GroupElig::Bool(v) => v[i],
        }
    }
}

/// Zero-stack fast path for 2-group `abm_match(pair = "opposite_group", sides = .group, .by = <int>)`:
/// borrows `.id`, `.by`, and bare logical eligibility directly from each group without stacking.
fn exec_two_group_match(
    plan: &Plan,
    st: SEXP,
    all_groups: SEXP,
    mt: &MatchPlan,
    tg: &TwoGroupMatch,
) -> savvy::Result<TwoGroupOutcome> {
    use tidyabm_core::sample::NA_INT;
    let Some(key_col) = mt.dot_by else {
        return Ok(TwoGroupOutcome::Fallback);
    };
    let gnames = names_of(all_groups)?;
    let (Some(idx_a), Some(idx_b)) = (
        find(gnames, tg.sides[0].group),
        find(gnames, tg.sides[1].group),
    ) else {
        return Ok(TwoGroupOutcome::Fallback);
    };
    if idx_a >= idx_b {
        return Ok(TwoGroupOutcome::Fallback);
    }
    let g_a = elt(all_groups, idx_a);
    let g_b = elt(all_groups, idx_b);
    let n_a = match rows(g_a) {
        Some(r) => r,
        None => return Ok(TwoGroupOutcome::Decline("a group without columns")),
    };
    let n_b = match rows(g_b) {
        Some(r) => r,
        None => return Ok(TwoGroupOutcome::Decline("a group without columns")),
    };
    let empty_match = || NativeMatch {
        id: Vec::new(),
        partner: Vec::new(),
        role: Vec::new(),
        _role_keep: Vec::new(),
        gid: Vec::new(),
        cost: None,
        size: mt.size_n as i32,
        index: IdIndex::new(&[]),
        r_obj: None,
    };
    if tg.sides[0].kind == 0 || tg.sides[1].kind == 0 || n_a == 0 || n_b == 0 {
        return Ok(TwoGroupOutcome::Done(empty_match()));
    }
    let na_list = names_of(g_a)?;
    let nb_list = names_of(g_b)?;
    let (Some(ia_id), Some(ia_key), Some(ib_id), Some(ib_key)) = (
        na_list.iter().position(|&c| bytes(c) == b".id"),
        find(na_list, key_col),
        nb_list.iter().position(|&c| bytes(c) == b".id"),
        find(nb_list, key_col),
    ) else {
        return Ok(TwoGroupOutcome::Fallback);
    };
    let (sa_id, sa_key, sb_id, sb_key) = (
        elt(g_a, ia_id),
        elt(g_a, ia_key),
        elt(g_b, ib_id),
        elt(g_b, ib_key),
    );
    if !st_all_bare(&[sa_id, sa_key, sb_id, sb_key])? {
        return Ok(TwoGroupOutcome::Fallback);
    }
    let (Some(ids_a), Some(key_a), Some(ids_b), Some(key_b)) = (
        store::numbers_of::<i32>(sa_id, INTSXP)?,
        store::numbers_of::<i32>(sa_key, INTSXP)?,
        store::numbers_of::<i32>(sb_id, INTSXP)?,
        store::numbers_of::<i32>(sb_key, INTSXP)?,
    ) else {
        return Ok(TwoGroupOutcome::Fallback);
    };
    if ids_a.len() != n_a || key_a.len() != n_a || ids_b.len() != n_b || key_b.len() != n_b {
        return Ok(TwoGroupOutcome::Fallback);
    }
    let need_scope = tg.sides[0].kind == 3 || tg.sides[1].kind == 3;
    let svals = if need_scope {
        let Some(sv) = scope_values(plan)? else {
            return Ok(TwoGroupOutcome::Decline(
                "a formula-environment value that cannot be read",
            ));
        };
        sv
    } else {
        None
    };
    let eval_side_elig = |side: &TwoGroupSide,
                          g: SEXP,
                          gn: &[SEXP],
                          n_s: usize|
     -> savvy::Result<Option<GroupElig<'_>>> {
        match side.kind {
            1 => Ok(Some(GroupElig::AlwaysTrue)),
            2 => {
                let Some(col_nm) = side.col else {
                    return Ok(None);
                };
                let Some(ci) = find(gn, col_nm) else {
                    return Ok(None);
                };
                let cs = elt(g, ci);
                if !st_all_bare(&[cs])? {
                    return Ok(None);
                }
                let Some(lv) = store::numbers_of::<i32>(cs, rapi::LGLSXP)? else {
                    return Ok(None);
                };
                if lv.len() != n_s {
                    return Ok(None);
                }
                Ok(Some(GroupElig::Lgl(lv)))
            }
            3 => {
                let gp = plan
                    .groups
                    .get(side.pslot)
                    .ok_or_else(|| bad("two_group pslot"))?;
                let Some(ins) = entry_inputs(st, all_groups, g, gp, &svals, None)? else {
                    return Ok(None);
                };
                // SAFETY: kept alive by plan descriptor.
                let prog = unsafe { &*gp.prog };
                let res = match prog.compute(ins, n_s, n_s)? {
                    Ok(r) => r,
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                };
                Ok(condition(&res[0], n_s).map(GroupElig::Bool))
            }
            _ => Ok(None),
        }
    };
    let Some(elig_a) = eval_side_elig(&tg.sides[0], g_a, na_list, n_a)? else {
        return Ok(TwoGroupOutcome::Fallback);
    };
    let Some(elig_b) = eval_side_elig(&tg.sides[1], g_b, nb_list, n_b)? else {
        return Ok(TwoGroupOutcome::Fallback);
    };

    // Pass 1: find min_k, max_k, and check both sides have >= 1 eligible non-NA key
    let mut min_k = i32::MAX;
    let mut max_k = i32::MIN;
    let mut cnt_a = 0usize;
    for (i, &k) in key_a.iter().enumerate() {
        if k == NA_INT || !elig_a.at(i) {
            continue;
        }
        cnt_a += 1;
        if k < min_k {
            min_k = k;
        }
        if k > max_k {
            max_k = k;
        }
    }
    if cnt_a == 0 {
        return Ok(TwoGroupOutcome::Done(empty_match()));
    }
    let mut cnt_b = 0usize;
    for (i, &k) in key_b.iter().enumerate() {
        if k == NA_INT || !elig_b.at(i) {
            continue;
        }
        cnt_b += 1;
        if k < min_k {
            min_k = k;
        }
        if k > max_k {
            max_k = k;
        }
    }
    if cnt_b == 0 {
        return Ok(TwoGroupOutcome::Done(empty_match()));
    }
    let span_i64 = i64::from(max_k) - i64::from(min_k);
    if span_i64 > 131_072 {
        return Ok(TwoGroupOutcome::Fallback);
    }
    let span = (span_i64 + 1) as usize;
    let a_is_v1 = bytes(tg.sides[0].group) < bytes(tg.sides[1].group);

    let mut out_id: Vec<i32> = Vec::new();
    let mut out_partner: Vec<i32> = Vec::new();
    let mut out_gid: Vec<i32> = Vec::new();
    crate::rng::with_rng(|r| {
        let mut c0 = vec![0u32; span];
        let mut c1 = vec![0u32; span];
        let mut first0 = vec![0i32; span];
        let mut first1 = vec![0i32; span];
        let mut both_buckets: Vec<usize> = Vec::new();

        macro_rules! count_side {
            ($n_s:expr, $key_s:expr, $ids_s:expr, $elig_s:expr, $is_side0:expr) => {
                for i in 0..$n_s {
                    let k = $key_s[i];
                    if k == NA_INT || !$elig_s.at(i) {
                        continue;
                    }
                    let b = (i64::from(k) - i64::from(min_k)) as usize;
                    if $is_side0 {
                        if c0[b] == 0 {
                            first0[b] = $ids_s[i];
                            if c1[b] > 0 {
                                both_buckets.push(b);
                            }
                        }
                        c0[b] += 1;
                    } else {
                        if c1[b] == 0 {
                            first1[b] = $ids_s[i];
                            if c0[b] > 0 {
                                both_buckets.push(b);
                            }
                        }
                        c1[b] += 1;
                    }
                }
            };
        }
        count_side!(n_a, key_a, ids_a, elig_a, a_is_v1);
        count_side!(n_b, key_b, ids_b, elig_b, !a_is_v1);

        if both_buckets.is_empty() {
            return Ok(());
        }
        if both_buckets.len() * 8 < span {
            both_buckets.sort_unstable();
        } else {
            both_buckets.clear();
            for b in 0..span {
                if c0[b] > 0 && c1[b] > 0 {
                    both_buckets.push(b);
                }
            }
        }
        let any_multi0 = both_buckets.iter().any(|&b| c0[b] > 1);
        let any_multi1 = both_buckets.iter().any(|&b| c1[b] > 1);
        let mut mp0: Vec<u32> = Vec::new();
        let mut mp1: Vec<u32> = Vec::new();
        let mut start0: Vec<usize> = Vec::new();
        let mut start1: Vec<usize> = Vec::new();
        let mut csr0: Vec<i32> = Vec::new();
        let mut csr1: Vec<i32> = Vec::new();
        let fill_side = |mp_tbl: &[u32],
                         starts: &[usize],
                         nm: usize,
                         n_s: usize,
                         key_s: &[i32],
                         ids_s: &[i32],
                         elig_s: &GroupElig<'_>,
                         csr: &mut [i32]| {
            let mut cur = starts[..nm].to_vec();
            for i in 0..n_s {
                let k = key_s[i];
                if k == NA_INT || !elig_s.at(i) {
                    continue;
                }
                let b = (i64::from(k) - i64::from(min_k)) as usize;
                let mp = mp_tbl[b];
                if mp != u32::MAX {
                    let m = mp as usize;
                    csr[cur[m]] = ids_s[i];
                    cur[m] += 1;
                }
            }
        };
        if any_multi0 {
            mp0.resize(span, u32::MAX);
            let mut tot0 = 0usize;
            let mut nm0 = 0usize;
            for &b in &both_buckets {
                if c0[b] > 1 {
                    mp0[b] = nm0 as u32;
                    nm0 += 1;
                    start0.push(tot0);
                    tot0 += c0[b] as usize;
                }
            }
            start0.push(tot0);
            csr0.resize(tot0, 0);
            if a_is_v1 {
                fill_side(&mp0, &start0, nm0, n_a, key_a, ids_a, &elig_a, &mut csr0);
            } else {
                fill_side(&mp0, &start0, nm0, n_b, key_b, ids_b, &elig_b, &mut csr0);
            }
        }
        if any_multi1 {
            mp1.resize(span, u32::MAX);
            let mut tot1 = 0usize;
            let mut nm1 = 0usize;
            for &b in &both_buckets {
                if c1[b] > 1 {
                    mp1[b] = nm1 as u32;
                    nm1 += 1;
                    start1.push(tot1);
                    tot1 += c1[b] as usize;
                }
            }
            start1.push(tot1);
            csr1.resize(tot1, 0);
            if !a_is_v1 {
                fill_side(&mp1, &start1, nm1, n_a, key_a, ids_a, &elig_a, &mut csr1);
            } else {
                fill_side(&mp1, &start1, nm1, n_b, key_b, ids_b, &elig_b, &mut csr1);
            }
        }
        let max_pairs = cnt_a.min(cnt_b);
        out_id.reserve(max_pairs * 2);
        out_partner.reserve(max_pairs * 2);
        out_gid.reserve(max_pairs * 2);
        let mut off = 0i32;
        let (mut g1, mut g2): (Vec<i32>, Vec<i32>) = (Vec::new(), Vec::new());
        for &b in &both_buckets {
            let n0 = c0[b];
            let n1 = c1[b];
            if n0 == 1 && n1 == 1 {
                out_id.push(first0[b]);
                out_id.push(first1[b]);
                out_partner.push(first1[b]);
                out_partner.push(first0[b]);
                off += 1;
                out_gid.push(off);
                out_gid.push(off);
            } else if n0 == 1 {
                let m1 = mp1[b] as usize;
                g2.clear();
                g2.extend_from_slice(&csr1[start1[m1]..start1[m1 + 1]]);
                shuffle(r, &mut g2)?;
                let p0 = first0[b];
                let p1 = g2[0];
                out_id.push(p0);
                out_id.push(p1);
                out_partner.push(p1);
                out_partner.push(p0);
                off += 1;
                out_gid.push(off);
                out_gid.push(off);
            } else if n1 == 1 {
                let m0 = mp0[b] as usize;
                g1.clear();
                g1.extend_from_slice(&csr0[start0[m0]..start0[m0 + 1]]);
                shuffle(r, &mut g1)?;
                let p0 = g1[0];
                let p1 = first1[b];
                out_id.push(p0);
                out_id.push(p1);
                out_partner.push(p1);
                out_partner.push(p0);
                off += 1;
                out_gid.push(off);
                out_gid.push(off);
            } else {
                let m0 = mp0[b] as usize;
                let m1 = mp1[b] as usize;
                g1.clear();
                g1.extend_from_slice(&csr0[start0[m0]..start0[m0 + 1]]);
                g2.clear();
                g2.extend_from_slice(&csr1[start1[m1]..start1[m1 + 1]]);
                shuffle(r, &mut g1)?;
                shuffle(r, &mut g2)?;
                let k = g1.len().min(g2.len());
                out_id.extend_from_slice(&g1[..k]);
                out_id.extend_from_slice(&g2[..k]);
                out_partner.extend_from_slice(&g2[..k]);
                out_partner.extend_from_slice(&g1[..k]);
                for half in 0..2 {
                    let _ = half;
                    out_gid.extend((1..=k as i32).map(|x| x + off));
                }
                off += k as i32;
            }
        }
        Ok(())
    })?;
    let index = IdIndex::new(&out_id);
    Ok(TwoGroupOutcome::Done(NativeMatch {
        id: out_id,
        partner: out_partner,
        role: Vec::new(),
        _role_keep: Vec::new(),
        gid: out_gid,
        cost: None,
        size: mt.size_n as i32,
        index,
        r_obj: None,
    }))
}

/// `abm_match()` natively (`run_match()`'s random, one_of and opposite_group
/// modes without roles, and [match_by_opposite()]): returns an in-memory
/// [`NativeMatch`] without allocating an R `tbl_df`.
pub(super) fn exec_match_native(plan: &Plan, st: SEXP) -> savvy::Result<Option<NativeMatch>> {
    use tidyabm_core::sample::NA_INT;
    let mt = plan.mt.as_ref().ok_or_else(|| bad("no match"))?;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let all_groups = elt(st, gi);
    if let Some(ref tg) = mt.two_group {
        match exec_two_group_match(plan, st, all_groups, mt, tg)? {
            TwoGroupOutcome::Done(nm) => return Ok(Some(nm)),
            TwoGroupOutcome::Decline(why) => return decline(why),
            TwoGroupOutcome::Fallback => {}
        }
    }
    let _active_hold: Option<OwnedListSexp>;
    let groups = match &mt.active_groups {
        None => all_groups,
        Some(active) => {
            if active.is_empty() {
                return Ok(Some(NativeMatch {
                    id: Vec::new(),
                    partner: Vec::new(),
                    role: Vec::new(),
                    _role_keep: Vec::new(),
                    gid: Vec::new(),
                    cost: if mt.pair == 5 || mt.pair == 6 {
                        Some(Vec::new())
                    } else {
                        None
                    },
                    size: mt.size_n as i32,
                    index: IdIndex::new(&[]),
                    r_obj: None,
                }));
            }
            let gnames = names_of(all_groups)?;
            let mut sub = OwnedListSexp::new(active.len(), false)?;
            for (p, &nm) in active.iter().enumerate() {
                let Some(k) = find(gnames, nm) else {
                    return decline("active group not found");
                };
                sub.set_value(p, Sexp(elt(all_groups, k)))?;
            }
            _active_hold = Some(sub);
            _active_hold.as_ref().expect("active hold").inner()
        }
    };
    let ng = len(groups);
    let mut sizes = Vec::with_capacity(ng);
    for k in 0..ng {
        match rows(elt(groups, k)) {
            Some(r) => sizes.push(r),
            None => return decline("a group without columns"),
        }
    }
    let n: usize = sizes.iter().sum();
    let Some(Vals::Int(ids)) = stacked_col_named(groups, b".id", &sizes)? else {
        return decline("ids that are not integers");
    };
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    // the conditions over the agents (and cached column stacks for reuse in by/.by)
    let mut cached_cols: Vec<(SEXP, Vals<'_>)> = Vec::new();
    let mut elig = vec![true; n];
    let mut among = vec![true; n];
    let mut role_c: Option<(Vec<bool>, Vec<bool>)> = None;
    let mut weight_vals: Option<Vec<f64>> = None;
    if (mt.eligible || mt.among || !mt.roles.is_empty() || mt.has_weight) && n > 0 {
        if gp.prog.is_null() {
            return Err(bad("conditions without a program"));
        }
        let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
        for &c in &gp.cols {
            match stacked_pad(groups, c, &sizes)? {
                Some(v) => {
                    if mt.by.iter().any(|&b| find(&[b], c).is_some())
                        || mt.dot_by.is_some_and(|d| find(&[d], c).is_some())
                    {
                        cached_cols.push((c, v.clone()));
                    }
                    ins.push(v);
                }
                None => return decline("a column of another kind"),
            }
        }
        let mut xs = Vec::new();
        if !read_globals(st, &gp.globs, &mut xs)? {
            return decline("a global not found");
        }
        if !read_scope(&svals, &gp.scope, &mut xs)? {
            return decline("a formula-environment value not found");
        }
        let Some(more) = inputs(&xs)? else {
            return decline("a global or scope value of an unsupported type");
        };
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
        let mut k = 0;
        if mt.eligible {
            let Some(c) = condition(&res[k], n) else {
                return decline("an eligible condition that is not logical");
            };
            elig = c;
            k += 1;
        }
        if mt.among {
            let Some(c) = condition(&res[k], n) else {
                return decline("an among condition that is not logical");
            };
            among = c;
            k += 1;
        }
        if mt.roles.len() == 2 {
            let (Some(a), Some(b)) = (condition(&res[k], n), condition(&res[k + 1], n)) else {
                return decline("a role condition that is not logical");
            };
            role_c = Some((a, b));
            k += 2;
        }
        if mt.has_weight {
            let wv = recycle(res[k].clone(), n);
            let ws: Vec<f64> = match &wv {
                Vals::Dbl(x) => x
                    .iter()
                    .map(|&v| if v.is_nan() { 0.0 } else { v.max(0.0) })
                    .collect(),
                Vals::Int(x) => x
                    .iter()
                    .map(|&v| {
                        if v == NA_INT {
                            0.0
                        } else {
                            f64::from(v).max(0.0)
                        }
                    })
                    .collect(),
                // R aborts `tidyABM_bad_weight` for logical / character
                Vals::Lgl(_) | Vals::Str(_) => return decline("non-numeric weight (R's error)"),
            };
            if ws.iter().any(|v| !v.is_finite()) {
                return decline("non-finite weight");
            }
            weight_vals = Some(ws);
        }
    }
    // FR15a: `nearest` with `cost =`: prepare pair-view column inputs before RNG
    let mut cost_prog: *const RxProgram = std::ptr::null();
    let mut cost_cols: Vec<(i32, Option<Vals<'_>>)> = Vec::new();
    let mut cost_rest: Vec<Vals> = Vec::new();
    let mut cost_xy: Option<(Vec<f64>, Option<Vec<f64>>)> = None;
    if mt.pair == 6 && n > 0 {
        let gp2 = plan.groups.get(1).ok_or_else(|| bad("no cost program"))?;
        if gp2.prog.is_null() || gp2.wslot.len() != gp2.cols.len() {
            return Err(bad("malformed cost program"));
        }
        cost_prog = gp2.prog;
        for (j, &c) in gp2.cols.iter().enumerate() {
            let vk = gp2.wslot[j];
            if vk == 2 || vk == 3 {
                cost_cols.push((vk, None));
            } else {
                let Some(v) = stacked_pad(groups, c, &sizes)? else {
                    return decline("a cost column of another kind");
                };
                cost_cols.push((vk, Some(v)));
            }
        }
        if gp2.wslot.contains(&3) {
            // SAFETY: reading a static of R's.
            let na_real = unsafe { rapi::R_NaReal };
            let Some(vx) = stacked_col_named(groups, b".x", &sizes)? else {
                return decline("no .x for .dist in cost");
            };
            let Some(cx) = vals_as_f64(&vx, na_real) else {
                return decline(".x not numeric for .dist");
            };
            let cy = if mt.dims.len() >= 2 {
                match stacked_col_named(groups, b".y", &sizes)? {
                    Some(vy) => {
                        let Some(y) = vals_as_f64(&vy, na_real) else {
                            return decline(".y not numeric for .dist");
                        };
                        Some(y)
                    }
                    None => None,
                }
            } else {
                None
            };
            cost_xy = Some((cx, cy));
        }
        let mut xs = Vec::new();
        if !read_globals(st, &gp2.globs, &mut xs)? {
            return decline("a cost global not found");
        }
        if !read_scope(&svals, &gp2.scope, &mut xs)? {
            return decline("a cost formula-environment value not found");
        }
        let Some(more) = inputs(&xs)? else {
            return decline("a cost global or scope value of an unsupported type");
        };
        cost_rest = more;
    }
    let mut by_cols: Vec<Vals<'_>> = Vec::with_capacity(mt.by.len());
    for &c in &mt.by {
        if let Some((_, v)) = cached_cols
            .iter()
            .find(|(cc, _)| *cc == c || bytes(*cc) == bytes(c))
        {
            by_cols.push(v.clone());
        } else {
            let Some(v) = stacked_pad(groups, c, &sizes)? else {
                return decline("a by column of another kind");
            };
            by_cols.push(v);
        }
    }
    let dot_by = match mt.dot_by {
        Some(c) => {
            if let Some((_, v)) = cached_cols
                .iter()
                .find(|(cc, _)| *cc == c || bytes(*cc) == bytes(c))
            {
                Some(v.clone())
            } else {
                match stacked_pad(groups, c, &sizes)? {
                    Some(v) => Some(v),
                    None => return decline("a .by column of another kind"),
                }
            }
        }
        None => None,
    };
    // `pair = "one_of"` with `among = .R` / `.R_back`: per-chooser candidate rows
    // in agent order (matching `choice_set()` + `draw_choices()`).
    let rel_cands: Option<std::collections::HashMap<i32, Vec<usize>>> =
        if let Some((rel_nm, back)) = mt.among_rel {
            let Some(ri) = find_str(st, b"relations")? else {
                return decline("no relations");
            };
            let rels_s = elt(st, ri);
            if rels_s == rapi_nil() {
                return decline("no relations");
            }
            let Some(rk) = find(names_of(rels_s)?, rel_nm) else {
                return decline("relation not found");
            };
            let rel = elt(rels_s, rk);
            let Some(ei) = find_str(rel, b"edges")? else {
                return decline("relation without edges");
            };
            let edges = elt(rel, ei);
            let (Some(fi_c), Some(ti_c)) = (find_str(edges, b"from")?, find_str(edges, b"to")?)
            else {
                return decline("relation edges without from/to");
            };
            let (Some(ef), Some(et)) = (
                store::numbers_of::<i32>(elt(edges, fi_c), INTSXP)?,
                store::numbers_of::<i32>(elt(edges, ti_c), INTSXP)?,
            ) else {
                return decline("relation edges not integer");
            };
            let at_id = IdIndex::new(&ids);
            let mut map: std::collections::HashMap<i32, Vec<usize>> =
                std::collections::HashMap::new();
            for (&f, &t) in ef.iter().zip(et) {
                let (focal_id, cand_id) = if back { (t, f) } else { (f, t) };
                if focal_id == cand_id {
                    continue;
                }
                if let Some(cr) = at_id.get(cand_id) {
                    map.entry(focal_id).or_default().push(cr);
                }
            }
            for v in map.values_mut() {
                v.sort_unstable();
                v.dedup();
            }
            Some(map)
        } else {
            None
        };
    let pool: Vec<i32> = (0..n).filter(|&i| elig[i]).map(|i| ids[i]).collect();
    let mut out_id: Vec<i32> = Vec::new();
    let mut out_partner: Vec<i32> = Vec::new();
    let mut out_gid: Vec<i32> = Vec::new();
    let mut out_role: Vec<SEXP> = Vec::new();
    let mut out_cost: Vec<f64> = Vec::new();
    // agent row by id (`match(ids, agents$.id)`), for roles and the network mode
    let row_of = if !mt.roles.is_empty() || mt.pair == 4 {
        IdIndex::new(&ids)
    } else {
        IdIndex::new(&[])
    };
    let pair2 =
        |a: &[i32], b: &[i32], off: i32, id: &mut Vec<i32>, pt: &mut Vec<i32>, g: &mut Vec<i32>| {
            id.extend_from_slice(a);
            id.extend_from_slice(b);
            pt.extend_from_slice(b);
            pt.extend_from_slice(a);
            for half in 0..2 {
                let _ = half;
                g.extend((1..=a.len() as i32).map(|k| k + off));
            }
        };
    let res: savvy::Result<Option<()>> = crate::rng::with_rng(|r| {
        match mt.pair {
            1 => {
                let mut p = pool.clone();
                shuffle(r, &mut p)?;
                let size = mt.size_n;
                let full = p.len() / size;
                p.truncate(full * size);
                if size == 2 {
                    let a: Vec<i32> = p.iter().step_by(2).copied().collect();
                    let b: Vec<i32> = p.iter().skip(1).step_by(2).copied().collect();
                    match &role_c {
                        None => pair2(&a, &b, 0, &mut out_id, &mut out_partner, &mut out_gid),
                        Some(rc) => {
                            let (ka, kb, ra, rb) = assign_roles(r, rc, &mt.roles, &a, &b, &row_of)?;
                            pair2(&ka, &kb, 0, &mut out_id, &mut out_partner, &mut out_gid);
                            out_role.extend(ra);
                            out_role.extend(rb);
                        }
                    }
                } else {
                    out_partner = vec![NA_INT; p.len()];
                    out_gid = (0..p.len()).map(|i| (i / size) as i32 + 1).collect();
                    out_id = p;
                }
            }
            2 => {
                // Draw 1 candidate with distinct positive weights (descending CDF,
                // matching R's `sample.int(k, 1L, prob = wi)`). Returns `None` on
                // tied positive weights so R's Shell-sort tie order is used.
                let sample_one_w = |r: &mut crate::rng::RRng,
                                    cands: &[usize],
                                    ws: &[f64]|
                 -> Option<Option<usize>> {
                    let mut total = 0.0f64;
                    let mut pos: Vec<(f64, usize)> = Vec::new();
                    for &c in cands {
                        let w = ws[c];
                        total += w;
                        if w > 0.0 {
                            pos.push((w, c));
                        }
                    }
                    if total <= 0.0 || !total.is_finite() || pos.is_empty() {
                        return Some(None);
                    }
                    pos.sort_by(|a, b| b.0.total_cmp(&a.0));
                    if pos.windows(2).any(|pair| pair[0].0 == pair[1].0) {
                        return None;
                    }
                    let u = tidyabm_core::sample::RDraws::unif(r);
                    let mut cs = 0.0f64;
                    let mut pick = pos[pos.len() - 1].1;
                    for &(w, c) in &pos {
                        cs += w / total;
                        if u <= cs {
                            pick = c;
                            break;
                        }
                    }
                    Some(Some(pick))
                };
                let (p, draw) = if let Some(ref ws) = weight_vals {
                    if pool.is_empty() || n == 0 {
                        return Ok(Some(()));
                    }
                    let all_cands: Vec<usize> = if rel_cands.is_none() {
                        (0..n).filter(|&i| among[i]).collect()
                    } else {
                        Vec::new()
                    };
                    if rel_cands.is_none() && all_cands.is_empty() {
                        return Ok(Some(()));
                    }
                    let mut pk = Vec::with_capacity(pool.len());
                    let mut dk = Vec::with_capacity(pool.len());
                    let mut cand_buf: Vec<usize> = Vec::new();
                    for &pid in &pool {
                        let cands: &[usize] = if let Some(ref rc_map) = rel_cands {
                            match rc_map.get(&pid) {
                                Some(v) if !v.is_empty() => v.as_slice(),
                                _ => continue,
                            }
                        } else {
                            cand_buf.clear();
                            cand_buf.extend(all_cands.iter().copied().filter(|&c| ids[c] != pid));
                            if cand_buf.is_empty() {
                                continue;
                            }
                            cand_buf.as_slice()
                        };
                        match sample_one_w(r, cands, ws) {
                            None => return Ok(None),
                            Some(None) => continue,
                            Some(Some(cr)) => {
                                pk.push(pid);
                                dk.push(ids[cr]);
                            }
                        }
                    }
                    if pk.is_empty() {
                        return Ok(Some(()));
                    }
                    (pk, dk)
                } else if let Some(ref rc_map) = rel_cands {
                    if pool.is_empty() || n == 0 {
                        return Ok(Some(()));
                    }
                    let mut pk = Vec::with_capacity(pool.len());
                    let mut dk = Vec::with_capacity(pool.len());
                    for &pid in &pool {
                        let Some(cands) = rc_map.get(&pid) else {
                            continue;
                        };
                        if cands.is_empty() {
                            continue;
                        }
                        let j = tidyabm_core::sample::RDraws::unif_index(r, cands.len() as f64)
                            as usize;
                        pk.push(pid);
                        dk.push(ids[cands[j]]);
                    }
                    if pk.is_empty() {
                        return Ok(Some(()));
                    }
                    (pk, dk)
                } else {
                    let cands: Vec<i32> = (0..n).filter(|&i| among[i]).map(|i| ids[i]).collect();
                    if pool.is_empty() || cands.is_empty() {
                        return Ok(Some(()));
                    }
                    let mut p = pool.clone();
                    if cands.len() <= 1 {
                        p.retain(|x| !cands.contains(x));
                    }
                    if p.is_empty() {
                        return Ok(Some(()));
                    }
                    let dn = cands.len() as f64;
                    let draw_k = |r: &mut crate::rng::RRng, k: usize| -> Vec<i32> {
                        (0..k)
                            .map(|_| {
                                cands[tidyabm_core::sample::RDraws::unif_index(r, dn) as usize]
                            })
                            .collect()
                    };
                    let mut draw = draw_k(r, p.len());
                    loop {
                        let clash: Vec<usize> = (0..p.len()).filter(|&i| draw[i] == p[i]).collect();
                        if clash.is_empty() {
                            break;
                        }
                        let re = draw_k(r, clash.len());
                        for (j, &i) in clash.iter().enumerate() {
                            draw[i] = re[j];
                        }
                    }
                    (p, draw)
                };
                match &role_c {
                    None => {
                        out_gid = (1..=p.len() as i32).collect();
                        out_partner = draw;
                        out_id = p;
                    }
                    Some(rc) => {
                        let (ka, kb, ra, _) = assign_roles(r, rc, &mt.roles, &p, &draw, &row_of)?;
                        out_gid = (1..=ka.len() as i32).collect();
                        out_partner = kb;
                        out_id = ka;
                        out_role = ra;
                    }
                }
            }
            5 => {
                // match_nearest() on 1..k coordinates (optionally torus-aware):
                // per chooser, the candidate with the least sum_k (diff_k)^2
                // (itself excluded), the first of ties (`max.col(-d, "first")`);
                // a chooser whose distances are none finite sits out.
                if by_cols.is_empty() {
                    return Ok(Some(()));
                }
                // SAFETY: reading a static of R's.
                let na = unsafe { rapi::R_NaReal };
                let mut coords: Vec<Vec<f64>> = Vec::with_capacity(by_cols.len());
                for xy in &by_cols {
                    let Some(v) = vals_as_f64(xy, na) else {
                        return Ok(None);
                    };
                    coords.push(v);
                }
                let subs: Vec<usize> = (0..n).filter(|&i| elig[i]).collect();
                let cands: Vec<usize> = (0..n).filter(|&i| among[i]).collect();
                if subs.is_empty() || cands.is_empty() {
                    return Ok(Some(()));
                }
                // a missing coordinate makes max.col() answer NA: R's path
                if coords
                    .iter()
                    .any(|x| subs.iter().chain(&cands).any(|&i| x[i].is_nan()))
                {
                    return Ok(None);
                }
                if coords.len() == 1 {
                    let x0 = &coords[0];
                    let tx = mt.use_torus && mt.torus.first().copied().unwrap_or(false);
                    let lx = mt.dims.first().copied().unwrap_or(0.0);
                    for &s in &subs {
                        let sid = ids[s];
                        let sx = x0[s];
                        let mut best_d = f64::INFINITY;
                        let mut best_c = usize::MAX;
                        for &c in &cands {
                            if sid == ids[c] {
                                continue;
                            }
                            let mut dx = (sx - x0[c]).abs();
                            if tx {
                                dx = dx.min(lx - dx);
                            }
                            let d = dx * dx;
                            if d < best_d {
                                best_d = d;
                                best_c = c;
                            }
                        }
                        if best_c != usize::MAX && best_d.is_finite() {
                            out_id.push(sid);
                            out_partner.push(ids[best_c]);
                            out_cost.push(best_d.max(0.0).sqrt());
                        }
                    }
                } else if coords.len() == 2 {
                    let (x0, y0) = (&coords[0], &coords[1]);
                    let tx = mt.use_torus && mt.torus.first().copied().unwrap_or(false);
                    let ty = mt.use_torus && mt.torus.get(1).copied().unwrap_or(false);
                    let lx = mt.dims.first().copied().unwrap_or(0.0);
                    let ly = mt.dims.get(1).copied().unwrap_or(0.0);
                    for &s in &subs {
                        let sid = ids[s];
                        let (sx, sy) = (x0[s], y0[s]);
                        let mut best_d = f64::INFINITY;
                        let mut best_c = usize::MAX;
                        for &c in &cands {
                            if sid == ids[c] {
                                continue;
                            }
                            let mut dx = (sx - x0[c]).abs();
                            if tx {
                                dx = dx.min(lx - dx);
                            }
                            let mut dy = (sy - y0[c]).abs();
                            if ty {
                                dy = dy.min(ly - dy);
                            }
                            let d = dx * dx + dy * dy;
                            if d < best_d {
                                best_d = d;
                                best_c = c;
                            }
                        }
                        if best_c != usize::MAX && best_d.is_finite() {
                            out_id.push(sid);
                            out_partner.push(ids[best_c]);
                            out_cost.push(best_d.max(0.0).sqrt());
                        }
                    }
                } else {
                    for &s in &subs {
                        let mut best: Option<(f64, usize)> = None;
                        for &c in &cands {
                            let d = if ids[s] == ids[c] {
                                f64::INFINITY
                            } else {
                                let mut acc = 0.0f64;
                                for (k, xk) in coords.iter().enumerate() {
                                    let mut dk = (xk[s] - xk[c]).abs();
                                    if mt.use_torus && mt.torus.get(k).copied().unwrap_or(false) {
                                        dk = dk.min(mt.dims[k] - dk);
                                    }
                                    acc += dk * dk;
                                }
                                acc
                            };
                            if best.map_or(true, |(m, _)| d < m) {
                                best = Some((d, c));
                            }
                        }
                        if let Some((m, c)) = best {
                            if m.is_finite() {
                                out_id.push(ids[s]);
                                out_partner.push(ids[c]);
                                out_cost.push(m.max(0.0).sqrt());
                            }
                        }
                    }
                }
                out_gid = (1..=out_id.len() as i32).collect();
            }
            6 => {
                // FR15a: match_cheapest() — evaluate compiled `cost =` over the
                // (chooser, candidate) pair view, drop self and NA/NaN, take the
                // first minimum per chooser, output ordered by chooser `.id`
                let subs: Vec<usize> = (0..n).filter(|&i| elig[i]).collect();
                let cands: Vec<usize> = (0..n).filter(|&i| among[i]).collect();
                if subs.is_empty() || cands.is_empty() {
                    return Ok(Some(()));
                }
                let ns = subs.len();
                let nc = cands.len();
                let nv = ns * nc;
                let mut si = Vec::with_capacity(nv);
                let mut ci = Vec::with_capacity(nv);
                for &s in &subs {
                    for &c in &cands {
                        si.push(s);
                        ci.push(c);
                    }
                }
                let mut cins: Vec<Vals> = Vec::with_capacity(cost_cols.len() + cost_rest.len());
                for (vk, v) in &cost_cols {
                    match vk {
                        0 => cins.push(tidyabm_core::expr::take(
                            v.as_ref().ok_or_else(|| bad("cost col"))?,
                            &ci,
                        )),
                        1 => cins.push(tidyabm_core::expr::take(
                            v.as_ref().ok_or_else(|| bad("cost own col"))?,
                            &si,
                        )),
                        2 => cins.push(Vals::Int(std::borrow::Cow::Owned(
                            si.iter().map(|&s| ids[s]).collect(),
                        ))),
                        3 => {
                            let (cx, cy) = cost_xy.as_ref().ok_or_else(|| bad("cost xy"))?;
                            let dv: Vec<f64> = si
                                .iter()
                                .zip(&ci)
                                .map(|(&s, &c)| {
                                    space_dist_pair(
                                        cx[c],
                                        cy.as_ref().map(|y| y[c]),
                                        cx[s],
                                        cy.as_ref().map(|y| y[s]),
                                        &mt.dims,
                                        &mt.torus,
                                    )
                                })
                                .collect();
                            cins.push(Vals::Dbl(std::borrow::Cow::Owned(dv)));
                        }
                        _ => return Err(bad("cost input kind")),
                    }
                }
                cins.extend(cost_rest.iter().cloned());
                let mut ev = expr::Evaluator::new(Some(r));
                // SAFETY: the cost program is kept alive by the plan's descriptor.
                let prog = unsafe { &*cost_prog };
                let val = match ev.eval(prog, 0, &cins, nv)? {
                    Ok(v) => recycle(v, nv),
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                };
                let costs: Vec<f64> = match &val {
                    Vals::Dbl(x) => x.to_vec(),
                    Vals::Int(x) => x
                        .iter()
                        .map(|&v| if v == NA_INT { f64::NAN } else { f64::from(v) })
                        .collect(),
                    // R aborts `tidyABM_bad_cost` for logical / character
                    Vals::Lgl(_) | Vals::Str(_) => return Ok(None),
                };
                let mut picked: Vec<(i32, i32, f64)> = Vec::with_capacity(ns);
                for (a, &s) in subs.iter().enumerate() {
                    let sid = ids[s];
                    let base = a * nc;
                    let mut best: Option<(f64, i32)> = None;
                    for (b, &c) in cands.iter().enumerate() {
                        let cid = ids[c];
                        if sid == cid {
                            continue;
                        }
                        let v = costs[base + b];
                        if v.is_nan() {
                            continue;
                        }
                        if best.map_or(true, |(m, _)| v < m) {
                            best = Some((v, cid));
                        }
                    }
                    if let Some((bv, cid)) = best {
                        picked.push((sid, cid, bv));
                    }
                }
                picked.sort_by_key(|&(sid, _, _)| sid);
                for (sid, cid, bv) in picked {
                    out_id.push(sid);
                    out_partner.push(cid);
                    out_cost.push(bv);
                }
                out_gid = (1..=out_id.len() as i32).collect();
            }
            4 => {
                // match_network(): each eligible agent's edge partners, the edge
                // list read both ways round and shuffled, the first per agent
                let Some(ei) = find_str(st, b"edges")? else {
                    return Ok(Some(()));
                };
                let e = elt(st, ei);
                if e == rapi_nil() || rows(e).unwrap_or(0) == 0 {
                    return Ok(Some(()));
                }
                let ecol = |nm: &[u8]| -> savvy::Result<Option<&[i32]>> {
                    match find_str(e, nm)? {
                        Some(j) => store::numbers_of::<i32>(elt(e, j), INTSXP),
                        None => Ok(None),
                    }
                };
                let (Some(from), Some(to)) = (ecol(b"from")?, ecol(b"to")?) else {
                    return Ok(None);
                };
                let inpool = IdIndex::new(&pool);
                let mut id: Vec<i32> = from.iter().chain(to.iter()).copied().collect();
                let mut nbr: Vec<i32> = to.iter().chain(from.iter()).copied().collect();
                let keep: Vec<bool> = (0..id.len())
                    .map(|i| inpool.get(id[i]).is_some() && row_of.get(nbr[i]).is_some())
                    .collect();
                id = id
                    .iter()
                    .zip(&keep)
                    .filter(|(_, &k)| k)
                    .map(|(&v, _)| v)
                    .collect();
                nbr = nbr
                    .iter()
                    .zip(&keep)
                    .filter(|(_, &k)| k)
                    .map(|(&v, _)| v)
                    .collect();
                if id.is_empty() {
                    return Ok(Some(()));
                }
                let o = tidyabm_core::sample::sample_int(r, id.len(), id.len(), false)
                    .map_err(|e| bad(&format!("network match: {e}")))?;
                let mut seen = std::collections::HashSet::new();
                for &k in &o {
                    let (a, b) = (id[k as usize - 1], nbr[k as usize - 1]);
                    if seen.insert(a) {
                        out_id.push(a);
                        out_partner.push(b);
                    }
                }
                out_gid = (1..=out_id.len() as i32).collect();
            }
            _ => {
                let side = by_cols.first().ok_or_else(|| bad("no side"))?;
                match &dot_by {
                    None => {
                        // match_opposite(): the sides among the agents taking part
                        let take: Vec<usize> = (0..n).filter(|&i| elig[i]).collect();
                        let vals: Vec<Side> =
                            take.iter().filter_map(|&i| side_at(side, i)).collect();
                        let Some(two) = two_sides(&vals) else {
                            return Ok(None);
                        };
                        let Some((v1, v2)) = two else {
                            return Ok(Some(()));
                        };
                        let pick = |v: Side| -> Vec<i32> {
                            take.iter()
                                .filter(|&&i| side_at(side, i).is_some_and(|s| same_side(s, v)))
                                .map(|&i| ids[i])
                                .collect()
                        };
                        let (mut g1, mut g2) = (pick(v1), pick(v2));
                        shuffle(r, &mut g1)?;
                        shuffle(r, &mut g2)?;
                        let k = g1.len().min(g2.len());
                        match &role_c {
                            None => pair2(
                                &g1[..k],
                                &g2[..k],
                                0,
                                &mut out_id,
                                &mut out_partner,
                                &mut out_gid,
                            ),
                            Some(rc) => {
                                let (ka, kb, ra, rb) =
                                    assign_roles(r, rc, &mt.roles, &g1[..k], &g2[..k], &row_of)?;
                                pair2(&ka, &kb, 0, &mut out_id, &mut out_partner, &mut out_gid);
                                out_role.extend(ra);
                                out_role.extend(rb);
                            }
                        }
                    }
                    Some(key) => {
                        let mut used_int_fast = false;
                        if let Vals::Int(kx) = key {
                            let mut u: Vec<Side> = Vec::with_capacity(3);
                            let mut min_k = i32::MAX;
                            let mut max_k = i32::MIN;
                            let mut m_elig = 0usize;
                            let mut many_sides = false;
                            for i in 0..n {
                                if !elig[i] || kx[i] == NA_INT {
                                    continue;
                                }
                                let Some(s) = side_at(side, i) else {
                                    continue;
                                };
                                m_elig += 1;
                                if kx[i] < min_k {
                                    min_k = kx[i];
                                }
                                if kx[i] > max_k {
                                    max_k = kx[i];
                                }
                                if !u.iter().any(|a| match (a, s) {
                                    (Side::D(p), Side::D(q)) => *p == q,
                                    (p, q) => *p == q,
                                }) {
                                    u.push(s);
                                    if u.len() > 2 {
                                        many_sides = true;
                                        break;
                                    }
                                }
                            }
                            if !many_sides && (m_elig == 0 || u.len() < 2) {
                                used_int_fast = true;
                            } else if !many_sides
                                && u.len() == 2
                                && (i64::from(max_k) - i64::from(min_k)) <= 131_072
                            {
                                let Some(two) = two_sides(&u) else {
                                    return Ok(None);
                                };
                                let Some((v1, _v2)) = two else {
                                    return Ok(Some(()));
                                };
                                used_int_fast = true;
                                let span = (i64::from(max_k) - i64::from(min_k) + 1) as usize;
                                let mut c0 = vec![0u32; span];
                                let mut c1 = vec![0u32; span];
                                let mut first0 = vec![0i32; span];
                                let mut first1 = vec![0i32; span];
                                let mut both_buckets: Vec<usize> = Vec::new();
                                for i in 0..n {
                                    if !elig[i] || kx[i] == NA_INT {
                                        continue;
                                    }
                                    let Some(s) = side_at(side, i) else {
                                        continue;
                                    };
                                    let b = (i64::from(kx[i]) - i64::from(min_k)) as usize;
                                    if same_side(s, v1) {
                                        if c0[b] == 0 {
                                            first0[b] = ids[i];
                                            if c1[b] > 0 {
                                                both_buckets.push(b);
                                            }
                                        }
                                        c0[b] += 1;
                                    } else {
                                        if c1[b] == 0 {
                                            first1[b] = ids[i];
                                            if c0[b] > 0 {
                                                both_buckets.push(b);
                                            }
                                        }
                                        c1[b] += 1;
                                    }
                                }
                                if !both_buckets.is_empty() {
                                    if both_buckets.len() * 8 < span {
                                        both_buckets.sort_unstable();
                                    } else {
                                        both_buckets.clear();
                                        for b in 0..span {
                                            if c0[b] > 0 && c1[b] > 0 {
                                                both_buckets.push(b);
                                            }
                                        }
                                    }
                                    let any_multi =
                                        both_buckets.iter().any(|&b| c0[b] > 1 || c1[b] > 1);
                                    let mut multi_pos: Vec<u32> = Vec::new();
                                    let mut start0: Vec<usize> = Vec::new();
                                    let mut start1: Vec<usize> = Vec::new();
                                    let mut csr0: Vec<i32> = Vec::new();
                                    let mut csr1: Vec<i32> = Vec::new();
                                    if any_multi {
                                        multi_pos.resize(span, u32::MAX);
                                        let mut tot0 = 0usize;
                                        let mut tot1 = 0usize;
                                        let mut nm = 0u32;
                                        for &b in &both_buckets {
                                            if c0[b] > 1 || c1[b] > 1 {
                                                multi_pos[b] = nm;
                                                nm += 1;
                                                start0.push(tot0);
                                                start1.push(tot1);
                                                tot0 += c0[b] as usize;
                                                tot1 += c1[b] as usize;
                                            }
                                        }
                                        start0.push(tot0);
                                        start1.push(tot1);
                                        csr0.resize(tot0, 0);
                                        csr1.resize(tot1, 0);
                                        let mut cur0 = start0[..nm as usize].to_vec();
                                        let mut cur1 = start1[..nm as usize].to_vec();
                                        for i in 0..n {
                                            if !elig[i] || kx[i] == NA_INT {
                                                continue;
                                            }
                                            let Some(s) = side_at(side, i) else {
                                                continue;
                                            };
                                            let b = (i64::from(kx[i]) - i64::from(min_k)) as usize;
                                            let mp = multi_pos[b];
                                            if mp == u32::MAX {
                                                continue;
                                            }
                                            let m = mp as usize;
                                            if same_side(s, v1) {
                                                csr0[cur0[m]] = ids[i];
                                                cur0[m] += 1;
                                            } else {
                                                csr1[cur1[m]] = ids[i];
                                                cur1[m] += 1;
                                            }
                                        }
                                    }
                                    let mut off = 0i32;
                                    let (mut g1, mut g2): (Vec<i32>, Vec<i32>) =
                                        (Vec::new(), Vec::new());
                                    for &b in &both_buckets {
                                        if c0[b] == 1 && c1[b] == 1 {
                                            out_id.push(first0[b]);
                                            out_id.push(first1[b]);
                                            out_partner.push(first1[b]);
                                            out_partner.push(first0[b]);
                                            off += 1;
                                            out_gid.push(off);
                                            out_gid.push(off);
                                        } else {
                                            let m = multi_pos[b] as usize;
                                            g1.clear();
                                            g1.extend_from_slice(&csr0[start0[m]..start0[m + 1]]);
                                            g2.clear();
                                            g2.extend_from_slice(&csr1[start1[m]..start1[m + 1]]);
                                            shuffle(r, &mut g1)?;
                                            shuffle(r, &mut g2)?;
                                            let k = g1.len().min(g2.len());
                                            pair2(
                                                &g1[..k],
                                                &g2[..k],
                                                off,
                                                &mut out_id,
                                                &mut out_partner,
                                                &mut out_gid,
                                            );
                                            off += k as i32;
                                        }
                                    }
                                }
                            }
                        }
                        if !used_int_fast {
                            // match_by_opposite(): partitions by a number key, in key order
                            let keys: Vec<Option<f64>> = (0..n)
                                .map(|i| match key {
                                    Vals::Int(x) => (x[i] != NA_INT).then_some(f64::from(x[i])),
                                    Vals::Dbl(x) => (!x[i].is_nan()).then_some(x[i]),
                                    _ => None,
                                })
                                .collect();
                            if !matches!(key, Vals::Int(_) | Vals::Dbl(_)) {
                                return Ok(None);
                            }
                            let mut rows: Vec<usize> = (0..n)
                                .filter(|&i| {
                                    elig[i] && keys[i].is_some() && side_at(side, i).is_some()
                                })
                                .collect();
                            // partitions in key order, each one's rows in their order (a
                            // stable sort; 0 and -0 are one key, as R partitions them)
                            let kv = |i: usize| keys[i].unwrap_or(0.0);
                            rows.sort_by(|&a, &b| {
                                kv(a)
                                    .partial_cmp(&kv(b))
                                    .unwrap_or(std::cmp::Ordering::Equal)
                            });
                            // first every partition's sides (more than two: decline before
                            // any draw), then the draws, partition by partition
                            let mut todo: Vec<(usize, usize, Side, Side)> = Vec::new();
                            let mut vals: Vec<Side> = Vec::new();
                            let mut a = 0;
                            while a < rows.len() {
                                let mut b = a + 1;
                                while b < rows.len() && kv(rows[b]) == kv(rows[a]) {
                                    b += 1;
                                }
                                // one row has one side
                                if b - a >= 2 {
                                    vals.clear();
                                    vals.extend(
                                        rows[a..b].iter().filter_map(|&i| side_at(side, i)),
                                    );
                                    let Some(two) = two_sides(&vals) else {
                                        return Ok(None);
                                    };
                                    if let Some((v1, v2)) = two {
                                        todo.push((a, b, v1, v2));
                                    }
                                }
                                a = b;
                            }
                            let mut off = 0i32;
                            let (mut g1, mut g2): (Vec<i32>, Vec<i32>) = (Vec::new(), Vec::new());
                            for (a, b, v1, v2) in todo {
                                let loc = &rows[a..b];
                                let pick = |v: Side, g: &mut Vec<i32>| {
                                    g.clear();
                                    g.extend(
                                        loc.iter()
                                            .filter(|&&i| {
                                                side_at(side, i).is_some_and(|s| same_side(s, v))
                                            })
                                            .map(|&i| ids[i]),
                                    );
                                };
                                pick(v1, &mut g1);
                                pick(v2, &mut g2);
                                shuffle(r, &mut g1)?;
                                shuffle(r, &mut g2)?;
                                let k = g1.len().min(g2.len());
                                pair2(
                                    &g1[..k],
                                    &g2[..k],
                                    off,
                                    &mut out_id,
                                    &mut out_partner,
                                    &mut out_gid,
                                );
                                off += k as i32;
                            }
                        }
                    }
                }
            }
        }
        Ok(Some(()))
    });
    if res?.is_none() {
        return decline("sides that are not two plain values");
    }
    let index = IdIndex::new(&out_id);
    let mut role_keep = Vec::new();
    if !out_role.is_empty() {
        for &r in &mt.roles {
            role_keep.push(keep(r)?);
        }
    }
    Ok(Some(NativeMatch {
        id: out_id,
        partner: out_partner,
        role: out_role,
        _role_keep: role_keep,
        gid: out_gid,
        cost: if mt.pair == 5 || mt.pair == 6 {
            Some(out_cost)
        } else {
            None
        },
        size: mt.size_n as i32,
        index,
        r_obj: None,
    }))
}

/// Standalone `abm_match()` returning `state$match <- list(match = <table>, size = <size>)`.
pub(super) fn exec_match(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    let Some(mut nm) = exec_match_native(plan, st)? else {
        return Ok(None);
    };
    let m = nm.r_object()?;
    let key = cached_char(|s| s.match_ch.get(), c"match")?;
    Ok(Some(set_named(st, key.get(), m)?))
}

/// [assign_roles()] for pairs `(a[i], b[i])`: `a` takes the first role where
/// its first condition and `b`'s second hold, else the second role where the
/// reverse holds (a pair where both do flips a fair coin, `runif(n) < 0.5`,
/// drawn for those pairs in order); pairs where neither holds are dropped.
/// Returns the kept `a`, `b` and their roles.
#[allow(clippy::type_complexity)]
fn assign_roles(
    r: &mut crate::rng::RRng,
    rc: &(Vec<bool>, Vec<bool>),
    names: &[SEXP],
    a: &[i32],
    b: &[i32],
    row_of: &IdIndex,
) -> savvy::Result<(Vec<i32>, Vec<i32>, Vec<SEXP>, Vec<SEXP>)> {
    let at = |id: &i32| row_of.get(*id).ok_or_else(|| bad("role: unknown id"));
    let (c1, c2) = rc;
    let mut ab = Vec::with_capacity(a.len());
    let mut ba = Vec::with_capacity(a.len());
    for (x, y) in a.iter().zip(b) {
        let (i, j) = (at(x)?, at(y)?);
        ab.push(c1[i] && c2[j]);
        ba.push(c1[j] && c2[i]);
    }
    let both: Vec<usize> = (0..a.len()).filter(|&k| ab[k] && ba[k]).collect();
    if !both.is_empty() {
        let mut u = vec![0.0; both.len()];
        r.fill(&mut u, crate::rng::Draw::Rmath2(rapi::Rf_runif, 0.0, 1.0))?;
        for (q, &k) in both.iter().enumerate() {
            if u[q] < 0.5 {
                ab[k] = false;
            }
        }
    }
    let (mut ka, mut kb, mut ra, mut rb) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
    for k in 0..a.len() {
        let (x, y) = if ab[k] {
            (names[0], names[1])
        } else if ba[k] {
            (names[1], names[0])
        } else {
            continue;
        };
        ka.push(a[k]);
        kb.push(b[k]);
        ra.push(x);
        rb.push(y);
    }
    Ok((ka, kb, ra, rb))
}
