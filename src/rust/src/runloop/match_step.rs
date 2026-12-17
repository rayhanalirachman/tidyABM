use super::*;

/// `x` reordered by `sample(x)` (R's `shuffle()`: a vector of one or none is
/// left alone): `sample.int(n)` without replacement drawn from R's generator.
pub(super) fn shuffle(r: &mut crate::rng::RRng, x: &mut Vec<i32>) -> savvy::Result<()> {
    if x.len() <= 1 {
        return Ok(());
    }
    if x.len() > i32::MAX as usize {
        return Err(bad("shuffle: vector too long"));
    }
    if x.len() as f64 > 1e7 {
        let idx = tidyabm_core::sample::sample_int(r, x.len(), x.len(), false)
            .map_err(|e| bad(&format!("shuffle: {e}")))?;
        *x = idx.iter().map(|&k| x[k as usize - 1]).collect();
        return Ok(());
    }
    r.shuffle_i32(x);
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
    Done(Box<NativeMatch>),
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

#[derive(Default)]
struct TwoGroupScratch {
    c_small: Vec<u32>,
    c_large: Vec<u32>,
    first_small: Vec<i32>,
    first_large: Vec<i32>,
    mp_small: Vec<u32>,
    mp_large: Vec<u32>,
    small_buckets: Vec<usize>,
    both_buckets: Vec<usize>,
    start_small: Vec<usize>,
    start_large: Vec<usize>,
    csr_small: Vec<i32>,
    csr_large: Vec<i32>,
    g1: Vec<i32>,
    g2: Vec<i32>,
}

thread_local! {
    static TWO_GROUP_SCRATCH: std::cell::RefCell<TwoGroupScratch> =
        std::cell::RefCell::new(TwoGroupScratch::default());
}

struct TwoGroupScratchGuard<'a> {
    s: &'a mut TwoGroupScratch,
    mp_small_dirty: bool,
    mp_large_dirty: bool,
}

impl Drop for TwoGroupScratchGuard<'_> {
    fn drop(&mut self) {
        for &b in &self.s.small_buckets {
            self.s.c_small[b] = 0;
            self.s.c_large[b] = 0;
        }
        if self.mp_small_dirty {
            for &b in &self.s.both_buckets {
                self.s.mp_small[b] = u32::MAX;
            }
        }
        if self.mp_large_dirty {
            for &b in &self.s.both_buckets {
                self.s.mp_large[b] = u32::MAX;
            }
        }
        self.s.small_buckets.clear();
        self.s.both_buckets.clear();
        self.s.start_small.clear();
        self.s.start_large.clear();
    }
}

enum NetCsrIndex {
    Dense { min_id: i32, offsets: Vec<u32> },
    Sparse(std::collections::HashMap<i32, (u32, u32)>),
}

/// 1-slot cached undirected CSR for `abm_match(pair = "network")` under fast RNG.
/// Preserves exact edge multiplicities and self-loops (both `(u, v)` and `(v, u)`).
struct NetCsr {
    from_sexp: usize,
    to_sexp: usize,
    n_edges: usize,
    _keep_from: H,
    _keep_to: H,
    min_id: i32,
    max_id: i32,
    index: NetCsrIndex,
    nbrs: Vec<i32>,
}

thread_local! {
    static NET_CSR_CACHE: std::cell::RefCell<Option<NetCsr>> =
        const { std::cell::RefCell::new(None) };
}

/// Release any cached network CSR handles when a `RunLoop::run` exits so no `H`
/// survives to R process shutdown.
pub(super) fn clear_net_csr_cache() {
    NET_CSR_CACHE.with(|cell| *cell.borrow_mut() = None);
}

impl NetCsr {
    fn build(
        from_sexp: SEXP,
        to_sexp: SEXP,
        from: &[i32],
        to: &[i32],
    ) -> savvy::Result<Option<Self>> {
        use tidyabm_core::sample::NA_INT;
        let mut min_id = i32::MAX;
        let mut max_id = i32::MIN;
        let mut valid_edges = 0usize;
        for (&u, &v) in from.iter().zip(to) {
            if u == NA_INT || v == NA_INT {
                continue;
            }
            valid_edges += 1;
            min_id = min_id.min(u).min(v);
            max_id = max_id.max(u).max(v);
        }
        let Some(twice_valid) = valid_edges
            .checked_mul(2)
            .filter(|&m| u32::try_from(m).is_ok())
        else {
            return Ok(None);
        };
        // Keep SEXPs alive and un-privatise so GC never reuses their addresses
        // and no native step mutates them in place while cached.
        let keep_from = keep(from_sexp)?;
        let keep_to = keep(to_sexp)?;
        private_remove(from_sexp);
        private_remove(to_sexp);
        if valid_edges == 0 {
            return Ok(Some(Self {
                from_sexp: from_sexp as usize,
                to_sexp: to_sexp as usize,
                n_edges: from.len(),
                _keep_from: keep_from,
                _keep_to: keep_to,
                min_id: 0,
                max_id: -1,
                index: NetCsrIndex::Dense {
                    min_id: 0,
                    offsets: vec![0],
                },
                nbrs: Vec::new(),
            }));
        }
        let span_i64 = i64::from(max_id) - i64::from(min_id) + 1;
        let dense_ok = usize::try_from(span_i64).is_ok_and(|s| {
            s <= valid_edges.saturating_mul(4).saturating_add(4096) && s <= 16_777_216
        });
        let (index, nbrs) = if dense_ok {
            let span = span_i64 as usize;
            let mut offsets = vec![0u32; span + 1];
            for (&u, &v) in from.iter().zip(to) {
                if u == NA_INT || v == NA_INT {
                    continue;
                }
                offsets[(i64::from(u) - i64::from(min_id)) as usize + 1] += 1;
                offsets[(i64::from(v) - i64::from(min_id)) as usize + 1] += 1;
            }
            let mut acc = 0u32;
            for o in &mut offsets {
                acc += *o;
                *o = acc;
            }
            let mut cursor = offsets[..span].to_vec();
            let mut nbrs = vec![0i32; twice_valid];
            for (&u, &v) in from.iter().zip(to) {
                if u == NA_INT || v == NA_INT {
                    continue;
                }
                let su = (i64::from(u) - i64::from(min_id)) as usize;
                let sv = (i64::from(v) - i64::from(min_id)) as usize;
                nbrs[cursor[su] as usize] = v;
                cursor[su] += 1;
                nbrs[cursor[sv] as usize] = u;
                cursor[sv] += 1;
            }
            (NetCsrIndex::Dense { min_id, offsets }, nbrs)
        } else {
            let mut deg: std::collections::HashMap<i32, u32> = std::collections::HashMap::new();
            for (&u, &v) in from.iter().zip(to) {
                if u == NA_INT || v == NA_INT {
                    continue;
                }
                *deg.entry(u).or_insert(0) += 1;
                *deg.entry(v).or_insert(0) += 1;
            }
            let mut map: std::collections::HashMap<i32, (u32, u32)> =
                std::collections::HashMap::with_capacity(deg.len());
            let mut cur: std::collections::HashMap<i32, u32> =
                std::collections::HashMap::with_capacity(deg.len());
            let mut pos = 0u32;
            for (id, d) in deg {
                map.insert(id, (pos, d));
                cur.insert(id, pos);
                pos += d;
            }
            let mut nbrs = vec![0i32; twice_valid];
            for (&u, &v) in from.iter().zip(to) {
                if u == NA_INT || v == NA_INT {
                    continue;
                }
                let pu = cur.get_mut(&u).expect("node inserted");
                nbrs[*pu as usize] = v;
                *pu += 1;
                let pv = cur.get_mut(&v).expect("node inserted");
                nbrs[*pv as usize] = u;
                *pv += 1;
            }
            (NetCsrIndex::Sparse(map), nbrs)
        };
        Ok(Some(Self {
            from_sexp: from_sexp as usize,
            to_sexp: to_sexp as usize,
            n_edges: from.len(),
            _keep_from: keep_from,
            _keep_to: keep_to,
            min_id,
            max_id,
            index,
            nbrs,
        }))
    }

    #[inline]
    fn neighbours(&self, id: i32) -> &[i32] {
        match &self.index {
            NetCsrIndex::Dense { min_id, offsets } => {
                if id < *min_id {
                    return &[];
                }
                let slot = (i64::from(id) - i64::from(*min_id)) as usize;
                if slot + 1 >= offsets.len() {
                    return &[];
                }
                &self.nbrs[offsets[slot] as usize..offsets[slot + 1] as usize]
            }
            NetCsrIndex::Sparse(map) => match map.get(&id) {
                Some(&(start, len)) => &self.nbrs[start as usize..(start + len) as usize],
                None => &[],
            },
        }
    }
}

struct FastBitDraws<'a> {
    r: &'a mut crate::rng::RRng,
    buf: [u64; 64],
    pos: usize,
    cap: usize,
}

impl<'a> FastBitDraws<'a> {
    fn new(r: &'a mut crate::rng::RRng, n_hint: usize) -> Self {
        let words = n_hint.div_ceil(2).clamp(1, 64);
        let cap = words * 2;
        Self {
            r,
            buf: [0u64; 64],
            pos: cap,
            cap,
        }
    }

    #[inline(always)]
    fn next_u32(&mut self) -> u32 {
        if self.pos >= self.cap {
            let ok = self.r.fill_bits(&mut self.buf[..self.cap >> 1]);
            debug_assert!(ok);
            self.pos = 0;
        }
        let w = self.buf[self.pos >> 1];
        let v = if self.pos & 1 == 0 {
            w as u32
        } else {
            (w >> 32) as u32
        };
        self.pos += 1;
        v
    }

    /// Unbiased uniform integer in `0..n` (`n >= 2`), Lemire's multiply-shift with rejection.
    #[inline(always)]
    fn index(&mut self, n: u32) -> usize {
        let n64 = u64::from(n);
        let mut m = u64::from(self.next_u32()) * n64;
        if (m as u32) < n {
            let floor = n.wrapping_neg() % n;
            while (m as u32) < floor {
                m = u64::from(self.next_u32()) * n64;
            }
        }
        (m >> 32) as usize
    }
}

/// Fast-RNG per-agent uniform network neighbour sampling over the cached CSR.
/// Returns `Ok(true)` if handled, `Ok(false)` to fall through to the general path.
#[allow(clippy::too_many_arguments)]
fn sample_network_fast(
    r: &mut crate::rng::RRng,
    from_sexp: SEXP,
    to_sexp: SEXP,
    from: &[i32],
    to: &[i32],
    pool: &[i32],
    n: usize,
    row_of: &IdIndex,
    out_id: &mut Vec<i32>,
    out_partner: &mut Vec<i32>,
) -> savvy::Result<bool> {
    let hit = NET_CSR_CACHE.with(|cell| {
        cell.borrow().as_ref().is_some_and(|c| {
            c.from_sexp == from_sexp as usize
                && c.to_sexp == to_sexp as usize
                && c.n_edges == from.len()
        })
    });
    if !hit {
        let Some(built) = NetCsr::build(from_sexp, to_sexp, from, to)? else {
            return Ok(false);
        };
        NET_CSR_CACHE.with(|cell| {
            *cell.borrow_mut() = Some(built);
        });
    }
    NET_CSR_CACHE.with(|cell| {
        let guard = cell.borrow();
        let csr = guard.as_ref().expect("network CSR cached");
        if csr.nbrs.is_empty() {
            return;
        }
        let all_nbrs_alive = match *row_of {
            IdIndex::Shift { min, len } if len > 0 => {
                csr.min_id >= min && i64::from(csr.max_id) < i64::from(min) + len as i64
            }
            _ => false,
        };
        out_id.reserve(pool.len());
        out_partner.reserve(pool.len());
        let mut draws = FastBitDraws::new(r, pool.len());
        if all_nbrs_alive {
            for &pid in pool {
                let nb = csr.neighbours(pid);
                let deg = nb.len();
                if deg == 0 {
                    continue;
                }
                let partner = if deg == 1 {
                    nb[0]
                } else {
                    nb[draws.index(deg as u32)]
                };
                out_id.push(pid);
                out_partner.push(partner);
            }
        } else {
            let mut seen = if matches!(row_of, IdIndex::Shift { .. }) {
                Vec::new()
            } else {
                vec![false; n]
            };
            let mut valid_buf: Vec<i32> = Vec::new();
            for &pid in pool {
                if !seen.is_empty() {
                    let Some(ri) = row_of.get(pid) else {
                        continue;
                    };
                    if std::mem::replace(&mut seen[ri], true) {
                        continue;
                    }
                }
                let nb = csr.neighbours(pid);
                if nb.is_empty() {
                    continue;
                }
                valid_buf.clear();
                for &y in nb {
                    if row_of.get(y).is_some() {
                        valid_buf.push(y);
                    }
                }
                let deg = valid_buf.len();
                if deg == 0 {
                    continue;
                }
                let partner = if deg == 1 {
                    valid_buf[0]
                } else {
                    valid_buf[draws.index(deg as u32)]
                };
                out_id.push(pid);
                out_partner.push(partner);
            }
        }
    });
    Ok(true)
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
    if idx_a == idx_b {
        return Ok(TwoGroupOutcome::Fallback);
    }
    let (idx_a, side_a, idx_b, side_b) = if idx_a < idx_b {
        (idx_a, &tg.sides[0], idx_b, &tg.sides[1])
    } else {
        (idx_b, &tg.sides[1], idx_a, &tg.sides[0])
    };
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
        index: Default::default(),
        agent_ids: Vec::new(),
        agent_id_keep: None,
        agent_mrow: Vec::new(),
        agent_prow: Vec::new(),
        agent_role: Vec::new(),
        agent_placed: false,
        two_group_matched: None,
        r_obj: None,
    };
    if side_a.kind == 0 || side_b.kind == 0 || n_a == 0 || n_b == 0 {
        return Ok(TwoGroupOutcome::Done(Box::new(empty_match())));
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
    let need_scope = side_a.kind == 3 || side_b.kind == 3;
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
    let Some(elig_a) = eval_side_elig(side_a, g_a, na_list, n_a)? else {
        return Ok(TwoGroupOutcome::Fallback);
    };
    let Some(elig_b) = eval_side_elig(side_b, g_b, nb_list, n_b)? else {
        return Ok(TwoGroupOutcome::Fallback);
    };

    let a_is_v1 = bytes(side_a.group) < bytes(side_b.group);
    let (
        _n_small,
        key_small,
        ids_small,
        elig_small,
        small_is_side0,
        small_is_a,
        n_large,
        key_large,
        ids_large,
        elig_large,
    ) = if n_a <= n_b {
        (
            n_a, key_a, ids_a, elig_a, a_is_v1, true, n_b, key_b, ids_b, elig_b,
        )
    } else {
        (
            n_b, key_b, ids_b, elig_b, !a_is_v1, false, n_a, key_a, ids_a, elig_a,
        )
    };

    // Pass 1: scan only the smaller side to compute min_k..=max_k and exit early if empty
    let mut min_k = i32::MAX;
    let mut max_k = i32::MIN;
    let mut cnt_small = 0usize;
    for (i, &k) in key_small.iter().enumerate() {
        if k == NA_INT || !elig_small.at(i) {
            continue;
        }
        cnt_small += 1;
        if k < min_k {
            min_k = k;
        }
        if k > max_k {
            max_k = k;
        }
    }
    if cnt_small == 0 {
        return Ok(TwoGroupOutcome::Done(Box::new(empty_match())));
    }
    let span_i64 = i64::from(max_k) - i64::from(min_k);
    if span_i64 > 131_072 {
        return Ok(TwoGroupOutcome::Fallback);
    }
    let span = (span_i64 + 1) as usize;
    let large_is_identity = i32::try_from(n_large).is_ok_and(|nl| {
        nl >= 64
            && key_large[0] == 1
            && key_large[n_large - 1] == nl
            && key_large
                .iter()
                .enumerate()
                .fold(0, |acc, (i, &k)| acc | (k ^ (i as i32 + 1)))
                == 0
    });

    let mut out_id: Vec<i32> = Vec::new();
    let mut out_partner: Vec<i32> = Vec::new();
    let mut out_gid: Vec<i32> = Vec::new();
    let mut matched0: Vec<u32> = Vec::new();
    let mut matched1: Vec<u32> = Vec::new();
    TWO_GROUP_SCRATCH.with(|cell| -> savvy::Result<()> {
        let mut scratch = cell.borrow_mut();
        if scratch.c_small.len() < span {
            scratch.c_small.resize(span, 0);
            scratch.c_large.resize(span, 0);
        }
        if scratch.first_small.len() < span {
            scratch.first_small.resize(span, 0);
            scratch.first_large.resize(span, 0);
        }
        scratch.small_buckets.clear();
        scratch.both_buckets.clear();
        scratch.start_small.clear();
        scratch.start_large.clear();
        let mut guard = TwoGroupScratchGuard {
            s: &mut scratch,
            mp_small_dirty: false,
            mp_large_dirty: false,
        };

        // Pass 1b: count eligible agents on the smaller side into [0..span),
        // storing row indices in `first_small` so matched rows come for free.
        for (i, &k) in key_small.iter().enumerate() {
            if k == NA_INT || !elig_small.at(i) {
                continue;
            }
            let b = (i64::from(k) - i64::from(min_k)) as usize;
            if guard.s.c_small[b] == 0 {
                guard.s.first_small[b] = i as i32;
                guard.s.small_buckets.push(b);
            }
            guard.s.c_small[b] += 1;
        }

        // Pass 2: probe larger side only at keys populated by the smaller side
        if large_is_identity {
            let nl = n_large as i32;
            for &b in &guard.s.small_buckets {
                let k = min_k + b as i32;
                if k >= 1 && k <= nl {
                    let row = (k - 1) as usize;
                    if elig_large.at(row) {
                        guard.s.c_large[b] = 1;
                        guard.s.first_large[b] = row as i32;
                        guard.s.both_buckets.push(b);
                    }
                }
            }
        } else {
            for (i, &k) in key_large.iter().enumerate() {
                if k == NA_INT || k < min_k || k > max_k {
                    continue;
                }
                let b = (i64::from(k) - i64::from(min_k)) as usize;
                if guard.s.c_small[b] == 0 || !elig_large.at(i) {
                    continue;
                }
                if guard.s.c_large[b] == 0 {
                    guard.s.first_large[b] = i as i32;
                    guard.s.both_buckets.push(b);
                }
                guard.s.c_large[b] += 1;
            }
        }

        if guard.s.both_buckets.is_empty() {
            return Ok(());
        }
        if guard.s.both_buckets.len() * 8 < span {
            guard.s.both_buckets.sort_unstable();
        } else {
            guard.s.both_buckets.clear();
            for b in 0..span {
                if guard.s.c_small[b] > 0 && guard.s.c_large[b] > 0 {
                    guard.s.both_buckets.push(b);
                }
            }
        }

        let mut any_multi_small = false;
        let mut any_multi_large = false;
        let mut total_pairs = 0usize;
        for &b in &guard.s.both_buckets {
            let ns = guard.s.c_small[b];
            let nl = guard.s.c_large[b];
            any_multi_small |= ns > 1;
            any_multi_large |= nl > 1;
            total_pairs += ns.min(nl) as usize;
        }

        let fill_csr = |mp_tbl: &[u32],
                        starts: &[usize],
                        nm: usize,
                        key_s: &[i32],
                        elig_s: &GroupElig<'_>,
                        csr: &mut Vec<i32>,
                        tot: usize| {
            csr.resize(tot, 0);
            let mut cur = starts[..nm].to_vec();
            for (i, &k) in key_s.iter().enumerate() {
                if k == NA_INT || k < min_k || k > max_k || !elig_s.at(i) {
                    continue;
                }
                let b = (i64::from(k) - i64::from(min_k)) as usize;
                let mp = mp_tbl[b];
                if mp != u32::MAX {
                    let m = mp as usize;
                    csr[cur[m]] = i as i32;
                    cur[m] += 1;
                }
            }
        };

        if any_multi_small {
            if guard.s.mp_small.len() < span {
                guard.s.mp_small.resize(span, u32::MAX);
            }
            guard.mp_small_dirty = true;
            let mut tot = 0usize;
            let mut nm = 0usize;
            let s = &mut *guard.s;
            for &b in &s.both_buckets {
                if s.c_small[b] > 1 {
                    s.mp_small[b] = nm as u32;
                    nm += 1;
                    s.start_small.push(tot);
                    tot += s.c_small[b] as usize;
                }
            }
            s.start_small.push(tot);
            fill_csr(
                &s.mp_small,
                &s.start_small,
                nm,
                key_small,
                &elig_small,
                &mut s.csr_small,
                tot,
            );
        }
        if any_multi_large {
            if guard.s.mp_large.len() < span {
                guard.s.mp_large.resize(span, u32::MAX);
            }
            guard.mp_large_dirty = true;
            let mut tot = 0usize;
            let mut nm = 0usize;
            let s = &mut *guard.s;
            for &b in &s.both_buckets {
                if s.c_large[b] > 1 {
                    s.mp_large[b] = nm as u32;
                    nm += 1;
                    s.start_large.push(tot);
                    tot += s.c_large[b] as usize;
                }
            }
            s.start_large.push(tot);
            fill_csr(
                &s.mp_large,
                &s.start_large,
                nm,
                key_large,
                &elig_large,
                &mut s.csr_large,
                tot,
            );
        }

        out_id.reserve(total_pairs * 2);
        out_partner.reserve(total_pairs * 2);
        out_gid.reserve(total_pairs * 2);
        matched0.reserve(total_pairs);
        matched1.reserve(total_pairs);

        let s = &mut *guard.s;
        let (c0, c1, first0, first1, mp0, mp1, start0, start1, csr0, csr1, ids0, ids1) =
            if small_is_side0 {
                (
                    &s.c_small,
                    &s.c_large,
                    &s.first_small,
                    &s.first_large,
                    &s.mp_small,
                    &s.mp_large,
                    &s.start_small,
                    &s.start_large,
                    &s.csr_small,
                    &s.csr_large,
                    ids_small,
                    ids_large,
                )
            } else {
                (
                    &s.c_large,
                    &s.c_small,
                    &s.first_large,
                    &s.first_small,
                    &s.mp_large,
                    &s.mp_small,
                    &s.start_large,
                    &s.start_small,
                    &s.csr_large,
                    &s.csr_small,
                    ids_large,
                    ids_small,
                )
            };
        let both = &s.both_buckets;
        let g1 = &mut s.g1;
        let g2 = &mut s.g2;

        crate::rng::with_rng(|r| {
            let mut off = 0i32;
            for &b in both {
                let n0 = c0[b];
                let n1 = c1[b];
                if n0 == 1 && n1 == 1 {
                    let (r0, r1) = (first0[b] as usize, first1[b] as usize);
                    let (p0, p1) = (ids0[r0], ids1[r1]);
                    matched0.push(r0 as u32);
                    matched1.push(r1 as u32);
                    out_id.push(p0);
                    out_id.push(p1);
                    out_partner.push(p1);
                    out_partner.push(p0);
                    off += 1;
                    out_gid.push(off);
                    out_gid.push(off);
                } else if n0 == 1 {
                    let m1 = mp1[b] as usize;
                    g2.clear();
                    g2.extend_from_slice(&csr1[start1[m1]..start1[m1 + 1]]);
                    shuffle(r, g2)?;
                    let (r0, r1) = (first0[b] as usize, g2[0] as usize);
                    let (p0, p1) = (ids0[r0], ids1[r1]);
                    matched0.push(r0 as u32);
                    matched1.push(r1 as u32);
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
                    shuffle(r, g1)?;
                    let (r0, r1) = (g1[0] as usize, first1[b] as usize);
                    let (p0, p1) = (ids0[r0], ids1[r1]);
                    matched0.push(r0 as u32);
                    matched1.push(r1 as u32);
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
                    shuffle(r, g1)?;
                    shuffle(r, g2)?;
                    let k = g1.len().min(g2.len());
                    for &r0 in &g1[..k] {
                        matched0.push(r0 as u32);
                        out_id.push(ids0[r0 as usize]);
                    }
                    for &r1 in &g2[..k] {
                        matched1.push(r1 as u32);
                        out_id.push(ids1[r1 as usize]);
                    }
                    for &r1 in &g2[..k] {
                        out_partner.push(ids1[r1 as usize]);
                    }
                    for &r0 in &g1[..k] {
                        out_partner.push(ids0[r0 as usize]);
                    }
                    for _ in 0..2 {
                        out_gid.extend((1..=k as i32).map(|x| x + off));
                    }
                    off += k as i32;
                }
            }
            Ok(())
        })
    })?;
    let two_group_matched = if out_id.is_empty() {
        None
    } else {
        // Side 0 is `a` iff `small_is_side0 == small_is_a`.
        let (s0, s1) = if small_is_side0 == small_is_a {
            (sa_id, sb_id)
        } else {
            (sb_id, sa_id)
        };
        private_remove(s0);
        private_remove(s1);
        Some([(keep(s0)?, matched0), (keep(s1)?, matched1)])
    };
    Ok(TwoGroupOutcome::Done(Box::new(NativeMatch {
        id: out_id,
        partner: out_partner,
        role: Vec::new(),
        _role_keep: Vec::new(),
        gid: out_gid,
        cost: None,
        size: mt.size_n as i32,
        index: Default::default(),
        agent_ids: Vec::new(),
        agent_id_keep: None,
        agent_mrow: Vec::new(),
        agent_prow: Vec::new(),
        agent_role: Vec::new(),
        agent_placed: false,
        two_group_matched,
        r_obj: None,
    })))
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
            TwoGroupOutcome::Done(nm) => return Ok(Some(*nm)),
            TwoGroupOutcome::Decline(why) => return decline(why),
            TwoGroupOutcome::Fallback => {}
        }
    }
    let _active_hold: Option<List>;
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
                    index: Default::default(),
                    agent_ids: Vec::new(),
                    agent_id_keep: None,
                    agent_mrow: Vec::new(),
                    agent_prow: Vec::new(),
                    agent_role: Vec::new(),
                    agent_placed: false,
                    two_group_matched: None,
                    r_obj: None,
                }));
            }
            let gnames = names_of(all_groups)?;
            let mut sub = List::new(active.len())?;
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
    // `nearest` with `cost =`: prepare pair-view column inputs before RNG
    struct CostRelData<'a> {
        ef: &'a [i32],
        et: &'a [i32],
        val: Option<Vals<'a>>,
        back: bool,
    }
    let mut cost_prog: *const RxProgram = std::ptr::null();
    let mut cost_cols: Vec<(i32, Option<Vals<'_>>, Option<CostRelData<'_>>)> = Vec::new();
    let mut cost_rest: Vec<Vals> = Vec::new();
    let mut cost_xy: Option<(Vec<f64>, Option<Vec<f64>>)> = None;
    if (mt.pair == 6 || mt.pair == 7) && n > 0 {
        let gp2 = plan.groups.get(1).ok_or_else(|| bad("no cost program"))?;
        if gp2.prog.is_null() || gp2.wslot.len() != gp2.cols.len() {
            return Err(bad("malformed cost program"));
        }
        cost_prog = gp2.prog;
        for (j, &c) in gp2.cols.iter().enumerate() {
            let vk = gp2.wslot[j];
            if vk == 2 || vk == 3 {
                cost_cols.push((vk, None, None));
            } else if vk == 4 {
                let Some(sr) = mt
                    .cost_rels
                    .iter()
                    .find(|sr| sr.name == c || bytes(sr.name) == bytes(c))
                else {
                    return decline("cost relation spec missing");
                };
                let Some(ri) = find_str(st, b"relations")? else {
                    return decline("no relations for cost");
                };
                let rels_s = elt(st, ri);
                if rels_s == rapi_nil() {
                    return decline("no relations for cost");
                }
                let Some(rk) = find(names_of(rels_s)?, sr.rel) else {
                    return decline("cost relation not found");
                };
                let rel = elt(rels_s, rk);
                let Some(ei) = find_str(rel, b"edges")? else {
                    return decline("cost relation without edges");
                };
                let edges = elt(rel, ei);
                let (Some(fi_c), Some(ti_c)) = (find_str(edges, b"from")?, find_str(edges, b"to")?)
                else {
                    return decline("cost relation edges without from/to");
                };
                let (Some(ef), Some(et)) = (
                    store::numbers_of::<i32>(elt(edges, fi_c), INTSXP)?,
                    store::numbers_of::<i32>(elt(edges, ti_c), INTSXP)?,
                ) else {
                    return decline("cost relation edges not integer");
                };
                if ef.len() != et.len() {
                    return decline("cost relation malformed edges");
                }
                let val = if bytes(sr.col).is_empty() {
                    None
                } else {
                    let Some(ci) = find(names_of(edges)?, sr.col) else {
                        return decline("cost relation column not found");
                    };
                    let csexp = elt(edges, ci);
                    if !st_all_bare(&[csexp])? {
                        return decline("cost relation column with attributes");
                    }
                    let Some(ev) = expr::vals_of(csexp, false)? else {
                        return decline("cost relation column of unsupported type");
                    };
                    Some(ev)
                };
                cost_cols.push((
                    vk,
                    None,
                    Some(CostRelData {
                        ef,
                        et,
                        val,
                        back: sr.back,
                    }),
                ));
            } else {
                let Some(v) = stacked_pad(groups, c, &sizes)? else {
                    return decline("a cost column of another kind");
                };
                cost_cols.push((vk, Some(v), None));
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
    let pool: std::borrow::Cow<[i32]> = if elig.iter().all(|&e| e) {
        std::borrow::Cow::Borrowed(&ids[..])
    } else {
        (0..n)
            .filter(|&i| elig[i])
            .map(|i| ids[i])
            .collect::<Vec<_>>()
            .into()
    };
    let mut out_id: Vec<i32> = Vec::new();
    let mut out_partner: Vec<i32> = Vec::new();
    let mut out_gid: Vec<i32> = Vec::new();
    let mut out_role: Vec<SEXP> = Vec::new();
    let mut out_cost: Vec<f64> = Vec::new();
    // agent row by id (`match(ids, agents$.id)`), for roles and the network mode
    let row_of = IdIndex::new(&ids);
    let mut direct: Option<PairRows> = None;
    let mut agent_role: Vec<usize> = Vec::new();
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
    type ByParts = (Vec<usize>, Vec<(usize, usize)>);
    let dot_by_parts = |key: &Vals| -> Option<ByParts> {
        match key {
            Vals::Int(v) | Vals::Lgl(v) => {
                let mut rows: Vec<(i32, usize)> = v
                    .iter()
                    .enumerate()
                    .filter(|&(_, &k)| k != NA_INT)
                    .map(|(i, &k)| (k, i))
                    .collect();
                rows.sort_by_key(|&(k, _)| k);
                let mut order = Vec::with_capacity(rows.len());
                let mut runs = Vec::new();
                let mut i = 0;
                while i < rows.len() {
                    let k = rows[i].0;
                    let s = i;
                    while i < rows.len() && rows[i].0 == k {
                        order.push(rows[i].1);
                        i += 1;
                    }
                    runs.push((s, i));
                }
                Some((order, runs))
            }
            Vals::Dbl(v) => {
                let mut rows: Vec<(f64, usize)> = v
                    .iter()
                    .enumerate()
                    .filter(|&(_, &k)| !k.is_nan())
                    .map(|(i, &k)| (k, i))
                    .collect();
                rows.sort_by(|a, b| a.0.total_cmp(&b.0));
                let mut order = Vec::with_capacity(rows.len());
                let mut runs = Vec::new();
                let mut i = 0;
                while i < rows.len() {
                    let k = rows[i].0;
                    let s = i;
                    while i < rows.len() && rows[i].0 == k {
                        order.push(rows[i].1);
                        i += 1;
                    }
                    runs.push((s, i));
                }
                Some((order, runs))
            }
            Vals::Str(_) => None,
        }
    };
    let res: savvy::Result<Option<()>> = crate::rng::with_rng(|r| {
        match mt.pair {
            1 => {
                let size = mt.size_n;
                if let Some(key) = &dot_by {
                    if role_c.is_some() {
                        return Ok(None);
                    }
                    let Some((order, runs)) = dot_by_parts(key) else {
                        return Ok(None);
                    };
                    let mut p: Vec<i32> = Vec::new();
                    let mut off = 0i32;
                    for (s, e) in runs {
                        p.clear();
                        for &row in &order[s..e] {
                            if elig[row] {
                                p.push(ids[row]);
                            }
                        }
                        if p.len() < size {
                            continue;
                        }
                        shuffle(r, &mut p)?;
                        let full = p.len() / size;
                        p.truncate(full * size);
                        if size == 2 {
                            let half = p.len() / 2;
                            let mut a = Vec::with_capacity(half);
                            let mut b = Vec::with_capacity(half);
                            for ch in p.chunks_exact(2) {
                                a.push(ch[0]);
                                b.push(ch[1]);
                            }
                            pair2(&a, &b, off, &mut out_id, &mut out_partner, &mut out_gid);
                            off += half as i32;
                        } else {
                            out_partner.extend(std::iter::repeat(NA_INT).take(p.len()));
                            out_gid.extend((0..p.len()).map(|i| off + (i / size) as i32 + 1));
                            out_id.extend_from_slice(&p);
                            off += full as i32;
                        }
                    }
                } else {
                    let mut p = pool.into_owned();
                    shuffle(r, &mut p)?;
                    let full = p.len() / size;
                    p.truncate(full * size);
                    if size == 2 {
                        let code = match &role_c {
                            None => None,
                            Some(rc) => {
                                let pairs = p.chunks_exact(2).map(|c| (c[0], c[1]));
                                Some(role_codes(r, rc, pairs, p.len() / 2, &row_of)?)
                            }
                        };
                        let e =
                            emit_pairs(&p, code.as_deref().map(|c| (c, &mt.roles[..])), &row_of);
                        (out_id, out_partner, out_gid, out_role, direct, agent_role) =
                            (e.id, e.partner, e.gid, e.role, e.direct, e.agent_role);
                    } else {
                        out_partner = vec![NA_INT; p.len()];
                        out_gid = (0..p.len()).map(|i| (i / size) as i32 + 1).collect();
                        out_id = p;
                    }
                }
            }
            2 => {
                if let Some(key) = &dot_by {
                    if weight_vals.is_some() || rel_cands.is_some() || role_c.is_some() {
                        return Ok(None);
                    }
                    let Some((order, runs)) = dot_by_parts(key) else {
                        return Ok(None);
                    };
                    let mut pool_p: Vec<i32> = Vec::new();
                    let mut cands_p: Vec<i32> = Vec::new();
                    let mut draw_p: Vec<i32> = Vec::new();
                    let mut clash: Vec<usize> = Vec::new();
                    for (s, e) in runs {
                        pool_p.clear();
                        cands_p.clear();
                        for &row in &order[s..e] {
                            if elig[row] {
                                pool_p.push(ids[row]);
                            }
                            if among[row] {
                                cands_p.push(ids[row]);
                            }
                        }
                        if cands_p.len() <= 1 {
                            pool_p.retain(|x| !cands_p.contains(x));
                        }
                        if pool_p.is_empty() || cands_p.is_empty() {
                            continue;
                        }
                        let dn = cands_p.len() as f64;
                        draw_p.clear();
                        for _ in 0..pool_p.len() {
                            let k = tidyabm_core::sample::RDraws::unif_index(r, dn) as usize;
                            draw_p.push(cands_p[k]);
                        }
                        clash.clear();
                        for (j, (&d, &q)) in draw_p.iter().zip(&pool_p).enumerate() {
                            if d == q {
                                clash.push(j);
                            }
                        }
                        while !clash.is_empty() {
                            let mut next_clash = 0usize;
                            for i in 0..clash.len() {
                                let j = clash[i];
                                let k = tidyabm_core::sample::RDraws::unif_index(r, dn) as usize;
                                draw_p[j] = cands_p[k];
                                if draw_p[j] == pool_p[j] {
                                    clash[next_clash] = j;
                                    next_clash += 1;
                                }
                            }
                            clash.truncate(next_clash);
                        }
                        out_id.extend_from_slice(&pool_p);
                        out_partner.extend_from_slice(&draw_p);
                    }
                    if !out_id.is_empty() {
                        out_gid = (1..=out_id.len() as i32).collect();
                        direct = chooser_rows(&row_of, &out_id, &out_partner);
                    }
                    return Ok(Some(()));
                }
                // Draw 1 candidate with distinct positive weights (descending CDF,
                // matching R's `sample.int(k, 1L, prob = wi)`). Returns `None` on
                // tied positive weights so R's Shell-sort tie order is used.
                let sample_one_w = |r: &mut crate::rng::RRng,
                                    cands: &[usize],
                                    ws: &[f64],
                                    drawn: Option<f64>|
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
                    if !r.is_fast() && pos.windows(2).any(|pair| pair[0].0 == pair[1].0) {
                        return None;
                    }
                    let u = drawn.unwrap_or_else(|| tidyabm_core::sample::RDraws::unif(r));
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
                    let shared = if rel_cands.is_none() {
                        tidyabm_core::sample::SharedWeights::new(&all_cands, ws, r.is_fast())
                    } else {
                        None
                    };
                    for &pid in pool.iter() {
                        let mut drawn = None;
                        if let Some(sw) = &shared {
                            let me = row_of.get(pid).ok_or_else(|| bad("a chooser's row"))?;
                            if !sw.any(me) {
                                continue;
                            }
                            let u = tidyabm_core::sample::RDraws::unif(r);
                            if let Some(cr) = sw.pick(me, u) {
                                pk.push(pid);
                                dk.push(ids[cr]);
                                continue;
                            }
                            drawn = Some(u);
                        }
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
                        match sample_one_w(r, cands, ws, drawn) {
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
                    for &pid in pool.iter() {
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
                    let cands: std::borrow::Cow<[i32]> = if among.iter().all(|&a| a) {
                        std::borrow::Cow::Borrowed(&ids[..])
                    } else {
                        (0..n)
                            .filter(|&i| among[i])
                            .map(|i| ids[i])
                            .collect::<Vec<_>>()
                            .into()
                    };
                    if pool.is_empty() || cands.is_empty() {
                        return Ok(Some(()));
                    }
                    let mut p = pool;
                    if cands.len() <= 1 {
                        p.to_mut().retain(|x| !cands.contains(x));
                    }
                    if p.is_empty() {
                        return Ok(Some(()));
                    }
                    let dn = cands.len() as f64;
                    let draw: Vec<i32> = if let Some(cn) =
                        u32::try_from(cands.len()).ok().filter(|_| r.is_fast())
                    {
                        let mut ibuf = vec![0u32; p.len()];
                        r.fill_index_u32(&mut ibuf, cn);
                        let shift_min = match row_of {
                            IdIndex::Shift { min, .. } if cands.as_ptr() == ids.as_ptr() => {
                                Some(min)
                            }
                            _ => None,
                        };
                        let mut draw: Vec<i32> = if let Some(min) = shift_min {
                            ibuf.iter().map(|&u| min + u as i32).collect()
                        } else {
                            ibuf.iter().map(|&u| cands[u as usize]).collect()
                        };
                        let mut clash: Vec<u32> = Vec::new();
                        for (c, (d, q)) in draw.chunks(256).zip(p.chunks(256)).enumerate() {
                            if d.iter().zip(q).fold(false, |a, (x, y)| a | (x == y)) {
                                clash.extend(
                                    (0..d.len())
                                        .filter(|&j| d[j] == q[j])
                                        .map(|j| (c * 256 + j) as u32),
                                );
                            }
                        }
                        while !clash.is_empty() {
                            ibuf.truncate(clash.len());
                            r.fill_index_u32(&mut ibuf, cn);
                            if let Some(min) = shift_min {
                                for (&i, &u) in clash.iter().zip(&ibuf) {
                                    draw[i as usize] = min + u as i32;
                                }
                            } else {
                                for (&i, &u) in clash.iter().zip(&ibuf) {
                                    draw[i as usize] = cands[u as usize];
                                }
                            }
                            clash.retain(|&i| draw[i as usize] == p[i as usize]);
                        }
                        draw
                    } else {
                        let mut buf: Vec<f64> = vec![0.0; p.len()];
                        r.fill(&mut buf, crate::rng::Draw::Index(dn))?;
                        let mut draw: Vec<i32> = buf.iter().map(|&u| cands[u as usize]).collect();
                        let mut clash: Vec<u32> = Vec::new();
                        for (c, (d, q)) in draw.chunks(256).zip(p.chunks(256)).enumerate() {
                            if d.iter().zip(q).fold(false, |a, (x, y)| a | (x == y)) {
                                clash.extend(
                                    (0..d.len())
                                        .filter(|&j| d[j] == q[j])
                                        .map(|j| (c * 256 + j) as u32),
                                );
                            }
                        }
                        while !clash.is_empty() {
                            buf.truncate(clash.len());
                            r.fill(&mut buf, crate::rng::Draw::Index(dn))?;
                            for (&i, &u) in clash.iter().zip(&buf) {
                                draw[i as usize] = cands[u as usize];
                            }
                            clash.retain(|&i| draw[i as usize] == p[i as usize]);
                        }
                        draw
                    };
                    (p.into_owned(), draw)
                };
                match &role_c {
                    None => {
                        out_gid = (1..=p.len() as i32).collect();
                        direct = chooser_rows(&row_of, &p, &draw);
                        out_partner = draw;
                        out_id = p;
                    }
                    Some(rc) => {
                        let (ka, kb, ra, _) = assign_roles(r, rc, &mt.roles, &p, &draw, &row_of)?;
                        out_gid = (1..=ka.len() as i32).collect();
                        direct = chooser_rows(&row_of, &ka, &kb);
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
                let axes: Vec<tidyabm_core::nearest::Axis> = coords
                    .iter()
                    .enumerate()
                    .map(|(k, x)| tidyabm_core::nearest::Axis {
                        x,
                        wrap: (mt.use_torus && mt.torus.get(k).copied().unwrap_or(false))
                            .then(|| mt.dims[k]),
                    })
                    .collect();
                let found = tidyabm_core::nearest::nearest(&axes, &subs, &cands);
                for (&s, f) in subs.iter().zip(found) {
                    if let Some((c, d)) = f {
                        out_id.push(ids[s]);
                        out_partner.push(ids[c]);
                        out_cost.push(d.sqrt());
                    }
                }
                out_gid = (1..=out_id.len() as i32).collect();
            }
            6 => {
                // match_cheapest() — evaluate compiled `cost =` over the
                // (chooser, candidate) pair view, drop self and NA/NaN, take the
                // first minimum per chooser, output ordered by chooser `.id`
                let subs: Vec<usize> = (0..n).filter(|&i| elig[i]).collect();
                let cands: Vec<usize> = (0..n).filter(|&i| among[i]).collect();
                if subs.is_empty() || cands.is_empty() {
                    return Ok(Some(()));
                }
                let nc = cands.len();
                let mut picked: Vec<(i32, i32, f64)> = Vec::with_capacity(subs.len());
                // an elementwise cost some choosers at a time: the pairs of all of them
                // at once can be more than memory holds (a relation is spread over them all)
                let some = if mt.cost_ew && !cost_cols.iter().any(|(vk, _, _)| *vk == 4) {
                    (8192 / nc).max(1)
                } else {
                    subs.len()
                };
                for subs in subs.chunks(some) {
                    let nv = subs.len() * nc;
                    // the pairs' rows, chooser by chooser, for the inputs that need them
                    let wants =
                        |kinds: &[i32]| cost_cols.iter().any(|(vk, _, _)| kinds.contains(vk));
                    let mut si = Vec::new();
                    if wants(&[1, 2, 3]) {
                        si.reserve(nv);
                        subs.iter().for_each(|&s| si.resize(si.len() + nc, s));
                    }
                    let mut ci = Vec::new();
                    if wants(&[0, 3]) {
                        ci.reserve(nv);
                        subs.iter().for_each(|_| ci.extend_from_slice(&cands));
                    }
                    let mut sub_pos: Option<Vec<u32>> = None;
                    let mut cand_pos: Option<Vec<u32>> = None;
                    if cost_cols.iter().any(|(vk, _, _)| *vk == 4) {
                        let mut sp = vec![NO_ROW; n];
                        for (i, &s) in subs.iter().enumerate() {
                            sp[s] = i as u32;
                        }
                        let mut cp = vec![NO_ROW; n];
                        for (j, &c) in cands.iter().enumerate() {
                            cp[c] = j as u32;
                        }
                        sub_pos = Some(sp);
                        cand_pos = Some(cp);
                    }
                    let mut cins: Vec<Vals> = Vec::with_capacity(cost_cols.len() + cost_rest.len());
                    for (vk, v, rel) in &cost_cols {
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
                            4 => {
                                let rd = rel.as_ref().ok_or_else(|| bad("cost rel"))?;
                                let sp = sub_pos.as_ref().ok_or_else(|| bad("sub_pos"))?;
                                let cp = cand_pos.as_ref().ok_or_else(|| bad("cand_pos"))?;
                                // SAFETY: reading R statics.
                                let (na_real, na_str) =
                                    unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
                                let (from, to) = if rd.back {
                                    (&rd.et, &rd.ef)
                                } else {
                                    (&rd.ef, &rd.et)
                                };
                                // ids in a row are looked up without a search (`NA` is out of range)
                                let first = match row_of {
                                    IdIndex::Shift { min, .. } => Some(min),
                                    _ => None,
                                };
                                let place = |id: i32, at: &[u32]| {
                                    let p = match first {
                                        Some(min) => at.get(id.wrapping_sub(min) as u32 as usize),
                                        None => row_of.get(id).map(|s| &at[s]),
                                    };
                                    p.copied().filter(|&p| p != NO_ROW)
                                };
                                // the last tie of a pair stands
                                macro_rules! fill {
                                    ($ty:ident, $init:expr, $val:expr) => {{
                                        let mut out = vec![$init; nv];
                                        for (r, (&f, &t)) in from.iter().zip(to.iter()).enumerate()
                                        {
                                            let Some(s_i) = place(f, sp) else { continue };
                                            let Some(c_i) = place(t, cp) else { continue };
                                            out[s_i as usize * nc + c_i as usize] = $val(r);
                                        }
                                        Vals::$ty(std::borrow::Cow::Owned(out))
                                    }};
                                }
                                let out_v = match &rd.val {
                                    None => fill!(Lgl, 0i32, |_| 1),
                                    Some(Vals::Dbl(x)) => fill!(Dbl, na_real, |r: usize| x[r]),
                                    Some(Vals::Int(x)) => fill!(Int, NA_INT, |r: usize| x[r]),
                                    Some(Vals::Lgl(x)) => fill!(Lgl, NA_INT, |r: usize| x[r]),
                                    Some(Vals::Str(x)) => fill!(Str, na_str, |r: usize| x[r]),
                                };
                                cins.push(out_v);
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
                    let mut costs: Vec<f64> = match val {
                        Vals::Dbl(x) => x.into_owned(),
                        Vals::Int(x) => x
                            .iter()
                            .map(|&v| if v == NA_INT { f64::NAN } else { f64::from(v) })
                            .collect(),
                        // R aborts `tidyABM_bad_cost` for logical / character
                        Vals::Lgl(_) | Vals::Str(_) => return Ok(None),
                    };
                    for (row, &s) in costs.chunks_exact_mut(nc).zip(subs) {
                        // not itself (`cands` is in order)
                        if let Ok(own) = cands.binary_search(&s) {
                            row[own] = f64::NAN;
                        }
                        let (mut least, mut at) = (f64::INFINITY, usize::MAX);
                        for (b, &v) in row.iter().enumerate() {
                            if v < least {
                                (least, at) = (v, b);
                            }
                        }
                        // nothing below `Inf`: the first that is not missing, if any
                        let at = (at != usize::MAX)
                            .then_some(at)
                            .or_else(|| row.iter().position(|v| !v.is_nan()));
                        if let Some(at) = at {
                            picked.push((ids[s], ids[cands[at]], row[at]));
                        }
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
            8 => {
                // O(N) hash-bucketed `one_of` for `among = col == own_col [& .id != own_.id]`
                if pool.is_empty() || n == 0 || mt.by.is_empty() {
                    return Ok(Some(()));
                }
                let Some(col_v) = stacked_pad(groups, mt.by[0], &sizes)? else {
                    return Ok(None);
                };
                let mut picked = match &col_v {
                    Vals::Int(xs) | Vals::Lgl(xs) => {
                        one_of_same(xs, NA_INT, &ids, &pool, &row_of, r)
                    }
                    Vals::Str(xs) => {
                        // SAFETY: reading a static of R's.
                        let na_str = unsafe { rapi::R_NaString as usize };
                        one_of_same(xs, na_str, &ids, &pool, &row_of, r)
                    }
                    Vals::Dbl(_) => return Ok(None),
                };
                out_id.append(&mut picked.0);
                out_partner.append(&mut picked.1);
                out_gid = (1..=out_id.len() as i32).collect();
            }
            7 => {
                // `one_of` with per-chooser `among` program (own_<col>, .dist, etc.)
                if pool.is_empty() || n == 0 || cost_prog.is_null() {
                    return Ok(Some(()));
                }
                let prog = unsafe { &*cost_prog };
                // Spatial cell-bucket fast path when `among` has a scalar `.dist <= r` / `< r` bound
                let mut used_buckets = false;
                if mt.among_dist {
                    if let Some((cx, cy)) = cost_xy.as_ref() {
                        if !mt.dims.is_empty() && mt.dims[0].is_finite() && mt.dims[0] > 0.0 {
                            let mut rins: Vec<Vals> =
                                Vec::with_capacity(cost_cols.len() + cost_rest.len());
                            for _ in 0..cost_cols.len() {
                                rins.push(Vals::Dbl(std::borrow::Cow::Borrowed(&[0.0])));
                            }
                            rins.extend(cost_rest.iter().cloned());
                            let r_val = {
                                let mut ev = expr::Evaluator::new(None);
                                ev.eval(prog, 1, &rins, 1)?
                            };
                            let r_max = match r_val {
                                Ok(Vals::Dbl(v)) if v.len() == 1 => Some(v[0]),
                                Ok(Vals::Int(v))
                                    if v.len() == 1 && v[0] != tidyabm_core::sample::NA_INT =>
                                {
                                    Some(f64::from(v[0]))
                                }
                                _ => None,
                            };
                            if let Some(rmax) = r_max.filter(|v| v.is_finite() && *v >= 0.0) {
                                let cell_w = rmax.max(1e-9);
                                let lx = mt.dims[0];
                                let nx_f = (lx / cell_w).floor();
                                let is_2d = cy.is_some() && mt.dims.len() >= 2;
                                let ly = if is_2d { mt.dims[1] } else { 0.0 };
                                let ny_f = if is_2d { (ly / cell_w).floor() } else { 1.0 };
                                let tx = mt.torus.first().copied().unwrap_or(false);
                                let ty = mt.torus.get(1).copied().unwrap_or(false);
                                if (3.0..=1e6).contains(&nx_f)
                                    && (!is_2d || (3.0..=1e6).contains(&ny_f))
                                    && cx.iter().all(|v| v.is_finite())
                                    && cy
                                        .as_ref()
                                        .map_or(true, |y| y.iter().all(|v| v.is_finite()))
                                {
                                    let nx = nx_f as usize;
                                    let ny = ny_f as usize;
                                    let nc = nx.saturating_mul(ny);
                                    if nc > 0 && nc <= 4_000_000 {
                                        let bx_of = |x: f64| -> usize {
                                            let mut b = ((x / lx) * nx as f64).floor() as isize;
                                            if tx {
                                                b = b.rem_euclid(nx as isize);
                                            } else {
                                                b = b.clamp(0, nx as isize - 1);
                                            }
                                            b as usize
                                        };
                                        let by_of = |y: f64| -> usize {
                                            let mut b = ((y / ly) * ny as f64).floor() as isize;
                                            if ty {
                                                b = b.rem_euclid(ny as isize);
                                            } else {
                                                b = b.clamp(0, ny as isize - 1);
                                            }
                                            b as usize
                                        };
                                        let mut counts = vec![0u32; nc + 1];
                                        let mut bidx = Vec::with_capacity(n);
                                        if let Some(cyv) = cy.as_ref().filter(|_| is_2d) {
                                            for i in 0..n {
                                                let bi = bx_of(cx[i]) + by_of(cyv[i]) * nx;
                                                bidx.push(bi);
                                                counts[bi + 1] += 1;
                                            }
                                        } else {
                                            for &x in cx {
                                                let bi = bx_of(x);
                                                bidx.push(bi);
                                                counts[bi + 1] += 1;
                                            }
                                        }
                                        for c in 1..=nc {
                                            counts[c] += counts[c - 1];
                                        }
                                        let mut cur = counts[..nc].to_vec();
                                        let mut bucket_rows = vec![0usize; n];
                                        for (i, &bi) in bidx.iter().enumerate() {
                                            bucket_rows[cur[bi] as usize] = i;
                                            cur[bi] += 1;
                                        }
                                        let strict = mt.among_dist_strict;
                                        let mut cand_rows: Vec<usize> = Vec::new();
                                        let mut cand_dists: Vec<f64> = Vec::new();
                                        let mut cins: Vec<Vals> =
                                            Vec::with_capacity(cost_cols.len() + cost_rest.len());
                                        let mut cands_i: Vec<i32> = Vec::new();
                                        for &pid in pool.iter() {
                                            let Some(s) = row_of.get(pid) else {
                                                continue;
                                            };
                                            cand_rows.clear();
                                            let fx = cx[s];
                                            let bx0 = bx_of(fx) as isize;
                                            if let Some(cyv) = cy.as_ref().filter(|_| is_2d) {
                                                let fy = cyv[s];
                                                let by0 = by_of(fy) as isize;
                                                for dy in -1..=1 {
                                                    let by = if ty {
                                                        (by0 + dy).rem_euclid(ny as isize) as usize
                                                    } else if by0 + dy < 0
                                                        || by0 + dy >= ny as isize
                                                    {
                                                        continue;
                                                    } else {
                                                        (by0 + dy) as usize
                                                    };
                                                    for dx in -1..=1 {
                                                        let bx = if tx {
                                                            (bx0 + dx).rem_euclid(nx as isize)
                                                                as usize
                                                        } else if bx0 + dx < 0
                                                            || bx0 + dx >= nx as isize
                                                        {
                                                            continue;
                                                        } else {
                                                            (bx0 + dx) as usize
                                                        };
                                                        let bi = bx + by * nx;
                                                        let st_b = counts[bi] as usize;
                                                        let en_b = counts[bi + 1] as usize;
                                                        for &j in &bucket_rows[st_b..en_b] {
                                                            if ids[j] == pid {
                                                                continue;
                                                            }
                                                            let d = space_dist_pair(
                                                                cx[j],
                                                                Some(cyv[j]),
                                                                fx,
                                                                Some(fy),
                                                                &mt.dims,
                                                                &mt.torus,
                                                            );
                                                            let ok = if strict {
                                                                d < rmax
                                                            } else {
                                                                d <= rmax
                                                            };
                                                            if ok {
                                                                cand_rows.push(j);
                                                            }
                                                        }
                                                    }
                                                }
                                            } else {
                                                for dx in -1..=1 {
                                                    let bx = if tx {
                                                        (bx0 + dx).rem_euclid(nx as isize) as usize
                                                    } else if bx0 + dx < 0
                                                        || bx0 + dx >= nx as isize
                                                    {
                                                        continue;
                                                    } else {
                                                        (bx0 + dx) as usize
                                                    };
                                                    let st_b = counts[bx] as usize;
                                                    let en_b = counts[bx + 1] as usize;
                                                    for &j in &bucket_rows[st_b..en_b] {
                                                        if ids[j] == pid {
                                                            continue;
                                                        }
                                                        let d = space_dist_pair(
                                                            cx[j], None, fx, None, &mt.dims,
                                                            &mt.torus,
                                                        );
                                                        let ok = if strict {
                                                            d < rmax
                                                        } else {
                                                            d <= rmax
                                                        };
                                                        if ok {
                                                            cand_rows.push(j);
                                                        }
                                                    }
                                                }
                                            }
                                            if cand_rows.is_empty() {
                                                continue;
                                            }
                                            cand_rows.sort_unstable();
                                            if mt.among_dist_only {
                                                let pick = tidyabm_core::sample::RDraws::unif_index(
                                                    r,
                                                    cand_rows.len() as f64,
                                                )
                                                    as usize;
                                                out_id.push(pid);
                                                out_partner.push(ids[cand_rows[pick]]);
                                                continue;
                                            }
                                            let m = cand_rows.len();
                                            cins.clear();
                                            for (vk, v_opt, rel_opt) in &cost_cols {
                                                match *vk {
                                                    0 => {
                                                        let v = v_opt.as_ref().expect("among col");
                                                        cins.push(tidyabm_core::expr::take(
                                                            v, &cand_rows,
                                                        ));
                                                    }
                                                    1 => {
                                                        let v =
                                                            v_opt.as_ref().expect("among own col");
                                                        cins.push(tidyabm_core::expr::take(
                                                            v,
                                                            &[s],
                                                        ));
                                                    }
                                                    2 => {
                                                        cins.push(Vals::Int(
                                                            std::borrow::Cow::Owned(vec![pid]),
                                                        ));
                                                    }
                                                    3 => {
                                                        cand_dists.clear();
                                                        let fy = cy.as_ref().map(|y| y[s]);
                                                        for &j in &cand_rows {
                                                            cand_dists.push(space_dist_pair(
                                                                cx[j],
                                                                cy.as_ref().map(|y| y[j]),
                                                                fx,
                                                                fy,
                                                                &mt.dims,
                                                                &mt.torus,
                                                            ));
                                                        }
                                                        cins.push(Vals::Dbl(
                                                            std::borrow::Cow::Owned(
                                                                cand_dists.clone(),
                                                            ),
                                                        ));
                                                    }
                                                    _ => {
                                                        let _ = rel_opt;
                                                        return Ok(None);
                                                    }
                                                }
                                            }
                                            cins.extend(cost_rest.iter().cloned());
                                            let val = {
                                                let mut ev = expr::Evaluator::new(Some(r));
                                                match ev.eval(prog, 0, &cins, m)? {
                                                    Ok(v) => recycle(v, m),
                                                    Err(d) => {
                                                        expr::note_decline(&d);
                                                        return Ok(None);
                                                    }
                                                }
                                            };
                                            let Vals::Lgl(mask) = val else {
                                                return Ok(None);
                                            };
                                            cands_i.clear();
                                            for (k, &j) in cand_rows.iter().enumerate() {
                                                if mask[k] == 1 {
                                                    cands_i.push(ids[j]);
                                                }
                                            }
                                            if cands_i.is_empty() {
                                                continue;
                                            }
                                            let pick = tidyabm_core::sample::RDraws::unif_index(
                                                r,
                                                cands_i.len() as f64,
                                            )
                                                as usize;
                                            out_id.push(pid);
                                            out_partner.push(cands_i[pick]);
                                        }
                                        used_buckets = true;
                                    }
                                }
                            }
                        }
                    }
                }
                if !used_buckets {
                    let mut cins: Vec<Vals> = Vec::with_capacity(cost_cols.len() + cost_rest.len());
                    let mut cands_i: Vec<i32> = Vec::new();
                    for &pid in pool.iter() {
                        let Some(s) = row_of.get(pid) else {
                            continue;
                        };
                        cins.clear();
                        for (vk, v_opt, rel_opt) in &cost_cols {
                            match *vk {
                                0 => {
                                    let v = v_opt.as_ref().expect("among col");
                                    cins.push(match v {
                                        Vals::Lgl(x) => {
                                            Vals::Lgl(std::borrow::Cow::Borrowed(&x[..]))
                                        }
                                        Vals::Int(x) => {
                                            Vals::Int(std::borrow::Cow::Borrowed(&x[..]))
                                        }
                                        Vals::Dbl(x) => {
                                            Vals::Dbl(std::borrow::Cow::Borrowed(&x[..]))
                                        }
                                        Vals::Str(x) => {
                                            Vals::Str(std::borrow::Cow::Borrowed(&x[..]))
                                        }
                                    });
                                }
                                1 => {
                                    let v = v_opt.as_ref().expect("among own col");
                                    cins.push(tidyabm_core::expr::take(v, &[s]));
                                }
                                2 => {
                                    cins.push(Vals::Int(std::borrow::Cow::Owned(vec![pid])));
                                }
                                3 => {
                                    let (cx, cy) = cost_xy.as_ref().expect("among .dist");
                                    let fx = cx[s];
                                    let fy = cy.as_ref().map(|y| y[s]);
                                    let dv: Vec<f64> = (0..n)
                                        .map(|j| {
                                            space_dist_pair(
                                                cx[j],
                                                cy.as_ref().map(|y| y[j]),
                                                fx,
                                                fy,
                                                &mt.dims,
                                                &mt.torus,
                                            )
                                        })
                                        .collect();
                                    cins.push(Vals::Dbl(std::borrow::Cow::Owned(dv)));
                                }
                                _ => {
                                    let _ = rel_opt;
                                    return Ok(None);
                                }
                            }
                        }
                        cins.extend(cost_rest.iter().cloned());
                        let val = {
                            let mut ev = expr::Evaluator::new(Some(r));
                            match ev.eval(prog, 0, &cins, n)? {
                                Ok(v) => recycle(v, n),
                                Err(d) => {
                                    expr::note_decline(&d);
                                    return Ok(None);
                                }
                            }
                        };
                        let Vals::Lgl(mask) = val else {
                            return Ok(None);
                        };
                        cands_i.clear();
                        for j in 0..n {
                            if mask[j] == 1 && ids[j] != pid {
                                cands_i.push(ids[j]);
                            }
                        }
                        if cands_i.is_empty() {
                            continue;
                        }
                        let pick = tidyabm_core::sample::RDraws::unif_index(r, cands_i.len() as f64)
                            as usize;
                        out_id.push(pid);
                        out_partner.push(cands_i[pick]);
                    }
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
                let (Some(fi), Some(ti)) = (find_str(e, b"from")?, find_str(e, b"to")?) else {
                    return Ok(None);
                };
                let (from_sexp, to_sexp) = (elt(e, fi), elt(e, ti));
                let (Some(from), Some(to)) = (
                    store::numbers_of::<i32>(from_sexp, INTSXP)?,
                    store::numbers_of::<i32>(to_sexp, INTSXP)?,
                ) else {
                    return Ok(None);
                };
                if from.len() != to.len() {
                    return Ok(None);
                }
                if from.is_empty() || pool.is_empty() {
                    return Ok(Some(()));
                }
                let used_fast = r.is_fast()
                    && !mt.has_weight
                    && mt.among_rel.is_none()
                    && role_c.is_none()
                    && !mt.among
                    && sample_network_fast(
                        r,
                        from_sexp,
                        to_sexp,
                        from,
                        to,
                        &pool,
                        n,
                        &row_of,
                        &mut out_id,
                        &mut out_partner,
                    )?;
                if !used_fast {
                    let owned_inpool;
                    let inpool = if matches!(pool, std::borrow::Cow::Borrowed(_)) {
                        &row_of
                    } else {
                        owned_inpool = IdIndex::new(&pool);
                        &owned_inpool
                    };
                    // (the agent's row in the pool, the agent, its neighbour)
                    let mut ends: Vec<(u32, i32, i32)> = Vec::with_capacity(2 * from.len());
                    for (xs, ys) in [(from, to), (to, from)] {
                        for (&x, &y) in xs.iter().zip(ys) {
                            if let Some(px) = inpool.get(x).filter(|_| row_of.get(y).is_some()) {
                                ends.push((px as u32, x, y));
                            }
                        }
                    }
                    if ends.is_empty() {
                        return Ok(Some(()));
                    }
                    let o = tidyabm_core::sample::sample_int(r, ends.len(), ends.len(), false)
                        .map_err(|e| bad(&format!("network match: {e}")))?;
                    let mut seen = vec![false; pool.len()];
                    for &k in &o {
                        let (p, a, b) = ends[k as usize - 1];
                        if !std::mem::replace(&mut seen[p as usize], true) {
                            out_id.push(a);
                            out_partner.push(b);
                        }
                    }
                }
                if !out_id.is_empty() {
                    out_gid = (1..=out_id.len() as i32).collect();
                    direct = chooser_rows(&row_of, &out_id, &out_partner);
                }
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
    let single_id_sexp: Option<(H, *const i32, usize)> = if ng == 1 && !ids.is_empty() {
        let g0 = elt(groups, 0);
        if let Some(ii) = find_str(g0, b".id")? {
            let s = elt(g0, ii);
            // Only borrow when `ids` already came from this SEXP (non-ALTREP, verified bare).
            if let Some(sl) = store::numbers_of::<i32>(s, INTSXP)? {
                if sl.as_ptr() == ids.as_ptr() && sl.len() == ids.len() {
                    private_remove(s);
                    Some((keep(s)?, sl.as_ptr(), sl.len()))
                } else {
                    None
                }
            } else {
                None
            }
        } else {
            None
        }
    } else {
        None
    };
    let (agent_ids, agent_id_keep, agent_mrow, agent_prow, agent_placed) =
        agent_rows(&ids, single_id_sexp, &row_of, &out_id, &out_gid, direct);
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
        index: Default::default(),
        agent_ids,
        agent_id_keep,
        agent_mrow,
        agent_prow,
        agent_role,
        agent_placed,
        two_group_matched: None,
        r_obj: None,
    }))
}

struct Paired {
    id: Vec<i32>,
    partner: Vec<i32>,
    gid: Vec<i32>,
    role: Vec<SEXP>,
    direct: Option<PairRows>,
    agent_role: Vec<usize>,
}

/// Each chooser of `pool` with one other agent of the same value in `xs`, drawn
/// uniformly: the choosers and their partners. One whose value is `na`, or that no
/// other agent shares, is left out and draws nothing.
fn one_of_same<K: Copy + Eq + std::hash::Hash>(
    xs: &[K],
    na: K,
    ids: &[i32],
    pool: &[i32],
    row_of: &IdIndex,
    r: &mut crate::rng::RRng,
) -> (Vec<i32>, Vec<i32>) {
    // the rows of each value, and where each row stands among them (ids are in
    // row order only, not sorted, once agents have been born in several groups)
    let mut value_at: std::collections::HashMap<K, usize> = std::collections::HashMap::new();
    let mut same: Vec<Vec<i32>> = Vec::new();
    let mut place = vec![(usize::MAX, 0usize); xs.len()];
    for (j, &x) in xs.iter().enumerate() {
        if x == na {
            continue;
        }
        let g = *value_at.entry(x).or_insert_with(|| {
            same.push(Vec::new());
            same.len() - 1
        });
        place[j] = (g, same[g].len());
        same[g].push(ids[j]);
    }
    let (mut choosers, mut partners) = (
        Vec::with_capacity(pool.len()),
        Vec::with_capacity(pool.len()),
    );
    for &id in pool {
        let Some((g, at)) = row_of.get(id).map(|s| place[s]) else {
            continue;
        };
        if g == usize::MAX || same[g].len() < 2 {
            continue;
        }
        let others = (same[g].len() - 1) as f64;
        let pick = tidyabm_core::sample::RDraws::unif_index(r, others) as usize;
        choosers.push(id);
        partners.push(same[g][pick + usize::from(pick >= at)]);
    }
    (choosers, partners)
}

/// The match columns for the consecutive pairs of `p` (`p[2i]`, `p[2i+1]`), laid out as
/// the first members then the second; with `roles`, a pair whose code is 0 is dropped
/// and bit 1 / bit 0 of the code say which of the two roles the first / second takes.
/// For consecutive agent ids each agent's match row, partner row, and role are written on the way.
fn emit_pairs(p: &[i32], roles: Option<(&[u8], &[SEXP])>, ix: &IdIndex) -> Paired {
    let np = p.len() / 2;
    let shift = match *ix {
        IdIndex::Shift { min, len } => Some((min, len)),
        _ => None,
    };
    let (mut mrow, mut prow) = match shift {
        Some((_, len)) => (vec![NO_ROW; len], vec![NO_ROW; len]),
        None => (Vec::new(), Vec::new()),
    };
    // SAFETY: reading R's static `R_NaString`.
    let na_str = unsafe { rapi::R_NaString as usize };
    let mut agent_role = match (shift, roles) {
        (Some((_, len)), Some(_)) => vec![na_str; len],
        _ => Vec::new(),
    };
    let (id, partner, role, m) = match roles {
        Some((code, names)) if code.contains(&0) => {
            // pairs where neither agent can take a role are dropped
            let m = code.iter().filter(|&&c| c != 0).count();
            let (mut id, mut partner, mut role) =
                (vec![0; 2 * m], vec![0; 2 * m], vec![names[0]; 2 * m]);
            let mut j = 0;
            for (&cd, c) in code.iter().zip(p.chunks_exact(2)) {
                if cd == 0 {
                    continue;
                }
                let (x, y) = (c[0], c[1]);
                let (r0, r1) = (names[usize::from(cd >> 1 & 1)], names[usize::from(cd & 1)]);
                (id[j], id[m + j], partner[j], partner[m + j]) = (x, y, y, x);
                role[j] = r0;
                role[m + j] = r1;
                if let Some((min, _)) = shift {
                    let (u, v) = (
                        x.wrapping_sub(min) as u32 as usize,
                        y.wrapping_sub(min) as u32 as usize,
                    );
                    mrow[u] = j as u32;
                    mrow[v] = (m + j) as u32;
                    prow[u] = v as u32;
                    prow[v] = u as u32;
                    agent_role[u] = r0 as usize;
                    agent_role[v] = r1 as usize;
                }
                j += 1;
            }
            (id, partner, role, m)
        }
        _ => {
            let mut id = Vec::with_capacity(p.len());
            let mut partner = Vec::with_capacity(p.len());
            let mut role = Vec::new();
            id.extend(p.chunks_exact(2).map(|c| c[0]));
            id.extend(p.chunks_exact(2).map(|c| c[1]));
            partner.extend_from_slice(&id[np..]);
            partner.extend_from_slice(&id[..np]);
            if let Some((code, names)) = roles {
                role.reserve(p.len());
                role.extend(code.iter().map(|&c| names[usize::from(c >> 1 & 1)]));
                role.extend(code.iter().map(|&c| names[usize::from(c & 1)]));
                if let Some((min, _)) = shift {
                    for (j, (&cd, c)) in code.iter().zip(p.chunks_exact(2)).enumerate() {
                        let (u, v) = (
                            c[0].wrapping_sub(min) as u32 as usize,
                            c[1].wrapping_sub(min) as u32 as usize,
                        );
                        mrow[u] = j as u32;
                        mrow[v] = (np + j) as u32;
                        prow[u] = v as u32;
                        prow[v] = u as u32;
                        agent_role[u] = names[usize::from(cd >> 1 & 1)] as usize;
                        agent_role[v] = names[usize::from(cd & 1)] as usize;
                    }
                }
            } else if let Some((min, _)) = shift {
                for (j, c) in p.chunks_exact(2).enumerate() {
                    let (u, v) = (
                        c[0].wrapping_sub(min) as u32 as usize,
                        c[1].wrapping_sub(min) as u32 as usize,
                    );
                    mrow[u] = j as u32;
                    mrow[v] = (np + j) as u32;
                    prow[u] = v as u32;
                    prow[v] = u as u32;
                }
            }
            (id, partner, role, np)
        }
    };
    let gid: Vec<i32> = (1..=m as i32).chain(1..=m as i32).collect();
    // each agent is in at most one pair, so every agent is placed when 2 * m cover them
    let direct = shift.map(|(_, len)| (mrow, prow, 2 * m == len));
    Paired {
        id,
        partner,
        gid,
        role,
        direct,
        agent_role,
    }
}

/// Each agent's match row and partner row for choosers `a[i]` (match row `i`) each with partner `b[i]`,
/// who need not be matched themselves.
fn chooser_rows(ix: &IdIndex, a: &[i32], b: &[i32]) -> Option<PairRows> {
    let IdIndex::Shift { min, len } = *ix else {
        return None;
    };
    if a.len() == len
        && a.iter()
            .enumerate()
            .fold(0, |acc, (i, &x)| acc | (x ^ min.wrapping_add(i as i32)))
            == 0
    {
        let mrow: Vec<u32> = (0..len as u32).collect();
        let prow: Vec<u32> = b
            .iter()
            .map(|&y| {
                let q = y.wrapping_sub(min) as u32 as usize;
                if q < len {
                    q as u32
                } else {
                    NO_ROW
                }
            })
            .collect();
        return Some((mrow, prow, true));
    }
    let (mut mrow, mut prow) = (vec![NO_ROW; len], vec![NO_ROW; len]);
    for (i, (&x, &y)) in a.iter().zip(b).enumerate() {
        let p = x.wrapping_sub(min) as u32 as usize;
        let q = y.wrapping_sub(min) as u32 as usize;
        mrow[p] = i as u32;
        prow[p] = if q < len { q as u32 } else { NO_ROW };
    }
    // the choosers are distinct agents
    Some((mrow, prow, a.len() == len))
}

type OwnedAgentRows = (
    Vec<i32>,
    Option<(H, *const i32, usize)>,
    Vec<u32>,
    Vec<u32>,
    bool,
);
/// Each agent's match row and partner row, as written by the pairing, and whether every
/// agent is placed.
type PairRows = (Vec<u32>, Vec<u32>, bool);

/// The ids of the population the match ran on, each agent's first match row
/// (what `IdIndex::get` over the match ids returns) and, if the pairing wrote
/// them in `direct`, each agent's partner row; and whether every agent is placed.
/// Empty for a population whose ids are not unique and non-NA, whose readers use
/// the match index.
fn agent_rows(
    ids: &[i32],
    id_keep: Option<(H, *const i32, usize)>,
    ix: &IdIndex,
    match_ids: &[i32],
    gid: &[i32],
    direct: Option<PairRows>,
) -> OwnedAgentRows {
    let (mrow, prow, placed_by_pairing) = match (ix, direct) {
        (_, Some(d)) => d,
        (IdIndex::Shift { min, len }, None) => {
            let mut mrow = vec![NO_ROW; *len];
            for (r, &mid) in match_ids.iter().enumerate().rev() {
                // `min + len - 1 <= i32::MAX`, so a wrapped difference (NA included) is >= len
                let a = mid.wrapping_sub(*min) as u32 as usize;
                if a < *len {
                    mrow[a] = r as u32;
                }
            }
            (mrow, Vec::new(), false)
        }
        _ => {
            // a duplicate or NA id would make "the agent's row" ambiguous
            if !ids.iter().enumerate().all(|(i, &id)| ix.get(id) == Some(i)) {
                return (Vec::new(), None, Vec::new(), Vec::new(), false);
            }
            let mut mrow = vec![NO_ROW; ids.len()];
            for (r, &mid) in match_ids.iter().enumerate().rev() {
                if let Some(a) = ix.get(mid) {
                    mrow[a] = r as u32;
                }
            }
            (mrow, Vec::new(), false)
        }
    };
    // sufficient for "every agent is placed" (a match row with a group id)
    let placed = placed_by_pairing
        || (mrow.iter().all(|&r| r != NO_ROW)
            && gid.iter().all(|&g| g != tidyabm_core::sample::NA_INT));
    if let Some(keep_meta) = id_keep {
        (Vec::new(), Some(keep_meta), mrow, prow, placed)
    } else {
        (ids.to_vec(), None, mrow, prow, placed)
    }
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

/// The role code of each pair, before any coin flip (see [assign_roles()]).
fn pair_codes(
    pairs: impl Iterator<Item = (i32, i32)>,
    cc: &[u8],
    code: &mut [u8],
    at: impl Fn(i32) -> Option<usize>,
) -> savvy::Result<()> {
    for (k, (x, y)) in pairs.enumerate() {
        let (Some(i), Some(j)) = (at(x), at(y)) else {
            return Err(bad("role: unknown id"));
        };
        let (p, q) = (cc[i], cc[j]);
        code[k] = (p & q >> 1 & 1) | (q & p >> 1 & 1) << 1;
    }
    Ok(())
}

/// The role code of each of `n` pairs: bit 0 = the first agent takes the first role, bit 1 =
/// the second does (see [assign_roles()]); a pair where both do flips a fair coin,
/// `runif(n) < 0.5`, drawn for those pairs in order.
fn role_codes(
    r: &mut crate::rng::RRng,
    rc: &(Vec<bool>, Vec<bool>),
    pairs: impl Iterator<Item = (i32, i32)>,
    n: usize,
    row_of: &IdIndex,
) -> savvy::Result<Vec<u8>> {
    let (c1, c2) = rc;
    let cc: Vec<u8> = c1
        .iter()
        .zip(c2)
        .map(|(&x, &y)| x as u8 | (y as u8) << 1)
        .collect();
    let mut code = vec![0u8; n];
    match *row_of {
        IdIndex::Shift { min, len } => pair_codes(pairs, &cc, &mut code, |id| {
            let a = id.wrapping_sub(min) as u32 as usize;
            (a < len).then_some(a)
        })?,
        _ => pair_codes(pairs, &cc, &mut code, |id| row_of.get(id))?,
    }
    let nboth = code.iter().filter(|&&c| c == 3).count();
    if nboth > 0 {
        let mut bits = vec![0u64; nboth / 64 + 1];
        if r.fill_bits(&mut bits[..nboth.div_ceil(64)]) {
            let mut q = 0;
            for c in code.iter_mut() {
                let is3 = *c == 3;
                let b = (bits[q / 64] >> (q % 64) & 1) as u8;
                *c = if is3 { 1 + b } else { *c };
                q += usize::from(is3);
            }
        } else {
            let mut u = vec![0.0; nboth];
            r.fill(&mut u, crate::rng::Draw::Rmath2(rapi::Rf_runif, 0.0, 1.0))?;
            for (c, &x) in code.iter_mut().filter(|c| **c == 3).zip(&u) {
                *c = if x < 0.5 { 2 } else { 1 };
            }
        }
    }
    Ok(code)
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
    let code = role_codes(
        r,
        rc,
        a.iter().copied().zip(b.iter().copied()),
        a.len(),
        row_of,
    )?;
    let n = a.len();
    let (mut ka, mut kb) = (vec![0; n], vec![0; n]);
    let (mut ra, mut rb) = (vec![names[0]; n], vec![names[0]; n]);
    let mut m = 0;
    for k in 0..n {
        let c = code[k] as usize;
        ka[m] = a[k];
        kb[m] = b[k];
        ra[m] = names[(c >> 1) & 1];
        rb[m] = names[c & 1];
        m += (c != 0) as usize;
    }
    ka.truncate(m);
    kb.truncate(m);
    ra.truncate(m);
    rb.truncate(m);
    Ok((ka, kb, ra, rb))
}
