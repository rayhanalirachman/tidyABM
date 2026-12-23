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
    let cl_vec = cached_tbl_class()?;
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
            set_compact_row_names(x, rns, n);
            rapi::Rf_setAttrib(x, cls, clv);
            rapi::Rf_unprotect(2);
            x
        })
    }
}

fn empty_match(size: i32, with_cost: bool) -> NativeMatch {
    NativeMatch {
        table: MatchTable::default().into(),
        pairs: None,
        _role_keep: Vec::new(),
        cost: with_cost.then(Vec::new),
        size,
        index: Default::default(),
        agent_ids: Vec::new(),
        agent_id_keep: None,
        agent_mrow: Vec::new(),
        agent_prow: Vec::new(),
        agent_role: Vec::new(),
        agent_placed: false,
        two_group_matched: None,
        r_obj: None,
    }
}

fn find_clashes(draw: &[i32], p: &[i32]) -> Vec<u32> {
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
    clash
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

    /// `f(row, its key, is it eligible)` of every row, the kind asked once.
    #[inline(always)]
    fn each(&self, key: &[i32], mut f: impl FnMut(usize, i32, bool)) {
        let rows = key.iter().enumerate();
        match self {
            GroupElig::AlwaysTrue => rows.for_each(|(i, &k)| f(i, k, true)),
            GroupElig::Lgl(s) => rows.zip(*s).for_each(|((i, &k), &e)| f(i, k, e == 1)),
            GroupElig::Bool(v) => rows.zip(v).for_each(|((i, &k), &e)| f(i, k, e)),
        }
    }
}

/// One side of a two-group match: its rows by bucket, a key's distance from the least.
#[derive(Default)]
struct SideRows {
    /// the eligible rows (of the larger side: those with a key the smaller side has)
    rows: Vec<u32>,
    /// how many of them each bucket has (all 0 between two matches)
    count: Vec<u32>,
    /// `rows` by bucket and where each bucket ends, after [`SideRows::sort`]
    sorted: Vec<i32>,
    end: Vec<u32>,
}

impl SideRows {
    /// A counting sort of `rows` over the `buckets` that have some.
    fn sort(&mut self, buckets: &[u32], key: &[i32], min_k: i32) {
        if self.end.len() < self.count.len() {
            self.end.resize(self.count.len(), 0);
        }
        let mut at = 0;
        for &b in buckets {
            self.end[b as usize] = at;
            at += self.count[b as usize];
        }
        self.sorted.resize(self.rows.len(), 0);
        for &i in &self.rows {
            let e = &mut self.end[bucket(key[i as usize], min_k)];
            self.sorted[*e as usize] = i as i32;
            *e += 1;
        }
    }

    /// The rows of bucket `b`, in order.
    #[inline(always)]
    fn of(&mut self, b: usize) -> &mut [i32] {
        let end = self.end[b] as usize;
        &mut self.sorted[end - self.count[b] as usize..end]
    }
}

/// `key` below `min_k` (`NA` too) wraps to a bucket past every one in use.
#[inline(always)]
fn bucket(key: i32, min_k: i32) -> usize {
    key.wrapping_sub(min_k) as u32 as usize
}

#[derive(Default)]
struct TwoGroupScratch {
    small: SideRows,
    large: SideRows,
    /// the buckets the smaller side has rows in
    buckets: Vec<u32>,
    /// a bit for each bucket both sides have rows in, and these buckets in order
    bits: Vec<u64>,
    both: Vec<u32>,
}

thread_local! {
    static TWO_GROUP_SCRATCH: std::cell::RefCell<TwoGroupScratch> =
        std::cell::RefCell::new(TwoGroupScratch::default());
}

/// The rows [`exec_two_group_match`] paired.
pub(super) struct TwoGroupRows {
    /// each side's `.id` column (no longer private, so it stands as it is) and its rows
    pub sides: [(H, Vec<u32>); 2],
    /// how many pairs each key gave
    per_key: Vec<u32>,
}

impl TwoGroupRows {
    /// The match table: for each key its members of the first side, then of the second.
    pub(super) fn table(&self) -> MatchTable {
        let ids = |s: usize| -> Vec<i32> {
            let (id, rows) = &self.sides[s];
            // (an integer column: the match read it)
            let id = store::numbers_of::<i32>(id.get(), INTSXP);
            let id = id.ok().flatten().unwrap_or(&[]);
            rows.iter().map(|&r| id[r as usize]).collect()
        };
        let (a, b) = (ids(0), ids(1));
        let mut t = MatchTable::default();
        let mut at = 0;
        for &k in &self.per_key {
            let to = at + k as usize;
            t.id.extend(a[at..to].iter().chain(&b[at..to]));
            t.partner.extend(b[at..to].iter().chain(&a[at..to]));
            let gid = at as i32 + 1..=to as i32;
            t.gid.extend(gid.clone().chain(gid));
            at = to;
        }
        t
    }
}

/// The matched rows of the two sides, pair by pair, and how many pairs each key gave.
type Paired = ([Vec<u32>; 2], Vec<u32>);

// The passes of [`pair_by_key`], each a small function over slices, so that nothing in
// its loop is reloaded from memory, and without a branch on what a single row holds,
// which cannot be predicted.

/// The rows with a key that are eligible, into `rows`; the least and the greatest key.
#[inline(never)]
fn keyed_rows(key: &[i32], elig: &GroupElig<'_>, rows: &mut Vec<u32>) -> (i32, i32) {
    use tidyabm_core::sample::NA_INT;
    rows.resize(key.len() + 1, 0);
    let out = &mut rows[..];
    let (mut lo, mut hi, mut n) = (i32::MAX, i32::MIN, 0);
    elig.each(key, |i, k, e| {
        let ok = e & (k != NA_INT);
        out[n] = i as u32;
        n += usize::from(ok);
        lo = lo.min(if ok { k } else { i32::MAX });
        hi = hi.max(if ok { k } else { i32::MIN });
    });
    rows.truncate(n);
    (lo, hi)
}

/// Counts `rows` by bucket into `count` (all 0 before); the buckets they fill.
#[inline(never)]
fn count_rows(rows: &[u32], key: &[i32], min_k: i32, count: &mut [u32], filled: &mut Vec<u32>) {
    filled.resize(rows.len() + 1, 0);
    let (out, mut n) = (&mut filled[..], 0);
    for &i in rows {
        let b = bucket(key[i as usize], min_k);
        out[n] = b as u32;
        n += usize::from(count[b] == 0);
        count[b] += 1;
    }
    filled.truncate(n);
}

/// The eligible rows with a key whose bucket is not empty in `other`, counted by bucket
/// into `count`; a bit is set in `bits` for each bucket that gets one.
#[inline(never)]
fn probe_rows(
    key: &[i32],
    elig: &GroupElig<'_>,
    min_k: i32,
    other: &[u32],
    count: &mut [u32],
    bits: &mut [u64],
    rows: &mut Vec<u32>,
) {
    rows.resize(key.len() + 1, 0);
    let (out, mut n) = (&mut rows[..], 0);
    elig.each(key, |i, k, e| {
        let b = bucket(k, min_k);
        if b < other.len() {
            let ok = e & (other[b] != 0);
            out[n] = i as u32;
            n += usize::from(ok);
            count[b] += u32::from(ok);
            bits[b / 64] |= u64::from(ok) << (b % 64);
        }
    });
    rows.truncate(n);
}

/// [`probe_rows`] of a side whose keys are `1..=n`: `filled` are the buckets of `other`.
#[inline(never)]
fn probe_identity(
    n_rows: usize,
    elig: &GroupElig<'_>,
    min_k: i32,
    filled: &[u32],
    count: &mut [u32],
    bits: &mut [u64],
    rows: &mut Vec<u32>,
) {
    rows.resize(filled.len() + 1, 0);
    let (out, mut n) = (&mut rows[..], 0);
    for &b in filled {
        let row = bucket(min_k.wrapping_add(b as i32), 1);
        if row < n_rows {
            let ok = elig.at(row);
            out[n] = row as u32;
            n += usize::from(ok);
            count[b as usize] = u32::from(ok);
            bits[b as usize / 64] |= u64::from(ok) << (b % 64);
        }
    }
    rows.truncate(n);
}

/// For each bucket of `both`, both sides shuffled and paired off.
#[inline(never)]
fn draw_pairs(
    r: &mut crate::rng::RRng,
    both: &[u32],
    first: &mut SideRows,
    second: &mut SideRows,
) -> Paired {
    let mut out = Paired::default();
    let ([rows0, rows1], per_key) = &mut out;
    for v in [&mut *rows0, &mut *rows1, &mut *per_key] {
        v.reserve(both.len());
    }
    for &b in both {
        let (g0, g1) = (first.of(b as usize), second.of(b as usize));
        for g in [&mut *g0, &mut *g1] {
            if g.len() > 1 {
                r.shuffle_i32(g);
            }
        }
        let k = g0.len().min(g1.len());
        rows0.extend(g0[..k].iter().map(|&i| i as u32));
        rows1.extend(g1[..k].iter().map(|&i| i as u32));
        per_key.push(k as u32);
    }
    out
}

/// Pairs the eligible rows of two groups that have the same key: per key, in order, both
/// sides shuffled and paired off. `identity`: the larger side's keys are `1..`. `None`
/// when the keys are too far apart for a table.
fn pair_by_key(
    s: &mut TwoGroupScratch,
    (key_s, elig_s): (&[i32], &GroupElig<'_>),
    (key_l, elig_l): (&[i32], &GroupElig<'_>),
    identity: bool,
    small_first: bool,
) -> savvy::Result<Option<Paired>> {
    let (min_k, max_k) = keyed_rows(key_s, elig_s, &mut s.small.rows);
    if s.small.rows.is_empty() {
        return Ok(Some(Paired::default()));
    }
    let span = i64::from(max_k) - i64::from(min_k) + 1;
    // (`sample()` draws in another way for more than 1e7 values)
    if span > 131_073 || key_l.len() > 10_000_000 {
        return Ok(None);
    }
    let span = span as usize;
    for side in [&mut s.small, &mut s.large] {
        if side.count.len() < span {
            side.count.resize(span, 0);
        }
    }
    let (cs, cl) = (&mut s.small.count[..span], &mut s.large.count[..span]);
    count_rows(&s.small.rows, key_s, min_k, cs, &mut s.buckets);
    s.bits.clear();
    s.bits.resize(span.div_ceil(64), 0);
    let (bits, rows) = (&mut s.bits[..], &mut s.large.rows);
    if identity {
        probe_identity(key_l.len(), elig_l, min_k, &s.buckets, cl, bits, rows);
    } else {
        probe_rows(key_l, elig_l, min_k, cs, cl, bits, rows);
    }
    s.both.clear();
    for (w, &word) in bits.iter().enumerate() {
        let mut word = word;
        while word != 0 {
            s.both.push(w as u32 * 64 + word.trailing_zeros());
            word &= word - 1;
        }
    }
    s.small.sort(&s.buckets, key_s, min_k);
    s.large.sort(&s.both, key_l, min_k);
    let (first, second) = if small_first {
        (&mut s.small, &mut s.large)
    } else {
        (&mut s.large, &mut s.small)
    };
    let out = crate::rng::with_rng(|r| Ok(draw_pairs(r, &s.both, first, second)))?;
    for &b in &s.buckets {
        s.small.count[b as usize] = 0;
        s.large.count[b as usize] = 0;
    }
    Ok(Some(out))
}

enum NetCsrIndex {
    Dense { min_id: i32, offsets: Vec<u32> },
    Sparse(FastMap<i32, (u32, u32)>),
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
    /// How many neighbours each id has where all have the same number, else 0.
    regular: u32,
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
                regular: 0,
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
            let mut deg: FastMap<i32, u32> = FastMap::default();
            for (&u, &v) in from.iter().zip(to) {
                if u == NA_INT || v == NA_INT {
                    continue;
                }
                *deg.entry(u).or_insert(0) += 1;
                *deg.entry(v).or_insert(0) += 1;
            }
            let mut map: FastMap<i32, (u32, u32)> =
                FastMap::with_capacity_and_hasher(deg.len(), Default::default());
            let mut cur: FastMap<i32, u32> =
                FastMap::with_capacity_and_hasher(deg.len(), Default::default());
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
        let regular = match &index {
            NetCsrIndex::Dense { offsets, .. }
                if offsets.windows(2).all(|w| w[1] - w[0] == offsets[1]) =>
            {
                offsets[1]
            }
            _ => 0,
        };
        Ok(Some(Self {
            from_sexp: from_sexp as usize,
            to_sexp: to_sexp as usize,
            n_edges: from.len(),
            _keep_from: keep_from,
            _keep_to: keep_to,
            min_id,
            max_id,
            regular,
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

pub(super) struct FastBitDraws<'a> {
    r: &'a mut crate::rng::RRng,
    buf: [u64; 64],
    pos: usize,
    cap: usize,
}

impl<'a> FastBitDraws<'a> {
    pub(super) fn new(r: &'a mut crate::rng::RRng, n_hint: usize) -> Self {
        let words = n_hint.div_ceil(2).clamp(1, 64);
        let cap = words * 2;
        Self {
            r,
            buf: [0u64; 64],
            pos: cap,
            cap,
        }
    }

    /// Kept out of the loops that draw, which need the registers.
    #[cold]
    #[inline(never)]
    fn refill(&mut self) {
        let ok = self.r.fill_bits(&mut self.buf[..self.cap >> 1]);
        debug_assert!(ok);
        self.pos = 0;
    }

    /// The next refill of [FastBitDraws::next_u32()] at once; returns how many it has.
    #[cold]
    #[inline(never)]
    fn block(&mut self, out: &mut [u32; 128]) -> usize {
        self.refill();
        for (o, &w) in out.chunks_exact_mut(2).zip(&self.buf[..self.cap >> 1]) {
            (o[0], o[1]) = (w as u32, (w >> 32) as u32);
        }
        self.cap
    }

    #[inline(always)]
    fn next_u32(&mut self) -> u32 {
        if self.pos >= self.cap {
            self.refill();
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
    pub(super) fn index(&mut self, n: u32) -> usize {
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

    /// As [FastBitDraws::index()] (0 for `n == 1`, nothing drawn), out of the caller's
    /// `bits`, of which `at` out of `have` are used: a loop that draws holds them in
    /// registers.
    #[inline(always)]
    pub(super) fn index_of_block(
        &mut self,
        bits: &mut [u32; 128],
        at: &mut usize,
        have: &mut usize,
        n: u32,
    ) -> usize {
        if n <= 1 {
            return 0;
        }
        loop {
            if *at >= *have {
                (*at, *have) = (0, self.block(bits));
            }
            let w = u64::from(bits[*at % 128]) * u64::from(n);
            *at += 1;
            if (w as u32) >= n || (w as u32) >= n.wrapping_neg() % n {
                return (w >> 32) as usize;
            }
        }
    }
}

/// Each agent of `pool` with a neighbour drawn from the network, all of them alive; returns
/// how many have one. `row_of` tells where the neighbours of the k-th id from `min_id` start
/// in `nbrs` and how many they are. A function of its own over
/// slices, so that nothing in the loop is reloaded from memory.
#[inline(never)]
fn draw_neighbours(
    pool: &[i32],
    min_id: i32,
    row_of: impl Fn(usize) -> Option<(u32, u32)>,
    nbrs: &[i32],
    draws: &mut FastBitDraws<'_>,
    id: &mut [i32],
    partner: &mut [i32],
) -> usize {
    let mut m = 0;
    let mut bits = [0u32; 128];
    let (mut at, mut have) = (0, 0);
    for &pid in pool {
        // an id outside the network (or NA) wraps to a slot past the end
        let slot = pid.wrapping_sub(min_id) as u32 as usize;
        let Some((start, deg)) = row_of(slot) else {
            continue;
        };
        if deg == 0 {
            continue;
        }
        let k = draws.index_of_block(&mut bits, &mut at, &mut have, deg);
        (id[m], partner[m]) = (pid, nbrs[start as usize + k]);
        m += 1;
    }
    m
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
        if let (true, NetCsrIndex::Dense { min_id, offsets }) = (all_nbrs_alive, &csr.index) {
            out_id.resize(pool.len(), 0);
            out_partner.resize(pool.len(), 0);
            let (nbrs, deg, ids) = (&csr.nbrs[..], csr.regular, offsets.len() - 1);
            let m = if deg > 0 {
                let row = |k: usize| (k < ids).then_some((k as u32 * deg, deg));
                draw_neighbours(pool, *min_id, row, nbrs, &mut draws, out_id, out_partner)
            } else {
                let row = |k: usize| Some((*offsets.get(k)?, offsets.get(k + 1)? - offsets[k]));
                draw_neighbours(pool, *min_id, row, nbrs, &mut draws, out_id, out_partner)
            };
            out_id.truncate(m);
            out_partner.truncate(m);
        } else if all_nbrs_alive {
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
    if side_a.kind == 0 || side_b.kind == 0 || n_a == 0 || n_b == 0 {
        return Ok(TwoGroupOutcome::Done(Box::new(empty_match(
            mt.size_n as i32,
            false,
        ))));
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
    let (a, b) = ((key_a, &elig_a), (key_b, &elig_b));
    let small_is_a = n_a <= n_b;
    let small_is_side0 = small_is_a == a_is_v1;
    let (small, large) = if small_is_a { (a, b) } else { (b, a) };

    let large_is_identity = i32::try_from(large.0.len()).is_ok_and(|nl| {
        nl >= 64
            && large.0[0] == 1
            && large.0[large.0.len() - 1] == nl
            && large
                .0
                .iter()
                .enumerate()
                .fold(0, |acc, (i, &k)| acc | (k ^ (i as i32 + 1)))
                == 0
    });

    let paired = TWO_GROUP_SCRATCH.with(|cell| {
        // taken, so that a match that fails leaves no counts behind
        let mut s = cell.take();
        let paired = pair_by_key(&mut s, small, large, large_is_identity, small_is_side0);
        if paired.is_ok() {
            cell.replace(s);
        }
        paired
    })?;
    let Some(([rows0, rows1], per_key)) = paired else {
        return Ok(TwoGroupOutcome::Fallback);
    };
    let mut nm = empty_match(mt.size_n as i32, false);
    if !rows0.is_empty() {
        let (s0, s1) = if a_is_v1 {
            (sa_id, sb_id)
        } else {
            (sb_id, sa_id)
        };
        private_remove(s0);
        private_remove(s1);
        nm.table = Default::default();
        nm.two_group_matched = Some(TwoGroupRows {
            sides: [(keep(s0)?, rows0), (keep(s1)?, rows1)],
            per_key,
        });
    }
    Ok(TwoGroupOutcome::Done(Box::new(nm)))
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
                return Ok(Some(empty_match(
                    mt.size_n as i32,
                    mt.pair == 5 || mt.pair == 6,
                )));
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
                let Some(edges) = find_relation_edges(st, None, sr.rel)? else {
                    return decline("cost relation or edges not found");
                };
                let Some((ef, et)) = read_edge_from_to(edges)? else {
                    return decline("cost relation edges invalid");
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
    let rel_cands: Option<FastMap<i32, Vec<usize>>> = if let Some((rel_nm, back)) = mt.among_rel {
        let Some(edges) = find_relation_edges(st, None, rel_nm)? else {
            return decline("relation or edges not found");
        };
        let Some((ef, et)) = read_edge_from_to(edges)? else {
            return decline("relation edges invalid");
        };
        let at_id = IdIndex::new(&ids);
        let mut map: FastMap<i32, Vec<usize>> = FastMap::default();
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
    let mut pairs: Option<PairSrc> = None;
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
    fn group_sorted<K: Copy + PartialEq>(rows: Vec<(K, usize)>) -> ByParts {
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
        (order, runs)
    }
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
                Some(group_sorted(rows))
            }
            Vals::Dbl(v) => {
                let mut rows: Vec<(f64, usize)> = v
                    .iter()
                    .enumerate()
                    .filter(|&(_, &k)| !k.is_nan())
                    .map(|(i, &k)| (k, i))
                    .collect();
                rows.sort_by(|a, b| a.0.total_cmp(&b.0));
                Some(group_sorted(rows))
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
                        let src = PairSrc {
                            p,
                            roles: code.map(|c| (c, mt.roles.clone())),
                        };
                        if let Some((rows, role)) = src.agent_rows(&row_of) {
                            (direct, agent_role) = (Some(rows), role);
                            pairs = Some(src);
                        } else {
                            let t = src.table();
                            (out_id, out_partner, out_gid, out_role) =
                                (t.id, t.partner, t.gid, t.role);
                        }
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
                        let mut clash = find_clashes(&draw, &p);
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
                        let mut clash = find_clashes(&draw, &p);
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
                // a distance is searched outwards from each chooser
                let mut near = None;
                if let Some((terms, root)) = &mt.cost_terms {
                    let mut xs = Vec::with_capacity(terms.len());
                    for &(c, sq) in terms {
                        if let Some(Vals::Dbl(x)) = stacked_pad(groups, c, &sizes)? {
                            xs.push((x, sq));
                        }
                    }
                    if xs.len() == terms.len() {
                        let xs: Vec<_> = xs.iter().map(|(x, sq)| (&x[..], *sq)).collect();
                        near = tidyabm_core::nearest::least_sum(&xs, *root, &subs, &cands);
                    }
                }
                let subs = match near {
                    Some(found) => {
                        for (&s, f) in subs.iter().zip(found) {
                            picked.extend(f.map(|(c, d)| (ids[s], ids[c], d)));
                        }
                        Vec::new()
                    }
                    None => subs,
                };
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
                let mut cins: Vec<Vals> = Vec::with_capacity(cost_cols.len() + cost_rest.len());
                let mut cands_i: Vec<i32> = Vec::new();
                let mut ws_i: Vec<f64> = Vec::new();
                let index = match &mt.among_ix {
                    Some(ix) if cost_rest.iter().all(|v| v.len() == 1) => {
                        match among_index(
                            ix,
                            prog,
                            &plan.groups[1].cols,
                            &cost_cols,
                            &cost_rest,
                            n,
                        )? {
                            Some(x) => x,
                            None => return Ok(None),
                        }
                    }
                    _ => None,
                };
                let mut eval_among = |r: &mut crate::rng::RRng,
                                      s: usize,
                                      pid: i32,
                                      rows: Option<&[usize]>,
                                      out_id: &mut Vec<i32>,
                                      out_partner: &mut Vec<i32>|
                 -> savvy::Result<Option<()>> {
                    let m = rows.map_or(n, |rs| rs.len());
                    cins.clear();
                    for (vk, v_opt, _) in &cost_cols {
                        match *vk {
                            0 => {
                                let v = v_opt.as_ref().expect("among col");
                                cins.push(match rows {
                                    Some(rs) => tidyabm_core::expr::take(v, rs),
                                    None => tidyabm_core::expr::lend(v, None),
                                });
                            }
                            1 => {
                                let v = v_opt.as_ref().expect("among own col");
                                cins.push(tidyabm_core::expr::take(v, &[s]));
                            }
                            2 => cins.push(Vals::Int(std::borrow::Cow::Owned(vec![pid]))),
                            3 => {
                                let (cx, cy) = cost_xy.as_ref().expect("among .dist");
                                let (fx, fy) = (cx[s], cy.as_ref().map(|y| y[s]));
                                let d_at = |j: usize| {
                                    space_dist_pair(
                                        cx[j],
                                        cy.as_ref().map(|y| y[j]),
                                        fx,
                                        fy,
                                        &mt.dims,
                                        &mt.torus,
                                    )
                                };
                                let dv: Vec<f64> = match rows {
                                    Some(rs) => rs.iter().copied().map(d_at).collect(),
                                    None => (0..n).map(d_at).collect(),
                                };
                                cins.push(Vals::Dbl(std::borrow::Cow::Owned(dv)));
                            }
                            _ => return Ok(None),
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
                    // `weight =`, a missing or negative one 0 (check_weight())
                    let weight: Option<Vec<f64>> = match mt.pair_weight {
                        None => None,
                        Some(k) => match prog.compute_one(k, &cins, m)? {
                            Ok(Vals::Dbl(v)) => Some(recycle(Vals::Dbl(v), m)),
                            Ok(Vals::Int(v)) => Some(recycle(
                                Vals::Dbl(std::borrow::Cow::Owned(
                                    v.iter().map(|&x| int_or_nan(x)).collect(),
                                )),
                                m,
                            )),
                            // R's error
                            Ok(_) => return Ok(None),
                            Err(d) => {
                                expr::note_decline(&d);
                                return Ok(None);
                            }
                        }
                        .map(|v| match v {
                            Vals::Dbl(v) => v.iter().map(|x| x.max(0.0)).collect(),
                            _ => Vec::new(),
                        }),
                    };
                    cands_i.clear();
                    ws_i.clear();
                    for k in 0..m {
                        let id = ids[rows.map_or(k, |rs| rs[k])];
                        if mask[k] == 1 && id != pid {
                            cands_i.push(id);
                            if let Some(w) = &weight {
                                ws_i.push(w[k]);
                            }
                        }
                    }
                    if weight.is_some() {
                        let total: f64 = ws_i.iter().sum();
                        if !total.is_finite() {
                            return decline("non-finite weight");
                        }
                        if total > 0.0 {
                            let pick = if r.is_fast() {
                                let u = tidyabm_core::sample::RDraws::unif(r) * total;
                                let mut cum = 0.0;
                                // the last candidate with a weight takes what rounding leaves
                                let last = ws_i.iter().rposition(|&w| w > 0.0).unwrap_or(0);
                                ws_i.iter()
                                    .position(|w| {
                                        cum += w;
                                        u < cum
                                    })
                                    .map_or(last, |k| k.min(last))
                            } else {
                                match tidyabm_core::sample::sample_int_prob(
                                    r,
                                    ws_i.len(),
                                    1,
                                    true,
                                    &ws_i,
                                ) {
                                    Ok(v) => v[0] as usize - 1,
                                    Err(_) => return Ok(None),
                                }
                            };
                            out_id.push(pid);
                            out_partner.push(cands_i[pick]);
                        }
                    } else if !cands_i.is_empty() {
                        let pick = tidyabm_core::sample::RDraws::unif_index(r, cands_i.len() as f64)
                            as usize;
                        out_id.push(pid);
                        out_partner.push(cands_i[pick]);
                    }
                    Ok(Some(()))
                };
                // Spatial cell-bucket fast path when `among` has a scalar `.dist <= r` / `< r` bound
                let mut used_buckets = false;
                if mt.among_dist {
                    if let Some((cx, cy)) = cost_xy.as_ref() {
                        if !mt.dims.is_empty() && mt.dims[0].is_finite() && mt.dims[0] > 0.0 {
                            let mut rins: Vec<Vals> =
                                Vec::with_capacity(cost_cols.len() + cost_rest.len());
                            rins.resize_with(cost_cols.len(), || {
                                Vals::Dbl(std::borrow::Cow::Borrowed(&[0.0]))
                            });
                            rins.extend(cost_rest.iter().cloned());
                            let r_val = expr::Evaluator::new(None).eval(prog, 1, &rins, 1)?;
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
                                    let (nx, ny) = (nx_f as usize, ny_f as usize);
                                    let nc = nx.saturating_mul(ny);
                                    if nc > 0 && nc <= 4_000_000 {
                                        let bucket_1d = |v: f64, l: f64, nb: usize, tor: bool| {
                                            let b = ((v / l) * nb as f64).floor() as isize;
                                            if tor {
                                                b.rem_euclid(nb as isize) as usize
                                            } else {
                                                b.clamp(0, nb as isize - 1) as usize
                                            }
                                        };
                                        let cy_2d = cy.as_deref().filter(|_| is_2d);
                                        let mut counts = vec![0u32; nc + 1];
                                        let mut bidx = Vec::with_capacity(n);
                                        for i in 0..n {
                                            let bi = bucket_1d(cx[i], lx, nx, tx)
                                                + cy_2d.map_or(0, |y| {
                                                    bucket_1d(y[i], ly, ny, ty) * nx
                                                });
                                            bidx.push(bi);
                                            counts[bi + 1] += 1;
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
                                        let dy_range = if is_2d { -1..=1 } else { 0..=0 };
                                        for &pid in pool.iter() {
                                            let Some(s) = row_of.get(pid) else {
                                                continue;
                                            };
                                            cand_rows.clear();
                                            let fx = cx[s];
                                            let fy = cy_2d.map(|y| y[s]);
                                            let bx0 = bucket_1d(fx, lx, nx, tx) as isize;
                                            let by0 =
                                                fy.map_or(0, |y| bucket_1d(y, ly, ny, ty) as isize);
                                            for dy in dy_range.clone() {
                                                let by = if !is_2d {
                                                    0
                                                } else if ty {
                                                    (by0 + dy).rem_euclid(ny as isize) as usize
                                                } else if by0 + dy < 0 || by0 + dy >= ny as isize {
                                                    continue;
                                                } else {
                                                    (by0 + dy) as usize
                                                };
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
                                                    let bi = bx + by * nx;
                                                    for &j in &bucket_rows[counts[bi] as usize
                                                        ..counts[bi + 1] as usize]
                                                    {
                                                        if ids[j] == pid {
                                                            continue;
                                                        }
                                                        let d = space_dist_pair(
                                                            cx[j],
                                                            cy_2d.map(|y| y[j]),
                                                            fx,
                                                            fy,
                                                            &mt.dims,
                                                            &mt.torus,
                                                        );
                                                        if if strict { d < rmax } else { d <= rmax }
                                                        {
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
                                            } else if eval_among(
                                                r,
                                                s,
                                                pid,
                                                Some(&cand_rows),
                                                &mut out_id,
                                                &mut out_partner,
                                            )?
                                            .is_none()
                                            {
                                                return Ok(None);
                                            }
                                        }
                                        used_buckets = true;
                                    }
                                }
                            }
                        }
                    }
                }
                if let (false, Some(ix)) = (used_buckets, &index) {
                    let evaluate = ix.rest || mt.pair_weight.is_some();
                    let mut cand_rows: Vec<usize> = Vec::new();
                    for &pid in pool.iter() {
                        let Some(s) = row_of.get(pid) else {
                            continue;
                        };
                        let run = ix.run(s);
                        if evaluate {
                            cand_rows.clear();
                            cand_rows.extend(
                                ix.items[run]
                                    .iter()
                                    .map(|&j| j as usize)
                                    .filter(|&j| j != s),
                            );
                            if cand_rows.is_empty() {
                                continue;
                            }
                            if !ix.ops.is_empty() {
                                cand_rows.sort_unstable();
                            }
                            if eval_among(
                                r,
                                s,
                                pid,
                                Some(&cand_rows),
                                &mut out_id,
                                &mut out_partner,
                            )?
                            .is_none()
                            {
                                return Ok(None);
                            }
                            continue;
                        }
                        let own = run.contains(&(ix.at[s] as usize));
                        let m = run.len() - usize::from(own);
                        if m == 0 {
                            continue;
                        }
                        let pick = tidyabm_core::sample::RDraws::unif_index(r, m as f64) as usize;
                        let mut j = ix.kth(run.clone(), pick);
                        if own && j >= s {
                            j = ix.kth(run, pick + 1);
                        }
                        out_id.push(pid);
                        out_partner.push(ids[j]);
                    }
                } else if !used_buckets {
                    for &pid in pool.iter() {
                        let Some(s) = row_of.get(pid) else {
                            continue;
                        };
                        if eval_among(r, s, pid, None, &mut out_id, &mut out_partner)?.is_none() {
                            return Ok(None);
                        }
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
                    // In-place Fisher-Yates selection matching `sample.int(ends.len())`:
                    // stops random memory touches once every active node in `ends` is paired,
                    // then burns remaining `unif_index` draws for exact `.Random.seed` parity.
                    let mut seen = vec![false; pool.len()];
                    let mut need = 0usize;
                    for &(p, _, _) in &ends {
                        let pi = p as usize;
                        if !seen[pi] {
                            seen[pi] = true;
                            need += 1;
                        }
                    }
                    seen.fill(false);
                    out_id.reserve(need);
                    out_partner.reserve(need);
                    let mut rem = ends.len();
                    while rem > 0 && need > 0 {
                        let j = if rem == 1 {
                            let _ = tidyabm_core::sample::RDraws::unif_index(r, 1.0);
                            0
                        } else {
                            tidyabm_core::sample::RDraws::unif_index(r, rem as f64) as usize
                        };
                        let (p, a, b) = ends[j];
                        ends[j] = ends[rem - 1];
                        rem -= 1;
                        if !std::mem::replace(&mut seen[p as usize], true) {
                            out_id.push(a);
                            out_partner.push(b);
                            need -= 1;
                        }
                    }
                    while rem > 0 {
                        let _ = tidyabm_core::sample::RDraws::unif_index(r, rem as f64);
                        rem -= 1;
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
                                .filter(|&&i| side_at(side, i) == Some(v))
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
                                    if s == v1 {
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
                                            if s == v1 {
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
                                            .filter(|&&i| side_at(side, i) == Some(v))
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
    if !out_role.is_empty() || !agent_role.is_empty() {
        for &r in &mt.roles {
            role_keep.push(keep(r)?);
        }
    }
    Ok(Some(NativeMatch {
        table: if pairs.is_some() {
            Default::default()
        } else {
            MatchTable {
                id: out_id,
                partner: out_partner,
                role: out_role,
                gid: out_gid,
            }
            .into()
        },
        pairs,
        _role_keep: role_keep,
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
    let mut value_at: FastMap<K, usize> = FastMap::default();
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

/// Random pairs as they were drawn: `p[2i]` with `p[2i + 1]`. With `roles`, a pair whose
/// code is 0 is dropped, and bit 1 / bit 0 of the code say which of the two names the
/// first / second takes.
pub(super) struct PairSrc {
    p: Vec<i32>,
    roles: Option<(Vec<u8>, Vec<SEXP>)>,
}

impl PairSrc {
    /// The pairs kept, with their role codes (2, first name to the second agent, without roles).
    fn kept(&self) -> impl Iterator<Item = (i32, i32, u8)> + '_ {
        let code = self.roles.as_ref().map(|r| &r.0[..]);
        self.p
            .chunks_exact(2)
            .enumerate()
            .map(move |(i, c)| (c[0], c[1], code.map_or(2, |cd| cd[i])))
            .filter(|t| t.2 != 0)
    }

    pub(super) fn rows(&self) -> usize {
        2 * match &self.roles {
            Some((code, _)) => code.iter().filter(|&&c| c != 0).count(),
            None => self.p.len() / 2,
        }
    }

    /// The match table: the first members, then the second.
    pub(super) fn table(&self) -> MatchTable {
        let n = self.rows();
        let m = n / 2;
        let (mut id, mut partner) = (vec![0; n], vec![0; n]);
        let mut role = match &self.roles {
            Some((_, names)) => vec![names[0]; n],
            None => Vec::new(),
        };
        for (j, (x, y, c)) in self.kept().enumerate() {
            (id[j], id[m + j], partner[j], partner[m + j]) = (x, y, y, x);
            if let Some((_, names)) = &self.roles {
                role[j] = names[usize::from(c >> 1 & 1)];
                role[m + j] = names[usize::from(c & 1)];
            }
        }
        MatchTable {
            id,
            partner,
            role,
            gid: (1..=m as i32).chain(1..=m as i32).collect(),
        }
    }

    /// For consecutive agent ids: each agent's match row, partner's row and role.
    fn agent_rows(&self, ix: &IdIndex) -> Option<(PairRows, Vec<usize>)> {
        let IdIndex::Shift { min, len } = *ix else {
            return None;
        };
        let n = self.rows();
        let m = n / 2;
        let (mut mrow, mut prow) = (vec![NO_ROW; len], vec![NO_ROW; len]);
        let mut place = |j: usize, x: i32, y: i32| {
            let (u, v) = (
                x.wrapping_sub(min) as u32 as usize,
                y.wrapping_sub(min) as u32 as usize,
            );
            mrow[u] = j as u32;
            mrow[v] = (m + j) as u32;
            prow[u] = v as u32;
            prow[v] = u as u32;
            (u, v)
        };
        let mut role = Vec::new();
        if let Some((_, names)) = &self.roles {
            // SAFETY: reading R's static `R_NaString`.
            role = vec![unsafe { rapi::R_NaString as usize }; len];
            for (j, (x, y, c)) in self.kept().enumerate() {
                let (u, v) = place(j, x, y);
                role[u] = names[usize::from(c >> 1 & 1)] as usize;
                role[v] = names[usize::from(c & 1)] as usize;
            }
        } else {
            for (j, (x, y, _)) in self.kept().enumerate() {
                place(j, x, y);
            }
        }
        // each agent is in at most one pair, so every agent is placed when the pairs cover them
        Some(((mrow, prow, n == len), role))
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

struct CostRelData<'a> {
    ef: &'a [i32],
    et: &'a [i32],
    val: Option<Vals<'a>>,
    back: bool,
}

fn int_or_nan(x: i32) -> f64 {
    if x == tidyabm_core::sample::NA_INT {
        f64::NAN
    } else {
        f64::from(x)
    }
}

/// The candidates of an `among`, sorted so that those a chooser may pick by the
/// conditions of an [`AmongIx`] are one run of `items`.
struct AmongIndex {
    /// candidate rows by key, then value, then row
    items: Vec<u32>,
    /// the values compared, in the order of `items`
    vals: Vec<f64>,
    /// each row's place in `items`, or `NO_ROW`
    at: Vec<u32>,
    /// each chooser's key, or `NO_ROW`; key k is `start[k]..start[k + 1]`
    key: Vec<u32>,
    start: Vec<usize>,
    /// comparison codes, with `a` and `b` for each chooser
    ops: Vec<(i32, Vec<f64>, Vec<f64>)>,
    rest: bool,
    /// `items` by bit from the highest: how many of the first i go left, and in all
    levels: Vec<(Vec<u32>, usize)>,
}

impl AmongIndex {
    /// The places in `items` of the candidates of the chooser in row `s`.
    #[allow(clippy::neg_cmp_op_on_partial_ord)] // (true for a `NaN` too)
    fn run(&self, s: usize) -> std::ops::Range<usize> {
        if self.key[s] == NO_ROW {
            return 0..0;
        }
        let k = self.key[s] as usize;
        let (mut lo, mut hi) = (self.start[k], self.start[k + 1]);
        for (op, a, b) in &self.ops {
            let (a, b) = (a[s], b[s]);
            let v = &self.vals[lo..hi];
            let near = |x: f64| {
                let d = (x - a).abs();
                if *op == 5 {
                    d < b
                } else {
                    d <= b
                }
            };
            let (from, to) = match op {
                1 => (0, v.partition_point(|&x| x < a)),
                2 => (0, v.partition_point(|&x| x <= a)),
                3 => (v.partition_point(|&x| !(x > a)), v.len()),
                4 => (v.partition_point(|&x| !(x >= a)), v.len()),
                _ => (
                    v.partition_point(|&x| x - a < 0.0 && !near(x)),
                    v.partition_point(|&x| x - a <= 0.0 || near(x)),
                ),
            };
            (lo, hi) = (lo + from, lo + to.max(from));
        }
        lo..hi
    }

    /// The `k`-th smallest row (from 0) of `items[run]`.
    fn kth(&self, run: std::ops::Range<usize>, mut k: usize) -> usize {
        if self.ops.is_empty() {
            // a key's rows are in order
            return self.items[run.start + k] as usize;
        }
        let (mut a, mut b, mut row) = (run.start, run.end, 0);
        for (i, (left, all)) in self.levels.iter().enumerate() {
            let (la, lb) = (left[a] as usize, left[b] as usize);
            if k < lb - la {
                (a, b) = (la, lb);
            } else {
                k -= lb - la;
                (a, b) = (all + a - la, all + b - lb);
                row |= 1 << (self.levels.len() - 1 - i);
            }
        }
        row
    }
}

/// `Ok(None)` = declined (noted); `Ok(Some(None))`: these columns or values cannot be
/// indexed, so every candidate is looked at.
fn among_index(
    ix: &AmongIx,
    prog: &RxProgram,
    names: &[SEXP],
    cols: &[(i32, Option<Vals<'_>>, Option<CostRelData<'_>>)],
    rest: &[Vals],
    n: usize,
) -> savvy::Result<Option<Option<AmongIndex>>> {
    use std::borrow::Cow;
    use tidyabm_core::expr::lend;
    // the columns of the candidate (0) or of the chooser (1), for a rule that reads only those
    let ins = |kind: i32| -> Vec<Vals> {
        cols.iter()
            .map(|(vk, v, _)| match v {
                Some(v) if *vk == kind => lend(v, None),
                _ => Vals::Dbl(Cow::Borrowed(&[0.0])),
            })
            .chain(rest.iter().map(|v| lend(v, None)))
            .collect()
    };
    let (of_cand, of_chooser) = (ins(0), ins(1));
    let eval = |k: usize, ins: &[Vals]| -> savvy::Result<Option<Vals<'static>>> {
        match prog.compute_one(k, ins, n)? {
            Ok(v) => Ok(Some(recycle(expr::owned(v), n))),
            Err(d) => {
                expr::note_decline(&d);
                Ok(None)
            }
        }
    };
    let column = |c: SEXP| {
        cols.iter()
            .zip(names)
            .find(|((vk, _, _), &nm)| *vk == 0 && bytes(nm) == bytes(c))
            .and_then(|((_, v, _), _)| v.as_ref())
    };
    let num = |v: &Vals| -> Option<Vec<f64>> {
        match v {
            Vals::Dbl(x) => Some(x.to_vec()),
            Vals::Int(x) | Vals::Lgl(x) => Some(x.iter().map(|&x| int_or_nan(x)).collect()),
            Vals::Str(_) => None,
        }
    };
    let mut keep = vec![true; n];
    if let Some(k) = ix.mask {
        let Some(m) = eval(k, &of_cand)? else {
            return Ok(None);
        };
        let Vals::Lgl(m) = m else {
            return Ok(Some(None));
        };
        keep.iter_mut()
            .zip(m.iter())
            .for_each(|(k, &m)| *k = m == 1);
    }
    let (mut key, mut of) = (vec![0u32; n], vec![0u32; n]);
    let mut nk = 1;
    if let Some((c, k)) = ix.eq {
        let Some(own) = eval(k, &of_chooser)? else {
            return Ok(None);
        };
        let Some(j) = column(c).and_then(|c| neighbours::join_keys(&own, c)) else {
            return Ok(Some(None));
        };
        (key, of, nk) = j;
    }
    let mut vals = vec![0.0; n];
    let mut ops = Vec::with_capacity(ix.ops.len());
    if let Some(c) = ix.col {
        let Some(v) = column(c).and_then(num) else {
            return Ok(Some(None));
        };
        vals = v;
        for &(op, a, b) in &ix.ops {
            let (Some(x), Some(y)) = (eval(a, &of_chooser)?, eval(b, &of_chooser)?) else {
                return Ok(None);
            };
            let (Some(x), Some(y)) = (num(&x), num(&y)) else {
                return Ok(Some(None));
            };
            // (`Inf - Inf` is out of order)
            if op > 4 && vals.iter().any(|v| v.is_infinite()) {
                return Ok(Some(None));
            }
            ops.push((op, x, y));
        }
    }
    let mut items: Vec<u32> = (0..n as u32)
        .filter(|&j| {
            let j = j as usize;
            keep[j] && of[j] != NO_ROW && !vals[j].is_nan()
        })
        .collect();
    if ix.eq.is_some() || !ops.is_empty() {
        items.sort_unstable_by(|&a, &b| {
            let (i, j) = (a as usize, b as usize);
            of[i]
                .cmp(&of[j])
                .then(vals[i].partial_cmp(&vals[j]).expect("no NaN"))
                .then(a.cmp(&b))
        });
    }
    let mut start = vec![0usize; nk + 1];
    let mut at = vec![NO_ROW; n];
    for (p, &j) in items.iter().enumerate() {
        start[of[j as usize] as usize + 1] += 1;
        at[j as usize] = p as u32;
    }
    for k in 0..nk {
        start[k + 1] += start[k];
    }
    let mut levels = Vec::new();
    if !ops.is_empty() && !ix.rest {
        let bits = usize::BITS - n.leading_zeros();
        let mut now = items.clone();
        for bit in (0..bits).rev() {
            let mut left = Vec::with_capacity(now.len() + 1);
            let mut c = 0u32;
            left.push(0);
            for &x in &now {
                c += u32::from(x >> bit & 1 == 0);
                left.push(c);
            }
            let (l, r): (Vec<u32>, Vec<u32>) = now.iter().partition(|&&x| x >> bit & 1 == 0);
            now = l;
            now.extend(r);
            levels.push((left, c as usize));
        }
    }
    Ok(Some(Some(AmongIndex {
        vals: items.iter().map(|&j| vals[j as usize]).collect(),
        items,
        at,
        key,
        start,
        ops,
        rest: ix.rest,
        levels,
    })))
}
