use super::*;

/// Compact two-level bitset over `0..ncell` tracking empty cells in ascending
/// cell order in $O(1)$ per insert/remove and fast `kth` selection.
struct FreeSet {
    words: Vec<u64>,
    block_cnt: Vec<u16>,
    total: usize,
}

impl FreeSet {
    const BLOCK_WORDS: usize = 16; // 1024 cells per summary block

    fn from_occupied(occupied: &[i32], ncell: usize) -> Self {
        let nwords = ncell.div_ceil(64);
        let nblocks = nwords.div_ceil(Self::BLOCK_WORDS);
        let mut words = vec![0u64; nwords];
        let mut block_cnt = vec![0u16; nblocks];
        let mut total = 0usize;
        for (i, &occ) in occupied.iter().take(ncell).enumerate() {
            if occ == 0 {
                words[i >> 6] |= 1u64 << (i & 63);
            }
        }
        for (w, &word) in words.iter().enumerate() {
            let c = word.count_ones() as usize;
            block_cnt[w / Self::BLOCK_WORDS] += c as u16;
            total += c;
        }
        Self {
            words,
            block_cnt,
            total,
        }
    }

    #[inline]
    fn len(&self) -> usize {
        self.total
    }

    #[inline]
    fn is_empty(&self) -> bool {
        self.total == 0
    }

    #[inline]
    fn remove(&mut self, idx: usize) {
        let w = idx >> 6;
        let mask = 1u64 << (idx & 63);
        if (self.words[w] & mask) != 0 {
            self.words[w] &= !mask;
            self.block_cnt[w / Self::BLOCK_WORDS] -= 1;
            self.total -= 1;
        }
    }

    #[inline]
    fn insert(&mut self, idx: usize) {
        let w = idx >> 6;
        let mask = 1u64 << (idx & 63);
        if (self.words[w] & mask) == 0 {
            self.words[w] |= mask;
            self.block_cnt[w / Self::BLOCK_WORDS] += 1;
            self.total += 1;
        }
    }

    #[inline]
    fn kth(&self, mut k: usize) -> i32 {
        for (b, &cnt) in self.block_cnt.iter().enumerate() {
            let cnt = cnt as usize;
            if k >= cnt {
                k -= cnt;
                continue;
            }
            let w0 = b * Self::BLOCK_WORDS;
            let w1 = (w0 + Self::BLOCK_WORDS).min(self.words.len());
            for (w, &word0) in self.words[w0..w1].iter().enumerate() {
                let c = word0.count_ones() as usize;
                if k >= c {
                    k -= c;
                    continue;
                }
                let mut word = word0;
                for _ in 0..k {
                    word &= word - 1;
                }
                let bit = word.trailing_zeros() as usize;
                return (((w0 + w) << 6) + bit + 1) as i32;
            }
        }
        unreachable!("FreeSet::kth out of bounds")
    }
}

/// A random neighbour each for the agents in `cells` (one vector per group; those of `who`,
/// which runs over all the groups); one outside the lattice or without neighbours stays. A
/// function of its own over slices, so that nothing in the loop is reloaded from memory.
#[inline(never)]
fn random_steps(
    cells: &mut [Vec<i32>],
    who: Option<&[bool]>,
    (off, idx): &(Vec<u32>, Vec<i32>),
    draws: &mut match_step::FastBitDraws<'_>,
) {
    let (off, idx) = (&off[..], &idx[..]);
    let mut bits = [0u32; 128];
    let (mut at, mut have) = (0, 0);
    for (row, cell) in cells.iter_mut().flatten().enumerate() {
        let stays = who.is_some_and(|w| !w[row]);
        // (NA wraps to a cell past the end)
        let c = cell.wrapping_sub(1) as u32 as usize;
        if stays || c >= off.len() - 1 {
            continue;
        }
        let (a, deg) = (off[c], off[c + 1] - off[c]);
        if deg > 0 {
            let k = draws.index_of_block(&mut bits, &mut at, &mut have, deg);
            *cell = idx[a as usize + k];
        }
    }
}

/// Are all of `cells` cells of a lattice of `ncell`?
fn on_lattice(cells: &[i32], ncell: i32) -> bool {
    // (NA and 0 wrap past the end)
    cells.iter().fold(true, |ok, &c| {
        ok & ((c.wrapping_sub(1) as u32) < ncell as u32)
    })
}

fn coords_match(col: Option<SEXP>, lv: &Vals<'_>, cell: &[i32]) -> savvy::Result<bool> {
    let Some(cs) = col else {
        return Ok(false);
    };
    if !st_all_bare(&[cs])? {
        return Ok(false);
    }
    Ok(match (expr::vals_of(cs, false)?, lv) {
        (Some(Vals::Int(a)), Vals::Int(b)) => {
            // by blocks: no branch per row, and still out at the first that differ
            a.len() == cell.len()
                && a.chunks(256).zip(cell.chunks(256)).all(|(a, cell)| {
                    a.iter()
                        .zip(cell)
                        .fold(true, |ok, (&x, &c)| ok & (x == b[c as usize - 1]))
                })
        }
        (Some(Vals::Dbl(a)), Vals::Dbl(b)) => {
            a.len() == cell.len()
                && a.iter().zip(cell).all(|(&x, &c)| {
                    let y = b[c as usize - 1];
                    x == y || x.to_bits() == y.to_bits()
                })
        }
        _ => false,
    })
}

/// Update `.cell`, `.x`, `.y` on `g` — in-place when all target columns are
/// already private in `RunLoop`, else on a single shallow copy of `g` (returned
/// as `Some(g_new)` and registered in `PrivateSexps`).
#[allow(clippy::too_many_arguments)]
fn commit_grid_group(
    g: SEXP,
    cell_idx: usize,
    write_cell: bool,
    cell: &[i32],
    xi: Option<usize>,
    lx: Option<&Vals<'_>>,
    yi: Option<usize>,
    ly: Option<&Vals<'_>>,
) -> savvy::Result<Option<H>> {
    let n = cell.len();
    let cp = cell.as_ptr();
    let old_ncol = len(g);
    let x_pos = xi.unwrap_or(old_ncol);
    let append_x = lx.is_some() && xi.is_none();
    let y_pos = yi.unwrap_or(old_ncol + usize::from(append_x));
    let append_y = ly.is_some() && yi.is_none();
    let new_ncol = old_ncol + usize::from(append_x) + usize::from(append_y);
    #[derive(Clone, Copy)]
    enum Src {
        None,
        Int(*const i32),
        Dbl(*const f64),
    }
    let to_src = |v: Option<&Vals<'_>>| -> Src {
        match v {
            Some(Vals::Int(s)) => Src::Int(s.as_ptr()),
            Some(Vals::Dbl(s)) => Src::Dbl(s.as_ptr()),
            _ => Src::None,
        }
    };
    let sx = to_src(lx);
    let sy = to_src(ly);

    let can_inplace_col = |idx: Option<usize>, want_type: rapi::SexpType| -> savvy::Result<bool> {
        let Some(pos) = idx else { return Ok(false) };
        let col = elt(g, pos);
        // SAFETY: reading type tag of protected SEXP `col`.
        Ok(private_contains(col)
            && unsafe { rapi::TYPEOF(col) } == want_type
            && len(col) == n
            && st_all_bare(&[col])?)
    };
    let need_src_ok = |idx: Option<usize>, src: Src| -> savvy::Result<bool> {
        match src {
            Src::None => Ok(true),
            Src::Int(_) => can_inplace_col(idx, INTSXP),
            Src::Dbl(_) => can_inplace_col(idx, rapi::REALSXP),
        }
    };
    let cell_ok = !write_cell || can_inplace_col(Some(cell_idx), INTSXP)?;
    if !append_x && !append_y && cell_ok && need_src_ok(xi, sx)? && need_src_ok(yi, sy)? {
        // SAFETY: `cell`, `.x`, `.y` target SEXPs are verified private, bare, matching
        // type and length `n`; `cp`/`sx`/`sy` borrow live slices in `cells`/`lx`/`ly`.
        unsafe {
            if write_cell {
                let dst = rapi::DATAPTR_OR_NULL(elt(g, cell_idx)) as *mut i32;
                if cp != dst {
                    std::ptr::copy_nonoverlapping(cp, dst, n);
                }
            }
            let write_coord_inplace = |pos: Option<usize>, src: Src| match (pos, src) {
                (Some(p), Src::Int(sp)) => {
                    let dst = rapi::DATAPTR_OR_NULL(elt(g, p)) as *mut i32;
                    for i in 0..n {
                        *dst.add(i) = *sp.add(*cp.add(i) as usize - 1);
                    }
                }
                (Some(p), Src::Dbl(sp)) => {
                    let dst = rapi::DATAPTR_OR_NULL(elt(g, p)) as *mut f64;
                    for i in 0..n {
                        *dst.add(i) = *sp.add(*cp.add(i) as usize - 1);
                    }
                }
                _ => {}
            };
            write_coord_inplace(xi, sx);
            write_coord_inplace(yi, sy);
        }
        return Ok(None);
    }

    let x_ch = if append_x {
        Some(cached_char(|s| s.x_ch.get(), c".x")?)
    } else {
        None
    };
    let y_ch = if append_y {
        Some(cached_char(|s| s.y_ch.get(), c".y")?)
    } else {
        None
    };
    let x_ch_s = x_ch.as_ref().map_or_else(rapi_nil, Sexps::get);
    let y_ch_s = y_ch.as_ref().map_or_else(rapi_nil, Sexps::get);
    // SAFETY: main thread; `g` is protected by the caller, `cp`/`sx`/`sy` borrow
    // live slices in `cells`/`mv.x`/`mv.y`; `y`, `nn`, `x_ch`, `y_ch` are protected while built
    // and every newly allocated column vector is stored into `y` before the next allocation.
    let g_new = unsafe {
        build(move || {
            let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, new_ncol as isize));
            for q in 0..old_ncol {
                rapi::SET_VECTOR_ELT(y, q as isize, rapi::VECTOR_ELT(g, q as isize));
            }
            rapi::SHALLOW_DUPLICATE_ATTRIB(y, g);
            if append_x || append_y {
                let old = rapi::Rf_getAttrib(g, rapi::R_NamesSymbol);
                let nn = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, new_ncol as isize));
                let named = rapi::TYPEOF(old) == STRSXP;
                for q in 0..old_ncol {
                    let s = if named {
                        rapi::STRING_ELT(old, q as isize)
                    } else {
                        rapi::R_BlankString
                    };
                    rapi::SET_STRING_ELT(nn, q as isize, s);
                }
                if append_x {
                    rapi::SET_STRING_ELT(nn, x_pos as isize, x_ch_s);
                }
                if append_y {
                    rapi::SET_STRING_ELT(nn, y_pos as isize, y_ch_s);
                }
                rapi::Rf_setAttrib(y, rapi::R_NamesSymbol, nn);
                rapi::Rf_unprotect(1);
            }
            if write_cell {
                let rc = rapi::Rf_allocVector(INTSXP, n as isize);
                rapi::SET_VECTOR_ELT(y, cell_idx as isize, rc);
                let dst = rapi::DATAPTR_OR_NULL(rc) as *mut i32;
                std::ptr::copy_nonoverlapping(cp, dst, n);
            }
            let write_coord = |pos: usize, src: Src| match src {
                Src::None => {}
                Src::Int(sp) => {
                    let rv = rapi::Rf_allocVector(INTSXP, n as isize);
                    rapi::SET_VECTOR_ELT(y, pos as isize, rv);
                    let dst = rapi::DATAPTR_OR_NULL(rv) as *mut i32;
                    for i in 0..n {
                        *dst.add(i) = *sp.add(*cp.add(i) as usize - 1);
                    }
                }
                Src::Dbl(sp) => {
                    let rv = rapi::Rf_allocVector(rapi::REALSXP, n as isize);
                    rapi::SET_VECTOR_ELT(y, pos as isize, rv);
                    let dst = rapi::DATAPTR_OR_NULL(rv) as *mut f64;
                    for i in 0..n {
                        *dst.add(i) = *sp.add(*cp.add(i) as usize - 1);
                    }
                }
            };
            write_coord(x_pos, sx);
            write_coord(y_pos, sy);
            rapi::Rf_unprotect(1);
            y
        })
    }?;
    let ys = g_new.get();
    private_insert_list(ys);
    if write_cell {
        private_insert_atomic(elt(ys, cell_idx));
    }
    if !matches!(sx, Src::None) {
        private_insert_atomic(elt(ys, x_pos));
    }
    if !matches!(sy, Src::None) {
        private_insert_atomic(elt(ys, y_pos));
    }
    Ok(Some(g_new))
}

/// Return whether `sp` matches a continuous `MovePlan`'s type, `dims`, and `torus`.
fn same_continuous_space(sp: SEXP, mv: &MovePlan) -> savvy::Result<bool> {
    // SAFETY: reading a type tag of a protected state element.
    if unsafe { rapi::TYPEOF(sp) } != VECSXP {
        return Ok(false);
    }
    let Some(ti) = find_str(sp, b"type")? else {
        return Ok(false);
    };
    let tv = elt(sp, ti);
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(tv) } != STRSXP || len(tv) != 1 {
        return Ok(false);
    }
    if bytes(store::chars_of(tv)?[0]) != b"continuous" {
        return Ok(false);
    }
    let Some(di) = find_str(sp, b"dims")? else {
        return Ok(false);
    };
    if store::numbers_of::<f64>(elt(sp, di), rapi::REALSXP)? != Some(mv.dims.as_slice()) {
        return Ok(false);
    }
    let Some(tri) = find_str(sp, b"torus")? else {
        return Ok(false);
    };
    let trv = elt(sp, tri);
    // SAFETY: reading a type tag, then a logical vector of length `len(trv)`.
    if unsafe { rapi::TYPEOF(trv) } != rapi::LGLSXP || len(trv) != mv.torus.len() {
        return Ok(false);
    }
    Ok((0..mv.torus.len()).all(|k| {
        // SAFETY: as above.
        let v = unsafe { *rapi::LOGICAL_RO(trv).add(k) };
        match v {
            0 => !mv.torus[k],
            1 => mv.torus[k],
            _ => false,
        }
    }))
}

#[allow(clippy::large_enum_variant)]
enum TieRng<'a> {
    Fast(match_step::FastBitDraws<'a>),
    R(&'a mut crate::rng::RRng),
}

impl<'a> TieRng<'a> {
    fn new(r: &'a mut crate::rng::RRng, n_hint: usize) -> Self {
        if r.is_fast() {
            Self::Fast(match_step::FastBitDraws::new(r, n_hint))
        } else {
            Self::R(r)
        }
    }

    #[inline(always)]
    fn pick(&mut self, n: usize) -> usize {
        match self {
            TieRng::Fast(fd) => fd.index(n as u32),
            TieRng::R(r) => tidyabm_core::sample::RDraws::unif_index(*r, n as f64) as usize,
        }
    }
}

fn read_f64_col(s: SEXP, na_real: f64) -> savvy::Result<Option<Vec<f64>>> {
    if !st_all_bare(&[s])? {
        return Ok(None);
    }
    let Some(v) = expr::vals_of(s, false)? else {
        return Ok(None);
    };
    Ok(vals_as_f64(&v, na_real))
}

fn scores_from_vals(val: &Vals<'_>, fill_na: f64) -> Option<Vec<f64>> {
    use tidyabm_core::sample::NA_INT;
    match val {
        Vals::Dbl(x) => Some(
            x.iter()
                .map(|&v| if v.is_nan() { fill_na } else { v })
                .collect(),
        ),
        Vals::Int(x) | Vals::Lgl(x) => Some(
            x.iter()
                .map(|&v| if v == NA_INT { fill_na } else { f64::from(v) })
                .collect(),
        ),
        Vals::Str(_) => None,
    }
}

#[inline]
fn move_occupied(occupied: &mut [i32], here: i32, target: i32) -> bool {
    if here < 1 || target < 1 || here as usize > occupied.len() || target as usize > occupied.len()
    {
        return false;
    }
    occupied[here as usize - 1] -= 1;
    occupied[target as usize - 1] += 1;
    true
}

/// Write updated continuous-move column `vals` into `g` at `col_idx` (in place if
/// possible, else copy-on-write into a private replacement group).
fn commit_cont_col(
    g: SEXP,
    col_idx: usize,
    name: SEXP,
    vals: Vals<'static>,
    active: &[usize],
    sz: usize,
) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    let sub = (active.len() < sz).then_some(active);
    let c = elt(g, col_idx);
    if write_col_in_place(c, &vals, sub, None, sz)? {
        return Ok(None);
    }
    let full = if sub.is_some() {
        match vals {
            Vals::Dbl(nv) => {
                let mut v = store::numbers_of::<f64>(c, rapi::REALSXP)?
                    .ok_or_else(|| bad("old cont dbl col"))?
                    .to_vec();
                for (q, &row_i) in active.iter().enumerate() {
                    v[row_i] = nv[q];
                }
                Vals::Dbl(Cow::Owned(v))
            }
            Vals::Int(nv) => {
                let mut v = store::numbers_of::<i32>(c, INTSXP)?
                    .ok_or_else(|| bad("old cont int col"))?
                    .to_vec();
                for (q, &row_i) in active.iter().enumerate() {
                    v[row_i] = nv[q];
                }
                Vals::Int(Cow::Owned(v))
            }
            other => other,
        }
    } else {
        vals
    };
    let mut hold = List::new(1)?;
    hold.set_value(0, expr::to_r(&full, sz)?)?;
    let col_s = elt(hold.inner(), 0);
    let g2 = set_named(g, name, col_s)?;
    private_insert_atomic(col_s);
    private_insert_list(g2.get());
    Ok(Some(g2))
}

/// The most cells the four arms of [`best_on_arms()`] have together.
const ARMS: usize = 64;

/// The best (`UP`: highest) score of an agent's own cell `(hx, hy)`, worth `here`, and the
/// cells up to `rk` steps north, south, east and west of it, round the edges: the cells that
/// have it (1-based) go in `ties`, their number is returned. A function of its own, without a
/// branch per cell, so that the loops keep their values in registers.
#[inline(never)]
fn best_on_arms<const UP: bool>(
    open: &[i32],
    (gw, gh, hx, hy): (usize, usize, usize, usize),
    rk: usize,
    here: i32,
    ties: &mut [i32; ARMS + 1],
) -> usize {
    let (mut at, mut val) = ([0u32; ARMS], [0i32; ARMS]);
    let up = |c: usize, dim: usize| if c >= dim { c - dim } else { c };
    let row = hy * gw;
    let mut best = here;
    for k in 1..=rk {
        let arms = [
            up(hy + k, gh) * gw + hx,
            up(hy + gh - k, gh) * gw + hx,
            row + up(hx + k, gw),
            row + up(hx + gw - k, gw),
        ];
        for (a, c) in arms.into_iter().enumerate() {
            let (s, i) = (open[c], (a * rk + k - 1) % ARMS);
            (at[i], val[i]) = (c as u32, s);
            best = if UP { best.max(s) } else { best.min(s) };
        }
    }
    ties[0] = row as i32 + hx as i32 + 1;
    let mut m = usize::from(here == best);
    for (&v, &c) in val.iter().zip(&at).take(4 * rk) {
        ties[m % (ARMS + 1)] = c as i32 + 1;
        m += usize::from(v == best);
    }
    m
}

/// `abm_move()` natively ([run_move()]): `stay`, continuous `offset()`/`forward()`,
/// or grid `random_neighbour` / `random_empty_neighbour` / `random_empty` /
/// `random_cell` / `direction` / `uphill` / `downhill`, with optional `when =`
/// and per-agent `range = <expr>`.
pub(super) fn exec_move(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let mv = plan.mv.as_ref().ok_or_else(|| bad("no move"))?;
    if mv.mode == 1 {
        return Ok(Some(keep(st)?));
    }
    let gi = find_str(st, b"groups")?.ok_or_else(|| bad("no groups"))?;
    let groups = elt(st, gi);
    let gnames = names_of(groups)?;

    // Build a shallow list of the moving groups (`who_groups`) so stacked `when`
    // evaluation matches `move_when_masks()` across single or multiple groups.
    let mut ks = Vec::with_capacity(mv.who.len());
    for &w in &mv.who {
        let Some(k) = find(gnames, w) else {
            return decline("a moving group not found");
        };
        ks.push(k);
    }
    let eval_when = |svals: &Option<H>,
                     sizes: &[usize],
                     orig_cells: Option<&[&[i32]]>|
     -> savvy::Result<Option<Vec<bool>>> {
        let n_all: usize = sizes.iter().sum();
        let wgp = plan
            .groups
            .iter()
            .find(|e| e.part == 5)
            .ok_or_else(|| bad("no move when program"))?;
        let mut ins: Vec<Vals> = Vec::with_capacity(
            wgp.cols.len() + wgp.globs.len() + wgp.scope.len() + wgp.mcols.len(),
        );
        if ks.len() == 1 {
            let g = elt(groups, ks[0]);
            let gn = names_of(g)?;
            for &c in &wgp.cols {
                let Some(ci) = find(gn, c) else {
                    return Ok(None);
                };
                let col = elt(g, ci);
                if !st_all_bare(&[col])? {
                    return Ok(None);
                }
                match expr::vals_of(col, false)? {
                    Some(v) => ins.push(v),
                    None => return Ok(None),
                }
            }
        } else {
            let mut wg_list = List::new(ks.len())?;
            for (p, &k) in ks.iter().enumerate() {
                wg_list.set_value(p, Sexp(elt(groups, k)))?;
            }
            let wg_sexp = wg_list.inner();
            for &c in &wgp.cols {
                match stacked_pad(wg_sexp, c, sizes)? {
                    Some(v) => ins.push(v),
                    None => return Ok(None),
                }
            }
        }
        let mut xs = Vec::new();
        if !read_globals(st, &wgp.globs, &mut xs)? || !read_scope(svals, &wgp.scope, &mut xs)? {
            return Ok(None);
        }
        let Some(more) = inputs(&xs)? else {
            return Ok(None);
        };
        ins.extend(more);
        if !wgp.mcols.is_empty() {
            let Some(oc) = orig_cells else {
                return Ok(None);
            };
            let flat_buf: Vec<i32>;
            let cf: &[i32] = if oc.len() == 1 {
                oc[0]
            } else {
                flat_buf = oc.iter().flat_map(|s| s.iter().copied()).collect();
                &flat_buf
            };
            for &mc in &wgp.mcols {
                let Some(ccol) = bytes(mc).strip_prefix(b"cell_") else {
                    return Ok(None);
                };
                let Some(v) = cell_col_for_cells(st, groups, cf, ccol)? else {
                    return Ok(None);
                };
                ins.push(v);
            }
        }
        // SAFETY: the program is kept alive by the plan's descriptor.
        let prog = unsafe { &*wgp.prog };
        let res = match prog.compute(ins, n_all, n_all)? {
            Ok(r) => r,
            Err(d) => {
                expr::note_decline(&d);
                return Ok(None);
            }
        };
        Ok(condition(&res[0], n_all))
    };

    // Continuous-space movement: `offset()` / `forward()`
    if mv.mode == 5 || mv.mode == 6 {
        match find_str(st, b"space")? {
            Some(si) if elt(st, si) == mv.space || same_continuous_space(elt(st, si), mv)? => {}
            _ => return decline("the space changed"),
        }
        let nd = mv.dims.len();
        if (nd != 1 && nd != 2) || mv.torus.len() != nd {
            return decline("unsupported continuous space dims");
        }
        let mut sizes = Vec::with_capacity(ks.len());
        for &k in &ks {
            let Some(r) = rows(elt(groups, k)) else {
                return decline("a moving group without columns");
            };
            sizes.push(r);
        }
        let n_all: usize = sizes.iter().sum();
        if n_all == 0 {
            return Ok(Some(keep(st)?));
        }
        let Some(svals) = scope_values(plan)? else {
            return decline("a formula-environment value that cannot be read");
        };
        let when_all: Option<Vec<bool>> = if mv.has_when {
            match eval_when(&svals, &sizes, None)? {
                Some(w) => Some(w),
                None => return decline("move when failed natively"),
            }
        } else {
            None
        };
        let wrap_or_clamp = |v: f64, l: f64, wrap: bool| -> f64 {
            if v.is_nan() {
                v
            } else if wrap {
                v - (v / l).floor() * l
            } else {
                v.clamp(0.0, l)
            }
        };
        let to_dbl = |v: &Vals, k: usize| -> Option<Vec<f64>> {
            // SAFETY: reading a static of R's.
            let na_real = unsafe { rapi::R_NaReal };
            let pick = |i: usize| if v.len() == 1 { 0 } else { i };
            match v {
                Vals::Dbl(x) => Some((0..k).map(|i| x[pick(i)]).collect()),
                Vals::Int(x) | Vals::Lgl(x) => Some(
                    (0..k)
                        .map(|i| {
                            let val = x[pick(i)];
                            if val == NA_INT {
                                na_real
                            } else {
                                f64::from(val)
                            }
                        })
                        .collect(),
                ),
                Vals::Str(_) => None,
            }
        };
        struct ContMove {
            k: usize,
            sz: usize,
            active: Vec<usize>,
            xj: usize,
            nx_vals: Vec<f64>,
            yj: Option<usize>,
            ny_vals: Option<Vec<f64>>,
            cj: Option<usize>,
        }
        let mut moves: Vec<ContMove> = Vec::with_capacity(ks.len());
        let mut off = 0usize;
        for (p, &k) in ks.iter().enumerate() {
            let sz = sizes[p];
            let mask_slice = when_all.as_ref().map(|w| &w[off..off + sz]);
            off += sz;
            if sz == 0 {
                continue;
            }
            let active: Vec<usize> = match mask_slice {
                Some(m) => (0..sz).filter(|&i| m[i]).collect(),
                None => (0..sz).collect(),
            };
            if active.is_empty() {
                continue;
            }
            let g = elt(groups, k);
            let gp = plan
                .groups
                .iter()
                .find(|e| e.part == 0 && e.name == mv.who[p])
                .ok_or_else(|| bad("no continuous move program"))?;
            let sub = if active.len() < sz {
                Some(active.as_slice())
            } else {
                None
            };
            let Some(ins) = entry_inputs(st, groups, g, gp, &svals, sub)? else {
                return decline("continuous move inputs that cannot be built natively");
            };
            // SAFETY: the program is kept alive by the plan's descriptor.
            let prog = unsafe { &*gp.prog };
            let n_eval = active.len();
            let res = match prog.compute(ins, n_eval, n_eval)? {
                Ok(r) => r,
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            };
            let (mut dx, dy): (Vec<f64>, Option<Vec<f64>>) = if mv.mode == 5 {
                let Some(dx) = to_dbl(&res[0], n_eval) else {
                    return decline("non-numeric offset dx");
                };
                let dy = if nd == 2 {
                    let Some(d) = to_dbl(&res[1], n_eval) else {
                        return decline("non-numeric offset dy");
                    };
                    Some(d)
                } else {
                    None
                };
                (dx, dy)
            } else {
                let (Some(by), Some(hd)) = (to_dbl(&res[0], n_eval), to_dbl(&res[1], n_eval))
                else {
                    return decline("non-numeric forward args");
                };
                let dx: Vec<f64> = by.iter().zip(&hd).map(|(&b, &h)| b * h.cos()).collect();
                let dy = if nd == 2 {
                    Some(by.iter().zip(&hd).map(|(&b, &h)| b * h.sin()).collect())
                } else {
                    None
                };
                (dx, dy)
            };
            let Some(xj) = find_str(g, b".x")? else {
                return decline("missing .x");
            };
            let Some(old_x) = store::numbers_of::<f64>(elt(g, xj), rapi::REALSXP)? else {
                return decline(".x that is not double");
            };
            for (q, &row_i) in active.iter().enumerate() {
                dx[q] = wrap_or_clamp(old_x[row_i] + dx[q], mv.dims[0], mv.torus[0]);
            }
            let (yj, ny_vals) = if let Some(mut dy) = dy {
                let Some(yj) = find_str(g, b".y")? else {
                    return decline("missing .y");
                };
                let Some(old_y) = store::numbers_of::<f64>(elt(g, yj), rapi::REALSXP)? else {
                    return decline(".y that is not double");
                };
                for (q, &row_i) in active.iter().enumerate() {
                    dy[q] = wrap_or_clamp(old_y[row_i] + dy[q], mv.dims[1], mv.torus[1]);
                }
                (Some(yj), Some(dy))
            } else {
                (None, None)
            };
            let cj = if mv.on.is_some() && mv.x != rapi_nil() {
                find_str(g, b".cell")?
            } else {
                None
            };
            moves.push(ContMove {
                k,
                sz,
                active,
                xj,
                nx_vals: dx,
                yj,
                ny_vals,
                cj,
            });
        }
        // If hybrid continuous-on-grid, read patch ids and patch dims once
        let hybrid_patches: Option<(&[i32], usize, usize)> = if let Some(on_nm) = mv.on {
            if mv.x != rapi_nil() {
                let Some(pdims) = store::numbers_of::<i32>(mv.x, INTSXP)? else {
                    return decline("non-integer hybrid patch dims");
                };
                let Some(pk) = find(names_of(groups)?, on_nm) else {
                    return decline("hybrid patch group not found");
                };
                let pg = elt(groups, pk);
                let Some(idj) = find_str(pg, b".id")? else {
                    return decline("hybrid patch group missing .id");
                };
                let Some(pids) = store::numbers_of::<i32>(elt(pg, idj), INTSXP)? else {
                    return decline("hybrid patch .id not integer");
                };
                let pnx = pdims[0] as usize;
                let pny = if pdims.len() >= 2 {
                    pdims[1] as usize
                } else {
                    1
                };
                if pids.len() < pnx * pny {
                    return decline("hybrid patch ids shorter than grid");
                }
                Some((pids, pnx, pny))
            } else {
                None
            }
        } else {
            None
        };
        // commit (all groups evaluated without declining)
        let mut cur: Option<H> = None;
        for cm in moves {
            let gs = cur.as_ref().map_or(groups, |h| h.get());
            let g = elt(gs, cm.k);
            let new_cells: Option<Vec<i32>> = match (cm.cj, hybrid_patches) {
                (Some(_), Some((pids, pnx, pny))) => {
                    let mut out = Vec::with_capacity(cm.nx_vals.len());
                    let scale_x = (pnx as f64) / mv.dims[0];
                    if let Some(ref ny_v) = cm.ny_vals {
                        let scale_y = (pny as f64) / mv.dims[1];
                        for (&xv, &yv) in cm.nx_vals.iter().zip(ny_v.iter()) {
                            let ix = ((xv * scale_x).floor() as isize).clamp(0, pnx as isize - 1)
                                as usize;
                            let iy = ((yv * scale_y).floor() as isize).clamp(0, pny as isize - 1)
                                as usize;
                            out.push(pids[iy * pnx + ix]);
                        }
                    } else {
                        for &xv in &cm.nx_vals {
                            let ix = ((xv * scale_x).floor() as isize).clamp(0, pnx as isize - 1)
                                as usize;
                            out.push(pids[ix]);
                        }
                    }
                    Some(out)
                }
                _ => None,
            };
            let mut g_cur: Option<H> = None;
            let xn = cached_char(|s| s.x_ch.get(), c".x")?;
            if let Some(g1) = commit_cont_col(
                g,
                cm.xj,
                xn.get(),
                Vals::Dbl(Cow::Owned(cm.nx_vals)),
                &cm.active,
                cm.sz,
            )? {
                g_cur = Some(g1);
            }
            if let (Some(yj), Some(ny_vals)) = (cm.yj, cm.ny_vals) {
                let base_g = g_cur.as_ref().map_or(g, |h| h.get());
                let yn = cached_char(|s| s.y_ch.get(), c".y")?;
                if let Some(g2) = commit_cont_col(
                    base_g,
                    yj,
                    yn.get(),
                    Vals::Dbl(Cow::Owned(ny_vals)),
                    &cm.active,
                    cm.sz,
                )? {
                    g_cur = Some(g2);
                }
            }
            if let (Some(cj), Some(nc_vals)) = (cm.cj, new_cells) {
                let base_g = g_cur.as_ref().map_or(g, |h| h.get());
                let cn = unsafe { build(|| rapi::Rf_mkChar(c".cell".as_ptr())) }?;
                if let Some(g3) = commit_cont_col(
                    base_g,
                    cj,
                    cn.get(),
                    Vals::Int(Cow::Owned(nc_vals)),
                    &cm.active,
                    cm.sz,
                )? {
                    g_cur = Some(g3);
                }
            }
            if let Some(g2) = g_cur {
                let gs2 = replace_elt(gs, cm.k, g2.get())?;
                private_insert_list(gs2.get());
                cur = Some(gs2);
            }
        }
        return match cur {
            Some(gs) => {
                let s2 = replace_elt(st, gi, gs.get())?;
                private_insert_list(s2.get());
                Ok(Some(s2))
            }
            None => Ok(Some(keep(st)?)),
        };
    }

    match find_str(st, b"lattice")? {
        Some(li) if elt(st, li) == mv.lattice => {}
        _ => return decline("the lattice changed"),
    }
    // the moving groups' cells (borrowed until we know at least one agent moves)
    let mut orig_cells: Vec<&[i32]> = Vec::with_capacity(mv.who.len());
    for &k in &ks {
        let g = elt(groups, k);
        let Some(j) = find_str(g, b".cell")? else {
            return decline("a moving group without .cell");
        };
        match store::numbers_of::<i32>(elt(g, j), INTSXP)? {
            Some(v) => orig_cells.push(v),
            None => return decline("a .cell that is not integer"),
        }
    }
    let sizes: Vec<usize> = orig_cells.iter().map(|v| v.len()).collect();
    let n_all: usize = sizes.iter().sum();
    if n_all == 0 {
        return Ok(Some(keep(st)?));
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    let when_all: Option<Vec<bool>> = if mv.has_when {
        match eval_when(&svals, &sizes, Some(&orig_cells))? {
            Some(w) => Some(w),
            None => return decline("move when failed natively"),
        }
    } else {
        None
    };
    let n_movers = when_all
        .as_ref()
        .map_or(n_all, |w| w.iter().filter(|&&b| b).count());
    if n_movers == 0 {
        return Ok(Some(keep(st)?));
    }
    let mut cells: Vec<Vec<i32>> = orig_cells.iter().map(|s| s.to_vec()).collect();
    // the adjacency: CSR when cached on `MovePlan`, else `mv.nb` per cell
    let n_nb = mv
        .nb_csr
        .as_ref()
        .map_or_else(|| len(mv.nb), |(off, _)| off.len() - 1);
    let nb_at = |c: i32| -> savvy::Result<Option<&[i32]>> {
        if c < 1 || c as usize > n_nb {
            return Ok(Some(&[]));
        }
        if let Some((off, idx)) = &mv.nb_csr {
            let ci = c as usize - 1;
            return Ok(Some(&idx[off[ci] as usize..off[ci + 1] as usize]));
        }
        let v = elt(mv.nb, c as usize - 1);
        if v == rapi_nil() {
            return Ok(Some(&[]));
        }
        store::numbers_of::<i32>(v, INTSXP)
    };
    let mut ranges: Vec<std::borrow::Cow<'_, [i32]>> = Vec::new();
    if mv.has_range {
        for (p, &k) in ks.iter().enumerate() {
            let g = elt(groups, k);
            let gp = plan
                .groups
                .iter()
                .find(|e| e.part == 6 && e.name == mv.who[p])
                .ok_or_else(|| bad("no range program"))?;
            let ng = sizes[p];
            if ng == 0 {
                ranges.push(std::borrow::Cow::Borrowed(&[]));
                continue;
            }
            // SAFETY: the program is kept alive by the plan's descriptor.
            let prog = unsafe { &*gp.prog };
            // Fast path: bare integer column (`range = vision`) without `entry_inputs`/`compute`.
            if prog.rules().len() == 1
                && matches!(prog.rules()[0], tidyabm_core::expr::Node::Input(0))
                && gp.cols.len() == 1
                && gp.globs.is_empty()
                && gp.scope.is_empty()
            {
                if let Some(j) = find(names_of(g)?, gp.cols[0]) {
                    let c = elt(g, j);
                    if st_all_bare(&[c])? {
                        if let Some(xs) = store::numbers_of::<i32>(c, INTSXP)? {
                            if xs.len() == ng {
                                ranges.push(std::borrow::Cow::Borrowed(xs));
                                continue;
                            }
                        }
                    }
                }
            }
            let Some(ins) = entry_inputs(st, groups, g, gp, &svals, None)? else {
                return decline("range inputs that cannot be built natively");
            };
            let v = match prog.compute(ins, ng, ng)? {
                Ok(mut r) => recycle(r.remove(0), ng),
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            };
            let rv: Vec<i32> = match &v {
                Vals::Int(x) => x.to_vec(),
                Vals::Dbl(x) => x
                    .iter()
                    .map(|&d| {
                        let r = d.round_ties_even();
                        if r.is_nan() || !(-2147483647.0..=2147483647.0).contains(&r) {
                            NA_INT
                        } else {
                            r as i32
                        }
                    })
                    .collect(),
                _ => return decline("a range that is not numeric (R's error)"),
            };
            ranges.push(std::borrow::Cow::Owned(rv));
        }
    }
    // `direction =`: each mover's side of the lattice (`heading_names()`), as an
    // index into `dir_nb`, `None` for `NA`
    let is_dir = mv.mode == 3;
    let mut heading: Vec<Vec<Option<usize>>> = Vec::new();
    let mut dir_vecs: Vec<&[i32]> = Vec::new();
    let mut axis_vecs: Vec<&[i32]> = Vec::new();
    if is_dir || mv.axes {
        let dn: Vec<&[u8]> = names_of(mv.dir)?.iter().map(|&c| bytes(c)).collect();
        for k in 0..len(mv.dir) {
            match store::numbers_of::<i32>(elt(mv.dir, k), INTSXP)? {
                Some(v) => dir_vecs.push(v),
                None => return decline("a direction table that is not integer"),
            }
        }
        if mv.axes {
            for want in [b"north".as_slice(), b"south", b"east", b"west"] {
                if let Some(pos) = dn.iter().position(|&d| d == want) {
                    axis_vecs.push(dir_vecs[pos]);
                }
            }
        }
        if is_dir {
            let compass: [&[u8]; 4] = [b"north", b"east", b"south", b"west"];
            for (p, &k) in ks.iter().enumerate() {
                let g = elt(groups, k);
                let gp = plan
                    .groups
                    .iter()
                    .find(|e| e.part == 0 && e.name == mv.who[p])
                    .ok_or_else(|| bad("no heading program"))?;
                let ng = sizes[p];
                if ng == 0 {
                    heading.push(Vec::new());
                    continue;
                }
                let Some(ins) = entry_inputs(st, groups, g, gp, &svals, None)? else {
                    return Ok(None);
                };
                // SAFETY: the program is kept alive by the plan's descriptor.
                let prog = unsafe { &*gp.prog };
                let v = match prog.compute(ins, ng, ng)? {
                    Ok(mut r) => recycle(r.remove(0), ng),
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                };
                let mut hs: Vec<Option<usize>> = Vec::with_capacity(ng);
                for i in 0..ng {
                    let name: Option<Vec<u8>> = match &v {
                        Vals::Str(x) => {
                            // SAFETY: reading a static of R's.
                            if x[i] == unsafe { rapi::R_NaString } as usize {
                                None
                            } else {
                                let b = bytes(x[i] as SEXP);
                                if !b.is_ascii() {
                                    return decline("a non-ASCII heading");
                                }
                                Some(b.to_ascii_lowercase())
                            }
                        }
                        _ => {
                            // as.integer(round(as.numeric(v))) %% 4
                            let d = match &v {
                                Vals::Dbl(x) => x[i],
                                Vals::Int(x) | Vals::Lgl(x) => {
                                    if x[i] == NA_INT {
                                        f64::NAN
                                    } else {
                                        f64::from(x[i])
                                    }
                                }
                                Vals::Str(_) => unreachable!("strings above"),
                            };
                            let r = d.round_ties_even();
                            if r.is_nan() || !(-2147483647.0..=2147483647.0).contains(&r) {
                                None
                            } else {
                                Some(compass[(r as i64).rem_euclid(4) as usize].to_vec())
                            }
                        }
                    };
                    hs.push(match name {
                        None => None,
                        Some(nm) => match dn.iter().position(|&d| d == &nm[..]) {
                            Some(q) => Some(q),
                            None => {
                                return decline("a heading the lattice has no side for (R's error)")
                            }
                        },
                    });
                }
                heading.push(hs);
            }
        }
    }
    // `uphill()` / `downhill()`: prepare wired index and per-group inputs
    // before opening the RNG scope so any type/attribute decline happens cleanly
    struct GradGroup<'a> {
        prog: &'a RxProgram,
        /// `(vkind, col)`: 0 = patch col, 1 = mover col, 2 = `.dist` (None)
        cols: Vec<(u8, Option<Vals<'a>>)>,
        rest: Vec<Vals<'a>>,
        mover_x: Option<Vec<f64>>,
        mover_y: Option<Vec<f64>>,
    }
    let mut widx: Option<IdIndex> = None;
    let mut grad_groups: Vec<GradGroup> = Vec::new();
    let mut patch_xy: Option<(Vec<f64>, Option<Vec<f64>>)> = None;
    if mv.grad != 0 {
        let wired_info = match mv.on {
            Some(on) => {
                let Some(wk) = find(gnames, on) else {
                    return decline("wired group not found");
                };
                let wired = elt(groups, wk);
                if rows(wired).unwrap_or(0) == 0 {
                    return decline("empty wired group (R's error)");
                }
                let Some(wj) = find_str(wired, b".id")? else {
                    return decline("wired group without .id");
                };
                let Some(wids) = store::numbers_of::<i32>(elt(wired, wj), INTSXP)? else {
                    return decline("wired .id not integer");
                };
                widx = Some(IdIndex::new(wids));
                Some((wired, names_of(wired)?))
            }
            None => {
                if mv.ncell <= 0 {
                    return decline("empty lattice for gradient move");
                }
                None
            }
        };
        let ncell_u = mv.ncell.max(0) as usize;
        // SAFETY: reading a static of R's.
        let na_real = unsafe { rapi::R_NaReal };
        let need_dist = plan
            .groups
            .iter()
            .any(|e| e.part == 0 && e.wslot.contains(&2));
        if need_dist {
            let (px_s, py_s) = match wired_info {
                Some((wired, wnames)) => {
                    let Some(xi) = wnames.iter().position(|&c| bytes(c) == b".x") else {
                        return decline("wired group without .x for .dist");
                    };
                    let yi = wnames.iter().position(|&c| bytes(c) == b".y");
                    (elt(wired, xi), yi.map(|i| elt(wired, i)))
                }
                None => (mv.x, (mv.y != rapi_nil()).then_some(mv.y)),
            };
            let Some(px) = read_f64_col(px_s, na_real)? else {
                return decline("patch .x not numeric or has attributes");
            };
            let py = match py_s {
                Some(ys) if mv.dims.len() >= 2 => {
                    let Some(py) = read_f64_col(ys, na_real)? else {
                        return decline("patch .y not numeric or has attributes");
                    };
                    Some(py)
                }
                _ => None,
            };
            patch_xy = Some((px, py));
        }
        for (p, &k) in ks.iter().enumerate() {
            let g = elt(groups, k);
            let mnames = names_of(g)?;
            let gp = plan
                .groups
                .iter()
                .find(|e| e.part == 0 && e.name == mv.who[p])
                .ok_or_else(|| bad("no gradient program"))?;
            if gp.wslot.len() != gp.cols.len() {
                return Err(bad("gradient column kinds"));
            }
            let mut cols = Vec::with_capacity(gp.cols.len());
            for (j, &c) in gp.cols.iter().enumerate() {
                let vk = gp.wslot[j] as u8;
                if vk == 2 {
                    cols.push((2, None));
                    continue;
                }
                let is_mover = vk != 0;
                let v = if is_mover {
                    let Some(ci) = find(mnames, c) else {
                        return decline("a gradient column not found");
                    };
                    let col = elt(g, ci);
                    if !st_all_bare(&[col])? {
                        return decline("a gradient column with attributes");
                    }
                    let Some(v) = expr::vals_of(col, false)? else {
                        return decline("a gradient column of another type");
                    };
                    v
                } else if let Some((wired, wnames)) = wired_info {
                    let Some(ci) = find(wnames, c) else {
                        return decline("a gradient column not found");
                    };
                    let col = elt(wired, ci);
                    if !st_all_bare(&[col])? {
                        return decline("a gradient column with attributes");
                    }
                    let Some(v) = expr::vals_of(col, false)? else {
                        return decline("a gradient column of another type");
                    };
                    v
                } else {
                    match bytes(c) {
                        b".id" => Vals::Int(std::borrow::Cow::Owned((1..=mv.ncell).collect())),
                        b".x" => {
                            if !all_bare(&[mv.x])? || len(mv.x) != ncell_u {
                                return decline("lattice .x of another kind");
                            }
                            let Some(v) = expr::vals_of(mv.x, false)? else {
                                return decline("lattice .x of another type");
                            };
                            v
                        }
                        b".y" if mv.y != rapi_nil() => {
                            if !all_bare(&[mv.y])? || len(mv.y) != ncell_u {
                                return decline("lattice .y of another kind");
                            }
                            let Some(v) = expr::vals_of(mv.y, false)? else {
                                return decline("lattice .y of another type");
                            };
                            v
                        }
                        _ => return decline("a patchless gradient column not found"),
                    }
                };
                cols.push((vk, Some(v)));
            }
            let (mover_x, mover_y) = if gp.wslot.contains(&2) {
                let Some(xi) = mnames.iter().position(|&c| bytes(c) == b".x") else {
                    return decline("mover without .x for .dist");
                };
                let Some(mx) = read_f64_col(elt(g, xi), na_real)? else {
                    return decline("mover .x not numeric or has attributes");
                };
                let my = if mv.dims.len() >= 2 {
                    match mnames.iter().position(|&c| bytes(c) == b".y") {
                        Some(yi) => {
                            let Some(my) = read_f64_col(elt(g, yi), na_real)? else {
                                return decline("mover .y not numeric or has attributes");
                            };
                            Some(my)
                        }
                        None => None,
                    }
                } else {
                    None
                };
                (Some(mx), my)
            } else {
                (None, None)
            };
            let mut xs = Vec::new();
            if !read_globals(st, &gp.globs, &mut xs)? {
                return decline("a global not found");
            }
            if !read_scope(&svals, &gp.scope, &mut xs)? {
                return decline("a formula-environment value not found");
            }
            let Some(rest) = inputs(&xs)? else {
                return decline("a global or scope value of an unsupported type");
            };
            // SAFETY: the program is kept alive by the plan's descriptor.
            grad_groups.push(GradGroup {
                prog: unsafe { &*gp.prog },
                cols,
                rest,
                mover_x,
                mover_y,
            });
        }
    }
    // Pre-evaluate patch-only gradient scores once across all cells (before opening RNG
    // so any decline leaves `.Random.seed` untouched).
    enum PatchScores<'a> {
        Int(&'a [i32]),
        Dbl(Vec<f64>),
    }
    impl PatchScores<'_> {
        #[inline(always)]
        fn get(&self, idx: usize, fill_na: f64) -> f64 {
            match self {
                PatchScores::Int(xs) => {
                    let v = xs[idx];
                    if v == NA_INT {
                        fill_na
                    } else {
                        f64::from(v)
                    }
                }
                PatchScores::Dbl(xs) => xs[idx],
            }
        }
    }
    struct PatchScoreTable<'a> {
        scores: PatchScores<'a>,
        valid: Option<Vec<bool>>,
    }
    let mut patch_score_tables: Option<Vec<PatchScoreTable<'_>>> = None;
    if mv.grad != 0
        && mv.ncell > 0
        && grad_groups.iter().all(|gg| {
            !gg.prog.draws_any()
                && gg.cols.iter().all(|(vk, _)| *vk == 0)
                && gg.rest.iter().all(|v| v.len() == 1)
        })
    {
        let uphill = mv.grad > 0;
        let fill_na = if uphill {
            f64::NEG_INFINITY
        } else {
            f64::INFINITY
        };
        let ncell_u = mv.ncell as usize;
        let n_patch = match &widx {
            Some(IdIndex::Shift { len, .. }) => *len,
            Some(_) => grad_groups
                .first()
                .and_then(|gg| gg.cols.first().and_then(|(_, v)| v.as_ref().map(Vals::len)))
                .unwrap_or(ncell_u),
            None => ncell_u,
        };
        let identity_map = match &widx {
            None => n_patch == ncell_u,
            Some(IdIndex::Shift { min, len }) => *min == 1 && *len == ncell_u,
            _ => false,
        };
        let mut tables = Vec::with_capacity(grad_groups.len());
        let mut all_ok = n_patch > 0;
        for gg in &grad_groups {
            if !all_ok {
                break;
            }
            if identity_map
                && gg.prog.rules().len() == 1
                && matches!(gg.prog.rules()[0], tidyabm_core::expr::Node::Input(0))
                && !gg.cols.is_empty()
            {
                if let Some(
                    Vals::Int(std::borrow::Cow::Borrowed(xs))
                    | Vals::Lgl(std::borrow::Cow::Borrowed(xs)),
                ) = gg.cols[0].1.as_ref()
                {
                    if xs.len() == n_patch {
                        tables.push(PatchScoreTable {
                            scores: PatchScores::Int(xs),
                            valid: None,
                        });
                        continue;
                    }
                }
            }
            let val_opt: Option<Vals<'_>> = if gg.prog.rules().len() == 1
                && matches!(gg.prog.rules()[0], tidyabm_core::expr::Node::Input(0))
                && !gg.cols.is_empty()
            {
                gg.cols[0].1.clone()
            } else {
                let mut ins = Vec::with_capacity(gg.cols.len() + gg.rest.len());
                for (_, v) in &gg.cols {
                    match v {
                        Some(cv) => ins.push(tidyabm_core::expr::lend(cv, None)),
                        None => {
                            all_ok = false;
                            break;
                        }
                    }
                }
                if !all_ok {
                    break;
                }
                ins.extend(gg.rest.iter().cloned());
                match gg.prog.compute_one(0, &ins, n_patch)? {
                    Ok(v) => Some(recycle(v, n_patch)),
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                }
            };
            let Some(val) = val_opt else {
                all_ok = false;
                break;
            };
            let Some(raw_scores) = scores_from_vals(&val, fill_na) else {
                all_ok = false;
                break;
            };
            if raw_scores.len() != n_patch {
                all_ok = false;
                break;
            }
            if identity_map {
                tables.push(PatchScoreTable {
                    scores: PatchScores::Dbl(raw_scores),
                    valid: None,
                });
            } else {
                let mut scores = vec![fill_na; ncell_u];
                let mut valid = vec![false; ncell_u];
                for c in 1..=mv.ncell {
                    let wr = match &widx {
                        Some(ix) => ix.get(c),
                        None => Some(c as usize - 1),
                    };
                    if let Some(wr) = wr {
                        if wr < raw_scores.len() {
                            scores[c as usize - 1] = raw_scores[wr];
                            valid[c as usize - 1] = true;
                        }
                    }
                }
                tables.push(PatchScoreTable {
                    scores: PatchScores::Dbl(scores),
                    valid: Some(valid),
                });
            }
        }
        if all_ok && tables.len() == grad_groups.len() {
            patch_score_tables = Some(tables);
        }
    }
    // Extract 2-D grid geometry `(w, h, tx, ty, diag)` from `mv.lattice` when it is
    // a standard 2-D grid (`ncell == w * h`, `x = ci % w + 1`, `y = ci / w + 1`).
    let move_grid: Option<(usize, usize, bool, bool, bool)> = (|| -> savvy::Result<Option<_>> {
        let lat = mv.lattice;
        if lat == rapi_nil() || mv.ncell < 4 {
            return Ok(None);
        }
        let Some(ti) = find_str(lat, b"type")? else {
            return Ok(None);
        };
        let ty_s = elt(lat, ti);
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
                if p[0] < 2 || p[1] < 2 {
                    return Ok(None);
                }
                (p[0] as usize, p[1] as usize)
            }
            rapi::REALSXP if len(ds) == 2 => {
                let Some(p) = store::numbers_of::<f64>(ds, rapi::REALSXP)? else {
                    return Ok(None);
                };
                if p[0] < 2.0 || p[1] < 2.0 || p[0].fract() != 0.0 || p[1].fract() != 0.0 {
                    return Ok(None);
                }
                (p[0] as usize, p[1] as usize)
            }
            _ => return Ok(None),
        };
        if w.checked_mul(h) != Some(mv.ncell as usize) {
            return Ok(None);
        }
        let Some(tri) = find_str(lat, b"torus")? else {
            return Ok(None);
        };
        let Some(tr) = store::numbers_of::<i32>(elt(lat, tri), rapi::LGLSXP)? else {
            return Ok(None);
        };
        let (tx, ty) = match tr.len() {
            1 if tr[0] != NA_INT => (tr[0] == 1, tr[0] == 1),
            2 if tr[0] != NA_INT && tr[1] != NA_INT => (tr[0] == 1, tr[1] == 1),
            _ => return Ok(None),
        };
        let Some(dgi) = find_str(lat, b"diagonals")? else {
            return Ok(None);
        };
        let Some(dg) = store::numbers_of::<i32>(elt(lat, dgi), rapi::LGLSXP)? else {
            return Ok(None);
        };
        if dg.len() != 1 || dg[0] == NA_INT {
            return Ok(None);
        }
        Ok(Some((w, h, tx, ty, dg[0] == 1)))
    })()?;
    let cand_cells = |here: i32, rk: i32| -> savvy::Result<Option<Vec<i32>>> {
        if rk == NA_INT || rk < 1 {
            return Ok(Some(Vec::new()));
        }
        let rk = rk as usize;
        if rk <= 1 && !mv.axes {
            return Ok(nb_at(here)?.map(|v| v.to_vec()));
        }
        if mv.axes {
            let mut out = Vec::new();
            for tbl in &axis_vecs {
                let mut cur = here;
                for _ in 0..rk {
                    if cur < 1 {
                        return Ok(None);
                    }
                    if cur as usize > tbl.len() {
                        break;
                    }
                    cur = tbl[cur as usize - 1];
                    if cur == NA_INT || cur == here {
                        break;
                    }
                    if !out.contains(&cur) {
                        out.push(cur);
                    }
                }
            }
            return Ok(Some(out));
        }
        thread_local! {
            static BFS_STAMP: std::cell::RefCell<(Vec<u32>, u32)> =
                const { std::cell::RefCell::new((Vec::new(), 0)) };
        }
        let cap = n_nb.max(mv.ncell.max(0) as usize);
        let use_stamp = here >= 1 && (here as usize) <= cap;
        let mut seen = Vec::with_capacity(16);
        let mut frontier = vec![here];
        let mut next = Vec::with_capacity(16);
        if use_stamp {
            let res: savvy::Result<Option<()>> = BFS_STAMP.with(|cell| {
                let mut st = cell.borrow_mut();
                if st.0.len() < cap {
                    st.0.resize(cap, 0);
                }
                st.1 = st.1.wrapping_add(1);
                if st.1 == 0 {
                    st.0.fill(0);
                    st.1 = 1;
                }
                let stamp = st.1;
                st.0[here as usize - 1] = stamp;
                for _ in 0..rk {
                    next.clear();
                    for &c in &frontier {
                        let Some(ns) = nb_at(c)? else {
                            return Ok(None);
                        };
                        for &nb in ns {
                            if nb >= 1 && (nb as usize) <= cap {
                                let idx = nb as usize - 1;
                                if st.0[idx] != stamp {
                                    st.0[idx] = stamp;
                                    next.push(nb);
                                }
                            } else if nb != here && !seen.contains(&nb) && !next.contains(&nb) {
                                next.push(nb);
                            }
                        }
                    }
                    if next.is_empty() {
                        break;
                    }
                    seen.extend_from_slice(&next);
                    std::mem::swap(&mut frontier, &mut next);
                }
                Ok(Some(()))
            });
            if res?.is_none() {
                return Ok(None);
            }
            return Ok(Some(seen));
        }
        seen.push(here);
        for _ in 0..rk {
            next.clear();
            for &c in &frontier {
                let Some(ns) = nb_at(c)? else {
                    return Ok(None);
                };
                for &nb in ns {
                    if !seen.contains(&nb) && !next.contains(&nb) {
                        next.push(nb);
                    }
                }
            }
            if next.is_empty() {
                break;
            }
            seen.extend_from_slice(&next);
            std::mem::swap(&mut frontier, &mut next);
        }
        seen.remove(0);
        Ok(Some(seen))
    };
    let res: savvy::Result<Option<()>> = crate::rng::with_rng(|r| {
        // Under the fast generator, independent `random_neighbour` moves (`!avoid`,
        // `range <= 1`, no gradient/heading/axes) need neither mover-order shuffling
        // nor per-mover `RDraws::unif_index` calls: draw buffered 32-bit indices in
        // sequential row order.
        if r.is_fast()
            && mv.mode != 2
            && heading.is_empty()
            && mv.grad == 0
            && !mv.avoid
            && !mv.has_range
            && mv.range <= 1
            && !mv.axes
        {
            if let Some(csr) = &mv.nb_csr {
                let mut draws = match_step::FastBitDraws::new(r, n_movers);
                random_steps(&mut cells, when_all.as_deref(), csr, &mut draws);
                return Ok(Some(()));
            }
        }
        // (group, row) of every active mover
        let mut owner: Vec<(usize, usize)> = Vec::with_capacity(n_all);
        let mut off = 0usize;
        for (gk, &sz) in sizes.iter().enumerate() {
            for r in 0..sz {
                if when_all.as_ref().map_or(true, |w| w[off + r]) {
                    owner.push((gk, r));
                }
            }
            off += sz;
        }
        let ord: Vec<usize> = if n_movers > 1 {
            if r.is_fast() && i32::try_from(n_movers).is_ok() {
                let mut v: Vec<i32> = (0..n_movers as i32).collect();
                r.shuffle_i32(&mut v);
                v.into_iter().map(|k| k as usize).collect()
            } else {
                tidyabm_core::sample::sample_int(r, n_movers, n_movers, false)
                    .map_err(|e| bad(&format!("move order: {e}")))?
                    .iter()
                    .map(|&k| k as usize - 1)
                    .collect()
            }
        } else {
            vec![0]
        };
        let build_occ = |cells: &[Vec<i32>]| -> Option<Vec<i32>> {
            let mx = cells
                .iter()
                .flatten()
                .filter(|&&c| c != NA_INT)
                .copied()
                .max()
                .unwrap_or(0)
                .max(0);
            let nbins = n_nb.max(mv.ncell.max(0) as usize).max(mx as usize);
            let mut occ = vec![0; nbins];
            for &c in cells.iter().flatten() {
                if c != NA_INT {
                    if c < 1 {
                        return None;
                    }
                    occ[c as usize - 1] += 1;
                }
            }
            Some(occ)
        };
        let taken =
            |occ: &[i32], i: i32| i >= 1 && (i as usize) <= occ.len() && occ[i as usize - 1] > 0;
        if mv.mode == 2 {
            let mut occupied: Vec<i32> = if mv.avoid {
                let Some(o) = build_occ(&cells) else {
                    return Ok(None);
                };
                o
            } else {
                Vec::new()
            };
            let ncell = mv.ncell.max(0) as usize;
            let mut free = if mv.avoid {
                Some(FreeSet::from_occupied(&occupied, ncell))
            } else {
                None
            };
            for &m in &ord {
                let (gk, rw) = owner[m];
                let here = cells[gk][rw];
                if here == NA_INT {
                    continue;
                }
                let target = if let Some(ref mut fs) = free {
                    if fs.is_empty() {
                        continue;
                    }
                    let k = if fs.len() == 1 {
                        0
                    } else {
                        tidyabm_core::sample::RDraws::unif_index(r, fs.len() as f64) as usize
                    };
                    let t = fs.kth(k);
                    if here < 1 || here as usize > occupied.len() {
                        return Ok(None);
                    }
                    occupied[here as usize - 1] -= 1;
                    occupied[t as usize - 1] += 1;
                    fs.remove(t as usize - 1);
                    if occupied[here as usize - 1] == 0 && here as usize <= ncell {
                        fs.insert(here as usize - 1);
                    }
                    t
                } else {
                    if ncell == 0 {
                        return Ok(None);
                    }
                    tidyabm_core::sample::RDraws::unif_index(r, ncell as f64) as i32 + 1
                };
                cells[gk][rw] = target;
            }
            return Ok(Some(()));
        }
        if !heading.is_empty() {
            let mut occupied: Vec<i32> = if mv.avoid {
                let Some(o) = build_occ(&cells) else {
                    return Ok(None);
                };
                o
            } else {
                Vec::new()
            };
            for &m in &ord {
                let (gk, rw) = owner[m];
                let here = cells[gk][rw];
                if here == NA_INT {
                    continue;
                }
                let Some(d) = heading[gk][rw] else { continue };
                let tbl = dir_vecs[d];
                if here < 1 {
                    return Ok(None);
                }
                // dir_nb[[d]][here] past its end is NA: the mover stays
                if here as usize > tbl.len() {
                    continue;
                }
                let target = tbl[here as usize - 1];
                if target == NA_INT {
                    continue;
                }
                if mv.avoid {
                    if target != here && taken(&occupied, target) {
                        continue;
                    }
                    if !move_occupied(&mut occupied, here, target) {
                        return Ok(None);
                    }
                }
                cells[gk][rw] = target;
            }
            return Ok(Some(()));
        }
        if mv.grad == 0 && !mv.avoid && !mv.has_range && mv.range <= 1 && !mv.axes {
            if let Some((ref nb_off, ref nb_idx)) = mv.nb_csr {
                // Zero-allocation CSR draw for both torus (constant degree) and
                // bounded grids (variable corner/edge/interior degrees).
                for &m in &ord {
                    let (gk, rw) = owner[m];
                    let here = cells[gk][rw];
                    if here == NA_INT || here < 1 || here as usize > n_nb {
                        continue;
                    }
                    let c = here as usize - 1;
                    let s = &nb_idx[nb_off[c] as usize..nb_off[c + 1] as usize];
                    if !s.is_empty() {
                        let j = if s.len() == 1 {
                            0
                        } else {
                            tidyabm_core::sample::RDraws::unif_index(r, s.len() as f64) as usize
                        };
                        cells[gk][rw] = s[j];
                    }
                }
                return Ok(Some(()));
            }
        }
        // one mover at a time (random with avoid/range/axes, or uphill/downhill)
        let mut occupied: Vec<i32> = if mv.avoid {
            let Some(o) = build_occ(&cells) else {
                return Ok(None);
            };
            o
        } else {
            Vec::new()
        };
        if mv.grad != 0 {
            let uphill = mv.grad > 0;
            if let Some(ref tables) = patch_score_tables {
                let ncell_u = mv.ncell as usize;
                let mut best_cells: Vec<i32> = Vec::with_capacity(32);
                thread_local! {
                    static SEEN_STAMP: std::cell::RefCell<(Vec<u32>, u32)> =
                        const { std::cell::RefCell::new((Vec::new(), 0)) };
                }
                let (mut seen_stamp, mut stamp) = if mv.axes {
                    SEEN_STAMP.with(|cell| {
                        let (mut v, s) = std::mem::take(&mut *cell.borrow_mut());
                        if v.len() < ncell_u {
                            v.resize(ncell_u, 0);
                        }
                        (v, s)
                    })
                } else {
                    (Vec::new(), 0)
                };
                let mut tie_rng = TieRng::new(r, n_movers);
                // Ultra-fast 2-D grid axes_only integer-score path (e.g. Sugarscape):
                // walks `(x, y)` directly in registers (eliminates 40KB `axis_vecs` pointer
                // chasing, `seen_stamp` when `2*rku < min(w, h)`, and `i32 -> f64` casts).
                if mv.axes && axis_vecs.len() == 4 {
                    if let Some((gw, gh, gtx, gty, _)) = move_grid {
                        let all_int_direct = tables
                            .iter()
                            .all(|t| t.valid.is_none() && matches!(t.scores, PatchScores::Int(_)));
                        if all_int_direct {
                            let min_dim = gw.min(gh);
                            let fill_i = if uphill { i32::MIN } else { i32::MAX };
                            let mut grad_err = false;
                            let mut ties = [0i32; ARMS + 1];
                            // per group, once it has a mover: each cell's score, `fill_i`
                            // where nobody may enter
                            let mut open: Vec<Vec<i32>> = vec![Vec::new(); tables.len()];
                            let entry = |s: i32, busy: bool| {
                                if (s == NA_INT) | busy {
                                    fill_i
                                } else {
                                    s
                                }
                            };
                            let resettle =
                                |occ: &mut [i32], open: &mut [Vec<i32>], from: usize, to: i32| {
                                    let to = to as usize - 1;
                                    occ[from] -= 1;
                                    occ[to] += 1;
                                    for (o, t) in open.iter_mut().zip(tables.iter()) {
                                        if let (false, PatchScores::Int(s)) =
                                            (o.is_empty(), &t.scores)
                                        {
                                            o[from] = entry(s[from], occ[from] > 0);
                                            o[to] = fill_i;
                                        }
                                    }
                                };
                            for &m in &ord {
                                let (gk, rw) = owner[m];
                                let here = cells[gk][rw];
                                if here == NA_INT {
                                    continue;
                                }
                                if here < 1 || here as usize > ncell_u {
                                    grad_err = true;
                                    break;
                                }
                                let PatchScores::Int(iscores) = tables[gk].scores else {
                                    unreachable!();
                                };
                                if open[gk].is_empty() {
                                    let mut o = iscores.to_vec();
                                    if mv.avoid {
                                        for (s, &busy) in o.iter_mut().zip(&occupied) {
                                            *s = entry(*s, busy > 0);
                                        }
                                    } else {
                                        o.iter_mut().for_each(|s| *s = entry(*s, false));
                                    }
                                    open[gk] = o;
                                }
                                let h_idx = here as usize - 1;
                                let raw_h = iscores[h_idx];
                                let mut best_val = if raw_h == NA_INT { fill_i } else { raw_h };
                                best_cells.clear();
                                best_cells.push(here);
                                let rk = if mv.has_range {
                                    ranges[gk][rw]
                                } else {
                                    mv.range as i32
                                };
                                if rk != NA_INT && rk >= 1 {
                                    let rku = rk as usize;
                                    let hx = h_idx % gw;
                                    let hy = h_idx / gw;
                                    let no_dup = 2 * rku < min_dim;
                                    if !no_dup {
                                        stamp = stamp.wrapping_add(1);
                                        if stamp == 0 {
                                            seen_stamp.fill(0);
                                            stamp = 1;
                                        }
                                        seen_stamp[h_idx] = stamp;
                                    }
                                    // the common case, without a branch per cell: read the arms,
                                    // then find the best value, then the cells that have it
                                    let inside = |at: usize, dim: usize, wraps: bool| {
                                        wraps || (at >= rku && at + rku < dim)
                                    };
                                    if no_dup
                                        && best_val != fill_i
                                        && 4 * rku <= ARMS
                                        && inside(hx, gw, gtx)
                                        && inside(hy, gh, gty)
                                    {
                                        let dims = (gw, gh, hx, hy);
                                        let m = if uphill {
                                            best_on_arms::<true>(
                                                &open[gk], dims, rku, best_val, &mut ties,
                                            )
                                        } else {
                                            best_on_arms::<false>(
                                                &open[gk], dims, rku, best_val, &mut ties,
                                            )
                                        };
                                        let pick = if m == 1 { 0 } else { tie_rng.pick(m) };
                                        let target = ties[pick];
                                        if mv.avoid && target != here {
                                            resettle(&mut occupied, &mut open, h_idx, target);
                                        }
                                        cells[gk][rw] = target;
                                        continue;
                                    }
                                    // north (+y), south (-y), east (+x), west (-x)
                                    let dirs: [(isize, isize); 4] =
                                        [(0, 1), (0, -1), (1, 0), (-1, 0)];
                                    for (dx, dy) in dirs {
                                        let mut cx = hx as isize;
                                        let mut cy = hy as isize;
                                        for _ in 0..rku {
                                            cx += dx;
                                            cy += dy;
                                            if dx != 0 {
                                                if cx < 0 {
                                                    if gtx {
                                                        cx = gw as isize - 1;
                                                    } else {
                                                        break;
                                                    }
                                                } else if cx >= gw as isize {
                                                    if gtx {
                                                        cx = 0;
                                                    } else {
                                                        break;
                                                    }
                                                }
                                            } else if cy < 0 {
                                                if gty {
                                                    cy = gh as isize - 1;
                                                } else {
                                                    break;
                                                }
                                            } else if cy >= gh as isize {
                                                if gty {
                                                    cy = 0;
                                                } else {
                                                    break;
                                                }
                                            }
                                            let ci = cy as usize * gw + cx as usize;
                                            if ci == h_idx {
                                                break;
                                            }
                                            if !no_dup {
                                                if seen_stamp[ci] == stamp {
                                                    continue;
                                                }
                                                seen_stamp[ci] = stamp;
                                            }
                                            if mv.avoid && occupied[ci] > 0 {
                                                continue;
                                            }
                                            let raw_s = iscores[ci];
                                            let s = if raw_s == NA_INT { fill_i } else { raw_s };
                                            if (uphill && s > best_val) || (!uphill && s < best_val)
                                            {
                                                best_val = s;
                                                best_cells.clear();
                                                best_cells.push(ci as i32 + 1);
                                            } else if s == best_val {
                                                best_cells.push(ci as i32 + 1);
                                            }
                                        }
                                    }
                                }
                                let target = if best_cells.len() == 1 {
                                    best_cells[0]
                                } else {
                                    best_cells[tie_rng.pick(best_cells.len())]
                                };
                                if mv.avoid && target != here {
                                    resettle(&mut occupied, &mut open, h_idx, target);
                                }
                                cells[gk][rw] = target;
                            }
                            SEEN_STAMP.with(|cell| {
                                *cell.borrow_mut() = (seen_stamp, stamp);
                            });
                            if grad_err {
                                return Ok(None);
                            }
                            return Ok(Some(()));
                        }
                    }
                }
                let mut grad_err = false;
                let fill_na = if uphill {
                    f64::NEG_INFINITY
                } else {
                    f64::INFINITY
                };
                for &m in &ord {
                    let (gk, rw) = owner[m];
                    let here = cells[gk][rw];
                    if here == NA_INT {
                        continue;
                    }
                    if here < 1 || here as usize > ncell_u {
                        grad_err = true;
                        break;
                    }
                    let tbl_s = &tables[gk];
                    let h_idx = here as usize - 1;
                    if let Some(ref val_m) = tbl_s.valid {
                        if !val_m[h_idx] {
                            grad_err = true;
                            break;
                        }
                    }
                    let rk = if mv.has_range {
                        ranges[gk][rw]
                    } else {
                        mv.range as i32
                    };
                    let scores = &tbl_s.scores;
                    let mut best_val = scores.get(h_idx, fill_na);
                    best_cells.clear();
                    best_cells.push(here);
                    if rk != NA_INT && rk >= 1 {
                        let consider =
                            |c: i32, best_val: &mut f64, best_cells: &mut Vec<i32>| -> bool {
                                if mv.avoid && taken(&occupied, c) {
                                    return true;
                                }
                                if c < 1 || c as usize > ncell_u {
                                    return false;
                                }
                                let ci = c as usize - 1;
                                if tbl_s.valid.as_ref().is_some_and(|vm| !vm[ci]) {
                                    return false;
                                }
                                let s = scores.get(ci, fill_na);
                                if (uphill && s > *best_val) || (!uphill && s < *best_val) {
                                    *best_val = s;
                                    best_cells.clear();
                                    best_cells.push(c);
                                } else if s == *best_val {
                                    best_cells.push(c);
                                }
                                true
                            };
                        if mv.axes {
                            stamp = stamp.wrapping_add(1);
                            if stamp == 0 {
                                seen_stamp.fill(0);
                                stamp = 1;
                            }
                            seen_stamp[h_idx] = stamp;
                            let rku = rk as usize;
                            for ax in &axis_vecs {
                                let mut cur = here;
                                for _ in 0..rku {
                                    if cur < 1 {
                                        grad_err = true;
                                        break;
                                    }
                                    if cur as usize > ax.len() {
                                        break;
                                    }
                                    cur = ax[cur as usize - 1];
                                    if cur == NA_INT || cur == here {
                                        break;
                                    }
                                    if cur < 1 || cur as usize > ncell_u {
                                        grad_err = true;
                                        break;
                                    }
                                    let ci = cur as usize - 1;
                                    if seen_stamp[ci] == stamp {
                                        continue;
                                    }
                                    seen_stamp[ci] = stamp;
                                    if !consider(cur, &mut best_val, &mut best_cells) {
                                        grad_err = true;
                                        break;
                                    }
                                }
                                if grad_err {
                                    break;
                                }
                            }
                            if grad_err {
                                break;
                            }
                        } else {
                            let owned_raw;
                            let slice: &[i32] = if rk == 1 {
                                let Some(ns) = nb_at(here)? else {
                                    grad_err = true;
                                    break;
                                };
                                ns
                            } else {
                                let Some(raw) = cand_cells(here, rk)? else {
                                    grad_err = true;
                                    break;
                                };
                                owned_raw = raw;
                                &owned_raw
                            };
                            for &c in slice {
                                if c == NA_INT || c == here {
                                    continue;
                                }
                                if !consider(c, &mut best_val, &mut best_cells) {
                                    grad_err = true;
                                    break;
                                }
                            }
                            if grad_err {
                                break;
                            }
                        }
                    }
                    let target = if best_cells.len() == 1 {
                        best_cells[0]
                    } else {
                        best_cells[tie_rng.pick(best_cells.len())]
                    };
                    if mv.avoid && target != here && !move_occupied(&mut occupied, here, target) {
                        grad_err = true;
                        break;
                    }
                    cells[gk][rw] = target;
                }
                if mv.axes {
                    SEEN_STAMP.with(|cell| {
                        *cell.borrow_mut() = (seen_stamp, stamp);
                    });
                }
                if grad_err {
                    return Ok(None);
                }
                return Ok(Some(()));
            }
            let fill_na = if uphill {
                f64::NEG_INFINITY
            } else {
                f64::INFINITY
            };
            let mut ev = expr::Evaluator::new(Some(r));
            for &m in &ord {
                let (gk, rw) = owner[m];
                let here = cells[gk][rw];
                if here == NA_INT {
                    continue;
                }
                let rk = if mv.has_range {
                    ranges[gk][rw]
                } else {
                    mv.range as i32
                };
                let Some(raw) = cand_cells(here, rk)? else {
                    return Ok(None);
                };
                let mut cand = Vec::with_capacity(raw.len() + 1);
                cand.push(here);
                for c in raw {
                    if c != NA_INT && !cand.contains(&c) {
                        cand.push(c);
                    }
                }
                if mv.avoid {
                    cand.retain(|&c| c == here || !taken(&occupied, c));
                }
                if cand.is_empty() {
                    continue;
                }
                let np = cand.len();
                let mut wrows = Vec::with_capacity(np);
                for &c in &cand {
                    let wr = match &widx {
                        Some(ix) => ix.get(c),
                        None => (c >= 1 && c <= mv.ncell).then_some(c as usize - 1),
                    };
                    let Some(wr) = wr else {
                        return Ok(None);
                    };
                    wrows.push(wr);
                }
                let gg = &grad_groups[gk];
                let mut ins = Vec::with_capacity(gg.cols.len() + gg.rest.len());
                for (vk, v) in &gg.cols {
                    match vk {
                        0 => ins.push(tidyabm_core::expr::take(
                            v.as_ref().ok_or_else(|| bad("grad patch col"))?,
                            &wrows,
                        )),
                        1 => ins.push(recycle(
                            one_at(v.as_ref().ok_or_else(|| bad("grad mover col"))?, rw),
                            np,
                        )),
                        2 => {
                            let (px, py) = patch_xy.as_ref().ok_or_else(|| bad("patch xy"))?;
                            let mx = gg.mover_x.as_ref().ok_or_else(|| bad("mover x"))?;
                            let my = gg.mover_y.as_deref();
                            let dv: Vec<f64> = wrows
                                .iter()
                                .map(|&wr| {
                                    space_dist_pair(
                                        px[wr],
                                        py.as_ref().map(|y| y[wr]),
                                        mx[rw],
                                        my.map(|y| y[rw]),
                                        &mv.dims,
                                        &mv.torus,
                                    )
                                })
                                .collect();
                            ins.push(Vals::Dbl(std::borrow::Cow::Owned(dv)));
                        }
                        _ => return Err(bad("grad col kind")),
                    }
                }
                ins.extend(gg.rest.iter().cloned());
                let val = match ev.eval(gg.prog, 0, &ins, np)? {
                    Ok(v) => recycle(v, np),
                    Err(d) => {
                        expr::note_decline(&d);
                        return Ok(None);
                    }
                };
                let Some(scores) = scores_from_vals(&val, fill_na) else {
                    return Ok(None);
                };
                let best_val = if uphill {
                    scores.iter().copied().fold(f64::NEG_INFINITY, f64::max)
                } else {
                    scores.iter().copied().fold(f64::INFINITY, f64::min)
                };
                let best: Vec<usize> = scores
                    .iter()
                    .enumerate()
                    .filter_map(|(i, &s)| (s == best_val).then_some(i))
                    .collect();
                if best.is_empty() {
                    continue;
                }
                let pick = if best.len() == 1 {
                    best[0]
                } else {
                    let rng = ev.rng().ok_or_else(|| bad("no move rng"))?;
                    best[tidyabm_core::sample::RDraws::unif_index(rng, best.len() as f64) as usize]
                };
                let target = cand[pick];
                if mv.avoid && target != here && !move_occupied(&mut occupied, here, target) {
                    return Ok(None);
                }
                cells[gk][rw] = target;
            }
            return Ok(Some(()));
        }
        if mv.avoid && !mv.has_range && mv.range <= 1 && !mv.axes {
            if let Some((ref nb_off, ref nb_idx)) = mv.nb_csr {
                let mut tie_rng = TieRng::new(r, n_movers);
                let mut cand_arr = [0i32; 16];
                let mut cand_buf: Vec<i32> = Vec::new();
                for &m in &ord {
                    let (gk, rw) = owner[m];
                    let here = cells[gk][rw];
                    if here == NA_INT || mv.range < 1 || here < 1 || here as usize > n_nb {
                        continue;
                    }
                    let c = here as usize - 1;
                    let s = &nb_idx[nb_off[c] as usize..nb_off[c + 1] as usize];
                    let target = if s.len() <= 16 {
                        let mut nc = 0usize;
                        for &nb in s {
                            if nb == here || !taken(&occupied, nb) {
                                cand_arr[nc] = nb;
                                nc += 1;
                            }
                        }
                        if nc == 0 {
                            continue;
                        }
                        if nc == 1 {
                            cand_arr[0]
                        } else {
                            cand_arr[tie_rng.pick(nc)]
                        }
                    } else {
                        cand_buf.clear();
                        for &nb in s {
                            if nb == here || !taken(&occupied, nb) {
                                cand_buf.push(nb);
                            }
                        }
                        if cand_buf.is_empty() {
                            continue;
                        }
                        if cand_buf.len() == 1 {
                            cand_buf[0]
                        } else {
                            cand_buf[tie_rng.pick(cand_buf.len())]
                        }
                    };
                    if target != here && !move_occupied(&mut occupied, here, target) {
                        return Ok(None);
                    }
                    cells[gk][rw] = target;
                }
                return Ok(Some(()));
            }
        }
        // Fast-RNG 2-D grid range > 1 (`!axes`, e.g. Rebellion): enumerate Chebyshev
        // (diagonals) or Manhattan (!diagonals) ball directly without BFS or per-mover allocs.
        if r.is_fast() && !mv.axes {
            if let Some((gw, gh, gtx, gty, gdiag)) = move_grid {
                let min_dim = gw.min(gh);
                let ncell_u = gw * gh;
                if !mv.avoid || occupied.len() >= ncell_u {
                    let mut fdraws = match_step::FastBitDraws::new(r, n_movers);
                    let mut cand_buf: Vec<i32> = Vec::with_capacity(128);
                    let mut fallback = false;
                    for &m in &ord {
                        let (gk, rw) = owner[m];
                        let here = cells[gk][rw];
                        if here == NA_INT {
                            continue;
                        }
                        let rk = if mv.has_range {
                            ranges[gk][rw]
                        } else {
                            mv.range as i32
                        };
                        if rk == NA_INT || rk < 1 {
                            continue;
                        }
                        if here < 1 || here as usize > ncell_u || 2 * (rk as usize) >= min_dim {
                            fallback = true;
                            break;
                        }
                        let rki = rk as isize;
                        let h_idx = here as usize - 1;
                        let hx = (h_idx % gw) as isize;
                        let hy = (h_idx / gw) as isize;
                        let gwi = gw as isize;
                        let ghi = gh as isize;
                        cand_buf.clear();
                        for dy in -rki..=rki {
                            let mut uy = hy + dy;
                            if uy < 0 {
                                if gty {
                                    uy += ghi;
                                } else {
                                    continue;
                                }
                            } else if uy >= ghi {
                                if gty {
                                    uy -= ghi;
                                } else {
                                    continue;
                                }
                            }
                            let row_base = uy as usize * gw;
                            let max_dx = if gdiag { rki } else { rki - dy.abs() };
                            for dx in -max_dx..=max_dx {
                                if dx == 0 && dy == 0 {
                                    continue;
                                }
                                let mut ux = hx + dx;
                                if ux < 0 {
                                    if gtx {
                                        ux += gwi;
                                    } else {
                                        continue;
                                    }
                                } else if ux >= gwi {
                                    if gtx {
                                        ux -= gwi;
                                    } else {
                                        continue;
                                    }
                                }
                                let ci = row_base + ux as usize;
                                if !mv.avoid || occupied[ci] == 0 {
                                    cand_buf.push(ci as i32 + 1);
                                }
                            }
                        }
                        if cand_buf.is_empty() {
                            continue;
                        }
                        let target = if cand_buf.len() == 1 {
                            cand_buf[0]
                        } else {
                            cand_buf[fdraws.index(cand_buf.len() as u32)]
                        };
                        if mv.avoid && target != here {
                            occupied[h_idx] -= 1;
                            occupied[target as usize - 1] += 1;
                        }
                        cells[gk][rw] = target;
                    }
                    if !fallback {
                        return Ok(Some(()));
                    }
                    for (p, orig) in orig_cells.iter().enumerate() {
                        cells[p].copy_from_slice(orig);
                    }
                    if mv.avoid {
                        if let Some(o) = build_occ(&cells) {
                            occupied = o;
                        } else {
                            return Ok(None);
                        }
                    }
                }
            }
        }
        for &m in &ord {
            let (gk, rw) = owner[m];
            let here = cells[gk][rw];
            if here == NA_INT {
                continue;
            }
            let rk = if mv.has_range {
                ranges[gk][rw]
            } else {
                mv.range as i32
            };
            let Some(all) = cand_cells(here, rk)? else {
                return Ok(None);
            };
            let mut cand: Vec<i32> = all.into_iter().filter(|&c| c != NA_INT).collect();
            if mv.avoid {
                cand.retain(|&c| c == here || !taken(&occupied, c));
            }
            if cand.is_empty() {
                continue;
            }
            let target = if cand.len() == 1 {
                cand[0]
            } else {
                cand[tidyabm_core::sample::RDraws::unif_index(r, cand.len() as f64) as usize]
            };
            if mv.avoid && target != here {
                if here < 1
                    || target < 1
                    || here as usize > occupied.len()
                    || target as usize > occupied.len()
                {
                    return Ok(None);
                }
                occupied[here as usize - 1] -= 1;
                occupied[target as usize - 1] += 1;
            }
            cells[gk][rw] = target;
        }
        Ok(Some(()))
    });
    if res?.is_none() {
        return decline("an adjacency of another kind");
    }
    // `.cell` of the movers, then `sync_cell_coords()` selectively over groups on
    // the lattice: whole cells in 1..ncell, `.x`/`.y` only rewritten when needed.
    let lx = match expr::vals_of(mv.x, false)? {
        Some(v @ (Vals::Int(_) | Vals::Dbl(_))) if v.len() >= mv.ncell.max(0) as usize => v,
        _ => return decline("coordinates of another kind"),
    };
    let ly = if mv.y == rapi_nil() {
        None
    } else {
        match expr::vals_of(mv.y, false)? {
            Some(v @ (Vals::Int(_) | Vals::Dbl(_))) if v.len() >= mv.ncell.max(0) as usize => {
                Some(v)
            }
            _ => return decline("coordinates of another kind"),
        }
    };
    struct GridCommit<'a> {
        k: usize,
        j: usize,
        write_cell: bool,
        cell: &'a [i32],
        xi: Option<usize>,
        need_x: bool,
        yi: Option<usize>,
        need_y: bool,
    }
    type SyncKey = (usize, usize, usize, usize, usize, i32);
    thread_local! {
        static VERIFIED_SYNC: std::cell::RefCell<[SyncKey; 4]> =
            const { std::cell::RefCell::new([(0, 0, 0, 0, 0, 0); 4]) };
        static VERIFIED_SYNC_NEXT: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }
    let mut gcommits: Vec<GridCommit<'_>> = Vec::with_capacity(len(groups));
    for k in 0..len(groups) {
        let g = elt(groups, k);
        let moved = ks.iter().position(|&q| q == k);
        let Some(j) = find_str(g, b".cell")? else {
            continue;
        };
        if rows(g).unwrap_or(0) == 0 {
            continue;
        }
        let xi = find_str(g, b".x")?;
        let yi = if ly.is_some() {
            find_str(g, b".y")?
        } else {
            None
        };
        let sync_key =
            |g: SEXP, j: usize, xi: Option<usize>, yi: Option<usize>| -> Option<SyncKey> {
                let cs = elt(g, j);
                let xs_s = xi.map_or(rapi_nil(), |idx| elt(g, idx));
                let ys_s = yi.map_or(rapi_nil(), |idx| elt(g, idx));
                (!private_contains(cs) && !private_contains(xs_s) && !private_contains(ys_s))
                    .then_some((
                        cs as usize,
                        xs_s as usize,
                        ys_s as usize,
                        mv.x as usize,
                        mv.y as usize,
                        mv.ncell,
                    ))
            };
        if moved.is_none() {
            if let Some(key) = sync_key(g, j, xi, yi) {
                if VERIFIED_SYNC.with(|c| c.borrow().contains(&key)) {
                    continue;
                }
            }
        }
        let cell: &[i32] = match moved {
            Some(p) => &cells[p],
            None => match store::numbers_of::<i32>(elt(g, j), INTSXP)? {
                Some(v) => v,
                None => return decline("a .cell that is not integer"),
            },
        };
        if !on_lattice(cell, mv.ncell) {
            return decline("a .cell that is not a cell (R's error)");
        }
        let cell_unchanged = match moved {
            Some(p) => cells[p] == orig_cells[p],
            None => true,
        };
        let need_x = !coords_match(xi.map(|idx| elt(g, idx)), &lx, cell)?;
        let need_y = match &ly {
            Some(lyv) => !coords_match(yi.map(|idx| elt(g, idx)), lyv, cell)?,
            None => false,
        };
        if cell_unchanged && !need_x && !need_y {
            if moved.is_none() {
                if let Some(key) = sync_key(g, j, xi, yi) {
                    VERIFIED_SYNC.with(|c| {
                        let slot = VERIFIED_SYNC_NEXT.with(|n| {
                            let i = n.get();
                            n.set((i + 1) & 3);
                            i
                        });
                        c.borrow_mut()[slot] = key;
                    });
                }
            }
            continue;
        }
        gcommits.push(GridCommit {
            k,
            j,
            write_cell: !cell_unchanged,
            cell,
            xi,
            need_x,
            yi,
            need_y,
        });
    }
    let mut cur: Option<H> = None;
    for gc in gcommits {
        let gs = cur.as_ref().map_or(groups, |h| h.get());
        let g = elt(gs, gc.k);
        if let Some(g_new) = commit_grid_group(
            g,
            gc.j,
            gc.write_cell,
            gc.cell,
            gc.xi,
            gc.need_x.then_some(&lx),
            gc.yi,
            if gc.need_y { ly.as_ref() } else { None },
        )? {
            let gs2 = replace_elt(gs, gc.k, g_new.get())?;
            private_insert_list(gs2.get());
            cur = Some(gs2);
        }
    }
    match cur {
        Some(gs) => {
            let s2 = replace_elt(st, gi, gs.get())?;
            private_insert_list(s2.get());
            Ok(Some(s2))
        }
        None => Ok(Some(keep(st)?)),
    }
}
