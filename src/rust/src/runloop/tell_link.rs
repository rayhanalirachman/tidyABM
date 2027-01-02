use super::*;

/// Per-group `.id` lookup without concatenating `.id` across groups.
struct GroupIdIndex {
    parts: Vec<(usize, IdIndex)>,
}

impl GroupIdIndex {
    fn new(group_ids: &[&[i32]], ends: &[usize]) -> Self {
        let mut parts: Vec<(usize, IdIndex)> = Vec::with_capacity(group_ids.len());
        for (k, ids) in group_ids.iter().enumerate() {
            let start = if k == 0 { 0 } else { ends[k - 1] };
            if ids.is_empty() {
                continue;
            }
            let index = IdIndex::new(ids);
            // (ids that go on where the last group's ended: one range over both)
            if let (Some((_, IdIndex::Shift { min, len })), IdIndex::Shift { min: next, .. }) =
                (parts.last_mut(), &index)
            {
                if i64::from(*min) + *len as i64 == i64::from(*next) {
                    *len += ids.len();
                    continue;
                }
            }
            parts.push((start, index));
        }
        Self { parts }
    }

    /// The row of every id, or `None` if one has none.
    fn rows_of(&self, ids: &[i32]) -> Option<Vec<usize>> {
        if let [(0, index)] = &self.parts[..] {
            let rows = index.rows_of(ids);
            return (!rows.contains(&NO_ROW)).then(|| rows.iter().map(|&r| r as usize).collect());
        }
        ids.iter().map(|&id| self.get(id)).collect()
    }

    #[inline]
    fn get(&self, id: i32) -> Option<usize> {
        for (start, idx) in &self.parts {
            if let Some(local) = idx.get(id) {
                return Some(start + local);
            }
        }
        None
    }
}

/// Repeat a length-1 `Vals` `m` times as an owned `Vals<'static>`.
fn scalar_repeat(v: &Vals<'_>, m: usize) -> Vals<'static> {
    use std::borrow::Cow;
    match v {
        Vals::Dbl(x) => Vals::Dbl(Cow::Owned(vec![x[0]; m])),
        Vals::Int(x) => Vals::Int(Cow::Owned(vec![x[0]; m])),
        Vals::Lgl(x) => Vals::Lgl(Cow::Owned(vec![x[0]; m])),
        Vals::Str(x) => Vals::Str(Cow::Owned(vec![x[0]; m])),
    }
}

/// Length-1 `NA` value matching the type of `v`.
fn na_scalar_like(v: &Vals<'_>, na_real: f64, na_str: usize) -> Vals<'static> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    match v {
        Vals::Dbl(_) => Vals::Dbl(Cow::Owned(vec![na_real])),
        Vals::Int(_) => Vals::Int(Cow::Owned(vec![NA_INT])),
        Vals::Lgl(_) => Vals::Lgl(Cow::Owned(vec![NA_INT])),
        Vals::Str(_) => Vals::Str(Cow::Owned(vec![na_str])),
    }
}

/// Length-1 `NA` value for an R atomic type tag `t`.
fn na_scalar_of_type(t: rapi::SexpType, na_real: f64, na_str: usize) -> Option<Vals<'static>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    Some(match t {
        rapi::LGLSXP => Vals::Lgl(Cow::Owned(vec![NA_INT])),
        INTSXP => Vals::Int(Cow::Owned(vec![NA_INT])),
        rapi::REALSXP => Vals::Dbl(Cow::Owned(vec![na_real])),
        STRSXP => Vals::Str(Cow::Owned(vec![na_str])),
        _ => return None,
    })
}

type GroupSizesInfo = (usize, SEXP, Vec<usize>, usize);

fn load_groups_sizes(st: SEXP) -> savvy::Result<Option<GroupSizesInfo>> {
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

fn load_gp_globals_scope<'a>(
    plan: &Plan,
    st: SEXP,
    gp: &GroupPlan,
) -> savvy::Result<Option<(Option<H>, Vec<Vals<'a>>)>> {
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
    Ok(Some((svals, more)))
}

type BareEdges<'a> = (usize, usize, &'a [i32], &'a [i32]);

fn read_bare_edges<'a>(edges: SEXP) -> savvy::Result<Option<BareEdges<'a>>> {
    let (Some(fi), Some(ti)) = (find_str(edges, b"from")?, find_str(edges, b"to")?) else {
        return decline("edges without from/to");
    };
    let (ec_f, ec_t) = (elt(edges, fi), elt(edges, ti));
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
    Ok(Some((fi, ti, ef, et)))
}

fn update_rel_edges(
    st: SEXP,
    ri: usize,
    rels: SEXP,
    rk: usize,
    rel: SEXP,
    ei: usize,
    new_edges: SEXP,
) -> savvy::Result<H> {
    let r2 = replace_elt(rel, ei, new_edges)?;
    let rels2 = replace_elt(rels, rk, r2.get())?;
    replace_elt(st, ri, rels2.get())
}

fn extract_int_recipients(
    tv: &Vals<'_>,
    speaks: Option<&[bool]>,
    n: usize,
) -> Option<(Vec<usize>, Vec<i32>)> {
    use tidyabm_core::sample::NA_INT;
    match tv {
        Vals::Int(tgt) if tgt.len() == 1 => {
            let id = tgt[0];
            if id == NA_INT {
                Some((Vec::new(), Vec::new()))
            } else {
                let s: Vec<usize> = match speaks {
                    Some(sp) => (0..n).filter(|&i| sp[i]).collect(),
                    None => (0..n).collect(),
                };
                let r = vec![id; s.len()];
                Some((s, r))
            }
        }
        Vals::Int(tgt) if tgt.len() == n => {
            // (no branch: every row is written, the next one over it if it says nothing)
            let (mut s, mut r) = (vec![0; n + 1], vec![0; n + 1]);
            let mut m = 0;
            let mut put = |i: usize, id: i32, on: bool| {
                (s[m], r[m]) = (i, id);
                m += usize::from(on & (id != NA_INT));
            };
            match speaks {
                Some(sp) => {
                    (tgt.iter().zip(sp).enumerate()).for_each(|(i, (&t, &on))| put(i, t, on))
                }
                None => tgt.iter().enumerate().for_each(|(i, &t)| put(i, t, true)),
            }
            s.truncate(m);
            r.truncate(m);
            Some((s, r))
        }
        _ => None,
    }
}

enum OrderOutcome {
    Keep,
    Empty,
    Decline(&'static str),
}

fn order_tell_senders(
    ov: &Vals<'_>,
    n: usize,
    senders: &mut Vec<usize>,
    recipient: &mut Vec<i32>,
    recipient_row: &mut Vec<usize>,
) -> OrderOutcome {
    use tidyabm_core::sample::NA_INT;
    if ov.len() == 1 {
        return match ov {
            Vals::Dbl(x) if x[0].is_nan() => OrderOutcome::Empty,
            Vals::Int(x) | Vals::Lgl(x) if x[0] == NA_INT => OrderOutcome::Empty,
            Vals::Str(_) => OrderOutcome::Decline("tell .order of strings (collation)"),
            _ => OrderOutcome::Keep,
        };
    }
    if ov.len() != n {
        return OrderOutcome::Decline("tell .order of unexpected length");
    }
    let key = tidyabm_core::expr::take(ov, senders);
    let m_len = senders.len();
    let mut kept: Vec<usize> = match &key {
        Vals::Dbl(x) => (0..m_len).filter(|&i| !x[i].is_nan()).collect(),
        Vals::Int(x) | Vals::Lgl(x) => (0..m_len).filter(|&i| x[i] != NA_INT).collect(),
        Vals::Str(_) => return OrderOutcome::Decline("tell .order of strings (collation)"),
    };
    if kept.is_empty() {
        return OrderOutcome::Empty;
    }
    match &key {
        Vals::Dbl(x) => {
            kept.sort_by(|&a, &b| x[a].partial_cmp(&x[b]).unwrap_or(std::cmp::Ordering::Equal))
        }
        Vals::Int(x) | Vals::Lgl(x) => kept.sort_by_key(|&i| x[i]),
        Vals::Str(_) => {}
    }
    *senders = kept.iter().map(|&i| senders[i]).collect();
    *recipient = kept.iter().map(|&i| recipient[i]).collect();
    *recipient_row = kept.iter().map(|&i| recipient_row[i]).collect();
    OrderOutcome::Keep
}

/// Outcome of the sparse-group fast path in [`exec_tell`].
enum SparseTell {
    /// Produced `(recipient, recipient_row, sent_msgs)` (all non-empty, owned).
    Ready(Vec<i32>, Vec<usize>, Vec<Vals<'static>>),
    /// Finished early (no senders, or genuine decline).
    Done(Option<H>),
    /// Not eligible (or sentinel check declined); run the full-population path.
    Fallback,
}

/// Fast path for multi-group `abm_tell(to = <id>)` where large groups (such as
/// lattice `patches`) are uniform across every row (all read columns absent, or
/// constant `.group`, and no `.cell` when reading `cell_*`): validates every
/// stage on a 1-row sentinel per uniform group and evaluates only the remaining
/// groups when uniform groups send nothing.
#[allow(clippy::too_many_arguments)]
fn try_tell_sparse_groups(
    st: SEXP,
    groups: SEXP,
    sizes: &[usize],
    ends: &[usize],
    n: usize,
    group_ids: &[&[i32]],
    gp: &GroupPlan,
    prog: &RxProgram,
    more: &[Vals<'_>],
    cur_match: Option<&NativeMatch>,
    has_when: bool,
    has_order: bool,
    na_real: f64,
    na_str: usize,
) -> savvy::Result<SparseTell> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;

    let ng = sizes.len();
    let mcols_ok = gp.mcols.iter().all(|&c| {
        let b = bytes(c);
        b.starts_with(b"cell_") || matches!(b, b".partner" | b".group_id" | b".role")
    });
    if ng <= 1 || !more.iter().all(|v| v.len() == 1) || !mcols_ok {
        return Ok(SparseTell::Fallback);
    }
    let total_rules = usize::from(has_when) + 1 + usize::from(has_order) + gp.targets.len();
    if (0..total_rules).any(|r| prog.draws_rule(r)) {
        return Ok(SparseTell::Fallback);
    }

    let has_cell_mcols = gp.mcols.iter().any(|&c| bytes(c).starts_with(b"cell_"));
    let has_match_mcols = gp.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_"));
    let mv_opt = if has_match_mcols {
        match read_match_view(st, cur_match)? {
            Some(None) => return Ok(SparseTell::Fallback),
            Some(Some(mv)) => Some(mv),
            None => None,
        }
    } else {
        None
    };

    // Static `when = .group == "<name>"` check: when `when` restricts senders to a single
    // group and every remaining rule (`to`, messages) is purely infallible selection/inputs
    // (cannot warn or error on excluded groups' rows), non-matching groups are provably silent
    // even if they share column names like `firm` (e.g. Gross 2022).
    let static_when_group: Option<usize> = if has_when && !has_order {
        use tidyabm_core::expr::{Bin, Konst, Node};
        let nc = gp.cols.len();
        let nm = more.len();
        let is_infallible_silent = |nd: &Node| -> bool {
            fn scalar_cond(mut n: &Node, nc: usize, nm: usize) -> bool {
                while let Node::Cse(_, _, inner) = n {
                    n = inner;
                }
                match n {
                    Node::Const(_) => true,
                    Node::Input(j) => *j >= nc && *j < nc + nm,
                    Node::Bin(_, a, b) => scalar_cond(a, nc, nm) && scalar_cond(b, nc, nm),
                    _ => false,
                }
            }
            fn ok(mut n: &Node, nc: usize, nm: usize) -> bool {
                while let Node::Cse(_, _, inner) = n {
                    n = inner;
                }
                match n {
                    Node::Const(_) | Node::Input(_) => true,
                    Node::If(c, t, Some(f)) => {
                        scalar_cond(c, nc, nm) && ok(t, nc, nm) && ok(f, nc, nm)
                    }
                    _ => false,
                }
            }
            ok(nd, nc, nm)
        };
        let mut w0 = &prog.rules()[0];
        while let Node::Cse(_, _, inner) = w0 {
            w0 = inner;
        }
        let target_str = match w0 {
            Node::Bin(Bin::Eq, a, b) => match (a.as_ref(), b.as_ref()) {
                (Node::Input(ci), Node::Const(Konst::Str(s)))
                | (Node::Const(Konst::Str(s)), Node::Input(ci))
                    if gp.cols.get(*ci).is_some_and(|&c| bytes(c) == b".group") =>
                {
                    Some(*s)
                }
                _ => None,
            },
            _ => None,
        };
        target_str.filter(|_| (1..total_rules).all(|r| is_infallible_silent(&prog.rules()[r])))
    } else {
        None
    };

    let mut is_uniform = vec![false; ng];
    let mut uniform_group_str: Vec<Option<usize>> = vec![None; ng];
    for k in 0..ng {
        let g = elt(groups, k);
        let gn = names_of(g)?;
        if let Some(want_s) = static_when_group {
            if let Some(j) = find_str(g, b".group")? {
                let col = elt(g, j);
                if st_all_bare(&[col])? && unsafe { rapi::TYPEOF(col) } == STRSXP && sizes[k] > 0 {
                    let ch = store::chars_of(col)?;
                    let first = ch[0];
                    if first as usize != want_s && ch.iter().all(|&s| s == first) {
                        uniform_group_str[k] = Some(first as usize);
                        is_uniform[k] = true;
                        continue;
                    }
                }
            }
        }
        if has_cell_mcols && find_str(g, b".cell")?.is_some() {
            continue;
        }
        if let Some(ref mv) = mv_opt {
            if group_ids[k].iter().any(|&id| mv.index.get(id).is_some()) {
                continue;
            }
        }
        let mut ok = true;
        for &c in &gp.cols {
            if let Some(j) = find(gn, c) {
                if bytes(c) != b".group" {
                    ok = false;
                    break;
                }
                let col = elt(g, j);
                // SAFETY: reading type tag of protected SEXP `col`.
                if !st_all_bare(&[col])? || unsafe { rapi::TYPEOF(col) } != STRSXP {
                    ok = false;
                    break;
                }
                if sizes[k] > 0 {
                    let ch = store::chars_of(col)?;
                    let first = ch[0];
                    if ch.iter().any(|&s| s != first) {
                        ok = false;
                        break;
                    }
                    uniform_group_str[k] = Some(first as usize);
                }
            }
        }
        is_uniform[k] = ok;
    }

    let active_groups: Vec<usize> = (0..ng)
        .filter(|&k| !is_uniform[k] && sizes[k] > 0)
        .collect();
    let uniform_groups: Vec<usize> = (0..ng).filter(|&k| is_uniform[k] && sizes[k] > 0).collect();
    let active_n: usize = active_groups.iter().map(|&k| sizes[k]).sum();
    if active_n == 0 || uniform_groups.is_empty() || (active_groups.len() > 1 && active_n * 4 >= n)
    {
        return Ok(SparseTell::Fallback);
    }

    let n_ins = gp.cols.len() + more.len() + gp.mcols.len();
    let mut active_ins: Vec<Vals<'_>> = Vec::with_capacity(n_ins);
    let mut sentinels: Vec<Vec<Vals<'_>>> = uniform_groups
        .iter()
        .map(|_| Vec::with_capacity(n_ins))
        .collect();

    for &c in &gp.cols {
        let mut all_present: Vec<SEXP> = Vec::with_capacity(ng);
        let mut active_parts: Vec<Option<SEXP>> = Vec::with_capacity(active_groups.len());
        for k in 0..ng {
            let g = elt(groups, k);
            let hit = find(names_of(g)?, c).map(|j| elt(g, j));
            if let Some(p) = hit {
                all_present.push(p);
            }
            if !is_uniform[k] && sizes[k] > 0 {
                active_parts.push(hit);
            }
        }
        if all_present.is_empty() || !st_all_bare(&all_present)? {
            return Ok(SparseTell::Fallback);
        }
        // SAFETY: reading type tags of protected column SEXPs.
        let t = unsafe { rapi::TYPEOF(all_present[0]) };
        // SAFETY: as above.
        if all_present.iter().any(|&p| unsafe { rapi::TYPEOF(p) } != t) {
            return Ok(SparseTell::Fallback);
        }
        let Some(na_s) = na_scalar_of_type(t, na_real, na_str) else {
            return Ok(SparseTell::Fallback);
        };
        let is_group_col = bytes(c) == b".group";
        for (si, &uk) in uniform_groups.iter().enumerate() {
            let sv = if is_group_col {
                match uniform_group_str[uk] {
                    Some(s) => Vals::Str(Cow::Owned(vec![s])),
                    None => na_s.clone(),
                }
            } else {
                na_s.clone()
            };
            sentinels[si].push(sv);
        }
        if active_groups.len() == 1 {
            let v = match active_parts[0] {
                Some(x) => match expr::vals_of(x, false)? {
                    Some(v) => v,
                    None => return Ok(SparseTell::Fallback),
                },
                None => scalar_repeat(&na_s, active_n),
            };
            active_ins.push(v);
        } else {
            let mut out: Option<Vals<'_>> = None;
            for (&ak, p) in active_groups.iter().zip(&active_parts) {
                let sz = sizes[ak];
                let v: Vals<'_> = match p {
                    Some(x) => match expr::vals_of(*x, false)? {
                        Some(v) => v,
                        None => return Ok(SparseTell::Fallback),
                    },
                    None => scalar_repeat(&na_s, sz),
                };
                out = Some(match (out, v) {
                    (None, v) => v,
                    (Some(Vals::Lgl(mut a)), Vals::Lgl(b)) => {
                        a.to_mut().extend_from_slice(&b);
                        Vals::Lgl(a)
                    }
                    (Some(Vals::Int(mut a)), Vals::Int(b)) => {
                        a.to_mut().extend_from_slice(&b);
                        Vals::Int(a)
                    }
                    (Some(Vals::Dbl(mut a)), Vals::Dbl(b)) => {
                        a.to_mut().extend_from_slice(&b);
                        Vals::Dbl(a)
                    }
                    (Some(Vals::Str(mut a)), Vals::Str(b)) => {
                        a.to_mut().extend_from_slice(&b);
                        Vals::Str(a)
                    }
                    _ => return Ok(SparseTell::Fallback),
                });
            }
            active_ins.push(out.ok_or_else(|| bad("empty active groups"))?);
        }
    }

    for v in more {
        active_ins.push(v.clone());
        for s_ins in &mut sentinels {
            s_ins.push(v.clone());
        }
    }

    if !gp.mcols.is_empty() {
        let active_cells: Option<Cow<'_, [i32]>> = if has_cell_mcols {
            let mut cell_present: Vec<SEXP> = Vec::with_capacity(active_groups.len());
            let mut cell_parts: Vec<Option<SEXP>> = Vec::with_capacity(active_groups.len());
            for &ak in &active_groups {
                let g = elt(groups, ak);
                let hit = find_str(g, b".cell")?.map(|j| elt(g, j));
                if let Some(p) = hit {
                    cell_present.push(p);
                }
                cell_parts.push(hit);
            }
            if cell_present.is_empty() || !st_all_bare(&cell_present)? {
                return Ok(SparseTell::Fallback);
            }
            // SAFETY: reading type tags of protected `.cell` columns.
            if cell_present
                .iter()
                .any(|&p| unsafe { rapi::TYPEOF(p) } != INTSXP)
            {
                return Ok(SparseTell::Fallback);
            }
            Some(if active_groups.len() == 1 {
                match cell_parts[0] {
                    Some(x) => match store::numbers_of::<i32>(x, INTSXP)? {
                        Some(sl) => Cow::Borrowed(sl),
                        None => return Ok(SparseTell::Fallback),
                    },
                    None => Cow::Owned(vec![NA_INT; active_n]),
                }
            } else {
                let mut v = Vec::with_capacity(active_n);
                for (&ak, p) in active_groups.iter().zip(&cell_parts) {
                    match p {
                        Some(x) => match store::numbers_of::<i32>(*x, INTSXP)? {
                            Some(sl) => v.extend_from_slice(sl),
                            None => return Ok(SparseTell::Fallback),
                        },
                        None => v.resize(v.len() + sizes[ak], NA_INT),
                    }
                }
                Cow::Owned(v)
            })
        } else {
            None
        };
        let active_ids: Option<Cow<'_, [i32]>> = if has_match_mcols {
            Some(if active_groups.len() == 1 {
                Cow::Borrowed(group_ids[active_groups[0]])
            } else {
                let mut all = Vec::with_capacity(active_n);
                for &ak in &active_groups {
                    all.extend_from_slice(group_ids[ak]);
                }
                Cow::Owned(all)
            })
        } else {
            None
        };
        for &mc in &gp.mcols {
            let b = bytes(mc);
            if b.starts_with(b"cell_") {
                let ccol = &b[5..];
                let ac = active_cells.as_ref().expect("active_cells");
                let Some(v) = cell_col_for_cells(st, groups, ac, ccol)? else {
                    return Ok(SparseTell::Fallback);
                };
                let na_s = na_scalar_like(&v, na_real, na_str);
                for s_ins in &mut sentinels {
                    s_ins.push(na_s.clone());
                }
                active_ins.push(v);
            } else {
                let aids = active_ids.as_ref().expect("active_ids");
                // Fast zero-copy borrow when active ids match `mv.id` 1-to-1 (e.g. Gross `hh`).
                let fast_mv_col: Option<Vals<'_>> = mv_opt.as_ref().and_then(|mv| {
                    if !same_ids(&mv.id, aids) {
                        return None;
                    }
                    match b {
                        b".partner" => Some(Vals::Int(Cow::Borrowed(mv.partner.get()))),
                        b".group_id" => Some(Vals::Int(Cow::Borrowed(mv.gid.get()))),
                        _ => None,
                    }
                });
                let v = match fast_mv_col {
                    Some(fv) => fv,
                    None => {
                        let Some(mut mv_cols) =
                            match_inputs_ids(st, groups, aids, &[b], mv_opt.as_ref())?
                        else {
                            return Ok(SparseTell::Fallback);
                        };
                        mv_cols.remove(0)
                    }
                };
                let na_s = na_scalar_like(&v, na_real, na_str);
                for s_ins in &mut sentinels {
                    s_ins.push(na_s.clone());
                }
                active_ins.push(v);
            }
        }
    }

    let eval_sentinels = |idx: usize| -> savvy::Result<Option<Vec<Vals>>> {
        let mut out = Vec::with_capacity(sentinels.len());
        for s_ins in &sentinels {
            match prog.compute_one(idx, s_ins, 1)? {
                Ok(v) if v.len() == 1 => out.push(v),
                _ => return Ok(None),
            }
        }
        Ok(Some(out))
    };

    let mut k = 0;
    let (s_speaks, a_speaks): (Vec<bool>, Option<Vec<bool>>) = if has_when {
        k = 1;
        let Some(ws) = eval_sentinels(0)? else {
            return Ok(SparseTell::Fallback);
        };
        let mut ss = Vec::with_capacity(ws.len());
        for v in &ws {
            match condition(v, 1) {
                Some(c) => ss.push(c[0]),
                None => return Ok(SparseTell::Fallback),
            }
        }
        let wa = match prog.compute_one(0, &active_ins, active_n)? {
            Ok(v) if v.len() == 1 || v.len() == active_n => v,
            _ => return Ok(SparseTell::Fallback),
        };
        let Some(as_) = condition(&wa, active_n) else {
            return Ok(SparseTell::Fallback);
        };
        if !ss.iter().any(|&b| b) && !as_.iter().any(|&b| b) {
            return Ok(SparseTell::Done(Some(keep(st)?)));
        }
        (ss, Some(as_))
    } else {
        (vec![true; sentinels.len()], None)
    };

    // Evaluate `to`
    let Some(ts) = eval_sentinels(k)? else {
        return Ok(SparseTell::Fallback);
    };
    for (v, &sp) in ts.iter().zip(&s_speaks) {
        let Vals::Int(ti) = v else {
            return Ok(SparseTell::Fallback);
        };
        if sp && ti[0] != NA_INT {
            // A uniform group actually sends; use the full path.
            return Ok(SparseTell::Fallback);
        }
    }
    let ta = match prog.compute_one(k, &active_ins, active_n)? {
        Ok(v) if v.len() == 1 || v.len() == active_n => v,
        _ => return Ok(SparseTell::Fallback),
    };
    k += 1;
    let Some((mut a_senders, mut recipient)) =
        extract_int_recipients(&ta, a_speaks.as_deref(), active_n)
    else {
        return Ok(SparseTell::Fallback);
    };
    if a_senders.is_empty() {
        return Ok(SparseTell::Done(Some(keep(st)?)));
    }
    let at_id = GroupIdIndex::new(group_ids, ends);
    let Some(mut recipient_row) = at_id.rows_of(&recipient) else {
        return Ok(SparseTell::Done(decline(
            "a recipient that does not exist (R's error)",
        )?));
    };

    if has_order {
        let Some(os) = eval_sentinels(k)? else {
            return Ok(SparseTell::Fallback);
        };
        let oa = match prog.compute_one(k, &active_ins, active_n)? {
            Ok(v) if v.len() == 1 || v.len() == active_n => v,
            _ => return Ok(SparseTell::Fallback),
        };
        if std::mem::discriminant(&os[0]) != std::mem::discriminant(&oa) {
            return Ok(SparseTell::Fallback);
        }
        k += 1;
        match order_tell_senders(
            &oa,
            active_n,
            &mut a_senders,
            &mut recipient,
            &mut recipient_row,
        ) {
            OrderOutcome::Keep => {}
            OrderOutcome::Empty => return Ok(SparseTell::Done(Some(keep(st)?))),
            OrderOutcome::Decline(why) => return Ok(SparseTell::Done(decline(why)?)),
        }
    }

    let mut sent_msgs: Vec<Vals<'static>> = Vec::with_capacity(gp.targets.len());
    for r_idx in k..k + gp.targets.len() {
        let Some(ms) = eval_sentinels(r_idx)? else {
            return Ok(SparseTell::Fallback);
        };
        let ma = match prog.compute_one(r_idx, &active_ins, active_n)? {
            Ok(v) if v.len() == 1 || v.len() == active_n => v,
            _ => return Ok(SparseTell::Fallback),
        };
        if std::mem::discriminant(&ms[0]) != std::mem::discriminant(&ma) {
            return Ok(SparseTell::Fallback);
        }
        let sent = if ma.len() == 1 {
            scalar_repeat(&ma, a_senders.len())
        } else {
            tidyabm_core::expr::take(&ma, &a_senders)
        };
        sent_msgs.push(sent);
    }
    Ok(SparseTell::Ready(recipient, recipient_row, sent_msgs))
}

/// Extract non-NA integer recipient ids from one element of a list-valued `to =`
/// column (optionally flattening nested lists for `lapply(col, unlist)`).
/// Returns `Ok(false)` to decline cleanly to R.
fn collect_list_ids(
    x: SEXP,
    recursive: bool,
    depth: u8,
    out: &mut Vec<i32>,
) -> savvy::Result<bool> {
    use tidyabm_core::sample::NA_INT;
    if depth > 8 {
        return Ok(false);
    }
    if x == rapi_nil() {
        return Ok(true);
    }
    // SAFETY: reading type tag of protected element `x`.
    match unsafe { rapi::TYPEOF(x) } {
        INTSXP => {
            if !bare_except_names(x)? {
                return Ok(false);
            }
            let Some(sl) = store::numbers_of::<i32>(x, INTSXP)? else {
                return Ok(false);
            };
            for &v in sl {
                if v != NA_INT {
                    out.push(v);
                }
            }
            Ok(true)
        }
        rapi::REALSXP => {
            if !bare_except_names(x)? {
                return Ok(false);
            }
            let Some(sl) = store::numbers_of::<f64>(x, rapi::REALSXP)? else {
                return Ok(false);
            };
            for &v in sl {
                if v.is_nan() {
                    continue;
                }
                if !v.is_finite()
                    || v.trunc() != v
                    || !(-2_147_483_647.0..=2_147_483_647.0).contains(&v)
                {
                    return Ok(false);
                }
                out.push(v as i32);
            }
            Ok(true)
        }
        rapi::LGLSXP => {
            if !bare_except_names(x)? {
                return Ok(false);
            }
            let Some(Vals::Lgl(sl)) = expr::vals_of(x, false)? else {
                return Ok(false);
            };
            for &v in sl.iter() {
                if v != NA_INT {
                    out.push(v);
                }
            }
            Ok(true)
        }
        VECSXP if recursive => {
            for q in 0..len(x) {
                if !collect_list_ids(elt(x, q), true, depth + 1, out)? {
                    return Ok(false);
                }
            }
            Ok(true)
        }
        _ => Ok(false),
    }
}

/// `abm_tell(to = <id>)` natively ([run_tell()]): `when`, `to` and the messages
/// over the groups stacked; each sender's message to its recipient, several to
/// one resolved (`last`, `first`, `sum`, `mean`; `error` is R's), written into
/// the recipients' existing columns in vctrs' common type (`replace_at()`).
pub(super) fn exec_tell(
    plan: &Plan,
    st: SEXP,
    cur_match: Option<&NativeMatch>,
) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let tp = plan.tell.as_ref().ok_or_else(|| bad("no tell"))?;
    let (has_when, resolve, to_nb, has_order, efield) =
        (tp.when, tp.resolve, tp.to_nb, tp.has_order, tp.efield);
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let edges_nb: Option<(&[i32], &[i32])> = if to_nb {
        let ef_bytes = if efield == rapi_nil() {
            b"edges".as_slice()
        } else {
            bytes(efield)
        };
        let Some(e) = find_str(st, ef_bytes)?.map(|i| elt(st, i)) else {
            return decline("no network (R's error)");
        };
        if e == rapi_nil() {
            return decline("no network (R's error)");
        }
        let Some((_, _, ef, et)) = read_bare_edges(e)? else {
            return Ok(None);
        };
        Some((ef, et))
    } else {
        None
    };
    let Some((gi, groups, sizes, n)) = load_groups_sizes(st)? else {
        return Ok(None);
    };
    let ng = sizes.len();
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let ends: Vec<usize> = sizes
        .iter()
        .scan(0, |a, &x| {
            *a += x;
            Some(*a)
        })
        .collect();
    let mut group_ids: Vec<&[i32]> = Vec::with_capacity(ng);
    for (k, &sz) in sizes.iter().enumerate() {
        let g = elt(groups, k);
        let Some(id_j) = find_str(g, b".id")? else {
            return decline("ids that are not integers");
        };
        let id_col = elt(g, id_j);
        if !st_all_bare(&[id_col])? {
            return decline("ids that are not integers");
        }
        let Some(sl) = store::numbers_of::<i32>(id_col, INTSXP)? else {
            return decline("ids that are not integers");
        };
        if sl.len() != sz {
            return decline("ids that are not integers");
        }
        group_ids.push(sl);
    }
    let Some((svals, more)) = load_gp_globals_scope(plan, st, gp)? else {
        return Ok(None);
    };
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };

    let (recipient, recipient_row, sent_msgs): (Vec<i32>, Vec<usize>, Vec<Vals<'static>>) =
        match if !to_nb && tp.to_list_col.is_none() {
            try_tell_sparse_groups(
                st, groups, &sizes, &ends, n, &group_ids, gp, prog, &more, cur_match, has_when,
                has_order, na_real, na_str,
            )?
        } else {
            SparseTell::Fallback
        } {
            SparseTell::Ready(r, rr, sm) => (r, rr, sm),
            SparseTell::Done(res) => return Ok(res),
            SparseTell::Fallback => {
                let mut ins: Vec<Vals> =
                    Vec::with_capacity(gp.cols.len() + more.len() + gp.mcols.len());
                for &c in &gp.cols {
                    match stacked_pad(groups, c, &sizes)? {
                        Some(v) => ins.push(v),
                        None => return decline("a column of another kind"),
                    }
                }
                ins.extend(more);
                if !gp.mcols.is_empty() {
                    let mv_opt = if gp.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_")) {
                        match read_match_view(st, cur_match)? {
                            Some(Some(mv)) => Some(mv),
                            _ => None,
                        }
                    } else {
                        None
                    };
                    let ids_cow: Cow<'_, [i32]> = if ng == 1 {
                        Cow::Borrowed(group_ids[0])
                    } else {
                        let mut all = Vec::with_capacity(n);
                        for sl in &group_ids {
                            all.extend_from_slice(sl);
                        }
                        Cow::Owned(all)
                    };
                    let mnames: Vec<&[u8]> = gp.mcols.iter().map(|&c| bytes(c)).collect();
                    match match_inputs_ids(st, groups, &ids_cow, &mnames, mv_opt.as_ref())? {
                        Some(v) => ins.extend(v),
                        None => return decline("match columns that cannot be built natively"),
                    }
                }
                let eval_one = |idx: usize| -> savvy::Result<Option<Vals>> {
                    match prog.compute_one(idx, &ins, n)? {
                        Ok(v) => Ok(Some(v)),
                        Err(d) => {
                            expr::note_decline(&d);
                            Ok(None)
                        }
                    }
                };
                let mut k = 0;
                let speaks: Option<Vec<bool>> = if has_when {
                    k = 1;
                    let Some(w) = eval_one(0)? else {
                        return Ok(None);
                    };
                    let Some(c) = condition(&w, n) else {
                        return decline("a when that is not logical");
                    };
                    if !c.iter().any(|&b| b) {
                        return Ok(Some(keep(st)?));
                    }
                    Some(c)
                } else {
                    None
                };
                let at_id = GroupIdIndex::new(&group_ids, &ends);
                let (mut senders, mut recipient, mut recipient_row): (
                    Vec<usize>,
                    Vec<i32>,
                    Vec<usize>,
                ) = if let Some((ef, et)) = edges_nb {
                    let mut s = Vec::new();
                    let mut r = Vec::new();
                    let mut rr = Vec::new();
                    // exact neighbour_table(state$edges) order: (from, to) then (to, from)
                    for (&f_id, &t_id) in ef.iter().zip(et.iter()).chain(et.iter().zip(ef.iter())) {
                        if let Some(sr) = at_id.get(f_id) {
                            let ok = match &speaks {
                                Some(sp) => sp[sr],
                                None => true,
                            };
                            if ok {
                                let Some(rrow) = at_id.get(t_id) else {
                                    return decline("a recipient that does not exist (R's error)");
                                };
                                s.push(sr);
                                r.push(t_id);
                                rr.push(rrow);
                            }
                        }
                    }
                    (s, r, rr)
                } else if let Some(list_col_nm) = tp.to_list_col {
                    // List-valued `to = <col>` or `to = lapply(<col>, unlist)`
                    let mut group_list_cols: Vec<Option<SEXP>> = Vec::with_capacity(ng);
                    for (gk, &sz) in sizes.iter().enumerate() {
                        let g = elt(groups, gk);
                        if let Some(j) = find(names_of(g)?, list_col_nm) {
                            let col = elt(g, j);
                            // SAFETY: reading type tag of protected list column `col`.
                            if unsafe { rapi::TYPEOF(col) } != VECSXP || len(col) != sz {
                                return decline("list-valued `to` column has unexpected shape");
                            }
                            group_list_cols.push(Some(col));
                        } else {
                            group_list_cols.push(None);
                        }
                    }
                    let mut s = Vec::new();
                    let mut r = Vec::new();
                    let mut rr = Vec::new();
                    let mut tmp_ids = Vec::new();
                    let mut start = 0usize;
                    for (gk, &sz) in sizes.iter().enumerate() {
                        let col_opt = group_list_cols[gk];
                        if let Some(col) = col_opt {
                            for local in 0..sz {
                                let sr = start + local;
                                if let Some(sp) = &speaks {
                                    if !sp[sr] {
                                        continue;
                                    }
                                }
                                tmp_ids.clear();
                                if !collect_list_ids(
                                    elt(col, local),
                                    tp.to_unlist,
                                    0,
                                    &mut tmp_ids,
                                )? {
                                    return decline("list-valued `to` element not integer ids");
                                }
                                for &id in &tmp_ids {
                                    match at_id.get(id) {
                                        Some(row) => {
                                            s.push(sr);
                                            r.push(id);
                                            rr.push(row);
                                        }
                                        None => {
                                            return decline(
                                                "a recipient that does not exist (R's error)",
                                            );
                                        }
                                    }
                                }
                            }
                        }
                        start += sz;
                    }
                    (s, r, rr)
                } else {
                    let Some(tv) = eval_one(k)? else {
                        return Ok(None);
                    };
                    k += 1;
                    // ids held as doubles; a fraction is left to R, which truncates it
                    let whole = |x: f64| f64::from(x as i32) == x || x.is_nan();
                    let tv = match tv {
                        Vals::Dbl(v) if v.iter().all(|&x| whole(x)) => Vals::Int(
                            v.iter()
                                .map(|&x| if x.is_nan() { NA_INT } else { x as i32 })
                                .collect(),
                        ),
                        tv => tv,
                    };
                    let Some((s, r)) = extract_int_recipients(&tv, speaks.as_deref(), n) else {
                        return decline("recipients that are not integer ids");
                    };
                    let Some(rr) = at_id.rows_of(&r) else {
                        return decline("a recipient that does not exist (R's error)");
                    };
                    (s, r, rr)
                };
                if senders.is_empty() {
                    return Ok(Some(keep(st)?));
                }
                if has_order {
                    let Some(ov) = eval_one(k)? else {
                        return Ok(None);
                    };
                    k += 1;
                    match order_tell_senders(
                        &ov,
                        n,
                        &mut senders,
                        &mut recipient,
                        &mut recipient_row,
                    ) {
                        OrderOutcome::Keep => {}
                        OrderOutcome::Empty => return Ok(Some(keep(st)?)),
                        OrderOutcome::Decline(why) => return decline(why),
                    }
                }
                let mut sent_msgs: Vec<Vals<'static>> = Vec::with_capacity(gp.targets.len());
                for r_idx in k..k + gp.targets.len() {
                    let Some(v) = eval_one(r_idx)? else {
                        return Ok(None);
                    };
                    let sent = if v.len() == 1 {
                        scalar_repeat(&v, senders.len())
                    } else if v.len() == n {
                        tidyabm_core::expr::take(&v, &senders)
                    } else {
                        return decline("message of unexpected length");
                    };
                    sent_msgs.push(sent);
                }
                (recipient, recipient_row, sent_msgs)
            }
        };

    // Recipients in order of first mention, grouped into a single flat CSR (`offs` + `flat`)
    // instead of allocating `Vec<Vec<usize>>` + per-recipient `part` vectors.
    if recipient.iter().any(|&r| r < 0) {
        return decline("a negative recipient");
    }
    let m_len = recipient.len();
    let (dup, first, slot_of_msg, counts): (bool, Vec<usize>, Vec<u32>, Vec<u32>) = if m_len == 1 {
        if resolve == 5 {
            (false, vec![0], vec![0], vec![1])
        } else {
            (false, Vec::new(), Vec::new(), Vec::new())
        }
    } else if m_len <= 16 {
        let mut first: Vec<usize> = Vec::with_capacity(m_len);
        let mut slot_of_msg: Vec<u32> = Vec::with_capacity(m_len);
        let mut counts: Vec<u32> = Vec::with_capacity(m_len);
        for (q, &r) in recipient.iter().enumerate() {
            if let Some(pos) = first.iter().position(|&fq| recipient[fq] == r) {
                slot_of_msg.push(pos as u32);
                counts[pos] += 1;
            } else {
                slot_of_msg.push(first.len() as u32);
                first.push(q);
                counts.push(1);
            }
        }
        (first.len() < m_len, first, slot_of_msg, counts)
    } else {
        let rmax = recipient.iter().copied().max().unwrap_or(0) as usize;
        let mut slot = vec![u32::MAX; rmax + 1];
        let mut first: Vec<usize> = Vec::new();
        let mut counts: Vec<u32> = Vec::new();
        let mut slot_of_msg: Vec<u32> = Vec::with_capacity(m_len);
        for (q, &r) in recipient.iter().enumerate() {
            let s = &mut slot[r as usize];
            if *s == u32::MAX {
                *s = first.len() as u32;
                first.push(q);
                counts.push(1);
            } else {
                counts[*s as usize] += 1;
            }
            slot_of_msg.push(*s);
        }
        (first.len() < m_len, first, slot_of_msg, counts)
    };
    if dup && resolve == 4 {
        return decline("several messages to one agent (R's error)");
    }
    if dup && tp.ask.get() {
        // different messages to one agent: R runs this one and warns
        let differ = sent_msgs.iter().any(|sent| {
            slot_of_msg.iter().enumerate().any(|(q, &s)| {
                let p = first[s as usize];
                match sent {
                    Vals::Lgl(v) | Vals::Int(v) => v[q] != v[p],
                    Vals::Dbl(v) => v[q] != v[p] && !(v[q].is_nan() && v[p].is_nan()),
                    Vals::Str(v) => v[q] != v[p],
                }
            })
        });
        if differ {
            tp.ask.set(false);
            return decline("different messages to one agent (R warns)");
        }
    }
    let n_uniq = first.len();
    let need_csr = (dup && matches!(resolve, 2 | 3 | 6 | 7 | 8)) || resolve == 5;
    let (offs, flat_members): (Vec<usize>, Vec<usize>) = if need_csr {
        #[cfg(target_arch = "aarch64")]
        let skip_csr =
            matches!(resolve, 2 | 8) && sent_msgs.iter().all(|s| matches!(s, Vals::Dbl(_)));
        #[cfg(not(target_arch = "aarch64"))]
        let skip_csr = false;
        if skip_csr {
            (Vec::new(), Vec::new())
        } else {
            let mut offs = Vec::with_capacity(n_uniq + 1);
            offs.push(0usize);
            for &c in &counts {
                offs.push(offs.last().unwrap() + c as usize);
            }
            let mut cur = offs[..n_uniq].to_vec();
            let mut flat = vec![0usize; m_len];
            for (q, &s) in slot_of_msg.iter().enumerate() {
                let p = &mut cur[s as usize];
                flat[*p] = q;
                *p += 1;
            }
            (offs, flat)
        }
    } else {
        (Vec::new(), Vec::new())
    };
    let at: Vec<usize> = if dup || resolve == 5 {
        first.iter().map(|&q| recipient_row[q]).collect()
    } else {
        recipient_row
    };
    let mut msgs: Vec<Vals<'static>> = Vec::with_capacity(gp.targets.len());
    for sent in sent_msgs {
        let msg = if !dup || resolve == 5 {
            sent
        } else {
            match resolve {
                1 => tidyabm_core::expr::take(&sent, &first),
                0 => {
                    let mut last = vec![0usize; n_uniq];
                    for (q, &s) in slot_of_msg.iter().enumerate() {
                        last[s as usize] = q;
                    }
                    tidyabm_core::expr::take(&sent, &last)
                }
                2 | 3 | 8 => {
                    // R's `resolve_messages()` uses `vapply(..., numeric(1))` when `dup`,
                    // so `sum`, `add` and `mean` all return double (`REALSXP`).
                    let is_sum = resolve == 2 || resolve == 8;
                    let out: Vec<f64> = match &sent {
                        Vals::Dbl(x) => {
                            #[cfg(target_arch = "aarch64")]
                            if is_sum {
                                let mut acc = vec![0.0f64; n_uniq];
                                for (q, &s) in slot_of_msg.iter().enumerate() {
                                    acc[s as usize] += x[q];
                                }
                                acc
                            } else {
                                let mut part = Vec::new();
                                (0..n_uniq)
                                    .map(|u| {
                                        part.clear();
                                        part.extend(
                                            flat_members[offs[u]..offs[u + 1]]
                                                .iter()
                                                .map(|&q| x[q]),
                                        );
                                        reduce::mean(&part)
                                    })
                                    .collect()
                            }
                            #[cfg(not(target_arch = "aarch64"))]
                            {
                                let mut part = Vec::new();
                                (0..n_uniq)
                                    .map(|u| {
                                        part.clear();
                                        part.extend(
                                            flat_members[offs[u]..offs[u + 1]]
                                                .iter()
                                                .map(|&q| x[q]),
                                        );
                                        if is_sum {
                                            reduce::sum(&part, false)
                                        } else {
                                            reduce::mean(&part)
                                        }
                                    })
                                    .collect()
                            }
                        }
                        Vals::Int(x) | Vals::Lgl(x) => {
                            let mut o = Vec::with_capacity(n_uniq);
                            let mut part = Vec::new();
                            for u in 0..n_uniq {
                                part.clear();
                                part.extend(
                                    flat_members[offs[u]..offs[u + 1]].iter().map(|&q| x[q]),
                                );
                                o.push(if is_sum {
                                    match tidyabm_core::reduce::sum_int(&part, false) {
                                        Some(NA_INT) => na_real,
                                        Some(s) => f64::from(s),
                                        None => {
                                            return decline(
                                                "an integer sum that overflows (R warns)",
                                            )
                                        }
                                    }
                                } else if part.contains(&NA_INT) {
                                    na_real
                                } else {
                                    reduce::mean_int(&part)
                                });
                            }
                            o
                        }
                        Vals::Str(_) => return decline("sum()/mean() of strings"),
                    };
                    Vals::Dbl(Cow::Owned(out))
                }
                6 | 7 => {
                    let want_max = resolve == 7;
                    let na_low = na_real.to_bits() & 0xFFFF_FFFF;
                    let out: Vec<f64> = match &sent {
                        Vals::Dbl(x) => {
                            let mut o = Vec::with_capacity(n_uniq);
                            let mut part = Vec::new();
                            for u in 0..n_uniq {
                                part.clear();
                                part.extend(
                                    flat_members[offs[u]..offs[u + 1]].iter().map(|&q| x[q]),
                                );
                                let Some(v) = tidyabm_core::reduce::extreme_f64(
                                    &part,
                                    want_max,
                                    false,
                                    |v| v.is_nan() && (v.to_bits() & 0xFFFF_FFFF) == na_low,
                                ) else {
                                    return decline("min()/max() of empty messages");
                                };
                                o.push(v);
                            }
                            o
                        }
                        Vals::Int(x) | Vals::Lgl(x) => {
                            let mut o = Vec::with_capacity(n_uniq);
                            let mut part = Vec::new();
                            for u in 0..n_uniq {
                                part.clear();
                                part.extend(
                                    flat_members[offs[u]..offs[u + 1]].iter().map(|&q| x[q]),
                                );
                                let Some(v) =
                                    tidyabm_core::reduce::extreme_int(&part, want_max, false)
                                else {
                                    return decline("min()/max() of empty messages");
                                };
                                o.push(if v == NA_INT { na_real } else { f64::from(v) });
                            }
                            o
                        }
                        Vals::Str(_) => return decline("min()/max() of strings"),
                    };
                    Vals::Dbl(Cow::Owned(out))
                }
                _ => return Err(bad("tell resolve")),
            }
        };
        msgs.push(msg);
    }

    // Partition `at` by recipient group once: `(msg_idx, local_row)` pairs.
    let mut per_group: Vec<Vec<(usize, usize)>> = (0..ng).map(|_| Vec::new()).collect();
    for (q, &row) in at.iter().enumerate() {
        let j = ends
            .iter()
            .position(|&e| row < e)
            .ok_or_else(|| bad("recipient row"))?;
        let start = if j == 0 { 0 } else { ends[j - 1] };
        per_group[j].push((q, row - start));
    }
    let touched_groups: Vec<usize> = (0..ng).filter(|&j| !per_group[j].is_empty()).collect();
    if touched_groups.is_empty() {
        return Ok(Some(keep(st)?));
    }

    let has_dup_target = (0..gp.targets.len()).any(|a| {
        let ta = gp.targets[a];
        ((a + 1)..gp.targets.len()).any(|b| {
            let tb = gp.targets[b];
            ta == tb || (bytes(ta).is_ascii() && same_bytes(tb, bytes(ta)))
        })
    });

    if has_dup_target {
        // Sequential allocating path when two rules target the same column so
        // later rules observe earlier writes without mutating in place before
        // all validations pass.
        let mut cur: Option<H> = None;
        for (r, msg) in msgs.iter().enumerate() {
            let t = gp.targets[r];
            for &j in &touched_groups {
                let pairs = &per_group[j];
                let gs = cur.as_ref().map_or(groups, |h| h.get());
                let g = elt(gs, j);
                let Some(cj) = find(names_of(g)?, t) else {
                    return decline("a recipient group without the column (R's error)");
                };
                let col = elt(g, cj);
                let sz = sizes[j];
                if resolve == 5 {
                    let Some(nc) = build_collect_col(col, sz, msg, &offs, &flat_members, pairs)?
                    else {
                        return Ok(None);
                    };
                    let g2 = set_named(g, t, nc.inner())?;
                    cur = Some(replace_elt(gs, j, g2.get())?);
                    continue;
                }
                if !st_all_bare(&[col])? {
                    return decline("a target column with attributes");
                }
                let Some(old) = expr::vals_of(col, false)? else {
                    return decline("a target column of another type");
                };
                let Some(new) = build_tell_col(old, msg, pairs, sz, resolve == 8, na_real)? else {
                    return Ok(None);
                };
                let mut hold = List::new(1)?;
                hold.set_value(0, expr::to_r(&new, sz)?)?;
                let g2 = set_named(g, t, elt(hold.inner(), 0))?;
                cur = Some(replace_elt(gs, j, g2.get())?);
            }
        }
        return match cur {
            Some(gs) => Ok(Some(replace_elt(st, gi, gs.get())?)),
            None => Ok(Some(keep(st)?)),
        };
    }

    // Two-phase transactional commit for distinct targets: validate and prepare
    // every write before mutating any private column in place.
    enum TellWrite {
        Direct {
            j: usize,
            col: SEXP,
            r: usize,
        },
        DirectAddInt {
            j: usize,
            col: SEXP,
            vals: Vec<i32>,
        },
        DirectAddDbl {
            j: usize,
            col: SEXP,
            r: usize,
        },
        Alloc {
            j: usize,
            target: SEXP,
            out_idx: usize,
            is_atomic: bool,
        },
    }

    let max_writes = msgs.len() * touched_groups.len();
    let mut writes: Vec<TellWrite> = Vec::with_capacity(max_writes);
    let mut out_list: Option<List> = None;
    let mut out_len = 0usize;

    for (r, msg) in msgs.iter().enumerate() {
        let t = gp.targets[r];
        for &j in &touched_groups {
            let pairs = &per_group[j];
            let g = elt(groups, j);
            let Some(cj) = find(names_of(g)?, t) else {
                return decline("a recipient group without the column (R's error)");
            };
            let col = elt(g, cj);
            let sz = sizes[j];
            if resolve == 5 {
                let Some(nc) = build_collect_col(col, sz, msg, &offs, &flat_members, pairs)? else {
                    return Ok(None);
                };
                let list = match out_list.as_mut() {
                    Some(l) => l,
                    None => out_list.insert(List::new(max_writes)?),
                };
                list.set_value(out_len, Sexp(nc.inner()))?;
                writes.push(TellWrite::Alloc {
                    j,
                    target: t,
                    out_idx: out_len,
                    is_atomic: false,
                });
                out_len += 1;
                continue;
            }
            if !st_all_bare(&[col])? {
                return decline("a target column with attributes");
            }
            // SAFETY: reading type tag of protected column SEXP `col`.
            let tp = unsafe { rapi::TYPEOF(col) };
            let sparse_ok = can_write_sparse(col, sz)?;
            if resolve == 8 {
                if sparse_ok {
                    if tp == rapi::REALSXP
                        && matches!(msg, Vals::Dbl(_) | Vals::Int(_) | Vals::Lgl(_))
                    {
                        writes.push(TellWrite::DirectAddDbl { j, col, r });
                        continue;
                    }
                    if tp == INTSXP && matches!(msg, Vals::Int(_) | Vals::Lgl(_)) {
                        let Some(old_i) = store::numbers_of::<i32>(col, INTSXP)? else {
                            return decline("a target column of another type");
                        };
                        let (Vals::Int(m) | Vals::Lgl(m)) = msg else {
                            unreachable!("matched Int|Lgl");
                        };
                        let mut added = Vec::with_capacity(pairs.len());
                        for &(q, row) in pairs {
                            let ov = old_i[row];
                            let mv = m[q];
                            if ov == NA_INT || mv == NA_INT {
                                added.push(NA_INT);
                            } else {
                                let Some(s) = ov.checked_add(mv) else {
                                    return decline("integer overflow in add (R warns)");
                                };
                                added.push(s);
                            }
                        }
                        writes.push(TellWrite::DirectAddInt {
                            j,
                            col,
                            vals: added,
                        });
                        continue;
                    }
                }
            } else if sparse_ok {
                let direct_compat = match tp {
                    rapi::REALSXP => matches!(msg, Vals::Dbl(_) | Vals::Int(_) | Vals::Lgl(_)),
                    INTSXP => matches!(msg, Vals::Int(_) | Vals::Lgl(_)),
                    rapi::LGLSXP => matches!(msg, Vals::Lgl(_)),
                    STRSXP => matches!(msg, Vals::Str(_)),
                    _ => false,
                };
                if direct_compat {
                    writes.push(TellWrite::Direct { j, col, r });
                    continue;
                }
            }
            let Some(old) = expr::vals_of(col, false)? else {
                return decline("a target column of another type");
            };
            let Some(new) = build_tell_col(old, msg, pairs, sz, resolve == 8, na_real)? else {
                return Ok(None);
            };
            let list = match out_list.as_mut() {
                Some(l) => l,
                None => out_list.insert(List::new(max_writes)?),
            };
            list.set_value(out_len, expr::to_r(&new, sz)?)?;
            writes.push(TellWrite::Alloc {
                j,
                target: t,
                out_idx: out_len,
                is_atomic: true,
            });
            out_len += 1;
        }
    }

    // Commit: all validations and evaluations succeeded; safe to mutate private
    // columns in place. `msgs` is owned (`Vals<'static>`) and `svals` stays alive
    // until return so every `CHARSXP` in `msgs` remains protected.
    drop(group_ids);
    let mut cur: Option<H> = None;
    for w in &writes {
        match w {
            TellWrite::Direct { j, col, r } => {
                let pairs = &per_group[*j];
                let msg = &msgs[*r];
                // SAFETY: reading type tag of protected column SEXP `*col`.
                let tp = unsafe { rapi::TYPEOF(*col) };
                match (tp, msg) {
                    (rapi::REALSXP, Vals::Dbl(m)) => {
                        // SAFETY: `*col` is private bare `REALSXP` of length `sizes[*j]`,
                        // main thread; every `row` in `pairs` is `< sizes[*j]`.
                        unsafe {
                            let dst = rapi::DATAPTR_OR_NULL(*col) as *mut f64;
                            if dst.is_null() {
                                return Err(bad("null dataptr on private real col"));
                            }
                            for &(q, row) in pairs {
                                *dst.add(row) = m[q];
                            }
                        }
                    }
                    (rapi::REALSXP, Vals::Int(m) | Vals::Lgl(m)) => {
                        // SAFETY: `*col` is private bare `REALSXP` of length `sizes[*j]`,
                        // main thread; every `row` in `pairs` is `< sizes[*j]`.
                        unsafe {
                            let dst = rapi::DATAPTR_OR_NULL(*col) as *mut f64;
                            if dst.is_null() {
                                return Err(bad("null dataptr on private real col"));
                            }
                            for &(q, row) in pairs {
                                let x = m[q];
                                *dst.add(row) = if x == NA_INT { na_real } else { f64::from(x) };
                            }
                        }
                    }
                    (INTSXP | rapi::LGLSXP, Vals::Int(m) | Vals::Lgl(m)) => {
                        // SAFETY: `*col` is private bare `INTSXP`/`LGLSXP` of length
                        // `sizes[*j]`, main thread; every `row` in `pairs` is `< sizes[*j]`.
                        unsafe {
                            let dst = rapi::DATAPTR_OR_NULL(*col) as *mut i32;
                            if dst.is_null() {
                                return Err(bad("null dataptr on private int/lgl col"));
                            }
                            for &(q, row) in pairs {
                                *dst.add(row) = m[q];
                            }
                        }
                    }
                    (STRSXP, Vals::Str(m)) => {
                        let cur_p = store::chars_of(*col)?.as_ptr();
                        for &(q, row) in pairs {
                            let v = m[q];
                            // SAFETY: `*col` is private bare `STRSXP` of length `sizes[*j]`
                            // and `row < sizes[*j]`; `v` is a live `CHARSXP` from `st`,
                            // `svals` or `prog`; neither read nor `SET_STRING_ELT` allocates.
                            unsafe {
                                if *cur_p.add(row) as usize != v {
                                    rapi::SET_STRING_ELT(*col, row as isize, v as SEXP);
                                }
                            }
                        }
                    }
                    _ => return Err(bad("tell direct write type mismatch")),
                }
            }
            TellWrite::DirectAddInt { j, col, vals } => {
                let pairs = &per_group[*j];
                // SAFETY: `*col` is private bare `INTSXP` of length `sizes[*j]`, main thread;
                // every `row` in `pairs` is `< sizes[*j]` and `vals.len() == pairs.len()`.
                unsafe {
                    let dst = rapi::DATAPTR_OR_NULL(*col) as *mut i32;
                    if dst.is_null() {
                        return Err(bad("null dataptr on private int col"));
                    }
                    for (&(_, row), &v) in pairs.iter().zip(vals.iter()) {
                        *dst.add(row) = v;
                    }
                }
            }
            TellWrite::DirectAddDbl { j, col, r } => {
                let pairs = &per_group[*j];
                // SAFETY: `*col` is private bare `REALSXP` of length `sizes[*j]`, main thread;
                // every `row` in `pairs` is `< sizes[*j]`.
                unsafe {
                    let dst = rapi::DATAPTR_OR_NULL(*col) as *mut f64;
                    if dst.is_null() {
                        return Err(bad("null dataptr on private real col"));
                    }
                    match &msgs[*r] {
                        Vals::Dbl(m) => {
                            for &(q, row) in pairs {
                                *dst.add(row) += m[q];
                            }
                        }
                        Vals::Int(m) | Vals::Lgl(m) => {
                            for &(q, row) in pairs {
                                let x = m[q];
                                *dst.add(row) = if x == NA_INT {
                                    na_real
                                } else {
                                    *dst.add(row) + f64::from(x)
                                };
                            }
                        }
                        Vals::Str(_) => return Err(bad("tell add dbl type mismatch")),
                    }
                }
            }
            TellWrite::Alloc {
                j,
                target,
                out_idx,
                is_atomic,
            } => {
                let gs = cur.as_ref().map_or(groups, |h| h.get());
                let g = elt(gs, *j);
                let col_sexp = elt(
                    out_list.as_ref().ok_or_else(|| bad("tell out"))?.inner(),
                    *out_idx,
                );
                let g2 = set_named(g, *target, col_sexp)?;
                if *is_atomic {
                    private_insert_atomic(col_sexp);
                }
                private_insert_list(g2.get());
                let gs2 = replace_elt(gs, *j, g2.get())?;
                private_insert_list(gs2.get());
                cur = Some(gs2);
            }
        }
    }
    let _ = svals;
    match cur {
        Some(gs) => {
            let s2 = replace_elt(st, gi, gs.get())?;
            private_insert_list(s2.get());
            Ok(Some(s2))
        }
        None => Ok(Some(keep(st)?)),
    }
}

/// Build a new `AsIs` list column for `abm_tell(.resolve = "collect")`.
fn build_collect_col(
    col: SEXP,
    sz: usize,
    msg: &Vals<'_>,
    offs: &[usize],
    flat_members: &[usize],
    pairs: &[(usize, usize)],
) -> savvy::Result<Option<List>> {
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(col) } != VECSXP || len(col) != sz {
        return decline("collect target that is not a list column");
    }
    // accept bare list or `AsIs`-only list (`vctrs::vec_cast_common` sets class = "AsIs")
    if vec_bare_or_asis(col)?.is_none() {
        return decline("collect target with unsupported attributes");
    }
    let mut new_col = List::new(sz)?;
    for i in 0..sz {
        new_col.set_value(i, Sexp(elt(col, i)))?;
    }
    for &(q, row) in pairs {
        let part = tidyabm_core::expr::take(msg, &flat_members[offs[q]..offs[q + 1]]);
        new_col.set_value(row, expr::to_r(&part, part.len())?)?;
    }
    let nc_p = new_col.inner();
    // SAFETY: main thread; `new_col` is protected by `List`; setting
    // `class = "AsIs"` matches `vctrs::vec_cast_common(list, I(list))`.
    unsafe {
        rapi::protect(move || {
            let cls = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 1));
            rapi::SET_STRING_ELT(cls, 0, rapi::Rf_mkChar(c"AsIs".as_ptr()));
            rapi::Rf_setAttrib(nc_p, rapi::Rf_install(c"class".as_ptr()), cls);
            rapi::Rf_unprotect(1);
        })
    }?;
    Ok(Some(new_col))
}

/// Build an updated full-length column for `exec_tell` when in-place sparse
/// writing cannot be used (first write to a non-private column, type widening,
/// or duplicate rule target).
fn build_tell_col(
    old: Vals<'_>,
    msg: &Vals<'_>,
    pairs: &[(usize, usize)],
    sz: usize,
    is_add: bool,
    na_real: f64,
) -> savvy::Result<Option<Vals<'static>>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    if is_add {
        return Ok(Some(match (&old, msg) {
            (Vals::Int(o) | Vals::Lgl(o), Vals::Int(m) | Vals::Lgl(m)) => {
                let mut out = o.to_vec();
                for &(q, row) in pairs {
                    if out[row] == NA_INT || m[q] == NA_INT {
                        out[row] = NA_INT;
                    } else {
                        let Some(s) = out[row].checked_add(m[q]) else {
                            return decline("integer overflow in add (R warns)");
                        };
                        out[row] = s;
                    }
                }
                Vals::Int(Cow::Owned(out))
            }
            (Vals::Dbl(o), Vals::Dbl(m)) => {
                let mut out = o.to_vec();
                for &(q, row) in pairs {
                    out[row] += m[q];
                }
                Vals::Dbl(Cow::Owned(out))
            }
            (Vals::Dbl(o), Vals::Int(m) | Vals::Lgl(m)) => {
                let mut out = o.to_vec();
                for &(q, row) in pairs {
                    out[row] = if m[q] == NA_INT {
                        na_real
                    } else {
                        out[row] + f64::from(m[q])
                    };
                }
                Vals::Dbl(Cow::Owned(out))
            }
            (Vals::Int(o) | Vals::Lgl(o), Vals::Dbl(m)) => {
                let mut out: Vec<f64> = o
                    .iter()
                    .map(|&x| if x == NA_INT { na_real } else { f64::from(x) })
                    .collect();
                for &(q, row) in pairs {
                    out[row] = if o[row] == NA_INT {
                        na_real
                    } else {
                        f64::from(o[row]) + m[q]
                    };
                }
                Vals::Dbl(Cow::Owned(out))
            }
            _ => return decline("add on non-numeric values"),
        }));
    }
    fn scatter_owned<T: Copy>(o: Cow<'_, [T]>, m: &[T], pairs: &[(usize, usize)]) -> Vec<T> {
        let mut out = o.into_owned();
        for &(q, row) in pairs {
            out[row] = m[q];
        }
        out
    }
    // Same-type or widening-to-old scatter without allocating `mask`/`spread_rows`.
    match (old, msg) {
        (Vals::Dbl(o), Vals::Dbl(m)) => Ok(Some(Vals::Dbl(Cow::Owned(scatter_owned(o, m, pairs))))),
        (Vals::Dbl(o), Vals::Int(m) | Vals::Lgl(m)) => {
            let mut out = o.into_owned();
            for &(q, row) in pairs {
                out[row] = if m[q] == NA_INT {
                    na_real
                } else {
                    f64::from(m[q])
                };
            }
            Ok(Some(Vals::Dbl(Cow::Owned(out))))
        }
        (Vals::Int(o), Vals::Int(m) | Vals::Lgl(m)) => {
            Ok(Some(Vals::Int(Cow::Owned(scatter_owned(o, m, pairs)))))
        }
        (Vals::Lgl(o), Vals::Lgl(m)) => Ok(Some(Vals::Lgl(Cow::Owned(scatter_owned(o, m, pairs))))),
        (Vals::Str(o), Vals::Str(m)) => Ok(Some(Vals::Str(Cow::Owned(scatter_owned(o, m, pairs))))),
        (old, msg) => {
            // Type widening or incompatible types: delegate to vctrs `assign_rows()`.
            let mut mask = vec![false; sz];
            let mut spread_rows = vec![0usize; sz];
            for &(q, row) in pairs {
                mask[row] = true;
                spread_rows[row] = q;
            }
            let spread = tidyabm_core::expr::take(msg, &spread_rows);
            match expr::assign_rows(Some(old), &spread, &mask)? {
                Ok(v) => Ok(Some(v)),
                Err(d) => {
                    expr::note_decline(&d);
                    Ok(None)
                }
            }
        }
    }
}

// ---- abm_sequential -----------------------------------------------------------

/// `abm_draw()` natively ([run_draw()]): rules evaluated over the edge
/// table (one per edge, or twice for `.each = "endpoint"`), written into
/// `.draw_<target>` and `.back_<target>` on shallow copies of `state$edges`,
/// clearing `state$stale_draws`.
pub(super) fn exec_draw(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    let (endpoint, efield) = plan.draw.ok_or_else(|| bad("no draw"))?;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    if gp.all_targets.len() != gp.targets.len() {
        return Err(bad("draw targets"));
    }
    let ef_bytes = if efield == rapi_nil() {
        b"edges".as_slice()
    } else {
        bytes(efield)
    };
    let Some(ei) = find_str(st, ef_bytes)? else {
        return decline("no network (R's error)");
    };
    let edges = elt(st, ei);
    if edges == rapi_nil() {
        return decline("no network (R's error)");
    }
    let Some(m) = rows(edges) else {
        return decline("edges without columns");
    };
    let enms = names_of(edges)?;
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len() + gp.scope.len());
    for &c in &gp.cols {
        let Some(j) = find(enms, c) else {
            return decline("an edge column not found");
        };
        let col = elt(edges, j);
        if !st_all_bare(&[col])? {
            return decline("an edge column with attributes");
        }
        let Some(v) = expr::vals_of(col, false)? else {
            return decline("an edge column of another type");
        };
        ins.push(v);
    }
    let Some((svals, more)) = load_gp_globals_scope(plan, st, gp)? else {
        return Ok(None);
    };
    ins.extend(more);
    // SAFETY: the program is kept alive by the plan's descriptor.
    let prog = unsafe { &*gp.prog };
    let nr = gp.targets.len();
    type DrawPair = (Vals<'static>, Option<Vals<'static>>);
    let eval_all = |rng: Option<&mut crate::rng::RRng>| -> savvy::Result<Option<Vec<DrawPair>>> {
        let mut ev = expr::Evaluator::new(rng);
        let mut out = Vec::with_capacity(nr);
        let mut eval_one = |k: usize| -> savvy::Result<Option<Vals<'static>>> {
            match ev.eval(prog, k, &ins, m)? {
                Ok(v) if v.len() == m => Ok(Some(expr::owned(v))),
                Ok(v) if v.len() == 1 => {
                    Ok(Some(expr::owned(if m == 0 { recycle(v, 0) } else { v })))
                }
                Ok(_) => decline("draw value of unexpected length"),
                Err(d) => {
                    expr::note_decline(&d);
                    Ok(None)
                }
            }
        };
        for k in 0..nr {
            let Some(fwd) = eval_one(k)? else {
                return Ok(None);
            };
            let back = if endpoint {
                let Some(b) = eval_one(k)? else {
                    return Ok(None);
                };
                Some(b)
            } else {
                None
            };
            out.push((fwd, back));
        }
        Ok(Some(out))
    };
    let drawn = if plan.draws {
        crate::rng::with_rng(|r| eval_all(Some(r)))?
    } else {
        eval_all(None)?
    };
    let Some(drawn) = drawn else {
        return Ok(None);
    };
    // All evaluations succeeded; drop borrowed edge inputs before committing
    // in-place writes to private `.draw_*` / `.back_*` columns.
    drop(ins);
    let try_in_place = |c: SEXP, val: &Vals<'_>| -> savvy::Result<bool> {
        if m == 0 {
            can_write_in_place(c, val, None, None, 0)
        } else {
            write_col_in_place(c, val, None, None, m)
        }
    };
    let mut e_cur: Option<H> = None;
    for (k, (fwd, back)) in drawn.into_iter().enumerate() {
        let fwd_name = gp.targets[k];
        let back_name = gp.all_targets[k];
        let base = e_cur.as_ref().map_or(edges, |h| h.get());
        let bnms = names_of(base)?;
        let fwd_col = find(bnms, fwd_name).map(|j| elt(base, j));
        let back_col = find(bnms, back_name).map(|j| elt(base, j));
        match back {
            Some(b) => {
                // Only overwrite in place when `.draw_<t>` and `.back_<t>` are
                // distinct SEXPs (an earlier `.each = "edge"` step shares one).
                let distinct = fwd_col != back_col;
                for (col_opt, name, val) in [(fwd_col, fwd_name, &fwd), (back_col, back_name, &b)] {
                    let cur_base = e_cur.as_ref().map_or(edges, |h| h.get());
                    let done = distinct
                        && match col_opt {
                            Some(c) => try_in_place(c, val)?,
                            None => false,
                        };
                    if !done {
                        let mut hold = List::new(1)?;
                        hold.set_value(0, expr::to_r(val, m)?)?;
                        let col_s = elt(hold.inner(), 0);
                        let e1 = set_named(cur_base, name, col_s)?;
                        private_insert_atomic(col_s);
                        private_insert_list(e1.get());
                        e_cur = Some(e1);
                    }
                }
            }
            None => {
                if let (Some(cf), Some(cb)) = (fwd_col, back_col) {
                    if cf == cb {
                        if try_in_place(cf, &fwd)? {
                            continue;
                        }
                    } else if can_write_in_place(cf, &fwd, None, None, m)?
                        && can_write_in_place(cb, &fwd, None, None, m)?
                    {
                        if m > 0 {
                            write_col_in_place(cf, &fwd, None, None, m)?;
                            write_col_in_place(cb, &fwd, None, None, m)?;
                        }
                        continue;
                    }
                }
                let mut hold = List::new(1)?;
                hold.set_value(0, expr::to_r(&fwd, m)?)?;
                let col_s = elt(hold.inner(), 0);
                let e1 = set_named(base, fwd_name, col_s)?;
                private_insert_list(e1.get());
                let e2 = set_named(e1.get(), back_name, col_s)?;
                private_insert_atomic(col_s);
                private_insert_list(e2.get());
                e_cur = Some(e2);
            }
        }
    }
    let _ = svals;
    let st2 = match &e_cur {
        Some(e2) if e2.get() != edges => {
            let s2 = replace_elt(st, ei, e2.get())?;
            private_insert_list(s2.get());
            s2
        }
        _ => keep(st)?,
    };
    if ef_bytes == b"edges" {
        Ok(Some(without(st2.get(), b"stale_draws")?))
    } else {
        Ok(Some(st2))
    }
}

/// Relation `abm_link(via = ...)` / `abm_unlink(via = ...)` natively
/// ([run_link()] / [run_unlink()] + [relation_pairs()] + [add_relation_rows()]
/// / [drop_relation_rows()]).
fn exec_link_rel(
    plan: &Plan,
    lp: &LinkPlan,
    via: SEXP,
    st: SEXP,
    cur_match: Option<&NativeMatch>,
) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let nil = rapi_nil();
    let Some(ri) = find_str(st, b"relations")? else {
        return decline("no relations (R's error)");
    };
    let rels_s = elt(st, ri);
    // SAFETY: reading a type tag.
    if rels_s == nil || unsafe { rapi::TYPEOF(rels_s) } != VECSXP {
        return decline("no relations (R's error)");
    }
    let Some(rk) = find(names_of(rels_s)?, via) else {
        return decline("relation not found (R's error)");
    };
    let rel = elt(rels_s, rk);
    let Some(ei) = find_str(rel, b"edges")? else {
        return decline("relation without edges");
    };
    let edges = elt(rel, ei);
    let Some((_, groups, sizes, n)) = load_groups_sizes(st)? else {
        return Ok(None);
    };
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let mv_opt: Option<MatchView<'_>> = if !lp.has_to
        || plan
            .groups
            .first()
            .is_some_and(|gp| gp.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_")))
    {
        match read_match_view(st, cur_match)? {
            None if !lp.has_to => return decline("no standing match (R's error)"),
            Some(None) if !lp.has_to => return decline("malformed match"),
            Some(Some(mv)) => Some(mv),
            _ => None,
        }
    } else {
        None
    };
    if !lp.has_to {
        let mv = mv_opt.as_ref().ok_or_else(|| bad("missing mv"))?;
        if mv.size != 2 {
            return decline("relation link requires match size 2 (R's error)");
        }
        if mv.empty {
            return Ok(Some(keep(st)?));
        }
    }
    let Some(Vals::Int(ids)) = stacked_col_named(groups, b".id", &sizes)? else {
        return decline("ids that are not integers");
    };
    let mut keep_row = vec![true; n];
    let mut tgt: Option<Vec<i32>> = None;
    let mut rule_targets: Vec<SEXP> = Vec::new();
    let mut rule_vals: Vec<Vals<'static>> = Vec::new();
    if let Some(gp) = plan.groups.first() {
        let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
        for &c in &gp.cols {
            match stacked_pad(groups, c, &sizes)? {
                Some(v) => ins.push(v),
                None => return decline("a column of another kind"),
            }
        }
        let Some((_svals, more)) = load_gp_globals_scope(plan, st, gp)? else {
            return Ok(None);
        };
        ins.extend(more);
        if !gp.mcols.is_empty() {
            let mnames: Vec<&[u8]> = gp.mcols.iter().map(|&c| bytes(c)).collect();
            match match_inputs_ids_rel(st, groups, &ids, &mnames, &lp.rels, None, mv_opt.as_ref())?
            {
                Some(v) => ins.extend(v),
                None => return decline("match or relation columns that cannot be built natively"),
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
        let mut idx = 0;
        if lp.has_when {
            let Some(c) = condition(&res[idx], n) else {
                return decline("a when condition that is not logical");
            };
            keep_row = c;
            idx += 1;
        }
        if lp.has_to {
            let tv = recycle(res[idx].clone(), n);
            let tv_i: Vec<i32> = match &tv {
                Vals::Int(v) | Vals::Lgl(v) => v.to_vec(),
                Vals::Dbl(v) => {
                    let mut out = Vec::with_capacity(n);
                    for &d in v.iter() {
                        if d.is_nan() {
                            out.push(NA_INT);
                        } else if (-2147483647.0..=2147483647.0).contains(&d) {
                            out.push(d as i32);
                        } else {
                            return decline("to id out of integer range");
                        }
                    }
                    out
                }
                Vals::Str(_) => return decline("to of character"),
            };
            tgt = Some(tv_i);
            idx += 1;
        }
        rule_targets = gp.targets.clone();
        for v in &res[idx..] {
            rule_vals.push(expr::owned(recycle(v.clone(), n)));
        }
    }
    let tgt_vec: Vec<i32> = match tgt {
        Some(v) => v,
        None => {
            let Some(mut mv) = match_inputs_ids(st, groups, &ids, &[b".partner"], mv_opt.as_ref())?
            else {
                return decline("no .partner for relation link");
            };
            match mv.pop() {
                Some(Vals::Int(v)) => v.into_owned(),
                _ => return decline(".partner not integer"),
            }
        }
    };
    let kept: Vec<usize> = (0..n)
        .filter(|&i| keep_row[i] && tgt_vec[i] != NA_INT)
        .collect();
    if kept.is_empty() {
        return Ok(Some(keep(st)?));
    }
    let at_id = IdIndex::new(&ids);
    for &i in &kept {
        if at_id.get(tgt_vec[i]).is_none() {
            return decline("relation link to unknown agent (R's error)");
        }
        if ids[i] == tgt_vec[i] {
            return decline("relation self-link (R's error)");
        }
    }
    let Some((fi_col, ti_col, ef, et)) = read_bare_edges(edges)? else {
        return Ok(None);
    };
    if lp.drop {
        if ef.is_empty() {
            return Ok(Some(keep(st)?));
        }
        let drop_set: FastSet<(i32, i32)> = kept.iter().map(|&i| (ids[i], tgt_vec[i])).collect();
        let keep_e: Vec<bool> = ef
            .iter()
            .zip(et)
            .map(|(&f, &t)| !drop_set.contains(&(f, t)))
            .collect();
        if keep_e.iter().all(|&b| b) {
            return Ok(Some(keep(st)?));
        }
        let Some(pe) = slice_tibble(edges, &keep_e)? else {
            return decline("relation edges that cannot be sliced natively");
        };
        return Ok(Some(update_rel_edges(
            st,
            ri,
            rels_s,
            rk,
            rel,
            ei,
            pe.get(),
        )?));
    }
    // add_relation_rows(): skip pairs already present and deduplicate new pairs
    let mut seen: FastSet<(i32, i32)> = ef.iter().copied().zip(et.iter().copied()).collect();
    let mut add_rows: Vec<usize> = Vec::new();
    for &i in &kept {
        if seen.insert((ids[i], tgt_vec[i])) {
            add_rows.push(i);
        }
    }
    if add_rows.is_empty() {
        return Ok(Some(keep(st)?));
    }
    let old_n = ef.len();
    let add_n = add_rows.len();
    let total = old_n + add_n;
    let ecn: Vec<SEXP> = names_of(edges)?.to_vec();
    let defs = find_str(rel, b"defaults")?.map(|i| elt(rel, i));
    let def_names: &[SEXP] = match defs {
        Some(d) if d != nil => names_of(d)?,
        _ => &[],
    };
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    let mut out = List::new(ecn.len())?;
    for (j, &cn) in ecn.iter().enumerate() {
        if j == fi_col {
            let mut nf = Vec::with_capacity(total);
            nf.extend_from_slice(ef);
            nf.extend(add_rows.iter().map(|&i| ids[i]));
            out.set_value(j, expr::to_r(&Vals::Int(Cow::Owned(nf)), total)?)?;
            continue;
        }
        if j == ti_col {
            let mut nt = Vec::with_capacity(total);
            nt.extend_from_slice(et);
            nt.extend(add_rows.iter().map(|&i| tgt_vec[i]));
            out.set_value(j, expr::to_r(&Vals::Int(Cow::Owned(nt)), total)?)?;
            continue;
        }
        let old_s = elt(edges, j);
        if !st_all_bare(&[old_s])? {
            return decline("relation column with attributes");
        }
        let Some(old_v) = expr::vals_of(old_s, false)? else {
            return decline("relation column of another type");
        };
        let add_v: Vals<'static> = if let Some(ti) = rule_targets.iter().position(|&t| t == cn) {
            tidyabm_core::expr::take(&rule_vals[ti], &add_rows)
        } else {
            let Some(d) = defs.filter(|&d| d != nil) else {
                return decline("relation without defaults");
            };
            let Some(dj) = find(def_names, cn) else {
                return decline("relation column default not found");
            };
            let ds = elt(d, dj);
            if !all_bare(&[ds])? || len(ds) != 1 {
                return decline("relation default not scalar bare");
            }
            let Some(dv) = expr::vals_of(ds, false)? else {
                return decline("relation default of another type");
            };
            expr::owned(recycle(dv, add_n))
        };
        let comb: Vals<'static> = match (&old_v, &add_v) {
            (Vals::Dbl(_), _) | (_, Vals::Dbl(_)) => {
                let (Some(mut a), Some(b)) =
                    (vals_as_f64(&old_v, na_real), vals_as_f64(&add_v, na_real))
                else {
                    return decline("incompatible relation column types");
                };
                a.extend_from_slice(&b);
                Vals::Dbl(Cow::Owned(a))
            }
            (Vals::Int(_), Vals::Int(_) | Vals::Lgl(_)) | (Vals::Lgl(_), Vals::Int(_)) => {
                let to_i = |v: &Vals| -> Option<Vec<i32>> {
                    match v {
                        Vals::Int(x) | Vals::Lgl(x) => Some(x.to_vec()),
                        _ => None,
                    }
                };
                let (Some(mut a), Some(b)) = (to_i(&old_v), to_i(&add_v)) else {
                    return decline("incompatible relation column types");
                };
                a.extend_from_slice(&b);
                Vals::Int(Cow::Owned(a))
            }
            (Vals::Lgl(a), Vals::Lgl(b)) => Vals::Lgl(Cow::Owned([&a[..], &b[..]].concat())),
            (Vals::Str(a), Vals::Str(b)) => Vals::Str(Cow::Owned([&a[..], &b[..]].concat())),
            (Vals::Str(a), Vals::Lgl(b)) if b.iter().all(|&e| e == NA_INT) => {
                let mut v = a.to_vec();
                v.resize(total, na_str);
                Vals::Str(Cow::Owned(v))
            }
            _ => return decline("incompatible relation column types"),
        };
        out.set_value(j, expr::to_r(&comb, total)?)?;
    }
    let frame = tbl_frame(out.inner(), &ecn, total)?;
    Ok(Some(update_rel_edges(
        st,
        ri,
        rels_s,
        rk,
        rel,
        ei,
        frame.get(),
    )?))
}

/// Network or relation `abm_link()` / `abm_unlink()` (`via =` for a relation).
pub(super) fn exec_link(
    plan: &Plan,
    st: SEXP,
    cur_match: Option<&NativeMatch>,
) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use std::collections::BTreeMap;
    use tidyabm_core::sample::NA_INT;
    let lp = plan.link.as_ref().ok_or_else(|| bad("no link"))?;
    if let Some(via) = lp.via {
        return exec_link_rel(plan, lp, via, st, cur_match);
    }
    let (drop_edges, has_when) = (lp.drop, lp.has_when);
    let nil = rapi_nil();
    let ei_opt = find_str(st, b"edges")?;
    let edges = ei_opt.map_or(nil, |i| elt(st, i));
    if drop_edges {
        if edges == nil || rows(edges).unwrap_or(0) == 0 {
            return Ok(Some(keep(st)?));
        }
    } else if edges == nil {
        return decline("no network (R's error)");
    }
    let ei = ei_opt.ok_or_else(|| bad("no edges slot"))?;
    let mv = match read_match_view(st, cur_match)? {
        None => return decline("no standing match (R's error)"),
        Some(None) => return decline("malformed match"),
        Some(Some(mv)) => mv,
    };
    if mv.empty {
        return Ok(Some(keep(st)?));
    }
    // validate existing edges columns (`from`/`to`; `!drop` requires no drawn/extra cols)
    let Some((_, _, ef, et)) = read_bare_edges(edges)? else {
        return Ok(None);
    };
    if !drop_edges && len(edges) != 2 {
        return decline("edges with drawn or extra columns");
    }
    let Some((_, groups, sizes, n)) = load_groups_sizes(st)? else {
        return Ok(None);
    };
    if n == 0 {
        return Ok(Some(keep(st)?));
    }
    let Some(Vals::Int(ids)) = stacked_col_named(groups, b".id", &sizes)? else {
        return decline("ids that are not integers");
    };
    let keep_row: Vec<bool> = if has_when {
        let gp = plan.groups.first().ok_or_else(|| bad("no link program"))?;
        let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len());
        for &c in &gp.cols {
            match stacked_pad(groups, c, &sizes)? {
                Some(v) => ins.push(v),
                None => return decline("a column of another kind"),
            }
        }
        let Some((_svals, more)) = load_gp_globals_scope(plan, st, gp)? else {
            return Ok(None);
        };
        ins.extend(more);
        if !gp.mcols.is_empty() {
            let mnames: Vec<&[u8]> = gp.mcols.iter().map(|&c| bytes(c)).collect();
            match match_inputs_ids(st, groups, &ids, &mnames, Some(&mv))? {
                Some(v) => ins.extend(v),
                None => return decline("match columns that cannot be built natively"),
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
        let Some(c) = condition(&res[0], n) else {
            return decline("a when condition that is not logical");
        };
        c
    } else {
        vec![true; n]
    };
    // build canonical deduplicated pairs from the standing match
    let mut seen_pair: FastSet<(i32, i32)> = FastSet::default();
    let mut pairs: Vec<(i32, i32)> = Vec::new();
    if mv.size == 2 {
        for i in 0..n {
            if !keep_row[i] {
                continue;
            }
            if let Some(mr) = mv.index.get(ids[i]) {
                let p = mv.partner[mr];
                if p != NA_INT {
                    let pair = (ids[i].min(p), ids[i].max(p));
                    if seen_pair.insert(pair) {
                        pairs.push(pair);
                    }
                }
            }
        }
    } else {
        let mut by_gid: BTreeMap<i32, Vec<i32>> = BTreeMap::new();
        for i in 0..n {
            if !keep_row[i] {
                continue;
            }
            if let Some(mr) = mv.index.get(ids[i]) {
                let g = mv.gid[mr];
                if g != NA_INT {
                    by_gid.entry(g).or_default().push(ids[i]);
                }
            }
        }
        for (_, grp) in by_gid {
            if grp.len() < 2 {
                continue;
            }
            for a in 0..grp.len() {
                for b in (a + 1)..grp.len() {
                    let pair = (grp[a].min(grp[b]), grp[a].max(grp[b]));
                    if seen_pair.insert(pair) {
                        pairs.push(pair);
                    }
                }
            }
        }
    }
    if pairs.is_empty() {
        return Ok(Some(keep(st)?));
    }
    if !drop_edges {
        // which of the new pairs are edges already: one pass over the edges, looking up
        // only those whose lower end starts a new pair
        let mut starts =
            vec![false; pairs.iter().map(|p| p.0).max().unwrap_or(0).max(0) as usize + 1];
        for p in &pairs {
            if let Some(m) = usize::try_from(p.0).ok().and_then(|i| starts.get_mut(i)) {
                *m = true;
            }
        }
        let existing: FastSet<(i32, i32)> = ef
            .iter()
            .zip(et)
            .map(|(&a, &b)| (a.min(b), a.max(b)))
            .filter(|p| p.0 < 0 || starts.get(p.0 as usize) == Some(&true))
            .filter(|p| seen_pair.contains(p))
            .collect();
        let add: Vec<(i32, i32)> = pairs
            .into_iter()
            .filter(|p| !existing.contains(p))
            .collect();
        if add.is_empty() {
            return Ok(Some(keep(st)?));
        }
        let total = ef.len() + add.len();
        let mut nf = Vec::with_capacity(total);
        let mut nt = Vec::with_capacity(total);
        nf.extend_from_slice(ef);
        nt.extend_from_slice(et);
        for (a, b) in add {
            nf.push(a);
            nt.push(b);
        }
        let mut out = List::new(2)?;
        out.set_value(0, expr::to_r(&Vals::Int(Cow::Owned(nf)), total)?)?;
        out.set_value(1, expr::to_r(&Vals::Int(Cow::Owned(nt)), total)?)?;
        let frame = tbl_frame_named(out.inner(), &[c"from", c"to"], total)?;
        Ok(Some(replace_elt(st, ei, frame.get())?))
    } else {
        let keep_e: Vec<bool> = ef
            .iter()
            .zip(et)
            .map(|(&a, &b)| !seen_pair.contains(&(a.min(b), a.max(b))))
            .collect();
        if keep_e.iter().all(|&b| b) {
            return Ok(Some(keep(st)?));
        }
        let Some(pe) = slice_tibble(edges, &keep_e)? else {
            return decline("edges that cannot be sliced natively");
        };
        Ok(Some(replace_elt(st, ei, pe.get())?))
    }
}

/// The agents' rows at one end of a relation's pairs: ids that are the rows
/// (counted from 1), or the rows looked up.
enum Ends<'a> {
    Ids(&'a [i32]),
    Rows(Vec<usize>),
}

/// `abm_pairs(via = <rel>, ..., .when =)` natively ([run_pairs()]):
/// `.when` (optional) and rules evaluated over `rel$edges` plus `from_<col>` /
/// `to_<col>`, updating existing columns via `assign_rows()` (`vctrs` common type).
pub(super) fn exec_pairs(plan: &Plan, st: SEXP) -> savvy::Result<Option<H>> {
    let (via, has_when) = plan.pairs.ok_or_else(|| bad("no pairs"))?;
    let gp = plan.groups.first().ok_or_else(|| bad("no program"))?;
    let nil = rapi_nil();
    let Some(ri) = find_str(st, b"relations")? else {
        return decline("no relations (R's error)");
    };
    let rels = elt(st, ri);
    // SAFETY: reading a type tag.
    if rels == nil || unsafe { rapi::TYPEOF(rels) } != VECSXP {
        return decline("no relations (R's error)");
    }
    let rnames = names_of(rels)?;
    let Some(rel_i) = find(rnames, via) else {
        return decline("relation not found (R's error)");
    };
    let rel = elt(rels, rel_i);
    let Some(ei) = find_str(rel, b"edges")? else {
        return decline("relation without edges");
    };
    let edges = elt(rel, ei);
    let Some(m) = rows(edges) else {
        return decline("malformed relation edges");
    };
    if m == 0 {
        return Ok(Some(keep(st)?));
    }
    if gp.wslot.len() != gp.cols.len() {
        return Err(bad("pairs vkind length"));
    }
    let need_from = gp.wslot.contains(&1);
    let need_to = gp.wslot.contains(&2);
    let need_agents = need_from || need_to;
    // the rows of the pairs' ends: `from`, `to`
    let mut ends = [Ends::Ids(&[]), Ends::Ids(&[])];
    let mut groups_sexp = nil;
    let mut sizes: Vec<usize> = Vec::new();
    if need_agents {
        let Some((_, gs, szs, n_ag)) = load_groups_sizes(st)? else {
            return Ok(None);
        };
        groups_sexp = gs;
        sizes = szs;
        let Some((_, _, ef, et)) = read_bare_edges(edges)? else {
            return Ok(None);
        };
        if ef.len() != m || et.len() != m {
            return decline("malformed relation edges");
        }
        let by_row = ids_are_rows(groups_sexp)?.is_some();
        let index = if by_row {
            None
        } else {
            let Some(Vals::Int(all_ids)) = stacked_col_named(groups_sexp, b".id", &sizes)? else {
                return decline("ids that are not integers");
            };
            Some(IdIndex::new(&all_ids))
        };
        for (end, (ids, need)) in ends.iter_mut().zip([(ef, need_from), (et, need_to)]) {
            if !need {
                continue;
            }
            *end = match &index {
                None => {
                    // (without an early exit, so it vectorises)
                    let inside = |&i: &i32| i >= 1 && i as usize <= n_ag;
                    if !ids.iter().fold(true, |ok, i| ok & inside(i)) {
                        return decline("relation endpoint not in population");
                    }
                    Ends::Ids(ids)
                }
                Some(at_id) => match ids.iter().map(|&i| at_id.get(i)).collect() {
                    Some(r) => Ends::Rows(r),
                    None => return decline("relation endpoint not in population"),
                },
            };
        }
    }
    let enms = names_of(edges)?;
    let mut ins: Vec<Vals> = Vec::with_capacity(gp.cols.len() + gp.globs.len() + gp.scope.len());
    for (&c, &vk) in gp.cols.iter().zip(&gp.wslot) {
        match vk {
            0 => {
                let Some(ej) = find(enms, c) else {
                    return decline("relation column not found");
                };
                let col = elt(edges, ej);
                if !st_all_bare(&[col])? {
                    return decline("relation column with attributes");
                }
                match expr::vals_of(col, false)? {
                    Some(v) => ins.push(v),
                    None => return decline("relation column of another type"),
                }
            }
            1 | 2 => {
                let Some(v) = stacked_pad(groups_sexp, c, &sizes)? else {
                    return decline("agent column of another kind");
                };
                ins.push(match &ends[usize::from(vk == 2)] {
                    Ends::Ids(x) => {
                        tidyabm_core::expr::take_at(&v, x.iter().map(|&i| i as usize - 1))
                    }
                    Ends::Rows(r) => tidyabm_core::expr::take(&v, r),
                });
            }
            _ => return Err(bad("pairs vkind")),
        }
    }
    let Some((_svals, more)) = load_gp_globals_scope(plan, st, gp)? else {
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
    let (keep_row, vals) = if has_when {
        let Some(k) = condition(&res[0], m) else {
            return decline("a pairs .when that is not logical (R's error)");
        };
        (k, &res[1..])
    } else {
        (vec![true; m], &res[..])
    };
    if vals.len() != gp.targets.len() {
        return Err(bad("pairs rule count"));
    }
    let mask_ref: Option<&[bool]> = if has_when { Some(&keep_row) } else { None };
    let mut out = List::new(vals.len())?;
    let mut allocs: Vec<(usize, SEXP)> = Vec::new();
    for (i, (&tg, v)) in gp.targets.iter().zip(vals).enumerate() {
        let Some(ej) = find(enms, tg) else {
            return decline("new relation column (R updates rel$cols/defaults)");
        };
        let old_c = elt(edges, ej);
        if !st_all_bare(&[old_c])? {
            return decline("relation target column with attributes");
        }
        if write_col_in_place(old_c, v, None, mask_ref, m)? {
            continue;
        }
        let Some(old) = expr::vals_of(old_c, false)? else {
            return decline("relation target column of another type");
        };
        let col = match expr::assign_rows(Some(old), v, &keep_row)? {
            Ok(col) => col,
            Err(d) => {
                expr::note_decline(&d);
                return Ok(None);
            }
        };
        out.set_value(i, expr::to_r(&col, m)?)?;
        private_insert_atomic(elt(out.inner(), i));
        allocs.push((i, tg));
    }
    if allocs.is_empty() {
        return Ok(Some(keep(st)?));
    }
    let mut e2: Option<H> = None;
    for &(i, tg) in &allocs {
        let base = e2.as_ref().map_or(edges, |h| h.get());
        e2 = Some(set_named(base, tg, elt(out.inner(), i))?);
    }
    let Some(e2) = e2 else {
        return Ok(Some(keep(st)?));
    };
    Ok(Some(update_rel_edges(
        st,
        ri,
        rels,
        rel_i,
        rel,
        ei,
        e2.get(),
    )?))
}
