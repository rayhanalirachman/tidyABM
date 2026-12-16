use super::match_step::shuffle;
use super::*;
use tidyabm_core::expr::{self as ce, Sc};

/// A column of a sequential step's working store: loaded once per step, written
/// in place agent by agent, and written back when `dirty`.
struct SeqCol {
    name: SEXP,
    vals: Vals<'static>,
    dirty: bool,
}

/// A relation's working store inside `exec_seq()`.
struct SeqRelStore {
    rel_name: SEXP,
    rel_i: usize,
    edges_i: usize,
    nrows: usize,
    map: std::collections::HashMap<(i32, i32), usize>,
    cols: Vec<SeqCol>,
}

/// Where a sequential rule writes ([run_sequential()]'s order of cases): a
/// relation value on `(me, partner)`, the partner's row (a standing match), a
/// global, else a column of the agent's own group (an index into its store).
#[derive(Clone, Copy)]
enum SeqTarget {
    Rel(usize, usize, bool),
    Partner(usize),
    Global(usize),
    Own(usize),
}

/// A match, cell or relation column a sequential rule reads, per agent.
#[derive(Clone, Copy)]
enum SeqMatchIn {
    Partner,
    Role,
    GroupId,
    Cost,
    /// `partner_<col>`: an index into the partner columns
    Col(usize),
    /// `cell_<col>`: `(wired_col_idx, agent_cell_col_idx_in_store)`
    Cell(usize, usize),
    /// `.R` / `.R_back`: `(rstore_idx, back)`
    RelExist(usize, bool),
    /// `R_<col>` / `R_<col>_back`: `(rstore_idx, col_idx_opt, back)`
    RelCol(usize, Option<usize>, bool),
}

/// One group's rules, resolved against the step's stores.
struct SeqGroup<'s> {
    q: usize,
    cols: Vec<usize>,
    globs: Vec<usize>,
    scope: Vec<Vals<'s>>,
    mcols: Vec<SeqMatchIn>,
    targets: Vec<SeqTarget>,
    wslot: Vec<Option<usize>>,
}

/// Column `name` of group `j` in the store (loaded on first use): `Ok(Some)` its
/// index, `Ok(None)` when the group lacks it, `Err(())` (decline) when it is not
/// a bare vector of a type the evaluator takes.
fn seq_col(
    groups: SEXP,
    store: &mut [Vec<SeqCol>],
    j: usize,
    name: &[u8],
) -> savvy::Result<Result<Option<usize>, ()>> {
    if let Some(k) = store[j].iter().position(|c| bytes(c.name) == name) {
        return Ok(Ok(Some(k)));
    }
    let g = elt(groups, j);
    let names = names_of(g)?;
    let Some(ci) = names.iter().position(|&c| same_bytes(c, name)) else {
        return Ok(Ok(None));
    };
    let col = elt(g, ci);
    if !st_all_bare(&[col])? {
        return Ok(Err(()));
    }
    let Some(v) = expr::vals_of(col, false)? else {
        return Ok(Err(()));
    };
    store[j].push(SeqCol {
        name: names[ci],
        vals: expr::owned(v),
        dirty: false,
    });
    Ok(Ok(Some(store[j].len() - 1)))
}

/// Element `i` of `v`, borrowed.
fn seq_at<'a>(v: &'a Vals<'static>, i: usize) -> Vals<'a> {
    use std::borrow::Cow;
    match v {
        Vals::Lgl(x) => Vals::Lgl(Cow::Borrowed(&x[i..=i])),
        Vals::Int(x) => Vals::Int(Cow::Borrowed(&x[i..=i])),
        Vals::Dbl(x) => Vals::Dbl(Cow::Borrowed(&x[i..=i])),
        Vals::Str(x) => Vals::Str(Cow::Borrowed(&x[i..=i])),
    }
}

/// The whole of `v`, borrowed (no copy).
fn seq_view<'a>(v: &'a Vals<'_>) -> Vals<'a> {
    use std::borrow::Cow;
    match v {
        Vals::Lgl(x) => Vals::Lgl(Cow::Borrowed(&x[..])),
        Vals::Int(x) => Vals::Int(Cow::Borrowed(&x[..])),
        Vals::Dbl(x) => Vals::Dbl(Cow::Borrowed(&x[..])),
        Vals::Str(x) => Vals::Str(Cow::Borrowed(&x[..])),
    }
}

/// `kept` (rows, ascending) stably sorted on `x[row]` by counting, when the keys
/// (no `NA` among them) span a range not much wider than their number; `false`
/// (and `kept` untouched) otherwise.
fn counting_sort(kept: &mut Vec<usize>, x: &[i32]) -> bool {
    let Some(lo) = kept.iter().map(|&i| x[i]).min() else {
        return true;
    };
    let hi = kept.iter().map(|&i| x[i]).max().unwrap_or(lo);
    let range = (i64::from(hi) - i64::from(lo)) as u64 + 1;
    if range > 2 * kept.len() as u64 + 64 {
        return false;
    }
    let mut start = vec![0usize; range as usize + 1];
    for &i in kept.iter() {
        start[(x[i] - lo) as usize + 1] += 1;
    }
    for b in 1..start.len() {
        start[b] += start[b - 1];
    }
    let mut out = vec![0usize; kept.len()];
    for &i in kept.iter() {
        let b = (x[i] - lo) as usize;
        out[start[b]] = i;
        start[b] += 1;
    }
    *kept = out;
    true
}

/// One value bound for a cell of a column, already in that column's type: kept
/// off the heap, since an agent writes one per rule.
#[derive(Clone, Copy)]
enum Scalar {
    Lgl(i32),
    Int(i32),
    Dbl(f64),
    Str(usize),
}

/// [write_at()]'s value (one) for a column of `col`'s type: itself when of that
/// type, cast when vctrs' common type of the two is the column's own; `None`
/// (decline) when the write would change the column's type.
fn seq_cast(col: &Vals, v: &Vals) -> Option<Scalar> {
    use tidyabm_core::sample::NA_INT;
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    Some(match (col, v) {
        (Vals::Dbl(_), Vals::Dbl(x)) => Scalar::Dbl(x[0]),
        (Vals::Dbl(_), Vals::Int(x) | Vals::Lgl(x)) => Scalar::Dbl(if x[0] == NA_INT {
            na_real
        } else {
            f64::from(x[0])
        }),
        (Vals::Int(_), Vals::Int(x) | Vals::Lgl(x)) => Scalar::Int(x[0]),
        (Vals::Lgl(_), Vals::Lgl(x)) => Scalar::Lgl(x[0]),
        (Vals::Str(_), Vals::Str(x)) => Scalar::Str(x[0]),
        (Vals::Str(_), Vals::Lgl(x)) if x[0] == NA_INT => Scalar::Str(na_str),
        _ => return None,
    })
}

/// A rule's value for one agent: one value from [`expr::Evaluator::eval1`], else
/// the general evaluator's vector (of length one).
enum One<'a> {
    S(Sc),
    V(Vals<'a>),
}

impl One<'_> {
    fn owned(self) -> One<'static> {
        match self {
            One::S(s) => One::S(s),
            One::V(v) => One::V(expr::owned(v)),
        }
    }
}

/// [`seq_cast`] of either kind of value, a scalar without the heap.
fn seq_cast1(col: &Vals, v: &One) -> Option<Scalar> {
    use tidyabm_core::sample::NA_INT;
    let s = match v {
        One::V(v) => return seq_cast(col, v),
        One::S(s) => *s,
    };
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    Some(match (col, s) {
        (Vals::Dbl(_), Sc::Dbl(x)) => Scalar::Dbl(x),
        (Vals::Dbl(_), Sc::Int(x) | Sc::Lgl(x)) => {
            Scalar::Dbl(if x == NA_INT { na_real } else { f64::from(x) })
        }
        (Vals::Int(_), Sc::Int(x) | Sc::Lgl(x)) => Scalar::Int(x),
        (Vals::Lgl(_), Sc::Lgl(x)) => Scalar::Lgl(x),
        (Vals::Str(_), Sc::Lgl(x)) if x == NA_INT => Scalar::Str(na_str),
        _ => return None,
    })
}

/// A global set to one value: in place when it already is one value of that type
/// (a borrowed one is copied first, never written), else replaced.
fn seq_global(g: &mut Vals<'_>, s: Sc) {
    match (&mut *g, s) {
        (Vals::Dbl(c), Sc::Dbl(x)) if c.len() == 1 => c.to_mut()[0] = x,
        (Vals::Int(c), Sc::Int(x)) | (Vals::Lgl(c), Sc::Lgl(x)) if c.len() == 1 => {
            c.to_mut()[0] = x
        }
        _ => *g = s.to_vals(),
    }
}

/// `col[[i]] <- v`, `v` of `col`'s type ([`seq_cast`]).
fn seq_set(col: &mut Vals<'static>, i: usize, v: Scalar) {
    match (col, v) {
        (Vals::Dbl(c), Scalar::Dbl(x)) => c.to_mut()[i] = x,
        (Vals::Int(c), Scalar::Int(x)) | (Vals::Lgl(c), Scalar::Lgl(x)) => c.to_mut()[i] = x,
        (Vals::Str(c), Scalar::Str(x)) => c.to_mut()[i] = x,
        _ => {}
    }
}

/// `abm_sequential()` natively ([run_sequential()]): the agents in a shuffled
/// order (or by `.order`), each evaluating its group's rules on its own row, a
/// later rule reading what an earlier one wrote, and the next agent reading the
/// columns, globals and relations as the agents before it left them. Every write
/// is checked as [write_at()] makes it; anything else declines and the step is
/// replayed on the R path.
pub(super) fn exec_seq(
    plan: &Plan,
    st: SEXP,
    cur_match: Option<&NativeMatch>,
) -> savvy::Result<Option<H>> {
    use std::borrow::Cow;
    use std::collections::HashMap;
    use tidyabm_core::sample::NA_INT;
    let seq_plan = plan.seq.as_ref().ok_or_else(|| bad("no seq"))?;
    let has_order = seq_plan.order;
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
    let Some(Vals::Int(all_ids)) = stacked_col_named(groups, b".id", &sizes)? else {
        return decline("ids that are not integers");
    };
    let mut group_of = Vec::with_capacity(n);
    let mut starts = Vec::with_capacity(ng);
    for (k, &s) in sizes.iter().enumerate() {
        starts.push(group_of.len());
        group_of.extend(std::iter::repeat(k).take(s));
    }
    let gnames = names_of(groups)?;
    let mut gplan: Vec<Option<usize>> = vec![None; ng];
    let mut when_qs: Vec<(usize, usize)> = Vec::new();
    let mut key_q = None;
    for (q, gp) in plan.groups.iter().enumerate() {
        if gp.part == 4 {
            key_q = Some(q);
            continue;
        }
        let Some(j) = find(gnames, gp.name) else {
            return decline("a group not found");
        };
        if gp.part == 5 {
            when_qs.push((j, q));
            continue;
        }
        gplan[j] = Some(q);
    }
    // the standing match narrows the step to the agents it placed unless `.scope = "population"`
    let mt = if seq_plan.scope_pop {
        None
    } else {
        match read_match_view(st, cur_match)? {
            None => None,
            Some(Some(m)) => Some(m),
            Some(None) => return decline("a match the step cannot read"),
        }
    };
    let has_rel_target = !seq_plan.rels.is_empty()
        && plan.groups.iter().filter(|g| g.part != 5).any(|g| {
            g.targets
                .iter()
                .any(|&t| seq_plan.rels.iter().any(|r| r.name == t))
        });
    let uses_match = has_rel_target
        || plan.groups.iter().filter(|g| g.part != 5).any(|g| {
            g.mcols.iter().any(|&c| !bytes(c).starts_with(b"cell_"))
                || g.targets.iter().any(|&t| bytes(t).starts_with(b"partner_"))
        });
    let mut order_ids: Vec<i32> = all_ids.to_vec();
    match &mt {
        None if uses_match => return decline("match columns without a standing match"),
        None => {}
        Some(mv) => {
            if mv.id.is_empty() {
                return Ok(Some(keep(st)?));
            }
            order_ids.retain(|&id| mv.index.get(id).is_some());
            if order_ids.is_empty() {
                return Ok(Some(keep(st)?));
            }
        }
    }
    if has_rel_target && !mt.as_ref().is_some_and(|m| m.size == 2) {
        return decline("relation write without a pairing match (R's error)");
    }
    let Some(svals) = scope_values(plan)? else {
        return decline("a formula-environment value that cannot be read");
    };
    if seq_plan.has_when {
        let mut keep_ids: std::collections::HashSet<i32> = std::collections::HashSet::new();
        for &(j, q) in &when_qs {
            if sizes[j] == 0 {
                continue;
            }
            let g = elt(groups, j);
            let wgp = &plan.groups[q];
            let Some(wins) = entry_inputs_mv(st, groups, g, wgp, &svals, None, mt.as_ref(), None)?
            else {
                return decline("seq when inputs that cannot be built natively");
            };
            // SAFETY: the program is kept alive by the plan's descriptor.
            let wprog = unsafe { &*wgp.prog };
            let wres = match wprog.compute(wins, sizes[j], sizes[j])? {
                Ok(r) => r,
                Err(d) => {
                    expr::note_decline(&d);
                    return Ok(None);
                }
            };
            let Some(wmask) = condition(&wres[0], sizes[j]) else {
                return decline("a seq when condition that is not logical");
            };
            for (row_i, &ok) in wmask.iter().enumerate() {
                if ok {
                    keep_ids.insert(all_ids[starts[j] + row_i]);
                }
            }
        }
        order_ids.retain(|id| keep_ids.contains(id));
        if order_ids.is_empty() {
            return Ok(Some(keep(st)?));
        }
    }
    // relation stores: loaded once per referenced relation
    let mut rel_root: Option<(usize, SEXP)> = None;
    let mut rstore: Vec<SeqRelStore> = Vec::new();
    if !seq_plan.rels.is_empty() {
        let Some(ri) = find_str(st, b"relations")? else {
            return decline("no relations");
        };
        let rels_sexp = elt(st, ri);
        // SAFETY: reading a type tag.
        if rels_sexp == rapi_nil() || unsafe { rapi::TYPEOF(rels_sexp) } != VECSXP {
            return decline("relations that are not a list");
        }
        rel_root = Some((ri, rels_sexp));
        let rnames = names_of(rels_sexp)?;
        for sr in &seq_plan.rels {
            if rstore.iter().any(|rs| rs.rel_name == sr.rel) {
                continue;
            }
            let Some(rel_i) = find(rnames, sr.rel) else {
                return decline("a relation not found");
            };
            let rel_obj = elt(rels_sexp, rel_i);
            let Some(edges_i) = find_str(rel_obj, b"edges")? else {
                return decline("a relation without edges");
            };
            let edges = elt(rel_obj, edges_i);
            let Some(nrows) = rows(edges) else {
                return decline("malformed relation edges");
            };
            let (Some(fi), Some(ti)) = (find_str(edges, b"from")?, find_str(edges, b"to")?) else {
                return decline("relation edges without from/to");
            };
            let (cf, ct) = (elt(edges, fi), elt(edges, ti));
            if !st_all_bare(&[cf, ct])? {
                return decline("relation edges with attributes");
            }
            let (Some(ef), Some(et)) = (
                store::numbers_of::<i32>(cf, INTSXP)?,
                store::numbers_of::<i32>(ct, INTSXP)?,
            ) else {
                return decline("relation edges that are not integers");
            };
            if ef.len() != nrows || et.len() != nrows {
                return decline("malformed relation edges");
            }
            let mut map: HashMap<(i32, i32), usize> = HashMap::with_capacity(nrows);
            for r in 0..nrows {
                map.entry((ef[r], et[r])).or_insert(r);
            }
            rstore.push(SeqRelStore {
                rel_name: sr.rel,
                rel_i,
                edges_i,
                nrows,
                map,
                cols: Vec::new(),
            });
        }
    }
    let load_rel_col = |rstore: &mut [SeqRelStore],
                        rs_i: usize,
                        col_nm: SEXP|
     -> savvy::Result<Result<Option<usize>, ()>> {
        let cname = bytes(col_nm);
        if let Some(ci) = rstore[rs_i]
            .cols
            .iter()
            .position(|c| bytes(c.name) == cname)
        {
            return Ok(Ok(Some(ci)));
        }
        let (_, rels_sexp) = rel_root.ok_or_else(|| bad("no rel root"))?;
        let rel_obj = elt(rels_sexp, rstore[rs_i].rel_i);
        let edges = elt(rel_obj, rstore[rs_i].edges_i);
        let enames = names_of(edges)?;
        let Some(ej) = enames.iter().position(|&c| same_bytes(c, cname)) else {
            return Ok(Ok(None));
        };
        let col = elt(edges, ej);
        if !st_all_bare(&[col])? {
            return Ok(Err(()));
        }
        let Some(v) = expr::vals_of(col, false)? else {
            return Ok(Err(()));
        };
        rstore[rs_i].cols.push(SeqCol {
            name: enames[ej],
            vals: expr::owned(v),
            dirty: false,
        });
        Ok(Ok(Some(rstore[rs_i].cols.len() - 1)))
    };
    // the stores: columns, globals, partner columns, start-of-step wired cell columns
    let mut store: Vec<Vec<SeqCol>> = (0..ng).map(|_| Vec::new()).collect();
    let gl_names = names_of(gl)?;
    let mut gstore: Vec<(SEXP, Vals)> = Vec::new();
    let mut gwritten: Vec<bool> = Vec::new();
    let mut pcols: Vec<(Vec<u8>, Vec<Option<usize>>)> = Vec::new();
    let mut wired_snap: Vec<(Vec<u8>, Vals<'static>)> = Vec::new();
    let mut wired_meta: Option<(usize, Option<IdIndex>, SEXP)> = None;
    let mut seqs: Vec<Option<SeqGroup>> = (0..ng).map(|_| None).collect();
    for j in 0..ng {
        let Some(q) = gplan[j] else { continue };
        let gp = &plan.groups[q];
        let mut cols = Vec::with_capacity(gp.cols.len());
        for &c in &gp.cols {
            match seq_col(groups, &mut store, j, bytes(c))? {
                Ok(Some(k)) => cols.push(k),
                _ => return decline("a column the step reads that cannot be read natively"),
            }
        }
        let glob = |name: SEXP, gstore: &mut Vec<(SEXP, Vals)>| -> savvy::Result<Option<usize>> {
            if bytes(name) == b".tick" {
                if let Some(x) = gstore.iter().position(|(nm, _)| bytes(*nm) == b".tick") {
                    return Ok(Some(x));
                }
                let Some(ti) = find_str(st, b"tick")? else {
                    return Ok(None);
                };
                let x = elt(st, ti);
                if !st_all_bare(&[x])? {
                    return Ok(None);
                }
                return match expr::vals_of(x, false)? {
                    Some(v) => {
                        gstore.push((name, v));
                        Ok(Some(gstore.len() - 1))
                    }
                    None => Ok(None),
                };
            }
            let Some(gj) = find(gl_names, name) else {
                return Ok(None);
            };
            if let Some(x) = gstore.iter().position(|(nm, _)| *nm == gl_names[gj]) {
                return Ok(Some(x));
            }
            let x = elt(gl, gj);
            if !st_all_bare(&[x])? {
                return Ok(None);
            }
            match expr::vals_of(x, false)? {
                Some(v) => {
                    gstore.push((gl_names[gj], v));
                    Ok(Some(gstore.len() - 1))
                }
                None => Ok(None),
            }
        };
        let mut globs = Vec::with_capacity(gp.globs.len());
        for &g in &gp.globs {
            match glob(g, &mut gstore)? {
                Some(x) => globs.push(x),
                None => return decline("a global the step cannot read natively"),
            }
        }
        let mut xs = Vec::new();
        if !read_scope(&svals, &gp.scope, &mut xs)? {
            return decline("a formula-environment value not found");
        }
        let Some(scope) = inputs(&xs)? else {
            return decline("a scope value of an unsupported type");
        };
        let mut pcol = |x: &[u8], store: &mut Vec<Vec<SeqCol>>| -> savvy::Result<Option<usize>> {
            if let Some(p) = pcols.iter().position(|(nm, _)| nm == x) {
                return Ok(Some(p));
            }
            let mut at = Vec::with_capacity(ng);
            for j2 in 0..ng {
                match seq_col(groups, store, j2, x)? {
                    Ok(k) => at.push(k),
                    Err(()) => return Ok(None),
                }
            }
            pcols.push((x.to_vec(), at));
            Ok(Some(pcols.len() - 1))
        };
        let mut mcols = Vec::with_capacity(gp.mcols.len());
        for &c in &gp.mcols {
            if let Some(sr) = seq_plan.rels.iter().find(|r| r.name == c) {
                let rs_i = rstore
                    .iter()
                    .position(|rs| rs.rel_name == sr.rel)
                    .ok_or_else(|| bad("seq rel store"))?;
                if bytes(sr.col).is_empty() {
                    mcols.push(SeqMatchIn::RelExist(rs_i, sr.back));
                } else {
                    match load_rel_col(&mut rstore, rs_i, sr.col)? {
                        Ok(ci) => mcols.push(SeqMatchIn::RelCol(rs_i, ci, sr.back)),
                        Err(()) => return decline("a relation column of another kind"),
                    }
                }
                continue;
            }
            mcols.push(match bytes(c) {
                b".partner" => SeqMatchIn::Partner,
                b".role" => SeqMatchIn::Role,
                b".group_id" => SeqMatchIn::GroupId,
                b".cost" => SeqMatchIn::Cost,
                b => {
                    if let Some(x) = b.strip_prefix(b"partner_") {
                        match pcol(x, &mut store)? {
                            Some(p) => SeqMatchIn::Col(p),
                            None => return decline("a partner column of another kind"),
                        }
                    } else if let Some(x) = b.strip_prefix(b"cell_") {
                        let Ok(Some(cell_ci)) = seq_col(groups, &mut store, j, b".cell")? else {
                            return decline("a group without .cell for cell_ column");
                        };
                        if wired_meta.is_none() {
                            let Some(lati) = find_str(st, b"lattice")? else {
                                return decline("no lattice for cell_ column");
                            };
                            let lat = elt(st, lati);
                            let Some(oni) = find_str(lat, b"on")? else {
                                return decline("no wired group for cell_ column");
                            };
                            let on_chars = chars(elt(lat, oni))?;
                            let Some(&on_nm) = on_chars.first() else {
                                return decline("no wired group for cell_ column");
                            };
                            let Some(wi) = find(gnames, on_nm) else {
                                return decline("wired group not found");
                            };
                            let wg = elt(groups, wi);
                            let Some(wn) = rows(wg) else {
                                return decline("wired group has no rows");
                            };
                            let Some(widi) = find_str(wg, b".id")? else {
                                return decline("wired group without .id");
                            };
                            let Some(wids) = store::numbers_of::<i32>(elt(wg, widi), INTSXP)?
                            else {
                                return decline("wired ids not integer");
                            };
                            let dense = wids.len() == wn
                                && wids.iter().enumerate().all(|(i, &id)| id == (i as i32 + 1));
                            let widx = if dense {
                                None
                            } else {
                                Some(IdIndex::new(wids))
                            };
                            wired_meta = Some((wn, widx, wg));
                        }
                        let (_, _, wg) = wired_meta.as_ref().ok_or_else(|| bad("wired meta"))?;
                        let wci = if let Some(pos) = wired_snap.iter().position(|(nm, _)| nm == x) {
                            pos
                        } else {
                            let Some(ci) = find_str(*wg, x)? else {
                                return decline("wired column not found");
                            };
                            let csexp = elt(*wg, ci);
                            if !st_all_bare(&[csexp])? {
                                return decline("wired column with attributes");
                            }
                            let Some(v) = expr::vals_of(csexp, false)? else {
                                return decline("wired column of unsupported type");
                            };
                            wired_snap.push((x.to_vec(), expr::owned(v)));
                            wired_snap.len() - 1
                        };
                        SeqMatchIn::Cell(wci, cell_ci)
                    } else {
                        return decline("a match column the step cannot read");
                    }
                }
            });
        }
        let mut targets = Vec::with_capacity(gp.targets.len());
        for &t in &gp.targets {
            if let Some(sr) = seq_plan.rels.iter().find(|r| r.name == t) {
                if bytes(sr.col).is_empty() {
                    return decline("cannot write relation existence (R's error)");
                }
                let rs_i = rstore
                    .iter()
                    .position(|rs| rs.rel_name == sr.rel)
                    .ok_or_else(|| bad("seq rel store"))?;
                match load_rel_col(&mut rstore, rs_i, sr.col)? {
                    Ok(Some(ci)) => targets.push(SeqTarget::Rel(rs_i, ci, sr.back)),
                    _ => return decline("a relation column that is new or of another kind"),
                }
                continue;
            }
            let b = bytes(t);
            targets.push(if let Some(x) = b.strip_prefix(b"partner_") {
                match pcol(x, &mut store)? {
                    Some(p) => SeqTarget::Partner(p),
                    None => return decline("a partner column of another kind"),
                }
            } else if find(gl_names, t).is_some() {
                match glob(t, &mut gstore)? {
                    Some(x) => SeqTarget::Global(x),
                    None => return decline("a global the step cannot write natively"),
                }
            } else {
                match seq_col(groups, &mut store, j, b)? {
                    Ok(Some(k)) => SeqTarget::Own(k),
                    _ => return decline("a column the step writes that is new or of another kind"),
                }
            });
        }
        if gp.wslot.len() != targets.len() {
            return Err(bad("seq write slots"));
        }
        let wslot = gp.wslot.iter().map(|&w| usize::try_from(w).ok()).collect();
        seqs[j] = Some(SeqGroup {
            q,
            cols,
            globs,
            scope,
            mcols,
            targets,
            wslot,
        });
    }
    gwritten.resize(gstore.len(), false);
    // the `.order` key's inputs: the groups stacked as bind_groups() stacks them
    let mut key_ins: Vec<Vals> = Vec::new();
    if has_order {
        let gp = &plan.groups[key_q.ok_or_else(|| bad("no order program"))?];
        for &c in &gp.cols {
            match stacked_pad(groups, c, &sizes)? {
                Some(v) => key_ins.push(v),
                None => return decline("an order column of another kind"),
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
        key_ins.extend(more);
    }
    let at_id = IdIndex::new(&all_ids);
    // SAFETY: reading a static of R's.
    let na_str = unsafe { rapi::R_NaString } as usize;
    let mut body = |rng: Option<&mut crate::rng::RRng>| -> savvy::Result<Result<(), Decline>> {
        let mut ev = expr::Evaluator::new(rng);
        // the agents' rows in the order they go, when `.order` gave them
        let mut order_pos: Option<Vec<usize>> = None;
        if has_order {
            let gp = &plan.groups[key_q.ok_or_else(|| bad("no order program"))?];
            // SAFETY: the program is kept alive by the plan's descriptor.
            let prog = unsafe { &*gp.prog };
            let key = match ev.eval(prog, 0, &key_ins, n)? {
                Ok(v) => recycle(v, n),
                Err(d) => return Ok(Err(d)),
            };
            let wanted = IdIndex::new(&order_ids);
            let keep_at: Vec<usize> = (0..n)
                .filter(|&i| wanted.get(all_ids[i]).is_some())
                .collect();
            // `combined$.id[keep][order(key[keep])]`: a stable sort, `NA` dropped
            let mut kept: Vec<usize> = match &key {
                Vals::Dbl(x) => keep_at.into_iter().filter(|&i| !x[i].is_nan()).collect(),
                Vals::Int(x) | Vals::Lgl(x) => {
                    keep_at.into_iter().filter(|&i| x[i] != NA_INT).collect()
                }
                Vals::Str(_) => return Ok(Err(Decline("an order of strings (collation)"))),
            };
            // `kept` is in row order, so sorting on (key, row) is the stable sort; the
            // pairs are packed into plain integers, which sort fastest
            match &key {
                Vals::Dbl(x) => {
                    // a total order on the doubles left (no NaN), -0 and 0 equal as in R
                    let ord = |v: f64| {
                        let b = (if v == 0.0 { 0.0 } else { v }).to_bits();
                        if b >> 63 == 1 {
                            !b
                        } else {
                            b | (1 << 63)
                        }
                    };
                    let mut packed: Vec<(u64, usize)> =
                        kept.iter().map(|&i| (ord(x[i]), i)).collect();
                    packed.sort_unstable();
                    kept = packed.into_iter().map(|(_, i)| i).collect();
                }
                Vals::Int(x) | Vals::Lgl(x) if counting_sort(&mut kept, x) => {}
                Vals::Int(x) | Vals::Lgl(x) => {
                    let mut packed: Vec<u64> = kept
                        .iter()
                        .map(|&i| ((i64::from(x[i]) - i64::from(i32::MIN)) as u64) << 32 | i as u64)
                        .collect();
                    packed.sort_unstable();
                    kept = packed
                        .into_iter()
                        .map(|p| (p & 0xFFFF_FFFF) as usize)
                        .collect();
                }
                Vals::Str(_) => {}
            }
            order_ids = kept.iter().map(|&i| all_ids[i]).collect();
            order_pos = Some(kept);
        } else if let Some(r) = ev.rng() {
            shuffle(r, &mut order_ids)?;
        } else if order_ids.len() > 1 {
            return Err(bad("a shuffle outside the RNG scope"));
        }
        // rules that read no match, cell or relation value and write only the agent's
        // own columns and globals: written straight into the store, each rule's value
        // as it was (before the column's cast) kept in `over` for the rules after it
        let simple = seqs.iter().flatten().all(|sg| {
            sg.mcols.is_empty()
                && sg
                    .targets
                    .iter()
                    .all(|t| matches!(t, SeqTarget::Own(_) | SeqTarget::Global(_)))
        });
        if simple {
            let mut over: Vec<Option<Sc>> = Vec::new();
            // a value that is not one number (a string) stands here instead
            let mut sover: Vec<Option<Vals<'static>>> = Vec::new();
            let rows = match order_pos.take() {
                Some(p) => p,
                None => order_ids
                    .iter()
                    .map(|&id| at_id.get(id).ok_or_else(|| bad("an agent not found")))
                    .collect::<savvy::Result<Vec<usize>>>()?,
            };
            for &pos in &rows {
                let g = group_of[pos];
                let i = pos - starts[g];
                let Some(sg) = &seqs[g] else { continue };
                // SAFETY: the program is kept alive by the plan's descriptor.
                let prog = unsafe { &*plan.groups[sg.q].prog };
                let (nc, nglob) = (sg.cols.len(), sg.globs.len());
                let n_in = nc + nglob + sg.scope.len();
                over.clear();
                over.resize(n_in, None);
                sover.clear();
                for k in 0..sg.targets.len() {
                    let fast = {
                        let read = |j: usize| -> Option<Sc> {
                            if let Some(s) = over[j] {
                                return Some(s);
                            }
                            if j < nc {
                                return ce::sc_at(&store[g][sg.cols[j]].vals, i);
                            }
                            if j < nc + nglob {
                                return ce::sc_of(&gstore[sg.globs[j - nc]].1);
                            }
                            ce::sc_of(sg.scope.get(j - nc - nglob)?)
                        };
                        ev.eval1_by(prog, k, &read)
                    };
                    let v: One<'static> = match fast {
                        Some(s) => One::S(s),
                        None => {
                            let mut ins: Vec<Vals> = Vec::with_capacity(n_in);
                            for j in 0..n_in {
                                ins.push(if let Some(s) = over[j] {
                                    s.to_vals()
                                } else if let Some(Some(v)) = sover.get(j) {
                                    seq_view(v)
                                } else if j < nc {
                                    seq_at(&store[g][sg.cols[j]].vals, i)
                                } else if j < nc + nglob {
                                    seq_view(&gstore[sg.globs[j - nc]].1)
                                } else {
                                    seq_view(&sg.scope[j - nc - nglob])
                                });
                            }
                            let v = match ev.eval(prog, k, &ins, 1)? {
                                Ok(v) => v,
                                Err(d) => return Ok(Err(d)),
                            };
                            if v.len() != 1 {
                                return Ok(Err(Decline(
                                    "a sequential value that is not one value",
                                )));
                            }
                            match ce::sc_of(&v) {
                                Some(s) => One::S(s),
                                None => One::V(expr::owned(v)),
                            }
                        }
                    };
                    match sg.targets[k] {
                        SeqTarget::Own(ci) => {
                            let col = &mut store[g][ci];
                            let Some(c) = seq_cast1(&col.vals, &v) else {
                                return Ok(Err(Decline("a write that changes a column's type")));
                            };
                            seq_set(&mut col.vals, i, c);
                            col.dirty = true;
                        }
                        SeqTarget::Global(x) => {
                            match &v {
                                One::S(s) => seq_global(&mut gstore[x].1, *s),
                                One::V(vv) => gstore[x].1 = vv.clone(),
                            }
                            gwritten[x] = true;
                        }
                        _ => return Err(bad("a target outside the simple sequential path")),
                    }
                    if let Some(w) = sg.wslot[k] {
                        if w >= n_in {
                            return Err(bad("seq write slot"));
                        }
                        match v {
                            One::S(s) => over[w] = Some(s),
                            One::V(vv) => {
                                sover.resize(n_in, None);
                                sover[w] = Some(vv);
                                over[w] = None;
                            }
                        }
                    }
                }
            }
            return Ok(Ok(()));
        }
        let mut pending: Vec<(usize, usize, usize, Scalar)> = Vec::new();
        let mut rpending: Vec<(usize, usize, usize, Scalar)> = Vec::new();
        let mut gpending: Vec<(usize, One<'static>)> = Vec::new();
        // a global written by a rule a later rule reads: its value is taken from its
        // input slot once the agent is done (the last write wins)
        let mut gslot: Vec<(usize, usize)> = Vec::new();
        // the inputs' buffer, emptied and reused by every agent
        let mut spare: Vec<Vals<'static>> = Vec::new();
        // what an agent's rules wrote to their inputs as one value, per input slot
        let mut over: Vec<Option<Sc>> = Vec::new();
        for &id in &order_ids {
            let pos = at_id.get(id).ok_or_else(|| bad("an agent not found"))?;
            let g = group_of[pos];
            let i = pos - starts[g];
            let Some(sg) = &seqs[g] else { continue };
            let (mut pid, mut role, mut gid, mut cost) =
                (NA_INT, na_str, NA_INT, unsafe { rapi::R_NaReal });
            if let Some(ref mv) = mt {
                let r = mv
                    .index
                    .get(id)
                    .ok_or_else(|| bad("an agent not in the match"))?;
                pid = mv.partner[r];
                role = if mv.role.is_empty() {
                    na_str
                } else {
                    mv.role[r] as usize
                };
                gid = mv.gid[r];
                if let Some(mc) = mv.cost {
                    cost = mc[r];
                }
            }
            let ploc = if pid == NA_INT {
                None
            } else {
                match at_id.get(pid) {
                    Some(pp) => Some((group_of[pp], pp - starts[group_of[pp]])),
                    None => return Ok(Err(Decline("a partner not in the population (R's error)"))),
                }
            };
            {
                let n_in = sg.cols.len() + sg.globs.len() + sg.scope.len() + sg.mcols.len();
                let mut ins: Vec<Vals> = std::mem::take(&mut spare);
                // without match inputs the rules read the store directly ([`ce::eval1_by`]);
                // `ins` is laid out only for a rule the general evaluator takes
                let lazy = sg.mcols.is_empty();
                let mut built = !lazy;
                if built {
                    ins.reserve(n_in);
                    for &ci in &sg.cols {
                        ins.push(seq_at(&store[g][ci].vals, i));
                    }
                    for &x in &sg.globs {
                        ins.push(seq_view(&gstore[x].1));
                    }
                    for s in &sg.scope {
                        ins.push(seq_view(s));
                    }
                }
                for m in &sg.mcols {
                    ins.push(match *m {
                        SeqMatchIn::Partner => Vals::Int(Cow::Owned(vec![pid])),
                        SeqMatchIn::Role => Vals::Str(Cow::Owned(vec![role])),
                        SeqMatchIn::GroupId => Vals::Int(Cow::Owned(vec![gid])),
                        SeqMatchIn::Cost => Vals::Dbl(Cow::Owned(vec![cost])),
                        SeqMatchIn::Col(p) => match ploc.and_then(|(pg, pj)| {
                            pcols[p].1[pg].map(|ci| seq_at(&store[pg][ci].vals, pj))
                        }) {
                            Some(v) => v,
                            // no partner, or one whose group lacks the column
                            None => Vals::Lgl(Cow::Owned(vec![NA_INT])),
                        },
                        SeqMatchIn::Cell(wci, cell_ci) => {
                            let c = match &store[g][cell_ci].vals {
                                Vals::Int(v) => v[i],
                                _ => NA_INT,
                            };
                            let wrow = if c == NA_INT {
                                None
                            } else if let Some((wn, ref widx, _)) = wired_meta {
                                if let Some(ref ix) = widx {
                                    ix.get(c)
                                } else if c >= 1 && (c as usize) <= wn {
                                    Some(c as usize - 1)
                                } else {
                                    None
                                }
                            } else {
                                None
                            };
                            match wrow {
                                Some(wr) => seq_at(&wired_snap[wci].1, wr),
                                None => match &wired_snap[wci].1 {
                                    Vals::Dbl(_) => {
                                        // SAFETY: reading a static of R's.
                                        Vals::Dbl(Cow::Owned(vec![unsafe { rapi::R_NaReal }]))
                                    }
                                    Vals::Int(_) => Vals::Int(Cow::Owned(vec![NA_INT])),
                                    Vals::Lgl(_) => Vals::Lgl(Cow::Owned(vec![NA_INT])),
                                    Vals::Str(_) => Vals::Str(Cow::Owned(vec![na_str])),
                                },
                            }
                        }
                        SeqMatchIn::RelExist(rs_i, back) => {
                            let found = pid != NA_INT
                                && rstore[rs_i].map.contains_key(&if back {
                                    (pid, id)
                                } else {
                                    (id, pid)
                                });
                            Vals::Lgl(Cow::Owned(vec![i32::from(found)]))
                        }
                        SeqMatchIn::RelCol(rs_i, ci_opt, back) => {
                            let key = if back { (pid, id) } else { (id, pid) };
                            match (pid != NA_INT)
                                .then(|| rstore[rs_i].map.get(&key).copied())
                                .flatten()
                                .zip(ci_opt)
                            {
                                Some((erow, ci)) => seq_at(&rstore[rs_i].cols[ci].vals, erow),
                                None => Vals::Lgl(Cow::Owned(vec![NA_INT])),
                            }
                        }
                    });
                }
                // SAFETY: the program is kept alive by the plan's descriptor.
                let prog = unsafe { &*plan.groups[sg.q].prog };
                over.clear();
                over.resize(n_in, None);
                let (nc, nglob) = (sg.cols.len(), sg.globs.len());
                for k in 0..sg.targets.len() {
                    let fast = if built {
                        ev.eval1(prog, k, &ins, &over)
                    } else {
                        let read = |j: usize| -> Option<Sc> {
                            if let Some(s) = over[j] {
                                return Some(s);
                            }
                            if j < nc {
                                return ce::sc_at(&store[g][sg.cols[j]].vals, i);
                            }
                            if j < nc + nglob {
                                return ce::sc_of(&gstore[sg.globs[j - nc]].1);
                            }
                            ce::sc_of(sg.scope.get(j - nc - nglob)?)
                        };
                        ev.eval1_by(prog, k, &read)
                    };
                    let v = match fast {
                        Some(s) => One::S(s),
                        None => {
                            if !built {
                                ins.reserve(n_in);
                                for &ci in &sg.cols {
                                    ins.push(seq_at(&store[g][ci].vals, i));
                                }
                                for &x in &sg.globs {
                                    ins.push(seq_view(&gstore[x].1));
                                }
                                for s in &sg.scope {
                                    ins.push(seq_view(s));
                                }
                                built = true;
                            }
                            // the general evaluator reads `ins`: the agent's writes go there first
                            for (w, o) in over.iter_mut().enumerate() {
                                if let Some(s) = o.take() {
                                    ins[w] = s.to_vals();
                                }
                            }
                            let v = match ev.eval(prog, k, &ins, 1)? {
                                Ok(v) => v,
                                Err(d) => return Ok(Err(d)),
                            };
                            if v.len() != 1 {
                                return Ok(Err(Decline(
                                    "a sequential value that is not one value",
                                )));
                            }
                            One::V(v)
                        }
                    };
                    let wslot = sg.wslot[k];
                    if wslot.is_some_and(|w| w >= n_in) {
                        return Err(bad("seq write slot"));
                    }
                    match sg.targets[k] {
                        SeqTarget::Rel(rs_i, ci, back) => {
                            if pid == NA_INT {
                                continue;
                            }
                            let key = if back { (pid, id) } else { (id, pid) };
                            let Some(&erow) = rstore[rs_i].map.get(&key) else {
                                return Ok(Err(Decline("not related (R's error)")));
                            };
                            let Some(c) = seq_cast1(&rstore[rs_i].cols[ci].vals, &v) else {
                                return Ok(Err(Decline(
                                    "a write that changes a relation column's type",
                                )));
                            };
                            rpending.push((rs_i, ci, erow, c));
                        }
                        SeqTarget::Own(ci) => {
                            let Some(c) = seq_cast1(&store[g][ci].vals, &v) else {
                                return Ok(Err(Decline("a write that changes a column's type")));
                            };
                            pending.push((g, ci, i, c));
                        }
                        SeqTarget::Global(x) => match wslot {
                            Some(w) => gslot.push((x, w)),
                            None => {
                                gpending.push((x, v.owned()));
                                continue;
                            }
                        },
                        SeqTarget::Partner(p) => {
                            let Some((pg, pj)) = ploc else { continue };
                            if let Some(ci) = pcols[p].1[pg] {
                                let Some(c) = seq_cast1(&store[pg][ci].vals, &v) else {
                                    return Ok(Err(Decline(
                                        "a write that changes a column's type",
                                    )));
                                };
                                pending.push((pg, ci, pj, c));
                            }
                        }
                    }
                    if let Some(w) = wslot {
                        match v {
                            One::S(s) => over[w] = Some(s),
                            One::V(v) => {
                                ins[w] = v;
                                over[w] = None;
                            }
                        }
                    }
                }
                // a global's value as its slot was left: once per global, last write
                gslot.dedup();
                for (x, w) in gslot.drain(..) {
                    if gpending.iter().any(|(y, _)| *y == x) {
                        continue;
                    }
                    if let Some(s) = over[w].take() {
                        gpending.push((x, One::S(s)));
                        continue;
                    }
                    if !built {
                        continue;
                    }
                    let v = std::mem::replace(&mut ins[w], Vals::Lgl(Cow::Borrowed(&[])));
                    if v.len() == 1 {
                        gpending.push((x, One::V(expr::owned(v))));
                    }
                }
                ins.clear();
                // the empty buffer back, its borrows' lifetime dropped (collected in place)
                #[allow(clippy::unnecessary_filter_map)]
                {
                    spare = ins.into_iter().filter_map(|_| None).collect();
                }
            }
            for (g2, ci, row, c) in pending.drain(..) {
                let col = &mut store[g2][ci];
                seq_set(&mut col.vals, row, c);
                col.dirty = true;
            }
            for (rs_i, ci, row, c) in rpending.drain(..) {
                let col = &mut rstore[rs_i].cols[ci];
                seq_set(&mut col.vals, row, c);
                col.dirty = true;
            }
            for (x, v) in gpending.drain(..) {
                match v {
                    One::S(s) => seq_global(&mut gstore[x].1, s),
                    One::V(v) => gstore[x].1 = v,
                }
                gwritten[x] = true;
            }
        }
        Ok(Ok(()))
    };
    let res = if plan.draws {
        crate::rng::with_rng(|r| body(Some(r)))?
    } else {
        body(None)?
    };
    if let Err(d) = res {
        expr::note_decline(&d);
        return Ok(None);
    }
    // write back: the columns written, the globals, then any dirty relation columns
    // SAFETY: reading a static of R's.
    let blank = unsafe { rapi::R_BlankString };
    let mut st_cur: Option<H> = None;
    if store.iter().flatten().any(|c| c.dirty) {
        let mut cur: Option<H> = None;
        for (j, cols) in store.iter().enumerate() {
            let mut g2: Option<H> = None;
            for c in cols.iter().filter(|c| c.dirty) {
                let gs = cur.as_ref().map_or(groups, |h| h.get());
                let base = g2.as_ref().map_or_else(|| elt(gs, j), |h| h.get());
                let mut hold = OwnedListSexp::new(1, false)?;
                hold.set_value(0, expr::to_r(&c.vals, sizes[j])?)?;
                g2 = Some(set_named(base, c.name, elt(hold.inner(), 0))?);
            }
            if let Some(g2) = g2 {
                let gs = cur.as_ref().map_or(groups, |h| h.get());
                cur = Some(with_elt(gs, j, g2.get(), blank)?);
            }
        }
        if let Some(gs) = cur {
            st_cur = Some(with_elt(st, gi, gs.get(), blank)?);
        }
    }
    if gwritten.iter().any(|&w| w) {
        let mut gcur: Option<H> = None;
        for (x, (name, v)) in gstore.iter().enumerate() {
            if !gwritten[x] {
                continue;
            }
            let base = gcur.as_ref().map_or(gl, |h| h.get());
            let mut hold = OwnedListSexp::new(1, false)?;
            hold.set_value(0, expr::to_r(v, 1)?)?;
            gcur = Some(set_named(base, *name, elt(hold.inner(), 0))?);
        }
        if let Some(g) = gcur {
            let base = st_cur.as_ref().map_or(st, |h| h.get());
            st_cur = Some(with_elt(base, li, g.get(), blank)?);
        }
    }
    if let Some((ri, rels_sexp)) = rel_root {
        if rstore.iter().any(|r| r.cols.iter().any(|c| c.dirty)) {
            let mut rcur: Option<H> = None;
            for rs in &rstore {
                if !rs.cols.iter().any(|c| c.dirty) {
                    continue;
                }
                let cur_rels = rcur.as_ref().map_or(rels_sexp, |h| h.get());
                let rel_obj = elt(cur_rels, rs.rel_i);
                let edges0 = elt(rel_obj, rs.edges_i);
                let mut e2: Option<H> = None;
                for c in rs.cols.iter().filter(|c| c.dirty) {
                    let base = e2.as_ref().map_or(edges0, |h| h.get());
                    let mut hold = OwnedListSexp::new(1, false)?;
                    hold.set_value(0, expr::to_r(&c.vals, rs.nrows)?)?;
                    e2 = Some(set_named(base, c.name, elt(hold.inner(), 0))?);
                }
                if let Some(e2) = e2 {
                    let rel2 = with_elt(rel_obj, rs.edges_i, e2.get(), blank)?;
                    rcur = Some(with_elt(cur_rels, rs.rel_i, rel2.get(), blank)?);
                }
            }
            if let Some(rcur) = rcur {
                let base = st_cur.as_ref().map_or(st, |h| h.get());
                st_cur = Some(with_elt(base, ri, rcur.get(), blank)?);
            }
        }
    }
    match st_cur {
        Some(h) => Ok(Some(h)),
        None => Ok(Some(keep(st)?)),
    }
}
