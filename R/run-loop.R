# The Rust-driven run (full-Rust stages 1-2; PLAN.md "Full-Rust plan"). The tick
# loop runs in Rust (`RunLoop`, src/rust/src/runloop.rs), which holds the run's
# `state` for the whole run and runs native steps on it without any R code; the R
# engine is called back for every other step (one callback per run of consecutive
# R steps, `seg`), for the book-keeping between ticks (`tick`) and to compile a
# native step for the state's schema (`prep`). A native step that declines at run
# time is replayed on the R path from the state and `.Random.seed` it started from.
#
# The R engine stays the reference: "both" mode runs the same native executor
# (`rs_native_exec()`, kernel `rk_native()`) step by step against it from
# [run_once_rust()]; this loop is checked by its results being identical to the R
# engine's. Keep in step with [run_once()] (decision D12: R first, Rust follows).

.session_tok <- new.env(parent = emptyenv())

rl_go_plan <- function(go, kernels) {
  cache <- go$.cache
  steps_src <- go$steps
  if (!is.null(cache) && identical(cache$kernels, kernels) &&
      identical(cache$steps_src, steps_src)) {
    return(cache$plan)
  }
  steps <- plan_steps(steps_src)
  flat <- rl_flatten(steps)
  fsteps <- flat$steps
  top_at <- flat$at
  kinds <- flat$kinds
  leaf <- kinds == 0L
  leaf_steps <- fsteps[leaf]
  has <- any(vapply(leaf_steps, function(s) {
    k <- kernels[[class(s)[[1]]]]
    !is.null(k) && (kernel_can(k, s) || rl_direct_ok(s))
  }, NA))
  kinds[leaf] <- vapply(leaf_steps, rl_kind, 0L, kernels = kernels)
  native <- has && any(kinds[leaf] > 0L)
  plan <- list(steps = fsteps, top_at = top_at, kinds = kinds, has = has, native = native)
  if (!is.null(cache)) {
    cache$kernels <- kernels
    cache$steps_src <- steps_src
    cache$plan <- plan
    cache$loop <- NULL
    cache$loop_key <- NULL
    cache$r_schema <- NULL
  }
  plan
}

#' [run_once()] with the tick loop in Rust
#' @noRd
run_once_loop <- function(model, go, ticks, seed, keep, measures, checks = NULL,
                          bar = NULL, until = NULL, record = "all",
                          kernels = active_kernels("rust")) {
  if (!is.null(seed)) local_seed(seed)
  n_ag <- n_agents.abm_model(model)
  reset_run_envs(n_ag)
  state <- init_run_state(model, n_ag, tick = 0L)

  has_m <- length(measures) > 0L
  has_c <- length(checks) > 0L
  has_u <- !is.null(until)

  global_log <- vector("list", ticks + 1L)
  measure_log <- if (has_m) vector("list", ticks + 1L) else NULL
  # built lazily only if stacking falls back to R or zero rows are recorded
  # (kept on the cache: a sweep recording only globals would build it every run)
  empty_fn <- function() {
    none <- lapply(model$groups, vctrs::vec_slice, 0L)
    if (is.null(cache$none) || !identical(cache$none, none)) {
      out <- rl_population(list(snapshot(list(groups = none), 0L)))
      if (is.null(cache)) return(out)
      cache$none <- none
      cache$empty <- out
    }
    cache$empty
  }
  # the recorded ticks' groups (zero copy), stacked once after the run (FR9b)
  slog <- vector("list", ticks + 1L)
  if (keep[[1]]) slog[[1]] <- state$groups
  global_log[[1]] <- global_cells(state, 0L)
  state0_globals <- state$globals
  cache <- go$.cache
  measure_reads <- if (!has_m) NULL else if (identical(cache$reads_of, measures)) cache$reads else read_vars(measures)
  if (has_m && !is.null(cache)) {
    cache$reads_of <- measures
    cache$reads <- measure_reads
  }
  if (has_m) measure_log[[1]] <- measure_row(measures, state, 0L, measure_reads)
  if (has_c) check_row(checks, state, 0L)

  # `abm_repeat()` blocks flattened: cached on `go$.cache` across runs with the
  # same kernels, guarded by `in_use` so re-entrant runs get fresh plans & RunLoop
  gp <- rl_go_plan(go, kernels)
  steps <- gp$steps
  top_at <- gp$top_at
  kinds <- gp$kinds
  use_cache <- !is.null(cache) && !isTRUE(cache$in_use)
  if (use_cache) {
    cache$in_use <- TRUE
    on.exit(cache$in_use <- FALSE, add = TRUE)
    # a helper compiled into a rule or a measure was defined anew: compile again
    if (!rx_fns_same(cache$fns)) cache$r_schema <- cache$tick_key <- cache$loop <- NULL
    r_schema <- list(lapply(model$groups, names), names(model$globals),
                     model$lattice$on, length(model$relations))
    if (!identical(cache$r_schema, r_schema)) {
      for (s in steps) {
        p <- .subset2(s, "plan")
        if (!is.null(p) && length(p) > 0L) rm(list = ls(p, all.names = TRUE), envir = p)
      }
      cache$r_schema <- r_schema
      cache$mnat_key <- NULL
    }
  } else {
    steps <- plan_steps(steps)
  }

  check_reads <- if (has_c) read_vars(checks)
  measure_plan <- if (has_m) new.env(parent = emptyenv())
  # the measures the native program takes; the others R evaluates at a tick the
  # loop closes natively (`mrest`), in their order (native ones neither draw,
  # warn nor fail: they decline, and R then evaluates them all)
  mnat_key <- list(measures, checks, ticks < 3)
  mnat <- if (!has_m) logical() else if (use_cache && identical(cache$mnat_key, mnat_key)) cache$mnat else
    rl_measures_native(measures, checks, model, ticks)
  if (use_cache) {
    cache$mnat_key <- mnat_key
    cache$mnat <- mnat
  }
  mrest <- if (has_m) measures[!mnat] else list()
  mrest_reads <- if (length(mrest)) read_vars(mrest)
  mrest_plan <- if (length(mrest)) new.env(parent = emptyenv())
  mrest_log <- if (length(mrest)) vector("list", ticks + 1L)
  check_plan <- if (has_c) new.env(parent = emptyenv())
  # the step running in R, and the frame whose `st` is the state it started from
  # (read only when reporting an error: a second reference to the state would
  # make every R step copy what it changes instead of changing it in place)
  at <- 0L
  frame <- NULL

  # the state is bound in `ctx` only: the callbacks take it out while they work on
  # it, so the R engine's steps change it in place, as under run_once()
  ctx <- new.env(parent = emptyenv())
  r_steps <- vector("list", length(steps))
  # (compiled once per session, not per run)
  helpers <- if (use_cache) cache$helpers
  if (!rlang::is_reference(helpers$tok, .session_tok)) {
    helpers <- new.env(parent = emptyenv())
    helpers$tok <- .session_tok
    if (use_cache) cache$helpers <- helpers
  }
  seg <- function(i, j, restore) {
    st <- ctx$st
    ctx$st <- NULL
    # `.Random.seed` as the loop bound it before the native attempt that declined
    if (restore) rng_set(ctx$saved)
    frame <<- environment()
    for (k in i:j) {
      at <<- k
      # (its own functions with loops run natively: [fn_native()])
      if (is.null(r_steps[[k]])) r_steps[[k]] <<- fn_step(steps[[k]], helpers)
      st <- run_step(r_steps[[k]], st)
    }
    at <<- 0L
    ctx$st <- st
    st
  }
  tick <- function(done, nxt) {
    if (done < 0L) {
      t <- -done
      .run_ctx$tick <- as.integer(t)
      if (length(mrest)) {
        mrest_log[[t + 1L]] <<- measure_row(mrest, ctx$st, t, mrest_reads, mrest_plan)
      }
      if (!is.null(bar)) cli::cli_progress_update(id = bar)
      return(NULL)
    }
    st <- ctx$st
    ctx$st <- NULL
    if (done > 0L) {
      t <- done
      .run_ctx$tick <- as.integer(t)
      # (a recorded tick's groups are logged by the loop itself, into `slog`)
      global_log[[t + 1L]] <<- global_cells(st, t)
      if (!is.null(measure_log)) {
        measure_log[[t + 1L]] <<- measure_row(measures, st, t, measure_reads, measure_plan)
      }
      if (has_c) check_row(checks, st, t, check_reads, check_plan)
      if (!is.null(bar)) cli::cli_progress_update(id = bar)
    }
    if (nxt > 0L) {
      st$match <- NULL
      st$tick <- nxt
      .run_ctx$tick <- as.integer(nxt)
    }
    ctx$st <- st
    st
  }
  # (-i: step i, whose native plan keeps declining, for R to evaluate its rules)
  prep <- function(i) if (i < 0L) rl_prep_direct(steps[[-i]], ctx$st) else rl_prep(steps[[i]], ctx$st, i)
  # a block's `until` after a pass ([repeat_until()]), or k == 0 for run-level `until`
  until_reads <- if (has_u) read_vars(list(until))
  until_plan <- if (has_u) new.env(parent = emptyenv())
  until_cb <- function(k) {
    if (k == 0L) {
      t <- as.integer(ctx$st$tick)
      .run_ctx$tick <- t
      return(until_met(until, ctx$st, t, until_reads, until_plan))
    }
    at <<- k
    frame <<- ctx
    out <- repeat_until(steps[[k]], ctx$st)
    at <<- 0L
    out
  }
  # (no longer called: the loop binds `.Random.seed` as `ctx$saved` itself)
  rng <- function() NULL

  loop_key <- list(kernels, RNGkind(), .bound$on)
  pid <- Sys.getpid()
  reuse <- use_cache && !is.null(cache$loop) &&
    rlang::is_reference(cache$tok, .session_tok) &&
    identical(cache$loop_key, loop_key) && identical(cache$pid, pid)
  # a kept loop keeps its compiled measures, checks and `until` while they are the same
  tick_key <- list(measures[mnat], checks, until)
  same_measures <- reuse && identical(cache$tick_key, tick_key)
  if (use_cache && !same_measures) {
    cache$fns <- unlist(lapply(c(steps, lapply(list(measures, checks, if (has_u) list(until = until)), rl_tick_step)),
                               rl_step_fns), recursive = FALSE)
  }
  if (use_cache) cache$tick_key <- tick_key
  # measures (1), checks (2), and run-level until (3) compiled as value-only global programs (FR9b)
  if (has_m || has_c || has_u) {
    tick_steps <- if (same_measures) cache$tick_steps else
      list(if (has_m && any(mnat)) rl_tick_step(measures[mnat]),
           if (has_c) rl_tick_step(checks),
           if (has_u) rl_tick_step(list(until = until)))
    if (use_cache) cache$tick_steps <- tick_steps
    mprep <- function(k) rl_prep_tick(tick_steps[[k]], ctx$st)
  } else {
    mprep <- function(k) FALSE
  }
  lp <- if (reuse) {
    # (`.subset2()`: `$` on a classed environment looks for a method first)
    .subset2(cache$loop, "rebind")(prep, seg, tick, ctx, mprep, until_cb, same_measures)
    cache$loop
  } else {
    obj <- RunLoop$new(kinds, prep, seg, tick, rng, ctx, mprep, until_cb)
    if (use_cache) {
      cache$loop <- obj
      cache$loop_key <- loop_key
      cache$pid <- pid
      cache$tok <- .session_tok
    }
    obj
  }
  # the ticks whose book-keeping needs R; the loop logs the others' globals into
  # `glog` itself (FR9) and they are turned into rows below
  # (measures and checks too, when they compile; a tick whose native ones
  # decline or whose check fails is closed by the R callback instead)
  need <- rep(FALSE, ticks + 1L)
  glog <- vector("list", ticks + 1L)
  mlog <- vector("list", ticks + 1L)
  if (has_m && ticks > 0L && all(mnat) && !length(mrest)) {
    mlog[[1L]] <- stats::setNames(unclass(measure_log[[1L]])[-1L], names(measures))
  }
  has <- c(has_m, has_c, has_u,
           identical(record, "globals"), length(mrest) > 0L || !is.null(bar),
           identical(rng_resolve(), "fast"))
  logs <- list(glog, mlog, slog)
  keep_arg <- if (is.logical(keep) && length(keep) == ticks + 1L) keep else rep_len(as.logical(keep), ticks + 1L)
  state <- withCallingHandlers(.subset2(lp, "run")(state, ticks, need, has, keep_arg, logs), error = function(e) {
    # a fault in the Rust loop itself: classed as rust_call() does
    if (startsWith(conditionMessage(e), "tidyABM-rust-")) rust_call(stop(e))
    # (a rule the loop evaluates itself: [rl_direct_rule()])
    if (at == 0L && !is.null(ctx$at)) {
      at <<- ctx$at
      frame <<- ctx
    }
    if (at == 0L || inherits(e, "tidyABM_error")) return()
    # a step inside a block is reported as [run_repeat()] reports it
    rethrow_step_error(e, steps[[at]], get("st", envir = frame),
                       if (is.na(top_at[[at]])) NULL else top_at[[at]])
  })
  .rl_last$stats <- .subset2(lp, "stats")()
  if (nzchar(Sys.getenv("TIDYABM_RUST_TIMING"))) .rl_last$times <- lp$times()
  ran_ticks <- if (ticks == 0L) 0L else as.integer(state$tick %||% ticks)
  if (ran_ticks < ticks) {
    klen <- seq_len(ran_ticks + 1L)
    glog <- logs[[1]][klen]
    mlog <- logs[[2]][klen]
    slog <- logs[[3]][klen]
    global_log <- global_log[klen]
    if (has_m) measure_log <- measure_log[klen]
    need <- need[klen]
  } else {
    glog <- logs[[1]]
    mlog <- logs[[2]]
    slog <- logs[[3]]
  }
  # globals: every tick closed natively with one-value bare globals of the same
  # names is one column per global ([global_table()]'s fast path, without a row
  # per tick); anything else goes through [global_cells()] and [global_table()]
  globals_tbl <- rl_globals_fast(glog, global_log, state0_globals)
  # every tick closed natively, every measure native: their rows as they stand
  rows_ready <- !is.null(globals_tbl) && all(mnat)
  measures_tbl <- if (rows_ready && has_m && ran_ticks > 0L && is.null(mlog[[2L]]) && !is.null(mlog[[1L]])) {
    new_tbl(c(list(tick = seq.int(0L, ran_ticks)), mlog[[1L]]), ran_ticks + 1L)
  }
  if (rows_ready && has_m && is.null(measures_tbl)) measure_log[-1L] <- mlog[-1L]
  if (!rows_ready && has_m && ran_ticks > 0L && is.null(mlog[[2L]]) && !is.null(mlog[[1L]])) {
    # the measures came back as columns, but the globals did not: back to rows
    cols <- mlog[[1L]]
    mlog <- lapply(seq_len(ran_ticks + 1L), function(i) lapply(cols, `[`, i))
  }
  for (i in if (!rows_ready) (function(w) w[w != 1L])(which(!need))) {
    # closed natively (else the R callback has filled the logs)
    if (!is.null(global_log[[i]])) next
    if (is.null(globals_tbl)) global_log[[i]] <- global_cells(list(globals = glog[[i]]), i - 1L)
    if (has_m) {
      vals <- vector("list", length(measures))
      vals[mnat] <- as.list(mlog[[i]])
      if (length(mrest)) vals[!mnat] <- unclass(mrest_log[[i]])[-1L]
      measure_log[[i]] <- vals
    }
  }

  list(
    population = rl_stack(slog, empty_fn),
    globals    = globals_tbl %||% global_table(global_log),
    measures   = measures_tbl %||% if (is.null(measure_log)) NULL else rl_measures_table(measure_log, names(measures)),
    network    = strip_draws(state$edges),
    relations  = relation_tables(state$relations),
    ticks      = ran_ticks
  )
}

# The steps with every `abm_repeat()` block flattened: the block's steps between
# a begin marker (kind -1) and an end marker (kind -(2 + 2 * max + has_until)),
# both the repeat step itself; `at` the go block position of a top-level step
# (`NA` inside a block), `kinds` 0 for an ordinary step. A block whose `max` the
# encoding cannot hold stays one R step.
rl_flatten <- function(steps, top = TRUE) {
  has_block <- function(s) inherits(s, "abm_repeat") || (inherits(s, "abm_match") && !is.null(s$steps))
  if (top && !any(vapply(steps, has_block, NA))) {
    return(list(steps = steps, at = seq_along(steps), kinds = integer(length(steps))))
  }
  out <- list()
  at <- integer()
  kinds <- integer()
  for (i in seq_along(steps)) {
    s <- steps[[i]]
    pos <- if (top) i else NA_integer_
    if (inherits(s, "abm_repeat") && s$max <= 1e8) {
      inner <- rl_flatten(s$steps, top = FALSE)
      out <- c(out, list(s), inner$steps, list(s))
      at <- c(at, pos, inner$at, pos)
      kinds <- c(kinds, -1L, inner$kinds,
                 -(2L + 2L * as.integer(s$max) + as.integer(!is.null(s$until))))
    } else if (inherits(s, "abm_match") && !is.null(s$steps)) {
      # Scoped match block: save outer match (-1), run bare match + child steps,
      # restore outer match after 1 pass (-4 = -(2 + 2*1 + 0)).
      bare_m <- s
      bare_m$steps <- NULL
      inner <- rl_flatten(s$steps, top = FALSE)
      out <- c(out, list(s), list(bare_m), inner$steps, list(s))
      at <- c(at, pos, pos, inner$at, pos)
      kinds <- c(kinds, -1L, 0L, inner$kinds, -4L)
    } else {
      out <- c(out, list(s))
      at <- c(at, pos)
      kinds <- c(kinds, 0L)
    }
  }
  list(steps = out, at = at, kinds = kinds)
}

# the helpers compiled into a step's rules, or into a block's `until`
rl_step_fns <- function(s) {
  if (!is.null(s$until)) s <- rl_tick_step(list(until = s$until))
  if (inherits(s, c("abm_rules", "abm_global"))) {
    c(unlist(lapply(rx_rules(s), function(cp) if (!is_rx_no(cp)) cp$fns), recursive = FALSE),
      if (rl_direct_ok(s)) unlist(lapply(s$rules, function(r) rl_reached_fns(rlang::quo_get_expr(r$quo), rlang::quo_get_env(r$quo))), FALSE))
  }
}

# measures or checks as an `abm_global()`-like step the loop compiles into a
# value-only program; `NULL` when there are none
rl_tick_step <- function(quos) {
  if (!length(quos)) return(NULL)
  structure(list(rules = lapply(names(quos), function(nm) list(target = nm, quo = quos[[nm]])),
                 by = NULL, plan = new.env(parent = emptyenv())),
            class = c("abm_global", "abm_step"))
}

# the measures a value-only program can take: compiled, and no draw (R would
# draw again when it takes over a tick). The native ones and the checks run
# before the R ones, so a native measure after the first R one that reads a
# name of its formula's environment (an R measure may change it: `k <<- k + 1`)
# stays in R, and such a check leaves every measure to R. A global or a column
# of the model hides the environment's name (as the data mask does). A mix
# costs about 70 us a run to set up and saves about that per tick: in a run of
# one or two ticks (a wide sweep) R takes them all.
rl_measures_native <- function(measures, checks = NULL, model = NULL, ticks = Inf) {
  if (!length(measures)) return(logical())
  cps <- rx_rules(rl_tick_step(measures))
  nat <- vapply(cps, function(cp) {
    !is_rx_no(cp) && !any(rx_draw_heads %in% cp$heads)
  }, NA)
  if (all(nat)) return(nat)
  if (ticks < 3) return(nat & FALSE)
  masked <- c(names(model$globals), model_columns(model$groups))
  outer <- function(q, cp) {
    !is_rx_no(cp) && any(vapply(setdiff(cp$syms, masked), exists, NA,
                                envir = rlang::quo_get_env(q)))
  }
  for (i in which(nat & seq_along(nat) > which(!nat)[[1]])) {
    if (outer(measures[[i]], cps[[i]])) nat[[i]] <- FALSE
  }
  ccps <- if (length(checks)) rx_rules(rl_tick_step(checks))
  for (i in seq_along(checks)) if (outer(checks[[i]], ccps[[i]])) return(nat & FALSE)
  nat
}

# the measures table from the per-tick rows (a one-row tibble from
# [measure_row()], or the values of a tick closed natively): one column per
# measure when every value is a bare atomic value of length 1, of one type per
# measure (what `dplyr::bind_rows()` of the rows gives), else the rows bound
rl_measures_table <- function(rows, nms) {
  rows <- lapply(rows, function(r) if (inherits(r, "tbl_df")) unclass(r)[-1L] else r)
  n <- length(rows)
  if (!anyDuplicated(nms) && !"tick" %in% nms) {
    cols <- rs_stack_values(rows, FALSE)
    if (length(cols) == length(nms) && !any(vapply(cols, is.null, NA))) {
      names(cols) <- nms
      return(new_tbl(c(list(tick = seq.int(0L, n - 1L)), cols), n))
    }
  }
  dplyr::bind_rows(lapply(seq_len(n), function(i) {
    tibble::new_tibble(c(list(tick = i - 1L), stats::setNames(rows[[i]], nms)), nrow = 1L)
  }))
}

# a block's `until` as a value-only program ([repeat_until()]'s stacked
# columns and globals; anything the program does not take, a match column for
# one, leaves it to the R callback)
rl_prep_until <- function(step, state) {
  if (is.null(step$until)) return(FALSE)
  rl_prep_tick(rl_tick_step(list(until = step$until)), state)
}

# a measure/check program for this schema: `FALSE` never (none, or a formula
# that draws: the R callback would draw again when it takes over a tick)
rl_prep_tick <- function(step, state) {
  if (is.null(step)) return(FALSE)
  heads <- unique(unlist(lapply(rx_rules(step), function(cp) if (!is_rx_no(cp)) cp$heads)))
  if (any(rx_draw_heads %in% heads)) return(FALSE)
  rl_prep_global(step, state, mode = "values")
}

# [global_table()] of the per-tick rows, built straight from the globals lists
# when every tick after 0 was closed natively (`global_log[-1]` empty), all ticks
# have the same names in the same order, and each global is, at every tick, either
# one bare atomic value (concatenated: of one type, or numbers and logicals, which
# `bind_rows()` promotes as `unlist()` does), a bare list of one, or a value
# [global_cells()] puts in a list cell (a list column); `NULL` otherwise
rl_globals_fast <- function(glog, global_log, g0) {
  n <- length(glog)
  if (n < 2L || any(lengths(global_log[-1L]))) return(NULL)
  if (is.null(glog[[2L]]) && !is.null(glog[[1L]])) {
    return(new_tbl(c(list(tick = seq.int(0L, n - 1L)), glog[[1L]]), n))
  }
  if (!length(g0) && !any(lengths(glog))) return(new_tbl(list(tick = seq.int(0L, n - 1L)), n))
  rows <- c(list(g0), glog[-1L])
  nms <- names(g0)
  if (!length(nms) || anyDuplicated(nms) || anyNA(nms) || !all(nzchar(nms)) ||
      "tick" %in% nms) return(NULL)
  # the globals of one bare value of one type at every tick; `NULL` for another
  cols <- rs_stack_values(rows, TRUE)
  if (is.null(cols)) return(NULL)
  for (k in which(vapply(cols, is.null, NA))) {
    v <- lapply(rows, .subset2, nms[[k]])
    one <- lengths(v) == 1L
    if (any(one)) one[one] <- vapply(lapply(v[one], dim), is.null, NA)
    cols[[k]] <- if (!any(one)) v
                 else if (!all(one) || any(lengths(lapply(v, attributes)))) return(NULL)
                 else if (all(vapply(v, is.list, NA))) lapply(v, .subset2, 1L)
                 # (a count set to `0` that a rule makes an integer)
                 else if (all(vapply(v, typeof, "") %in% c("logical", "integer", "double"))) unlist(v)
                 else return(NULL)
  }
  names(cols) <- nms
  new_tbl(c(list(tick = seq.int(0L, n - 1L)), cols), n)
}

# the recorded ticks: stacked in Rust when every column is a bare vector of one
# type throughout, else R's own snapshots stacked by R
rl_stack <- function(slog, empty) {
  s1 <- slog[[1L]]
  if (!is.null(s1) && length(s1) >= 3L && is.integer(s1[[1L]]) &&
      identical(names(s1)[[1L]], "tick")) {
    return(new_tbl(s1, length(s1[[1L]])))
  }
  kept <- which(lengths(slog) > 0L)
  if (!length(kept)) return(empty())
  cols <- rs_stack_ticks(slog[kept], as.integer(kept - 1L))
  if (!is.null(cols)) return(new_tbl(cols, length(cols[[1]])))
  rl_population(lapply(kept, function(i) snapshot(list(groups = slog[[i]]), i - 1L)))
}

# the recorded ticks stacked, `tick`, `.id` and `.group` first, as run_once() does
rl_population <- function(snapshots) {
  population <- dplyr::bind_rows(snapshots)
  front_cols(population, c("tick", ".id", ".group"), vctrs::vec_size(population))
}

# the last loop's counters (native steps run, declined, compiled; R callbacks),
# for tests and coverage reports
.rl_last <- new.env(parent = emptyenv())

#' A step's native kind for the loop: 0 the R path, else the registry's `native`
#' @noRd
rl_kind <- function(step, kernels) {
  k <- kernels[[class(step)[[1]]]]
  if (is.null(k$native)) return(0L)
  if (!kernel_can(k, step)) return(if (rl_direct_ok(step)) as.integer(k$native) else 0L)
  # a `within` neighbourhood is compiled per schema only (5); a network one also
  # per edge set and agent count (3)
  if (inherits(step, "abm_neighbours") && !is.null(step$within)) return(5L)
  if (inherits(step, "abm_neighbours") && !is.null(step$where)) return(6L)
  if (inherits(step, "abm_match")) return(7L)
  if (inherits(step, "abm_death")) return(8L)
  if (inherits(step, "abm_birth")) return(9L)
  if (inherits(step, "abm_move")) return(10L)
  if (inherits(step, "abm_tell")) return(11L)
  if (inherits(step, "abm_sequential")) return(12L)
  if (inherits(step, "abm_global") && !is.null(step$by)) return(13L)
  if (inherits(step, "abm_draw")) return(16L)
  if (inherits(step, c("abm_link", "abm_unlink"))) return(18L)
  if (inherits(step, "abm_pairs")) return(19L)
  if (inherits(step, "abm_neighbours") && is.null(step$within) && is.null(step$where)) {
    sh <- planned(step, "rl_nbshapes", rl_nb_shapes(step))
    if (is.null(sh)) return(17L)
    if (isTRUE(sh[[1]]$fn %in% c("any", "all"))) return(15L)
  }
  as.integer(k$native)
}

#' Compile a native step for `state`'s schema: a descriptor for
#' `rs_native_exec()` / `RunLoop`, `NULL` (the R path for this schema) or `FALSE`
#' (never native)
#' @noRd
rl_prep <- function(step, state, slot = NULL) {
  switch(class(step)[[1]],
         abm_pairs = rl_prep_memo(step, state, slot, rl_prep_pairs),
         abm_link = ,
         abm_unlink = rl_prep_memo(step, state, slot, rl_prep_link),
         abm_draw = rl_prep_memo(step, state, slot, rl_prep_draw),
         abm_match = rl_prep_memo(step, state, slot, rl_prep_match),
         abm_death = rl_prep_memo(step, state, slot, rl_prep_death),
         abm_birth = rl_prep_memo(step, state, slot, rl_prep_birth),
         abm_move = rl_prep_memo(step, state, slot, rl_prep_move),
         abm_tell = rl_prep_memo(step, state, slot, rl_prep_tell),
         abm_sequential = rl_prep_memo(step, state, slot, rl_prep_seq),
         abm_repeat = rl_prep_memo(step, state, slot, rl_prep_until),
         abm_global = rl_prep_memo(step, state, slot,
                                   if (is.null(step$by)) rl_prep_global else rl_prep_global_by),
         abm_neighbours = rl_prep_neighbours(step, state, slot),
         rl_prep_memo(step, state, slot, rl_prep_rules))
}

# Mirror of [resolve_topology_edges()] returning `NULL` instead of aborting
rl_topo_spec <- function(via, state) {
  has_net <- !is.null(state$edges)
  has_sp <- !is.null(state$space_edges)
  if (!is.null(via)) {
    if (identical(via, "space")) {
      if (has_sp) return(list(efield = "space_edges", cname = "space_nb_cache"))
      if (!is.null(state$lattice) && has_net) return(list(efield = "edges", cname = "nb_cache"))
      return(NULL)
    }
    if (has_net && (is.null(state$lattice) || has_sp)) {
      return(list(efield = "edges", cname = "nb_cache"))
    }
    return(NULL)
  }
  if (has_net && has_sp) return(NULL)
  if (has_sp) list(efield = "space_edges", cname = "space_nb_cache")
  else if (has_net) list(efield = "edges", cname = "nb_cache")
  else NULL
}

# Validate scalar atomic bare `.default` for native `abm_neighbours()`
rl_nb_default_ok <- function(def) {
  is.null(def) || (is.atomic(def) && length(def) == 1L && is.null(attributes(def)) &&
                     typeof(def) %in% c("logical", "integer", "double", "character"))
}

# A rules/global descriptor depends on the step and the state's names only (and
# on what decides which functions its names find), so the loop keeps the last one
# per step position (`slot`) for the session: the runs of a sweep over one go
# block compile each step once, and a go block built afresh per run replaces the
# entry rather than piling them up
rl_prep_memo <- function(step, state, slot, f) {
  if (is.null(slot)) return(f(step, state))
  key <- paste0("d", slot)
  topo <- if (inherits(step, c("abm_neighbours", "abm_draw", "abm_tell"))) {
    rl_topo_spec(step$via, state)
  }
  # the world's geometry by value: a plan holds its dims and torus (a cached one
  # from a world of other dims measured `.dist` with those)
  geo <- list(state$space, state$lattice[c("type", "dims", "torus", "diagonals", "on")])
  sk <- list(geo, schema_key(state), Filter(is.function, state$globals), isTRUE(.bound$on),
             RNGkind(), step$by, step$scope, step$via, step$default, rl_step_fns(step),
             if (length(state$relations)) lapply(state$relations, function(r) names(r$edges)),
             if (inherits(step, "abm_neighbours")) {
               list(topo$efield, if (!is.null(topo)) drawn_names(state[[topo$efield]]))
             } else if (inherits(step, "abm_draw")) {
               if (is.null(topo)) FALSE
               else {
                 enms <- names(state[[topo$efield]])
                 list(topo$efield, enms[!startsWith(enms, ".draw_") & !startsWith(enms, ".back_")])
               }
             } else if (inherits(step, "abm_tell") && identical(step$to, "neighbours")) {
               topo$efield
             })
  # a few schemas per step (a run's first tick usually adds columns)
  memo <- .rl_desc[[key]]
  # rules and global steps by their rules (with `.by`/`.scope` in `sk`); any
  # other step by itself without its per-run plan (a match has no rules to tell
  # two steps apart by)
  me <- if (inherits(step, "abm_rules")) list(step$rules, step$when)
        else if (inherits(step, "abm_global")) step$rules
        else unclass(step)[names(step) != "plan"]
  check_lat <- inherits(step, "abm_move") ||
    (inherits(step, "abm_neighbours") && !is.null(step$where))
  same <- function(a, b) (is.null(a) && is.null(b)) || rlang::is_reference(a, b)
  for (hit in memo) {
    # a continuous move's plan holds the run's space (the Rust side checks it)
    if (identical(hit$step, me) && identical(hit$sk, sk) &&
        (!check_lat || (same(hit$lat, state$lattice) && same(hit$space, state$space)))) {
      return(hit$desc)
    }
  }
  desc <- f(step, state)
  assign(key, c(utils::tail(memo, 3L),
                list(list(step = me, sk = sk, lat = if (check_lat) state$lattice,
                          space = if (check_lat) state$space, desc = desc))),
         envir = .rl_desc)
  desc
}
.rl_desc <- new.env(parent = emptyenv())

# Shared compiler helpers for `rl_prep_*` descriptors
rl_unwrap_parens <- function(e) {
  while (is.call(e) && length(e) == 2L && identical(e[[1L]], as.name("("))) e <- e[[2L]]
  e
}

rl_is_excl_self <- function(p) {
  is.call(p) && length(p) == 3L && identical(p[[1L]], as.name("!=")) &&
    ((identical(p[[2L]], as.name(".id")) && identical(p[[3L]], as.name("own_.id"))) ||
     (identical(p[[2L]], as.name("own_.id")) && identical(p[[3L]], as.name(".id"))))
}

rl_parse_agg <- function(e, fns = c("sum", "mean", "any", "all")) {
  if (!rlang::is_call(e) || !rlang::is_symbol(e[[1L]])) return(NULL)
  fn <- rlang::as_string(e[[1L]])
  if (!fn %in% fns) return(NULL)
  args <- as.list(e)[-1L]
  nms <- names(args) %||% rep("", length(args))
  narm <- FALSE
  if (length(args) == 2L && nms[[2L]] == "na.rm" && rlang::is_bool(args[[2L]])) {
    narm <- args[[2L]]
    args <- args[1L]
    nms <- nms[1L]
  }
  if (length(args) != 1L || nzchar(nms[[1L]]) || !is_elementwise(args[[1L]])) return(NULL)
  list(fn = fn, narm = narm, expr = args[[1L]])
}

rl_build_rel_spec <- function(rel_all, relations, check_targets = character()) {
  hits <- lapply(rel_all, resolve_relation_name, relations = relations)
  for (k in seq_along(rel_all)) {
    if (rel_all[[k]] %in% check_targets) {
      h <- hits[[k]]
      if (is.null(h$col) || !h$col %in% names(relations[[h$rel]]$edges)) return(NULL)
    }
  }
  list(
    names = rel_all,
    rel   = vapply(hits, `[[`, "", "rel"),
    col   = vapply(hits, function(h) h$col %||% "", ""),
    back  = vapply(hits, function(h) isTRUE(h$back), NA)
  )
}

rl_aux_names <- function(step, state, quos, fake = step, cols = model_columns(state$groups),
                         check_partner = TRUE, use_step_flag = FALSE, memo_mnames = FALSE) {
  needs_aux <- (if (use_step_flag) (step$uses_match %||% planned(step, "uses_match", reads_match(quos)))
                else planned(step, "uses_match", reads_match(quos))) ||
    length(planned(step, "cvars", cell_vars(quos))) > 0L
  if (!needs_aux) return(character())
  mnames <- if (memo_mnames) planned(step, "rx_mnames", rx_match_names(fake)) else rx_match_names(fake)
  if (is.null(mnames)) return(NULL)
  if (check_partner) {
    pcols <- sub("^partner_", "", mnames[startsWith(mnames, "partner_")])
    if (!all(pcols %in% cols)) return(NULL)
  }
  ccols <- sub("^cell_", "", mnames[startsWith(mnames, "cell_")])
  if (length(ccols) && (is.null(state$lattice$on) ||
      !state$lattice$on %in% names(state$groups) ||
      !all(ccols %in% names(state$groups[[state$lattice$on]])))) {
    return(NULL)
  }
  mnames
}

rl_prog_entry <- function(exprs, comp, syms, src, cols = NULL, name = "",
                          targets = character()) {
  o <- order(src)
  cols <- if (is.null(cols)) syms[o] else cols[o]
  syms <- syms[o]; src <- src[o]
  prog_ptr <- if (length(exprs)) {
    rx_new_program(exprs, syms, rep(-1L, length(exprs)),
                   lapply(comp, function(cp) rx_bind(cp$ir, syms)))$.ptr
  } else NULL
  list(entry = list(name = name, prog = prog_ptr, cols = cols[src == 1L],
                    globs = syms[src == 2L], targets = targets,
                    scope = syms[src == 3L], ew = FALSE),
       o = o, src = src, syms = syms)
}

rl_prep_rules <- function(step, state) {
  if (!is.null(step$by)) return(rl_prep_rules_by(step, state))
  out <- rl_prep_rules_native(step, state)
  if (is.list(out)) out else rl_prep_direct(step, state) %||% out
}

# the model's own functions `e` can reach, as `list(name, where found, function)`
# shortcut: only functions reached by name, extend it if a model keeps functions that
# read `parent.frame()` in a list
rl_reached_fns <- function(e, env) {
  out <- list()
  walk <- function(e, env) {
    for (nm in unique(direct_names(e))) {
      f <- get0(nm, envir = env, mode = "function")
      if (typeof(f) != "closure" || isNamespace(environment(f)) ||
          any(vapply(out, function(o) identical(o[[3L]], f), NA))) next
      out[[length(out) + 1L]] <<- list(nm, env, f)
      # (a call holding the defaults and the body)
      walk(as.call(c(quote(`{`), formals(f), body(f))), environment(f))
    }
  }
  walk(e, env)
  out
}

# `all.names()` without the elements `$` names (`m[[1]]$pick` calls no `pick()`),
# and with the names in the defaults of a function written in `e`
direct_names <- function(e) {
  if (!is.call(e) && !is.pairlist(e)) return(all.names(e))
  if (identical(e[[1]], quote(`$`))) return(c("$", direct_names(e[[2]])))
  unlist(lapply(as.list(e), function(x) if (!missing(x)) direct_names(x)))
}

# can the loop evaluate every rule of this step in R itself, without the R
# engine's step ([rl_direct_rule()])? Decided from the formulas alone
rl_direct_ok <- function(step) {
  if (!inherits(step, c("abm_rules", "abm_global")) || !is.null(step$by)) return(FALSE)
  # (a value for some of the rows may have to be worked out again by the engine)
  no_fns <- c(direct_fn_blocked, if (!is.null(step$when)) c("<<-", "assign"))
  planned(step, "rl_direct_ok", (is.null(step$when) || !is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$when)))) &&
                                all(vapply(step$rules, function(r) {
    e <- rlang::quo_get_expr(r$quo)
    nms <- direct_names(e)
    r$target != ".cell" && !startsWith(r$target, "partner_") &&
      !any(direct_blocked %in% nms) && !("n" %in% nms && any(c("::", ":::") %in% nms)) &&
      !any(startsWith(nms, "partner_") | startsWith(nms, "own_") | startsWith(nms, "cell_")) &&
      !any(vapply(rl_reached_fns(e, rlang::quo_get_env(r$quo)), function(f) {
        any(no_fns %in% direct_names(as.call(c(quote(`{`), formals(f[[3L]]), body(f[[3L]])))))
      }, NA))
  }, NA)))
}

# Rule `r` for the loop to evaluate (`eval_direct()`): the expression, the
# environment it is written in, and which of the names in it are columns (of
# `cols`) and globals, bound in a new scope over that environment each time.
# `NULL` for a name the engine's nested scopes and that flat one resolve apart
rl_direct_rule <- function(r, cols, globals) {
  e <- rlang::quo_get_expr(r$quo)
  env <- rlang::quo_get_env(r$quo)
  nms <- unique(direct_names(e))
  if (any(c("n", "%in%", "==", ".tick") %in% c(cols, names(globals)))) return(NULL)
  cs <- nms[nms %in% cols]
  gs <- setdiff(nms[nms %in% names(globals)], cs)
  if (any(vapply(globals[nms[nms %in% names(globals)]], is.function, NA))) return(NULL)
  if ("%in%" %in% nms) env <- list2env(list(`%in%` = in_rowwise), parent = env)
  list(expr = e, env = env, cols = cs, col_syms = lapply(cs, as.name),
       globs = gs, glob_syms = lapply(gs, as.name),
       n = if ("n" %in% nms) list(quote(n), direct_n),
       tick = if (".tick" %in% nms) quote(.tick), fix = direct_column, fix_global = direct_global)
}
direct_n <- function(n) {
  force(n)
  function() n
}
# a value with attributes as [assign_rule()] writes it into a whole column, and
# as [run_global()] keeps it (in a list); `NULL`: one of the wrong size
direct_column <- function(value, n) {
  size <- vctrs::vec_size(value)
  if (size != n && size != 1L) return(NULL)
  if (!is.list(value) && !is.matrix(value) && !is.null(names(value))) value <- unname(value)
  if (size == 1L) vctrs::vec_rep(value, n) else value
}
direct_global <- function(value) {
  if (length(value) != 1L) return(NULL)
  list(if (!is.list(value) && !is.null(names(value))) unname(value) else value)
}
.rl_helpers <- new.env(parent = emptyenv())
# the step's rules with the model's functions run natively ([fn_step()])
rl_direct_rules <- function(step) {
  if (length(.rl_helpers) > 500L) rm(list = ls(.rl_helpers), envir = .rl_helpers)
  fn_step(step, .rl_helpers)$rules
}

# a step whose rules R evaluates, every one from the loop itself; `NULL` when
# the R engine's own step has to run
rl_prep_direct <- function(step, state) {
  if (!rl_direct_ok(step)) return(NULL)
  rules <- rl_direct_rules(step)
  if (inherits(step, "abm_global")) {
    direct <- lapply(rules, rl_direct_rule, model_columns(state$groups), state$globals)
    if (any(vapply(direct, is.null, NA))) return(NULL)
    return(c(list(kind = 2L, scope_match = FALSE,
                  groups = list(list(name = "", prog = rx_new_program(list(), character(), integer(), list())$.ptr,
                                     cols = character(), globs = character(), scope = character(), ew = FALSE,
                                     targets = vapply(step$rules, `[[`, "", "target"), direct = direct))),
             rl_rule_fns(step)))
  }
  if (length(state$relations)) NULL else rl_prep_rules_native(step, state, rules)
}

# the rules each group runs, compiled per group as the R engine routes them, or
# all left for the loop to evaluate in R (`r_rules`, from [rl_direct_rules()])
rl_prep_rules_native <- function(step, state, r_rules = NULL) {
  # A `.cell` write moves agents ([run_step()] re-derives `.x`/`.y`); a
  # `partner_` target writes another agent's row: never native
  if (is.null(r_rules) && !planned(step, "rx_shape", rx_rules_mixed_ok(step))) return(FALSE)
  rel_spec <- NULL
  rel_mnames <- character()
  rel_tg_names <- character()
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names)) {
    all_tg <- vapply(step$rules, `[[`, "", "target")
    all_sy <- unique(c(
      unlist(lapply(step$rules, function(r) all.vars(rlang::quo_get_expr(r$quo))), use.names = FALSE),
      if (!is.null(step$when)) all.vars(rlang::quo_get_expr(step$when))
    ))
    rel_tg <- intersect(all_tg, rel_names)
    rel_rd <- intersect(all_sy, rel_names)
    rel_all <- union(rel_rd, rel_tg)
    if (length(rel_all)) {
      rel_spec <- rl_build_rel_spec(rel_all, state$relations, rel_tg)
      if (is.null(rel_spec)) return(NULL)
      rel_mnames <- rel_rd
      rel_tg_names <- rel_tg
    }
  }
  routes <- if (length(state$groups) > 1L) rule_routes(step, state)
  when_routes <- if (!is.null(step$when) && length(state$groups) > 1L) {
    condition_routes(step, state)
  }
  groups <- list()
  envs <- list()
  compiled <- is.null(r_rules) & !vapply(rx_rules(step), is_rx_no, NA)
  mixed <- FALSE
  quos_all <- c(lapply(step$rules, `[[`, "quo"), if (!is.null(step$when)) list(step$when))
  mnames <- rl_aux_names(step, state, quos_all, use_step_flag = TRUE, memo_mnames = TRUE)
  if (is.null(mnames)) return(NULL)
  mnames <- union(mnames, rel_mnames)
  when_expr <- if (!is.null(step$when)) rlang::quo_get_expr(step$when)
  when_cp <- if (!is.null(when_expr)) rx_compile_memo(when_expr)
  when_env <- if (!is.null(step$when)) rlang::quo_get_env(step$when)
  when_fake <- if (!is.null(step$when)) {
    planned(step, "rx_when_fake",
            rl_fake_rules(list(list(target = ".when", quo = step$when))))
  }
  for (nm in names(state$groups)) {
    todo <- if (length(state$groups) == 1L) step$rules else routes[[nm]]
    if (!length(todo)) next
    if (!is.null(when_routes) && !when_routes[[nm]]) next
    wsafe <- !is.null(when_fake) &&
      rx_when_safe(step$when, when_cp, state$groups[[nm]], state$globals, mnames, rel_names)
    se <- if (wsafe) simplify_group_elig(when_expr, nm)
    if (wsafe && isFALSE(se)) next
    idx <- which(vapply(step$rules, function(r) any(vapply(todo, identical, NA, r)), NA))
    nat <- idx[compiled[idx]]
    if (!length(nat) && is.null(r_rules)) return(NULL)
    p <- if (length(nat)) rx_program(step, nat, names(state$groups[[nm]]), state$globals, match_names = mnames)
         else list(prog = rx_new_program(list(), character(), integer(), list()), cols = character(), globs = character(),
                   targets = character(), scope = character(), mcols = character())
    if (is_rx_no(p)) return(NULL)
    if (length(p$scope)) envs <- c(envs, list(p$env))
    # each rule in order: its place in the program (0-based), or -1 for a rule
    # evaluated by R (`rule_fn`); `ridx` its index in `step$rules`
    order <- ifelse(compiled[idx], match(idx, nat) - 1L, -1L)
    mixed <- mixed || any(order < 0L)
    direct <- if (any(order < 0L) && rl_direct_ok(step) && !length(state$relations)) {
      lapply((r_rules %||% rl_direct_rules(step))[idx], rl_direct_rule, names(state$groups[[nm]]), state$globals)
    }
    if (!is.null(r_rules) && any(vapply(direct, is.null, NA))) return(NULL)
    groups[[length(groups) + 1L]] <- list(name = nm, prog = p$prog$.ptr, cols = p$cols,
                                          globs = p$globs, targets = p$targets,
                                          scope = p$scope,
                                          ew = all(vapply(todo, function(r) isTRUE(r$elementwise), NA)),
                                          order = as.integer(order), ridx = as.integer(idx),
                                          mcols = p$mcols,
                                          direct = direct,
                                          rew = vapply(todo, function(r) isTRUE(r$elementwise), NA),
                                          all_targets = vapply(step$rules[idx], `[[`, "", "target"))
    if (!is.null(when_fake) && !(wsafe && isTRUE(se))) {
      use_se <- wsafe && rx_is_bool_expr(se, state$groups[[nm]])
      wfake <- if (use_se) {
        rl_fake_rules(list(list(target = ".when", quo = rlang::new_quosure(se, env = when_env))))
      } else {
        when_fake
      }
      pw <- rx_program(wfake, 1L, names(state$groups[[nm]]), state$globals,
                       match_names = mnames)
      if (is_rx_no(pw)) return(NULL)
      if (length(pw$scope)) envs <- c(envs, list(pw$env))
      groups[[length(groups) + 1L]] <- list(name = nm, part = "when",
                                            prog = pw$prog$.ptr, cols = pw$cols,
                                            globs = pw$globs, targets = character(),
                                            scope = pw$scope, ew = FALSE, mcols = pw$mcols,
                                            when_partner = use_se && is_not_na_partner(se))
    }
  }
  if (mixed && length(rel_tg_names)) return(NULL)
  rl_scope_bind(c(list(kind = 1L, scope_match = (step$scope %||% "match") == "match",
                       has_when = !is.null(step$when),
                       groups = groups,
                       rel = rel_spec), if (mixed) rl_rule_fns(step)), envs)
}

# Values a step reads from its formulas' environment (`envs`: the environment of
# each group program that reads some; each group's `scope` holds their names): the
# R engine looks them up every time it evaluates the formulas, so the native step
# does too, through `scope_fn()` (a list of the values, or `NULL` when one cannot
# be read: the step then declines and R raises whatever it raises). Each group's
# `scope` becomes the 0-based positions of its names in that list. `NULL` (R for
# this schema) for names the engine's own scope binds (`n()`, `%in%`, `==`) or
# programs written in different environments.
rl_scope_bind <- function(desc, envs) {
  if (!length(envs)) return(desc)
  e <- envs[[1]]
  if (!all(vapply(envs, identical, NA, e))) return(NULL)
  n <- unique(unlist(lapply(desc$groups, `[[`, "scope"), use.names = FALSE))
  if (any(n %in% c("n", "%in%", "=="))) return(NULL)
  desc$groups <- lapply(desc$groups, function(g) {
    g$scope <- match(g$scope, n) - 1L
    g
  })
  desc$scope_fn <- function() tryCatch(mget(n, envir = e, inherits = TRUE),
                                       error = function(err) NULL)
  # the same without the net, once `scope_fn()` has found them all
  desc$scope_call <- as.call(c(list, lapply(n, as.name)))
  desc$scope_env <- e
  desc
}

# For a step that mixes native rules with rules R evaluates: `rule_fn(g, globals,
# i, multi)` gives rule `i`'s value over group `g` as [run_rules()] works it out
# (its shared scope for a plain rule among several, else [eval_rule()]), letting
# warnings and messages through as the R engine would raise them, and an error
# as a non-vector (the step is then replayed on the R path, which raises it);
# `rng_save()` / `rng_restore()` bracket a native rule that draws after an R rule
# has run (a decline then continues on R from the stream before that rule).
rl_rule_fns <- function(step) {
  saved <- NULL
  list(
    rule_fn = function(g, globals, i, multi, tick = .run_ctx$tick) {
      .run_ctx$tick <- as.integer(tick)
      r <- step$rules[[i]]
      tryCatch({
        out <- NULL
        if (isTRUE(r$plain) && multi) {
          out <- shared_eval(g, globals)$eval(r$quo)
          if (!(length(out) == vctrs::vec_size(g) || length(out) == 1L)) out <- NULL
        }
        if (is.null(out)) out <- eval_rule(r, g, globals, grouped = FALSE)
        out
      }, error = function(e) list())
    },
    rng_save = function() {
      saved <<- rng_get()
      NULL
    },
    rng_restore = function() {
      rng_set(saved)
      NULL
    })
}

# `.by` rules ([run_rules_by()]): one program over every group stacked, each rule
# evaluated per value of the `.by` column in turn, later rules reading what the
# earlier ones wrote
rl_prep_rules_by <- function(step, state) {
  if (!planned(step, "rx_byshape", rx_by_ok(step))) return(FALSE)
  groups <- state$groups
  by <- by_columns(step$by)
  # (a column some group lacks is `NA` there, as the R engine pads it)
  cols <- model_columns(groups)
  if (!by %in% cols) return(NULL)
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names)) {
    all_tg <- vapply(step$rules, `[[`, "", "target")
    all_sy <- unique(unlist(lapply(step$rules, function(r) all.vars(rlang::quo_get_expr(r$quo))),
                            use.names = FALSE))
    if (any(all_tg %in% rel_names) || any(all_sy %in% rel_names)) return(NULL)
  }
  p <- rx_program(step, seq_along(step$rules), cols, state$globals, global_step = "by")
  if (is_rx_no(p)) return(NULL)
  # a target a rule reads must be one of the columns (else the R engine reads
  # what an earlier rule wrote where the program would read a global)
  if (!all(intersect(p$targets, p$names) %in% p$cols)) return(NULL)
  rl_scope_bind(list(kind = 4L, scope_match = FALSE, by = by,
                     groups = list(list(name = "", prog = p$prog$.ptr, cols = p$cols,
                                        globs = p$globs, targets = p$targets, scope = p$scope,
                                        ew = FALSE))),
                if (length(p$scope)) list(p$env))
}

# FR11: `abm_global(.by = <name>)` natively ([run_global_by()]) when the keys
# are a global or a formula-environment value (not a column): per rule one
# program over the groups stacked, evaluated per key with the target bound to
# the key's current value and `.key` to the key (input source 4)
rl_global_by_ok <- function(step) {
  !is.null(step$by) && rl_gby_keys_ok(rlang::quo_get_expr(step$by)) &&
    !any(vapply(rx_rules(step), is_rx_no, NA))
}
# a name, or literals only (`1:3`, `c("a", "b")`, `seq_len(4)`): keys that are
# the same every tick, so evaluated once
rl_gby_keys_ok <- function(e) rlang::is_symbol(e) || rl_gby_const(e)
rl_gby_const <- function(e) {
  if (is.atomic(e) && length(e) == 1L) return(TRUE)
  rlang::is_call(e) && rlang::is_symbol(e[[1]]) &&
    rlang::as_string(e[[1]]) %in% c(":", "c", "seq_len", "-") &&
    all(vapply(as.list(e)[-1], rl_gby_const, NA))
}
rl_prep_global_by <- function(step, state) {
  if (!planned(step, "rx_gbyshape", rl_global_by_ok(step))) return(FALSE)
  groups <- state$groups
  cols <- Reduce(intersect, lapply(groups, names))
  all_cols <- model_columns(groups)
  by_e <- rlang::quo_get_expr(step$by)
  benv <- rlang::quo_get_env(step$by)
  if (rlang::is_symbol(by_e)) {
    by <- rlang::as_string(by_e)
  } else {
    # literal keys: their value, held where a formula-environment value is
    by <- ".abm_by_keys"
    benv <- new.env(parent = emptyenv())
    benv[[by]] <- eval(by_e, rlang::quo_get_env(step$by))
  }
  # keys from a column (sorted, merged with the global's names): R
  if (by %in% all_cols || ".key" %in% all_cols) return(NULL)
  by_src <- if (by %in% names(state$globals)) 2L else if (exists(by, envir = benv)) 3L
            else return(NULL)
  out <- list()
  envs <- list()
  for (i in seq_along(step$rules)) {
    r <- step$rules[[i]]
    if (r$target %in% all_cols) return(NULL)
    p <- rx_program(step, i, cols, state$globals, match_names = c(r$target, ".key"))
    if (is_rx_no(p) || any(p$names %in% setdiff(all_cols, cols))) return(NULL)
    if (length(p$scope)) envs <- c(envs, list(p$env))
    out[[i]] <- list(name = "", prog = p$prog$.ptr, cols = p$cols, globs = p$globs,
                     targets = r$target, scope = p$scope, ew = FALSE, mcols = p$mcols)
  }
  if (by_src == 3L) {
    envs <- c(envs, list(benv))
    out[[length(out) + 1L]] <- list(name = "", part = "order", prog = NULL,
                                    cols = character(), globs = character(),
                                    targets = character(), scope = by, ew = FALSE)
  }
  rl_scope_bind(list(kind = 13L, scope_match = FALSE, groups = out,
                     gby = list(by = by, src = by_src)), envs)
}

# one program over every group stacked (missing columns padded with NA)
rl_prep_global <- function(step, state, mode = TRUE) {
  out <- rl_prep_global_native(step, state, mode)
  if (is.list(out) || !isTRUE(mode)) out else rl_prep_direct(step, state) %||% out
}
rl_prep_global_native <- function(step, state, mode) {
  if (!planned(step, "rx_gshape", rx_global_ok(step))) return(FALSE)
  cols <- model_columns(state$groups)
  p <- rx_program(step, seq_along(step$rules), cols, state$globals, global_step = mode)
  if (is_rx_no(p)) return(NULL)
  rl_scope_bind(list(kind = 2L, scope_match = FALSE,
                     groups = list(list(name = "", prog = p$prog$.ptr, cols = p$cols,
                                        globs = p$globs, targets = p$targets, scope = p$scope,
                                        ew = FALSE, boxed = p$boxed))),
                if (length(p$scope)) list(p$env))
}

# `within = <col> == own_<col> [& <rest>]` with candidate values that are
# distinct, rules `any()`/`all()`/`sum()` of quiet elementwise arguments or
# `n()` ([nb_one()]'s shapes): the rest and the arguments compiled over the
# groups stacked, each focal agent reading its one candidate
rl_nb1_shape <- function(step) {
  if (!is.null(step$where) || is.null(step$within) || !rl_nb_default_ok(step$default)) return(NULL)
  key <- equijoin_key(rlang::quo_get_expr(step$within))
  if (is.null(key)) return(NULL)
  shape <- nb_one_shape(step, key)
  if (is.null(shape)) return(NULL)
  exprs <- c(if (!is.null(shape$rest)) list(shape$rest),
             lapply(Filter(function(r) r$fn != "n", shape$rules), `[[`, "arg"))
  comp <- lapply(exprs, rx_compile_memo)
  if (any(vapply(comp, is_rx_no, NA))) return(NULL)
  list(key = key, shape = shape, exprs = exprs, comp = comp)
}
rl_nb1_key <- function(step) equijoin_key(rlang::quo_get_expr(step$within))
rl_nb_within_ok <- function(step) !is.null(rl_nb1_shape(step))

# FR12: the cross product ([attribute_view()]): `within` over every (focal,
# candidate) pair, compiled over the candidates with the focal agent's `own_`
# columns as values, one focal agent at a time; each rule either an aggregate
# [neighbour_aggregate()] takes (`sum`/`mean`/`any`/`all` of an elementwise
# argument, or a bare `n()`) or any other formula evaluated over the agent's
# neighbours (the `summarise()` path). A join (`<col> == own_<col>`) looks the
# candidates up by that key. No draws in `within` and in one rule at most (the
# pairs come some agents at a time), no `n()` in `within` (it counts the pairs),
# no `.of`.
rl_nb_cross_shape <- function(step) {
  if (!is.null(step$where) || is.null(step$within) || !rl_nb_default_ok(step$default)) return(NULL)
  we <- rlang::quo_get_expr(step$within)
  parse_agg <- function(e) {
    if (rlang::is_call(e, "n", n = 0L)) return(list(fn = "n"))
    rl_parse_agg(e)
  }
  is_dbl_lit <- function(x) {
    is.double(x) && length(x) == 1L && is.null(attributes(x)) && is.finite(x)
  }
  shapes <- lapply(step$rules, function(r) {
    e <- rlang::quo_get_expr(r$quo)
    if (is_bare_count(r$quo)) return(list(fn = "n", post_add = NA_real_))
    a <- parse_agg(e)
    if (!is.null(a)) {
      a$post_add <- NA_real_
      return(a)
    }
    # Lift `c + sum(e)` / `sum(e) + c` / `sum(e) - c` with a literal double `c`
    # so candidate-only aggregates keep using `fast_cand` / `grid_prefix_agg`
    if (is.call(e) && length(e) == 3L && is.symbol(e[[1]]) && is.null(names(e))) {
      op <- rlang::as_string(e[[1]])
      if (op == "+" && is_dbl_lit(e[[2]])) {
        a <- parse_agg(e[[3]])
        if (!is.null(a) && a$fn %in% c("n", "sum", "mean")) {
          a$post_add <- e[[2]]
          return(a)
        }
      } else if (op %in% c("+", "-") && is_dbl_lit(e[[3]])) {
        a <- parse_agg(e[[2]])
        if (!is.null(a) && a$fn %in% c("n", "sum", "mean")) {
          a$post_add <- if (op == "+") e[[3]] else -e[[3]]
          return(a)
        }
      }
    }
    list(fn = "expr", expr = e, post_add = NA_real_)
  })
  exprs <- c(list(we), lapply(Filter(function(s) s$fn != "n", shapes), `[[`, "expr"))
  comp <- lapply(exprs, rx_compile_memo)
  if (any(vapply(comp, is_rx_no, NA))) return(NULL)
  heads <- unique(unlist(lapply(comp, `[[`, "heads")))
  syms <- unique(unlist(lapply(comp, `[[`, "syms")))
  draws <- vapply(comp, function(cp) any(rx_draw_heads %in% cp$heads), NA)
  aggs <- vapply(Filter(function(s) s$fn != "n", shapes), function(s) s$fn != "expr", NA)
  if (draws[[1]] || sum(draws) > 1L || any(draws[-1] & aggs) || "n" %in% comp[[1]]$heads ||
      ".of" %in% syms) return(NULL)
  envs <- lapply(c(list(step$within), lapply(step$rules, `[[`, "quo")), rlang::quo_get_env)
  if (!all(vapply(envs, identical, NA, envs[[1]]))) return(NULL)
  db <- dist_bound_key(we) %||% equijoin_key(we) %||% band_bound_key(we) %||% side_key(we)
  db_info <- NULL
  if (!is.null(db)) {
    # (a join and a one-sided comparison have no radius)
    rcp <- if (!is.null(db$radius_expr)) rx_compile_memo(db$radius_expr)
    if (!is_rx_no(rcp) && !any(c(rx_draw_heads, "n") %in% rcp$heads) &&
        !any(c(".dist", ".dx", ".dy", ".of") %in% rcp$syms)) {
      excl <- vapply(db$rest, rl_is_excl_self, NA)
      rem <- db$rest[!excl]
      cand_rest_expr <- NULL
      cand_rest_cp <- NULL
      if (length(rem)) {
        rem_ok <- all(vapply(rem, function(p) {
          if (!is_elementwise(p)) return(FALSE)
          pc <- rx_compile_memo(p)
          !is_rx_no(pc) && !any(c(rx_draw_heads, "n") %in% pc$heads) &&
            !any(startsWith(pc$syms, "own_")) && !any(c(".dist", ".dx", ".dy", ".of") %in% pc$syms)
        }, NA))
        if (rem_ok) {
          cand_rest_expr <- Reduce(function(a, b) call("&", a, b), rem)
          cand_rest_cp <- rx_compile_memo(cand_rest_expr)
          if (is_rx_no(cand_rest_cp)) {
            cand_rest_expr <- NULL
            cand_rest_cp <- NULL
          }
        }
      }
      db_info <- list(band_col = db$band_col,
                      key = if (!is.null(db$cand)) db[c("focal", "cand")],
                      side_col = db$side_col, side_op = db$side_op,
                      strict = isTRUE(db$strict),
                      excl_self = any(excl),
                      has_rest = length(rem) > 0L && is.null(cand_rest_expr),
                      cand_rest_expr = cand_rest_expr,
                      cand_rest_cp = cand_rest_cp,
                      rad_expr = db$radius_expr, rad_cp = rcp)
    }
  }
  cand_only <- logical(length(shapes))
  pi <- 2L
  for (r in seq_along(shapes)) {
    fn <- shapes[[r]]$fn
    if (fn == "n") {
      cand_only[[r]] <- TRUE
    } else if (fn == "expr") {
      cand_only[[r]] <- !draws[[pi]] && !any(startsWith(comp[[pi]]$syms, "own_")) &&
        !any(c(".dist", ".dx", ".dy") %in% comp[[pi]]$syms)
      pi <- pi + 1L
    } else {
      rc <- comp[[pi]]
      cand_only[[r]] <- !any(startsWith(rc$syms, "own_")) &&
        !any(c(".dist", ".dx", ".dy") %in% rc$syms) && !("n" %in% rc$heads)
      pi <- pi + 1L
    }
  }
  rules_need_dist <- any(c(".dist", ".dx", ".dy") %in% unlist(lapply(comp[-1], `[[`, "syms")))
  fused <- lapply(shapes, function(s) {
    if (s$fn == "n") return(list(kind = 0L, col = ""))
    if (s$fn %in% c("sum", "mean", "any", "all")) {
      e <- rl_unwrap_parens(s$expr)
      if (rlang::is_symbol(e)) {
        return(list(kind = 1L, col = rlang::as_string(e)))
      }
      if (is.call(e) && length(e) == 3L && is.symbol(e[[1]]) &&
          rlang::as_string(e[[1]]) %in% c("==", "!=") &&
          is.symbol(e[[2]]) && is.symbol(e[[3]])) {
        a <- rlang::as_string(e[[2]]); b <- rlang::as_string(e[[3]])
        op_code <- if (rlang::as_string(e[[1]]) == "==") 2L else 3L
        if (b == paste0("own_", a)) return(list(kind = op_code, col = a))
        if (a == paste0("own_", b)) return(list(kind = op_code, col = b))
      }
    }
    list(kind = -1L, col = "")
  })
  list(shapes = shapes, exprs = exprs, comp = comp, db = db_info,
       cand_only = cand_only, rules_need_dist = rules_need_dist, fused = fused)
}
rl_nb_cross_ok <- function(step) !is.null(rl_nb_cross_shape(step))

rl_prep_nb_cross <- function(step, state) {
  sh <- planned(step, "rx_nbx", rl_nb_cross_shape(step))
  if (is.null(sh)) return(FALSE)
  cols <- model_columns(state$groups)
  sp <- state$space %||% state$lattice
  names <- unique(unlist(lapply(sh$comp, `[[`, "syms")))
  targets <- vapply(step$rules, `[[`, "", "target")
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names) && any(c(names, targets) %in% rel_names)) return(NULL)
  has_dist <- any(c(".dist", ".dx", ".dy") %in% names)
  if (has_dist && (is.null(sp) || !".x" %in% cols)) return(NULL)
  if (".dy" %in% names && (length(sp$dims) < 2L || !".y" %in% cols)) return(NULL)
  use_key <- !is.null(sh$db$key) && all(unlist(sh$db$key) %in% cols)
  use_side <- !is.null(sh$db$side_col) && sh$db$side_col %in% cols
  rad_scalar <- !is.null(sh$db$rad_cp) &&
    !any(sh$db$rad_cp$syms %in% cols) && !any(startsWith(sh$db$rad_cp$syms, "own_"))
  use_band <- rad_scalar && !is.null(sh$db$band_col) && sh$db$band_col %in% cols
  use_bucket <- use_band || (rad_scalar && is.null(sh$db$band_col) && (".dist" %in% names))
  narrows <- use_bucket || use_key || use_side
  use_cand_rest <- narrows && !is.null(sh$db$cand_rest_expr)
  exprs <- sh$exprs
  comp <- sh$comp
  if (use_bucket) {
    exprs <- c(exprs, list(sh$db$rad_expr))
    comp <- c(comp, list(sh$db$rad_cp))
    names <- unique(c(names, sh$db$rad_cp$syms))
  }
  if (use_cand_rest) {
    exprs <- c(exprs, list(sh$db$cand_rest_expr))
    comp <- c(comp, list(sh$db$cand_rest_cp))
    names <- unique(c(names, sh$db$cand_rest_cp$syms))
  }
  own <- startsWith(names, "own_") & sub("^own_", "", names) %in% cols
  src <- ifelse(names %in% cols | own | names %in% c(".dist", ".dx", ".dy"), 1L,
                ifelse(names %in% names(state$globals) | names == ".tick", 2L, 3L))
  env <- rlang::quo_get_env(step$within)
  for (nm in names[src == 3L]) if (!exists(nm, envir = env)) return(NULL)
  post_add <- vapply(sh$shapes, function(s) s$post_add %||% NA_real_, 0)
  heads <- unique(c(unlist(lapply(comp, `[[`, "heads")),
                    if (any(!is.na(post_add))) c("+", "-")))
  if (!rx_heads_ok(heads, abm_eval_env(step$within, state$globals)) ||
      !rx_rng_heads_ok(heads)) return(NULL)
  pe <- rl_prog_entry(exprs, comp, names, src, targets = targets)
  dims <- if (!is.null(sp)) as.double(sp$dims) else double()
  torus <- if (!is.null(sp)) as.logical(rep_len(sp$torus %||% FALSE, length(dims))) else logical()
  shift <- if (!is.null(sp) && (identical(sp$type, "grid") || identical(sp$type, "line"))) 1 else 0
  fused_ops <- vapply(sh$fused, function(f) {
    if (f$kind == 0L) return(0L)
    if (f$kind > 0L && f$col %in% cols && !startsWith(f$col, "own_")) return(f$kind)
    -1L
  }, 0L)
  fused_cols <- vapply(seq_along(sh$fused), function(k) {
    if (fused_ops[[k]] > 0L) sh$fused[[k]]$col else ""
  }, "")
  rl_scope_bind(list(kind = 14L, scope_match = FALSE, nb_default = step$default,
       groups = list(pe$entry),
       cross = list(fns = vapply(sh$shapes, `[[`, "", "fn"),
                    narm = vapply(sh$shapes, function(s) isTRUE(s$narm), NA),
                    post_add = post_add,
                    cand_only = sh$cand_only,
                    rules_need_dist = sh$rules_need_dist,
                    fused_ops = fused_ops,
                    fused_cols = fused_cols,
                    has_dist = has_dist, dims = dims, torus = torus, shift = shift,
                    dist_bucket = use_bucket,
                    band_col = if (use_band) sh$db$band_col else "",
                    key_focal = if (use_key) sh$db$key$focal else "",
                    key_cand = if (use_key) sh$db$key$cand else "",
                    side_col = if (use_side) sh$db$side_col else "",
                    side_op = if (use_side) sh$db$side_op else 0L,
                    dist_strict = if (use_bucket) sh$db$strict else FALSE,
                    dist_excl_self = if (narrows) sh$db$excl_self else FALSE,
                    dist_cand_rest = use_cand_rest,
                    dist_has_rest = if (narrows) sh$db$has_rest else FALSE)),
    if (any(src == 3L)) list(env))
}

rl_prep_nb_within <- function(step, state) {
  sh <- planned(step, "rx_nb1", rl_nb1_shape(step))
  if (is.null(sh)) return(FALSE)
  cols <- model_columns(state$groups)
  key <- sh$key
  targets <- vapply(step$rules, `[[`, "", "target")
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names) && any(c(key$focal, key$cand, sh$shape$vars, targets) %in% rel_names)) {
    return(NULL)
  }
  if (!key$focal %in% cols || !key$cand %in% cols || !all(sh$shape$vars %in% cols)) {
    return(NULL)
  }
  env <- abm_eval_env(step$within, state$globals, n = 1L)
  heads <- unique(unlist(lapply(sh$comp, `[[`, "heads")))
  if (!rx_heads_ok(heads, env) || !standard_fns_in(sh$shape$heads, env)) return(NULL)
  names <- unique(unlist(lapply(sh$comp, `[[`, "syms")))
  if (rx_special_sym(names)) return(NULL)
  prog <- if (length(sh$exprs)) {
    rx_new_program(sh$exprs, names, rep(-1L, length(sh$exprs)),
                   lapply(sh$comp, function(cp) rx_bind(cp$ir, names)))
  } else NULL
  if (is.null(prog)) return(NULL)
  list(kind = 5L, scope_match = FALSE, nb_default = step$default,
       groups = list(list(name = "", prog = prog$.ptr, cols = names, globs = character(),
                          targets = vapply(step$rules, `[[`, "", "target"),
                          scope = integer(), ew = FALSE)),
       nb1 = list(focal = key$focal, cand = key$cand, rest = !is.null(sh$shape$rest),
                  fns = vapply(sh$shape$rules, `[[`, "", "fn"),
                  counts = vapply(step$rules, function(r) is_bare_count(r$quo), NA)))
}

# `.where = <direction>` on a lattice ([directional_view()] then
# [neighbour_aggregate()]): each agent's one neighbour in that direction; rules
# `sum`/`mean`/`any`/`all` of a compiled elementwise argument over the candidate's
# columns and the focal agent's `own_` ones, or `n()`
rl_nbw_shape <- function(step) {
  if (is.null(step$where) || !is.null(step$within) || !rl_nb_default_ok(step$default)) return(NULL)
  rules <- lapply(step$rules, function(r) {
    e <- rlang::quo_get_expr(r$quo)
    if (!rlang::is_call(e) || !rlang::is_symbol(e[[1]]) || !is.null(names(e))) return(NULL)
    fn <- rlang::as_string(e[[1]])
    if (fn == "n" && length(e) == 1L) return(list(fn = fn))
    if (!fn %in% c("sum", "mean", "any", "all") || length(e) != 2L ||
        !is_elementwise(e[[2]])) return(NULL)
    cp <- rx_compile_memo(e[[2]])
    if (is_rx_no(cp) || "n" %in% cp$heads || ".of" %in% cp$syms) return(NULL)
    list(fn = fn, arg = e[[2]], cp = cp)
  })
  if (!length(rules) || any(vapply(rules, is.null, NA))) return(NULL)
  envs <- lapply(step$rules, function(r) rlang::quo_get_env(r$quo))
  if (!all(vapply(envs, identical, NA, envs[[1]]))) return(NULL)
  rules
}
rl_nb_where_ok <- function(step) !is.null(rl_nbw_shape(step))

rl_prep_nb_where <- function(step, state) {
  rules <- planned(step, "rx_nbw", rl_nbw_shape(step))
  if (is.null(rules)) return(FALSE)
  lat <- state$lattice
  if (is.null(lat) || !tolower(step$where) %in% names(lat$dir_nb)) {
    return(NULL)
  }
  dir <- lat$dir_nb[[tolower(step$where)]]
  if (!is.integer(dir) || !is.null(attributes(dir))) return(NULL)
  cols <- model_columns(state$groups)
  args <- Filter(function(r) r$fn != "n", rules)
  comp <- lapply(args, `[[`, "cp")
  names <- unique(unlist(lapply(comp, `[[`, "syms"))) %||% character()
  if (rx_special_sym(names)) return(NULL)
  targets <- vapply(step$rules, `[[`, "", "target")
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names) && any(c(names, targets) %in% rel_names)) return(NULL)
  own <- startsWith(names, "own_") & sub("^own_", "", names) %in% cols
  src <- ifelse(names %in% cols | own, 1L,
                ifelse(names %in% names(state$globals) | names == ".tick", 2L, 3L))
  env <- rlang::quo_get_env(step$rules[[1]]$quo)
  for (nm in names[src == 3L]) if (!exists(nm, envir = env)) return(NULL)
  if (!rx_heads_ok(unique(unlist(lapply(comp, `[[`, "heads"))),
                   abm_eval_env(step$rules[[1]]$quo, state$globals))) return(NULL)
  if (!length(args)) return(NULL)
  pe <- rl_prog_entry(lapply(args, `[[`, "arg"), comp, names, src, targets = targets)
  rl_scope_bind(list(kind = 6L, scope_match = FALSE, nb_default = step$default,
       groups = list(pe$entry),
       nbw = list(on = lat$on, dir = dir, lattice = lat,
                  fns = vapply(rules, `[[`, "", "fn"))),
    if (any(src == 3L)) list(env))
}

# [rl_prep_neighbours()]'s argument program: `list(prog_g, envs)` or `NULL`
rl_nb_program <- function(step, state) {
  shapes <- planned(step, "rl_nbshapes", rl_nb_shapes(step))
  # the arguments compiled over the agents: names that are columns of every
  # group, else one value (a global or from the formulas' environment), as
  # [nb_fast_scalars()] requires; a column some group lacks (NA padding): R
  envs <- lapply(step$rules, function(r) rlang::quo_get_env(r$quo))
  if (!all(vapply(envs, identical, NA, envs[[1]]))) return(NULL)
  comp <- lapply(shapes, function(sh) rx_compile_memo(sh$arg))
  cols <- Reduce(intersect, lapply(state$groups, names))
  names <- unique(unlist(lapply(comp, `[[`, "syms")))
  if (rx_special_sym(names)) return(NULL)
  if (any(names %in% setdiff(model_columns(state$groups), cols))) return(NULL)
  env <- abm_eval_env(step$rules[[1]]$quo, state$globals, n = 1L)
  heads <- unique(unlist(lapply(comp, `[[`, "heads")))
  if (!rx_heads_ok(heads, env)) return(NULL)
  src <- rx_sources(names, cols, state$globals, envs[[1]])
  if (is.null(src)) return(NULL)
  pe <- rl_prog_entry(lapply(shapes, `[[`, "arg"), comp, names, src)
  list(prog_g = pe$entry, envs = envs)
}

# FR5: `abm_match()` natively for `pair = "random"`, `"one_of"` (no `weight`,
# `among` about the candidate only) and `"opposite_group"` (also with a number
# `.by`: [match_by_opposite()]), no roles; `eligible`/`among` compiled over the
# groups stacked as [bind_groups()] stacks them
rl_match_shape <- function(step) {
  if (!is.null(step$steps)) return(NULL)
  if (!step$pair %in% c("random", "one_of", "opposite_group", "network", "nearest")) return(NULL)
  has_weight <- !is.null(step$weight)
  if (has_weight && step$pair != "one_of") return(NULL)
  has_cost <- !is.null(step$cost)
  if (has_cost && step$pair != "nearest") return(NULL)
  # `nearest` on 1..k coordinates (or continuous `.x`/`.y`) or compiled `cost =`
  if (step$pair == "nearest" && (!is.null(step$role) || mentions_pair(step$among))) return(NULL)
  if (step$pair == "network" && (!identical(step$from, "neighbour") || !is.null(step$role))) {
    return(NULL)
  }
  if (!step$pair %in% c("one_of", "nearest") && !is.null(step$among)) return(NULL)
  if (!is.null(step$dot_by) &&
      (!step$pair %in% c("opposite_group", "random", "one_of") || !is.null(step$role))) {
    return(NULL)
  }
  by <- if (step$pair == "opposite_group") {
    if (is.null(step$by)) return(NULL)
    e <- rlang::quo_get_expr(step$by)
    if (!rlang::is_symbol(e)) return(NULL)
    rlang::as_string(e)
  } else if (step$pair == "nearest" && !has_cost && !is.null(step$by)) {
    b <- tryCatch(by_columns(step$by), error = function(e) NULL)
    if (!length(b)) return(NULL)
    b
  }
  cost_cp <- if (has_cost) {
    cp <- rx_compile_memo(rlang::quo_get_expr(step$cost))
    if (is_rx_no(cp)) return(NULL)
    cp
  }
  dot_by <- if (!is.null(step$dot_by)) {
    e <- rlang::quo_get_expr(step$dot_by)
    if (!rlang::is_symbol(e)) return(NULL)
    rlang::as_string(e)
  }
  # roles: two named conditions ([assign_roles()]), evaluated after the draws,
  # so they must not draw themselves
  roles <- NULL
  if (!is.null(step$role)) {
    re <- rlang::quo_get_expr(step$role)
    if (!is.call(re)) return(NULL)
    roles <- as.list(re)[-1]
    if (length(roles) != 2L || is.null(names(roles)) || !all(nzchar(names(roles)))) return(NULL)
  }
  among_pair_cp <- NULL
  among_eq_col <- NULL
  pair_weight_cp <- NULL
  if (has_weight && (mentions_pair(step$weight) || mentions_pair(step$among))) {
    # weighed pair by pair, with `among` in the same program (none: everybody)
    if (!is.null(step$role) || !is.null(step$dot_by)) return(NULL)
    exprs <- list(if (is.null(step$among)) TRUE else rlang::quo_get_expr(step$among),
                  rlang::quo_get_expr(step$weight))
    if (!all(vapply(exprs, is_match_ew, NA)) || !is.null(step$among) &&
        !identical(rlang::quo_get_env(step$among), rlang::quo_get_env(step$weight))) return(NULL)
    cps <- lapply(exprs, rx_compile_memo)
    if (any(vapply(cps, is_rx_no, NA))) return(NULL)
    among_pair_cp <- cps[[1]]
    pair_weight_cp <- cps[[2]]
    has_weight <- FALSE
  } else if (!is.null(step$among) && mentions_pair(step$among)) {
    if (step$pair != "one_of" || !is.null(step$role)) return(NULL)
    ae <- rlang::quo_get_expr(step$among)
    # Recognise `col == own_col` optionally AND-ed with `.id != own_.id` for O(N) bucketing
    eq_parts <- and_conjuncts(ae)
    eq_rest <- eq_parts[!vapply(eq_parts, rl_is_excl_self, NA)]
    if (length(eq_rest) == 1L && is.call(eq_rest[[1]]) && length(eq_rest[[1]]) == 3L &&
        identical(eq_rest[[1]][[1]], as.name("==")) &&
        is.symbol(eq_rest[[1]][[2]]) && is.symbol(eq_rest[[1]][[3]])) {
      a <- rlang::as_string(eq_rest[[1]][[2]])
      b <- rlang::as_string(eq_rest[[1]][[3]])
      if (b == paste0("own_", a)) among_eq_col <- a
      else if (a == paste0("own_", b)) among_eq_col <- b
    }
    if (is.null(among_eq_col)) {
      # (an aggregate folds every chooser's pairs at once: R)
      if (!is_match_ew(ae)) return(NULL)
      cp <- rx_compile_memo(ae)
      if (is_rx_no(cp)) return(NULL)
      among_pair_cp <- cp
    }
  }
  if (!is.null(step$dot_by) && step$pair == "one_of" &&
      (has_weight || !is.null(among_pair_cp) || !is.null(among_eq_col))) {
    return(NULL)
  }
  conds <- c(Filter(Negate(is.null), list(eligible = step$eligible,
                                          among = if (is.null(among_pair_cp) && is.null(among_eq_col)) step$among)),
             if (!is.null(roles)) lapply(roles, rlang::new_quosure, env = rlang::quo_get_env(step$role)),
             if (has_weight) list(weight = step$weight))
  comp <- lapply(conds, function(q) rx_compile_memo(rlang::quo_get_expr(q)))
  if (any(vapply(comp, is_rx_no, NA))) return(NULL)
  if (!is.null(roles)) {
    r_idx <- seq.int(length(comp) - as.integer(has_weight) - 1L, length(comp) - as.integer(has_weight))
    if (any(rx_draw_heads %in% unlist(lapply(comp[r_idx], `[[`, "heads")))) return(NULL)
  }
  envs <- lapply(conds, rlang::quo_get_env)
  if (length(envs) > 1L && !all(vapply(envs, identical, NA, envs[[1]]))) return(NULL)
  list(by = by %||% among_eq_col, dot_by = dot_by, conds = conds, comp = comp, cost_cp = cost_cp,
       among_pair_cp = among_pair_cp, among_eq_col = among_eq_col,
       pair_weight_cp = pair_weight_cp, has_weight = has_weight,
       roles = if (!is.null(roles)) names(roles))
}
# Subset of `gnames` (preserving order) where elementwise `.group` filter `e` can hold
possible_groups <- function(e, gnames) {
  if (is.call(e) && is.symbol(e[[1]])) {
    fn <- as.character(e[[1]])
    if (fn == "(" && length(e) == 2L) return(possible_groups(e[[2]], gnames))
    if (fn == "|") {
      out <- character()
      for (a in as.list(e)[-1]) out <- union(out, possible_groups(a, gnames))
      return(gnames[gnames %in% out])
    }
    if (fn == "&") {
      out <- gnames
      for (a in as.list(e)[-1]) out <- intersect(out, possible_groups(a, gnames))
      return(out)
    }
    if (fn == "==" && length(e) == 3L) {
      if (identical(e[[2]], quote(.group)) && is.character(e[[3]]) && length(e[[3]]) == 1L) {
        return(gnames[gnames == e[[3]]])
      }
      if (identical(e[[3]], quote(.group)) && is.character(e[[2]]) && length(e[[2]]) == 1L) {
        return(gnames[gnames == e[[2]]])
      }
    }
    if (fn == "%in%" && length(e) == 3L && identical(e[[2]], quote(.group))) {
      rhs <- e[[3]]
      if (is.character(rhs)) return(gnames[gnames %in% rhs])
      if (is.call(rhs) && identical(rhs[[1]], quote(c)) &&
          all(vapply(as.list(rhs)[-1], function(x) is.character(x) && length(x) == 1L, NA))) {
        vals <- unlist(as.list(rhs)[-1], use.names = FALSE)
        return(gnames[gnames %in% vals])
      }
    }
  }
  gnames
}

simplify_group_elig <- function(expr, grp_name) {
  expr <- rl_unwrap_parens(expr)
  if (is.symbol(expr)) {
    if (identical(as.character(expr), ".group")) return(grp_name)
    return(expr)
  }
  if (!is.call(expr)) return(expr)
  op <- if (is.symbol(expr[[1]])) as.character(expr[[1]]) else ""
  if (op == "!" && length(expr) == 2L) {
    a <- simplify_group_elig(expr[[2]], grp_name)
    if (isTRUE(a)) return(FALSE)
    if (isFALSE(a)) return(TRUE)
    return(call("!", a))
  }
  if (op %in% c("==", "!=") && length(expr) == 3L) {
    a <- simplify_group_elig(expr[[2]], grp_name)
    b <- simplify_group_elig(expr[[3]], grp_name)
    if (is.character(a) && length(a) == 1L && !is.na(a) &&
        is.character(b) && length(b) == 1L && !is.na(b)) {
      return(if (op == "==") identical(a, b) else !identical(a, b))
    }
    return(call(op, a, b))
  }
  if (op == "%in%" && length(expr) == 3L) {
    a <- simplify_group_elig(expr[[2]], grp_name)
    rhs <- rl_unwrap_parens(expr[[3]])
    vals <- if (is.character(rhs)) {
      rhs
    } else if (is.call(rhs) && identical(rhs[[1]], as.name("c")) &&
               all(vapply(as.list(rhs)[-1L], function(x) {
                 is.character(x) && length(x) == 1L && !is.na(x)
               }, NA))) {
      unlist(as.list(rhs)[-1L], use.names = FALSE)
    } else NULL
    if (!is.null(vals) && is.character(a) && length(a) == 1L && !is.na(a)) {
      return(a %in% vals)
    }
    return(call("%in%", a, rhs))
  }
  if (op == "&" && length(expr) == 3L) {
    a <- simplify_group_elig(expr[[2]], grp_name)
    b <- simplify_group_elig(expr[[3]], grp_name)
    if (isFALSE(a) || isFALSE(b)) return(FALSE)
    if (isTRUE(a)) return(b)
    if (isTRUE(b)) return(a)
    return(call("&", a, b))
  }
  if (op == "|" && length(expr) == 3L) {
    a <- simplify_group_elig(expr[[2]], grp_name)
    b <- simplify_group_elig(expr[[3]], grp_name)
    if (isTRUE(a) || isTRUE(b)) return(TRUE)
    if (isFALSE(a)) return(b)
    if (isFALSE(b)) return(a)
    return(call("|", a, b))
  }
  args <- as.list(expr)
  args[-1L] <- lapply(args[-1L], simplify_group_elig, grp_name = grp_name)
  as.call(args)
}

# Conservative AST check: pure side-effect/warning/error-free condition expression
rx_pure_no_warn <- function(e) {
  if (is.symbol(e)) return(TRUE)
  if ((is.logical(e) || is.numeric(e) || is.character(e) || is.null(e)) && !is.object(e)) {
    return(TRUE)
  }
  if (!is.call(e) || !is.symbol(e[[1L]])) return(FALSE)
  fn <- as.character(e[[1L]])
  if (fn %in% c("(", "!", "is.na", "is.finite", "is.infinite", "is.nan", "+", "-") &&
      length(e) == 2L) {
    return(rx_pure_no_warn(e[[2L]]))
  }
  if (fn %in% c("&", "|", "==", "!=", "<", "<=", ">", ">=", "+", "-", "*", "%in%") &&
      length(e) == 3L) {
    return(rx_pure_no_warn(e[[2L]]) && rx_pure_no_warn(e[[3L]]))
  }
  if (fn == "c") {
    return(all(vapply(as.list(e)[-1L], rx_pure_no_warn, NA)))
  }
  FALSE
}

rx_is_bool_expr <- function(e, g) {
  e <- rl_unwrap_parens(e)
  if (is.logical(e) && length(e) == 1L) return(TRUE)
  if (is.symbol(e)) {
    nm <- as.character(e)
    return(nm %in% names(g) && is.logical(g[[nm]]) && !is.object(g[[nm]]))
  }
  is.call(e) && is.symbol(e[[1L]]) &&
    as.character(e[[1L]]) %in% c("!", "&", "|", "is.na", "is.finite", "is.infinite",
                                 "is.nan", "==", "!=", "<", "<=", ">", ">=", "%in%")
}

is_not_na_partner <- function(e) {
  e <- rl_unwrap_parens(e)
  if (!is.call(e) || length(e) != 2L || !identical(e[[1L]], as.name("!"))) return(FALSE)
  a <- rl_unwrap_parens(e[[2L]])
  is.call(a) && length(a) == 2L && identical(a[[1L]], as.name("is.na")) &&
    identical(a[[2L]], as.name(".partner"))
}

rx_conjuncts <- function(e) {
  e <- rl_unwrap_parens(e)
  if (is.call(e) && length(e) == 3L && identical(e[[1L]], as.name("&"))) {
    return(c(rx_conjuncts(e[[2L]]), rx_conjuncts(e[[3L]])))
  }
  list(e)
}

rx_when_safe <- function(when_quo, cp_w, g, globals, mnames, rel_names) {
  if (is.null(when_quo) || is_rx_no(cp_w)) return(FALSE)
  if (any(rx_draw_heads %in% cp_w$heads) || "n" %in% cp_w$heads) return(FALSE)
  if (rx_special_sym(cp_w$syms) || any(cp_w$syms %in% rel_names)) return(FALSE)
  e <- rlang::quo_get_expr(when_quo)
  if (!rx_pure_no_warn(e)) return(FALSE)
  if (!rx_heads_ok(cp_w$heads, abm_eval_env(when_quo, globals, n = 1L))) return(FALSE)
  gcols <- names(g)
  env <- rlang::quo_get_env(when_quo)
  own <- !cp_w$syms %in% c(mnames, ".group")
  if (any(own) && is.null(rx_sources(cp_w$syms[own], gcols, globals, env))) return(FALSE)
  has_arith <- any(c("+", "-", "*") %in% cp_w$heads)
  for (s in cp_w$syms) {
    if (s %in% gcols) {
      col <- g[[s]]
      if (!is.atomic(col) || is.object(col)) return(FALSE)
      if (has_arith && !is.numeric(col) && !is.logical(col)) return(FALSE)
    } else if (has_arith) {
      if (s %in% names(globals)) {
        gv <- globals[[s]]
        if ((!is.numeric(gv) && !is.logical(gv)) || is.object(gv)) return(FALSE)
      } else if (!s %in% c(".id", ".group_id", ".partner", ".cost", ".tick")) {
        return(FALSE)
      }
    }
  }
  TRUE
}

rx_unif_cmp_n <- function(expr, cols, globals, env, mnames) {
  expr <- rl_unwrap_parens(expr)
  if (!is.call(expr) || length(expr) != 3L || !is.symbol(expr[[1L]])) return(NULL)
  op <- as.character(expr[[1L]])
  if (!op %in% c("<", "<=", ">", ">=")) return(NULL)
  is_runif_n <- function(x) {
    x <- rl_unwrap_parens(x)
    is.call(x) && length(x) == 2L && is.null(names(x)) &&
      identical(x[[1L]], as.name("runif")) &&
      is.call(x[[2L]]) && length(x[[2L]]) == 1L && identical(x[[2L]][[1L]], as.name("n"))
  }
  rhs <- if (is_runif_n(expr[[2L]])) expr[[3L]]
         else if (is_runif_n(expr[[3L]])) expr[[2L]]
         else return(NULL)
  rhs <- rl_unwrap_parens(rhs)
  if (is.call(rhs) && length(rhs) == 2L && is.symbol(rhs[[1L]]) &&
      as.character(rhs[[1L]]) %in% c("+", "-") &&
      is.numeric(rhs[[2L]]) && length(rhs[[2L]]) == 1L) {
    return(list(globs = character(), scope = character()))
  }
  if ((is.numeric(rhs) || is.logical(rhs)) && length(rhs) == 1L) {
    return(list(globs = character(), scope = character()))
  }
  if (is.symbol(rhs)) {
    nm <- as.character(rhs)
    if (nm %in% c(cols, mnames, ".id", ".group", ".partner", ".role", ".group_id", ".cost", ".dist")) {
      return(NULL)
    }
    if (nm %in% names(globals) || nm == ".tick") {
      return(list(globs = nm, scope = character()))
    }
    if (exists(nm, envir = env)) {
      return(list(globs = character(), scope = nm))
    }
  }
  NULL
}

rx_birth_when_plan <- function(when_quo, cp_w, nm, g, globals, mnames, rel_names) {
  if (is_rx_no(cp_w) || any(cp_w$syms %in% rel_names) || rx_special_sym(cp_w$syms)) {
    return(list(kind = "normal"))
  }
  env <- rlang::quo_get_env(when_quo)
  if (!rx_heads_ok(cp_w$heads, abm_eval_env(when_quo, globals, n = 1L)) ||
      !rx_rng_heads_ok(cp_w$heads)) {
    return(list(kind = "normal"))
  }
  gcols <- names(g)
  own <- !cp_w$syms %in% c(mnames, ".group")
  if (any(own) && is.null(rx_sources(cp_w$syms[own], gcols, globals, env))) {
    return(list(kind = "normal"))
  }
  when_expr <- rlang::quo_get_expr(when_quo)
  conj <- rx_conjuncts(when_expr)
  simp <- lapply(conj, simplify_group_elig, grp_name = nm)
  is_f <- vapply(simp, isFALSE, NA)
  if (any(is_f)) {
    draw_idx <- integer()
    draw_info <- NULL
    for (k in which(!is_f)) {
      ck <- conj[[k]]
      cp_k <- rx_compile_memo(ck)
      if (is_rx_no(cp_k)) return(list(kind = "normal"))
      if (!any(rx_draw_heads %in% cp_k$heads) && !"n" %in% cp_k$heads &&
          rx_when_safe(rlang::new_quosure(ck, env = env), cp_k, g, globals, mnames, rel_names)) {
        next
      }
      if (!length(draw_idx)) {
        info <- rx_unif_cmp_n(ck, gcols, globals, env, mnames)
        if (!is.null(info)) {
          draw_idx <- k
          draw_info <- info
          next
        }
      }
      return(list(kind = "normal"))
    }
    if (!length(draw_idx)) return(list(kind = "skip"))
    return(list(kind = "rng_unif", globs = draw_info$globs, scope = draw_info$scope))
  }
  is_t <- vapply(simp, isTRUE, NA)
  if (any(is_t) && !all(is_t)) {
    for (k in which(is_t)) {
      ck <- conj[[k]]
      cp_k <- rx_compile_memo(ck)
      if (!rx_when_safe(rlang::new_quosure(ck, env = env), cp_k, g, globals, mnames, rel_names)) {
        return(list(kind = "normal"))
      }
    }
    rem <- Reduce(function(a, b) call("&", a, b), simp[!is_t])
    if (rx_is_bool_expr(rem, g)) {
      return(list(kind = "simplify", expr = rem))
    }
  }
  list(kind = "normal")
}

is_match_ew <- function(e) {
  if (!is.call(e)) return(TRUE)
  if (is.symbol(e[[1L]])) {
    fn <- as.character(e[[1L]])
    if (fn %in% c("&", "|", "!", "(")) {
      return(all(vapply(as.list(e)[-1L], is_match_ew, NA)))
    }
    if (fn == "%in%" && length(e) == 3L) {
      rhs <- rl_unwrap_parens(e[[3L]])
      rhs_ok <- is.atomic(rhs) || (is.call(rhs) && identical(rhs[[1L]], quote(c)) &&
        all(vapply(as.list(rhs)[-1L], is.atomic, NA)))
      return(rhs_ok && is_match_ew(e[[2L]]))
    }
  }
  is_elementwise(e)
}

# What narrows the candidates of a pairwise `among` before it is evaluated: its
# conjuncts `<col> == <own>`, `<col> < <own>` (and `<=`, `>`, `>=`,
# `abs(<col> - <own>) < <own>`, all on one column), where `<own>` reads the chooser
# and single values only, and those on the candidate alone. Rule numbers count from
# 0 within `exprs`; `NULL` where nothing narrows.
rl_among_index <- function(e, cols, rel_names) {
  exprs <- list()
  comp <- list()
  add <- function(x) {
    exprs[[length(exprs) + 1L]] <<- x
    comp[[length(comp) + 1L]] <<- rx_compile_memo(x)
    length(exprs) - 1L
  }
  side <- function(x, own) {
    if (!is_elementwise(x)) return(FALSE)
    cp <- rx_compile_memo(x)
    !is_rx_no(cp) && !any(cp$syms %in% c(rel_names, ".of", ".dist", ".dx", ".dy")) &&
      !(if (own) any(cp$syms %in% cols) else any(startsWith(cp$syms, "own_")))
  }
  is_col <- function(x) is.symbol(x) && as.character(x) %in% cols
  flip <- c("<" = ">", "<=" = ">=", ">" = "<", ">=" = "<=", "==" = "==")
  # `list(op, col, a, b)` of one comparison, or `NULL`
  read <- function(p) {
    if (!is.call(p) || length(p) != 3L || !is.symbol(p[[1]])) return(NULL)
    op <- as.character(p[[1]])
    if (!op %in% names(flip)) return(NULL)
    l <- rl_unwrap_parens(p[[2]])
    r <- rl_unwrap_parens(p[[3]])
    for (turn in 1:2) {
      if (is_col(l) && side(r, TRUE)) return(list(op = op, col = as.character(l), a = r, b = r))
      if (op %in% c("<", "<=") && rlang::is_call(l, "abs", n = 1L) && side(r, TRUE)) {
        d <- rl_unwrap_parens(l[[2]])
        if (rlang::is_call(d, "-", n = 2L)) {
          x <- rl_unwrap_parens(d[[2]])
          y <- rl_unwrap_parens(d[[3]])
          if (is_col(y)) { z <- x; x <- y; y <- z }
          if (is_col(x) && side(y, TRUE)) {
            return(list(op = paste0("abs", op), col = as.character(x), a = y, b = r))
          }
        }
      }
      z <- l; l <- r; r <- z
      op <- flip[[op]]
    }
    NULL
  }
  ix <- list(eq_col = "", eq_rule = integer(), col = "", op = integer(), r1 = integer(),
             r2 = integer(), mask = integer(), rest = FALSE)
  alone <- list()
  for (p in conjuncts(e)) {
    if (rl_is_excl_self(p)) next
    if (side(p, FALSE)) {
      alone <- c(alone, list(p))
      next
    }
    x <- read(p)
    if (is.null(x)) {
      ix$rest <- TRUE
    } else if (x$op == "==" && !nzchar(ix$eq_col)) {
      ix$eq_col <- x$col
      ix$eq_rule <- add(x$a)
    } else if (x$op != "==" && ix$col %in% c("", x$col)) {
      ix$col <- x$col
      ix$op <- c(ix$op, match(x$op, c("<", "<=", ">", ">=", "abs<", "abs<=")))
      ix$r1 <- c(ix$r1, add(x$a))
      ix$r2 <- c(ix$r2, add(x$b))
    } else {
      ix$rest <- TRUE
    }
  }
  if (length(alone)) ix$mask <- add(Reduce(function(a, b) call("&", a, b), alone))
  if (!length(exprs) || any(vapply(comp, is_rx_no, NA))) return(NULL)
  c(ix, list(exprs = exprs, comp = comp))
}

# A `cost =` that is a distance: `abs(<col> - own_<col>)` or `(<col> - own_<col>)^2`,
# added up over columns, `sqrt()` around it or not; `NULL` for any other
rl_cost_terms <- function(e) {
  e <- rl_unwrap_parens(e)
  root <- rlang::is_call(e, "sqrt", n = 1L) && is.null(names(e))
  if (root) e <- rl_unwrap_parens(e[[2]])
  cols <- character()
  sq <- logical()
  repeat {
    more <- rlang::is_call(e, "+", n = 2L)
    term <- rl_unwrap_parens(if (more) e[[3]] else e)
    power <- rlang::is_call(term, "^", n = 2L) && identical(term[[3]], 2)
    if (!power && !rlang::is_call(term, "abs", n = 1L)) return(NULL)
    d <- rl_unwrap_parens(term[[2]])
    if (!rlang::is_call(d, "-", n = 2L) || !is.symbol(d[[2]]) || !is.symbol(d[[3]])) return(NULL)
    ab <- c(as.character(d[[2]]), as.character(d[[3]]))
    ab <- ab[order(startsWith(ab, "own_"))]
    if (ab[[2]] != paste0("own_", ab[[1]])) return(NULL)
    cols <- c(ab[[1]], cols)
    sq <- c(power, sq)
    if (!more) break
    e <- rl_unwrap_parens(e[[2]])
  }
  list(cols = cols, sq = sq, root = root)
}

rl_match_ok <- function(step) !is.null(rl_match_shape(step))

rl_prep_match <- function(step, state) {
  sh <- planned(step, "rx_match", rl_match_shape(step))
  if (is.null(sh)) return(FALSE)
  rel_names <- relation_derived_names(state$relations)
  among_rel <- ""
  among_back <- FALSE
  conds <- sh$conds
  comp <- sh$comp
  has_among_prog <- !is.null(step$among) && is.null(sh$among_pair_cp) && is.null(sh$among_eq_col)
  if (length(rel_names)) {
    # `pair = "one_of"` with bare `among = .R` / `.R_back`
    if (step$pair == "one_of" && !is.null(step$among) &&
        rlang::is_symbol(rlang::quo_get_expr(step$among))) {
      rh <- resolve_relation_name(rlang::as_string(rlang::quo_get_expr(step$among)), state$relations)
      if (!is.null(rh) && is.null(rh$col)) {
        if (!is.null(sh$dot_by)) return(NULL)
        among_rel <- rh$rel
        among_back <- isTRUE(rh$back)
        ai <- match("among", names(conds))
        if (!is.na(ai)) {
          conds <- conds[-ai]
          comp <- comp[-ai]
        }
        has_among_prog <- FALSE
      }
    }
    msyms <- c(sh$by, sh$dot_by,
               unlist(lapply(comp, `[[`, "syms"), use.names = FALSE))
    if (any(msyms %in% rel_names)) return(NULL)
  }
  cols <- model_columns(state$groups)
  by_cols <- sh$by
  use_torus <- FALSE
  if (step$pair == "nearest" && is.null(step$cost) && is.null(step$by)) {
    if (is.null(state$space) || !identical(state$space$type, "continuous")) return(NULL)
    by_cols <- if (length(state$space$dims) == 1L) ".x" else c(".x", ".y")
    use_torus <- any(state$space$torus)
  }
  if (length(by_cols) && !all(by_cols %in% cols)) return(NULL)
  if (!is.null(sh$dot_by) && !sh$dot_by %in% cols) return(NULL)
  prog_g <- list(name = "", prog = NULL, cols = character(), globs = character(),
                 targets = character(), scope = character(), ew = FALSE)
  envs <- list()
  if (length(conds)) {
    q1 <- conds[[1]]
    env <- rlang::quo_get_env(q1)
    names <- unique(unlist(lapply(comp, `[[`, "syms"))) %||% character()
    if (rx_special_sym(names)) return(NULL)
    heads <- unique(unlist(lapply(comp, `[[`, "heads"))) %||% character()
    if (!rx_heads_ok(heads, abm_eval_env(q1, state$globals, n = 1L))) return(NULL)
    if (!rx_rng_heads_ok(heads)) return(NULL)
    src <- ifelse(names %in% cols, 1L, ifelse(names %in% names(state$globals) | names == ".tick", 2L, 3L))
    for (nm in names[src == 3L]) if (!exists(nm, envir = env)) return(NULL)
    pe <- rl_prog_entry(lapply(conds, rlang::quo_get_expr), comp, names, src)
    prog_g <- pe$entry
    if (any(src == 3L)) envs <- list(env)
  }
  groups <- list(prog_g)
  pair_code <- if (!is.null(sh$among_eq_col)) 8L else
    match(step$pair, c("random", "one_of", "opposite_group", "network", "nearest"))
  sp <- state$space %||% state$lattice
  dims <- if (!is.null(sp)) as.double(sp$dims) else double()
  torus <- if (!is.null(sp)) as.logical(rep_len(sp$torus %||% FALSE, length(dims))) else logical()
  cost_rel <- NULL
  pair_prog_cp <- sh$cost_cp %||% sh$among_pair_cp
  pair_prog_quo <- if (!is.null(sh$cost_cp)) step$cost else if (!is.null(sh$among_pair_cp)) {
    step$among %||% rlang::quo_set_expr(step$weight, TRUE)
  }
  among_ix <- NULL
  among_dist <- FALSE
  among_dist_strict <- FALSE
  among_dist_only <- FALSE
  if (!is.null(pair_prog_cp)) {
    cp <- pair_prog_cp
    cenv <- rlang::quo_get_env(pair_prog_quo)
    if (!rx_heads_ok(cp$heads, abm_eval_env(pair_prog_quo, state$globals, n = 1L))) return(NULL)
    if (!rx_rng_heads_ok(cp$heads)) return(NULL)
    rcp <- NULL
    db <- NULL
    if (is.null(sh$cost_cp) && ".dist" %in% cp$syms &&
        is_match_ew(rlang::quo_get_expr(pair_prog_quo)) && !"n" %in% cp$heads) {
      db <- dist_bound_key(rlang::quo_get_expr(pair_prog_quo))
      if (!is.null(db)) {
        cand_rcp <- rx_compile_memo(db$radius_expr)
        if (!is_rx_no(cand_rcp) &&
            !any(cand_rcp$syms %in% c(cols, ".dist", ".of", rel_names)) &&
            !any(startsWith(cand_rcp$syms, "own_")) &&
            !any(rx_draw_heads %in% cand_rcp$heads) &&
            rx_heads_ok(cand_rcp$heads, abm_eval_env(pair_prog_quo, state$globals, n = 1L))) {
          rcp <- cand_rcp
          among_dist <- TRUE
          among_dist_strict <- isTRUE(db$strict)
          among_dist_only <- length(db$rest) == 0L && is.null(sh$pair_weight_cp)
        }
      }
    }
    more <- list(sh$pair_weight_cp)
    if (!is.null(sh$pair_weight_cp) &&
        !rx_heads_ok(sh$pair_weight_cp$heads, abm_eval_env(step$weight, state$globals, n = 1L))) {
      return(NULL)
    }
    if (is.null(sh$cost_cp) && !among_dist) {
      among_ix <- rl_among_index(rlang::quo_get_expr(pair_prog_quo), cols, rel_names)
      if (!is.null(among_ix)) {
        more <- c(more, among_ix$comp)
        if (!rx_heads_ok(unique(unlist(lapply(among_ix$comp, `[[`, "heads"))),
                         abm_eval_env(pair_prog_quo, state$globals, n = 1L))) return(NULL)
      }
    }
    csyms <- unique(c(cp$syms, if (!is.null(rcp)) rcp$syms, unlist(lapply(more, `[[`, "syms"))))
    csrc <- integer(length(csyms))
    vkind <- integer(length(csyms))
    vcol <- character(length(csyms))
    cost_rel_syms <- character()
    for (j in seq_along(csyms)) {
      s <- csyms[[j]]
      if (s %in% rel_names) {
        csrc[[j]] <- 1L; vkind[[j]] <- 4L; vcol[[j]] <- s
        cost_rel_syms <- c(cost_rel_syms, s)
      } else if (s %in% cols) {
        csrc[[j]] <- 1L; vkind[[j]] <- 0L; vcol[[j]] <- s
      } else if (startsWith(s, "own_") && sub("^own_", "", s) %in% cols) {
        csrc[[j]] <- 1L; vkind[[j]] <- 1L; vcol[[j]] <- sub("^own_", "", s)
      } else if (s == ".of") {
        csrc[[j]] <- 1L; vkind[[j]] <- 2L; vcol[[j]] <- ".of"
      } else if (s == ".dist") {
        if (is.null(sp) || !".x" %in% cols) return(NULL)
        csrc[[j]] <- 1L; vkind[[j]] <- 3L; vcol[[j]] <- ".dist"
      } else if (s %in% names(state$globals) || s == ".tick") {
        csrc[[j]] <- 2L
      } else if (exists(s, envir = cenv)) {
        csrc[[j]] <- 3L
      } else {
        return(NULL)
      }
    }
    if (length(cost_rel_syms)) {
      cost_rel <- rl_build_rel_spec(cost_rel_syms, state$relations)
    }
    # (rule 0 the condition or cost, 1 the radius, then the weight and the index's)
    cexprs <- c(list(rlang::quo_get_expr(pair_prog_quo)), if (!is.null(rcp)) list(db$radius_expr))
    ccomp <- c(list(cp), if (!is.null(rcp)) list(rcp))
    pair_weight <- if (!is.null(sh$pair_weight_cp)) {
      cexprs <- c(cexprs, list(rlang::quo_get_expr(step$weight)))
      ccomp <- c(ccomp, list(sh$pair_weight_cp))
      length(ccomp) - 1L
    }
    if (!is.null(among_ix)) {
      for (k in c("eq_rule", "r1", "r2", "mask")) among_ix[[k]] <- among_ix[[k]] + length(ccomp)
      cexprs <- c(cexprs, among_ix$exprs)
      ccomp <- c(ccomp, among_ix$comp)
      among_ix$exprs <- among_ix$comp <- NULL
    }
    pe <- rl_prog_entry(cexprs, ccomp, csyms, csrc, cols = vcol)
    if (any(csrc == 3L)) envs <- c(envs, list(cenv))
    groups[[2L]] <- c(pe$entry, list(mcols = character(),
                                     wslot = as.integer(vkind[pe$o][pe$src == 1L])))
    pair_code <- if (!is.null(sh$cost_cp)) 6L else 7L
  }
  prune_groups <- FALSE
  active_groups <- character()
  elig_ew_ok <- is.null(step$eligible) ||
    (is_match_ew(rlang::quo_get_expr(step$eligible)) && !"n" %in% comp[["eligible"]]$heads)
  if (!is.null(step$eligible) && !has_among_prog && !nzchar(among_rel) &&
      length(state$groups) > 1L && elig_ew_ok) {
    gnames <- names(state$groups)
    if (step$pair %in% c("random", "opposite_group")) {
      active_groups <- gnames[gnames %in% possible_groups(rlang::quo_get_expr(step$eligible), gnames)]
      prune_groups <- length(active_groups) < length(gnames)
    } else if (step$pair == "one_of" && !is.null(step$among) &&
               is_match_ew(rlang::quo_get_expr(step$among)) &&
               !"n" %in% comp[["among"]]$heads) {
      ag1 <- possible_groups(rlang::quo_get_expr(step$eligible), gnames)
      ag2 <- possible_groups(rlang::quo_get_expr(step$among), gnames)
      active_groups <- gnames[gnames %in% union(ag1, ag2)]
      prune_groups <- length(active_groups) < length(gnames)
    }
  }
  two_group <- NULL
  cand_gnames <- if (prune_groups) active_groups else names(state$groups)
  if (pair_code == 3L && identical(by_cols, ".group") && length(sh$dot_by) == 1L &&
      !has_among_prog && !nzchar(among_rel) && !length(sh$roles) && !isTRUE(sh$has_weight) &&
      elig_ew_ok && length(cand_gnames) == 2L &&
      all(vapply(cand_gnames, function(s) nzchar(s) && grepl("^[a-z]+$", s), NA)) &&
      all(vapply(state$groups[cand_gnames], function(g) sh$dot_by %in% names(g), NA))) {
    tg_ok <- TRUE
    tg_specs <- vector("list", 2L)
    tg_progs <- list()
    tg_envs <- list()
    for (gi in 1:2) {
      gn <- cand_gnames[[gi]]
      gcols <- names(state$groups[[gn]])
      if (is.null(step$eligible)) {
        tg_specs[[gi]] <- list(group = gn, kind = 1L, col = "", pslot = -1L)
      } else {
        se <- simplify_group_elig(rlang::quo_get_expr(step$eligible), gn)
        if (isTRUE(se)) {
          tg_specs[[gi]] <- list(group = gn, kind = 1L, col = "", pslot = -1L)
        } else if (isFALSE(se)) {
          tg_specs[[gi]] <- list(group = gn, kind = 0L, col = "", pslot = -1L)
        } else if (rlang::is_symbol(se) && rlang::as_string(se) %in% gcols) {
          tg_specs[[gi]] <- list(group = gn, kind = 2L, col = rlang::as_string(se), pslot = -1L)
        } else {
          fake_q <- rlang::new_quosure(se, env = rlang::quo_get_env(step$eligible))
          fake_s <- rl_fake_rules(list(list(target = ".elig", quo = fake_q)))
          cp_e <- rx_compile_memo(se)
          if (is_rx_no(cp_e) || rx_special_sym(cp_e$syms) ||
              !rx_heads_ok(cp_e$heads, abm_eval_env(fake_q, state$globals, n = 1L)) ||
              !rx_rng_heads_ok(cp_e$heads)) {
            tg_ok <- FALSE
            break
          }
          pe <- rx_program(fake_s, 1L, gcols, state$globals)
          if (is_rx_no(pe)) {
            tg_ok <- FALSE
            break
          }
          if (length(pe$scope)) tg_envs <- c(tg_envs, list(pe$env))
          tg_progs[[length(tg_progs) + 1L]] <- list(
            name = gn, prog = pe$prog$.ptr, cols = pe$cols, globs = pe$globs,
            targets = character(), scope = pe$scope, ew = FALSE
          )
          tg_specs[[gi]] <- list(group = gn, kind = 3L, col = "",
                                 pslot = length(groups) + length(tg_progs) - 1L)
        }
      }
    }
    if (tg_ok) {
      groups <- c(groups, tg_progs)
      envs <- c(envs, tg_envs)
      two_group <- list(
        gnames = cand_gnames,
        kind = vapply(tg_specs, `[[`, 0L, "kind"),
        col = vapply(tg_specs, `[[`, "", "col"),
        pslot = vapply(tg_specs, `[[`, 0L, "pslot")
      )
    }
  }
  rl_scope_bind(list(kind = 7L, scope_match = FALSE, groups = groups,
                     mt = list(pair = pair_code,
                               roles = sh$roles %||% character(),
                               size = step$size, by = by_cols %||% character(),
                               dot_by = sh$dot_by %||% character(),
                               eligible = !is.null(step$eligible),
                               among = has_among_prog,
                               among_dist = among_dist,
                               among_dist_strict = among_dist_strict,
                               among_dist_only = among_dist_only,
                               among_ix = among_ix,
                               pair_weight = if (!is.null(sh$pair_weight_cp)) pair_weight,
                               among_rel = among_rel,
                               among_back = among_back,
                               cost_rel = cost_rel,
                               cost_terms = if (!is.null(sh$cost_cp)) {
                                 rl_cost_terms(rlang::quo_get_expr(step$cost))
                               },
                               cost_ew = !is.null(sh$cost_cp) &&
                                 is_elementwise(rlang::quo_get_expr(step$cost), nb_fast_fns),
                               has_weight = isTRUE(sh$has_weight),
                               use_torus = use_torus,
                               dims = dims, torus = torus,
                               prune_groups = prune_groups,
                               active_groups = active_groups,
                               two_group = two_group)), envs)
}

# FR6: `abm_death(when =)` natively: the condition compiled per group it applies
# to ([condition_routes()]), reading the standing match's columns as a rule does
rl_death_ok <- function(step) {
  !is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$when)))
}
rl_prep_death <- function(step, state) {
  if (!planned(step, "rx_death", rl_death_ok(step))) return(FALSE)
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names) && any(all.vars(rlang::quo_get_expr(step$when)) %in% rel_names)) {
    return(NULL)
  }
  fake <- planned(step, "rx_death_step",
                  rl_fake_rules(list(list(target = ".dead", quo = step$when))))
  mnames <- rl_aux_names(step, state, list(step$when), fake = fake)
  if (is.null(mnames)) return(NULL)
  applies <- condition_routes(step, state)
  wired_on <- if (!is.null(state$lattice) && !is.null(state$lattice$on)) state$lattice$on else ""
  when_expr <- rlang::quo_get_expr(step$when)
  when_cp <- rx_compile_memo(when_expr)
  when_env <- rlang::quo_get_env(step$when)
  groups <- list()
  envs <- list()
  for (nm in names(state$groups)[applies]) {
    wsafe <- rx_when_safe(step$when, when_cp, state$groups[[nm]], state$globals, mnames, rel_names)
    se <- if (wsafe) simplify_group_elig(when_expr, nm)
    if (wsafe && isFALSE(se)) next
    use_se <- wsafe && rx_is_bool_expr(se, state$groups[[nm]])
    dfake <- if (use_se) {
      rl_fake_rules(list(list(target = ".dead", quo = rlang::new_quosure(se, env = when_env))))
    } else {
      fake
    }
    p <- rx_program(dfake, 1L, names(state$groups[[nm]]), state$globals, match_names = mnames)
    if (is_rx_no(p)) return(NULL)
    if (length(p$scope)) envs <- c(envs, list(p$env))
    groups[[length(groups) + 1L]] <- list(name = nm, prog = p$prog$.ptr, cols = p$cols,
                                          globs = p$globs, targets = character(),
                                          scope = p$scope, ew = FALSE, mcols = p$mcols,
                                          when_partner = use_se && is_not_na_partner(se))
  }
  rl_scope_bind(list(kind = 8L, scope_match = FALSE, groups = groups,
                     death = list(prune = isTRUE(step$prune_edges), wired = wired_on)), envs)
}

# FR6: `abm_birth(when =)` natively (FR12: with `attach_via`): per group it applies
# to, programs for `when` (over the group), `times` and `cost` (over the
# parents) and `inherit` (over one row per offspring)
rl_fake_rules <- function(rules) {
  structure(list(rules = rules, by = NULL, plan = new.env(parent = emptyenv()), fake = TRUE),
            class = c("abm_rules", "abm_step"))
}
rl_birth_parts <- function(step) {
  list(when = if (!is.null(step$when)) rl_fake_rules(list(list(target = ".parent", quo = step$when))),
       times = if (!is.null(step$times)) rl_fake_rules(list(list(target = ".times", quo = step$times))),
       cost = if (length(step$cost)) rl_fake_rules(step$cost),
       inherit = if (length(step$inherit)) rl_fake_rules(step$inherit))
}
rl_birth_ok <- function(step) {
  targets <- vapply(c(step$cost, step$inherit), `[[`, "", "target")
  if (any(targets %in% c(".cell", "partner_.cell", ".id", ".group"))) return(FALSE)
  if (is.null(step$when)) {
    if (is_formula1(step$n)) return(FALSE)
    # `n =` ([birth_by_count()], FR12): each rule over the template as the rules
    # before it left it, with the newborns' ids; natively when no rule reads an
    # id, a group or an earlier target. `from = "parent"` is R's error there.
    if (identical(step$attach_via$from, "parent")) return(FALSE)
    rules <- c(step$cost, step$inherit)
    for (i in seq_along(rules)) {
      v <- all.vars(rlang::quo_get_expr(rules[[i]]$quo))
      if (any(v %in% c(".id", ".group", targets[seq_len(i - 1L)]))) return(FALSE)
    }
  }
  quos <- c(list(step$when, step$times), lapply(c(step$cost, step$inherit), `[[`, "quo"))
  all(vapply(Filter(Negate(is.null), quos), function(q) {
    !is_rx_no(rx_compile_memo(rlang::quo_get_expr(q)))
  }, NA))
}
rl_prep_birth <- function(step, state) {
  if (!planned(step, "rx_birth", rl_birth_ok(step))) return(FALSE)
  parts <- planned(step, "rx_birth_parts", rl_birth_parts(step))
  quos <- c(list(step$when, step$times), lapply(c(step$cost, step$inherit), `[[`, "quo"))
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names)) {
    btg <- vapply(c(step$cost, step$inherit), `[[`, "", "target")
    bsy <- unlist(lapply(Filter(Negate(is.null), quos), function(q) all.vars(rlang::quo_get_expr(q))),
                  use.names = FALSE)
    if (any(c(btg, bsy) %in% rel_names)) return(NULL)
  }
  mnames <- rl_aux_names(step, state, quos, fake = rl_fake_rules(lapply(Filter(Negate(is.null), quos), function(q) {
    list(target = ".x", quo = q)
  })))
  if (is.null(mnames)) return(NULL)
  wired_on <- if (!is.null(state$lattice)) state$lattice$on else NULL
  target_group <- ""
  if (is.null(step$when)) {
    if (is_formula1(step$n)) return(FALSE)
    if (!is.null(step$group)) {
      if (!step$group %in% names(state$groups)) return(NULL)
      if (!is.null(wired_on) && identical(step$group, wired_on)) return(NULL)
      target_group <- step$group
    } else {
      cand <- setdiff(names(state$groups), wired_on)
      if (length(cand) != 1L) return(NULL)
      target_group <- cand[[1]]
    }
    applies <- target_group
  } else {
    applies <- names(state$groups)[condition_routes(step, state)]
  }
  when_cp <- if (!is.null(step$when)) rx_compile_memo(rlang::quo_get_expr(step$when))
  when_env <- if (!is.null(step$when)) rlang::quo_get_env(step$when)
  groups <- list()
  envs <- list()
  for (nm in applies) {
    cols <- names(state$groups[[nm]])
    bp <- if (!is.null(step$when)) {
      rx_birth_when_plan(step$when, when_cp, nm, state$groups[[nm]], state$globals,
                         mnames, rel_names)
    } else {
      list(kind = "normal")
    }
    if (bp$kind == "skip") next
    if (bp$kind == "rng_unif") {
      if (length(bp$scope)) envs <- c(envs, list(when_env))
      groups[[length(groups) + 1L]] <- list(name = nm, part = "rng_unif", prog = NULL,
                                            cols = character(), globs = bp$globs,
                                            targets = character(), scope = bp$scope,
                                            ew = FALSE, mcols = character())
      next
    }
    for (part in names(parts)) {
      f <- parts[[part]]
      if (is.null(f)) next
      if (part == "when" && bp$kind == "simplify") {
        f <- rl_fake_rules(list(list(target = ".parent",
                                     quo = rlang::new_quosure(bp$expr, env = when_env))))
      }
      p <- rx_program(f, seq_along(f$rules), cols, state$globals, match_names = mnames)
      if (is_rx_no(p) && part == "when") return(NULL)
      # `times`/`cost`/`inherit` are only evaluated where there are parents: a
      # group they do not fit (Wolf-Sheep's patches have no `energy`) declines
      # only when it has parents
      if (is_rx_no(p) || (part %in% c("cost", "inherit") && !all(p$targets %in% cols))) {
        groups[[length(groups) + 1L]] <- list(name = nm, part = part, prog = NULL,
                                              cols = character(), globs = character(),
                                              targets = character(), scope = character(),
                                              ew = FALSE, mcols = character())
        next
      }
      if (length(p$scope)) envs <- c(envs, list(p$env))
      groups[[length(groups) + 1L]] <- list(name = nm, part = part, prog = p$prog$.ptr,
                                            cols = p$cols, globs = p$globs, targets = p$targets,
                                            scope = p$scope, ew = FALSE, mcols = p$mcols)
    }
  }
  # `as.integer(round(<times>))`, R's own functions over the counts
  rnd <- rx_compile_memo(quote(as.integer(round(.t))))
  round_prog <- planned(step, "rx_round", RxProgram$new(list(rx_bind(rnd$ir, ".t")), -1L))
  attach_code <- if (is.null(step$attach_via)) 0L
                 else if (identical(step$attach_via$from, "parent")) 1L
                 else if (identical(step$attach_via$from, "random_edge")) 3L
                 else 2L
  rl_scope_bind(list(kind = 9L, scope_match = FALSE, groups = groups,
                     birth = list(round = round_prog$.ptr,
                                  attach = attach_code,
                                  links = as.integer(step$links %||% 1L),
                                  count = if (is.null(step$when)) as.integer(step$n) else -1L,
                                  group = target_group,
                                  wired = wired_on %||% "")),
                envs)
}

# FR7/FR13/FR14 + Batch B: `abm_move()` on a lattice (random, random_empty,
# random_cell, stay, direction, uphill/downhill, when=, per-agent range=) or
# continuous space (`offset()`, `forward()`)
rl_move_ok <- function(step) {
  if (!is.null(step$when) && is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$when)))) {
    return(FALSE)
  }
  if (!is.null(step$range_quo) && is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$range_quo)))) {
    return(FALSE)
  }
  if (identical(step$mode, "stay")) return(TRUE)
  if (step$mode %in% c("offset", "forward")) {
    return(all(vapply(step$move_args, function(q) !is_rx_no(rx_compile_memo(rlang::quo_get_expr(q))), NA)))
  }
  if (identical(step$mode, "direction")) {
    # FR13: a compiled heading that does not draw (it is evaluated after the
    # movers' order is drawn)
    cp <- rx_compile_memo(rlang::quo_get_expr(step$direction))
    return(!is_rx_no(cp) && !any(rx_draw_heads %in% cp$heads))
  }
  if (step$mode %in% c("uphill", "downhill")) {
    cp <- rx_compile_memo(rlang::quo_get_expr(step$expr))
    return(!is_rx_no(cp))
  }
  step$mode %in% c("random_neighbour", "random_empty_neighbour", "random_empty", "random_cell")
}
rl_prep_move <- function(step, state) {
  if (!planned(step, "rx_move", rl_move_ok(step))) return(FALSE)
  if (identical(step$mode, "stay")) {
    return(list(kind = 10L, scope_match = FALSE, groups = list(),
                mv = list(mode = 1L, who = character(), avoid = FALSE, lattice = NULL,
                          nb = NULL, x = NULL, y = NULL, ncell = 0L, dir = NULL,
                          range = 1L, axes = FALSE, grad = 0L, on = "",
                          has_when = FALSE, has_range = FALSE)))
  }
  prep_move_when <- function(who, mnames = character()) {
    wfake <- planned(step, "rx_move_when",
                     rl_fake_rules(list(list(target = ".when", quo = step$when))))
    pw <- rx_program(wfake, 1L, model_columns(state$groups[who]), state$globals, match_names = mnames)
    if (is_rx_no(pw)) return(NULL)
    list(env = if (length(pw$scope)) list(pw$env) else list(),
         entry = list(name = "", part = "when", prog = pw$prog$.ptr,
                      cols = pw$cols, globs = pw$globs, targets = character(),
                      scope = pw$scope, ew = FALSE, mcols = pw$mcols))
  }
  if (step$mode %in% c("offset", "forward")) {
    sp <- state$space
    if (is.null(sp) || !identical(sp$type, "continuous")) return(NULL)
    dims <- as.double(sp$dims)
    nd <- length(dims)
    torus <- as.logical(rep_len(sp$torus, nd))
    if (identical(step$mode, "offset") && length(step$move_args) != nd) return(NULL)
    with_x <- names(state$groups)[vapply(state$groups, function(g) ".x" %in% names(g), NA)]
    if (!is.null(sp$patches) && !is.null(sp$on)) {
      with_x <- setdiff(with_x, sp$on)
    }
    who <- step$who %||% with_x
    if (!length(who) || !all(who %in% with_x)) return(NULL)
    if (nd == 2L && !all(vapply(state$groups[who], function(g) ".y" %in% names(g), NA))) {
      return(NULL)
    }
    groups <- list()
    envs <- list()
    if (!is.null(step$when)) {
      if (length(cell_vars(list(step$when))) > 0L) return(NULL)
      mw <- prep_move_when(who)
      if (is.null(mw)) return(NULL)
      envs <- c(envs, mw$env)
      groups[[length(groups) + 1L]] <- mw$entry
    }
    mfake <- planned(step, "rx_move_cont", rl_fake_rules(lapply(step$move_args, function(q) {
      list(target = ".d", quo = q)
    })))
    for (nm in who) {
      p <- rx_program(mfake, seq_along(step$move_args), names(state$groups[[nm]]), state$globals)
      if (is_rx_no(p)) return(NULL)
      if (length(p$scope)) envs <- c(envs, list(p$env))
      groups[[length(groups) + 1L]] <- list(name = nm, prog = p$prog$.ptr, cols = p$cols,
                                            globs = p$globs, targets = character(),
                                            scope = p$scope, ew = FALSE, mcols = character())
    }
    return(rl_scope_bind(list(kind = 10L, scope_match = FALSE, groups = groups,
         mv = list(mode = if (identical(step$mode, "offset")) 5L else 6L,
                   who = who, avoid = FALSE, lattice = NULL, nb = NULL,
                   x = if (!is.null(sp$patches)) as.integer(sp$patches) else NULL,
                   y = NULL, ncell = 0L, dir = NULL, range = 1L,
                   axes = FALSE, grad = 0L,
                   on = if (!is.null(sp$patches)) sp$on else "",
                   has_when = !is.null(step$when), has_range = FALSE,
                   space = sp, dims = dims, torus = torus)), envs))
  }
  lat <- state$lattice
  if (is.null(lat)) return(NULL)
  along_ok <- is.null(step$along) || identical(step$along, "space") ||
    (!is.null(lat$on) && identical(step$along, lat$on)) ||
    (identical(step$along, "network") && is.null(state$space))
  if (!along_ok) return(NULL)
  with_cell <- names(state$groups)[vapply(state$groups, function(g) ".cell" %in% names(g), NA)]
  who <- step$who %||% with_cell
  # an unknown group, or one not on the lattice, is R's error
  if (!length(who) || !all(who %in% with_cell)) return(NULL)
  if (!is.list(lat$nb) || !is.null(lat$x) && !is.atomic(lat$x)) return(NULL)
  groups <- list()
  envs <- list()
  dir <- NULL
  grad <- if (identical(step$mode, "uphill")) 1L else if (identical(step$mode, "downhill")) -1L else 0L
  on <- ""
  # cell_<col> check for when / direction / range_quo
  aux_quos <- Filter(Negate(is.null), list(step$when, step$direction, step$range_quo))
  ccols <- cell_vars(aux_quos)
  mnames <- if (length(ccols)) {
    if (is.null(lat$on) || !lat$on %in% names(state$groups) ||
        !all(ccols %in% names(state$groups[[lat$on]]))) return(NULL)
    paste0("cell_", ccols)
  } else character()
  if (!is.null(step$when)) {
    mw <- prep_move_when(who, mnames)
    if (is.null(mw)) return(NULL)
    envs <- c(envs, mw$env)
    groups[[length(groups) + 1L]] <- mw$entry
  }
  if (!is.null(step$range_quo)) {
    rfake <- planned(step, "rx_move_range",
                     rl_fake_rules(list(list(target = ".range", quo = step$range_quo))))
    for (nm in who) {
      pr <- rx_program(rfake, 1L, names(state$groups[[nm]]), state$globals, match_names = mnames)
      if (is_rx_no(pr)) return(NULL)
      if (length(pr$scope)) envs <- c(envs, list(pr$env))
      groups[[length(groups) + 1L]] <- list(name = nm, part = "range", prog = pr$prog$.ptr,
                                            cols = pr$cols, globs = pr$globs,
                                            targets = character(), scope = pr$scope,
                                            ew = FALSE, mcols = pr$mcols)
    }
  }
  if (identical(step$mode, "direction") || isTRUE(step$axes_only)) {
    dir <- lat$dir_nb
    if (!is.list(dir) || is.null(names(dir))) return(NULL)
  }
  if (identical(step$mode, "direction")) {
    fake <- planned(step, "rx_move_dir",
                    rl_fake_rules(list(list(target = ".heading", quo = step$direction))))
    for (nm in who) {
      p <- rx_program(fake, 1L, names(state$groups[[nm]]), state$globals, match_names = mnames)
      if (is_rx_no(p)) return(NULL)
      if (length(p$scope)) envs <- c(envs, list(p$env))
      groups[[length(groups) + 1L]] <- list(name = nm, prog = p$prog$.ptr, cols = p$cols,
                                            globs = p$globs, targets = character(),
                                            scope = p$scope, ew = FALSE, mcols = p$mcols)
    }
  } else if (grad != 0L) {
    on <- lat$on %||% ""
    wired <- if (nzchar(on)) state$groups[[on]] else NULL
    if (nzchar(on) && (is.null(wired) || !nrow(wired))) return(NULL)
    cp <- rx_compile_memo(rlang::quo_get_expr(step$expr))
    env <- rlang::quo_get_env(step$expr)
    if (!rx_heads_ok(cp$heads, abm_eval_env(step$expr, state$globals, n = 1L))) return(NULL)
    if (!rx_rng_heads_ok(cp$heads)) return(NULL)
    wcols <- if (!is.null(wired)) names(wired) else c(".id", ".x", if (!is.null(lat$y)) ".y")
    reserved <- c(".id", ".group", ".x", ".y", ".cell")
    for (nm in who) {
      mcols <- names(state$groups[[nm]])
      m_over <- setdiff(mcols, reserved)
      syms <- cp$syms
      src <- integer(length(syms))
      col_nm <- character(length(syms))
      vkind <- integer(length(syms))
      for (j in seq_along(syms)) {
        s <- syms[[j]]
        if (startsWith(s, "own_") && sub("^own_", "", s) %in% mcols) {
          src[[j]] <- 1L; col_nm[[j]] <- sub("^own_", "", s); vkind[[j]] <- 1L
        } else if (s == ".dist") {
          sp <- state$space %||% lat
          if (is.null(sp) || !".x" %in% wcols || !".x" %in% mcols) return(NULL)
          src[[j]] <- 1L; col_nm[[j]] <- ".dist"; vkind[[j]] <- 2L
        } else if (s %in% m_over) {
          src[[j]] <- 1L; col_nm[[j]] <- s; vkind[[j]] <- 1L
        } else if (s %in% wcols) {
          src[[j]] <- 1L; col_nm[[j]] <- s; vkind[[j]] <- 0L
        } else if (s %in% names(state$globals) || s == ".tick") {
          src[[j]] <- 2L
        } else if (exists(s, envir = env)) {
          src[[j]] <- 3L
        } else {
          return(NULL)
        }
      }
      pe <- rl_prog_entry(list(rlang::quo_get_expr(step$expr)), list(cp), syms, src,
                          cols = col_nm, name = nm)
      if (any(src == 3L)) envs <- c(envs, list(env))
      groups[[length(groups) + 1L]] <- c(pe$entry, list(mcols = character(),
                                                        wslot = as.integer(vkind[pe$o][pe$src == 1L])))
    }
  }
  mode_code <- if (step$mode %in% c("random_empty", "random_cell")) 2L
               else if (identical(step$mode, "direction")) 3L
               else if (grad != 0L) 4L
               else 0L
  sp_grad <- if (grad != 0L) state$space %||% lat else NULL
  dims_g <- if (!is.null(sp_grad)) as.double(sp_grad$dims) else double()
  torus_g <- if (!is.null(sp_grad)) as.logical(rep_len(sp_grad$torus %||% FALSE, length(dims_g))) else logical()
  rl_scope_bind(list(kind = 10L, scope_match = FALSE, groups = groups,
       mv = list(mode = mode_code, who = who, avoid = isTRUE(step$avoid_occupied),
                 lattice = lat, nb = lat$nb, x = lat$x, y = lat$y %||% NULL,
                 ncell = as.integer(lat$ncell), dir = dir,
                 range = as.integer(step$range %||% 1L), axes = isTRUE(step$axes_only),
                 grad = grad, on = on,
                 has_when = !is.null(step$when),
                 has_range = !is.null(step$range_quo),
                 dims = dims_g, torus = torus_g)), envs)
}

# FR14: `abm_draw()` natively ([run_draw()]): rules evaluated over the edge
# table (excluding `.draw_*`/`.back_*`), once per edge or twice for `"endpoint"`,
# written to `.draw_<target>` and `.back_<target>`, clearing `state$stale_draws`
rl_draw_ok <- function(step) {
  !any(vapply(rx_rules(step), is_rx_no, NA))
}
rl_prep_draw <- function(step, state) {
  if (!planned(step, "rx_draw", rl_draw_ok(step))) return(FALSE)
  topo <- rl_topo_spec(step$via, state)
  if (is.null(topo)) return(NULL)
  edges <- state[[topo$efield]]
  if (is.null(edges)) return(NULL)
  agent_cols <- setdiff(model_columns(state$groups), c(".id", ".group"))
  tg <- vapply(step$rules, `[[`, "", "target")
  if (any(tg %in% agent_cols)) return(NULL)
  enms <- names(edges)
  vcols <- enms[!startsWith(enms, ".draw_") & !startsWith(enms, ".back_")]
  p <- rx_program(step, seq_along(step$rules), vcols, state$globals)
  if (is_rx_no(p)) return(NULL)
  rl_scope_bind(list(kind = 16L, scope_match = FALSE,
       groups = list(list(name = "", prog = p$prog$.ptr, cols = p$cols, globs = p$globs,
                          targets = paste0(".draw_", tg), scope = p$scope, ew = FALSE,
                          all_targets = paste0(".back_", tg))),
       draw = list(endpoint = identical(step$each, "endpoint"), efield = topo$efield)),
    if (length(p$scope)) list(p$env))
}

# FR15a + relation `via =`: network and relation `abm_link()` / `abm_unlink()`
rl_link_ok <- function(step) {
  (is.null(step$when) || !is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$when)))) &&
    (is.null(step$to) || !is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$to)))) &&
    (!length(step$rules) ||
      all(vapply(step$rules, function(r) !is_rx_no(rx_compile_memo(rlang::quo_get_expr(r$quo))), NA)))
}
rl_prep_link <- function(step, state) {
  if (!planned(step, "rx_link", rl_link_ok(step))) return(FALSE)
  is_rel <- !is.null(step$via)
  tg <- character()
  rel_spec <- NULL
  rel_mnames <- character()
  if (!is_rel) {
    if (mentions_relation(step$when, state$relations)) return(NULL)
    quos <- if (!is.null(step$when)) list(step$when) else list()
    fake_key <- "rx_link_fake"
    fake_tg <- ".keep"
  } else {
    rel <- state$relations[[step$via]]
    if (is.null(rel)) return(NULL)
    if (length(step$rules)) tg <- vapply(step$rules, `[[`, "", "target")
    if (!all(tg %in% rel$cols)) return(NULL)
    quos <- c(if (!is.null(step$when)) list(step$when),
              if (!is.null(step$to)) list(step$to),
              lapply(step$rules %||% list(), `[[`, "quo"))
    rel_names <- relation_derived_names(state$relations)
    if (length(rel_names) && length(quos)) {
      qsyms <- unique(unlist(lapply(quos, function(q) all.vars(rlang::quo_get_expr(q))), use.names = FALSE))
      rel_rd <- intersect(qsyms, rel_names)
      if (length(rel_rd)) {
        rel_mnames <- rel_rd
        rel_spec <- rl_build_rel_spec(rel_rd, state$relations)
      }
    }
    fake_key <- "rx_link_rel_fake"
    fake_tg <- ".link"
  }
  groups <- list()
  envs <- list()
  if (length(quos)) {
    fake <- planned(step, fake_key, rl_fake_rules(lapply(quos, function(q) {
      list(target = fake_tg, quo = q)
    })))
    cols <- model_columns(state$groups)
    mnames <- rl_aux_names(step, state, quos, fake = fake, cols = cols)
    if (is.null(mnames)) return(NULL)
    mnames <- union(mnames, rel_mnames)
    p <- rx_program(fake, seq_along(quos), cols, state$globals, match_names = mnames)
    if (is_rx_no(p)) return(NULL)
    if (length(p$scope)) envs <- list(p$env)
    groups <- list(list(name = "", prog = p$prog$.ptr, cols = p$cols, globs = p$globs,
                        targets = tg, scope = p$scope, ew = FALSE, mcols = p$mcols))
  }
  link_desc <- list(drop = isTRUE(step$drop), when = !is.null(step$when),
                    via = step$via %||% "", has_to = is_rel && !is.null(step$to))
  if (is_rel) link_desc$rel <- rel_spec
  rl_scope_bind(list(kind = 18L, scope_match = FALSE, groups = groups, link = link_desc), envs)
}

# Match `lapply(col, unlist)` or `lapply(col, function(v) unlist(v))` for list-valued `to =`
rl_tell_lapply_unlist <- function(e) {
  if (!(is.call(e) && length(e) == 3L && is.symbol(e[[1]]) &&
        identical(as.character(e[[1]]), "lapply") && is.null(names(e)) &&
        is.symbol(e[[2]]))) {
    return(NULL)
  }
  f <- e[[3]]
  if (is.symbol(f) && identical(as.character(f), "unlist")) {
    return(as.character(e[[2]]))
  }
  if (is.call(f) && length(f) >= 3L && is.symbol(f[[1]]) &&
      identical(as.character(f[[1]]), "function")) {
    fml <- f[[2]]
    if (length(fml) == 1L && identical(fml[[1]], rlang::missing_arg())) {
      pnm <- names(fml)[[1]]
      body <- f[[3]]
      while (is.call(body) && is.symbol(body[[1]]) &&
             as.character(body[[1]]) %in% c("(", "{") && length(body) == 2L) {
        body <- body[[2]]
      }
      if (is.call(body) && length(body) == 2L && is.symbol(body[[1]]) &&
          identical(as.character(body[[1]]), "unlist") && is.null(names(body)) &&
          is.symbol(body[[2]]) && identical(as.character(body[[2]]), pnm)) {
        return(as.character(e[[2]]))
      }
    }
  }
  NULL
}

# FR7/FR15a + Batch B: `abm_tell(to = <id> | <list_col> | "neighbours")` natively ([run_tell()],
# including `.order =`, `via =`, `space_edges`, `.resolve = "add"`, `cell_<col>`)
rl_tell_ok <- function(step) {
  if (!step$to %in% c("id", "neighbours") ||
      !step$resolve %in% c("last", "first", "sum", "add", "mean", "error", "collect", "min", "max")) {
    return(FALSE)
  }
  if (any(vapply(step$rules, function(r) r$target %in% c(".cell", "partner_.cell", ".id"), NA))) {
    return(FALSE)
  }
  to_is_lapply <- identical(step$to, "id") &&
    !is.null(rl_tell_lapply_unlist(rlang::quo_get_expr(step$to_quo)))
  quos <- c(list(step$when),
            if (identical(step$to, "id") && !to_is_lapply) list(step$to_quo),
            list(step$order), lapply(step$rules, `[[`, "quo"))
  all(vapply(Filter(Negate(is.null), quos), function(q) {
    !is_rx_no(rx_compile_memo(rlang::quo_get_expr(q)))
  }, NA))
}
rl_prep_tell <- function(step, state) {
  if (!planned(step, "rx_tell", rl_tell_ok(step))) return(FALSE)
  to_nb <- identical(step$to, "neighbours")
  efield <- "edges"
  if (to_nb) {
    topo <- rl_topo_spec(step$via, state)
    if (is.null(topo)) return(NULL)
    efield <- topo$efield
  }
  cols <- model_columns(state$groups)
  to_list_col <- ""
  to_unlist <- FALSE
  if (!to_nb) {
    te <- rlang::quo_get_expr(step$to_quo)
    lu <- rl_tell_lapply_unlist(te)
    if (!is.null(lu)) {
      env <- abm_eval_env(step$to_quo, state$globals, n = 1L)
      if (!identical(get0("lapply", envir = env, mode = "function"), base::lapply) ||
          !identical(get0("unlist", envir = env, mode = "function"), base::unlist) ||
          !lu %in% cols) {
        return(NULL)
      }
      to_list_col <- lu
      to_unlist <- TRUE
    } else if (is.symbol(te)) {
      nm <- as.character(te)
      if (nm %in% cols && any(vapply(state$groups, function(g) {
        nm %in% names(g) && is.list(g[[nm]])
      }, NA))) {
        to_list_col <- nm
        to_unlist <- FALSE
      }
    }
  }
  use_list_to <- nzchar(to_list_col)
  quos <- c(if (!is.null(step$when)) list(step$when),
            if (!to_nb && !use_list_to) list(step$to_quo),
            if (!is.null(step$order)) list(step$order),
            lapply(step$rules, `[[`, "quo"))
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names)) {
    ttg <- vapply(step$rules, `[[`, "", "target")
    tsy <- c(unlist(lapply(quos, function(q) all.vars(rlang::quo_get_expr(q))), use.names = FALSE),
             if (use_list_to) to_list_col)
    if (any(c(ttg, tsy) %in% rel_names)) return(NULL)
  }
  fake_key <- if (use_list_to) "rx_tell_list_fake" else "rx_tell_fake"
  fake <- planned(step, fake_key, rl_fake_rules(lapply(quos, function(q) {
    list(target = ".tell", quo = q)
  })))
  mnames <- rl_aux_names(step, state, quos, fake = fake, cols = cols)
  if (is.null(mnames)) return(NULL)
  p <- rx_program(fake, seq_along(quos), cols, state$globals, match_names = mnames)
  if (is_rx_no(p)) return(NULL)
  rl_scope_bind(list(kind = 11L, scope_match = FALSE,
                     groups = list(list(name = "", prog = p$prog$.ptr, cols = p$cols,
                                        globs = p$globs, targets = vapply(step$rules, `[[`, "", "target"),
                                        scope = p$scope, ew = FALSE, mcols = p$mcols)),
                     tell = list(when = !is.null(step$when), resolve = step$resolve,
                                 ask = isTRUE(step$ask),
                                 nb = to_nb, order = !is.null(step$order), efield = efield,
                                 to_list_col = to_list_col, to_unlist = to_unlist)),
                if (length(p$scope)) list(p$env))
}

# FR8: `abm_sequential()` natively ([run_sequential()]): every rule compiled,
# each group's rules (as [applicable_rules()] routes them) one program evaluated
# agent by agent; `.order` compiled over the groups stacked. No relation, no
# `.cell` and no new column (R adds it and routes the rules again).
rl_seq_ok <- function(step) {
  (is.null(step$when) || !is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$when)))) &&
    !any(vapply(step$rules, function(r) r$target %in% c(".cell", "partner_.cell"), NA)) &&
    !any(vapply(rx_rules(step), is_rx_no, NA)) &&
    (is.null(step$order) || !is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$order))))
}
rl_prep_seq <- function(step, state) {
  if (!planned(step, "rx_seq", rl_seq_ok(step))) return(FALSE)
  groups <- state$groups
  cols_all <- model_columns(groups)
  gl <- names(state$globals)
  targets <- vapply(step$rules, `[[`, "", "target")
  syms <- unique(unlist(lapply(rx_rules(step), `[[`, "syms"))) %||% character()
  # `n` is the agent's own `n()` in the R engine's mask; a `partner_` column of
  # the model's, or a target that is both a global and a column, reads otherwise
  if ("n" %in% c(cols_all, syms) || any(startsWith(cols_all, "partner_")) ||
      any(targets %in% gl & targets %in% cols_all)) return(NULL)
  rel_spec <- NULL
  rel_mnames <- character()
  rel_tg_names <- character()
  if (length(state$relations)) {
    rel_names <- relation_derived_names(state$relations)
    rel_tg <- intersect(targets, rel_names)
    rel_rd <- intersect(syms, rel_names)
    rel_all <- union(rel_rd, rel_tg)
    if (length(rel_all)) {
      rel_spec <- rl_build_rel_spec(rel_all, state$relations, rel_tg)
      if (is.null(rel_spec)) return(NULL)
      rel_mnames <- rel_rd
      rel_tg_names <- rel_tg
    }
  }
  quos <- c(lapply(step$rules, `[[`, "quo"), if (!is.null(step$when)) list(step$when))
  mnames <- rl_aux_names(step, state, quos, cols = cols_all, check_partner = FALSE, memo_mnames = TRUE)
  if (is.null(mnames)) return(NULL)
  mnames <- union(mnames, rel_mnames)
  out <- list()
  envs <- list()
  for (nm in names(groups)) {
    gnames <- names(groups[[nm]])
    idx <- applicable_rules(step, gnames, groups, state$globals)
    if (!length(idx)) next
    tg <- targets[idx]
    if (!all(startsWith(tg, "partner_") | tg %in% gnames | tg %in% gl | tg %in% rel_tg_names)) {
      return(NULL)
    }
    p <- rx_program(step, idx, gnames, state$globals, match_names = mnames)
    if (is_rx_no(p)) return(NULL)
    if (length(p$scope)) envs <- c(envs, list(p$env))
    wslot <- match(tg, p$names) - 1L
    wslot[is.na(wslot)] <- -1L
    out[[length(out) + 1L]] <- list(name = nm, prog = p$prog$.ptr, cols = p$cols,
                                    globs = p$globs, targets = tg, scope = p$scope,
                                    ew = FALSE, mcols = p$mcols, wslot = as.integer(wslot))
  }
  if (!is.null(step$when)) {
    w_routes <- condition_routes(step, state)
    w_fake <- planned(step, "rx_seq_when",
                      rl_fake_rules(list(list(target = ".when", quo = step$when))))
    for (nm in names(groups)[w_routes]) {
      p <- rx_program(w_fake, 1L, names(groups[[nm]]), state$globals, match_names = mnames)
      if (is_rx_no(p)) return(NULL)
      if (length(p$scope)) envs <- c(envs, list(p$env))
      out[[length(out) + 1L]] <- list(name = nm, part = "when", prog = p$prog$.ptr,
                                      cols = p$cols, globs = p$globs, targets = character(),
                                      scope = p$scope, ew = FALSE, mcols = p$mcols,
                                      wslot = integer())
    }
  }
  if (!is.null(step$order)) {
    if (planned(step, "order_match", reads_match(list(step$order))) ||
        mentions_relation(step$order, state$relations) ||
        length(cell_vars(list(step$order))) > 0L) return(NULL)
    fake <- planned(step, "rx_seq_order",
                    rl_fake_rules(list(list(target = ".order", quo = step$order))))
    p <- rx_program(fake, 1L, cols_all, state$globals)
    if (is_rx_no(p)) return(NULL)
    if (length(p$scope)) envs <- c(envs, list(p$env))
    out[[length(out) + 1L]] <- list(name = "", part = "order", prog = p$prog$.ptr,
                                    cols = p$cols, globs = p$globs, targets = character(),
                                    scope = p$scope, ew = FALSE, mcols = character(),
                                    wslot = integer())
  }
  rl_scope_bind(list(kind = 12L, scope_match = FALSE, groups = out,
                     seq = list(order = !is.null(step$order),
                                scope_pop = identical(step$scope %||% "match", "population"),
                                when = !is.null(step$when),
                                rel = rel_spec)), envs)
}

# FR15b: `abm_pairs(via = <rel>, ..., .when =)` natively ([run_pairs()]):
# `.when` (optional) and rules compiled over the relation's edge columns plus
# `from_<col>` / `to_<col>`, globals and scope; existing target columns only
# (a new column goes to R once so it updates `rel$cols` and `rel$defaults`)
rl_pairs_ok <- function(step) {
  (is.null(step$when) || !is_rx_no(rx_compile_memo(rlang::quo_get_expr(step$when)))) &&
    !any(vapply(rx_rules(step), is_rx_no, NA))
}
rl_prep_pairs <- function(step, state) {
  if (!rl_pairs_ok(step)) return(FALSE)
  rel <- state$relations[[step$via]]
  if (is.null(rel)) return(NULL)
  ecols <- names(rel$edges)
  tg <- vapply(step$rules, `[[`, "", "target")
  if (!all(tg %in% ecols)) return(NULL)
  quos <- c(if (!is.null(step$when)) list(step$when), lapply(step$rules, `[[`, "quo"))
  envs <- lapply(quos, rlang::quo_get_env)
  if (!all(vapply(envs, identical, NA, envs[[1]]))) return(NULL)
  env <- envs[[1]]
  comp <- lapply(quos, function(q) rx_compile_memo(rlang::quo_get_expr(q)))
  if (any(vapply(comp, is_rx_no, NA))) return(NULL)
  heads <- unique(unlist(lapply(comp, `[[`, "heads"))) %||% character()
  if (!rx_heads_ok(heads, abm_eval_env(quos[[1]], state$globals, n = 1L))) return(NULL)
  if (!rx_rng_heads_ok(heads)) return(NULL)
  acols <- model_columns(state$groups)
  syms <- unique(unlist(lapply(comp, `[[`, "syms"))) %||% character()
  if (rx_special_sym(syms)) return(NULL)
  src <- integer(length(syms))
  vkind <- integer(length(syms))
  vcol <- character(length(syms))
  for (j in seq_along(syms)) {
    s <- syms[[j]]
    if (startsWith(s, "from_") && sub("^from_", "", s) %in% acols) {
      src[[j]] <- 1L; vkind[[j]] <- 1L; vcol[[j]] <- sub("^from_", "", s)
    } else if (startsWith(s, "to_") && sub("^to_", "", s) %in% acols) {
      src[[j]] <- 1L; vkind[[j]] <- 2L; vcol[[j]] <- sub("^to_", "", s)
    } else if (s %in% ecols) {
      src[[j]] <- 1L; vkind[[j]] <- 0L; vcol[[j]] <- s
    } else if (s %in% names(state$globals) || s == ".tick") {
      src[[j]] <- 2L
    } else if (exists(s, envir = env)) {
      src[[j]] <- 3L
    } else {
      return(NULL)
    }
  }
  pe <- rl_prog_entry(lapply(quos, rlang::quo_get_expr), comp, syms, src,
                      cols = vcol, targets = tg)
  rl_scope_bind(list(kind = 19L, scope_match = FALSE,
       groups = list(c(pe$entry, list(mcols = character(),
                                      wslot = as.integer(vkind[pe$o][pe$src == 1L])))),
       pairs = list(via = step$via, when = !is.null(step$when))),
    if (any(src == 3L)) list(env))
}

# the network neighbour shapes the loop folds natively: every rule `sum()` or
# `mean()` of a compiled elementwise argument ([neighbour_fast()]'s shapes), no
# lattice direction, no `within`
# FR13: network `any()`/`all()` ([network_view()] then [neighbour_aggregate()]):
# compiled per schema only (its own loop kind, 15, so the slot is not keyed by
# the edges); the native step reads the neighbour table from `state$nb_cache`
# when it is the current edges' (else R builds it, as it would)
rl_prep_nb_anyall <- function(step, state) {
  shapes <- planned(step, "rl_nbshapes", rl_nb_shapes(step))
  topo <- rl_topo_spec(step$via, state)
  if (is.null(topo)) return(NULL)
  rel_names <- relation_derived_names(state$relations)
  if (length(rel_names)) {
    ntg <- vapply(step$rules, `[[`, "", "target")
    nsy <- unlist(lapply(shapes, function(s) all.vars(s$arg)), use.names = FALSE)
    if (any(c(ntg, nsy) %in% rel_names)) return(NULL)
  }
  pg <- rl_nb_program(step, state)
  if (is.null(pg)) return(NULL)
  rl_scope_bind(list(kind = 3L, scope_match = FALSE, nb_default = step$default,
       groups = list(pg$prog_g),
       nb = list(mean = rep(FALSE, length(shapes)),
                 anyall = match(vapply(shapes, `[[`, "", "fn"), c("any", "all"), 0L),
                 narm = vapply(shapes, function(s) isTRUE(s$narm), NA),
                 targets = vapply(step$rules, `[[`, "", "target"), cols = list(),
                 cnt = integer(), cache = NULL, cache_name = topo$cname,
                 efield = topo$efield, edges = NULL, n = 0L)),
    if (length(pg$prog_g$scope)) list(pg$envs[[1]]))
}

rl_nb_ok <- function(step) {
  is.null(step$where) && is.null(step$within) && rl_nb_default_ok(step$default) &&
    !is.null(planned(step, "rl_nbshapes", rl_nb_shapes(step)))
}

# Each rule's shape for the network fold: every rule `sum()`/`mean()`
# ([neighbour_fast()]'s shapes), or every rule `any()`/`all()` of an
# elementwise argument over the candidate (FR13: [network_view()] then
# [neighbour_aggregate()], where the order of the rows does not matter);
# `NULL` for anything else or a mix (R then folds them all through `rowsum()`)
rl_nb_shapes <- function(step) {
  fast <- lapply(step$rules, function(r) nb_fast_shape(r$quo))
  ok <- function(sh) all(vapply(sh, function(s) !is.null(s) && !is_rx_no(rx_compile_memo(s$arg)), NA))
  if (ok(fast)) return(fast)
  aa <- lapply(step$rules, function(r) {
    a <- rl_parse_agg(rlang::quo_get_expr(r$quo), c("any", "all"))
    if (is.null(a)) return(NULL)
    vars <- all.vars(a$expr)
    if (any(startsWith(vars, "own_")) || ".of" %in% vars) return(NULL)
    list(fn = a$fn, arg = a$expr, narm = a$narm)
  })
  if (ok(aa)) return(aa)
  NULL
}

# FR14: network `abm_neighbours()` over the `(focal, neighbour)` view with
# `own_<col>`, edge-draw columns (`<name>`, `<name>_back`), `na.rm` and mixes
# of `sum`/`mean`/`any`/`all`/`n()` ([network_view()] + [neighbour_aggregate()])
rl_nb_agg_shapes <- function(step) {
  shapes <- lapply(step$rules, function(r) {
    e <- rlang::quo_get_expr(r$quo)
    if (is_bare_count(r$quo)) return(list(fn = "n", narm = FALSE))
    a <- rl_parse_agg(e, c("sum", "mean", "any", "all", "min", "max"))
    if (!is.null(a)) {
      cp <- rx_compile_memo(a$expr)
      if (!is_rx_no(cp) && !any(c(rx_draw_heads, "n") %in% cp$heads)) {
        return(list(fn = a$fn, narm = a$narm, arg = a$expr, cp = cp))
      }
    } else if (rlang::is_call(e, "[", n = 2L) && is.null(names(e)) &&
               is_elementwise(e[[2]]) && rlang::is_call(e[[3]]) &&
               rlang::is_symbol(e[[3]][[1]]) && length(e[[3]]) == 2L &&
               is.null(names(e[[3]])) &&
               rlang::as_string(e[[3]][[1]]) %in% c("which.max", "which.min") &&
               is_elementwise(e[[3]][[2]])) {
      key_e <- e[[3]][[2]]
      val_e <- e[[2]]
      cp_k <- rx_compile_memo(key_e)
      cp_v <- rx_compile_memo(val_e)
      if (!is_rx_no(cp_k) && !is_rx_no(cp_v) &&
          !any(c(rx_draw_heads, "n") %in% c(cp_k$heads, cp_v$heads))) {
        return(list(fn = if (rlang::as_string(e[[3]][[1]]) == "which.max") "argmax" else "argmin",
                    narm = FALSE, arg = key_e, cp = cp_k, arg2 = val_e, cp2 = cp_v))
      }
    }
    cp <- rx_compile_memo(e)
    if (is_rx_no(cp)) return(NULL)
    list(fn = "expr", narm = FALSE, arg = e, cp = cp)
  })
  if (!length(shapes) || any(vapply(shapes, is.null, NA))) return(NULL)
  envs <- lapply(step$rules, function(r) rlang::quo_get_env(r$quo))
  if (!all(vapply(envs, identical, NA, envs[[1]]))) return(NULL)
  shapes
}
rl_nb_view_shape <- function(step) {
  if (!is.null(step$where) || !is.null(step$within) || !rl_nb_default_ok(step$default)) return(NULL)
  rl_nb_agg_shapes(step)
}
rl_nb_view_ok <- function(step) !is.null(rl_nb_view_shape(step))
rl_nb_rel_ok <- function(step) {
  is.null(step$where) && !is.null(step$within) && rl_nb_default_ok(step$default) &&
    rlang::is_symbol(rlang::quo_get_expr(step$within)) && !is.null(rl_nb_agg_shapes(step))
}

rl_prep_nb_view_impl <- function(step, state, is_rel) {
  hit <- NULL
  topo <- NULL
  drawn <- character()
  if (is_rel) {
    if (!rl_nb_default_ok(step$default) || is.null(step$within)) return(FALSE)
    we <- rlang::quo_get_expr(step$within)
    if (!rlang::is_symbol(we) || !length(state$relations)) return(NULL)
    hit <- resolve_relation_name(rlang::as_string(we), state$relations)
    if (is.null(hit) || !is.null(hit$col)) return(NULL)
    shapes <- planned(step, "rx_nbrel", rl_nb_agg_shapes(step))
    if (is.null(shapes)) return(FALSE)
  } else {
    shapes <- planned(step, "rx_nbv", rl_nb_view_shape(step))
    if (is.null(shapes)) return(FALSE)
    topo <- rl_topo_spec(step$via, state)
    if (is.null(topo)) return(NULL)
    edges <- state[[topo$efield]]
    if (is.null(edges) || (topo$cname == "nb_cache" && !is.null(state$stale_draws))) return(NULL)
    drawn <- drawn_names(edges)
  }
  agent_cols <- model_columns(state$groups)
  args <- unlist(lapply(shapes, function(s) {
    if (s$fn == "n") return(list())
    if (!is.null(s$cp2)) list(list(arg = s$arg, cp = s$cp), list(arg = s$arg2, cp = s$cp2))
    else list(list(arg = s$arg, cp = s$cp))
  }), recursive = FALSE)
  comp <- lapply(args, `[[`, "cp")
  syms <- unique(unlist(lapply(comp, `[[`, "syms"))) %||% character()
  if (rx_special_sym(syms)) return(NULL)
  targets <- vapply(step$rules, `[[`, "", "target")
  rel_names <- relation_derived_names(state$relations)
  if (is_rel) {
    if (any(targets %in% rel_names)) return(NULL)
  } else if (length(rel_names) && any(c(syms, targets) %in% rel_names)) {
    return(NULL)
  }
  env <- rlang::quo_get_env(step$rules[[1]]$quo)
  heads <- unique(unlist(lapply(comp, `[[`, "heads"))) %||% character()
  if (!rx_heads_ok(heads, abm_eval_env(step$rules[[1]]$quo, state$globals, n = 1L)) ||
      !rx_rng_heads_ok(heads)) return(NULL)
  src <- integer(length(syms))
  vkind <- integer(length(syms))
  vcol <- character(length(syms))
  vback <- character(length(syms))
  for (j in seq_along(syms)) {
    nm <- syms[[j]]
    if (is_rel && nm %in% rel_names) {
      rh <- resolve_relation_name(nm, state$relations)
      if (!identical(rh$rel, hit$rel) || !identical(isTRUE(rh$back), isTRUE(hit$back))) return(NULL)
      src[[j]] <- 1L
      if (is.null(rh$col)) {
        vkind[[j]] <- 6L; vcol[[j]] <- ""
      } else {
        vkind[[j]] <- 5L; vcol[[j]] <- rh$col
      }
    } else if (!is_rel && nm %in% drawn) {
      src[[j]] <- 1L; vkind[[j]] <- 2L
      vcol[[j]] <- paste0(".draw_", nm); vback[[j]] <- paste0(".back_", nm)
    } else if (!is_rel && endsWith(nm, "_back") && sub("_back$", "", nm) %in% drawn) {
      base <- sub("_back$", "", nm)
      src[[j]] <- 1L; vkind[[j]] <- 3L
      vcol[[j]] <- paste0(".draw_", base); vback[[j]] <- paste0(".back_", base)
    } else if (nm %in% agent_cols) {
      src[[j]] <- 1L; vkind[[j]] <- 0L; vcol[[j]] <- nm
    } else if (startsWith(nm, "own_") && sub("^own_", "", nm) %in% agent_cols) {
      src[[j]] <- 1L; vkind[[j]] <- 1L; vcol[[j]] <- sub("^own_", "", nm)
    } else if (nm == ".of") {
      src[[j]] <- 1L; vkind[[j]] <- 4L
    } else if (nm %in% names(state$globals) || nm == ".tick") {
      src[[j]] <- 2L
    } else if (exists(nm, envir = env)) {
      src[[j]] <- 3L
    } else {
      return(NULL)
    }
  }
  pe <- rl_prog_entry(lapply(args, `[[`, "arg"), comp, syms, src, cols = vcol, targets = targets)
  vkind <- vkind[pe$o]; vback <- vback[pe$o]
  nbv <- list(fns = match(vapply(shapes, `[[`, "", "fn"),
                          c("n", "sum", "mean", "any", "all", "expr",
                            "min", "max", "argmax", "argmin")) - 1L,
              narm = vapply(shapes, function(s) isTRUE(s$narm), NA),
              vkind = vkind[pe$src == 1L], vback = vback[pe$src == 1L],
              efield = if (is_rel) "edges" else topo$efield,
              cache_name = if (is_rel) "nb_cache" else topo$cname)
  if (is_rel) {
    nbv$rel_name <- hit$rel
    nbv$rel_back <- isTRUE(hit$back)
  }
  rl_scope_bind(list(kind = 17L, scope_match = FALSE, nb_default = step$default,
       groups = list(c(pe$entry, list(all_targets = if (is_rel) character() else pe$syms[pe$src > 1L]))),
       nbv = nbv),
    if (any(pe$src == 3L)) list(env))
}
rl_prep_nb_rel <- function(step, state) rl_prep_nb_view_impl(step, state, is_rel = TRUE)
rl_prep_nb_view <- function(step, state) rl_prep_nb_view_impl(step, state, is_rel = FALSE)

# [run_neighbours()]'s set-up and [neighbour_fast()]'s index for these edges and
# this population, as R would leave them in `state$nb_cache`
rl_prep_neighbours <- function(step, state, slot = NULL) {
  if (!rl_nb_default_ok(step$default)) return(FALSE)
  if (!is.null(step$within)) {
    if (length(state$relations) && rlang::is_symbol(rlang::quo_get_expr(step$within))) {
      h <- resolve_relation_name(rlang::as_string(rlang::quo_get_expr(step$within)), state$relations)
      if (!is.null(h) && is.null(h$col)) {
        return(rl_prep_memo(step, state, slot, rl_prep_nb_rel))
      }
    }
    # one candidate at most (`.id == own_<col>`): read off; else the pairs
    one <- rl_nb_within_ok(step) &&
      (identical(rl_nb1_key(step)$cand, ".id") || !rl_nb_cross_ok(step))
    return(rl_prep_memo(step, state, slot, if (one) rl_prep_nb_within else rl_prep_nb_cross))
  }
  if (!is.null(step$where)) return(rl_prep_nb_where(step, state))
  topo <- rl_topo_spec(step$via, state)
  if (is.null(topo)) return(NULL)
  edges <- state[[topo$efield]]
  if (!planned(step, "rx_nbshape", rl_nb_ok(step))) {
    return(rl_prep_memo(step, state, slot, rl_prep_nb_view))
  }
  shapes <- planned(step, "rl_nbshapes", rl_nb_shapes(step))
  if (shapes[[1]]$fn %in% c("any", "all")) {
    if (length(drawn_names(edges))) return(rl_prep_memo(step, state, slot, rl_prep_nb_view))
    return(rl_prep_memo(step, state, slot, rl_prep_nb_anyall))
  }
  if (topo$cname != "nb_cache") {
    return(rl_prep_memo(step, state, slot, rl_prep_nb_view))
  }
  if (is.null(edges) || length(state$relations) || !is.null(state$stale_draws)) return(NULL)
  drawn <- drawn_names(edges)
  if (length(drawn)) {
    bad <- c(drawn, paste0(drawn, "_back"))
    if (any(vapply(shapes, function(s) any(s$vars %in% bad), NA))) {
      return(rl_prep_memo(step, state, slot, rl_prep_nb_view))
    }
  }
  shapes <- planned(step, "rl_nbshapes", rl_nb_shapes(step))
  # the arguments' program depends on the step and the names only: kept per
  # step position for the session, like a rules descriptor (the neighbour index
  # below is per run)
  pg <- rl_prep_memo(step, state, if (!is.null(slot)) paste0("nb", slot), rl_nb_program)
  if (is.null(pg)) return(rl_prep_memo(step, state, slot, rl_prep_nb_view))
  prog_g <- pg$prog_g
  envs <- pg$envs
  n <- sum(vapply(state$groups, vctrs::vec_size, 0L))
  if (n == 0L) return(NULL)
  # the whole descriptor, while the edges (the same object: a sweep's runs share
  # the model's) and the agent count stand: the neighbour index R would build
  # anew in each run comes out the same
  dkey <- if (!is.null(slot)) paste0("nbd", slot)
  memo <- if (!is.null(dkey)) .rl_desc[[dkey]]
  for (hit in memo) {
    # the same objects (the native step checks the edges by address); the rules too:
    # `pg` holds their arguments only, not the target or `sum` against `mean`
    if (identical(hit$pg, pg) && identical(hit$rules, step$rules) && hit$n == n &&
        identical(hit$def, step$default) &&
        rlang::is_reference(hit$edges, edges) &&
        (is.null(hit$cache0) && is.null(state$nb_cache) ||
           rlang::is_reference(hit$cache0, state$nb_cache))) {
      return(hit$desc)
    }
  }
  cache0 <- state$nb_cache
  cache <- state$nb_cache
  if (!identical(cache$edges, edges)) {
    cache <- list(edges = edges, nb = neighbour_table(edges))
  }
  ix <- cache$ix
  if (is.null(ix) || ix$n != n) {
    ix <- nb_index(cache$nb, n)
    cache$ix <- ix
  }
  if (!ix$ok) return(NULL)
  desc <- rl_scope_bind(list(kind = 3L, scope_match = FALSE, nb_default = step$default,
       groups = list(prog_g),
       nb = list(mean = vapply(shapes, function(s) s$fn == "mean", NA),
                 targets = vapply(step$rules, `[[`, "", "target"), cols = ix$cols,
                 cnt = ix$cnt, cache = cache, cache_name = "nb_cache",
                 efield = "edges", edges = edges, n = n)),
    if (length(prog_g$scope)) list(envs[[1]]))
  if (!is.null(dkey)) {
    assign(dkey, c(utils::tail(memo, 3L),
                   list(list(pg = pg, rules = step$rules, n = n, def = step$default, edges = edges,
                             cache0 = cache0, desc = desc))),
           envir = .rl_desc)
  }
  desc
}

#' The native step as a kernel of [run_once_rust()] ("both" mode compares it with
#' the R engine step by step)
#' @noRd
rk_native <- function(step, state, store) {
  d <- rl_prep(step, state)
  if (isFALSE(d)) return(rx_never(step))
  if (is.null(d)) return(NULL)
  rs_native_exec(d, state) %||% rx_declined(step)
}
