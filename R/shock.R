# Shocks and scenarios ---------------------------------------------------

#' Change globals from one tick to another
#'
#' `abm_shock()` describes a change to the model's globals partway through a
#' run, the way [sfcr::sfcr_shock()] does for a stock-flow consistent model. It
#' is not a step: it goes into [abm_run()]'s `scenarios`, so the model in
#' [abm_go()] stays the same in every scenario and only the experiment changes.
#'
#' Each formula `global ~ value` sets that global at the start of every tick
#' from `start` to `end`, before the first step of [abm_go()] runs. `value` is
#' evaluated then, every tick of the window, like the right-hand side of an
#' [abm_global()] rule, so it can read globals and `.tick`. Write the new level,
#' `G ~ 25` or `G ~ G0 * 1.25`; `G ~ G * 1.25` would compound every tick. At tick
#' `end + 1` the global goes back to the value it had at the start of tick
#' `start`. With `end = Inf` (the default) the change lasts to the end of the run.
#'
#' A shock is meant for a global the model reads but does not write, such as a
#' policy switch or a parameter. A step that writes the same global overwrites
#' the shock within that tick.
#'
#' @param ... Two-sided formulas, `global ~ value`. Each left-hand side must be
#'   a global of the model.
#' @param start The first tick the shock applies to, a whole number of at least 1.
#' @param end The last tick it applies to: a whole number, at least `start`, or
#'   `Inf` (the default) to keep it to the end of the run.
#' @return An `abm_shock`, to put in [abm_run()]'s `scenarios`.
#' @seealso [abm_run()] for `scenarios`.
#' @export
#' @examples
#' economy <- abm_setup(agents = abm_agents(n = 50, money = 100),
#'                      globals = list(tax = 0))
#' go <- abm_go(abm_rules(money ~ money * (1 - tax) + runif(n())))
#' res <- abm_run(economy, go, ticks = 20, reps = 5, seed = 1,
#'                measures = list(total = ~sum(money)),
#'                scenarios = list(
#'                  baseline = NULL,
#'                  tax      = abm_shock(tax ~ 0.1, start = 10),
#'                  pulse    = abm_shock(tax ~ 0.1, start = 10, end = 12)))
#' res$model
abm_shock <- function(..., start, end = Inf) {
  check_rule_dots(rlang::enexprs(...), "abm_shock")
  dots <- rlang::list2(...)
  rules <- collect_rules(dots, "abm_shock")
  if (missing(start) || !rlang::is_scalar_integerish(start) || is.na(start) || start < 1) {
    abm_abort("{.arg start} must be a single whole number, at least 1.",
              class = "tidyABM_bad_shock")
  }
  if (!identical(end, Inf) &&
      (!rlang::is_scalar_integerish(end) || is.na(end) || end < start)) {
    abm_abort("{.arg end} must be a single whole number, at least {.arg start}, or {.code Inf}.",
              class = "tidyABM_bad_shock")
  }
  if (end >= .Machine$integer.max) end <- Inf # no run is that long, and `end + 1` must fit
  structure(list(rules = dots,
                 targets = vapply(rules, `[[`, "", "target"),
                 start = as.integer(start),
                 end = if (identical(end, Inf)) Inf else as.integer(end)),
            class = "abm_shock")
}

#' @export
print.abm_shock <- function(x, ...) {
  win <- if (is.infinite(x$end)) paste0("from tick ", x$start) else
    paste0("ticks ", x$start, "-", x$end)
  cat("<abm_shock> ", win, "\n", sep = "")
  for (f in x$rules) cat("  ", deparse1(f), "\n", sep = "")
  invisible(x)
}

#' `scenarios` as a named list of lists of shocks
#' @noRd
check_scenarios <- function(scenarios, model, call = rlang::caller_env()) {
  nms <- names(scenarios)
  if (!is.list(scenarios) || inherits(scenarios, "abm_shock") || !length(scenarios) ||
      is.null(nms) || any(!nzchar(nms)) || anyDuplicated(nms)) {
    abm_abort(
      c("{.arg scenarios} must be a list of scenarios, each with its own name.",
        "i" = "For example {.code scenarios = list(baseline = NULL, tax = abm_shock(tax ~ 0.1, start = 10))}."),
      class = "tidyABM_bad_scenarios", call = call)
  }
  out <- lapply(nms, function(nm) {
    s <- scenarios[[nm]]
    if (inherits(s, "abm_shock")) s <- list(s)
    if (is.null(s)) s <- list()
    if (!is.list(s) || !all(vapply(s, inherits, NA, "abm_shock"))) {
      abm_abort(
        c("Scenario {.field {nm}} must be {.code NULL}, an {.fn abm_shock} or a list of them.",
          "x" = "It is {.cls {class(scenarios[[nm]])[[1]]}}."),
        class = "tidyABM_bad_scenarios", call = call)
    }
    if (!is.function(model)) {
      unknown <- setdiff(unlist(lapply(s, `[[`, "targets")), names(model$globals))
      if (length(unknown)) {
        abm_abort(
          c("Scenario {.field {nm}} shocks {.field {unknown}}, which {?is/are} not {?a global/globals} of the model.",
            "i" = "A shock changes a global; add it to {.fn abm_setup}'s {.arg globals}."),
          class = "tidyABM_bad_scenarios", call = call)
      }
    }
    s
  })
  stats::setNames(out, nms)
}

#' The [abm_global()] steps that carry out a scenario's shocks, and the
#' globals they keep pre-shock values in
#'
#' Each shock sets its global inside the window. One that ends also keeps the
#' value the global had before it started, in a global of its own that tracks
#' the original up to `start` and is dropped from the result.
#' @noRd
shock_steps <- function(shocks, taken) {
  steps <- list()
  kept <- character()
  for (s in shocks) {
    for (f in s$rules) {
      x <- rlang::f_lhs(f)
      val <- rlang::f_rhs(f)
      env <- rlang::f_env(f)
      if (is.infinite(s$end)) {
        rhs <- rlang::expr(if (.tick >= !!s$start) !!val else !!x)
        steps[[length(steps) + 1L]] <- abm_global(!!!list(rlang::new_formula(x, rhs, env)))
        next
      }
      k <- length(kept) + 1L
      nm <- paste0("shock_kept_", k)
      while (nm %in% taken) nm <- paste0(nm, "_")
      kept <- c(kept, nm)
      keep <- rlang::sym(nm)
      save <- rlang::new_formula(keep, rlang::expr(if (.tick <= !!s$start) !!x else !!keep), env)
      set <- rlang::new_formula(x, rlang::expr(
        if (.tick >= !!s$start && .tick <= !!s$end) !!val
        else if (.tick == !!(s$end + 1L)) !!keep else !!x), env)
      steps[[length(steps) + 1L]] <- abm_global(!!!list(save, set))
    }
  }
  list(steps = steps, kept = kept)
}

#' Run every scenario on the same draws and stack the results
#'
#' Each scenario is one [abm_run()] of `go` with its shocks put in front, under
#' the same seed, so run `.run` of every scenario draws the same numbers until a
#' shock first changes what happens.
#' @noRd
run_scenarios <- function(scenarios, model, go, seed, args) {
  scen <- check_scenarios(scenarios, model, call = rlang::caller_env())
  if (is.null(seed)) seed <- sample.int(.Machine$integer.max, 1L)
  taken <- if (!is.function(model)) names(model$globals) else character()
  outs <- lapply(names(scen), function(nm) {
    sh <- shock_steps(scen[[nm]], taken)
    g <- if (length(sh$steps)) abm_go(sh$steps, go$steps) else go
    r <- do.call(abm_run, c(list(model = model, go = g, seed = seed), args))
    r$model <- r$model[setdiff(names(r$model), sh$kept)]
    r
  })
  tag <- function(x, nm) {
    if (is.null(x) || !nrow(x)) return(x)
    tibble::add_column(x, .scenario = nm, .before = 1L)
  }
  stack <- function(get) {
    pieces <- Map(function(r, nm) tag(get(r), nm), outs, names(scen))
    pieces <- Filter(Negate(is.null), pieces)
    if (length(pieces)) dplyr::bind_rows(pieces)
  }
  rel_names <- names(attr(outs[[1]], "relations"))
  relations <- if (length(rel_names)) stats::setNames(lapply(rel_names, function(rn) {
    stack(function(r) attr(r, "relations")[[rn]])
  }), rel_names)
  new_abm_result(stack(function(r) r$agents), stack(function(r) r$model),
                 stack(function(r) attr(r, "network")), relations,
                 max(vapply(outs, function(r) as.integer(attr(r, "ticks")), 1L)),
                 attr(outs[[1]], "record"),
                 sum(vapply(outs, function(r) as.integer(attr(r, "runs")), 1L)))
}
utils::globalVariables(".tick") # shock_steps(): a pronoun inside rlang::expr()
