# Agent specifications ---------------------------------------------------

new_abm_agents <- function(n, cols, at = NULL) {
  out <- list(n = n, cols = cols, at = at)
  class(out) <- "abm_agents"
  out
}

#' Declare a group of agents
#'
#' `abm_agents()` describes one homogeneous group of agents: how many there are
#' and what columns they start with. It is a *specification*, not a population,
#' nothing is created until the spec is passed to [abm_setup()], which is where
#' a model's first part is declared.
#'
#' Column values follow one rule:
#'
#' * a plain value (`money = 100`) is recycled across every agent;
#' * a one-sided formula (`money = ~runif(n, 0, 50)`) is evaluated **once** and
#'   must return either a length-`n` vector or a length-1 value to recycle.
#'
#' Formulas are evaluated in order, and each one can see `n` (or `n()`) as well
#' as any column defined before it, so `abm_agents(n = 200, wtp = ~rnorm(n, 50,
#' 10), offer = ~wtp * 0.8)` works as written.
#'
#' Formulas, `at` included, can also read the plain values in [abm_setup()]'s
#' `globals`: `money = ~runif(n, 0, max_money)` with
#' `globals = list(max_money = 50)`. A column of the same name wins over a
#' global, and a global wins over an R variable of the same name. A global that is
#' itself a formula is computed from the finished population, so no column can
#' read it. Written inside the [abm_setup()] call, the plain values and `n`
#' can read a global too (`abm_agents(n = N, money = max_money)`), which is what
#' lets [abm_run()]'s `params` sweep them. There an R variable of the same name
#' wins, as it always has, and a global is read only when there is none. A spec
#' built ahead of `abm_setup()` cannot read one, since R evaluates it before
#' the model exists.
#'
#' # In space
#'
#' When the model has a spatial geometry (see [abm_space()]), a grid-wired
#' patch group **omits `n`** and inherits `prod(dims)`. Mobile groups get `.cell`
#' (and `.x` / `.y`) on grids, or float `.x` / `.y` on continuous spaces, placed
#' uniformly at random unless `at` says otherwise.
#'
#' @param n Number of agents in this group. A single positive integer, or a
#'   global named inside the [abm_setup()] call (when no R variable has that
#'   name). Optional, and ignored, for the
#'   group a grid [abm_space()] is wired to, which inherits `prod(dims)` instead.
#' @param ... Named column specifications. Each is either a plain value (which
#'   is recycled) or a one-sided formula (which is evaluated once, per group).
#'   Names beginning with `.` or `cell_` are reserved for the package.
#' @param at Where in space this group starts. On a grid: `"unique"` for random
#'   distinct cells, or a one-sided formula returning cell ids (sees `n`, `n()`,
#'   `dims`, this group's columns, and wired patch columns). On a continuous
#'   space: a one-sided formula returning `.x` (1-D) or `list(x = ~..., y = ~...)`
#'   (2-D). Defaults to uniform random placement.
#'
#' @return An `abm_agents` specification object.
#' @export
#' @examples
#' abm_agents(n = 500, money = 100)
#'
#' # A spec is not a population: hand it to abm_setup(), the first of the
#' # three parts a model is made of.
#' economy <- abm_setup(agents = abm_agents(n = 500, money = 100))
#'
#' go <- abm_go(
#'   abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
#'   abm_rules(money ~ if_else(.role == "giver", money - 1, money + 1))
#' )
#'
#' abm_run(economy, go, ticks = 10, seed = 1)
#'
#' # on a lattice: the wired group inherits its count, the mobile one is placed
#' abm_agents(alive = ~runif(n) < 0.1)
#' abm_agents(n = 100, energy = ~runif(n, 4, 8),
#'            at = ~sample(prod(dims), n, replace = TRUE))
abm_agents <- function(n = NULL, ..., at = NULL) {
  # `n` is optional only so that a grid-wired group can inherit it; every other
  # group is still checked, at abm_setup() time, where it is known whether the
  # model has a lattice at all.
  if (!is.null(n) && (!rlang::is_scalar_integerish(n) || is.na(n) || n < 0)) {
    abm_abort(
      c("{.arg n} must be a single non-negative number.",
        "x" = "Got {.code {deparse1(substitute(n))}}."),
      class = "tidyABM_bad_n"
    )
  }
  at <- enquo_or_null(rlang::enquo(at))
  if (!is.null(at)) {
    at_expr <- rlang::quo_get_expr(at)
    # `at = ~expr` is the documented form, matching a column spec. Unwrap the
    # `~` so the quosure evaluates the way a column formula does; a bare
    # expression is already in that shape.
    if (rlang::is_formula(at_expr) && length(at_expr) == 2L) {
      at <- rlang::new_quosure(at_expr[[2]], rlang::quo_get_env(at))
    }
  }
  cols <- rlang::list2(...)
  if (length(cols) && !rlang::is_named(cols)) {
    abm_abort(
      "Every column passed to {.fn abm_agents} must be named.",
      class = "tidyABM_unnamed_column"
    )
  }
  nms <- as.character(names(cols))
  bad <- nms[startsWith(nms, ".")]
  if (length(bad)) {
    abm_abort(
      c("Column names beginning with {.code .} are reserved by tidyABM.",
        "x" = "Rename {.field {bad}}."),
      class = "tidyABM_reserved_column"
    )
  }
  bad_cell <- nms[startsWith(nms, "cell_")]
  if (length(bad_cell)) {
    abm_abort(
      c("Column names beginning with {.code cell_} are reserved for reading patch columns.",
        "x" = "Rename {.field {bad_cell}}."),
      class = "tidyABM_reserved_column"
    )
  }
  validate_abm_agents(new_abm_agents(if (is.null(n)) NULL else as.integer(n),
                                     cols, at))
}

validate_abm_agents <- function(x, call = rlang::caller_env()) {
  for (nm in names(x$cols)) {
    val <- x$cols[[nm]]
    if (is_formula2(val)) {
      abm_abort(
        c("Column {.field {nm}} was given a two-sided formula.",
          "i" = "Use a one-sided formula, e.g. {.code {nm} = ~runif(n)}."),
        class = "tidyABM_bad_column_spec", call = call
      )
    }
  }
  x
}

#' Parent environment for setup formulas: the plain `globals`, and `n()`
#' alongside `n` in the mask
#' @noRd
setup_eval_env <- function(quo, n, globals = list()) {
  setup_scope(rlang::quo_get_env(quo), n, globals)
}
setup_scope <- function(env, n, globals) {
  # formula globals do not exist yet: they are computed from the built agents
  plain <- as.list(globals)
  if (length(plain)) plain <- plain[!vapply(plain, rlang::is_formula, NA)]
  if (length(plain)) env <- list2env(plain, parent = env)
  list2env(list(n = function() n), parent = env)
}

#' A setup formula over `data` (the columns so far, `n`): base `eval()`, which
#' is cheaper than `eval_tidy()`'s mask, unless it uses the `.data` / `.env`
#' pronouns or holds an inlined quosure. `scope` is a [setup_scopes()].
#' @noRd
setup_eval <- function(f, scope, data) {
  # (a formula without an environment is as_quosure()'s to refuse)
  env <- scope(environment(f) %||% rlang::quo_get_env(rlang::as_quosure(f)))
  expr <- f[[2L]]
  if (any(c(".data", ".env", "~") %in% all.names(expr))) {
    return(rlang::eval_tidy(rlang::new_quosure(expr, env), data = data))
  }
  eval(expr, list2env(data, parent = env))
}

#' [setup_scope()] of a formula's environment, built once per environment of a
#' group (its formulas usually share one)
#' @noRd
setup_scopes <- function(n, globals) {
  last <- NULL
  built <- NULL
  function(env) {
    if (is.null(built) || !identical(env, last)) {
      last <<- env
      built <<- setup_scope(env, n, globals)
    }
    built
  }
}

#' Build the tibble for one agent group
#' @noRd
materialise_agents <- function(spec, group_name, id_offset = 0L,
                               globals = list(), coords = NULL,
                               call = rlang::caller_env()) {
  n <- spec$n
  # a plain list while the columns are added, one tibble at the end
  out <- c(list(.id = id_offset + seq_len(n)), coords)
  mask_extra <- list(n = n)
  scope <- setup_scopes(n, globals)

  for (nm in names(spec$cols)) {
    val <- spec$cols[[nm]]
    if (is_formula1(val)) {
      value <- withCallingHandlers(
        setup_eval(val, scope, c(out, mask_extra)),
        error = function(e) {
          if (inherits(e, "tidyABM_error")) return()
          rethrow_column_error(e, nm, group_name, spec, names(out), globals, call)
        })
    } else {
      value <- val
    }
    sz <- vctrs::vec_size(value)
    if (sz == 1L) {
      value <- vctrs::vec_rep(value, n)
    } else if (sz != n) {
      abm_abort(
        c("Column {.field {nm}} has the wrong length.",
          "x" = "It returned {sz} value{?s}, but there {?is/are} {n} agent{?s}.",
          "i" = "A column must return one value (to recycle) or exactly {n}."),
        class = "tidyABM_bad_column_length", call = call
      )
    }
    out[[nm]] <- value
  }
  out$.group <- rep(group_name, n)
  front_cols(out, c(".id", ".group"), n)
}

#' The columns `front` first, the rest in their order, as one tibble (what
#' `dplyr::relocate()` gives, without its tidyselect machinery)
#' @noRd
front_cols <- function(cols, front, n) {
  nms <- names(cols)
  new_tbl(unclass(cols)[c(front, nms[!nms %in% front])], n)
}

#' Say which setup formula failed, and what it could have read
#'
#' A column formula is evaluated with `n`, the plain globals and the columns
#' declared before it in scope. The bare "object 'x' not found" does not say that, nor that a
#' column declared *after* this one is not yet visible.
#' @noRd
rethrow_column_error <- function(e, nm, group_name, spec, before, globals, call) {
  before <- setdiff(before, ".id")
  after <- names(spec$cols)[seq_along(spec$cols) > match(nm, names(spec$cols))]
  bullets <- c("Column {.field {nm}} of group {.field {group_name}} could not be computed.",
               "x" = cli_escape(conditionMessage(e)))
  miss <- missing_object_name(e)
  class <- "tidyABM_setup_error"
  # `~runif(n())` finds dplyr's `n()` through the attached package and dies
  # with its "data-masking verbs" message
  if (grepl("data-masking", conditionMessage(e), fixed = TRUE) ||
      (!is.null(miss) && miss$fn && miss$name == "n")) {
    bullets <- c(bullets, "i" = "In a setup formula {.code n} is the number of agents, not a function: write {.code n}, not {.code n()}.")
  } else if (!is.null(miss)) {
    name <- miss$name
    class <- c("tidyABM_missing_column", class)
    if (name %in% after) {
      bullets <- c(bullets, "i" = "{.field {name}} is declared after {.field {nm}}. Formulas run in order, so move it up.")
    } else if (name %in% names(globals)[vapply(globals, rlang::is_formula, logical(1))]) {
      bullets <- c(bullets, "i" = "{.field {name}} is a formula global, computed after the agents are built. Give it a plain value to read it here.")
    } else if (!miss$fn) {
      near <- near_names(name, c(before, "n", names(globals), if (!is.null(spec$lattice_cols)) spec$lattice_cols))
      if (length(near)) bullets <- c(bullets, "i" = "Did you mean {.field {near}}?")
    }
  }
  bullets <- c(bullets,
               "i" = if (length(before)) "A setup formula sees {.code n}, plain {.arg globals} and the columns declared before it: {.field {before}}."
                     else "A setup formula sees {.code n} and plain {.arg globals}; no column is declared before this one.")
  abm_abort(bullets, class = class, call = call, .envir = environment())
}

#' @export
print.abm_agents <- function(x, ...) {
  cli::cli_text("{.cls abm_agents} {.strong {x$n %||% 'grid-many'}} agent{?s}")
  if (!is.null(x$at)) {
    cli::cli_bullets(c("*" = "at = {.code {deparse1(rlang::quo_get_expr(x$at))}}"))
  }
  if (length(x$cols)) {
    for (nm in names(x$cols)) {
      val <- x$cols[[nm]]
      shown <- if (is_formula1(val)) {
        paste0("~", deparse1(rlang::f_rhs(val)))
      } else {
        deparse1(val)
      }
      cli::cli_bullets(c("*" = "{.field {nm}} = {.code {shown}}"))
    }
  } else {
    cli::cli_bullets(c("*" = "{.emph no columns}"))
  }
  invisible(x)
}
