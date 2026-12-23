# Model setup ------------------------------------------------------------

new_abm_model <- function(groups, globals, edges, network_spec,
                          lattice = NULL, relations = NULL,
                          space = NULL, space_edges = NULL) {
  out <- list(groups = groups, globals = globals, edges = edges,
              network_spec = network_spec, lattice = lattice,
              relations = relations, space = space, space_edges = space_edges)
  class(out) <- "abm_model"
  out
}

#' Set up a model
#'
#' `abm_setup()` is the first of the three functions a model is made of --
#' `abm_setup()`, then [abm_go()], then [abm_run()]. It turns declarations into
#' an initial population: it evaluates the [abm_agents()] specifications into
#' tibbles, builds the [abm_network()], and stores the starting values of any
#' shared globals. The result is the `model` argument of [abm_run()].
#'
#' Agent ids (`.id`) are unique across the whole model, and every agent carries a
#' `.group` column naming the group it belongs to. A single-group model is given
#' the group name `"agents"`.
#'
#' @param agents Either one [abm_agents()] specification, or a *named* list of
#'   them for a model with several kinds of agent (for example
#'   `list(buyers = abm_agents(...), sellers = abm_agents(...))`). One element
#'   may be an [abm_grid()], which is sugar for a group plus the grid
#'   [abm_space()] wired to it.
#' @param network Optionally an [abm_network()] specification: the social
#'   connections between agents.
#' @param space Optionally an [abm_space()] specification describing discrete
#'   grid or continuous coordinate geometry, separate from social connections in
#'   `network`. A grid is built before the agent columns are materialised, so
#'   the wired group's formulas can read `.x` and `.y` and its count is
#'   inherited from `dims`.
#' @param relations Optional named list of [abm_relation()] objects: directed,
#'   valued tables of agent pairs, for state that belongs to two agents
#'   together. They sit alongside the network, which is unchanged. See
#'   [abm_relation()] for what a rule can read and write on one.
#' @param globals A named list of population-level values shared by every agent,
#'   for example `list(last_attendance = 60)`. Globals are readable inside every
#'   rule and are updated by [abm_global()]. Plain values are also readable in
#'   setup formulas (see [abm_agents()]), and in the arguments written inside
#'   this call, so `abm_agents(n = N)` or `abm_network("ring", degree = k)` reads
#'   a global `N` or `k` -- there, unlike in a formula, only when no R variable
#'   of that name is in scope. A sweep or replicates in [abm_run()] build the
#'   world again from these arguments, with the run's `params` already in the
#'   globals, so the starting population follows a swept global. Everything
#'   else setup read (R variables, the functions it called) is kept as it was
#'   when `abm_setup()` was called, so changing or removing a variable later
#'   does not change a rebuilt world.
#' @param seed Optional integer. Pins the starting population. It is not needed
#'   for reproducibility: without it, a world drawn at random is drawn again from
#'   [abm_run()]'s `seed` when the run starts, so that one seed reproduces a run end
#'   to end. With it, the population is the same whatever the run's seed, and every
#'   world [abm_run()] rebuilds for a sweep or replicates starts from it, so runs
#'   differ only in what the parameters change and what the run draws. Use it to
#'   compare runs on one population, or to look at the exact world before running it.
#'
#' @return An `abm_model` object.
#' @export
#' @examples
#' abm_setup(
#'   agents  = abm_agents(n = 100, threshold = ~runif(n, 40, 80)),
#'   globals = list(last_attendance = 60)
#' )
#'
#' # The world is the first of the three parts a model is made of.
#' economy <- abm_setup(agents = abm_agents(n = 500, money = 100))
#'
#' go <- abm_go(
#'   abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
#'   abm_rules(money ~ if_else(.role == "giver", money - 1, money + 1))
#' )
#'
#' abm_run(economy, go, ticks = 10, seed = 1)
abm_setup <- function(agents, network = NULL, space = NULL, relations = NULL,
                      globals = list(), seed = NULL) {
  if (!is.null(seed)) {
    if (!rlang::is_scalar_integerish(seed) || is.na(seed)) {
      abm_abort("{.arg seed} must be a single whole number.",
                class = "tidyABM_bad_seed")
    }
    local_seed(seed)
  }
  # to tell a world drawn at random from one that is not (`check_rebuild()`)
  rng0 <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (!is.list(globals) || (length(globals) && !rlang::is_named(globals))) {
    abm_abort("{.arg globals} must be a named list.",
              class = "tidyABM_bad_globals")
  }
  # kept unevaluated, so `abm_run()` can build the world again per run, and
  # able to read a plain global, so `n = N` or `degree = k` can be swept
  recipe <- list(agents = rlang::enquo(agents), network = rlang::enquo(network),
                 space = rlang::enquo(space), relations = rlang::enquo(relations),
                 globals = globals, seed = seed)
  if (rlang::quo_is_missing(recipe$agents)) force(agents)
  is_f <- vapply(globals, rlang::is_formula, NA)
  plain <- globals[!is_f]
  # base eval, so a column formula's environment is what it always was. An R
  # variable wins, as it always did; a global is found only where none is
  arg <- function(q) {
    if (rlang::quo_is_null(q)) return(NULL)
    env <- rlang::quo_get_env(q)
    if (length(plain)) {
      free <- plain[!vapply(names(plain), exists, NA, envir = env)]
      if (length(free)) env <- list2env(free, parent = env)
    }
    eval(rlang::quo_get_expr(q), env)
  }
  agents <- arg(recipe$agents)
  network <- arg(recipe$network)
  space <- arg(recipe$space)
  # forced last, as a promise would be: a relation drawn at random draws after the agents
  relations <- function() arg(recipe$relations)
  # what was built, to tell a hand-edited world from this one (`check_rebuild()`)
  finish <- function(model) {
    if (isTRUE(.rebuild$on)) return(model)
    recipe$built <- unclass(model)
    recipe$random <- !identical(rng0, get0(".Random.seed", envir = .GlobalEnv,
                                           inherits = FALSE))
    model$recipe <- freeze_recipe(recipe, names(plain))
    model
  }

  # `abm_grid()` is sugar for a group plus the grid wired to it
  expanded <- expand_abm_grid(agents, network, space)
  agents <- expanded$agents
  network <- expanded$network
  space <- expanded$space

  specs <- normalise_agent_specs(agents)

  if (!is.null(network) && !inherits(network, "abm_network")) {
    abm_abort("{.arg network} must be built with {.fn abm_network}.",
              class = "tidyABM_bad_network")
  }
  if (!is.null(space) && !inherits(space, "abm_space")) {
    abm_abort("{.arg space} must be built with {.fn abm_space}.",
              class = "tidyABM_bad_space")
  }
  if (!is.null(space) && is_lattice_spec(network)) {
    abm_abort(
      c("Supply either {.arg space} or a grid/line {.arg network}, not both.",
        "i" = 'Put spatial geometry in {.code space = abm_space(...)} and social connections in {.code network = abm_network(...)}.'),
      class = "tidyABM_conflicting_args"
    )
  }

  had_fg <- any(vapply(globals[is_f], is_formula1, logical(1)))

  if (!is.null(space) && identical(space$type, "continuous")) {
    model <- with_agent_specs(setup_continuous(specs, space, network, globals), specs)
    model$had_formula_globals <- had_fg
    model$globals <- materialise_globals(model$globals, model$groups)
    return(finish(attach_relations(model, relations())))
  }

  # A lattice (`space = abm_space("grid", ...)` or deprecated `network = abm_network("grid"|"line")`)
  # is built *before* the agent columns, so `.x` / `.y` are in scope.
  if ((!is.null(space) && identical(space$type, "grid")) || is_lattice_spec(network)) {
    lat_spec <- if (!is.null(space)) space else network
    extra_net <- if (!is.null(space)) network else NULL
    model <- with_agent_specs(
      setup_lattice(specs, lat_spec, globals, extra_network = extra_net,
                    from_space = !is.null(space)),
      specs
    )
    model$had_formula_globals <- had_fg
    model$globals <- materialise_globals(model$globals, model$groups)
    return(finish(attach_relations(model, relations())))
  }

  groups <- list()
  offset <- 0L
  for (nm in names(specs)) {
    if (is.null(specs[[nm]]$n)) {
      abm_abort(
        c("Group {.field {nm}} needs an {.arg n}.",
          if ("N" %in% names(specs[[nm]]$cols))
            c("x" = "It has a column called {.field N}: R is case-sensitive, so {.code N = } became a column rather than the count. Write {.code n = }."),
          "i" = 'Only a grid-wired group inherits its count.'),
        class = "tidyABM_bad_n"
      )
    }
    if (!is.null(specs[[nm]]$at)) {
      abm_abort(
        c("{.arg at} places agents in a space, and this model has none.",
          "i" = 'Add {.code space = abm_space(...)}, or drop {.arg at}.'),
        class = "tidyABM_no_lattice"
      )
    }
    groups[[nm]] <- materialise_agents(specs[[nm]], nm, id_offset = offset,
                                       globals = globals)
    offset <- offset + specs[[nm]]$n
  }

  edges <- materialise_network(network, n = offset, groups = groups)
  globals <- materialise_globals(globals, groups)

  model <- with_agent_specs(new_abm_model(groups, globals, edges, network),
                            specs)
  model$had_formula_globals <- had_fg
  finish(attach_relations(model, relations()))
}

# Freezing what setup read ----------------------------------------------------
#
# A rebuild must see the values `abm_setup()` saw, not whatever the caller's
# variables hold by the time `abm_run()` gets to it. So each name setup could
# read (the arguments as written, the formulas in them or in a spec built
# beforehand, and the user functions they call, recursively) is copied, by
# reference, into a small environment whose parent skips every user frame and
# attached package and is the first namespace or base environment above. A name that copy
# missed is then not found at all, which fails loudly rather than reading a
# later value.

.rebuild <- new.env(parent = emptyenv())

#' Is `env` one whose bindings a user does not change: a namespace or base?
#'
#' An attached package is not, so a function found there is copied like any
#' other value, and a frozen environment never hangs off the search path
#' (which `saveRDS()` and a PSOCK worker could not restore).
#' @noRd
stable_env <- function(env) {
  isNamespace(env) || identical(env, baseenv()) || identical(env, emptyenv()) ||
    startsWith(environmentName(env), "imports:")
}

#' The first stable environment at or above `env`
#' @noRd
stable_parent <- function(env) {
  while (!stable_env(env)) env <- parent.env(env)
  env
}

#' `into`, holding the current value of each of `names` that `from` finds below
#' its stable parent, each frozen in turn
#' @noRd
freeze_env <- function(names, from, memo, into = NULL) {
  names <- unique(names)
  front <- list()
  e <- from
  while (!identical(e, globalenv()) && !stable_env(e)) {
    front[[length(front) + 1L]] <- e
    e <- parent.env(e)
  }
  if (attached <- identical(e, globalenv())) {
    front[[length(front) + 1L]] <- e
    if (is.null(memo$attached)) memo$attached <- attached_envs()
    e <- .attached$stable
  }
  if (is.null(into)) into <- new.env(parent = e)
  read <- if (memo$slow) mget_each else mget
  vals <- list()
  # the first environment that holds a name is the one it is read from
  for (e in front) {
    if (!length(names)) break
    has <- rlang::env_has(e, names)
    if (any(has)) vals <- c(vals, read(names[has], envir = e))
    names <- names[!has]
  }
  if (attached && length(names)) {
    owner <- attached_owner(names)
    for (k in unique(owner[owner > 0L])) {
      vals <- c(vals, read(names[owner == k], envir = .attached$envs[[k]]))
    }
  }
  types <- vapply(vals, typeof, "")
  for (i in which(types %in% c("closure", "language", "list", "pairlist"))) {
    vals[[i]] <- freeze_value(vals[[i]], memo)
  }
  # an argument never supplied is not a value; a rebuild that needs it says so
  if ("symbol" %in% types) vals <- vals[!vapply(vals, identical, NA, quote(expr = ))]
  list2env(vals, into)
}

# `mget()` without the names whose value cannot be read
mget_each <- function(names, envir) {
  vals <- lapply(names, function(nm) {
    tryCatch(list(get(nm, envir = envir, inherits = FALSE)), error = function(c) NULL)
  })
  names(vals) <- names
  unlist(vals, recursive = FALSE)
}

# The attached packages, from the environment after the global one down to the
# first stable one. A locked one (all but `Autoloads` and what a user attached)
# never gains or loses a name, so which of them holds a name is worked out once.
.attached <- new.env(parent = emptyenv())

attached_envs <- function() {
  e <- parent.env(globalenv())
  same <- !is.null(.attached$stable)
  for (k in .attached$envs) {
    if (!(same <- identical(e, k))) break
    e <- parent.env(e)
  }
  if (same && identical(e, .attached$stable)) return(TRUE)
  envs <- list()
  e <- parent.env(globalenv())
  while (!stable_env(e)) {
    envs[[length(envs) + 1L]] <- e
    e <- parent.env(e)
  }
  .attached$envs <- envs
  .attached$stable <- e
  .attached$locked <- vapply(envs, environmentIsLocked, NA)
  .attached$owner <- integer()
  TRUE
}

# the position in `.attached$envs` of the first that holds each name, 0 for none
attached_owner <- function(names) {
  own <- .attached$owner[names]
  if (anyNA(own)) {
    new <- names[is.na(own)]
    found <- stats::setNames(integer(length(new)), new)
    for (k in rev(which(.attached$locked))) found[rlang::env_has(.attached$envs[[k]], new)] <- k
    .attached$owner <- c(if (length(.attached$owner) < 5000L) .attached$owner, found)
    own[is.na(own)] <- found
  }
  for (k in rev(which(!.attached$locked))) {
    own[rlang::env_has(.attached$envs[[k]], names) & (own == 0L | own > k)] <- k
  }
  own
}

#' `x` with every formula, quosure and user function in it reading frozen values
#' @noRd
freeze_value <- function(x, memo) {
  if (rlang::is_quosure(x)) {
    return(rlang::quo_set_env(x, freeze_env(all.names(rlang::quo_get_expr(x)),
                                            rlang::quo_get_env(x), memo)))
  }
  if (rlang::is_formula(x)) {
    environment(x) <- freeze_env(all.names(x), environment(x), memo)
    return(x)
  }
  if (is.function(x) && !is.primitive(x)) {
    env <- environment(x)
    if (stable_env(env)) return(x)
    key <- rlang::obj_address(x)
    if (!is.null(memo[[key]])) return(memo[[key]])
    # the copy is memoised before its names are, so a recursive function ends
    into <- new.env(parent = stable_parent(env))
    environment(x) <- into
    memo[[key]] <- x
    reads <- c(all.names(body(x)), unlist(lapply(formals(x), all.names)))
    freeze_env(reads[!reads %in% names(formals(x))], env, memo, into)
    return(x)
  }
  if (is.list(x) && (!is.object(x) ||
                     inherits(x, c("abm_agents", "abm_grid", "abm_relation")))) {
    x[] <- lapply(x, freeze_value, memo)
  }
  x
}

.null_quo <- rlang::new_quosure(NULL, emptyenv())

#' The recipe with setup's arguments and formula globals reading frozen values,
#' and the globals an argument read an R variable for instead (`shadowed`)
#' @noRd
freeze_recipe <- function(recipe, plain_names) {
  # a value that cannot be read (an argument never supplied, a promise that
  # fails) fails the lot, which is then done again a name at a time
  tryCatch(freeze_all(recipe, plain_names, slow = FALSE),
           error = function(c) freeze_all(recipe, plain_names, slow = TRUE))
}

freeze_all <- function(recipe, plain_names, slow) {
  memo <- new.env(parent = emptyenv())
  memo$slow <- slow
  for (a in c("agents", "network", "space", "relations")) {
    if (rlang::quo_is_null(recipe[[a]])) {
      recipe[[a]] <- .null_quo
      next
    }
    expr <- rlang::quo_get_expr(recipe[[a]])
    # an object spliced in whole, as `do.call()` does
    if (!is.call(expr) && !is.symbol(expr)) expr <- freeze_value(expr, memo)
    env <- freeze_env(all.names(expr), rlang::quo_get_env(recipe[[a]]), memo)
    bound <- if (length(plain_names) && any(rlang::env_has(env, plain_names))) {
      ls(env, all.names = TRUE)
    }
    recipe$shadowed <- unique(c(recipe$shadowed, as.character(bound[bound %in% plain_names])))
    recipe[[a]] <- rlang::new_quosure(expr, env)
  }
  if (length(plain_names) < length(recipe$globals)) {
    is_f <- vapply(recipe$globals, rlang::is_formula, NA)
    recipe$globals[is_f] <- lapply(recipe$globals[is_f], freeze_value, memo)
  }
  recipe
}

#' Evaluate any one-sided formula entries in `globals` over the tick-0 population
#' @noRd
materialise_globals <- function(globals, groups, call = rlang::caller_env()) {
  out <- as.list(globals)
  if (!any(vapply(out, is.call, NA))) return(out)
  bad <- names(out)[vapply(out, is_formula2, logical(1))]
  if (length(bad)) {
    abm_abort(
      c("Global {.field {bad[[1]]}} was given a two-sided formula.",
        "i" = "Use a one-sided formula, e.g. {.code {bad[[1]]} = ~sum(x)}."),
      class = "tidyABM_bad_globals", call = call
    )
  }
  is_f <- vapply(out, is_formula1, logical(1))
  if (!any(is_f)) return(out)
  combined <- bind_groups(groups)
  n_all <- nrow(combined)
  for (nm in names(out)) {
    val <- out[[nm]]
    if (!is_formula1(val)) next
    quo <- rlang::as_quosure(val)
    expr <- rlang::quo_get_expr(quo)
    env <- abm_eval_env(quo, out[!is_f | match(names(out), names(out)) < match(nm, names(out))],
                        n = n_all)
    if (!needs_mask(expr)) {
      res <- rlang::eval_tidy(expr, data = combined, env = env)
    } else {
      res <- dplyr::pull(dplyr::reframe(combined, .abm_value = !!rlang::quo_set_env(quo, env)),
                         ".abm_value")
    }
    out[[nm]] <- res
  }
  out
}

#' Validate the declared relations against the built population and keep them
#' @noRd
attach_relations <- function(model, relations, call = rlang::caller_env()) {
  if (is.null(relations)) {
    model["relations"] <- NULL
    return(model)
  }
  model$relations <- validate_relations(
    relations, n = n_agents(model),
    agent_cols = setdiff(model_columns(model$groups), c(".id", ".group")),
    globals = model$globals, call = call)
  model
}

#' Keep the `abm_agents()` specifications alongside the population they built
#'
#' The model carries materialised tibbles, and a tibble cannot say *how* a
#' column got its values: `money = 100` and `money = ~rep(100, n)` produce the
#' same 500 numbers. [abm_odd()] has to tell them apart, since ODD's
#' initialisation element is about the declaration rather than about the draw
#' it happened to produce. Nothing in the run reads this.
#' @noRd
with_agent_specs <- function(model, specs) {
  model$agent_specs <- specs
  model
}

#' Coerce the `agents` argument into a named list of specs
#' @noRd
normalise_agent_specs <- function(agents, call = rlang::caller_env()) {
  if (inherits(agents, "abm_agents")) {
    return(list(agents = agents))
  }
  if (is.list(agents) && length(agents) &&
      all(vapply(agents, inherits, logical(1), "abm_agents"))) {
    if (!rlang::is_named(agents)) {
      abm_abort(
        c("A multi-group {.arg agents} list must be named.",
          "i" = 'For example {.code list(buyers = abm_agents(...), sellers = abm_agents(...))}.'),
        class = "tidyABM_unnamed_group", call = call
      )
    }
    return(agents)
  }
  abm_abort(
    c("{.arg agents} must be an {.fn abm_agents} object, or a named list of them.",
      "x" = "Got {.cls {class(agents)[[1]]}}."),
    class = "tidyABM_bad_agents", call = call
  )
}

#' Total number of agents in a model
#' @export
#' @param x An `abm_model` or `abm_result` object.
#' @param ... Unused.
#' @return An integer.
n_agents <- function(x, ...) UseMethod("n_agents")

#' @export
n_agents.abm_model <- function(x, ...) {
  sum(vapply(x$groups, .row_names_info, 0L, 2L))
}

#' @export
print.abm_model <- function(x, ...) {
  cli::cli_text("{.cls abm_model} {.strong {n_agents(x)}} agent{?s} in {length(x$groups)} group{?s}")
  for (nm in names(x$groups)) {
    g <- x$groups[[nm]]
    cols <- setdiff(names(g), c(".id", ".group"))
    cli::cli_bullets(c("*" = "{.field {nm}}: {nrow(g)} agent{?s} [{.val {cols}}]"))
  }
  if (length(x$globals)) {
    cli::cli_bullets(c("*" = "globals: {.val {names(x$globals)}}"))
  }
  if (!is.null(x$edges)) {
    cli::cli_bullets(c("*" = "network: {nrow(x$edges)} edge{?s}"))
  }
  for (rn in names(x$relations)) {
    rel <- x$relations[[rn]]
    cli::cli_bullets(c("*" = "relation {.field {rn}}: {nrow(rel$edges)} pair{?s} [{.val {rel$cols}}]"))
  }
  if (!is.null(x$lattice)) {
    l <- x$lattice
    on_txt <- if (is.null(l$on)) " (patchless)" else cli::format_inline(" on {.field {l$on}}")
    t_txt <- if (all(l$torus)) ", torus" else if (!any(l$torus)) ", bounded" else
      paste0(", torus = (", paste(l$torus, collapse = ", "), ")")
    cli::cli_bullets(c(
      "*" = "lattice: {.val {l$type}} {paste(l$dims, collapse = ' x ')}{on_txt}{t_txt}"
    ))
  } else if (!is.null(x$space)) {
    sp <- x$space
    t_txt <- if (all(sp$torus)) ", torus" else if (!any(sp$torus)) ", bounded" else
      paste0(", torus = (", paste(sp$torus, collapse = ", "), ")")
    cli::cli_bullets(c(
      "*" = "space: {.val {sp$type}} {paste(sp$dims, collapse = ' x ')}{t_txt}"
    ))
  }
  invisible(x)
}
