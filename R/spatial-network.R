# Spatial grammar: the lattice as a network type -----------------------
#
# A lattice *is a network*. `abm_network(type = "grid" | "line")` produces the
# same from/to edge tibble every other network type produces, so patches are
# ordinary agents and everything that already reads a network works on a grid
# with no change. This file holds every piece of the spatial grammar that is
# not the `abm_move()` step (that is in spatial-move.R); the core engine files
# only carry thin hooks that delegate here.
#
# Tiers (see `models/spatial/grammar-spec.md`):
#   L0  the lattice network type, `.x`/`.y` injection, count inheritance,
#       `abm_grid()` sugar
#   L1  `abm_neighbours(..., .where = "north")` -- one named lattice neighbour
#   L2  `.cell` on mobile groups, `at =` placement, the `within = .id == own_.cell`
#       equijoin fast path, `abm_match(.by = <col>)`
#   L2+ extra `abm_move()` arguments, added per model

# --- lattice metadata -------------------------------------------------------

#' Is this network spec a lattice?
#' @noRd
is_lattice_spec <- function(spec) {
  !is.null(spec) && inherits(spec, "abm_network") &&
    !is.null(spec$type) && spec$type %in% c("grid", "line")
}

#' Validate the lattice arguments of `abm_network()` and return a spec
#'
#' Called from [abm_network()] when `type` is `"grid"` or `"line"`. Keeps all
#' of the lattice-specific checking out of the core constructor.
#' @noRd
lattice_network_spec <- function(type, dims, diagonals, torus, on,
                                 call = rlang::caller_env()) {
  if (is.null(dims) || !is.numeric(dims) || anyNA(dims) ||
      any(dims != as.integer(dims)) || any(dims < 1)) {
    abm_abort(
      c("{.arg dims} must be positive whole numbers.",
        "i" = if (type == "grid") '{.code dims = c(width, height)} for a grid.'
              else '{.code dims = width} for a line.'),
      class = "tidyABM_bad_dims", call = call
    )
  }
  dims <- as.integer(dims)
  if (type == "grid" && length(dims) != 2L) {
    abm_abort(c('A grid needs {.code dims = c(width, height)}.',
                "x" = "Got {length(dims)} value{?s}."),
              class = "tidyABM_bad_dims", call = call)
  }
  if (type == "line" && length(dims) != 1L) {
    abm_abort(c('A line needs {.code dims = width}.',
                "x" = "Got {length(dims)} value{?s}."),
              class = "tidyABM_bad_dims", call = call)
  }
  if (type == "line" && !is.null(diagonals)) {
    abm_abort(
      c('{.arg diagonals} is a grid idea; a line has none.',
        "i" = 'Drop it, or use {.code type = "grid"}.'),
      class = "tidyABM_irrelevant_arg", call = call
    )
  }
  if (!is.null(diagonals) && !rlang::is_bool(diagonals)) {
    abm_abort("{.arg diagonals} must be {.code TRUE} or {.code FALSE}.",
              class = "tidyABM_bad_arg", call = call)
  }
  if (!is.null(torus) && !rlang::is_bool(torus)) {
    abm_abort("{.arg torus} must be {.code TRUE} or {.code FALSE}.",
              class = "tidyABM_bad_arg", call = call)
  }
  if (!is.null(on) && (!rlang::is_string(on))) {
    abm_abort("{.arg on} must be a single group name.",
              class = "tidyABM_bad_arg", call = call)
  }
  new_abm_network(
    type, degree = NULL, edges = NULL,
    dims = dims,
    diagonals = if (type == "grid") diagonals %||% TRUE else NULL,
    torus = torus %||% TRUE,
    on = on
  )
}

.lattice_cache <- new.env(parent = emptyenv())
.lattice_edges_cache <- new.env(parent = emptyenv())
.last_lattice <- new.env(parent = emptyenv())

#' Turn a lattice spec into its coordinate/neighbour metadata
#'
#' Convention: 1-based, row-major, `.id = .x + (.y - 1) * w`, `.y` increases
#' upward. A line gives `.x` only. The returned list travels on the model and
#' the run state as `$lattice`.
#' @noRd
build_lattice <- function(spec, group_name) {
  type <- spec$type
  dims <- spec$dims
  is_1d <- type == "line" || length(dims) == 1L
  # the same lattice as last time, without building its key
  if (identical(spec, .last_lattice$spec) && identical(group_name, .last_lattice$on)) {
    return(.last_lattice$lat)
  }
  torus <- rep_len(if (is.null(spec$torus)) TRUE else as.logical(spec$torus), length(dims))
  diagonals <- if (!is_1d) spec$diagonals %||% TRUE else FALSE
  key_type <- if (is_1d) "line" else "grid"
  lkey <- paste(key_type, typeof(dims), paste(dims, collapse = "x"),
                paste(torus, collapse = ","), diagonals,
                group_name %||% "", sep = "|")
  hit <- .lattice_cache[[lkey]]
  if (!is.null(hit)) return(last_lattice(spec, group_name, hit))

  if (is_1d) {
    w <- dims[[1]]
    ncell <- w
    x <- seq_len(w)
    y <- NULL
    west <- shift_line(x, -1L, w, torus[[1]])
    east <- shift_line(x, 1L, w, torus[[1]])
    dir_nb <- list(west = west, east = east,
                   left = west, right = east)
    nb <- nb_lists(list(west, east), ncell)
  } else {
    w <- dims[[1]]; h <- dims[[2]]
    ncell <- w * h
    x <- rep(seq_len(w), times = h)
    y <- rep(seq_len(h), each = w)
    north <- grid_shift(x, y, 0L,  1L, w, h, torus[[1]], torus[[2]])
    south <- grid_shift(x, y, 0L, -1L, w, h, torus[[1]], torus[[2]])
    east  <- grid_shift(x, y, 1L,  0L, w, h, torus[[1]], torus[[2]])
    west  <- grid_shift(x, y, -1L, 0L, w, h, torus[[1]], torus[[2]])
    dir_nb <- list(north = north, south = south, east = east, west = west)
    offs <- list(c(0L, 1L), c(0L, -1L), c(1L, 0L), c(-1L, 0L))
    if (diagonals) {
      offs <- c(offs, list(c(1L, 1L), c(1L, -1L), c(-1L, 1L), c(-1L, -1L)))
    }
    cols <- lapply(offs, function(o) grid_shift(x, y, o[[1]], o[[2]], w, h, torus[[1]], torus[[2]]))
    nb <- nb_lists(cols, ncell)
  }
  if (any(torus) && any(dims <= 2L)) {
    nb <- lapply(seq_len(ncell), function(i) setdiff(unique(nb[[i]]), i))
  }

  out <- list(
    type = key_type,
    dims = dims, torus = if (length(unique(torus)) == 1L) torus[[1]] else torus,
    diagonals = diagonals,
    on = group_name, ncell = ncell,
    x = as.integer(x), y = if (is.null(y)) NULL else as.integer(y),
    nb = nb, dir_nb = dir_nb
  )
  if (length(.lattice_cache) >= 64L) rm(list = ls(.lattice_cache), envir = .lattice_cache)
  assign(lkey, out, envir = .lattice_cache)
  last_lattice(spec, group_name, out)
}

last_lattice <- function(spec, on, lat) {
  .last_lattice$spec <- spec
  .last_lattice$on <- on
  .last_lattice$lat <- lat
  lat
}

#' Each cell's neighbours, in the order of `cols` (one neighbour id per cell
#' and direction, `NA` past an edge), without the `NA`s
#' @noRd
nb_lists <- function(cols, ncell) {
  m <- do.call(rbind, cols)
  keep <- !is.na(m)
  vctrs::vec_chop(m[keep], sizes = colSums(keep))
}

#' 1-D neighbour index in direction `d` (+/-1), NA past a bounded edge
#' @noRd
shift_line <- function(x, d, w, torus) {
  nx <- x + d
  if (torus) return(as.integer(((nx - 1L) %% w) + 1L))
  nx[nx < 1L | nx > w] <- NA_integer_
  as.integer(nx)
}

#' Grid neighbour cell id after moving (dx, dy), NA past a bounded edge
#' @noRd
grid_shift <- function(x, y, dx, dy, w, h, torus_x, torus_y = torus_x) {
  nx <- x + dx; ny <- y + dy
  if (torus_x) nx <- ((nx - 1L) %% w) + 1L
  if (torus_y) ny <- ((ny - 1L) %% h) + 1L
  if (torus_x && torus_y) return(as.integer(nx + (ny - 1L) * w))
  ok <- nx >= 1L & nx <= w & ny >= 1L & ny <= h
  out <- rep(NA_integer_, length(x))
  out[ok] <- as.integer(nx[ok] + (ny[ok] - 1L) * w)
  out
}

#' The lattice as a from/to edge tibble (undirected, each edge once)
#' @noRd
lattice_edges <- function(lat) {
  if (rlang::is_reference(lat, .last_lattice$edges_of)) return(.last_lattice$edges)
  ekey <- paste(lat$type, paste(lat$dims, collapse = "x"),
                paste(rep_len(lat$torus, length(lat$dims)), collapse = ","),
                isTRUE(lat$diagonals), sep = "|")
  hit <- .lattice_edges_cache[[ekey]]
  if (!is.null(hit)) return(last_edges(lat, hit))

  from <- rep(seq_len(lat$ncell), lengths(lat$nb))
  to <- unlist(lat$nb, use.names = FALSE)
  out <- if (!length(to)) {
    tibble::new_tibble(list(from = integer(), to = integer()), nrow = 0L)
  } else {
    keep <- from < to
    tibble::new_tibble(list(from = as.integer(from[keep]), to = as.integer(to[keep])),
                       nrow = sum(keep))
  }
  if (length(.lattice_edges_cache) >= 64L) {
    rm(list = ls(.lattice_edges_cache), envir = .lattice_edges_cache)
  }
  assign(ekey, out, envir = .lattice_edges_cache)
  last_edges(lat, out)
}

last_edges <- function(lat, edges) {
  .last_lattice$edges_of <- lat
  .last_lattice$edges <- edges
  edges
}

# --- setup: build the lattice before the agent columns --------------------

#' Set up a model whose network is a lattice
#'
#' Mirrors the tail of [abm_setup()], but the lattice is materialised *first*
#' so `.x` / `.y` are in scope in the wired group's column formulas, and the
#' wired group inherits its count from `prod(dims)`.
#' @noRd
setup_lattice <- function(specs, network, globals, extra_network = NULL,
                          from_space = FALSE, call = rlang::caller_env()) {
  on <- network$on
  if (is.null(on)) {
    if (from_space) {
      # Under `abm_space(type = "grid")`, implicitly wire a lone group ONLY if
      # it omits `n`; if all groups specify `n`, build a patchless grid (`on = NULL`).
      has_n <- vapply(specs, function(s) !is.null(s$n), logical(1))
      if (length(specs) == 1L && !has_n[[1]]) {
        on <- names(specs)[[1]]
      } else if (all(has_n)) {
        on <- NULL
      } else {
        abm_abort(
          c("A grid space with an unsized group needs {.arg on} to say which group to wire.",
            "i" = 'Pass {.code on = "<group>"} in {.fn abm_space}, or give every group an {.arg n} for a patchless grid.'),
          class = "tidyABM_missing_arg", call = call
        )
      }
    } else {
      if (length(specs) != 1L) {
        abm_abort(
          c("A lattice network needs {.arg on} to say which group to wire.",
            "i" = 'For example {.code abm_network(type = "grid", dims = ..., on = "patches")}.'),
          class = "tidyABM_missing_arg", call = call
        )
      }
      on <- names(specs)[[1]]
    }
  }
  if (!is.null(on) && !on %in% names(specs)) {
    abm_abort(
      c("{.arg on} names a group that is not in {.arg agents}.",
        "x" = "No group {.field {on}}.",
        "i" = "Groups: {.field {names(specs)}}."),
      class = "tidyABM_bad_arg", call = call
    )
  }

  lat <- build_lattice(network, on)
  groups <- list()
  wired <- NULL
  offset <- 0L

  if (!is.null(on)) {
    wired_spec <- specs[[on]]
    if (!is.null(wired_spec$n) && wired_spec$n != lat$ncell) {
      abm_abort(
        c("The wired group's {.arg n} does not match the lattice.",
          "x" = "{.code n = {wired_spec$n}} but {.code prod(dims) = {lat$ncell}}.",
          "i" = "Omit {.arg n} for a grid-wired group; it is inherited."),
        class = "tidyABM_bad_n", call = call
      )
    }
    if (!is.null(wired_spec$at)) {
      abm_abort(
        c("{.arg at} places mobile agents on the lattice; the wired group *is* the lattice.",
          "i" = "Drop {.arg at} from group {.field {on}}."),
        class = "tidyABM_irrelevant_arg", call = call
      )
    }
    # wired group first, always, so cell ids are 1..prod(dims) == the group's .id
    wired <- materialise_lattice_group(wired_spec, on, lat, globals)
    groups[[on]] <- wired
    offset <- lat$ncell
  }

  other_names <- if (is.null(on)) names(specs) else unique(names(specs)[names(specs) != on])
  for (nm in other_names) {
    s <- specs[[nm]]
    if (is.null(s$n)) {
      abm_abort(
        c("Group {.field {nm}} needs an {.arg n}.",
          "i" = "Only the grid-wired group inherits its count."),
        class = "tidyABM_bad_n", call = call
      )
    }
    g <- materialise_agents(s, nm, id_offset = offset, globals = globals)
    g <- place_on_lattice(g, s, nm, lat, wired, globals, call)
    groups[[nm]] <- g
    offset <- offset + s$n
  }

  lat_edges <- if (!is.null(on)) lattice_edges(lat) else NULL
  net_edges <- if (!is.null(extra_network)) {
    materialise_network(extra_network, n = offset, groups = groups, call = call)
  } else NULL

  if (!is.null(extra_network)) {
    edges <- net_edges
    space_edges <- lat_edges
    net_spec <- extra_network
  } else {
    edges <- lat_edges
    space_edges <- NULL
    net_spec <- if (from_space) NULL else network
  }

  model <- new_abm_model(groups, as.list(globals), edges, net_spec,
                         lattice = lat, space = if (from_space) network else NULL,
                         space_edges = space_edges)
  model
}

#' Materialise the wired group, with `.x` / `.y` visible to its formulas
#' @noRd
materialise_lattice_group <- function(spec, group_name, lat, globals) {
  n <- lat$ncell
  out <- list(.id = seq_len(n))
  out$.x <- lat$x
  if (!is.null(lat$y)) out$.y <- lat$y
  mask_extra <- list(n = n, dims = lat$dims)
  scope <- setup_scopes(n, globals)

  for (nm in names(spec$cols)) {
    val <- spec$cols[[nm]]
    if (is_formula1(val)) {
      value <- setup_eval(val, scope, c(out, mask_extra))
    } else {
      value <- val
    }
    if (length(value) == 1L) {
      value <- rep(value, n)
    } else if (length(value) != n) {
      abm_abort(
        c("Column {.field {nm}} has the wrong length.",
          "x" = "It returned {length(value)} value{?s}, but the lattice has {n} cell{?s}."),
        class = "tidyABM_bad_column_length"
      )
    }
    out[[nm]] <- value
  }
  out$.group <- rep(group_name, n)
  front_cols(out, c(".id", ".group"), n)
}

#' Give a mobile group its `.cell` (and the `.x` / `.y` that mirror it)
#' @noRd
place_on_lattice <- function(g, spec, group_name, lat, wired, globals,
                             call = rlang::caller_env()) {
  n <- nrow(g)
  trusted_int <- FALSE
  if (!is.null(spec$at)) {
    at_expr <- rlang::quo_get_expr(spec$at)
    if (identical(at_expr, "unique")) {
      if (n > lat$ncell) {
        abm_abort(
          c('{.code at = "unique"} requires at least as many cells as agents.',
            "x" = "Group {.field {group_name}} has {n} agent{?s}, but the grid has only {lat$ncell} cell{?s}."),
          class = "tidyABM_bad_arg", call = call
        )
      }
      cell <- sample.int(lat$ncell, n, replace = FALSE)
      trusted_int <- TRUE
    } else {
      # evaluated once, like a column formula: sees the group's own columns, `n`,
      # `dims`, and the wired group's columns (when present).
      mask <- c(if (!is.null(wired)) as.list(wired), list(n = n, dims = lat$dims), as.list(g))
      # both sides carry `.id` and `.group`; the moving group's win, so `at` reads
      # as a column formula of *this* group that happens to see the cells too
      mask <- mask[!duplicated(names(mask), fromLast = TRUE)]
      at_quo <- rlang::quo_set_env(spec$at, setup_eval_env(spec$at, n, globals))
      cell <- rlang::eval_tidy(at_quo, data = mask)
      if (length(cell) == 1L) cell <- rep(cell, n)
      if (length(cell) != n) {
        abm_abort(
          c("{.arg at} for group {.field {group_name}} has the wrong length.",
            "x" = "It returned {length(cell)} value{?s}, but there {?is/are} {n} agent{?s}."),
          class = "tidyABM_bad_column_length", call = call
        )
      }
    }
  } else {
    cell <- sample.int(lat$ncell, n, replace = TRUE)
    trusted_int <- TRUE
  }
  if (!trusted_int) {
    # a cell id is a whole number; `TRUE` or `2.5` is a formula that meant
    # something else (`which(nest)` rather than `nest`), not a cell
    bad_cell <- if (is.integer(cell)) {
      anyNA(cell) || any(cell < 1L | cell > lat$ncell)
    } else {
      !is.numeric(cell) || anyNA(cell) || any(cell != round(cell)) ||
        any(cell < 1L | cell > lat$ncell)
    }
    if (bad_cell) {
      abm_abort(
        c("{.arg at} for group {.field {group_name}} must land on a cell.",
          "x" = "Every value must be a whole number in {.code 1:{lat$ncell}}, with no {.val NA}.",
          "i" = if (is.logical(cell)) "A logical mask is not a cell id: try {.code which(...)}."),
        class = "tidyABM_bad_arg", call = call
      )
    }
    cell <- as.integer(cell)
  }
  cols <- unclass(g)
  cols$.cell <- cell
  cols$.x <- lat$x[cell]
  if (!is.null(lat$y)) cols$.y <- lat$y[cell]
  new_tbl(cols, n)
}

#' Re-derive `.x` / `.y` from `.cell` for every group that has one
#'
#' Called after a step that can move an agent, so `.x` / `.y` always mirror the
#' current `.cell`.
#' @noRd
sync_cell_coords <- function(state) {
  lat <- state$lattice
  if (is.null(lat)) return(state)
  for (nm in names(state$groups)) {
    g <- state$groups[[nm]]
    if (!".cell" %in% names(g) || !nrow(g)) next
    cell <- g$.cell
    # A rule may write `.cell` -- that is what moving is -- so what it wrote has
    # to be a cell. Checked here rather than in every step that can write a
    # column, since every one of them ends up here.
    if (!is.numeric(cell) || anyNA(cell) || any(cell != round(cell)) ||
        any(cell < 1L | cell > lat$ncell)) {
      abm_abort(
        c("{.code .cell} on group {.field {nm}} does not name a cell.",
          "x" = "Every value must be a whole number in {.code 1:{lat$ncell}}, with no {.val NA}.",
          "i" = "A mobile agent's {.code .cell} is the {.code .id} of the cell it stands on."),
        class = "tidyABM_bad_cell"
      )
    }
    if (!is.integer(cell)) {
      cell <- as.integer(cell)
      g <- set_col(g, ".cell", cell)
    }
    # this runs after every step that can write a column, so it writes only
    # when something has actually moved
    x <- lat$x[cell]
    if (!identical(x, g$.x)) g <- set_col(g, ".x", x)
    if (!is.null(lat$y)) {
      y <- lat$y[cell]
      if (!identical(y, g$.y)) g <- set_col(g, ".y", y)
    }
    state$groups[[nm]] <- g
  }
  state
}

# --- abm_grid() sugar ----------------------------------------------------

#' A grid of patches, as a single declaration
#'
#' `abm_grid()` is sugar for a patch-heavy model. It desugars to an
#' [abm_agents()] group plus an [abm_space()] of `type = "grid"` wired to it,
#' so the [abm_go()] block is identical either way. Use the explicit two-line
#' form instead when the space should be visible in the setup, or when another
#' network sits alongside it.
#'
#' ```r
#' patches <- abm_grid(dims = c(w, h), diagonals = FALSE, torus = FALSE,
#'                     state = ~sample(c("tree", "empty"), n, TRUE))
#' ```
#'
#' desugars to
#'
#' ```r
#' agents = list(patches = abm_agents(state = ~...)),
#' space  = abm_space(type = "grid", dims = c(w, h),
#'                    diagonals = FALSE, torus = FALSE, on = "patches")
#' ```
#'
#' @param dims `c(width, height)`. The cell count is `prod(dims)`, and the
#'   wired group inherits it -- do not pass `n`.
#' @param diagonals `TRUE` (the default) for an 8-neighbour Moore lattice,
#'   `FALSE` for a 4-neighbour von Neumann one.
#' @param torus `TRUE` (the default) wraps the edges; `FALSE` gives a bounded
#'   grid whose border cells have fewer neighbours.
#' @param ... Patch column specifications, exactly as [abm_agents()] takes them
#'   (`n` is available inside a formula and equals `prod(dims)`, but cannot be
#'   passed; neither can `at`, which places the groups standing *on* the grid).
#'
#' @return An `abm_grid` object, recognised by [abm_setup()].
#' @seealso [abm_space()], [abm_agents()].
#' @export
#' @examples
#' life <- abm_setup(
#'   agents = abm_grid(dims = c(20, 20), alive = ~runif(n) < 0.3)
#' )
abm_grid <- function(dims, diagonals = TRUE, torus = TRUE, ...) {
  cols <- rlang::list2(...)
  if (length(cols) && !rlang::is_named(cols)) {
    abm_abort("Every column passed to {.fn abm_grid} must be named.",
              class = "tidyABM_unnamed_column")
  }
  bad <- grep("^\\.", names(cols), value = TRUE)
  if (length(bad)) {
    abm_abort(
      c("Column names beginning with {.code .} are reserved by tidyABM.",
        "x" = "Rename {.field {bad}}."),
      class = "tidyABM_reserved_column"
    )
  }
  bad_cell <- grep("^cell_", names(cols), value = TRUE)
  if (length(bad_cell)) {
    abm_abort(
      c("Column names beginning with {.code cell_} are reserved for reading patch columns.",
        "x" = "Rename {.field {bad_cell}}."),
      class = "tidyABM_reserved_column"
    )
  }
  # `...` are patch columns, so an `n` or `at` here would silently become one
  if ("n" %in% names(cols)) {
    abm_abort(
      c("{.fn abm_grid} has no {.arg n}: the cell count is {.code prod(dims)}.",
        "i" = "Drop it; {.code n} is still usable inside a column formula."),
      class = "tidyABM_bad_n"
    )
  }
  if ("at" %in% names(cols)) {
    abm_abort(
      c("{.arg at} places mobile agents on the lattice; the grid *is* the lattice.",
        "i" = "Give {.arg at} to the group standing on the grid, in {.fn abm_agents}."),
      class = "tidyABM_irrelevant_arg"
    )
  }
  structure(
    list(dims = dims, diagonals = diagonals, torus = torus, cols = cols),
    class = "abm_grid"
  )
}

#' Expand any `abm_grid()` in an `agents` argument into a spec + network
#'
#' Returns `list(agents = <named list of abm_agents>, network = <abm_network>)`.
#' Called at the top of [abm_setup()].
#' @noRd
expand_abm_grid <- function(agents, network, space = NULL, call = rlang::caller_env()) {
  if (inherits(agents, "abm_agents")) {
    return(list(agents = agents, network = network, space = space))
  }
  if (inherits(agents, "abm_grid")) {
    agents <- list(patches = agents)
  }
  if (!is.list(agents)) return(list(agents = agents, network = network, space = space))
  is_grid <- vapply(agents, inherits, logical(1), "abm_grid")
  if (!any(is_grid)) return(list(agents = agents, network = network, space = space))
  if (sum(is_grid) > 1L) {
    abm_abort(
      c("A model can have one {.fn abm_grid} group.",
        "x" = "Got {sum(is_grid)}: {.field {names(agents)[is_grid]}}."),
      class = "tidyABM_bad_agents", call = call
    )
  }
  if (!rlang::is_named(agents)) {
    abm_abort(
      c("An {.arg agents} list that contains an {.fn abm_grid} must be named.",
        "i" = 'For example {.code list(patches = abm_grid(...), sheep = abm_agents(...))}.'),
      class = "tidyABM_unnamed_group", call = call
    )
  }
  if (!is.null(network) || !is.null(space)) {
    abm_abort(
      c("{.fn abm_grid} builds its own grid space/network.",
        "i" = "Drop {.arg network}/{.arg space}, or use {.fn abm_agents} + {.fn abm_space} throughout."),
      class = "tidyABM_conflicting_args", call = call
    )
  }
  gi <- which(is_grid)
  gname <- names(agents)[[gi]]
  gr <- agents[[gi]]
  agents[[gi]] <- new_abm_agents(n = NULL, cols = gr$cols)
  network <- abm_network(type = "grid", dims = gr$dims,
                         diagonals = gr$diagonals, torus = gr$torus,
                         on = gname)
  list(agents = agents, network = network, space = space)
}

#' @export
print.abm_grid <- function(x, ...) {
  cli::cli_text("{.cls abm_grid} {.strong {paste(x$dims, collapse = 'x')}} cells")
  cli::cli_bullets(c(
    "*" = "diagonals = {x$diagonals}",
    "*" = "torus = {x$torus}"
  ))
  for (nm in names(x$cols)) {
    val <- x$cols[[nm]]
    shown <- if (is_formula1(val)) paste0("~", deparse1(rlang::f_rhs(val)))
             else deparse1(val)
    cli::cli_bullets(c("*" = "{.field {nm}} = {.code {shown}}"))
  }
  invisible(x)
}

# --- L1: one named lattice neighbour ------------------------------------

#' The (focal, that-one-neighbour) view for `abm_neighbours(.where = )`
#'
#' Restricts the neighbourhood to the single lattice neighbour in a named
#' compass direction. A focal cell with no such neighbour (a bounded edge)
#' contributes no row, so the aggregate over it comes out `NA`.
#' @noRd
directional_view <- function(step, combined, state) {
  lat <- state$lattice
  if (is.null(lat)) {
    abm_abort(
      c("{.arg .where} needs a lattice network.",
        "i" = 'Add {.code abm_network(type = "grid", ...)} or {.code type = "line"}.'),
      class = "tidyABM_no_lattice"
    )
  }
  where <- tolower(step$where)
  valid <- names(lat$dir_nb)
  if (!where %in% valid) {
    abm_abort(
      c("{.arg .where} must be one of {.val {valid}}.",
        "x" = "Got {.val {step$where}}."),
      class = "tidyABM_bad_where"
    )
  }
  # Every agent that is *somewhere* has a direction: a wired cell is its own
  # `.id`, a mobile agent's is the `.cell` it stands on. The neighbour looked
  # up is always a cell, so the candidate row is always a wired-group row.
  focal_cell <- rep(NA_integer_, nrow(combined))
  is_wired <- combined$.group == lat$on
  focal_cell[is_wired] <- combined$.id[is_wired]
  if (".cell" %in% names(combined)) {
    mob <- !is_wired & !is.na(combined$.cell)
    focal_cell[mob] <- combined$.cell[mob]
  }
  nb_cell <- rep(NA_integer_, nrow(combined))
  has_cell <- !is.na(focal_cell)
  nb_cell[has_cell] <- lat$dir_nb[[where]][focal_cell[has_cell]]

  keep <- which(!is.na(nb_cell))
  cand_idx <- match(nb_cell[keep], combined$.id)
  ok <- !is.na(cand_idx)
  pair_view(combined, keep[ok], cand_idx[ok], state$relations)
}

# --- L2: the `within = .id == own_.cell` equijoin fast path -------------

#' Split an `&`-chain of conditions into its conjuncts
#' @noRd
and_conjuncts <- function(expr) {
  if (rlang::is_call(expr, "&") && length(expr) == 3L) {
    return(c(and_conjuncts(expr[[2]]), and_conjuncts(expr[[3]])))
  }
  list(expr)
}

#' Find an `own_<col> == <col>` (or the reverse) equality among the conjuncts
#'
#' Returns `list(focal = "<col the own_ prefix named>", cand = "<other col>",
#' rest = <remaining conjuncts>)`, or `NULL` if there is no such equality.
#' @noRd
equijoin_key <- function(within_expr) {
  parts <- and_conjuncts(within_expr)
  for (i in seq_along(parts)) {
    p <- parts[[i]]
    if (!rlang::is_call(p, "==") || length(p) != 3L) next
    lhs <- p[[2]]; rhs <- p[[3]]
    if (!rlang::is_symbol(lhs) || !rlang::is_symbol(rhs)) next
    ln <- rlang::as_string(lhs); rn <- rlang::as_string(rhs)
    lo <- startsWith(ln, "own_"); ro <- startsWith(rn, "own_")
    if (lo && !ro) {
      return(list(focal = sub("^own_", "", ln), cand = rn,
                  rest = parts[-i]))
    }
    if (ro && !lo) {
      return(list(focal = sub("^own_", "", rn), cand = ln,
                  rest = parts[-i]))
    }
  }
  NULL
}

#' The (focal, candidate) view for `within =`, via a hash join when possible
#'
#' Recognises `within = <col> == own_<col> [& ...]` and joins on that equality
#' instead of building every (focal, candidate) pair, so a co-location lookup
#' over thousands of patches is linear rather than quadratic. Returns `NULL`
#' when the pattern is not present, so the caller can fall back to the full
#' [attribute_view()].
#' @noRd
equijoin_view <- function(step, combined, globals, relations = NULL,
                          vars = NULL, space = NULL) {
  key <- planned(step, "equijoin", equijoin_key(rlang::quo_get_expr(step$within)))
  if (is.null(key)) return(NULL)
  if (!key$focal %in% names(combined) || !key$cand %in% names(combined)) {
    return(NULL)
  }
  n <- nrow(combined)
  focal_key <- combined[[key$focal]]
  cand_key <- combined[[key$cand]]

  if (key$cand == ".id" || !anyDuplicated(cand_key[!is.na(cand_key)])) {
    # The usual direction -- a mobile agent reading the cell it stands on --
    # joins on the candidate's `.id`, which is unique, so the join is one
    # `match()`: no sort over the whole lattice for the sake of a handful of
    # movers.
    cand_idx <- match(focal_key, cand_key, incomparables = NA)
    focal_idx <- which(!is.na(cand_idx))
    cand_idx <- cand_idx[focal_idx]
  } else {
    # Otherwise a sort plus a run-length table, rather than a per-key list:
    # this runs on every tick of every co-location model, so it stays
    # vectorised.
    ord <- order(cand_key, na.last = NA)
    if (!length(ord)) return(pair_view(combined, integer(), integer(), relations))
    sorted <- cand_key[ord]
    runs <- rle(sorted)
    starts <- cumsum(c(1L, runs$lengths))[seq_along(runs$lengths)]

    j <- match(focal_key, runs$values)
    reps <- ifelse(is.na(j), 0L, runs$lengths[j])
    hit <- reps > 0L
    if (!any(hit)) return(pair_view(combined, integer(), integer(), relations))

    cand_idx <- ord[sequence(reps[hit], from = starts[j[hit]])]
    focal_idx <- rep(seq_len(n), reps)
  }
  if (!length(cand_idx)) return(pair_view(combined, integer(), integer(), relations, vars, space = space))
  view <- pair_view(combined, focal_idx, cand_idx, relations, vars, space = space)
  if (length(key$rest)) {
    env <- rlang::quo_get_env(step$within)
    rest_expr <- Reduce(function(a, b) rlang::call2("&", a, b), key$rest)
    keep <- eval_over_view(rlang::new_quosure(rest_expr, env), view, globals)
    if (!is.logical(keep)) keep <- as.logical(keep)
    if (length(keep) == 1L) keep <- rep(keep, nrow(view))
    keep[is.na(keep)] <- FALSE
    view <- vctrs::vec_slice(view, keep)
  }
  view
}
