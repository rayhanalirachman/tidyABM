# Model helper functions with loops, run natively
#
# A step only R can evaluate usually calls a function of the model's own: a market
# that matches buyers and sellers one at a time. R spends its time interpreting that
# loop. `fn_compile()` turns such a function, and the model's functions it calls,
# into a program for the interpreter in `src/rust/src/helper.rs`, which works on R's
# values by R's rules and draws from R's own stream. Whatever it does not know (a
# function, a type, an `NA` where R's answer is subtle, an error, a warning) it
# declines: the seed is put back and the function itself is called.

# the functions the interpreter takes: their arguments' names in order (`...`: any
# number, unnamed). `helper.rs` has the same names
fn_heads <- list(
  min = "...", max = "...", c = "...", pmin = "...", pmax = "...",
  pmin.int = "...", pmax.int = "...", order = "...",
  sum = "x", any = "x", all = "x", mean = "x", which = "x", which.min = "x", which.max = "x",
  length = "x", numeric = "length", double = "length", integer = "length", logical = "length",
  seq_len = "length.out", seq_along = "along.with", rep = c("x", "times", "each"),
  cumsum = "x", abs = "x", sqrt = "x", exp = "x", log = "x", floor = "x", ceiling = "x",
  as.integer = "x", as.numeric = "x", as.double = "x", is.na = "x", is.null = "x", rev = "x",
  ifelse = c("test", "yes", "no"), tabulate = c("bin", "nbins"), duplicated = "x",
  match = c("x", "table"), matrix = c("data", "nrow", "ncol", "byrow"), nrow = "x", ncol = "x", t = "x",
  rowSums = "x", colSums = "x", rowMeans = "x", colMeans = "x", round = c("x", "digits"),
  outer = c("X", "Y", "FUN"), plogis = "q", as.vector = "x", dim = "x", drop = "x",
  prod = "x", var = "x", sd = "x", median = "x", range = "x", diff = "x", unique = "x",
  sign = "x", trunc = "x", sin = "x", cos = "x", tanh = "x", log1p = "x", expm1 = "x",
  log2 = "x", log10 = "x", is.finite = "x", isTRUE = "x", isFALSE = "x", unlist = "x", lengths = "x",
  crossprod = c("x", "y"), `%*%` = c("x", "y"), `%in%` = c("x", "table"),
  setdiff = c("x", "y"), union = c("x", "y"), intersect = c("x", "y"),
  sort = c("x", "decreasing"), sort.int = c("x", "decreasing"), row = "x", col = "x",
  max.col = c("m", "ties.method"), head = c("x", "n"), tail = c("x", "n"),
  seq = c("from", "to", "by", "length.out"), rep.int = c("x", "times"), rep_len = c("x", "length.out"),
  vector = c("mode", "length"), rowsum = c("x", "group", "reorder"),
  if_else = c("condition", "true", "false"), hist = c("x", "breaks", "plot"),
  sample.int = c("n", "size", "replace", "prob"), sample = c("x", "size", "replace", "prob"),
  runif = c("n", "min", "max"), rnorm = c("n", "mean", "sd"), rexp = c("n", "rate"),
  rpois = c("n", "lambda"), rbinom = c("n", "size", "prob"), rbeta = c("n", "shape1", "shape2"),
  rlnorm = c("n", "meanlog", "sdlog"),
  `!` = "x", `:` = c("from", "to"))
fn_draws <- c("sample.int", "sample", "runif", "rnorm", "rexp", "rpois", "rbinom", "rbeta", "rlnorm")
# the packages of those that are not base R's
fn_home <- c(
  runif = "stats", rnorm = "stats", rexp = "stats", rpois = "stats", rbinom = "stats",
  rbeta = "stats", rlnorm = "stats",
  plogis = "stats", var = "stats", sd = "stats", median = "stats",
  hist = "graphics", head = "utils", tail = "utils", if_else = "dplyr")
fn_ops <- c("+", "-", "*", "/", "^", "%%", "%/%", "==", "!=", "<", "<=", ">", ">=", "&", "|")
fn_syntax <- c("{", "(", "<-", "=", "<<-", "if", "for", "while", "repeat", "break", "next",
               "return", "function", "[", "[[", "$", "&&", "||", "list", "stop", "stopifnot", "invisible",
               "switch", "cbind", "rbind", "sapply", "vapply", "lapply", "apply", "replicate")

# the names a function's body assigns in its own frame
fn_locals <- function(e) {
  if (!is.call(e) || identical(e[[1]], quote(`function`))) return(character())
  own <- if (is.symbol(e[[1]]) && as.character(e[[1]]) %in% c("<-", "=", "for")) {
    x <- e[[2]]
    while (is.call(x)) x <- x[[2]]
    as.character(x)
  }
  unique(c(own, unlist(lapply(as.list(e)[-1L], function(x) if (!missing(x)) fn_locals(x)))))
}

#' The program of `f`, or the reason there is none
#'
#' `list(prog, globals, draws)`: the interpreter's program, the names it reads from
#' where `f` was defined, and whether it draws random numbers.
#' @noRd
fn_compile <- function(f) {
  env <- environment(f)
  fns <- list()
  globals <- called <- character()
  handed <- character() # (every parameter: called, it may be a function)
  draws <- loops <- FALSE
  no <- function(r) stop(structure(class = c("rx_stop", "error", "condition"), list(message = r, call = NULL)))
  uses <- list() # (what each name meant: [rx_fns_same()])
  look <- function(h) {
    g <- get0(h, envir = env, mode = "function")
    uses[[h]] <<- list(h, env, g)
    g
  }
  is_base <- function(h) {
    std <- if (h %in% names(fn_home)) getExportedValue(fn_home[[h]], h) else get0(h, baseenv())
    identical(look(h), std)
  }
  # a function's program (`scopes`: the names of the frames around it, innermost first)
  define <- function(args, body, scopes) {
    id <- length(fns) + 1L
    fns[id] <<- list(NULL)
    vars <- union(names(args), fn_locals(body))
    if ("..." %in% vars) no("`...`")
    handed <<- c(handed, names(args))
    scopes <- c(list(vars), scopes)
    defaults <- lapply(args, function(a) if (!identical(a, quote(expr = ))) walk(a, scopes))
    fns[[id]] <<- list(length(vars), length(args), unname(defaults), walk(body, scopes))
    id - 1L
  }
  var <- function(nm, scopes, from = 1L) {
    for (d in seq_along(scopes)) {
      if (d >= from && nm %in% scopes[[d]]) return(list(d - 1L, match(nm, scopes[[d]]) - 1L))
    }
    if (from > 1L) no("`<<-` to a name outside the function")
    if (!nm %in% globals) globals <<- c(globals, nm)
    list(length(scopes), match(nm, globals) - 1L)
  }
  each <- function(args, scopes) {
    lapply(unname(args), function(a) if (!identical(a, quote(expr = ))) walk(a, scopes))
  }
  # (`c("a", "b")` to go through, or to look in, is a list of strings here)
  strings <- function(e) {
    if (is.call(e) && identical(e[[1]], quote(c)) && length(e) > 1L && is.null(names(e)) && is_base("c") &&
        all(vapply(as.list(e)[-1L], is.character, NA))) e[[1]] <- quote(list)
    e
  }
  walk <- function(e, scopes) {
    if (is.null(e)) return(list("null"))
    if (is.symbol(e)) return(c("v", var(as.character(e), scopes)))
    if (!is.call(e)) {
      if (length(e) != 1L || !typeof(e) %in% c("logical", "integer", "double", "character") ||
          (is.character(e) && is.na(e))) no("a constant")
      return(list("k", e))
    }
    f <- e[[1]]
    named <- is.call(f) && identical(f[[1]], quote(`::`)) # (`dplyr::if_else()`)
    if (named) {
      nm <- as.character(f[[3]])
      if (!nm %in% names(fn_heads) || !identical(as.character(f[[2]]), c(fn_home, base = "base")[[if (nm %in% names(fn_home)) nm else "base"]])) {
        no(paste0("`", deparse(f), "()`"))
      }
      e[[1]] <- f[[3]]
    }
    args <- as.list(e)[-1L]
    if (!is.symbol(e[[1]])) no("a call of a call")
    h <- as.character(e[[1]])
    nms <- names(args) %||% rep("", length(args))
    known <- h %in% c(fn_syntax, fn_ops, names(fn_heads))
    # (the groups `rowsum()` names its rows by)
    if (h %in% c("as.integer", "as.numeric") && length(args) == 1L && is.call(args[[1]]) &&
        identical(args[[1]][[1]], quote(rownames)) && length(args[[1]]) == 2L &&
        is_base(h) && is_base("rownames")) {
      return(list("b", "rowgroups", list(walk(args[[1]][[2]], scopes))))
    }
    local <- !named && any(vapply(scopes, function(s) h %in% s, NA))
    if (!known) {
      # a function of the model's, or one handed in or defined here
      if (local) {
        f <- c("v", var(h, scopes))
        if (any(nzchar(nms))) no("named arguments to a function argument")
      } else {
        g <- look(h)
        if (typeof(g) != "closure" || !identical(environment(g), env)) no(paste0("`", h, "()`"))
        if (!h %in% names(called)) {
          called[h] <<- length(fns)
          define(formals(g), body(g), list())
        }
        f <- list("fn0", as.integer(called[[h]]))
        m <- as.list(match.call(g, e))[-1L]
        return(list("call", f, lapply(names(formals(g)), function(p) if (p %in% names(m)) walk(m[[p]], scopes))))
      }
      return(list("call", f, each(args, scopes)))
    }
    if (!named && (!is_base(h) || h %in% handed)) {
      no(paste0("`", h, "` is not R's own"))
    }
    switch(h,
      `{` = return(list("{", each(args, scopes))),
      `(` = , invisible = return(if (length(args)) walk(args[[1]], scopes) else list("null")),
      `<-` = , `=` = , `<<-` = {
        from <- if (h == "<<-") 2L else 1L
        x <- args[[1]]
        if (is.symbol(x)) return(c("=", var(as.character(x), scopes, from), list(walk(args[[2]], scopes))))
        if (is.call(x) && identical(x[[1]], quote(dim)) && is.symbol(x[[2]]) && is_base("dim<-")) {
          return(c("dim=", var(as.character(x[[2]]), scopes, from), list(walk(args[[2]], scopes))))
        }
        way <- list()
        while (is.call(x)) {
          how <- if (is.symbol(x[[1]])) as.character(x[[1]])
          at <- as.list(x)[-(1:2)]
          if (!isTRUE(how %in% c("[", "[[", "$")) || !is.null(names(x)) || !length(at) %in% 1:2) no("an assignment")
          # (R reads an inner index twice)
          if (length(way) && how != "$" && !(length(at) == 1L && (is.symbol(at[[1]]) || !is.call(at[[1]])))) {
            no("an assignment")
          }
          way <- c(list(if (how == "$") list("$", as.character(at[[1]])) else list(how, each(at, scopes))), way)
          x <- x[[2]]
        }
        if (!is.symbol(x)) no("an assignment")
        return(c("[=", var(as.character(x), scopes, from), list(way, walk(args[[2]], scopes))))
      },
      `if` = return(c("if", each(args, scopes))),
      `for` = {
        loops <<- TRUE
        over <- args[[2]]
        # (its names are not seen here)
        over <- if (is.call(over) && identical(over[[1]], quote(split)) && length(over) == 3L && is.null(names(over)) && is_base("split")) {
          list("b", "split", each(as.list(over)[-1L], scopes))
        } else {
          walk(strings(over), scopes)
        }
        return(list("for", var(as.character(args[[1]]), scopes)[[2]], over, walk(args[[3]], scopes)))
      },
      `while` = { loops <<- TRUE; return(c("while", each(args, scopes))) },
      `repeat` = { loops <<- TRUE; return(list("while", list("k", TRUE), walk(args[[1]], scopes))) },
      `break` = return(list("jump", TRUE)),
      `next` = return(list("jump", FALSE)),
      `return` = return(list("return", if (length(args)) walk(args[[1]], scopes) else list("null"))),
      `function` = return(list("fn", define(args[[1]], args[[2]], scopes))),
      `stop` = return(list("stop")),
      stopifnot = return(list("{", lapply(unname(args), function(a) {
        walk(bquote(if (!all(.(a))) stop()), scopes)
      }))),
      list = return(list("list", nms, lapply(unname(args), walk, scopes))),
      switch = {
        if (sum(!nzchar(nms[-1L])) > 1L && any(nzchar(nms[-1L]))) no("`switch()`")
        return(list("switch", walk(args[[1]], scopes), nms[-1L], each(args[-1L], scopes)))
      },
      cbind = , rbind = {
        if (any(nms %in% c("deparse.level", "make.row.names", "stringsAsFactors")) || !length(args)) no(paste0("`", h, "()`"))
        own <- vapply(args, function(a) if (is.symbol(a)) as.character(a) else "", "")
        return(list("bind", h == "rbind", unname(ifelse(nzchar(nms), nms, own)), lapply(unname(args), walk, scopes)))
      },
      replicate = {
        if (length(args) != 2L || any(nzchar(nms) & !nms %in% c("n", "expr"))) no("`replicate()`")
        m <- match.call(function(n, expr) NULL, e)
        loops <<- TRUE
        return(list("map", "sapply", walk(call("seq_len", m$n), scopes),
                    walk(call("function", as.pairlist(alist(.x = )), m$expr), scopes)))
      },
      sapply = , vapply = , lapply = , apply = {
        want <- c(if (h == "apply") c("X", "MARGIN", "FUN") else c("X", "FUN"), if (h == "vapply") "FUN.VALUE")
        if (any(nms %in% c("simplify", "USE.NAMES"))) no(paste0("arguments of `", h, "()`"))
        m <- tryCatch(as.list(match.call(as.function(c(stats::setNames(rep(alist(x = ), length(want)), want), alist(... = ), list(NULL))), e))[-1L],
                      error = function(c) no(paste0("arguments of `", h, "()`")))
        if (!all(want %in% names(m))) no(paste0("arguments of `", h, "()`"))
        more <- m[!names(m) %in% want]
        f <- m$FUN
        if (is.call(f) && identical(f[[1]], quote(`function`))) {
          if (length(more) || length(f[[2]]) < 1L) no("a function with more arguments")
        } else {
          # (what else it is given is evaluated once in R)
          if (!is.symbol(f) || any(vapply(more, is.call, NA))) no(paste0("the function of `", h, "()`"))
          f <- call("function", as.pairlist(alist(.x = )), as.call(c(f, quote(.x), more)))
        }
        kind <- h
        if (h == "apply") {
          if (!is.numeric(m$MARGIN) || !m$MARGIN %in% 1:2) no("the margin of `apply()`")
          kind <- if (m$MARGIN == 1) "rows" else "cols"
        }
        loops <<- TRUE
        return(c(list("map", kind, walk(m$X, scopes), walk(f, scopes)), if (h == "vapply") list(walk(m$FUN.VALUE, scopes))))
      },
      `$` = return(list("$", walk(args[[1]], scopes), as.character(args[[2]]))),
      `&&` = , `||` = return(c(h, each(args, scopes))),
      `[` = , `[[` = {
        drop <- TRUE
        if ("drop" %in% nms) {
          drop <- args[[match("drop", nms)]]
          if (!is.logical(drop)) no("`drop`")
          args <- args[nms != "drop"]
        } else if (any(nzchar(nms))) no("a named index")
        if (!length(args) %in% 2:3) no("an index")
        if (h == "[[" && length(args) == 2L) return(list("[[", walk(args[[1]], scopes), each(args[-1L], scopes)))
        return(list("[", walk(args[[1]], scopes), each(args[-1L], scopes), drop))
      })
    if (h %in% fn_ops) {
      if (any(nzchar(nms))) no("named operands")
      if (length(args) == 1L) args <- c(list(0L), args) # (`-x`, `+x`)
      if (length(args) == 2L && h == "-" && identical(args[[1]], 0L)) return(list("neg", walk(args[[2]], scopes)))
      return(c("op", h, each(args, scopes)))
    }
    if (h == "outer") {
      # (an operator by its name: its place in `fn_ops`)
      op <- if (length(args) == 3L) args[[3]] else "*"
      if (!is.character(op) || !op %in% fn_ops) no("`outer()` of a function")
      args[[3]] <- match(op, fn_ops)
      nms <- c(nms, "")[1:3]
    }
    if (h %in% fn_draws) draws <<- TRUE
    if (h %in% c("rowsum", "order", "max.col", "duplicated", "outer", "hist")) loops <<- TRUE
    if (h == "%in%") args[[2]] <- strings(args[[2]])
    want <- fn_heads[[h]]
    if (identical(want, "...")) {
      # (numeric keys sort stably by either method, and these are `order()`'s defaults)
      if (h == "order" && "method" %in% nms) {
        if (!identical(args[[match("method", nms)]], "radix")) no("`order()` method")
        args <- args[nms != "method"]
        nms <- nms[nms != "method"]
      }
      if (h == "order" && "decreasing" %in% nms) {
        down <- args[[match("decreasing", nms)]]
        if (!is.logical(down)) no("`order()` direction")
        args <- args[nms != "decreasing"]
        nms <- nms[nms != "decreasing"]
        if (isTRUE(down)) args <- lapply(args, function(a) call("-", a))
      }
      if (any(nzchar(nms))) no(paste0("named arguments to `", h, "()`"))
      return(list("b", h, each(args, scopes)))
    }
    if (h == "sort.int") {
      # (every method sorts alike, and `NA`s are not taken)
      args <- args[nms != "method"]
      nms <- nms[nms != "method"]
    }
    full <- vector("list", length(want))
    names(full) <- want
    for (k in seq_along(args)) {
      at <- if (nzchar(nms[[k]])) nms[[k]] else if (h == "rep" && k > 2L) no("`rep()`") else want[vapply(full, is.null, NA) & !want %in% nms][1L]
      if (is.na(at) || !at %in% want || is.null(args[[k]])) no(paste0("arguments of `", h, "()`"))
      full[[at]] <- args[[k]]
    }
    list("b", h, lapply(unname(full), function(a) if (!is.null(a)) walk(a, scopes)))
  }
  tryCatch({
    define(formals(f), body(f), list())
    # (without a loop R's own vector functions do the work already, but for the slow ones)
    if (!loops) no("no loop")
    list(prog = rust_call(HelperProgram$new(fns, as.double(length(globals)))), globals = globals, draws = draws, uses = uses)
  }, rx_stop = function(c) rx_no(conditionMessage(c)), tidyABM_rust_error = function(c) rx_no(conditionMessage(c)))
}

#' `f` with its loop run natively, or `NULL`
#'
#' The arguments are evaluated first, in order; [fn_steps()] sees to it that this
#' cannot change what is drawn.
#' @noRd
fn_native <- function(f) {
  if (typeof(f) != "closure" || is.object(f) || isNamespace(environment(f)) || is.primitive(f)) return(NULL)
  # a default is a constant, or its evaluation in another frame could differ
  if (any(vapply(formals(f), is.call, NA))) return(NULL)
  p <- fn_compile(f)
  if (is_rx_no(p)) return(NULL)
  env <- environment(f)
  misses <- hits <- 0L
  run <- p$prog$run
  kind <- NULL # (the seed's code of an `RNGkind()` known to do)
  call <- function(args) {
    if (misses > 2L && misses > hits) return(NULL)
    if (p$draws) {
      seed <- rng_get()
      if (is.null(kind) || !identical(seed[1L], kind)) {
        if (!rust_rng_ok()) return(NULL)
        kind <<- seed[1L]
      }
    }
    out <- rust_call(run(args, if (length(p$globals)) mget(p$globals, envir = env, inherits = TRUE) else list()))
    if (is.null(out)) {
      misses <<- misses + 1L
      if (p$draws) rng_set(seed)
    } else {
      hits <<- hits + 1L
    }
    out
  }
  own <- lapply(names(formals(f)), as.name)
  w <- function() NULL
  formals(w) <- formals(f)
  body(w) <- bquote({
    .out <- .(call)(.(as.call(c(quote(list), own))))
    if (is.null(.out)) .(as.call(c(f, own))) else .out[[1L]]
  })
  environment(w) <- baseenv()
  structure(w, draws = p$draws, uses = p$uses)
}

#' `step` with the model functions its formulas call replaced by [fn_native()] ones
#' @noRd
fn_step <- function(step, cache) {
  if (!inherits(step, c("abm_rules", "abm_global"))) return(step)
  for (i in seq_along(step$rules)) {
    quo <- step$rules[[i]]$quo
    env <- rlang::quo_get_env(quo)
    expr <- rlang::quo_get_expr(quo)
    subs <- list()
    calls <- function(e) if (is.call(e)) c(if (is.symbol(e[[1]])) list(e), unlist(lapply(as.list(e)[-1L], function(x) if (!missing(x)) calls(x)), FALSE))
    for (e in calls(expr)) {
      nm <- as.character(e[[1]])
      f <- get0(nm, envir = env, mode = "function")
      if (nm %in% names(subs) || typeof(f) != "closure" || isNamespace(environment(f))) next
      key <- rlang::obj_address(f)
      # (`f` kept: its address stays its own; compiled again if what it calls is defined anew)
      if (is.null(cache[[key]]) || !rx_fns_same(attr(cache[[key]][[2L]], "uses"))) cache[[key]] <- list(f, fn_native(f))
      w <- cache[[key]][[2L]]
      if (is.null(w)) next
      m <- tryCatch(match.call(f, e), error = function(c) NULL)
      need <- vapply(formals(f), identical, NA, quote(expr = ))
      if (is.null(m) || !all(names(need)[need] %in% names(m))) next
      # an argument that may draw is drawn when the function first reads it
      heads <- rx_calls(as.list(m)[-1L])
      if (attr(w, "draws") && !all(vapply(heads, function(h) {
        g <- get0(h, envir = env, mode = "function")
        is.primitive(g) || identical(environment(g), asNamespace("base")) ||
          (h == "if_else" && identical(environment(g), asNamespace("dplyr")))
      }, NA) & !heads %in% rx_draw_heads)) next
      subs[[nm]] <- w
    }
    if (length(subs)) step$rules[[i]]$quo <- rlang::quo_set_env(quo, list2env(subs, parent = env))
  }
  step
}
