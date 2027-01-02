# Checking a go block against its world ----------------------------------
#
# A step meets the world only in `abm_run()`, and a name that fits nothing there
# used to pass silently: the rule was skipped, or a new column was made. This
# compares the steps with the world's column and global names once, before the
# first tick, so neither engine does any work for it during the run.

#' Stop on a step that cannot do what it says in this world
#'
#' What was checked is kept with the go block, so running it again on a world
#' of the same shape costs a comparison.
#' @noRd
check_go <- function(model, go, call = rlang::caller_env()) {
  key <- list(go$steps, lapply(model$groups, names), names(model$globals),
              lapply(model$relations, `[[`, "cols"))
  if (!is.null(go$.cache) && identical(go$.cache$checked, key)) return(invisible())
  found <- go_problems(go$steps, model)
  for (p in found) {
    if (p$error) abm_abort(p$msg, class = p$class, call = call)
  }
  for (p in found) cli::cli_warn(p$msg, class = c(p$class, "tidyABM_warning"), call = call)
  if (!is.null(go$.cache)) go$.cache$checked <- key
  invisible()
}

#' Every problem in `steps`, as a list of `error`, `class` and `msg`
#' @noRd
go_problems <- function(steps, model) {
  cols <- lapply(model$groups, names)
  globals <- model$globals
  relations <- model$relations
  gnames <- names(cols)
  found <- list()
  add <- function(class, msg, error = TRUE) {
    # filled in here, where the names a message uses are; what it then holds
    # of the user's own code may have braces, which cli would read again
    env <- parent.frame()
    msg <- vapply(msg, function(m) cli_escape(cli::format_inline(m, .envir = env)), "")
    found[[length(found) + 1L]] <<- list(error = error, class = class, msg = msg)
  }

  clash <- setdiff(intersect(unlist(cols), names(globals)), c(".id", ".group"))
  if (length(clash)) {
    add("tidyABM_name_clash", c(
      "{.field {clash}} {?is/are} both an agent column and a global.",
      "x" = "A rule would read the column, and the global would have no effect.",
      "i" = "Rename one of them in {.fn abm_setup}."))
  }

  flat <- flatten_go(steps)
  read <- unlist(lapply(unlist(lapply(flat, step_exprs)), all.vars))
  read <- c(read, sub("^(partner|own|cell)_", "", read))
  for (s in flat) {
    for (lit in group_literals(step_exprs(s))) {
      if (lit %in% gnames) next
      near <- near_names(lit, gnames)
      add("tidyABM_unknown_group", c(
        "{.fn {class(s)[[1]]}} names a group {.val {lit}}, which this model does not have.",
        "i" = if (length(near)) "Did you mean {.val {near[[1]]}}?" else "Its groups are {.val {gnames}}."))
    }
    # a new name is allowed: a step may make a column or a global. One that is
    # nearly a name the model has, and that no step reads, is that name misspelt
    if (inherits(s, c("abm_rules", "abm_sequential", "abm_global"))) {
      is_global <- inherits(s, "abm_global")
      pool <- if (is_global) names(globals) else c(unlist(cols), names(globals))
      for (r in s$rules) {
        if (r$target %in% c(pool, read) || nchar(r$target) < 4L ||
            !is.null(resolve_relation_name(r$target, relations))) next
        # one letter off, or the same letters in another order
        near <- Filter(function(x) utils::adist(x, r$target) <= 1 ||
                         identical(sort(strsplit(x, "")[[1]]), sort(strsplit(r$target, "")[[1]])),
                       near_names(r$target, pool))
        if (!length(near)) next
        add("tidyABM_near_name", c(
          "{.fn {class(s)[[1]]}} makes a new {if (is_global) 'global' else 'column'} {.field {r$target}}, which {.fn abm_setup} does not have.",
          "i" = "Did you mean {.field {near[[1]]}}? If not, declare {.field {r$target}} in {.fn abm_setup}."),
          error = FALSE)
      }
    }
    if (inherits(s, c("abm_rules", "abm_neighbours"))) {
      for (r in s$rules) {
        if (!is.null(resolve_relation_name(r$target, relations))) next
        if (r$target %in% names(globals)) {
          add("tidyABM_rule_writes_global", c(
            "{.fn {class(s)[[1]]}} writes agent columns, and {.field {r$target}} is a global.",
            "i" = "Write it with {.code abm_global({r$target} ~ ...)}."))
        } else if (startsWith(r$target, "partner_")) {
          add("tidyABM_bad_target", c(
            "{.fn {class(s)[[1]]}} cannot write to the partner's column {.field {r$target}}.",
            "i" = "Send it with {.code abm_tell(..., to = .partner)}, or write it one agent at a time in {.fn abm_sequential}."))
        }
      }
    }
  }
  # the groups each rule reaches; columns a step creates are there for the
  # steps after it, and on the next tick for the steps before it too
  reached <- list()
  repeat {
    before <- cols
    for (i in seq_along(flat)) {
      s <- flat[[i]]
      if (!inherits(s, c("abm_rules", "abm_sequential", "abm_neighbours"))) next
      everywhere <- length(cols) == 1L || inherits(s, "abm_neighbours") || !is.null(s$by)
      all_cols <- unique(unlist(cols, use.names = FALSE))
      hits <- lapply(s$rules, function(r) {
        gnames[vapply(gnames, function(nm) {
          g <- stats::setNames(vector("list", length(cols[[nm]])), cols[[nm]])
          group_passes(s$when, nm) &&
            (everywhere || (condition_applies(s$when, g, all_cols, globals) &&
                              rule_applies(r, g, all_cols, globals)))
        }, NA)]
      })
      old <- if (length(reached) >= i) reached[[i]]
      reached[[i]] <- if (is.null(old)) hits else Map(union, old, hits)
      for (k in seq_along(hits)) {
        x <- s$rules[[k]]$target
        if (x %in% names(globals) || !is.null(resolve_relation_name(x, relations))) next
        for (nm in hits[[k]]) cols[[nm]] <- union(cols[[nm]], x)
      }
    }
    if (identical(before, cols)) break
  }

  all_cols <- unique(unlist(cols, use.names = FALSE))
  for (i in seq_along(flat)) {
    s <- flat[[i]]
    if (length(reached) >= i && !is.null(reached[[i]])) {
      labs <- rule_labels(s)
      for (k in which(!lengths(reached[[i]]))) {
        used <- intersect(c(s$rules[[k]]$target, s$rules[[k]]$vars,
                            if (!is.null(s$when)) all.vars(rlang::quo_get_expr(s$when))),
                          setdiff(all_cols, c(".id", ".group", names(globals))))
        where <- vapply(used, function(v) {
          paste(gnames[vapply(cols, function(g) v %in% g, NA)], collapse = ", ")
        }, "")
        add("tidyABM_unapplied_rule", c(
          "An {.fn {class(s)[[1]]}} step applied to no agent group.",
          "x" = "Rule {.code {labs[[k]]}} needs columns that no one group{if (!is.null(s$when)) ' it is for'} has.",
          stats::setNames(sprintf("{.field %s} is a column of %s.", used, where),
                          rep("*", length(used))),
          "i" = "A rule reads its own group's columns. Take another agent's value through {.code partner_<col>} after {.fn abm_match}, or from a global."))
      }
      if (inherits(s, c("abm_rules", "abm_neighbours"))) {
        targets <- vapply(s$rules, `[[`, "", "target")
        for (x in unique(targets[duplicated(targets)])) {
          if (!anyDuplicated(unlist(reached[[i]][targets == x]))) next
          add("tidyABM_duplicate_target", c(
            "One {.fn {class(s)[[1]]}} step writes {.field {x}} more than once.",
            "x" = "Its rules run at the same time, so only the last one would count.",
            "i" = "Combine them into one rule, or use a second {.fn {class(s)[[1]]}} step."))
        }
      }
    }
    # `a | b` where the group has only one of the two columns: the group is
    # skipped, which is rarely what was meant. `a & b` is different: a part that
    # reads only columns the group lacks says the step is not about that group.
    if (inherits(s, c("abm_birth", "abm_death")) && !is.null(s$when)) {
      known <- setdiff(all_cols, c(".id", ".group", ".cell", ".x", ".y", names(globals)))
      parts <- lapply(and_parts(rlang::quo_get_expr(s$when)), function(e) intersect(all.vars(e), known))
      vars <- unique(unlist(parts))
      for (nm in gnames) {
        has <- vars %in% cols[[nm]]
        not_its <- vapply(parts, function(v) length(v) > 0L && !any(v %in% cols[[nm]]), NA)
        if (all(has) || any(not_its) || !group_passes(s$when, nm)) next
        add("tidyABM_skipped_group", c(
          "{.fn {class(s)[[1]]}} never applies to group {.val {nm}}.",
          "x" = "Its {.arg when} reads {.field {vars[!has]}}, which {.val {nm}} does not have.",
          "i" = "Use one step per group, and say whom each is about with {.arg who}."), error = FALSE)
      }
    }
  }
  found
}

#' The steps in order, with those inside a match or a repeat in place
#' @noRd
flatten_go <- function(steps) {
  out <- list()
  for (s in steps) out <- c(out, list(s), if (length(s$steps)) flatten_go(s$steps))
  out
}

#' Every expression a step holds, wherever it keeps it
#' @noRd
step_exprs <- function(s) {
  parts <- unclass(s)[setdiff(names(s), c("steps", "plan", "rules", "cost", "inherit"))]
  rules <- c(s$rules, if (is.list(s$cost)) s$cost, if (is.list(s$inherit)) s$inherit)
  quos <- c(Filter(rlang::is_quosure, parts), lapply(rules, `[[`, "quo"))
  lapply(quos, rlang::quo_get_expr)
}

#' The strings compared with `.group` in `exprs`
#' @noRd
group_literals <- function(exprs) {
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) return()
    if (rlang::is_call(e, c("==", "!=", "%in%"), n = 2L)) {
      sides <- as.list(e)[-1]
      is_group <- vapply(sides, identical, NA, quote(.group))
      if (sum(is_group) == 1L) {
        x <- sides[[which(!is_group)]]
        if (rlang::is_call(x, "c")) x <- unlist(Filter(is.character, as.list(x)[-1]))
        if (is.character(x)) out <<- c(out, x)
      }
    }
    for (a in as.list(e)) if (!missing(a)) walk(a)
  }
  for (e in exprs) walk(e)
  unique(out)
}

#' The parts of a condition joined by `&`
#' @noRd
and_parts <- function(e) {
  if (rlang::is_call(e, "(")) return(and_parts(e[[2]]))
  if (rlang::is_call(e, c("&", "&&"), n = 2L)) return(c(and_parts(e[[2]]), and_parts(e[[3]])))
  list(e)
}

#' Can an agent of group `nm` satisfy `when`, going by its tests on `.group`?
#'
#' Only the parts joined by `&` that read nothing but `.group` are worked out.
#' @noRd
group_passes <- function(when, nm) {
  if (is.null(when)) return(TRUE)
  for (e in and_parts(rlang::quo_get_expr(when))) {
    if (!identical(all.vars(e), ".group") ||
        !all(all.names(e, unique = TRUE) %in% c(".group", "==", "!=", "%in%", "c", "|", "!", "("))) next
    if (isFALSE(eval(e, list(.group = nm), baseenv()))) return(FALSE)
  }
  TRUE
}
