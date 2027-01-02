# Writing into other agents' rows ----------------------------------------

new_abm_tell <- function(rules, to, to_quo, when, resolve, order, via = NULL,
                         ask = FALSE) {
  structure(list(rules = rules, to = to, to_quo = to_quo, when = when,
                 resolve = resolve, order = order, via = via, ask = ask),
            class = c("abm_tell", "abm_step"))
}

#' Write a value into another agent's row
#'
#' Every other update step writes to the agent it is evaluated on:
#' [abm_rules()] changes your own columns, [abm_neighbours()] *reads* your
#' neighbours' and writes the summary to you. `abm_tell()` is the one that goes
#' the other way, a sender computes a value and writes it into a *recipient's*
#' row. That is the difference between "how many of my neighbours are shouting"
#' and "I shout at my neighbours", and models built on the second shape,
#' outward persuasion, contagion carrying a dose, an order book where a trade
#' has to mark the counterparty, cannot be written without it.
#'
#' Who receives is set by `to`:
#'
#' * `to = "neighbours"`, every agent the sender is joined to in the model's
#'   [abm_network()]. This is the broadcast: one sender, many recipients.
#' * `to = <expression>`, an expression evaluated in the sender's row that
#'   names the recipient by `.id`. A list column names *several*: one sender, a
#'   set of recipients chosen however the model likes, which is what a broadcast
#'   to an audience that is not the network needs. `to = .partner` writes to the
#'   partner a preceding [abm_match()] gave you; `to = best_bid_holder` writes to
#'   whichever agent a global names. `NA` means the sender says nothing.
#'
#' The right-hand side of each rule is evaluated in the **sender's** row, so it
#' sees the sender's columns, `partner_<col>`, `.role` and the globals, exactly
#' as [abm_rules()] would. The value it produces is then written into the
#' recipient's column of that name. An agent that no one wrote to keeps the
#' value it already had, `abm_tell()` never touches a silent agent's row.
#'
#' Two senders can address the same recipient in one step, and `.resolve` says
#' what happens then. The default, `"last"`, takes an arbitrary one of them,
#' which is right for a persuasion rule where the senders all agree anyway; when
#' they do not and you named no `.resolve`, the run warns that messages were lost.
#' `"add"` is right for payments: four buyers paying 5 leave the shop 20 richer.
#' `"sum"` is right for anything additive, like a dose or an order quantity;
#' `"error"` says the collision is a modelling mistake and should stop the run.
#'
#' Three of those resolutions, `"first"`, `"last"` and `"collect"`, pick out a
#' message rather than combining them all, so they only mean something once the
#' messages have an order. `.order` gives them one: an expression evaluated in
#' the sender's row whose ascending order the messages are considered in. That
#' is what *the first person to reach the counter* needs, and without it the
#' counter has to reconstruct the queue from something the senders wrote down.
#'
#' @param ... One or more `column ~ expression` rules. The expression is
#'   evaluated in the sender's row; the result is written to the recipient's
#'   column of the same name. The column must already exist on the recipient.
#' @param to `"neighbours"`, or an expression naming the recipient's `.id`. If
#'   the expression returns a list column, each element is a vector of `.id`s and
#'   the sender writes to all of them.
#' @param when Optional condition on the sender. Only agents for which it holds
#'   send anything.
#' @param who Optional names of the agent groups that send, as strings:
#'   `who = "firms"` is short for `when = .group == "firms"`. With `when` too,
#'   both must hold.
#' @param .resolve What to do when several senders write to the same recipient
#'   in one step: `"last"` (an arbitrary one wins), `"first"`, `"sum"` (replaces
#'   the column with the sum of incoming messages), `"add"` (adds the sum of
#'   incoming messages to the recipient's existing value), `"mean"`, `"max"`,
#'   `"min"`, `"collect"`, which hands the recipient a list of everything it was
#'   told, so the recipient's own rule decides what to make of them, or `"error"`
#'   to stop.
#' @param .order Optional expression, evaluated in the **sender's** row, whose
#'   ascending order is the order the messages are considered in. Without it a
#'   recipient's messages arrive in whatever order the senders happened to be
#'   stored in, which makes `"first"`, `"last"` and the list `"collect"` hands
#'   over arbitrary. With it they are determinate: `.order = arrival` with
#'   `.resolve = "first"` is *the first person to reach the counter*, and
#'   `"collect"` hands the recipient its messages already in that order. `NA`
#'   sits the sender out of the step.
#' @param via For `to = "neighbours"`, optional `"space"` or `"network"` when a
#'   model has both a spatial lattice and a social network.
#'
#' @return An `abm_tell` step object.
#' @seealso [abm_go()], which lists every step and fixes the order they run
#'   in.
#' @family agent update steps
#' @export
#' @examples
#' # a matched pair pushes its shared opinion onto everyone around it
#' abm_tell(opinion ~ opinion, to = "neighbours", when = opinion == partner_opinion)
#'
#' # a trade marks the counterparty a global named
#' abm_tell(filled ~ TRUE, to = best_bid_holder, when = ask <= best_bid)
#'
#' # contagion that carries a dose, summed over everyone who coughed on you
#' abm_tell(dose ~ dose + load, to = "neighbours", when = infected, .resolve = "sum")
#'
#' # whoever got there first is the one the counter serves
#' abm_tell(serving ~ .id, to = counter, when = queueing,
#'          .resolve = "first", .order = arrived_at)
abm_tell <- function(..., to, when = NULL, who = NULL,
                     .resolve = c("last", "first", "sum", "add", "mean", "max", "min",
                                  "collect", "error"),
                     .order = NULL, via = NULL) {
  check_rule_dots(rlang::enexprs(...), "abm_tell")
  # neither `.resolve` nor `.order` given: nobody said which message should win
  ask <- missing(.resolve) && missing(.order)
  .resolve <- rlang::arg_match(.resolve)
  rules <- collect_rules(rlang::list2(...), "abm_tell")

  to_quo <- rlang::enquo(to)
  if (rlang::quo_is_missing(to_quo)) {
    abm_abort(
      c("{.fn abm_tell} needs a {.arg to}.",
        "i" = 'Either {.code to = "neighbours"} or an expression naming the recipient, e.g. {.code to = .partner}.'),
      class = "tidyABM_missing_arg"
    )
  }
  expr <- rlang::quo_get_expr(to_quo)
  mode <- if (identical(expr, "neighbours")) "neighbours" else "id"
  if (is.character(expr) && !identical(expr, "neighbours")) {
    abm_abort(
      c('The only string {.arg to} accepts is {.val neighbours}.',
        "x" = "Got {.val {expr}}.",
        "i" = "To address one agent, pass the expression unquoted, e.g. {.code to = .partner}."),
      class = "tidyABM_bad_to"
    )
  }
  if (!is.null(via)) {
    if (mode != "neighbours") {
      abm_abort('{.arg via} is only used with {.code to = "neighbours"}.',
                class = "tidyABM_irrelevant_arg")
    }
    if (!rlang::is_string(via)) {
      abm_abort('{.arg via} must be {.val space} or {.val network}.',
                class = "tidyABM_bad_arg")
    }
    via <- rlang::arg_match0(via, c("space", "network"), arg_nm = "via")
  }

  new_abm_tell(rules, mode, if (mode == "id") to_quo else NULL,
               who_when(who, enquo_or_null(rlang::enquo(when))), .resolve,
               enquo_or_null(rlang::enquo(.order)), via = via, ask = ask)
}

#' Collapse several messages to the same recipient into one value
#' @noRd
resolve_messages <- function(value, to, resolve, target, first, grp,
                             call = rlang::caller_env()) {
  # `first` is where each recipient is first mentioned, in that order (`NULL`
  # when nobody gets two messages); `grp()` gives `vctrs::vec_group_loc(to)`,
  # each recipient's messages, worked out on the first ask
  if (resolve == "collect") {
    return(I(unname(lapply(grp()$loc, function(i) unname(value[i])))))
  }
  if (is.null(first)) return(value)
  if (resolve == "error") {
    dup <- to[duplicated(to)][[1]]
    abm_abort(
      c("Several agents wrote to agent {dup} in one {.fn abm_tell} step.",
        "x" = "Column {.field {target}} got {sum(to == dup)} values.",
        "i" = 'Pick a {.arg .resolve}: {.val sum}, {.val mean}, {.val max}, {.val min}, {.val first} or {.val last}.'),
      class = "tidyABM_tell_collision", call = call
    )
  }
  if (resolve == "first") return(unname(value[first]))
  if (resolve == "last") {
    at <- which(!duplicated(to, fromLast = TRUE))
    return(unname(value[at[match(to[first], to[at])]]))
  }
  if (resolve == "sum" && sum_is_rowsum(value)) {
    return(as.vector(rowsum(value, to, reorder = FALSE)))
  }
  idx <- grp()$loc
  out <- switch(
    resolve,
    sum   = vapply(idx, function(i) sum(value[i]), numeric(1)),
    mean  = vapply(idx, function(i) mean(value[i]), numeric(1)),
    max   = vapply(idx, function(i) max(value[i]), numeric(1)),
    min   = vapply(idx, function(i) min(value[i]), numeric(1))
  )
  unname(out)
}

#' Say, once in a run, that a message was overwritten by a different one
#'
#' Senders who agree lose nothing, so they are not worth a warning.
#' @noRd
warn_lost_messages <- function(target, sent, kept) {
  if (target %in% .tell_warned$targets || identical(sent, kept)) return(invisible())
  .tell_warned$targets <- c(.tell_warned$targets, target)
  cli::cli_warn(
    c("Several agents wrote different values to {.field {target}} of the same agent, and {.fn abm_tell} kept only one.",
      "i" = 'Say what should happen: {.code .resolve = "add"} adds them all to what the agent has; {.code .resolve = "last"} keeps one, without this warning.'),
    class = c("tidyABM_lost_message", "tidyABM_warning"), call = NULL)
}
.tell_warned <- new.env(parent = emptyenv()) # emptied by each abm_run()

#' @noRd
run_tell <- function(step, state) {
  quos <- planned(step, "quos", c(list(step$when, step$to_quo, step$order),
                                  lapply(step$rules, `[[`, "quo")))
  combined <- bind_groups(state$groups, planned(step, "reads", read_vars(quos)))
  if (nrow(combined) == 0L) return(state)
  reads <- planned(step, "reads", read_vars(quos))
  # only the match columns the step reads, when it is known what it reads
  mcols <- if (!is.null(reads) && !length(state$relations)) {
    planned(step, "mcols", intersect(c(".group_id", ".role", ".partner"), reads))
  }
  # with no match standing and none of its columns read, there is nothing to add
  aug <- if (is.null(state$match) && !is.null(mcols) && !length(mcols)) combined else
    augment_group(combined, state$match, combined, state$relations,
                  partner = planned(step, "pvars", partner_vars(quos)),
                  match_cols = mcols)
  cvars <- planned(step, "cvars", cell_vars(quos))
  if (length(cvars)) aug <- attach_cell_columns(aug, state, cvars)

  speaks <- eval_condition(step$when, aug, state$globals)
  if (anyNA(speaks)) speaks[is.na(speaks)] <- FALSE
  if (!any(speaks)) return(state)

  # who each sender is addressing: one row per (sender, recipient)
  if (step$to == "neighbours") {
    topo <- resolve_topology_edges(step$via, state, "abm_tell")
    if (is.null(topo)) {
      abm_abort(
        c('{.code abm_tell(to = "neighbours")} needs a network.',
          "i" = "Add one with {.code abm_setup(..., network = abm_network(...))}."),
        class = "tidyABM_no_network"
      )
    }
    nb <- neighbour_table(topo$edges)
    nb <- nb[nb$.id %in% aug$.id[speaks] & nb$.neighbour %in% combined$.id, ,
             drop = FALSE]
    sender_row <- match(nb$.id, aug$.id)
    recipient  <- nb$.neighbour
    recipient_row <- match(recipient, combined$.id)
  } else {
    tgt <- eval_rule(list(quo = step$to_quo), aug, state$globals,
                     grouped = FALSE)
    if (!is.list(tgt) && length(tgt) == 1L) tgt <- rep(tgt, nrow(aug))
    if (is.list(tgt)) {
      # a list column: one sender, a set of recipients. That is the shape a
      # broadcast to a chosen audience needs -- the onlookers who happened to
      # see this interaction -- and it is not the network, so
      # `to = "neighbours"` cannot say it.
      tgt <- lapply(tgt, function(v) as.integer(v[!is.na(v)]))
      tgt[!speaks] <- list(integer())
      sender_row <- rep(seq_along(tgt), lengths(tgt))
      recipient  <- unlist(tgt, use.names = FALSE)
      if (is.null(recipient)) recipient <- integer()
    } else {
      keep <- speaks & !is.na(tgt)
      sender_row <- which(keep)
      recipient  <- as.integer(tgt[keep])
    }
    ids <- combined$.id
    n_ids <- length(ids)
    # ids 1..N: a recipient exists exactly when it is in range
    dense <- n_ids > 0L && is.integer(ids) && is.integer(recipient) &&
      isTRUE(ids[[1]] == 1L) && isTRUE(ids[[n_ids]] == n_ids) &&
      isFALSE(is.unsorted(ids, strictly = TRUE))
    # each recipient's row on the stack, which also says who is not there
    recipient_row <- if (dense) recipient else match(recipient, ids)
    unknown <- if (dense) {
      # one pass for the usual answer, nobody unknown
      if (anyNA(recipient) || (length(recipient) &&
          (min(recipient) < 1L || max(recipient) > n_ids))) {
        recipient[is.na(recipient) | recipient < 1L | recipient > n_ids]
      }
    } else {
      recipient[is.na(recipient_row)]
    }
    if (length(unknown)) {
      abm_abort(
        c("{.fn abm_tell} was told to write to an agent that does not exist.",
          "x" = "No agent has {.code .id} {unknown[[1]]}."),
        class = "tidyABM_bad_recipient"
      )
    }
  }
  if (!length(sender_row)) return(state)

  if (!is.null(step$order)) {
    # messages are considered in the order the model names, so that "first" and
    # "last" mean something and the list "collect" hands over is sorted
    key <- eval_rule(list(quo = step$order), aug, state$globals,
                     grouped = FALSE)
    if (length(key) == 1L) key <- rep(key, nrow(aug))
    key <- key[sender_row]
    keep <- !is.na(key)
    if (!any(keep)) return(state)
    ord <- order(key[keep])
    sender_row <- sender_row[keep][ord]
    recipient  <- recipient[keep][ord]
    recipient_row <- recipient_row[keep][ord]
  }
  # the stack is the groups in order: where each one's rows end on it
  ends <- cumsum(vapply(state$groups, vctrs::vec_size, 0L))
  # the recipients in order of first mention, worked out once for every rule,
  # and each one's row on the stack
  first <- if (anyDuplicated(recipient) || step$resolve == "collect") {
    which(!duplicated(recipient))
  }
  at <- if (is.null(first)) recipient_row else recipient_row[first]
  grouped <- NULL
  grp <- function() {
    if (is.null(grouped)) grouped <<- vctrs::vec_group_loc(recipient)
    grouped
  }

  for (r in step$rules) {
    value <- eval_rule(r, aug, state$globals, grouped = FALSE)
    if (length(value) == 1L) value <- rep(value, nrow(aug))
    res_mode <- if (step$resolve == "add") "sum" else step$resolve
    msg <- resolve_messages(value[sender_row], recipient, res_mode,
                            r$target, first, grp)
    if (isTRUE(step$ask) && !is.null(first)) {
      sent <- unname(value[sender_row])
      warn_lost_messages(r$target, sent, msg[match(recipient, recipient[first])])
    }
    for (j in seq_along(state$groups)) {
      nm <- names(state$groups)[[j]]
      start <- if (j == 1L) 0L else ends[[j - 1L]]
      sel <- at > start & at <= ends[[j]]
      if (!any(sel)) next
      g <- state$groups[[nm]]
      if (!r$target %in% names(g)) {
        abm_abort(
          c("{.fn abm_tell} can only write to a column the recipient already has.",
            "x" = "Group {.field {nm}} has no column {.field {r$target}}.",
            "i" = "Declare it in {.fn abm_agents}, or restrict the recipients."),
          class = "tidyABM_tell_new_column"
        )
      }
      rows_j <- at[sel] - start
      vals_j <- if (step$resolve == "add") g[[r$target]][rows_j] + msg[sel] else msg[sel]
      g <- assign_rule(g, r$target, replace_at(g[[r$target]], rows_j, vals_j), TRUE)
      state$groups[[nm]] <- g
    }
  }
  state
}

#' `x` with `rows` overwritten by `value`, casting to a common type
#' @noRd
replace_at <- function(x, rows, value) {
  both <- vctrs::vec_cast_common(x, value)
  out <- both[[1]]
  out[rows] <- both[[2]]
  out
}

#' @export
print.abm_tell <- function(x, ...) {
  target <- if (x$to == "neighbours") "neighbours" else
    deparse1(rlang::quo_get_expr(x$to_quo))
  cli::cli_text("{.cls abm_tell} to {.emph {target}}")
  bits <- paste0("{.code ", rule_labels(x), "}")
  if (!is.null(x$when)) {
    bits <- c(bits, "when = {.code {deparse1(rlang::quo_get_expr(x$when))}}")
  }
  if (x$resolve != "last") bits <- c(bits, "resolve = {.val {x$resolve}}")
  if (!is.null(x$order)) {
    bits <- c(bits, "order = {.code {deparse1(rlang::quo_get_expr(x$order))}}")
  }
  cli::cli_bullets(stats::setNames(bits, rep("*", length(bits))))
  invisible(x)
}
