# Matching ---------------------------------------------------------------

# Which arguments each pairing mode actually uses. Anything else is an error
# rather than being silently ignored.
match_relevant_args <- list(
  random          = c("size", "role", "eligible"),
  one_of          = c("role", "eligible", "among", "weight"),
  opposite_group  = c("size", "by", "sides", "role", "eligible"),
  nearest         = c("by", "coords", "cost", "size", "eligible", "among"),
  network         = c("from", "eligible")
)

new_abm_match <- function(pair, size, by, role, eligible, from, among, cost,
                          weight, dot_by = NULL, steps = NULL) {
  structure(
    list(pair = pair, size = size, by = by, role = role, eligible = eligible,
         from = from, among = among, cost = cost, weight = weight,
         dot_by = dot_by, steps = steps),
    class = c("abm_match", "abm_step")
  )
}

#' Match agents into pairs or groups
#'
#' `abm_match()` is the step that decides *who interacts with whom* this tick.
#' It does not change any agent column; it only produces a partner (for `size =
#' 2`) or a group (for `size > 2`), which the [abm_rules()] steps that follow
#' it then use.
#'
#' After a match, every rule can see:
#'
#' * `partner_<col>` for each of the partner's columns, when `size = 2`;
#' * `.partner`, the partner's `.id`, `NA` for an agent the match left out,
#'   so `!is.na(.partner)` is "I met someone this tick";
#' * grouped-mutate semantics when `size > 2`, so `sum(contribution)` inside a
#'   rule means "sum across this agent's group" and `n()` is its size;
#' * `.role`, when `role` is supplied (`NA` otherwise);
#' * `.cost`, after `pair = "nearest"` with `size = 2`: the winning `cost =`
#'   value or Euclidean distance (`NA_real_` when unmatched).
#'
#' Who an [abm_rules()] or [abm_sequential()] step that follows is *written for*
#' is decided by the match too: an agent it left out keeps its values, and if
#' the match paired nobody at all, `.scope = "match"` writes nobody. Pass child
#' steps directly in `...` to scope the match to those steps only and restore
#' any outer match on exit.
#'
#' Each `pair` mode uses a fixed set of the other arguments, and passing one
#' that the chosen mode does not use is an error rather than being ignored:
#'
#' | mode               | uses                                                                  |
#' |--------------------|-----------------------------------------------------------------------|
#' | `"random"`         | `size`, `role`, `eligible`                                            |
#' | `"one_of"`         | `role`, `eligible`, `among`, `weight`                                 |
#' | `"opposite_group"` | `sides` (or `by`), `role`, `eligible`                                 |
#' | `"nearest"`        | `coords` (or `by`) *or* `cost`, `size`, `eligible`, `among`           |
#' | `"network"`        | `from`, `eligible`                                                    |
#'
#' `eligible` and `among` ask different questions, and the difference only has
#' teeth in the directional modes. `eligible` says who *takes part*; `among`
#' says who may be *picked*. A consumer choosing the nearest shop wants `among
#' = .group == "shops"`, or it will find that the nearest agent to it is
#' another consumer.
#'
#' Two of the modes are *mutual*: `"random"` and `"opposite_group"` partition
#' the eligible agents into pairs or groups, so being matched is symmetric and
#' every agent appears once. The other three are *directional*: `"one_of"`,
#' `"nearest"` and `"network"` give each agent a partner of its own, and your
#' partner need not have picked you. `"one_of"` is NetLogo's `one-of other
#' turtles`; `"random"` is a fresh shuffle of the whole population into
#' couples. They are different models of who meets whom, and which one you want
#' depends on the source you are porting.
#'
#' @param pair The pairing mode. `"random"` shuffles agents into groups of
#'   `size`; `"one_of"` gives each agent one partner drawn uniformly from the
#'   whole population; `"opposite_group"` pairs each agent with one from the
#'   other group named by `sides` (or `by`); `"nearest"` gives each agent its
#'   closest other agent in the space defined by `coords` (or `by`); `"network"`
#'   draws the partner from the agent's neighbours in the model's [abm_network()].
#' @param ... Optional child steps scoped to this match. When supplied, the
#'   match is active for those steps and any outer standing match is restored
#'   afterwards.
#' @param size Group size. Defaults to 2 (a pair). Only `"random"` and
#'   `"nearest"` support `size > 2`; `"opposite_group"` is undefined above 2.
#' @param by Deprecated alias for `sides` (in `"opposite_group"`) or `coords`
#'   (in `"nearest"`).
#' @param sides For `"opposite_group"`, a single column that takes at most two
#'   values defining the two sides (use `.group` for a multi-group model).
#' @param coords For `"nearest"`, one or more numeric columns compared by
#'   Euclidean distance (defaults to `.x` or `c(.x, .y)` on a continuous space).
#' @param role A named list of two conditions, e.g. `list(giver = money > 0,
#'   receiver = TRUE)`. Within each pair, roles are assigned so that each member
#'   satisfies its own role's condition; if no assignment works the pair is
#'   dropped for this step. Rules then see `.role`.
#' @param eligible A condition. Agents for which it is `FALSE` sit the step
#'   out.
#' @param who Optional names of the agent groups taking part, as strings:
#'   `who = "firms"` is short for `eligible = .group == "firms"`. With `eligible` too,
#'   both must hold.
#' @param cost For `"nearest"`, an expression naming what the chooser is
#'   minimising, used instead of `by`. It is evaluated once per (chooser,
#'   candidate) pair: the candidate's columns are visible under their own names
#'   and the chooser's under `own_<col>`, the same convention [abm_neighbours()]
#'   uses. `.id` and `.group` are included, so a cost can be a lookup into the
#'   chooser's own preference list as easily as a price. `by` is the special case
#'   `cost = (x - own_x)^2`; anything else, a delivered price `price + travel *
#'   abs(x - own_x)`, an energy deficit, a position in a preference list, needs
#'   this. `NA` means the candidate is not acceptable to that chooser, and a
#'   chooser with no acceptable candidate sits the step out.
#' @param among A condition naming the agents that may be *chosen*, for the
#'   directional modes `"one_of"` and `"nearest"`. Defaults to everybody. An
#'   agent is never matched to itself.
#'
#'   It is evaluated over the population, once per candidate, until it mentions
#'   an `own_<col>`. Then it is a question about the *pair* rather than about
#'   the candidate, and it is evaluated over the same (chooser, candidate) view
#'   `cost` minimises over, so every chooser gets a candidate set of its own.
#'   `among = .id %in% own_sellers` is "one of the firms I buy from", which no
#'   population condition can say.
#'
#'   A set-valued column is a list column, so `own_sellers` arrives here as a
#'   list with one element per (chooser, candidate) pair. `%in%` reads it row by
#'   row, which is what the condition plainly means; with an ordinary atomic
#'   column it is base's `%in%` unchanged.
#'
#'   A relation asks the same question more directly. With
#'   `abm_setup(relations = list(sellers = ...))`, `among = .sellers` is "one
#'   of the firms I buy from", `!.sellers` "one I do not", and `sellers_unmet`
#'   is the value on that pair -- see [abm_relation()]. Mentioning any of these
#'   makes the condition pairwise, as `own_<col>` does.
#' @param weight A draw probability for the candidates, for `"one_of"`. The
#'   default is a uniform draw. Evaluated like `among`: over the population
#'   unless it mentions an `own_<col>` or a relation, in which case it is per
#'   (chooser, candidate) -- `weight = sellers_unmet` draws a seller in
#'   proportion to how much it has rationed *this* chooser. Non-positive and `NA` weights make a candidate unpickable, and
#'   a chooser whose candidates all weigh nothing sits the step out. This is
#'   what "noticed in proportion to its size" and preferential attachment as a
#'   *step* need.
#' @param .by A column naming a partition the match is confined to: agents are
#'   only ever matched with agents sharing its value. This is
#'   [abm_rules()]'s `.by` grouping applied to matching, and on a lattice
#'   `.by = .cell` is what makes every co-located interaction -- predation,
#'   mating, combat -- expressible: `abm_match(pair = "opposite_group", sides =
#'   .group, .by = .cell)` gives each wolf one sheep from *its own cell*, and
#'   never pairs one sheep with two wolves. `NA` sits an agent out.
#' @param from For `"network"`, `"neighbour"` (the default) picks a random
#'   neighbour of the agent; `"random_edge"` picks a random edge of the whole
#'   network and then one of its endpoints, which selects agents in proportion to
#'   their degree (used by preferential attachment); `"parent"` is only
#'   meaningful inside [abm_birth()]'s `attach_via` and links a newborn to the
#'   agent it was cloned from, which is what puts offspring next to their kin.
#'
#' @return An `abm_match` step object.
#' @seealso [abm_go()], which lists every step and fixes the order they run
#'   in. [abm_link()], [abm_unlink()] and [abm_draw()] also read the pairing
#'   a match leaves standing.
#' @export
#' @examples
#' abm_match(pair = "random")
#' abm_match(pair = "one_of")
#' abm_match(pair = "random", size = 4)
#' abm_match(pair = "nearest", coords = opinion)
#' abm_match(pair = "nearest", coords = position, among = .group == "shops")
#'
#' # a firm I do not already buy from, noticed in proportion to its size
#' abm_match(pair = "one_of", among = .group == "firms" & !.id %in% own_sellers,
#'           weight = staff)
#' abm_match(pair = "nearest", cost = price + abs(x - own_x),
#'           among = .group == "shops")
#' abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE))
#'
#' # one prey per predator, per cell (scoped to its child steps)
#' abm_match(pair = "opposite_group", sides = .group, .by = .cell,
#'           eligible = .group %in% c("wolves", "sheep"),
#'           abm_rules(energy ~ energy + 20, when = .group == "wolves"))
abm_match <- function(pair = c("random", "one_of", "opposite_group", "nearest",
                                "network"),
                      ..., size = NULL, by = NULL, sides = NULL, coords = NULL,
                      role = NULL, eligible = NULL, from = NULL, among = NULL,
                      cost = NULL, weight = NULL, who = NULL, .by = NULL) {
  pair <- rlang::arg_match(pair)

  by        <- enquo_or_null(rlang::enquo(by))
  sides     <- enquo_or_null(rlang::enquo(sides))
  coords    <- enquo_or_null(rlang::enquo(coords))
  dot_by    <- enquo_or_null(rlang::enquo(.by))
  cost      <- enquo_or_null(rlang::enquo(cost))
  role      <- enquo_or_null(rlang::enquo(role))
  eligible  <- who_when(who, enquo_or_null(rlang::enquo(eligible)))
  among     <- enquo_or_null(rlang::enquo(among))
  weight    <- enquo_or_null(rlang::enquo(weight))

  supplied <- c(
    if (!is.null(size))      "size",
    if (!is.null(by))        "by",
    if (!is.null(sides))     "sides",
    if (!is.null(coords))    "coords",
    if (!is.null(role))      "role",
    if (!is.null(eligible))  "eligible",
    if (!is.null(from))      "from",
    if (!is.null(among))     "among",
    if (!is.null(cost))      "cost",
    if (!is.null(weight))    "weight"
  )
  irrelevant <- setdiff(supplied, match_relevant_args[[pair]])
  if (length(irrelevant)) {
    abm_abort(
      c('{.arg {irrelevant}} {?is/are} not used when {.code pair = "{pair}"}.',
        "i" = 'That mode uses {.arg {match_relevant_args[[pair]]}}.'),
      class = "tidyABM_irrelevant_arg"
    )
  }

  size <- size %||% 2L
  if (!rlang::is_scalar_integerish(size) || is.na(size) || size < 2) {
    abm_abort("{.arg size} must be a single whole number of at least 2.",
              class = "tidyABM_bad_size")
  }
  size <- as.integer(size)

  if (pair == "opposite_group") {
    if (!is.null(by) && !is.null(sides)) {
      abm_abort(
        c("Supply either {.arg sides} or {.arg by}, not both.",
          "i" = "{.arg by} is a deprecated alias for {.arg sides}."),
        class = "tidyABM_conflicting_args"
      )
    }
    by <- sides %||% by
    if (is.null(by)) {
      abm_abort('{.arg sides} is required when {.code pair = "opposite_group"}.',
                class = "tidyABM_missing_arg")
    }
  }
  if (pair == "nearest") {
    if (!is.null(by) && !is.null(coords)) {
      abm_abort(
        c("Supply either {.arg coords} or {.arg by}, not both.",
          "i" = "{.arg by} is a deprecated alias for {.arg coords}."),
        class = "tidyABM_conflicting_args"
      )
    }
    by <- coords %||% by
    if (!is.null(by) && !is.null(cost)) {
      abm_abort(
        c('Supply either {.arg coords} or {.arg cost}, not both.',
          "i" = "{.arg coords} is a coordinate to be close to; {.arg cost} is a number to be minimised."),
        class = "tidyABM_conflicting_args")
    }
  }
  if (pair == "nearest" && size > 2L) {
    abm_abort(
      c('{.code pair = "nearest"} is only defined for pairs.',
        "x" = "Got {.code size = {size}}.",
        "i" = "Nearest-neighbour groups of 3 or more overlap, so they cannot be used as grouping for {.fn abm_rules}."),
      class = "tidyABM_bad_size"
    )
  }
  if (pair == "opposite_group" && size > 2L) {
    abm_abort(
      c('{.code pair = "opposite_group"} is only defined for pairs.',
        "x" = "Got {.code size = {size}}."),
      class = "tidyABM_bad_size"
    )
  }

  from <- from %||% "neighbour"
  from <- rlang::arg_match0(from, c("neighbour", "random_edge", "parent"),
                            arg_nm = "from")

  if (!is.null(role)) {
    role_expr <- rlang::quo_get_expr(role)
    if (!rlang::is_call(role_expr, "list") || length(role_expr) != 3L ||
        !rlang::is_named(as.list(role_expr)[-1])) {
      abm_abort(
        c("{.arg role} must be a named list of exactly two conditions.",
          "i" = "For example {.code list(giver = money > 0, receiver = TRUE)}."),
        class = "tidyABM_bad_role"
      )
    }
  }

  if (!is.null(dot_by) && pair == "network") {
    abm_abort(
      c('{.arg .by} confines a match to a partition, and {.code pair = "network"} is already confined to the edges.',
        "i" = "Drop {.arg .by}."),
      class = "tidyABM_irrelevant_arg"
    )
  }

  dots <- flatten_step_dots(rlang::list2(...))
  steps <- if (length(dots)) {
    validate_steps(dots, "abm_match")
    dots
  } else NULL

  new_abm_match(pair, size, by, role, eligible, from, among, cost, weight,
                dot_by, steps = steps)
}

#' @export
print.abm_match <- function(x, ...) {
  bits <- c(
    if (x$size != 2L) "size = {x$size}",
    if (!is.null(x$by)) "by = {.code {deparse1(rlang::quo_get_expr(x$by))}}",
    if (!is.null(x$dot_by)) ".by = {.code {deparse1(rlang::quo_get_expr(x$dot_by))}}",
    if (!is.null(x$cost)) "cost = {.code {deparse1(rlang::quo_get_expr(x$cost))}}",
    if (!is.null(x$role)) "role = {.val {names(as.list(rlang::quo_get_expr(x$role))[-1])}}",
    if (!is.null(x$eligible)) "eligible = {.code {deparse1(rlang::quo_get_expr(x$eligible))}}",
    if (!is.null(x$among)) "among = {.code {deparse1(rlang::quo_get_expr(x$among))}}",
    if (!is.null(x$weight)) "weight = {.code {deparse1(rlang::quo_get_expr(x$weight))}}",
    if (x$pair == "network" && x$from != "neighbour") "from = {.val {x$from}}"
  )
  cli::cli_text('{.cls abm_match} pair = {.val {x$pair}}')
  if (length(bits)) cli::cli_bullets(stats::setNames(bits, rep("*", length(bits))))
  invisible(x)
}
