#' Plot what a run recorded, tick by tick
#'
#' One panel for each global and measure in the result's `$model`, each on its
#' own scale, and one line for each run. When a sweep or `scenarios` gave the
#' runs different settings, the settings are told apart by colour. The plot is
#' an ordinary ggplot, so labels, scales and themes are added to it as usual.
#'
#' @param x An `abm_result` from [abm_run()].
#' @param y Names of the columns of `$model` to draw, in order. By default,
#'   every number that changes in the course of a run.
#' @param ... Not used.
#'
#' @return A ggplot object. Needs the ggplot2 package.
#' @seealso [abm_plot_lattice()] for the agents on a lattice.
#' @export
#' @examplesIf rlang::is_installed("ggplot2")
#' economy <- abm_setup(agents = abm_agents(n = 100, money = 100),
#'                      globals = list(gift = 1))
#' go <- abm_go(
#'   abm_match(pair = "random", role = list(giver = money > gift, receiver = TRUE)),
#'   abm_rules(money ~ if_else(.role == "giver", money - gift, money + gift)))
#' r <- abm_run(economy, go, ticks = 50, seed = 1, reps = 3,
#'              params = list(gift = c(1, 5)), measures = list(spread = ~sd(money)))
#' plot(r)
plot.abm_result <- function(x, y = NULL, ...) {
  rlang::check_installed("ggplot2", reason = "to plot a run.")
  d <- x$model
  # the columns up to `tick` say which run a row is from
  front <- names(d)[seq_len(match("tick", names(d)))]
  run <- vctrs::vec_group_id(d[setdiff(front, "tick")])
  is_number <- vapply(d, function(v) is.numeric(v) || is.logical(v), NA)
  numbers <- setdiff(names(d)[is_number], front)
  if (is.null(y)) {
    changes <- function(v) {
      ok <- !is.na(v)
      vctrs::vec_unique_count(vctrs::data_frame(run = run[ok], v = v[ok])) >
        length(unique(run[ok]))
    }
    y <- Filter(function(nm) changes(d[[nm]]), numbers)
    if (!length(y)) {
      abm_abort(
        c("Nothing in {.code $model} changes from tick to tick.",
          "i" = "Record something with {.code measures = list(...)} in {.fn abm_run}, or change a global with {.fn abm_global}."),
        class = "tidyABM_nothing_to_plot"
      )
    }
  } else if (!is.character(y) || !length(y) || !all(y %in% numbers)) {
    abm_abort(
      c("{.arg y} must name numeric columns of {.code $model}.",
        "i" = "It has {.field {numbers}}."),
      class = "tidyABM_bad_arg"
    )
  }

  vary <- Filter(function(nm) length(unique(d[[nm]])) > 1L,
                 setdiff(front, c(".run", ".rep", "tick")))
  setting <- do.call(paste, c(lapply(vary, function(nm) {
    if (nm == ".scenario") d[[nm]] else paste(nm, "=", d[[nm]])
  }), sep = ", "))
  long <- do.call(rbind, lapply(y, function(nm) {
    data.frame(tick = d$tick, run = run, name = nm, value = as.numeric(d[[nm]]))
  }))
  long$name <- factor(long$name, y)
  settings <- unique(setting)
  if (length(vary)) long$setting <- factor(rep(setting, length(y)), settings)
  # replicates overlap, so they are drawn lighter
  alpha <- if (length(unique(run)) > max(1L, length(settings))) 0.4 else 1
  p <- ggplot2::ggplot(long, ggplot2::aes(.data$tick, .data$value, group = .data$run))
  p <- if (length(vary)) {
    p + ggplot2::geom_line(ggplot2::aes(colour = .data$setting), alpha = alpha,
                           linewidth = 0.45, lineend = "round", na.rm = TRUE) +
      ggplot2::scale_colour_manual(
        values = level_colours(settings), name = NULL,
        guide = ggplot2::guide_legend(override.aes = list(alpha = 1, linewidth = 1)))
  } else {
    p + ggplot2::geom_line(colour = okabe_ito[[1]], alpha = alpha, linewidth = 0.45,
                           lineend = "round", na.rm = TRUE)
  }
  p +
    ggplot2::facet_wrap("name", scales = "free_y") +
    ggplot2::labs(x = "tick", y = NULL) +
    ggplot2::theme_minimal() +
    theme_quiet() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = quiet[["line"]], linewidth = 0.3),
      axis.text = ggplot2::element_text(colour = quiet[["muted"]]),
      axis.title = ggplot2::element_text(colour = quiet[["muted"]]),
      strip.text = ggplot2::element_text(colour = quiet[["ink"]], size = ggplot2::rel(1)),
      legend.position = "top", legend.justification = "left")
}

#' The look the package's plots share: the viewer's dark ink for what is said
#' first, its grey for the rest, hairlines, and a small legend
#' @noRd
quiet <- c(ink = "#1F2328", muted = "#6B7280", line = "#E3E5E8")

theme_quiet <- function() {
  text <- ggplot2::element_text
  ggplot2::theme(
    plot.title.position = "plot",
    plot.title = text(colour = quiet[["ink"]], margin = ggplot2::margin(b = 4)),
    plot.subtitle = text(colour = quiet[["muted"]], margin = ggplot2::margin(b = 10)),
    strip.text = text(colour = quiet[["muted"]], hjust = 0,
                      margin = ggplot2::margin(4, 0, 5, 0)),
    strip.text.y = text(margin = ggplot2::margin(l = 6)),
    legend.title = text(colour = quiet[["ink"]], size = ggplot2::rel(0.85)),
    legend.text = text(colour = quiet[["muted"]], size = ggplot2::rel(0.8)),
    legend.key.size = ggplot2::unit(11, "pt"),
    legend.box.spacing = ggplot2::unit(14, "pt"),
    panel.spacing = ggplot2::unit(12, "pt"),
    plot.margin = ggplot2::margin(8, 8, 8, 8)
  )
}

#' Facet labels as words: `tick 10` and `run 2`, not `tick: 10` and `.run: 2`
#' @noRd
label_plain <- function(labels) {
  names(labels) <- sub("^[.]", "", names(labels))
  ggplot2::label_both(labels, sep = " ")
}
