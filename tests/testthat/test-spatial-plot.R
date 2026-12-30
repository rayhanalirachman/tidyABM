# abm_plot_lattice(): a ggplot of a lattice frame

test_that("abm_plot_lattice() draws the cells of a tick, with the agents on top", {
  skip_if_not_installed("ggplot2")
  w <- h <- 6
  m <- abm_setup(
    agents = list(patches = abm_agents(alive = ~.x > 3),
                  bugs = abm_agents(n = 3, at = ~c(1L, 2L, 36L))),
    network = abm_network(type = "grid", dims = c(w, h), on = "patches"))
  r <- abm_run(m, abm_go(abm_rules(alive ~ !alive)), ticks = 2, seed = 1)

  p <- abm_plot_lattice(r, fill = alive)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), w * h)            # the last tick's cells only
  expect_true(all(p$data$tick == 2L))
  expect_false(any(!is.na(p$data$.cell)))
  expect_length(p$layers, 1L)

  p2 <- abm_plot_lattice(r, fill = alive, tick = c(0, 2), agents = TRUE)
  expect_equal(nrow(p2$data), 2 * w * h)
  expect_length(p2$layers, 2L)                  # raster + points
  expect_equal(nrow(p2$layers[[2]]$data), 6L)   # three bugs, two ticks
  expect_s3_class(p2$facet, "FacetWrap")

  # no fill: a plain grey field, which is what one draws agents over
  expect_length(abm_plot_lattice(r, agents = TRUE)$layers, 2L)
  # a bare data frame with coordinates works too
  expect_s3_class(abm_plot_lattice(data.frame(.x = 1:2, .y = 1L, z = 1:2), fill = z),
                  "ggplot")
})

test_that("abm_plot_lattice() colours, shapes and sizes the agents as asked", {
  skip_if_not_installed("ggplot2")
  m <- abm_setup(
    agents = list(patches = abm_agents(z = 0),
                  bugs = abm_agents(n = 4, energy = ~c(1, 2, 3, 4),
                                    kind = ~c("a", "b", "a", "b"), at = ~1:4)),
    network = abm_network(type = "grid", dims = c(4, 4), on = "patches"))
  r <- abm_run(m, abm_go(abm_rules(z ~ z + 1)), ticks = 1, seed = 1)
  built <- function(p) ggplot2::ggplot_build(p)$data[[2]]

  # the default: one Okabe-Ito colour per group, no second scale needed
  d <- built(abm_plot_lattice(r, agents = TRUE))
  expect_true(all(d$colour == "#0072B2"))
  expect_equal(unique(d$size), 1.2)

  # a discrete colour of the agent's own, with the user's colours by name
  p <- abm_plot_lattice(r, agents = TRUE, colour = kind, size = 3,
                        colours = c(b = "#000000", a = "#FFFFFF"))
  d <- built(p)
  expect_equal(d$colour[order(d$x)], c("#FFFFFF", "#000000", "#FFFFFF", "#000000"))
  expect_equal(unique(d$size), 3)
  # ... and unnamed colours in level order; unnamed levels fall back to the palette
  d <- built(abm_plot_lattice(r, agents = TRUE, colour = kind, colours = c("red", "blue")))
  expect_equal(d$colour[order(d$x)], c("red", "blue", "red", "blue"))
  d <- built(abm_plot_lattice(r, agents = TRUE, colour = kind, colours = c(b = "red")))
  expect_equal(d$colour[order(d$x)], c("#0072B2", "red", "#0072B2", "red"))

  # a numeric colour gets a gradient; a shape mapping gets a shape per level
  d <- built(abm_plot_lattice(r, agents = TRUE, colour = energy, shape = kind))
  expect_length(unique(d$colour), 4L)
  expect_length(unique(d$shape), 2L)
  d <- built(abm_plot_lattice(r, agents = TRUE, colour = energy,
                              colours = c("#000000", "#FFFFFF")))
  expect_equal(d$colour[order(d$x)][c(1, 4)], c("#000000", "#FFFFFF"))

  # several ticks: a strip, one row
  rr <- abm_run(m, abm_go(abm_rules(z ~ z + 1)), ticks = 4, seed = 1)
  p <- abm_plot_lattice(rr, fill = z, tick = 0:4)
  expect_equal(p$facet$params$nrow, 1L)
  expect_null(abm_plot_lattice(rr, fill = z, tick = 0:4)$facet$params$ncol)

  expect_error(abm_plot_lattice(r, agents = TRUE, size = -1), class = "tidyABM_bad_arg")
  expect_error(abm_plot_lattice(r, agents = TRUE, colours = 1:2), class = "tidyABM_bad_arg")
})

test_that("abm_plot_lattice() leaves empty (NA) cells blank without a warning", {
  skip_if_not_installed("ggplot2")
  # a Schelling-style frame: vacant cells carry NA in the fill column
  d <- data.frame(.x = rep(1:4, 4), .y = rep(1:4, each = 4),
                  type = rep(c("A", "B", NA, "A"), 4))
  p <- abm_plot_lattice(d, fill = type)
  withr::local_pdf(NULL) # drawing opens a device; keep Rplots.pdf out of tests/
  # the warning, when there is one, comes from the draw stage, not the build
  draw <- function(p) ggplot2::ggplot_gtable(ggplot2::ggplot_build(p))

  # a scale that declines to colour NA drops those cells: silently
  blank <- p + ggplot2::scale_fill_manual(values = c(A = "red", B = "blue"),
                                          na.translate = FALSE)
  expect_no_warning(draw(blank))
  expect_equal(sum(is.na(ggplot2::ggplot_build(blank)$data[[1]]$fill)), 4L)

  # the default scale still draws them in its na.value
  expect_no_warning(draw(p))
  expect_false(anyNA(ggplot2::ggplot_build(p)$data[[1]]$fill))
})

test_that("abm_plot_lattice() refuses what it cannot draw", {
  skip_if_not_installed("ggplot2")
  m <- abm_setup(agents = abm_agents(n = 3, z = 0))
  r <- abm_run(m, abm_go(abm_rules(z ~ z + 1)), ticks = 1, seed = 1)
  expect_error(abm_plot_lattice(r, fill = z), class = "tidyABM_no_lattice")

  g <- abm_setup(agents = abm_grid(dims = c(3, 3), z = 0))
  rg <- abm_run(g, abm_go(abm_rules(z ~ z + 1)), ticks = 4, seed = 1, record = 2)
  expect_error(abm_plot_lattice(rg, fill = z, tick = 3), class = "tidyABM_bad_arg")
  expect_error(abm_plot_lattice(rg, fill = z, agents = "yes"), class = "tidyABM_bad_arg")
})

test_that("abm_plot_lattice() gives every run and scenario its own panel", {
  skip_if_not_installed("ggplot2")
  m <- abm_setup(agents = abm_grid(dims = c(4, 4), on = ~runif(n) < 0.5), globals = list(p = 0))
  go <- abm_go(abm_rules(on ~ runif(n()) < p))
  cells <- function(p) {
    d <- ggplot2::ggplot_build(p)$data[[1]]
    expect_equal(anyDuplicated(d[c("PANEL", "x", "y")]), 0L)
    nlevels(d$PANEL)
  }
  reps <- abm_run(m, go, ticks = 2, seed = 1, reps = 3)
  expect_equal(cells(abm_plot_lattice(reps, fill = on)), 3L)
  expect_equal(cells(abm_plot_lattice(reps, fill = on, tick = 1:2)), 6L)
  scen <- abm_run(m, go, ticks = 2, seed = 1,
                  scenarios = list(a = NULL, b = abm_shock(p ~ 1, start = 1)))
  expect_equal(cells(abm_plot_lattice(scen, fill = on)), 2L)
  # said in words, without the column's dot
  expect_equal(unlist(label_plain(data.frame(.run = 1:3)), use.names = FALSE), paste("run", 1:3))
  # one's own facets still win
  expect_equal(cells(abm_plot_lattice(reps, fill = on) + ggplot2::facet_wrap(~.rep)), 3L)
})

test_that("a level keeps its colour at a tick where another has died out", {
  skip_if_not_installed("ggplot2", "4.0.0")
  d <- data.frame(tick = rep(1:2, each = 3), .x = 1:3, .y = 1L,
                  s = c("I", "R", "S", "R", "R", "S"))
  fills <- function(t) {
    b <- ggplot2::ggplot_build(abm_plot_lattice(d, fill = s, tick = t))$data[[1]]
    stats::setNames(b$fill, d$s[d$tick == t])
  }
  expect_equal(fills(2)[["R"]], fills(1)[["R"]])
  expect_equal(fills(2)[["S"]], fills(1)[["S"]])
  # the agents too, but unnamed colours of one's own go to the levels drawn
  a <- rbind(cbind(d, .cell = NA, .group = "land"), cbind(d, .cell = 1L, .group = d$s))
  dots <- function(...) {
    ggplot2::ggplot_build(abm_plot_lattice(a, tick = 2, agents = TRUE, ...))$data[[2]]$colour
  }
  expect_equal(dots(), okabe_ito[c(2, 2, 3)])
  expect_equal(dots(colours = c("red", "blue")), c("red", "red", "blue"))
  # a scale of one's own replaces the default ones without a message
  expect_no_message(abm_plot_lattice(d, fill = s) + ggplot2::scale_fill_grey())
})

test_that("the default colours tell levels apart and keep cells in the background", {
  expect_equal(anyDuplicated(level_colours(letters[1:12])), 0L)
  expect_equal(names(level_colours(letters[1:12])), letters[1:12])
  # a level is the same colour alone as with the other
  expect_equal(cell_colours("TRUE"), cell_colours(c("FALSE", "TRUE"))["TRUE"])
  light <- function(x) colSums(grDevices::col2rgb(x))
  expect_true(all(light(cell_colours(NULL, agents = TRUE)) >= light(cell_colours(NULL))))
  # three categories stay stronger under agents than two: paler, they look alike
  expect_true(light(cell_colours(letters[1:3], TRUE))[1] < light(cell_colours(letters[1:2], TRUE))[1])
  expect_length(cell_colours(character(), agents = TRUE), 0L)
})
