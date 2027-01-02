two <- function(...) {
  abm_setup(agents = list(firms = abm_agents(n = 1, cash = 100),
                          workers = abm_agents(n = 4, money = 0, boss = 1)), ...)
}
go1 <- function(world, ...) {
  r <- abm_run(world, abm_go(...), ticks = 1, seed = 1)
  r$agents[r$agents$tick == 1, ]
}

test_that("a step that cannot do what it says stops the run", {
  w <- two(globals = list(price = 2))
  # `cash` is the firm's: with `when` this used to pay nobody, silently
  expect_error(go1(w, abm_rules(money ~ cash[boss], when = .group == "workers")),
               class = "tidyABM_unapplied_rule")
  expect_error(go1(w, abm_rules(money ~ money + 1, who = "firms")),
               class = "tidyABM_unapplied_rule")
  expect_error(go1(w, abm_rules(money ~ 1, when = .group == "wrokers")),
               class = "tidyABM_unknown_group")
  expect_error(go1(w, abm_match(pair = "random", abm_rules(money ~ 1, who = "wrokers"))),
               class = "tidyABM_unknown_group")
  expect_error(go1(w, abm_rules(price ~ price * 2)), class = "tidyABM_rule_writes_global")
  expect_error(go1(w, abm_rules(money ~ 1, money ~ 2)), class = "tidyABM_duplicate_target")
  expect_error(go1(w, abm_match(pair = "random"), abm_rules(partner_money ~ 1)),
               class = "tidyABM_bad_target")
  expect_error(go1(two(globals = list(cash = 5)), abm_rules(money ~ 1)),
               class = "tidyABM_name_clash")
  # a world from a function is checked too
  expect_error(abm_run(function() w, abm_go(abm_rules(price ~ 1)), ticks = 1),
               class = "tidyABM_rule_writes_global")
})

test_that("what is legitimate still runs", {
  w <- two()
  # one target written by a rule per group, a column made by a later step, and
  # a second world for the same go block
  go <- abm_go(abm_rules(pay ~ cash, pay ~ money), abm_rules(twice ~ pay * 2),
               abm_sequential(money ~ money + 1, money ~ money + 1))
  expect_no_error(abm_run(w, go, ticks = 2, seed = 1))
  expect_error(abm_run(two(globals = list(pay = 1)), go, ticks = 1),
               class = "tidyABM_rule_writes_global")
})

test_that("`who` is short for a condition on `.group`", {
  w <- two()
  a <- go1(w, abm_rules(money ~ money + runif(n()), who = "workers"),
           abm_tell(cash ~ money, to = boss, who = "workers", .resolve = "add"))
  b <- go1(w, abm_rules(money ~ money + runif(n()), when = .group == "workers"),
           abm_tell(cash ~ money, to = boss, when = .group == "workers", .resolve = "add"))
  expect_equal(a, b)
  expect_gt(a$cash[[1]], 100)
  x <- go1(abm_setup(agents = list(a = abm_agents(n = 2, x = 1:2), b = abm_agents(n = 2, x = 1:2),
                                   c = abm_agents(n = 2, x = 1:2))),
           abm_rules(x ~ 0L, who = c("a", "b"), when = x == 1L | x == 5L))
  expect_equal(x$x, c(0L, 2L, 0L, 2L, 1L, 2L))
  expect_equal(nrow(go1(w, abm_death(when = .id > 0, who = "workers"))), 1L)
  expect_equal(sum(go1(w, abm_birth(n = 2, who = "workers"))$.group == "workers"), 6L)
  expect_error(abm_rules(money ~ 1, who = 1), class = "tidyABM_bad_arg")
})

test_that("a new name that is nearly an old one warns", {
  w <- two(globals = list(price = 2))
  expect_warning(go1(w, abm_global(prcie ~ price * 2)), "Did you mean price",
                 class = "tidyABM_near_name")
  expect_warning(go1(w, abm_rules(mony ~ money + 1)), "Did you mean money",
                 class = "tidyABM_near_name")
  # one that a later step reads is meant
  expect_no_warning(go1(w, abm_rules(mone ~ money + 1), abm_rules(money ~ mone)))
  expect_no_warning(go1(w, abm_global(total ~ sum(money, na.rm = TRUE)), abm_rules(wealth ~ 1)))
})

test_that("a death that skips a group with some of its columns warns", {
  w <- abm_setup(agents = list(sheep = abm_agents(n = 3, energy = 0, eaten = FALSE),
                               wolves = abm_agents(n = 3, energy = 0),
                               patches = abm_agents(n = 2, grass = 1)))
  expect_warning(r <- go1(w, abm_death(when = eaten | energy <= 0)),
                 "wolves", class = "tidyABM_skipped_group")
  expect_equal(nrow(r), 5L)
  expect_no_warning(go1(w, abm_death(when = energy <= 0)))
  expect_no_warning(go1(w, abm_death(when = eaten & energy <= 0)))
  expect_no_warning(go1(w, abm_death(when = eaten | energy <= 0, who = "sheep")))
})

test_that("losing different messages warns once in a run", {
  w <- two()
  pay <- function(...) abm_go(abm_tell(cash ~ .id, to = boss, who = "workers", ...))
  n <- 0L
  withCallingHandlers(abm_run(w, pay(), ticks = 3, seed = 1),
                      tidyABM_lost_message = function(c) {
                        n <<- n + 1L
                        invokeRestart("muffleWarning")
                      })
  expect_equal(n, 1L)
  expect_no_warning(abm_run(w, pay(.resolve = "last"), ticks = 1))
  expect_no_warning(abm_run(w, pay(.order = .id), ticks = 1))
  # senders who agree lose nothing
  expect_no_warning(go1(w, abm_tell(cash ~ 7, to = boss, who = "workers")))
})
