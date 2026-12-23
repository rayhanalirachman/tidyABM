test_that("each mode rejects arguments it does not use", {
  withr::local_seed(1001)
  expect_error(abm_match(pair = "random", by = x), class = "tidyABM_irrelevant_arg")
  expect_error(abm_match(pair = "nearest", by = x, role = list(a = TRUE, b = TRUE)),
               class = "tidyABM_irrelevant_arg")
  expect_error(abm_match(pair = "network", size = 3), class = "tidyABM_irrelevant_arg")
  expect_error(abm_match(pair = "opposite_group", by = g, among = x > 0),
               class = "tidyABM_irrelevant_arg")
})

test_that("`sides` / `coords` is required where the mode needs it", {
  withr::local_seed(1002)
  expect_error(abm_match(pair = "opposite_group"), class = "tidyABM_missing_arg")
  # `pair = "nearest"` without `coords` or `cost` defaults to `.x`/`.y` on a
  # continuous space and errors at run time when there is none
  m <- abm_setup(agents = abm_agents(n = 4, x = 1:4))
  expect_error(
    abm_run(m, abm_go(abm_match(pair = "nearest"), abm_rules(x ~ 1)), ticks = 1),
    class = "tidyABM_missing_arg"
  )
})

test_that("size > 2 is refused by the modes that cannot support it", {
  withr::local_seed(1003)
  expect_error(abm_match(pair = "opposite_group", by = g, size = 3),
               class = "tidyABM_bad_size")
  expect_error(abm_match(pair = "nearest", by = x, size = 3),
               class = "tidyABM_bad_size")
  expect_s3_class(abm_match(pair = "random", size = 4), "abm_match")
})

test_that("a match decides who meets whom and writes no agent column", {
  withr::local_seed(1004)
  m <- abm_setup(agents = list(
    a = abm_agents(n = 6, x = 1),
    b = abm_agents(n = 6, y = 2)))
  r <- abm_run(m, abm_go(abm_match(pair = "opposite_group", by = .group),
                         abm_rules(x ~ x + partner_y)),
               ticks = 1, seed = 4)
  expect_setequal(setdiff(names(r$agents), c("tick", ".id", ".group")), c("x", "y"))
})

test_that("role must be a named list of two conditions", {
  withr::local_seed(1005)
  expect_error(abm_match(pair = "random", role = list(a = TRUE)),
               class = "tidyABM_bad_role")
  expect_error(abm_match(pair = "random", role = c(a = 1, b = 2)),
               class = "tidyABM_bad_role")
})

test_that("random pairing partitions the population", {
  withr::local_seed(1006)
  m <- abm_setup(agents = abm_agents(n = 10, x = 1))
  res <- run_match(abm_match(pair = "random"), m$groups$agents, NULL, list())
  mm <- res
  expect_equal(sort(mm$.id), 1:10)
  # partnership is symmetric
  expect_equal(mm$.partner[match(mm$.partner, mm$.id)], mm$.id)
})

test_that("roles are only assigned where both conditions can hold", {
  withr::local_seed(1007)
  m <- abm_setup(agents = abm_agents(n = 10, money = ~c(rep(0, 9), 5)))
  spec <- abm_match(pair = "random",
                    role = list(giver = money > 0, receiver = TRUE))
  res <- run_match(spec, m$groups$agents, NULL, list())
  # only one agent can give, so exactly one pair survives
  expect_equal(nrow(res), 2)
  expect_setequal(res$.role, c("giver", "receiver"))
})

test_that("eligible filters agents out of the step", {
  withr::local_seed(1008)
  m <- abm_setup(agents = abm_agents(n = 10, ok = ~rep(c(TRUE, FALSE), each = 5)))
  res <- run_match(abm_match(pair = "random", eligible = ok),
                   m$groups$agents, NULL, list())
  expect_true(all(res$.id %in% 1:5))
  # an odd eligible pool leaves one agent over
  expect_equal(nrow(res), 4)
})

test_that("network matching only draws partners from a agent's own edges", {
  withr::local_seed(1009)
  edges <- data.frame(from = c(1, 3), to = c(2, 4))
  m <- abm_setup(agents = abm_agents(n = 4, x = 1),
                 network = abm_network(type = "manual", edges = edges))
  res <- run_match(abm_match(pair = "network"), m$groups$agents, m$edges, list())
  pairs <- paste(pmin(res$.id, res$.partner),
                 pmax(res$.id, res$.partner))
  expect_true(all(pairs %in% c("1 2", "3 4")))
})

test_that("a k-regular network gives every agent exactly k neighbours", {
  withr::local_seed(1010)
  m <- abm_setup(agents = abm_agents(n = 20, x = 1),
                 network = abm_network(type = "random", degree = 3))
  deg <- table(c(m$edges$from, m$edges$to))
  expect_true(all(deg == 3))
  expect_length(deg, 20)
})

test_that("impossible k-regular graphs are refused up front", {
  withr::local_seed(1011)
  expect_error(
    abm_setup(agents = abm_agents(n = 5, x = 1),
              network = abm_network(type = "random", degree = 3)),
    class = "tidyABM_bad_degree"
  )
  expect_error(
    abm_setup(agents = abm_agents(n = 3, x = 1),
              network = abm_network(type = "random", degree = 5)),
    class = "tidyABM_bad_degree"
  )
})

test_that("network specs reject arguments the type does not use", {
  withr::local_seed(1012)
  expect_error(abm_network("random", degree = 2, edges = data.frame(from = 1, to = 2)),
               class = "tidyABM_irrelevant_arg")
  expect_error(abm_network("manual", degree = 2), class = "tidyABM_irrelevant_arg")
  expect_error(abm_network("manual"), class = "tidyABM_missing_arg")
})

test_that("opposite_group leaves an agent with an NA split value out", {
  # `sub$.id[sub[[by]] == v]` used to carry a phantom `NA` agent into one
  # side of the split, which a real agent could then be paired with
  m <- abm_setup(agents = abm_agents(n = 4, sex = c("f", "m", NA, NA), x = 0L))
  go <- abm_go(abm_match(pair = "opposite_group", by = sex),
               abm_rules(x ~ coalesce(.partner, -1L)))
  for (s in 1:6) {
    r <- abm_run(m, go, ticks = 1, seed = s)
    expect_equal(r$agents$x[r$agents$tick == 1], c(2L, 1L, 0L, 0L))
  }
})

test_that("the pair table of a random match, laid out on first use, agrees with the partners", {
  m <- abm_setup(agents = abm_agents(n = 101, w = ~rep(0:3, length.out = n), x = ~seq_len(n) * 10,
                                     p = 0L, px = 0, g = 0L, r = "", met = 0L), seed = 4)
  go <- abm_go(
    abm_match(pair = "random", role = list(giver = w > 0, taker = w < 3)),
    # these read only each agent's partner row ...
    abm_rules(px ~ partner_x, r ~ .role),
    # ... these the table itself
    abm_rules(p ~ .partner, g ~ .group_id),
    abm_tell(met ~ 1L, to = .partner))
  a <- abm_run(m, go, ticks = 1, seed = 4, record = "final", progress = FALSE)$agents
  a <- a[a$g > 0, ]
  expect_gt(nrow(a), 80)
  expect_equal(a$px, a$p * 10)
  expect_equal(a$p[match(a$p, a$.id)], a$.id)
  expect_equal(a$g[match(a$p, a$.id)], a$g)
  expect_true(all(ifelse(a$r == "giver", a$w > 0, a$w < 3)))
  expect_setequal(a$r, c("giver", "taker"))
  expect_true(all(a$met == 1L))
})
