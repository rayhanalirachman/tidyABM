library(tidyABM)

# Gualdi, Tarzia, Zamponi & Bouchaud (2015), "Tipping points in macroeconomic
# agent-based models", JEDC 50, 29-61 -- Mark-0 (Sec. III, App. B, f = 1)
mark0_model <- function(seed, nf) {
  abm_setup(
    agents = abm_agents(
      n = nf,
      W = 1,
      p = ~1 + 0.2 * (runif(n) - 0.5),
      Y = ~(1 + 0.2 * (runif(n) - 0.5)) / 2,
      E = ~W * Y * 2 * runif(n),
      a = TRUE,
      D = ~Y,
      P = 0,
      bk = FALSE,
      r1 = 0,
      r2 = 0
    ),
    globals = list(
      NF = nf, mu = 1, c = 0.5, beta = 2, gp = 0.1,
      eta_p = 0.5, eta_m = 0.3, delta = 0.02, Theta = 5, phi = 0.1,
      S = 0, u = 0.5, pbar = 1, uu = 0, CB = 0, deficit = 0, Eplus = 0,
      started = FALSE
    ),
    seed = seed
  )
}

go <- abm_go(
  abm_global(
    S ~ if (started) S else NF - sum(E),
    started ~ TRUE,
    u ~ 1 - sum(Y) / (mu * NF),
    pbar ~ sum(p * Y) / sum(Y),
    uu ~ mu * NF * u / sum(a)
  ),
  abm_rules(
    p ~ if_else(a & Y < D & p < pbar, p * (1 + gp * runif(n())),
        if_else(a & Y > D & p > pbar, p * (1 - gp * runif(n())), p)),
    Y ~ if_else(a & Y < D, Y + pmin(eta_p * (D - Y), uu),
        if_else(a & Y > D, pmax(0, Y - eta_m * (Y - D)), Y))
  ),
  abm_global(
    u ~ 1 - sum(Y) / (mu * NF),
    pbar ~ sum(p * Y) / sum(Y),
    CB ~ c * (max(S, 0) + sum(W * Y))
  ),
  abm_rules(D ~ CB * a * exp(-beta * p / pbar) / (p * sum(a * exp(-beta * p / pbar)))),
  abm_rules(P ~ if_else(a, p * pmin(Y, D) - W * Y, 0)),
  abm_global(S ~ S - sum(P) + delta * sum(P[P > 0 & E + P > 0])),
  abm_rules(E ~ E + P - if_else(P > 0 & E + P > 0, delta * P, 0)),
  # defaults (f = 1: no bailout)
  abm_rules(bk ~ a & E < -Theta * W * Y),
  abm_global(deficit ~ -sum(E[bk])),
  abm_rules(E ~ if_else(bk, 0, E), a ~ a & !bk, Y ~ if_else(bk, 0, Y)),
  # revivals
  abm_rules(r1 ~ runif(n()), r2 ~ runif(n())),
  abm_rules(
    p ~ if_else(!a & r1 < phi, pbar, p),
    Y ~ if_else(!a & r1 < phi, mu * u * r2, Y),
    E ~ if_else(!a & r1 < phi, W * mu * u * r2, E)
  ),
  abm_global(deficit ~ deficit + sum(E[!a & r1 < phi])),
  abm_rules(a ~ a | r1 < phi),
  # households cannot go into debt: remainder taken pro rata from firms' positive cash
  abm_global(Eplus ~ sum(E[a & E > 0])),
  abm_rules(E ~ if (deficit > S) if_else(a & E > 0, E - E / Eplus * (deficit - S), E) else E),
  abm_global(S ~ max(0, S - deficit))
)

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, nf, ticks) abm_run(mark0_model(s, nf), go, ticks = ticks, seed = s, record = "final", progress = FALSE)
bench("Mark0,small,tidyABM", function(s) run(s, 500, 500))
bench("Mark0,large,tidyABM", function(s) run(s, 2000, 1000))
