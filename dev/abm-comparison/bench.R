# bench(label, run): `run(seed)` builds one model and steps it. Prints "label,ms":
# the median of 100 seeded runs, after one untimed run.
bench <- function(label, run, n = 100) {
  set.seed(42)
  seeds <- sample.int(10000, n)
  run(1L)
  t <- vapply(seeds, function(s) {
    t0 <- Sys.time(); run(s); as.numeric(Sys.time() - t0, units = "secs")
  }, 0)
  cat(sprintf("%s,%.3f\n", label, sort(t)[n %/% 2 + n %% 2] * 1e3))
}
