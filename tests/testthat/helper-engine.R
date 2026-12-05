# Run the suite under the engine named by the TIDYABM_ENGINE environment variable
# (CI sets it; unset means the default, the R engine).
if (nzchar(Sys.getenv("TIDYABM_ENGINE"))) {
  options(tidyABM.engine = Sys.getenv("TIDYABM_ENGINE"))
}

# The suite checks the Rust engine draw for draw against the R engine, so it uses
# R's generator unless TIDYABM_RNG says otherwise; the fast generator has its own
# tests (test-rust-rng.R) that set it locally.
options(tidyABM.rng = if (nzchar(Sys.getenv("TIDYABM_RNG"))) Sys.getenv("TIDYABM_RNG") else "r")
