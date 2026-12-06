# Publishing tidyABM on R-universe: plan

Written 2026-12-06. Goal: `install.packages("tidyABM", repos = "https://rayhanalirachman.r-universe.dev")`
installs a prebuilt binary on Linux, macOS and Windows, with the vignettes shown as
articles on `https://rayhanalirachman.r-universe.dev/tidyABM`.

## How R-universe works (docs.r-universe.dev, read 2026-12-06)

- A universe is a public GitHub repo named exactly `<user>.r-universe.dev` (lowercase)
  holding `packages.json` at its root: a JSON array of `{"package", "url"}` objects.
  `package` must equal DESCRIPTION's `Package:`; `url` is a public git URL. Leaving
  out `branch` tracks the default branch (`main`), which the docs recommend.
- The R-universe GitHub app (github.com/apps/r-universe/installations/new),
  installed on the same account, creates `github.com/r-universe/<user>` where the
  builds run. Its Actions tab holds the public build logs. The first build takes
  about an hour.
- The registry and the package repo are polled every hour. Every new commit on `main`
  rebuilds. Without commits it rebuilds about every 30 days. There is one version per
  package.
- Builds: the source tarball comes from `R CMD build`, which builds the vignettes. If
  that fails, it retries without vignettes and flags the error. Binaries are built for
  Linux (Ubuntu, x86_64 + arm64), macOS and Windows (R release and devel), plus
  experimental WebAssembly. R-oldrel is not built.
- Rust: the Linux image has rustup stable. macOS and Windows set up Rust when the
  package needs cargo (the build reads `SystemRequirements`). There is no MSRV
  pinning: the builders use current stable.
- Limits: the source tarball must be under 100 MB. Build step timeout 60 min.
- Metadata read from DESCRIPTION: `URL` (should include the universe URL),
  `Description`, `X-schema.org-keywords` (search keywords), and the logo from
  `man/figures/logo.png`. The maintainer is linked to a GitHub profile only if the
  `cre` email is one registered on GitHub.
- Badges: `https://<user>.r-universe.dev/<pkg>/badges/version` and `.../badges/checks`.

## What already fits

- Public repo, default branch `main`, package at the repo root (no `subdir` needed).
- `SystemRequirements: Cargo (Rust's package manager), rustc >= 1.81` and a
  savvy-style `configure` that builds offline from `src/rust/vendor.tar.xz`. It
  already handles Emscripten (wasm32).
- The source tarball is about 1.3 MB. `src/rust/target` is in `.Rbuildignore`.
- `man/figures/logo.png` and `logo.svg` exist.
- The name `tidyABM` is not on CRAN and is not reserved on R-universe.

## Part A: repo changes (Sonnet does these)

Rules for this work:
- Never `load_all` or `devtools::document`.
- No new dependencies.
- Don't touch `src/rust/vendor.tar.xz`.
- No Co-Authored-By lines in commits.
- Commit on `main` in small commits. **Do not push.**

### A1. DESCRIPTION
- Add `https://rayhanalirachman.r-universe.dev/tidyABM` as the second entry of `URL:`.
  The order becomes: website, r-universe, GitHub.
- Add a keywords field. Lowercase, comma separated:
  `X-schema.org-keywords: agent-based-model, simulation, netlogo, tidyverse, complex-systems, rust`
- Change nothing else. Leave the version at 0.0.0.9000.

### A2. README.md
- Add two badges inside the badges block, after the R-CMD-check badge:
  `[![r-universe version](https://rayhanalirachman.r-universe.dev/tidyABM/badges/version)](https://rayhanalirachman.r-universe.dev/tidyABM)`
  and the same with `badges/checks` and alt text `r-universe status`.
- Make R-universe the first install route in `## Installation`, with `pak` from GitHub
  as the second:
  ```r
  # prebuilt binaries, no Rust toolchain needed
  install.packages("tidyABM", repos = c("https://rayhanalirachman.r-universe.dev",
                                         "https://cloud.r-project.org"))
  ```
  Then one sentence: building from GitHub source needs Rust (cargo, rustc >= 1.81).
- Check whether `vignettes/tidyABM.Rmd` or `_pkgdown.yml` repeat the install
  instructions. If they do, update them the same way.

### A3. NEWS.md
- Add one bullet under `# tidyABM (development version)`: tidyABM is available as
  prebuilt binaries from R-universe.

### A4. Check the source build the way R-universe does it
From `tidyABM/`'s parent directory, run `R CMD build tidyABM` with vignettes
(no `--no-build-vignettes`) and time it.
- It must finish with no error. Record the time and the tarball size.
- `tar tzf` the tarball and confirm it holds none of: `src/rust/target`, `*.o`,
  `*.so`, `src/Makevars` (the generated one, not `.in`), `dev/`, `models/`,
  `docs/`, `pkgdown/`.
  - If any are present, fix `.Rbuildignore` with anchored regexes.
  - Note: `src/*.o` and `src/tidyABM.so` exist in the working tree from local builds,
    so check carefully.
- Install from the tarball into a temporary library with network access turned off
  for cargo. Prove the offline vendored build works with
  `CARGO_NET_OFFLINE=true R CMD INSTALL --library=<tmp> tidyABM_*.tar.gz`. Then run
  `library(tidyABM, lib.loc = <tmp>)` and one small model.
- Run `R CMD check --as-cran --no-manual` on the tarball. Report every ERROR,
  WARNING and NOTE. Fix the ones caused by Part A. List the others without fixing.
- Delete the tarballs and check folders afterwards. The repo's `.gitignore` already
  ignores `/*.tar.gz` and `/*.Rcheck/`, but keep the parent folder clean too.

### A5. Vignettes as R-universe articles
- R-universe shows the built vignettes as articles. `grammar.Rmd` and `engines.Rmd`
  set `eval = FALSE` globally, so their pages show code without output. That is fine:
  don't change it.
- Confirm each vignette builds in under ~5 min and needs no network. A4's build
  covers this. Report each vignette's build time if one is slow.

### A6. The R oldrel-1 failure
`R-CMD-check` on ubuntu R oldrel-1 (R 4.5) failed on commit f6feb67 with "R CMD check
found ERRORs". The annotation step printed no error text. R-universe does not build
oldrel, but DESCRIPTION says `Depends: R (>= 4.2)`, so a failure on 4.5 is a real bug.
- Look for R-version-dependent code and tests. Recent commits touched R 4.5/4.6
  differences: see `git log --oneline -15` and commit 5cae09d "Accept R 4.6's sin(-0)
  and diff() on R 4.5".
- If R 4.5 can be installed locally without admin rights (e.g. `rig` is present),
  run the tests there. Otherwise reason from the code and say clearly that the fix is
  unverified.
- Also find out why the "Show the check error as an annotation" step printed nothing
  on that job, and fix it so the next failure shows its error text publicly. The merged
  workflow (commit 4cd607e) now uploads the check folder too.
- If the cause can't be found, stop and report what was ruled out. Don't guess-fix.

### A7. Report
List, per step:
- what changed, as commits with hashes;
- the A4 numbers (build time, tarball size, check result);
- anything left unfixed.

## Part B: account steps (the user does these on GitHub; Claude can't use the account)

1. Create a **public** repo named `rayhanalirachman.r-universe.dev` (exactly, lowercase)
   on github.com/new. Tick "Add a README" so it has a `main` branch.
2. In it, add a file `packages.json` with:
   ```json
   [
     {"package": "tidyABM", "url": "https://github.com/rayhanalirachman/tidyABM"}
   ]
   ```
3. Install the R-universe app: https://github.com/apps/r-universe/installations/new →
   the `rayhanalirachman` account → "All repositories" (recommended by the docs) or
   just the two repos. It asks only for commit-status access.
4. Wait about an hour, then open:
   - https://rayhanalirachman.r-universe.dev (the dashboard);
   - https://github.com/r-universe/rayhanalirachman/actions (the build logs, public).
5. The maintainer email in DESCRIPTION should be one that is registered on the
   GitHub account, so the universe links the package to the profile. Check under
   GitHub → Settings → Emails.

## Part C: after the first build (Claude checks, from the public logs and API)

- `https://rayhanalirachman.r-universe.dev/api/packages/tidyABM` lists binaries for
  each platform. Every job in `github.com/r-universe/rayhanalirachman/actions` is
  green.
- Likely trouble spots:
  - Windows x86_64 Rust setup. The docs don't say how cargo is installed there.
  - The WebAssembly build. It's experimental, and a failure there is acceptable.
  - Vignette build time.
- If a platform fails, fix it in the package repo. The next commit rebuilds
  automatically within the hour.
