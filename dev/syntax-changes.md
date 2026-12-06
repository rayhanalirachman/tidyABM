# Planned syntax changes

Running list of agreed syntax changes to implement later.

## 1. Spatial (Level 1): `cell_<col>` read access + optional `abm_move(along =)`

- **Read current patch via `cell_<col>`:** Any mobile agent group with `.cell` can read the columns of the patch it is standing on as `cell_<col>` (read-only) in `abm_rules()` and `abm_tell()` (and other step expressions), mirroring how `partner_<col>` works after `abm_match()`.
  - Replaces the `abm_neighbours(here_x ~ any(x), within = .group == "patches" & .id == own_.cell)` boilerplate for 1-to-1 current-cell lookups.
  - Keeps `abm_neighbours()` strictly for actual neighbourhood aggregates.
  - Guard against user column names starting with `cell_` (same collision rule as `partner_` / `own_`).
  - Update `rule_applies()` and `condition_applies()` to require `".cell" %in% names(g)` when `cell_<col>` is referenced so patch groups are skipped automatically; in multi-mover models (e.g. sheep + wolves), keep `.group == "sheep"` explicit in `when =`.
- **Keep writes explicit via `abm_tell(..., to = .cell)`:** Do *not* allow `cell_<col> ~ expr` on the LHS of `abm_rules()` for now (Level 2 deferred), so multi-agent collisions on the same cell remain explicitly resolved via `abm_tell(.resolve = ...)`.
- **Optional `along =` default in `abm_move()`:** Keep `along` and `who` supported and documented for explicitness, but allow `along` to default to the model's wired lattice group when a single lattice is present.

### Example (grazing sheep)

```r
# Before
graze_go <- abm_go(
  abm_move(along = "patches", to = "random_neighbour", who = "sheep"),
  abm_neighbours(grass_here ~ any(grass),
                 within = .group == "patches" & .id == own_.cell),
  abm_rules(energy ~ if_else(grass_here, energy + 1, energy - 1)),
  abm_tell(grass ~ FALSE, to = .cell, when = .group == "sheep" & grass_here)
)

# After (Level 1)
graze_go <- abm_go(
  abm_move(along = "patches", to = "random_neighbour", who = "sheep"), # `along`/`who` optional when unambiguous
  abm_rules(energy ~ if_else(cell_grass, energy + 1, energy - 1), when = .group == "sheep"),
  abm_tell(grass ~ FALSE, to = .cell, when = .group == "sheep" & cell_grass)
)
```

## 2. `when =` filter on `abm_rules()` (and `abm_sequential()`)

- **Row-level condition (`when =`):** Add an optional unquoted logical condition `when =` to `abm_rules()` (and `abm_sequential()` for symmetry), matching `abm_birth(when =)`, `abm_death(when =)`, `abm_tell(when =)`, and `abm_link(when =)`.
  - Only agents where `when` evaluates to `TRUE` are updated; all other agents keep their current values.
  - Narrow rows **before** rule evaluation in both R and Rust so `n()` and `runif(n())` count and draw only for matching rows (preserving bit-identical RNG streams across engines).
  - When a standing `abm_match()` is also active, the two intersect (only matched agents where `when` is `TRUE` are updated).
  - Eliminates repeated `if_else(cond, new_val, col)` boilerplate and lets special cases/shocks live in their own clean `abm_rules()` step.
  - Note: update `check_rule_dots()` so `when =` is accepted as a real argument instead of rejected as a typo.

### Example (1-lane traffic shock + Wolf–Sheep grazing)

```r
# Brake-tap shock separated from normal driving rule
abm_rules(
  braking ~ TRUE,
  speed   ~ pmax(0.05, speed - decel * 2.5),
  when    = .id == 1L & between(.tick, tap_tick, tap_tick + 3L)
)

# Wolf-Sheep grazing without `if_else(..., energy)`
abm_rules(
  energy ~ energy + sheep_gain,
  when   = .group == "sheep" & cell_grass
)
```

## 3. Built-in `.tick` counter

- **Read-only `.tick` in every step:** Expose the current tick integer (`1L..ticks`) as `.tick` in `abm_rules()`, `abm_sequential()`, `abm_tell()`, `abm_global()`, `abm_birth()`, `abm_death()`, `abm_match()`, etc. (read-only, same reserved-name guard as `.id`).
  - Removes the need to maintain a manual `step = 0L` global + `abm_global(step ~ step + 1L)` for scheduled shocks, periodic cycles (`.tick %% 30 == 0`), or timestamps (`infected_at ~ .tick`).
  - Inside `abm_repeat()`, `.tick` stays fixed to the enclosing tick number.

## 4. Topologies: separate `space =` (geometry) from `network =` (connections)

- **Separate `space =` and `network =` in `abm_setup()`:**
  - `space = abm_space(type = "grid" | "continuous", dims = ..., torus = TRUE, ...)` owns all spatial geometry (1-D when `length(dims) == 1`, 2-D when `length(dims) == 2`; drops separate `type = "line"`).
  - `network = abm_network(type = "regular" | "poisson" | "scale_free" | "ring" | "complete" | "manual" | "empty", ..., on = ...)` owns only undirected graph connections.
  - Keep `abm_network(type = "grid")` as a deprecated alias during transition, and keep `abm_grid()` intact as 1-line sugar for patch-only CAs.
  - Allows combining **both** geography (`space =`) and social ties (`network =`) in the same model; when both exist, `abm_neighbours()` disambiguates via plain **`via = "space"` / `"network"`** (matching `abm_link(via =)` and `abm_pairs(via =)`, defaulting automatically when only one is present; also specify behaviour for `abm_tell(to = "neighbours")` and `abm_draw()`).
- **Discrete grid (`abm_space(type = "grid", ...)`):**
  - Supports `diagonals = TRUE`, `torus = TRUE`, and optional `on = "<group>"`.
  - When `on =` is omitted: implicitly wire a single group **only** if that group omits `n` (patch-only CA like `01-life`); when all groups specify `n` (e.g. Rebellion), cells exist only as patchless coordinate/occupancy slots — no dummy `patches = abm_agents(z = 0)` group required.
  - Leaves room for `shape = "hex"` later without changing `.cell` or `abm_move()`.
- **Continuous space (`abm_space(type = "continuous", ...)`):**
  - Gives agents float `.x` (and `.y` in 2-D) in `[0, dims)`; `torus` accepts scalar or per-axis logical (e.g. `torus = c(TRUE, FALSE)`).
  - Keep continuous motion inside `abm_move(to =)` rather than adding 4 top-level args: recognize `to = offset(dx, dy)` (1-D `offset(dx)`) and `to = forward(by, heading)`, mirroring `to = uphill(expr)`, with automatic boundary wrapping/clamping.
- **Torus-aware `.dist` on both `"grid"` and `"continuous"` spaces:**
  - Expose torus-aware Euclidean distance as `.dist` across `within =`, `among =`, `cost =`, `weight =`, and `uphill()`/`downhill()`, with AST-recognized cell bucketing for `.dist <= r` (fixes non-wrapping torus checks and $O(N^2)$ scans in Rebellion, and enables nearest-cell tie-breaking in Sugarscape).
- **Cleaner `at =` placement & network naming:**
  - Support `at = "unique"` on grids (random distinct cells, replacing `at = ~sample(prod(dims), n)`).
  - Support `at = list(x = ~..., y = ~...)` for 2-D continuous placement (1-D stays `at = ~...`).
  - Document `abm_network(type = "regular")` for k-regular graphs (keeping `"random"` as an alias), and support `on = "<group>"` on `abm_network()` for multi-group models.
- **Explicitly out of scope (YAGNI for now):** GIS / OpenStreetMap, Voronoi meshes, 3-D spaces, and NetLogo's continuous-on-patches hybrid.

## 5. `.cost` from `abm_match(pair = "nearest")`

- After `abm_match(pair = "nearest", ...)` (`size = 2`), expose the winning `cost =` value (or Euclidean distance when using `coords =`) as a read-only `.cost` column, mirroring `.partner` and `.role`.
- Returns `NA_real_` when an agent is unmatched or when no `"nearest"` match stands (consistent with `.partner` and `.role`).
- Avoids recomputing the cost/gap expression across multiple rules in `abm_rules()` (e.g., `sim_traffic.R`, Hotelling delivered price) without adding a temporary column to the output tibble.

## 6. `abm_match()` cleanups: `sides =` / `coords =` and empty-match narrowing

- **Split `abm_match(by =)` so it stops colliding with `.by =`:**
  - `abm_match(pair = "opposite_group", sides = .group, .by = .cell)` (replaces `by = .group`).
  - `abm_match(pair = "nearest", coords = c(x, y))` (replaces `by = c(x, y)`; defaults to `.x` / `c(.x, .y)` when `space` is continuous).
  - Keep `by =` as a deprecated alias (error clearly if both `by` and `sides`/`coords` are supplied).
- **Empty-match narrowing in `abm_rules()`:**
  - When a standing `abm_match()` pairs 0 agents and `.scope` is `"match"` (default), `abm_rules()` writes nobody (matching partial matches and `abm_sequential()`), instead of falling back to writing the whole population with `NA` partner columns.
  - No `abm_match()` before `abm_rules()`, or explicit `.scope = "population"`, continues to apply to the whole population.

## 7. `abm_pairs(.when)` → `when`

- Rename `abm_pairs(..., .when =)` to plain `when =` (keeping `.when` as a deprecated alias), so every step's row filter uses plain `when =` and dotted arguments remain strictly evaluation qualifiers (`.by`, `.scope`, `.order`, `.resolve`, `.where`, `.each`, `.default`).

## 8. `abm_birth(attach = ...)` shorthand

- Add `abm_birth(..., attach = c("none", "parent", "random_edge", "neighbour"))` as a plain string shorthand for attaching newborns in network models, instead of nesting `attach_via = abm_match(pair = "network", from = "parent")`.
- Keep `attach_via =` for custom `eligible =` filters when needed; allow `links =` to work with `attach =`, and error if both `attach` and `attach_via` are supplied.

## 9. Per-agent `abm_move(range = <col/expr>)`

- Allow `abm_move(..., range = ...)` to take an unquoted agent column/expression (e.g., `range = vision`) in addition to a scalar integer, so agents with heterogeneous vision don't have to hand-write torus wrap-around math inside `uphill()` / `downhill()` (e.g., Sugarscape becomes `abm_move(who = "people", to = uphill(sugar), range = vision, axes_only = TRUE, avoid_occupied = TRUE)`).

## 10. Additive `abm_tell(..., .resolve = "add")`

- Add `.resolve = "add"` to `abm_tell()`: sums all incoming messages per recipient and **adds** them to the recipient's existing value (`recipient$col + sum(incoming)`), leaving recipients with no incoming messages untouched.
- Eliminates dummy "mailbox" columns and per-tick reset steps (e.g., `deposit` and `eaten` in Ants, or cash/inventory transfers in markets).
- Document clearly alongside `.resolve = "sum"`: `"sum"` *replaces* the recipient's value with the sum of incoming messages; `"add"` *increments* the recipient's current value (`+=`).

---

## Tier 1 additions (Must-Do)

## 11. `when = NULL` on `abm_move()`

- Add an optional unquoted row-level condition `when =` to `abm_move()`, bringing it in line with `abm_rules()`, `abm_sequential()`, `abm_tell()`, `abm_birth()`, `abm_death()`, and `abm_link()`.
- Fixes models where a subset of a mobile group must stay put (e.g., jailed citizens `jail > 0` in `13-rebellion`, happy residents in mobile Schelling, quarantined agents).

## 12. Optional scoped match blocks: `abm_match(..., <steps>)`

- Allow `abm_match()` to optionally accept child `abm_step` objects in `...` (like `abm_repeat()`), automatically restoring/clearing `state$match` on exit:
  ```r
  abm_match(
    pair = "opposite_group", sides = .group, .by = .cell,
    abm_rules(energy ~ energy + wolf_gain, when = .group == "wolves"),
    abm_death(when = .group == "sheep")
  )
  ```
- Keeps step-less `abm_match()` 100% backward-compatible for flat scripts, while making match scope visually explicit and eliminating repeated `.scope = "population"` boilerplate (and silent standing-match footguns).

## 13. `group = NULL` on `abm_birth(n =)` + patch-group guard on `abm_birth()` / `abm_death()`

- Add `group = NULL` to `abm_birth(n = ...)`: default to the single non-patch group when unambiguous, and require `group = "<name>"` when multiple non-patch groups exist (fixing `birth_by_count()` hardcoding `state$groups[[1]]`).
- Error clearly if `abm_birth()` or `abm_death()` targets a lattice-wired patch group (preventing corrupted grid geometry and dangling `.cell` references).

## 14. Global empty-cell relocation in `abm_move()`

- Add `to = "random_empty"` and `to = "random_cell"` modes to `abm_move()`, reusing `abm_move`'s sequential occupancy tracker.
- Pairs with patchless grids (#4) and `when =` (#11) so mobile Schelling / migration models become `abm_move(to = "random_empty", when = unhappy)` with persistent agent `.id`s.

## 15. Accept both `n` and `n()` in setup formulas

- In `abm_agents()`, `abm_grid()`, and `at =` setup formulas, bind `n = function() n_val` in a parent env above the setup data mask (`list(n = n_val)`).
- R's call-vs-symbol lookup makes both `~runif(n)` and `~runif(n())` work identically with zero breakage, eliminating the `n` vs `n()` newcomer trap and letting formulas be shared between `abm_agents()` and `abm_birth(inherit =)`.

---

## Tier 2 additions (Nice-to-Have)

## 16. Early-stopping `until = NULL` in `abm_run()`

- Accept a one-sided population/global formula `until = ~expr` (e.g., `until = ~sum(state == "I") == 0`) checked after each tick via `checks =`'s evaluator.
- Replaces the `abm_repeat(..., max = ticks)` + `ticks = 1` workaround while preserving tick-by-tick trajectories, `measures`, `checks`, and `.tick`.

## 17. `abm_neighbours(..., .default = NULL)`

- Optional `.default =` value to fill 0-neighbour rows in-step (e.g., `.default = 0` or `FALSE`, mirroring `dplyr::lag(default =)`), eliminating follow-up `abm_rules(x ~ coalesce(x, 0))` steps while keeping `NA` as the default.

## 18. Formula-initialized `globals = list(g = ~expr)` in `abm_setup()`

- Evaluate one-sided `~expr` globals over the materialized tick-0 population at the end of `abm_setup()`, eliminating dummy tick-0 `0`/`NA` values and `abm_globals(r)[-1, ]` slicing.

## 19. Stochastic-setup replicate hint + step-list splicing in `abm_go()` / `abm_repeat()`

- Emit a once-per-session `cli_inform()` when `abm_run(built_model, reps > 1)` is called on a model with stochastic setup formulas, pointing to `model = function(...) abm_setup(...)` (and document this in `vignettes/grammar.Rmd`).
- Flatten plain lists of `abm_step` objects passed into `abm_go(...)` and `abm_repeat(...)` so users don't need `do.call(abm_go, c(...))`.

## 20. `.scope = c("match", "population")` on `abm_sequential()`

- Add `.scope` to `abm_sequential()` to complete signature symmetry with `abm_rules()` when flat standing matches are used.

---

## Explicitly skipped / deferred

- **Skip `abm_diffuse()` (and `.degree`):** `abm_neighbours(inflow ~ sum(chemical), deg ~ n())` already provides exact per-cell neighbour counts on bounded grids (fix `06-ants` border diffusion with `deg ~ n()` and document the 2-line idiom instead).
- **Skip `abm_neighbours(radius =)`:** Redundant once `.dist <= r` is AST-recognized in `within =` and `among =`.
- **Skip `abm_global(who =)`, `abm_setup(measures =)`, `abm_run(fresh_world =)`:** Redundant with existing idioms (`abm_run(model = function(...) abm_setup(...))` already supports per-replicate fresh worlds and structural sweeps).
- **Defer `abm_run(record_groups =)` and `abm_per_agent()`:** Revisit after patchless grids (#4) land.
