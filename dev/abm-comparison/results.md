Run 2026-12-05 18:21, arm64. Time relative to Agents.jl (median ms); lower is faster.

| Model | Agents.jl | Ark.jl | Mesa | tidyABM |
|---|---|---|---|---|
| WolfSheep small | 1.00 (2.04 ms) | 0.32 (0.661 ms) | 21.71 (44.2 ms) | 2.56 (5.21 ms) |
| WolfSheep large | 1.00 (107 ms) | 0.19 (19.8 ms) | 17.39 (1.86e+03 ms) | 0.36 (38.3 ms) |
| Flocking small | 1.00 (5.97 ms) | 0.66 (3.93 ms) | 102.24 (610 ms) | 1.10 (6.57 ms) |
| Flocking large | 1.00 (55.2 ms) | 0.26 (14.2 ms) | 32.97 (1.82e+03 ms) | 0.49 (27.3 ms) |
| Schelling small | 1.00 (1.02 ms) | 0.95 (0.975 ms) | 39.67 (40.5 ms) | 1.81 (1.84 ms) |
| Schelling large | 1.00 (16.2 ms) | 1.03 (16.7 ms) | 35.38 (572 ms) | 0.45 (7.34 ms) |
| Wealth small | 1.00 (0.621 ms) | 1.59 (0.988 ms) | 41.20 (25.6 ms) | 3.04 (1.89 ms) |
| Wealth large | 1.00 (7 ms) | 1.55 (10.8 ms) | 36.75 (257 ms) | 1.34 (9.35 ms) |
| Deffuant small | 1.00 (0.608 ms) | 1.36 (0.828 ms) | 39.99 (24.3 ms) | 2.41 (1.47 ms) |
| Deffuant large | 1.00 (6.69 ms) | 1.46 (9.77 ms) | 37.03 (248 ms) | 0.95 (6.39 ms) |
| SIR small | 1.00 (0.373 ms) | 1.84 (0.687 ms) | 30.03 (11.2 ms) | 6.91 (2.58 ms) |
| SIR large | 1.00 (3.94 ms) | 1.88 (7.4 ms) | 28.57 (112 ms) | 3.48 (13.7 ms) |

tidyABM runs Schelling large with its default worker threads (grid neighbour sums); the other frameworks and models run on one thread. With `options(tidyABM.threads = 1)` Schelling large is about 12.4 ms (0.77).
