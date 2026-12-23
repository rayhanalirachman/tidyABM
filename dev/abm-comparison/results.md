Run 2026-12-17 22:17, arm64. Time relative to Agents.jl (median ms); lower is faster.

| Model | Agents.jl | Ark.jl | Mesa | tidyABM |
|---|---|---|---|---|
| WolfSheep small | 1.00 (1.97 ms) | 0.33 (0.652 ms) | 22.61 (44.6 ms) | 1.85 (3.66 ms) |
| WolfSheep large | 1.00 (104 ms) | 0.19 (19.7 ms) | 20.21 (2.1e+03 ms) | 0.29 (30.2 ms) |
| Flocking small | 1.00 (6.05 ms) | 0.65 (3.93 ms) | 103.11 (624 ms) | 0.96 (5.79 ms) |
| Flocking large | 1.00 (56.4 ms) | 0.25 (14.3 ms) | 32.84 (1.85e+03 ms) | 0.44 (24.8 ms) |
| Schelling small | 1.00 (1.05 ms) | 0.93 (0.982 ms) | 38.93 (40.9 ms) | 1.67 (1.75 ms) |
| Schelling large | 1.00 (16.4 ms) | 1.03 (16.9 ms) | 38.76 (634 ms) | 0.43 (6.99 ms) |
| Wealth small | 1.00 (0.639 ms) | 1.56 (0.997 ms) | 40.38 (25.8 ms) | 1.74 (1.11 ms) |
| Wealth large | 1.00 (7.14 ms) | 1.53 (10.9 ms) | 36.62 (261 ms) | 1.01 (7.25 ms) |
| Deffuant small | 1.00 (0.604 ms) | 1.38 (0.834 ms) | 40.79 (24.6 ms) | 1.61 (0.974 ms) |
| Deffuant large | 1.00 (6.77 ms) | 1.45 (9.82 ms) | 37.26 (252 ms) | 0.72 (4.89 ms) |
| SIR small | 1.00 (0.378 ms) | 1.82 (0.689 ms) | 29.87 (11.3 ms) | 4.43 (1.67 ms) |
| SIR large | 1.00 (3.96 ms) | 1.88 (7.44 ms) | 28.59 (113 ms) | 2.31 (9.15 ms) |
| Mark0 small | 1.00 (7.22 ms) | 0.61 (4.4 ms) | 20.81 (150 ms) | 3.64 (26.3 ms) |
| Mark0 large | 1.00 (62.3 ms) | 0.58 (36.1 ms) | 19.20 (1.2e+03 ms) | 2.27 (141 ms) |
| Rebellion small | 1.00 (19.5 ms) | 0.64 (12.4 ms) | 25.44 (496 ms) | 1.00 (19.6 ms) |
| Rebellion large | 1.00 (79.1 ms) | 0.66 (52.4 ms) | 26.16 (2.07e+03 ms) | 0.91 (72.3 ms) |
