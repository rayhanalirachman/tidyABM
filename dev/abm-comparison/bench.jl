# bench(label, run): `run(rng)` builds one model and steps it. Prints "label,ms":
# the median of 100 runs on seeded generators, after one untimed run (compilation).
using Random
function bench(label, run; n = 100)
    seeds = MersenneTwister(42)
    run(Xoshiro(1))
    t = [@elapsed(run(Xoshiro(rand(seeds, 1:10000)))) for _ in 1:n]
    println(label, ",", round(sort(t)[n ÷ 2 + n % 2] * 1e3; digits = 3))
end
