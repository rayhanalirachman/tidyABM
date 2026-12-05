using Ark, Random

struct Health
    state::Int8            # 0 susceptible, 1 infected, 2 recovered
    sick_for::Int
    recover_after::Float64
end

struct Population
    entities::Vector{Entity}
    newly::Vector{Entity}
end

function sir_model(rng, n; inf_p = 0.4, rec_p = 0.5, avg_recovery = 30)
    world = World(Health)
    ents = [new_entity!(world, (Health(Int8(i <= n ÷ 100), 0,
                max(1.0, avg_recovery + avg_recovery / 4 * randn(rng))),)) for i in 1:n]
    add_resource!(world, Population(ents, Entity[]))
    add_resource!(world, (inf_p = inf_p, rec_p = rec_p))
    return world
end

# everyone meets one random other agent; infections use the states at the tick's start
function sir_step!(world::World, rng)
    pop = get_resource(world, Population)
    p = get_resource(world, NamedTuple{(:inf_p, :rec_p), Tuple{Float64, Float64}})
    ents, newly = pop.entities, empty!(pop.newly)
    n = length(ents)
    @inbounds for i in 1:n
        h, = get_components(world, ents[i], (Health,))
        h.state == 0 || continue
        j = rand(rng, 1:(n - 1))
        j += j >= i
        hj, = get_components(world, ents[j], (Health,))
        if hj.state == 1 && rand(rng) < p.inf_p
            push!(newly, ents[i])
        end
    end
    for e in newly
        h, = get_components(world, e, (Health,))
        set_components!(world, e, (Health(1, h.sick_for, h.recover_after),))
    end
    @inbounds for e in ents
        h, = get_components(world, e, (Health,))
        h.state == 1 || continue
        t = h.sick_for + 1
        s = t > h.recover_after && rand(rng) < p.rec_p ? Int8(2) : Int8(1)
        set_components!(world, e, (Health(s, t, h.recover_after),))
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        sir_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("SIR,small,Ark.jl", rng -> step!(sir_model(rng, 1000), rng, 100))
bench("SIR,large,Ark.jl", rng -> step!(sir_model(rng, 10000), rng, 100))
