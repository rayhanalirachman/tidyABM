using Ark, Random

struct Opinion
    o::Float64
end

struct Population
    entities::Vector{Entity}
end

function deffuant_model(rng, n; d = 0.3, mu = 0.5)
    world = World(Opinion)
    add_resource!(world, Population([new_entity!(world, (Opinion(rand(rng)),)) for _ in 1:n]))
    add_resource!(world, (d = d, mu = mu))
    return world
end

# random pairs; partners closer than `d` move `mu` of the way toward each other
function deffuant_step!(world::World, rng)
    ents = shuffle!(rng, get_resource(world, Population).entities)
    p = get_resource(world, NamedTuple{(:d, :mu), Tuple{Float64, Float64}})
    @inbounds for k in 1:2:length(ents) - 1
        a, b = ents[k], ents[k + 1]
        oa, = get_components(world, a, (Opinion,))
        ob, = get_components(world, b, (Opinion,))
        if abs(oa.o - ob.o) < p.d
            set_components!(world, a, (Opinion(oa.o + p.mu * (ob.o - oa.o)),))
            set_components!(world, b, (Opinion(ob.o + p.mu * (oa.o - ob.o)),))
        end
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        deffuant_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Deffuant,small,Ark.jl", rng -> step!(deffuant_model(rng, 1000), rng, 100))
bench("Deffuant,large,Ark.jl", rng -> step!(deffuant_model(rng, 10000), rng, 100))
