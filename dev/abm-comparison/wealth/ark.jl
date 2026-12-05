using Ark, Random

struct Money
    m::Int
end

struct Population
    entities::Vector{Entity}
end

function wealth_model(rng, n)
    world = World(Money)
    add_resource!(world, Population([new_entity!(world, (Money(10),)) for _ in 1:n]))
    return world
end

# random pairs; a coin flip picks a giver among the members with money
function wealth_step!(world::World, rng)
    ents = shuffle!(rng, get_resource(world, Population).entities)
    @inbounds for k in 1:2:length(ents) - 1
        a, b = ents[k], ents[k + 1]
        ma, = get_components(world, a, (Money,))
        mb, = get_components(world, b, (Money,))
        if ma.m > 0 && mb.m > 0
            a_gives = rand(rng, Bool)
        elseif ma.m > 0
            a_gives = true
        elseif mb.m > 0
            a_gives = false
        else
            continue
        end
        d = a_gives ? -1 : 1
        set_components!(world, a, (Money(ma.m + d),))
        set_components!(world, b, (Money(mb.m - d),))
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        wealth_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Wealth,small,Ark.jl", rng -> step!(wealth_model(rng, 1000), rng, 100))
bench("Wealth,large,Ark.jl", rng -> step!(wealth_model(rng, 10000), rng, 100))
