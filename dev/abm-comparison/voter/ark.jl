using Ark, Random

# Voter model on a ring lattice of degree 6 (Clifford & Sudbury 1973; Holley & Liggett 1975)
struct Opinion
    v::Int
end

struct RingNet
    n::Int
    ents::Vector{Entity}
    buf::Vector{Int}
end

const RING6_OFF = (-3, -2, -1, 1, 2, 3)

function voter_model(rng, n::Int)
    world = World(Opinion)
    ents = [new_entity!(world, (Opinion(rand(rng, 0:1)),)) for _ in 1:n]
    add_resource!(world, RingNet(n, ents, Vector{Int}(undef, n)))
    return world
end

function voter_step!(world::World, rng)
    rn = get_resource(world, RingNet)
    n = rn.n; ents = rn.ents; buf = rn.buf
    @inbounds for i in 1:n
        j = mod1(i + RING6_OFF[rand(rng, 1:6)], n)
        op, = get_components(world, ents[j], (Opinion,))
        buf[i] = op.v
    end
    @inbounds for i in 1:n
        set_components!(world, ents[i], (Opinion(buf[i]),))
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        voter_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Voter,small,Ark.jl", rng -> step!(voter_model(rng, 1000), rng, 100))
bench("Voter,large,Ark.jl", rng -> step!(voter_model(rng, 10000), rng, 100))
