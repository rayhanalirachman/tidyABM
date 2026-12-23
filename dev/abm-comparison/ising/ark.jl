using Ark, Random

# 2D Ising model (checkerboard Metropolis on von Neumann-4 torus, T = 2.27)
struct SpinVal
    s::Int
end

struct Lattice
    side::Int
    temp::Float64
    grid::Matrix{Int}
    ents::Matrix{Entity}
end

function ising_model(rng, side::Int)
    world = World(SpinVal)
    grid = ones(Int, side, side)
    ents = Matrix{Entity}(undef, side, side)
    for y in 1:side, x in 1:side
        ents[x, y] = new_entity!(world, (SpinVal(1),))
    end
    add_resource!(world, Lattice(side, 2.27, grid, ents))
    return world
end

function ising_step!(world::World, rng)
    lat = get_resource(world, Lattice)
    side = lat.side; g = lat.grid; ents = lat.ents; inv_t = 1.0 / lat.temp
    @inbounds for sub in 0:1
        for y in 1:side
            ym = y == 1 ? side : y - 1
            yp = y == side ? 1 : y + 1
            for x in 1:side
                if (x + y) & 1 == sub
                    xm = x == 1 ? side : x - 1
                    xp = x == side ? 1 : x + 1
                    s = g[x, y]
                    nbr = g[xm, y] + g[xp, y] + g[x, ym] + g[x, yp]
                    ediff = 2 * s * nbr
                    if ediff <= 0 || rand(rng) < exp(-ediff * inv_t)
                        g[x, y] = -s
                        set_components!(world, ents[x, y], (SpinVal(-s),))
                    end
                end
            end
        end
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        ising_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Ising,small,Ark.jl", rng -> step!(ising_model(rng, 30), rng, 100))
bench("Ising,large,Ark.jl", rng -> step!(ising_model(rng, 60), rng, 200))
