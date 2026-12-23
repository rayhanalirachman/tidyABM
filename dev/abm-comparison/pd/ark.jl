using Ark, Random

# Spatial Prisoner's Dilemma (Nowak & May 1992, Nature 359, 826-829)
struct Strategy
    coop::Int
    payoff::Float64
end

struct PDGrid
    side::Int
    b::Float64
    coop::Matrix{Int}
    pay::Matrix{Float64}
    next_c::Matrix{Int}
    ents::Matrix{Entity}
end

function pd_model(rng, side::Int)
    world = World(Strategy)
    coop = [rand(rng) < 0.5 ? 1 : 0 for _ in 1:side, _ in 1:side]
    pay = zeros(Float64, side, side)
    next_c = similar(coop)
    ents = Matrix{Entity}(undef, side, side)
    for y in 1:side, x in 1:side
        ents[x, y] = new_entity!(world, (Strategy(coop[x, y], 0.0),))
    end
    add_resource!(world, PDGrid(side, 1.85, coop, pay, next_c, ents))
    return world
end

function pd_step!(world::World, rng)
    pg = get_resource(world, PDGrid)
    side = pg.side; b = pg.b; c = pg.coop; pay = pg.pay; nc = pg.next_c; ents = pg.ents
    @inbounds for y in 1:side
        ym = y == 1 ? side : y - 1
        yp = y == side ? 1 : y + 1
        for x in 1:side
            xm = x == 1 ? side : x - 1
            xp = x == side ? 1 : x + 1
            kc = c[xm, ym] + c[x, ym] + c[xp, ym] + c[xm, y] + c[xp, y] + c[xm, yp] + c[x, yp] + c[xp, yp]
            pay[x, y] = c[x, y] == 1 ? Float64(kc + 1) : b * kc
        end
    end
    @inbounds for y in 1:side
        ym = y == 1 ? side : y - 1
        yp = y == side ? 1 : y + 1
        for x in 1:side
            xm = x == 1 ? side : x - 1
            xp = x == side ? 1 : x + 1
            best_c = -1.0; best_d = -1.0
            for (nx, ny) in ((xm, ym), (x, ym), (xp, ym), (xm, y), (x, y), (xp, y), (xm, yp), (x, yp), (xp, yp))
                p = pay[nx, ny]
                if c[nx, ny] == 1
                    if p > best_c; best_c = p; end
                else
                    if p > best_d; best_d = p; end
                end
            end
            nc[x, y] = best_c > best_d ? 1 : (best_d > best_c ? 0 : c[x, y])
        end
    end
    @inbounds for y in 1:side, x in 1:side
        c[x, y] = nc[x, y]
        set_components!(world, ents[x, y], (Strategy(nc[x, y], pay[x, y]),))
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        pd_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("SpatialPD,small,Ark.jl", rng -> step!(pd_model(rng, 30), rng, 100))
bench("SpatialPD,large,Ark.jl", rng -> step!(pd_model(rng, 60), rng, 200))
