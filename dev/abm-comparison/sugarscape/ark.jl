using Ark, Random

# Sugarscape (Epstein & Axtell 1996, Growing Artificial Societies) -- Rule M + Rule G1
struct SPos
    x::Int
    y::Int
end

struct ForagerData
    vision::Int
    metabolism::Int
    wealth::Int
end

struct SugarGrid
    side::Int
    cap::Matrix{Int}
    sugar::Matrix{Int}
    occ::Matrix{Bool}
    alive::Vector{Entity}
end

const AXES4_ARK = ((1, 0), (-1, 0), (0, 1), (0, -1))

function sugarscape_model(rng, side::Int, n_people::Int)
    world = World(SPos, ForagerData)
    p1 = round(Int, side * 0.30); p2 = round(Int, side * 0.70); sig2 = 2.0 * (side * 0.18)^2
    cap = Matrix{Int}(undef, side, side)
    @inbounds for y in 1:side, x in 1:side
        v1 = 4.0 * exp(-((x - p1)^2 + (y - p2)^2) / sig2)
        v2 = 4.0 * exp(-((x - p2)^2 + (y - p1)^2) / sig2)
        cap[x, y] = round(Int, max(v1, v2))
    end
    occ = falses(side, side)
    cells = shuffle!(rng, collect(1:(side * side)))
    alive = Vector{Entity}(undef, n_people)
    @inbounds for i in 1:n_people
        c = cells[i]
        x = mod1(c, side); y = div(c - 1, side) + 1
        occ[x, y] = true
        alive[i] = new_entity!(world, (SPos(x, y), ForagerData(rand(rng, 1:6), rand(rng, 1:4), rand(rng, 5:25))))
    end
    add_resource!(world, SugarGrid(side, cap, copy(cap), occ, alive))
    return world
end

function sugar_step!(world::World, rng)
    sg = get_resource(world, SugarGrid)
    side = sg.side; sugar = sg.sugar; cap = sg.cap; occ = sg.occ; alive = sg.alive
    shuffle!(rng, alive)
    # 1. Rule M
    @inbounds for e in alive
        pos, fd = get_components(world, e, (SPos, ForagerData))
        x = pos.x; y = pos.y
        best_s = sugar[x, y]
        bx = x; by = y; n_ties = 1
        for d in 1:fd.vision
            for (dx, dy) in AXES4_ARK
                nx = mod1(x + dx * d, side)
                ny = mod1(y + dy * d, side)
                if !occ[nx, ny]
                    s = sugar[nx, ny]
                    if s > best_s
                        best_s = s; bx = nx; by = ny; n_ties = 1
                    elseif s == best_s && (bx != x || by != y)
                        n_ties += 1
                        if rand(rng) * n_ties < 1.0
                            bx = nx; by = ny
                        end
                    end
                end
            end
        end
        if bx != x || by != y
            occ[x, y] = false
            occ[bx, by] = true
            set_components!(world, e, (SPos(bx, by),))
        end
    end
    # 2. harvest, pay metabolism, remove dead
    keep = 0
    @inbounds for i in eachindex(alive)
        e = alive[i]
        pos, fd = get_components(world, e, (SPos, ForagerData))
        w = fd.wealth + sugar[pos.x, pos.y] - fd.metabolism
        sugar[pos.x, pos.y] = 0
        if w <= 0
            occ[pos.x, pos.y] = false
            remove_entity!(world, e)
        else
            set_components!(world, e, (ForagerData(fd.vision, fd.metabolism, w),))
            keep += 1
            alive[keep] = e
        end
    end
    resize!(alive, keep)
    # 3. Rule G1
    @inbounds for i in eachindex(sugar)
        s = sugar[i] + 1
        c = cap[i]
        sugar[i] = s < c ? s : c
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        sugar_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Sugarscape,small,Ark.jl", rng -> step!(sugarscape_model(rng, 30, 200), rng, 100))
bench("Sugarscape,large,Ark.jl", rng -> step!(sugarscape_model(rng, 50, 400), rng, 200))
