using Agents, Random

# Sugarscape (Epstein & Axtell 1996, Growing Artificial Societies) -- Rule M + Rule G1
@agent struct Forager(GridAgent{2})
    const vision::Int
    const metabolism::Int
    wealth::Int
end

function sugarscape_model(rng, side::Int, n_people::Int)
    space = GridSpaceSingle((side, side); periodic = true, metric = :manhattan)
    p1 = round(Int, side * 0.30); p2 = round(Int, side * 0.70); sig2 = 2.0 * (side * 0.18)^2
    cap = Matrix{Int}(undef, side, side)
    for y in 1:side, x in 1:side
        v1 = 4.0 * exp(-((x - p1)^2 + (y - p2)^2) / sig2)
        v2 = 4.0 * exp(-((x - p2)^2 + (y - p1)^2) / sig2)
        cap[x, y] = round(Int, max(v1, v2))
    end
    props = (side = side, cap = cap, sugar = copy(cap))
    model = StandardABM(Forager, space; model_step! = sugar_step!, properties = props, rng)
    for _ in 1:n_people
        add_agent_single!(model, rand(rng, 1:6), rand(rng, 1:4), rand(rng, 5:25))
    end
    return model
end

const AXES4 = ((1, 0), (-1, 0), (0, 1), (0, -1))

function sugar_step!(model)
    rng = abmrng(model)
    side = model.side; sugar = model.sugar; cap = model.cap
    ids = shuffle!(rng, collect(allids(model)))
    # 1. Rule M: move to richest unoccupied cell along 4 axes within vision
    for id in ids
        a = model[id]
        x, y = a.pos
        best_s = sugar[x, y]
        best_pos = (x, y)
        n_ties = 1
        for d in 1:a.vision
            for (dx, dy) in AXES4
                nx = mod1(x + dx * d, side)
                ny = mod1(y + dy * d, side)
                if isempty((nx, ny), model)
                    s = sugar[nx, ny]
                    if s > best_s
                        best_s = s
                        best_pos = (nx, ny)
                        n_ties = 1
                    elseif s == best_s && best_pos != (x, y)
                        # reservoir tie-break among equal-best unoccupied cells
                        n_ties += 1
                        if rand(rng) * n_ties < 1.0
                            best_pos = (nx, ny)
                        end
                    end
                end
            end
        end
        if best_pos != (x, y)
            move_agent!(a, best_pos, model)
        end
    end
    # 2. harvest, pay metabolism, die if wealth <= 0
    dead = Int[]
    for a in allagents(model)
        x, y = a.pos
        a.wealth += sugar[x, y] - a.metabolism
        sugar[x, y] = 0
        if a.wealth <= 0
            push!(dead, a.id)
        end
    end
    for id in dead
        remove_agent!(id, model)
    end
    # 3. Rule G1: constant growback +1 up to capacity
    @inbounds for i in eachindex(sugar)
        s = sugar[i] + 1
        c = cap[i]
        sugar[i] = s < c ? s : c
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Sugarscape,small,Agents.jl", rng -> step!(sugarscape_model(rng, 30, 200), 100))
bench("Sugarscape,large,Agents.jl", rng -> step!(sugarscape_model(rng, 50, 400), 200))
