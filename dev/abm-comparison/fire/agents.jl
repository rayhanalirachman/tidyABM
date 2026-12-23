using Agents, Random

# Forest Fire percolation (von Neumann-4 bounded grid, density 0.60, left-edge ignition)
@agent struct Tree(GridAgent{2})
    state::Int # 0 empty, 1 tree, 2 burning, 3 burnt
end

function fire_model(rng, w::Int)
    space = GridSpaceSingle((w, w); periodic = false, metric = :manhattan)
    model = StandardABM(Tree, space; model_step! = fire_step!, properties = (w = w,), rng, container = Vector)
    for y in 1:w, x in 1:w
        st = rand(rng) < 0.60 ? (x == 1 ? 2 : 1) : 0
        add_agent!((x, y), model, st)
    end
    return model
end

function fire_step!(model)
    burning = Int[]
    ignite = Int[]
    for a in allagents(model)
        if a.state == 2
            push!(burning, a.id)
            for nb in nearby_agents(a, model, 1)
                if nb.state == 1
                    push!(ignite, nb.id)
                end
            end
        end
    end
    for id in burning
        model[id].state = 3
    end
    for id in ignite
        model[id].state = 2
    end
end

function run_fire(rng, w::Int)
    m = fire_model(rng, w)
    for _ in 1:400
        if !any(a -> a.state == 2, allagents(m))
            break
        end
        step!(m, 1)
    end
    return m
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Fire,small,Agents.jl", rng -> run_fire(rng, 50))
bench("Fire,large,Agents.jl", rng -> run_fire(rng, 100))
