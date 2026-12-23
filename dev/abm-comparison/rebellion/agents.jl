using Agents, Random

# Epstein (2002), "Modeling civil violence", PNAS 99, 7243-7250
@agent struct RebelAgent(GridAgent{2})
    is_cop::Bool
    risk::Float64
    hardship::Float64
    active::Bool
    jail::Int
end

function rebellion_model(rng, side::Int, vision::Int)
    space = GridSpaceSingle((side, side); periodic = true, metric = :euclidean)
    props = (legitimacy = 0.82, threshold = 0.1, vision = vision, max_jail = 30, side = side)
    model = StandardABM(RebelAgent, space; model_step! = rebellion_step!,
                        properties = props, rng, container = Vector)
    n_people = round(Int, side * side * 0.70)
    n_cops   = round(Int, side * side * 0.04)
    for _ in 1:n_people
        add_agent_single!(model, false, rand(rng), rand(rng), false, 0)
    end
    for _ in 1:n_cops
        add_agent_single!(model, true, 0.0, 0.0, false, 0)
    end
    return model
end

const MOORE_OFFSETS = ((-1,-1), (-1,0), (-1,1), (0,-1), (0,1), (1,-1), (1,0), (1,1))

function rebellion_step!(model)
    rng = abmrng(model)
    side = model.side
    vision = model.vision
    leg = model.legitimacy
    thr = model.threshold
    max_jail = model.max_jail

    # 1. unjailed people & cops move to a random empty Moore neighbour
    ids = shuffle!(rng, collect(allids(model)))
    empties = Tuple{Int, Int}[]
    sizehint!(empties, 8)
    for id in ids
        a = model[id]
        if a.is_cop || a.jail == 0
            empty!(empties)
            x, y = a.pos
            for (dx, dy) in MOORE_OFFSETS
                nx = mod1(x + dx, side)
                ny = mod1(y + dy, side)
                if isempty((nx, ny), model)
                    push!(empties, (nx, ny))
                end
            end
            if !isempty(empties)
                move_agent!(a, empties[rand(rng, 1:length(empties))], model)
            end
        end
    end

    # 2. simultaneous neighbour count & active decision (people)
    new_active = Dict{Int, Bool}()
    sizehint!(new_active, nagents(model))
    for a in allagents(model)
        if !a.is_cop
            if a.jail > 0
                new_active[a.id] = false
            else
                C = 0
                A = 1
                for nb in nearby_agents(a, model, vision)
                    if nb.is_cop
                        C += 1
                    elseif nb.active
                        A += 1
                    end
                end
                g = a.hardship * (1.0 - leg)
                p_arr = 1.0 - exp(-2.3 * C / A)
                new_active[a.id] = (g - a.risk * p_arr) > thr
            end
        end
    end
    active_ids = Int[]
    cop_count = 0
    for a in allagents(model)
        if a.is_cop
            cop_count += 1
        else
            act = new_active[a.id]
            a.active = act
            if act
                push!(active_ids, a.id)
            end
        end
    end

    # 3. cops arrest one random active person (without replacement)
    if !isempty(active_ids) && cop_count > 0
        shuffle!(rng, active_ids)
        n_arr = min(cop_count, length(active_ids))
        @inbounds for k in 1:n_arr
            p = model[active_ids[k]]
            p.active = false
            p.jail = rand(rng, 1:max_jail)
        end
    end

    # 4. decrement jail
    for a in allagents(model)
        if a.jail > 0
            a.jail -= 1
        end
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Rebellion,small,Agents.jl", rng -> step!(rebellion_model(rng, 30, 4), 100))
bench("Rebellion,large,Agents.jl", rng -> step!(rebellion_model(rng, 50, 4), 150))
