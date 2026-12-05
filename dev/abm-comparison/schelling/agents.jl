using Agents

@agent struct SchellingAgent(GridAgent{2})
    const group::Int # The group of the agent
end

function schelling_model(rng, numagents, griddims, min_to_be_happy, radius)
    space = GridSpaceSingle(griddims, periodic = false)
    properties = (min_to_be_happy = min_to_be_happy, radius = radius)
    model = StandardABM(SchellingAgent, space; agent_step!, properties, rng,
        container = Vector, scheduler = Schedulers.Randomly())
    for n in 1:numagents
        add_agent_single!(model, n < numagents / 2 ? 1 : 2)
    end
    return model
end

function agent_step!(agent, model)
    count_neighbors_same_group = 0
    for neighbor in nearby_agents(agent, model, model.radius)
        if agent.group == neighbor.group
            count_neighbors_same_group += 1
        end
    end
    if count_neighbors_same_group < model.min_to_be_happy
        move_agent_single!(agent, model)
    end
    return
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Schelling,small,Agents.jl", rng -> step!(schelling_model(rng, 1000, (40, 40), 3, 1), 20))
bench("Schelling,large,Agents.jl", rng -> step!(schelling_model(rng, 8000, (100, 100), 8, 2), 20))
