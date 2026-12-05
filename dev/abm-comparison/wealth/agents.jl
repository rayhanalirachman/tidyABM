using Agents, Random

@agent struct Person(NoSpaceAgent)
    money::Int
end

function wealth_model(rng, n)
    model = StandardABM(Person; model_step! = wealth_step!, rng, container = Vector)
    for _ in 1:n
        add_agent!(model, 10)
    end
    return model
end

# random pairs; a coin flip picks a giver among the members with money
function wealth_step!(model)
    rng = abmrng(model)
    ids = shuffle!(rng, collect(allids(model)))
    for k in 1:2:length(ids) - 1
        a, b = model[ids[k]], model[ids[k + 1]]
        if a.money > 0 && b.money > 0
            giver, taker = rand(rng, Bool) ? (a, b) : (b, a)
        elseif a.money > 0
            giver, taker = a, b
        elseif b.money > 0
            giver, taker = b, a
        else
            continue
        end
        giver.money -= 1
        taker.money += 1
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Wealth,small,Agents.jl", rng -> step!(wealth_model(rng, 1000), 100))
bench("Wealth,large,Agents.jl", rng -> step!(wealth_model(rng, 10000), 100))
