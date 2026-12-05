using Agents, Random

@agent struct Person(NoSpaceAgent)
    opinion::Float64
end

function deffuant_model(rng, n; d = 0.3, mu = 0.5)
    model = StandardABM(Person; model_step! = deffuant_step!, rng, container = Vector,
        properties = (d = d, mu = mu))
    for _ in 1:n
        add_agent!(model, rand(rng))
    end
    return model
end

# random pairs; partners closer than `d` move `mu` of the way toward each other
function deffuant_step!(model)
    rng = abmrng(model)
    ids = shuffle!(rng, collect(allids(model)))
    for k in 1:2:length(ids) - 1
        a, b = model[ids[k]], model[ids[k + 1]]
        oa, ob = a.opinion, b.opinion
        if abs(oa - ob) < model.d
            a.opinion = oa + model.mu * (ob - oa)
            b.opinion = ob + model.mu * (oa - ob)
        end
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Deffuant,small,Agents.jl", rng -> step!(deffuant_model(rng, 1000), 100))
bench("Deffuant,large,Agents.jl", rng -> step!(deffuant_model(rng, 10000), 100))
