using Agents, Random

@agent struct Person(NoSpaceAgent)
    state::Int8            # 0 susceptible, 1 infected, 2 recovered
    sick_for::Int
    recover_after::Float64
end

function sir_model(rng, n; inf_p = 0.4, rec_p = 0.5, avg_recovery = 30)
    model = StandardABM(Person; model_step! = sir_step!, rng, container = Vector,
        properties = (inf_p = inf_p, rec_p = rec_p, newly = Int[]))
    for i in 1:n
        add_agent!(model, Int8(i <= n ÷ 100), 0,
            max(1.0, avg_recovery + avg_recovery / 4 * randn(rng)))
    end
    return model
end

# everyone meets one random other agent; infections use the states at the tick's start
function sir_step!(model)
    rng = abmrng(model)
    n = nagents(model)
    newly = empty!(model.newly)
    for i in 1:n
        model[i].state == 0 || continue
        j = rand(rng, 1:(n - 1))
        j += j >= i
        if model[j].state == 1 && rand(rng) < model.inf_p
            push!(newly, i)
        end
    end
    for i in newly
        model[i].state = 1
    end
    for a in allagents(model)
        a.state == 1 || continue
        a.sick_for += 1
        if a.sick_for > a.recover_after && rand(rng) < model.rec_p
            a.state = 2
        end
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("SIR,small,Agents.jl", rng -> step!(sir_model(rng, 1000), 100))
bench("SIR,large,Agents.jl", rng -> step!(sir_model(rng, 10000), 100))
