using Agents, Random

# Spatial Prisoner's Dilemma (Nowak & May 1992, Nature 359, 826-829)
@agent struct Player(GridAgent{2})
    coop::Int
    payoff::Float64
end

function pd_model(rng, side::Int)
    space = GridSpaceSingle((side, side); periodic = true, metric = :chebyshev)
    props = (b = 1.85, next_coop = Vector{Int}(undef, side * side))
    model = StandardABM(Player, space; model_step! = pd_step!, properties = props, rng, container = Vector)
    for y in 1:side, x in 1:side
        add_agent!((x, y), model, rand(rng) < 0.5 ? 1 : 0, 0.0)
    end
    return model
end

function pd_step!(model)
    b = model.b
    # 1. payoffs against 8 Moore neighbours + self
    for a in allagents(model)
        kc = 0
        for nb in nearby_agents(a, model, 1)
            kc += nb.coop
        end
        a.payoff = a.coop == 1 ? Float64(kc + 1) : b * kc
    end
    # 2. imitate highest-payoff strategy in Moore neighbourhood + self
    nc = model.next_coop
    for a in allagents(model)
        best_c = a.coop == 1 ? a.payoff : -1.0
        best_d = a.coop == 0 ? a.payoff : -1.0
        for nb in nearby_agents(a, model, 1)
            if nb.coop == 1
                if nb.payoff > best_c; best_c = nb.payoff; end
            else
                if nb.payoff > best_d; best_d = nb.payoff; end
            end
        end
        nc[a.id] = best_c > best_d ? 1 : (best_d > best_c ? 0 : a.coop)
    end
    for a in allagents(model)
        a.coop = nc[a.id]
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("SpatialPD,small,Agents.jl", rng -> step!(pd_model(rng, 30), 100))
bench("SpatialPD,large,Agents.jl", rng -> step!(pd_model(rng, 60), 200))
