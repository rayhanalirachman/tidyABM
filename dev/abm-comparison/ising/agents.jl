using Agents, Random

# 2D Ising model (checkerboard Metropolis on von Neumann-4 torus, T = 2.27)
@agent struct Spin(GridAgent{2})
    spin::Int
    const black::Bool
end

function ising_model(rng, side::Int)
    space = GridSpaceSingle((side, side); periodic = true, metric = :manhattan)
    props = (temp = 2.27, side = side)
    model = StandardABM(Spin, space; model_step! = ising_step!, properties = props, rng, container = Vector)
    for y in 1:side, x in 1:side
        add_agent!((x, y), model, 1, (x + y) % 2 == 0)
    end
    return model
end

function ising_step!(model)
    rng = abmrng(model)
    inv_t = 1.0 / model.temp
    for sub in (true, false)
        for a in allagents(model)
            if a.black == sub
                nbr = 0
                for nb in nearby_agents(a, model, 1)
                    nbr += nb.spin
                end
                ediff = 2 * a.spin * nbr
                if ediff <= 0 || rand(rng) < exp(-ediff * inv_t)
                    a.spin = -a.spin
                end
            end
        end
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Ising,small,Agents.jl", rng -> step!(ising_model(rng, 30), 100))
bench("Ising,large,Agents.jl", rng -> step!(ising_model(rng, 60), 200))
