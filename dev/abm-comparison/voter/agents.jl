using Agents, Random

# Voter model on a ring lattice of degree 6 (Clifford & Sudbury 1973; Holley & Liggett 1975)
@agent struct Voter(NoSpaceAgent)
    opinion::Int
end

function voter_model(rng, n::Int)
    props = (n = n, buf = Vector{Int}(undef, n))
    model = StandardABM(Voter; model_step! = voter_step!, properties = props, rng, container = Vector)
    for _ in 1:n
        add_agent!(model, rand(rng, 0:1))
    end
    return model
end

const RING6_OFFS = (-3, -2, -1, 1, 2, 3)

function voter_step!(model)
    rng = abmrng(model)
    n = model.n
    buf = model.buf
    @inbounds for i in 1:n
        off = RING6_OFFS[rand(rng, 1:6)]
        j = mod1(i + off, n)
        buf[i] = model[j].opinion
    end
    @inbounds for i in 1:n
        model[i].opinion = buf[i]
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Voter,small,Agents.jl", rng -> step!(voter_model(rng, 1000), 100))
bench("Voter,large,Agents.jl", rng -> step!(voter_model(rng, 10000), 100))
