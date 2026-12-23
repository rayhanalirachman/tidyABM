using Agents, Random

# Gualdi, Tarzia, Zamponi & Bouchaud (2015), Mark-0 (JEDC 50, 29-61; f = 1)
@agent struct Firm(NoSpaceAgent)
    W::Float64
    p::Float64
    Y::Float64
    E::Float64
    a::Bool
    D::Float64
end

function mark0_model(rng, nf::Int)
    props = Dict{Symbol, Any}(
        :NF => Float64(nf), :mu => 1.0, :c => 0.5, :beta => 2.0, :gp => 0.1,
        :eta_p => 0.5, :eta_m => 0.3, :delta => 0.02, :Theta => 5.0, :phi => 0.1,
        :S => 0.0
    )
    model = StandardABM(Firm; model_step! = mark0_step!, properties = props, rng, container = Vector)
    sumE = 0.0
    for _ in 1:nf
        p = 1.0 + 0.2 * (rand(rng) - 0.5)
        Y = (1.0 + 0.2 * (rand(rng) - 0.5)) / 2.0
        E = Y * 2.0 * rand(rng)
        sumE += E
        add_agent!(model, 1.0, p, Y, E, true, Y)
    end
    props[:S] = Float64(nf) - sumE
    return model
end

function mark0_step!(model)
    rng = abmrng(model)
    NF = model.NF::Float64
    mu = model.mu::Float64; c = model.c::Float64; beta = model.beta::Float64
    gp = model.gp::Float64; eta_p = model.eta_p::Float64; eta_m = model.eta_m::Float64
    delta = model.delta::Float64; Theta = model.Theta::Float64; phi = model.phi::Float64
    S = model.S::Float64

    sumY = 0.0; sumPY = 0.0; n_act = 0
    for f in allagents(model)
        sumY += f.Y; sumPY += f.p * f.Y
        n_act += f.a
    end
    u = 1.0 - sumY / (mu * NF)
    pbar = sumPY / sumY
    uu = mu * NF * u / n_act

    # price and output adjustment
    sumY = 0.0; sumPY = 0.0; sumWY = 0.0
    for f in allagents(model)
        if f.a
            if f.Y < f.D
                if f.p < pbar
                    f.p *= 1.0 + gp * rand(rng)
                end
                f.Y += min(eta_p * (f.D - f.Y), uu)
            elseif f.Y > f.D
                if f.p > pbar
                    f.p *= 1.0 - gp * rand(rng)
                end
                f.Y = max(0.0, f.Y - eta_m * (f.Y - f.D))
            end
        end
        sumY += f.Y; sumPY += f.p * f.Y; sumWY += f.W * f.Y
    end
    u = 1.0 - sumY / (mu * NF)
    pbar = sumPY / sumY
    CB = c * (max(S, 0.0) + sumWY)

    # logit demand
    Z = 0.0
    for f in allagents(model)
        if f.a
            w = exp(-beta * f.p / pbar)
            f.D = w
            Z += w
        else
            f.D = 0.0
        end
    end

    # accounting + defaults (f = 1)
    deficit = 0.0
    for f in allagents(model)
        if f.a
            f.D = CB * f.D / (f.p * Z)
            P = f.p * min(f.Y, f.D) - f.W * f.Y
            div = (P > 0.0 && f.E + P > 0.0) ? delta * P : 0.0
            S += div - P
            f.E += P - div
            if f.E < -Theta * f.W * f.Y
                deficit -= f.E
                f.E = 0.0; f.a = false; f.Y = 0.0
            end
        end
    end

    # revivals
    Eplus = 0.0
    for f in allagents(model)
        if !f.a
            if rand(rng) < phi
                r2 = rand(rng)
                f.p = pbar
                f.Y = mu * u * r2
                f.E = f.W * f.Y
                f.a = true
                deficit += f.E
            end
        end
        if f.a && f.E > 0.0
            Eplus += f.E
        end
    end

    if deficit > S && Eplus > 0.0
        scale = (deficit - S) / Eplus
        for f in allagents(model)
            if f.a && f.E > 0.0
                f.E -= f.E * scale
            end
        end
    end
    model.S = max(0.0, S - deficit)
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Mark0,small,Agents.jl", rng -> step!(mark0_model(rng, 500), 500))
bench("Mark0,large,Agents.jl", rng -> step!(mark0_model(rng, 2000), 1000))
