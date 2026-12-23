using Ark, Random

# Gualdi, Tarzia, Zamponi & Bouchaud (2015), Mark-0 (JEDC 50, 29-61; f = 1)
struct FirmState
    W::Float64
    p::Float64
    Y::Float64
    E::Float64
    D::Float64
    a::Bool
end

mutable struct MacroState
    NF::Float64
    S::Float64
end

function mark0_model(rng, nf::Int)
    world = World(FirmState)
    sumE = 0.0
    for _ in 1:nf
        p = 1.0 + 0.2 * (rand(rng) - 0.5)
        Y = (1.0 + 0.2 * (rand(rng) - 0.5)) / 2.0
        E = Y * 2.0 * rand(rng)
        sumE += E
        new_entity!(world, (FirmState(1.0, p, Y, E, Y, true),))
    end
    add_resource!(world, MacroState(Float64(nf), Float64(nf) - sumE))
    return world
end

function mark0_step!(world::World, rng)
    ms = get_resource(world, MacroState)
    NF = ms.NF; S = ms.S
    mu = 1.0; c = 0.5; beta = 2.0; gp = 0.1
    eta_p = 0.5; eta_m = 0.3; delta = 0.02; Theta = 5.0; phi = 0.1

    sumY = 0.0; sumPY = 0.0; n_act = 0
    for (_, fs) in Query(world, (FirmState,))
        @inbounds for i in eachindex(fs)
            f = fs[i]
            sumY += f.Y; sumPY += f.p * f.Y
            n_act += f.a
        end
    end
    u = 1.0 - sumY / (mu * NF)
    pbar = sumPY / sumY
    uu = mu * NF * u / n_act

    sumY = 0.0; sumPY = 0.0; sumWY = 0.0
    for (_, fs) in Query(world, (FirmState,))
        @inbounds for i in eachindex(fs)
            f = fs[i]
            p = f.p; Y = f.Y
            if f.a
                if Y < f.D
                    if p < pbar; p *= 1.0 + gp * rand(rng); end
                    Y += min(eta_p * (f.D - Y), uu)
                elseif Y > f.D
                    if p > pbar; p *= 1.0 - gp * rand(rng); end
                    Y = max(0.0, Y - eta_m * (Y - f.D))
                end
                fs[i] = FirmState(f.W, p, Y, f.E, f.D, true)
            end
            sumY += Y; sumPY += p * Y; sumWY += f.W * Y
        end
    end
    u = 1.0 - sumY / (mu * NF)
    pbar = sumPY / sumY
    CB = c * (max(S, 0.0) + sumWY)

    Z = 0.0
    for (_, fs) in Query(world, (FirmState,))
        @inbounds for i in eachindex(fs)
            f = fs[i]
            if f.a
                w = exp(-beta * f.p / pbar)
                fs[i] = FirmState(f.W, f.p, f.Y, f.E, w, true)
                Z += w
            else
                fs[i] = FirmState(f.W, f.p, f.Y, f.E, 0.0, false)
            end
        end
    end

    deficit = 0.0
    Eplus = 0.0
    for (_, fs) in Query(world, (FirmState,))
        @inbounds for i in eachindex(fs)
            f = fs[i]
            if f.a
                D = CB * f.D / (f.p * Z)
                P = f.p * min(f.Y, D) - f.W * f.Y
                div = (P > 0.0 && f.E + P > 0.0) ? delta * P : 0.0
                S += div - P
                E = f.E + P - div
                if E < -Theta * f.W * f.Y
                    deficit -= E
                    fs[i] = FirmState(f.W, f.p, 0.0, 0.0, D, false)
                else
                    fs[i] = FirmState(f.W, f.p, f.Y, E, D, true)
                end
            end
        end
    end

    for (_, fs) in Query(world, (FirmState,))
        @inbounds for i in eachindex(fs)
            f = fs[i]
            if !f.a && rand(rng) < phi
                r2 = rand(rng)
                Y = mu * u * r2
                E = f.W * Y
                deficit += E
                fs[i] = FirmState(f.W, pbar, Y, E, f.D, true)
                if E > 0.0; Eplus += E; end
            elseif f.a && f.E > 0.0
                Eplus += f.E
            end
        end
    end

    if deficit > S && Eplus > 0.0
        scale = (deficit - S) / Eplus
        for (_, fs) in Query(world, (FirmState,))
            @inbounds for i in eachindex(fs)
                f = fs[i]
                if f.a && f.E > 0.0
                    fs[i] = FirmState(f.W, f.p, f.Y, f.E - f.E * scale, f.D, true)
                end
            end
        end
    end
    ms.S = max(0.0, S - deficit)
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        mark0_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Mark0,small,Ark.jl", rng -> step!(mark0_model(rng, 500), rng, 500))
bench("Mark0,large,Ark.jl", rng -> step!(mark0_model(rng, 2000), rng, 1000))
