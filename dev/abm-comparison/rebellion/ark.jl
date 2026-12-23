using Ark, Random

# Epstein (2002), "Modeling civil violence", PNAS 99, 7243-7250
struct Pos
    x::Int
    y::Int
end

struct PersonData
    risk::Float64
    hardship::Float64
    active::Bool
    jail::Int
end

struct CopTag end

struct GridState
    side::Int
    vision::Int
    legitimacy::Float64
    threshold::Float64
    max_jail::Int
    # 0 = empty, >0 = index in entities, cop_grid/act_grid for fast vision scan
    occ::Matrix{Int}
    is_cop::Matrix{Bool}
    is_act::Matrix{Bool}
    offsets::Vector{Tuple{Int, Int}}
    people::Vector{Entity}
    cops::Vector{Entity}
end

const MOORE_OFF = ((-1,-1), (-1,0), (-1,1), (0,-1), (0,1), (1,-1), (1,0), (1,1))

function rebellion_model(rng, side::Int, vision::Int)
    world = World(Pos, PersonData, CopTag)
    n_people = round(Int, side * side * 0.70)
    n_cops   = round(Int, side * side * 0.04)
    cells = shuffle!(rng, collect(1:(side * side)))
    occ = zeros(Int, side, side)
    is_cop = falses(side, side)
    is_act = falses(side, side)

    people = Vector{Entity}(undef, n_people)
    for i in 1:n_people
        c = cells[i]
        x = mod1(c, side); y = div(c - 1, side) + 1
        people[i] = new_entity!(world, (Pos(x, y), PersonData(rand(rng), rand(rng), false, 0)))
        occ[x, y] = i
    end
    cops = Vector{Entity}(undef, n_cops)
    for i in 1:n_cops
        c = cells[n_people + i]
        x = mod1(c, side); y = div(c - 1, side) + 1
        cops[i] = new_entity!(world, (Pos(x, y), CopTag()))
        occ[x, y] = -i
        is_cop[x, y] = true
    end
    offs = Tuple{Int, Int}[]
    v2 = vision * vision
    for dx in -vision:vision, dy in -vision:vision
        if (dx != 0 || dy != 0) && (dx * dx + dy * dy <= v2)
            push!(offs, (dx, dy))
        end
    end
    add_resource!(world, GridState(side, vision, 0.82, 0.1, 30, occ, is_cop, is_act, offs, people, cops))
    return world
end

function rebellion_step!(world::World, rng)
    gs = get_resource(world, GridState)
    side = gs.side; occ = gs.occ; is_cop = gs.is_cop; is_act = gs.is_act
    empties = Vector{Tuple{Int, Int}}(undef, 8)

    # 1. move unjailed people & cops in random order
    n_p = length(gs.people); n_c = length(gs.cops)
    order = shuffle!(rng, collect(1:(n_p + n_c)))
    @inbounds for idx in order
        if idx <= n_p
            e = gs.people[idx]
            pos, pd = get_components(world, e, (Pos, PersonData))
            if pd.jail == 0
                ne = 0
                for (dx, dy) in MOORE_OFF
                    nx = mod1(pos.x + dx, side); ny = mod1(pos.y + dy, side)
                    if occ[nx, ny] == 0
                        ne += 1; empties[ne] = (nx, ny)
                    end
                end
                if ne > 0
                    nx, ny = empties[rand(rng, 1:ne)]
                    occ[pos.x, pos.y] = 0
                    occ[nx, ny] = idx
                    if pd.active
                        is_act[pos.x, pos.y] = false
                        is_act[nx, ny] = true
                    end
                    set_components!(world, e, (Pos(nx, ny),))
                end
            end
        else
            ci = idx - n_p
            e = gs.cops[ci]
            pos, = get_components(world, e, (Pos,))
            ne = 0
            for (dx, dy) in MOORE_OFF
                nx = mod1(pos.x + dx, side); ny = mod1(pos.y + dy, side)
                if occ[nx, ny] == 0
                    ne += 1; empties[ne] = (nx, ny)
                end
            end
            if ne > 0
                nx, ny = empties[rand(rng, 1:ne)]
                occ[pos.x, pos.y] = 0
                occ[nx, ny] = -ci
                is_cop[pos.x, pos.y] = false
                is_cop[nx, ny] = true
                set_components!(world, e, (Pos(nx, ny),))
            end
        end
    end

    # 2. simultaneous vision scan & active update
    leg = gs.legitimacy; thr = gs.threshold; offs = gs.offsets
    new_act = Vector{Bool}(undef, n_p)
    @inbounds for i in 1:n_p
        e = gs.people[i]
        pos, pd = get_components(world, e, (Pos, PersonData))
        if pd.jail > 0
            new_act[i] = false
        else
            C = 0; A = 1
            px = pos.x; py = pos.y
            for (dx, dy) in offs
                nx = mod1(px + dx, side); ny = mod1(py + dy, side)
                C += is_cop[nx, ny]
                A += is_act[nx, ny]
            end
            new_act[i] = (pd.hardship * (1.0 - leg) - pd.risk * (1.0 - exp(-2.3 * C / A))) > thr
        end
    end
    active_idx = Int[]
    @inbounds for i in 1:n_p
        e = gs.people[i]
        pos, pd = get_components(world, e, (Pos, PersonData))
        act = new_act[i]
        is_act[pos.x, pos.y] = act
        if act != pd.active
            set_components!(world, e, (PersonData(pd.risk, pd.hardship, act, pd.jail),))
        end
        if act; push!(active_idx, i); end
    end

    # 3. cops arrest random active people
    if !isempty(active_idx) && n_c > 0
        shuffle!(rng, active_idx)
        n_arr = min(n_c, length(active_idx))
        @inbounds for k in 1:n_arr
            i = active_idx[k]
            e = gs.people[i]
            pos, pd = get_components(world, e, (Pos, PersonData))
            is_act[pos.x, pos.y] = false
            set_components!(world, e, (PersonData(pd.risk, pd.hardship, false, rand(rng, 1:gs.max_jail)),))
        end
    end

    # 4. decrement jail
    @inbounds for i in 1:n_p
        e = gs.people[i]
        pd, = get_components(world, e, (PersonData,))
        if pd.jail > 0
            set_components!(world, e, (PersonData(pd.risk, pd.hardship, pd.active, pd.jail - 1),))
        end
    end
end

function step!(world::World, rng, n::Int = 1)
    for _ in 1:n
        rebellion_step!(world, rng)
    end
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Rebellion,small,Ark.jl", rng -> step!(rebellion_model(rng, 30, 4), rng, 100))
bench("Rebellion,large,Ark.jl", rng -> step!(rebellion_model(rng, 50, 4), rng, 150))
