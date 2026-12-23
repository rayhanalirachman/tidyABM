using Ark, Random

# Forest Fire percolation (von Neumann-4 bounded grid, density 0.60, left-edge ignition)
struct CellState
    s::Int # 0 empty, 1 tree, 2 burning, 3 burnt
end

struct ForestGrid
    w::Int
    grid::Matrix{Int}
    ents::Matrix{Entity}
end

function fire_model(rng, w::Int)
    world = World(CellState)
    grid = zeros(Int, w, w)
    ents = Matrix{Entity}(undef, w, w)
    @inbounds for y in 1:w, x in 1:w
        st = rand(rng) < 0.60 ? (x == 1 ? 2 : 1) : 0
        grid[x, y] = st
        ents[x, y] = new_entity!(world, (CellState(st),))
    end
    add_resource!(world, ForestGrid(w, grid, ents))
    return world
end

function run_fire(rng, w::Int)
    world = fire_model(rng, w)
    fg = get_resource(world, ForestGrid)
    g = fg.grid; ents = fg.ents
    front = Tuple{Int, Int}[]
    next_front = Tuple{Int, Int}[]
    @inbounds for y in 1:w
        if g[1, y] == 2
            push!(front, (1, y))
        end
    end
    @inbounds for _ in 1:400
        isempty(front) && break
        empty!(next_front)
        for (x, y) in front
            g[x, y] = 3
            set_components!(world, ents[x, y], (CellState(3),))
            if x > 1 && g[x - 1, y] == 1; g[x - 1, y] = 2; set_components!(world, ents[x - 1, y], (CellState(2),)); push!(next_front, (x - 1, y)); end
            if x < w && g[x + 1, y] == 1; g[x + 1, y] = 2; set_components!(world, ents[x + 1, y], (CellState(2),)); push!(next_front, (x + 1, y)); end
            if y > 1 && g[x, y - 1] == 1; g[x, y - 1] = 2; set_components!(world, ents[x, y - 1], (CellState(2),)); push!(next_front, (x, y - 1)); end
            if y < w && g[x, y + 1] == 1; g[x, y + 1] = 2; set_components!(world, ents[x, y + 1], (CellState(2),)); push!(next_front, (x, y + 1)); end
        end
        front, next_front = next_front, front
    end
    return world
end

include(joinpath(@__DIR__, "..", "bench.jl"))
bench("Fire,small,Ark.jl", rng -> run_fire(rng, 50))
bench("Fire,large,Ark.jl", rng -> run_fire(rng, 100))
