""" AoC 2026 Day 07: Lava Flows
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day07.jl

    Outputs:
    Question 1: What are the coordinates of the SHOVEL?
    Answer: 10827,17550
      0.188114 seconds (181.50 k allocations: 9.168 MiB, 94.44% compilation time)
"""

using Printf

const SHOVEL = "SHOVEL"

struct Pos
    row::Int64
    col::Int64
end

struct RelativePosition
    obj::String
    relative_position::Pos
    relative_obj::String
end

struct BetweenPosition
    obj::String
    between1::String
    between2::String
end

mutable struct Hints
    positions::Dict{String,Pos}
    relative_positions::Dict{String,RelativePosition}
    between_positions::Dict{String,BetweenPosition}
end

function parse_input(file_name::String)::Hints
    result = Hints(Dict(), Dict(), Dict())
    # Example input lines:
    # A is at 10606,13707
    # B is +17,-161 from A
    # SHOVEL is between F and C
    for line ∈ eachline(file_name)
        m = match(r"(?<obj>\w+) is at (?<row>[+-]?[0-9]+),(?<col>[+-]?[0-9]+)", line)
        if m !== nothing
            row = parse(Int64, m[:row])
            col = parse(Int64, m[:col])
            result.positions[m[:obj]] = Pos(row, col)
            continue
        end
        m = match(r"(?<obj>\w+) is (?<row>[+-]?[0-9]+),(?<col>[+-]?[0-9]+) from (?<relobj>\w+)", line)
        if m !== nothing
            row = parse(Int64, m[:row])
            col = parse(Int64, m[:col])
            result.relative_positions[m[:obj]] = RelativePosition(m[:obj], Pos(row, col), m[:relobj])
            continue
        end
        m = match(r"(?<obj>\w+) is between (?<between1>\w+) and (?<between2>\w+)", line)
        if m !== nothing
            result.between_positions[m[:obj]] = BetweenPosition(m[:obj],m[:between1],m[:between2])
            continue
        end
    end
    return result
end

function add(lhs::Pos, rhs::Pos)::Pos
    return Pos(lhs.row + rhs.row, lhs.col + rhs.col)
end

function between(lhs::Pos, rhs::Pos)::Pos
    return Pos((lhs.row + rhs.row) ÷ 2, (lhs.col + rhs.col) ÷ 2)
end

function evaluate(hints)::Bool
    while true
        has_new_position = false
        for (rp_key, rp) ∈ hints.relative_positions
            if haskey(hints.positions, rp.relative_obj)
                relative_obj_pos = hints.positions[rp.relative_obj]
                hints.positions[rp.obj] = add(rp.relative_position, relative_obj_pos)
                delete!(hints.relative_positions, rp_key)
                has_new_position = true
            end
        end
        for (bp_key, bp) ∈ hints.between_positions
            if haskey(hints.positions, bp.between1) && haskey(hints.positions, bp.between2)
                between1_pos = hints.positions[bp.between1]
                between2_pos = hints.positions[bp.between2]
                hints.positions[bp.obj] = between(between1_pos, between2_pos)
                delete!(hints.between_positions, bp_key)
                has_new_position = true
            end
        end
        if !has_new_position
            break
        end
    end
    return haskey(hints.positions, SHOVEL)
end

function main()
    hints = parse_input("input.txt")
    ok = evaluate(hints)
    @assert ok

    println("Question 1: What are the coordinates of the SHOVEL?")
    shovel = hints.positions[SHOVEL]
    @printf("Answer: %d,%d\n", shovel.row, shovel.col)
end

@time main()
