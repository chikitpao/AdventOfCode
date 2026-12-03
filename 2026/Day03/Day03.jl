""" AoC 2026 Day 03: Foggy Forest
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day03.jl

    Outputs:
    Question 1: How many squares does the map contain?
    Answer: 364
    Question 2: Allowing for rotated squares, how many squares does the map contain?
    Answer: 1594
      0.135121 seconds (3.15 M allocations: 128.334 MiB, 31.33% gc time, 4.38% compilation time)
"""

using Combinatorics

const TREE::Char = '#'

function part1(lines::Vector{String}, row_count::Int, column_count::Int)::Int64
    result::Int64 = 0
    for row ∈ 1:(row_count-1)
        for column ∈ 1:(column_count-1)
            if lines[row][column] != TREE
                continue
            end
            max_offset = min(row_count - row, column_count - column)
            for offset ∈ 1:max_offset
                if lines[row+offset][column] != TREE
                    continue
                elseif lines[row][column+offset] != TREE
                    continue
                elseif lines[row+offset][column+offset] != TREE
                    continue
                else
                    result += 1
                end
            end
        end
    end
    return result
end

function part2(lines::Vector{String}, row_count::Int, column_count::Int)::Int64
    result::Int64 = 0
    trees = Set{Tuple{Int64,Int64}}()
    # Collect tree coordinates
    for row ∈ 1:row_count
        for column ∈ 1:column_count
            if lines[row][column] == TREE
                push!(trees, (row, column))
            end
        end
    end
    for line ∈ combinations(collect(trees), 2)
        A = line[1]
        B = line[2]
        delta_row = B[1] - A[1]
        delta_column = B[2] - A[2]
        # clockwise 90°: column => row, row => -column
        C = (A[1] + delta_column, A[2] - delta_row)
        D = (B[1] + delta_column, B[2] - delta_row)
        if C ∈ trees && D ∈ trees
            result += 1
        end
        # counterclockwise 90°: column => -row, row => column
        C = (A[1] - delta_column, A[2] + delta_row)
        D = (B[1] - delta_column, B[2] + delta_row)
        if C ∈ trees && D ∈ trees
            result += 1
        end
    end

    # Divide result by 4 since result was incremented by each side of square.
    @assert result % 4 == 0
    return result ÷ 4
end


function main()
    lines = readlines(("input.txt"))
    row_count = length(lines)
    column_count = length(lines[1])

    println("Question 1: How many squares does the map contain?")
    println("Answer: $(part1(lines, row_count, column_count))")
    println("Question 2: Allowing for rotated squares, how many squares does the map contain?")
    println("Answer: $(part2(lines, row_count, column_count))")
end

@time main()
