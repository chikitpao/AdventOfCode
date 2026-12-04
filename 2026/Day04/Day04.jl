""" AoC 2026 Day 04: Perilous Pier
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day04.jl

    Outputs:
    Question 1: What is the total number of required instructions?
    Answer: 8001
    Question 2: What is the fewest number of instructions required to reprint the single giant barcode?
    Answer: 1597
      0.026014 seconds (62.71 k allocations: 24.145 MiB, 21.33% compilation time)
"""

function get_instruction_length(line::String)::Int64
    # Special cases:
    # - All '?' => 1 instruction
    # - Only one color => 1 instruction
    # - Number of colors equals to length => <length> instructions
    #
    # Except for the empty case, the minimum instruction count is the number of 
    # different colors.
    colors = Set{Char}()
    for char ∈ line
        if char != '?'
            push!(colors, char)
        end
    end

    len = length(colors)
    if len <= 1
        return 1
    end
    if len == length(line)
        return len
    end
    for i ∈ len:(length(line)-1)
        has_collision = false
        dict = Dict{Int64, Char}()
        for (index, char) = enumerate(line)
            if char != '?'
                pos = index % i
                if pos == 0
                    pos = i
                end
                if !haskey(dict, pos)
                    dict[pos] = char
                elseif dict[pos] != char
                    has_collision = true
                    break
                end
            end
        end
        if !has_collision
            return i
        end
    end
    return length(line)
end

function main()
    lines = readlines(("input.txt"))

    println("Question 1: What is the total number of required instructions?")
    answer1 = 0
    for line ∈ lines
        answer1 += get_instruction_length(line)
    end
    println("Answer: $answer1")

    println("Question 2: What is the fewest number of instructions required to reprint the single giant barcode?")
    real_barcode = join(lines, "")
    println("Answer: $(get_instruction_length(real_barcode))")
end

@time main()
