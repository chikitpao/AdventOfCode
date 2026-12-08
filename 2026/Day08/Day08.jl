""" AoC 2026 Day 08: Word Pass
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day08.jl

    Outputs:
    Question 1: What is the password?
    Answer: jgbgqwfjgqnkfwbg
    Question 2: What is the new password?
    Answer: kfjqgbwnkffwqgbw
      0.026266 seconds (6.84 k allocations: 393.102 KiB, 92.05% compilation time)
"""
function part1(seed::String, password_start::Int64, password_length::Int64)::String
    s = seed
    required_length = password_start + password_length - 1
    i = 1
    while length(s) < required_length
        s = s * s[i+i-1:-1:i]
        i += 1
    end
    return s[password_start:password_start+password_length-1]
end

function get_password_length(l::Int64, step::Int64)::Int64
    return l + step * (step + 1) ÷ 2
end

function get_required_steps(l::Int64, total::Int64)::Int64
    return convert(Int64, ceil((-1.0 + sqrt(1.0 + 8.0 * convert(Float64, total - l))) / 2.0))
end

function f(l::Int64, position::Int64)::Int64
    if position <= l
        return position
    end
    step = get_required_steps(l, position)
    offset = get_password_length(l, step) - position
    return f(l, step + offset)
end

function part2(seed::String, password_start::Int64, password_length::Int64)::String
    l = length(seed)
    # Length at step 0 = l
    # Length at step 1 = l + 1
    # Length at step 2 = l + (1 + 2)
    # Length at step n = l + (1 + ... + n) = l + n * (n + 1) ÷ 2
    #
    # Find smallest n with l + n * (n + 1) ÷ 2 >= (password_start + password_length - 1)
    # => n^2 + n - 2 * (password_start + password_length - 1 - l) >= 0
    # => n >= (-1 + sqrt(1 + 8 * (password_start + password_length - 1 - l))) / 2
    #
    positions = [x + password_start - 1 for x ∈ 1:password_length]
    n = get_required_steps(l, positions[end])
    @assert(get_password_length(l, n) >= positions[end])
    @assert(get_password_length(l, n - 1) < positions[1])
    return join([seed[f(l, x)] for x ∈ positions], "")
end

function main()
    lines = readlines("input.txt")
    seed = String(split(lines[1], ": ")[2])
    password_start = parse(Int64, split(lines[2], ": ")[2])
    password_length = parse(Int64, split(lines[3], ": ")[2])
    
    println("Question 1: What is the password?")
    println("Answer: $(part1(seed, password_start, password_length))")
    println("Question 2: What is the new password?")
    println("Answer: $(part2(seed, password_start+100000000000000, password_length))")
end

@time main()
