""" AoC 2026 Day 05: Rhythmic Factory
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day05.jl

    Outputs:
    Question 1: What is the sum of every number reachable in at most three button presses?
    Answer: 23055
    Question 2: What is the sum of every number reachable in any number of button presses?
    Answer: 38595490
      0.288455 seconds (2.36 M allocations: 69.710 MiB, 13.28% gc time, 43.30% compilation time)
"""

struct ButtonValue
    operand::Int64
end
function press(button::ButtonValue, number::Int64)
    return number * 10 + button.operand
end
struct ButtonMultiply
    operand::Int64
end
function press(button::ButtonMultiply, number::Int64)
    return number * button.operand
end
struct ButtonDivide
    operand::Int64
end
function press(button::ButtonDivide, number::Int64)
    return number ÷ button.operand
end

struct ButtonReplace
    operand1::Char
    operand2::Char
end
ButtonReplace(op1::Int64, op2::Int64) = ButtonReplace(string(op1)[1], string(op2)[1])
function press(button::ButtonReplace, number::Int64)
    new_number_chars = []
    for c ∈ string(number)
        push!(new_number_chars, ((c == button.operand1) ? button.operand2 : c))
    end
    return parse(Int, join(new_number_chars, ""))
end

struct ButtonOct
end
function press(button::ButtonOct, number::Int64)
    # Manual says that oct exist, but somehow it is not defined?
    # ERROR: LoadError: UndefVarError: `oct` not defined in `Main`
    # return parse(Int, oct(number))
    return parse(Int, string(number, base=8))
end

struct ButtonBksp
end
function press(button::ButtonBksp, number::Int64)
    return number ÷ 10
end

function parse_input(line::String)::Vector
    result = Vector()
    for button_string = split(line)
        if button_string == "[oct]"
            push!(result, ButtonOct())
        elseif button_string == "[bksp]"
            push!(result, ButtonBksp())
        else
            m = match(r"\[(\d+)\]", button_string)
            if m !== nothing
                push!(result, ButtonValue(parse(Int, m[1])))
                continue
            end
            m = match(r"\[\*(\d+)\]", button_string)
            if m !== nothing
                push!(result, ButtonMultiply(parse(Int, m[1])))
                continue
            end
            m = match(r"\[/(\d+)\]", button_string)
            if m !== nothing
                push!(result, ButtonDivide(parse(Int, m[1])))
                continue
            end
            m = match(r"\[(\d+)->(\d+)\]", button_string)
            if m !== nothing
                push!(result, ButtonReplace(parse(Int, m[1]), parse(Int, m[2])))
                continue
            end
            error("Failed to parse button: " * button_string)
        end
    end
    return result
end

function part1(buttons::Vector)::Int64
    number_sets = Vector{Set{Int64}}()
    
    # A set with only number 0
    s = Set{Int64}()
    push!(s, 0)
    push!(number_sets, s)

    for i ∈ 1:3
        new_set = Set{Int64}()
        for number ∈ number_sets[end]
            for button ∈ buttons
                push!(new_set, press(button, number))
            end
        end
        push!(number_sets, new_set)
    end

    result_set = Set{Int64}()
    for s ∈ number_sets
        union!(result_set, s)
    end
    return sum(collect(result_set))
end

function part2(buttons::Vector)::Int64
    # For part 2, this set will have at most two number_sets: 
    # The last set contains possible numbers from the last inputs.
    # The set before it (if any) are numbers from older inputs.
    number_sets = Vector{Set{Int64}}()
    
    # A set with only number 0
    zero_set = Set{Int64}()
    push!(zero_set, 0)
    push!(number_sets, zero_set)

    while true
        new_set = Set{Int64}()
        has_new_input = false
        for number ∈ number_sets[end]
            for button ∈ buttons
                new_number = press(button, number)
                if new_number > 9999
                    continue
                end
                push!(new_set, new_number)
                if has_new_input
                    continue
                end
                if all(x -> new_number ∉ x, number_sets)
                    has_new_input = true
                end
            end
        end
        if !has_new_input
            break
        end
        @assert length(number_sets) <= 2
        if length(number_sets) > 1
            union!(number_sets[1], number_sets[2])
            pop!(number_sets)
        end
        push!(number_sets, new_set)
    end

    result_set = Set{Int64}()
    for s ∈ number_sets
        union!(result_set, s)
    end
    return sum(collect(result_set))
end

function main()
    buttons = parse_input(readline("input.txt"))

    println("Question 1: What is the sum of every number reachable in at most three button presses?")
    println("Answer: $(part1(buttons))")
    println("Question 2: What is the sum of every number reachable in any number of button presses?")
    println("Answer: $(part2(buttons))")
end

@time main()
