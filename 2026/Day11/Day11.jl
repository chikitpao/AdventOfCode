""" AoC 2026 Day 11: Sprawling Warehouse
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day11.jl

    Outputs:
    Question 1: What location ID does the logistics software report for item number 2026?
    Answer: 144239902
      0.039232 seconds (21.35 k allocations: 1.098 MiB, 97.16% compilation time)
"""

struct Instruction
    operand1::String
    operator::Char
    operand2::String
    comparator::Char
    operand4::String
end

function calculate(instruction::Instruction, acc::Int64)::Int64
    if instruction.comparator == '>' && acc <= parse(Int64, instruction.operand4)
        return acc
    elseif instruction.comparator == '<' && acc >= parse(Int64, instruction.operand4)
        return acc
    end

    if instruction.operand1 == "acc"
        if instruction.operator == '+'
            return acc + parse(Int64, instruction.operand2)
        else
            return acc - parse(Int64, instruction.operand2)
        end
    else
        if instruction.operator == '+'
            return parse(Int64, instruction.operand1) + acc
        else
            return parse(Int64, instruction.operand1) - acc
        end
    end
end

function parse_input(lines::Vector{String})::Vector{Instruction}
    instructions = Vector{Instruction}()
    for line ∈ lines
        splitted = split(line, " if ")
        len = length(splitted)
        
        @assert len ∈ (1, 2)
        m = match(r"acc = (?<operand1>(acc|[-]?[0-9]+)) (?<operator>[+-]?) (?<operand2>(acc|[-]?[0-9]+))", splitted[1])
        
        @assert m !== nothing
        operand1 = m[:operand1]
        operator = m[:operator][1]
        operand2 = m[:operand2]
        comparator = ' '
        operand4 = ""
        if len > 1
            m = match(r"acc (?<comparator>[\<\>]) (?<operand4>[-]?[0-9]+)", splitted[2])
            
            @assert m !== nothing
            comparator = m[:comparator][1]
            operand4 = m[:operand4]
        end
        push!(instructions, Instruction(operand1, operator, operand2, comparator, operand4))
    end
    return instructions
end

function part1(instructions::Vector{Instruction}, acc::Int64)::Int64
    local_acc = acc
    for instruction ∈ instructions
        local_acc = calculate(instruction, local_acc)
    end
    return local_acc
end

function main()
    instructions = parse_input(readlines("input.txt"))

    println("Question 1: What location ID does the logistics software report for item number 2026?")
    println("Answer: $(part1(instructions, 2026))")
end

@time main()
