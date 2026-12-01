""" AoC 2020 Day 01: Dusty Shed
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day01.jl

    Outputs:
    Question 1: What do you get if you multiply together the three IDs which appear most often?
    Answer: 164978112
    Question 2: What do you get if you multiply together the three IDs which appear least often?
    Answer: 115458408
      0.006863 seconds (7.79 k allocations: 482.945 KiB, 77.30% compilation time)
"""

using DataStructures: DefaultDict

function main()
    numberdict = DefaultDict{Int64, Int64}(0)
    for line ∈ eachline(("input.txt"))
        numberdict[parse(Int64, line)] += 1
    end
    numberlist = sort(collect(numberdict), by = x -> x[2], rev = true)
    
    println("Question 1: What do you get if you multiply together the three IDs which appear most often?")
    answer1 = prod([x[1] for x in numberlist[1:3]])
    println("Answer: $answer1")
    println("Question 2: What do you get if you multiply together the three IDs which appear least often?")
    answer2 = prod([x[1] for x in numberlist[end-2:end]])
    println("Answer: $answer2")
end

@time main()
