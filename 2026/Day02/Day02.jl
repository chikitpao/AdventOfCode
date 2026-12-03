""" AoC 2026 Day 02: Fulminating Farmland
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day02.jl

    Outputs:
    Question 1: Starting at a red waypoint, what distance would the program cause the robot to travel?
    Answer: 3660
    Question 2: Starting at a red waypoint, what distance would the rearranged program cause the robot to travel?
    Answer: 6067
      0.012442 seconds (7.91 k allocations: 441.465 KiB, 88.78% compilation time)
"""

using DataStructures: DefaultDict

function get_steps(from::Int64, to::Int64)::Int64
    steps = to - from
    if steps < 1
        steps += 6
    end
    return steps
end

function part2(mapping::Dict, waypoints::String)::Int64
    # The longest distance would be using waypoints in the order r, v, b, g, y, and o.
    waypoint_dict = DefaultDict{Char, Int64}(0)
    steps = 0
    for char ∈ collect(waypoints)
        waypoint_dict[char] += 1
    end
    # My input only has five colors!
    colors = []
    for x ∈ waypoint_dict
        # Collect colors except the red color, since it needs special handling (1 -> 7).
        if x[1] != 'r'
            push!(colors, x[1])
        end
        # There are always 6 steps between the same colored waypoints.
        steps += (x[2] - 1) * 6
    end
    sort!(colors, by = x -> mapping[x], rev = true)
    pushfirst!(colors, 'r')
    for i in 1:(length(colors)-1)
        steps += get_steps(mapping[colors[i]], mapping[colors[i+1]])
    end
    return steps
end

function main()
    mapping = Dict('r' => 1, 'o' => 2, 'y' => 3, 'g' => 4, 'b' => 5, 'v' => 6)
    line = readline(("input.txt"))
    
    # Start with red waypoint
    waypoints = "r" * line
    
    println("Question 1: Starting at a red waypoint, what distance would the program cause the robot to travel?")
    answer1 = sum([get_steps(mapping[waypoints[i]], mapping[waypoints[i+1]]) for i ∈ 1:(length(waypoints)-1)])
    println("Answer: $answer1")
    
    println("Question 2: Starting at a red waypoint, what distance would the rearranged program cause the robot to travel?")
    println("Answer: $(part2(mapping, waypoints))")
end

@time main()
