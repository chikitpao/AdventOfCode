""" AoC 2026 Day 06: Obscured Airfield
    Author: Chi-Kit Pao

    Commands:
    julia --optimize=3 Day06.jl

    Outputs:
    Question 1: What is the ID of the light which is exactly in the middle of the grid?
    Answer: 1657
    Question 2: What are the coordinates of the light with ID 2026?
    Answer: 30,40
      0.047309 seconds (114.08 k allocations: 6.763 MiB, 92.47% compilation time)
"""

using Printf

function add_connection(dict::Dict{Int64,Set{Int64}}, light1::Int64, light2::Int64)
    if !haskey(dict, light1)
        dict[light1] = Set{Int64}()
    end
    push!(dict[light1], light2)
end

function parse_input(file_name::String)::Dict{Int64,Set{Int64}}
    result = Dict{Int64,Set{Int64}}()
    for line ∈ eachline(file_name)
        lhs, rhs = split(line, "-")
        key = parse(Int64, lhs)
        values = map(x -> parse(Int64, x), split(rhs, ","))
        for v ∈ values
            add_connection(result, key, v)
            add_connection(result, v, key)
        end
    end
    return result
end

mutable struct Light
    id::Int64
    east::Int64
    south::Int64
    west::Int64
    north::Int64
end
Light() = Light(-1, -1, -1, -1, -1)

function create_airfield(connections::Dict{Int64,Set{Int64}}, side_length::Int64, typed_ids::Vector{Set{Int64}})::Vector{Vector{Light}}
    airfield = Vector{Vector{Light}}()
    
    for i ∈ 1:side_length
        vec = Vector{Light}()
        for _ ∈ 1:side_length
            push!(vec, Light())
        end
        push!(airfield, vec)
    end

    airfield[1][1].id = collect(typed_ids[1])[1]
    airfield[1][1].east, airfield[1][1].south = collect(connections[airfield[1][1].id])
    for row ∈ 1:side_length
        for column ∈ 1:side_length
            if row == 1
                if column == 1
                    airfield[row][column+1].id = airfield[row][column].east
                    airfield[row][column+1].west = airfield[row][column].id
                    airfield[row+1][column].id = airfield[row][column].south
                    airfield[row+1][column].north = airfield[row][column].id
                elseif column == side_length
                    neighbors = setdiff(connections[airfield[row][column].id], [airfield[row][column].west])
                    airfield[row][column].south = collect(neighbors)[1]
                    airfield[row+1][column].id = airfield[row][column].south
                    airfield[row+1][column].north = airfield[row][column].id
                else
                    neighbors = setdiff(connections[airfield[row][column].id], [airfield[row][column].west])
                    airfield[row][column].east = collect(intersect(neighbors, union(typed_ids[1], typed_ids[2])))[1];
                    airfield[row][column+1].id = airfield[row][column].east
                    airfield[row][column+1].west = airfield[row][column].id
                    airfield[row][column].south = collect(intersect(neighbors, typed_ids[3]))[1]
                    airfield[row+1][column].id = airfield[row][column].south
                    airfield[row+1][column].north = airfield[row][column].id
                end
            elseif row == side_length
                if column == 1
                    neighbors = setdiff(connections[airfield[row][column].id], [airfield[row][column].north])
                    airfield[row][column].east = collect(neighbors)[1]
                    airfield[row][column+1].id = airfield[row][column].east
                    airfield[row][column+1].west = airfield[row][column].id
                elseif column == side_length
                    # do nothing
                else
                    neighbors = setdiff(connections[airfield[row][column].id], [airfield[row][column].north, airfield[row][column].west])
                    airfield[row][column].east = collect(neighbors)[1]
                    airfield[row][column+1].id = airfield[row][column].east
                    airfield[row][column+1].west = airfield[row][column].id
                end
            else
                if column == 1
                    neighbors = setdiff(connections[airfield[row][column].id], [airfield[row][column].north])
                    airfield[row][column].east = collect(intersect(neighbors, typed_ids[3]))[1];
                    airfield[row][column+1].id = airfield[row][column].east
                    airfield[row][column+1].west = airfield[row][column].id
                    airfield[row][column].south = collect(intersect(neighbors, union(typed_ids[1], typed_ids[2])))[1]
                    airfield[row+1][column].id = airfield[row][column].south
                    airfield[row+1][column].north = airfield[row][column].id
                elseif column == side_length
                    neighbors = setdiff(connections[airfield[row][column].id], [airfield[row][column].north, airfield[row][column].west])
                    airfield[row][column].south = collect(neighbors)[1]
                    airfield[row+1][column].id = airfield[row][column].south
                    airfield[row+1][column].north = airfield[row][column].id
                else
                    neighbors = setdiff(connections[airfield[row][column].id], [airfield[row][column].north, airfield[row][column].west, airfield[row][column+1].id])
                    airfield[row][column].east = airfield[row][column+1].id
                    airfield[row][column+1].west = airfield[row][column].id
                    airfield[row][column].south = collect(neighbors)[1]
                    airfield[row+1][column].id = airfield[row][column].south
                    airfield[row+1][column].north = airfield[row][column].id
                end
            end
        end
    end

    return airfield
end

# Get the coordinates of the specified ID.
# REMARK: Not necessarily the correct coordinates, but with the assumed upper-left corner and orientation.
function get_coordinates(airfield::Vector{Vector{Light}}, side_length::Int64, id::Int64)::Tuple{Int64,Int64}
    for row ∈ 1:side_length
        for column ∈ 1:side_length
            if airfield[row][column].id == id
                return (row, column)
            end
        end
    end
    return (-1, -1)
end

function rotate90(middle_index::Int64, coordinates::Tuple{Int64,Int64})::Tuple{Int64,Int64}
    return (middle_index + (coordinates[2] - middle_index), middle_index - (coordinates[1] - middle_index))
end

function rotate180(middle_index::Int64, coordinates::Tuple{Int64,Int64})::Tuple{Int64,Int64}
    return rotate90(middle_index, rotate90(middle_index, coordinates))
end

function rotate270(middle_index::Int64, coordinates::Tuple{Int64,Int64})::Tuple{Int64,Int64}
    return rotate90(middle_index, rotate180(middle_index, coordinates))
end
function mirror(middle_index::Int64, coordinates::Tuple{Int64,Int64})::Tuple{Int64,Int64}
    return (middle_index + (middle_index - coordinates[1]), coordinates[2])
end

function part2(airfield::Vector{Vector{Light}}, side_length::Int64)::String
    middle_index = (side_length + 1) ÷ 2
    correct_coordinates = [(47, 30), (29, 59), (56, 35)]
    assumed_coordinates = Vector{Tuple{Int64, Int64}}()
    push!(assumed_coordinates, get_coordinates(airfield, side_length, 1))
    push!(assumed_coordinates, get_coordinates(airfield, side_length, 2))
    push!(assumed_coordinates, get_coordinates(airfield, side_length, 3))
    assumed_coordinates_2026 = get_coordinates(airfield, side_length, 2026)

    ## Delta of correct coordinates
    # Between point 1 and point 2
    dc12 = (correct_coordinates[2][1]-correct_coordinates[1][1],correct_coordinates[2][2]-correct_coordinates[1][2])
    # Between point 2 and point 3
    dc23 = (correct_coordinates[3][1]-correct_coordinates[2][1],correct_coordinates[3][2]-correct_coordinates[2][2])
    # Between point 1 and point 3
    dc13 = (correct_coordinates[3][1]-correct_coordinates[1][1],correct_coordinates[3][2]-correct_coordinates[1][2])

    transformations = [
        t -> t,
        t -> rotate90(middle_index, t),
        t -> rotate180(middle_index, t),
        t -> rotate270(middle_index, t),
        t -> mirror(middle_index, t),
        t -> mirror(middle_index,rotate90(middle_index, t)),
        t -> mirror(middle_index,rotate180(middle_index, t)),
        t -> mirror(middle_index,rotate270(middle_index, t)),
    ]
    for transformation ∈ transformations
        transformated_coordinates = map(transformation, assumed_coordinates)
        ## Delta of transformated assumed coordinates
        # Between point 1 and point 2
        dt12 = (transformated_coordinates[2][1]-transformated_coordinates[1][1], transformated_coordinates[2][2]-transformated_coordinates[1][2])
        # Between point 2 and point 3
        dt23 = (transformated_coordinates[3][1]-transformated_coordinates[2][1],transformated_coordinates[3][2]-transformated_coordinates[2][2])
        # Between point 1 and point 3
        dt13 = (transformated_coordinates[3][1]-transformated_coordinates[1][1],transformated_coordinates[3][2]-transformated_coordinates[1][2])
        if (dt12, dt23, dt13) == (dc12, dc23, dc13)
            coordinates = transformation(assumed_coordinates_2026)
            delta_row = correct_coordinates[1][1] - transformated_coordinates[1][1]
            delta_column = correct_coordinates[1][2] - transformated_coordinates[1][2]
            return @sprintf("%d,%d", coordinates[1] + delta_row, coordinates[2] + delta_column)
        end
    end
    return @sprintf("%d,%d", -1, -1)
end

function main()
    connections = parse_input("input.txt")
    side_length = isqrt(length(connections))
    @assert side_length^2 == length(connections)
    
    # corners, edges, inside lights
    typed_ids = [Set{Int64}(), Set{Int64}(), Set{Int64}()]
    for entry ∈ connections
        len = length(entry[2])
        @assert (len >= 2 && len <= 4)
        if len == 2
            push!(typed_ids[1], entry[1])
        elseif len == 3
            push!(typed_ids[2], entry[1])
        else
            push!(typed_ids[3], entry[1])
        end
    end

    airfield = create_airfield(connections, side_length, typed_ids)

    println("Question 1: What is the ID of the light which is exactly in the middle of the grid?")
    @assert side_length % 2 == 1
    middle_index = (side_length + 1) ÷ 2
    println("Answer: $(airfield[middle_index][middle_index].id)")
    println("Question 2: What are the coordinates of the light with ID 2026?")
    println("Answer: $(part2(airfield, side_length))")
end

@time main()
