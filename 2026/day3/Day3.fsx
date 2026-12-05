// --- Day 3: Foggy Forest ---
// The train comes to a stop in a large, misty forest. The Elves are here for petrichor, and they need the highest quality petrichor possible. The best petrichor comes from natural forests, but the Elves are having trouble remembering whether this part of the forest is natural or artificial.

// The local afforestation protocols call for trees in artificial forests to be somewhat evenly spaced, causing them to sometimes appear in predictable arrangements. Even if the forest has been left unattended for a while, these predictable arrangements can sometimes still be detected.

// That's where you come in. The Elves hand you a map of all of the trees in the area (your puzzle input).

// The map is a grid where each position either contains a tree (#) or just ground (.). Your job is to count the number of times that four trees occur exactly at the four corners of a grid-aligned square.

// For example, each of these small maps contains one square:

// #...#
// .....
// .....
// .....
// #...#
// .#..#
// .....
// .....
// .#..#
// .....
// .....
// .....
// .##..
// .##..
// .....
// #.###
// .##.#
// ##.##
// .#.#.
// .##.#
// These maps each contain two squares:

// #..#
// .##.
// .##.
// #..#
// #...#
// .....
// ..#.#
// .....
// #.#.#
// #...#..
// .......
// ..#...#
// .......
// #...#..
// .......
// ..#...#
// .##..
// .##.#
// .....
// #.##.
// ..##.
// This map contains 5 squares (four small and one large):

// #.#.#
// .....
// #.#.#
// .....
// #.#.#
// This map contains 30 squares:

// #####
// #####
// #####
// #####
// #####
// Analyze your map of all the trees in the area. How many squares does the map contain?

open System.IO

type Cell =
    | Tree
    | Ground

let parseCell c =
    match c with
    | '#' -> Tree
    | '.' -> Ground
    | _ -> failwith "Invalid cell character"

let parseMap map =
    map
    |> Array.map (fun row -> row |> Seq.map parseCell |> Seq.toArray)

let tryGet map (row, col) =
    if row < 0 || row >= Array.length map || col < 0 || col >= Array.length map.[0] then None
    else Some map.[row].[col]

let findSquares (map: Cell[][]) (row, col) =
    seq {
        // go east until we reach the edge, for each other tree we encounter, check if it makes a square
        for i = 1 to Array.length map[0] - col - 1 do
            match tryGet map (row, col + i) with
            | Some Tree -> 
                match tryGet map (row + i, col), tryGet map (row + i, col + i) with
                | Some Tree, Some Tree -> yield row, col, i
                | _ -> ()
            | _ -> ()
    }

let getSquares (map: Cell[][]) =
    seq {
        for x = 0 to Array.length map - 1 do
            for y = 0 to Array.length map.[0] - 1 do
                let c = tryGet map (x, y)
                match c with
                | Some Tree -> yield! findSquares map (x, y)
                | _ -> ()
    }

let test1() =
    [|
        "#.#.#" 
        "....." 
        "#.#.#" 
        "....." 
        "#.#.#"
    |]
    |> parseMap
    |> getSquares
    |> Seq.toArray
    |> Seq.length

let test3() =
    [|
        "#####" 
        "#####" 
        "#####" 
        "#####" 
        "#####"
    |]
    |> parseMap
    |> getSquares
    |> Seq.toArray
    |> Seq.length

let data() =
    File.ReadAllLines(Path.Combine(__SOURCE_DIRECTORY__, "Day3.txt"))
    |> parseMap

let part1() =
    data()
    |> getSquares
    |> Seq.toArray
    |> Seq.length

// --- Part Two ---
// As you're finishing your analysis, one of the Elves points out that the local afforestation protocols don't actually require that the trees be planted in a grid-aligned way. The resulting squares might be rotated!

// Your job is once again to count squares, but now, you'll need to include squares at any rotation. For example, these maps each contain one square:

// #...#
// .....
// .....
// .....
// #...#
// .#...
// ....#
// .....
// #....
// ...#.
// ..#..
// .....
// #...#
// .....
// ..#..
// ....#..
// .......
// #......
// .......
// ......#
// .......
// ..#....
// These maps each contain 6 squares (four small squares, a medium square, and a large square):

// #..#..#
// .......
// .......
// #..#..#
// .......
// .......
// #..#..#
// ..#....
// ....#..
// .#....#
// ...#...
// #....#.
// ..#....
// ....#..
// This map contains 5 squares:

// #.###
// .##.#
// ##.##
// .#.#.
// .##.#
// This map contains 196 squares:

// #######
// #######
// #######
// #######
// #######
// #######
// #######
// Analyze your map again. Allowing for rotated squares, how many squares does the map contain?

let findAllTreeLocations map =
    map
    |> Array.mapi (fun x row ->
        row
        |> Array.mapi (fun y cell ->
            match cell with
            | Tree -> Some (x, y)
            | _ -> None
        )
    )
    |> Array.collect id
    |> Array.choose id
    |> Set.ofSeq

let treeLocations() = 
    data()
    |> findAllTreeLocations

let squares treeLocations = 
    seq {
        for a in treeLocations do
            for b in treeLocations do
                if a <> b then
                    let ax, ay = a
                    let bx, by = b
                    let dx = bx - ax
                    let dy = by - ay
                    let perpendicularDx = -dy
                    let perpendicularDy = dx
                    let cx = ax + perpendicularDx
                    let cy = ay + perpendicularDy
                    let dx = bx + perpendicularDx
                    let dy = by + perpendicularDy
                    if Set.contains (cx, cy) treeLocations && Set.contains (dx, dy) treeLocations then
                        yield (cx, cy), (dx, dy)
    }

let part2Test1() =
    [|
        "#######"
        "#######"
        "#######"
        "#######"
        "#######"
        "#######"
        "#######"
    |]
    |> parseMap
    |> findAllTreeLocations
    |> squares
    |> Seq.length
    |> fun x -> x / 4

let part2() =
    treeLocations()
    |> squares
    |> Seq.length
    |> fun x -> x / 4
    