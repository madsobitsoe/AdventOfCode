open System.IO

let readFile path =
    File.ReadAllLines path
    |> Array.toList
    |> List.filter ((<>) "")
    |> List.map int

let data = readFile "input.txt"

// Part 1
data
|> List.countBy id
|> List.sortByDescending snd
|> List.take 3
|> List.map fst
|> List.reduce (*)
|> printfn "Part 1: %d"

// Part 2
data
|> List.countBy id
|> List.sortBy snd
|> List.take 3
|> List.map fst
|> List.reduce (*)
|> printfn "Part 2: %d"
