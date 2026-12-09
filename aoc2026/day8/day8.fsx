open System.IO

let explode (s:string) = [for c in s do yield c]


let readFile path =
    File.ReadAllLines path
    |> Array.map (fun (s:string) -> s.Split ": " |> fun (x:string[]) -> x.[1])
    |> fun (x:string[]) -> x.[0] |> explode, x.[1] |> int64, x.[2] |> int64


let data = readFile "input.txt"
//let data = readFile "test.txt"


(* Very naive way of solving part 1 *)
// let rec f n (xs, ps : int64,  pl : int64) =
//     if List.length xs >= (int ps) + (int pl) then List.skip ((int ps) - 1) xs |> List.take (int pl)
//     else
//         let next = List.skip (n-1) xs |> List.take n
//         let xs' = List.rev next |> List.append xs
//         f (n+1) (xs', ps, pl)

// f 1 data
// |> List.map string
// |> List.reduce (+)
// |> printfn "Part 1: %s"



let triangleRoot (extIndex : int64) =
    let d = double extIndex
    let root = ((sqrt (8.0 * d + 1.0) - 1.0) / 2.0) |> ceil |> int64
    root

let triangleFormula (n:int64) = n * (n + 1L) / 2L


let rec getChar (seed : char list) (idx : int64) =
    let seedLen = List.length seed |> int64
    if idx <= seedLen then seed.[(int idx) - 1]
    else
        let b = (((sqrt (8.0 * (idx - seedLen |> double) + 1.0)) - 1.0) / 2.0) |> ceil |> int64
        let length = seedLen + b * (b + 1L) / 2L
        let copiedFrom = b + length - idx
        getChar seed copiedFrom



let seed,ps,pl = data
let getChar' = getChar seed
[ps .. ps + pl - 1L]
|> List.map getChar'
|> List.map string
|> List.reduce (+)
|> printfn "Part 1: %s"

let p2ps = ps + 100000000000000L
[p2ps .. p2ps + pl - 1L]
|> List.map (getChar seed)
|> List.map string
|> List.reduce (+)
|> printfn "Part 2: %s"
