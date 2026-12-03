open System.IO

let steps = ['o'; 'y'; 'g'; 'b'; 'v'; 'r']
let path = seq { while true do yield! steps }

let input =
    File.ReadAllText "input.txt"
    |> _.Trim()
    |> Array.ofSeq 

let getNextStep (counts, currentPath) i =
    let index = currentPath |> Seq.findIndex (fun x -> x = i) |> (+) 1

    ( counts |> Seq.append [index],
      currentPath |> Seq.removeManyAt 0 (index) )

// Part 1
input
|> Array.fold getNextStep ( [0], path )
|> fst
|> Seq.sum
|> printfn  "The result for part 1 is: %i"

// Part 2
// If it's dumb and it works, it's not dumb
input
|> Array.sortByDescending (fun i -> steps |> List.findIndex (fun s -> s = i))
|> Array.fold getNextStep ( [0], path )
|> fst
|> Seq.sum
|> printfn  "The result for part 2 is: %i"
