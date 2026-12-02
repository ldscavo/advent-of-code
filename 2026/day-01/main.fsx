open System.IO

let ids =
    File.ReadAllLines "input.txt" |> Array.map int

ids
|> Array.countBy id
|> Array.sortByDescending snd
|> Array.take 3
|> Array.map fst
|> Array.fold (*) 1
|> printfn  "The answer to part 1 is: %i"

ids
|> Array.countBy id
|> Array.sortBy snd
|> Array.take 3
|> Array.map fst
|> Array.fold (*) 1
|> printfn  "The answer to part 2 is: %i"
