module aoc.Day5

open System

type Op =
    | Append of string 
    | Multiply of int64
    | Divide of int64
    | Replace of char*char 
    | Oct
    | Backspace

let parseItem (item:string) =
    let item = item.Substring 1
    let item = item.Remove (item.Length - 1)
    match item with
    | "bksp" -> Backspace
    | "oct" -> Oct
    | item when item.Contains "->" ->
        Replace (item[0],item[3])
    | item when item[0] = '/' ->
        item.Substring 1 |> int64 |> Divide
    | item when item[0] = '*' ->
        item.Substring 1 |> int64 |> Multiply
    | _ ->
        item |> Append
        
let parse (lines: string array) =
    lines[0].Split " " |> Array.map parseItem 

let apply (value:string) (op:Op) =
    let originalValue = value 
    let value =
        match op with
        | Backspace ->
            let value = value.Remove (value.Length - 1)
            if value = "" then "0" else value 
        | Append s ->
            if value = "0" then s
            else String.Concat([|value;s|])
        | Multiply i ->
            let value = value |> int64
            value * i |> string 
        | Divide i ->
            let value = value |> int64
            value / i |> string 
        | Replace(o, n) ->
            value.Replace (o,n)
        | Oct ->
            Convert.ToString(value |> int64,8)
    if value.Length > 4 then originalValue else value 

let rec solve3 (ops:Set<Op>) (steps:int) (values:Set<string>):Set<string> =
    if steps = 0 then values
    else
        let applied = values
                      |> Set.map (fun v -> ops |> Set.map (fun o -> apply v o)) 
                      |> Set.unionMany
        let values = Set.union values applied
        solve3 ops (steps-1) values 

let rec solveAll (ops:Set<Op>) (values:Set<string>):Set<string> =
    printfn $"solve values.Count:{values.Count}"
    let applied = values
                  |> Set.map (fun v -> ops |> Set.map (fun o -> apply v o)) 
                  |> Set.unionMany
    let newValues = Set.union values applied
    if newValues = values then values
    else solveAll ops newValues 

let task1 (ops:Set<Op>)=
    let solutions = solve3 ops 3 (Set.ofList ["0"])
    let answer1 = solutions |> Set.map int64 |> Set.toList |> List.reduce (+)
    printfn $"Answer 1: {answer1}"

let task2 (ops:Set<Op>)=
    let solutions = solveAll ops (Set.ofList ["0"])
    let answer1 = solutions |> Set.map int64 |> Set.toList |> List.reduce (+)
    printfn $"Answer 2: {answer1}"

let tasks (lines: string array) =
    let ops = parse lines |> Set.ofArray
    task1 ops
    task2 ops 
   
