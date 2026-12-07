module aoc.Day7

open System.Linq

type Item = Item of string

type Pos = int * int

type Order =
    | At of Item * Pos
    | From of Item * Pos * Item
    | Between of Item * Item * Item

let parse (line: string) =
    let line = line.Split(" ")

    match line with
    | [| item; "is"; "at"; coords |] ->
        let coords = coords.Split(",")
        At(Item item, Pos(coords[0] |> int, coords[1] |> int))
    | [| item; "is"; coords; "from"; item2 |] ->
        let coords = coords.Split(",")
        From(Item item, Pos(coords[0] |> int, coords[1] |> int), Item item2)
    | [| item; "is"; "between"; item2; "and"; item3 |] -> Between(Item item, Item item2, Item item3)

let itemOf (order: Order) =
    match order with
    | At(item, _) -> item
    | From(item, _, _) -> item
    | Between(item, _, _) -> item

let rec reduce (known: Map<Item, Pos>) (orders: Order list) : Map<Item, Pos> =
    match orders with
    | [] -> known
    | At(item, pos) :: orders ->
        let known = known.Add(item, pos)
        reduce known orders
    | From(item, pos, item2) :: orders ->
        if known.ContainsKey item2 then
            let (x, y) = known[item2]
            let (dx, dy) = pos
            let pos = (x + dx, y + dy)
            let known = known.Add(item, pos)
            reduce known orders
        else
            reduce known orders
    | Between(item, item1, item2) :: orders ->
        if (known.ContainsKey item1) && (known.ContainsKey item2) then
            let (x1, y1) = known[item1]
            let (x2, y2) = known[item2]
            let pos = ((x1 + x2) / 2, ((y1 + y2) / 2))
            let known = known.Add(item, pos)
            reduce known orders
        else
            reduce known orders

let rec unknowns (known: Map<Item, Pos>) (orders:Order list) (remaining:Order list) : Order list =
    match orders with
    | order :: orders ->
        let item = itemOf order
        if known.ContainsKey item then
            unknowns known orders remaining
        else
            unknowns known orders (order::remaining)
    | [] ->
        remaining 

let rec reduceLoop (known: Map<Item,Pos>) (remaining: Order list): Map<Item,Pos> =
    printfn $"reduceLoop known:{known.Count} remaining:{remaining.Length}"
    let known = reduce known remaining
    let unknown = unknowns known remaining List.empty 
    if unknown.Length = remaining.Length || unknown = [] then
        printfn $"Terminating: unknown = ${unknown}"
        known
    else
        reduceLoop known unknown 

let rec solve (orders: List<Order>) =
    let known = reduceLoop Map.empty orders
    known |> Map.toList |> List.map (printfn "%A")
 
let tasks (lines: string array) =
    let instructions = lines |> Array.map parse |> Array.toList

    instructions |> printfn "%A"

    let items =
        lines
        |> Array.map (fun line -> (line.Split(" "))[0])
        |> Array.map Item
        |> Array.toList

    solve instructions
