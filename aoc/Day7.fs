module aoc.Day7

open System.Linq

type Item = Item of string

type Pos = int * int

type Order =
    | At of Item * Pos
    | From of Item * Pos * Item
    | Between of Item * Item * Item
    | Eq of Item * Item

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
    | Eq(item, _) -> item

let rec reduce (known: Map<Item, Pos>) (orders: Order list) : Map<Item, Pos> =
    match orders with
    | [] -> known
    | At(item, pos) :: orders ->
        let known = known.Add(item, pos)
        reduce known orders
    | From(item, pos, item2) :: orders when known.ContainsKey item2 ->
        let (x, y) = known[item2]
        let (dx, dy) = pos
        let pos = (x + dx, y + dy)
        let known = known.Add(item, pos)
        reduce known orders
    | From(item, pos, item2) :: orders when known.ContainsKey item ->
        let (x, y) = known[item]
        let (dx, dy) = pos
        let pos = (x - dx, y - dy)
        let known = known.Add(item2, pos)
        reduce known orders
    | From _ :: orders -> reduce known orders

    | Between(item, item1, item2) :: orders when (known.ContainsKey item1) && (known.ContainsKey item2) ->
        let (x1, y1) = known[item1]
        let (x2, y2) = known[item2]
        let pos = ((x1 + x2) / 2, ((y1 + y2) / 2))
        let known = known.Add(item, pos)
        reduce known orders
    | Between(item, item1, item2) :: orders when (known.ContainsKey item) && (known.ContainsKey item1) ->
        let (x1, y1) = known[item]
        let (x2, y2) = known[item1]
        let pos = (x1 + (x1 - x2)), (y1 + (y1 - y2))
        let known = known.Add(item2, pos)
        reduce known orders
    | Between(item, item1, item2) :: orders when (known.ContainsKey item) && (known.ContainsKey item2) ->
        let (x1, y1) = known[item]
        let (x2, y2) = known[item2]
        let pos = (x1 + (x1 - x2)), (y1 + (y1 - y2))
        let known = known.Add(item1, pos)
        reduce known orders
    | Between _ :: orders -> reduce known orders
    | Eq(item1, item2) :: orders when known.ContainsKey item2 ->
        let known = known.Add(item1, known[item2])
        reduce known orders
    | Eq(item1, item2) :: orders when known.ContainsKey item1 ->
        let known = known.Add(item2, known[item1])
        reduce known orders
    | Eq _ :: orders -> reduce known orders



let rec findSurroundedBy (item: Item) (item1: Item) (item2: Item) (orders: Order list) (acc: Order list) =
    match orders with
    | [] -> acc
    | Between(i, item1, item2) :: orders when i <> item ->
        let acc = (Eq(item, i)) :: acc
        findSurroundedBy item item1 item2 orders acc
    | Between(i, item2, item1) :: orders when i <> item ->
        let acc = (Eq(item, i)) :: acc
        findSurroundedBy item item1 item2 orders acc
    | Between(item, a, item2) :: orders when a <> item1 ->
        let acc = (Eq(a, item1)) :: acc
        findSurroundedBy item item1 item2 orders acc
    | _ :: orders -> findSurroundedBy item item1 item2 orders acc

let destructBetween (order: Order) =
    match order with
    | Between(a, b, c) -> (a, b, c)

let rec findEquals (orders: Order list) =
    let rec filterBetweens (orders: Order list) (betweens: Order list) =
        match orders with
        | [] -> betweens
        | Between(a, b, c) :: orders -> filterBetweens orders ((Between(a, b, c)) :: betweens)
        | _ :: orders -> filterBetweens orders betweens

    let betweens = filterBetweens orders List.empty

    let eqs =
        betweens
        |> List.map destructBetween
        |> List.map (fun (i, i1, i2) -> findSurroundedBy i i1 i2 betweens List.empty)
        |> List.concat

    printfn ("betweens: %A") betweens
    printfn $"eqs = {eqs}"
    eqs

let rec unknowns (known: Map<Item, Pos>) (orders: Order list) (remaining: Order list) : Order list =
    match orders with
    | order :: orders ->
        let item = itemOf order

        if known.ContainsKey item then
            unknowns known orders remaining
        else
            unknowns known orders (order :: remaining)
    | [] -> remaining

let rec reduceLoop (known: Map<Item, Pos>) (remaining: Order list) : Map<Item, Pos> =
    let alreadyKnown = known.Count
    printfn $"reduceLoop known:{known.Count} remaining:{remaining.Length}"
    let known = reduce known remaining
    let unknown = unknowns known remaining List.empty

    if known.Count = alreadyKnown then
        printfn $"Terminating: unknown = ${unknown}"
        known
    else
        reduceLoop known unknown

let rec solve (orders: List<Order>) =
    let equals = findEquals orders
    let orders = [ equals; orders ] |> List.concat

    let known = reduceLoop Map.empty orders
    known |> Map.toList |> List.map (printfn "%A")

    let shovel = known.TryFind(Item "SHOVEL")
    let x = known.TryFind(Item "X")
    printfn $"known: {known.Count} SHOVEL={shovel} X={x}"

let tasks (lines: string array) =
    let instructions = lines |> Array.map parse |> Array.toList

    instructions |> printfn "%A"

    let items =
        lines
        |> Array.map (fun line -> (line.Split(" "))[0])
        |> Array.map Item
        |> Array.toList

    solve instructions
