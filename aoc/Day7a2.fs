module aoc.Day7a2

type Pos = int*int 

type Item =
    | Unknown of string 
    | Known of Pos 

type Order =
    | At of Item * Pos
    | From of Item * Pos * Item
    | Between of Item * Item * Item

let destructBetween (order: Order) =
    match order with
    | Between(a, b, c) -> (a, b, c)

let parse (line: string) =
    let line = line.Split(" ")

    match line with
    | [| item; "is"; "at"; coords |] ->
        let coords = coords.Split(",")
        At(Unknown item, Pos(coords[0] |> int, coords[1] |> int))
    | [| item; "is"; coords; "from"; item2 |] ->
        let coords = coords.Split(",")
        From(Unknown item, Pos(coords[0] |> int, coords[1] |> int), Unknown item2)
    | [| item; "is"; "between"; item2; "and"; item3 |] -> Between(Unknown item, Unknown item2, Unknown item3)

let rec getKnownPositions (orders:Order list) (known:Map<string,Pos>) (remaining:Order list) =
    match orders with
    | [] -> (known, remaining)
    | At (Unknown a, pos) ::orders ->
        let known = known.Add(a,pos)
        getKnownPositions orders known remaining 
    | o :: orders ->
        let remaining = o::remaining
        getKnownPositions orders known remaining 

let subst (known:Map<string,Pos>) (item:Item) =
    match item with
    | Unknown a when known.ContainsKey a ->
        Known known[a]
    | _ -> item 

let rec injectKnown (known:Map<string,Pos>) (orders:Order list) (acc:Order list)=
    match orders with
    | [] -> acc
    | From (a,delta,b) :: orders ->
        let acc = From ((subst known a), delta, (subst known b)) :: acc
        injectKnown known orders acc 
    | Between (a,b,c) :: orders ->
        let acc = Between ((subst known a),(subst known b),(subst known c)) :: acc 
        injectKnown known orders acc
    | a :: orders ->
        let acc = a::acc
        injectKnown known orders acc

let rec simplify (orders:Order list) (acc:Order list) =
    match orders with
    | [] -> acc
    | From ((Unknown a),(dx,dy),Known (x,y)) :: orders ->
        let acc = At (Unknown a, (x+dx,y+dy)) :: acc
        simplify orders acc
    | From (Known (x,y),(dx,dy),Unknown a) :: orders ->
        let acc = At (Unknown a, (x-dx,y-dy)) :: acc
        simplify orders acc
    | Between (Known (x,y), Known(lx,ly), Unknown a) :: orders ->
        let acc = At (Unknown a, (x+(x-lx),y+(y-ly))) :: acc
        simplify orders acc
    | Between (Known (x,y), Unknown a, Known (rx,ry)) :: orders ->
        let acc = At (Unknown a, (x+(x-rx), y+(y-ry))) :: acc
        simplify orders acc
    | Between (Unknown a, Known (x1,y1), Known (x2,y2)) :: orders ->
        let acc = At (Unknown a, ((x1+x2)/2, (y1+y2)/2)) :: acc
        simplify orders acc 
    | a::orders ->
        let acc = a::acc
        simplify orders acc 

let rec substituteOne (order:Order) (orders:Order list) =
    match (order,orders) with
    | _,[] ->
        order
    | Between (a,b1,c1), Between (Known pos,b2,c2):: _ when b1 = b2 && c1 = c2 ->
        printfn "*** Substituting: 1"
        At (a, pos)
    | Between (a,b1,c1), Between (Known pos,c2,b2):: _ when b1 = b2 && c1 = c2 ->
        printfn "*** Substituting: 2"
        At (a, pos)
    | Between (a1,b,c1), Between (a2,Known pos,c2) :: _ when a1 = a2 && c1 = c2 ->
        printfn "*** Substituting: 3"
        At (b,pos)
    | Between (a1,b,c1), Between (a2,c2,Known pos) :: _ when a1 = a2 && c1 = c2 ->
        printfn "*** Substituting: 4"
        At (b,pos)
    | Between (a1,b1,c), Between (a2,b2, Known pos) :: _ when a1 = a2 && b1 = b2 ->
        printfn "*** Substituting: 5"
        At (c,pos)
    | Between (a1,b1,c), Between (a2,Known pos,b2) :: _ when a1 = a2 && b1 = b2 ->
        printfn "*** Substituting: 6"
        At (c,pos)
    | _ -> order     
        
let rec substitute (allOrders: Order list) (orders:Order list) (acc:Order list) =
    match orders with
    | [] -> acc
    | order::orders ->
        let acc = (substituteOne order allOrders) :: acc
        substitute allOrders orders acc 
        
let reduce (orders:Order list) =
   let (known,orders) = getKnownPositions orders Map.empty List.empty
   printfn $"known:{known.Count} orders:{orders.Length}"
   let orders = injectKnown known orders List.empty
   let orders = substitute orders orders List.empty
   let orders = simplify orders List.empty
   
   known, orders
   
let rec solve1 (orders:Order list): Pos =
    printfn $"solve1 orders:{orders.Length}"
    let (known, orders) = reduce orders
    if known.ContainsKey "SHOVEL" then
        known["SHOVEL"]
    else
        solve1 orders
        
let rec solve2 (orders:Order list): Pos =
    let beforeLength = orders.Length
    printfn $"solve1 orders:{orders.Length}"
    let (known, orders) = reduce orders
    if known.ContainsKey "X" then
        known["X"]
    elif orders.Length = beforeLength then
        orders |> List.map (printfn "ORDER: %A")
        printfn $"couln't solve it: orders:{orders.Length}"
        (-1,-1)
    else
        solve2 orders 

        
let tasks (lines: string array) =
    let instructions = lines |> Array.map parse |> Array.toList
   
    instructions |> List.map (printfn "%A")
    let shovel = solve1 instructions
    printfn $"shovel = {shovel}"
    let x = solve2 instructions
    printfn $"x = {x}"
    
