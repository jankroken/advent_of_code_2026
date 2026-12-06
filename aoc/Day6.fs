module aoc.Day6

open System.Linq

let parse (line: string) =
    let line = line.Split "-"
    let light = line[0] |> int
    let others = line[1].Split ',' |> Array.map int |> Array.toList
    light, others


let rec peel (lightMap: (int * int list) list) =
    if lightMap.Length = 1 then
        lightMap[0] |> fst
    else
        let coreMap = lightMap |> List.filter (fun (_, b) -> b.Length = 4)
        let coreLights = coreMap |> List.map fst |> Set.ofList

        let coreMap =
            coreMap |> List.map (fun (l, o) -> (l, o |> List.filter coreLights.Contains))

        peel coreMap

let allLights (lightMap: (int * int list) list) : int list =
    let firsts = lightMap |> List.map fst
    let seconds = lightMap |> List.map snd |> List.concat
    [ firsts; seconds ] |> List.concat |> Set.ofList |> Set.toList

let biDir (lightMap: (int * int list) list) =
    let map = lightMap |> Map.ofList
    let lights = allLights lightMap
    printfn $"lights: {lights}"

    let connections (light: int) =
        let connected light1 light2 =
            let lookUp light =
                if map.ContainsKey light then map[light] else []

            let r = (lookUp light1).Contains light2 || (lookUp light2).Contains light1
            r

        lights |> List.filter (connected light)

    lights |> List.map (fun l -> l, connections l)

let task1 (lights: (int * int list) list) =
    printfn "Task1 : %A" lights
    let lights = biDir lights |> List.sort
    printfn "Bidir: %A" lights
    let middle = peel lights
    printfn $"Answer 1: {middle}"

let rec mapFirstRow (lights: Map<int, int list>) (coords: Map<int, int * int>) (right: int) =
    let o = lights[right] |> List.filter (fun o -> coords.ContainsKey o |> not)
    let isCorner = o.Length = 1
    printfn $"mapFirstRow {right} corner:{isCorner} -> {o}"

    if isCorner then
        coords
    else
        let next = (o |> List.filter (fun o -> lights[o].Length < 4))[0]
        printfn $"next={next}"
        let (x, y) = coords[right]
        let coords = coords.Add(next, (x + 1, y))
        mapFirstRow lights coords next

let rec addAll (map: Map<'a, 'b>) (vs: ('a * 'b) list) =
    match vs with
    | [] -> map
    | v :: vs ->
        let map = map.Add v
        addAll map vs

let rec mapRowByRow (lights: Map<int, int list>) (coords: Map<int, int * int>) =
    let remaining =
        lights.Keys |> Seq.filter (fun c -> coords.ContainsKey c |> not) |> Seq.toList

    let linksToMapped l =
        lights[l] |> List.filter (coords.ContainsKey)

    let withLinks =
        remaining
        |> List.map (fun l -> (l, linksToMapped l))
        |> List.filter (fun (_, links) -> links.Length > 0)
        |> List.map (fun (a, b) -> (a, b[0]))

    if withLinks.IsEmpty then
        coords
    else
        let newCoords =
            withLinks
            |> List.map (fun (l, above) -> (l, coords[above]))
            |> List.map (fun (l, (x, y)) -> (l, (x, y + 1)))

        let coords = addAll coords newCoords
        mapRowByRow lights coords

let mapOut (lights: Map<int, int list>) (coords: Map<int, int * int>) (corner: int) (right: int) =
    let coords = mapFirstRow lights coords right
    let coords = mapRowByRow lights coords
    coords |> Map.toList |> List.sortBy snd |> List.map (printfn "Coords: %A")
    coords

let findOffset (coords: Map<int, int * int>) (knownPos: Map<int, int * int>) : int * int =
    let (x, y) = coords[1]
    let (tx, ty) = knownPos[1]
    (tx - x, ty - y)

let knownPos = [ (1, (47, 30)); (2, (29, 59)); (3, (56, 35)) ] |> Map.ofList

let knownPosTest = [ (1, (11, 20)); (2, (10, 22)); (3, (12, 20)) ] |> Map.ofList

let scaleX (coords: Map<int, int * int>) ((offsetX, _): int * int) (knownPos: Map<int, int * int>) : Option<int> =
    let (x1, _) = coords[1]
    let (x2, _) = coords[2]
    let (x3, _) = coords[3]
    let x1 = x1 + offsetX
    let x2 = x2 + offsetX
    let x3 = x3 + offsetX
    let (kx1, _) = knownPos[1]
    let (kx2, _) = knownPos[2]
    let (kx3, _) = knownPos[3]
    let dx2 = x2 - x1
    let dx3 = x3 - x1
    let kdx2 = kx2 - kx1
    let kdx3 = kx3 - kx1
    printfn $"x1={x1} kx1={kx1} x2={x2} kx2={kx2} dx2={dx2} kdx2={kdx2} x3={x3} kx3={kx3} dx3={dx3} kdx3={kdx3}"
    let scale2 = if dx2 = 0 && kdx2 = 0 then None else Some(kdx2 / dx2)
    let scale3 = if dx3 = 0 && kdx3 = 0 then None else Some(kdx3 / dx3)
    printfn $"scale2: {scale2} scale3: {scale3}"

    match (scale2, scale3) with
    | None, _ -> scale3
    | _, None -> scale2
    | Some x, Some y when x = y -> Some x
    | Some x, Some y when x <> y -> None

let scaleY (coords: Map<int, int * int>) ((_, offsetY): int * int) (knownPos: Map<int, int * int>) : Option<int> =
    let (_, y1) = coords[1]
    let (_, y2) = coords[2]
    let (_, y3) = coords[3]
    let y1 = y1 + offsetY
    let y2 = y2 + offsetY
    let y3 = y3 + offsetY
    let (_, ky1) = knownPos[1]
    let (_, ky2) = knownPos[2]
    let (_, ky3) = knownPos[3]
    let dy2 = y2 - y1
    let dy3 = y3 - y1
    let kdy2 = ky2 - ky1
    let kdy3 = ky3 - ky1
    printfn $"offsetY={offsetY} y1={y1} y2={y2} ky2={ky2} dy2={dy2} kdy2={kdy2} y3={y3} ky3={ky3} dy3={dy3} kdy3={kdy3}"
    let scale2 = if dy2 = 0 && kdy2 = 0 then None else Some(kdy2 / dy2)
    let scale3 = if dy3 = 0 && kdy3 = 0 then None else Some(kdy3 / dy3)
    printfn $"scale2: {scale2} scale3: {scale3}"

    match (scale2, scale3) with
    | None, _ -> scale3
    | _, None -> scale2
    | Some x, Some y when x = y -> Some x
    | Some x, Some y when x <> y -> None


let findPosOf (coords:Map<int,int*int>) (offset:int*int) (scaleX:int) (scaleY:int) (item:int): int*int =
    let (x,y) = coords[item]
    let (ox,oy) = offset
    let x = x+ox
    let y = y+oy
    let (x1,y1) = coords[1]
    let x1 = x1 + ox
    let y1 = y1 + oy
    printfn $"findPosOf: ({x},{y}) 1=({x1},{y1}) offset={offset} scaleX={scaleX} scaleY={scaleY}"
    let dx = x - x1
    let dy = y - y1
    printfn $"delta=({dx},{dy})"
    let x = x1 + (dx*scaleX)
    let y = y1 + (dy*scaleY)
    (x,y)
    

let solveForCornerRight (lights: Map<int, int list>) (corner: int) (right: int) =

    let known = knownPos
    let target = 2026 
    printfn $"solveForCornerRight corner:{corner} right={right}"
    let coords = [ (corner, (0, 0)); (right, (1, 0)) ] |> Map.ofList
    let coords = mapOut lights coords corner right
    let offset = findOffset coords known
    let scale_x = scaleX coords offset known
    let scale_y = scaleY coords offset known
    printfn $"solve: coords {coords} offset={offset} scale_X={scale_x} scale_Y={scale_y}"
    if scale_x.IsSome && scale_y.IsSome then
        findPosOf coords offset scale_x.Value scale_y.Value target
    else
        printfn "TODO: transpose and try again"
        0,0


let task2 (lights: (int * int list) list) =
    let lights = biDir lights |> List.sort
    let corners = lights |> List.filter (fun (_, o) -> o.Length = 2)
    corners |> List.map (printfn "Corner: %A")
    // corners |> List.map (fun (c,o) -> o |> List.map (fun r -> solveForCornerRight c r))
    let c = fst corners[0]
    // hardcoded to the second link, I didn't bother to implement transpose and retry 
    let r = (corners[0] |> snd)[1]
    let lights = lights |> Map.ofList
    let xy = solveForCornerRight lights c r
    printf $"Answer 2: xy={xy}"

let tasks (lines: string array) =
    let lightMap = lines |> Array.toList |> List.map parse |> List.sort
    task2 lightMap
