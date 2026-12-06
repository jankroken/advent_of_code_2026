module aoc.Day6

open System.Linq

let parse (line: string) =
    let line = line.Split "-"
    let light = line[0] |> int
    let others = line[1].Split ',' |> Array.map int |> Array.toList 
    light, others 


let rec peel (lightMap:(int*int list) list) =
    if lightMap.Length = 1 then lightMap[0] |> fst 
    else
        let coreMap = lightMap |> List.filter (fun (_,b) -> b.Length = 4)
        let coreLights = coreMap |> List.map fst |> Set.ofList
        let coreMap = coreMap |> List.map (fun (l, o) -> (l, o |> List.filter coreLights.Contains))
        peel coreMap
        
let allLights (lightMap: (int*int list) list) : int list =
    let firsts = lightMap |> List.map fst
    let seconds = lightMap |> List.map snd |> List.concat
    [firsts;seconds] |> List.concat |> Set.ofList |> Set.toList
    
let biDir (lightMap: (int*int list) list) =
    let map = lightMap |> Map.ofList
    let lights = allLights lightMap
    printfn $"lights: {lights}"
    let connections (light:int) =
        let connected light1 light2 =
            let lookUp light = if map.ContainsKey light then map[light] else []
            let r = (lookUp light1).Contains light2 || (lookUp light2).Contains light1
            r
            
        lights |> List.filter (connected light)
    lights |> List.map (fun l -> l, connections l)
        
let task1 (lights:(int* int list) list) =
    printfn "Task1 : %A" lights
    let lights = biDir lights |> List.sort 
    printfn "Bidir: %A" lights 
    let middle = peel lights
    printfn $"Answer 1: {middle}"

let tasks (lines: string array) =
    let lightMap = lines |> Array.toList |> List.map parse |> List.sort 
    printfn "%A" lightMap
    task1 lightMap 
   
