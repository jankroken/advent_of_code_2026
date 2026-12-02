namespace AdventOfCode

open System.IO
open aoc

module Program =
    [<EntryPoint>]
    let main argv =
        let input1 = File.ReadAllLines "/Users/jan/advent_of_code_2026/input1.txt"
        let input2 = File.ReadAllLines "/Users/jan/advent_of_code_2026/input2.txt"
        // Day1.tasks input1
        Day2.tasks input2 
            
        0
