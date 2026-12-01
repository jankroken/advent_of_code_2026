namespace AdventOfCode

open System.IO
open aoc

module Program =
    [<EntryPoint>]
    let main argv =
        let input = File.ReadAllLines "/Users/jan/advent_of_code_2026/input1.txt"
        // Day1.tasks input
        Day2.tasks input 
        
        0
