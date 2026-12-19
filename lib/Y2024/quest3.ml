open Base
open Util

let example =
  [
    "..........";
    "..###.##..";
    "...####...";
    "..######..";
    "..######..";
    "...####...";
    "..........";
  ]

let parse_input l =
  parse_grid (function '.' -> 0 | '#' -> 1 | _ -> failwith "invalid") l

(* let next_grid g = *)

let _ = parse_input
let _ = example
let part1 _ = 1
let part2 _ = 1
let part3 _ = 1
