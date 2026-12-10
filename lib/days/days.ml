open! Base
module Day01 = Day01
module Day02 = Day02
module Day03 = Day03
module Day05 = Day05
module Day06 = Day06
module Day08 = Day08
module Day09 = Day09

let all : (module Aof.Day_intf.S) list =
  [
    (module Day01);
    (module Day02);
    (module Day03);
    (module Day05);
    (module Day06);
    (module Day08);
    (module Day09);
  ]

let find n = List.find all ~f:(fun (module D : Aof.Day_intf.S) -> D.number = n)
