open! Base
module Day01 = Day01
module Day02 = Day02
module Day03 = Day03

let all : (module Aof.Day_intf.S) list =
  [ (module Day01); (module Day02); (module Day03) ]

let find n = List.find all ~f:(fun (module D : Aof.Day_intf.S) -> D.number = n)
