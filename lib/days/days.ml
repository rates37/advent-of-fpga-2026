open! Base
module Day01 = Day01

let all : (module Aof.Day_intf.S) list = [ (module Day01) ]
let find n = List.find all ~f:(fun (module D : Aof.Day_intf.S) -> D.number = n)
