open! Base

let all : (module Aof.Day_intf.S) list = []
let find n = List.find all ~f:(fun (module D : Aof.Day_intf.S) -> D.number = n)
