open! Base
module Day01 = Day01
module Day02 = Day02
module Day03 = Day03
module Day05 = Day05
module Day06 = Day06
module Day08 = Day08
module Day09 = Day09
module Day10 = Day10
module Day11 = Day11
module Day12 = Day12

let all : (module Aof.Day_intf.S) list =
  [
    (module Day01);
    (module Day02);
    (module Day03);
    (module Day05);
    (module Day06);
    (module Day08);
    (module Day09);
    (module Day11);
    (module Day12);
  ]

(* days that use SDRAM (needs a different engine) *)
let with_sdram : (module Aof.Day_intf.S_sdram) list = [ (module Day10) ]

type day =
  | Plain of (module Aof.Day_intf.S)
  | With_sdram of (module Aof.Day_intf.S_sdram)

let find n =
  match List.find all ~f:(fun (module D : Aof.Day_intf.S) -> D.number = n) with
  | Some d -> Some (Plain d)
  | None ->
      List.find with_sdram ~f:(fun (module D : Aof.Day_intf.S_sdram) ->
          D.number = n)
      |> Option.map ~f:(fun d -> With_sdram d)
