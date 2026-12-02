(* Given string of waypoint colours and the cyclic string roygbv:
   Part 1: How far is traversed from the starting point following the waypoint colours in order
   Part 2: Reorder so that moves are as long as possible
*)

open! Base
open Hardcaml
open Signal

module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 2
let count_bits = 16
let total_bits = 24
let palete = Array.create ~len:16 0
let letters = "roygbv"

module Event = struct
end

module State = struct
end

(* solver *)

(* visualiser *)


let reference input =
  let program = String.to_list input |> List.filter_map ~f:(fun c -> String.index letters c) in
  let move p c = ((c-p+11)%6) + 1 in
  let part1, _ = List.fold program ~init:(0,0) ~f:(fun (t,p) c -> (t + move p c, c)) in 
  let left = Array.create ~len:6 0 in
  List.iter program ~f:(fun c -> left.(c) <- left.(c) + 1);
  let rec go t p n = if n = 0 then t else
    let c = List.find_exn (List.init 6 ~f:(fun k -> (p-k+6)%6)) ~f:(fun c -> left.(c) > 0) in 
    left.(c) <- left.(c) - 1;
    go (t + move p c) c (n-1) in
  (Int64.of_int part1, Int64.of_int (go 0 0 (List.length program)))
