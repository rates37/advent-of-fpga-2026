open! Base
(* open Hardcaml *)
(* open Signal *)

let reference input =
  let lines =
    String.split_lines input |> List.map ~f:String.strip
    |> List.filter ~f:(Fn.non String.is_empty)
    |> Array.of_list
  in
  let h = Array.length lines in
  let w = String.length lines.(0) in
  let tree r c =
    r >= 0 && r < h && c >= 0 && c < w && Char.equal lines.(r).[c] '#'
  in
  let p1 = ref 0 in
  let p2 = ref 0 in
  for r = 0 to h - 1 do
    for c = 0 to w - 1 do
      if tree r c then
        for dx = 1 to w do
          for dy = 0 to w do
            if
              tree (r + dy) (c + dx)
              && tree (r + dx + dy) (c + dx - dy)
              && tree (r + dx) (c - dy)
            then (
              Int.incr p2;
              if dy = 0 then Int.incr p1)
          done
        done
    done
  done;
  (Int64.of_int !p1, Int64.of_int !p2)
