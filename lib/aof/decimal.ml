(* Numbers as decimal for display on screen *)

open! Base
open Hardcaml
open Signal

let digit v i = select v ((4 * i) + 3) (4 * i)

let of_binary v ~digits =
  List.fold (bits_msb v)
    ~init:(zero (4 * digits))
    ~f:(fun acc b ->
      let adjusted =
        concat_lsb
          (List.init digits ~f:(fun i ->
               let d = digit acc i in
               mux2 (d >=:. 5) (d +:. 3) d))
      in
      concat_msb [ select adjusted ((4 * digits) - 2) 0; b ])

let digits bcd =
  let n = width bcd / 4 in
  List.init n ~f:(fun c ->
      let i = n - 1 - c in
      ( digit bcd i,
        if i = 0 then gnd else select bcd (width bcd - 1) (4 * i) ==:. 0 ))

let chars bcd =
  List.map (digits bcd) ~f:(fun (d, blank) ->
      mux2 blank (of_char ' ') (of_char '0' |: uresize d 8))
