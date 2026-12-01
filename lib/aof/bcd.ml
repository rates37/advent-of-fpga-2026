(* A BCD converter using double dabble, one input bit per cycle.

  Pulse [start] with [value] present. [digits] contains the previous result until the new one is finished, that
      way the output is always a valid number (either the previous number or the new one being computed).
    
  Input is unsigned.
*)

open! Base
open Hardcaml
open Signal

(* To represent a number with [bits] bits in decimal, we need `ceil(bits * log_10(2))` digits *)
let num_digits ~bits =
  Int.max 1 (Float.iround_up_exn (Float.of_int bits *. Float.log10 2.))

let create (domain : Quartzite.Domain.t) ~start ~value =
  let spec = Quartzite.Domain.reg_spec domain in
  let bits = width value in
  let n = num_digits ~bits in
  let open Always in
  let shift = Variable.reg spec ~width:bits in
  let work = Variable.reg spec ~width:(4 * n) in
  let result = Variable.reg spec ~width:(4 * n) in
  let count = Variable.reg spec ~width:(num_bits_to_represent bits) in
  let busy = Variable.reg spec ~width:1 in
  let adjusted =
    split_lsb ~part_width:4 work.value
    |> List.map ~f:(fun d -> mux2 (d >=:. 5) (d +:. 3) d)
    |> concat_lsb
  in
  let shifted = drop_top (adjusted @: msb shift.value) 1 in
  compile
    [
      if_ start
        [ shift <-- value; work <--. 0; count <--. 0; busy <-- vdd ]
        [
          when_ busy.value
            [
              shift <-- sll shift.value 1;
              work <-- shifted;
              count <-- count.value +:. 1;
              when_
                (count.value ==:. bits - 1)
                [ busy <-- gnd; result <-- shifted ];
            ];
        ];
    ];
  (split_lsb ~part_width:4 result.value, busy.value)
