(* Controlls/sits on the solver -> visualiser stream and rate limits the events
  [speed], from the switches:
      0      no limit
      1..7   one event every 64, 32, 16, 8, 4, 2, 1 frames
      8..15  2 to 9 events every frame
  [step_mode]: frame ticks are ignored and eahc [step] pulse lets through 1 event
  [credits] is how many more can pass. Reloading and spending in the same cycle is permitted. Spend comes from the reloaded value.
*)

open! Base
open Hardcaml
open Signal

let credit_bits = 5

let create (domain : Quartzite.Domain.t) ~(event : 'a Stream.t) ~ready
    ~frame_tick ~speed ~step_mode ~step =
  let spec = Quartzite.Domain.reg_spec domain in
  let credits = wire credit_bits in
  let unlimited = speed ==:. 0 &: ~:step_mode in
  let slow = speed <:. 8 in
  (* frames counts frame ticks. a slow setting only reloads when the low bits are 0 *)
  let frames = reg_fb spec ~enable:frame_tick ~width:6 ~f:(fun f -> f +:. 1) in
  let mask =
    mux speed
      (List.init 16 ~f:(fun v ->
           of_int ~width:6 (if v >= 1 && v < 8 then (1 lsl (7 - v)) - 1 else 0)))
  in
  let due = frames &: mask ==:. 0 in
  let allowed = unlimited |: (credits <>:. 0) in
  let out = { event with Stream.valid = event.valid &: allowed } in
  let passed = Stream.fire out ~ready in
  let reload = mux2 step_mode step (frame_tick &: due) in
  let reload_to =
    mux2 (step_mode |: slow) (one credit_bits) (uresize speed credit_bits -:. 6)
  in
  let base = mux2 reload reload_to credits in
  credits <== reg spec (mux2 (passed &: (base <>:. 0)) (base -:. 1) base);
  (out, ready &: allowed)
