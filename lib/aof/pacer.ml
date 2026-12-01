(* Controlls/sits on the solver -> visualiser stream and rate limits the events
  [per_frame] = 0: no limit. Otherwise up to [per_frame] events after each frame tick
  [step_mode]: frame ticks are ignored and eahc [step] pulse lets through 1 event
  [credits] is how many more can pass. Reloading and spending in the same cycle is permitted. Spend comes from the reloaded value.
*)

open! Base
open Hardcaml
open Signal

let credit_bits = 5

let create (domain : Quartzite.Domain.t) ~(event : 'a Stream.t) ~ready
    ~frame_tick ~per_frame ~step_mode ~step =
  let spec = Quartzite.Domain.reg_spec domain in
  let credits = wire credit_bits in
  let unlimited = per_frame ==:. 0 &: ~:step_mode in
  let allowed = unlimited |: (credits <>:. 0) in
  let out = { event with Stream.valid = event.valid &: allowed } in
  let passed = Stream.fire out ~ready in
  let reload = mux2 step_mode step frame_tick in
  let reload_to =
    mux2 step_mode (one credit_bits) (uresize per_frame credit_bits)
  in
  let base = mux2 reload reload_to credits in
  credits <== reg spec (mux2 (passed &: (base <>:. 0)) (base -:. 1) base);
  (out, ready &: allowed)
