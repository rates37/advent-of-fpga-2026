open! Base
open Hardcaml
open Signal

type t = { valid : Signal.t; byte : Signal.t; last : Signal.t }

module Make (Device : Quartzite.Device_intf.S) = struct
  module Memory = Quartzite.Memory.Make (Device)

  let create scope (domain : Quartzite.Domain.t) ~input ~ready =
    let n = String.length input in
    if n = 0 then raise_s [%message "The puzzle input cannot be empty"];
    let spec = Quartzite.Domain.reg_spec domain in
    let bits = address_bits_for n in
    let pos = wire bits in
    let finished = wire 1 in
    let primed = reg spec vdd in
    let valid = primed &: ~:finished in
    let last = pos ==:. n - 1 in
    let take = valid &: ready in
    let address = mux2 take (pos +:. 1) pos in

    pos <== reg spec address;
    finished <== reg_fb spec ~width:1 ~f:(fun f -> f |: (take &: last));

    (* workaround for Quartzite bug #12 where 1 word rom is rejected*)
    let contents =
      Array.init (Int.max n 2) ~f:(fun i -> if i < n then input.[i] else '\000')
    in
    let byte =
      Memory.rom ~name:"puzzle_input" scope
        ~contents:(Array.map contents ~f:Bits.of_char)
        ~clock:domain.clock ~address
    in
    { valid; byte; last }
end
