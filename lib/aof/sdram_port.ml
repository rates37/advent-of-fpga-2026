(* A day's SDRAM port (Day_intf.mem_request, on the engine's 50 MHz clock) onto
   quartzite's SDRAM controller, which runs on its own 100 MHz clock domain.

   One request at a time. [start] latches the request and flips [req]. The controller's
   side sees the flip two flops later, hands the request to the controller, waits for it
   to be taken (and for a read, for its data), then flips [ack]. The engine's side sees
   that two flops later and pulses [done_]. About 10 cycles of 50 MHz per word. *)

open! Base
open Hardcaml
open Signal
module Sdram = Quartzite_de10_lite.Peripherals.Sdram

let create (domain : Quartzite.Domain.t) ~(sdram_domain : Quartzite.Domain.t)
    (request : Day_intf.mem_request) ~(response : Signal.t Sdram.Response.t) =
  let spec = Quartzite.Domain.reg_spec domain in
  let sspec = Quartzite.Domain.reg_spec sdram_domain in
  let hold s = reg spec ~enable:request.start s in
  let write = hold request.write
  and address = hold request.address
  and data = hold request.data in
  let req = reg_fb spec ~width:1 ~f:(fun t -> mux2 request.start ~:t t) in

  (* the controller's side *)
  let req_s = reg sspec (reg sspec req) in
  let seen = wire 1 and busy = wire 1 and waiting = wire 1 in
  let fresh = req_s <>: seen &: ~:busy in
  let taken = busy &: ~:waiting &: response.ready in
  let finished = taken &: write |: (waiting &: response.readdatavalid) in
  busy
  <== reg_fb sspec ~width:1 ~f:(fun b -> mux2 fresh vdd (mux2 finished gnd b));
  waiting
  <== reg_fb sspec ~width:1 ~f:(fun w ->
      mux2 (taken &: ~:write) vdd (mux2 finished gnd w));
  seen <== reg sspec ~enable:fresh req_s;
  let rdata =
    reg sspec ~enable:(waiting &: response.readdatavalid) response.readdata
  in
  let ack = reg_fb sspec ~width:1 ~f:(fun a -> mux2 finished ~:a a) in

  (* engine's side *)
  let ack_e = reg spec (reg spec ack) in
  let last = reg spec ack_e in
  ( { Day_intf.done_ = ack_e <>: last; rdata },
    {
      Sdram.Request.valid = busy &: ~:waiting;
      write;
      address;
      writedata = data;
      byteenable = ones 2;
    } )
