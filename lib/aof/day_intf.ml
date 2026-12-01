open! Base
open Hardcaml

type answer = { valid : Signal.t; value : Signal.t }

type 'event solver = {
  input_ready : Signal.t;
  event : 'event Stream.t;
  part1 : answer;
  part2 : answer;
  error : Signal.t;
}

type visualiser = {
  event_ready : Signal.t;
  write : Signal.t Quartzite_drivers.Vga_framebuffer.Write.t;
}

module type S = sig
  val number : int

  (* 16 colours as 0xRRGGBB. Index 0 is background *)
  val palette : int array

  (* What the solver tells visualiser about each step *)
  module Event : Interface.S

  val solver :
    Scope.t ->
    Quartzite.Domain.t ->
    input:Input_stream.t ->
    event_ready:Signal.t ->
    Signal.t Event.t solver

  val visualiser :
    Scope.t ->
    Quartzite.Domain.t ->
    event:Signal.t Event.t Stream.t ->
    visualiser

  (* Reference sol in plain Ocaml *)
  val reference : string -> int64 * int64
end

let null_visualiser = { event_ready = Signal.vdd; write = Screen.no_write }
