open! Base
open Hardcaml

type answer = { valid : Signal.t; value : Signal.t; point : int option }

type 'event solver = {
  input_ready : Signal.t;
  event : 'event Stream.t;
  part1 : answer;
  part2 : answer;
  error : Signal.t;
}

type rgb = Signal.t Quartzite_de10_lite.De10_lite.Peripherals.Vga.Rgb.t

(* Layers are applied on top of the framebuffer. [create] makes them once the pixel clock exists from [state].
   Everything on the visualiser's side  is read as one bus. The simulator builds the layers as a separte 
   circuit with [state] as input. *)

type layers = {
  state : Signal.t;
  create :
    Scope.t ->
    Quartzite_drivers.Vga.Pixel_clock.t ->
    Signal.t ->
    rgb Quartzite_drivers.Vga.Layer.t list;
}

let no_layers = { state = Signal.gnd; create = (fun _ _ _ -> []) }

type visualiser = {
  event_ready : Signal.t;
  write : Signal.t Quartzite_drivers.Vga_framebuffer.Write.t;
  layers : layers;
}

(* A day that needs more memory than the block RAM has one port onto the board's 64 MB
   SDRAM (16-bit word at a time). [start] is a one-cycle pulse. [done_] pulses once
   it's finished, and [rdata] then holds a read's word until the next request.
   One request at a time. *)
let mem_address_bits = 25

type mem_request = {
  start : Signal.t;
  write : Signal.t;
  address : Signal.t;
  data : Signal.t;
}

type mem_response = { done_ : Signal.t; rdata : Signal.t }

(* everything about a day except its solver *)
module type Common = sig
  val number : int

  (* 16 colours as 0xRRGGBB. Index 0 is background *)
  val palette : int array

  (* What the solver tells visualiser about each step *)
  module Event : Interface.S

  val visualiser :
    Scope.t ->
    Quartzite.Domain.t ->
    event:Signal.t Event.t Stream.t ->
    frame_tick:Signal.t ->
    visualiser

  (* Reference sol in plain Ocaml *)
  val reference : string -> int64 * int64
end

module type S = sig
  include Common

  (* Thee input stream only starts after the engine has started, so a solver doens't need a separate start signal. *)
  val solver :
    Scope.t ->
    Quartzite.Domain.t ->
    input:Input_stream.t ->
    event_ready:Signal.t ->
    Signal.t Event.t solver
end

module type S_sdram = sig
  include Common

  val solver :
    Scope.t ->
    Quartzite.Domain.t ->
    input:Input_stream.t ->
    event_ready:Signal.t ->
    mem:mem_response ->
    Signal.t Event.t solver * mem_request
end

let null_visualiser =
  { event_ready = Signal.vdd; write = Screen.no_write; layers = no_layers }
