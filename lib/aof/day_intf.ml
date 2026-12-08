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
    frame_tick:Signal.t ->
    visualiser

  (* Reference sol in plain Ocaml *)
  val reference : string -> int64 * int64
end

let null_visualiser =
  { event_ready = Signal.vdd; write = Screen.no_write; layers = no_layers }
