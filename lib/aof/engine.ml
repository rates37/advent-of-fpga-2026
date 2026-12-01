(* Each day looks like: Input contents in ROM -> solver -> pacer -> visualiser

  Once [start] is asserted, the input streams as fast as the solver consumes it, and the solver emits
  events through to the visualiser as fast as the pacer permits.
*)

open! Base
open Hardcaml
open Signal

type t = {
  write : Signal.t Quartzite_drivers.Vga_framebuffer.Write.t;
  layers : Day_intf.layers;
  part1 : Day_intf.answer;
  part2 : Day_intf.answer;
  error : Signal.t;
  running : Signal.t;
  event_waiting : Signal.t; (* Solver has an event out, for sim*)
  finished : Signal.t;
}

module Make (Device : Quartzite.Device_intf.S) (Day : Day_intf.S) = struct
  module Input_stream = Input_stream.Make (Device)

  type pace = {
    frame_tick : Signal.t;
    speed : Signal.t;
    step_mode : Signal.t;
    step : Signal.t;
  }

  let create ?(headless = false) scope (domain : Quartzite.Domain.t) ~input
      ~start ~pace =
    let spec = Quartzite.Domain.reg_spec domain in
    let started = reg_fb spec ~width:1 ~f:(fun s -> s |: start) in
    let input_ready = wire 1 in
    let raw =
      Input_stream.create scope domain ~input ~ready:(input_ready &: started)
    in

    (* solver -> pacer -> visualiser, and ready goes the other direction. The pacer passes the ready that the solver should see. *)
    let solver_event_ready = wire 1 in
    let vis_ready = wire 1 in
    let solver =
      Day.solver scope domain
        ~input:{ raw with valid = raw.valid &: started }
        ~event_ready:solver_event_ready
    in

    input_ready <== solver.input_ready;
    let paced, ready_back =
      Pacer.create domain ~event:solver.event ~ready:vis_ready
        ~frame_tick:pace.frame_tick ~speed:pace.speed ~step_mode:pace.step_mode
        ~step:pace.step
    in
    solver_event_ready <== ready_back;
    let vis =
      if headless then Day_intf.null_visualiser
      else Day.visualiser scope domain ~event:paced ~frame_tick:pace.frame_tick
    in
    vis_ready <== vis.event_ready;
    let finished = solver.part1.valid &: solver.part2.valid in
    {
      write = vis.write;
      layers = vis.layers;
      part1 = solver.part1;
      part2 = solver.part2;
      error = solver.error;
      running = started &: ~:finished;
      event_waiting = solver.event.valid;
      finished;
    }
end
