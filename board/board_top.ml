(* A day's engine on the DE10-Lite:

KEY0:       restart (same as a reset, but only for the engine)
KEY1:       start, then in step mode one event per press
SW3..SW0    speed: 0 full, 1-7 one event every 64..1 frames, 8-15 2..9 a frame
SW4:        step mode
SW9:        show part 2 instead of part 1
SW8..SW7:   which 6 digits of the 20-digit answer, 0 = the lowest 6
LEDR0:      pixel clock PLL locked
LEDR1:      running
LEDR2/3:    part 1 / part 2 done
LEDR4:      error (lathces)
*)

open! Base
open Hardcaml
open Signal
open Quartzite
module De10_lite = Quartzite_de10_lite.De10_lite
module Vga = De10_lite.Peripherals.Vga
module Dac = De10_lite.Peripherals.Vga_config.Dac
module Pixel_clock = Quartzite_drivers.Vga.Pixel_clock
module Board = Design.Make (De10_lite)
open Board

let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60

let message_policy =
  Message_policy.combine Quartzite_drivers.Sdram.message_policy
  @@ Message_policy.combine Dac.message_policy
  @@ Message_policy.create
       [
         Message_policy.allow 13024
           ~because:"unused outputs (SDRAM, header, etc.) tied off/idle";
         Message_policy.allow 13410
           ~because:
             "same thing for pins: unused LEDs, displays and peripheral pins";
         Message_policy.allow 276027
           ~because:
             "the framebuffer is a dual-clock RAM. A pixel read while it's \
              being written is wrong for one frame at most";
         Message_policy.allow 176127
           ~because:
             "day 10's SDRAM PLL and the VGA one can't be merged into one PLL, \
              they make different clocks";
         Message_policy.allow 176251
           ~because:
             "some of the SDRAM pins' wildcard fast I/O register assignments \
              match nothing; the pins' timing is still checked";
       ]

(* [engine] builds the day's engine, given its domain, start and pace. It can also pass
   a change to the peripherals (the SDRAM's pins) *)

let build ?debounce_window ~palette ~engine scope (i : Signal.t I.t) =
  let domain = primary_domain i in
  let key n =
    Utilities.With_domain.key_pressed ?window:debounce_window ~domain
      i.buttons.:(n)
  in
  let restart = key 0 in
  let go = key 1 in
  let sw n =
    Utilities.With_domain.synchronizer
      (module Device.Attribute)
      ~domain i.switches.:(n)
  in
  let pixel_clock =
    Pixel_clock.create (module Device.Pll) scope timing ~reference:domain
  in
  let frame_tick = wire 1 in
  let engine_domain = { domain with clear = domain.clear |: restart } in
  let step_mode = sw 4 in
  let (e : Aof.Engine.t), peripherals =
    engine engine_domain ~start:go
      ~pace:
        {
          Aof.Engine.frame_tick;
          speed = concat_msb (List.map [ 3; 2; 1; 0 ] ~f:sw);
          step_mode;
          step = go;
        }
  in
  let {
    Quartzite_drivers.Vga_framebuffer.Status.video = picture;
    frame_tick = tick;
    in_vertical_blank = _;
  } =
    Vga.Framebuffer.layer_with_status
      (module Device)
      pixel_clock ~write_clock:i.clock ~width:Aof.Screen.width
      ~height:Aof.Screen.height ~bpp:Aof.Screen.bpp
      ~palette:(Array.map palette ~f:Vga.of_rgb24)
      ~write:e.write
    |> Or_error.ok_exn
  in
  frame_tick <== tick;
  let vga =
    Vga.of_layer pixel_clock
      (Vga.compose pixel_clock
         (e.layers.create scope pixel_clock e.layers.state @ [ picture ]))
  in

  let part2_shown = sw (num_switches - 1) in
  let value = mux2 part2_shown e.part2.value e.part1.value in
  let bcd_busy = wire 1 in
  let digits, busy = Aof.Bcd.create domain ~start:~:bcd_busy ~value in
  bcd_busy <== busy;
  let page = concat_msb [ sw (num_switches - 2); sw (num_switches - 3) ] in
  let shown =
    List.init num_seven_segment ~f:(fun d ->
        mux page
          (List.init 4 ~f:(fun p ->
               Option.value
                 (List.nth digits ((p * num_seven_segment) + d))
                 ~default:(zero 4))))
  in
  let error =
    reg_fb (Domain.reg_spec engine_domain) ~width:1 ~f:(fun x -> x |: e.error)
  in
  let locked = ~:((Pixel_clock.domain pixel_clock).clear) in
  {
    empty_output with
    leds =
      uresize
        (concat_msb [ error; e.part2.valid; e.part1.valid; e.running; locked ])
        num_leds;
    seven_segment =
      Displays.of_alist
        (module Signal)
        ~count:num_seven_segment
        [
          ( 0,
            List.mapi shown ~f:(fun d digit ->
                let point (a : Aof.Day_intf.answer) =
                  if Option.equal Int.equal a.point (Some d) then vdd else gnd
                in
                Seven_segment.with_decimal_point
                  (Seven_segment.of_hex_nibble digit)
                  (page ==:. 0
                  &: mux2 part2_shown (point e.part2) (point e.part1))) );
        ];
  }
  |> O.update_peripherals ~f:(fun p -> peripherals { p with vga })

let create ?debounce_window (module Day : Aof.Day_intf.S) ~input scope i =
  let module Engine = Aof.Engine.Make (Device) (Day) in
  build ?debounce_window ~palette:Day.palette scope i
    ~engine:(fun domain ~start ~pace ->
      (Engine.create scope domain ~input ~start ~pace, Fn.id))

(* A day with the SDRAM: quartzite's controller on its own 100 MHz clock, and
   Aof.Sdram_port between it and the solver *)
let create_sdram ?debounce_window (module Day : Aof.Day_intf.S_sdram) ~input
    scope i =
  let module Engine = Aof.Engine.Make_sdram (Device) (Day) in
  let module Sdram = Quartzite_de10_lite.Peripherals.Sdram in
  build ?debounce_window ~palette:Day.palette scope i
    ~engine:(fun domain ~start ~pace ->
      let clocks =
        Quartzite_drivers.Sdram.Clock.create
          (module Device.Pll)
          scope ~reference:(primary_domain i)
      in
      let mem = { Aof.Day_intf.done_ = wire 1; rdata = wire 16 } in
      let e = Engine.create scope domain ~input ~start ~pace ~mem in
      let response = Sdram.Response.Of_signal.wires () in
      let mem', request =
        Aof.Sdram_port.create domain
          ~sdram_domain:(Quartzite_drivers.Sdram.Clock.domain clocks)
          (Option.value_exn e.mem) ~response
      in
      mem.done_ <== mem'.done_;
      mem.rdata <== mem'.rdata;
      let response', pins =
        Sdram.create clocks request ~dq:i.peripherals.sdram
      in
      Sdram.Response.Of_signal.assign response response';
      (e, fun p -> { p with sdram = pins }))
