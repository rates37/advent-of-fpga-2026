(* Runs one day's engine in Cyclesim

      dune exec sim/sim.exe -- -day 1 input inputs/day01.txt [-headless] [-mp4 out.mp4]

  There is not a real "framerate" here since cyclesim only has a single clock. Instead a frame 'tick'
  goes in whenever the framebuffer hasn't been written for [quiet] cycles. I.e., the visualiser has
  finished with the events it was let through. So -per-frame N means N events per video frame.
*)

open! Core
open Hardcaml
module Device = Quartzite_de10_lite.De10_lite.Device

let quiet = 256
let fps = 30
let day = ref 0
let input_file = ref ""
let headless = ref false
let mp4 = ref ""
let vcd = ref ""
let speed = ref 15
let max_cycles = ref 50_000_000

let args =
  [
    ("-day", Arg.Set_int day, "N  day number");
    ("-input", Arg.Set_string input_file, "FILE  puzzle input");
    ("-headless", Arg.Set headless, " no visualiser");
    ( "-mp4",
      Arg.Set_string mp4,
      "FILE  write the visualisation as a video (needs ffmpeg)" );
    ("-waves", Arg.Set_string vcd, "FILE  write a VCD");
    ( "-speed",
      Arg.Set_int speed,
      "N  like SW3..SW0: 0 no limit, 1-7 one event every 64..1 frames, 8-15 \
       2..9 a frame (default 7)" );
    ( "-max-cycles",
      Arg.Set_int max_cycles,
      "N  give up after this many (default 50M)" );
  ]

let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60
let screen_w = timing.h_visible
let screen_h = timing.v_visible

let ffmpeg file =
  let cmd =
    sprintf
      "ffmpeg -loglevel error -y -f rawvideo -pix_fmt rgb24 -s %dx%d -r %d -i \
       - -pix_fmt yuv420p %s"
      screen_w screen_h fps (Filename.quote file)
  in
  Core_unix.open_process_out cmd

let run (module Day : Aof.Day_intf.Common) ~engine input =
  let i name w = Signal.input name w in
  let domain =
    Quartzite.Domain.create ~clock:(i "clock" 1) ~clear:(i "clear" 1)
      ~spec:Quartzite_de10_lite.De10_lite.primary_clock
  in
  let (e : Aof.Engine.t) =
    engine ~headless:!headless
      (Scope.create ~flatten_design:true ())
      domain ~start:(i "start" 1)
      ~pace:
        {
          Aof.Engine.frame_tick = i "tick" 1;
          speed = i "speed" 4;
          step_mode = Signal.gnd;
          step = Signal.gnd;
        }
  in
  let o name s = Signal.output name s in

  let layers =
    if !headless || String.is_empty !mp4 then None
    else
      (* same clock and clear inputs as engine *)
      let state = i "state" (Signal.width e.layers.state) in
      let pixel_clock =
        Quartzite_drivers.Vga.Pixel_clock.of_domain domain timing
      in
      match
        e.layers.create (Scope.create ~flatten_design:true ()) pixel_clock state
      with
      | [] -> None
      | ls ->
          let module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga in
          let layer = Vga.compose pixel_clock ls in
          let px =
            layer.pixel
              ~x:(i "x" (Quartzite_drivers.Vga.Timing.x_bits timing))
              ~y:(i "y" (Quartzite_drivers.Vga.Timing.y_bits timing))
          in
          let circuit =
            Circuit.create_exn ~name:"layers"
              [
                o "r" px.colour.r;
                o "g" px.colour.g;
                o "b" px.colour.b;
                o "opaque" px.opaque;
              ]
          in
          Some (Cyclesim.create circuit, layer.latency)
  in
  let has_layers = Option.is_some layers in

  let circuit =
    Circuit.create_exn ~name:"engine"
      ([
         o "layer_state" e.layers.state;
         o "write_address" e.write.address;
         o "write_data" e.write.data;
         o "write_enable" e.write.enable;
         o "part1" e.part1.value;
         o "part2" e.part2.value;
         o "finished" e.finished;
         o "event_waiting" e.event_waiting;
         o "error" e.error;
       ]
      @
      match e.mem with
      | None -> []
      | Some m ->
          [
            o "mem_start" m.start;
            o "mem_write" m.write;
            o "mem_address" m.address;
            o "mem_data" m.data;
          ])
  in
  let sim = Cyclesim.create circuit in
  let vcd_out =
    if String.is_empty !vcd then None else Some (Out_channel.create !vcd)
  in
  let sim =
    Option.value_map vcd_out ~default:sim ~f:(fun oc -> Vcd.wrap oc sim)
  in
  let set name v = Cyclesim.in_port sim name := v in
  let get name = !(Cyclesim.out_port ~clock_edge:Before sim name) in
  let video = if String.is_empty !mp4 then None else Some (ffmpeg !mp4) in

  let fb = Bytes.make (Aof.Screen.width * Aof.Screen.height) '\000' in
  (* the layers' pixels from the prev pass, -1 where none of them is opaque *)
  let over = Array.create ~len:(screen_w * screen_h) (-1) in
  let rgb = Bytes.create (screen_w * screen_h * 3) in
  let frames = ref 0 in

  let capture oc =
    for p = 0 to Array.length over - 1 do
      let colour =
        if over.(p) >= 0 then over.(p)
        else
          let x = p % screen_w / 2 and y = p / screen_w / 2 in
          Day.palette.(Char.to_int (Bytes.get fb ((y * Aof.Screen.width) + x)))
      in
      Bytes.set rgb (3 * p) (Char.of_int_exn ((colour lsr 16) land 0xff));
      Bytes.set rgb ((3 * p) + 1) (Char.of_int_exn ((colour lsr 8) land 0xff));
      Bytes.set rgb ((3 * p) + 2) (Char.of_int_exn (colour land 0xff))
    done;
    Out_channel.output_bytes oc rgb;
    incr frames
  in
  set "speed" (Bits.of_int ~width:4 (if !headless then 0 else !speed));
  set "clear" Bits.vdd;
  Cyclesim.cycle sim;
  set "clear" Bits.gnd;
  set "start" Bits.vdd;
  Cyclesim.cycle sim;
  set "start" Bits.gnd;
  let cycles = ref 0 in
  let idle = ref 0 in
  let last_state = ref "" in
  let drawn = ref false in
  let finished () = Bits.to_bool (get "finished") in
  let write_enable = Cyclesim.out_port ~clock_edge:Before sim "write_enable" in
  let event_waiting =
    Cyclesim.out_port ~clock_edge:Before sim "event_waiting"
  in
  let layer_state = Cyclesim.out_port ~clock_edge:Before sim "layer_state" in
  (* the layer circuit follows along a cycle at a time, so the text it holds is kept up
     to date. x and y stay at 0 outside a render pass. *)
  let follow () =
    Option.iter layers ~f:(fun (ls, _) ->
        Cyclesim.in_port ls "state" := !layer_state;
        Cyclesim.cycle ls)
  in
  Option.iter layers ~f:(fun (ls, _) ->
      Cyclesim.in_port ls "clear" := Bits.vdd;
      Cyclesim.cycle ls;
      Cyclesim.in_port ls "clear" := Bits.gnd);
  (* the SDRAM, for a day that has it: a request's answer comes the next cycle *)
  let memory =
    match e.mem with
    | None -> fun () -> ()
    | Some _ ->
        let words = Hashtbl.create (module Int) in
        let pending = ref false in
        fun () ->
          set "mem_done" (Bits.of_bool !pending);
          pending := false;
          if Bits.to_bool (get "mem_start") then (
            let a = Bits.to_int (get "mem_address") in
            if Bits.to_bool (get "mem_write") then
              Hashtbl.set words ~key:a ~data:(Bits.to_int (get "mem_data"))
            else
              set "mem_rdata"
                (Bits.of_int ~width:16
                   (Hashtbl.find words a |> Option.value ~default:0));
            pending := true)
  in
  let step () =
    if !cycles >= !max_cycles then (
      eprintf "gave up after %d cycles without finishing\n" !cycles;
      exit 1);

    follow ();

    Cyclesim.cycle sim;
    incr cycles;
    memory ();
    if Bits.to_bool !write_enable then (
      let a = Bits.to_int (get "write_address") in
      if a < Bytes.length fb then
        Bytes.set fb a (Char.of_int_exn (Bits.to_int (get "write_data")));
      drawn := true;
      idle := 0)
    else if not (Bits.to_bool !event_waiting || finished ()) then idle := 0
    else if
      has_layers && not (String.equal (Bits.to_string !layer_state) !last_state)
    then (
      (* still writing text or moving something, e.g. a long run of text writes *)
      last_state := Bits.to_string !layer_state;
      idle := 0)
    else if !idle < quiet then incr idle
    else idle := 0
  in

  let render (ls, latency) =
    let port name = Cyclesim.out_port ~clock_edge:Before ls name in
    let r = port "r"
    and g = port "g"
    and b = port "b"
    and opaque = port "opaque" in
    let x = Cyclesim.in_port ls "x" and y = Cyclesim.in_port ls "y" in
    let bits n w = Array.init n ~f:(Bits.of_int ~width:w) in
    let xs = bits screen_w (Quartzite_drivers.Vga.Timing.x_bits timing) in
    let ys = bits screen_h (Quartzite_drivers.Vga.Timing.y_bits timing) in
    (* 4 bits a channel *)
    let channel c = Bits.to_int !c * 17 in
    let n = screen_w * screen_h in
    for j = 0 to n + latency - 1 do
      let p = Int.min j (n - 1) in
      x := xs.(p % screen_w);
      y := ys.(p / screen_w);
      Cyclesim.cycle ls;
      if j >= latency then
        over.(j - latency) <-
          (if Bits.to_bool !opaque then
             (channel r lsl 16) lor (channel g lsl 8) lor channel b
           else -1)
    done;
    x := xs.(0);
    y := ys.(0)
  in
  (* if day has layers, it may keep moving after the answers are in, so give it another second
     of frames in order to settle. Otherwise wait for the visualiser to go quiet. *)
  let tail = ref fps in
  (* layers are only drawn on every other one (assuming 30fps video). VGA still 60Hz. *)
  let ticks = ref 0 in
  while not (finished () && if has_layers then !tail = 0 else !idle >= quiet) do
    let tick = !idle = quiet in
    set "tick" (Bits.of_bool tick);
    step ();
    set "tick" Bits.gnd;
    if tick then incr ticks;
    if tick && ((has_layers && !ticks % 2 = 0) || ((not has_layers) && !drawn))
    then (
      Option.iter layers ~f:(fun l ->
          render l;
          if finished () then decr tail);
      Option.iter video ~f:capture;
      drawn := false)
  done;
  Option.iter video ~f:(fun oc ->
      if !drawn || !frames = 0 then capture oc;
      (* hold the last picture for a couple of seconds *)
      if not has_layers then
        for _ = 1 to 2 * fps do
          capture oc
        done;
      match Core_unix.close_process_out oc with
      | Ok () -> printf "wrote %s (%d frames)\n" !mp4 !frames
      | Error _ -> eprintf "ffmpeg failed\n");
  Option.iter vcd_out ~f:Out_channel.close;
  let p1 = Bits.to_int64 (get "part1") in
  let p2 = Bits.to_int64 (get "part2") in
  let r1, r2 = Day.reference input in
  printf "part 1  %Lu" p1;
  if Int64.(p1 <> r1) then printf "   WRONG, reference says %Lu" r1;
  printf "\npart 2  %Lu" p2;
  if Int64.(p2 <> r2) then printf "   WRONG, reference says %Lu" r2;
  printf "\n%d cycles\n" !cycles;
  if Bits.to_bool (get "error") then printf "error flag is set\n";
  if Int64.(p1 <> r1 || p2 <> r2) then exit 1

let () =
  Arg.parse (Arg.align args)
    (fun a -> raise (Arg.Bad ("Unknown argument: " ^ a)))
    "sim.exe -day N -input FILE [options]";
  let die msg =
    eprintf "%s\n" msg;
    exit 2
  in
  if String.is_empty !input_file then die "-input is required";
  if !speed < 0 || !speed > 15 then die "-speed is 0 to 15, like the switches";
  let input = In_channel.read_all !input_file in
  match Days.find !day with
  | None -> die (sprintf "no day %d" !day)
  | Some (Plain (module D)) ->
      let module E = Aof.Engine.Make (Device) (D) in
      run
        (module D)
        input
        ~engine:(fun ~headless scope domain ~start ~pace ->
          E.create ~headless scope domain ~input ~start ~pace)
  | Some (With_sdram (module D)) ->
      let module E = Aof.Engine.Make_sdram (Device) (D) in
      run
        (module D)
        input
        ~engine:(fun ~headless scope domain ~start ~pace ->
          let mem =
            {
              Aof.Day_intf.done_ = Signal.input "mem_done" 1;
              rdata = Signal.input "mem_rdata" 16;
            }
          in
          E.create ~headless scope domain ~input ~start ~pace ~mem)
