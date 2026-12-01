(* Runs one day's engine in Cyclesim

      dune exec sim/sim.exe -- -day 1 input inputs/day01.txt [-headless] [-mp4 out.mp4]

  There is not a real "framerate" here since cyclesim only has a single clock. Instead a frame 'tick'
  goes in whenever the framebuffer hasn't been written for [quiet] cycles. I.e., the visualiser has
  finished with the events it was let through. So -per-frame N means N events per video frame.
*)

open! Core
open Hardcaml
module Device = Quartzite_de10_lite.De10_lite.Device

let quiet = 32
let fps = 30
let day = ref 0
let input_file = ref ""
let headless = ref false
let mp4 = ref ""
let vcd = ref ""
let per_frame = ref 1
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
    ( "-per-frame",
      Arg.Set_int per_frame,
      "N  events per video frame, 0 = no limit (default 1)" );
    ( "-max-cycles",
      Arg.Set_int max_cycles,
      "N  give up after this many (default 50M)" );
  ]

let ffmpeg file =
  let cmd =
    sprintf
      "ffmpeg -loglevel error -y -f rawvideo -pix_fmt rgb24 -s %dx%d -r %d -i \
       - -vf scale=%d:%d:flags=neighbor -pix_fmt yuv420p %s"
      Aof.Screen.width Aof.Screen.height fps (Aof.Screen.width * 2)
      (Aof.Screen.height * 2) (Filename.quote file)
  in
  Core_unix.open_process_out cmd

let run (module Day : Aof.Day_intf.S) input =
  let module Engine = Aof.Engine.Make (Device) (Day) in
  let i name w = Signal.input name w in
  let domain =
    Quartzite.Domain.create ~clock:(i "clock" 1) ~clear:(i "clear" 1)
      ~spec:Quartzite_de10_lite.De10_lite.primary_clock
  in
  let e =
    Engine.create ~headless:!headless
      (Scope.create ~flatten_design:true ())
      domain ~input ~start:(i "start" 1)
      ~pace:
        {
          frame_tick = i "tick" 1;
          per_frame = i "per_frame" 4;
          step_mode = Signal.gnd;
          step = Signal.gnd;
        }
  in
  let o name s = Signal.output name s in
  let circuit =
    Circuit.create_exn ~name:"engine"
      [
        o "write_address" e.write.address;
        o "write_data" e.write.data;
        o "write_enable" e.write.enable;
        o "part1" e.part1.value;
        o "part2" e.part2.value;
        o "finished" e.finished;
        o "error" e.error;
      ]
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
  let rgb = Bytes.create (Bytes.length fb * 3) in
  let frames = ref 0 in

  let capture oc =
    for p = 0 to Bytes.length fb - 1 do
      let colour = Day.palette.(Char.to_int (Bytes.get fb p)) in
      Bytes.set rgb (3 * p) (Char.of_int_exn ((colour lsr 16) land 0xff));
      Bytes.set rgb ((3 * p) + 1) (Char.of_int_exn ((colour lsr 8) land 0xff));
      Bytes.set rgb ((3 * p) + 2) (Char.of_int_exn (colour land 0xff))
    done;
    Out_channel.output_bytes oc rgb;
    incr frames
  in
  set "per_frame" (Bits.of_int ~width:4 (if !headless then 0 else !per_frame));
  set "clear" Bits.vdd;
  Cyclesim.cycle sim;
  set "clear" Bits.gnd;
  set "start" Bits.vdd;
  Cyclesim.cycle sim;
  set "start" Bits.gnd;
  let cycles = ref 0 in
  let idle = ref 0 in
  let drawn = ref false in
  let finished () = Bits.to_bool (get "finished") in
  (* keep going after the answers are in until the visualiser has gone quiet *)
  while not (finished () && !idle >= quiet) do
    if !cycles >= !max_cycles then (
      eprintf "gave up after %d cycles without finishing\n" !cycles;
      exit 1);
    let tick = !idle = quiet in
    set "tick" (Bits.of_bool tick);
    if tick && !drawn then (
      Option.iter video ~f:capture;
      drawn := false);
    Cyclesim.cycle sim;
    incr cycles;
    if Bits.to_bool (get "write_enable") then (
      let a = Bits.to_int (get "write_address") in
      if a < Bytes.length fb then
        Bytes.set fb a (Char.of_int_exn (Bits.to_int (get "write_data")));
      drawn := true;
      idle := 0)
    else if !idle < quiet then incr idle
    else idle := 0
  done;
  Option.iter video ~f:(fun oc ->
      if !drawn || !frames = 0 then capture oc;
      (* hold the last picture for a couple of seconds *)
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
  if !per_frame < 0 || !per_frame > 15 then
    die "-per_frame must be between 0 and 15";
  match Day.find !day with
  | None -> die (sprintf "no day %d" !day)
  | Some day -> run day (In_channel.read_all !input_file)
