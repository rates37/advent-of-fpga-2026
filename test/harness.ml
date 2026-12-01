(* Helper for building a circuit using lib/aof components and testing it *)
open! Core
open Hardcaml

module Device = Quartzite_de10_lite.De10_lite.Device

let domain () = 
  Quartzite.Domain.create 
    ~clock:(Signal.input "clock" 1)
    ~clear:(Signal.input "clear" 1)
    ~spec:Quartzite_de10_lite.De10_lite.primary_clock
;;

let scope () = Scope.create ~flatten_design:true ()

let sim outputs = 
  let outputs = List.map outputs ~f:(fun (name, s) -> Signal.output name s) in
  Cyclesim.create (Circuit.create_exn ~name:"test" outputs)
;;

let set sim name v = Cyclesim.in_port sim name := v
let set_int sim name ~width v = set sim name (Bits.of_int ~width v)
let get sim name = !(Cyclesim.out_port ~clock_edge:Before sim name)
let get_int sim name = Bits.to_int (get sim name)
let get_bool sim name = Bits.to_bool (get sim name)

let reset sim = 
  set sim "clear" Bits.vdd;
  Cyclesim.cycle sim;
  set sim "clear" Bits.gnd;
;;

let random_input rng n = String.init n ~f:(fun _ -> Char.of_int_exn (Random.State.int rng 256))
