(* Given a list of container IDs (assumed 3 digits or less, one per line). 
   Part 1 multiply the three most common IDs
   Part 2 multiply the three least common IDs
 *)

open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 1
let id_bits = 10
let count_bits = 20
let palette = Array.create ~len:16 0

module Event = struct
  (* one event per line of input: the ID just read, both produts (p1 and p2), and their lists *)
  type 'a t = {
    id : 'a; [@bits id_bits]
    in_top : 'a;
    in_bottom : 'a;
    top_id : 'a array; [@length 3] [@bits id_bits]
    top_count : 'a array; [@length 3] [@bits count_bits]
    bottom_id : 'a array; [@length 3] [@bits id_bits]
    bottom_count : 'a array; [@length 3] [@bits count_bits]
    p1 : 'a; [@bits 30]
    p2 : 'a; [@bits 30]
  }
  [@@deriving hardcaml]
end

let digit v i = select v ((4 * i) + 3) (4 * i)
let num_digits v = width v / 4

(* mos significant digit first, as tuple of (digit, is leading zero) *)
let decimal v =
  List.init (num_digits v) ~f:(fun c ->
      let i = num_digits v - 1 - c in
      (digit v i, if i = 0 then gnd else select v (width v - 1) (4 * i) ==:. 0))

let decimal_chars v =
  List.map (decimal v) ~f:(fun (d, blank) ->
      mux2 blank (of_char ' ') (of_char '0' |: uresize d 8))

let to_bcd v ~digits =
  List.fold (bits_msb v)
    ~init:(zero (4 * digits))
    ~f:(fun acc b ->
      let adjusted =
        concat_lsb
          (List.init digits ~f:(fun i ->
               let d = digit acc i in
               mux2 (d >=:. 5) (d +:. 3) d))
      in
      concat_msb [ select adjusted ((4 * digits) - 2) 0; b ])

let no_id = ones id_bits
let top_empty = (zero count_bits, no_id)
let bottom_empty = (ones count_bits, no_id)

let insert ~fewer l n =
  let better (c, i) (c', i') =
    (if fewer then c <: c' else c >: c') |: (c ==: c' &: (i <: i'))
  in
  let pick s (c, i) (c', i') = (mux2 s c c', mux2 s i i') in
  match l with
  | [ a0; a1; a2 ] ->
      let b0 = better n a0 and b1 = better n a1 and b2 = better n a2 in
      [ pick b0 n a0; pick b0 a0 (pick b1 n a1); pick b1 a1 (pick b2 n a2) ]
  | _ -> assert false

let product l =
  List.map l ~f:(fun (_, i) -> mux2 (i ==: no_id) (one 10) i)
  |> List.reduce_exn ~f:(fun a b -> uresize (a *: b) 30)

module State = struct
  type t = Clear | Parse | Read | Write | Scan | Send | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let id = v id_bits in
  let ndigits = v 2 in
  let last_line = v 1 in
  let error = v 1 in
  let finished = v 1 in

  (* walk the IDs from 0 to 999 (for clear or scan). table has 1 cycle read latency *)
  let scan = v id_bits in
  let scanned = scan.value -:. 1 in
  let scan_valid = scan.value <>:. 0 in
  let list () = List.init 3 ~f:(fun _ -> (v count_bits, v id_bits)) in
  let top = list () in
  let bottom = list () in
  let values l =
    List.map l ~f:(fun (c, i) -> (c.Variable.value, i.Variable.value))
  in
  let assign l l' =
    proc
      (List.concat_map (List.zip_exn l l') ~f:(fun ((c, i), (c', i')) ->
           [ c <-- c'; i <-- i' ]))
  in
  let walking = sm.is Clear |: sm.is Scan in
  let address = mux2 walking scan.value id.value in
  let q = wire count_bits in
  q
  <== (Ram.create ~name:"counts" ~collision_mode:Read_before_write ~size:1024
         ~write_ports:
           [|
             {
               write_clock = domain.clock;
               write_address = address;
               write_enable = sm.is Clear |: sm.is Write;
               write_data = mux2 (sm.is Clear) (zero count_bits) (q +:. 1);
             };
           |]
         ~read_ports:
           [|
             {
               read_clock = domain.clock;
               read_address = address;
               read_enable = vdd;
             };
           |]
         ()).(0);

  let byte = input.byte in
  let is_digit = byte >=: of_char '0' &: (byte <=: of_char '9') in
  let is_newline = byte ==: of_char '\n' in
  let member l =
    List.map (values l) ~f:(fun (_, i) -> i ==: id.value) |> reduce ~f:( |: )
  in

  compile
    [
      sm.switch
        [
          ( Clear,
            [
              scan <-- scan.value +:. 1;
              when_ (scan.value ==:. 999) [ sm.set_next Parse ];
            ] );
          ( Parse,
            [
              when_ input.valid
                [
                  last_line <-- input.last;
                  if_ is_digit
                    [
                      if_ (ndigits.value ==:. 3)
                        [ error <--. 1 ]
                        [
                          id
                          <-- sll id.value 3 +: sll id.value 1
                              +: uresize (select byte 3 0) id_bits;
                          ndigits <-- ndigits.value +:. 1;
                        ];
                    ]
                    [ when_ ~:is_newline [ error <--. 1 ] ];
                  when_ (is_newline |: input.last)
                    [
                      if_
                        (ndigits.value <>:. 0 |: is_digit)
                        [ sm.set_next Read ]
                        [ when_ input.last [ sm.set_next Done ] ];
                    ];
                ];
            ] );
          (Read, [ sm.set_next Write ]);
          ( Write,
            [
              assign top [ top_empty; top_empty; top_empty ];
              assign bottom [ bottom_empty; bottom_empty; bottom_empty ];
              scan <--. 0;
              sm.set_next Scan;
            ] );
          ( Scan,
            [
              scan <-- scan.value +:. 1;
              when_
                (scan_valid &: (q <>:. 0))
                [
                  assign top (insert ~fewer:false (values top) (q, scanned));
                  assign bottom
                    (insert ~fewer:true (values bottom) (q, scanned));
                ];
              when_ (scan_valid &: (scanned ==:. 999)) [ sm.set_next Send ];
            ] );
          ( Send,
            [
              when_ event_ready
                [
                  id <--. 0;
                  ndigits <--. 0;
                  if_ last_line.value [ sm.set_next Done ] [ sm.set_next Parse ];
                ];
            ] );
          (Done, [ finished <--. 1 ]);
        ];
    ];

  let part1 = product (values top) in
  let part2 = product (values bottom) in

  let answer p =
    {
      Aof.Day_intf.valid = reg spec finished.value;
      value = reg spec (uresize p 64);
    }
  in
  let field l f = Array.of_list (List.map (values l) ~f) in
  {
    Aof.Day_intf.input_ready = sm.is Parse;
    event =
      {
        valid = sm.is Send;
        data =
          {
            Event.id = id.value;
            in_top = member top;
            in_bottom = member bottom;
            top_id = field top snd;
            top_count = field top fst;
            bottom_id = field bottom snd;
            bottom_count = field bottom fst;
            p1 = part1;
            p2 = part2;
          };
      };
    part1 = answer part1;
    part2 = answer part2;
    error = error.value;
  }

(* === visualisation part: ===
  - text from Quartzite Text_mode layer for displaying:
    * title
    * the lists for p1 and p2
    * the answers for p1 and p2
  
  - ticker is a layer on its own containing:
    * every Id on a conveyor belt sliding left as they come in
    * cards in the top 3 frequencies are shown green
    * cards in the bottom 3 frequencies are shown red
*)

let belt_top = 272
let belt_bottom = 312
let text_top = belt_top + 4
let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60

let labels =
  [
    (2, 27, " Day 1: Dusty Shed ");
    (6, 6, "Most common");
    (7, 6, "-----------");
    (6, 46, "Least common");
    (7, 46, "------------");
    (12, 6, "Part 1:");
    (12, 46, "Part 2:");
    (15, 6, "Container IDs:");
  ]

(* Bus for what the layers read from the visualiser state *)
module Overlay = struct
  type 'a t = {
    pos : 'a; [@bits 24]
    ids : 'a array; [@length 16] [@bits 12]
    flags : 'a array; [@length 16] [@bits 2]
    text_row : 'a; [@bits 5]
    text_column : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t = Labels | Idle | Lists | Convert | Answers
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let visualiser _ (domain : Quartzite.Domain.t)
    ~(event : Signal.t Event.t Aof.Stream.t) ~frame_tick =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module Vis_state) spec in
  let v w = Variable.reg spec ~width:w in
  let n = v 8 in
  let ring = Array.init 16 ~f:(fun _ -> (v 12, v 2)) in
  let head = v 16 in
  let pos = v 24 in
  let lists = Array.init 6 ~f:(fun _ -> (v count_bits, v id_bits)) in
  let part1 = v 30 in
  let part2 = v 30 in
  let target = uresize (concat_msb [ head.value; zero 6 ]) 24 in
  let lag = target -: pos.value in
  let room = lag <:. 256 in
  let e = event.data in
  let label_chars =
    List.concat_map labels ~f:(fun (row, col, s) ->
        String.to_list s |> List.mapi ~f:(fun i c -> (row, col + i, c)))
  in
  let bcd_busy = wire 1 in
  (* n counts through what's being currently drawn, then moves to [next] *)
  let step last next =
    [
      n <-- n.value +:. 1;
      when_ (n.value ==:. last) [ n <--. 0; sm.set_next next ];
    ]
  in

  compile
    [
      sm.switch
        [
          (Labels, step (List.length label_chars - 1) Idle);
          ( Idle,
            [
              when_ (event.valid &: room)
                [
                  proc
                    (Array.to_list
                       (Array.mapi ring ~f:(fun k (i, f) ->
                            when_
                              (select head.value 3 0 ==:. k)
                              [
                                i <-- to_bcd e.id ~digits:3;
                                f <-- concat_msb [ e.in_top; e.in_bottom ];
                              ])));
                  head <-- head.value +:. 1;
                  proc
                    (List.concat
                       (List.init 3 ~f:(fun k ->
                            [
                              fst lists.(k) <-- e.top_count.(k);
                              snd lists.(k) <-- e.top_id.(k);
                              fst lists.(k + 3) <-- e.bottom_count.(k);
                              snd lists.(k + 3) <-- e.bottom_id.(k);
                            ])));
                  part1 <-- e.p1;
                  part2 <-- e.p2;
                  sm.set_next Lists;
                ];
            ] );
          (Lists, step ((6 * 11) - 1) Convert);
          ( Convert,
            (* both converters start on the first cycle *)
            [
              n <-- n.value +:. 1;
              when_
                (n.value <>:. 0 &: ~:bcd_busy)
                [ n <--. 0; sm.set_next Answers ];
            ] );
          (Answers, step 19 Idle);
        ];
      (* move on the frame tick so it's settled when the ticker copies it *)
      when_ frame_tick
        [ pos <-- pos.value +: srl lag 3 +: uresize (lag <>:. 0) 24 ];
    ];

  let start = sm.is Convert &: (n.value ==:. 0) in
  let p1, busy1 = Aof.Bcd.create domain ~start ~value:part1.value in
  let p2, busy2 = Aof.Bcd.create domain ~start ~value:part2.value in
  bcd_busy <== (busy1 |: busy2);

  let at row col c = concat_msb [ uresize row 5; uresize col 7; c ] in
  let k i = of_int ~width:7 i in
  let label =
    mux n.value
      (List.map label_chars ~f:(fun (row, col, c) ->
           at (k row) (k col) (of_char c)))
  in

  (* list rows are "123 x    45" (11 characters)
       n / 11 is (n * 47) >> 9 for n < 66 
    *)
  let list_char =
    let r = uresize (srl (n.value *: of_int ~width:8 47) 9) 3 in
    let c = uresize (n.value -: uresize (r *: of_int ~width:5 11) 8) 4 in
    let count =
      mux r (Array.to_list lists |> List.map ~f:(fun (c, _) -> c.value))
    in
    let id =
      mux r (Array.to_list lists |> List.map ~f:(fun (_, i) -> i.value))
    in
    let chars =
      decimal_chars (to_bcd id ~digits:3)
      @ List.map [ ' '; 'x'; ' ' ] ~f:of_char
      @ decimal_chars (to_bcd count ~digits:5)
    in
    let right = r >=:. 3 in
    at
      (k 8 +: uresize (mux2 right (r -:. 3) r) 7)
      (mux2 right (k 46) (k 6) +: uresize c 7)
      (mux2 (id ==: no_id) (of_char ' ') (mux c chars))
  in

  (* the products are 10 digits each, to the right of the "Part 1:" and "Part 2:" *)
  let answer_char =
    let second = n.value >=:. 10 in
    let c = uresize (mux2 second (n.value -:. 10) n.value) 4 in
    let chars p = decimal_chars (concat_lsb p) in
    at (k 12)
      (mux2 second (k 54) (k 14) +: uresize c 7)
      (mux c (List.map2_exn (chars p2) (chars p1) ~f:(mux2 second)))
  in
  let text =
    mux sm.current [ label; zero 20; list_char; zero 20; answer_char ]
  in
  let state =
    Overlay.Of_signal.pack
      {
        Overlay.pos = pos.value;
        ids = Array.map ring ~f:(fun (i, _) -> i.value);
        flags = Array.map ring ~f:(fun (_, f) -> f.value);
        text_row = select text 19 15;
        text_column = select text 14 8;
        text_char = select text 7 0;
        text_enable = sm.is Labels |: sm.is Lists |: sm.is Answers;
      }
  in

  let create scope pixel_clock state =
    let o = Overlay.Of_signal.unpack state in
    let text =
      Vga.Text_mode.layer ~foreground:0xaaaaaa
        (module Quartzite_de10_lite.De10_lite.Device)
        scope pixel_clock ~write_clock:domain.clock
        ~write:
          {
            Quartzite_drivers.Vga_text_mode.Write.row = o.text_row;
            column = o.text_column;
            character = o.text_char;
            enable = o.text_enable;
          }
        ~scroll:(zero 5)
    in
    let pspec =
      Quartzite.Domain.reg_spec
        (Quartzite_drivers.Vga.Pixel_clock.domain pixel_clock)
    in
    let ticker =
      Quartzite_drivers.Vga.Layer.build timing ~latency:1 ~f:(fun ~x ~y ->
          let shown = reg pspec ~enable:(x ==:. 0 &: (y ==:. 0)) o.pos in
          let world = uresize x 24 +: shown in
          (* the left edge of the screen is 10 cards behind the right edge so card k is at belt position (k + 10) * 64 *)
          let k = srl world 6 -:. 10 in
          let local = select world 5 0 in
          let exists = srl world 6 >=:. 10 &: (sll k 6 <: shown) in
          let id = mux (select k 3 0) (Array.to_list o.ids) in
          let flags = mux (select k 3 0) (Array.to_list o.flags) in
          let rail = y <:. belt_top + 2 |: (y >=:. belt_bottom - 2) in
          let on_card =
            exists &: (local >=:. 4) &: (local <:. 60)
            &: (y >=:. belt_top + 3)
            &: (y <:. belt_bottom - 3)
          in
          (* three 16 pixel digit cells from 8 to 55 *)
          let lx = local -:. 8 in
          let cell = select lx 5 4 in
          let digit = mux cell (List.map (decimal id) ~f:fst) in
          let blank = mux cell (List.map (decimal id) ~f:snd) in
          let in_text =
            on_card &: (local >=:. 8) &: (local <:. 56) &: (y >=:. text_top)
            &: (y <:. text_top + 32)
            &: ~:blank
          in
          let font_row =
            mux
              (concat_msb [ digit; select (y -:. text_top) 4 1 ])
              (List.init 160 ~f:(fun a ->
                   let glyph =
                     Quartzite_drivers.Font_8x16.glyphs.(Char.to_int '0'
                                                         + (a / 16))
                   in
                   of_int ~width:8 (Char.to_int glyph.[a % 16])))
          in
          let colour c = of_int ~width:24 c in
          let base =
            mux2 rail (colour 0xaaaaaa)
            @@ mux2 on_card
                 (mux2 (msb flags) (colour 0x55ff55)
                 @@ mux2 (lsb flags) (colour 0xff5555) (colour 0xffffff))
                 (colour 0x555555)
          in
          (* font lookup is registered so everything must be as well *)
          let d s = reg pspec s in
          let ink =
            d in_text &: mux (d (select lx 3 1)) (bits_msb (d font_row))
          in
          {
            Quartzite_drivers.Vga.Layer.colour =
              Vga.of_rgb24_signal (mux2 ink (colour 0) (d base));
            opaque = d (y >=:. belt_top &: (y <:. belt_bottom));
          })
    in
    [ ticker; text ]
  in
  {
    Aof.Day_intf.event_ready = sm.is Idle &: room;
    write = Aof.Screen.no_write;
    layers = { state; create };
  }

let reference input =
  let counts = Hashtbl.create (module Int) in
  String.split_lines input
  |> List.filter ~f:(fun l -> not (String.is_empty (String.strip l)))
  |> List.iter ~f:(fun l ->
      Hashtbl.incr counts (Int.of_string (String.strip l)));
  let ranked compare_count =
    Hashtbl.to_alist counts
    |> List.sort ~compare:(fun (i, a) (j, b) ->
        match compare_count a b with 0 -> Int.compare i j | c -> c)
    |> Fn.flip List.take 3
    |> List.fold ~init:1L ~f:(fun p (i, _) -> Int64.(p * of_int i))
  in
  (ranked (Fn.flip Int.compare), ranked Int.compare)
