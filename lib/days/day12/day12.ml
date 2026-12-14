open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 12
let vbits = 56
let inf = 1 lsl 54
let max_rooms = 36
let levels = 10
let rc_bits = 5

(* distances: door-to-door(16), left-to-door(4), right-to-door(4), left-to-right *)
let entries = 25
let dd i j = (4 * i) + j
let ld i = 16 + i
let dr i = 20 + i
let lr = 24

let palette =
  [|
    0;
    255;
    24063;
    47615;
    65512;
    65419;
    65326;
    3079936;
    9174784;
    15269632;
    16759040;
    16735488;
    16711680;
    3158064;
    6974058;
    0;
  |]

module Event = struct
  (* [kind] 
        0: a row of a room's maze
        1: a floor tile's distance from its room's west door got shorter
        2: a level's done, room T's L to R in [value] *)
  type 'a t = {
    kind : 'a; [@bits 2]
    room : 'a; [@bits 6]
    r : 'a; [@bits rc_bits]
    c : 'a; [@bits rc_bits]
    open_ : 'a; [@bits 32]
    n : 'a; [@bits 6]
    level : 'a; [@bits 4]
    value : 'a; [@bits vbits]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Parse
    | Rows_send
    | Run
    | Clear
    | Seed
    | Sweep
    | Cell_type
    | Cell_name
    | Cell_mat
    | Cell_up
    | Cell_down
    | Cell_left
    | Cell_right
    | Cell_calc
    | Cell_enter
    | Cell_sum
    | Cell_out
    | Cell_send
    | Sweep_end
    | Store
    | Commit
    | Level_end
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let byte = input.byte in
  let k x = of_int ~width:vbits x in

  (* parsing *)
  let rooms = v 6 and room = v 6 and line = v 7 and col = v 6 and n = v 6 in
  let header = v 1
  and quote = v 1
  and t_room = v 6
  and row_open = v 32
  and last = v 1 in

  (* the event *)
  let pending = v 1
  and ev_kind = v 2
  and ev_room = v 6
  and ev_r = v rc_bits
  and ev_c = v rc_bits in
  let ev_value = v vbits and ev_level = v 4 in

  (* the search. room [room] at [level] from terminal [src] *)
  let level = v 4
  and src = v 3
  and r = v rc_bits
  and c = v rc_bits
  and forward = v 1
  and changed = v 1 in
  let own = Array.init 4 ~f:(fun _ -> v vbits) in
  let nb = Array.init 4 ~f:(fun _ -> v vbits) in
  let mat = Array.init entries ~f:(fun _ -> v vbits) in
  let is_wall = v 1 in
  let entered = Array.init 4 ~f:(fun _ -> v vbits) in
  let pair = Array.init 8 ~f:(fun _ -> v vbits) in
  let out = Array.init 4 ~f:(fun _ -> v vbits) in
  let ex = Array.init 2 ~f:(fun _ -> v vbits) and at_right = v 1 in
  let term = Array.init 4 ~f:(fun _ -> v vbits) in
  let to_r = v vbits in
  let acc_mat = Array.init entries ~f:(fun _ -> v vbits) in
  let commit_addr = v 7 in
  let answer = v vbits and error = v 1 and finished = v 1 in
  let last_rc = uresize n.value rc_bits -:. 1 in
  let mid5 = uresize (srl n.value 1) rc_bits in
  let ram ~size ~width ~wa ~wd ~we ~ra =
    (Ram.create ~collision_mode:Read_before_write ~size
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = wa;
             write_enable = we;
             write_data = wd;
           };
         |]
       ~read_ports:
         [|
           { read_clock = domain.clock; read_address = ra; read_enable = vdd };
         |]
       ()).(0)
    |> fun x -> uresize x width
  in

  let is_tile = byte <>: of_char '\n' &: (byte <>: of_char '\r') in
  let in_template = line.value <: uresize n.value 7 |: (n.value ==:. 0) in
  let row_in_room =
    sel_bottom
      (mux2 in_template line.value (line.value -: uresize n.value 7))
      rc_bits
  in
  let parse_addr = room.value @: row_in_room @: sel_bottom col.value rc_bits in
  let take = sm.is Parse &: input.valid &: ~:(pending.value) in
  let writing = take &: is_tile &: ~:(header.value) &: (rooms.value <>:. 0) in
  let cell_addr = room.value @: r.value @: c.value in
  let size = max_rooms lsl (2 * rc_bits) in
  let template =
    ram ~size ~width:8 ~wa:parse_addr ~wd:byte ~we:(writing &: in_template)
      ~ra:cell_addr
  in
  let maze =
    ram ~size ~width:1 ~wa:parse_addr
      ~wd:(byte ==: of_char '.')
      ~we:(writing &: ~:in_template) ~ra:cell_addr
  in

  (* which room each letter refers to *)
  let name_we = take &: header.value &: quote.value &: (byte <>: of_char '"') in
  let named =
    ram ~size:256 ~width:6 ~wa:byte ~wd:rooms.value ~we:name_we ~ra:template
  in

  (* every rooms distances for this level and the one below: [bank @ room] *)
  let matrix =
    ram ~size:128 ~width:(entries * vbits) ~wa:commit_addr.value
      ~wd:(concat_lsb (Array.to_list (Array.map acc_mat ~f:(fun x -> x.value))))
      ~we:(sm.is Commit)
      ~ra:(~:(lsb level.value) @: named)
  in

  (* this search's distances: [row @ column] -> the four doors *)
  let dist_ra = wire (2 * rc_bits)
  and dist_wa = wire (2 * rc_bits)
  and dist_wd = wire (4 * vbits)
  and dist_we = wire 1 in
  let dist =
    ram
      ~size:(1 lsl (2 * rc_bits))
      ~width:(4 * vbits) ~wa:dist_wa ~wd:dist_wd ~we:dist_we ~ra:dist_ra
  in
  let door d i = select d ((vbits * (i + 1)) - 1) (vbits * i) in
  let smin a b = mux2 (a <: b) a b in

  (* Nothing is ever more than inf = 2^54 so a sum of two is under 2^55 and is 
     greater than "inf" whenever bit 54 or 55 is set. *)
  let sat x = mux2 (sel_top x 2 <>:. 0) (k inf) x in

  (* one cell in stages.  the best way into each door (its own, a neighbour's facing door
     + 1, or the left edge), then through the cell's own distances, then on to R *)
  let m i = mat.(i).value in
  let through i j0 j1 =
    smin
      (sat (entered.(j0).value +: m (dd j0 i)))
      (sat (entered.(j1).value +: m (dd j1 i)))
  in
  let differs =
    Array.to_list (Array.mapi out ~f:(fun i o -> o.value <>: own.(i).value))
    |> reduce ~f:( |: )
  in
  let to_exit i = sat (out.(i).value +: m (dr i)) in
  let fold_exit =
    when_ at_right.value
      [
        to_r <-- smin to_r.value (smin ex.(0).value ex.(1).value);
        at_right <--. 0;
      ]
  in
  let up_ok = r.value <>:. 0
  and down_ok = r.value <>: last_rc
  and left_ok = c.value <>:. 0
  and right_ok = c.value <>: last_rc in
  let step_cell =
    if_ forward.value
      [
        if_ (c.value ==: last_rc)
          [ c <--. 0; r <-- r.value +:. 1 ]
          [ c <-- c.value +:. 1 ];
      ]
      [
        if_ (c.value ==:. 0)
          [ c <-- last_rc; r <-- r.value -:. 1 ]
          [ c <-- c.value -:. 1 ];
      ]
  in
  let sweep_done =
    mux2 forward.value
      (r.value ==: last_rc &: (c.value ==: last_rc))
      (r.value ==:. 0 &: (c.value ==:. 0))
  in
  let send kind = [ pending <--. 1; ev_kind <--. kind ] in
  let source_rc =
    mux src.value
      [
        zero rc_bits @: mid5;
        mid5 @: last_rc;
        last_rc @: mid5;
        mid5 @: zero rc_bits;
        zero (2 * rc_bits);
      ]
  in
  let go_run = [ level <--. 0; room <--. 0; src <--. 0; sm.set_next Run ] in

  compile
    [
      when_ event_ready [ pending <--. 0 ];
      sm.switch
        [
          ( Parse,
            [
              when_ take
                [
                  last <-- input.last;
                  when_ input.last go_run;
                  when_
                    (col.value ==:. 0
                    &: (byte ==: of_char 'R')
                    &: (rooms.value ==:. 0
                       |: (line.value ==: sll (uresize n.value 7) 1)))
                    [ header <--. 1; quote <--. 0 ];
                  when_
                    (header.value &: (byte ==: of_char '"'))
                    [ quote <-- ~:(quote.value) ];
                  when_
                    (name_we &: (byte ==: of_char 'T'))
                    [ t_room <-- rooms.value ];
                  if_
                    (byte ==: of_char '\n')
                    [
                      col <--. 0;
                      if_ header.value
                        [
                          header <--. 0;
                          room <-- rooms.value;
                          rooms <-- rooms.value +:. 1;
                          line <--. 0;
                          when_ (rooms.value ==:. max_rooms) [ error <--. 1 ];
                        ]
                        [
                          when_ (col.value <>:. 0)
                            [
                              when_ (n.value ==:. 0)
                                [
                                  n <-- col.value;
                                  when_ (col.value >:. 31) [ error <--. 1 ];
                                ];
                              when_
                                (n.value <>:. 0 &: (col.value <>: n.value))
                                [ error <--. 1 ];
                              line <-- line.value +:. 1;
                              (* maze row goes to the screen *)
                              when_ ~:in_template
                                [
                                  ev_room <-- room.value;
                                  ev_r <-- row_in_room;
                                  proc (send 0);
                                  sm.set_next Rows_send;
                                ];
                            ];
                        ];
                    ]
                    [
                      when_ (byte <>: of_char '\r') [ col <-- col.value +:. 1 ];
                      when_
                        (~:(header.value) &: ~:in_template &: is_tile
                        &: (byte ==: of_char '.'))
                        [
                          row_open
                          <-- (row_open.value
                              |: log_shift sll (one 32) (sel_bottom col.value 5)
                              );
                        ];
                    ];
                ];
            ] );
          ( Rows_send,
            [
              when_ ~:(pending.value)
                [ row_open <--. 0; if_ last.value go_run [ sm.set_next Parse ] ];
            ] );
          (Run, [ r <--. 0; c <--. 0; forward <--. 1; sm.set_next Clear ]);
          ( Clear,
            [
              step_cell;
              when_
                (r.value ==: last_rc &: (c.value ==: last_rc))
                [ sm.set_next Seed ];
            ] );
          (Seed, [ forward <--. 1; sm.set_next Sweep ]);
          ( Sweep,
            [
              changed <--. 0;
              to_r <-- k inf;
              r <-- mux2 forward.value (zero rc_bits) last_rc;
              c <-- mux2 forward.value (zero rc_bits) last_rc;
              sm.set_next Cell_type;
            ] );
          (Cell_type, [ fold_exit; sm.set_next Cell_name ]);
          ( Cell_name,
            [ is_wall <-- (level.value ==:. 0 &: ~:maze); sm.set_next Cell_mat ]
          );
          (Cell_mat, [ sm.set_next Cell_up ]);
          ( Cell_up,
            [
              proc
                (Array.to_list
                   (Array.mapi mat ~f:(fun e x ->
                        x
                        <-- mux2 (level.value ==:. 0)
                              (* floor tile *)
                              (mux2 is_wall.value (k inf) (zero vbits))
                              (select matrix
                                 ((vbits * (e + 1)) - 1)
                                 (vbits * e)))));
              proc
                (Array.to_list
                   (Array.mapi own ~f:(fun i x -> x <-- door dist i)));
              sm.set_next Cell_down;
            ] );
          ( Cell_down,
            [
              nb.(0) <-- mux2 up_ok (sat (door dist 2 +:. 1)) (k inf);
              sm.set_next Cell_left;
            ] );
          ( Cell_left,
            [
              nb.(2) <-- mux2 down_ok (sat (door dist 0 +:. 1)) (k inf);
              sm.set_next Cell_right;
            ] );
          ( Cell_right,
            [
              nb.(3) <-- mux2 left_ok (sat (door dist 1 +:. 1)) (k inf);
              sm.set_next Cell_calc;
            ] );
          ( Cell_calc,
            [
              nb.(1) <-- mux2 right_ok (sat (door dist 3 +:. 1)) (k inf);
              sm.set_next Cell_enter;
            ] );
          ( Cell_enter,
            [
              proc
                (List.init 4 ~f:(fun i ->
                     let from_edge =
                       mux2
                         (src.value ==:. 4 &: (c.value ==:. 0))
                         (m (ld i))
                         (k inf)
                     in
                     entered.(i)
                     <-- smin own.(i).value (smin nb.(i).value from_edge)));
              sm.set_next Cell_sum;
            ] );
          ( Cell_sum,
            [
              proc
                (List.init 4 ~f:(fun i ->
                     proc
                       [
                         pair.(2 * i) <-- through i 0 1;
                         pair.((2 * i) + 1) <-- through i 2 3;
                       ]));
              sm.set_next Cell_out;
            ] );
          ( Cell_out,
            [
              proc
                (List.init 4 ~f:(fun i ->
                     out.(i)
                     <-- mux2 is_wall.value (k inf)
                           (smin pair.(2 * i).value pair.((2 * i) + 1).value)));
              sm.set_next Cell_send;
            ] );
          ( Cell_send,
            [
              when_ ~:(pending.value)
                [
                  when_ differs [ changed <--. 1 ];
                  ex.(0) <-- smin (to_exit 0) (to_exit 1);
                  ex.(1) <-- smin (to_exit 2) (to_exit 3);
                  at_right <-- (c.value ==: last_rc);
                  when_
                    (r.value ==:. 0 &: (c.value ==: mid5))
                    [ term.(0) <-- out.(0).value ];
                  when_
                    (r.value ==: mid5 &: (c.value ==: last_rc))
                    [ term.(1) <-- out.(1).value ];
                  when_
                    (r.value ==: last_rc &: (c.value ==: mid5))
                    [ term.(2) <-- out.(2).value ];
                  when_
                    (r.value ==: mid5 &: (c.value ==:. 0))
                    [ term.(3) <-- out.(3).value ];
                  (* the screen: level 0, from the west door, a floor that got closer *)
                  when_
                    (level.value ==:. 0 &: (src.value ==:. 3) &: differs
                   &: ~:(is_wall.value))
                    [
                      ev_room <-- room.value;
                      ev_r <-- r.value;
                      ev_c <-- c.value;
                      ev_value <-- out.(0).value;
                      proc (send 1);
                    ];
                  if_ sweep_done
                    [ sm.set_next Sweep_end ]
                    [ step_cell; sm.set_next Cell_type ];
                ];
            ] );
          ( Sweep_end,
            [
              fold_exit;
              if_ changed.value
                [ forward <-- ~:(forward.value); sm.set_next Sweep ]
                [ sm.set_next Store ];
            ] );
          ( Store,
            [
              proc
                (List.init 4 ~f:(fun j ->
                     proc
                       [
                         when_ (src.value ==:. 4)
                           [ acc_mat.(ld j) <-- term.(j).value ];
                         proc
                           (List.init 4 ~f:(fun i ->
                                when_ (src.value ==:. i)
                                  [ acc_mat.(dd i j) <-- term.(j).value ]));
                         when_ (src.value ==:. j)
                           [ acc_mat.(dr j) <-- to_r.value ];
                       ]));
              commit_addr <-- lsb level.value @: room.value;
              if_ (src.value ==:. 4)
                [
                  acc_mat.(lr) <-- to_r.value;
                  when_ (room.value ==: t_room.value) [ answer <-- to_r.value ];
                  sm.set_next Commit;
                ]
                [ src <-- src.value +:. 1; sm.set_next Run ];
            ] );
          (* room is done (distances go in this level's bank) *)
          ( Commit,
            [
              src <--. 0;
              if_
                (room.value ==: rooms.value -:. 1)
                [ room <--. 0; sm.set_next Level_end ]
                [ room <-- room.value +:. 1; sm.set_next Run ];
            ] );
          ( Level_end,
            [
              when_ ~:(pending.value)
                [
                  ev_level <-- level.value;
                  ev_value <-- answer.value;
                  proc (send 2);
                  if_
                    (level.value ==:. levels - 1)
                    [ finished <--. 1; sm.set_next Done ]
                    [ level <-- level.value +:. 1; sm.set_next Run ];
                ];
            ] );
          (Done, []);
        ];
    ];

  dist_ra
  <== mux sm.current
        (List.map State.all ~f:(function
          | State.Cell_up -> (r.value -:. 1) @: c.value
          | Cell_down -> (r.value +:. 1) @: c.value
          | Cell_left -> r.value @: (c.value -:. 1)
          | Cell_right -> r.value @: (c.value +:. 1)
          | _ -> r.value @: c.value));
  dist_wa <== mux2 (sm.is Seed) source_rc (r.value @: c.value);
  dist_wd
  <== mux2 (sm.is Clear)
        (concat_lsb (List.init 4 ~f:(fun _ -> k inf)))
        (mux2 (sm.is Seed)
           (concat_lsb
              (List.init 4 ~f:(fun i ->
                   mux2 (src.value ==:. i) (zero vbits) (k inf))))
           (concat_lsb (Array.to_list (Array.map out ~f:(fun x -> x.value)))));
  dist_we
  <== (sm.is Clear
      |: (sm.is Seed &: (src.value <:. 4))
      |: (sm.is Cell_send &: ~:(pending.value)));

  let ans valid value =
    {
      Aof.Day_intf.point = None;
      valid = reg spec valid;
      value = reg spec (uresize value 64);
    }
  in
  {
    Aof.Day_intf.input_ready = sm.is Parse &: ~:(pending.value);
    event =
      {
        valid = pending.value;
        data =
          {
            Event.kind = ev_kind.value;
            room = ev_room.value;
            r = ev_r.value;
            c = ev_c.value;
            open_ = row_open.value;
            n = n.value;
            level = ev_level.value;
            value = ev_value.value;
          };
      };
    part1 = ans finished.value answer.value;
    part2 = ans finished.value (zero 1);
    error = error.value;
  }

module Overlay = struct
  type 'a t = {
    text_row : 'a; [@bits 5]
    text_column : 'a; [@bits 7]
    text_char : 'a; [@bits 8]
    text_enable : 'a;
  }
  [@@deriving hardcaml]
end

module Vis_state = struct
  type t = Clear | Labels | Idle | Row | Tile | Convert | Digits
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let labels =
  [
    (0, 1, "day 12: maze rooms coloured by distance from west door");
    (2, 60, "room T, edge to edge");
    (4, 60, "level");
    (4, 75, "steps");
  ]

let list_top = 6

let visualiser _ (domain : Quartzite.Domain.t)
    ~(event : Signal.t Event.t Aof.Stream.t) ~frame_tick:_ =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module Vis_state) spec in
  let v w = Variable.reg spec ~width:w in
  let e = event.data in
  let ev = Event.Of_always.reg spec in
  let q = Event.Of_always.value ev in
  let px = v 9 and py = v 8 in
  let t = v 8 in
  let di = v 5 and started = v 1 in
  let out_row = v 5 and out_col = v 7 and out_char = v 8 and out_en = v 1 in
  let put row col ch =
    [ out_row <-- row; out_col <-- col; out_char <-- ch; out_en <--. 1 ]
  in
  let label_chars =
    List.concat_map labels ~f:(fun (rr, cc, s) ->
        String.to_list s |> List.mapi ~f:(fun j ch -> (rr, cc + j, ch)))
  in
  let bcd_busy = wire 1 in
  let digits, busy =
    Aof.Bcd.create domain
      ~start:(sm.is Convert &: (t.value ==:. 0))
      ~value:q.value
  in
  bcd_busy <== busy;
  let nd = List.length digits in
  let dg = mux di.value digits in
  let level_row = of_int ~width:5 list_top +: uresize q.level 5 in
  let row_end = t.value ==: sll (uresize q.n 8) 2 -:. 1 in

  compile
    [
      out_en <--. 0;
      sm.switch
        [
          ( Clear,
            [
              when_
                (py.value <:. 30 &: (px.value <:. 80))
                [
                  proc
                    (put (sel_bottom py.value 5) (sel_bottom px.value 7)
                       (of_char ' '));
                ];
              px <-- px.value +:. 1;
              when_
                (px.value ==:. Aof.Screen.width - 1)
                [
                  px <--. 0;
                  py <-- py.value +:. 1;
                  when_
                    (py.value ==:. Aof.Screen.height - 1)
                    [ py <--. 0; sm.set_next Labels ];
                ];
            ] );
          ( Labels,
            let pick f = mux t.value (List.map label_chars ~f) in
            [
              proc
                (put
                   (pick (fun (rr, _, _) -> of_int ~width:5 rr))
                   (pick (fun (_, cc, _) -> of_int ~width:7 cc))
                   (pick (fun (_, _, ch) -> of_char ch)));
              t <-- t.value +:. 1;
              when_
                (t.value ==:. List.length label_chars - 1)
                [ t <--. 0; sm.set_next Idle ];
            ] );
          ( Idle,
            [
              when_ event.valid
                [
                  Event.Of_always.assign ev e;
                  t <--. 0;
                  sm.set_next Row;
                  when_ (e.kind ==:. 1) [ sm.set_next Tile ];
                  when_ (e.kind ==:. 2) [ sm.set_next Convert ];
                ];
            ] );
          ( Row,
            [
              t <-- t.value +:. 1; when_ row_end [ t <--. 0; sm.set_next Idle ];
            ] );
          ( Tile,
            [
              t <-- t.value +:. 1;
              when_ (t.value ==:. 3) [ t <--. 0; sm.set_next Idle ];
            ] );
          ( Convert,
            [
              when_ (t.value ==:. 0)
                [
                  proc
                    (put level_row (of_int ~width:7 61)
                       (of_char '0' |: uresize q.level 8));
                ];
              t <-- t.value +:. 1;
              when_
                (t.value <>:. 0 &: ~:bcd_busy)
                [ t <--. 0; di <--. nd - 1; started <--. 0; sm.set_next Digits ];
            ] );
          ( Digits,
            let col =
              of_int ~width:7 (80 - nd)
              +: uresize (of_int ~width:5 (nd - 1) -: di.value) 7
            in
            let show = started.value |: (dg <>:. 0) |: (di.value ==:. 0) in
            [
              if_ show
                [
                  proc (put level_row col (of_char '0' |: uresize dg 8));
                  started <--. 1;
                ]
                [ proc (put level_row col (of_char ' ')) ];
              di <-- di.value -:. 1;
              when_ (di.value ==:. 0) [ sm.set_next Idle ];
            ] );
        ];
    ];
  let write =
    (* where each room goes *)
    let room_x =
      mux q.room
        (List.init 64 ~f:(fun i -> of_int ~width:9 (4 + (38 * (i % 6)))))
    in
    let room_y =
      mux q.room
        (List.init 64 ~f:(fun i -> of_int ~width:8 (8 + (38 * (i / 6 % 6)))))
    in
    let col = mux2 (sm.is Row) (sel_bottom (srl t.value 2) rc_bits) q.c in
    let x = room_x +: uresize (col @: bit t.value 0) 9 in
    let y = room_y +: uresize (q.r @: bit t.value 1) 8 in
    let floor =
      mux2
        (log_shift srl q.open_ col |> lsb)
        (of_int ~width:4 14) (of_int ~width:4 13)
    in
    let heat =
      mux2 (q.value >=:. 44) (of_int ~width:4 12)
        (uresize (srl q.value 2) 4 +:. 1)
    in
    {
      Quartzite_drivers.Vga_framebuffer.Write.address =
        reg spec
          (mux2 (sm.is Clear)
             (Aof.Screen.address ~x:px.value ~y:py.value)
             (Aof.Screen.address ~x ~y));
      data =
        reg spec (mux2 (sm.is Clear) (zero 4) (mux2 (sm.is Row) floor heat));
      enable = reg spec (sm.is Clear |: sm.is Row |: sm.is Tile);
    }
  in
  let state =
    Overlay.Of_signal.pack
      {
        Overlay.text_row = out_row.value;
        text_column = out_col.value;
        text_char = out_char.value;
        text_enable = out_en.value;
      }
  in
  let create scope pixel_clock state =
    let o = Overlay.Of_signal.unpack state in
    [
      Vga.Text_mode.layer ~foreground:0xdddddd
        (module Quartzite_de10_lite.De10_lite.Device)
        scope pixel_clock ~write_clock:domain.clock
        ~write:
          {
            Quartzite_drivers.Vga_text_mode.Write.row = o.text_row;
            column = o.text_column;
            character = o.text_char;
            enable = o.text_enable;
          }
        ~scroll:(zero 5);
    ]
  in
  { Aof.Day_intf.event_ready = sm.is Idle; write; layers = { state; create } }

  (* placeholder *)
let reference input = (Int64.of_int (String.length input), Int64.of_int 0)
