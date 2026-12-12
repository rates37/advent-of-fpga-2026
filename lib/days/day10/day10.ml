open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 10

(* table entry is 16 words (robots in 1 to 12, the parent in 14 and 15) *)
let max_robots = 12
let max_cols = 128
let row_bits = 6
let col_bits = 7
let cell_bits = row_bits + col_bits
let d_bits = 12
let far = (1 lsl d_bits) - 1
let g_bits = 10
let slot_bits = 19
let queue_base = 1 lsl 23

(* map tiles *)
let open_ = 0
let wall = 1
let shelter = 2

(* 0 background, 1 wall, 2 shelter, 3-8 robots, 9-14 trails *)
let robot_colours =
  [ 0xff5555; 0x55ff55; 0x5599ff; 0xffff55; 0xff55ff; 0x55ffff ]

let palette =
  Array.init 16 ~f:(fun i ->
      match i with
      | 1 -> 0x3c3c3c
      | 2 -> 0x0060a0
      | i when i >= 3 && i <= 8 -> List.nth_exn robot_colours (i - 3)
      | i when i >= 9 && i <= 14 ->
          (List.nth_exn robot_colours (i - 9) lsr 1) land 0x7f7f7f
      | _ -> 0)

module Event = struct
  (* [kind] 
        0: a row of the region's map.
        1: the region's robots, and part 1 for it in [value].
        2: part 2's search so far ([f], [count] states taken off the queues)
        3: one move of the answer being replayed, robots in [pos]
        4: the region's done, its part 2 in [value]
        5: done *)
  type 'a t = {
    kind : 'a; [@bits 3]
    region : 'a; [@bits 3]
    row : 'a; [@bits row_bits]
    cells : 'a array; [@length max_cols] [@bits 2]
    width : 'a; [@bits col_bits]
    height : 'a; [@bits row_bits]
    k : 'a; [@bits 5]
    pos : 'a array; [@length max_robots] [@bits cell_bits]
    f : 'a; [@bits g_bits]
    count : 'a; [@bits 24]
    step : 'a; [@bits g_bits]
    dir : 'a; [@bits 2]
    value : 'a; [@bits 20]
    part1 : 'a; [@bits 40]
    part2 : 'a; [@bits 40]
  }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Parse
    (* distances *)
    | Dclear
    | Seed
    | Bfs_pop
    | Bfs_load
    | Bfs_self
    | Bfs_look
    | Bfs_check
    | Sum
    | Sum_read
    (* map and robots to the screen *)
    | Show
    | Show_send
    | Show_robots
    (* part 2 *)
    | Tclear
    | Pop
    | Pop2
    | Load
    | Load_robots
    | Gen
    | Gen_a
    | Gen_m
    | Gen_d
    | Probe
    | Probe_v
    | Probe_g
    | Probe_cmp
    | Store
    | Push
    | Next_dir
    | Path
    | Replay
    | Replay_dir
    | Replay_a
    | Replay_m
    | Replay_send
    | Region_done
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let delta d =
  mux d
    [
      of_int ~width:cell_bits (-max_cols);
      of_int ~width:cell_bits max_cols;
      of_int ~width:cell_bits (-1);
      one cell_bits;
    ]

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready ~(mem : Aof.Day_intf.mem_response) =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let byte = input.byte in
  (* region being read *)
  let row = v row_bits in
  let col = v col_bits in
  let width = v col_bits in
  let height = v row_bits in
  let region = v 3 in
  let k = v 5 in
  let robots = Array.init max_robots ~f:(fun _ -> v cell_bits) in
  let last = v 1 in

  (* the event *)
  let pending = v 1 in
  let ev_kind = v 3 in
  let ev_row = v row_bits in
  let ev_value = v 20 in
  let cells = Array.init max_cols ~f:(fun _ -> v 2) in

  (*  distances *)
  let n = v 14 in
  let qhead = v cell_bits in
  let qtail = v cell_bits in
  let bv = v cell_bits in
  let bd = v d_bits in
  let dir = v 2 in
  let sum = v 20 in
  let part1 = v 40 in
  let part2 = v 40 in

  (* part 2: [pos] is the state being expanded, [npos] the one after instruction [dir] *)
  let pos = Array.init max_robots ~f:(fun _ -> v cell_bits) in
  let npos = Array.init max_robots ~f:(fun _ -> v cell_bits) in
  let i = v 5 in
  let f = v g_bits in
  let g = v g_bits in
  let cur = v slot_bits in
  let slot = v slot_bits in
  let hn = v d_bits in
  let moved = v 1 in
  let starting = v 1 in
  let hash = v 32 in
  let layer = v 2 in
  let heads = Array.init 3 ~f:(fun _ -> v slot_bits) in
  let tails = Array.init 3 ~f:(fun _ -> v slot_bits) in
  let push_to = v 2 in
  let word = v 2 in
  let count = v 24 in
  let stored = v g_bits in
  let step = v g_bits in
  let error = v 1 in
  let finished = v 1 in

  (* memory request  one at a time, [issued] while waiting for one *)
  let m_start = v 1
  and m_write = v 1
  and m_addr = v Aof.Day_intf.mem_address_bits
  and m_data = v 16 in
  let issued = v 1 in
  let access ~write ~addr ~data on_done =
    [
      if_ ~:(issued.value)
        [
          m_start <--. 1;
          (m_write <-- if write then vdd else gnd);
          m_addr <-- uresize addr Aof.Day_intf.mem_address_bits;
          m_data <-- uresize data 16;
          issued <--. 1;
        ]
        [ when_ mem.done_ ((issued <--. 0) :: on_done) ];
    ]
  in

  (* a table entry's word [w] (4 bits) and queue entry's word [w] (1 bit) *)
  let entry s w = uresize (s @: uresize w 4) Aof.Day_intf.mem_address_bits in
  let queue_addr l idx w =
    of_int ~width:Aof.Day_intf.mem_address_bits queue_base
    +: uresize (l @: zero 20) Aof.Day_intf.mem_address_bits
    +: uresize (idx @: w) Aof.Day_intf.mem_address_bits
  in
  let pick arr ix =
    mux ix (Array.to_list (Array.map arr ~f:(fun r -> r.Variable.value)))
  in
  let set arr ix x =
    proc
      (Array.to_list
         (Array.mapi arr ~f:(fun j r -> when_ (ix ==:. j) [ r <-- x ])))
  in
  let in_state l = List.map l ~f:sm.is |> reduce ~f:( |: ) in

  (* block RAMs: (map, distances, search's queue, answer's instructions) *)
  let ram ~size ~wa ~wd ~we ~ra =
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
  in
  let here = row.value @: col.value in
  let is_char =
    byte ==: of_char '#'
    |: (byte ==: of_char '.')
    |: (byte ==: of_char '@')
    |: (byte ==: of_char 'S')
  in
  let tile =
    mux2
      (byte ==: of_char '#')
      (of_int ~width:2 wall)
      (mux2
         (byte ==: of_char 'S')
         (of_int ~width:2 shelter) (of_int ~width:2 open_))
  in
  let parse_tile = sm.is Parse &: input.valid &: is_char &: ~:(pending.value) in
  let nb = bv.value +: delta dir.value in
  let cand = pick pos i.value +: delta dir.value in
  let map_ra = wire cell_bits and dist_ra = wire cell_bits in
  let map =
    ram ~size:(1 lsl cell_bits) ~wa:here ~wd:tile ~we:parse_tile ~ra:map_ra
  in

  (* where a robot ends up: [cand], unless that's a wall or it's start state) *)
  let np = mux2 (map ==:. wall |: starting.value) (pick pos i.value) cand in
  let dist_wa = wire cell_bits and dist_wd = wire d_bits and dist_we = wire 1 in
  let dist =
    ram ~size:(1 lsl cell_bits) ~wa:dist_wa ~wd:dist_wd ~we:dist_we ~ra:dist_ra
  in
  let q_we = wire 1 in
  let q_ra = mux2 (sm.is Bfs_pop) qhead.value (sel_bottom n.value cell_bits) in
  let queue =
    ram ~size:(1 lsl cell_bits) ~wa:qtail.value
      ~wd:(mux2 (sm.is Parse) here nb)
      ~we:q_we ~ra:q_ra
  in

  (* which table slots are in use (a bit each) *)
  let vbit = binary_to_onehot (sel_bottom slot.value 5) in
  let valid = wire 32 in
  valid
  <== ram
        ~size:(1 lsl (slot_bits - 5))
        ~wa:
          (mux2 (sm.is Tclear)
             (sel_bottom n.value (slot_bits - 5))
             (drop_bottom slot.value 5))
        ~wd:(mux2 (sm.is Tclear) (zero 32) (valid |: vbit))
        ~we:(sm.is Tclear |: (sm.is Probe_v &: (valid &: vbit ==:. 0)))
        ~ra:(drop_bottom slot.value 5);
  let reaches = sm.is Bfs_check &: (map <>:. wall) &: (dist ==:. far) in
  let path_we = wire 1 in
  let path =
    ram ~size:(1 lsl g_bits) ~wa:(step.value -:. 1) ~wd:(select mem.rdata 4 3)
      ~we:path_we ~ra:step.value
  in
  let send kind value =
    [
      pending <--. 1;
      ev_kind <--. kind;
      ev_row <-- row.value;
      ev_value <-- uresize value 20;
    ]
  in

  (* a multiplicative hash, the slot from its top bits *)
  let hash_step h p =
    uresize ((h ^: uresize p 32) *: of_int ~width:32 0x9E3779B1) 32
  in
  let slot_of h = sel_top h slot_bits in

  (* the queues for f, f+1 and f+2 take turns: layer + off, mod 3 *)
  let layer_of off =
    mux
      (uresize layer.value 3 +: uresize off 3)
      (List.map [ 0; 1; 2; 0; 1 ] ~f:(of_int ~width:2))
  in
  let at_layer arr l =
    mux l (Array.to_list (Array.map arr ~f:(fun r -> r.Variable.value)))
  in
  let empty l = at_layer heads l ==: at_layer tails l in
  let bump arr l =
    proc
      (Array.to_list
         (Array.mapi arr ~f:(fun j r ->
              when_ (l ==:. j) [ r <-- r.value +:. 1 ])))
  in
  compile
    [
      m_start <--. 0;
      when_ event_ready [ pending <--. 0 ];
      sm.switch
        [
          ( Parse,
            [
              when_
                (input.valid &: ~:(pending.value))
                [
                  last <-- input.last;
                  when_ is_char
                    [
                      col <-- col.value +:. 1;
                      when_ (col.value ==:. max_cols - 1) [ error <--. 1 ];
                      when_
                        (byte ==: of_char '@')
                        [
                          set robots k.value here;
                          if_ (k.value ==:. max_robots)
                            [ error <--. 1 ]
                            [ k <-- k.value +:. 1 ];
                        ];
                      when_
                        (byte ==: of_char 'S')
                        [ qtail <-- qtail.value +:. 1 ];
                    ];
                  when_
                    (~:is_char
                    &: (byte <>: of_char '\n')
                    &: (byte <>: of_char '\r'))
                    [ error <--. 1 ];
                  when_
                    (byte ==: of_char '\n' &: (col.value <>:. 0))
                    [
                      width <-- col.value;
                      col <--. 0;
                      row <-- row.value +:. 1;
                      height <-- row.value +:. 1;
                    ];
                  when_
                    (byte ==: of_char '\n' &: (col.value ==:. 0) |: input.last
                    &: (row.value <>:. 0 |: (col.value <>:. 0)))
                    [
                      when_
                        (col.value <>:. 0 &: (byte <>: of_char '\n'))
                        [
                          height <-- row.value +:. 1;
                          width <-- col.value +: uresize is_char col_bits;
                        ];
                      n <--. 0;
                      sm.set_next Dclear;
                    ];
                ];
            ] );
          ( Dclear,
            [
              n <-- n.value +:. 1;
              when_
                (n.value ==:. (1 lsl cell_bits) - 1)
                [ n <--. 0; sm.set_next Seed ];
            ] );
          ( Seed,
            [
              n <-- n.value +:. 1;
              when_
                (n.value ==: uresize qtail.value 14)
                [ qhead <--. 0; sm.set_next Bfs_pop ];
            ] );
          ( Bfs_pop,
            [
              if_
                (qhead.value ==: qtail.value)
                [ i <--. 0; sum <--. 0; sm.set_next Sum ]
                [ sm.set_next Bfs_load ];
            ] );
          (Bfs_load, [ bv <-- queue; sm.set_next Bfs_self ]);
          (Bfs_self, [ dir <--. 0; sm.set_next Bfs_look ]);
          ( Bfs_look,
            [ when_ (dir.value ==:. 0) [ bd <-- dist ]; sm.set_next Bfs_check ]
          );
          ( Bfs_check,
            [
              when_ reaches [ qtail <-- qtail.value +:. 1 ];
              dir <-- dir.value +:. 1;
              if_ (dir.value ==:. 3)
                [ qhead <-- qhead.value +:. 1; sm.set_next Bfs_pop ]
                [ sm.set_next Bfs_look ];
            ] );
          (* part 1: the robots' distances *)
          (Sum, [ sm.set_next Sum_read ]);
          ( Sum_read,
            [
              sum <-- sum.value +: uresize dist 20;
              when_ (dist ==:. far) [ error <--. 1 ];
              i <-- i.value +:. 1;
              if_
                (i.value ==: k.value -:. 1)
                [ n <--. 0; row <--. 0; sm.set_next Show ]
                [ sm.set_next Sum ];
            ] );
          ( Show,
            [
              when_ ~:(pending.value)
                [
                  proc
                    (Array.to_list
                       (Array.mapi cells ~f:(fun j c ->
                            when_ (n.value ==:. j + 1) [ c <-- map ])));
                  n <-- n.value +:. 1;
                  when_ (n.value ==:. max_cols) [ sm.set_next Show_send ];
                ];
            ] );
          ( Show_send,
            [
              proc (send 0 (zero 20));
              n <--. 0;
              row <-- row.value +:. 1;
              if_
                (row.value ==: height.value -:. 1)
                [ sm.set_next Show_robots ]
                [ sm.set_next Show ];
            ] );
          ( Show_robots,
            [
              when_ ~:(pending.value)
                [
                  part1
                  <-- mux2 (region.value ==:. 0) (uresize sum.value 40)
                        (uresize (part1.value *: sum.value) 40);
                  proc
                    (Array.to_list
                       (Array.mapi pos ~f:(fun j r -> r <-- robots.(j).value)));
                  proc (send 1 sum.value);
                  n <--. 0;
                  sm.set_next Tclear;
                ];
            ] );
          (* the table empties in-use bits *)
          ( Tclear,
            [
              n <-- n.value +:. 1;
              when_
                (n.value ==:. (1 lsl (slot_bits - 5)) - 1)
                [
                  starting <--. 1;
                  g <-- ones g_bits;
                  layer <--. 0;
                  proc (Array.to_list (Array.map heads ~f:(fun r -> r <--. 0)));
                  proc (Array.to_list (Array.map tails ~f:(fun r -> r <--. 0)));
                  count <--. 0;
                  sm.set_next Gen;
                ];
            ] );
          ( Pop,
            [
              if_ (empty layer.value)
                [
                  if_
                    (empty (layer_of (of_int ~width:2 1))
                    &: empty (layer_of (of_int ~width:2 2)))
                    [ error <--. 1; finished <--. 1; sm.set_next Done ]
                    [
                      layer <-- layer_of (of_int ~width:2 1);
                      f <-- f.value +:. 1;
                    ];
                ]
                (access ~write:false
                   ~addr:
                     (queue_addr layer.value (at_layer heads layer.value) gnd)
                   ~data:(zero 16)
                   [ cur <-- uresize mem.rdata slot_bits; sm.set_next Pop2 ]);
            ] );
          ( Pop2,
            access ~write:false
              ~addr:(queue_addr layer.value (at_layer heads layer.value) vdd)
              ~data:(zero 16)
              [
                cur
                <-- sel_bottom mem.rdata (slot_bits - 16)
                    @: sel_bottom cur.value 16;
                g <-- select mem.rdata (g_bits + 2) 3;
                bump heads layer.value;
                sm.set_next Load;
              ] );
          ( Load,
            access ~write:false
              ~addr:(entry cur.value (zero 4))
              ~data:(zero 16)
              [
                if_
                  (mem.rdata <>: uresize (g.value +:. 1) 16)
                  [ sm.set_next Pop ]
                  [
                    count <-- count.value +:. 1;
                    i <--. 0;
                    if_ (f.value ==: g.value)
                      [
                        slot <-- cur.value;
                        step <-- g.value;
                        word <--. 0;
                        sm.set_next Path;
                      ]
                      [ sm.set_next Load_robots ];
                  ];
              ] );
          ( Load_robots,
            access ~write:false
              ~addr:(entry cur.value (uresize i.value 4 +:. 1))
              ~data:(zero 16)
              [
                set pos i.value (sel_bottom mem.rdata cell_bits);
                i <-- i.value +:. 1;
                when_
                  (i.value ==: k.value -:. 1)
                  [
                    dir <--. 0;
                    when_
                      (sel_bottom count.value 11 ==:. 1)
                      [ proc (send 2 (zero 20)) ];
                    sm.set_next Gen;
                  ];
              ] );
          ( Gen,
            [
              when_ ~:(pending.value)
                [
                  i <--. 0;
                  hash <--. 0;
                  hn <--. 0;
                  moved <--. 0;
                  sm.set_next Gen_a;
                ];
            ] );
          (Gen_a, [ sm.set_next Gen_m ]);
          ( Gen_m,
            [
              set npos i.value np;
              when_ (np <>: pick pos i.value) [ moved <--. 1 ];
              hash <-- hash_step hash.value np;
              sm.set_next Gen_d;
            ] );
          ( Gen_d,
            let hn' = mux2 (dist >: hn.value) dist hn.value in
            [
              hn <-- hn';
              i <-- i.value +:. 1;
              if_
                (i.value ==: k.value -:. 1)
                [
                  i <--. 0;
                  slot <-- slot_of hash.value;
                  when_ starting.value [ f <-- uresize hn' g_bits ];
                  if_
                    (moved.value |: starting.value)
                    [ sm.set_next Probe ]
                    [ sm.set_next Next_dir ];
                ]
                [ sm.set_next Gen_a ];
            ] );
          (Probe, [ i <--. 0; word <--. 0; sm.set_next Probe_v ]);
          ( Probe_v,
            [
              if_
                (valid &: vbit ==:. 0)
                [ sm.set_next Store ]
                [ sm.set_next Probe_g ];
            ] );
          ( Probe_g,
            access ~write:false
              ~addr:(entry slot.value (zero 4))
              ~data:(zero 16)
              [
                stored <-- sel_bottom (mem.rdata -:. 1) g_bits;
                sm.set_next Probe_cmp;
              ] );
          ( Probe_cmp,
            access ~write:false
              ~addr:(entry slot.value (uresize i.value 4 +:. 1))
              ~data:(zero 16)
              [
                if_
                  (sel_bottom mem.rdata cell_bits <>: pick npos i.value)
                  [ slot <-- slot.value +:. 1; sm.set_next Probe ]
                  [
                    i <-- i.value +:. 1;
                    when_
                      (i.value ==: k.value -:. 1)
                      [
                        i <--. 0;
                        if_
                          (g.value +:. 1 <: stored.value)
                          [ sm.set_next Store ]
                          [ sm.set_next Next_dir ];
                      ];
                  ];
              ] );
          ( Store,
            let addr =
              mux word.value
                [
                  zero 4;
                  uresize i.value 4 +:. 1;
                  of_int ~width:4 14;
                  of_int ~width:4 15;
                ]
            in
            let data =
              mux word.value
                [
                  uresize (g.value +:. 2) 16;
                  uresize (pick npos i.value) 16;
                  uresize cur.value 16;
                  uresize (dir.value @: sel_top cur.value (slot_bits - 16)) 16;
                ]
            in
            access ~write:true ~addr:(entry slot.value addr) ~data
              [
                if_ (word.value ==:. 1)
                  [
                    i <-- i.value +:. 1;
                    when_ (i.value ==: k.value -:. 1) [ word <--. 2 ];
                  ]
                  [
                    word <-- word.value +:. 1;
                    when_ (word.value ==:. 3)
                      [
                        push_to
                        <-- sel_bottom
                              (uresize hn.value 12 +:. 1 +: uresize g.value 12
                             -: uresize f.value 12)
                              2;
                        word <--. 0;
                        sm.set_next Push;
                      ];
                  ];
              ] );
          ( Push,
            let l = layer_of push_to.value in
            let data =
              mux2 (word.value ==:. 0) (uresize slot.value 16)
                (uresize
                   ((g.value +:. 1) @: sel_top slot.value (slot_bits - 16))
                   16)
            in
            access ~write:true
              ~addr:(queue_addr l (at_layer tails l) (lsb word.value))
              ~data
              [
                word <-- word.value +:. 1;
                when_ (word.value ==:. 1)
                  [ word <--. 0; bump tails l; sm.set_next Next_dir ];
              ] );
          ( Next_dir,
            [
              if_ starting.value
                [ starting <--. 0; sm.set_next Pop ]
                [
                  dir <-- dir.value +:. 1;
                  if_ (dir.value ==:. 3) [ sm.set_next Pop ] [ sm.set_next Gen ];
                ];
            ] );
          ( Path,
            [
              if_ (step.value ==:. 0)
                [
                  proc
                    (Array.to_list
                       (Array.mapi pos ~f:(fun j r -> r <-- robots.(j).value)));
                  sm.set_next Replay;
                ]
                (access ~write:false
                   ~addr:
                     (entry slot.value
                        (mux2 (word.value ==:. 0) (of_int ~width:4 14)
                           (of_int ~width:4 15)))
                   ~data:(zero 16)
                   [
                     if_ (word.value ==:. 0)
                       [ cur <-- uresize mem.rdata slot_bits; word <--. 1 ]
                       [
                         slot
                         <-- sel_bottom mem.rdata (slot_bits - 16)
                             @: sel_bottom cur.value 16;
                         step <-- step.value -:. 1;
                         word <--. 0;
                       ];
                   ]);
            ] );
          ( Replay,
            [
              if_ (step.value ==: g.value)
                [ sm.set_next Region_done ]
                [ sm.set_next Replay_dir ];
            ] );
          (Replay_dir, [ dir <-- path; i <--. 0; sm.set_next Replay_a ]);
          (Replay_a, [ sm.set_next Replay_m ]);
          ( Replay_m,
            [
              set pos i.value np;
              i <-- i.value +:. 1;
              if_
                (i.value ==: k.value -:. 1)
                [ sm.set_next Replay_send ]
                [ sm.set_next Replay_a ];
            ] );
          ( Replay_send,
            [
              when_ ~:(pending.value)
                [
                  proc (send 3 (zero 20));
                  step <-- step.value +:. 1;
                  sm.set_next Replay;
                ];
            ] );
          ( Region_done,
            [
              when_ ~:(pending.value)
                [
                  part2
                  <-- mux2 (region.value ==:. 0) (uresize g.value 40)
                        (uresize (part2.value *: g.value) 40);
                  proc (send 4 g.value);
                  if_ last.value
                    [ finished <--. 1; sm.set_next Done ]
                    [
                      row <--. 0;
                      col <--. 0;
                      k <--. 0;
                      qtail <--. 0;
                      region <-- region.value +:. 1;
                      sm.set_next Parse;
                    ];
                ];
            ] );
          (Done, []);
        ];
    ];
  map_ra
  <== mux2 (sm.is Show)
        (row.value @: sel_bottom n.value col_bits)
        (mux2 (sm.is Bfs_look) nb cand);
  dist_ra
  <== mux2 (sm.is Bfs_self) bv.value
        (mux2 (sm.is Bfs_look) nb (mux2 (sm.is Sum) (pick robots i.value) np));
  dist_wa
  <== mux2 (sm.is Dclear)
        (sel_bottom n.value cell_bits)
        (mux2 (sm.is Seed) queue nb);
  dist_wd
  <== mux2 (sm.is Dclear) (of_int ~width:d_bits far)
        (mux2 (sm.is Seed) (zero d_bits) (bd.value +:. 1));
  dist_we <== (sm.is Dclear |: (sm.is Seed &: (n.value <>:. 0)) |: reaches);
  q_we <== (parse_tile &: (byte ==: of_char 'S') |: reaches);
  path_we <== (sm.is Path &: mem.done_ &: issued.value &: (word.value ==:. 1));
  ignore in_state;
  let answer valid value =
    {
      Aof.Day_intf.point = None;
      valid = reg spec valid;
      value = reg spec (uresize value 64);
    }
  in
  ( {
      Aof.Day_intf.input_ready = sm.is Parse &: ~:(pending.value);
      event =
        {
          valid = pending.value;
          data =
            {
              Event.kind = ev_kind.value;
              region = region.value;
              row = ev_row.value;
              cells = Array.map cells ~f:(fun c -> c.value);
              width = width.value;
              height = height.value;
              k = k.value;
              pos = Array.map pos ~f:(fun r -> r.value);
              f = f.value;
              count = count.value;
              step = step.value;
              dir = dir.value;
              value = ev_value.value;
              part1 = part1.value;
              part2 = part2.value;
            };
        };
      part1 = answer finished.value part1.value;
      part2 = answer finished.value part2.value;
      error = error.value;
    },
    {
      Aof.Day_intf.start = m_start.value;
      write = m_write.value;
      address = m_addr.value;
      data = m_data.value;
    } )

let map_top = 36
let map_h = 196
let map_w = 312

let labels =
  [
    (0, 27, "    Day 10: Icy Expanse    ");
    (1, 2, "Part 1:");
    (1, 42, "Part 2:");
    (3, 2, "region");
    (3, 14, "searching: bound");
    (3, 40, "positions");
  ]

(* the numbers: (row, column, digits) *)
let fields = [ (1, 10, 12); (1, 50, 12); (3, 31, 4); (3, 50, 8) ]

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
  type t =
    | Clear
    | Labels
    | Idle
    | Blank
    | Row
    | Robots
    | Move
    | Wipe
    | Letter
    | Convert
    | Digits
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let visualiser _ (domain : Quartzite.Domain.t)
    ~(event : Signal.t Event.t Aof.Stream.t) ~frame_tick:_ =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module Vis_state) spec in
  let v w = Variable.reg spec ~width:w in
  let e = event.data in
  let ev = Event.Of_always.reg spec in
  let q = Event.Of_always.value ev in
  let n = v 17 in
  let x = v 9 and y = v 8 in
  let c = v col_bits in
  let px = v 4 and py = v 4 in
  let i = v 5 in
  let trail = v 1 in
  let ck = v 4 in
  let x0 = v 9 and y0 = v 8 in
  let was = Array.init max_robots ~f:(fun _ -> v cell_bits) in
  let set_was ix p =
    proc
      (Array.to_list
         (Array.mapi was ~f:(fun j r -> when_ (ix ==:. j) [ r <-- p ])))
  in
  let lcol = v 7 in
  let field = v 2 in
  let digit_i = v 4 in
  let started = v 1 in

  let out_row = v 5 and out_col = v 7 and out_char = v 8 and out_en = v 1 in
  let put r col ch =
    [ out_row <-- r; out_col <-- col; out_char <-- ch; out_en <--. 1 ]
  in

  let fb_x = v 9 and fb_y = v 8 and fb_c = v 4 and fb_en = v 1 in
  let plot xx yy col =
    [ fb_x <-- xx; fb_y <-- yy; fb_c <-- col; fb_en <--. 1 ]
  in
  let label_chars =
    List.concat_map labels ~f:(fun (r, cc, s) ->
        String.to_list s |> List.mapi ~f:(fun j ch -> (r, cc + j, ch)))
  in
  (* the cell size (biggest from 1 to 8 that fits) *)
  let new_k =
    List.fold (List.range 1 9) ~init:(of_int ~width:4 1) ~f:(fun acc kk ->
        mux2
          (uresize e.width 10 <=:. map_w / kk
          &: (uresize e.height 10 <=:. map_h / kk))
          (of_int ~width:4 kk) acc)
  in
  let cell_x cc = x0.value +: uresize (uresize cc 9 *: ck.value) 9 in
  let cell_y rr = y0.value +: uresize (uresize rr 8 *: ck.value) 8 in
  let robot_colour j = of_int ~width:4 (3 + (j % 6)) in
  let colour_of j ~dim =
    mux j
      (List.init max_robots ~f:(fun jj ->
           of_int ~width:4 ((if dim then 9 else 3) + (jj % 6))))
  in
  ignore robot_colour;

  (* paints a k x k block then [after] *)
  let paint bx by col after =
    [
      proc (plot (bx +: uresize px.value 9) (by +: uresize py.value 8) col);
      px <-- px.value +:. 1;
      when_
        (px.value ==: ck.value -:. 1)
        [
          px <--. 0;
          py <-- py.value +:. 1;
          when_ (py.value ==: ck.value -:. 1) [ py <--. 0; proc after ];
        ];
    ]
  in
  let bcd_busy = wire 1 in
  let value =
    mux field.value [ q.part1; q.part2; uresize q.f 40; uresize q.count 40 ]
  in
  let digits, busy =
    Aof.Bcd.create domain ~start:(sm.is Convert &: (n.value ==:. 0)) ~value
  in
  bcd_busy <== busy;
  let fnd =
    mux field.value (List.map fields ~f:(fun (_, _, d) -> of_int ~width:4 d))
  in
  let frow =
    mux field.value (List.map fields ~f:(fun (r, _, _) -> of_int ~width:5 r))
  in
  let fcol =
    mux field.value (List.map fields ~f:(fun (_, cc, _) -> of_int ~width:7 cc))
  in
  let dg = mux digit_i.value digits in
  compile
    [
      out_en <--. 0;
      fb_en <--. 0;
      sm.switch
        [
          ( Clear,
            [
              proc (plot x.value y.value (zero 4));
              proc
                (put
                   (sel_bottom (srl (uresize y.value 9) 3) 5)
                   (sel_bottom (srl x.value 2) 7)
                   (of_char ' '));
              x <-- x.value +:. 1;
              when_
                (x.value ==:. Aof.Screen.width - 1)
                [
                  x <--. 0;
                  y <-- y.value +:. 1;
                  when_
                    (y.value ==:. Aof.Screen.height - 1)
                    [ y <--. 0; n <--. 0; sm.set_next Labels ];
                ];
            ] );
          ( Labels,
            let pick f = mux n.value (List.map label_chars ~f) in
            [
              proc
                (put
                   (pick (fun (r, _, _) -> of_int ~width:5 r))
                   (pick (fun (_, cc, _) -> of_int ~width:7 cc))
                   (pick (fun (_, _, ch) -> of_char ch)));
              n <-- n.value +:. 1;
              when_
                (n.value ==:. List.length label_chars - 1)
                [ n <--. 0; sm.set_next Idle ];
            ] );
          ( Idle,
            [
              when_ event.valid
                [
                  Event.Of_always.assign ev e;
                  c <--. 0;
                  i <--. 0;
                  trail <--. 0;
                  n <--. 0;
                  if_ (e.kind ==:. 0)
                    [
                      if_ (e.row ==:. 0)
                        [
                          ck <-- new_k;
                          x0
                          <-- uresize
                                (srl
                                   (of_int ~width:10 320
                                   -: uresize (uresize e.width 10 *: new_k) 10)
                                   1)
                                9;
                          y0
                          <-- uresize
                                (of_int ~width:9 map_top
                                +: srl
                                     (of_int ~width:9 map_h
                                     -: uresize (uresize e.height 9 *: new_k) 9
                                     )
                                     1)
                                8;
                          x <--. 0;
                          y <--. map_top;
                          sm.set_next Blank;
                        ]
                        [ sm.set_next Row ];
                    ]
                    [
                      if_ (e.kind ==:. 1)
                        [ sm.set_next Robots ]
                        [
                          if_ (e.kind ==:. 3)
                            [ sm.set_next Move ]
                            [ field <--. 0; sm.set_next Convert ];
                        ];
                    ];
                ];
            ] );
          ( Blank,
            [
              proc (plot x.value y.value (zero 4));
              x <-- x.value +:. 1;
              when_
                (x.value ==:. Aof.Screen.width - 1)
                [
                  x <--. 0;
                  y <-- y.value +:. 1;
                  when_ (y.value ==:. Aof.Screen.height - 1) [ sm.set_next Row ];
                ];
            ] );
          ( Row,
            let tile = mux c.value (Array.to_list q.cells) in
            let col =
              mux tile [ zero 4; of_int ~width:4 1; of_int ~width:4 2; zero 4 ]
            in
            paint (cell_x c.value) (cell_y q.row) col
              [
                c <-- c.value +:. 1;
                when_ (c.value ==: q.width -:. 1) [ sm.set_next Idle ];
              ] );
          ( Robots,
            let p = mux i.value (Array.to_list q.pos) in
            paint
              (cell_x (sel_bottom p col_bits))
              (cell_y (sel_top p row_bits))
              (colour_of i.value ~dim:false)
              [
                set_was i.value p;
                i <-- i.value +:. 1;
                when_
                  (i.value ==: q.k -:. 1)
                  [ n <--. 0; lcol <--. 0; sm.set_next Wipe ];
              ] );
          ( Wipe,
            [
              proc (put (of_int ~width:5 28) (uresize n.value 7) (of_char ' '));
              n <-- n.value +:. 1;
              when_ (n.value ==:. 79)
                [ field <--. 0; n <--. 0; sm.set_next Convert ];
            ] );
          ( Move,
            let p = mux i.value (Array.to_list q.pos) in
            let old =
              mux i.value (Array.to_list (Array.map was ~f:(fun r -> r.value)))
            in
            let at = mux2 trail.value p old in
            paint
              (cell_x (sel_bottom at col_bits))
              (cell_y (sel_top at row_bits))
              (mux2 trail.value
                 (colour_of i.value ~dim:false)
                 (colour_of i.value ~dim:true))
              [
                if_ ~:(trail.value)
                  [ trail <--. 1 ]
                  [
                    trail <--. 0;
                    set_was i.value p;
                    i <-- i.value +:. 1;
                    when_ (i.value ==: q.k -:. 1) [ sm.set_next Letter ];
                  ];
              ] );
          ( Letter,
            [
              proc
                (put (of_int ~width:5 28) (lcol.value +:. 2)
                   (mux q.dir
                      [ of_char 'U'; of_char 'D'; of_char 'L'; of_char 'R' ]));
              lcol <-- mux2 (lcol.value ==:. 75) (zero 7) (lcol.value +:. 1);
              sm.set_next Idle;
            ] );
          ( Convert,
            [
              (* the region number while the first number converts *)
              when_
                (field.value ==:. 0 &: (n.value ==:. 0))
                [
                  proc
                    (put (of_int ~width:5 3) (of_int ~width:7 9)
                       (of_char '0' +: uresize q.region 8 +:. 1));
                ];
              n <-- n.value +:. 1;
              when_
                (n.value <>:. 0 &: ~:bcd_busy)
                [
                  n <--. 0;
                  digit_i <-- fnd -:. 1;
                  started <--. 0;
                  sm.set_next Digits;
                ];
            ] );
          ( Digits,
            [
              proc
                (put frow
                   (fcol +: uresize (fnd -:. 1 -: digit_i.value) 7)
                   (mux2
                      (started.value |: (dg <>:. 0) |: (digit_i.value ==:. 0))
                      (of_char '0' |: uresize dg 8)
                      (of_char ' ')));
              when_ (dg <>:. 0) [ started <--. 1 ];
              digit_i <-- digit_i.value -:. 1;
              when_ (digit_i.value ==:. 0)
                [
                  field <-- field.value +:. 1;
                  if_ (field.value ==:. 3)
                    [ sm.set_next Idle ]
                    [ sm.set_next Convert ];
                ];
            ] );
        ];
    ];
  let write =
    {
      Quartzite_drivers.Vga_framebuffer.Write.address =
        Aof.Screen.address ~x:fb_x.value ~y:fb_y.value;
      data = fb_c.value;
      enable = fb_en.value;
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

let reference input =
  let regions =
    String.split_lines input |> List.map ~f:String.strip
    |> List.group ~break:(fun a b -> String.is_empty a || String.is_empty b)
    |> List.filter ~f:(fun g -> not (List.for_all g ~f:String.is_empty))
    |> List.map ~f:(fun g ->
        Array.of_list (List.filter g ~f:(Fn.non String.is_empty)))
  in
  let solve rows =
    let h = Array.length rows and w = String.length rows.(0) in
    let at (r, c) = rows.(r).[c] in
    let step (r, c) d =
      let r', c' =
        match d with
        | 0 -> (r - 1, c)
        | 1 -> (r + 1, c)
        | 2 -> (r, c - 1)
        | _ -> (r, c + 1)
      in
      if r' < 0 || c' < 0 || r' >= h || c' >= w || Char.equal (at (r', c')) '#'
      then (r, c)
      else (r', c')
    in
    let dist = Hashtbl.Poly.create () in
    let q = Queue.create () in
    for r = 0 to h - 1 do
      for c = 0 to w - 1 do
        if Char.equal rows.(r).[c] 'S' then (
          Hashtbl.set dist ~key:(r, c) ~data:0;
          Queue.enqueue q (r, c))
      done
    done;
    while not (Queue.is_empty q) do
      let p = Queue.dequeue_exn q in
      for d = 0 to 3 do
        let n = step p d in
        if not (Hashtbl.mem dist n) then (
          Hashtbl.set dist ~key:n ~data:(Hashtbl.find_exn dist p + 1);
          Queue.enqueue q n)
      done
    done;
    let robots =
      List.concat
        (List.init h ~f:(fun r ->
             List.filter_map (List.init w ~f:Fn.id) ~f:(fun c ->
                 if Char.equal rows.(r).[c] '@' then Some (r, c) else None)))
    in
    let d p = Hashtbl.find_exn dist p in
    let p1 = List.sum (module Int) robots ~f:d in
    let hf st = List.fold st ~init:0 ~f:(fun m p -> max m (d p)) in
    (* A* with a heap of (f, g, state) *)
    let best = Hashtbl.Poly.create () in
    let heap =
      Pairing_heap.create ~cmp:(fun (a, _, _) (b, _, _) -> Int.compare a b) ()
    in
    Hashtbl.set best ~key:robots ~data:0;
    Pairing_heap.add heap (hf robots, 0, robots);
    let rec go () =
      let _, g, st = Pairing_heap.pop_exn heap in
      if g > Hashtbl.find_exn best st then go ()
      else if hf st = 0 then g
      else (
        for dd = 0 to 3 do
          let n = List.map st ~f:(fun p -> step p dd) in
          match Hashtbl.find best n with
          | Some g' when g' <= g + 1 -> ()
          | _ ->
              Hashtbl.set best ~key:n ~data:(g + 1);
              Pairing_heap.add heap (g + 1 + hf n, g + 1, n)
        done;
        go ())
    in
    (p1, go ())
  in
  let results = List.map regions ~f:solve in
  ( Int64.of_int (List.fold results ~init:1 ~f:(fun a (p, _) -> a * p)),
    Int64.of_int (List.fold results ~init:1 ~f:(fun a (_, p) -> a * p)) )
