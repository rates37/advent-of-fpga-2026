open! Base
open Hardcaml
open Signal
module Vga = Quartzite_de10_lite.De10_lite.Peripherals.Vga

let number = 6
let id_bits = 11
let d_bits = 7
let unvisited = (1 lsl d_bits) - 1
let c_bits = 6
let targets = [ (1, (47, 30)); (2, (29, 59)); (3, (56, 35)) ]
let wanted = 2026
let colours = 11

let palette =
  [|
    0;
    255;
    26367;
    52479;
    65484;
    65382;
    65280;
    6749952;
    13434624;
    16763904;
    16737792;
    16711680;
    5592405;
    0;
    0;
    0;
  |]

let marks = 5

module Event = struct
  (* type([kind]) 0: a light exists (from the scan). 
                  1: search 1 reached it. 
                  2: search 2 reached it so its place in the grid is known.
                  3: done, with the orientation and where the marked lights are *)
  type 'a t = {
    kind : 'a; [@bits 2]
    id : 'a; [@bits id_bits]
    da : 'a; [@bits d_bits]
    x : 'a; [@bits c_bits]
    y : 'a; [@bits c_bits]
    side : 'a; [@bits c_bits]
    turn : 'a; [@bits 3]
    mx : 'a array; [@length marks] [@bits c_bits]
    my : 'a array; [@length marks] [@bits c_bits]
    middle : 'a; [@bits id_bits]
    ax : 'a; [@bits 8]
    ay : 'a; [@bits 8]
  }
  [@@deriving hardcaml]
end

(* turn [t] (bit 2 swaps x and y, bits 1 and 0 flip them) of a point on a grid of side h + 1 *)
let turn t ~h (x, y) =
  let a = mux2 (bit t 2) y x and b = mux2 (bit t 2) x y in
  (mux2 (bit t 1) (h -: a) a, mux2 (bit t 0) (h -: b) b)

module State = struct
  type t =
    | Clear
    | Parse
    | Rd_a
    | Wr_a
    | Rd_b
    | Wr_b
    | Scan_rd
    | Scan_chk
    | Seen
    | Found
    | Send
    | Pop
    | Load
    | Deg
    | Adj
    | Adj_q
    | Look
    | Check
    | Next
    | Pass_end
    | Find_rd
    | Find_chk
    | Solve
    | Send_done
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let solver _ (domain : Quartzite.Domain.t) ~(input : Aof.Input_stream.t)
    ~event_ready =
  let spec = Quartzite.Domain.reg_spec domain in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let v w = Variable.reg spec ~width:w in
  let c = v id_bits in
  let num = v 12 in
  let has = v 1 in
  let dash = v 1 in
  let last = v 1 in
  let a = v id_bits in
  let b = v id_bits in
  let ncorners = v 3 in
  let corners = Array.init 4 ~f:(fun _ -> v id_bits) in
  let pass = v 1 in
  let src = v 1 in
  let head = v id_bits in
  let tail = v (id_bits + 1) in
  let w = v id_bits in
  let nd = v d_bits in
  let da_w = v d_bits in
  let vid = v id_bits in
  let dv = v d_bits in
  let deg = v 3 in
  let slot = v 2 in
  let maxd = v d_bits in
  let h = v c_bits in
  let fk = v 2 in
  let middle = v id_bits in

  (* where light 1 2 3 and 2026 are and if they've been found yet *)
  let wanted_ids = List.map targets ~f:fst @ [ wanted ] in
  let px = Array.init 4 ~f:(fun _ -> v c_bits) in
  let py = Array.init 4 ~f:(fun _ -> v c_bits) in
  let got = Array.init 4 ~f:(fun _ -> v 1) in
  let turn_r = v 3 in
  let ax = v 8 in
  let ay = v 8 in
  let error = v 1 in
  let finished = v 1 in
  let byte = input.byte in
  let is_digit = byte >=: of_char '0' &: (byte <=: of_char '9') in
  let num_now =
    mux2 is_digit
      (sll num.value 3 +: sll num.value 1 +: uresize (sel_bottom byte 4) 12)
      num.value
  in
  let separator = byte ==: of_char ',' |: (byte ==: of_char '\n') in
  let edge_ends =
    separator |: input.last &: dash.value &: (has.value |: is_digit)
  in

  (* how many wires each light has so far and neighbours *)
  let cnt_addr =
    mux sm.current
      (List.map State.all ~f:(function
        | Clear -> c.value
        | Rd_a | Wr_a -> a.value
        | Rd_b | Wr_b -> b.value
        | Scan_rd | Scan_chk -> c.value
        | _ -> vid.value))
  in
  let cnt = wire 3 in
  let full = cnt ==:. 4 in
  cnt
  <== (Ram.create ~collision_mode:Read_before_write ~size:(1 lsl id_bits)
         ~write_ports:
           [|
             {
               write_clock = domain.clock;
               write_address = cnt_addr;
               write_enable = sm.is Clear |: (sm.is Wr_a |: sm.is Wr_b &: ~:full);
               write_data = mux2 (sm.is Clear) (zero 3) (cnt +:. 1);
             };
           |]
         ~read_ports:
           [|
             {
               read_clock = domain.clock;
               read_address = cnt_addr;
               read_enable = vdd;
             };
           |]
         ()).(0);

  let adj =
    (Ram.create ~collision_mode:Read_before_write
       ~size:(1 lsl (id_bits + 2))
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address =
               mux2 (sm.is Wr_a) a.value b.value @: sel_bottom cnt 2;
             write_enable = sm.is Wr_a |: sm.is Wr_b &: ~:full;
             write_data = mux2 (sm.is Wr_a) b.value a.value;
           };
         |]
       ~read_ports:
         [|
           {
             read_clock = domain.clock;
             read_address = vid.value @: slot.value;
             read_enable = vdd;
           };
         |]
       ()).(0)
  in

  (* distance from A and from B *)
  let corner =
    mux fk.value (Array.to_list (Array.map corners ~f:(fun r -> r.value)))
  in
  let dist_addr =
    mux2 (sm.is Clear) c.value
      (mux2 (sm.is Find_rd |: sm.is Find_chk) corner w.value)
  in
  let dist p =
    (Ram.create ~collision_mode:Read_before_write ~size:(1 lsl id_bits)
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = dist_addr;
             write_enable = sm.is Clear |: (sm.is Found &: (pass.value ==:. p));
             write_data =
               mux2 (sm.is Clear) (of_int ~width:d_bits unvisited) nd.value;
           };
         |]
       ~read_ports:
         [|
           {
             read_clock = domain.clock;
             read_address = dist_addr;
             read_enable = vdd;
           };
         |]
       ()).(0)
  in

  let dist_a = dist 0 in
  let dist_b = dist 1 in
  let queue =
    (Ram.create ~collision_mode:Read_before_write ~size:(1 lsl id_bits)
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = sel_bottom tail.value id_bits;
             write_enable = sm.is Found;
             write_data = nd.value @: w.value;
           };
         |]
       ~read_ports:
         [|
           {
             read_clock = domain.clock;
             read_address = head.value;
             read_enable = vdd;
           };
         |]
       ()).(0)
  in

  let gx =
    uresize
      (srl (uresize da_w.value 8 -: uresize nd.value 8 +: uresize h.value 8) 1)
      c_bits
  in
  let gy =
    uresize
      (srl (uresize da_w.value 8 +: uresize nd.value 8 -: uresize h.value 8) 1)
      c_bits
  in
  let start_search p corner_id ~da =
    [
      pass <--. p;
      w <-- corner_id;
      nd <--. 0;
      da_w <-- da;
      head <--. 0;
      tail <--. 0;
      src <--. 1;
      sm.set_next Found;
    ]
  in

  (* part 2, each of the 8 orientations and the needed offset *)
  let solve =
    List.init 8 ~f:(fun t ->
        let t = of_int ~width:3 t in
        let at k = turn t ~h:h.value (px.(k).value, py.(k).value) in
        let off k =
          let u, v = at k in
          let tx, ty = snd (List.nth_exn targets k) in
          (of_int ~width:8 tx -: uresize u 8, of_int ~width:8 ty -: uresize v 8)
        in
        let ox, oy = off 0 in
        let fits =
          List.init
            (List.length targets - 1)
            ~f:(fun k ->
              let x, y = off (k + 1) in
              x ==: ox &: (y ==: oy))
          |> reduce ~f:( &: )
        in
        let u, v = at 3 in
        (fits, t, uresize u 8 +: ox, uresize v 8 +: oy))
  in
  let solved, best_t, best_x, best_y =
    List.fold_right solve
      ~init:(gnd, zero 3, zero 8, zero 8)
      ~f:(fun (f, t, x, y) (f', t', x', y') ->
        (f |: f', mux2 f t t', mux2 f x x', mux2 f y y'))
  in

  compile
    [
      sm.switch
        [
          ( Clear,
            [
              c <-- c.value +:. 1;
              when_ (c.value ==:. (1 lsl id_bits) - 1) [ sm.set_next Parse ];
            ] );
          ( Parse,
            [
              when_ input.valid
                [
                  last <-- input.last;
                  if_ is_digit
                    [
                      num <-- num_now;
                      has <--. 1;
                      when_ (num_now >:. (1 lsl id_bits) - 1) [ error <--. 1 ];
                    ]
                    [
                      if_
                        (byte ==: of_char '-')
                        [
                          a <-- sel_bottom num.value id_bits;
                          num <--. 0;
                          has <--. 0;
                          dash <--. 1;
                        ]
                        [
                          when_
                            (~:separator &: (byte <>: of_char '\r'))
                            [ error <--. 1 ];
                        ];
                    ];
                  if_ edge_ends
                    [
                      b <-- sel_bottom num_now id_bits;
                      num <--. 0;
                      has <--. 0;
                      when_ (byte ==: of_char '\n') [ dash <--. 0 ];
                      sm.set_next Rd_a;
                    ]
                    [
                      when_
                        (byte ==: of_char '\n')
                        [ dash <--. 0; num <--. 0; has <--. 0 ];
                      when_ input.last [ c <--. 0; sm.set_next Scan_rd ];
                    ];
                ];
            ] );
          (Rd_a, [ sm.set_next Wr_a ]);
          (Wr_a, [ when_ full [ error <--. 1 ]; sm.set_next Rd_b ]);
          (Rd_b, [ sm.set_next Wr_b ]);
          ( Wr_b,
            [
              when_ full [ error <--. 1 ];
              if_ last.value
                [ c <--. 0; sm.set_next Scan_rd ]
                [ sm.set_next Parse ];
            ] );
          (Scan_rd, [ sm.set_next Scan_chk ]);
          ( Scan_chk,
            let next =
              [
                c <-- c.value +:. 1;
                if_
                  (c.value ==:. (1 lsl id_bits) - 1)
                  [
                    if_ (ncorners.value ==:. 0)
                      [ error <--. 1; finished <--. 1; sm.set_next Done ]
                      (start_search 0 corners.(0).value ~da:(zero d_bits));
                  ]
                  [ sm.set_next Scan_rd ];
              ]
            in
            [
              when_
                (cnt ==:. 2 &: (ncorners.value <:. 4))
                [
                  proc
                    (Array.to_list
                       (Array.mapi corners ~f:(fun i r ->
                            when_ (ncorners.value ==:. i) [ r <-- c.value ])));
                  ncorners <-- ncorners.value +:. 1;
                ];
              if_ (cnt <>:. 0) [ sm.set_next Seen ] next;
            ] );
          ( Seen,
            [
              when_ event_ready
                [
                  c <-- c.value +:. 1;
                  if_
                    (c.value ==:. (1 lsl id_bits) - 1)
                    [
                      if_ (ncorners.value ==:. 0)
                        [ error <--. 1; finished <--. 1; sm.set_next Done ]
                        (start_search 0 corners.(0).value ~da:(zero d_bits));
                    ]
                    [ sm.set_next Scan_rd ];
                ];
            ] );
          ( Found,
            [
              tail <-- tail.value +:. 1;
              when_ (nd.value >: maxd.value) [ maxd <-- nd.value ];
              when_ pass.value
                [
                  when_
                    (gx ==: srl h.value 1 &: (gy ==: srl h.value 1))
                    [ middle <-- w.value ];
                  proc
                    (List.mapi wanted_ids ~f:(fun k id ->
                         when_ (w.value ==:. id)
                           [ px.(k) <-- gx; py.(k) <-- gy; got.(k) <--. 1 ]));
                ];
              sm.set_next Send;
            ] );
          ( Send,
            [
              when_ event_ready
                [
                  if_ src.value
                    [ src <--. 0; sm.set_next Pop ]
                    [ sm.set_next Next ];
                ];
            ] );
          ( Pop,
            [
              if_
                (uresize head.value (id_bits + 1) ==: tail.value)
                [ sm.set_next Pass_end ]
                [ sm.set_next Load ];
            ] );
          ( Load,
            [
              vid <-- sel_bottom queue id_bits;
              dv <-- sel_top queue d_bits;
              sm.set_next Deg;
            ] );
          (Deg, [ sm.set_next Adj ]);
          (Adj, [ when_ (slot.value ==:. 0) [ deg <-- cnt ]; sm.set_next Adj_q ]);
          (Adj_q, [ w <-- adj; sm.set_next Look ]);
          (Look, [ sm.set_next Check ]);
          ( Check,
            [
              if_
                (mux2 pass.value dist_b dist_a ==:. unvisited)
                [ da_w <-- dist_a; nd <-- dv.value +:. 1; sm.set_next Found ]
                [ sm.set_next Next ];
            ] );
          ( Next,
            [
              if_
                (uresize slot.value 3 ==: deg.value -:. 1)
                [ slot <--. 0; head <-- head.value +:. 1; sm.set_next Pop ]
                [ slot <-- slot.value +:. 1; sm.set_next Adj ];
            ] );
          ( Pass_end,
            [
              if_ pass.value
                [ sm.set_next Solve ]
                [
                  h <-- uresize (srl maxd.value 1) c_bits;
                  fk <--. 0;
                  sm.set_next Find_rd;
                ];
            ] );
          (Find_rd, [ sm.set_next Find_chk ]);
          ( Find_chk,
            [
              if_
                (dist_a ==: uresize h.value d_bits)
                (start_search 1 corner ~da:(uresize h.value d_bits))
                [
                  if_
                    (uresize fk.value 3 ==: ncorners.value -:. 1)
                    [ error <--. 1; finished <--. 1; sm.set_next Done ]
                    [ fk <-- fk.value +:. 1; sm.set_next Find_rd ];
                ];
            ] );
          ( Solve,
            [
              turn_r <-- best_t;
              ax <-- best_x;
              ay <-- best_y;
              when_
                (~:solved
                |: ~:(Array.fold got ~init:vdd ~f:(fun acc g -> acc &: g.value))
                )
                [ error <--. 1 ];
              sm.set_next Send_done;
            ] );
          ( Send_done,
            [ when_ event_ready [ finished <--. 1; sm.set_next Done ] ] );
          (Done, []);
        ];
    ];

  let answer ?point valid value =
    {
      Aof.Day_intf.point;
      valid = reg spec valid;
      value = reg spec (uresize value 64);
    }
  in
  let mark_xy =
    Array.append
      [| (srl h.value 1, srl h.value 1) |]
      (Array.init 4 ~f:(fun k -> (px.(k).value, py.(k).value)))
  in
  {
    Aof.Day_intf.input_ready = sm.is Parse;
    event =
      {
        valid = sm.is Seen |: sm.is Send |: sm.is Send_done;
        data =
          {
            Event.kind =
              mux2 (sm.is Seen) (zero 2)
                (mux2 (sm.is Send_done) (of_int ~width:2 3)
                   (uresize pass.value 2 +:. 1));
            id = mux2 (sm.is Seen) c.value w.value;
            da = mux2 pass.value da_w.value nd.value;
            x = gx;
            y = gy;
            side = h.value +:. 1;
            turn = turn_r.value;
            mx = Array.map mark_xy ~f:fst;
            my = Array.map mark_xy ~f:snd;
            middle = middle.value;
            ax = ax.value;
            ay = ay.value;
          };
      };
    part1 = answer finished.value middle.value;
    (* x,y as the value x * 100 + y (shown as x.y on the displays) *)
    part2 =
      answer ~point:2 finished.value
        (uresize (ax.value *: of_int ~width:7 100) 16 +: uresize ay.value 16);
    error = error.value;
  }

(* visualiserr *)
let timing = Quartzite_drivers.Vga.Timing.vga_640x480_60
let tangle_x = 8
let tangle_y = 32
let grid_x = 124
let grid_y = 32

let labels =
  [
    (0, 24, "    Day 6: Obscured Airfield    ");
    (1, 2, "Part 1:");
    (1, 42, "Part 2:");
    (3, 2, "the manual");
    (3, 31, "the grid");
  ]

let captions =
  [
    "reading the input and finding the corners ";
    "search 1: distance from corner A          ";
    "search 2: each light moving to its place  ";
    "oriented so lights 1, 2 and 3 fit         ";
  ]

let mark_colours = [ 0xffffff; 0xff5555; 0xff5555; 0xff5555; 0xffff55 ]

module Overlay = struct
  type 'a t = {
    show : 'a;
    bx : 'a array; [@length marks] [@bits 9]
    by : 'a array; [@length marks] [@bits 8]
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
    | Caption
    | Idle
    | Tangle
    | Grid
    | Turn_rd
    | Turn_draw
    | Numbers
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
  let n = v 7 in
  let px = v 9 in
  let py = v 8 in
  let cx = v c_bits in
  let cy = v c_bits in
  let last_kind = v 2 in
  let show = v 1 in
  let bx = Array.init marks ~f:(fun _ -> v 9) in
  let by = Array.init marks ~f:(fun _ -> v 8) in

  let colour_of da =
    let band = srl da 3 in
    mux2 (band >=:. colours - 1) (of_int ~width:4 colours) (uresize band 4 +:. 1)
  in
  let h = q.side -:. 1 in

  let grid_ram =
    (Ram.create ~collision_mode:Read_before_write
       ~size:(1 lsl (2 * c_bits))
       ~write_ports:
         [|
           {
             write_clock = domain.clock;
             write_address = q.y @: q.x;
             write_enable = sm.is Grid &: (px.value ==:. 0) &: (py.value ==:. 0);
             write_data = colour_of q.da;
           };
         |]
       ~read_ports:
         [|
           {
             read_clock = domain.clock;
             read_address = cy.value @: cx.value;
             read_enable = vdd;
           };
         |]
       ()).(0)
  in

  let cell_at x0 pitch (x, y) =
    ( uresize (uresize x 9 *: of_int ~width:3 pitch) 9 +:. x0,
      uresize (uresize y 8 *: of_int ~width:3 pitch) 8 )
  in
  let grid_cell (x, y) =
    let x', y' = cell_at grid_x 4 (x, y) in
    (x', y' +:. grid_y)
  in

  let tangle_cell =
    ( sll (uresize (sel_bottom q.id 5) 9) 1
      +: uresize (sel_bottom q.id 5) 9
      +:. tangle_x,
      let r = uresize (srl q.id 5) 8 in
      sll r 1 +: r +:. tangle_y )
  in

  let turned = turn q.turn ~h (cx.value, cy.value) in
  let paint size after =
    [
      px <-- px.value +:. 1;
      when_
        (px.value ==:. size - 1)
        [
          px <--. 0;
          py <-- py.value +:. 1;
          when_ (py.value ==:. size - 1) [ py <--. 0; proc after ];
        ];
    ]
  in

  let label_chars =
    List.concat_map labels ~f:(fun (row, col, s) ->
        String.to_list s |> List.mapi ~f:(fun i c -> (row, col + i, c)))
  in
  let caption_len = String.length (List.hd_exn captions) in
  let step last next =
    [
      n <-- n.value +:. 1;
      when_ (n.value ==:. last) [ n <--. 0; sm.set_next next ];
    ]
  in
  (* caption if the phase changed *)
  let finish =
    [
      last_kind <-- q.kind;
      if_
        (q.kind <>: last_kind.value)
        [ sm.set_next Caption ]
        [ sm.set_next Idle ];
    ]
  in

  compile
    [
      sm.switch
        [
          ( Clear,
            [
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
          (Labels, step (List.length label_chars - 1) Caption);
          (Caption, step (caption_len - 1) Idle);
          ( Idle,
            [
              when_ event.valid
                [
                  Event.Of_always.assign ev e;
                  if_ (e.kind ==:. 3)
                    [ cx <--. 0; cy <--. 0; sm.set_next Turn_rd ]
                    [ sm.set_next Tangle ];
                ];
            ] );
          (Tangle, paint 2 [ if_ (q.kind ==:. 2) [ sm.set_next Grid ] finish ]);
          (Grid, paint 3 finish);
          (Turn_rd, [ sm.set_next Turn_draw ]);
          ( Turn_draw,
            paint 3
              [
                cx <-- cx.value +:. 1;
                sm.set_next Turn_rd;
                when_ (cx.value ==: h)
                  [
                    cx <--. 0;
                    cy <-- cy.value +:. 1;
                    when_ (cy.value ==: h)
                      [
                        show <--. 1;
                        proc
                          (List.init marks ~f:(fun k ->
                               let x, y =
                                 grid_cell (turn q.turn ~h (q.mx.(k), q.my.(k)))
                               in
                               proc [ bx.(k) <-- x; by.(k) <-- y ]));
                        sm.set_next Numbers;
                      ];
                  ];
              ] );
          (Numbers, step 8 Caption);
        ];
    ];

  let write =
    let colour =
      mux2 (sm.is Tangle)
        (mux q.kind [ of_int ~width:4 12; colour_of q.da; zero 4; zero 4 ])
        (mux2 (sm.is Grid) (colour_of q.da) grid_ram)
    in
    let x0, y0 =
      ( mux2 (sm.is Tangle) (fst tangle_cell)
          (mux2 (sm.is Grid)
             (fst (grid_cell (q.x, q.y)))
             (fst (grid_cell turned))),
        mux2 (sm.is Tangle) (snd tangle_cell)
          (mux2 (sm.is Grid)
             (snd (grid_cell (q.x, q.y)))
             (snd (grid_cell turned))) )
    in
    let address =
      mux2 (sm.is Clear)
        (Aof.Screen.address ~x:px.value ~y:py.value)
        (Aof.Screen.address
           ~x:(x0 +: uresize px.value 9)
           ~y:(y0 +: uresize py.value 8))
    in
    {
      Quartzite_drivers.Vga_framebuffer.Write.address = reg spec address;
      data = reg spec (mux2 (sm.is Clear) (zero 4) colour);
      enable =
        reg spec (sm.is Clear |: sm.is Tangle |: sm.is Grid |: sm.is Turn_draw);
    }
  in

  let nd = reg spec n.value in
  let at_ row col c =
    concat_msb [ of_int ~width:5 row; of_int ~width:7 col; c ]
  in
  let label =
    mux nd
      (List.map label_chars ~f:(fun (row, col, c) -> at_ row col (of_char c)))
  in
  let caption =
    mux nd
      (List.init caption_len ~f:(fun i ->
           at_ 28 (2 + i)
             (mux q.kind (List.map captions ~f:(fun s -> of_char s.[i])))))
  in

  let numbers =
    let middle =
      Aof.Decimal.chars (reg spec (Aof.Decimal.of_binary q.middle ~digits:4))
    in
    let ax =
      Aof.Decimal.chars (reg spec (Aof.Decimal.of_binary q.ax ~digits:2))
    in
    let ay =
      Aof.Decimal.chars (reg spec (Aof.Decimal.of_binary q.ay ~digits:2))
    in
    mux nd
      (List.mapi middle ~f:(fun i c -> at_ 1 (10 + i) c)
      @ List.mapi ax ~f:(fun i c -> at_ 1 (50 + i) c)
      @ [ at_ 1 52 (of_char ',') ]
      @ List.mapi ay ~f:(fun i c -> at_ 1 (53 + i) c))
  in

  let text =
    reg spec
      (mux2
         (reg spec (sm.is Labels))
         label
         (mux2 (reg spec (sm.is Caption)) caption numbers))
  in
  let text_enable =
    reg spec (reg spec (sm.is Labels |: sm.is Caption |: sm.is Numbers))
  in
  let state =
    Overlay.Of_signal.pack
      {
        Overlay.show = show.value;
        bx = Array.map bx ~f:(fun r -> r.value);
        by = Array.map by ~f:(fun r -> r.value);
        text_row = select text 19 15;
        text_column = select text 14 8;
        text_char = select text 7 0;
        text_enable;
      }
  in

  let create scope pixel_clock state =
    let o = Overlay.Of_signal.unpack state in
    let text =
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
        ~scroll:(zero 5)
    in
    let pspec =
      Quartzite.Domain.reg_spec
        (Quartzite_drivers.Vga.Pixel_clock.domain pixel_clock)
    in
    let boxes =
      Quartzite_drivers.Vga.Layer.build timing ~latency:1 ~f:(fun ~x ~y ->
          let frame s = reg pspec ~enable:(x ==:. 0 &: (y ==:. 0)) s in
          let x = uresize x 12 and y = uresize y 12 in
          (* 2 pixel frame just outside 3 x 3 cell *)
          let inside lo v pad =
            let lo = sll (uresize (frame lo) 12) 1 in
            v +:. pad >=: lo &: (v <: lo +:. 6 +:. pad)
          in
          let hit k =
            let ix = inside o.bx.(k) x and iy = inside o.by.(k) y in
            ix 4 &: iy 4 &: ~:(ix 2 &: iy 2)
          in
          let colour =
            List.foldi mark_colours ~init:(of_int ~width:24 0)
              ~f:(fun k acc c -> mux2 (hit k) (of_int ~width:24 c) acc)
          in
          let any = List.init marks ~f:hit |> reduce ~f:( |: ) in
          {
            Quartzite_drivers.Vga.Layer.colour =
              Vga.of_rgb24_signal (reg pspec colour);
            opaque = reg pspec (frame o.show &: any);
          })
    in
    [ boxes; text ]
  in
  { Aof.Day_intf.event_ready = sm.is Idle; write; layers = { state; create } }

let reference input =
  let adj = Hashtbl.create (module Int) in
  let link x y = Hashtbl.add_multi adj ~key:x ~data:y in
  String.split_lines input
  |> List.iter ~f:(fun l ->
      match String.lsplit2 (String.strip l) ~on:'-' with
      | None -> ()
      | Some (x, rest) ->
          let x = Int.of_string x in
          String.split rest ~on:','
          |> List.iter ~f:(fun y ->
              let y = Int.of_string y in
              link x y;
              link y x));
  let bfs s =
    let d = Hashtbl.create (module Int) in
    Hashtbl.set d ~key:s ~data:0;
    let q = Queue.of_list [ s ] in
    while not (Queue.is_empty q) do
      let x = Queue.dequeue_exn q in
      List.iter (Hashtbl.find_multi adj x) ~f:(fun y ->
          if not (Hashtbl.mem d y) then (
            Hashtbl.set d ~key:y ~data:(Hashtbl.find_exn d x + 1);
            Queue.enqueue q y))
    done;
    d
  in
  let ids = Hashtbl.keys adj |> List.sort ~compare:Int.compare in
  let corners =
    List.filter ids ~f:(fun x -> List.length (Hashtbl.find_multi adj x) = 2)
  in
  let da = bfs (List.hd_exn corners) in
  let h = Hashtbl.fold da ~init:0 ~f:(fun ~key:_ ~data m -> max m data) / 2 in
  let cb = List.find_exn corners ~f:(fun x -> Hashtbl.find_exn da x = h) in
  let db = bfs cb in
  let pos x =
    let a = Hashtbl.find_exn da x and b = Hashtbl.find_exn db x in
    ((a - b + h) / 2, (a + b - h) / 2)
  in
  let middle =
    List.find_exn ids ~f:(fun x -> [%equal: int * int] (pos x) (h / 2, h / 2))
  in
  let part2 =
    List.find_map (List.init 8 ~f:Fn.id) ~f:(fun t ->
        let at x =
          let a, b = pos x in
          let a, b = if t land 4 <> 0 then (b, a) else (a, b) in
          ( (if t land 2 <> 0 then h - a else a),
            if t land 1 <> 0 then h - b else b )
        in
        let off (id, (tx, ty)) =
          let u, v = at id in
          (tx - u, ty - v)
        in
        let o = off (List.hd_exn targets) in
        if List.for_all targets ~f:(fun t -> [%equal: int * int] (off t) o) then
          let u, v = at wanted in
          Some (((u + fst o) * 100) + v + snd o)
        else None)
  in
  (Int64.of_int middle, Int64.of_int (Option.value part2 ~default:0))
