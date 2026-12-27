# Advent of FPGA 2026

This repo has my solutions to [Advent of Code 2026](https://adventofcode.com/2026), written in Hardcaml, and run on a Terasic DE10-Lite board, using [quartzite](https://github.com/rates37/quartzite) - an Ocaml library I wrote to add support for Intel/Altera FPGAs, their dev boards, and peripherals. Quartzite provides board support (the top level, pin assignments, the Quartus project, compiling, and programming/flashing the board), so there's no hand-written Verilog or Quartus GUI usage needed.

My goal this year is to be able to watch a visualisation of each puzzle get solved. Each day draws how it's solving the puzzle on a VGA monitor while it runs, at a speed that can be controlled by the user.

## Summary of Results:

| Day | Visualisation                                                                 | Logic Elements | Fmax (Slow 1200mV 85C) |
| --- | ----------------------------------------------------------------------------- | -------------- | ---------------------- |
| 1   | ID's on a conveyor belt                                                       | 3,336          | 50.2 MHz               |
| 2   | Robot going round hexagon of waypoints                                        | 1,632          | 61.0 MHz               |
| 3   | The map with every square's corners lit up as it's found                      | 7,380          | 58.4 MHz               |
| 5   | The microwave buttons, 7-segment display, and a grid showing the search space | 4,229          | 57.3 MHz               |
| 6   | Each light moving from input order to its grid position                       | 3,368          | 69.2 MHz               |
| 8   | The hops taken to reach each letter in the password                           | 2,927          | 52.5 MHz               |
| 9   | The board with tiles being deduced                                            | 6,605          | 66.4 MHz               |
| 10  | The regions shown with robots moving following the optimal path               | 6,433          | 55.4 MHz               |
| 11  | Intervals and accumulator, with program scrolling as it is executed           | 7,593          | 52.2 MHz               |
| 12  | All rooms shown with shortest path from left door                             | 13,799         | 60.2 MHz               |

Note: An Fmax of 50MHz is targeted because the DE10-lite's on-board clock is 50MHz.

# How It Works

Each day is one hardware design that solves both parts of the puzzle, and they all share the same general structure. The puzzle input streams from a ROM (containing the ASCII representation of the puzzle's input) into the solver module. The solver sends "events" describing each step that it takes to the "visualiser" module. The rate at which these events stream out is controlled by the "pacer" module, which decides how many events are emitted per video frame(s) - this lets the user control the speed of the visualisation independently of the solver's internal/max speed. The visualiser takes these events and converts them into pixels for the VGA output to display.

This general structure is (roughly) shown in the diagram below:

<p align="center">
<img src="docs/img/high-level-pipeline.png">
</p>

Only the blue boxes need to be written for each day. The rest of the pipeline, including the input stream, BCD, Pacer, and framebuffer, is shared among all days.

<!-- TODO: write docs/architecture.md to explain in more detail -->

## Each day is implemented as a Module:

Every day is an Ocaml module matching the `Aif.Day_intf.S` signature:

```ocaml
module type S = sig
  val number : int                   (* The day of the challenge *)
  val palette : int array            (* 16 colours as 0xRRGGBB ints *)
  module Event : Interface.S         (* data that the solver sends to the visualiser *)

  val solver : Scope.t -> Domain.t -> input:Input_stream.t -> event_ready:Signal.t
    -> Signal.t Event.t solver       (* input_ready, event stream, part1, part2, error *)

  val visualiser : Scope.t -> Domain.t -> event:Signal.t Event.t Stream.t
    -> frame_tick:Signal.t -> visualiser   (* event_ready, framebuffer write, layers *)

  val reference : string -> int64 * int64  (* the same puzzle in plain OCaml *)
end
```

In this interface:

- `number` is the day of the month. `Days.find` uses this to look up a module for that day
- `palette` is an array of 16 different colours that the visualiser can use, represented as 0xRRGGBB integers. The framebuffer is 4 bits per pixel, so a 'pixel' is simply an index into this lookup table, which allows the visualiser to represent the screen much more compactly.
- `Event` is a module containing the data that "one step" of the solver produces and sends to the visualiser. It is a hardcaml interface. Each day defines its own `Event` module matching this interface since each puzzle's visualisation needs different info from the solver. The information represented in an `Event` is not an entire frame, but just an "update message" to tell the visualiser how to update the framebuffer / display. `Event` should be as compactly as possible.
- `solver` implements the circuit that solves the puzzle. It gets a `Scope.t` (for naming / hierarchy), a `Domain.t` (for clock/clear signals), the input as a byte stream(`Input_stream.t` contains `valid`, `byte`, and a `last` flag for the last byte of the input), and `event_ready` (whether downstream, i.e., the pacer/visualiser, is ready to accept an event). It returns a record of:
  - `input_ready` indicates whether the solver is ready to accept the next byte of input
  - `event`: a `Stream.t` of `Event.t`, a `valid` plus the data, and is held until `event_ready` is asserted
  - `part1` and `part2`: each a 64 bit value representing the solver's outputs for the puzzle
  - `error`: indicates malformed input, or any other error encountered by the solver
- `visualiser` implements the circuit that visualises the solver's events. It gets the same `Scope.t` and `Domain.t` as the solver, the paced `Event` stream (output from the pacer), and a `frame_tick` (a one-cucle pulse at the start of each vertical blank for timing). It returns:
  - `event_ready`: whether the visualiser is ready to process the next event. It stays low while the previous event is being processed (i.e., if the visualiser is slower than the solver, this halts the solver, via the Pacer, while the animation is updated)
  - `write`: one framebuffer write port (`address`, `data` as a palette index, `enable`)
  - `layers`: `{ state; create }`for visual elements to be drawn on top of the framebuffer (e.g., text, moving elements, etc). When this is built, the pixel (VGA) clock doesn't exist, so `create` is a function that the board top / simulator calls later, once the pixel clock has been created.
- `reference` provides a plain Ocaml solution for the puzzle. The simulator uses this to check against the Hardcaml's circuit outputs for correctness

All handshakes are the same. Data moves on a clock edge where both `valid` (from the producer) and `ready` (from the consumer) are high.

#### A day with SDRAM

A few hundred kilobits of BRAM is enough for most days. Unfortunately day 10's search needs to remember up to 170k states, which each state spanning several bytes, which exceeds the on-chip BRAM. To handle that, a day can also have a port onto the board's 64 MB SDRAM. It's optional - if a day needs to use it, they match the `Day_intf.S_sdram` signature instead. Both signatures share everything in common, but the solver, and the SDRAM day's solver gets one more argument and returns one more thing:

```ocaml
module type S_sdram = sig
  include Common      (* number, palette, Event, visualiser, reference: as above *)

  val solver : Scope.t -> Domain.t -> input:Input_stream.t -> event_ready:Signal.t
    -> mem:mem_response -> Signal.t Event.t solver * mem_request
end

type mem_request = { start : Signal.t; write : Signal.t; address : Signal.t; data : Signal.t }
type mem_response = { done_ : Signal.t; rdata : Signal.t }
```

The port moves one 16-bit word at a time. `start` is a one-cycle pulse with a 25-bit word address (and the data, if writing) alongside it. `done_` pulses when it's finished, and `rdata` then holds a read's word until the next request is made. One request at a time is slow (about 10 cycles a word on the board), but it's simple and not many days need this.

# How to Run

## Setup:

You need Ocaml 5.1+, Hardcaml v0.17, and quartzite 0.1.0. Quartus is also required to program the board. (Quartus Prime Lite 18.1 used for development):

```sh
$ opam pin add quartzite git+https://github.com/rates37/quartzite#v0.1.0

$ quartzite doctor
```

`quartzite doctor` checks that it can find a Quartus installation and that the board is detected.

## Simulating:

```sh
user@machine ~/advent-of-fpga-2026 $ dune exec sim/sim.exe -- -day 1 -input inputs/examples/day01.txt -mp4 day01.mp4
part 1 ...
part 2 ...
... cycles
```

Use the `-headless` flag for the simulator to run without creating a video (runs much faster).

## Programming Board:

```sh
# Build / generate the Verilog artifacts, Quartus project, and Compile it
user@machine ~/advent-of-fpga-2026 $ dune exec bin/de10_lite.exe -- -day 1 -input inputs/day01.txt -emit-project ../quartus_build/day01 -compile

# Program the board with the generated bitstream
user@machine ~/advent-of-fpga-2026 $ quartzite program -sof ../quartus_build/day01/output_files/day01.sof
```

## Controls:

| Control  | Description                                                                              |
| -------- | ---------------------------------------------------------------------------------------- |
| KEY1     | start the run / step through one event (if in step mode)                                 |
| KEY0     | reset/restart                                                                            |
| SW3..SW0 | speed: 0 = full, 1-7 = one event every 64, 32 ... 1 frames, 8-15 = 2 to 9 events a frame |
| SW4      | step mode (up = enabled)                                                                 |
| SW9      | show part 2 on the displays instead of part 1                                            |
| SW8..SW7 | which six digits of the answer to show (0 = the lowest six)                              |
| LEDR0    | the VGA pixel clock is running                                                           |
| LEDR1    | solving                                                                                  |
| LEDR2    | part 1 done                                                                              |
| LEDR3    | part 2 done                                                                              |
| LEDR4    | the solver flagged an error (e.g. malformed input)                                       |

# Discussion

## Day 1: Dusty Shed

Day 1's problem gives a newline-separated list of integers representing container IDs. Part 1 asks for the product of the three most common IDs, and part 2 asks for the product of the three least common IDs.

### Solution Overview:

All IDs were under 1000, so my solution uses a 1024-entry table in BRAM to count the number of occurrences of each ID. A line of input (an ID) loops through four states:

- Parse: builds the ID one digit at a time, `id * 10 + digit`, reading input character by character. The multiplication is implemented as `((id << 3) + (id << 1))`.
- Read, Write: Is a read-modify-write operation on the frequency table. The table has a 1-cycle latency so it takes one cycle to read `counts[id]`, and another to write the incremented value back.
- Scan: Walks through the whole table 0-999, one ID per cycle, and rebuilds both lists of the three most and least common IDs. This is done every time a new ID is read, so the visualisation can be updated as the input is read (rather than reading the entire input before any visualisation)
- Send: Holds the event valid until the visualiser has accepted/taken it

I wanted the visualisation to show the top 3 and bottom 3 while the input is being read. For visualisation purposes, the entire frequency table takes ~$\mathcal{O}(1000)$ cycles to be scanned, which when running at the board's 50MHz clock rate, is just a few tens of microseconds, which is fast enough to be unnoticeable.

During the scan cycle, the next `(count, id)` tuple is fetched from the frequency table and is compared against the current top 3 and bottom 3 lists to determine if it should be inserted into either sorted list. Because the lists are sorted, 3 comparators (per list) can be used to efficiently find the correct insertion point.

```ocaml
let insert ~fewer l n =
  let better (c, i) (c', i') = (if fewer then c <: c' else c >: c') |: (c ==: c' &: (i <: i')) in
  let pick s (c, i) (c', i') = (mux2 s c c', mux2 s i i') in
  match l with
  | [ a0; a1; a2 ] ->
      let b0 = better n a0 and b1 = better n a1 and b2 = better n a2 in
      [ pick b0 n a0; pick b0 a0 (pick b1 n a1); pick b1 a1 (pick b2 n a2) ]
  | _ -> assert false
```

`pick s x y` picks between two `(count, id)` pairs. For example, slot 1 takes the old slot 0 if the new entry beat slot 0 (i.e., everything shifts down). The same function used for both lists (part 1 and part 2), with `~fewer` choosing the direction of the comparison.

### Visualisation:

The event struct for this visualisation contains:

```ocaml
module Event = struct
  (* one event per line of input: the ID just read, both produts (p1 and p2), and their lists *)
  type 'a t = {
    id : 'a; [@bits id_bits]                                (* The ID just read *)
    in_top : 'a;                                            (* 1 if the ID is in the top 3, 0 otherwise *)
    in_bottom : 'a;                                         (* 1 if the ID is in the bottom 3, 0 otherwise *)
    top_id : 'a array; [@length 3] [@bits id_bits]          (* IDs of the top 3 *)
    top_count : 'a array; [@length 3] [@bits count_bits]    (* Counts of the top 3 *)
    bottom_id : 'a array; [@length 3] [@bits id_bits]       (* IDs of the bottom 3 *)
    bottom_count : 'a array; [@length 3] [@bits count_bits] (* Counts of the bottom 3 *)
    p1 : 'a; [@bits 30]
    p2 : 'a; [@bits 30]
  }
  [@@deriving hardcaml]
end
```

The visualisation for this day is shown below:

<!-- TODO: picture -->

As each ID is read, a card is displayed on screen, moving in from the right side. The card is coloured green if it was in the top 3 as it was read in, and red if it was in the bottom 3. The layer maintains a ring of the last 16 IDs that were read in, their colours, and their scroll position. Each pixel can identify the card it is inside from `(x + scroll) / 64`, which is the top bits since the cards are 64 pixels wide, then looks up the ID in the ring and then reads the pixels for its digit text using quartzite's font. This day doesn't use the pixel buffer, and instead just re-draws directly every frame using this combinational logic.

```ocaml
let world = uresize x 24 +: shown in            (* shown is the scroll position *)
let k = srl world 6 -:. 10 in                   (* which card, 64 pixels each *)
let local = select world 5 0 in                 (* where on that card *)
let id = mux (select k 3 0) (Array.to_list o.ids) in
let on_card = exists &: (local >=:. 4) &: (local <:. 60) &: (* ...and inside the belt *) ... in
```

The digits use quartzite's `Font_8x16`, build into a constant table at build time. Roughly:

```ocaml
...
let font_row = mux
    (concat_msb [ digit; select (y -:. text_top) 4 1 ])
    (List.init 160 ~f:(fun a ->
        let glyph = Quartzite_drivers.Font_8x16.glyphs.(Char.to_int '0' + (a / 16)) in
        of_int ~width:8 (Char.to_int glyph.[a % 16])))
let ink = d in_text &: mux (d (select lx 3 1)) (bits_msb (d font_row))
```

As the cards move, they have a smooth scroll easing animation, so the belt slows down as it approaches the target scroll position (instead of snapping in a single frame). The ease is implemented roughly as below, where every frame tick, the scroll position moves an eighth of the way to where it needs to be plus 1 pixel.

```ocaml
let target = uresize (concat_msb [ head.value; zero 6 ]) 24 in   (* newest card * 64 *)
let lag = target -: pos.value in
...
when_ frame_tick [ pos <-- pos.value +: srl lag 3 +: uresize (lag <>:. 0) 24 ]
```

Moving a fixed fraction of the remaining distance each frame is exponential easing (fast when far away, slower as it gets closer to the target). The 8th is calculated just using `lag >> 3`, so no divider needed. The extra pixel is because `lag >> 3` is 0 once it's within 8 pixels, so this ensures it doesn't get truncated to 0 before arriving at the target location.

The text on the rest of the display is quartzite's `Text_mode` layer, which is a 80x30 grid of characters in a small RAM. After every line, the visualiser rewrites all 6 list rows (approx 78 characters), which is simpler/quicker than identifying which ones changed and tracking that part of the state.

<!-- TODO: Video or GIF -->

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 3,336    |
| Registers                          | 1,488    |
| Embedded Multiplier 9-bit elements | 12       |
| Restricted Fmax (Slow 1200mV 85C)  | 50.2 MHz |

Note: M9K (memory) usage depends on input size.

## Day 2: Fulminating Farmland

Day 2's problem gives a series of characters in "roygbv" as input. A robot is on a set of waypoints in the cyclic order red, orange, yellow, green, blue, violet. Each character from the input represents the next position to move to. Part 1 is to find the distance the robot travels, and part 2 is to determine the maximum distance possible to travel if the order of characters (the program) can be reordered.

### Solution Overview:

The waypoints are cyclic, so we only need to track the robot's location mod6 (it's always on a waypoint and the waypoints are cyclically repeating). Movement is always forwardws, so movement from colour `p` to colour `c` is `((c-p-1) % 6) + 1` steps. Moving to the colour that the robot is currently on is a full cycle (6), it must move every turn. The current colour can be represented as an integer from 0 to 5, thus fitting in a 3-bit register/wire.

To calculate the distance travelled when moving from `p` to `c`, instead of using subtractor/modulo hardware, since there are only $2^{3+3} = 2^6 = 64$ possible input bit combinations (3 bits for `p` and 3 bits for `c`), we can just precompute all jumps and store them in a 64-entry lookup table:

```ocaml
(* from p to colour c is ((c - p - 1) mod 6) + 1, looked up on c and p together *)
let dist = mux
    (c @: p.value)
    (List.init 64 ~f:(fun i -> of_int ~width:3 ((((i / 8) - (i % 8) + 11) % 6) + 1)))
```

This list is evaluated by Hardcaml (at build time).

For part 2, to reorder the input characters to maximise the distance travelled, instead of storing all the characters, we only need to store the frequency of each character, which can be done in parallel with reading the input (in part 1). For a colour `p`, the longest move is to `p` (itself), since that would be 6 steps, the second longest would be to `p-1` (5 steps), and so on, around the circle backwards. So each step tries `p`, `p-1`, `p-2`, ..., `p-5` in that order and takes one from the first colour that has any left.

In hardware, for each of the six offsets, a mux on `p` picks out whether colour `p-k` has a count left, and a priority chain takes the smallest `k` that has a non-zero count. This is all in combinational logic. Then the same distance table (from part 1) gives the hop, and that colour's frequency count is decremented by 1.

```ocaml
(* the nearest colour with any left, looking back from p. Folding from k = 5 down to 0
   means the last (smallest) k with a count left wins *)
let found, q, hop =
  List.fold (List.range 5 (-1) ~stride:(-1)) ~init:(gnd, zero 3, zero 3)
    ~f:(fun (found, q, hop) k ->
      let col = mux p.value (List.init 6 ~f:(fun i -> of_int ~width:3 ((i - k + 6) % 6))) in
      let left = mux col (List.map counts ~f:(fun c -> c.value <>:. 0)) in
      (found |: left, mux2 left col q, mux2 left (of_int ~width:3 (6 - k)) hop))
```

Once every count is zero, part 2 is finished.

Note: this can be solved even faster, since every `p` left is a move of 6 steps back to `p`, so instead of decrementing the count by one each cycle, we could just multiply the count by 6, set that count to 0, and proceed, which would make part 2's solution $\mathcal{O}(1)$. However, for visualisation purposes (discussed below), it looks much better to still show the robot's movements.

### Visualisation:

The solver module emits events in the form:

```ocaml
type 'a t =
  { part2 : 'a;
    at : 'a; [@bits 3]                      (* the colour the robot ends up on *)
    steps : 'a; [@bits 3]                   (* how many dots it moved to get there *)
    counts : 'a array; [@length 6] [@bits count_bits]
    total : 'a; [@bits total_bits] }
```

- `at` is the colour the robot ends up on after making the move
- `steps` is how many steps the robot has moved in this instruction
- `counts` is the array of frequency counts for each colour
- `total` is the total number of steps taken so far

`at` is technically redundant, as knowing the current position and the number of `steps`, the destination position can be trivially calculated. However including the `at` field means if the visualisation is interrupted or dropped, the final position of the robot is still known.

It is visualised as shown below:

<p align="center">
<img src="docs/img/day02.png" width="900">
</p>

The waypoints are drawn in a circular layout, with each colour represented as a dot/square around the corners of a hexagon, and the robot's position is shown by drawing a white box around the current waypoint.

The animation plays for part 1 first. Each instruction moves the box around the hexagon one dot at a time to its target, and that colour's count goes up, so by the end of part 1, the counts reflect the total number of times each colour has been visited, ready for part 2. Part 2 then moves the robot back to red, and animates the greedy reordering of the input characters, one instruction at a time.

The visualisation is implemented as layers. The dots and the box are one layer that, for each pixel, checks `x` and `y` against the six fixed dot squares and the box's square. The box's position is a waypoint index (0 to 5). Each event contains where the robot ends up, and how many steps it took. The visualiser then moves the index along one dot every 4 frames until it gets there.

If the next event arrives before the animation has reached the `at` (final destination for that animation), the robot jumps striaght to the `at`, so the next event may begin animating.

```ocaml
let near cx cy r = x >=:. cx - r &: (x <:. cx + r) &: (y >=:. cy - r) &: (y <:. cy + r) in
let robot = mux at (List.map dots ~f:(fun (cx, cy, _, _) -> near cx cy 16 &: ~:(near cx cy 13))) in
```

The dots are constants, so each `near` is just 4 comparisons:

```ocaml
(* centres for dots *)
let dots =
  [
    (320, 128, 6, 36);
    (424, 188, 11, 56);
    (424, 308, 19, 56);
    (320, 368, 24, 36);
    (216, 308, 19, 19);
    (216, 188, 11, 19);
  ]
```

The box is the difference of two squares, 16 and 13 pixels from the centre respectively.

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 1,632    |
| Registers                          | 794      |
| Embedded Multiplier 9-bit elements | 0        |
| Restricted Fmax (Slow 1200mV 85C)  | 61.0 MHz |

## Day 3: Foggy Forest

Day 3's problem gave a grid of '.' (empty) and '#' (trees). Part 1 asks for the number of squares that can be formed on the grid such that all four corners are trees. Part 2 extends this by allowing any angle for the squares, not just vertical/horizontally aligned ones.

### Solution Overview:

This can be solved by identifying a square by its left-most corner, and the side going from there upward and to the right ((dx, dy) with dx >= 1 and dy >= 0). Vertically aligned squares are just the dy = 0 case. With `r` as the square's top row and `s = dx + dy`, the four corners are:

| corner | row    | col    |
| ------ | ------ | ------ |
| top    | r      | x + dy |
| right  | r + dy | x + s  |
| bottom | r + s  | x + dx |
| left   | r + dx | x      |

This is illustrated in the diagram below:

<p align="center">
  <img src="docs/img/day03_square_diagram.png" width=640>
</p>

For a given `r`, `dx`, and `dy`, the only free variable is `x`. Storing the map in a RAM where each line is a word (with the number of bits equal to the dimensions of the grid). To check a shape, read the four rows that its corners are in, and shift each one right by its column offset (i.e., `dy`, `s`, `dx`, and `0`) so that every corner's tree lines up on bit `x`, and AND the four words together.

Every bit that is still set after the AND corresponds to a unique square. Taking a popcount adds up every square of that shape on those rows at once. This is shown in the example below:

<p align="center">
  <img src="docs/img/day_3_bit_trick.png" width=480>
</p>

In hardware this requires:

- Four copies of the map, one per corner, so all four rows can be fetched in the same cycle. This uses less than a tenth of the available M9K memory on the DE10-lite.
- Three barrel shifters to dynamically shift each fetched row
- A popcount, which was registered because a combinational adder for the ~140 bits of input on the real puzzle is far too deep to meet timing

```ocaml
let rows =
  List.map [ r; r +: dy; r +: s; r +: dx ] ~f:(fun a ->
    (Ram.create ~size:160 ~write_ports:[| (* the same row into all four *) |]
       ~read_ports:[| { read_clock; read_address = a; read_enable = vdd } |] ()).(0))
in
let shifted = List.map2_exn rows [ dy; s; dx; zero 8 ] ~f:(fun q by -> reg spec (log_shift srl q by)) in
(* Count *)  cells <-- List.reduce_exn shifted ~f:( &: );
(* Step *)   part2 <-- part2.value +: uresize (popcount cells.value) 32;
             when_ (dy ==:. 0) [ part1 <-- part1.value +: uresize (popcount cells.value) 32 ];
```

This is a 4-cycle loop per shape; read, shift, AND and count, add and step. It could have been pipelined down to a single cycle per shape, but whenever a shape finds anything, the visualiser takes far longer than 4 cycles to draw it, so it was not a meaningful optimisation.

The solver "loops" over `r`, then `s = dx + dy`, then `dx`. The largest square starting at row `r` has `s <= height - 1 - r`, and its corners also need to fit within the grid, so `s <= width - 1`. Approximately, this is $\text{rows}^3 / 6$ shapes, which is about 2.5M clock cycles for a 150x150 map.

### Visualisation:

There are two kinds of events, both in the same shared record:

```ocaml
type 'a t =
  { is_row : 'a;                   (* a row of the map, or a shape that found squares *)
    width : 'a; [@bits 8]
    height : 'a; [@bits 8]
    r : 'a; [@bits 8]              (* the row, or the shape's top row *)
    dx : 'a; [@bits 8]
    dy : 'a; [@bits 8]
    cells : 'a; [@bits 160]        (* the row's trees, or one bit per square found *)
    part1 : 'a; [@bits 32]
    part2 : 'a; [@bits 32] }
```

A Hardcaml record can't be a variant, so both kinds share all fields and `is_row` indicatse the record's "variant". For a map row, `cells` is the row's "width"-bit word, straight from the solver's RAM. For a shape, it's the AND result, a bit for each square's left corner, so the visualiser can reconstruct the four corners of each one from `r`, `dx`, and `dy`.

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day03.png" width=900>
</p>

This example shows a made up 24x24 map, half-solved on the left, and complete on the right. The dark/grey squares represent empty grid squares, dark green is a tree that hasn't been touched by a square yet, yellow is the corner of an up-right square (part 1), and blue is the corner of a rotated one (part 2). The white boxes indicate the latest square found.

This day's visualisation uses the frame buffer, since the map is too big to re-compute the visualisation on the fly for each frame. It uses quartzite's 320x240 framebuffer at 4 bit colour, upscaled to 640x480 for the display.

The visualisation process follows:

1. Clear: Since the frame buffer contents don't clear on a reset, the first step is to manually write black to every pixel in the frame buffer.

2. Determine cell size: The first event contains the map's width and height. The cell size `k` is the largest number from 1 to 16 such that `width * k <= 320` and `height * k <= 220` (saving the top 20 pixels for text). The map is then centered at `x0 = (320 - width*k) / 2`.

3. Read the map: Once the whole input has been read, the solver sends the map back one row at a time as events. The visualiser walks along it and fills a `k`x`k` block for each cell in that row, colouring it as dark grey or green based on the bit mask of the row indicating whether or not a tree is present in that cell.

4. Squares: Then there's an event for every shape that found any squares, carrying the AND bitmask result. For each set bit, the visualiser displays the four corner's `k`x`k` blocks.

Positions go through `x0 + column * k` and centering through `width*k`. All frame buffer writes are registered due to the long path from counters -> multipliers -> address.

On top of the frame buffer, there's a small layer that gets the screen positions of the latest square's four corners and draws a white outline around each one.

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 7,380    |
| Registers                          | 2,263    |
| Embedded Multiplier 9-bit elements | 4        |
| Restricted Fmax (Slow 1200mV 85C)  | 58.4 MHz |

## Day 4: Perilous Pier

todo

## Day 5: Rhythmic Factory

Day 5's puzzle is about a microwave with the following types of buttons:

- `[A]` appends `A` to the display
- `[*A]` and `[/A]` perform multiplication and division
- `[A->B]` replaces every digit `A` with `B`
- `[oct]` swaps the value for its octal digits
- `[bksp]` removes the last digit from the display

Part 1 is to find the sum of every value that can be reached within at most 3 presses. Part 2 is every value that can be reached, capped at 4 digits (so a button that causes the display to exceed 4 digits is ignored).

### Solution Overview:

Since there are a maximum of 10000 values (0-9999), both parts can be solved using an iterative deepening breadth-first search (BFS). Using a bitmap to store whether each value has been visited and a queue of values to still try every button on, both stored in BRAM.

Because the queue is in the order of how many presses were used to reach each value, the number of presses for each value is implicitly tracked already. `level_end` marks where in the queue the next press count starts, and when the head of the queue reaches it:

```ocaml
(Pop,
  [ if_ (head.value ==: tail.value) [ (* queue empty: done *) ]
      [ when_ (head.value ==: level_end.value)
          [ level_end <-- tail.value;
            depth <-- depth.value +:. 1;
            when_ (depth.value ==:. 2) [ part1_done <--. 1 ] ];
        sm.set_next Load ] ])
```

So a single search is used to solve both parts. Part 1 is the running sum while the `depth` is under 3. Part 2 continues until the queue is completely empty.

The buttons are the slightly complex part, since half of them work on the number itself, and others work on the BCD (decimal digits) of the number. So each value taken from the queue is unconditionally converted to BCD, and then every button's action either acts on the number directly or on its BCD representation (depending on the button type). Roughly, this is implemented as:

```ocaml
mux kind
  [ (* append *)  mux2 (x ==:. 0) a (x *: ten_to_digits_of_a +: a);
    (* *A *)      x *: a;
    (* /A *)      (* shift and subtract *);
    (* A->B *)    of_digits (only the real digits, A swapped for B);
    (* oct *)     of_digits (x's bits in threes);
    (* bksp *)    of_digits (x's digits without the last) ]
```

Divide is the only button that takes more than one cycle. It uses a shift-and-subtract based divider, since the value of `A` is only known once the input has been read.

The depth is a 4-bit value, which is sufficient for my real puzzle input (only reached a depth of 13), but it is possible to construct inputs that require a greater depth (e.g., `[5] [5] [/3] [bksp]`, which takes a depth up to 64 to exhaust the search space).

### Visualisation:

The `Event` struct used to pass events from the `solver` to the `visualiser` has the following fields:

```ocaml
type 'a t =
  { is_button : 'a;
    index : 'a; [@bits 4]                          (* which button *)
    label : 'a array; [@length 6] [@bits 8]        (* its text, straight from the input *)
    from : 'a; [@bits 14]                          (* the value it was pressed on *)
    value : 'a; [@bits 14]                         (* the new value it made *)
    depth : 'a; [@bits 4]                          (* presses, 15 meaning 15 or more *)
    found : 'a; [@bits 14]
    part1 : 'a; [@bits 32];
    part2 : 'a; [@bits 32] }
```

There are two kinds of events. While the input is being read, therer's one event per button, containing its label, up to 6 characters (from between the brackets). That way the keypad shows the label for each button. During the search phase, there's one event per new value found, identifying what the value is, and which button+value combination produced it.

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day05.png" width=900>
</p>

The left half is the microwave keypad and display. It is a single layer of rectangles in fixed places (the panel, display, four seven-segment digits, and a keypad). The display shows the value that has just been found. The button that produced this value is highlighted in yellow on the keypad. The button labels are text, using a quartzite `Text_mode` layer.

The seven-segment digits are a lookup and some rectangles:

```ocaml
let seven = [ 0x3f; 0x06; 0x5b; 0x4f; 0x66; 0x6d; 0x7d; 0x07; 0x7f; 0x6f ]   (* bit s = segment s lit *)
let segments = [ (0, 0, 15, 3); (12, 0, 15, 13); ... ]                      (* a to g, as rectangles *)
...
let pattern = mux digit (List.map seven ~f:(of_int ~width:7)) in
List.mapi segments ~f:(fun s rect -> (inside rect, bit pattern s))
```

This was a bit tedious/manual, since it's effectively remaking a BCD display from scratch using different rectangles, but the end result looks quite nice, so worth the effort. Unlit segments are drawn, but in a dimmed colour.

The right half of the display shows a 100x100 grid of pixels, representing the state of exploration of the search space. The pixel corresponding to each value found is drawn with a different colour based on the search depth at which it was found (1 being the shallowest, drawn as green, and deeper levels get more and more red).

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 4,229    |
| Registers                          | 1,897    |
| Embedded Multiplier 9-bit elements | 4        |
| Restricted Fmax (Slow 1200mV 85C)  | 57.3 MHz |

## Day 6: Obscured Airfield

Day 6's inputs are of airfield lights in a square grid. Each light is wired to the lights next to it (horizontally and vertically adjacent only).

For example the input:

```
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
```

Corresponds to this untangled grid:

```
4--9--2
|  |  |
1--6--5
|  |  |
3--8--7
```

The goal of part 1 is to determine the ID of the light in the middle (6 in the example above). Part 2 give the information that the lights 1, 2, and 3 are at the coordinates (47, 30), (29, 59), and (56, 35) respectively, and then asks for the position of light with ID 2026.

### Solution Overview

First we need to construct the grid. TO do so, we find two opposite corners. Each corner will have only two neighbours, as opposed to the 3 or 4 that other edge and internal nodes have. On this grid, the distance between the nodes is just the Manhattan distance, so two opposite corners will be maximally distant from one another (e.g., distance from top left corner to bottom right is height + width, or 2 \* length, since this is a square grid).

To do this efficiently, I used the following procedure:

1. Find the corners (they have 2 neighbours)

2. Start a BFS from any one corner. A BFS gives every light a distance dA. Taking A as position (0,0), that's (x + y)

3. Find corner B (the one farthest from the starting corner). This gives us the dimensions of the grid.

4. Perform another search, starting from B. This distance is dB = (length - x) + y.

5. Solve for x and y. This is the two simultaneous equations:

```
x = (dA - dB + length) / 2        y = (dA + dB - length) / 2
```

The middle light (part 1 answer) is at (length / 2, length / 2).

6. For part 2, a square can have 8 possible orientations (4 90-degree rotations, and their mirrored versions). Try all 8 combinations and calcualte how far each one is from where it should be(based on the question information). The orientation where the offset for all three is the same is the right orientation. Then just find the 2026 node's position and add that offset.

In pseudocode, this is something like:

```
for each line "a-b,c,d":                      # read input
    for each of b, c, d:  wires[a] += [it];  wires[it] += [a]
corners = [l for l in lights if len(wires[l]) == 2]

dA = bfs(corners[0])                          # search 1
h = max(dA) / 2
B = first corner with dA[B] == h

dB = bfs(B)                                   # search 2
for each light l, as search 2 reaches it:
    x, y = (dA[l] - dB[l] + h) / 2, (dA[l] + dB[l] - h) / 2
    if (x, y) == (h/2, h/2):  part1 = l
    if l in (1, 2, 3, 2026):  pos[l] = (x, y)

for t in the 8 orientations:                  # part 2
    off = target[1] - t(pos[1])
    if target[2] - t(pos[2]) == off and target[3] - t(pos[3]) == off:
        part2 = t(pos[2026]) + off

def bfs(start):
    dist = {start: 0};  queue = [start]
    for v in queue:
        for w in wires[v]:
            if w not in dist:
                dist[w] = dist[v] + 1;  queue += [w]
    return dist
```

In the hardware implementation, (almost) everything is stored in BRAM, indexed by light ID (IDs were all less than 2048 in my puzzle input):

- Wires: a table of 4 neighbour slots per light (8k x 11 bits), and a count of how many light slots are used (2K x 3 bits). Each wire in the manual goes into lights' lists
- Distances: One table for each BFS search (2K x 7 bits each)
- The queue: for the searches, holds each light with its distance (2K x 18 bits)

The state machine runs in five main states:

1. Clear: for the for loops/memories to start from empty. In the source code this is the `Clear` state.

2. Read the manual. This is pseudocode's first loop. In the source code, this is the states `Parse`, `Rd_a`, `Wr_a`, `Rd_b`, and `Wr_b` .

3. Scan every ID. This is corners = [...], and it also tells the visualisation which IDs exist. In the source code, this is the states `Scan_rd`, `Scan_chk` (and `Seen` for the visualiser).

4. Search (twice): This is bfs with a 'pass' flag saying whether it's search 1 (`dist_a`) or search 2 (`dist_b`). In the source code this corresponds to the states `Found`, `Send`, `Pop`, `Load`, `Deg`, `Adj`, `Adj_q`, `Look`, `Check`, `Found`, and `Next`.

5. Between the searches (and after): `Pass_end`, `Find_rd`, `Find_chk`, `Solve`, `Send_done`.

### Visualisation:

The event struct for this puzzle contains the following fields:

```ocaml
type 'a t =
  { kind : 'a; [@bits 2]          (* 0 a light exists, 1 search 1 reached it, 2 search 2 did, 3 done *)
    id : 'a; [@bits 11]
    da : 'a; [@bits 7]            (* its distance from A, for the colour *)
    x : 'a; [@bits 6];
    y : 'a; [@bits 6]             (* its place in search 2 *)
    side : 'a; [@bits 6]
    turn : 'a; [@bits 3]          (* the part 2 orientation at the end *)
    mx : 'a array; [@length 5] [@bits 6]        (* where the middle, 1, 2, 3 and 2026 are *)
    my : 'a array; [@length 5] [@bits 6]
    middle : 'a; [@bits 11]
    ax : 'a; [@bits 8];
    ay : 'a; [@bits 8] }          (* part 2's answer *)
```

One event per light in each of three different phases (it exists, search 1 reached the light, search 2 reached the light), and at the end, containing the orientation, so the visualiser can turn its picture to match part 2 and the grid positions of hte 5 lights of interest (the middle, 1, 2, 3, and 2026).

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day06.png" width=900>
</p>

On the left side, every light ID is placed in order (the order the manual is read in). As the scan finds them, they appear grey. As search 1 reaches them, they are given colours based on their distance from corner A (looks like noise because the IDs don't hold any meaning). In search 2, as each light's position becomes known (based on knowledge of corner A and B), it is removed from the left side, and placed on a grid (on the right). The grid fills in a wave from corner B (since BFS visits vertices by order of distance from the source). After both searches, the grid is re-drawn in the orientation deduced in part 2. The middle box (part 1 target) is boxed in white, lights 1,2,3 are boxed in red, and light 2026 is boxed in yellow. For the visualisation, everything other than the boxes (layer) and text are stored in the frame buffer.

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 3,368    |
| Registers                          | 1,085    |
| Embedded Multiplier 9-bit elements | 0        |
| Restricted Fmax (Slow 1200mV 85C)  | 69.2 MHz |

## Day 8: Word Pass

Day 8's puzzle input was three lines. The example has:

```
Seed: abcde
Password start: 60
Password length: 8
```

The seed grows into a longer string in steps. Step N takes the N letters starting at the N'th letter, reverses them, and adds them to the end. So step 1 copies the first letter, step 2 the second and third letters backwards, step 3 the third to fifth backwards, and so on:

```
abcde     step 1 copies a     -> abcdea
abcdea    step 2 copies bc    -> abcdeacb
abcdeacb  step 3 copies cde   -> abcdeacbedc
```

Part 1 is solving the `length` (8 in this case) letters starting at `start` (60 in this case). Part 2 is the same, but starting 100,000,000,000,000 (one hundred trillion) letters further on.

### Solution Overview:

Instead of reconstructing the entire 100 trillion character string (which would require about 100 terabytes), since every letter is a copy of a previous letter, any position can be followed backward to the position in the original seed that it is from:

1. Step `n` adds `n` letters, so after the seed (`l` letters long), the first `n` steps have added $1 + 2 + 3 + \dots + n = n\times (n+1) / 2$ letters. Step `n`'s letters start at position `l + n * (n+1)/2`.
2. For a position `i` past the seed, find the step `n` that created it: the largest `n` with `n * (n-1) / 2 <= i - l`. Solving that quadratic gives `n` from an integer square root: `m = isqrt(8*(i-l) + 1)`. Then `n` is `m` rounded down to an odd number, plus 1, halved.
3. The `j`th letter added in step `n` (counting from 0) is a copy of letter `2*n - 2 - j` (step n copies letters `n-1` to `2*n-2` backwards). So `i` is a copy of `2*n - 2 - (i - l + (n*(n-1)/2))`.
4. Repeat this backtracking process until the current position is inside the seed (i.e., it's less than `l`).

Each hop takes a position to approximately the square root of itself, so even 100 trillion is within the seed in about 6-7 iterations. For the first letter of the example in part 2:

```
100000000000059 > 26534396 > 12147 > 258 > 44 > 13 > 4 = 'e'
```

In pseudocode, this is approximately:

```
for each letter k of the password:
    i = start - 1 + k
    while i >= l:
        m = isqrt(8 * (i - l) + 1)
        n = ((m if m is odd else m - 1) + 1) / 2
        i = 2n - 2 - (i - (l + n(n-1)/2))
    letter k = seed[i]
```

The hardware implementation pretty much implements this directly, using the following (main) states:

- `Parse`: Reads the seed's letters and the two numbers from the input
- `Begin`: `i = start - 1 + k` (and plus 100 trillion in part 2)
- `Show`: sends `i` to the visualiser, `while i >= l`, or take the letter (if `i` is within the seed) and move to the next `k`
- `Sqrt`: implements `m = isqrt(8*(i-l) + 1)`, using a shift and subtract: two bits of the current value in, one bit of the root out, each cycle
- `Hop`: `n` and `l + n*(n-1)/2`
- `Hop2`: new `i` value

Since the output for today isn't a number, it isn't displayed on the board's 7-segment displays. Instead, the design packs the first 12 letters (5 bits each) into a integer and puts that on the displays. The actual passwords are only displayed over VGA.

### Visualisation:

The event struct for today has the following fields:

```ocaml
type 'a t =
  { part2 : 'a;
    k : 'a; [@bits 4]                          (* which letter of the password *)
    i : 'a; [@bits 50]                         (* the position being looked at *)
    found : 'a;                                (* it's in the seed *)
    letter : 'a; [@bits 5];
    seed : 'a array; [@length 16] [@bits 5];   (* for the top line *)
    seed_len : 'a; [@bits 5] }
```

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day08.png" width=900>
</p>

The visualisation for today is purely text. I couldn't think of any nice way to visualise it. At the top of the display it shows the seed and the two passwords (as they are filled in). Under them is one line per letter, showing the hops taken to get from the starting position to the index that lies within the seed.

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 2,927    |
| Registers                          | 1,444    |
| Embedded Multiplier 9-bit elements | 7        |
| Restricted Fmax (Slow 1200mV 85C)  | 52.5 MHz |

## Day 9: Peaceful Parlor

Day 9's puzzle input is a grid of circuit board tiles. `#` is an obstruction, and every other tile is a trace that connects in exactly two of the four cardinal directions. `|` (up and down), `-` (left and right), and `F`, `7`, `L`, and `J` connect corners. Most traces are "damaged" (shown as `.`) and their shapes are unknown. For example:

```
...#..
......
F...F.
L..7..
......
...#..
```

The goal of part 1 is to work out every damaged tile that can be deduced, and add up how long the known traces take to print. Each shape has a base cost `|`(2), `-`(3), `F`(5), `7`(7), `L`(11), and `J`(13), multiplied by 1 + `row` + 1000 x `column`. Some deductions are necessary, e.g., the top left can't connect up or to the left so it must be `F`. Other deductions follow on from previous ones or looking at adjacent cells.

In part 2, the additional information is provided that the entire board is a closed loop, which settles the ambiguity for every damaged tile (the input is assumed to have exactly one valid solution). For the example above, this comes out to:

```
F-7#F7
L7|FJ|
FJLJFJ
L7F7L7
FJ|L7|
L-J#LJ
```

### Solution Overview:

Part 2 naturally follows from part 1, so part 1 should be done first. For every trace tile, keep the set of shapes it could still be. That's 6 one-hot coded bits, one per possible shape. A tile given in the input starts with one bit set, corresponding to its known/confirmed shape. Damaged tiles start with all bits set, representing it could be any of the possible shapes. Then a shape can only stay in the set if, for each of the four directions, the neighbour is still damaged, or has a confirmed shape that can connect to it.

Applying that process to every tile over and over until a pass over the entire board has been made without a single change. At this point the answer to part 1 can be obtained. On my real puzzle input is settles about 17000 of the ~19000 damaged tiles.

Each step is a small piece of logic: for each direction, "can the neighbour connect back" and "can it not", each implemented as an AND and an OR over 6 bits, then an AND of four masks:

```ocaml
let narrow x ~u ~d ~l ~r =
  let side n ~mine ~theirs =
    let can_on = has theirs n in
    let can_off = n ==:. 0 |: (n &: k6 (all land lnot theirs) <>:. 0) in
    mux2 can_on (k6 mine) (zero 6) |: mux2 can_off (k6 (all land lnot mine)) (zero 6)
  in
  x &: side u ~mine:up ~theirs:down &: side d ~mine:down ~theirs:up
    &: side l ~mine:left ~theirs:right &: side r ~mine:right ~theirs:left
```

`up`, `down`, `left` and `right` are 6-bit masks of which shapes connect that way (for example `up` is `|`, `L`, and `J`).

For part 2, the additional requirement adds another rule: two tiles already joined by a chain of confirmed cnnections can't also connect to eachother directly, because that would close a small loop (unless it would close the loop through the entire board). In a chain, every tile in the middle has both its connections already decided, so only the chain's two ends have anything left to decide. So this rule only every applies to a chain whose two ends are next to one another.

After each settle, a pass ove the board walks every chain from each loose end to the other end. If the ends are neighbours and the chain isn't the whole board, the connection between them is ruled out (by removing the shapes from both ends). And a narrowing pass runs again.

In software, this is approximately:

```
possible = {tile: one shape if given, all six if damaged}
narrow until nothing changes                  # part 1 = score(possible)
repeat:
    for each tile with exactly one certain connection (a loose end):
        walk the certain connections to the chain's other end
        if the ends are next to each other and the chain isn't every trace:
            rule out the connection between them
    narrow until nothing changes
until the pass rules nothing out             # part 2 = score(possible)
```

In hardware, each set is a 6-bit one-hot mask in BRAM. A sweep streams the whole board/grid input into the BRAM in order, one tile per cycle, into essentially a massive shift register that can hold two rows + 1 entries (for my solution I use a max row length of 159, so the BRAM grid is 160x160, and the shift register is 321 bits). Whatever tile is in the middle (entry 160) has its neighbour below it at entry 0, right at entry 159, left at entry 161, and above at 230. These places are fixed, and the narrowing logic takes them directly as inputs. Its result it written back to the BRAM, and put into the shift register's middle tile place, so tiles layer in the same sweet can use this newly found deduction to make their own informed deductions, which reduces the number of sweeps that are required.

As the sweep progresses, each tile's print time is added up. In the first sweep, the sum is the answer to part 1. In the final sweep, the sum is the answer to part 2. All other sweeps, the sum is just discarded, since it can just be re-calculated on the next sweep.

### Visualisation:

The event struct used for this day has the following fields:

```ocaml
type 'a t =
  { kind : 'a; [@bits 2]          (* 0 a row as read, 1 a tile became known, 2 part 1 is in, 3 done *)
    r : 'a; [@bits 8];
    c : 'a; [@bits 8]
    shape : 'a; [@bits 3]
    by_loop : 'a;
    tiles : 'a array; [@length 160] [@bits 3]    (* the row, for kind 0 *)
    width : 'a; [@bits 8];
    part1 : 'a; [@bits 40];
    part2 : 'a; [@bits 40] }
```

There's one event per row of the input (so the screen starts with the board as given), then one per damaged tile as it gets deduced to 1 possible tile shape.

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day09.png" width=900>
</p>

The entire board is shown on screen. Grey tiles represent the tiles known from the input, green is what the narrowing passes work out, orange is what the loop rule settles, and dark red is an obstruction. A dim dot (which may be hard to see in the image) is a tile that has not yet been determined.

Using 3 pixels per tile, 140 tiles is 420 pixels, which doesn't fit in the 320x240 frame bufer. So the board is instead a layer with its own tile RAM: 25,600 x 5 bits, written on the 50MHz clock domain (not the VGA domain) when an event arrives and is read on the pixel clock. For each screen pixel, the layer works out the tile and the place in it with `x/3`, implemented as `x * 683 >> 11`, which is exact for every integer `x` in 0..639. Text is implemented using Quartzite's `Text_mode` as usual.

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 6,605    |
| Registers                          | 4,197    |
| Embedded Multiplier 9-bit elements | 0        |
| Restricted Fmax (Slow 1200mV 85C)  | 66.4 MHz |

## Day 10: Icy Expanse

Day 10's input is several regions of a maze, separated by blank lines. `#` marks a wall, `.` is floor, `@` is a robot, and `S` is a shelter. For example, here is the first region of the example puzzle:

```
###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################
```

You send instructions (up, down, left, right) to the robots, and the goal is the fewest number of instructions that gets every robot in a region to a shelter, with the puzzle answer being the product of the fewest number of instructions for each region.

Part 1 sends each instruction to a robot of your choice, so they can move independently. For part 2, each instruction gets sent to every robot in the region, so all robots must make the same move simultaneously. If a wall is in the way of one robot, it doesn't move, but the others still do.

### Solution Overview:

In every region of the example, and the real puzzle input, the robots are completely walled off from one another, so they can't bump into eachother. Part 1 is quite simple; a BFS can be used to find the distance from each robot to their neareset shelter. The map (2 bits per tile), the distances, and the BFS' queue all fit in BRAM.

Part 2 is a search over where all of a region's robots are at once. Each instruction moves every robot, so a state is the list of positions of all robots, and an instruction can be seen as the function/action that takes one list of positions to the next. This is an exuberantly large search space - in my input, one region has 12 robots in 17-tile compartments, which is roughly $17^{12}$ combinations. A BFS over it would reach 113 million states by a depth of 16, and is obviously quite infeasible, especially for the real inputs.

Instead of using BFS, A* is much more efficient, in that it more intelligently explores the search space (given a reasonable heuristic). An instruction moves each robot at most one tile, so a state needs at least as many more instructions as the furthest robot's distance from its shelter. That distance estimate can actually use the same distance table from part 1's BFS. A* always choosese to explore the state with the smallest moves so far + this heuristic. Since the heuristic is admissible (it never overestimates the remaining cost) and consistent (the estimated cost never decreases along a path), A\* can be guaranteed to find the optimal (thus correct) solution.

On my real puzzle input, it only needs to search through ~170k states in any region, which is vastly smaller of a search space than the naive BFS approach.

The bound also makes A* easier to implement. One instruction changes "moves so far" by 1, and the bound by by -1, 0, or 1, so it changes $f$ (the heuristic + moves so far) by at most 1 as well. Instead of a priority queue, three plain queues are enough, for $f$, $f+1$, and $f+2$. A* empties the first, and moves on to the next when its empty. Roughly in pseudocode:

```
seen = {start: 0};  queue[f(start)] = [start]
for f = f(start), f+1, ...:
    for each state taken off queue[f]:
        if it was queued with more moves than seen[state] has now: skip it
        if every robot is in a shelter: the answer is seen[state]
        for each of up, down, left, right:
            next = every robot stepped that way, if it can
            if next not in seen, or seen[next] > seen[state] + 1:
                seen[next] = seen[state] + 1;  queue[seen[next] + bound(next)].append(next)
```

#### The SDRAM

In the pseudocode above, `seen` is a major problem. Given it needs to store 170k states, each with up to 12 robot positions (possibly more depending on input), this cannot fit in the DE10-lite's on-chip BRAM. Instead, I had to modify the library/design of to support a day's design accessing SDRAM, which the DE10-lite has 64MB of on its board (external to the chip).

Luckily quartzite already supports this, so the changes I had to make to this repo were quite small. It was added as an optional port, so days 1-9 source code didn't need to change at all.

A table entry is 16 words, so `slot * 16` is just a shift. Word 0 holds the fewest moves to state + 1. Words 1-12 hold each robot's position, one per 16-bit word, with no packing. Words 14 and 15 hold the slot it was reached from, and the instruction. so the answer's instructions can be recovered by backtracking once a solution is found.

The slot is a hash of the robot's positions. If that slot holds a different state, the search tries the next slot along (open addressing). The hash matters more than I initially realised - my first hash just rotated and XORed the robot's positions together. With two 13-bit positions that hash barely mixes the, so there were a very large number of collisions and the performance was horrible. Instead, I switched to a multiplicative hash (`h = (h xir position) * 0x9E3779B1` per robot, then taking the top 19 bits) brings that down to a much smaller number of collisions.

The three queues are all stored in SDRAM as well, containing a slot and a move count (2 words each).

Which slots are in use is stored in a bitmap as a bit per slot in BRAM. Starting a region means clearing these words in BRAM to mark all slots as free (rather than clearing half a million SDRAM words), which also boosted performance significantly.

When the solution is found, the solver backtracks and recovers the moves necessary for the solution. This both adds up the total move count (for the answer), and allows the solver to send this sequence of moves to the visualiser, and lets the visualiser replay the solution step by step.

The SDRAM's controller is from quartzite, and runs at 100MHz. Everything else in the solver runs on the default 50MHz clock, and there is a small toggle handshake (implemented in `Aof.Sdram_port`) to coordinate accesses between the two clock domains. A word takes about 10 cycles to read or write. My real puzzle input takes around 67.6 million clock cycles in simulation, and would take a bit longer on the real board (since simulation does not model the real SDRAM delay).

### Visualisation:

The event struct for this day is as follows:

```ocaml
type 'a t =
  { kind : 'a; [@bits 3]       (* 0 a map row, 1 the robots, 2 the search so far, 3 a move of the answer, 4 region done *)
    region : 'a; [@bits 3];  row : 'a; [@bits 6]
    cells : 'a array; [@length 128] [@bits 2]     (* the row's tiles *)
    width : 'a; [@bits 7];  height : 'a; [@bits 6];  k : 'a; [@bits 5]
    pos : 'a array; [@length 12] [@bits 13]       (* the robots *)
    f : 'a; [@bits 10];  count : 'a; [@bits 24]
    step : 'a; [@bits 10];  dir : 'a; [@bits 2]
    value : 'a; [@bits 20];  part1 : 'a; [@bits 40];  part2 : 'a; [@bits 40] }
```

The search itself is far too many steps to show one at a time, and would make the solution take a very long time to solve, even on the real board. Instead, the entire search is done without visualisation, and only once the optimal solution has been found, does it replay that optimal sequence (part 2 only) on the visualiser.

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day10.png" width=900>
</p>

This takes an extraordinarily long time to simulate (I found development for the visualiser faster to do by re-compiling and programming the board each time and watching the result over real VGA) due to the sheer number of clock cycles needed for the A\* search. A ~30 minute simulation was needed to show the full replay of my real puzzle input (while it only took about 10 seconds to run on my DE10-lite board and watch over VGA). The image below shows it searching a larger set of regions on my real puzzle input:

<p align="center">  
  <img src="docs/img/day10_big.png" width=900>
</p>

### Synthesis Report Overview:

| Metric                             | Usage                            |
| ---------------------------------- | -------------------------------- |
| Logic Elements                     | 6,433                            |
| Registers                          | 2,948                            |
| Embedded Multiplier 9-bit elements | 22                               |
| Restricted Fmax (Slow 1200mV 85C)  | 55.4 MHz (SDRAM clock 135.2 MHz) |

## Day 11: Sprawling Warehouse

Day 11's puzzle input is a program for a machine with a single register, `acc`. There are two kinds of instruction: `acc = acc + X` and `acc = X - acc`, and either can have a conditional expression on the end, like `if acc < Y` or `if acc > Y`, so that the statement only evaluates when that condition is true. The start of the example program is:

```
acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
```

Part 1 runs the program once, from `acc = 2026`. Then part 2 asks how many starting values end at 2026. The example input has about 40, my real puzzle has around $10^{14}$, so brute force is infeasible.

### Solution Overview

Part 1's solution is basically trivial, just a register and an adder.

For part 2, my approach sends every starting value thorugh the program once. This allows you to keep a list of intervals covering the number line, each with a count (how many starting values ended up on each point within it). At the start, it's just one interval (every integer) with a count of 1. Then each instruction moves/modifies the intervals:

- `acc + X` shifts the interval along (`[lo, hi]` becomes `[lo + X, hi + X]`)
- `X - acc` mirrors the interval (`[lo, hi]` becomes `[X - hi, X - lo]`)
- A condition only moves the part of the line that satisfies it (e.g., `if acc < Y` only affects intervals where `hi < Y`, and `if acc > Y` only affects intervals where `lo > Y`). This means an interval that covers both sides of the condition may need to be split into two separate intervals, one that satisfies the condition and one that doesn't.

After the example's first line, the values below 460 have moved up by 48, onto 460-507, where the values that didn't move already were:

```
-inf .. 459 x 1 (the values below 412)
460 .. 507  x 2 (412..459 moved up, plus 460..507 that stayed)
508 .. +inf x 1
```

Each conditional mirror folds part of the line back over the rest. Every fold doubles the counts where it lands. At the end, the count for the interval holding 2026 is the answer.

The list of intervals stays relatively short, it never went above 117 intervals for my puzzle input.

#### No Interval Sorting

TO add counts where the intervals overlap, the list has to be kept in order. But sorting the list in hardware is a complete nightmare (as I found out when completing the 2025 puzzles in Verilog last year). Instead of sorting, since the list is in order, hte part an instruction applies to (everything below `Y` or everything above it) is always one end of it. A shift keeps that part in the same order. A mirror reverses it. So each instruction is a merge of two sorted lists. This still isn't fun to implement, but it's still easier than implementing a full sorting algorithm in hardware. The two streams are:

- Stream A: the intervals the instruction leaves alone, clipped to the other side of `Y`, read forwards
- Stream B: the ones it moves, clipped to its side of `Y`, then shifted (read forwards) or mirrored (read backwards)

The merge walks both streams simultaneously. At each step it takes which ever stream starts first and emits the piece up to where the other starts. Where both cover the same values, it emits the overlap with the two counts added. Roughly:

```
for each line:
  run it on acc    # part 1
  A = the intervals it doesn't apply to, clipped in order
  B = the intervals it does apply to, clipped and shifted/mirrored as needed
  intervals = merge(A, B) adding counts where they overlap
part 2 = the count on the interval containing 2026
```

The intervals are stored in BRAM. 256 entries of start, end (64-bit signed) and count (48-bit). It's split into two halves that take turns, with one being read while the merged list is written to the other. Its two read ports are the two streams. "infinity" is taken as $2^{61}$, as it fits within the 64-bit signed range, and no number gets close to this value when running with my puzzle input.

### Visualisation

Today's visualisation is just all text. Sadly I couldn't think of a nice way to visualise the number line given the context of the problem and various other personal/external time commitments.

The event struct has the following fields:

```ocaml
type 'a t =
  { kind : 'a;                                  (* 0  = a line has run, 1  = done *)
    index : 'a; [@bits 8]
    line : 'a array; [@length 64] [@bits 8]     (* its text *)
    acc : 'a; [@bits 64]                        (* accumulative part 1 after it *)
    intervals : 'a; [@bits 9]                   (* how many intervals part 2 has *)
    part2 : 'a; [@bits 48] }
```

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day11.png" width=900>
</p>

At the top is part 1's accumulator, which changes after each line of the program has been executed, and how many intervals part 2 is currently tracking. Part 2's answer only appears at the end. Underneath, the last 20 lines of the input program scroll past.

### Synthesis Report Overview

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 7,593    |
| Registers                          | 2,518    |
| Embedded Multiplier 9-bit elements | 0        |
| Restricted Fmax (Slow 1200mV 85C)  | 52.2 MHz |

## Day 12: Unfathomable Workshop

Day 12's puzzle input describes rooms. Each room has a 1-character name and two square pictures: a template of other room's names, and a maze (`#` is walls, and `.` is floors) with one doorway in the middle of each wall. The example has four 5x5 rooms. Room `T` in the example is:

```
92tt9      ##.##
2929t      ##..#
TTt2T      ..#..
ttt29      #...#
99t9t      ##.##
```

You start with `T`'s template and expand it: every name becomes a copy of that room's template. That expansion is done 8 times, and then every name becomes its room's maze. The answer (only part 1 for the final day) is the fewest steps from any floor in the left most column of the result to any floor in the rightmost. My real puzzle input had 36 rooms that were each 19x19 in size, so the final map would end up being ~19^10 tiles across.

### Solution Overview:

The map is obviously far too big to actually build. Whenever a room shows up, it looks the same from the outside (a box with a door in the middle of each wall). So all a room needs to know about itself is how far it is between its doors. Add two more "doors" anywhere on the left side and anywhere on the right edge, and a room can be thought of like a table of 25 distances: door to door (16 distances), left side to each door (4), each door to right side (4), and left side to right side (1).

The tables can be build up one level at a time. At level 0, a room is its maze and its table is from a search over the tiles. At levek `k`, a room is its template with every cell as a level `k-1` room. Going across a cell costs whatever that cell's 25-distance table costs. Stepping out of one cells' door into its neighbour's facing door costs 1. So it's the same search over again, over the template this time. After 10 levels, the answer is room `T`'s left side to right side.

A level 0 tile can even be thought of as a room with all distances 1. Overall it's 10 levels \* 36 rooms \* 5 searches (a Dijkstra's from each door, and one from the left side), which is 1800 in total.

#### Avoiding Dijkstra's Algorithm

Instead of implementing Dijkstra's algorithm in hardware, I instead implemented a more "naive" search by going over all cells in order, top left to bottom right, relaxing distance estimates for each cell based on the distances of all its neighbours. This process is repeated until no more distances change across an entire pass. While this is $\mathcal{O}(v)^2$ instead of $\mathcal{O}(v \log v)$, it works fine for the relatively small number of cells in each room. On my puzzle input, most rooms needed fewer than 20 passes. At 19x19 rooms, that's approx ~7.2k "steps" per room, which if running at 50MHz, is an inconsequential time cost.

Roughly in pseudocode:

```
for level = 0 to 9:
    for each room:
        for each source in N, E, S, W, L:
            every cell's doors far away; the source door at 0
            sweep forwards, then backwards, ... until nothing changes
            the four doors' distances (and R's) are one row of the room's table
        store the table
answer = T's L to R at level 9
```

A cell takes 12 cycles: three for a chain of RAM reads (the template letter at the current cell, which room that letter names, and that room's table), four to read the cell and its neighbours from the distance RAM, and five to work out its doors and write them back.

The last five cycles were originally 1 cycle, but this caused the Fmax to drop all the way to 13MHz, so it was split into stages with registers in between. Working out a cell is a neighbour's door + 1, the smallest of three, + a table entry, the smallest of 4 + the distance to R, the smallest of four again, which is about ten 56-bit carry chains one after another.

"Infinity" was implemented as `1 << 54`. This made checking if a path to a cell from a cell with its current distance estimate as infinite (i.e., a cell that is not reachable) just needs to check if the sum (`d(u,v) = d(u,k) + e(k,v)`) exceeds `1 << 54`. To speed this up even more, rather than use a comparator, since nothing ever exceeds 2^54, a sum of any two "non-infinity" numbers will always be less than 2^55, and it's "infinity" if either bit 54 or 55 is set. So checking this became an OR of two bits instead of a 56 bit signal comparison. After these improvements, the design now meets timing at approx Fmax = 60MHz.

#### RAMs:

The tables: 25 distances per room, 56 bits for each distance value, is approx 1400 bits per room. There are two "table" ram banks, one for the level being computed, and one for the previous (essentially the "space saving trick" from dynamic programming). These two rams switch after each level, so there isn't any meaningless copying. I.e.,:

```
prev = [...]
next = [...]

loop:
    // compute contents of next using values in prev
    //...

    // swap prev and next for the next iteration
    prev, next = next, prev
```

### Visualisation:

The event struct fields for day 12 are:

```ocaml
type 'a t =
  { kind : 'a; [@bits 2]       (* 0 = a maze row, 1 = a tile got closer, 2 = a level's done *)
    room : 'a; [@bits 6]
    r : 'a; [@bits 5]
    c : 'a; [@bits 5]
    open_ : 'a; [@bits 32]     (* the maze row, a bit a tile *)
    n : 'a; [@bits 6]          (* rooms are n x n *)
    level : 'a; [@bits 4]
    value : 'a; [@bits 56] }   (* the tile's distance, or T's L to R *)
```

All 36 room's mazes are displayed in a 6x6 display on the screen as the input is read in. Then duering the level 0 searches from each room's west door, every floor tile is coloured by its distance from that door, using a heatmap from blue (near) through to green, yellow and red (far). Unreachable tiles in each room stay grey.

On the right side, the distance from T's left side to its right side is shown at every level.

An example of the visualisation is shown below:

<p align="center">
  <img src="docs/img/day12.png" width=900>
</p>

### Synthesis Report Overview:

| Metric                             | Usage    |
| ---------------------------------- | -------- |
| Logic Elements                     | 13,799   |
| Registers                          | 7,016    |
| Embedded Multiplier 9-bit elements | 0        |
| Restricted Fmax (Slow 1200mV 85C)  | 60.2 MHz |

# Day 1 Quick Commands:

Build:

dune exec bin/de10_lite.exe -- -day 1 -input inputs/examples/day01.txt -emit-project quartus/day01 -compile -program

quartzite program -sof quartus/day01/output_files/day01.sof

Simulate:

dune exec sim/sim.exe -- -day 1 -input inputs/examples/day01.txt -mp4 day01.mp4 -speed 1
