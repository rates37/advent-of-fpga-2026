# Advent of FPGA 2026

This repo has my solutions to [Advent of Code 2026](https://adventofcode.com/2026), written in Hardcaml, and run on a Terasic DE10-Lite board, using [quartzite](https://github.com/rates37/quartzite) - an Ocaml library I wrote to add support for Intel/Altera FPGAs, their dev boards, and peripherals. Quartzite provides board support (the top level, pin assignments, the Quartus project, compiling, and programming/flashing the board), so there's no hand-written Verilog or Quartus GUI usage needed.

My goal this year is to be able to watch a visualisation of each puzzle get solved. Each day draws how it's solving the puzzle on a VGA monitor while it runs, at a speed that can be controlled by the user.

## Summary of Results:

| Day | Visualisation                                            | Logic Elements | Fmax (Slow 1200mV 85C) |
| --- | -------------------------------------------------------- | -------------- | ---------------------- |
| 1   | ID's on a conveyor belt                                  | 3,336          | 50.2 MHz               |
| 2   | Robot going round hexagon of waypoints                   | 1,632          | 61.0 MHz               |
| 3   | The map with every square's corners lit up as it's found | 7,380          | 58.4 MHz               |

Note: A minimum of 50MHz is targeted because the DE10-lite's on-board clock is 50MHz.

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

todo

## Day 3: Foggy Forest

todo

# Repo Layout

todo

### Day 1 Quick Commands:

Build:

dune exec bin/de10_lite.exe -- -day 1 -input inputs/examples/day01.txt -emit-project quartus/day01 -compile

quartzite program -sof quartus/day01/output_files/day01.sof

Simulate:

dune exec sim/sim.exe -- -day 1 -input inputs/examples/day01.txt -mp4 day01.mp4 -speed 1
