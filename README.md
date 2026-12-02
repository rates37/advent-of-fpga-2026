real readme coming soon



### Day 1 Quick Commands:

Build:

dune exec bin/de10_lite.exe -- -day 1 -input inputs/examples/day01.txt -emit-project quartus/day01 -compile

quartzite program -sof quartus/day01/output_files/day01.sof

Simulate:

dune exec sim/sim.exe -- -day 1 -input inputs/examples/day01.txt -mp4 day01.mp4 -speed 1
