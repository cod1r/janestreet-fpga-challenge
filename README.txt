# Janestreet FPGA challenge

run `dune exec _build/default/bin/main.exe`

The testbench asserts that the output answer matches the correct answer

To truly test the correctness of the algorithm, place a user specific advent of code
day 1 input into the input string at the top of `aoc_day_01.ml` and run the above
dune command.

I have zero experience with FPGA programming.

I set up an object that represents memory that I could store things in and read from
which was the multiport_memory and then I loaded the structured input into that structure.

Then I set up a state machine using the always dsl which is converted
from my original solution.

I only did day 1.

My solution for day 1 is:
part1:
    1. add to the `value` register if the direction is 1 (right)
       subtract to the `value` register if the direction is 0 (left)
    2. wrap around 99 if the future value is higher than 99.
       wrap around 0 if the future value is lower than 0.
    3. also subtract 100 from `n` every time the turn amount is higher than or equal to 100
    4. check if `value` register is 0 and increment to `ans` register
part2:
    1. add to the `value` register if the direction is 1 (right)
       subtract to the `value` register if the direction is 0 (left)
    2. wrap around 99 if the future value is higher than 99.
       wrap around 0 if the future value is lower than 0.
    3. check if the future value will go past or land on 0 and increment to
       `ans` register

I mainly just read the docs and source code of hardcaml to learn how to set up the appropriate create
functions and to set up the proper interfaces for input and output
