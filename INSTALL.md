To install and build our system, please download and extract the zip file and run "dune build"

First, run "dune exec bin/nash_exec.exe" to store the in-position and out-of-position ranges for the solver.

We have provided a precomputed equity matrix for you in data/equity_matrix.json. If you would like to produce a new one,
please delete that file and run the nash executable. It will take ~20-25 minutes.

To run the main poker program, please run "dune exec bin/main.exe"
