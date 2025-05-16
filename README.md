# Functional-Four
## CS 3110 Final Project:
- **Sucheer Maddury (sm2939)**
- **Rohan Sonakya (rss359)**
- **Ayan Kohli (ak2668)**
- **Mihir Shankar (ms3785)**

## Project Description:
This project is aimed as an exercise in finding optimal strategy in No Limit Texas Hold'Em (NLH). Typically, Game Theory Optimal (GTO) play is defined as the convergence to Nash Equilibrium, however in practice calculating true Nash in Hold'Em is extremely intense. Over a continuous bet sizing distribution, it is an NP-hard problem, and even over a discrete decision space, it can take hyper-optimized trees written in assembly, a variety of bucketing and simplification methods, and high performance computers. 

In order to simplify this task to make it doable both in terms of code complexity and performance, we simplify the decision space to the following constraints, asymptotically decreasing the size of the strategy:
1. Heads Up (HU) - Only two players, rather than a full ring.
2. Push Fold - Preflop, the only decisions available to a given player are to go all-in or fold.
3. Set stack depths - 200 big-blinds (BB)

With this, we require only two "ranges" which themselves describe our entire strategy: one out-of-position (OOP) range for the small blind, and another in-position (IP) range for the big blind. In practice, calculating even this was quite a difficult and performance heavy task.

To show this in a deliverable format, we build an OCaml-pure NLH infrastructure and code the solver on this infrastructure. Once the solver converges, the player can play a bot, which directly uses the found strategy, and observe the decisions it makes. A variety of comfort features such as aesthetics, bankroll and pot tracking, and an equity calculator are implemented for the user's convenience.

## Usage:
To clone and install this project:
```bash
git clone https://github.coecis.cornell.edu/sm2939/Functional-Four.git
dune build
```
Run the strategy-finder. The project comes with a precomputed equity matrix to save time (~20 minutes). If one isn't found, it will calculate one again:
```bash
dune exec bin/nash_exec.exe
```
Start the game!
```bash
dune exec bin/main.exe
```

## Algorithmic Features:
Beyond the data structures and frontend, a few algorithm sets were used to achieve different parts of the infrastructure:
- ``Hand.ml``: Includes the algorithms for assessing the best 5-card hand a player can make with their hole cards and the board
- ``Equity.ml``: Equity calculation. Initially, an enumerative combinatorial approach was used, but was switched to a Monte-Carlo method with a provably-low error bound for efficiency reasons.
- ``Buckets.ml``: Builds the initial stub ranges and equity matrices. Uses a "bucketing" strategy to treat similar hands together (for example, all 6 suit combinations of AA are treated the same, since they have the exact same equity preflop)
- ``Equilibrium.ml``: The main convergence algorithm. Mainly uses comparative EV and smoothing to build a polarized range for the OOP player, and a linear range for the IP player (intuitive). Uses logistic regression to polarize the OOP player. 

## Found Ranges:
*Note that these ranges are NOT perfect. We apply a mainly EV-based approach so that the algorithm has a clear path towards convergence. We acknowledge that the strategy likely could be more balanced, however the range does generally follow the OVERALL all-in or fold frequency from each position. It also agrees with the principle that the OOP player should be more aggressive while the IP player more linear. As a result, we are reasonably happy with the results.*

| **IP Range**            | **OOP Range**            |
|:----------------------:|:----------------------:|
| ![BB](data/IP_Ranges_Image.jpg) | ![SB](data/OOP_Ranges_Image.jpg) |


