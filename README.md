# Advent of Code 2026 in Roc

If you've never heard of Advent of Code, you're missing out. Check it out now at [adventofcode.com](https://adventofcode.com/about)!

I mostly do AoC puzzles for fun, and I've found that it's a great way to get some experience with some programming languages, such as Roc, Haskell, Julia or Rust.

This repository contains my solutions to the [AoC 2026](https://adventofcode.com/2026) puzzles using Roc. I gave myself an extra challenge to make all the code execute 100% at compile-time. Roc is great for that: it will run as much code as it can at compile time, if it's defined at the top level. As a result, the compiled binary just prints the solution (therefore all the compiled binaries are exactly 67,168 bytes long, at least on my Macbook).

If you have suggestions for things I could improve, please don't hesitate to file an issue or submit a PR. Thanks!

## Usage

Make sure you have Roc and Git installed, then open a terminal and run:

```shell
git clone https://github.com/ageron/aoc2026-roc
cd aoc2026-roc
roc --opt=speed day01.roc
```

The data needs to be placed in a file named `day01.txt` in the `data/` folder.

Replace `day01` with any other day you wish in the instructions above.

Have fun!
