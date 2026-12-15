## Advent of Nix (2026)

### Past years

- [2025](https://github.com/euank/advent-of-nix-2025)
- [2024](https://github.com/euank/advent-of-nix-2024)
- [2023](https://github.com/euank/advent-of-nix-2023) (incomplete)
- [2022](https://github.com/euank/advent-of-nix-2022) (incomplete)
- [2021](https://github.com/euank/advent-of-nix-2021)

### 2026

*Note: this year is now completed*

I avoided using the `nixpkgs` stdlib again this time, however I
did copy code from my previous attempts (such as a heap implementation), and
vendored in a few trivial-ish functions from the nixpkgs lib.

**AI Usage**

AI was not be used for producing, reviewing, or editing any code.

AI was used as a glorified search engine a couple times, and to ask for "give me the correct command to cpu profile a nix program and get a flamegraph".

### Solution runtime

nix is a _bad_ language for math and data-structures. Here's the runtimes I ended up with (on a Ryzen 7 7700X).

| Day | Mem (MB)| Time  |
|-----|--------:|------:|
| 01  | 299 MB  | 1s    |
| 02  | 91 MB   | 1s    |
| 03  | 604 MB  | 44s   |
| 04  | 4806 MB | 31s   |
| 05  | 494 MB  | 6.5s  |
| 06  | 11569 MB | 47.5s |
| 07  | 970 MB  | 3.7s  |
| 08  | 62 MB   | 0.04s |
| 09  | 1763 MB  | 2h24m |
| 10  | 39342 MB  | 7m55s |
| 11  | 1258 MB  | 17s   |
| 12  | 955 MB  | 1m44s |


#### Running solutions

To run a given day (XX), use:

```
./run.sh XX
```

Days are padded to length two so `01`, `02`, `10`, etc.

#### Notes on specific days

**day 03**

We're getting to slow running solutions quicker than usual this year.

It takes ~2 minutes on my machine.

**day 05**

I asked ChatGPT for advice on making flamegraphs of heap usage for nix and
copied some commands from it to see where my memory was going.

**day 09**

This was the hardest day for me by far (part 2 at least).

I trialed a lot of different optimizations and tricks, and even so, it still
took ages.

I ended up with something that runs in 2.5 hours on my machine, taking 20GiB of memory (originally, I improved the memory some later).

If you do choose to run this one, well, have fun.

**day 10**

This one takes ~10 minutes to run and ~42GiB of memory.
This isn't unusual for any problem that uses a heap, heaps in nix are not fast.
