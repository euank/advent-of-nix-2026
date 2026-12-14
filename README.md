## Advent of Nix (2026)

### Past years

- [2025](https://github.com/euank/advent-of-nix-2025)
- [2024](https://github.com/euank/advent-of-nix-2024)
- [2023](https://github.com/euank/advent-of-nix-2023)
- [2022](https://github.com/euank/advent-of-nix-2022) (incomplete)
- [2021](https://github.com/euank/advent-of-nix-2021)

### 2026

I'm going to avoid using the `nixpkgs` stdlib again this time, however I'll
freely copy code from my 2025 attempt, and may vendor in some functionality
from the stdlib where it seems prudent to do so.

**AI Usage**

AI will not be used for producing, reviewing, or editing any code.

AI may be used as a glorified search engine in some cases (like asking chatgpt "What was the Simplex algorithm again?" type queries), but all the code will be purely hand-written.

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

I ended up with something that runs in 2.5 hours on my machine, taking 20GiB of memory.

If you do choose to run this one, well, have fun.

**day 10**

This one takes ~10 minutes to run and ~42GiB of memory.
This isn't unusual for any problem that uses a heap, heaps in nix are not fast.
