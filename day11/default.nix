{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day11";

  parse =
    let
      lines = strings.lines input;
      parseLine = line:
        let
          ms = builtins.match "acc = ([^ ]+) ([-+]) ([^ ]+)( if acc ([<>]) ([^ ]+))?" line;
          el = lists.elemAt ms;
          cond = if (el 3) == null then (_: true) else let lt = (el 4) == "<"; val = ints.parse (el 5); in (acc: if lt then acc < val else acc > val);
          op =
            let
              mop = if (el 1) == "-" then builtins.sub else builtins.add;
              n = if (el 0) == "acc" then ints.parse (el 2) else ints.parse (el 0);
            in
            if (el 0) == "acc" then (acc: mop acc n)
            else (acc: mop n acc);
        in
        {
          inherit cond op;
        };
    in
    map parseLine lines;

  part1 =
    let
      ops = parse;
    in
    builtins.foldl' (acc: op: if op.cond acc then op.op acc else acc) 2026 ops;

in
{
  inherit part1;
}
