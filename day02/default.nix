{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day02";
  idxs = {
    "r" = 0;
    "o" = 1;
    "y" = 2;
    "g" = 3;
    "b" = 4;
    "v" = 5;
  };

  cs = strings.chars input;

  count = cur: rem:
    if (lists.length rem) == 0 then 0
    else if rem == [ "\n" ] then 0
    else
      let
        goal = lists.head rem;
        goalIdx = idxs."${goal}";
        steps = ints.mod ((goalIdx + 6) - cur) 6;
      in
      (if steps == 0 then 6 else steps) + (count goalIdx (lists.tail rem));
in
{
  part1 = count 0 cs;
}
