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

  count =
    cur: rem:
    if (lists.length rem) == 0 then
      0
    else if rem == [ "\n" ] then
      0
    else
      let
        goal = lists.head rem;
        goalIdx = idxs."${goal}";
        steps = ints.mod ((goalIdx + 6) - cur) 6;
      in
      (if steps == 0 then 6 else steps) + (count goalIdx (lists.tail rem));

  # part 2
  # we can get the maximum distance by always starting with all the 'r's, and
  # then from 'r' the furthest we can go is 'v', so next all the 'v's, then all
  # the 'v's since 'b' is the furthest from 'v', etc etc
  # However, if there's no instances of a character, the best arrangement
  # changes, so I guess let's bruteforce it for our input?
  # Numbers are small, bruteforce is fine, I'm sure there's a more elegant answer

  charsInInput = lists.filter (e: lists.any (el: el == e) cs) (builtins.attrNames idxs);

  bestOrder =
    cur: charsLeft:
    if (lists.length charsLeft) == 0 then
      [ ]
    else
      let
        nextDists = map (n: {
          char = n;
          dist = count idxs."${cur}" [ n ];
        }) charsLeft;
        bestNext = (lists.head (builtins.sort (x: y: y.dist < x.dist) nextDists)).char;
      in
      [ bestNext ] ++ (bestOrder bestNext (lists.filter (c: c != bestNext) charsLeft));

  sorted = lists.concatMap (x: builtins.genList (_: x) (lists.count (el: el == x) cs)) (
    bestOrder "r" charsInInput
  );
in
{
  part1 = count 0 cs;
  # We could just do math multiplication like "number of each letter * 6 +
  # distance between changes between letters", but we already wrote the code to
  # count, so whatev.
  part2 = count 0 sorted;
}
