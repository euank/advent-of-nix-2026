{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day01";

  nums = map (ints.parse) (strings.lines input);

  uniqC = state: xs:
    if (lists.length xs) == 0 then state
    else
      let
        n = toString (lists.head xs);
        state' =
          if state ? "${n}" then state // { "${n}" = state.${n} + 1; }
          else state // { "${n}" = 1; };
      in
      uniqC state' (lists.tail xs);

  numCounts = uniqC { } nums;
  freqSorted = map (v: ints.parse v.name) (builtins.sort (l: r: l.value < r.value) (attrs.mapAttrsToList (name: value: { inherit name value; }) numCounts));
  ans = xs:
    let e = lists.elemAt xs;
    in (e 0) * (e 1) * (e 2);

in
{
  part1 = ans (lists.reverse freqSorted);
  part2 = ans freqSorted;
}
