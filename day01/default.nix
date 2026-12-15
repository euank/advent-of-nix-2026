{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day01";

  nums = input |> strings.lines |> map ints.parse;

  uniqC =
    state: xs:
    if (lists.length xs) == 0 then
      state
    else
      let
        n = lists.head xs |> toString;
        state' = if state ? "${n}" then state // { "${n}" = state.${n} + 1; } else state // { "${n}" = 1; };
      in
      uniqC state' <| lists.tail xs;

  numCounts = uniqC { } nums;
  freqSorted =
    attrs.mapAttrsToList (name: value: { inherit name value; }) numCounts
    |> builtins.sort (l: r: l.value < r.value)
    |> map (v: ints.parse v.name);
  ans =
    xs:
    let
      e = lists.elemAt xs;
    in
    (e 0) * (e 1) * (e 2);

in
{
  part1 = ans <| lists.reverse freqSorted;
  part2 = ans freqSorted;
}
