{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day03";

  parse = data:
    let
      grid = map (strings.chars) (strings.lines input);
      coordsList = lists.filter (f: f != null) (lists.flatten (arr2.imap (x: y: el: if el == "#" then { inherit x y; } else null) grid));
    in
    {
      coords = coordsList;
      xs = builtins.foldl' attrs.recursiveUpdate { } (map (el: { "${toString el.x}" = { "${toString el.y}" = true; }; }) coordsList);
    };

  squaresWithCorner = x: y: data:
    let
      candidateXs = lists.filter (x': x' != x) ((map ints.parse) (builtins.attrNames data.xs));
    in
    # we fixed the upper left corner at (x, y), and picked a candidate x
      # We need thus the following 4 points:
      # (x, y), (cx, y), (x, cy), (cx, cy) where cy = y + (cx -x)
    builtins.foldl' builtins.add 0 (map (cx: let cy = y + cx - x; in if data.xs."${toString cx}" ? "${toString y}" && data.xs."${toString cx}" ? "${toString cy}" && data.xs."${toString x}" ? "${toString cy}" then 1 else 0) candidateXs);

  countSquares = data:
    let
      ans = builtins.foldl' (acc: xy: acc + (squaresWithCorner xy.x xy.y data)) 0 data.coords;
    in
    # we double count squares due to counting both corners
    ans / 2;

in
{
  part1 = countSquares (parse input);
}
