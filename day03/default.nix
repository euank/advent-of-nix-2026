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
      ys = builtins.foldl' attrs.recursiveUpdate { } (map (el: { "${toString el.y}" = { "${toString el.x}" = true; }; }) coordsList);
    };


  squaresWithCorner = x: y: data:
    let
      candidateYs = lists.filter (y': y' != y) (attrs.attrNames data.xs."${toString x}");
      candidateXs = lists.filter (x': x' != x) (attrs.attrNames data.ys."${toString y}");
      candidates' = lists.flatten (map (x: map (y: { inherit x y; }) candidateYs) candidateXs);
      candidates'' = builtins.sort (lhs: rhs: if lhs.x == rhs.x then builtins.lessThan lhs.y rhs.y else builtins.lessThan lhs.x rhs.x) candidates';
      doUniq = xs: if (lists.length xs) <= 1 then xs else if (lists.head xs) == (lists.head (lists.tail xs)) then doUniq (lists.tail xs) else [ (lists.head xs) ] ++ (doUniq (lists.tail xs));
      candidates = doUniq candidates'';
    in
    (builtins.foldl' (acc: xy: acc + (if data.xs ? "${xy.x}" && data.xs."${xy.x}" ? "${xy.y}" then (builtins.trace "${toString xy.x}.${toString xy.y}" 1) else 0)) 0 candidates) / 4;


  countSquares = data:
    let
      ans = builtins.foldl' (acc: xy: acc + (squaresWithCorner xy.x xy.y data)) 0 data.coords;
    in
    # divide by 4 since we counted each square from each corner
    ans / 4;

in
{
  part1 = countSquares (parse input);
}
