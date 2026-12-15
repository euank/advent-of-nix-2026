{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day03";

  parse =
    data:
    let
      grid = map (strings.chars) (strings.lines input);
      # double everything so the division by 2 we do below is easy without floats
      coordsList = lists.filter (f: f != null) (
        lists.flatten (
          arr2.imap (
            x: y: el:
            if el == "#" then
              {
                x = x * 2;
                y = y * 2;
              }
            else
              null
          ) grid
        )
      );
    in
    {
      coords = coordsList;
      xs = builtins.foldl' attrs.recursiveUpdate { } (
        map (el: {
          "${toString el.x}" = {
            "${toString el.y}" = true;
          };
        }) coordsList
      );
      ys = builtins.foldl' attrs.recursiveUpdate { } (
        map (el: {
          "${toString el.y}" = {
            "${toString el.x}" = true;
          };
        }) coordsList
      );
    };

  squaresWithCorner =
    x: y: data:
    let
      candidateXs = lists.filter (x': x' != x) ((map ints.parse) (builtins.attrNames data.xs));
    in
    # we fixed the upper left corner at (x, y), and picked a candidate x
    # We need thus the following 4 points:
    # (x, y), (cx, y), (x, cy), (cx, cy) where cy = y + (cx -x)
    builtins.foldl' builtins.add 0 (
      map (
        cx:
        let
          cy = y + cx - x;
        in
        if
          data.xs."${toString cx}" ? "${toString y}"
          && data.xs."${toString cx}" ? "${toString cy}"
          && data.xs."${toString x}" ? "${toString cy}"
        then
          1
        else
          0
      ) candidateXs
    );

  countSquares =
    data:
    let
      ans = builtins.foldl' (acc: xy: acc + (squaresWithCorner xy.x xy.y data)) 0 data.coords;
    in
    # we double count squares due to counting both corners
    ans / 2;

  # part 2

  # bruteforce time? Bruteforce time.
  rotatedSquares =
    x: y: data:
    let
      ox = x;
      oy = y;
      candidateXs = map ints.parse (builtins.attrNames data.xs);
      candidateYs = map ints.parse (builtins.attrNames data.ys);
      candidateXYs = lists.flatten (map (x: map (y: { inherit x y; }) candidateYs) candidateXs);

      isSquare =
        x': y':
        let
          midpoint = {
            x = (x' + ox) / 2;
            y = (y' + oy) / 2;
          };
          points = [
            { inherit x y; }
            {
              x = x';
              y = y';
            }
            {
              x = midpoint.x - (y' - oy) / 2;
              y = midpoint.y + (x' - ox) / 2;
            }
            {
              x = midpoint.x + (y' - oy) / 2;
              y = midpoint.y - (x' - ox) / 2;
            }
          ];
        in
        if x' == ox && y' == oy then
          false
        else
          lists.all (
            xy: data.xs ? "${toString xy.x}" && data.xs."${toString xy.x}" ? "${toString xy.y}"
          ) points;
    in
    builtins.foldl' (acc: xy: acc + (if (isSquare xy.x xy.y) then 1 else 0)) 0 candidateXYs;

  countSquares2 =
    data:
    let
      ans = builtins.foldl' (acc: xy: acc + (rotatedSquares xy.x xy.y data)) 0 data.coords;
    in
    # we counted each corner of a square, so divide by the 4
    ans / 4;

in
{
  part1 = countSquares (parse input);
  part2 = countSquares2 (parse input);
}
