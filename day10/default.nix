{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day10";

  parse =
    let
      probs = strings.split "\n\n" input;
      parseProb = p:
        let
          grid = map (strings.chars) (strings.lines p);
        in
        {
          inherit grid;
          starts = lists.filter (el: el != null) (lists.flatten (arr2.imap (x: y: el: if el == "@" then { inherit x y; } else null) grid));
        };
    in
    map parseProb probs;


  # the inputs all look small enough we can just bruteforce, why not
  solveProb = grid: start:
    let
      s = builtins.genericClosure {
        startSet = [{
          key = [ start.x start.y ];
          cost = 0;
          x = start.x;
          y = start.y;
          val = "@";
        }];

        operator = cur:
          let
            el = arr2.getDef grid cur.x cur.y "#";
            l = { x = -1; y = 0; };
            r = { x = 1; y = 0; };
            u = { x = 0; y = -1; };
            d = { x = 0; y = 1; };
          in
          if el == "S" then [ ]
          else if el == "#" then [ ]
          # explore
          else
            map
              (d: rec {
                x = cur.x + d.x;
                y = cur.y + d.y;
                key = [ x y ];
                cost = cur.cost + 1;
                val = arr2.getDef grid x y "#";
              }) [ u r d l ];
      };
    in
    builtins.foldl' (acc: el: if el.val == "S" then el.cost else acc) null s;

  solveProbSet = gridset:
    let
      solves = map (start: solveProb gridset.grid start) gridset.starts;
    in
    builtins.foldl' builtins.add 0 solves;

  part1 =
    let
      probs = parse;
    in
    builtins.foldl' (acc: el: acc * (solveProbSet el)) 1 probs;

  part2 = null;
in
{
  inherit part1 part2;
}
