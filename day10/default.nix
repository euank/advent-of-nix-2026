{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day10";

  parse =
    let
      probs = strings.split "\n\n" input;
      parseProb =
        p:
        let
          grid = map (strings.chars) (strings.lines p);
        in
        {
          inherit grid;
          starts = lists.filter (el: el != null) (
            lists.flatten (
              arr2.imap (
                x: y: el:
                if el == "@" then { inherit x y; } else null
              ) grid
            )
          );
        };
    in
    map parseProb probs;

  # the inputs all look small enough we can just bruteforce, why not
  solveProb =
    grid: start:
    let
      s = builtins.genericClosure {
        startSet = [
          {
            key = [
              start.x
              start.y
            ];
            cost = 0;
            x = start.x;
            y = start.y;
            val = "@";
          }
        ];

        operator =
          cur:
          let
            el = arr2.getDef grid cur.x cur.y "#";
            l = {
              x = -1;
              y = 0;
            };
            r = {
              x = 1;
              y = 0;
            };
            u = {
              x = 0;
              y = -1;
            };
            d = {
              x = 0;
              y = 1;
            };
          in
          if el == "S" then
            [ ]
          else if el == "#" then
            [ ]
          # explore
          else
            map
              (d: rec {
                x = cur.x + d.x;
                y = cur.y + d.y;
                key = [
                  x
                  y
                ];
                cost = cur.cost + 1;
                val = arr2.getDef grid x y "#";
              })
              [
                u
                r
                d
                l
              ];
      };
    in
    builtins.foldl' (
      acc: el:
      if el.val == "S" then
        {
          cost = el.cost;
          x = el.x;
          y = el.y;
        }
      else
        acc
    ) null s;

  solveProbSet =
    gridset:
    let
      solves = map (start: solveProb gridset.grid start) gridset.starts;
    in
    builtins.foldl' (acc: el: acc + el.cost) 0 solves;

  part1 =
    let
      probs = parse;
    in
    builtins.foldl' (acc: el: acc * (solveProbSet el)) 1 probs;

  # part2 -- oh wow, that is going to be awful to bruteforce, right? I mean, I guess we have to try.
  # (reporting back: no bruteforcing did not work)
  # I guess we can just A* it and it'll be fine.
  # I'm borrowing my A* from advent of code 2022

  ptStr = p: "${toString p.x}.${toString p.y}";

  getShortest =
    shortest: pts: max:
    if pts == [ ] then
      max
    else if shortest ? "${(lists.elemAt pts 0).s}" then
      if (lists.length pts) == 1 then
        shortest."${(lists.elemAt pts 0).s}"
      else
        getShortest shortest."${(lists.elemAt pts 0).s}" (lists.tail pts) max
    else
      max;

  setShortest =
    shortest: pts: val:
    if (lists.length pts) == 1 then
      shortest
      // {
        "${(lists.elemAt pts 0).s}" = val;
      }
    else if (shortest ? "${(lists.elemAt pts 0).s}") then
      shortest
      // {
        "${(lists.elemAt pts 0).s}" = setShortest shortest."${(lists.elemAt pts 0).s}" (lists.tail pts) val;
      }
    else
      shortest
      // {
        "${(lists.elemAt pts 0).s}" = setShortest { } (lists.tail pts) val;
      };

  solveProb2 =
    grid: starts:
    let
      max = builtins.foldl' (acc: el: acc + (if el == "." || el == "S" then 1 else 0)) 0 (
        lists.flatten grid
      );

      shortestPathHeuristic =
        xys:
        let
          maxLs = builtins.foldl' (
            acc: dist:
            if acc == null then
              dist
            else if dist > acc then
              dist
            else
              acc
          ) null (map (xy: if xy.goal.x < xy.x then ints.abs (xy.x - xy.goal.x) else 0) xys);
          maxRs = builtins.foldl' (
            acc: dist:
            if acc == null then
              dist
            else if dist > acc then
              dist
            else
              acc
          ) null (map (xy: if xy.goal.x > xy.x then ints.abs (xy.x - xy.goal.x) else 0) xys);
          maxUs = builtins.foldl' (
            acc: dist:
            if acc == null then
              dist
            else if dist > acc then
              dist
            else
              acc
          ) null (map (xy: if xy.goal.y < xy.y then ints.abs (xy.y - xy.goal.y) else 0) xys);
          maxDs = builtins.foldl' (
            acc: dist:
            if acc == null then
              dist
            else if dist > acc then
              dist
            else
              acc
          ) null (map (xy: if xy.goal.y > xy.y then ints.abs (xy.y - xy.goal.y) else 0) xys);
        in
        maxLs + maxRs + maxUs + maxDs;

      shortestVal =
        state:
        let
          inherit (state) shortest frontier;
          popVal = heap.pop frontier;
          frontier' = popVal.heap;
          cur = popVal.val;
        in
        if lists.all (xy: xy.x == xy.goal.x && xy.y == xy.goal.y) cur.pts then
          (seq cur).val
        else
          let
            l = {
              x = -1;
              y = 0;
              s = "L";
            };
            r = {
              x = 1;
              y = 0;
              s = "R";
            };
            u = {
              x = 0;
              y = -1;
              s = "U";
            };
            d = {
              x = 0;
              y = 1;
              s = "D";
            };
            neighs =
              map
                (d: {
                  pts = map (
                    pt:
                    let
                      pt' = rec {
                        goal = pt.goal;
                        x = pt.x + d.x;
                        y = pt.y + d.y;
                        s = "${toString x}.${toString y}";
                      };
                      el = arr2.get grid pt'.x pt'.y;
                    in
                    if el == "#" then pt else pt'
                  ) cur.pts;
                  val = cur.val + 1;
                  # path = "${cur.path}${d.s}";
                })
                [
                  u
                  r
                  d
                  l
                ];

            neighCosts = map (n: n // { hval = n.val + (shortestPathHeuristic n.pts); }) neighs;
            # any neighs that are better than our current best cost get added
            toAdd = lists.filter (
              p:
              let
                s = getShortest shortest p.pts max;
              in
              p.val < s
            ) neighCosts;
            # Add them to the frontier and to shortest
            frontier'' = builtins.foldl' (f: p: heap.insert f p) frontier' toAdd;
            shortest' = builtins.foldl' (s: n: setShortest s n.pts n.val) shortest toAdd;
          in
          shortestVal {
            shortest = shortest';
            frontier = frontier'';
          };
    in
    shortestVal {
      shortest = { };
      frontier = (
        heap.insert (heap.mkHeap (lhs: rhs: (lhs.hval - rhs.hval))) {
          pts = map (
            s:
            let
              g = solveProb grid s;
            in
            s
            // {
              s = "${ptStr s}";
              goal = {
                x = g.x;
                y = g.y;
              };
            }
          ) starts;
          val = 0;
          hval = shortestPathHeuristic starts;
          # path = "";
        }
      );
    };

  part2 =
    let
      probs = parse;
    in
    builtins.foldl' (acc: el: acc * (solveProb2 el.grid el.starts)) 1 probs;
in
{
  inherit part1 part2;
}
