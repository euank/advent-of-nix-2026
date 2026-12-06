{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day06";

  parse = data:
    let
      lines = strings.lines data;
      parseLine = line:
        let
          ps = strings.split "-" line;
        in
        {
          id = ints.parse (lists.head ps);
          conns = strings.split "," (lists.elemAt ps 1);
        };
    in
    map parseLine lines;


  # we're given a not fully fleshed out thing, flesh out all the points
  fleshOutGrid = data:
    let
      addPair = state: pair:
        attrs.recursiveUpdate state {
          "${toString pair.lhs}" = { "${toString pair.rhs}" = true; };
          "${toString pair.rhs}" = { "${toString pair.lhs}" = true; };
        };
      addPoints = state: line:
        builtins.foldl' addPair state (builtins.foldl' (acc: el: acc ++ [{ lhs = line.id; rhs = el; }]) [ ] line.conns);
    in
    builtins.foldl' addPoints { } data;

  findCorners = grid:
    let
      ids = builtins.attrNames grid;
    in
    lists.filter (id: lists.length (builtins.attrValues grid."${id}") == 2) ids;

  augmentGrid = state:
    let
      queue = state.queue;
      dist = (state.distsFromCorner).${lists.head queue};
      neighbors = builtins.attrNames state.grid.${lists.head queue};
      toQueue = lists.filter (neigh: !(state.distsFromCorner ? "${neigh}") || (state.distsFromCorner."${neigh}" > (dist + 1))) neighbors;
    in
    if (lists.length state.queue) == 0 then state
    else
      augmentGrid {
        queue = (lists.tail state.queue) ++ toQueue;
        distsFromCorner = builtins.foldl' (acc: neigh: acc // { "${neigh}" = dist + 1; }) state.distsFromCorner toQueue;
        grid = state.grid;
      };

  part1Answer = input:
    let
      grid = fleshOutGrid (parse input);
      corners = findCorners grid;
      # edgeLen = ints.sqrt (lists.length (builtins.attrNames grid));
      ag = augmentGrid {
        queue = corners;
        distsFromCorner = builtins.foldl' (acc: corner: acc // { "${corner}" = 0; }) { } corners;
        inherit grid;
      };
      # the center is the largest distance from all corners
      dists = attrs.attrValues ag.distsFromCorner;
      maxDist = lists.head (builtins.sort (a: b: a > b) dists);
    in
    ints.parse (lists.head (attrs.attrNames (attrs.filter (name: value: if value == maxDist then true else false) ag.distsFromCorner)));
in
{
  part1 = part1Answer input;
}
