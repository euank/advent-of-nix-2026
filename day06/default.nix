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

  # part 2

  # So for part 1, we have the distance of each node from any corner, and we
  # have their adjacencies.
  # Now we need to figure out the coordinates of a specific point given some
  # others.
  # We can also identify the edges, akin to how we found the corners, by
  # finding all nodes with arity of 3 (instead of 2 for corners)
  # We can figure out which edges are adjacent to corners by walking the two
  # adjacencies from a corner until we hit another corner.
  # If we take one corner, assume that corner will be upper left, then we can find the top and left sides by simply walking out from it.
  # We can then figure out our coordinates by finding the shortest distance
  # to any edge from our points, which gives us the coordinates in our
  # "assume this corner is 0, 0", and then we just have to translate
  # I guess let's do that.

  findEdges = grid: corners:
    let
      cornersSet = builtins.foldl' (acc: c: acc // { "${c}" = true; }) { } corners;
      ulCorner = lists.head corners;
      edgeLen = ints.sqrt (lists.length (builtins.attrNames grid));
      ulCornerConns = builtins.attrNames grid."${ulCorner}";
      topEdgeStart = lists.elemAt ulCornerConns 0;
      leftEdgeStart = lists.elemAt ulCornerConns 1;
      # and now let's find the edge
      findEdge = state:
        let
          nextNodes = builtins.attrNames grid."${state.curNode}";
          # nix ones we've seen already
          nextNodes' = lists.filter (n: !(state.visited ? "${n}")) nextNodes;
        in
        # found our path
        if state.goals ? "${state.curNode}" then state.path ++ [ state.curNode ]
        # this path is a deadend, we went edgelen without hitting a corner, so
        # it's nothing
        else if state.steps >= edgeLen then null
        # otherwise, we still can keep searching, keep looking
        else
          builtins.foldl'
            (acc: el:
              let
                next = seq (findEdge {
                  curNode = el;
                  visited = state.visited // { "${state.curNode}" = true; };
                  path = state.path ++ [ state.curNode ];
                  steps = state.steps + 1;
                  goals = state.goals;
                });
              in
              if acc == null then next else if next == null then acc else if (lists.length acc) < (lists.length next) then acc else next)
            null
            nextNodes';

      topEdge = findEdge {
        curNode = topEdgeStart;
        visited = { "${ulCorner}" = true; };
        path = [ "${ulCorner}" ];
        steps = 1;
        goals = cornersSet;
      };
      leftEdge = findEdge {
        curNode = leftEdgeStart;
        visited = { "${ulCorner}" = true; };
        path = [ "${ulCorner}" ];
        steps = 1;
        goals = cornersSet;
      };

      # okay, so we have our edges, let's ground our coordinates
      leftEdgeSet = builtins.foldl' (acc: c: acc // { "${c}" = true; }) { } leftEdge;
      topEdgeSet = builtins.foldl' (acc: c: acc // { "${c}" = true; }) { } topEdge;

      xys = map
        (node:
          let
            x = lists.length (findEdge {
              curNode = node;
              visited = { "${node}" = true; };
              path = [ ];
              steps = 0;
              goals = leftEdgeSet;
            });
            y = lists.length (findEdge {
              curNode = node;
              visited = { "${node}" = true; };
              path = [ ];
              steps = 0;
              goals = topEdgeSet;
            });
          in
          { inherit x y; }) [ "1" "2" "3" "2026" ];

      knownCoords = [
        { x = 47; y = 30; }
        { x = 29; y = 59; }
        { x = 56; y = 35; }
      ];

      # now we need to figure out the right flips/rotates for this
      # we can bruteforce that because there's only like 8 or something, so
      # whatever
      orientations = [
        rec { apply = xy: xy; rev = apply; } # id
        # 90/270
        { apply = xy: { x = -1 * xy.y; y = xy.x; }; rev = xy: { x = xy.y; y = -1 * xy.x; }; }
        # 180
        rec { apply = xy: { x = -1 * xy.x; y = -1 * xy.y; }; rev = apply; }
        # 270/90
        { apply = xy: { x = xy.y; y = -1 * xy.x; }; rev = xy: { x = -1 * xy.y; y = xy.x; }; }
        # flip
        rec { apply = xy: { x = -1 * xy.x; y = xy.y; }; rev = apply; }
        # flip/90
        rec { apply = xy: { x = -1 * xy.y; y = -1 * xy.x; }; rev = apply; }
        # flip/180
        rec { apply = xy: { x = xy.x; y = -1 * xy.y; }; rev = apply; }
        # flip/270
        rec { apply = xy: { x = xy.y; y = xy.x; }; rev = apply; }
      ];
      addXY = lhs: rhs: { x = lhs.x + rhs.x; y = lhs.y + rhs.y; };
      eqXY = lhs: rhs: lhs.x == rhs.x && lhs.y == rhs.y;

      findAnswer = ors:
        let
          # it's easier to transform the known coordinates, and then undo the
          # transformation for the answer ones than to transform the whole grid.
          try = lists.head ors;
          knownCs = map try.apply knownCoords;
          offset = {
            x = (lists.elemAt xys 0).x - (lists.elemAt knownCs 0).x;
            y = (lists.elemAt xys 0).y - (lists.elemAt knownCs 0).y;
          };
          check0 = eqXY (addXY offset (lists.elemAt knownCs 0)) (lists.elemAt xys 0);
          check1 = eqXY (addXY offset (lists.elemAt knownCs 1)) (lists.elemAt xys 1);
          check2 = eqXY (addXY offset (lists.elemAt knownCs 2)) (lists.elemAt xys 2);
          ans = addXY { x = -1 * offset.x; y = -1 * offset.y; } (lists.elemAt xys 3);
        in
        if (lists.length ors) == 0 then throw "no orientations worked"
        else if !check0 then throw throw "oops"
        else if check1 && check2 then try.rev ans
        else findAnswer (lists.tail ors);
    in
    findAnswer orientations;


  part2Answer = input:
    let
      grid = fleshOutGrid (parse input);
      corners = findCorners grid;
      edges = findEdges grid corners;
    in
    edges;

in
{
  part1 = part1Answer input;
  part2 = part2Answer input;
}
