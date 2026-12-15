{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day06";

  parse =
    data:
    let
      lines = strings.lines data;
      parseLine =
        line:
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
  fleshOutGrid =
    data:
    let
      addPair =
        state: pair:
        attrs.recursiveUpdate state {
          "${toString pair.lhs}" = {
            "${toString pair.rhs}" = true;
          };
          "${toString pair.rhs}" = {
            "${toString pair.lhs}" = true;
          };
        };
      addPoints =
        state: line:
        builtins.foldl' addPair state (
          builtins.foldl' (
            acc: el:
            acc
            ++ [
              {
                lhs = line.id;
                rhs = el;
              }
            ]
          ) [ ] line.conns
        );
    in
    builtins.foldl' addPoints { } data;

  findCorners =
    grid:
    let
      ids = builtins.attrNames grid;
    in
    lists.filter (id: lists.length (builtins.attrValues grid."${id}") == 2) ids;

  augmentGrid =
    state:
    let
      queue = state.queue;
      dist = (state.distsFromCorner).${lists.head queue};
      neighbors = builtins.attrNames state.grid.${lists.head queue};
      toQueue = lists.filter (
        neigh: !(state.distsFromCorner ? "${neigh}") || (state.distsFromCorner."${neigh}" > (dist + 1))
      ) neighbors;
    in
    if (lists.length state.queue) == 0 then
      state
    else
      augmentGrid {
        queue = (lists.tail state.queue) ++ toQueue;
        distsFromCorner = builtins.foldl' (
          acc: neigh: acc // { "${neigh}" = dist + 1; }
        ) state.distsFromCorner toQueue;
        grid = state.grid;
      };

  part1Answer =
    input:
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
    ints.parse (
      lists.head (
        attrs.attrNames (
          attrs.filter (name: value: if value == maxDist then true else false) ag.distsFromCorner
        )
      )
    );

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

  findCoords =
    grid: corners:
    let
      ulCorner = lists.head corners;
      # and now let's find the edge
      edgeSearch = builtins.genericClosure {
        startSet = [
          {
            key = ulCorner;
            steps = 0;
            parent = null;
          }
        ];

        operator =
          node:
          map (p: {
            key = p;
            steps = node.steps + 1;
            parent = node;
          }) (builtins.attrNames grid."${node.key}");
      };

      parentPath =
        node: if node.parent == null then [ node.key ] else (parentPath node.parent) ++ [ node.key ];

      # we have the path from ulCorner to every other node.
      # now, find the shortest paths to the three other corners, the shortest two of those are our top / left edges
      ulPathTo =
        node:
        let
          fn = lists.head (lists.filter (el: el.key == node) edgeSearch);
        in
        parentPath fn;

      pathsToCorners = map ulPathTo [
        (lists.elemAt corners 1)
        (lists.elemAt corners 2)
        (lists.elemAt corners 3)
      ];
      pathsToCorners' = builtins.sort (lhs: rhs: (lists.length lhs) < (lists.length rhs)) pathsToCorners;
      topEdge = lists.elemAt pathsToCorners' 0;
      leftEdge = lists.elemAt pathsToCorners' 1;

      # okay, so we have our edges, let's ground our coordinates
      leftEdgeSet = builtins.foldl' (acc: c: acc // { "${c}" = true; }) { } leftEdge;
      topEdgeSet = builtins.foldl' (acc: c: acc // { "${c}" = true; }) { } topEdge;

      xys =
        map
          (
            node:
            let
              search = builtins.genericClosure {
                startSet = [
                  {
                    key = node;
                    steps = 0;
                    parent = null;
                  }
                ];
                operator =
                  node:
                  map (p: {
                    key = p;
                    steps = node.steps + 1;
                    parent = node;
                  }) (builtins.attrNames grid."${node.key}");
              };

              xPaths = map parentPath (lists.filter (el: leftEdgeSet ? "${el.key}") search);
              yPaths = map parentPath (lists.filter (el: topEdgeSet ? "${el.key}") search);
              xPaths' = builtins.sort (lhs: rhs: (lists.length lhs) < (lists.length rhs)) xPaths;
              yPaths' = builtins.sort (lhs: rhs: (lists.length lhs) < (lists.length rhs)) yPaths;

              x = lists.length (lists.head xPaths');
              y = lists.length (lists.head yPaths');
            in
            {
              inherit x y;
            }
          )
          [
            "1"
            "2"
            "3"
            (if grid ? "2026" then "2026" else "7")
          ];

      knownCoords =
        if grid ? "2026" then
          [
            {
              x = 47;
              y = 30;
            }
            {
              x = 29;
              y = 59;
            }
            {
              x = 56;
              y = 35;
            }
          ]
        else
          [
            {
              x = 11;
              y = 20;
            }
            {
              x = 10;
              y = 22;
            }
            {
              x = 12;
              y = 20;
            }
          ];

      # now we need to figure out the right flips/rotates for this
      # we can bruteforce that because there's only like 8 or something, so
      # whatever
      orientations = [
        rec {
          apply = xy: xy;
          rev = apply;
        } # id
        # 90/270
        {
          apply = xy: {
            x = -1 * xy.y;
            y = xy.x;
          };
          rev = xy: {
            x = xy.y;
            y = -1 * xy.x;
          };
        }
        # 180
        rec {
          apply = xy: {
            x = -1 * xy.x;
            y = -1 * xy.y;
          };
          rev = apply;
        }
        # 270/90
        {
          apply = xy: {
            x = xy.y;
            y = -1 * xy.x;
          };
          rev = xy: {
            x = -1 * xy.y;
            y = xy.x;
          };
        }
        # flip
        rec {
          apply = xy: {
            x = -1 * xy.x;
            y = xy.y;
          };
          rev = apply;
        }
        # flip/90
        rec {
          apply = xy: {
            x = -1 * xy.y;
            y = -1 * xy.x;
          };
          rev = apply;
        }
        # flip/180
        rec {
          apply = xy: {
            x = xy.x;
            y = -1 * xy.y;
          };
          rev = apply;
        }
        # flip/270
        rec {
          apply = xy: {
            x = xy.y;
            y = xy.x;
          };
          rev = apply;
        }
      ];
      addXY = lhs: rhs: {
        x = lhs.x + rhs.x;
        y = lhs.y + rhs.y;
      };
      eqXY = lhs: rhs: lhs.x == rhs.x && lhs.y == rhs.y;

      findAnswer =
        ors:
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
          ans = addXY {
            x = -1 * offset.x;
            y = -1 * offset.y;
          } (lists.elemAt xys 3);
        in
        if (lists.length ors) == 0 then
          throw "no orientations worked"
        else if !check0 then
          throw throw "oops"
        else if check1 && check2 then
          try.rev ans
        else
          findAnswer (lists.tail ors);
    in
    findAnswer orientations;

  part2Answer =
    input:
    let
      grid = fleshOutGrid (parse input);
      corners = findCorners grid;
      ans = findCoords grid corners;
    in
    "${toString ans.x},${toString ans.y}";

in
{
  part1 = part1Answer input;
  part2 = part2Answer input;
}
