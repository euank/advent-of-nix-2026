{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day09";

  parse = data:
    let
      arr = map strings.chars (strings.lines data);
    in
    arr;

  connects = {
    "|" = { u = true; d = true; l = false; r = false; };
    "-" = { l = true; r = true; u = false; d = false; };
    "F" = { r = true; d = true; l = false; u = false; };
    "7" = { l = true; d = true; r = false; u = false; };
    "L" = { u = true; r = true; d = false; l = false; };
    "J" = { u = true; l = true; d = false; r = false; };
    "#" = { u = false; d = false; l = false; r = false; };
    "." = { u = true; d = true; l = true; r = true; };
  };

  fillTrace = x: y: arr:
    let
      el = arr2.get arr x y;
      l = arr2.getDef arr (x - 1) y "#";
      r = arr2.getDef arr (x + 1) y "#";
      u = arr2.getDef arr x (y - 1) "#";
      d = arr2.getDef arr x (y + 1) "#";
      c = {
        l = connects."${l}";
        r = connects."${r}";
        u = connects."${u}";
        d = connects."${d}";
      };
      dots = {
        l = l == ".";
        r = r == ".";
        u = u == ".";
        d = d == ".";
      };
    in
    if el != "." then arr
    # reject impossible configurations
    # 1 -- 3 incoming connections
    else if (!dots.l && !dots.r && !dots.u && c.l.r && c.r.l && c.u.d) then null
    else if (!dots.l && !dots.r && !dots.d && c.l.r && c.r.l && c.d.u) then null
    else if (!dots.u && !dots.d && !dots.l && c.u.d && c.d.u && c.l.r) then null
    else if (!dots.u && !dots.d && !dots.r && c.u.d && c.d.u && c.r.l) then null
    else
    # First, check if it must be one due to existing connections
      if !dots.l && !dots.r && c.l.r && c.r.l then arr2.set arr x y "-"
      # can it be vertical?
      else if !dots.u && !dots.d && c.u.d && c.d.u then arr2.set arr x y "|"
      # can it be F? etc etc
      else if !dots.d && !dots.r && c.d.u && c.r.l then arr2.set arr x y "F"
      else if !dots.d && !dots.l && c.d.u && c.l.r then arr2.set arr x y "7"
      else if !dots.u && !dots.r && c.u.d && c.r.l then arr2.set arr x y "L"
      else if !dots.u && !dots.l && c.u.d && c.l.r then arr2.set arr x y "J"
      # second, check based on obstructoins
      else if c.l.r && c.r.l && !c.d.u && !c.u.d then arr2.set arr x y "-"
      else if c.u.d && c.d.u && !c.l.r && !c.r.l then arr2.set arr x y "|"
      else if c.r.l && c.d.u && !c.u.d && !c.l.r then arr2.set arr x y "F"
      else if c.l.r && c.d.u && !c.u.d && !c.r.l then arr2.set arr x y "7"
      else if c.u.d && c.r.l && !c.d.u && !c.l.r then arr2.set arr x y "L"
      else if c.u.d && c.l.r && !c.d.u && !c.r.l then arr2.set arr x y "J"
      else arr;

  fillTraceOnce = arr: builtins.foldl' (a: xy: fillTrace xy.x xy.y a) arr (lists.flatten (builtins.genList (x: builtins.genList (y: { inherit x y; }) (arr2.height arr)) (arr2.width arr)));

  score = {
    "|" = 2;
    "-" = 3;
    "F" = 5;
    "7" = 7;
    "L" = 11;
    "J" = 13;
    "#" = 0;
    "." = 0;
  };

  scoreBoard = arr:
    let
      scores = arr2.imap (x: y: el: (1 + y + x * 1000) * score."${el}") arr;
    in
    builtins.foldl' builtins.add 0 (lists.flatten scores);

  part1Fill = arr:
    let
      helper = a:
        let
          a' = fillTraceOnce a;
        in
        if (arr2.eq (x: y: x == y) a a') then a' else (helper a');
    in
    helper arr;

  part1 =
    let
      a = parse input;
    in
    scoreBoard (part1Fill a);


  # part2
  # this is really close to a https://en.wikipedia.org/wiki/Masyu puzzle
  # or maybe some other Nikoli puzzle.
  # The tricks that we can use from that are:
  # 1. Each row/column has to have an even number of turns
  # 2. Total turns has to sum to 360, i.e. 4 more concave than convex turns
  # 3. I guess all the obvious no closed loop stuff
  #
  # But to start with, I guess let's try a naive-ish augmentations.
  # I guess first, see if hypothetically adding an item when there's two
  # choices would force a closed loop by itself, and if it would reject that
  # one.

  pts = {
    add = lhs: rhs: { x = lhs.x + rhs.x; y = lhs.y + rhs.y; };
    rotateRight = xy: { x = xy.y; y = -1 * xy.x; };
    rotateLeft = xy: { x = -1 * xy.y; y = xy.x; };
  };

  hasClosedLoop = x: y: arr:
    let
      markPath = seen: cur:
        let
          el = arr2.get arr cur.x cur.y;
          l = { x = -1; y = 0; };
          r = { x = 1; y = 0; };
          u = { x = 0; y = -1; };
          d = { x = 0; y = 1; };
          seen' = seen // { "${toString cur.x}.${toString cur.y}" = true; };

          lp = { x = cur.x + l.x; y = cur.y + l.y; };
          rp = { x = cur.x + r.x; y = cur.y + r.y; };
          up = { x = cur.x + u.x; y = cur.y + u.y; };
          dp = { x = cur.x + d.x; y = cur.y + d.y; };
          le = arr2.get arr lp.x lp.y;
          re = arr2.get arr rp.x rp.y;
          ue = arr2.get arr up.x up.y;
          de = arr2.get arr dp.x dp.y;
          c = {
            l = connects."${le}";
            r = connects."${re}";
            u = connects."${ue}";
            d = connects."${de}";
          };
        in
        # if we're at a '.' and two points adjacent to us are on the path and
          # connect to us, that actually means we've got a closed loop since the
          # only thing that can go in this square is our two adjacent points,
          # making a loop this is a cheaper check for a loop than filling in the
          # whole board If we pass this check, we're also done because this
          # closes the loop, so all other items on the loop are already in the
          # set, we can just return the points
        if el == "." && (
          (if seen ? "${toString lp.x}.${toString lp.y}" && c.l.r then 1 else 0) +
            (if seen ? "${toString rp.x}.${toString rp.y}" && c.r.l then 1 else 0) +
            (if seen ? "${toString up.x}.${toString up.y}" && c.u.d then 1 else 0) +
            (if seen ? "${toString dp.x}.${toString dp.y}" && c.d.u then 1 else 0)
        ) == 2 then seen'
        else if el == "." then null
        else if el == "#" then throw "???"
        # already explored
        else if seen ? "${toString cur.x}.${toString cur.y}" then seen
        # explore neighbors
        else
          let
            neighs =
              if el == "-" then [ (pts.add cur l) (pts.add cur r) ]
              else if el == "|" then [ (pts.add cur u) (pts.add cur d) ]
              else if el == "F" then [ (pts.add cur r) (pts.add cur d) ]
              else if el == "7" then [ (pts.add cur l) (pts.add cur d) ]
              else if el == "L" then [ (pts.add cur u) (pts.add cur r) ]
              else if el == "J" then [ (pts.add cur u) (pts.add cur l) ]
              else throw "???";

          in
          builtins.foldl' (acc: neigh: if acc == null then null else markPath acc neigh) seen' neighs;

      path = markPath { } { inherit x y; };

      pathLen = lists.length (builtins.attrNames path);
      maxLen = builtins.foldl' (count: el: if el == "#" then count + 0 else count + 1) 0 (lists.flatten arr);
    in
    if path == null then null else pathLen < maxLen;

  l = { x = -1; y = 0; };
  r = { x = 1; y = 0; };
  u = { x = 0; y = -1; };
  d = { x = 0; y = 1; };

  dirs = [ l r u d ];

  # one impossible configuration is:
  # F--7
  # |..|
  # L--J
  # This is impossible because there are 0 entrances/exits to the "lake" of '.'
  # chars, so the path can never enter.
  # Another impossible one is:
  #
  # F7L7
  # |..|
  # L--J
  # This is impossible because the 7 allows a line to enter, but it can never leave, i.e. the parity is odd.
  # We can flood fill all lakes and find the "parity" of enter/exits, and if
  # any are 0 or odd, we can reject it as impossible.
  hasImpossibleLake = board:
    let
      floodLake = x: y:
        let
          helper = x: y: set:
            let
              set' = set // { "${toString x}.${toString y}" = { inherit x y; }; };
            in
            if set ? "${toString x}.${toString y}" then set
            else
              builtins.foldl' (set: dir: let d = arr2.getDef board (x + dir.x) (y + dir.y) "#"; in if d == "." then helper (x + dir.x) (y + dir.y) set else set) set' dirs;
        in
        helper x y { };

      countIngresses = set:
        let
          countPoint = x: y:
            let
              l = arr2.getDef board (x - 1) y "#";
              r = arr2.getDef board (x + 1) y "#";
              u = arr2.getDef board x (y - 1) "#";
              d = arr2.getDef board x (y + 1) "#";
              c = {
                l = connects."${l}";
                r = connects."${r}";
                u = connects."${u}";
                d = connects."${d}";
              };
            in
            (if l != "." && c.l.r then 1 else 0) + (if u != "." && c.u.d then 1 else 0) + (if r != "." && c.r.l then 1 else 0) + (if d != "." && c.d.u then 1 else 0);
        in
        builtins.foldl' (acc: el: acc + (countPoint el.x el.y)) 0 (builtins.attrValues set);

      doLake = x: y:
        let
          flooded = floodLake x y;
        in
        {
          ins = countIngresses flooded;
          seen = flooded;
        };

      helper = x: y: seen:
        let
          el = arr2.get board x y;
          isAtRightEdge = x == ((arr2.width board) - 1);
        in
        # explored everything
        if x == 0 && y == (arr2.height board) then false
        # not a lake, or already filled lake
        else if el != "." || seen ? "${toString x}.${toString y}" then helper (if isAtRightEdge then 0 else (x + 1)) (if isAtRightEdge then y + 1 else y) seen
        else
          # we're in a lake, flood it
        let
          res = doLake x y;
        in
        if res.ins == 0 || (ints.mod res.ins 2) == 1 then true
        else helper x y (seen // res.seen);
    in
    helper 0 0 { };

  isBoardImpossible = x: y: board:
    if board == null then true
    else if let hcl = hasClosedLoop x y board; in hcl != null && hcl then true
    # else if hasImpossibleLake board then true
    else false;

  parities = {
    "." = 0;
    "#" = 0;
    "|" = 0;
    "-" = 0;
    "L" = 1;
    "F" = 1;
    "7" = 1;
    "J" = 1;
  };

  fillTrace2 = maxDepth: depth: x: y: arr:
    let
      el = arr2.get arr x y;
      l = arr2.getDef arr (x - 1) y "#";
      r = arr2.getDef arr (x + 1) y "#";
      u = arr2.getDef arr x (y - 1) "#";
      d = arr2.getDef arr x (y + 1) "#";
      c = {
        l = connects."${l}";
        r = connects."${r}";
        u = connects."${u}";
        d = connects."${d}";
      };
      dots = {
        l = l == ".";
        r = r == ".";
        u = u == ".";
        d = d == ".";
      };

      col = arr2.getColumn arr x;
      row = builtins.elemAt arr y;

      options = (if (c.r.l && c.l.r) then [ "-" ] else [ ]) ++
        (if (c.u.d && c.d.u) then [ "|" ] else [ ]) ++
        (if (c.r.l && c.d.u) then [ "F" ] else [ ]) ++
        (if (c.l.r && c.d.u) then [ "7" ] else [ ]) ++
        (if (c.u.d && c.r.l) then [ "L" ] else [ ]) ++
        (if (c.u.d && c.l.r) then [ "J" ] else [ ]);

      # parity = rowOrCol:
      #   let
      #     dc = lists.count (el: el == ".") rowOrCol;
      #   in
      #   if dc != 1 then null
      #   else ints.mod (builtins.foldl' (p: el: p + parities."${el}") 0 rowOrCol) 2;

      # rowParity = parity row;
      # colParity = parity col;

      # options' = builtins.foldl' (opts: par: if par != null then (lists.filter (opt: parities."${opt}" == par) opts) else opts) options [ rowParity colParity ];
    in
    if el != "." then arr
    # reject impossible configurations
    # 1 -- 3 incoming connections
    else if (!dots.l && !dots.r && !dots.u && c.l.r && c.r.l && c.u.d) then null
    else if (!dots.l && !dots.r && !dots.d && c.l.r && c.r.l && c.d.u) then null
    else if (!dots.u && !dots.d && !dots.l && c.u.d && c.d.u && c.l.r) then null
    else if (!dots.u && !dots.d && !dots.r && c.u.d && c.d.u && c.r.l) then null
    else
    # First, check if it must be one due to existing connections
      if !dots.l && !dots.r && c.l.r && c.r.l then arr2.set arr x y "-"
      # can it be vertical?
      else if !dots.u && !dots.d && c.u.d && c.d.u then arr2.set arr x y "|"
      # can it be F? etc etc
      else if !dots.d && !dots.r && c.d.u && c.r.l then arr2.set arr x y "F"
      else if !dots.d && !dots.l && c.d.u && c.l.r then arr2.set arr x y "7"
      else if !dots.u && !dots.r && c.u.d && c.r.l then arr2.set arr x y "L"
      else if !dots.u && !dots.l && c.u.d && c.l.r then arr2.set arr x y "J"
      # second, check based on obstructoins
      else if c.l.r && c.r.l && !c.d.u && !c.u.d then arr2.set arr x y "-"
      else if c.u.d && c.d.u && !c.l.r && !c.r.l then arr2.set arr x y "|"
      else if c.r.l && c.d.u && !c.u.d && !c.l.r then arr2.set arr x y "F"
      else if c.l.r && c.d.u && !c.u.d && !c.r.l then arr2.set arr x y "7"
      else if c.u.d && c.r.l && !c.d.u && !c.l.r then arr2.set arr x y "L"
      else if c.u.d && c.l.r && !c.d.u && !c.r.l then arr2.set arr x y "J"
      # third, check based on parity of columns/rows
      # else if (lists.length options') == 1 then arr2.set arr x y (lists.head options')
      # else if (lists.length options') == 0 then null # impossible configuration
      # otherwise, let's just try any of the possible options and see if it causes loops?
      else
        let
          # we only check up to 2 options right now, so only bother with the first n
          toCheckMax = 2;
          workingOptions = builtins.foldl'
            (acc: opt:
              let
                setBoard = arr2.set arr x y opt;
                # we can more cheaply eliminate this if it would immediately create a cycle _now_ without even prefilling
                hcl1 = isBoardImpossible x y setBoard;
                hcl2 = isBoardImpossible x y (part2Fill maxDepth (depth + 1) setBoard);
              in
              if (lists.length acc) >= toCheckMax then acc
              else if ((hcl1 == null || !hcl1) && (hcl2 == null || !hcl2)) then acc ++ [ opt ]
              else acc
            ) [ ]
            options;
        in
        if depth == maxDepth then arr
        # trialing this optimization: don't brute-force too hard, just when there's only 2 options left
        else if (lists.length workingOptions) == 1 then arr2.set arr x y (lists.head workingOptions)
        # impossible, nothing can fit here, reject this board
        else if (lists.length workingOptions) == 0 then null
        else arr;

  fillTraceOnce2 = maxDepth: depth: arr: builtins.foldl' (a: xy: if a == null then null else fillTrace2 maxDepth depth xy.x xy.y a) arr (lists.flatten (builtins.genList (x: builtins.genList (y: { inherit x y; }) (arr2.height arr)) (arr2.width arr)));

  isBoardComplete = board: lists.all (el: el != ".") (lists.flatten board);

  # allow running with limited max depth so we can recurse a little to look for possible boards
  part2Fill = maxDepth: depth: a:
    let
      helper = a:
        let
          a' = fillTraceOnce2 maxDepth depth a;
        in
        if a' == null then null
        else if (arr2.eq (x: y: x == y) a a') then a'
        else (helper a');
      board = helper a;
    in
    board;

  part2 =
    let
      a = parse input;
      a' = part1Fill a;
      board = part2Fill 1 0 a';
      board' = if !(isBoardComplete board) then part2Fill 2 0 board else board;
    in
    if !(isBoardComplete board') then board' # debugging print
    else scoreBoard board';

in
{
  inherit hasImpossibleLake;
  inherit part1 part2;
}
