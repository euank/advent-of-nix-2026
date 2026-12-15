{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day12";

  parse =
    let
      rooms = strings.split "\n\n\n" input;
      parseRoom =
        room:
        let
          parts = strings.split "\n\n" room;
          name = lists.elemAt (builtins.match "Room \"([^\"]+)\":" (lists.elemAt parts 0)) 0;
          recr = map (strings.chars) (strings.lines (lists.elemAt parts 1));
          mund = map (strings.chars) (strings.lines (lists.elemAt parts 2));
        in
        {
          inherit name recr mund;
        };
    in
    builtins.foldl' (
      rooms: room:
      let
        pr = parseRoom room;
      in
      rooms // { "${pr.name}" = pr; }
    ) { } rooms;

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
  # So, this one actually looks like it'll be easy. I checked the input, and
  # all mundane rooms are the same size with connections only on the
  # left/top/right/bottom, so they tile really well. Nothing weird.
  # That means we should be able to solve subproblems and memoize, for
  # example if we have a room, X, we can compute once "going from the left of
  # X to the top of X takes N, and going from the left of X to the right of X
  # takes Y" and memoize that.
  # We can then further memoize that at a different recursive level, say
  # level 2, going from the left of X to the right of X takes Y', etc etc
  # Normally, this sorta lookup table would _explode_, but the short list of
  # rooms means the same patterns should keep showing up, so we can get away
  # with relatively few total memoizations probably?
  # so, concretely, what does this look like?
  # We have 8 recursive expansions, so we can do a memoization table for each
  # of the 8 layers.
  # we can represent this as a graph problem probably? Like, it looks like this for the recursive room in the sample:
  #
  # 92tt9
  # 2929t
  # (etc)
  #
  # means we can have a graph with weights where we have:
  # 9-2-t-t-9
  # | | | | |
  # 2-9-2-9-t
  # and we can have a weight on each edge of the cost that doing that
  # traversal takes, which we can recursively figure out and memoize.
  # We then can try each of the left inputs (there's only ~20 of them on my
  # input) as a start and pick the cheapest.
  # idk, seems easy? I don't even think we need A*, I think we can literally
  # just bruteforce the answer if we properly memoize.
  toCoords =
    wh: dir:
    if dir == "u" then
      {
        x = wh / 2;
        y = 0;
      }
    else if dir == "l" then
      {
        x = 0;
        y = wh / 2;
      }
    else if dir == "d" then
      {
        x = wh / 2;
        y = wh - 1;
      }
    else if dir == "r" then
      {
        x = wh - 1;
        y = wh / 2;
      }
    else
      throw "??";
  solveMund =
    mund: from: to:
    let
      wh = arr2.width mund;
      start = toCoords wh from;
      goal = toCoords wh to;
      res = builtins.genericClosure {
        startSet = [
          {
            key = [
              start.x
              start.y
            ];
            x = start.x;
            y = start.y;
            cost = 0;
          }
        ];
        operator =
          item:
          builtins.foldl' (
            acc: dir:
            let
              newItem = rec {
                x = item.x + dir.x;
                y = item.y + dir.y;
                key = [
                  x
                  y
                ];
                cost = item.cost + 1;
              };
              itemEl = arr2.get mund newItem.x newItem.y;
            in
            if newItem.x < 0 || newItem.y < 0 || newItem.x >= wh || newItem.y >= wh then
              acc
            else if itemEl == "#" then
              acc
            else
              acc ++ [ newItem ]
          ) [ ] [ l r u d ];
      };
      goalRes = builtins.filter (item: item.x == goal.x && item.y == goal.y) res;
    in
    if (lists.length goalRes) == 0 then null else (lists.head goalRes).cost;

  part1 =
    let
      rooms = parse;
      wh = arr2.width rooms.T.mund;
      solveRoom =
        memo: roomName: depth: from: to:
        let
          room = rooms."${roomName}";
        in
        # else let s = solveRoom room from to; in { memo = attrs.recursiveUpdate memo { "${depth}" = { "${room}.${from}.${to}" = s; }; }; ans = s; }
        if memo."${toString depth}" ? "${room.name}.${from}.${to}" then
          {
            inherit memo;
            ans = memo."${toString depth}"."${room.name}.${from}.${to}";
          }
        # otherwise, we have to do it ourself. We could generic closure, but
        # that breaks memoization I think, so let's not do that and instead
        # write our own code... For simplicity, just use the middle element and bfs?
        # I think the middle is always _fine_ somehow?
        else
          let
            ans =
              if depth == 9 then
                {
                  inherit memo;
                  ans = solveMund room.mund from to;
                }
              else
                # first, solve all the rooms within this so that we can look them up in memo in our genericClosure bfs
                let
                  allDirPairs = lists.filter (el: el.from != el.to) (
                    map (prod: {
                      from = lists.elemAt prod 0;
                      to = lists.elemAt prod 1;
                    }) (lists.product [ "l" "r" "u" "d" ] [ "l" "r" "u" "d" ])
                  );
                  memo' = builtins.foldl' (
                    memo: roomName:
                    builtins.foldl' (
                      memo: dirPair: (solveRoom memo roomName (depth + 1) dirPair.from dirPair.to).memo
                    ) memo allDirPairs
                  ) memo (lists.flatten room.recr);
                  # now do a full bruteforce from "from" to "to" within this room
                  start = toCoords wh from;
                  goal = toCoords wh to;
                  res = builtins.genericClosure {
                    startSet = [
                      {
                        key = [
                          start.x
                          start.y
                          from
                        ];
                        x = start.x;
                        y = start.y;
                        inherit from;
                        cost = 0;
                      }
                    ];
                    operator =
                      item:
                      builtins.foldl' (
                        acc: dir:
                        let
                          to =
                            if dir == u then
                              "u"
                            else if dir == d then
                              "d"
                            else if dir == l then
                              "l"
                            else
                              "r";
                          newDir =
                            if dir == u then
                              "d"
                            else if dir == d then
                              "u"
                            else if dir == l then
                              "r"
                            else
                              "l";
                          itemEl = arr2.get room.recr item.x item.y;
                          newCost = (solveRoom memo' itemEl (depth + 1) item.from to).ans;
                          newItem = rec {
                            x = item.x + dir.x;
                            y = item.y + dir.y;
                            from = newDir;
                            key = [
                              x
                              y
                              newDir
                            ];
                            cost = item.cost + newCost + 1;
                          };
                        in
                        if item.from == to then
                          acc # if we're coming from i.e. the upper part of a room, we don't want to go back where we came from, that's always wrong
                        else if newItem.x < 0 || newItem.y < 0 || newItem.x >= wh || newItem.y >= wh then
                          acc
                        else if newCost == null then
                          acc # unreachable
                        else
                          acc ++ [ newItem ]
                      ) [ ] [ l r u d ];
                  };
                  goalRes = builtins.foldl' (
                    acc: item:
                    if item.x == goal.x && item.y == goal.y then
                      let
                        toGoal = (solveRoom memo' (arr2.get room.recr goal.x goal.y) (depth + 1) item.from to).ans;
                      in
                      if toGoal == null then
                        acc
                      else if acc == null then
                        item.cost + toGoal
                      else if (item.cost + toGoal) < acc then
                        (item.cost + toGoal)
                      else
                        acc
                    else
                      acc
                  ) null res;
                in
                if goalRes == null then
                  {
                    ans = null;
                    memo = attrs.recursiveUpdate memo' {
                      "${toString depth}" = {
                        "${room.name}.${from}.${to}" = null;
                      };
                    };
                  }
                else
                  rec {
                    ans = goalRes;
                    memo = attrs.recursiveUpdate memo' {
                      "${toString depth}" = {
                        "${room.name}.${from}.${to}" = ans;
                      };
                    };
                  };
          in
          ans;
    in
    (solveRoom {
      "0" = { };
      "1" = { };
      "2" = { };
      "3" = { };
      "4" = { };
      "5" = { };
      "6" = { };
      "7" = { };
      "8" = { };
      "9" = { };
    } "T" 0 "l" "r").ans;

in
{
  inherit part1;
}
