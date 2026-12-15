{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day11";

  ranges = rec {
    norm =
      range:
      if range.from > range.to then
        {
          from = range.to;
          to = range.from;
        }
      else
        range;
    contains = range: el: el >= range.from && el <= range.to;
    split =
      range: x:
      if (contains range x) then
        [
          {
            from = range.from;
            to = x;
          }
          {
            from = x + 1;
            to = range.rhs;
          }
        ]
      else
        [ range ];
    merge =
      ranges:
      let
        sorted = builtins.sort (
          lhs: rhs: if lhs.from == rhs.from then lhs.to < rhs.to else lhs.from < rhs.from
        ) ranges;
        mergePair =
          lhs: rhs:
          # no overlap
          if lhs.to < (rhs.from - 1) then
            null
          # some overlap or the ends touch, we can merge them
          else
            {
              from = ints.min lhs.from rhs.from;
              to = ints.max lhs.to rhs.to;
            };
      in
      if ranges == [ ] then
        [ ]
      else
        let
          # this code is weird to get some better nix performance
          ll =
            builtins.foldl'
              (
                acc: el:
                let
                  m = mergePair acc.val el;
                in
                if m == null then
                  {
                    val = el;
                    prev = acc;
                  }
                else
                  {
                    val = m;
                    prev = acc.prev;
                  }
              )
              {
                prev = null;
                val = (lists.head sorted);
              }
              (lists.tail sorted);
          materialize = el: if el.prev == null then [ el.val ] else (materialize el.prev) ++ [ el.val ];
        in
        materialize ll;

    intersect =
      lhs: rhs:
      if lhs.to < rhs.from then
        null
      else
        let
          int = {
            from = ints.max lhs.from rhs.from;
            to = ints.min lhs.to rhs.to;
          };
        in
        if int.from > int.to then null else int;
  };

  parse =
    let
      lines = strings.lines input;
      parseLine =
        line:
        let
          ms = builtins.match "acc = ([^ ]+) ([-+]) ([^ ]+)( if acc ([<>]) ([^ ]+))?" line;
          el = lists.elemAt ms;
          isCond = (el 3) != null;
          isLT = (el 4) == "<";
          condVal = ints.parse (el 5);

          cond = if !isCond then (_: true) else (acc: if isLT then acc < condVal else acc > condVal);
          mop = if (el 1) == "-" then builtins.sub else builtins.add;
          rmop = if (el 1) == "-" then builtins.add else builtins.sub;
          accm = if (el 1) == "-" then (-1) else 1;
          n = if (el 0) == "acc" then ints.parse (el 2) else ints.parse (el 0);
          op = if (el 0) == "acc" then (acc: mop acc n) else (acc: mop n acc);

          rop = if (el 0) == "acc" then (acc: rmop acc n) else (acc: accm * (acc - n));

        in
        {
          do = acc: if cond acc then op acc else acc;
          undo =
            range:
            let
              mr = ranges.norm {
                from = rop range.from;
                to = rop range.to;
              };
            in
            if isCond then

              let
                condRange =
                  if isLT then
                    {
                      from = ints.min mr.from range.from;
                      to = condVal - 1;
                    }
                  else
                    {
                      from = condVal + 1;
                      to = ints.max mr.to range.to;
                    };
                invCondRange =
                  if !isLT then
                    {
                      from = ints.min mr.from range.from;
                      to = condVal;
                    }
                  else
                    {
                      from = condVal;
                      to = ints.max mr.to range.to;
                    };
                isMatch = ranges.intersect condRange mr;
                notMatch = ranges.intersect invCondRange range;
              in
              (if isMatch != null then [ isMatch ] else [ ]) ++ (if notMatch != null then [ notMatch ] else [ ])
            # not cond
            else
              [ mr ];
        };
    in
    map parseLine lines;

  doPart1 =
    inst:
    let
      ops = parse;
    in
    builtins.foldl' (acc: op: op.do acc) inst ops;

  part1 = doPart1 2026;

  # part 2
  # cool twist.
  # Seems like we can just run it in reverse and branch at each conditional to
  # see if it's possible, right?
  # Since conditions split us into ranges of values, seems like we have to
  # split into ranges of borders as we go.

  part2 =
    let
      ops = lists.reverse parse;
      initRange = [
        {
          from = 2026;
          to = 2026;
        }
      ];

      helper =
        rs: ops:
        if ops == [ ] then
          rs
        else
          let
            op = lists.head ops;
            rs' = lists.concatMap (r: op.undo r) rs;
          in
          helper (ranges.merge rs') (lists.tail ops);

      candidateRanges = helper initRange ops;
    in
    builtins.foldl' (acc: r: acc + 1 + (r.to - r.from)) 0 candidateRanges;

in
{
  inherit part1 part2;
}
