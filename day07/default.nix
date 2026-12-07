{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day07";

  parse = data:
    let
      lines = strings.lines data;
      parseLine = line:
        let
          isAt = builtins.match "([A-Z]+) is at ([0-9]+),([0-9]+)" line;
          isBetween = builtins.match "([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" line;
          is = builtins.match "([A-Z]+) is ([-+0-9]+),([-+0-9]+) from ([A-Z]+)" line;
        in
        if isAt != null then
          [
            {
              op = "at";
              val = lists.elemAt isAt 0;
              x = ints.parse (lists.elemAt isAt 1);
              y = ints.parse (lists.elemAt isAt 2);
            }
          ]
        else if isBetween != null then
        # between can be written in 3 ways:
        # X is between Y and Z
        # 1. X = (Y + Z) / 2
        # 2. Y = 2X - Z
        # 3. Z = 2X - Y
          let
            fwd = {
              op = "between";
              val = lists.elemAt isBetween 0;
              l = lists.elemAt isBetween 1;
              r = lists.elemAt isBetween 2;
            };
          in
          [
            fwd
            {
              op = "2xy";
              val = fwd.l;
              l = fwd.val;
              r = fwd.r;
            }
            {
              op = "2xy";
              val = fwd.r;
              l = fwd.val;
              r = fwd.l;
            }
          ]
        else
          let
            fwd = {
              op = "is";
              val = lists.elemAt is 0;
              x = ints.parse (lists.elemAt is 1);
              y = ints.parse (lists.elemAt is 2);
              from = lists.elemAt is 3;
            };
          in
          [
            fwd
            {
              op = "is";
              val = fwd.from;
              x = fwd.x * -1;
              y = fwd.y * -1;
              from = fwd.val;
            }
          ];
      parsed = lists.flatmap parseLine lines;

      # we can synthesize some additional bonus rules; if two entries have the same value, we know they're the same, i.e. if we have:
      # A is between B and C
      # X is between B and C
      # then we known A = X, and we can add that rule
      sortEls = lhs: rhs:
        if lhs.op != rhs.op then lhs.op < rhs.op
        else if lhs ? "l" then [ lhs.l lhs.r ] < [ rhs.l rhs.r ]
        else if lhs ? "from" then [ lhs.x lhs.y lhs.from ] < [ rhs.x rhs.y rhs.from ]
        else [ lhs.x lhs.y ] < [ rhs.x rhs.y ];

      opEq = e1: e2:
        if e1.op != e2.op then false
        else if e1 ? "l" then [ e1.l e1.r ] == [ e2.l e2.r ]
        else if e1 ? "from" then [ e1.x e1.y e1.from ] == [ e2.x e2.y e2.from ]
        else false;

      parsed' = builtins.sort sortEls parsed;

      expandParsed = els:
        let
          e1 = lists.head els;
          e2 = lists.head (lists.tail els);
        in
        if (lists.length els) <= 1 then els
        else if opEq e1 e2 then [
          e1
          {
            op = "eq";
            val = "${e1.val}";
            to = "${e2.val}";
          }
          {
            op = "eq";
            val = "${e2.val}";
            to = "${e1.val}";
          }
        ] ++ (expandParsed (lists.tail els))
        else [ e1 ] ++ (expandParsed (lists.tail els));

      parsed'' = expandParsed parsed';

    in
    {
      attr = builtins.foldl' (acc: el: if acc ? "${el.val}" then acc // { "${el.val}" = acc."${el.val}" ++ [ el ]; } else acc // { "${el.val}" = [ el ]; }) { } parsed'';
      list = parsed'';
    };

  mergeState = l: r:
    {
      ops = l.ops;
      memo = l.memo // r.memo;
    };

  solveFor = val: state:
    let
      ops = state.ops."${val}";
      op = lists.head ops;
      state' = {
        memo = state.memo;
        # trim off the op we're on so we never loop on it
        ops = state.ops // { "${val}" = if (lists.length ops) > 0 then lists.tail ops else ops; };
      };

      resolveOp = state: op:
        if op.op == "at" then
          let ans = { x = op.x; y = op.y; };
          in {
            inherit ans;
            state = {
              memo = state.memo // {
                "${op.val}" = ans;
              };
              ops = state.ops;
            };
          }
        else if op.op == "eq" then
          let
            res = solveFor op.to state;
          in
          if res.ans == null then res
          else
            let ans = { x = res.ans.x; y = res.ans.y; };
            in {
              inherit ans;
              state = {
                memo = res.state.memo // {
                  "${op.val}" = ans;
                };
                ops = state.ops;
              };
            }
        else if op.op == "is" then
          let
            res = solveFor op.from state;
          in
          if res.ans == null then res
          else
            let ans = { x = op.x + res.ans.x; y = op.y + res.ans.y; };
            in {
              inherit ans;
              state = {
                memo = res.state.memo // {
                  "${op.val}" = ans;
                };
                ops = state.ops;
              };
            }
        else if op.op == "between" then
          let
            l = solveFor op.l state;
            r = solveFor op.r (if l == null then state else l.state);
          in
          if l.ans == null && r.ans == null then { ans = null; state = r.state; }
          else if l.ans == null then { ans = null; state = r.state; }
          else if r.ans == null then { ans = null; state = l.state; }
          else
            let ans = { x = (l.ans.x + r.ans.x) / 2; y = (l.ans.y + r.ans.y) / 2; }; in
            {
              inherit ans;
              state = mergeState (mergeState l.state r.state) { memo = { "${op.val}" = ans; }; };
            }
        else if op.op == "2xy" then
          let
            l = solveFor op.l state;
            r = solveFor op.r state;
          in
          if l.ans == null && r.ans == null then { ans = null; state = r.state; }
          else if l.ans == null then { ans = null; state = r.state; }
          else if r.ans == null then { ans = null; state = l.state; }
          else
            let ans = { x = 2 * l.ans.x - r.ans.x; y = 2 * l.ans.y - r.ans.y; }; in {
              inherit ans;
              state = mergeState (mergeState l.state r.state) { memo = { "${op.val}" = ans; }; };
            }
        else throw "bad op";
    in
    if state.memo ? "${val}" then { ans = state.memo."${val}"; state = state'; }
    else if (lists.length ops) == 0 then { ans = null; state = state'; }
    else
      let r = resolveOp state' op;
      in if r.ans == null then (solveFor val r.state)
      else r;

  part1Answer =
    let
      parsed = parse input;
    in
    (solveFor "SHOVEL" {
      memo = { };
      ops = parsed.attr;
    }).ans;


  # part 2
  resolveOpOne = vals: op:
    if op.op == "at" then { x = op.x; y = op.y; }
    else if op.op == "is" then
      if vals ? "${op.from}" then { x = op.x + vals."${op.from}".x; y = op.y + vals."${op.from}".y; } else null
    else if op.op == "eq" then
      if vals ? "${op.to}" then vals."${op.to}" else null
    else if op.op == "between" then
      if vals ? "${op.l}" && vals ? "${op.r}" then { x = (vals."${op.l}".x + vals."${op.r}".x) / 2; y = (vals."${op.l}".x + vals."${op.r}".y) / 2; } else null
    else if op.op == "2xy" then
      if vals ? "${op.l}" && vals ? "${op.r}" then { x = 2 * vals."${op.l}".x - vals."${op.r}".x; y = 2 * vals."${op.l}".x - vals."${op.r}".y; } else null
    else throw "bad op";

  resolveAllVals = vals: remainingOps:
    if (lists.length remainingOps) == 0 then vals
    else
      let
        grouped = builtins.groupBy (op: if let a = resolveOpOne vals op; in a != null then "y" else "n") remainingOps;
        newVals = builtins.foldl' (acc: el: acc // { "${el.val}" = resolveOpOne vals el; }) vals grouped.y;
        newRemaining = grouped.n;
      in
      if (lists.length newRemaining) == (lists.length remainingOps) then { y = vals; n = remainingOps; }
      else resolveAllVals newVals newRemaining;

  part2Answer =
    let
      parsed = parse input;
      ressed = resolveAllVals { } parsed.list;
    in
    ressed;
in
{
  part1 = part1Answer;
  part2 = part2Answer;
}
