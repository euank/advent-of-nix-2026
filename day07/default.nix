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
          [
            {
              op = "between";
              val = lists.elemAt isBetween 0;
              l = lists.elemAt isBetween 1;
              r = lists.elemAt isBetween 2;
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
    in
    builtins.foldl' (acc: el: if acc ? "${el.val}" then acc // { "${el.val}" = acc."${el.val}" ++ [ el ]; } else acc // { "${el.val}" = [ el ]; }) { } parsed;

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
        ops = state.ops // { "${val}" = lists.tail ops; };
      };

      resolveOp = state: op:
        if op.op == "at" then {
          ans = { x = op.x; y = op.y; };
          state = {
            memo = state.memo // {
              "${op.val}" = ans;
            };
            ops = state.ops;
          };
        }
        else if op.op == "is" then
          let
            res = solveFor op.from state;
          in
          if res == null then null
          else {
            ans = { x = op.x + res.ans.x; y = op.y + res.ans.y; };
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
            r = solveFor op.r state;
          in
          if l == null || r == null then null
          else {
            state = (mergeState l.state r.state) // { "${op.val}" = ans; };
            ans = { x = (l.ans.x + r.ans.x) / 2; y = (l.ans.y + r.ans.y) / 2; };
          }
        else throw "bad op";
    in
    if state.memo ? "${val}" then { ans = state.memo."${val}"; state = state'; }
    else if (lists.length ops) == 0 then null
    else
      let r = resolveOp state' op;
      in if r == null then (solveFor val state')
      else r;

  part1Answer =
    let
      parsed = parse input;
    in
    (solveFor "SHOVEL" {
      memo = { };
      ops = parsed;
    }).ans;


  # part 2

  part2Answer =
    let
      parsed = parse input;
    in
    (solveFor "X" {
      memo = { };
      ops = parsed;
    }).ans;
in
{
  part1 = part1Answer;
  part2 = let a = part2Answer; in "${toString a.x},${toString a.y}";
}
