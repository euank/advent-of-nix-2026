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
          {
            op = "at";
            val = lists.elemAt isAt 0;
            x = ints.parse (lists.elemAt isAt 1);
            y = ints.parse (lists.elemAt isAt 2);
          }
        else if isBetween != null then
          {
            op = "between";
            val = lists.elemAt isBetween 0;
            l = lists.elemAt isBetween 1;
            r = lists.elemAt isBetween 2;
          }
        else
          {
            op = "is";
            val = lists.elemAt is 0;
            x = ints.parse (lists.elemAt is 1);
            y = ints.parse (lists.elemAt is 2);
            from = lists.elemAt is 3;
          };
      parsed = map parseLine lines;
    in
    {
      attr = builtins.foldl' (acc: el: if acc ? "${el.val}" then acc // { "${el.val}" = acc."${el.val}" ++ [ el ]; } else acc // { "${el.val}" = [ el ]; }) { } parsed;
      list = parsed;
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
  # After trying several tricks, I think it's down to guassian eliminatoin
  # off we go
  # we can solve X and Y independently, so for now just solve 'x' and then I'll swap in 'y' for 'x'

  opVars = op:
    [ op.val ] ++ (if op.op == "between" then [ op.l op.r ]
    else if op.op == "is" then [ op.from ] else [ ]);

  solveMatrixX =
    let
      parsed = parse input;
      allVars = lists.uniqStrings (lists.flatmap opVars parsed.list);

      varIdxs = builtins.foldl' (acc: el: acc // el) { } (lists.imap (i: el: { "${el}" = i; }) allVars);
      numVars = lists.length (builtins.attrNames varIdxs);

      opToRow = op:
        let
          varIdx = varIdxs."${op.val}";
        in
        if op.op == "at" then (builtins.genList (i: if i == varIdx then 1 else 0) numVars) ++ [ op.x ]
        else if op.op == "between" then
          let
            li = varIdxs."${op.l}";
            ri = varIdxs."${op.r}";
          in
          # val = (x + y) / 2
            # aka
            # 2val - x - y = 0
          (builtins.genList (i: if i == varIdx then 2 else if i == li || i == ri then -1 else 0) numVars) ++ [ 0 ]
        else if op.op == "is" then
        # val = from + x
        # val - from = x
          let
            fi = varIdxs."${op.from}";
          in
          (builtins.genList (i: if i == varIdx then 1 else if i == fi then -1 else 0) numVars) ++ [ op.x ]
        else throw "unknown op";

      matrixRows = map opToRow parsed.list;

      # and now move it into row eschelon form
      refMatrix = curPiv: matrix:
        let
          matrix' =
            if (arr2.get matrix curPiv curPiv) == 0 then
              let
                tgt = builtins.foldl' (acc: c: if acc != null then acc else if (arr2.get matrix curPiv c) != 0 then c else null) null (builtins.genList (i: i + curPiv) ((arr2.height matrix) - curPiv));
              in
              if tgt != null then arr2.swapRow matrix curPiv tgt
              else matrix
            else matrix;
          # swapped, now zero out
          matrix'' = builtins.foldl' (m: c: let v = arr2.get m curPiv c; in if v == 0 then m else arr2.updateRow m c (x: el: el - (c * (arr2.get m x curPiv)))) matrix' (builtins.genList (i: i + curPiv) ((arr2.height matrix) - curPiv));
        in
        if curPiv == (arr2.width matrix) then matrix
        else refMatrix (curPiv + 1) matrix'';

      ref = refMatrix 0 matrixRows;
    in
    ref;

in
{
  part1 = part1Answer;
  part2 = solveMatrixX;
}
