{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day07";

  parse =
    data:
    let
      lines = strings.lines data;
      parseLine =
        line:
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
      attr = builtins.foldl' (
        acc: el:
        if acc ? "${el.val}" then
          acc // { "${el.val}" = acc."${el.val}" ++ [ el ]; }
        else
          acc // { "${el.val}" = [ el ]; }
      ) { } parsed;
      list = parsed;
    };

  mergeState = l: r: {
    ops = l.ops;
    memo = l.memo // r.memo;
  };

  solveFor =
    val: state:
    let
      ops = state.ops."${val}";
      op = lists.head ops;
      state' = {
        memo = state.memo;
        # trim off the op we're on so we never loop on it
        ops = state.ops // {
          "${val}" = if (lists.length ops) > 0 then lists.tail ops else ops;
        };
      };

      resolveOp =
        state: op:
        if op.op == "at" then
          let
            ans = {
              x = op.x;
              y = op.y;
            };
          in
          {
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
          if res.ans == null then
            res
          else
            let
              ans = {
                x = res.ans.x;
                y = res.ans.y;
              };
            in
            {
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
          if res.ans == null then
            res
          else
            let
              ans = {
                x = op.x + res.ans.x;
                y = op.y + res.ans.y;
              };
            in
            {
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
          if l.ans == null && r.ans == null then
            {
              ans = null;
              state = r.state;
            }
          else if l.ans == null then
            {
              ans = null;
              state = r.state;
            }
          else if r.ans == null then
            {
              ans = null;
              state = l.state;
            }
          else
            let
              ans = {
                x = (l.ans.x + r.ans.x) / 2;
                y = (l.ans.y + r.ans.y) / 2;
              };
            in
            {
              inherit ans;
              state = mergeState (mergeState l.state r.state) {
                memo = {
                  "${op.val}" = ans;
                };
              };
            }
        else if op.op == "2xy" then
          let
            l = solveFor op.l state;
            r = solveFor op.r state;
          in
          if l.ans == null && r.ans == null then
            {
              ans = null;
              state = r.state;
            }
          else if l.ans == null then
            {
              ans = null;
              state = r.state;
            }
          else if r.ans == null then
            {
              ans = null;
              state = l.state;
            }
          else
            let
              ans = {
                x = 2 * l.ans.x - r.ans.x;
                y = 2 * l.ans.y - r.ans.y;
              };
            in
            {
              inherit ans;
              state = mergeState (mergeState l.state r.state) {
                memo = {
                  "${op.val}" = ans;
                };
              };
            }
        else
          throw "bad op";
    in
    if state.memo ? "${val}" then
      {
        ans = state.memo."${val}";
        state = state';
      }
    else if (lists.length ops) == 0 then
      {
        ans = null;
        state = state';
      }
    else
      let
        r = resolveOp state' op;
      in
      if r.ans == null then (solveFor val r.state) else r;

  part1Answer =
    let
      parsed = parse input;
      ans =
        (solveFor "SHOVEL" {
          memo = { };
          ops = parsed.attr;
        }).ans;
    in
    "${toString ans.x},${toString ans.y}";

  # part 2
  # After trying several tricks, I think it's down to guassian eliminatoin
  # off we go
  # we can solve X and Y independently, so for now just solve 'x' and then I'll swap in 'y' for 'x'
  opVars =
    op:
    [ op.val ]
    ++ (
      if op.op == "between" then
        [
          op.l
          op.r
        ]
      else if op.op == "is" then
        [ op.from ]
      else
        [ ]
    );

  solveMatrixX =
    parsed:
    let
      allVars = lists.uniqStrings (lists.flatmap opVars parsed);

      varIdxs = builtins.foldl' (acc: el: acc // el) { } (lists.imap (i: el: { "${el}" = i; }) allVars);
      numVars = lists.length (builtins.attrNames varIdxs);

      opToRow =
        op:
        let
          varIdx = varIdxs."${op.val}";
        in
        if op.op == "at" then
          (builtins.genList (i: if i == varIdx then 1 else 0) numVars) ++ [ op.x ]
        else if op.op == "between" then
          let
            li = varIdxs."${op.l}";
            ri = varIdxs."${op.r}";
          in
          # val = (x + y) / 2
          # aka
          # 2val - x - y = 0
          (builtins.genList (
            i:
            if i == varIdx then
              2
            else if i == li || i == ri then
              -1
            else
              0
          ) numVars)
          ++ [ 0 ]
        else if op.op == "is" then
          # val = from + x
          # val - from = x
          let
            fi = varIdxs."${op.from}";
          in
          (builtins.genList (
            i:
            if i == varIdx then
              1
            else if i == fi then
              -1
            else
              0
          ) numVars)
          ++ [ op.x ]
        else
          throw "unknown op";

      matrixRows = map opToRow parsed;

      epsilon = 0.000000005;
      lastNonZeroRow =
        matrix:
        let
          f = i: if (lists.any (el: (ints.abs el) > epsilon) (lists.elemAt matrix i)) then i else f (i - 1);
        in
        f ((arr2.height matrix) - 1);

      # and now move it into row eschelon form
      refMatrix =
        curPiv: matrix:
        let
          matrix' =
            if (arr2.get matrix curPiv.x curPiv.y) == 0 then
              let
                tgt = builtins.foldl' (
                  acc: c:
                  if acc != null then
                    acc
                  else if (arr2.get matrix curPiv.x c) != 0 then
                    c
                  else
                    null
                ) null (builtins.genList (i: i + curPiv.y) ((arr2.height matrix) - curPiv.y));
              in
              if tgt != null then arr2.swapRow matrix curPiv.y tgt else null
            else
              matrix;
          # swapped, now zero out
          # first divide by the val to get it down to 1, dealing with small numbers is good
          val = arr2.get matrix' curPiv.x curPiv.y;
          matrix'' = arr2.updateRow matrix' curPiv.y (x: el: el / (val * 1.0));
          matrix''' = builtins.foldl' (
            m: c:
            let
              v = arr2.get m curPiv.x c;
            in
            if v == 0 then m else arr2.updateRow m c (x: el: el - (v * (arr2.get m x curPiv.y)))
          ) matrix'' (builtins.genList (i: i + curPiv.y + 1) ((arr2.height matrix) - curPiv.y - 1));
        in
        if curPiv.x >= ((arr2.width matrix) - 1) then
          matrix
        else if curPiv.y >= ((arr2.height matrix) - 1) then
          matrix
        else if matrix' == null then # this column is all 0s, move it to the bottom and retry
          let
            lnz = lastNonZeroRow matrix;
          in
          if lnz < curPiv.y then
            matrix # done
          else
            refMatrix {
              x = curPiv.x + 1;
              y = curPiv.y;
            } matrix
        else
          refMatrix {
            x = curPiv.x + 1;
            y = curPiv.y + 1;
          } matrix''';

      ref = refMatrix {
        x = 0;
        y = 0;
      } matrixRows;

      idxVars = builtins.foldl' (acc: el: acc // { "${toString varIdxs."${el}"}" = el; }) { } (
        builtins.attrNames varIdxs
      );

      # now we have row-eschelon-form so it's easy enough to solve for x.
      # let's make a generic solver and use it recursively with our ref
      solveFor =
        el:
        let
          # let's first find X's column
          elCol = varIdxs."${el}";
          col = arr2.getColumn ref elCol;
          # take the last row with this column set, it's the one with the fewest vars
          rowIdx = builtins.foldl' (acc: el: if (ints.abs el.el) > epsilon then el.i else acc) null (
            lists.imap (i: el: { inherit i el; }) col
          );
          row = lists.elemAt ref rowIdx;
          rowSolution = builtins.foldl' (
            acc: idx:
            let
              m = lists.elemAt row idx;
            in
            if idx == elCol || (ints.abs m) < epsilon then
              acc
            else
              acc + m * (solveFor idxVars."${toString idx}")
          ) 0 (builtins.genList trivial.id ((lists.length row) - 1));
          # so we now have skipped our element, so we have something like:
          # mx + number = number
          # easy enough to solve
          sol = ((lists.last row) - rowSolution) / (lists.elemAt row elCol);
        in
        sol;
    in
    solveFor "X";

  swapXY =
    parsed:
    map (
      el:
      if el ? "x" then
        el
        // {
          x = el.y;
          y = el.x;
        }
      else
        el
    ) parsed;

  part2Answer =
    let
      parsed = (parse input).list;
      # solve x and y since you know, we can treat them totally independent
      x = solveMatrixX parsed;
      y = solveMatrixX (swapXY parsed);
    in
    "${toString (builtins.floor (x + 0.5))},${toString (builtins.floor (y + 0.5))}";

in
{
  part1 = part1Answer;
  part2 = part2Answer;
}
