{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day05";

  parse =
    data:
    let
      buttons = strings.splitSpace (strings.trimSuffix "\n" data);
      parseButton =
        button:
        let
          num = builtins.match "\\[([0-9])]" button;
          mul = builtins.match "\\[\\*([0-9])]" button;
          div = builtins.match "\\[/([0-9]+)]" button;
          rep = builtins.match "\\[([0-9])->([0-9])]" button;
          oct = builtins.match "\\[oct]" button;
          bksp = builtins.match "\\[bksp]" button;
        in
        if num != null then
          {
            op = "append";
            val = ints.parse (lists.head num);
          }
        else if mul != null then
          {
            op = "mul";
            val = ints.parse (lists.head mul);
          }
        else if div != null then
          {
            op = "div";
            val = ints.parse (lists.head div);
          }
        else if rep != null then
          {
            op = "rep";
            from = lists.head rep;
            to = lists.head (lists.tail rep);
          }
        else if oct != null then
          { op = "oct"; }
        else if bksp != null then
          { op = "bksp"; }
        else
          throw "Could not parse ${button}";
    in
    map parseButton buttons;

  doOctal =
    num:
    let
      bits = ints.toBits num;
      convBits =
        rem:
        let
          len = lists.length rem;
          elemAt = lists.elemAt rem;
        in
        if len == 0 then
          [ ]
        else if len == 1 then
          [
            (elemAt 0)
          ]
        else if len == 2 then
          [
            ((elemAt 0) * 2 + (elemAt 1))
          ]
        else if len == 3 then
          [
            ((elemAt 0) * 4 + (elemAt 1) * 2 + (elemAt 2))
          ]
        else
          (convBits (lists.sublist 0 (len - 3) rem)) ++ (convBits (lists.lastN 3 rem));

      conved = convBits bits;
    in
    if num == 0 then 0 else builtins.foldl' (acc: el: acc * 10 + el) 0 conved;

  doOp =
    num: op:
    if op.op == "append" then
      num * 10 + op.val
    else if op.op == "mul" then
      num * op.val
    else if op.op == "div" then
      num / op.val
    else if op.op == "rep" then
      ints.parse (builtins.replaceStrings [ op.from ] [ op.to ] (toString num))
    else if op.op == "oct" then
      doOctal num
    else if op.op == "bksp" then
      num / 10
    else
      throw "unknown op";

  bruteforcePart1 =
    let
      buttons = parse input;
      reachableInOne = map (b: doOp 0 b) buttons;
      r1 = builtins.sort builtins.lessThan reachableInOne;
      r1' = lists.uniqSortedComparable r1;

      r2 = lists.flatmap (b: map (n: doOp n b) r1') buttons;
      r2' = builtins.sort builtins.lessThan r2;
      r2'' = lists.uniqSortedComparable r2';

      r3 = lists.flatmap (b: map (n: doOp n b) r2'') buttons;
      r3' = builtins.sort builtins.lessThan r3;
      r3'' = lists.uniqSortedComparable r3';
    in
    builtins.foldl' builtins.add 0 r3'';

  # part 2
  bruteforcePart2 =
    let
      buttons = parse input;

      res = builtins.genericClosure {
        startSet = [ { key = 0; } ];
        operator =
          num:
          let
            res = map (b: doOp num.key b) buttons;
          in
          map (i: { key = i; }) (lists.filter (r: r < 10000) res);
      };
    in
    builtins.foldl' builtins.add 0 (map (i: i.key) res);

in
{
  part1 = bruteforcePart1;
  part2 = bruteforcePart2;
}
