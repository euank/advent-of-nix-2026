{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day04";

  parse = data: map (strings.chars) (strings.lines input);

  # let's just find the min by counting up from 1, that should be fast enough
  # actually, we can optimize by counting up from numUniqChars since that's the minimum possible repeat
  minPrint =
    barcode:
    let
      len = lists.length barcode;
      minAnswer = lists.length (lists.uniqStrings (lists.filter (c: c != "?") barcode));

      canPrintIn =
        n:
        let
          # check if all values of stride 'n' are compatible
          toCheck = map (offset: lists.everyN n (lists.drop offset barcode)) (builtins.genList trivial.id n);
          canPrintC =
            chars:
            let
              cs = lists.filter (c: c != "?") chars;
              uniq =
                xs:
                if (lists.length xs) <= 1 then
                  true
                else if (lists.head xs) != (lists.head (lists.tail xs)) then
                  false
                else
                  uniq (lists.tail xs);
            in
            uniq cs;
        in
        if n == len then true else lists.all (cs: canPrintC cs) toCheck;
    in
    if minAnswer == 0 then
      1
    else
      lists.first canPrintIn (builtins.genList (i: i + minAnswer) (len - minAnswer + 1));
in
{
  part1 = builtins.foldl' (acc: el: acc + (minPrint el)) 0 (parse input);
  part2 = minPrint (lists.flatten (parse input));
}
