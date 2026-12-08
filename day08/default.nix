{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day08";

  parse = data:
    let
      lines = strings.lines data;
      seed = strings.chars (lists.last (strings.split " " (lists.elemAt lines 0)));
      start = ints.parse (lists.last (strings.split " " (lists.elemAt lines 1)));
      len = ints.parse (lists.last (strings.split " " (lists.elemAt lines 2)));
    in
    {
      inherit seed start len;
    };

  # let's bruteforce part1 so that I can see part2
  expandString = i: s: n:
    if (lists.length s) > n then s
    else
      let newS = s ++ (lists.reverse (lists.sublist i (i + 1) s));
      in expandString (i + 1) newS n;

  part1 =
    let
      p = parse input;
      neededLen = p.start + p.len;
      s = expandString 0 p.seed neededLen;
      a = lists.sublist (p.start - 1) p.len s;
    in
    builtins.foldl' (acc: c: "${acc}${c}") "" a;
in
{
  inherit part1;
}
