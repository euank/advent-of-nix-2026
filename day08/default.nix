{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day08";

  parse =
    data:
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
  expandString =
    i: s: n:
    if (lists.length s) > n then
      s
    else
      let
        newS = s ++ (lists.reverse (lists.sublist i (i + 1) s));
      in
      expandString (i + 1) newS n;

  part1 =
    let
      p = parse input;
      neededLen = p.start + p.len;
      s = expandString 0 p.seed neededLen;
      a = lists.sublist (p.start - 1) p.len s;
    in
    builtins.foldl' (acc: c: "${acc}${c}") "" a;

  # part2
  # so, how do we figure out letter N?
  # let's look at the example and work backwards:
  # abcdeacbedc <--- the c there is at character 11
  # character 11 came from the 3rd step because the arithmatic series:
  # 11-startLen (5) = 6; 6=1 + 2 + 3, so we know there were 3 steps.
  # I guess we can go back to find the value?
  # I guess this is an arithmatic progression, so we can use that to calculate it.
  # More below

  generateStepRanges =
    p: upTo:
    if upTo == 0 then
      [
        {
          from = 0;
          to = lists.length p.seed;
        }
      ]
    else
      (generateStepRanges p (upTo - 1))
      ++ [
        {
          from = (lists.length p.seed) + (upTo * (upTo + 1)) / 2;
          to = (lists.length p.seed) + ((upTo + 1) * (upTo + 2)) / 2 - 1;
        }
      ];

  calcN =
    p: n:
    let
      startOff = lists.length p.seed;
    in
    if n < startOff then
      lists.elemAt p.seed n
    else
      let
        # let's consider a simple case, we have the following based on XY seed
        # (XY) X YX XYX XXYX
        # if we're at char 10, that means we're at stepNum 4 (the inverse arithmatic progression gives this, (sqrt(1 + 8*n)-1)/2
        # solve that for our example and we have
        # So now we have stepNumber = 4
        # We can find our offset within that by finding where 4 starts (which
        # is offset + ((4-1) * 4) / 2, i.e. the n*(n+1)/2 for an arithmatic
        # progression) giving us in this case that it starts at 6+2 = 8, and is thus offset 2 within that (10 - 8).
        # which means it came from character 6
        # Except it's reverse, so it has to be from the right, but whatever, I've tweaked numbers until it worked.

        stepNumber = 1 + (builtins.floor (((ints.sqrt (1 + 8 * (n - startOff))) - 1) / 2.0));
        stepStart = n - startOff - (stepNumber * (stepNumber - 1)) / 2;
        baseCharLocation = 2 * stepNumber - 2 - stepStart;
      in
      calcN p baseCharLocation;

  part2 =
    let
      p = parse input;
    in
    builtins.foldl' (acc: i: "${acc}${calcN p (100000000000000 + p.start + i - 1)}") "" (
      builtins.genList trivial.id p.len
    );
in
{
  inherit part1 part2;
}
