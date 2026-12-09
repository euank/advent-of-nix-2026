{ lib }:

with lib;
let
  input = builtins.readFile "${builtins.getEnv "PWD"}/inputs/day09";

  parse = data:
    let
      arr = map strings.chars (strings.lines data);
    in
    arr;

  connects = {
    "|" = { u = true; d = true; l = false; r = false; };
    "-" = { l = true; r = true; u = false; d = false; };
    "F" = { r = true; d = true; l = false; u = false; };
    "7" = { l = true; d = true; r = false; u = false; };
    "L" = { u = true; r = true; d = false; l = false; };
    "J" = { u = true; l = true; d = false; r = false; };
    "#" = { u = false; d = false; l = false; r = false; };
    "." = { u = true; d = true; l = true; r = true; };
  };

  fillTrace = x: y: arr:
    let
      el = arr2.get arr x y;
      l = arr2.getDef arr (x - 1) y "#";
      r = arr2.getDef arr (x + 1) y "#";
      u = arr2.getDef arr x (y - 1) "#";
      d = arr2.getDef arr x (y + 1) "#";
      c = {
        l = connects."${l}";
        r = connects."${r}";
        u = connects."${u}";
        d = connects."${d}";
      };
      dots = {
        l = l == ".";
        r = r == ".";
        u = u == ".";
        d = d == ".";
      };
    in
    if el != "." then arr
    else
    # First, check if it must be one due to existing connections
      if !dots.l && !dots.r && c.l.r && c.r.l then arr2.set arr x y "-"
      # can it be vertical?
      else if !dots.u && !dots.d && c.u.d && c.d.u then arr2.set arr x y "|"
      # can it be F? etc etc
      else if !dots.d && !dots.r && c.d.u && c.r.l then arr2.set arr x y "F"
      else if !dots.d && !dots.l && c.d.u && c.l.r then arr2.set arr x y "7"
      else if !dots.u && !dots.r && c.u.d && c.r.l then arr2.set arr x y "L"
      else if !dots.u && !dots.l && c.u.d && c.l.r then arr2.set arr x y "J"
      # second, check based on obstructoins
      else if c.l.r && c.r.l && !c.d.u && !c.u.d then arr2.set arr x y "-"
      else if c.u.d && c.d.u && !c.l.r && !c.r.l then arr2.set arr x y "|"
      else if c.r.l && c.d.u && !c.u.d && !c.l.r then arr2.set arr x y "F"
      else if c.l.r && c.d.u && !c.u.d && !c.r.l then arr2.set arr x y "7"
      else if c.u.d && c.r.l && !c.d.u && !c.l.r then arr2.set arr x y "L"
      else if c.u.d && c.l.r && !c.d.u && !c.r.l then arr2.set arr x y "J"
      else arr;

  fillTraceOnce = arr: builtins.foldl' (a: xy: fillTrace xy.x xy.y a) arr (lists.flatten (builtins.genList (x: builtins.genList (y: { inherit x y; }) (arr2.height arr)) (arr2.width arr)));

  score = {
    "|" = 2;
    "-" = 3;
    "F" = 5;
    "7" = 7;
    "L" = 11;
    "J" = 13;
    "#" = 0;
    "." = 0;
  };

  scoreBoard = arr:
    let
      scores = arr2.imap (x: y: el: (1 + y + x * 1000) * score."${el}") arr;
    in
    builtins.foldl' builtins.add 0 (lists.flatten scores);

  part1 =
    let
      a = parse input;
      helper = a:
        let
          a' = fillTraceOnce a;
        in
        if (arr2.eq (x: y: x == y) a a') then a' else (helper a');
    in
    scoreBoard (helper a);

in
{
  inherit part1;
}
