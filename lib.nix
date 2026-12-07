rec {
  trivial = {
    id = x: x;
  };

  lists = rec {
    inherit (builtins) elemAt head tail length filter concatMap;

    sublist = start: count: xs:
      builtins.genList (i: elemAt xs (i + start)) count;

    init = xs: sublist 0 ((length xs) - 1) xs;
    last = xs: elemAt xs ((length xs) - 1);

    lastN = n: xs: if n == 0 then [ ] else (lastN (n - 1) (init xs)) ++ [ (last xs) ];

    flatten = xxs: builtins.foldl' (acc: xs: acc ++ xs) [ ] xxs;

    flatmap = op: xs: flatten (map op xs);

    imap = f: xs: map (i: f i (elemAt xs i)) (builtins.genList trivial.id (lists.length xs));

    reverse = xs:
      if (length xs) <= 1 then xs
      else [ (elemAt xs ((length xs) - 1)) ] ++ (reverse (tail (init xs))) ++ [ (elemAt xs 0) ];

    count = pred: xs: if (length xs) == 0 then 0 else (if pred (head xs) then 1 else 0) + (count pred (tail xs));

    first = pred: xs: if pred (head xs) then head xs else first pred (tail xs);

    any = pred: xs: if (length xs) == 0 then false else if (pred (head xs)) then true else (any pred (tail xs));

    all = pred: xs:
      if (length xs) == 0 then true
      else if !(pred (head xs)) then false
      else all pred (tail xs);

    drop = n: xs: let len = length xs; in if n >= len then [ ] else sublist n (len - n) xs;

    everyN = n: xs: if (length xs) == 0 then [ ] else [ (head xs) ] ++ (everyN n (drop n xs));

    uniqStrings = xs: attrs.attrNames (builtins.foldl' (acc: el: acc // { "${el}" = true; }) { } xs);

    uniqSortedComparable = xs:
      let
        # abuse genericClosure to do uniqueness because it can do that lol
        # like this is not the intention of that builtin
        keys = builtins.genericClosure {
          startSet = map (key: { inherit key; }) xs;
          operator = x: [ x ];
        };
      in
      map (el: el.key) keys;
  };

  attrs = rec {
    inherit (builtins) removeAttrs attrNames attrValues mapAttrs;
    # taken verbatim from nixpkgs, copyright nix authors etc
    filter = pred: set: removeAttrs set (builtins.filter (name: !pred name set.${name}) (attrNames set));

    mapAttrsToList = f: attrs: attrValues (mapAttrs f attrs);

    recursiveUpdate = lhs: rhs:
      let
        lhsNames = builtins.attrNames lhs;
        rhsNames = builtins.attrNames rhs;
        names = lists.uniqStrings (lhsNames ++ rhsNames);
      in
      if !((builtins.isAttrs rhs) && (builtins.isAttrs lhs)) then rhs
      else builtins.foldl' (acc: name: if lhs ? "${name}" && rhs ? "${name}" then acc // { "${name}" = recursiveUpdate lhs."${name}" rhs."${name}"; } else if lhs ? "${name}" then acc // { "${name}" = lhs."${name}"; } else acc // { "${name}" = rhs."${name}"; }) { } names;
  };

  strings = rec {
    length = builtins.stringLength;

    lines = input: split "\n" (trimSuffix "\n" input);

    trimSuffix = suffix: str: if (last str) == suffix then trimSuffix suffix (init str) else str;

    head = builtins.substring 0 1;
    last = s: builtins.substring ((length s) - 1) 1 s;
    tail = s: let len = builtins.stringLength s; in builtins.substring 1 (len - 1) s;
    init = s: builtins.substring 0 ((length s) - 1) s;

    chars = split "";

    split = sep: str:
      let
        sepLen = length sep;
        strLen = length str;
        isSep = (builtins.substring 0 sepLen str) == sep;
        rest = if isSep then (split sep (builtins.substring sepLen (strLen - sepLen) str)) else (split sep (builtins.substring 1 (strLen - 1) str));
      in
      if strLen < sepLen then [ str ]
      else if strLen == 0 then [ ]
      else if sepLen == 0 then [ (builtins.substring 0 1 str) ] ++ (split sep (builtins.substring 1 (strLen - 1) str))
      else if isSep then [ "" ] ++ rest
      else
        let restHead = lists.head rest;
        in [ ((head str) + restHead) ] ++ (lists.tail rest);

    splitSpace = str: builtins.filter builtins.isString (builtins.split "[ \t]+" str);

    hasPrefix = prefix: str:
      if (builtins.stringLength prefix) == 0 then true
      else if (builtins.stringLength str) == 0 then false
      else if (head prefix) == (head str) then hasPrefix (tail prefix) (tail str)
      else false;

    removePrefix = p: s:
      if hasPrefix p s then builtins.substring (length p) ((length p) - (length s)) s
      else s;

    removePrefix' = p: s:
      if hasPrefix p s then removePrefix' (builtins.substring (length p) ((length p) - (length s)) s)
      else s;
  };

  ints = rec {
    parse = s: let trimmed = strings.removePrefix "+" (strings.removePrefix "0" s); in if trimmed == "" && s != "" then 0 else builtins.fromJSON trimmed;

    max = x: y: if x > y then x else y;
    min = x: y: if x < y then x else y;

    mod = x: y:
      if x < 0 then (mod (x + y) y)
      else if x >= y then (mod (x - y) y)
      else x;

    toBits = i:
      if i == 0 then [ ]
      else if mod i 2 == 1 then (toBits (i / 2)) ++ [ 1 ]
      else (toBits (i / 2)) ++ [ 0 ];

    abs = i: if i < 0 then i * -1 else i;

    sqrt = n:
      let
        helper = left: right:
          if left == right then left
          else
            let m = (left + right) / 2;
            in
            if (m * m) == n then m
            else if (m * m) > n then helper left (m - 1)
            else helper (m + 1) right;
      in
      helper 0 n;
  };
  arr2 = rec {
    inherit (builtins) length elemAt genList head;

    width = arr: if (length arr) == 0 then 0 else length (elemAt arr 0);
    height = length;

    get =
      arr: x: y:
      elemAt (elemAt arr y) x;

    getColumn = arr: x: builtins.genList (y: get arr x y) (height arr);

    imap = f: arr: genList (y: genList (x: f x y (get arr x y)) (length (head arr))) (length arr);

    swapRow = arr: y1: y2:
      genList
        (y:
          elemAt arr (
            if y == y1 then y2
            else if y == y2 then y1
            else y
          )
        )
        (height arr);

    updateRow = arr: y: f:
      genList
        (i:
          if i == y then
            genList (x: f x (get arr x y)) (width arr)
          else
            elemAt arr i
        )
        (height arr);
  };


  traceMsg = msg: x: builtins.trace (builtins.deepSeq x { msg = msg; val = x; }) x;
  traceVal = x: builtins.trace (seq x) x;
  seq = s: builtins.deepSeq s s;
}
