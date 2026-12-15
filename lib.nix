let
  lib = rec {
    trivial = {
      id = x: x;
    };

    lists = rec {
      inherit (builtins)
        elemAt
        head
        tail
        length
        filter
        concatMap
        ;

      sublist =
        start: count: xs:
        builtins.genList (i: elemAt xs (i + start)) count;

      init = xs: sublist 0 ((length xs) - 1) xs;
      last = xs: elemAt xs ((length xs) - 1);

      product =
        xs: ys:
        if (lists.length xs) == 0 then
          [ ]
        else
          (map (y: [
            (head xs)
            y
          ]) ys)
          ++ (product (tail xs) ys);

      lastN = n: xs: if n == 0 then [ ] else (lastN (n - 1) (init xs)) ++ [ (last xs) ];

      flatten = builtins.concatLists;

      flatmap = op: xs: flatten (map op xs);

      imap = f: xs: map (i: f i (elemAt xs i)) (builtins.genList trivial.id (lists.length xs));

      reverse =
        xs:
        if (length xs) <= 1 then
          xs
        else
          [ (elemAt xs ((length xs) - 1)) ] ++ (reverse (tail (init xs))) ++ [ (elemAt xs 0) ];

      count = pred: xs: builtins.foldl' (c: x: c + (if pred x then 1 else 0)) 0 xs;

      first = pred: xs: if pred (head xs) then head xs else first pred (tail xs);

      any =
        pred: xs:
        if (length xs) == 0 then
          false
        else if (pred (head xs)) then
          true
        else
          (any pred (tail xs));

      all = builtins.all;

      drop =
        n: xs:
        let
          len = length xs;
        in
        if n >= len then [ ] else sublist n (len - n) xs;

      everyN = n: xs: if (length xs) == 0 then [ ] else [ (head xs) ] ++ (everyN n (drop n xs));

      uniqStrings = xs: attrs.attrNames (builtins.foldl' (acc: el: acc // { "${el}" = true; }) { } xs);

      uniqSortedComparable =
        xs:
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
      inherit (builtins)
        removeAttrs
        attrNames
        attrValues
        mapAttrs
        ;
      # taken verbatim from nixpkgs, copyright nix authors etc
      filter =
        pred: set: removeAttrs set (builtins.filter (name: !pred name set.${name}) (attrNames set));

      mapAttrsToList = f: attrs: attrValues (mapAttrs f attrs);

      recursiveUpdate =
        lhs: rhs:
        let
          lhsNames = builtins.attrNames lhs;
          rhsNames = builtins.attrNames rhs;
          names = lists.uniqStrings (lhsNames ++ rhsNames);
        in
        if !((builtins.isAttrs rhs) && (builtins.isAttrs lhs)) then
          rhs
        else
          builtins.foldl' (
            acc: name:
            if lhs ? "${name}" && rhs ? "${name}" then
              acc // { "${name}" = recursiveUpdate lhs."${name}" rhs."${name}"; }
            else if lhs ? "${name}" then
              acc // { "${name}" = lhs."${name}"; }
            else
              acc // { "${name}" = rhs."${name}"; }
          ) { } names;
    };

    strings = rec {
      length = builtins.stringLength;

      lines = input: split "\n" (trimSuffix "\n" input);

      trimSuffix = suffix: str: if (last str) == suffix then trimSuffix suffix (init str) else str;

      head = builtins.substring 0 1;
      last = s: builtins.substring ((length s) - 1) 1 s;
      tail =
        s:
        let
          len = builtins.stringLength s;
        in
        builtins.substring 1 (len - 1) s;
      init = s: builtins.substring 0 ((length s) - 1) s;

      chars = split "";

      join =
        sep: strs:
        if (lists.length strs) == 0 then
          ""
        else
          builtins.foldl' (acc: el: "${acc}${sep}${el}") (lists.head strs) (lists.tail strs);

      split =
        sep: str:
        let
          sepLen = length sep;
          strLen = length str;
          isSep = (builtins.substring 0 sepLen str) == sep;
          rest =
            if isSep then
              (split sep (builtins.substring sepLen (strLen - sepLen) str))
            else
              (split sep (builtins.substring 1 (strLen - 1) str));
        in
        if strLen < sepLen then
          [ str ]
        else if strLen == 0 then
          [ ]
        else if sepLen == 0 then
          [ (builtins.substring 0 1 str) ] ++ (split sep (builtins.substring 1 (strLen - 1) str))
        else if isSep then
          [ "" ] ++ rest
        else
          let
            restHead = lists.head rest;
          in
          [ ((head str) + restHead) ] ++ (lists.tail rest);

      splitSpace = str: builtins.filter builtins.isString (builtins.split "[ \t]+" str);

      hasPrefix =
        prefix: str:
        if (builtins.stringLength prefix) == 0 then
          true
        else if (builtins.stringLength str) == 0 then
          false
        else if (head prefix) == (head str) then
          hasPrefix (tail prefix) (tail str)
        else
          false;

      removePrefix =
        p: s: if hasPrefix p s then builtins.substring (length p) ((length p) - (length s)) s else s;

      removePrefix' =
        p: s:
        if hasPrefix p s then
          removePrefix' (builtins.substring (length p) ((length p) - (length s)) s)
        else
          s;
    };

    ints = rec {
      parse =
        s:
        let
          trimmed = strings.removePrefix "+" (strings.removePrefix "0" s);
        in
        if trimmed == "" && s != "" then 0 else builtins.fromJSON trimmed;

      max = x: y: if x > y then x else y;
      min = x: y: if x < y then x else y;

      mod =
        x: y:
        if x < 0 then
          (mod (x + y) y)
        else if x >= y then
          (mod (x - y) y)
        else
          x;

      pow =
        x: n:
        if n == 0 then
          1
        else if (mod n 2) == 0 then
          pow (x * x) (n / 2)
        else
          x * (pow (x * x) ((n - 1) / 2));

      toBits =
        i:
        if i == 0 then
          [ ]
        else if mod i 2 == 1 then
          (toBits (i / 2)) ++ [ 1 ]
        else
          (toBits (i / 2)) ++ [ 0 ];

      abs = i: if i < 0 then i * -1 else i;

      sqrt =
        x:
        let
          epsilon = 0.00005;
          helper =
            v:
            let
              value = (v + 1.0 * x / v) / 2;
            in
            if (ints.abs (value - v)) < epsilon then value else helper value;
        in
        helper (x * 1.0);
    };
    arr2 = rec {
      inherit (builtins)
        length
        elemAt
        genList
        head
        ;

      width = arr: if (length arr) == 0 then 0 else length (elemAt arr 0);
      height = length;

      get =
        arr: x: y:
        elemAt (elemAt arr y) x;

      set =
        arr: x: y: val:
        let
          row = lists.elemAt arr y;
        in
        (lists.sublist 0 y arr)
        ++ [
          ((lists.sublist 0 x row) ++ [ val ] ++ (lists.sublist (x + 1) ((lists.length row) - x - 1) row))
        ]
        ++ (lists.sublist (y + 1) ((lists.length arr) - y - 1) arr);

      getDef =
        arr: x: y: def:
        if x < 0 || y < 0 then
          def
        else if x >= (width arr) || y >= (height arr) then
          def
        else
          elemAt (elemAt arr y) x;

      eq =
        cmp: lhs: rhs:
        if (width lhs) != (width rhs) then
          false
        else if (height lhs) != (height rhs) then
          false
        else
          let
            lf = lists.flatten lhs;
            rf = lists.flatten rhs;
            c = lists.imap (i: el: cmp (builtins.elemAt rf i) el) lf;
          in
          lists.all trivial.id c;

      getColumn = arr: x: builtins.genList (y: get arr x y) (height arr);

      imap = f: arr: genList (y: genList (x: f x y (get arr x y)) (length (head arr))) (length arr);

      swapRow =
        arr: y1: y2:
        genList (
          y:
          elemAt arr (
            if y == y1 then
              y2
            else if y == y2 then
              y1
            else
              y
          )
        ) (height arr);

      updateRow =
        arr: y: f:
        genList (i: if i == y then genList (x: f x (get arr x y)) (width arr) else elemAt arr i) (
          height arr
        );
    };

    traceMsg = msg: x: builtins.trace (seq msg) x;
    traceVal = x: builtins.trace (seq x) x;
    seq = s: builtins.deepSeq s s;

    # borrowed from the nix stdlib, used under that license
    toBaseDigits =
      base: i:
      let
        go =
          i:
          if i < base then
            [ i ]
          else
            let
              r = i - ((i / base) * base);
              q = (i - r) / base;
            in
            go q ++ [ r ];
      in
      assert (builtins.isInt base);
      assert (builtins.isInt i);
      assert (base >= 2);
      assert (i >= 0);
      go i;

  };
in
lib
// {
  heap = import ./heap.nix { inherit lib; };
}
