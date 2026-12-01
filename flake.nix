{
  description = "Advent of Code 2026";

  inputs = { };

  outputs =
    { ... }:
    let
      lib = import ./lib.nix;
      dayDirs = lib.attrs.filter (name: _: lib.strings.hasPrefix "day" name) (builtins.readDir ./.);
    in
    {
      inherit lib;
    }
    // (builtins.mapAttrs (name: _: import ./${name} { inherit lib; }) dayDirs);
}
