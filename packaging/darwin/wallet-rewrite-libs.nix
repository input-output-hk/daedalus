backendFlake: system: let
  original =
    (import (backendFlake.outPath + "/nix/rewrite-libs/rewrite-libs.nix") {
      inherit system;
      inherit (backendFlake.inputs) nixpkgs haskellNix flake-utils;
    }).packages.default;
  patched = original.overrideAttrs (old: {
    postPatch =
      (old.postPatch or "")
      + ''
        substituteInPlace src/rewrite-libs.hs \
          --replace-fail '-- substitute store path if they are missing' \
            '-- Dependencies are already present in the build closure.' \
          --replace-fail '        procs "nix-store" ["-r", lib] mempty' ""
      '';
  });
in {
  inherit original patched;
}
