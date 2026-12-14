{inputs, ...}: {
  perSystem = {
    pkgs,
    lib,
    system,
    ...
  }:
    lib.mkIf (system == "x86_64-linux") (let
      bundleDirectory = import ../packaging/linux/bundle-directory.nix {
        inherit pkgs;
        source = inputs.nix-bundle-exe;
      };
      # Evaluating the bundle must never build this input, even with IFD enabled.
      unbuildable = pkgs.runCommand "bundler-evaluation-only" {} "exit 1";
      lazyBundle = bundleDirectory {} unbuildable;
      fixture = pkgs.runCommand "bundler-directory-fixture" {} ''
        mkdir -p "$out/bin"
        cp ${pkgs.hello}/bin/hello "$out/bin/hello"
        printf '#!/bin/sh\nprintf "static fixture\\n"\n' > "$out/bin/static-fixture"
        chmod +x "$out/bin/static-fixture"
      '';
      bundled = bundleDirectory {} fixture;
      symlinked = pkgs.linkFarm "bundler-symlink-fixture" {"bin/hello" = "${pkgs.hello}/bin/hello";};
      customScript = pkgs.writeText "bundler-script-fixture" ''
        bash ${inputs.nix-bundle-exe}/bundle-linux.sh "$@"
        # Match relocatableElectron's correction for the nested executable.
        patchelf --set-rpath '$ORIGIN/lib:$ORIGIN' "$1/lib/electron/hello"
        touch "$1/custom-script-used"
      '';
      followed =
        bundleDirectory {
          followSymlinks = true;
          exe_dir = "lib/electron";
          lib_dir = "lib/electron/lib";
          script = customScript;
        }
        symlinked;
    in {
      checks.linux-bundler = builtins.deepSeq lazyBundle.drvPath (pkgs.runCommand "linux-bundler-check" {} ''
        test "$(${bundled}/bin/hello)" = 'Hello, world!'
        test "$(${bundled}/bin/static-fixture)" = 'static fixture'
        test "$(${followed}/bin/hello)" = 'Hello, world!'
        test -f ${followed}/custom-script-used
        test -f ${followed}/lib/electron/hello
        mkdir "$out"
      '');
    });
}
