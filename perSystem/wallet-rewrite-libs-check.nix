{...}: {
  perSystem = {
    system,
    lib,
    pkgs,
    common,
    ...
  }:
    lib.mkIf (system == "x86_64-linux") (let
      rewriteLibs = (import ../packaging/darwin/wallet-rewrite-libs.nix common.walletBackends.cip30.flake system).patched;
      dependency = pkgs.writeTextDir "lib/fixture.dylib" "fixture library";
      tools = pkgs.symlinkJoin {
        name = "wallet-rewrite-libs-fixture-tools";
        paths = [
          (pkgs.writeShellScriptBin "otool" ''
            printf '%s:\n' "$2"
            case "$2" in
              */wallet) printf '\t%s (compatibility version 1.0.0, current version 1.0.0)\n' ${dependency}/lib/fixture.dylib ;;
              *) printf '\t/usr/lib/libSystem.B.dylib (compatibility version 1.0.0, current version 1.0.0)\n' ;;
            esac
          '')
          (pkgs.writeShellScriptBin "install_name_tool" ''
            printf '%s\n' "$@" >> "$REWRITE_TEST_LOG"
          '')
          (pkgs.writeShellScriptBin "nix-store" ''
            echo 'rewrite-libs must not call the Nix daemon' >&2
            exit 1
          '')
        ];
      };
    in {
      checks.wallet-rewrite-libs = pkgs.runCommand "wallet-rewrite-libs-check" {nativeBuildInputs = [tools];} ''
        mkdir -p "$out/bin"
        touch "$out/bin/wallet"
        export REWRITE_TEST_LOG="$TMPDIR/rewrites"
        ${rewriteLibs}/bin/rewrite-libs "$out/bin" "$out/bin/wallet"
        cmp ${dependency}/lib/fixture.dylib "$out/bin/fixture.dylib"
        grep -Fx -- '-change' "$REWRITE_TEST_LOG"
        grep -Fx '@executable_path/fixture.dylib' "$REWRITE_TEST_LOG"
        grep -Fx "$out/bin/wallet" "$REWRITE_TEST_LOG"
      '';
    });
}
