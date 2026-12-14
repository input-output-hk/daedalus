{lib}: backendFlake: system: wallet: let
  replaceDependency = import ../replace-build-reference.nix {inherit lib;};
  rewriteLibs = import ./wallet-rewrite-libs.nix backendFlake system;
  originalExe = backendFlake.legacyPackages.${system}.hsPkgs.cardano-wallet-application.components.exes.cardano-wallet;
  exe = originalExe.overrideAttrs (old: {
    # Avoid recursive Nix daemon calls while bundling declared dylib inputs.
    postInstall = replaceDependency rewriteLibs.original rewriteLibs.patched old.postInstall;
  });
  fixedWallet = wallet.overrideAttrs (old: {
    installPhase = replaceDependency originalExe exe old.installPhase;
    passthru = (old.passthru or {}) // {exePath = "${fixedWallet}/bin/cardano-wallet";};
  });
in
  fixedWallet
