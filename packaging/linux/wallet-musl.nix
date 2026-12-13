{lib}: backendFlake: wallet: let
  project = backendFlake.legacyPackages.x86_64-linux.projectCross.musl64;
  originalOpenSSL = project.pkgs.openssl;
  openssl = originalOpenSSL.overrideAttrs (old: {
    # AF_ALG needs kernel crypto modules unavailable on the Hydra builder.
    # Keep runtime code and every other OpenSSL test enabled.
    makeFlags = (old.makeFlags or []) ++ ["TESTS=-test_afalg"];
  });
  originalExe = project.hsPkgs.cardano-wallet-application.components.exes.cardano-wallet;

  # replaceStrings retains the original Nix dependency context even when the
  # path is gone. Remove only the replaced derivation's context, retaining all
  # other dependencies and adding the replacement's context.
  replaceDependency = original: replacement: value:
    assert lib.assertMsg (lib.hasInfix (builtins.unsafeDiscardStringContext (toString original)) value) "Pinned wallet no longer references the expected dependency";
      builtins.appendContext
      (builtins.replaceStrings [(toString original)] [(toString replacement)] (builtins.unsafeDiscardStringContext value))
      (removeAttrs (builtins.getContext value) [(builtins.unsafeDiscardStringContext original.drvPath)]);

  exe = originalExe.overrideAttrs (old: {
    configurePhase = replaceDependency originalOpenSSL openssl old.configurePhase;
  });
  fixedWallet = wallet.overrideAttrs (old: {
    # Preserve upstream's revision stamping and all cached Haskell libraries.
    installPhase = replaceDependency originalExe exe old.installPhase;
    passthru = (old.passthru or {}) // {exePath = "${fixedWallet}/bin/cardano-wallet";};
  });
in
  assert project.pkgs.stdenv.hostPlatform.isMusl; fixedWallet
