{lib}: backendFlake: wallet: let
  project = backendFlake.legacyPackages.x86_64-linux.projectCross.musl64;
  originalOpenSSL = project.pkgs.openssl;
  openssl = originalOpenSSL.overrideAttrs (old: {
    # AF_ALG needs kernel crypto modules unavailable on the Hydra builder.
    # Keep runtime code and every other OpenSSL test enabled.
    makeFlags = (old.makeFlags or []) ++ ["TESTS=-test_afalg"];
  });
  originalExe = project.hsPkgs.cardano-wallet-application.components.exes.cardano-wallet;

  replaceDependency = import ../replace-build-reference.nix {inherit lib;};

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
