# Rust `drt` (Daedalus release tool) — crane-based build.
#
# This file is picked up automatically by the flake's recursiveImports scan.
# It adds:
#   devShells.release-cli — Rust toolchain + release tools (use this for
#                           release-cli development; isolated from the main
#                           Daedalus devShell so neither breaks the other)
#   devShells.ops         — minimal shell: just drt + gpg, no Yarn/Node
#   packages.drt          — the release-cli binary  \  only once
#   checks.drt-clippy     — workspace clippy          |  Cargo.lock
#   checks.drt-fmt        — rustfmt check            /   exists
{inputs, ...}: {
  perSystem = {
    inputs',
    config,
    lib,
    pkgs,
    ...
  }: let
    toolchain = with inputs'.fenix.packages;
      combine [
        stable.rustc
        stable.cargo
        stable.clippy
        stable.rustfmt
        stable.rust-analyzer
      ];

    craneLib = (inputs.crane.mkLib pkgs).overrideToolchain toolchain;

    cargoLockExists = builtins.pathExists ./../release-cli/Cargo.lock;

    # ── crane build (only when Cargo.lock is present) ────────────────────────
    drtBuild = lib.optionalAttrs cargoLockExists (let
      src = lib.fileset.toSource {
        root = ./../release-cli;
        fileset = lib.fileset.unions [
          ./../release-cli/Cargo.toml
          ./../release-cli/Cargo.lock
          ./../release-cli/src
          ./../release-cli/tests
        ];
      };
      commonArgs = {
        inherit src;
        strictDeps = true;
        pname = "drt";
        version = "0.1.0";
      };
      cargoArtifacts = craneLib.buildDepsOnly commonArgs;
    in {
      packages.drt = craneLib.buildPackage (commonArgs
        // {
          inherit cargoArtifacts;
          # Only package tests need this fixture; keep it out of buildDepsOnly
          # so builder edits do not invalidate the Rust dependency cache.
          DRT_WINDOWS_BUILDER_SOURCE = ./../flake/lib/builders/windows.nix;
          nativeBuildInputs = [pkgs.makeWrapper];
          postInstall = lib.optionalString pkgs.stdenv.isLinux ''
            wrapProgram "$out/bin/drt" \
              --prefix PATH : ${lib.makeBinPath [pkgs.osslsigncode pkgs.opensc pkgs.openssl pkgs.libarchive pkgs.bomutils]} \
              --set-default WIN_PKCS11_ENGINE ${pkgs.libp11}/lib/engines/pkcs11.so
          '';
          # These commands run the repository integration tests. Clippy only
          # compiles test targets and must not pull Linux-only pacman into the
          # Darwin checks or the shared dependency artifacts.
          nativeCheckInputs =
            [pkgs.gnupg pkgs.libarchive pkgs.dpkg pkgs.rpm]
            ++ lib.optionals pkgs.stdenv.isLinux [pkgs.pacman pkgs.bomutils];
          meta = {
            description = "Daedalus release tool — hash, sign, upload, serve";
            mainProgram = "drt";
            license = lib.licenses.asl20;
          };
        });

      checks = {
        drt-clippy = craneLib.cargoClippy (commonArgs
          // {
            inherit cargoArtifacts;
            cargoClippyExtraArgs = "--all-targets -- --deny warnings";
          });
      };
    });
  in
    drtBuild
    // {
      devShells =
        (drtBuild.devShells or {})
        // {
          release-cli = pkgs.mkShell {
            packages =
              [
                toolchain
                config.treefmt.build.wrapper
                pkgs.gnupg
                pkgs.awscli2
                pkgs.cargo-watch
                # publish-linux-repos: metadata extraction from Linux packages
                pkgs.dpkg # dpkg-deb --field  (DEB control metadata)
                pkgs.rpm # rpm --qf          (RPM header metadata)
                pkgs.libarchive # bsdtar            (Arch .PKGINFO extraction)
              ]
              ++ lib.optionals pkgs.stdenv.isLinux [pkgs.pacman pkgs.osslsigncode pkgs.opensc pkgs.openssl pkgs.bomutils];
            shellHook = ''
              ${lib.optionalString pkgs.stdenv.isLinux ''export WIN_PKCS11_ENGINE="''${WIN_PKCS11_ENGINE:-${pkgs.libp11}/lib/engines/pkcs11.so}"''}
              echo "drt release-cli devShell"
              echo "  build: cargo build --manifest-path release-cli/Cargo.toml"
              echo "  run:   cargo run --manifest-path release-cli/Cargo.toml -- --help"
            '';
          };
        };
    };
}
