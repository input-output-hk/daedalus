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

    # 0.2 writes an empty link string past the allocation for regular files,
    # skips hidden payload files, and truncates link targets at whitespace.
    # Keep native BOM layout and the compiler's memory safety checks intact.
    bomutils = pkgs.bomutils.overrideAttrs (old: {
      postPatch =
        (old.postPatch or "")
        + ''
          substituteInPlace src/mkbom.cpp \
            --replace-fail 'strcpy( info2->linkName, node.linkName.c_str() );' \
              'if (node.linkNameLength) memcpy( info2->linkName, node.linkName.c_str(), node.linkNameLength );' \
            --replace-fail 'string name;' 'string name; string linkName;' \
            --replace-fail 'getline( ss, rest );' "getline( ss, rest ); linkName = rest.substr(rest.find_last_of('\\t') + 1);" \
            --replace-fail 'n.linkNameLength = elements[5].size() + 1;' 'n.linkNameLength = linkName.size() + 1;' \
            --replace-fail 'n.linkName = elements[5];' 'n.linkName = linkName;'
          substituteInPlace src/printnode.cpp \
            --replace-fail "dir->d_name[0] != '.'" 'string(dir->d_name) != "." && string(dir->d_name) != ".."'
        '';
    });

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
          postInstall = ''
            wrapProgram "$out/bin/drt" \
              --prefix PATH : ${lib.makeBinPath ([pkgs.gitMinimal] ++ lib.optionals pkgs.stdenv.isLinux [pkgs.osslsigncode pkgs.opensc pkgs.openssl pkgs.libarchive bomutils])} \
              ${lib.optionalString pkgs.stdenv.isLinux "--set-default WIN_PKCS11_ENGINE ${pkgs.libp11}/lib/engines/pkcs11.so"}
          '';
          # These commands run the repository integration tests. Clippy only
          # compiles test targets and must not pull Linux-only pacman into the
          # Darwin checks or the shared dependency artifacts.
          nativeCheckInputs =
            [pkgs.gitMinimal pkgs.gnupg pkgs.libarchive pkgs.dpkg pkgs.rpm pkgs.openssl bomutils]
            ++ lib.optionals pkgs.stdenv.isLinux [pkgs.pacman];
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
                pkgs.gitMinimal
                pkgs.awscli2
                pkgs.cargo-watch
                # publish-linux-repos: metadata extraction from Linux packages
                pkgs.dpkg # dpkg-deb --field  (DEB control metadata)
                pkgs.rpm # rpm --qf          (RPM header metadata)
                pkgs.libarchive # bsdtar            (Arch .PKGINFO extraction)
                bomutils
              ]
              ++ lib.optionals pkgs.stdenv.isLinux [pkgs.pacman pkgs.osslsigncode pkgs.opensc pkgs.openssl];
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
