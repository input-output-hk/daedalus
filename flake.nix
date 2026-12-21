{
  description = "The open source wallet for ada, built to grow with the Cardano blockchain";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.05";
    nixpkgs.flake = true;
    # Retain the legacy Yarn v1 cache tooling while using current runtime packages.
    yarn2nix-moretea.url = "github:nixos/nixpkgs/a4bf06618f0b5ee50f14ed8f0da77d34ecc19160";
    yarn2nix-moretea.flake = false;
    flake-parts.url = "github:hercules-ci/flake-parts";
    flake-parts.inputs.nixpkgs-lib.follows = "nixpkgs";
    crane.url = "github:ipetkov/crane";
    fenix.url = "github:nix-community/fenix";
    fenix.inputs.nixpkgs.follows = "nixpkgs";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    treefmt-nix.inputs.nixpkgs.follows = "nixpkgs";
    cardano-wallet.url = "github:cardano-foundation/cardano-wallet/e0c5ba1763d34d3ca021c242925aec3394f17317";
    cardano-wallet.flake = false; # otherwise, +10k quadratic dependencies in flake.lock…
    cardano-wallet-cip30.url = "github:se7en-labs-inc/cardano-wallet?ref=integration/20261216-1";
    cardano-wallet-cip30.flake = false;
    cardano-wallet-repairs.url = "github:se7en-labs-inc/cardano-wallet?ref=repairs/20261216-1";
    cardano-wallet-repairs.flake = false;
    cardano-node.url = "github:IntersectMBO/cardano-node/11.2.4";
    cardano-node.flake = false;
    cardano-playground.url = "github:input-output-hk/cardano-playground/node-11.1.3-config";
    cardano-playground.flake = false; # otherwise, +9k dependencies in flake.lock…
    cardano-shell.url = "github:input-output-hk/cardano-shell/79f48aa3aa8007a1597cbedc22031eab1f05decd";
    cardano-shell.flake = false;
    # switch to a release as soon as mac fixes are included
    mithril.url = "github:input-output-hk/mithril/sl/fix-mismatch-rust-versions";
    mithril.flake = true;
    mithril.inputs.nixpkgs.follows = "nixpkgs";
    tullia.url = "github:input-output-hk/tullia";
    tullia.flake = false; # otherwie, +1k dependencies in flake.lock…
    flake-compat.url = "github:input-output-hk/flake-compat";
    flake-compat.flake = false;
    nix-bundle-exe.url = "github:3noch/nix-bundle-exe";
    nix-bundle-exe.flake = false;
  };

  outputs = {
    self,
    flake-parts,
    nixpkgs,
    ...
  } @ inputs: let
    inherit ((import ./flake/lib/recursive-imports.nix {inherit inputs;}).flake.lib) recursiveImports;
    supportedSystems = ["x86_64-linux" "x86_64-darwin" "aarch64-darwin"];
    inherit (nixpkgs) lib;
    installerClusters = let
      readClustersFile = fileName: let
        unique = builtins.foldl' (acc: e:
          if builtins.elem e acc
          then acc
          else acc ++ [e]) [];
      in
        unique (
          builtins.map builtins.unsafeDiscardStringContext (
            builtins.filter (el: builtins.isString el && el != "") (
              builtins.split "[ \n\r\t]+" (
                builtins.readFile fileName
              )
            )
          )
        );
    in
      readClustersFile (inputs.self + "/installer-clusters.cfg");
  in
    flake-parts.lib.mkFlake {inherit inputs;} {
      imports =
        recursiveImports [
          ./flake
          ./perSystem
        ]
        ++ [
          inputs.treefmt-nix.flakeModule
        ];
      systems = supportedSystems;

      flake = {
        # Compatibility with older Nix
        defaultPackage = __mapAttrs (_: a: a.default) self.outputs.packages;
        devShell = __mapAttrs (_: a: a.default) self.outputs.devShells;

        # Hydra jobs
        hydraJobs = let
          pkgs = inputs.nixpkgs.legacyPackages.x86_64-linux;
          # Inspect attribute names only; forcing job values here duplicates
          # their evaluation in a single GC-disabled nix-eval-jobs worker.
          jobNames = prefix: jobs: map (name: "${prefix}.${name}") (builtins.attrNames jobs);
          systemJobNames = prefix: jobs:
            lib.concatMap (system: jobNames "${prefix}.${system}" jobs.${system}) (builtins.attrNames jobs);

          # Experimental networks whose entries ask for Hydra builds. Each gets
          # a job set under `experimental-networks`, which none of the other
          # jobs reads, so the network's pinned sources are fetched for its own
          # jobs alone, and `experimental` collects all but the Apple Silicon
          # ones.
          experimentalNetworks = builtins.fromTOML (builtins.readFile ./packaging/experimental-networks.toml);
          experimentalClusters = builtins.filter (cluster: experimentalNetworks.${cluster}.hydra) (builtins.attrNames experimentalNetworks);
          experimentalJobs = cluster: let
            on = platform: lib.optionalAttrs (builtins.elem platform experimentalNetworks.${cluster}.platforms);
            linux = output: on "x86_64-linux" {x86_64-linux = self.packages.x86_64-linux."${output}-${cluster}";};
            windows = output: on "x86_64-windows" {x86_64-windows = self.packages.x86_64-linux."${output}-x86_64-windows-${cluster}";};
          in {
            bridge = linux "daedalus-bridge" // windows "daedalus-bridge";
            installer = linux "installer" // windows "installer";
            deb-installer = linux "deb-installer";
            rpm-installer = linux "rpm-installer";
            arch-installer = linux "arch-installer";
            checks.x86_64-linux = self.packages.x86_64-linux."${cluster}-checks";
          };
          # The Apple Silicon jobs of an experimental network. Hydra builds them
          # under `experimental-networks` beside the jobs above, and no aggregate
          # names them: a named constituent that fails to evaluate fails its
          # aggregate, and Hydra then records nothing of the evaluation.
          experimentalDarwinJobs = cluster:
            lib.optionalAttrs (builtins.elem "aarch64-darwin" experimentalNetworks.${cluster}.platforms) {
              bridge.aarch64-darwin = self.packages.aarch64-darwin."daedalus-bridge-${cluster}";
              installer.aarch64-darwin = self.packages.aarch64-darwin."installer-${cluster}";
            };
        in {
          # Hydra resolves this named constituent per evaluation, ensuring
          # aggregate notifications follow the current source revision.
          gitrev = pkgs.writeText "gitrev" (self.rev or self.narHash);
          installer = {
            x86_64-linux = lib.genAttrs installerClusters (cluster: self.packages.x86_64-linux."installer-${cluster}");
            x86_64-darwin = lib.genAttrs (installerClusters ++ ["pilot"]) (cluster: self.packages.x86_64-darwin."installer-${cluster}");
            aarch64-darwin = lib.genAttrs (installerClusters ++ ["pilot"]) (cluster: self.packages.aarch64-darwin."installer-${cluster}");
            x86_64-windows = lib.genAttrs (installerClusters ++ ["pilot"]) (cluster: self.packages.x86_64-linux."installer-x86_64-windows-${cluster}");
          };
          deb-installer.x86_64-linux =
            lib.genAttrs (installerClusters ++ ["pilot"])
            (cluster: self.packages.x86_64-linux."deb-installer-${cluster}");
          rpm-installer.x86_64-linux =
            lib.genAttrs (installerClusters ++ ["pilot"])
            (cluster: self.packages.x86_64-linux."rpm-installer-${cluster}");
          arch-installer.x86_64-linux =
            lib.genAttrs (installerClusters ++ ["pilot"])
            (cluster: self.packages.x86_64-linux."arch-installer-${cluster}");
          devshell = lib.genAttrs supportedSystems (system: self.devShells.${system}.default);
          # Exposing these DLLs for easier development/debugging on Windows:
          nativeModules.x86_64-windows = self.packages.x86_64-linux.nativeModules-x86_64-windows;
          # Every system's checks, not only x86_64-linux. Pinned to one system,
          # a derivation added to `checks.aarch64-darwin` was a flake output
          # Hydra never evaluated and `required` never collected — present
          # locally, absent from CI, and silently so.
          checks = lib.genAttrs supportedSystems (system:
            self.checks.${system}
            // lib.optionalAttrs (system == "x86_64-linux") {
              pilot-windows-archive = self.packages.x86_64-linux.windows-pilot-archive-check;
            });
          # Only x86_64-linux gates a merge. The darwin checks are built and
          # reported on every commit, so a failure is visible on the pull
          # request, but a scarce or flaky mac builder does not hold up work —
          # the same posture the darwin installers already have.
          # Named constituents reuse Hydra's separately evaluated jobs. Outside
          # Hydra these aggregates do not build/check their constituents; build
          # checks.<system>.<name> or the individual installer job instead.
          required = pkgs.releaseTools.aggregate {
            name = "github-required";
            meta.description = "All jobs required to pass CI";
            constituents =
              # Full cross-built installer inspection remains nonrequired.
              jobNames "checks.x86_64-linux" self.checks.x86_64-linux
              ++ ["gitrev"];
          };
          nonrequired = pkgs.releaseTools.aggregate {
            name = "github-nonrequired";
            meta.description = "Jobs built by Hydra but not required to pass CI";
            constituents =
              systemJobNames "installer" self.hydraJobs.installer
              ++ systemJobNames "deb-installer" self.hydraJobs.deb-installer
              ++ systemJobNames "rpm-installer" self.hydraJobs.rpm-installer
              ++ systemJobNames "arch-installer" self.hydraJobs.arch-installer
              ++ ["checks.x86_64-linux.pilot-windows-archive"]
              ++ jobNames "devshell" self.hydraJobs.devshell
              ++ systemJobNames "checks" (removeAttrs self.hydraJobs.checks ["x86_64-linux"])
              ++ ["gitrev"];
          };
          experimental-networks = lib.genAttrs experimentalClusters (cluster: lib.recursiveUpdate (experimentalJobs cluster) (experimentalDarwinJobs cluster));
          # The experimental networks' jobs, apart from the Apple Silicon ones.
          # Nothing requires this aggregate, so their builds are reported
          # without holding up a merge.
          experimental = pkgs.releaseTools.aggregate {
            name = "github-experimental";
            meta.description = "Jobs of the experimental networks, built by Hydra and required by nothing";
            constituents =
              lib.concatMap (cluster: systemJobNames "experimental-networks.${cluster}" (experimentalJobs cluster)) experimentalClusters
              ++ ["gitrev"];
          };
        };
      };
    }
    // {
      inherit inputs;
    };

  nixConfig = {
    extra-substituters = ["https://cache.iog.io"];
    extra-trusted-public-keys = ["cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA="];
    allow-import-from-derivation = "true";
  };
}
