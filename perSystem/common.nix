# Inlines: lib/source-lib.nix, lib/cardano-bridge.nix, lib/daedalus-config.nix, lib/common.nix
# Provides _module.args.common and _module.args.mkCommon for all perSystem modules.
{inputs, ...}: {
  perSystem = {
    pkgs,
    system,
    lib,
    ...
  }: let
    # ---------------------------------------------------------------------------
    # Inlined source-lib.nix
    # ---------------------------------------------------------------------------
    mkSourceLib = let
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
    in rec {
      installerClusters = readClustersFile (inputs.self + "/installer-clusters.cfg");

      # The networks of packaging/experimental-networks.toml, by cluster name.
      # None of them is an installer cluster.
      experimentalNetworks = builtins.fromTOML (builtins.readFile (inputs.self + "/packaging/experimental-networks.toml"));

      # The experimental clusters built for a target system.
      experimentalClustersFor = targetSystem:
        builtins.filter
        (cluster: builtins.elem targetSystem experimentalNetworks.${cluster}.platforms)
        (builtins.attrNames experimentalNetworks);

      # The application version of a cluster's build: the version of its entry
      # in the experimental networks file when it has one, otherwise the version
      # in package.json.
      versionFor = cluster:
        experimentalNetworks.${cluster}.version or (builtins.fromJSON (builtins.readFile ../package.json)).version;

      # The directory that holds a cluster's state below the cluster's own
      # state directory: none for a release network, and "<network>-<respin>"
      # for an experimental one, so that neither a reset of its network nor
      # another network under the same product opens older state.
      stateSubdirFor = cluster:
        if experimentalNetworks ? ${cluster}
        then "${experimentalNetworks.${cluster}.network}-${experimentalNetworks.${cluster}.respin}"
        else null;

      # A cluster's state directory below DAEDALUS_DIR on Linux.
      stateNameFor = cluster: let
        subdir = stateSubdirFor cluster;
      in
        if subdir == null
        then cluster
        else "${cluster}/${subdir}";

      forEach = xs: fun:
        builtins.listToAttrs
        (builtins.map (cluster: {
            name = cluster;
            value = fun cluster;
          })
          xs);

      forEachCluster = forEach installerClusters;

      # When did the project start? → `git show --no-patch --date=unix $(git rev-list --max-parents=0 HEAD)`
      daedalusEpoch = 1475675335;

      buildRev =
        if inputs.self ? shortRev
        then inputs.self.rev
        else "0000000000000000000000000000000000000000";
      buildRevShort =
        if inputs.self ? shortRev
        then builtins.substring 0 9 buildRev
        else if inputs.self ? dirtyShortRev
        then inputs.self.dirtyShortRev
        else "dirty";
      buildCounter =
        if inputs.self ? rev && inputs.self ? lastModified
        then (inputs.self.lastModified - daedalusEpoch) / (60 * 60)
        else 0;
    };

    # ---------------------------------------------------------------------------
    # mkCommon factory: takes a targetSystem string, returns the common attrset.
    # pkgs is always the host (build) pkgs; targetSystem controls which binaries
    # are selected from the upstream flakes.
    # ---------------------------------------------------------------------------
    mkCommon = targetSystem: let
      sourceLib = mkSourceLib;
      installerProducts = import ../packaging/installer-products.nix;

      flakeLock = builtins.fromJSON (builtins.readFile (inputs.self + "/flake.lock"));

      flake-compat = import inputs.flake-compat;

      # A GitHub revision pinned in packaging/experimental-networks.toml, as
      # flake-compat takes a source: the unpacked archive and its revision.
      # flake-compat keeps a source given with an outPath as it is, so the
      # flake's `self.rev` is the pinned revision.
      fetchPinned = pin: {
        outPath = builtins.fetchTarball {
          url = "https://github.com/${pin.owner}/${pin.repo}/archive/${pin.rev}.tar.gz";
          inherit (pin) sha256;
        };
        inherit (pin) rev;
      };

      walletBackends = let
        fixMuslWallet = import ../packaging/linux/wallet-musl.nix {inherit lib;};
        fixDarwinWallet = import ../packaging/darwin/wallet.nix {inherit lib;};
        mkBackend = input: rec {
          flake = (flake-compat {src = input;}).defaultNix;
          originalPackages =
            {
              x86_64-windows = flake.packages.x86_64-linux.windowsPackages;
              x86_64-linux = flake.packages.x86_64-linux.staticPackages;
              x86_64-darwin = flake.packages.x86_64-darwin;
              aarch64-darwin = flake.packages.aarch64-darwin;
            }.${
              targetSystem
            };
          packages =
            originalPackages
            // lib.optionalAttrs (targetSystem == "x86_64-linux") {
              cardano-wallet = fixMuslWallet flake originalPackages.cardano-wallet;
            }
            // lib.optionalAttrs (lib.hasSuffix "-darwin" targetSystem) {
              cardano-wallet = fixDarwinWallet flake targetSystem originalPackages.cardano-wallet;
            };
          sourceRevision = input.rev;
          version = packages.cardano-wallet.version + "-" + builtins.substring 0 9 sourceRevision;
        };
      in {
        upstream = mkBackend inputs.cardano-wallet;
        cip30 = mkBackend inputs.cardano-wallet-cip30;
        repairs = mkBackend inputs.cardano-wallet-repairs;
        # The wallet each experimental network pins, by cluster.
        experimental =
          lib.mapAttrs (_: network: mkBackend (fetchPinned network.wallet))
          sourceLib.experimentalNetworks;
      };

      cip30PackageClusters = ["preprod" "preview" "mainnet-flight"];

      walletBackendForCluster = cluster:
        if sourceLib.experimentalNetworks ? ${cluster}
        then walletBackends.experimental.${cluster}
        else if !(builtins.elem cluster sourceLib.installerClusters)
        then throw "Unsupported Daedalus wallet cluster: ${cluster}"
        else if builtins.elem cluster cip30PackageClusters
        then walletBackends.cip30
        else walletBackends.repairs;

      nodeFlake =
        (flake-compat {
          src = inputs.cardano-node;
        }).defaultNix;

      nodePackagesOf = flake:
        {
          x86_64-windows = flake.legacyPackages.x86_64-linux.hydraJobs.windows; # a bug in ${cardano-node}/flake.nix
          x86_64-linux = flake.hydraJobs.x86_64-linux.musl;
          x86_64-darwin = flake.packages.x86_64-darwin;
          aarch64-darwin = flake.packages.aarch64-darwin;
        }.${
          targetSystem
        };

      nodePackages = nodePackagesOf nodeFlake;

      # The node each experimental network pins, by cluster, selected for the
      # target as the release node is.
      experimentalNodes =
        lib.mapAttrs (_: network: let
          flake = (flake-compat {src = fetchPinned network.node;}).defaultNix;
        in {
          inherit flake;
          inherit (network.node) rev;
          packages = nodePackagesOf flake;
        })
        sourceLib.experimentalNetworks;

      nodeForCluster = cluster:
        if experimentalNodes ? ${cluster}
        then experimentalNodes.${cluster}
        else {
          flake = nodeFlake;
          inherit (nodeFlake) rev;
          packages = nodePackages;
        };

      mithrilPackages = {
        x86_64-windows = inputs.mithril.packages.x86_64-linux.mithril-client-cli-windows;
        x86_64-linux = inputs.mithril.packages.x86_64-linux.mithril-client-cli;
        x86_64-darwin = inputs.mithril.packages.x86_64-darwin.mithril-client-cli;
        aarch64-darwin = inputs.mithril.packages.aarch64-darwin.mithril-client-cli;
      };

      # cardano-watchdog: locally-built Rust process supervisor.
      cardano-watchdog = let
        cargoLockExists = builtins.pathExists ../watchdog/Cargo.lock;
        isWindows = targetSystem == "x86_64-windows";
        isLinux = pkgs.stdenv.hostPlatform.isLinux;
        src = pkgs.lib.fileset.toSource {
          root = ../watchdog;
          fileset = pkgs.lib.fileset.unions [
            ../watchdog/Cargo.toml
            ../watchdog/Cargo.lock
            # The Linux and macOS builds run the unit tests, and one in
            # src/supervisor.rs reads this node output with include_str!.
            ../watchdog/tests/fixtures/node_immutable_file_missing.txt
            ../watchdog/src
            # The Linux and macOS builds run the unit tests, and those in
            # src/wallet_db.rs read these SQL fixtures with include_str!.
            ../watchdog/tests/fixtures/wallet_db
          ];
        };
        fenixPkgs = inputs.fenix.packages.${pkgs.stdenv.hostPlatform.system};
      in
        if !cargoLockExists
        then null
        else if isWindows
        then
          # Cross-compile to x86_64-pc-windows-gnu (mingw) from Linux, same as mithril-client.
          let
            mingwToolchain = fenixPkgs.combine [
              fenixPkgs.stable.cargo
              fenixPkgs.stable.rustc
              fenixPkgs.targets.x86_64-pc-windows-gnu.stable.rust-std
            ];
            craneLib = (inputs.crane.mkLib pkgs).overrideToolchain mingwToolchain;
            mingwW64 = pkgs.pkgsCross.mingwW64;
          in
            craneLib.buildPackage {
              inherit src;
              pname = "cardano-watchdog";
              version = "0.1.0";
              strictDeps = true;
              CARGO_BUILD_TARGET = "x86_64-pc-windows-gnu";
              CARGO_TARGET_X86_64_PC_WINDOWS_GNU_LINKER = "${mingwW64.stdenv.cc}/bin/${mingwW64.stdenv.cc.targetPrefix}cc";
              CARGO_TARGET_X86_64_PC_WINDOWS_GNU_RUSTFLAGS = "-L ${mingwW64.windows.pthreads}/lib";
              CC_x86_64_pc_windows_gnu = "${mingwW64.stdenv.cc}/bin/${mingwW64.stdenv.cc.targetPrefix}cc";
              NASM = "${pkgs.nasm}/bin/nasm";
              depsBuildBuild = [mingwW64.stdenv.cc pkgs.nasm];
              cargoExtraArgs = "--bin cardano-watchdog";
              doCheck = false;
            }
        else if isLinux
        then
          # Build a fully static musl binary so nix-bundle-exe doesn't need to trace
          # and bundle glibc, libgcc_s, etc.
          let
            muslToolchain = fenixPkgs.combine [
              fenixPkgs.stable.cargo
              fenixPkgs.stable.rustc
              fenixPkgs.targets.x86_64-unknown-linux-musl.stable.rust-std
            ];
            craneLib = (inputs.crane.mkLib pkgs).overrideToolchain muslToolchain;
          in
            craneLib.buildPackage {
              inherit src;
              pname = "cardano-watchdog";
              version = "0.1.0";
              strictDeps = true;
              CARGO_BUILD_TARGET = "x86_64-unknown-linux-musl";
              CARGO_TARGET_X86_64_UNKNOWN_LINUX_MUSL_LINKER = "${pkgs.pkgsStatic.stdenv.cc}/bin/${pkgs.pkgsStatic.stdenv.cc.targetPrefix}cc";
              # C sources, such as the SQLite that rusqlite bundles, are compiled
              # against musl's headers. Compiled against glibc's, they call
              # symbols the static musl libc does not have (open64, fcntl64).
              CC_x86_64_unknown_linux_musl = "${pkgs.pkgsStatic.stdenv.cc}/bin/${pkgs.pkgsStatic.stdenv.cc.targetPrefix}cc";
              cargoExtraArgs = "--bin cardano-watchdog";
            }
        else let
          toolchain = fenixPkgs.stable.toolchain;
          craneLib = (inputs.crane.mkLib pkgs).overrideToolchain toolchain;
        in
          craneLib.buildPackage {
            inherit src;
            pname = "cardano-watchdog";
            version = "0.1.0";
            strictDeps = true;
            cargoExtraArgs = "--bin cardano-watchdog";
          };

      inherit (walletBackends.upstream.packages) cardano-address;
      inherit (nodePackages) cardano-node cardano-cli snapshot-converter;
      mithril-client = mithrilPackages.${targetSystem};

      cardano-shell =
        (flake-compat {
          src = inputs.cardano-shell;
        }).defaultNix;

      cardano-launcher = cardano-shell.hydraJobs.cardano-launcher.${targetSystem};

      # ---------------------------------------------------------------------------
      # Inlined cardano-bridge.nix as a function
      # ---------------------------------------------------------------------------
      mkDaedalusBridge = {
        cluster,
        target ? targetSystem,
        ...
      }: let
        backend = walletBackendForCluster cluster;
        cardano-wallet = backend.packages.cardano-wallet;
        inherit ((nodeForCluster cluster).packages) cardano-node cardano-cli snapshot-converter;
      in
        pkgs.runCommandCC "daedalus-cardano-bridge" {
          passthru = {
            node-version = cardano-node.passthru.identifier.version;
            wallet-version = cardano-wallet.version;
            wallet-source-revision = backend.sourceRevision;
          };
        } ''
          mkdir -pv $out/bin
          cd $out/bin
          echo ${cardano-wallet.version} > $out/version
          copy_glob() {
            local label="$1"
            local pattern="$2"
            set -- $pattern
            if [ "$1" != "$pattern" ]; then
              cp -f "$@" . || true
            else
              echo "WARNING: Missing binaries for ''${label} (''${pattern})"
            fi
          }
          copy_glob "cardano-wallet" "${cardano-wallet}/bin/*"
          copy_glob "cardano-address" "${cardano-address}/bin/cardano-address*"
          copy_glob "cardano-launcher" "${cardano-launcher}/bin/*"
          copy_glob "cardano-node" "${cardano-node}/bin/*"
          copy_glob "cardano-cli" "${cardano-cli}/bin/cardano-cli*"
          copy_glob "snapshot-converter" "${snapshot-converter}/bin/snapshot-converter*"
          copy_glob "mithril-client" "${mithril-client}/bin/mithril-client*"
          ${lib.optionalString (cardano-watchdog != null) ''
            copy_glob "cardano-watchdog" "${cardano-watchdog}/bin/cardano-watchdog*"
          ''}
          ${lib.optionalString (target == "x86_64-windows") ''
            # Upstream mithril package can emit a binary named `mithril-client`
            # even for Windows cross builds; NSIS/runtime expect `mithril-client.exe`.
            if [ -f mithril-client ] && [ ! -f mithril-client.exe ]; then
              cp -f mithril-client mithril-client.exe
            fi
          ''}
          ${lib.optionalString (target == "aarch64-darwin") ''
            chmod +w -R .
            for x in cardano-address cardano-node cardano-launcher cardano-cli cardano-wallet mithril-client snapshot-converter; do
              ${pkgs.darwin.sigtool}/bin/codesign --force -s - $x
            done
          ''}
        '';

      # The clusters this target builds configurations and bridges for.
      targetClusters = sourceLib.installerClusters ++ sourceLib.experimentalClustersFor targetSystem;

      daedalus-bridge =
        pkgs.lib.genAttrs targetClusters (cluster:
          mkDaedalusBridge {inherit cluster;});

      cardanoNodeVersion = cardano-node.identifier.version + "-" + builtins.substring 0 9 nodeFlake.rev;
      cardanoNodeVersionFor = cluster: let
        node = nodeForCluster cluster;
      in
        node.packages.cardano-node.identifier.version + "-" + builtins.substring 0 9 node.rev;
      cardanoWalletVersion = cluster: (walletBackendForCluster cluster).version;

      # ---------------------------------------------------------------------------
      # Inlined daedalus-config.nix as a function
      # ---------------------------------------------------------------------------
      mkDaedalusConfigsImpl = {
        devShell ? false,
        cluster,
        product ? null,
      }: let
        network = cluster;
        os =
          {
            x86_64-windows = "windows";
            x86_64-linux = "linux";
            x86_64-darwin = "macos64";
            aarch64-darwin = "macos64-arm";
          }.${
            targetSystem
          };

        # The experimental network this cluster is, or null.
        experimental = sourceLib.experimentalNetworks.${network} or null;

        clustersAvailable =
          rec {
            mainnet = fromCardanoPlayground "mainnet";
            "mainnet-flight" = mainnet;
            shelley_qa = fromCardanoPlayground "shelley_qa";
            vasil_dev = fromCardanoPlayground "vasil-dev";
            preprod = fromCardanoPlayground "preprod";
            preview = fromCardanoPlayground "preview";
          }
          # An experimental network's configuration is in the repository, at
          # the path its entry names. It has no token metadata server.
          // lib.mapAttrs (cluster: entry:
            fromConfigDir {
              envName = cluster;
              originalFiles = builtins.path {
                name = "daedalus-config-${cluster}";
                path = inputs.self + "/${entry.config.path}";
              };
            })
          sourceLib.experimentalNetworks;

        smashServers = {
          mainnet = "https://smash.cardano-mainnet.iohk.io";
          preprod = "https://preprod-smash.world.dev.cardano.org";
          preview = "https://preview-smash.world.dev.cardano.org";
        };

        tokenMetadataServers = {
          mainnet = "https://tokens.cardano.org";
          preprod = "https://metadata.world.dev.cardano.org";
          preview = "https://metadata.world.dev.cardano.org";
        };

        fromCardanoPlayground = envName:
          fromConfigDir {
            inherit envName;
            originalFiles = builtins.path {
              name = "cardano-playground-config-${envName}";
              path = inputs.cardano-playground + ("/docs/environments-pre/" + envName);
            };
            extraEnv = {
              metadataUrl = tokenMetadataServers.${envName};
            };
          };

        # A network's settings from the directory of its node configuration,
        # topology, peer snapshot and genesis files.
        fromConfigDir = {
          envName,
          originalFiles,
          extraEnv ? {},
        }: let
          originalNodeConfig = builtins.fromJSON (builtins.unsafeDiscardStringContext (
            builtins.readFile (originalFiles + "/config.json")
          ));

          nodeConfig =
            originalNodeConfig
            // {
              AlonzoGenesisFile = originalFiles + "/" + originalNodeConfig.AlonzoGenesisFile;
              ByronGenesisFile = originalFiles + "/" + originalNodeConfig.ByronGenesisFile;
              ShelleyGenesisFile = originalFiles + "/" + originalNodeConfig.ShelleyGenesisFile;
              minSeverity = "Info"; # XXX: Needed for sync % updates.
            }
            // (
              if originalNodeConfig ? ConwayGenesisFile
              then {
                ConwayGenesisFile = originalFiles + "/" + originalNodeConfig.ConwayGenesisFile;
              }
              else {}
            )
            // (
              if originalNodeConfig ? DijkstraGenesisFile
              then {
                DijkstraGenesisFile = originalFiles + "/" + originalNodeConfig.DijkstraGenesisFile;
              }
              else {}
            );
        in {
          cluster = envName;
          networkName = envName;
          cardanoEnv =
            {
              inherit nodeConfig;
              topologyFile = originalFiles + "/topology.json";
              peerSnapshotFile = originalFiles + "/peer-snapshot.json";
            }
            // extraEnv
            // (let
              checkpointsFile = originalFiles + "/checkpoints.json";
            in
              if builtins.pathExists checkpointsFile
              then {inherit checkpointsFile;}
              else {});
        };

        dirSep =
          if os == "windows"
          then "\\"
          else "/";
        configDir = configFilesSource: {
          linux =
            if devShell
            then configFilesSource
            else "\${ENTRYPOINT_DIR}/config${lib.optionalString (product != null) "/profiles/${network}"}";
          macos64 =
            if devShell
            then configFilesSource
            else "\${DAEDALUS_INSTALL_DIRECTORY}/../Resources";
          macos64-arm =
            if devShell
            then configFilesSource
            else "\${DAEDALUS_INSTALL_DIRECTORY}/../Resources";
          windows = "\${DAEDALUS_INSTALL_DIRECTORY}${lib.optionalString (product != null) "\\config\\profiles\\${network}"}";
        };

        mkSpacedName = network': "Daedalus ${installDirectorySuffix}";
        spacedName = mkSpacedName network;

        frontendBinPath = let
          frontendBin.linux = "daedalus-frontend";
          frontendBin.windows =
            if product == null
            then spacedName
            else installerProducts.${product}.displayName;
          frontendBin.macos64 = "Frontend";
          frontendBin.macos64-arm = "Frontend";
        in
          frontendBin.${os};

        mkBinPath = binary: let
          binDir = {
            macos64 = "\${DAEDALUS_INSTALL_DIRECTORY}";
            macos64-arm = "\${DAEDALUS_INSTALL_DIRECTORY}";
            windows = "\${DAEDALUS_INSTALL_DIRECTORY}";
          };
          binary' =
            if binary == "frontend"
            then frontendBinPath
            else binary;
        in
          if (devShell || os == "linux")
          then binary'
          else "${binDir.${os}}${dirSep}${binary'}${lib.optionalString (os == "windows") ".exe"}";

        mkConfigPath = configSrc: configPath: "${(configDir configSrc).${os}}${dirSep}${configPath}";

        envCfg = clustersAvailable.${network}.cardanoEnv;
        kind =
          if network == "local"
          then "shelley"
          else if (envCfg.nodeConfig.Protocol == "RealPBFT" || envCfg.nodeConfig.Protocol == "Byron")
          then "byron"
          else "shelley";

        installDirectorySuffix = let
          supportedNetworks =
            {
              mainnet = "Mainnet";
              "mainnet-flight" = "Flight";
              local = "Local";
              staging = "Staging";
              testnet = "Testnet";
              shelley_qa = "Shelley QA";
              alonzo_purple = "Alonzo Purple";
              vasil_dev = "Vasil-Dev";
              preprod = "Pre-Prod";
              preview = "Preview";
            }
            // lib.mapAttrs (_: entry: entry.install-suffix) sourceLib.experimentalNetworks;
          unsupported = "Unsupported";
          networkSupported = __hasAttr network supportedNetworks;
        in
          if networkSupported
          then supportedNetworks.${network}
          else unsupported;

        iconPath = let
          networkIconExists = __pathExists (../installers/icons + "/${network}");
          network' =
            if networkIconExists
            then network
            else "mainnet";
        in {
          small = ../installers/icons + "/${network'}/64x64.png";
          large = ../installers/icons + "/${network'}/1024x1024.png";
          base = ../installers/icons + "/${network'}";
        };

        # The directory below a network's state root that holds its state, or
        # null; see sourceLib.stateSubdirFor.
        stateSubdir = sourceLib.stateSubdirFor network;
        withStateSubdir = path:
          if stateSubdir == null
          then path
          else "${path}${dirSep}${stateSubdir}";

        dataDir = let
          path.linux = "\${XDG_DATA_HOME}/Daedalus/${network}";
          path.macos64 = "\${HOME}/Library/Application Support/${spacedName}";
          path.macos64-arm = "\${HOME}/Library/Application Support/${spacedName}";
          path.windows = "\${APPDATA}\\${spacedName}";
        in
          withStateSubdir path.${os};

        legacyDataDir = let
          path.linux = "\${XDG_DATA_HOME}/Daedalus/mainnet";
          path.macos64 = "\${HOME}/Library/Application Support/Daedalus";
          path.macos64-arm = "\${HOME}/Library/Application Support/Daedalus";
          path.windows = "\${APPDATA}\\Daedalus";
        in
          path.${os};

        logsPrefix = let
          path.linux = "${dataDir}/Logs";
          path.windows = "${dataDir}${dirSep}Logs";
          path.macos64 = "${dataDir}/Logs";
          path.macos64-arm = "${dataDir}/Logs";
        in
          path.${os};

        tlsConfig = {
          ca = {
            organization = "Daedalus";
            commonName = "Daedalus Self-Signed Root CA";
            expiryDays = 3650;
          };
          server = {
            organization = "Daedalus";
            commonName = "Daedalus Wallet Backend";
            expiryDays = 365;
            altDNS = [
              "localhost"
              "localhost.localdomain"
              "127.0.0.1"
              "::1"
            ];
          };
          clients = [
            {
              organization = "Daedalus";
              commonName = "Daedalus Frontend";
              expiryDays = 365;
            }
          ];
        };

        launcherLogsPrefix = "${logsPrefix}${dirSep}pub";

        defaultDaedalusConfig = {
          inherit logsPrefix launcherLogsPrefix tlsConfig;
          walletLogging = false;
          daedalusBin = mkBinPath "frontend";
          updateRunnerBin = mkBinPath "update-runner";
          updaterArgs = [];
          updaterPath = "";
          updateArchive = "";
          updateWindowsRunner = "";
          workingDir = dataDir;
          stateDir = dataDir;
          tlsPath = "${dataDir}${dirSep}tls";
          cluster =
            if __hasAttr network clustersAvailable
            then clustersAvailable.${network}.cluster
            else network;
          networkName =
            if __hasAttr network clustersAvailable
            then clustersAvailable.${network}.networkName
            else network;
          isFlight = network == "mainnet-flight";
          isStaging = envCfg.nodeConfig.RequiresNetworkMagic == "RequiresNoMagic";
          nodeImplementation = "cardano";
        };

        # Windows only: ledger peers off. On Windows a DNS lookup for a
        # ledger relay can block indefinitely, and while it does,
        # cardano-node does not shut down when asked to: it runs until it is
        # killed and leaves the ChainDB unclean, so the next start validates
        # the whole database. With ledger peers off, the only names the node
        # resolves are the bootstrap relays'. The peer snapshot serves only
        # ledger peers, so the topology stops referring to it; the file still
        # ships.
        #
        # Bootstrap peers are requested only while the ledger state is too
        # old. Once the node is caught up, and from the start when it was
        # caught up when it last stopped, root peers come from the ledger
        # and the public roots instead. The bootstrap relays are therefore
        # added as public roots too, so a caught-up node still has peers.
        #
        # Setting this to false restores the upstream topology and turns off the
        # watchdog's resolution of its names (`resolve_topology`).
        disableLedgerPeers = os == "windows";

        # The port of the node's Prometheus server, one per network so that two
        # Daedalus networks running side by side do not share it. The watchdog
        # reads the established peer count from it, and only from the node it
        # started (`node.metrics_port`). The ports are below the ranges the
        # operating systems hand out to outgoing connections (32768 on Linux,
        # 49152 on Windows and macOS), and apart from 12798, the port the
        # shipped configuration used for every network, and from 12788, the EKG
        # port of older node configurations.
        metricsPorts =
          {
            mainnet = 12831;
            "mainnet-flight" = 12832;
            preprod = 12833;
            preview = 12834;
          }
          // lib.mapAttrs (_: entry: entry.metrics-port) sourceLib.experimentalNetworks;
        metricsPort = metricsPorts.${network} or null;

        mkConfigFiles = nodeConfigFiles: daedalusConfig: installerConfig: dappRuntimeConfig: let
          isLinux = os == "linux";
          isWindows = os == "windows";

          wStateDir =
            if devShell
            then withStateSubdir "\${DAEDALUS_DEV_ROOT}/state-${network}"
            else if isLinux
            then withStateSubdir "\${DAEDALUS_DIR}/${network}"
            else dataDir;

          wSocketPath =
            if isWindows
            then "\\\\.\\pipe\\cardano-node-${network}"
            else "${wStateDir}/cardano-node.socket";

          wChainPath = "${wStateDir}${dirSep}chain";
          wWalletDbPath = "${wStateDir}${dirSep}wallets";

          wNodeBin =
            if isLinux && !devShell
            then "\${ENTRYPOINT_DIR}/libexec/cardano-node"
            else mkBinPath "cardano-node";
          wWalletBin =
            if isLinux && !devShell
            then "\${ENTRYPOINT_DIR}/libexec/cardano-wallet"
            else mkBinPath "cardano-wallet";
          wMithrilBin =
            if isLinux && !devShell
            then "\${ENTRYPOINT_DIR}/libexec/mithril-client"
            else mkBinPath "mithril-client";
          wSnapshotConverterBin =
            if isLinux && !devShell
            then "\${ENTRYPOINT_DIR}/libexec/snapshot-converter"
            else mkBinPath "snapshot-converter";

          wConfigYaml = mkConfigPath nodeConfigFiles "config.yaml";
          wTopologyYaml = mkConfigPath nodeConfigFiles "topology.yaml";
          wByronGenesisPath = mkConfigPath nodeConfigFiles "genesis-byron.json";
          wNetworkMagicArgs =
            if (envCfg.nodeConfig.RequiresNetworkMagic or "RequiresMagic") == "RequiresNoMagic"
            then ["--mainnet"]
            else ["--testnet" wByronGenesisPath];

          wElectronBin =
            if devShell
            then "electron"
            else if isLinux
            then "\${ENTRYPOINT_DIR}/libexec/daedalus-frontend"
            else mkBinPath frontendBinPath;

          wElectronArgs =
            if devShell
            then ["\${DAEDALUS_DEV_ROOT}"]
            else
              lib.optional (product != null) (
                "--user-data-dir="
                + (
                  if isLinux
                  then "\${XDG_CONFIG_HOME}/${spacedName}"
                  else dataDir
                )
              )
              ++ lib.optional (product != null && isWindows)
              "\${DAEDALUS_INSTALL_DIRECTORY}\\config\\profiles\\${network}\\frontend";

          daedalusConfigJson =
            {
              inherit
                (dappRuntimeConfig)
                cardanoWalletSourceRevision
                cip30Enabled
                dappBrowserPolicy
                dappSandboxPackageCluster
                dappNetwork
                ;
              node =
                {
                  exe = wNodeBin;
                  args = [
                    "run"
                    "--config"
                    wConfigYaml
                    "--topology"
                    wTopologyYaml
                    "--database-path"
                    wChainPath
                    "--socket-path"
                    wSocketPath
                  ];
                  state_dir = wStateDir;
                  socket_path = wSocketPath;
                }
                # Windows only, with the topology that disables ledger peers: the
                # watchdog resolves the names in it before each node start and
                # gives the node addresses for every name that resolves now or
                # has resolved before.
                // lib.optionalAttrs disableLedgerPeers {resolve_topology = true;}
                # Restart a node that has had no established peers for a sustained
                # period while a bootstrap relay is reachable. Every threshold is
                # the watchdog's default. The port is the one the node configuration
                # serves its metrics on.
                // lib.optionalAttrs (metricsPort != null) {
                  metrics_port = metricsPort;
                  peer_watch = {};
                }
                # The ledger state encoding of the node's snapshots, so the
                # watchdog's ledger snapshot check reads them as this node does.
                # Without it the check considers every node it knows.
                // lib.optionalAttrs (experimental ? node.ledger-snapshot-encoding) {
                  ledger_snapshot_encoding = experimental.node.ledger-snapshot-encoding;
                };
              wallet =
                {
                  exe = wWalletBin;
                  args =
                    [
                      "serve"
                      "--node-socket"
                      wSocketPath
                      "--database"
                      wWalletDbPath
                      "--sync-tolerance"
                      "300s"
                    ]
                    ++ wNetworkMagicArgs
                    ++ lib.optionals (daedalusConfig ? metadataUrl) [
                      "--token-metadata-server"
                      daedalusConfig.metadataUrl
                    ];
                  state_dir = wStateDir;
                  # Restart a wallet whose API stops answering while its process
                  # stays alive. Every threshold is the watchdog's default.
                  health = {};
                }
                # The format the wallet writes transactions in on a Dijkstra
                # node, from the entry's wallet table. Without the variable the
                # wallet writes Conway.
                // lib.optionalAttrs (experimental ? wallet.dijkstra-tx-format) {
                  env.CARDANO_WALLET_DIJKSTRA_TX_FORMAT = let
                    format = experimental.wallet.dijkstra-tx-format;
                  in
                    # The wallet refuses to start on any other value.
                    assert lib.assertMsg (builtins.elem format ["dijkstra" "conway"])
                    "packaging/experimental-networks.toml: [${network}.wallet] dijkstra-tx-format must be \"dijkstra\" or \"conway\", not \"${format}\""; format;
                };
              electron = {
                exe = wElectronBin;
                args = wElectronArgs;
                env =
                  {
                    DAEDALUS_STATE_DIR = wStateDir;
                    DAEDALUS_LOGS_DIR = logsPrefix;
                    DAEDALUS_CLUSTER = daedalusConfig.cluster;
                    DAEDALUS_NETWORK_NAME = daedalusConfig.networkName;
                    DAEDALUS_LEGACY_STATE_DIR = daedalusConfig.legacyStateDir;
                    DAEDALUS_IS_FLIGHT =
                      if daedalusConfig.isFlight
                      then "true"
                      else "false";
                    DAEDALUS_UPDATE_MODE =
                      if isLinux || product == "pilot"
                      then "system-package-disabled"
                      else "installer-managed";
                  }
                  // lib.optionalAttrs (!isLinux) {
                    DAEDALUS_UPDATE_RUNNER = daedalusConfig.updateRunnerBin;
                  }
                  // lib.optionalAttrs (daedalusConfig ? smashUrl) {
                    DAEDALUS_SMASH_URL = daedalusConfig.smashUrl;
                  }
                  // lib.optionalAttrs (daedalusConfig ? faucetUrl) {
                    DAEDALUS_FAUCET_URL = daedalusConfig.faucetUrl;
                  }
                  // lib.optionalAttrs (daedalusConfig ? dojoFrontendEnv) daedalusConfig.dojoFrontendEnv;
              };
            }
            // (lib.optionalAttrs (devShell || !isLinux) {
              pub_logs_dir = "${wStateDir}${dirSep}Logs${dirSep}pub";
              tls_dir = "${wStateDir}${dirSep}tls";
            })
            // (lib.optionalAttrs (daedalusConfig ? mithrilAggregatorUrl) {
              mithril = {
                mithril_bin = wMithrilBin;
                snapshot_converter_bin = wSnapshotConverterBin;
                converter_config = wConfigYaml;
                aggregator_url = daedalusConfig.mithrilAggregatorUrl;
                genesis_vkey = daedalusConfig.mithrilGenesisVkey;
                ancillary_vkey = daedalusConfig.mithrilAncillaryVkey;
                state_dir = wStateDir;
                chain_path = wChainPath;
              };
            });
        in
          pkgs.runCommand "cfg-files" {
            installerConfig = builtins.toJSON installerConfig;
            daedalusConfigJson = builtins.toJSON daedalusConfigJson;
            passAsFile = ["installerConfig" "daedalusConfigJson"];
          } ''
            mkdir $out
            cp ${nodeConfigFiles}/* $out/
            cp $installerConfigPath $out/installer-config.json
            cp $daedalusConfigJsonPath $out/daedalus-config.json
            ${lib.optionalString (envCfg.nodeConfig ? ByronGenesisFile) "cp ${envCfg.nodeConfig.ByronGenesisFile} $out/genesis-byron.json"}
            ${lib.optionalString (envCfg.nodeConfig ? ShelleyGenesisFile) "cp ${envCfg.nodeConfig.ShelleyGenesisFile} $out/genesis-shelley.json"}
            ${lib.optionalString (envCfg.nodeConfig ? AlonzoGenesisFile) "cp ${envCfg.nodeConfig.AlonzoGenesisFile} $out/genesis-alonzo.json"}
            ${lib.optionalString (envCfg.nodeConfig ? ConwayGenesisFile) "cp ${envCfg.nodeConfig.ConwayGenesisFile} $out/genesis-conway.json"}${lib.optionalString (envCfg.nodeConfig ? DijkstraGenesisFile) "\ncp ${envCfg.nodeConfig.DijkstraGenesisFile} $out/genesis-dijkstra.json"}
            # Ensure ledger is configured with lsm backend and relative path, and an
            # explicit snapshot policy: a ledger snapshot every 21600 slots (6 hours of
            # chain), taken 300 to 600 seconds after the boundary is crossed. The
            # interval is spelled SnapshotInterval, the node's own key; cardano-node
            # ignores the envelope spelling Interval in a flat configuration.
            chmod u+w $out/config.yaml
            ${lib.getExe pkgs.jq} '.LedgerDB = {Backend: "V2LSM", LSMDatabasePath: "lsm/", QueryBatchSize: 100000, Snapshots: {SnapshotInterval: 21600, MinDelay: 300, MaxDelay: 600}} | .ConsensusMode = "PraosMode"' < ${nodeConfigFiles}/config.yaml > $out/config.yaml
          '';

        mkConfigCardano = let
          filterMonitoring = config:
            if devShell
            then config
            else builtins.removeAttrs config ["hasPrometheus" "hasEKG"];
          cardanoAddressBin = mkBinPath "cardano-address";
          walletBin = mkBinPath "cardano-wallet";
          nodeBin = mkBinPath "cardano-node";
          cliBin = mkBinPath "cardano-cli";
          watchdogBin = mkBinPath "cardano-watchdog";
          mithrilBin = mkBinPath "mithril-client";
          snapshotConverterBin = mkBinPath "snapshot-converter";
          mithrilNetworkCfgs = let
            readVkey = networkDir: name:
              lib.removeSuffix "\n" (builtins.readFile
                (inputs.mithril + "/mithril-infra/configuration/${networkDir}/${name}.vkey"));
            mkNetworkCfg = networkDir: aggregatorUrl: {
              inherit aggregatorUrl;
              genesisVkey = readVkey networkDir "genesis";
              ancillaryVkey = readVkey networkDir "ancillary";
            };
          in rec {
            mainnet =
              mkNetworkCfg "release-mainnet"
              "https://aggregator.release-mainnet.api.mithril.network/aggregator";
            "mainnet-flight" = mainnet;
            preprod =
              mkNetworkCfg "release-preprod"
              "https://aggregator.release-preprod.api.mithril.network/aggregator";
            preview =
              mkNetworkCfg "pre-release-preview"
              "https://aggregator.pre-release-preview.api.mithril.network/aggregator";
          };
          # The Mithril aggregator and keys of this cluster, or null for none.
          # A release network takes its entry in mithrilNetworkCfgs. An
          # experimental network takes Mithril only from a mithril table of its
          # own, so a name it shares with that table switches nothing on.
          mithrilCfg =
            if experimental == null
            then mithrilNetworkCfgs.${network} or null
            else if experimental ? mithril
            then {
              aggregatorUrl = experimental.mithril.aggregator-url;
              genesisVkey = experimental.mithril.genesis-vkey;
              ancillaryVkey = experimental.mithril.ancillary-vkey;
            }
            else null;
          withMetricsPort = config:
            if metricsPort == null || !(config ? TraceOptions) || !((config.TraceOptions."" or {}) ? backends)
            then config
            else
              config
              // {
                TraceOptions =
                  config.TraceOptions
                  // {
                    "" =
                      config.TraceOptions.""
                      // {
                        backends =
                          map
                          (backend:
                            if lib.hasPrefix "PrometheusSimple" backend
                            then "PrometheusSimple suffix 127.0.0.1 ${toString metricsPort}"
                            else backend)
                          config.TraceOptions."".backends;
                      };
                  };
              };
          nodeConfig = let
            nodeConfigAttrs =
              if (null == null)
              then envCfg.nodeConfig
              else __fromJSON (__readFile null);
          in
            builtins.toJSON (filterMonitoring (withMetricsPort nodeConfigAttrs
              // {
                # cardano-node defaults this to the machine host name, which it
                # writes to stdout in the console code page and crashes on when
                # the name has characters outside it. The watchdog sets
                # TRACE_DISPATCHER_LOGGING_HOSTNAME to the same value for the
                # host field on each trace line.
                TraceOptionNodeName = "daedalus";
              }
              // (lib.optionalAttrs (!devShell || network == "local") ({
                  ByronGenesisFile = "genesis-byron.json";
                  ShelleyGenesisFile = "genesis-shelley.json";
                  AlonzoGenesisFile = "genesis-alonzo.json";
                }
                // (
                  if nodeConfigAttrs ? ConwayGenesisFile
                  then {
                    ConwayGenesisFile = "genesis-conway.json";
                  }
                  else {}
                )
                // (
                  if nodeConfigAttrs ? DijkstraGenesisFile
                  then {
                    DijkstraGenesisFile = "genesis-dijkstra.json";
                  }
                  else {}
                )))));
          genesisFile = envCfg.nodeConfig.ByronGenesisFile;
          topologyFile =
            if envCfg ? topologyFile
            then envCfg.topologyFile
            else throw "no topologyFile in envCfg";
          nodeConfigFiles =
            pkgs.runCommand "node-cfg-files" {
              inherit nodeConfig topologyFile;
              passAsFile = ["nodeConfig"];
            } ''
              mkdir $out
              cp ${genesisFile} $out/genesis.json
              cp $nodeConfigPath $out/config.yaml
              ${
                if disableLedgerPeers
                then ''
                  ${lib.getExe pkgs.jq} '
                    .useLedgerAfterSlot = -1
                    | del(.peerSnapshotFile)
                    | .publicRoots = (.publicRoots // [])
                        + [{accessPoints: .bootstrapPeers, advertise: false}]
                  ' < $topologyFile > $out/topology.yaml
                ''
                else ''
                  cp $topologyFile $out/topology.yaml
                ''
              }
              ${lib.optionalString (envCfg ? peerSnapshotFile) ''
                cp ${envCfg.peerSnapshotFile} $out/peer-snapshot.json
              ''}
              ${lib.optionalString (envCfg ? checkpointsFile) ''
                cp ${envCfg.checkpointsFile} $out/checkpoints.json
              ''}
            '';

          legacyStateDir =
            if (network == "mainnet-flight") || (network == "mainnet")
            then legacyDataDir
            else dataDir;

          legacyWalletDB = let
            path.linux = "Wallet";
            path.macos64 = "Wallet-1.0";
            path.macos64-arm = "Wallet-1.0";
            path.windows = "Wallet-1.0";
          in
            path.${os};

          legacySecretKey = let
            path.linux = "Secrets${dirSep}secret.key";
            path.macos64 = "Secrets-1.0${dirSep}secret.key";
            path.macos64-arm = "Secrets-1.0${dirSep}secret.key";
            path.windows = "Secrets-1.0${dirSep}secret.key";
          in
            path.${os};

          daedalusConfig =
            defaultDaedalusConfig
            // {
              inherit
                nodeBin
                cliBin
                walletBin
                watchdogBin
                cardanoAddressBin
                legacyStateDir
                legacyWalletDB
                legacySecretKey
                ;
              wipeChain = false;
              mithrilPartialSyncEnabled = true;
              mithrilPartialSyncThresholdImmutables = 20;
              syncTolerance = "300s";
              nodeConfig = {
                inherit kind;
                configurationDir = "";
                network = {
                  configFile = mkConfigPath nodeConfigFiles "config.yaml";
                  genesisFile = mkConfigPath nodeConfigFiles "genesis.json";
                  topologyFile = mkConfigPath nodeConfigFiles "topology.yaml";
                };
              };
            }
            // (lib.optionalAttrs (envCfg ? metadataUrl) {
              metadataUrl = envCfg.metadataUrl;
            })
            // (lib.optionalAttrs (__hasAttr network smashServers) {
              smashUrl = smashServers.${network};
            })
            // (lib.optionalAttrs (experimental ? faucet) {
              faucetUrl = experimental.faucet;
            })
            // (lib.optionalAttrs (network == "dojo") {
              # What only a Dojo build gives the frontend: that it is one, the
              # network it runs and the newsfeed host, from the entry. No other
              # cluster has the attribute, so no other launcher or package text
              # mentions it.
              dojoFrontendEnv =
                {
                  DAEDALUS_IS_DOJO = "true";
                  DAEDALUS_DOJO_NETWORK_NAME = experimental.network;
                  DAEDALUS_DOJO_NETWORK_MAGIC = toString experimental.network-magic;
                  DAEDALUS_DOJO_RESPIN = experimental.respin;
                }
                // (lib.optionalAttrs (experimental ? newsfeed-url) {
                  # The feed and the feed's hash are separate variables, so the
                  # application can read them from different hosts.
                  DAEDALUS_NEWS_URL = experimental.newsfeed-url;
                  DAEDALUS_NEWS_HASH_URL = experimental.newsfeed-url;
                });
            })
            // (lib.optionalAttrs (mithrilCfg != null) {
              inherit mithrilBin snapshotConverterBin;
              mithrilAggregatorUrl = mithrilCfg.aggregatorUrl;
              mithrilGenesisVkey = mithrilCfg.genesisVkey;
              mithrilAncillaryVkey = mithrilCfg.ancillaryVkey;
              mithrilConverterConfig = mkConfigPath nodeConfigFiles "config.yaml";
            });
          dappRuntimeConfig = {
            cardanoWalletSourceRevision = (walletBackendForCluster cluster).sourceRevision;
            cip30Enabled = builtins.elem cluster cip30PackageClusters;
            dappBrowserPolicy = {
              revision = 1;
              globalEnabled = dappRuntimeConfig.cip30Enabled;
              preferredCatalogEnabled = dappRuntimeConfig.cip30Enabled;
              diagnosticsEnabled = dappRuntimeConfig.cip30Enabled;
              cip104Revision =
                if dappRuntimeConfig.cip30Enabled
                then 1
                else 0;
              cip142Revision = 0;
              hardwareConnectorEnabled = dappRuntimeConfig.cip30Enabled;
            };
            dappSandboxPackageCluster = cluster;
            dappNetwork = {
              cluster = daedalusConfig.cluster;
              genesisFile = "genesis.json";
              genesisHash =
                if envCfg.nodeConfig ? ByronGenesisHash
                then envCfg.nodeConfig.ByronGenesisHash
                else builtins.hashFile "sha256" envCfg.nodeConfig.ByronGenesisFile;
            };
          };

          installerConfig =
            {
              installDirectory =
                if os == "linux"
                then "Daedalus/${network}"
                else spacedName;
              inherit spacedName iconPath;
              uglyName = "daedalus";
              macPackageName = "Daedalus${network}";
              dataDir = dataDir;
              installerWinBinaries = [
                "cardano-watchdog.exe"
                "cardano-node.exe"
                "cardano-wallet.exe"
                "cardano-cli.exe"
                "cardano-address.exe"
              ];
            }
            # The directory below APPDATA that the Windows installer prepares for
            # the state, where it is not the install directory.
            // lib.optionalAttrs (os == "windows" && stateSubdir != null) {
              stateDirectory = "${spacedName}\\${stateSubdir}";
            };
        in {
          inherit nodeConfigFiles daedalusConfig installerConfig;
          inherit
            (dappRuntimeConfig)
            cardanoWalletSourceRevision
            cip30Enabled
            dappBrowserPolicy
            dappSandboxPackageCluster
            dappNetwork
            ;
          configFiles = mkConfigFiles nodeConfigFiles daedalusConfig installerConfig dappRuntimeConfig;
        };
      in
        mkConfigCardano;

      mkDaedalusConfigs = {
        devShell ? false,
        cluster,
        product ? null,
      }:
        assert lib.assertMsg
        (product == null || (builtins.hasAttr product installerProducts && builtins.elem cluster installerProducts.${product}.profiles))
        "Unsupported Daedalus installer product/profile combination";
          mkDaedalusConfigsImpl {inherit devShell cluster product;};

      daedalusConfigs = pkgs.lib.genAttrs targetClusters (cluster:
        mkDaedalusConfigs {
          devShell = false;
          inherit cluster;
        });

      originalPackageJson = builtins.fromJSON (builtins.readFile ../package.json);

      nodejs = let
        base = pkgs.nodejs_26;
      in
        if !(pkgs.lib.hasInfix "-darwin" targetSystem)
        then base
        else
          base.overrideAttrs (drv: {
            patches = pkgs.lib.filter (patch:
              !(
                pkgs.lib.hasInfix "bypass-xcodebuild" patch
                || pkgs.lib.hasInfix "bypass-darwin-xcrun" patch
              ))
            (drv.patches or []);
          });

      yarn = (pkgs.yarn.override {inherit nodejs;}).overrideAttrs (drv: {
        postFixup =
          (drv.postFixup or "")
          + ''
            sed -r 's,#!/bin/sh,#!${pkgs.bash}/bin/sh,g' -i $out/libexec/yarn/lib/cli.js
          '';
      });

      yarn2nix = import "${inputs.yarn2nix-moretea}/pkgs/development/tools/yarn2nix-moretea" {
        inherit pkgs;
        inherit nodejs yarn;
        allowAliases = true;
      };

      srcLockfiles = pkgs.lib.cleanSourceWith {
        src = inputs.self;
        name = "daedalus-lockfiles";
        filter = name: _type: let b = baseNameOf (toString name); in (b == "package.json" || b == "yarn.lock" || b == "patches" || pkgs.lib.hasInfix "/patches/" (toString name));
      };

      srcWithoutNix = pkgs.lib.cleanSourceWith {
        src = inputs.self;
        filter = name: type: let
          baseName = baseNameOf (toString name);
          relPath = pkgs.lib.removePrefix (toString inputs.self + "/") (toString name);
        in
          !(type
            == "regular"
            && (
              pkgs.lib.hasInfix "-source/nix/" name
              || pkgs.lib.hasSuffix ".nix" name
              || pkgs.lib.hasSuffix ".hs" name
              || pkgs.lib.hasSuffix ".cabal" name
            ))
          && !(type
            == "directory"
            && (
              baseName
              == ".direnv"
              || baseName == ".agent"
              || baseName == ".specify"
              || relPath == "specs"
              || baseName == "node_modules"
              || baseName == "dist"
              || baseName == "release"
              || baseName == ".git"
              || baseName == "watchdog"
            ))
          && !(baseName == ".claude" || baseName == ".opencode")
          && !(baseName == ".envrc")
          && !(pkgs.lib.hasSuffix ".md" name && type == "regular" && !(pkgs.lib.hasInfix "/terms-of-use/" name));
      };

      offlineCache = yarn2nix.importOfflineCache (yarn2nix.mkYarnNix {
        yarnLock = srcLockfiles + "/yarn.lock";
      });

      nodegypInstallVersion =
        (pkgs.lib.importJSON "${nodejs}/lib/node_modules/npm/node_modules/node-gyp/package.json").installVersion;

      nodeGyp = pkgs.writeShellScriptBin "node-gyp" ''
        exec ${nodejs}/bin/node ${nodejs}/lib/node_modules/npm/node_modules/node-gyp/bin/node-gyp.js "$@"
      '';

      setupCacheAndGypDirs = ''
        # Dependency install scripts invoke node-gyp directly through PATH.
        export PATH=${nodeGyp}/bin:$PATH

        # XXX: `HOME` (for various caches) cannot be under our source root, that confuses `electron-packager`:
        export HOME=$(realpath $NIX_BUILD_TOP/home)
        mkdir -p $HOME

        # Do not look up in the registry, but in the offline cache, cf. <https://classic.yarnpkg.com/en/docs/yarnrc>:
        echo '"--offline" true' >>$HOME/.yarnrc
        echo '"--frozen-lockfile" true' >>$HOME/.yarnrc
        yarn config set yarn-offline-mirror ${offlineCache}

        # Don't try to download prebuilded packages (with prebuild-install):
        export npm_config_build_from_source=true
        ( echo 'buildFromSource=true' ; echo 'compile=true' ; ) >$HOME/.prebuild-installrc

        # Skip electron binary download in install scripts (we use the selected Electron package instead):
        export ELECTRON_SKIP_BINARY_DOWNLOAD=1

        ${pkgs.lib.concatMapStringsSep "\n" (cacheDir: ''

            # Node.js headers for building native `*.node` extensions with node-gyp:
            mkdir -p ${cacheDir}/node-gyp/${nodejs.version}
            echo ${toString nodegypInstallVersion} > ${cacheDir}/node-gyp/${nodejs.version}/installVersion
            ln -sf ${nodejs}/include ${cacheDir}/node-gyp/${nodejs.version}

          '') [
            "$HOME/.cache" # Linux, Windows (cross-compiled)
            "$HOME/Library/Caches" # Darwin
          ]}

        mkdir -p $HOME/.electron-gyp/
        ln -sf ${commonSources.electronHeaders} $HOME/.electron-gyp/${electronVersion}

        # These are sometimes useful:
        #
        # npm config set loglevel verbose
        # echo '"--verbose" true' >>$HOME/.yarnrc
        # export NODE_OPTIONS='--trace-warnings'
        # export DEBUG='*'
        # export DEBUG='node-gyp @electron/get:* electron-rebuild'
      '';

      temporaryNodeModulesPatches = ''
        sed -r "s/'127\.0\.0\.1'/undefined/g" -i node_modules/cardano-launcher/dist/src/cardanoNode.js

        # Has to be idempotent:
        if ! grep -qF "'-N'" node_modules/cardano-launcher/dist/src/cardanoWallet.js ; then
          sed -r "s/'serve'/\0, '+RTS', '-N', '-RTS'/g" -i node_modules/cardano-launcher/dist/src/cardanoWallet.js
        fi

        # Has to be idempotent:
        if ! grep -qF "'-N'" node_modules/cardano-launcher/dist/src/cardanoNode.js ; then
          sed -r "s/config.rtsOpts/(\0 || []).concat(['-N'])/g" -i node_modules/cardano-launcher/dist/src/cardanoNode.js
        fi
      '';

      electronVersion = originalPackageJson.dependencies.electron;
      electronChromedriverVersion = electronVersion;
      electron = assert pkgs.electron_44.version == electronVersion;
        pkgs.electron_44;

      commonSources = let
        electronHeadersTarball = pkgs.runCommand "electron-headers-${electronVersion}.tar.gz" {
          nativeBuildInputs = [pkgs.gnutar];
        } "tar czf $out -C ${electron.headers} .";
      in {
        electronHeaders = pkgs.runCommandLocal "electron-headers" {src = electronHeadersTarball;} ''
          cp -r ${electron.headers}/. $out
          chmod -R +w $out
          echo ${toString nodegypInstallVersion} >$out/installVersion
        '';

        electronShaSums = pkgs.fetchurl {
          name = "electronShaSums-${electronVersion}";
          url = "https://github.com/electron/electron/releases/download/v${electronVersion}/SHASUMS256.txt";
          hash = "sha256-cAAoCQFIdY48K5xTvQQDSZyYZxaDAvoU+iis4b/a4wM=";
        };

        electronCacheHash =
          builtins.hashString "sha256"
          "https://github.com/electron/electron/releases/download/v${electronVersion}";

        electronChromedriverShaSums = pkgs.fetchurl {
          name = "electronChromedriverShaSums-${electronChromedriverVersion}";
          url = "https://github.com/electron/electron/releases/download/v${electronChromedriverVersion}/SHASUMS256.txt";
          hash = "sha256-cAAoCQFIdY48K5xTvQQDSZyYZxaDAvoU+iis4b/a4wM=";
        };

        electronChromedriverCacheHash =
          builtins.hashString "sha256"
          "https://github.com/electron/electron/releases/download/v${electronChromedriverVersion}";
      };

      patchElectronRebuild = pkgs.writeShellScriptBin "patch-electron-rebuild" ''
        echo 'Patching electron-rebuild to force our Node.js headers and CXXFLAGS…'

        tarball="''${1:-${commonSources.electronHeaders.src}}"
        nodedir="''${2:-${commonSources.electronHeaders}}"

        echo "  → tarball=$tarball"
        echo "  → nodedir=$nodedir"
        echo "  → forcing CXXFLAGS=-Wno-error for Darwin builds"

        nodeGypJs="node_modules/@electron/rebuild/lib/module-type/node-gyp/node-gyp.js"

        # Patch idempotently (matters in repetitive shell.nix):
        if ! grep -qF "$tarball" $nodeGypJs ; then
          sed -r "s|const extraNodeGypArgs.*|\0 extraNodeGypArgs.push('--tarball', '$tarball', '--nodedir', '$nodedir'); process.env.CXXFLAGS='-Wno-error'; process.env.npm_config_cxxflags='-Wno-error';|" -i $nodeGypJs
        fi

        echo "  → result=$(grep -F "const extraNodeGypArgs" $nodeGypJs)"
      '';
    in {
      inherit
        sourceLib
        installerProducts
        flakeLock
        flake-compat
        walletBackends
        walletBackendForCluster
        nodeFlake
        nodePackages
        experimentalNodes
        nodeForCluster
        mithrilPackages
        cardano-watchdog
        cardano-address
        cardano-node
        cardano-cli
        snapshot-converter
        mithril-client
        cardano-shell
        cardano-launcher
        daedalus-bridge
        cardanoNodeVersion
        cardanoNodeVersionFor
        cardanoWalletVersion
        mkDaedalusConfigs
        daedalusConfigs
        originalPackageJson
        nodejs
        yarn
        yarn2nix
        srcLockfiles
        srcWithoutNix
        offlineCache
        nodegypInstallVersion
        setupCacheAndGypDirs
        temporaryNodeModulesPatches
        electronVersion
        electron
        electronChromedriverVersion
        commonSources
        patchElectronRebuild
        ;
    };

    common = mkCommon system;
  in {
    _module.args.mkCommon = mkCommon;
    _module.args.common = common;
  };
}
