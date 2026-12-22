# Checks of the experimental networks of packaging/experimental-networks.toml,
# one link farm per network: `packages.x86_64-linux.<cluster>-checks`.
#
# They are packages, not `checks`. Hydra's `required` aggregate takes every
# check of x86_64-linux, and `hydraJobs.checks` every check of every system,
# so a check of an experimental network there would gate every merge and make
# every evaluation fetch the network's pinned sources. Hydra builds these in
# the `experimental` aggregate instead.
{inputs, ...}: {
  perSystem = {
    config,
    system,
    lib,
    pkgs,
    common,
    mkCommon,
    linuxBuild,
    windowsBuild,
    ...
  }:
    lib.mkIf (system == "x86_64-linux") (let
      inherit (common) sourceLib;
      configsFor = target: (mkCommon target).daedalusConfigs;

      # Runs a command and stops with the description when it fails.
      expect = ''
        expect() {
          local what=$1
          shift
          if ! "$@" >/dev/null; then
            echo "FAILED: $what" >&2
            exit 1
          fi
          echo "ok: $what"
        }

        # every_line <what> <pattern> <file>: some line of the file matches the
        # extended regular expression, and every line that does names $respin.
        every_line() {
          local what=$1 pattern=$2 file=$3 lines
          lines=$(grep -E -- "$pattern" "$file" || true)
          if [ -z "$lines" ]; then
            echo "FAILED: $what: no line of $file matches $pattern" >&2
            exit 1
          fi
          if printf '%s\n' "$lines" | grep -vF -- "$respin" >&2; then
            echo "FAILED: $what: the lines above do not name $respin" >&2
            exit 1
          fi
          echo "ok: $what ($(printf '%s\n' "$lines" | wc -l) lines name $respin)"
        }
      '';

      mkChecks = cluster: let
        entry = sourceLib.experimentalNetworks.${cluster};
        targets = builtins.filter (target: builtins.elem target entry.platforms) ["x86_64-linux" "x86_64-windows" "aarch64-darwin"];
        files = target: (configsFor target).${cluster}.configFiles;
        devFiles =
          (common.mkDaedalusConfigs {
            inherit cluster;
            devShell = true;
          }).configFiles;
        vendored = builtins.path {
          name = "daedalus-config-${cluster}";
          path = inputs.self + "/${entry.config.path}";
        };
        magic = toString entry.network-magic;
        port = toString entry.metrics-port;
        # mithrilExpect <what> <launcher configuration>: the watchdog is given
        # the entry's Mithril aggregator when the entry has a mithril table,
        # and no Mithril block otherwise.
        mithrilExpect = what: launcher:
          if entry ? mithril
          then ''
            expect "${what}: the watchdog is given the entry's Mithril aggregator" \
              jq -e --arg url ${lib.escapeShellArg entry.mithril.aggregator-url} '.mithril.aggregator_url == $url' "${launcher}"
          ''
          else ''
            expect "${what}: no Mithril sync is configured" \
              jq -e 'has("mithril") | not' "${launcher}"
          '';
        respin = sourceLib.stateSubdirFor cluster;
        onLinux = builtins.elem "x86_64-linux" entry.platforms;
        onWindows = builtins.elem "x86_64-windows" entry.platforms;
        nsisFiles = windowsBuild.nsisFiles.${cluster};

        # The vendored configuration, the generated launcher and node
        # configurations, and the settings they take from the entry.
        configuration =
          pkgs.runCommand "${cluster}-configuration-check" {
            nativeBuildInputs = [pkgs.jq];
          } ''
            set -euo pipefail
            ${expect}

            expect "SOURCE_REV names the entry's source revision" \
              test "$(head -n 1 ${vendored}/SOURCE_REV)" = ${lib.escapeShellArg entry.config.source-revision}
            expect "the vendored node configuration runs in Praos mode" \
              jq -e '.ConsensusMode == "PraosMode"' ${vendored}/config.json
            expect "the development configuration runs in Praos mode" \
              jq -e '.ConsensusMode == "PraosMode"' \
                "$(jq -r '.node.args[(.node.args | index("--config")) + 1]' ${devFiles}/daedalus-config.json)"
            ${mithrilExpect "development" "${devFiles}/daedalus-config.json"}

            ${lib.concatMapStringsSep "\n" (target: ''
                cfg=${files target}
                launcher=$cfg/daedalus-config.json
                echo "${target}"

                expect "${target}: CIP-30 is off" \
                  jq -e '.cip30Enabled == false' "$launcher"
                expect "${target}: the dApp network is ${cluster}" \
                  jq -e --arg cluster ${cluster} '.dappNetwork.cluster == $cluster and .dappSandboxPackageCluster == $cluster' "$launcher"
                expect "${target}: the wallet source revision is the entry's" \
                  jq -e --arg rev ${entry.wallet.rev} '.cardanoWalletSourceRevision == $rev' "$launcher"
                ${
                  if entry.wallet ? dijkstra-tx-format
                  then ''
                    expect "${target}: the wallet is given the entry's Dijkstra transaction format" \
                      jq -e --arg format ${lib.escapeShellArg entry.wallet.dijkstra-tx-format} '.wallet.env.CARDANO_WALLET_DIJKSTRA_TX_FORMAT == $format' "$launcher"
                  ''
                  else ''
                    expect "${target}: the wallet is given no environment" \
                      jq -e '.wallet | has("env") | not' "$launcher"
                  ''
                }
                ${lib.concatMapStringsSep "\n" (other: ''
                    expect "${target}: the release network ${other} gives its wallet no environment" \
                      jq -e '.wallet | has("env") | not' ${(configsFor target).${other}.configFiles}/daedalus-config.json
                  '')
                  sourceLib.installerClusters}
                expect "${target}: the watchdog reads snapshots in the entry's encoding" \
                  jq -e --argjson encoding ${toString entry.node.ledger-snapshot-encoding} '.node.ledger_snapshot_encoding == $encoding' "$launcher"
                expect "${target}: the frontend is given the faucet" \
                  jq -e --arg faucet ${lib.escapeShellArg entry.faucet} '.electron.env.DAEDALUS_FAUCET_URL == $faucet' "$launcher"
                ${lib.optionalString (cluster == "dojo") ''
                  expect "${target}: the frontend is told it is a Dojo build and which network it runs" \
                    jq -e --arg network ${lib.escapeShellArg entry.network} --arg magic ${toString entry.network-magic} --arg respin ${lib.escapeShellArg entry.respin} '.electron.env.DAEDALUS_IS_DOJO == "true" and .electron.env.DAEDALUS_DOJO_NETWORK_NAME == $network and .electron.env.DAEDALUS_DOJO_NETWORK_MAGIC == $magic and .electron.env.DAEDALUS_DOJO_RESPIN == $respin' "$launcher"
                  expect "${target}: the frontend reads the newsfeed and its hash from the entry's host" \
                    jq -e --arg url ${lib.escapeShellArg entry.newsfeed-url} '.electron.env.DAEDALUS_NEWS_URL == $url and .electron.env.DAEDALUS_NEWS_HASH_URL == $url' "$launcher"
                ''}
                ${mithrilExpect target "$launcher"}
                ${lib.optionalString (target == "aarch64-darwin") ''
                  expect "${target}: the frontend acts on update items with the installer" \
                    jq -e '.electron.env.DAEDALUS_UPDATE_MODE == "installer-managed"' "$launcher"
                ''}

                for genesis in Byron:byron Shelley:shelley Alonzo:alonzo Conway:conway Dijkstra:dijkstra; do
                  key="''${genesis%%:*}GenesisFile"
                  file="genesis-''${genesis#*:}.json"
                  expect "${target}: the node configuration names $file" \
                    jq -e --arg key "$key" --arg file "$file" '.[$key] == $file' "$cfg/config.yaml"
                  expect "${target}: $file is beside it" test -s "$cfg/$file"
                done

                expect "${target}: the node requires the network magic" \
                  jq -e '.RequiresNetworkMagic == "RequiresMagic"' "$cfg/config.yaml"
                expect "${target}: the Byron genesis protocol magic is ${magic}" \
                  jq -e --argjson magic ${magic} '.protocolConsts.protocolMagic == $magic' "$cfg/genesis-byron.json"
                expect "${target}: the Shelley genesis network magic is ${magic}" \
                  jq -e --argjson magic ${magic} '.networkMagic == $magic' "$cfg/genesis-shelley.json"
                expect "${target}: the wallet is started for a testnet" \
                  jq -e '.wallet.args | index("--testnet") != null' "$launcher"
                expect "${target}: the packaged node uses the LSM ledger in Praos mode" \
                  jq -e '.LedgerDB.Backend == "V2LSM" and .ConsensusMode == "PraosMode"' "$cfg/config.yaml"

                expect "${target}: the metrics port is ${port}" \
                  jq -e --argjson port ${port} '.node.metrics_port == $port' "$launcher"
                expect "${target}: the node serves its metrics on that port" \
                  jq -e --arg backend "PrometheusSimple suffix 127.0.0.1 ${port}" \
                    '[.TraceOptions[""].backends[] | select(startswith("PrometheusSimple"))] == [$backend]' "$cfg/config.yaml"
                ${lib.concatMapStringsSep "\n" (other: ''
                    expect "${target}: no release network uses port ${port} (${other})" \
                      jq -e --argjson port ${port} '.node.metrics_port != $port' ${(configsFor target).${other}.configFiles}/daedalus-config.json
                  '')
                  sourceLib.installerClusters}

                expect "${target}: the peer snapshot is for network ${magic}" \
                  jq -e --argjson magic ${magic} '.NetworkMagic == $magic' "$cfg/peer-snapshot.json"
                ${
                  if target == "x86_64-windows"
                  then ''
                    expect "${target}: the topology does not name the peer snapshot" \
                      jq -e 'has("peerSnapshotFile") | not' "$cfg/topology.yaml"
                    expect "${target}: the topology turns ledger peers off" \
                      jq -e '.useLedgerAfterSlot == -1' "$cfg/topology.yaml"
                  ''
                  else ''
                    expect "${target}: the peer snapshot is not older than useLedgerAfterSlot" \
                      jq -e -n --slurpfile snapshot "$cfg/peer-snapshot.json" --slurpfile topology "$cfg/topology.yaml" \
                        '$snapshot[0].Point.blockPointSlot >= $topology[0].useLedgerAfterSlot'
                    expect "${target}: every relay in the peer snapshot has an address" \
                      jq -e '[.bigLedgerPools[].relays[] | has("address")] | all' "$cfg/peer-snapshot.json"
                  ''
                }
              '')
              targets}
            touch $out
          '';

        # Every state path names the network and respin directory, in the
        # launcher configurations, the Linux launchers and the NSIS script.
        respinPaths =
          pkgs.runCommand "${cluster}-respin-check" {
            nativeBuildInputs = [pkgs.jq pkgs.dpkg pkgs.libarchive];
          } ''
            set -euo pipefail
            ${expect}
            respin=${lib.escapeShellArg respin}

            # every_path <what> <json file>: the file has paths below a state
            # root (DAEDALUS_DIR, XDG_DATA_HOME, APPDATA, the macOS home's
            # Library), and each names $respin.
            every_path() {
              local what=$1 file=$2 paths
              paths=$(jq -r '[.. | strings | select(contains("DAEDALUS_DIR}") or contains("XDG_DATA_HOME}") or contains("APPDATA}") or contains("HOME}/Library/"))] | .[]' "$file")
              if [ -z "$paths" ]; then
                echo "FAILED: $what: no state path in $file" >&2
                exit 1
              fi
              if printf '%s\n' "$paths" | grep -vF -- "$respin" >&2; then
                echo "FAILED: $what: the paths above do not name $respin" >&2
                exit 1
              fi
              echo "ok: $what ($(printf '%s\n' "$paths" | wc -l) paths name $respin)"
            }

            ${lib.concatMapStringsSep "\n" (target: ''
                every_path "${target}: launcher configuration" ${files target}/daedalus-config.json
                every_path "${target}: installer configuration" ${files target}/installer-config.json
                expect "${target}: the node, wallet, frontend state and logs are below $respin" \
                  jq -e --arg respin "$respin" '[.node.state_dir, .wallet.state_dir, .electron.env.DAEDALUS_STATE_DIR, .electron.env.DAEDALUS_LOGS_DIR] | all(contains($respin))' ${files target}/daedalus-config.json
              '')
              targets}
            every_path "development launcher configuration" ${devFiles}/daedalus-config.json
            expect "development: the node, wallet, frontend state and logs are below $respin" \
              jq -e --arg respin "$respin" '[.node.state_dir, .wallet.state_dir, .electron.env.DAEDALUS_STATE_DIR, .electron.env.DAEDALUS_LOGS_DIR] | all(contains($respin))' ${devFiles}/daedalus-config.json

            ${lib.optionalString onLinux ''
              mkdir deb rpm arch
              dpkg-deb --extract ${config.packages."deb-installer-${cluster}"}/*.deb deb
              (cd rpm && bsdtar --no-same-permissions -xf ${config.packages."rpm-installer-${cluster}"}/*.rpm)
              (cd arch && bsdtar --no-same-permissions -xf ${config.packages."arch-installer-${cluster}"}/*.pkg.tar.zst)
              expect "the deb carries version ${sourceLib.versionFor cluster}" \
                test "$(dpkg-deb -f ${config.packages."deb-installer-${cluster}"}/*.deb Version | cut -d+ -f1)" = ${lib.escapeShellArg (sourceLib.versionFor cluster)}
              for kind in deb rpm arch; do
                every_line "$kind launcher" 'DAEDALUS_DIR[}"]/' "$kind/opt/daedalus/${cluster}/bin/daedalus"
              done
              every_line "package launcher" 'DAEDALUS_DIR[}"]/' ${config.packages."daedalus-${cluster}"}/bin/daedalus
              every_line "package frontend wrapper" 'DAEDALUS_DIR[}"]/' ${config.packages."daedalus-${cluster}"}/libexec/daedalus-frontend
              every_line "self-extracting installer script" 'DAEDALUS_DIR[}"]/' ${pkgs.writeText "${cluster}-installer-script" linuxBuild.unsignedInstaller.${cluster}.script}
            ''}
            ${lib.optionalString onWindows ''
              expect "x86_64-windows: the installer prepares the state directory" \
                jq -e --arg respin "$respin" '.stateDirectory == .spacedName + "\\" + $respin' ${files "x86_64-windows"}/installer-config.json
              every_line "NSIS script" '\$APPDATA\\' ${nsisFiles}/daedalus.nsi
            ''}
            touch $out
          '';

        # Every file the Windows installer ships is staged, every DLL a shipped
        # program imports is shipped or a system DLL, and every symbol it
        # imports is exported by the shipped copy.
        windowsDlls =
          pkgs.runCommand "${cluster}-windows-dlls-check" {
            nativeBuildInputs = [pkgs.python3];
          } ''
            set -euo pipefail
            bridge=${windowsBuild.daedalus-bridge.${cluster}}
            # The files the installer's staging puts beside daedalus.nsi
            # (flake/lib/builders/windows.nix, preSigning).
            {
              ls "$bridge/bin"
              ls ${nsisFiles} | grep -E '\.(yaml|json|key|cert)$' || true
              echo daedalus.nsi
              echo uninstall.exe
              if [ -e ${nsisFiles}/block-0.bin ]; then echo block-0.bin; fi
            } >staged
            python3 -I ${../packaging/windows/dll-closure.py} \
              --nsis ${nsisFiles}/daedalus.nsi --bin "$bridge/bin" --staged staged
            touch $out
          '';

        # The installer and uninstaller scripts compile against empty stand-ins
        # for every file they embed, as windows-installer-nsis does for mainnet.
        windowsNsis =
          pkgs.runCommand "${cluster}-windows-nsis-check" {
            nativeBuildInputs = [pkgs.nsis];
          } ''
            set -eu
            mkdir -p work/installers
            cd work/installers
            ln -s ${../installers/nsis_plugins} nsis_plugins
            cp ${nsisFiles}/*.nsi .
            grep -oP '^\s*File (/nonfatal )?"\K[^"]+' daedalus.nsi | while IFS= read -r f; do
              [ -e "$f" ] || touch "$f"
            done
            payload=$(grep -oP 'File /r "\.\.\\release\\win32-x64\\\K[^\\]+' daedalus.nsi)
            mkdir -p "../release/win32-x64/$payload"
            touch "../release/win32-x64/$payload/fixture"
            makensis uninstaller.nsi > uninstaller.log
            makensis daedalus.nsi > installer.log
            touch "$out"
          '';
      in
        assert lib.assertMsg (entry.cip30 == false) "${cluster}: an experimental network has no CIP-30";
          pkgs.linkFarm "${cluster}-checks" ([
              {
                name = "configuration";
                path = configuration;
              }
              {
                name = "respin";
                path = respinPaths;
              }
            ]
            ++ lib.optionals onWindows [
              {
                name = "windows-dlls";
                path = windowsDlls;
              }
              {
                name = "windows-nsis";
                path = windowsNsis;
              }
            ]);
    in {
      packages =
        lib.listToAttrs (map (cluster: lib.nameValuePair "${cluster}-checks" (mkChecks cluster))
          (builtins.attrNames sourceLib.experimentalNetworks));
    });
}
