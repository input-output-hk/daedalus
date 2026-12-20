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
    system,
    lib,
    pkgs,
    common,
    mkCommon,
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
      '';

      mkChecks = cluster: let
        entry = sourceLib.experimentalNetworks.${cluster};
        targets = builtins.filter (target: builtins.elem target entry.platforms) ["x86_64-linux" "x86_64-windows"];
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
                expect "${target}: the watchdog reads snapshots in the entry's encoding" \
                  jq -e --argjson encoding ${toString entry.node.ledger-snapshot-encoding} '.node.ledger_snapshot_encoding == $encoding' "$launcher"
                expect "${target}: the frontend is given the faucet" \
                  jq -e --arg faucet ${lib.escapeShellArg entry.faucet} '.electron.env.DAEDALUS_FAUCET_URL == $faucet' "$launcher"
                ${mithrilExpect target "$launcher"}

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
      in
        assert lib.assertMsg (entry.cip30 == false) "${cluster}: an experimental network has no CIP-30";
          pkgs.linkFarm "${cluster}-checks" [
            {
              name = "configuration";
              path = configuration;
            }
          ];
    in {
      packages =
        lib.listToAttrs (map (cluster: lib.nameValuePair "${cluster}-checks" (mkChecks cluster))
          (builtins.attrNames sourceLib.experimentalNetworks));
    });
}
