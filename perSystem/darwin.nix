{inputs, ...}: {
  perSystem = {
    system,
    pkgs,
    lib,
    darwinBuild,
    ...
  }:
    lib.mkIf (system == "x86_64-darwin" || system == "aarch64-darwin") (let
      # The release networks, and the experimental networks built for this
      # system.
      clusters = darwinBuild.common.sourceLib.installerClusters ++ darwinBuild.common.sourceLib.experimentalClustersFor system;
    in {
      packages =
        lib.listToAttrs (lib.concatMap (cluster: [
            {
              name = "daedalus-${cluster}";
              value = darwinBuild.package.${cluster};
            }
            {
              name = "installer-${cluster}";
              value = darwinBuild.unsignedInstaller.${cluster};
            }
            {
              name = "makeSignedInstaller-${cluster}";
              value = darwinBuild.makeSignedInstaller.${cluster};
            }
            {
              name = "daedalus-bridge-${cluster}";
              value = darwinBuild.common.daedalus-bridge.${cluster};
            }
          ])
          clusters)
        // {
          default = darwinBuild.package.mainnet;
          cardano-wallet-backend = darwinBuild.common.walletBackends.upstream.packages.cardano-wallet;
          cardano-wallet-cip30-backend = darwinBuild.common.walletBackends.cip30.packages.cardano-wallet;
          cardano-wallet-repairs-backend = darwinBuild.common.walletBackends.repairs.packages.cardano-wallet;
        };
    });
}
