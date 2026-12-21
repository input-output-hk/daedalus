{inputs, ...}: {
  perSystem = {
    config,
    lib,
    pkgs,
    ...
  }: let
    cargoLockExists = builtins.pathExists ./../../release-cli/Cargo.lock;

    shellHook = ''
      bold='\033[1m'
      cyan='\033[1;36m'
      yellow='\033[1;33m'
      green='\033[1;32m'
      dim='\033[2m'
      reset='\033[0m'
      printf "\n"
      printf "''${cyan}  ██████╗  █████╗ ███████╗██████╗  █████╗ ██╗     ██╗   ██╗███████╗\n"
      printf "  ██╔══██╗██╔══██╗██╔════╝██╔══██╗██╔══██╗██║     ██║   ██║██╔════╝\n"
      printf "  ██║  ██║███████║█████╗  ██║  ██║███████║██║     ██║   ██║███████╗\n"
      printf "  ██║  ██║██╔══██║██╔══╝  ██║  ██║██╔══██║██║     ██║   ██║╚════██║\n"
      printf "  ██████╔╝██║  ██║███████╗██████╔╝██║  ██║███████╗╚██████╔╝███████║\n"
      printf "  ╚═════╝ ╚═╝  ╚═╝╚══════╝╚═════╝ ╚═╝  ╚═╝╚══════╝ ╚═════╝ ╚══════╝''${reset}\n"
      printf "''${yellow}  ██████╗ ███████╗██╗     ███████╗ █████╗ ███████╗███████╗\n"
      printf "  ██╔══██╗██╔════╝██║     ██╔════╝██╔══██╗██╔════╝██╔════╝\n"
      printf "  ██████╔╝█████╗  ██║     █████╗  ███████║███████╗█████╗\n"
      printf "  ██╔══██╗██╔══╝  ██║     ██╔══╝  ██╔══██║╚════██║██╔══╝\n"
      printf "  ██║  ██║███████╗███████╗███████╗██║  ██║███████║███████╗\n"
      printf "  ╚═╝  ╚═╝╚══════╝╚══════╝╚══════╝╚═╝  ╚═╝╚══════╝╚══════╝''${reset}\n"
      printf "''${green}  ████████╗ ██████╗  ██████╗ ██╗\n"
      printf "  ╚══██╔══╝██╔═══██╗██╔═══██╗██║\n"
      printf "     ██║   ██║   ██║██║   ██║██║\n"
      printf "     ██║   ██║   ██║██║   ██║██║\n"
      printf "     ██║   ╚██████╔╝╚██████╔╝███████╗\n"
      printf "     ╚═╝    ╚═════╝  ╚═════╝ ╚══════╝''${reset}''${dim}  ops shell''${reset}\n"
      printf "\n"
      printf "  ''${bold}$(drt --version)''${reset}\n"
      printf "\n"
      printf "  ''${yellow}Workflow''${reset}\n"
      printf "  ''${green}1. sign''${reset}     drt sign installers/<cluster>/ --version <gitrev-or-tag> --env <cluster>\n"
      printf "  ''${dim}            Builds/fetches unsigned inputs, signs locally, notarizes and staples macOS. No fetch step required.''${reset}\n"
      printf "  ''${dim}            OS workers run concurrently. After all finish, press Enter to begin GPG signing.''${reset}\n"
      printf "  ''${dim}            APPLE_*  WIN_PKCS11_*  WIN_SIGN_*  GPG_USER from .envrc.local''${reset}\n"
      printf "  ''${green}2. serve''${reset}    drt serve --installers installers/<cluster>/\n"
      printf "  ''${dim}            test locally before releasing''${reset}\n"
      printf "  ''${green}3. release''${reset}  drt release installers/<cluster>/ --bucket <bucket> --bucket-url <url>\n"
      printf "  ''${green}4. linux''${reset}    drt publish-linux-repos <incoming-directory>/ --state-dir <persistent-state> --bucket <bucket> --bucket-url <url> --no-acl\n"
      printf "  ''${dim}            REPO_ACCESS_KEY_ID  REPO_SECRET_ACCESS_KEY  REPO_ENDPOINT_URL (R2)''${reset}\n"
      printf "  ''${dim}            First use: --initialize with all existing packages. Preview: --dry-run. Automatic GC keeps current + previous per product.''${reset}\n"
      printf "\n"
    '';
  in
    lib.optionalAttrs cargoLockExists {
      devShells.ops = pkgs.mkShell {
        packages =
          [
            config.packages.drt
            pkgs.gnupg
            # publish-linux-repos metadata extraction tools
            pkgs.dpkg
            pkgs.rpm
            pkgs.libarchive
          ]
          ++ lib.optionals pkgs.stdenv.isLinux [pkgs.pacman pkgs.opensc];
        inherit shellHook;
      };
    };
}
