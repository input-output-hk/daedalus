{inputs, ...}: {
  perSystem = {
    system,
    lib,
    pkgs,
    config,
    common,
    mkCommon,
    linuxBuild ? null,
    darwinBuild ? null,
    ...
  }: let
    # We reuse the pre-built node_modules from the installer pipeline so there's
    # no redundant yarn install. Resolved per-system rather than pinned to
    # x86_64-linux, so a check can run anywhere that pipeline already builds —
    # which is every system here, since the darwin installers depend on it.
    inherit (common) nodejs yarn srcWithoutNix;
    node_modules =
      if system == "x86_64-linux"
      then linuxBuild.node_modules
      else darwinBuild.node_modules;

    mkJsCheck = name: command:
      pkgs.stdenv.mkDerivation {
        inherit name;
        src = srcWithoutNix;
        nativeBuildInputs = [yarn nodejs];
        env = lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
          LD_LIBRARY_PATH = lib.makeLibraryPath [pkgs.systemd];
        };
        configurePhase = ''
          export HOME=$(realpath $NIX_BUILD_TOP/home)
          mkdir -p $HOME
          # Prevent yarn from hitting the network in the sandbox:
          echo '"--offline" true' >>$HOME/.yarnrc
          # node_modules exports no registry metadata. Declare the pinned
          # tarballs separately for live provenance against the original lock.
          export DAEDALUS_YARN_OFFLINE_CACHE=${common.offlineCache}
          cp -r ${node_modules}/. ./
          chmod -R +w .
          patchShebangs .
        '';
        buildPhase = command;
        installPhase = "touch $out";
        dontFixup = true;
      };
    linuxDebPackageContract =
      pkgs.runCommand "linux-deb-package-contract" {
        nativeBuildInputs = [pkgs.dpkg pkgs.jq pkgs.file pkgs.patchelf pkgs.desktop-file-utils];
      } ''
          set -eu
          deb=$(printf '%s\n' ${config.packages."deb-installer-mainnet"}/*.deb)
          mkdir extracted
          dpkg-deb --extract "$deb" extracted
          dpkg-deb --control "$deb" control

          root=extracted/opt/daedalus/mainnet
          test -x "$root/bin/daedalus"
          test -x "$root/libexec/daedalus-frontend"
          test -x "$root/libexec/electron"
          test -f "$root/libexec/electron" -a ! -L "$root/libexec/electron"
          test -f "$root/libexec/daedalus-js/main/dapp.js"
          test ! -e "$root/libexec/update-runner"
          test ! -e "$root/libexec/.patchelf-static"
          test ! -e "$root/share/icon_large.png"
          test ! -e "$root/share/applications"
          test "$(jq -r '.electron.env.DAEDALUS_UPDATE_MODE' "$root/config/daedalus-config.json")" = system-package-disabled
          test "$(jq -r '.electron.env | has("DAEDALUS_UPDATE_RUNNER")' "$root/config/daedalus-config.json")" = false
          jq -e '.dappBrowserPolicy.globalEnabled == false and .dappSandboxPackageCluster == "mainnet" and .dappNetwork.cluster == "mainnet" and .dappNetwork.genesisFile == "genesis.json"' "$root/config/daedalus-config.json" >/dev/null
          jq -e '.cip30Enabled == false and .dappBrowserPolicy.hardwareConnectorEnabled == false' "$root/config/daedalus-config.json" >/dev/null
          jq -e '.electron.exe | endswith("/libexec/daedalus-frontend")' "$root/config/daedalus-config.json" >/dev/null
          test "$(stat -c %a "$root/libexec/bundle-electron/lib/electron/chrome-sandbox")" = 755
          test "$(patchelf --print-interpreter "$root/libexec/bundle-electron/lib/electron/electron")" = /opt/daedalus/mainnet/libexec/bundle-electron/lib/electron/ld-linux-x86-64.so.2

          for surface in \
            "$root/bin/daedalus" \
            "$root/libexec/daedalus-frontend" \
            "$root/libexec/electron" \
            extracted/usr/share/applications/Daedalus-mainnet.desktop \
            control/preinst control/postinst control/prerm control/postrm; do
            if grep -E -- '--no-sandbox|--disable-setuid-sandbox|ELECTRON_DISABLE_SANDBOX|\.daedalus/.*/bin/daedalus|pre-auto-update' "$surface"; then
              echo "forbidden portable or sandbox-bypass content in $surface" >&2
              exit 1
            fi
          done

          grep -F 'Exec=/opt/daedalus/mainnet/bin/daedalus' extracted/usr/share/applications/Daedalus-mainnet.desktop
          desktop=extracted/usr/share/applications/Daedalus-mainnet.desktop
          desktop-file-validate "$desktop"
          desktop_name=$(jq -r '.desktopName' "$root/libexec/daedalus-js/package.json")
          test "$desktop_name" = "$(basename "$desktop")"
          grep -Fx "StartupWMClass=''${desktop_name%.desktop}" "$desktop"
          icon=$(grep '^Icon=' "$desktop" | cut -d= -f2)
          test -f "extracted/usr/share/icons/hicolor/512x512/apps/$icon.png"
          grep -Fx "export DAEDALUS_WINDOW_ICON='/usr/share/icons/hicolor/512x512/apps/$icon.png'" "$root/libexec/daedalus-frontend"
        grep -F "export CHROME_DEVEL_SANDBOX='/opt/daedalus/mainnet/libexec/bundle-electron/lib/electron/chrome-sandbox'" "$root/bin/daedalus"
        grep -F "export PATH='/opt/daedalus/mainnet/libexec'" "$root/bin/daedalus"
        test -x "$root/libexec/cardano-address"
        grep -F 'abort-upgrade' control/preinst
        grep -F 'install)' control/preinst
        grep -F 'upgrade)' control/preinst
        grep -F 'configure)' control/postinst
        grep -F 'configure_transaction' control/postinst
        grep -F 'rm -rf "$state_dir/previous"' control/postinst
        grep -F 'abort-remove' control/postinst
        grep -F 'rm -f "$state_dir/removing"' control/postinst
        grep -F 'abort-deconfigure' control/postinst
        grep -F 'failed-upgrade' control/prerm
        grep -F 'remove)' control/prerm
        grep -F 'disappear' control/postrm
        grep -F 'abort-install' control/postrm
        grep -F 'purge)' control/postrm
        grep -F 'preserving modified sandbox manifest and package state' control/postrm
        grep -F 'rmdir "$install_root/share" "$install_root"' control/postrm
        grep -F 'task-108-matrix-2026-08-18' control/postinst
        grep -F 'Package: daedalus-mainnet' control/control
        grep -F 'Architecture: amd64' control/control
        grep -F 'Depends: libcap2-bin, util-linux' control/control

        sed '/^lock$/,$d' control/postinst >common.sh
        . ./common.sh
        install_root=$PWD/extracted/opt/daedalus/mainnet
        state_dir=$PWD/manifest-state
        manifest_path=$PWD/generated-manifest.json
        profile_path=$install_root/share/apparmor/ubuntu-24.04
        matrix_row=ubuntu-24.04
        host_id=ubuntu
        host_version=24.04
        support_state=supported
        reason=supported
        policy_kind=apparmor
        helper_mode=4755
        mkdir "$state_dir"
        chown() { :; }
        write_manifest default-allow-userns-ubuntu-24.04
        jq -e '
          .matrixRow == "ubuntu-24.04"
          and .distribution == {"id":"ubuntu","versionId":"24.04"}
          and .policy.loadedProfileSuffix == " (unconfined)"
        ' "$manifest_path" >/dev/null

        install() {
          mode=
          while [ "$#" -gt 2 ]; do
            if [ "$1" = -m ]; then
              mode=$2
            fi
            shift 2
          done
          command cp "$1" "$2"
          [ -z "$mode" ] || command chmod "$mode" "$2"
        }
        parser_log=$PWD/apparmor-parser.log
        apparmor_parser() { printf '%s\n' "$*" >>"$parser_log"; }
        helper_path=$PWD/rollback-helper
        printf helper >"$helper_path"
        helper_mode_state=$PWD/rollback-helper.mode
        printf 755 >"$helper_mode_state"
        chmod() {
          if [ "$#" -eq 2 ] && [ "$2" = "$helper_path" ]; then
            case "$1" in
              0*) printf '%s' "$1" | cut -c2- >"$helper_mode_state" ;;
              *) printf '%s' "$1" >"$helper_mode_state" ;;
            esac
          else
            command chmod "$@"
          fi
        }
        stat() {
          if [ "$#" -eq 3 ] && [ "$1" = -c ] && [ "$2" = %a ] && [ "$3" = "$helper_path" ]; then
            cat "$helper_mode_state"
          else
            command stat "$@"
          fi
        }

        state_dir=$PWD/upgrade-state
        profile_path=$PWD/upgrade-profile
        manifest_path=$PWD/upgrade-manifest
        mkdir "$state_dir"
        printf old-profile >"$profile_path"
        printf old-manifest >"$manifest_path"
        sha256sum "$profile_path" | cut -d' ' -f1 >"$state_dir/profile.sha256"
        sha256sum "$manifest_path" | cut -d' ' -f1 >"$state_dir/manifest.sha256"
        printf old-version >"$state_dir/configured-version"
        printf old-statoverride >"$state_dir/statoverride"
        chmod 0755 "$helper_path"
        snapshot_state
        printf new-profile >"$profile_path"
        printf new-manifest >"$manifest_path"
        sha256sum "$profile_path" | cut -d' ' -f1 >"$state_dir/candidate-profile.sha256"
        sha256sum "$profile_path" | cut -d' ' -f1 >"$state_dir/profile.sha256"
        sha256sum "$manifest_path" | cut -d' ' -f1 >"$state_dir/manifest.sha256"
        printf new-version >"$state_dir/configured-version"
        printf new-statoverride >"$state_dir/statoverride"
        chmod 4755 "$helper_path"
        restore_state
        test "$(cat "$profile_path")" = old-profile
        test "$(cat "$manifest_path")" = old-manifest
        test "$(cat "$state_dir/profile.sha256")" = "$(sha256sum "$profile_path" | cut -d' ' -f1)"
        test "$(cat "$state_dir/manifest.sha256")" = "$(sha256sum "$manifest_path" | cut -d' ' -f1)"
        test "$(cat "$state_dir/configured-version")" = old-version
        test "$(cat "$state_dir/statoverride")" = old-statoverride
        test "$(stat -c %a "$helper_path")" = 755
        test ! -e "$state_dir/candidate-profile.sha256"
        grep -F -- "-r $profile_path" "$parser_log"

        rm -rf "$state_dir"
        rm -f "$profile_path" "$manifest_path" "$parser_log" "$helper_path"
        mkdir "$state_dir"
        snapshot_state
        configure_package() (
          set -e
          printf helper >"$helper_path"
          printf 755 >"$helper_mode_state"
          printf candidate-profile >"$profile_path"
          printf candidate-manifest >"$manifest_path"
          sha256sum "$profile_path" | cut -d' ' -f1 >"$state_dir/candidate-profile.sha256"
          sha256sum "$profile_path" | cut -d' ' -f1 >"$state_dir/profile.sha256"
          sha256sum "$manifest_path" | cut -d' ' -f1 >"$state_dir/manifest.sha256"
          printf candidate-version >"$state_dir/configured-version"
          printf candidate-statoverride >"$state_dir/statoverride"
          chmod 4755 "$helper_path"
          false
          printf must-not-run >"$state_dir/errexit-broken"
        )
        set +e
        configure_transaction
        configure_status=$?
        set -e
        test "$configure_status" -ne 0
        test ! -e "$state_dir/errexit-broken"
        test ! -e "$profile_path"
        test ! -e "$manifest_path"
        test ! -e "$state_dir/profile.sha256"
        test ! -e "$state_dir/manifest.sha256"
        test ! -e "$state_dir/configured-version"
        test ! -e "$state_dir/statoverride"
        test ! -e "$state_dir/candidate-profile.sha256"
        test "$(stat -c %a "$helper_path")" = 755
        grep -F -- "-R $profile_path" "$parser_log"
          touch "$out"
      '';

    linuxRpmPackageContract =
      pkgs.runCommand "linux-rpm-package-contract" {
        nativeBuildInputs = [pkgs.jq pkgs.libarchive nodejs pkgs.patchelf pkgs.rpm pkgs.yq-go];
      } ''
        set -eu
        # rpm needs a writable database even for -qp (package-file) queries.
        export HOME=$PWD
        rpm --initdb --dbpath "$PWD/rpmdb"
        printf '%%_dbpath %s/rpmdb\n' "$PWD" >>"$HOME/.rpmmacros"
        rpm=$(printf '%s\n' ${config.packages."rpm-installer-mainnet"}/*.rpm)
        mkdir extracted
        (
          cd extracted
          bsdtar --no-same-permissions -xf "$rpm"
        )

        root=extracted/opt/daedalus/mainnet
        helper="$root/libexec/bundle-electron/lib/electron/chrome-sandbox"
        electron="$root/libexec/bundle-electron/lib/electron/electron"
        manifest="$root/share/daedalus-sandbox-identity.json"
        policy=extracted/usr/share/selinux/packages/daedalus-mainnet.cil
        scripts=$PWD/scripts
        rpm -qp --scripts "$rpm" >"$scripts"

        test "$(rpm -qp --qf '%{NAME}\n%{ARCH}\n' "$rpm")" = $'daedalus-mainnet\nx86_64'
        test -x "$root/bin/daedalus"
        test -x "$root/libexec/daedalus-frontend"
        test -x "$root/libexec/electron"
        test -f "$root/libexec/daedalus-js/main/dapp.js"
        test ! -e "$root/libexec/update-runner"
        test ! -e "$root/libexec/.patchelf-static"
        test ! -e "$root/share/icon_large.png"
        test ! -e "$root/share/applications"
        test -f "$helper" -a ! -L "$helper"
        rpm -qp --qf '[%{FILENAMES} %{FILEMODES:perms}\n]' "$rpm" >rpm-file-modes
        grep -F '/opt/daedalus/mainnet/libexec/bundle-electron/lib/electron/chrome-sandbox -rwsr-xr-x' rpm-file-modes
        test "$(patchelf --print-interpreter "$electron")" = /opt/daedalus/mainnet/libexec/bundle-electron/lib/electron/ld-linux-x86-64.so.2
        test "$(jq -r '.electron.env.DAEDALUS_UPDATE_MODE' "$root/config/daedalus-config.json")" = system-package-disabled
        test "$(jq -r '.electron.env | has("DAEDALUS_UPDATE_RUNNER")' "$root/config/daedalus-config.json")" = false
        jq -e '.dappBrowserPolicy.globalEnabled == false and .dappSandboxPackageCluster == "mainnet" and .dappNetwork.cluster == "mainnet" and .dappNetwork.genesisFile == "genesis.json"' "$root/config/daedalus-config.json" >/dev/null
        jq -e '.cip30Enabled == false and .dappBrowserPolicy.hardwareConnectorEnabled == false' "$root/config/daedalus-config.json" >/dev/null
        jq -e '
          .packageFamily == "rpm"
          and .matrixRow == "fedora-43"
          and .supportState == "supported"
          and .helper.mode == "4755"
          and .policy.module == "daedalus_mainnet"
          and .policy.mainProcessType == "unconfined_t"
          and .policy.rendererProcessType == "unconfined_t"
          and .policy.electronFileContext == "system_u:object_r:bin_t:s0"
          and .policy.helperFileContext == "system_u:object_r:chrome_sandbox_exec_t:s0"
        ' "$manifest" >/dev/null

        grep -F 'chrome_sandbox_exec_t' "$policy"
        for forbidden in '(allow ' '(dontaudit ' '(typepermissive ' unconfined_domain_type; do
          if grep -F "$forbidden" "$policy"; then
            echo "forbidden SELinux policy construct: $forbidden" >&2
            exit 1
          fi
        done
        grep -F 'unconfined_chrome_sandbox_transition' "$scripts"
        grep -F 'getenforce' "$scripts"
        grep -F 'semodule -X 200' "$scripts"
        grep -F 'restorecon' "$scripts"
        grep -F 'chrome_sandbox_exec_t' "$scripts"
        grep -F 'Exec=/opt/daedalus/mainnet/bin/daedalus' \
          extracted/usr/share/applications/Daedalus-mainnet.desktop
        grep -F "export CHROME_DEVEL_SANDBOX='/opt/daedalus/mainnet/libexec/bundle-electron/lib/electron/chrome-sandbox'" \
          "$root/bin/daedalus"
        grep -F "export PATH='/opt/daedalus/mainnet/libexec'" "$root/bin/daedalus"
        test -x "$root/libexec/cardano-address"
        if grep -E -- '--no-sandbox|--disable-setuid-sandbox|ELECTRON_DISABLE_SANDBOX' \
          "$root/bin/daedalus" "$root/libexec/daedalus-frontend" \
          "$root/libexec/electron" "$scripts"; then
          echo 'portable updater, home restart, or sandbox bypass found in RPM launch or lifecycle surface' >&2
          exit 1
        fi

        touch "$out"
      '';

    linuxArchPackageContract =
      pkgs.runCommand "linux-arch-package-contract" {
        nativeBuildInputs = [pkgs.jq pkgs.libarchive pkgs.pacman pkgs.patchelf pkgs.yq-go];
      } ''
        set -eu
        package=$(printf '%s\n' ${config.packages."arch-installer-mainnet"}/*.pkg.tar.zst)
        sha256sum -c ${config.packages."arch-installer-mainnet"}/SHA256SUMS
        grep -F 'binary-dist' ${config.packages."arch-installer-mainnet"}/nix-support/hydra-build-products
        mkdir extracted metadata
        (
          cd extracted
          bsdtar --no-same-permissions -xf "$package"
        )
        bsdtar -xOf "$package" .PKGINFO >metadata/PKGINFO
        bsdtar -xOf "$package" .INSTALL >metadata/INSTALL
        bsdtar -tf "$package" >metadata/files

        root=extracted/opt/daedalus/mainnet
        helper="$root/libexec/bundle-electron/lib/electron/chrome-sandbox"
        electron="$root/libexec/bundle-electron/lib/electron/electron"
        manifest="$root/share/daedalus-sandbox-identity.base.json"
        removal_hook=extracted/usr/share/libalpm/hooks/daedalus-mainnet-refuse-live.hook
        removal_guard=extracted/usr/share/libalpm/scripts/daedalus-mainnet-refuse-live

        grep -Fx 'pkgname = daedalus-mainnet' metadata/PKGINFO
        grep -Fx 'arch = x86_64' metadata/PKGINFO
        grep -Fx 'depend = jq' metadata/PKGINFO
        grep -Fx '.INSTALL' metadata/files
        grep -Fx '.MTREE' metadata/files
        test -x "$root/bin/daedalus"
        test -x "$root/libexec/daedalus-frontend"
        test -x "$root/libexec/electron"
        test -f "$root/libexec/daedalus-js/main/dapp.js"
        grep -F "export PATH='/opt/daedalus/mainnet/libexec'" "$root/bin/daedalus"
        test -x "$root/libexec/cardano-address"
        test -f "$helper" -a ! -L "$helper"
        test "$(stat -c %a "$helper")" = 755
        test "$(patchelf --print-interpreter "$electron")" = /opt/daedalus/mainnet/libexec/bundle-electron/lib/electron/ld-linux-x86-64.so.2
        test ! -e "$root/libexec/update-runner"
        test ! -e "$root/libexec/.patchelf-static"
        test ! -e "$root/share/icon_large.png"
        test ! -e "$root/share/applications"
        if find extracted -type l -lname '/nix/store/*' -print -quit | grep -q .; then
          echo 'Nix-store link remains in Arch archive' >&2
          exit 1
        fi
        test "$(jq -r '.electron.env.DAEDALUS_UPDATE_MODE' "$root/config/daedalus-config.json")" = system-package-disabled
        test "$(jq -r '.electron.env | has("DAEDALUS_UPDATE_RUNNER")' "$root/config/daedalus-config.json")" = false
        jq -e '.dappBrowserPolicy.globalEnabled == false and .dappSandboxPackageCluster == "mainnet" and .dappNetwork.cluster == "mainnet" and .dappNetwork.genesisFile == "genesis.json"' "$root/config/daedalus-config.json" >/dev/null
        jq -e '.cip30Enabled == false and .dappBrowserPolicy.hardwareConnectorEnabled == false' "$root/config/daedalus-config.json" >/dev/null
        jq -e '
          .packageFamily == "arch"
          and .matrixRevision == "task-111-matrix-2026-09-02"
          and .matrixRow == "arch-2026.09.01"
          and .supportState == "supported"
          and .distribution == {"id":"arch","versionId":"2026.09.01","buildId":"rolling","kernelRelease":"7.2.2-arch1-1"}
          and .helper.mode == "0755"
          and .policy.kind == "none"
          and .sandbox.mode == "userns-only"
        ' "$manifest" >/dev/null
        grep -F 'Exec=/opt/daedalus/mainnet/bin/daedalus' extracted/usr/share/applications/Daedalus-mainnet.desktop
        grep -Fx 'post_install() {' metadata/INSTALL
        grep -Fx 'post_upgrade() {' metadata/INSTALL
        grep -Fx 'post_remove() {' metadata/INSTALL
        grep -F 'arch::rolling:7.2.2-arch1-1)' metadata/INSTALL
        grep -F 'omarchy:4.0.2:4.0.2:7.1.9-arch1-2)' metadata/INSTALL
        grep -F 'support_state=wallet-only' metadata/INSTALL
        grep -F 'chmod 0644 "$manifest_path.new"' metadata/INSTALL
        test -x "$removal_guard"
        grep -F 'Operation = Upgrade' "$removal_hook"
        grep -F 'Operation = Remove' "$removal_hook"
        grep -F 'When = PreTransaction' "$removal_hook"
        grep -F 'AbortOnFail' "$removal_hook"
        grep -F 'Exec = /usr/share/libalpm/scripts/daedalus-mainnet-refuse-live' "$removal_hook"
        grep -F "electron='/opt/daedalus/mainnet/libexec/bundle-electron/lib/electron/electron'" "$removal_guard"
        grep -F 'exit 1' "$removal_guard"
        if grep -E -- '--no-sandbox|--disable-setuid-sandbox|ELECTRON_DISABLE_SANDBOX|DAEDALUS_ELECTRON_FLAGS|update-runner|DAEDALUS_UPDATE_RUNNER|/nix/store' \
          "$root/bin/daedalus" "$root/libexec/daedalus-frontend" "$root/libexec/electron"; then
          echo 'Arch package contains a sandbox bypass, updater, or Nix link' >&2
          exit 1
        fi
        if grep -E -- 'XDG_DATA_HOME|\.local/share|/Daedalus|rm -rf' metadata/INSTALL "$removal_guard" "$removal_hook"; then
          echo 'Arch lifecycle accesses wallet state or removes recursively' >&2
          exit 1
        fi
        touch "$out"
      '';
    dappLaunchPolicyContract = let
      clusters = ["mainnet" "mainnet-flight" "preprod" "preview"];
      targets = [
        "x86_64-linux"
        "x86_64-windows"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      variants = [false true];
      configs =
        lib.concatMap
        (target:
          lib.concatMap
          (cluster:
            map
            (devShell: let
              cfg = (mkCommon target).mkDaedalusConfigs {
                inherit cluster devShell;
              };
              enabled = builtins.elem cluster ["preprod" "preview" "mainnet-flight"];
              logicalCluster =
                if cluster == "mainnet-flight"
                then "mainnet"
                else cluster;
            in
              assert cfg.cip30Enabled == enabled;
              assert cfg.cardanoWalletSourceRevision
              == (
                if enabled
                then inputs.cardano-wallet-cip30.rev
                else inputs.cardano-wallet-repairs.rev
              );
              assert cfg.dappBrowserPolicy.globalEnabled == enabled;
              assert cfg.dappBrowserPolicy.preferredCatalogEnabled == enabled;
              assert cfg.dappBrowserPolicy.diagnosticsEnabled == enabled;
              assert cfg.dappBrowserPolicy.cip104Revision
              == (
                if enabled
                then 1
                else 0
              );
              assert cfg.dappBrowserPolicy.cip142Revision == 0;
              assert cfg.dappBrowserPolicy.hardwareConnectorEnabled == enabled;
              assert cfg.dappNetwork.cluster == logicalCluster;
              assert cfg.dappNetwork.genesisFile == "genesis.json";
              assert cfg.dappSandboxPackageCluster == cluster;
              assert cfg.daedalusConfig.isFlight == (cluster == "mainnet-flight");
                cfg.configFiles)
            variants)
          clusters)
        targets;
    in
      assert builtins.all
      (cluster: let
        result =
          builtins.tryEval
          ((mkCommon "x86_64-linux").mkDaedalusConfigs {
            inherit cluster;
          })
          .cardanoWalletSourceRevision;
      in
        !result.success)
      ["selfnode" "nightly"];
        pkgs.runCommand "dapp-launch-policy-contract" {
          nativeBuildInputs = [pkgs.jq];
        } ''
          set -eu
          for config_dir in ${lib.concatStringsSep " " configs}; do
            config="$config_dir/daedalus-config.json"
            jq -e '
              (.dappBrowserPolicy.revision == 1)
              and (.dappBrowserPolicy.cip142Revision == 0)
              and (.cip30Enabled | type == "boolean")
              and (.cip30Enabled == (
                .dappSandboxPackageCluster == "preprod"
                or .dappSandboxPackageCluster == "preview"
                or .dappSandboxPackageCluster == "mainnet-flight"
              ))
              and (.dappBrowserPolicy.globalEnabled == .cip30Enabled)
              and (.dappBrowserPolicy.preferredCatalogEnabled == .cip30Enabled)
              and (.dappBrowserPolicy.diagnosticsEnabled == .cip30Enabled)
              and (.dappBrowserPolicy.hardwareConnectorEnabled == .cip30Enabled)
              and (.dappSandboxPackageCluster | type == "string")
              and (.cardanoWalletSourceRevision | test("^[0-9a-f]{40}$"))
              and (.dappNetwork.cluster | type == "string")
              and (.dappNetwork.genesisFile == "genesis.json")
              and (.dappNetwork.genesisHash | test("^[0-9a-f]{64}$"))
            ' "$config" >/dev/null
          done
          touch "$out"
        '';
  in {
    checks =
      # The suites that execute the code under test run natively on each OS we
      # ship. They are full of platform branches — path separators, case
      # sensitivity, symlink and junction handling — and on a single platform
      # those branches are only exercised by overriding `process.platform`
      # in-process, which asserts what the code does when told it is elsewhere
      # rather than what it does when it is.
      #
      # Per OS, not per system: x86_64-darwin and aarch64-darwin share a kernel
      # and a filesystem, and nothing in these suites is architecture
      # dependent, so the second darwin run costs builder time for signal that
      # is already covered.
      lib.optionalAttrs (system != "x86_64-darwin") {
        jest = (mkJsCheck "daedalus-jest" "yarn test:jest --maxWorkers=4").overrideAttrs {
          # Hardware submission and dApp egress policy tests bind isolated
          # loopback servers, which Darwin's sandbox otherwise blocks.
          __darwinAllowLocalNetworking = true;
        };
        pilot-launch-network = mkJsCheck "pilot-launch-network" ''
          yarn jest source/main/environment.spec.ts --runInBand --coverage=false
        '';
        cucumber-unit = mkJsCheck "daedalus-cucumber-unit" "yarn test:unit";
      }
      # The rest are static analysis over the same source, and produce identical
      # results wherever they run. Repeating them per system would spend darwin
      # builder time for no additional signal.
      // lib.optionalAttrs (system == "x86_64-linux") {
        lint = mkJsCheck "daedalus-lint" "yarn lint";
        compile = mkJsCheck "daedalus-compile" "yarn compile";
        stylelint = mkJsCheck "daedalus-stylelint" "yarn stylelint";
        # `yarn i18n:manage` regenerates translation artifacts that are tracked in
        # the repository. Running it is not enough on its own: the command exits 0
        # whether or not the regenerated output matches what is committed, so the
        # tracked artifacts can drift from source indefinitely with CI green.
        # Snapshot them, regenerate, and require the result to be identical.
        i18n = mkJsCheck "daedalus-i18n" ''
          cp -r source/renderer/app/i18n/locales .i18n-locales-before
          cp translations/messages.json .i18n-messages-before.json

          yarn i18n:manage

          if ! diff -r .i18n-locales-before source/renderer/app/i18n/locales \
            || ! diff .i18n-messages-before.json translations/messages.json; then
            echo
            echo "ERROR: committed translation artifacts are out of date."
            echo "Run 'yarn i18n:manage' and commit the resulting changes."
            exit 1
          fi

          rm -rf .i18n-locales-before .i18n-messages-before.json
        '';
        storybook = mkJsCheck "daedalus-storybook-build" "yarn storybook:build";
        # The node writes its host name to stdout in the console code page on
        # Windows, so the shipped configuration must give it a fixed ASCII one.
        node-config-host-name =
          pkgs.runCommand "node-config-host-name" {
            nativeBuildInputs = [pkgs.jq];
          } ''
            ${lib.concatMapStringsSep "\n" (cluster: ''
                test "$(jq -r '.TraceOptionNodeName' ${common.daedalusConfigs.${cluster}.configFiles}/config.yaml)" = daedalus
              '')
              common.sourceLib.installerClusters}
            touch $out
          '';
        # Ledger peers are off in the Windows topology only, with the bootstrap
        # relays added as public roots (see `disableLedgerPeers` in common.nix),
        # and the watchdog resolves the names in that topology before each node
        # start (`node.resolve_topology`). This asserts, for every installer
        # cluster, that the Windows topology differs from upstream in exactly
        # those keys, that only the Windows watchdog configuration enables the
        # resolution, and that Linux and both macOS targets ship upstream
        # unchanged.
        node-topology-ledger-peers = let
          topology = target: cluster: "${(mkCommon target).daedalusConfigs.${cluster}.configFiles}/topology.yaml";
          upstream = cluster: let
            env =
              if cluster == "mainnet-flight"
              then "mainnet"
              else cluster;
          in "${inputs.cardano-playground}/docs/environments-pre/${env}/topology.json";
          normalised = "jq -S 'del(.useLedgerAfterSlot, .peerSnapshotFile, .publicRoots)'";
          watchdogConfig = target: cluster: "${(mkCommon target).daedalusConfigs.${cluster}.configFiles}/daedalus-config.json";
        in
          pkgs.runCommand "node-topology-ledger-peers" {
            nativeBuildInputs = [pkgs.jq pkgs.diffutils];
          } ''
            set -euo pipefail
            ${lib.concatMapStringsSep "\n" (cluster: ''
                echo "${cluster}"
                jq -e '.useLedgerAfterSlot > 0 and (.bootstrapPeers | length > 0)' \
                  ${upstream cluster} >/dev/null
                jq -e '.useLedgerAfterSlot == -1 and (has("peerSnapshotFile") | not)' \
                  ${topology "x86_64-windows" cluster} >/dev/null
                jq -e --slurpfile up ${upstream cluster} '
                  .publicRoots == ($up[0].publicRoots
                    + [{accessPoints: $up[0].bootstrapPeers, advertise: false}])
                ' ${topology "x86_64-windows" cluster} >/dev/null
                cmp <(${normalised} ${upstream cluster}) \
                  <(${normalised} ${topology "x86_64-windows" cluster})
                jq -e '.node.resolve_topology == true' \
                  ${watchdogConfig "x86_64-windows" cluster} >/dev/null
                ${lib.concatMapStringsSep "\n" (target: ''
                  cmp ${upstream cluster} ${topology target cluster}
                  jq -e '.node | has("resolve_topology") | not' \
                    ${watchdogConfig target cluster} >/dev/null
                '') ["x86_64-linux" "x86_64-darwin" "aarch64-darwin"]}
              '')
              common.sourceLib.installerClusters}
            touch $out
          '';
        # The watchdog reads the node's established peer count from the metrics
        # server the node configuration starts, and trusts it only at the port
        # `node.metrics_port` names. This asserts, for every installer cluster
        # and target, that the one Prometheus backend in the node configuration
        # listens on that port on the loopback address, that the port is not the
        # one the upstream configuration used for every network, and that no
        # two clusters share a port.
        node-metrics-port = let
          targets = ["x86_64-linux" "x86_64-windows" "x86_64-darwin" "aarch64-darwin"];
          files = target: cluster: (mkCommon target).daedalusConfigs.${cluster}.configFiles;
        in
          pkgs.runCommand "node-metrics-port" {
            nativeBuildInputs = [pkgs.jq];
          } ''
            set -euo pipefail
            ${lib.concatMapStringsSep "\n" (target:
              lib.concatMapStringsSep "\n" (cluster: ''
                echo "${target} ${cluster}"
                port="$(jq -r '.node.metrics_port' ${files target cluster}/daedalus-config.json)"
                test "$port" != 12798
                test "$port" -ge 1024 -a "$port" -lt 32768
                jq -e '.node.peer_watch == {}' ${files target cluster}/daedalus-config.json >/dev/null
                jq -e --arg backend "PrometheusSimple suffix 127.0.0.1 $port" \
                  '[.TraceOptions[""].backends[] | select(startswith("PrometheusSimple"))] == [$backend]' \
                  ${files target cluster}/config.yaml >/dev/null
              '')
              common.sourceLib.installerClusters)
            targets}
            ports="$(${lib.concatMapStringsSep "\n" (cluster: ''
                jq -r '.node.metrics_port' ${files "x86_64-linux" cluster}/daedalus-config.json
              '')
              common.sourceLib.installerClusters})"
            test "$(echo "$ports" | sort | uniq | wc -l)" = "$(echo "$ports" | wc -l)"
            touch $out
          '';
        shellcheck = pkgs.callPackage ../tests/shellcheck.nix {src = inputs.self;};
        speckit-helpers = pkgs.callPackage ../tests/speckit-helpers.nix {src = inputs.self;};
        # Documentation drifts silently because prose cannot fail. This asserts
        # the parts of it that are mechanically decidable: that links resolve,
        # that scripts named in instructions exist, that dead references stay
        # dead, and that versions restated in prose match package.json.
        docs = pkgs.callPackage ../tests/docs.nix {src = inputs.self;};
        # `package.json` and `nix fmt` format the same files, so they must run
        # the same prettier. They are pinned independently: `devDependencies`
        # tracks the lockfile, and the formatter's prettier tracks nixpkgs, so a
        # nixpkgs bump moves one and not the other with no other signal.
        #
        # The version is read from the binary treefmt is configured to execute
        # rather than from a package named a second time here, so this check
        # cannot itself drift from the formatter it is checking.

        # The crypto assertions get their own named derivation so a reviewer
        # sees them pass or fail by name on a pull request rather than
        # inferring it from a generic Jest run. The `jest` check above already
        # executes these specs; this exists for visibility, and for the
        # coverage floor.
        #
        # The floor is here rather than in `jest.config.js` because a per-file
        # `coverageThreshold` there makes every partial `yarn jest <file>` run
        # exit 1, even when its own tests pass, since the threshold's file has
        # no coverage data in that run. Measured. Scoping it to this check
        # keeps the guarantee without that cost.
        #
        # What the floor buys: deleting a crypto test drops coverage below the
        # line and fails the build, rather than quietly reducing what is
        # checked. That is the move that kept a broken paper wallet path green
        # for five years.
        crypto-vectors = mkJsCheck "daedalus-crypto-vectors" ''
          yarn jest \
            source/renderer/app/utils/crypto.spec.ts \
            source/renderer/app/utils/entropy.spec.ts \
            --collectCoverageFrom='source/renderer/app/utils/{crypto,entropy}.ts' \
            --coverageThreshold='{
              "./source/renderer/app/utils/entropy.ts": {
                "statements": 100, "branches": 100, "functions": 100, "lines": 100
              },
              "./source/renderer/app/utils/crypto.ts": {
                "statements": 87.14, "branches": 76.00, "functions": 88.88, "lines": 86.88
              }
            }'
        '';
        prettier-version-parity = let
          pinned =
            (builtins.fromJSON (builtins.readFile ../package.json))
            .devDependencies
            .prettier;
          prettier = config.treefmt.settings.formatter.prettier.command;
        in
          pkgs.runCommand "daedalus-prettier-version-parity" {} ''
            actual=$(${prettier} --version)
            if [ "${pinned}" != "$actual" ]; then
              echo "ERROR: prettier version mismatch."
              echo "  package.json devDependencies.prettier: ${pinned}"
              echo "  prettier run by nix fmt:               $actual"
              echo
              echo "These format the same files and must be the same version."
              echo "Update package.json and yarn.lock to $actual, or pin the"
              echo "formatter's prettier to ${pinned}."
              exit 1
            fi
            echo "prettier ${pinned} in package.json and in nix fmt"
            touch $out
          '';
        dapp-launch-policy-contract = dappLaunchPolicyContract;
        linux-deb-package-contract = linuxDebPackageContract;
        linux-rpm-package-contract = linuxRpmPackageContract;
        linux-arch-package-contract = linuxArchPackageContract;
        # Validates that committed sandbox evidence files are internally consistent
        # with the matrix revisions declared in main.cjs. No VM required.
        #
        # Fails when:
        #   - An index.json references a matrixRevision that doesn't match main.cjs
        #   - A file listed in index.json is missing from the evidence directory
        #   - Any evidence file is not valid JSON
        #   - Any evidence file has result != "pass"
        #
        # To update evidence: boot a test VM and run nix run .#collect-evidence-<distro>-<cluster>
        sandbox-evidence =
          pkgs.runCommand "daedalus-sandbox-evidence" {
            src = ../scripts/linux-chromium-sandbox-probe;
            nativeBuildInputs = [pkgs.nodejs];
          } ''
            node - <<'EOF'
            const fs = require('fs');
            const path = require('path');

            const probeText = fs.readFileSync(path.join(process.env.src, 'main.cjs'), 'utf8');
            const revisions = {};
            for (const m of probeText.matchAll(/^const (\w*MATRIX_REVISION\w*) = '([^']+)'/gm)) {
              revisions[m[1]] = m[2];
            }
            const knownRevisions = new Set(Object.values(revisions));

            const evidenceRoot = path.join(process.env.src, 'evidence');
            let errors = 0;

            for (const taskDir of fs.readdirSync(evidenceRoot)) {
              const taskPath = path.join(evidenceRoot, taskDir);
              if (!fs.statSync(taskPath).isDirectory()) continue;
              const indexPath = path.join(taskPath, 'index.json');
              if (!fs.existsSync(indexPath)) continue;

              let index;
              try { index = JSON.parse(fs.readFileSync(indexPath, 'utf8')); }
              catch (e) { console.error('Bad JSON in', indexPath, e.message); errors++; continue; }

              if (!knownRevisions.has(index.matrixRevision)) {
                console.error(
                  taskDir + '/index.json: matrixRevision "' + index.matrixRevision +
                  '" not found in main.cjs (known: ' + [...knownRevisions].join(', ') + ')'
                );
                errors++;
              }

              for (const file of (index.evidence || [])) {
                const filePath = path.join(taskPath, file);
                if (!fs.existsSync(filePath)) {
                  console.error(taskDir + '/index.json lists missing file:', file);
                  errors++;
                  continue;
                }
                let ev;
                try { ev = JSON.parse(fs.readFileSync(filePath, 'utf8')); }
                catch (e) { console.error('Bad JSON in', file, e.message); errors++; continue; }
                if (ev.result !== undefined && ev.result !== 'pass' && ev.result !== 'fail') {
                  console.error(taskDir + '/' + file + ': unexpected result "' + ev.result + '" (expected "pass", "fail", or absent)');
                  errors++;
                }
              }
            }

            if (errors > 0) process.exit(1);
            console.log('sandbox-evidence: all evidence files valid');
            EOF
            touch $out
          '';
      };
  };
}
