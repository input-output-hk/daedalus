# Inlines: lib/windows-build.nix, lib/nsis.nix, lib/nsis-inner.nix, lib/fastlist.nix
# Provides _module.args.windowsBuild for x86_64-linux perSystem modules (cross-compile to Windows).
{inputs, ...}: {
  perSystem = {
    common,
    mkCommon,
    linuxBuild,
    pkgs,
    system,
    lib,
    ...
  }:
    lib.mkIf (system == "x86_64-linux") (let
      # common.nix with targetSystem="x86_64-windows" for wallet/node package selection,
      # but pkgs is x86_64-linux (actual build pkgs).
      commonWindows = mkCommon "x86_64-windows";

      # We use the linux common for build tools, but windows common for target packages:
      sourceLib = common.sourceLib;
      inherit (sourceLib) installerClusters;
      originalPackageJson = common.originalPackageJson;
      commonSources = common.commonSources;
      electronVersion = common.electronVersion;
      srcWithoutNix = common.srcWithoutNix;
      yarn = common.yarn;
      nodejs = common.nodejs;
      yarn2nix = common.yarn2nix;

      # Windows-target items from windows common:
      cardano-watchdog = commonWindows.cardano-watchdog;
      pilotProfiles = common.installerProducts.pilot.profiles;
      pilotProfileConfigurations = lib.genAttrs pilotProfiles (cluster:
        commonWindows.mkDaedalusConfigs {
          inherit cluster;
          product = "pilot";
        });
      daedalus-bridge = commonWindows.daedalus-bridge // {pilot = commonWindows.daedalus-bridge.mainnet-flight;};
      daedalusConfigs =
        commonWindows.daedalusConfigs
        // {
          pilot =
            pilotProfileConfigurations.mainnet-flight
            // {
              installerConfig =
                pilotProfileConfigurations.mainnet-flight.installerConfig
                // {
                  spacedName = "Daedalus Pilot";
                  installDirectory = "Daedalus Pilot";
                  uglyName = "daedalus-pilot";
                };
            };
        };
      cardanoWalletVersion = commonWindows.cardanoWalletVersion;
      cardanoNodeVersionFor = commonWindows.cardanoNodeVersionFor;
      patchElectronRebuild = common.patchElectronRebuild;
      setupCacheAndGypDirs = common.setupCacheAndGypDirs;
      temporaryNodeModulesPatches = common.temporaryNodeModulesPatches;

      genClusters = lib.genAttrs (installerClusters ++ ["pilot"] ++ sourceLib.experimentalClustersFor "x86_64-windows");

      # node_modules is reused from Linux build
      node_modules = linuxBuild.node_modules;

      # ---------------------------------------------------------------------------
      # Inlined fastlist.nix
      # ---------------------------------------------------------------------------
      fastlist = pkgs.pkgsCross.mingwW64.stdenv.mkDerivation {
        name = "fastlist";
        src = pkgs.fetchFromGitHub {
          owner = "MarkTiedemann";
          repo = "fastlist";
          rev = "65a9eaefa802fc4d3d3095f01a0321fd073a9098";
          sha256 = "0mw6x54n7bmi0fqw8drahcfk6yv232mymp476gy75h1sclk90fsa";
        };
        buildCommand = ''
          unpackPhase
          cd $sourceRoot
          mkdir -p $out/bin/
          $CC fastlist.cpp -o $out/bin/fastlist.exe
        '';
      };

      nsis = pkgs.nsis;

      wine = pkgs.wine.override {wineBuild = "wine32";};
      wine64 = pkgs.wine.override {wineBuild = "wineWow";};

      windowsSources = {
        electron = pkgs.fetchurl {
          url = "https://github.com/electron/electron/releases/download/v${electronVersion}/electron-v${electronVersion}-win32-x64.zip";
          hash = "sha256-QaH/oFQcsPLJuf6SDdLO8Xk60Ooq2hqVgpWIgPTRsjw=";
        };

        # XXX: normally, node-gyp would download it only for Windows
        node-lib = pkgs.fetchurl {
          name = "node.lib-${electronVersion}";
          url = "https://electronjs.org/headers/v${electronVersion}/win-x64/node.lib";
          hash = "sha256-CmovRLaKeno0QNCvk2I7yKxDQvl0v75pC++NV4uAOJg=";
        };
      };

      electron-cache = pkgs.runCommand "electron-cache" {} ''
        # newer style
        mkdir -p $out/${commonSources.electronCacheHash}/
        ln -sv ${windowsSources.electron} $out/${commonSources.electronCacheHash}/electron-v${electronVersion}-win32-x64.zip
        mkdir $out/httpsgithub.comelectronelectronreleasesdownloadv${electronVersion}electron-v${electronVersion}-win32-x64.zip
        ln -s ${windowsSources.electron} $out/httpsgithub.comelectronelectronreleasesdownloadv${electronVersion}electron-v${electronVersion}-win32-x64.zip/electron-v${electronVersion}-win32-x64.zip
      '';

      electronHeadersWithNodeLib =
        pkgs.runCommandLocal "electron-headers" {
          inherit (commonSources.electronHeaders) src;
        } ''
          mkdir $out
          tar -xf $src -C $out
          chmod -R +w $out
          echo 9 >$out/installVersion
          mkdir -p $out/Release
          ln -s ${windowsSources.node-lib} $out/Release/node.lib
        '';

      fresherPkgs = import (pkgs.fetchFromGitHub {
        owner = "NixOS";
        repo = "nixpkgs";
        rev = "17a689596b72d1906883484838eb1aaf51ab8001"; # nixos-unstable on 2023-05-15T08:29:41Z
        hash = "sha256-YPLMeYE+UzxxP0qbkBzv3RBDvyGR5I4d7v2n8dI3+fY=";
      }) {inherit (pkgs) system;};

      # libgsf 1.14.59 treats malloc(0) returning NULL as an OOM when
      # reading empty MSI streams. Keep the stream length at zero while
      # allocating a nonempty backing buffer; retain msitools' full tests.
      msiTools = pkgs.msitools.override {
        libgsf = pkgs.libgsf.overrideAttrs (old: {
          postPatch =
            (old.postPatch or "")
            + ''
              substituteInPlace gsf/gsf-infile-msole.c \
                --replace-fail 'g_try_new (guint8, child->stream.buf_size)' \
                  'g_try_new (guint8, MAX (1, child->stream.buf_size))'
            '';
        });
      };

      msvc-wine = pkgs.stdenv.mkDerivation {
        name = "msvc-wine";
        src = pkgs.fetchFromGitHub {
          owner = "mstorsjo";
          repo = "msvc-wine";
          rev = "c4fd83d53689f30ae6cfd8e9ef1ea01712907b59"; # 2023-05-09T21:52:05Z
          hash = "sha256-hA11dIOIL9sta+rwGb2EwWrEkRm6nvczpGmLZtr3nHI=";
        };
        buildInputs = [
          (pkgs.python3.withPackages (ps: with ps; [six]))
        ];
        configurePhase = ":";
        buildPhase = ":";
        installPhase = ''
          sed -r 's,msiextract,${msiTools}/bin/\0,g' -i vsdownload.py
          mkdir -p $out/libexec
          cp -r . $out/libexec/.
        '';
      };

      msvc-cache = let
        version = "16";
        # The major-version channel moves on every servicing release. Pin its
        # installer manifest so the fixed-output cache remains reproducible.
        # This selects VS 2019 16.11.64 and MSVC toolset 14.29.30159 for native modules.
        manifest = pkgs.fetchurl {
          name = "msvc-16.11.64.manifest";
          url = "https://download.visualstudio.microsoft.com/download/pr/9dfa6103-935a-41ed-96c8-2c46a53e6e9b/058a4ec1f0743bccc871b17b3a13e2fe35c2182a5f7dc0efc7cee8bc05e9245d/VisualStudio.vsman";
          hash = "sha256-GDLYWiNIfihHVscdQKqTPHpPznkr28QFNbHmDl4jpZM=";
        };
      in
        pkgs.stdenv.mkDerivation {
          name = "msvc-cache-${version}";
          inherit version;
          outputHashMode = "recursive";
          outputHashAlgo = "sha256";
          outputHash = "sha256-alyfdR+QnPiaA7xFundXZhq6ybCZfGwn5VR+kcgIrhI=";
          buildInputs = [];
          dontUnpack = true;
          dontConfigure = true;
          NIX_SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
          buildPhase = ''
            mkdir -p $out
            ${msvc-wine}/libexec/vsdownload.py --accept-license \
              --manifest ${manifest} \
              --save-manifest \
              --only-download --cache $out --dest ./
            cp -v *.manifest $out/.
          '';
          dontInstall = true;
        };

      msvc-installed = pkgs.stdenv.mkDerivation {
        name = "msvc-installed-${msvc-cache.version}";
        inherit (msvc-cache) version;
        dontUnpack = true;
        dontConfigure = true;
        buildPhase = ''
          mkdir -p $out
          ${msvc-wine}/libexec/vsdownload.py --accept-license \
            --manifest ${msvc-cache}/*.manifest \
            --keep-unpack --cache ${msvc-cache} --dest $out/
          mv $out/unpack/MSBuild $out/
        '';
        dontInstall = true;
      };

      native = rec {
        # XXX: Node.js 24 OOMs in V8 SegmentedTable subspace init under Wine 8.0.
        nativeNodejsVersion = "20.20.2";
        nodejs = pkgs.fetchzip {
          url = "https://nodejs.org/dist/v${nativeNodejsVersion}/node-v${nativeNodejsVersion}-win-x64.zip";
          hash = "sha256-uWoUlUXgejupc2ETcAoBTYcg65cMiNvvb8qseKodLCk=";
        };

        python = pkgs.fetchzip {
          url = "https://www.python.org/ftp/python/3.10.11/python-3.10.11-embed-amd64.zip";
          hash = "sha256-p83yidrRg5Rz1vQpyRuZCb5F+s3ddgHt+JakPjgFgUc=";
          stripRoot = false;
        };
      };

      nativeModules = pkgs.stdenv.mkDerivation {
        name = "daedalus-native-modules";
        src = common.srcLockfiles;
        nativeBuildInputs =
          [yarn nodejs]
          ++ (with fresherPkgs; [
            wineWowPackages.stableFull
            fontconfig
            winetricks
            samba
          ])
          ++ (with pkgs; [pkg-config jq file procps])
          ++ [pkgs.python3];
        buildInputs = with pkgs; [libusb1];
        configurePhase =
          setupCacheAndGypDirs
          + ''
            # Grab all cached `node_modules` from above:
            cp -r ${node_modules}/. ./
            chmod -R +w .
          '';
        FONTCONFIG_FILE = fresherPkgs.makeFontsCache {
          fontDirectories = with fresherPkgs; [
            dejavu_fonts
            freefont_ttf
            gyre-fonts
            liberation_ttf
            noto-fonts-emoji
            unifont
            winePackages.fonts
            xorg.fontcursormisc
            xorg.fontmiscmisc
          ];
        };
        buildPhase = let
          mkSection = title: ''
            echo ' '
            echo ' '
            echo ' '
            echo ' '
            echo ' '
            echo '===================== '${pkgs.lib.escapeShellArg title}' ====================='
          '';
          completeHack = "rebuild-complete-hack-bnlzMmdjbXB5emozNWFndGx1bnd5dnh5";
        in ''
          ${pkgs.xvfb-run}/bin/xvfb-run \
            --server-args="-screen 0 1920x1080x24 +extension GLX +extension RENDER -ac -noreset" \
            ${pkgs.writeShellScript "wine-setup-inside-xvfb" ''
            set -euo pipefail

            ${mkSection "Setting Windows system version"}
            winetricks -q win10

            ${mkSection "Setting up env and symlinks in standard locations"}

            # Symlink Windows SDK in a standard location:
            lx_program_files="$HOME/.wine/drive_c/Program Files (x86)"
            mkdir -p "$lx_program_files"
            ln -svf ${msvc-installed}/kits "$lx_program_files/Windows Kits"

            # Symlink VC in a standard location:
            vc_versionYear="$(jq -r .info.productLineVersion <${msvc-cache}/*.manifest)"
            lx_VSINSTALLDIR="$lx_program_files/Microsoft Visual Studio/$vc_versionYear/Community"
            mkdir -p "$lx_VSINSTALLDIR"
            ln -svf ${msvc-installed}/VC "$lx_VSINSTALLDIR"/
            ln -svf ${msvc-installed}/MSBuild "$lx_VSINSTALLDIR"/

            export VCINSTALLDIR="$(winepath -w "$lx_VSINSTALLDIR/VC")\\"
            export VCToolsVersion="$(ls ${msvc-installed}/VC/Tools/MSVC | head -n1)"
            export VCToolsInstallDir="$(winepath -w "$lx_VSINSTALLDIR/VC/Tools/MSVC/$VCToolsVersion")\\"
            export VCToolsRedistDir="$(winepath -w "$lx_VSINSTALLDIR/VC/Redist/MSVC/$VCToolsVersion")\\"

            export ClearDevCommandPromptEnvVars=false

            export VSINSTALLDIR="$(winepath -w "$lx_VSINSTALLDIR")\\"

            lx_WindowsSdkDir=("$lx_program_files/Windows Kits"/*)
            export WindowsSdkDir="$(winepath -w "$lx_WindowsSdkDir")\\"

            set -x

            wine reg ADD 'HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Microsoft SDKs\Windows\v10.0' \
              /v 'InstallationFolder' /t 'REG_SZ' /d "$WindowsSdkDir" /f

            wine reg ADD 'HKEY_LOCAL_MACHINE\SOFTWARE\Microsoft\Windows Kits\Installed Roots' \
              /v 'KitsRoot10' /t 'REG_SZ' /d "$WindowsSdkDir" /f

            set +x

            ${mkSection "Preparing the 'info' structure"}
            jq --null-input \
              --arg msBuild      "$(winepath -w "$lx_VSINSTALLDIR/MSBuild/Current/Bin/MSBuild.exe")" \
              --arg path         "$VCINSTALLDIR" \
              --arg sdk          "$(ls ${msvc-installed}/kits/10/Include | head -n1)" \
              --arg toolset      "$(ls "$lx_VSINSTALLDIR/VC/Redist/MSVC" | grep -E '^v[0-9]+$')" \
              --arg version      "$(jq -r .info.productDisplayVersion <${msvc-cache}/*.manifest)" \
              --arg versionMajor "$(jq -r .info.productDisplayVersion <${msvc-cache}/*.manifest | cut -d. -f1)" \
              --arg versionMinor "$(jq -r .info.productDisplayVersion <${msvc-cache}/*.manifest | cut -d. -f2)" \
              --arg versionYear  "$(jq -r .info.productLineVersion    <${msvc-cache}/*.manifest)" \
              '{$msBuild,$path,$sdk,$toolset,$version,$versionMajor,$versionMinor,$versionYear}' \
              > vs-info.json

            ${mkSection "Stubbing node_modules/node-gyp/lib/find-visualstudio.js"}
            (
              cat <<<${pkgs.lib.escapeShellArg ''
              'use strict'
              async function findVisualStudio(nodeSemver, configMsvsVersion) {
                return (
            ''}
              cat vs-info.json
              cat <<<${pkgs.lib.escapeShellArg ''
                );
              }
              module.exports = { findVisualStudio }
            ''}
            ) >node_modules/node-gyp/lib/find-visualstudio.js
            cat node_modules/node-gyp/lib/find-visualstudio.js

            ${mkSection "Setting WINEPATH"}
            export WINEPATH="$(winepath -w ${native.nodejs});$(winepath -w ${native.python})"

            ${mkSection "Removing all symlinks to /nix/store (mostly python3)"}
            while IFS= read -r -d ''' symlink; do
              case "$(readlink "$symlink")" in
                /nix/store/*) rm -v "$symlink" ;;
              esac
            done < <(find node_modules -type l -print0)

            ${mkSection "Patching node_modules"}
            # Point electron-rebuild to the correct Node (Electron) headers location:
            ${patchElectronRebuild}/bin/* \
              "$(winepath -w ${electronHeadersWithNodeLib.src} | sed -r 's,\\,\\\\\\\\,g')" \
              "$(winepath -w ${electronHeadersWithNodeLib}     | sed -r 's,\\,\\\\\\\\,g')"

            ${mkSection "Running @electron/rebuild"}
            lx_electron_rebuild_bin="$(readlink -f node_modules/.bin/electron-rebuild)"
            export electron_rebuild_bin="$(winepath -w "$lx_electron_rebuild_bin")"

            # XXX: for some reason the build hangs (only on Cicero!) after outputting "Rebuild Complete":
            sed -r '/Rebuild Complete/a fs.writeFileSync("${completeHack}", "");' -i "$lx_electron_rebuild_bin"

            (
              while true ; do
                if [ -e ${completeHack} ] ; then
                  echo "Found ${completeHack}, killing node.exe among:"

                  ps aux | cat

                  pkill -9 node.exe || true
                  break
                else
                  sleep 2
                fi
              done
            ) &
            wine_killer_pid=$!

            wine ${native.nodejs}/node.exe "$electron_rebuild_bin" -f -w usb || {
              real_ec=$?
              if [ -e ${completeHack} ] ; then
                echo "Wine would return $real_ec, but ${completeHack} exists"
                exit 0
              else
                exit $real_ec
              fi
            }
            kill $wine_killer_pid || true

            # XXX: We're running in a separate namespace, so this is fine.
            while pgrep wine >/dev/null ; do
              ${mkSection "Wine is still running in the background, will try to kill it"}
              echo 'All remaining processes:'
              ps aux | cat

              sleep 1
              pkill -9 wine || true
              sleep 4
            done
          ''}
        '';
        installPhase = ''
          mkdir -p $out/build/Release
          cp node_modules/usb/build/Release/usb_bindings.node        $out/build/Release/
          cp node_modules/node-hid/build/Release/HID.node            $out/build/Release/

          # make sure they're for Windows
          find $out -iname '*.node' | while IFS= read -r ext ; do
            file "$ext" | grep -F 'MS Windows' || {
              echo "fatal: $ext is not built for MS Windows (shouldn't happen)"
              exit 2
            }
          done

          cp -r $out/build/Release $out/build/Debug
        '';
      };

      nativeModulesZip =
        pkgs.runCommand "win64-native-modules" {
          buildInputs = with pkgs; [zip];
        } ''
          mkdir -p $out

          (
            cd ${nativeModules}
            zip -ry $out/native-modules-${sourceLib.buildRevShort}-x86_64-windows.zip .
          )

          # Make it downloadable from Hydra:
          mkdir -p $out/nix-support
          echo "file binary-dist \"$(echo $out/*.zip)\"" >$out/nix-support/hydra-build-products
        '';

      windowsIcons = genClusters (cluster: let
        buildInputs = with pkgs; [imagemagick];
        srcCluster =
          if cluster == "pilot"
          then "mainnet-flight"
          else if builtins.pathExists (../../../installers/icons + "/${cluster}")
          then cluster
          else "mainnet";
      in
        pkgs.runCommand "windows-icons-${cluster}" {inherit buildInputs;} ''
          mkdir -p $out/${cluster} $out
          cp -r ${../../../installers/icons + "/${srcCluster}"}/. $out/${cluster}/.
          cp ${../../../installers/icons/installBanner.bmp} $out/installBanner.bmp
          cd $out/${cluster}
          rm *.ico *.ICO || true
          for f in *.png ; do
            if [ "$f" == 1024x1024.png ] || [ "$f" == 512x512.png ] ; then continue ; fi
            convert "$f" "''${f%.png}.ico"
          done
          convert 16x16.png 24x24.png 32x32.png 48x48.png 64x64.png 128x128.png 256x256.png ${cluster}.ico
        '');

      nsisFiles = genClusters (cluster:
        if cluster == "pilot"
        then
          import ../../../packaging/windows/pilot-installer.nix {
            inherit pkgs lib;
            profiles = pilotProfiles;
            configurations = pilotProfileConfigurations;
            version = originalPackageJson.version;
            filename = "daedalus-${originalPackageJson.version}-${toString sourceLib.buildCounter}-pilot-${sourceLib.buildRevShort}-x86_64-windows.exe";
          }
        else let
          ic = daedalusConfigs.${cluster}.installerConfig;
          # The directory below APPDATA that holds the state.
          stateDirectory = ic.stateDirectory or ic.installDirectory;
          # DLLs an experimental network's node and wallet bring beyond the
          # ones below, from its entry in packaging/experimental-networks.toml.
          extraFiles = sourceLib.experimentalNetworks.${cluster}.windows.extra-files or [];
          ver = sourceLib.versionFor cluster;
          verParts = lib.splitString "." ver;
          viProductVersion =
            if builtins.length verParts == 4
            then ver
            else "0.0.0.0";
          versionMajor =
            if builtins.length verParts == 4
            then builtins.elemAt verParts 0
            else "0";
          versionMinor =
            if builtins.length verParts == 4
            then builtins.elemAt verParts 1
            else "0";
          # PowerShell that lists the processes running from $INSTDIR in $l, except the
          # installer that started it, with the backend executable names in $b.
          # Dollar signs are doubled for NSIS.
          psFilter = "$$p = $$env:DAEDALUS_INSTDIR.TrimEnd('\\') + '\\'; $$b = 'cardano-node.exe','cardano-wallet.exe','cardano-cli.exe','cardano-address.exe','mithril-client.exe','snapshot-converter.exe'; $$a = @(Get-CimInstance Win32_Process -ErrorAction Stop); $$n = ($$a | Where-Object { $$_.ProcessId -eq $$PID }).ParentProcessId; $$l = @($$a | Where-Object { $$_.ExecutablePath -and $$_.ExecutablePath.StartsWith($$p, [StringComparison]::OrdinalIgnoreCase) -and $$_.ProcessId -ne $$n });";
          guardStrings = ''
            ; The Japanese slots hold the English text.
            LangString AppRunning ''${LANG_ENGLISH} "${ic.spacedName} is still running. Quit ${ic.spacedName}, then click Retry. Cancel stops without changing anything."
            LangString AppRunning ''${LANG_JAPANESE} "${ic.spacedName} is still running. Quit ${ic.spacedName}, then click Retry. Cancel stops without changing anything."
            LangString BackendLeft ''${LANG_ENGLISH} "Programs of the installed version are still running, but ${ic.spacedName} is not, for example cardano-wallet.exe or cardano-node.exe. They must end before continuing. End them now? Ending cardano-node.exe this way can make ${ic.spacedName} verify the whole blockchain database the next time it starts."
            LangString BackendLeft ''${LANG_JAPANESE} "Programs of the installed version are still running, but ${ic.spacedName} is not, for example cardano-wallet.exe or cardano-node.exe. They must end before continuing. End them now? Ending cardano-node.exe this way can make ${ic.spacedName} verify the whole blockchain database the next time it starts."
            LangString StillRunning ''${LANG_ENGLISH} "${ic.spacedName} or programs of the installed version are still running. Nothing was changed. Quit them and try again."
            LangString StillRunning ''${LANG_JAPANESE} "${ic.spacedName} or programs of the installed version are still running. Nothing was changed. Quit them and try again."
            LangString CheckFailed ''${LANG_ENGLISH} "Could not check whether ${ic.spacedName} is running. Nothing was changed. Quit ${ic.spacedName} and try again."
            LangString CheckWarning ''${LANG_ENGLISH} "Could not check whether ${ic.spacedName} is still running. Make sure ${ic.spacedName} is closed, then select OK to continue. Cancel stops without changing anything."
            LangString CheckWarning ''${LANG_JAPANESE} "Could not check whether ${ic.spacedName} is still running. Make sure ${ic.spacedName} is closed, then select OK to continue. Cancel stops without changing anything."
            LangString CheckFailed ''${LANG_JAPANESE} "Could not check whether ${ic.spacedName} is running. Nothing was changed. Quit ${ic.spacedName} and try again."
          '';
          guardFunctions = prefix: ''
            ; Exit code of ${prefix}ProbeInstall: 0 nothing from $INSTDIR is running, 10 something
            ; other than the backend executables is (the app, its helpers, the watchdog),
            ; 11 only backend executables are, 20 the check itself failed. The installer
            ; that runs the check is not counted. PowerShell is the 64-bit one when the
            ; installer runs as a 32-bit process on 64-bit Windows.
            Function ${prefix}ProbeInstall
              System::Call 'Kernel32::SetEnvironmentVariableW(t "DAEDALUS_INSTDIR", t "$INSTDIR") i .r0'
              StrCpy $R8 "$WINDIR\Sysnative\WindowsPowerShell\v1.0\powershell.exe"
              IfFileExists $R8 havePs
              StrCpy $R8 "$SYSDIR\WindowsPowerShell\v1.0\powershell.exe"
            havePs:
              nsExec::Exec `"$R8" -NoProfile -NonInteractive -Command "try { ${psFilter} if (-not $$l.Count) { exit 0 }; if (@($$l | Where-Object { $$b -notcontains $$_.Name }).Count) { exit 10 }; exit 11 } catch { exit 20 }"`
              Pop $R9
              StrCmp $R9 0 probeDone
              StrCmp $R9 10 probeDone
              StrCmp $R9 11 probeDone
              StrCpy $R9 20
            probeDone:
            FunctionEnd

            ; Ends the backend executables running from $INSTDIR. Returns 10 without ending
            ; anything when a program that is not a backend executable runs from there.
            Function ${prefix}StopLeftovers
              System::Call 'Kernel32::SetEnvironmentVariableW(t "DAEDALUS_INSTDIR", t "$INSTDIR") i .r0'
              StrCpy $R8 "$WINDIR\Sysnative\WindowsPowerShell\v1.0\powershell.exe"
              IfFileExists $R8 havePs
              StrCpy $R8 "$SYSDIR\WindowsPowerShell\v1.0\powershell.exe"
            havePs:
              nsExec::Exec `"$R8" -NoProfile -NonInteractive -Command "try { ${psFilter} if (@($$l | Where-Object { $$b -notcontains $$_.Name }).Count) { exit 10 }; $$l | ForEach-Object { Stop-Process -Id $$_.ProcessId -Force -ErrorAction SilentlyContinue }; exit 0 } catch { exit 20 }"`
              Pop $R9
              StrCmp $R9 0 stopDone
              StrCmp $R9 10 stopDone
              StrCpy $R9 20
            stopDone:
            FunctionEnd

            ; Stops unless nothing runs from $INSTDIR. The app and its backend get 30
            ; checks, about a minute, to exit, as when the watchdog starts the installer
            ; for an update. After that the user quits the app (Retry or Cancel), or agrees
            ; to end backend programs left without it. When the check cannot run, the user
            ; may continue after confirming that the app is closed. A silent run cannot
            ; ask and stops instead.
            Function ${prefix}CheckInstallStopped
              IfFileExists "$INSTDIR\*.*" 0 stoppedOk
              StrCpy $R0 0
            waitLoop:
              Call ${prefix}ProbeInstall
              StrCmp $R9 0 stoppedOk
              StrCmp $R9 20 decide
              IntOp $R0 $R0 + 1
              IntCmp $R0 30 decide 0 decide
              DetailPrint "Waiting for ${ic.spacedName} to stop ($R0/30)..."
              Sleep 1000
              Goto waitLoop
            decide:
              StrCmp $R9 0 stoppedOk
              StrCmp $R9 20 checkFailed
              StrCmp $R9 11 backendOnly
              IfSilent stillRunning
              MessageBox MB_RETRYCANCEL|MB_ICONEXCLAMATION "$(AppRunning)" IDRETRY retry
              Goto stillRunning
            retry:
              Call ${prefix}ProbeInstall
              Goto decide
            backendOnly:
              IfSilent stillRunning
              MessageBox MB_YESNO|MB_ICONEXCLAMATION|MB_DEFBUTTON2 "$(BackendLeft)" IDYES endBackend
              Goto stillRunning
            endBackend:
              DetailPrint "Ending programs of the installed version"
              Call ${prefix}StopLeftovers
              StrCmp $R9 10 decide
              Sleep 2000
              Call ${prefix}ProbeInstall
              StrCmp $R9 0 stoppedOk
              Goto decide
            checkFailed:
              IfSilent silentCheckFailed
              MessageBox MB_OKCANCEL|MB_ICONEXCLAMATION|MB_DEFBUTTON2 "$(CheckWarning)" IDOK stoppedOk
              SetErrorLevel 2
              Abort "$(CheckFailed)"
            silentCheckFailed:
              SetErrorLevel 2
              Abort "$(CheckFailed)"
            stillRunning:
              SetErrorLevel 2
              Abort "$(StillRunning)"
            stoppedOk:
            FunctionEnd

          '';
          packageFileName = "${ic.uglyName}-${ver}-${toString sourceLib.buildCounter}-${cluster}-${sourceLib.buildRevShort}-x86_64-windows.exe";

          uninstallerNsi = pkgs.writeText "uninstaller.nsi" ''
            Unicode true
            !addplugindir "nsis_plugins\liteFirewall\bin"
            SetCompress off
            Name "${ic.spacedName} Uninstaller ${ver}"
            OutFile "tempinstaller.exe"

            LoadLanguageFile "''${NSISDIR}\Contrib\Language files\English.nlf"
            LoadLanguageFile "''${NSISDIR}\Contrib\Language files\Japanese.nlf"

            ${guardStrings}

            ${guardFunctions "un."}
            Section ""
              SectionIn RO
              WriteUninstaller "c:\uninstall.exe"
            SectionEnd

            Section "un."
              Call un.CheckInstallStopped
              DeleteRegKey HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}"
              DeleteRegKey HKLM "Software\${ic.spacedName}"
              RMDir /r /REBOOTOK "$INSTDIR"
              Delete "$SMPROGRAMS\${ic.spacedName}\*.*"
              Delete "$DESKTOP\${ic.spacedName}.lnk"
              liteFirewall::RemoveRule "$INSTDIR\cardano-node.exe" "Cardano Node"
              Pop $0
              DetailPrint "liteFirewall::RemoveRule: $0"
            SectionEnd
          '';

          installerNsi = pkgs.writeText "daedalus.nsi" ''
            Unicode true
            !define MUI_ICON "icons\${cluster}\${cluster}.ico"
            !define MUI_HEADERIMAGE
            !define MUI_HEADERIMAGE_BITMAP "icons\installBanner.bmp"
            !define MUI_HEADERIMAGE_RIGHT
            !include WinVer.nsh
            VIProductVersion ${viProductVersion}
            VIAddVersionKey "ProductVersion" "${ver}"
            RequestExecutionLevel highest
            !addplugindir "nsis_plugins\liteFirewall\bin"

            Name "${ic.spacedName} (${ver})"
            OutFile "${packageFileName}"

            InstallDir "$PROGRAMFILES64\${ic.spacedName}"
            InstallDirRegKey HKLM "Software\${ic.spacedName}" "Install_Dir"

            LoadLanguageFile "''${NSISDIR}\Contrib\Language files\English.nlf"
            LoadLanguageFile "''${NSISDIR}\Contrib\Language files\Japanese.nlf"

            ${guardStrings}
            LangString TooOld ''${LANG_ENGLISH} "This version of Windows is not supported. Windows 8.1 or above required."
            LangString TooOld ''${LANG_JAPANESE} "このWindowsバージョンはサポートされていません。Windows 8.1以降が必要です。"

            Var INSTALLEDAT

            Function .onInit
              ''${IfNot} ''${AtLeastWin8.1}
                MessageBox MB_OK "$(TooOld)"
                Quit
              ''${EndIf}
            FunctionEnd

            Function DirectoryPre
              ReadRegStr $INSTALLEDAT HKLM "Software\${ic.spacedName}" "Install_Dir"
              StrLen $R0 $INSTALLEDAT
              IntCmp $R0 0 +2
              Abort
            FunctionEnd

            ${guardFunctions ""}
            Page directory DirectoryPre
            Page instfiles

            Section ""
              SectionIn RO
              Call CheckInstallStopped
              SetOutPath "$INSTDIR"
              AllowSkipFiles off
              WriteRegStr HKLM "Software\${ic.spacedName}" "Install_Dir" "$INSTDIR"
              CreateDirectory "$APPDATA\${stateDirectory}\Secrets-1.0"
              CreateDirectory "$APPDATA\${stateDirectory}\Logs"
              CreateDirectory "$APPDATA\${stateDirectory}\Logs\pub"

              IfFileExists "$INSTDIR\*.*" 0 +2
                RMDir /r "$INSTDIR"

              IfFileExists "$APPDATA\${stateDirectory}\Wallet-1.0\open\*.*" 0 +2
                RMDir "$APPDATA\${stateDirectory}\Wallet-1.0\open"

              File "cardano-node.exe"
              File "cardano-wallet.exe"
              File "cardano-watchdog.exe"
              File "cardano-address.exe"
              File "cardano-cli.exe"
              File "mithril-client.exe"
              File "snapshot-converter.exe"
              File "config.yaml"
              File "topology.yaml"
              File "genesis.json"
              File /nonfatal "genesis-dijkstra.json"
              File /nonfatal "genesis-conway.json"
              File /nonfatal "checkpoints.json"
              File "genesis-byron.json"
              File "genesis-shelley.json"
              File "genesis-alonzo.json"
              File "peer-snapshot.json"
              File "libsodium-23.dll"
              File "libsecp256k1-2.dll"
              File "libffi-8.dll"
              File "libgmp-10.dll"
              File "libstdc++-6.dll"
              File "libmcfgthread-2.dll"
              File "libmcfgthread-minimal-2.dll"
              File "libgcc_s_seh-1.dll"
              File "zlib1.dll"
              File "libz.dll"
              File "libsnappy.dll"${lib.concatMapStrings (file: "\n  File \"${file}\"") extraFiles}
              File "daedalus-config.json"
              File /r "..\release\win32-x64\${ic.spacedName}-win32-x64\"

              liteFirewall::AddRule "$INSTDIR\cardano-node.exe" "Cardano Node"
              Pop $0
              DetailPrint "liteFirewall::AddRule: $0"

              CreateShortcut "$DESKTOP\${ic.spacedName}.lnk" "$INSTDIR\cardano-watchdog.exe" "--config $\"$INSTDIR\daedalus-config.json$\"" "$INSTDIR\${ic.spacedName}.exe" 0 SW_SHOWMINIMIZED

              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "InstallLocation" "$INSTDIR"
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "Publisher" "IOHK"
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "ProductVersion" "${ver}"
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "VersionMajor" "${versionMajor}"
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "VersionMinor" "${versionMinor}"
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "DisplayName" "${ic.spacedName}"
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "DisplayVersion" "${ver}"
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "UninstallString" "$\"$INSTDIR/uninstall.exe$\""
              WriteRegStr HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "QuietUninstallString" "$\"$INSTDIR/uninstall.exe$\" /S"
              WriteRegDWORD HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "NoModify" 1
              WriteRegDWORD HKLM "Software\Microsoft\Windows\CurrentVersion\Uninstall\${ic.spacedName}" "NoRepair" 1
              File "uninstall.exe"
            SectionEnd

            Section "Start Menu Shortcuts"
              CreateDirectory "$SMPROGRAMS\${ic.spacedName}"
              CreateShortcut "$SMPROGRAMS\${ic.spacedName}\Uninstall ${ic.spacedName}.lnk" "$INSTDIR\uninstall.exe" "" "$INSTDIR\uninstall.exe" 0
              CreateShortcut "$SMPROGRAMS\${ic.spacedName}\${ic.spacedName}.lnk" "$INSTDIR\cardano-watchdog.exe" "--config $\"$INSTDIR\daedalus-config.json$\"" "$INSTDIR\${ic.installDirectory}.exe" 0 SW_SHOWMINIMIZED
            SectionEnd
          '';
        in
          pkgs.runCommand "nsis-files" {} ''
            mkdir $out
            cp ${uninstallerNsi} $out/uninstaller.nsi
            cp ${installerNsi} $out/daedalus.nsi
            cp -v ${daedalusConfigs.${cluster}.configFiles}/* $out/
          '');

      unsignedUninstaller = genClusters (cluster:
        pkgs.runCommand "uninstaller" {buildInputs = [nsis wine];} ''
          mkdir home
          export HOME=$(realpath home)

          ln -sv ${../../../installers/nsis_plugins} nsis_plugins
          cp ${nsisFiles.${cluster}}/uninstaller.nsi .

          makensis uninstaller.nsi -V4

          wine tempinstaller.exe /S
          mkdir $out
          mv -v $HOME/.wine/drive_c/uninstall.exe $out/uninstall.exe
        '');

      preSigning = genClusters (cluster: let
        installDir = daedalusConfigs.${cluster}.installerConfig.spacedName;
      in
        pkgs.runCommand "pre-signing" {buildInputs = [pkgs.unzip];} ''
          mkdir $out
          cd $out

          echo '~~~   Preparing files for installer'
          mkdir installers
          cp -vir ${windowsIcons.${cluster}} installers/icons
          cp -vir ${../../../package.json} package.json
          chmod -R +w installers
          cd installers
          mkdir -pv ../release/win32-x64/
          cp -rv ${daedalusJs.${cluster}} "../release/win32-x64/${installDir}-win32-x64"
          chmod -R +w "../release/win32-x64/${installDir}-win32-x64"
          cp -v ${fastlist}/bin/fastlist.exe "../release/win32-x64/${installDir}-win32-x64/resources/app/dist/main/fastlist.exe"
          ln -s ${../../../installers/nsis_plugins} nsis_plugins

          cp -vr ${daedalus-bridge.${cluster}}/bin/* .
          ${
            if cluster == "pilot"
            then ''
              cp -r ${nsisFiles.${cluster}}/. ./
              mkdir -p profile-icons
              ${lib.concatMapStringsSep "\n" (profile: ''cp ${windowsIcons.${profile}}/${profile}/${profile}.ico profile-icons/${profile}.ico'') pilotProfiles}
              frontend="../release/win32-x64/${installDir}-win32-x64/resources"
              mv "$frontend/app" "$frontend/shared-app"
              mkdir "$frontend/app"
              cp ${../../../packaging/windows/pilot-bootstrap.cjs} "$frontend/app/launch.cjs"
              printf '%s\n' '${builtins.toJSON {
                name = "daedalus-pilot-launcher";
                productName = "Daedalus Pilot";
                version = originalPackageJson.version;
                main = "launch.cjs";
              }}' > "$frontend/app/package.json"
            ''
            else ''cp -v ${nsisFiles.${cluster}}/{*.yaml,*.json,daedalus.nsi,*.key,*.cert} .''
          }
          cp ${unsignedUninstaller.${cluster}}/uninstall.exe .
          if [ -f ${nsisFiles.${cluster}}/block-0.bin ]; then
            cp -v ${nsisFiles.${cluster}}/block-0.bin .
          fi
        '');

      makeInstaller = {
        signed ? false,
        cluster,
      }:
        pkgs.writeShellScriptBin "make-signed-installer" ''
          set -euo pipefail

          ${
            if signed
            then ''
              # We have to do it impurely:
              cd "''${DRT_WINDOWS_WORK_DIR:-$(mktemp -d)}"
              echo "~~~ We're signing in $PWD:"

              sign_cmd() {
                echo "Signing: '$1'..."
                "''${DRT_WINDOWS_SIGNER:-drt}" windows sign-stream <"$1" >"$1".signed
                mv "$1".signed "$1"
              }
            ''
            else ''
              sign_cmd() {
                echo "Would sign: '$1'"
              }
            ''
          }

          cp -r ${preSigning.${cluster}}/. ./
          chmod -R +w .

          find . '(' -iname '*.exe' -o -iname '*.dll' -o -iname '*.node' ')' | sort | while IFS= read -r binaryToSign ; do
            sign_cmd "$binaryToSign"
          done

          echo '~~~ Generating installer'
          (
            cd installers/
            ${nsis}/bin/makensis daedalus.nsi -V4
          )

          sign_cmd installers/daedalus-*-*.exe

          echo "Final installer: $(realpath installers/daedalus-*-*.exe)"
        ''
        // {localSigningProtocol = 1;};

      daedalusJs = genClusters (cluster:
        pkgs.stdenv.mkDerivation {
          name = "daedalus-js";
          src = srcWithoutNix;
          nativeBuildInputs =
            [yarn nodejs wine64]
            ++ (with pkgs; [pkg-config unzip jq])
            ++ [pkgs.python3];
          buildInputs = [pkgs.libusb1];
          CARDANO_WALLET_VERSION = cardanoWalletVersion (
            if cluster == "pilot"
            then "mainnet-flight"
            else cluster
          );
          CARDANO_NODE_VERSION = cardanoNodeVersionFor cluster;
          CI = "nix";
          NETWORK = daedalusConfigs.${cluster}.daedalusConfig.networkName;
          BUILD_REV = sourceLib.buildRev;
          BUILD_REV_SHORT = sourceLib.buildRevShort;
          BUILD_COUNTER = sourceLib.buildCounter;
          NODE_ENV = "production";
          BUILDTYPE = "Release";
          # Modern Wine exposes wine for both PE architectures; rcedit's
          # wrapper otherwise assumes the removed wine64 command exists.
          WINE_BINARY = "${wine64}/bin/wine";
          configurePhase =
            setupCacheAndGypDirs
            + ''
              # Grab all cached `node_modules` from above:
              cp -r ${node_modules}/. ./
              chmod -R +w .
            '';
          patchedPackageJson = pkgs.writeText "package.json" (builtins.toJSON (
            pkgs.lib.recursiveUpdate originalPackageJson {
              productName = daedalusConfigs.${cluster}.installerConfig.spacedName;
              version = sourceLib.versionFor cluster;
            }
          ));
          buildPhase = ''
            # Point electron-packager directly at the pre-fetched electron zip via --electron-zip-dir,
            # bypassing @electron/get's cache/download logic entirely.
            _electron_zip_dir=$(mktemp -d)
            ln -sf ${windowsSources.electron} "$_electron_zip_dir/electron-v${electronVersion}-win32-x64.zip"

            cp $patchedPackageJson package.json

            rm -r installers/icons/
            cp -r ${windowsIcons.${cluster}} installers/icons
            chmod -R +w installers/icons

            mkdir -p installers/icons/${cluster}/${cluster}
            cp ${windowsIcons.${cluster}}/${cluster}/* installers/icons/${cluster}/${cluster}/

            ${temporaryNodeModulesPatches}

            export DEBUG=electron-packager
            yarn --verbose --offline package --win64 --dir $(pwd) --icon installers/icons/${cluster}/${cluster} --electron-zip-dir "$_electron_zip_dir"
          '';
          installPhase = ''
            set -x

            ls -ltrh release/win32-x64/Daedalus*-win32-x64/
            cp -r release/win32-x64/Daedalus*-win32-x64 $out

            # XXX: nuke storepaths from map files
            (
              cd $out/resources/app/dist
              for x in {main,renderer}/{0.,}index.js{,.map} main/preload.js{,.map} main/0.js{,.map} renderer/styles.css.map; do
                ${pkgs.nukeReferences}/bin/nuke-refs $x
              done
            )

            rm -rf $out/resources/app/{installers,gulpfile.js,home}

            mkdir -pv $out/resources/app/node_modules
            jq -r '.[]' <${../../../packaging/runtime-nodejs-deps.json} | while IFS= read -r rtdep ; do
              mkdir -p "$(dirname "$out/resources/app/node_modules/$rtdep")"
              cp -r node_modules/"$rtdep" $out/resources/app/node_modules/"$rtdep"
            done

            chmod -R +w $out

            echo 'Deleting all redundant *.node files under to-be-distributed node_modules/:'
            (
              cd $out/
              find resources/ -name '*.node' -exec rm -vf '{}' ';'
              find resources/app/node_modules -type f '(' -name '*.o' -o -name '*.o.d' -o -name '*.target.mk' -o -name '*.Makefile' -o -name 'Makefile' -o -name 'config.gypi' ')' -exec rm -vf '{}' ';'
              sed -r 's#try: \[#\0 [process.env.DAEDALUS_INSTALL_DIRECTORY, "bindings"],#' -i resources/app/node_modules/bindings/bindings.js
            )

            # Place Windows-built native binaries where their respective loaders expect them.
            mkdir -p $out/resources/app/node_modules/node-hid/build/Release/
            cp ${nativeModules}/build/Release/HID.node $out/resources/app/node_modules/node-hid/build/Release/
            mkdir -p $out/resources/app/node_modules/usb/build/Release/
            cp ${nativeModules}/build/Release/usb_bindings.node $out/resources/app/node_modules/usb/build/Release/
          '';
          dontFixup = true;
        });

      windowsBuild = {
        inherit daedalus-bridge;
        inherit msvc-cache;

        package = preSigning;

        makeSignedInstaller = genClusters (cluster:
          makeInstaller {
            signed = true;
            inherit cluster;
          });

        unsignedInstaller = genClusters (cluster:
          pkgs.runCommand "win64-installer-${cluster}" {
            meta.mainProgram = "daedalus-${cluster}-installer";
          } ''
            ${makeInstaller {
              signed = false;
              inherit cluster;
            }}/bin/make-signed-installer
            mkdir $out
            cp -v installers/daedalus-*-*.exe $out/

            mkdir -p $out/bin
            ln $out/*.exe $out/bin/daedalus-${cluster}-installer

            mkdir -p $out/nix-support
            echo "file binary-dist \"$(echo $out/*.exe)\"" >$out/nix-support/hydra-build-products
          '');

        inherit nativeModulesZip;
        pilotConfigs = nsisFiles.pilot;
        inherit nsisFiles;
      };
    in {
      _module.args.windowsBuild = windowsBuild;
    });
}
