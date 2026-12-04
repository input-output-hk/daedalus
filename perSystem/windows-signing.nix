# Opt-in packaging of operator-supplied SafeNet libraries. No vendor binaries or
# credentials are flake inputs. Set SAFENET_LIB_DIR and evaluate with --impure.
{inputs, ...}: {
  perSystem = {
    pkgs,
    lib,
    system,
    ...
  }: let
    directory = builtins.getEnv "SAFENET_LIB_DIR";
    names = [
      "libeToken.so.10.7.77"
      "libeTokenHID.so"
      "libSACLog.so"
      "libIDPrimePKCS11.so.10.7.77"
      "libIDPrimeTokenEngine.so.10.7.77"
      "libIDPrimePKCS11.so"
      "libIDPrimeTokenEngine.so"
    ];
    available = builtins.filter (name: builtins.pathExists (directory + "/" + name)) names;
    source = builtins.path {
      path = /. + directory;
      name = "safenet-shared-libraries";
      filter = path: type:
        (type == "regular" || type == "symlink") && builtins.elem (baseNameOf path) names;
    };
    # The proprietary SAC 10.7 module dlopens OpenSSL 1.0/1.1. This exception
    # applies only to its package set, never to the DRT runtime or global pkgs.
    legacy = import inputs.nixpkgs {
      inherit system;
      config.permittedInsecurePackages = ["openssl-1.1.1w"];
    };
  in {
    packages = lib.optionalAttrs (system == "x86_64-linux" && directory != "") {
      safenet-pkcs11 = assert builtins.elem "libeToken.so.10.7.77" available;
        pkgs.runCommand "safenet-pkcs11-10.7.77" {
          nativeBuildInputs = [pkgs.patchelf];
          meta = {
            license = lib.licenses.unfree;
            platforms = ["x86_64-linux"];
          };
        } ''
          mkdir -p "$out/lib"
          ${lib.concatMapStringsSep "\n" (name: ''
              cp -L ${source}/${name} "$out/lib/${name}"
              chmod u+w "$out/lib/${name}"
              patchelf --set-rpath "$out/lib:${lib.makeLibraryPath [pkgs.stdenv.cc.cc.lib pkgs.stdenv.cc.libc pkgs.opensc pkgs.pcsclite legacy.openssl_1_1]}" "$out/lib/${name}"
            '')
            available}
        '';
    };
  };
}
