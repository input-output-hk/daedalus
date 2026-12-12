{
  pkgs,
  source,
}: {
  exe_dir ? "exe",
  lib_dir ? "lib",
  script ? "${source}/bundle-linux.sh",
  followSymlinks ? false,
}: path:
# Bridge and Electron outputs have bin/. The upstream bundler probes that
# directory with pathExists, forcing the entire input build during evaluation.
# Keep its dependencies, but replace the command without forcing the old one.
(import source {inherit pkgs exe_dir lib_dir;} path).overrideAttrs (_: {
  buildCommand = ''
    set -euo pipefail
    export bin_dir=bin
    export exe_dir='${exe_dir}'
    export lib_dir='${lib_dir}'
    find ${pkgs.lib.optionalString followSymlinks "-L"} '${path}/bin' -type f -executable -print0 \
      | xargs -0 --max-args 1 bash ${script} "$out"
    find "$out" -empty -type d -delete
  '';
})
