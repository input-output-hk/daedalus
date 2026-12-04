{
  runCommand,
  bash,
  git,
  jq,
  src,
}:
runCommand "speckit-helpers" {nativeBuildInputs = [bash git jq];} ''
  export HOME="$TMPDIR/home"
  mkdir -p "$HOME"
  mkdir -p source/.specify/scripts/bash source/.specify/templates source/tests
  for helper in common check-prerequisites setup-plan update-agent-context; do
    cp ${src}/.specify/scripts/bash/$helper.sh source/.specify/scripts/bash/
  done
  cp ${src}/.specify/templates/plan-template.md source/.specify/templates/
  cp ${src}/tests/speckit-helpers.sh source/tests/
  chmod -R +w source
  patchShebangs source
  bash source/tests/speckit-helpers.sh
  touch $out
''
