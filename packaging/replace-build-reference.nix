{lib}: original: replacement: value:
# A textual replacement alone retains the original Nix dependency context.
# Retain all other dependencies and add the replacement's context.
assert lib.assertMsg (lib.hasInfix (builtins.unsafeDiscardStringContext (toString original)) value) "Pinned wallet no longer references the expected dependency";
  builtins.appendContext
  (builtins.replaceStrings [(toString original)] [(toString replacement)] (builtins.unsafeDiscardStringContext value))
  (removeAttrs (builtins.getContext value) [(builtins.unsafeDiscardStringContext original.drvPath)])
