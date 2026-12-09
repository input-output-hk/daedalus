#!/bin/bash
# One-time export of the two identities confirmed on ms-arm2-signing.
# Run on that Mac as an account allowed to access both source keychains.
set +x
set -euo pipefail
umask 077

usage() {
  cat <<'EOF'
Usage: export-macos-identities.sh [OUTPUT_PARENT]

Prompts for the existing CI keychain password, then a new PKCS#12 export
password and confirmation. Exports the selected Application and Installer
identities into a new private directory under OUTPUT_PARENT (default: .).
Use the existing KEYCHAIN value for the CI password. System uses macOS's
automatic unlock mechanism; the CI password is never tried against System.

Requires macOS, Xcode Command Line Tools (xcrun swift), and a terminal.
The native helper is type-checked before any password prompts.
Passwords are sent to the native helper on stdin, never in process arguments.
No keychain access controls are modified. A GUI-only authorization requirement
is reported as an error; this script cannot bypass it.
EOF
}

if [[ ${1:-} == --help || ${1:-} == -h ]]; then
  usage
  exit 0
fi
if (( $# > 1 )); then usage >&2; exit 2; fi
if [[ $(/usr/bin/uname -s) != Darwin ]]; then
  printf 'Run this script on the Mac signer.\n' >&2
  exit 1
fi
if [[ ! -x /usr/bin/xcrun ]] || ! /usr/bin/xcrun --find swift >/dev/null; then
  printf 'The Mac needs Xcode Command Line Tools with Swift.\n' >&2
  exit 1
fi
output_parent=$(cd "${1:-.}" && pwd -P)

workspace=
completed=false
cleanup() {
  unset old_password new_password confirmation
  if [[ -n $workspace ]]; then
    rm -f "$workspace/export.swift"
    if [[ $completed != true ]]; then rm -rf "$workspace"; fi
  fi
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

workspace=$(mktemp -d "$output_parent/daedalus-signing-export.XXXXXX")
cat > "$workspace/export.swift" <<'SWIFT'
import Foundation
import Security
import CryptoKit
import Darwin

func stop(_ message: String) -> Never {
    FileHandle.standardError.write(Data((message + "\n").utf8))
    exit(1)
}

func check(_ status: OSStatus, _ action: String) {
    guard status == errSecSuccess else {
        let detail = SecCopyErrorMessageString(status, nil) as String? ?? "unknown error"
        let hint = status == errSecInteractionNotAllowed
            ? " The operation requires authorization unavailable in this SSH session; no access controls were changed."
            : ""
        stop("\(action): \(detail) (\(status)).\(hint)")
    }
}

func openKeychain(_ path: String) -> SecKeychain {
    var keychain: SecKeychain?
    check(SecKeychainOpen(path, &keychain), "Opening \(path)")
    guard let keychain = keychain else { stop("No keychain returned for \(path)") }
    return keychain
}

func unlock(_ keychain: SecKeychain, _ password: Data, _ action: String) {
    password.withUnsafeBytes { bytes in
        check(SecKeychainUnlock(keychain, UInt32(password.count), bytes.baseAddress, true), action)
    }
}

func selectIdentity(_ keychain: SecKeychain, _ fingerprint: String) -> SecIdentity {
    let query: [String: Any] = [
        kSecClass as String: kSecClassIdentity,
        kSecMatchSearchList as String: [keychain],
        kSecMatchLimit as String: kSecMatchLimitAll,
        kSecReturnRef as String: true,
    ]
    var result: CFTypeRef?
    check(SecItemCopyMatching(query as CFDictionary, &result), "Listing signing identities")
    guard let identities = result as? [SecIdentity] else { stop("No identity array returned") }
    var matches: [SecIdentity] = []
    for identity in identities {
        var certificate: SecCertificate?
        check(SecIdentityCopyCertificate(identity, &certificate), "Reading identity certificate")
        guard let certificate = certificate else { stop("Identity has no certificate") }
        let digest = Insecure.SHA1.hash(data: SecCertificateCopyData(certificate) as Data)
        let hex = digest.map { String(format: "%02X", $0) }.joined()
        if hex == fingerprint { matches.append(identity) }
    }
    guard matches.count == 1 else {
        stop("Expected exactly one identity matching \(fingerprint); found \(matches.count)")
    }
    return matches[0]
}

guard CommandLine.arguments.count == 2 else { stop("Missing output directory") }
let fields = FileHandle.standardInput.readDataToEndOfFile()
    .split(separator: 0, omittingEmptySubsequences: false)
guard fields.count == 3, fields[2].isEmpty,
      let passwordString = String(data: Data(fields[1]), encoding: .utf8),
      !passwordString.isEmpty else { stop("Invalid password input") }
let oldPassword = Data(fields[0])
let exportPassword = passwordString as CFString
let directory = URL(fileURLWithPath: CommandLine.arguments[1], isDirectory: true)

// Keep unlock, lookup and export in this single native process/security session.
// Fail deterministically instead of attempting to open a GUI authorization dialog.
check(SecKeychainSetUserInteractionAllowed(false), "Disabling GUI prompts for this process")
let applicationKeychain = openKeychain("/Library/Keychains/System.keychain")
let installerKeychain = openKeychain("/var/lib/buildkite-agent-default/ci-signing.keychain-db")
unlock(installerKeychain, oldPassword, "Unlocking the CI installer keychain")
var systemStatus: SecKeychainStatus = 0
check(SecKeychainGetStatus(applicationKeychain, &systemStatus), "Checking the System keychain")
if systemStatus & SecKeychainStatus(kSecUnlockStateStatus) == 0 {
    // System has its own OS-managed unlock mechanism. Supplying the unrelated
    // CI password bypasses that mechanism and can cause errSecAuthFailed.
    check(SecKeychainUnlock(applicationKeychain, 0, nil, false),
          "Requesting macOS automatic unlock of System")
}

// Fingerprints supplied by the operator. Never bulk-export the System keychain.
let selected = [
    (selectIdentity(applicationKeychain, "32140588A35D1C0817625CA53848115FF64C65EC"),
     "developer-id-application.p12"),
    (selectIdentity(installerKeychain, "9BC3768A764977651381BD4FDB060F660F9BA899"),
     "developer-id-installer.p12"),
]
for (identity, filename) in selected {
    // SecItemExport uses the modern parameter structure, whose import-only
    // keyUsage/keyAttributes fields are optional CFArray references, not bitmasks.
    var parameters = SecItemImportExportKeyParameters(
        version: UInt32(SEC_KEY_IMPORT_EXPORT_PARAMS_VERSION),
        flags: [],
        passphrase: Unmanaged.passUnretained(exportPassword as CFTypeRef),
        alertTitle: nil,
        alertPrompt: nil,
        accessRef: nil,
        keyUsage: nil,
        keyAttributes: nil
    )
    var exported: CFData?
    let status = withExtendedLifetime(exportPassword) {
        SecItemExport(identity, .formatPKCS12, [], &parameters, &exported)
    }
    check(status, "Exporting \(filename)")
    guard let exported = exported else { stop("No export returned for \(filename)") }
    do {
        try (exported as Data).write(to: directory.appendingPathComponent(filename),
                                    options: .withoutOverwriting)
    } catch { stop("Writing \(filename): \(error.localizedDescription)") }
}
SWIFT

# Validate against this Mac's actual SDK before requesting credentials. Continue
# to run through the same Swift interpreter rather than changing the executable
# identity used for Keychain authorization. Legacy warnings appear at execution.
/usr/bin/xcrun swiftc -typecheck -suppress-warnings "$workspace/export.swift"
exec 3<>/dev/tty
printf 'Existing CI keychain password (KEYCHAIN): ' >&3
IFS= read -r -s -u 3 old_password
printf '\nNew password for both P12 exports: ' >&3
IFS= read -r -s -u 3 new_password
printf '\nConfirm new export password: ' >&3
IFS= read -r -s -u 3 confirmation
printf '\n' >&3
if [[ -z $new_password || $new_password != "$confirmation" ]]; then
  printf 'New export passwords must be nonempty and match.\n' >&2
  exit 1
fi
unset confirmation
exec 3>&-

printf '%s\0%s\0' "$old_password" "$new_password" |
  /usr/bin/xcrun swift "$workspace/export.swift" "$workspace"
unset old_password new_password
completed=true
printf 'Exported both selected identities to:\n%s\n' "$workspace"
printf 'Both P12 files use the NEW export password.\n'
