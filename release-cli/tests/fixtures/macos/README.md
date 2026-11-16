# Native XAR signature evidence

`apple-mainnet-11.6.2.xar-prefix` is the first 14073 bytes of the operator-provided
native signed package:

https://update-cardano-mainnet.iohk.io/daedalus-11.6.2-88427-mainnet-8d961fa48-aarch64-darwin.pkg

Full downloaded package SHA-256:
`6639dc9d9f3f7dd69d1cce37237369b7232d8aec5b836312bb009aca3b8b77b0`.

Prefix SHA-256:
`faed7b75ca844d5affa0d03bf62b02e2a321a9f48a63003f66d7263cb0f44c85`.

The prefix preserves the original header, compressed table of contents, SHA-1
checksum, RSA signature, CMS/timestamp block and public certificates. It ends
immediately after the allocated CMS block. It contains no app payload, private
key, script bytes or stapled ticket.
The TOC still references omitted files, so this is deliberately **not a complete
package** and cannot establish payload integrity or Installer acceptance.

An independent OpenSSL-backed Node crypto check verifies its RSA signature over
the compressed TOC with SHA-1. Verification over the stored checksum with either
SHA-1 or SHA-256 fails. `apple-xar` 0.20.0's RSA verifier also fails. DRT's prehashed
RSA verifier and the library's CMS verifier both succeed. Regression tests also
reject altered RSA/CMS bytes, a rewritten TOC with a recomputed checksum, a bad
checksum, and oversized/out-of-range signature metadata. This prefix does not
replace native acceptance testing.
