//! Compatibility with native XAR's prehashed RSA signature format.
//!
//! apple-xar 0.20.0 signs/verifies the checksum as another message, hashing it
//! again. Native productsign signs the TOC digest directly using PKCS#1 v1.5.
//! Keep CMS/timestamp generation in the library; correct only its RSA heap slot.

use anyhow::{bail, ensure, Context, Result};
use apple_codesign::cryptography::InMemoryPrivateKey;
use apple_xar::{
    reader::XarReader,
    table_of_contents::{ChecksumType, SignatureStyle},
};
use rsa::{
    pkcs1::DecodeRsaPublicKey, traits::PublicKeyParts, Pkcs1v15Sign, RsaPrivateKey, RsaPublicKey,
};
use std::fs::{File, OpenOptions};
use std::io::{Seek, SeekFrom, Write};
use std::path::Path;

fn padding(checksum: ChecksumType) -> Result<Pkcs1v15Sign> {
    match checksum {
        // SHA-1 is necessary to verify/sign existing native package containers;
        // it is not the default policy for future package authoring.
        ChecksumType::Sha1 => Ok(Pkcs1v15Sign::new::<sha1::Sha1>()),
        ChecksumType::Sha256 => Ok(Pkcs1v15Sign::new::<sha2::Sha256>()),
        ChecksumType::Sha512 => Ok(Pkcs1v15Sign::new::<sha2::Sha512>()),
        _ => bail!("unsupported XAR RSA checksum algorithm: {checksum}"),
    }
}

fn public_key(reader: &mut XarReader<File>) -> Result<Option<(RsaPublicKey, Vec<u8>)>> {
    let Some((signature, certificates)) = reader.rsa_signature()? else {
        return Ok(None);
    };
    let certificate = certificates
        .first()
        .context("XAR RSA signer certificate is missing")?;
    let key = RsaPublicKey::from_pkcs1_der(certificate.public_key_data().as_ref())
        .context("XAR signer must have an RSA public key")?;
    ensure!(
        (2048..=8192).contains(&key.n().bits()),
        "unsupported XAR RSA key size"
    );
    Ok(Some((key, signature)))
}

/// Caller must obtain the reader through checked_xar, including a verified TOC
/// checksum and bounded heap references. This proves integrity, not Apple trust.
pub(super) fn verify_rsa_signature(reader: &mut XarReader<File>) -> Result<bool> {
    let Some((key, signature)) = public_key(reader)? else {
        return Ok(false);
    };
    let (checksum, digest) = reader.checksum()?;
    key.verify(padding(checksum)?, &digest, &signature)
        .context("XAR RSA signature does not match the table of contents digest")?;
    Ok(true)
}

/// Replace the library's double-hashed RSA signature in its isolated output.
/// The TOC, CMS/timestamp, payload bytes and all offsets remain byte-identical.
pub(super) fn correct_rsa_signature(path: &Path, key: &InMemoryPrivateKey) -> Result<()> {
    let InMemoryPrivateKey::Rsa(key) = key else {
        bail!("installer signing requires an RSA private key");
    };
    let mut reader = super::checked_xar(path)?;
    let slot = reader
        .table_of_contents()
        .find_signature(SignatureStyle::Rsa)
        .context("signed XAR has no RSA signature slot")?
        .clone();
    let (public, _) = public_key(&mut reader)?.context("signed XAR has no RSA signer")?;
    let key = RsaPrivateKey::from(key);
    ensure!(
        public == key.to_public_key(),
        "XAR signer does not match the private key"
    );
    let (checksum, digest) = reader.checksum()?;
    let signature = key
        .sign_with_rng(&mut rsa::rand_core::OsRng, padding(checksum)?, &digest)
        .context("signing the XAR TOC digest")?;
    ensure!(
        signature.len() as u64 == slot.size,
        "XAR RSA signature slot has the wrong size"
    );
    public.verify(padding(checksum)?, &digest, &signature)?;
    let offset = reader
        .heap_start_offset()
        .checked_add(slot.offset)
        .context("XAR signature offset overflow")?;
    drop(reader);
    let mut file = OpenOptions::new().write(true).open(path)?;
    file.seek(SeekFrom::Start(offset))?;
    file.write_all(&signature)?;
    file.sync_all()?;
    Ok(())
}
