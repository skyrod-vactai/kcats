use crate::axiom::ItemResult;
use crate::derivation::*;
use crate::traits::*;
use crate::types::container::{associative as assoc, error::Error};
use crate::types::number::Int;
use crate::types::{Bytes, Item};
use crate::{fit, list};

use chacha20poly1305::aead::{Aead, KeyInit, Payload};
use chacha20poly1305::{ChaCha20Poly1305, Key, Nonce};
use ed25519_dalek::{Signature, Signer, SigningKey, Verifier, VerifyingKey};
use hkdf::Hkdf;
use rand_core::{OsRng, RngCore};
use sha2::{Digest, Sha256};
use std::sync::Arc;
use x25519_dalek::{PublicKey as X25519PublicKey, StaticSecret as X25519Secret};

fn crypto_err(msg: &str) -> Error {
    Error::create(list!("crypto"), msg, Option::<Item>::None)
}

pub fn hash(i: Item) -> ItemResult {
    let b = Bytes::try_derive(i)?;
    Ok(Sha256::digest(&b).to_vec().fit())
}

#[allow(dead_code)]
pub fn hash_bytes(contents: &[u8]) -> Vec<u8> {
    Sha256::digest(contents).to_vec()
}

pub fn key(seed: Item) -> ItemResult {
    let sbs: Bytes = seed.try_fit().map_err(Error::derive)?;
    let secret_bytes: [u8; 32] = Sha256::digest(&sbs).into();
    let signing_key = SigningKey::from_bytes(&secret_bytes);
    let verifying_key = signing_key.verifying_key();

    Ok(Arc::new(
        [
            (fit!("type"), fit!("elliptic-curve-key")),
            (fit!("secret"), signing_key.to_bytes().to_vec().fit()),
            (fit!("public"), verifying_key.to_bytes().to_vec().fit()),
        ]
        .rewrap::<assoc::AssociationContent, assoc::Entry>(),
    )
    .fit())
}

impl TryDerive<Item> for SigningKey {
    fn try_derive(i: Item) -> Result<Self, Error> {
        let a = assoc::Associative::try_derive(i)?;
        if a.get(&fit!("type")) == Some(fit!("elliptic-curve-key")) {
            let raw = Bytes::try_derive(
                a.get(&fit!("secret"))
                    .ok_or_else(|| Error::expected(fit!("secret"), a))?,
            )?;
            let arr: [u8; 32] = raw
                .try_into()
                .map_err(|_| Error::expected(fit!("secret-key"), Item::default()))?;
            Ok(SigningKey::from_bytes(&arr))
        } else {
            Err(Error::expected(fit!("elliptic-curve-key"), a))
        }
    }
}

impl TryDerive<Item> for VerifyingKey {
    fn try_derive(i: Item) -> Result<Self, Error> {
        let a = assoc::Associative::try_derive(i)?;
        if a.get(&fit!("type")) == Some(fit!("elliptic-curve-key")) {
            let raw = Bytes::try_derive(
                a.get(&fit!("public"))
                    .ok_or_else(|| Error::expected(fit!("public"), Item::default()))?,
            )?;
            let arr: [u8; 32] = raw
                .try_into()
                .map_err(|_| Error::expected(fit!("valid-public-key"), Item::default()))?;
            VerifyingKey::from_bytes(&arr)
                .map_err(|_| Error::expected(fit!("valid-public-key"), Item::default()))
        } else {
            Err(Error::expected(fit!("public-key"), Item::derive(a)))
        }
    }
}

pub fn sign(k: Item, m: Item) -> ItemResult {
    let sk: SigningKey = k.try_fit().map_err(Error::derive)?;
    let message: Bytes = m.try_fit().map_err(Error::derive)?;
    let signature: Signature = sk.sign(&message);
    Ok(signature.to_bytes().to_vec().fit())
}

pub fn verify(k: Item, m: Item, s: Item) -> ItemResult {
    let mret = m.clone();
    let pk: VerifyingKey = k.try_fit().map_err(Error::derive)?;
    let mbs: Bytes = m.try_fit().map_err(Error::derive)?;
    let sbs: Bytes = s.try_fit().map_err(Error::derive)?;
    let sig_arr: [u8; 64] = sbs
        .try_into()
        .map_err(|_| Error::expected(fit!("signature"), None::<Item>))?;
    let sig = Signature::from_bytes(&sig_arr);
    Ok(pk.verify(&mbs, &sig).map(|_| mret).unwrap_or_default())
}

fn random_bytes(n: usize) -> Vec<u8> {
    let mut bytes = vec![0u8; n];
    OsRng.fill_bytes(&mut bytes);
    bytes
}

pub fn random(n: Item) -> ItemResult {
    let n: Int = n.try_fit().map_err(Error::derive)?;
    if n < 0 {
        return Err(crypto_err("random byte count cannot be negative"));
    }
    Ok(random_bytes(n as usize).fit())
}

/// Converts an optional/flexible item (`🔳`, `String`, or `Bytes`) into byte slice Vec.
fn opt_bytes_or_str(item: Item) -> Result<Vec<u8>, Error> {
    if item.is_empty() {
        return Ok(Vec::new());
    }
    match item {
        Item::Bytes(b) => Ok(*b),
        Item::String(s) => Ok(s.into_bytes()),
        Item::Word(w) => Ok(w.data.as_bytes().to_vec()),
        other => Bytes::try_derive(other),
    }
}

fn extract_32_bytes(item: Item, assoc_field: &str) -> Result<[u8; 32], Error> {
    let raw: Bytes = match item {
        Item::Bytes(b) => *b,
        other => {
            if let Ok(a) = assoc::Associative::try_derive(other.clone()) {
                let k = assoc::KeyItem::try_derive(assoc_field)?;
                let field_val = a
                    .get(&k)
                    .ok_or_else(|| Error::expected(fit!("bytes"), a))?;
                Bytes::try_derive(field_val)?
            } else {
                Bytes::try_derive(other)?
            }
        }
    };
    raw.try_into()
        .map_err(|_| crypto_err("expected exactly 32-byte key"))
}

/// `dh-key`: `( seed_bytes -- dh_keypair_assoc )`
/// Deterministically derives an X25519 keypair from `seed` (use `32 random dh-key` for random keys).
pub fn dh_key(seed: Item) -> ItemResult {
    let seed_bytes: Bytes = seed.try_fit().map_err(Error::derive)?;
    let hk = Hkdf::<Sha256>::new(Some(b"subverse-x25519-seed-v1"), &seed_bytes);
    let mut raw = [0u8; 32];
    hk.expand(b"keypair", &mut raw)
        .expect("32-byte HKDF output is valid");
    let secret = X25519Secret::from(raw);
    let public = X25519PublicKey::from(&secret);

    Ok(Arc::new(
        [
            (fit!("type"), fit!("dh-key")),
            (fit!("secret"), secret.to_bytes().to_vec().fit()),
            (fit!("public"), public.to_bytes().to_vec().fit()),
        ]
        .rewrap::<assoc::AssociationContent, assoc::Entry>(),
    )
    .fit())
}

/// `dh-shared`: `( my_dh_assoc_or_secret their_dh_assoc_or_public -- shared_32_bytes )`
pub fn dh_shared(my_dh: Item, their_dh: Item) -> ItemResult {
    let sk_arr = extract_32_bytes(my_dh, "secret")?;
    let pk_arr = extract_32_bytes(their_dh, "public")?;
    let sk = X25519Secret::from(sk_arr);
    let pk = X25519PublicKey::from(pk_arr);
    Ok(sk.diffie_hellman(&pk).to_bytes().to_vec().fit())
}

/// `hkdf`: `( secret_bytes salt_or_empty info_or_empty -- derived_32_bytes )`
pub fn hkdf(ikm_item: Item, salt_item: Item, info_item: Item) -> ItemResult {
    let ikm: Bytes = ikm_item.try_fit()?;
    let salt = opt_bytes_or_str(salt_item)?;
    let info = opt_bytes_or_str(info_item)?;

    let salt_opt = if salt.is_empty() {
        None
    } else {
        Some(salt.as_slice())
    };
    let hk = Hkdf::<Sha256>::new(salt_opt, &ikm);
    let mut out = [0u8; 32];
    hk.expand(&info, &mut out)
        .map_err(|_| crypto_err("HKDF expand failed"))?;
    Ok(out.to_vec().fit())
}

/// `aead-seal`: `( key_bytes context_or_empty aad_or_empty plaintext_bytes -- ciphertext_bytes )`
pub fn aead_seal(
    key_item: Item,
    context_item: Item,
    aad_item: Item,
    plaintext_item: Item,
) -> ItemResult {
    let key_arr = extract_32_bytes(key_item, "key")?;
    let context = opt_bytes_or_str(context_item)?;
    let aad = opt_bytes_or_str(aad_item)?;
    let plaintext = opt_bytes_or_str(plaintext_item)?;

    if context.is_empty() {
        let cipher = ChaCha20Poly1305::new(Key::from_slice(&key_arr));
        let mut nonce_bytes = [0u8; 12];
        OsRng.fill_bytes(&mut nonce_bytes);
        let ct = cipher
            .encrypt(
                Nonce::from_slice(&nonce_bytes),
                Payload {
                    msg: &plaintext,
                    aad: &aad,
                },
            )
            .map_err(|e| crypto_err(&format!("aead-seal failed: {e}")))?;
        let mut out = Vec::with_capacity(12 + ct.len());
        out.extend_from_slice(&nonce_bytes);
        out.extend_from_slice(&ct);
        Ok(out.fit())
    } else {
        let hk = Hkdf::<Sha256>::new(Some(b"subverse-aead-nonce-v1"), &key_arr);
        let mut okm = [0u8; 44];
        hk.expand(&context, &mut okm)
            .expect("44-byte HKDF output is valid");
        let cipher = ChaCha20Poly1305::new(Key::from_slice(&okm[..32]));
        let ct = cipher
            .encrypt(
                Nonce::from_slice(&okm[32..44]),
                Payload {
                    msg: &plaintext,
                    aad: &aad,
                },
            )
            .map_err(|e| crypto_err(&format!("aead-seal failed: {e}")))?;
        Ok(ct.fit())
    }
}

/// `aead-open`: `( key_bytes context_or_empty aad_or_empty ciphertext_bytes -- plaintext_bytes_or_🔳 )`
pub fn aead_open(
    key_item: Item,
    context_item: Item,
    aad_item: Item,
    ciphertext_item: Item,
) -> ItemResult {
    let key_arr = extract_32_bytes(key_item, "key")?;
    let context = opt_bytes_or_str(context_item)?;
    let aad = opt_bytes_or_str(aad_item)?;
    let ciphertext: Bytes = ciphertext_item.try_fit()?;

    let res = if context.is_empty() {
        if ciphertext.len() < 12 + 16 {
            return Ok(Item::default());
        }
        let cipher = ChaCha20Poly1305::new(Key::from_slice(&key_arr));
        let (nonce_bytes, ct) = ciphertext.split_at(12);
        cipher.decrypt(
            Nonce::from_slice(nonce_bytes),
            Payload { msg: ct, aad: &aad },
        )
    } else {
        let hk = Hkdf::<Sha256>::new(Some(b"subverse-aead-nonce-v1"), &key_arr);
        let mut okm = [0u8; 44];
        hk.expand(&context, &mut okm)
            .expect("44-byte HKDF output is valid");
        let cipher = ChaCha20Poly1305::new(Key::from_slice(&okm[..32]));
        cipher.decrypt(
            Nonce::from_slice(&okm[32..44]),
            Payload {
                msg: &ciphertext,
                aad: &aad,
            },
        )
    };

    match res {
        Ok(pt) => Ok(pt.fit()),
        Err(_) => Ok(Item::default()),
    }
}
