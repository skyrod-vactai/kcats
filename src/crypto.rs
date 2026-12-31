use crate::axiom::ItemResult;
use crate::derivation::*;
use crate::traits::*;
use crate::types::container::{associative as assoc, error::Error};
use crate::types::number::Int;
use crate::types::{Bytes, Item};
use crate::{fit, list};

use chacha20poly1305::aead::{Aead, KeyInit, Payload};
use chacha20poly1305::{ChaCha20Poly1305, Key, Nonce};
use hkdf::Hkdf;
use rand_core::{OsRng, RngCore};
use sha2::{Digest, Sha256};
use std::sync::Arc;

const SLH_DSA_192S_PK_LEN: usize = 48;

fn crypto_err(msg: &str) -> Error {
    Error::create(list!("crypto"), msg, Option::<Item>::None)
}

#[cfg(feature = "database")]
mod pq_backend {
    pub use graph_store::crypto::{
        kem_decapsulate, kem_encapsulate, kem_keypair_from_seed, ml_dsa_sign, ml_dsa_verify,
        open_with_kem_seed, seal_for_kem_pubkey, signing_keypair_from_seed,
        slh_dsa_keypair_from_seed, slh_dsa_sign, slh_dsa_verify,
    };
}

#[cfg(not(feature = "database"))]
mod pq_backend {
    use super::*;
    use libcrux_ml_dsa::ml_dsa_65::{self, MLDSA65Signature, MLDSA65VerificationKey};
    use libcrux_ml_kem::mlkem1024::{self, MlKem1024Ciphertext, MlKem1024PublicKey};
    use p384::elliptic_curve::sec1::ToSec1Point;
    use slh_dsa::signature::Keypair;
    use slh_dsa::{
        Sha2_192s, Signature as SlhSignature, SigningKey as SlhSigningKey,
        VerifyingKey as SlhVerifyingKey,
    };
    use zeroize::{Zeroize, Zeroizing};

    const ML_DSA_65_PK_LEN: usize = 1952;
    const ML_DSA_65_SK_LEN: usize = 4032;
    const ML_DSA_65_SIG_LEN: usize = 3309;
    const ML_DSA_CONTEXT: &[u8] = b"subverse-ml-dsa-65-v1";
    const SLH_DSA_192S_SIG_LEN: usize = 16224;
    const SLH_DSA_CONTEXT: &[u8] = b"subverse-slh-dsa-192s-v1";
    const ML_KEM_1024_PK_LEN: usize = 1568;
    const ML_KEM_1024_CT_LEN: usize = 1568;
    const P384_PK_COMPRESSED_LEN: usize = 49;
    const HYBRID_KEM_PK_LEN: usize = ML_KEM_1024_PK_LEN + P384_PK_COMPRESSED_LEN;
    const HYBRID_KEM_CT_LEN: usize = ML_KEM_1024_CT_LEN + P384_PK_COMPRESSED_LEN;

    fn run_on_large_stack<F, R>(f: F) -> R
    where
        F: FnOnce() -> R + Send + 'static,
        R: Send + 'static,
    {
        std::thread::Builder::new()
            .name("kcats-pq-stack".into())
            .stack_size(8 * 1024 * 1024)
            .spawn(f)
            .expect("spawn 8 MiB PQ stack thread")
            .join()
            .expect("join 8 MiB PQ stack thread")
    }

    fn normalize_seed_32(seed: &[u8]) -> [u8; 32] {
        if let Ok(arr) = <[u8; 32]>::try_from(seed) {
            arr
        } else {
            Sha256::digest(seed).into()
        }
    }

    fn hkdf_32(ikm: &[u8], salt: &[u8], info: &[u8]) -> [u8; 32] {
        let hk = Hkdf::<Sha256>::new(Some(salt), ikm);
        let mut out = [0u8; 32];
        hk.expand(info, &mut out).expect("32-byte HKDF");
        out
    }

    pub fn signing_keypair_from_seed(seed: &[u8]) -> ([u8; 32], Vec<u8>) {
        let s32 = normalize_seed_32(seed);
        let pk = run_on_large_stack(move || {
            let mut kp = ml_dsa_65::generate_key_pair(s32);
            let out = kp.verification_key.as_slice().to_vec();
            kp.signing_key.as_mut_slice().zeroize();
            out
        });
        (s32, pk)
    }

    pub fn ml_dsa_sign(seed: &[u8; 32], msg: &[u8]) -> Result<Vec<u8>, String> {
        let s32 = *seed;
        let msg_vec = msg.to_vec();
        let mut rnd = [0u8; 32];
        OsRng.fill_bytes(&mut rnd);
        run_on_large_stack(move || {
            let mut kp = ml_dsa_65::generate_key_pair(s32);
            let mut sk_bytes = Zeroizing::new([0u8; ML_DSA_65_SK_LEN]);
            sk_bytes.copy_from_slice(kp.signing_key.as_slice());
            kp.signing_key.as_mut_slice().zeroize();
            let sk = libcrux_ml_dsa::MLDSASigningKey::new(*sk_bytes);
            let sig = ml_dsa_65::sign(&sk, &msg_vec, ML_DSA_CONTEXT, rnd)
                .map_err(|_| "ML-DSA-65 sign failed".to_string())?;
            rnd.zeroize();
            Ok(sig.as_slice().to_vec())
        })
    }

    pub fn ml_dsa_verify(pubkey: &[u8], msg: &[u8], sig: &[u8]) -> Result<(), String> {
        let pk_arr: [u8; ML_DSA_65_PK_LEN] = pubkey
            .try_into()
            .map_err(|_| "invalid ML-DSA-65 pubkey len".to_string())?;
        let sig_arr: [u8; ML_DSA_65_SIG_LEN] = sig
            .try_into()
            .map_err(|_| "invalid ML-DSA-65 sig len".to_string())?;
        let msg_vec = msg.to_vec();
        run_on_large_stack(move || {
            let vk = MLDSA65VerificationKey::new(pk_arr);
            let s = MLDSA65Signature::new(sig_arr);
            ml_dsa_65::verify(&vk, &msg_vec, ML_DSA_CONTEXT, &s)
                .map_err(|_| "ML-DSA-65 verify failed".to_string())
        })
    }

    pub fn slh_dsa_keypair_from_seed(seed: &[u8]) -> ([u8; 32], Vec<u8>) {
        let s32 = normalize_seed_32(seed);
        let pk = run_on_large_stack(move || {
            let hk = Hkdf::<Sha256>::new(Some(b"subverse-slh-dsa-192s-seed-v1"), &s32);
            let mut raw = Zeroizing::new([0u8; 72]);
            hk.expand(b"keygen-72", &mut *raw).expect("72B HKDF");
            let sk = SlhSigningKey::<Sha2_192s>::slh_keygen_internal(
                &raw[0..24],
                &raw[24..48],
                &raw[48..72],
            );
            sk.verifying_key().to_bytes().to_vec()
        });
        (s32, pk)
    }

    pub fn slh_dsa_sign(seed: &[u8; 32], msg: &[u8]) -> Result<Vec<u8>, String> {
        let s32 = *seed;
        let msg_vec = msg.to_vec();
        run_on_large_stack(move || {
            let hk = Hkdf::<Sha256>::new(Some(b"subverse-slh-dsa-192s-seed-v1"), &s32);
            let mut raw = Zeroizing::new([0u8; 72]);
            hk.expand(b"keygen-72", &mut *raw).expect("72B HKDF");
            let sk = SlhSigningKey::<Sha2_192s>::slh_keygen_internal(
                &raw[0..24],
                &raw[24..48],
                &raw[48..72],
            );
            let sig = sk
                .try_sign_with_context(&msg_vec, SLH_DSA_CONTEXT, None)
                .map_err(|e| e.to_string())?;
            Ok(sig.to_bytes().to_vec())
        })
    }

    pub fn slh_dsa_verify(pubkey: &[u8], msg: &[u8], sig: &[u8]) -> Result<(), String> {
        if pubkey.len() != SLH_DSA_192S_PK_LEN || sig.len() != SLH_DSA_192S_SIG_LEN {
            return Err("invalid SLH-DSA size".into());
        }
        let pk_vec = pubkey.to_vec();
        let sig_vec = sig.to_vec();
        let msg_vec = msg.to_vec();
        run_on_large_stack(move || {
            let vk = SlhVerifyingKey::<Sha2_192s>::try_from(pk_vec.as_slice())
                .map_err(|e| e.to_string())?;
            let parsed = SlhSignature::<Sha2_192s>::try_from(sig_vec.as_slice())
                .map_err(|e| e.to_string())?;
            vk.try_verify_with_context(&msg_vec, SLH_DSA_CONTEXT, &parsed)
                .map_err(|e| e.to_string())
        })
    }

    fn derive_kem_parts(
        seed_32: &[u8; 32],
    ) -> (
        libcrux_ml_kem::mlkem1024::MlKem1024KeyPair,
        p384::SecretKey,
        [u8; P384_PK_COMPRESSED_LEN],
    ) {
        let s = *seed_32;
        run_on_large_stack(move || {
            let hk = Hkdf::<Sha256>::new(Some(b"subverse-hybrid-kem-seed-v1"), &s);
            let mut mlkem_seed = Zeroizing::new([0u8; 64]);
            hk.expand(b"ml-kem-1024-keygen-64", &mut *mlkem_seed)
                .expect("64B HKDF");
            let kp = mlkem1024::generate_key_pair(*mlkem_seed);
            let mut ctr: u32 = 0;
            let p384_sk = loop {
                let mut info = [0u8; 16];
                info[..12].copy_from_slice(b"p384-keygen:");
                info[12..16].copy_from_slice(&ctr.to_be_bytes());
                let mut cand = Zeroizing::new([0u8; 48]);
                hk.expand(&info, &mut *cand).expect("48B HKDF");
                if let Ok(sk) = p384::SecretKey::from_slice(&*cand) {
                    break sk;
                }
                ctr += 1;
            };
            let enc = p384_sk.public_key().to_sec1_point(true);
            let mut p384_pk = [0u8; P384_PK_COMPRESSED_LEN];
            p384_pk.copy_from_slice(enc.as_bytes());
            (kp, p384_sk, p384_pk)
        })
    }

    fn combine_ss(
        mlkem_ss: &[u8; 32],
        p384_ss: &[u8],
        mlkem_ct: &[u8; ML_KEM_1024_CT_LEN],
        ephem_pk: &[u8; P384_PK_COMPRESSED_LEN],
        recip_pk: &[u8; HYBRID_KEM_PK_LEN],
        ctx: &[u8],
    ) -> [u8; 32] {
        let mut ikm = Zeroizing::new([0u8; 80]);
        ikm[..32].copy_from_slice(mlkem_ss);
        ikm[32..80].copy_from_slice(&p384_ss[..48]);
        let mut th = Sha256::new();
        th.update(b"subverse-hybrid-kem-transcript-v1\0");
        th.update(mlkem_ct);
        th.update(ephem_pk);
        th.update(recip_pk);
        th.update(&(ctx.len() as u32).to_be_bytes());
        th.update(ctx);
        let td: [u8; 32] = th.finalize().into();
        hkdf_32(&*ikm, b"subverse-hybrid-kem-v1", &td)
    }

    pub fn kem_keypair_from_seed(seed: &[u8]) -> ([u8; 32], Vec<u8>) {
        let s32 = normalize_seed_32(seed);
        let (kp, _, p384_pk) = derive_kem_parts(&s32);
        let mut pk = Vec::with_capacity(HYBRID_KEM_PK_LEN);
        pk.extend_from_slice(kp.pk());
        pk.extend_from_slice(&p384_pk);
        (s32, pk)
    }

    pub fn kem_encapsulate(recip_pk: &[u8], ctx: &[u8]) -> Result<(Vec<u8>, [u8; 32]), String> {
        let recip_arr: [u8; HYBRID_KEM_PK_LEN] = recip_pk
            .try_into()
            .map_err(|_| "invalid Hybrid KEM pubkey len".to_string())?;
        let p384_slice = &recip_arr[ML_KEM_1024_PK_LEN..];
        if p384_slice[0] != 0x02 && p384_slice[0] != 0x03 {
            return Err("P-384 pubkey must be compressed".into());
        }
        let recip_p384 =
            p384::PublicKey::from_sec1_bytes(p384_slice).map_err(|e| e.to_string())?;
        let mut mlkem_rand = [0u8; 32];
        OsRng.fill_bytes(&mut mlkem_rand);
        let mut ephem_seed = Zeroizing::new([0u8; 32]);
        OsRng.fill_bytes(&mut *ephem_seed);
        let ctx_vec = ctx.to_vec();
        let recip_box = Box::new(recip_arr);
        run_on_large_stack(move || {
            let mut mpk_bytes = [0u8; ML_KEM_1024_PK_LEN];
            mpk_bytes.copy_from_slice(&recip_box[..ML_KEM_1024_PK_LEN]);
            let mpk = MlKem1024PublicKey::from(mpk_bytes);
            if !mlkem1024::validate_public_key(&mpk) {
                mlkem_rand.zeroize();
                return Err("invalid ML-KEM-1024 pubkey".into());
            }
            let (mct, mut mss) = mlkem1024::encapsulate(&mpk, mlkem_rand);
            mlkem_rand.zeroize();
            let hk = Hkdf::<Sha256>::new(Some(b"subverse-hybrid-kem-ephem-v1"), &*ephem_seed);
            let mut ctr: u32 = 0;
            let ephem_sk = loop {
                let mut info = [0u8; 16];
                info[..12].copy_from_slice(b"p384-ephem::");
                info[12..16].copy_from_slice(&ctr.to_be_bytes());
                let mut cand = Zeroizing::new([0u8; 48]);
                hk.expand(&info, &mut *cand).expect("48B HKDF");
                if let Ok(sk) = p384::SecretKey::from_slice(&*cand) {
                    break sk;
                }
                ctr += 1;
            };
            let ephem_enc = ephem_sk.public_key().to_sec1_point(true);
            let mut ephem_pk = [0u8; P384_PK_COMPRESSED_LEN];
            ephem_pk.copy_from_slice(ephem_enc.as_bytes());
            let p384_ss =
                p384::ecdh::diffie_hellman(ephem_sk.to_nonzero_scalar(), recip_p384.as_affine());
            let ss = combine_ss(
                &mss,
                p384_ss.raw_secret_bytes().as_slice(),
                mct.as_slice(),
                &ephem_pk,
                &recip_box,
                &ctx_vec,
            );
            mss.zeroize();
            let mut ct = Vec::with_capacity(HYBRID_KEM_CT_LEN);
            ct.extend_from_slice(mct.as_slice());
            ct.extend_from_slice(&ephem_pk);
            Ok((ct, ss))
        })
    }

    pub fn kem_decapsulate(
        seed_32: &[u8; 32],
        ct: &[u8],
        ctx: &[u8],
    ) -> Result<[u8; 32], String> {
        if ct.len() != HYBRID_KEM_CT_LEN {
            return Err("invalid Hybrid KEM ciphertext len".into());
        }
        let mut ct_box = Box::new([0u8; HYBRID_KEM_CT_LEN]);
        ct_box.copy_from_slice(ct);
        let ephem_slice = &ct_box[ML_KEM_1024_CT_LEN..];
        if ephem_slice[0] != 0x02 && ephem_slice[0] != 0x03 {
            return Err("ephemeral P-384 pubkey must be compressed".into());
        }
        let ephem_p384 =
            p384::PublicKey::from_sec1_bytes(ephem_slice).map_err(|e| e.to_string())?;
        let s = *seed_32;
        let ctx_vec = ctx.to_vec();
        run_on_large_stack(move || {
            let (kp, p384_sk, p384_pk) = derive_kem_parts(&s);
            let mut recip_pk = Box::new([0u8; HYBRID_KEM_PK_LEN]);
            recip_pk[..ML_KEM_1024_PK_LEN].copy_from_slice(kp.pk());
            recip_pk[ML_KEM_1024_PK_LEN..].copy_from_slice(&p384_pk);
            let mut mct_bytes = [0u8; ML_KEM_1024_CT_LEN];
            mct_bytes.copy_from_slice(&ct_box[..ML_KEM_1024_CT_LEN]);
            let mct = MlKem1024Ciphertext::from(mct_bytes);
            let mut mss = mlkem1024::decapsulate(kp.private_key(), &mct);
            let mut ephem_pk = [0u8; P384_PK_COMPRESSED_LEN];
            ephem_pk.copy_from_slice(&ct_box[ML_KEM_1024_CT_LEN..]);
            let p384_ss =
                p384::ecdh::diffie_hellman(p384_sk.to_nonzero_scalar(), ephem_p384.as_affine());
            let ss = combine_ss(
                &mss,
                p384_ss.raw_secret_bytes().as_slice(),
                mct.as_slice(),
                &ephem_pk,
                &recip_pk,
                &ctx_vec,
            );
            mss.zeroize();
            Ok(ss)
        })
    }

    pub fn seal_for_kem_pubkey(
        recip_pk: &[u8],
        ctx: &[u8],
        pt: &[u8],
    ) -> Result<Vec<u8>, String> {
        let (ct, mut ss) = kem_encapsulate(recip_pk, ctx)?;
        let aead_key = hkdf_32(&ss, b"subverse-hybrid-kem-box-v1", ctx);
        ss.zeroize();
        let cipher = ChaCha20Poly1305::new(Key::from_slice(&aead_key));
        let mut nonce = [0u8; 12];
        OsRng.fill_bytes(&mut nonce);
        let body = cipher
            .encrypt(Nonce::from_slice(&nonce), Payload { msg: pt, aad: ctx })
            .map_err(|e| e.to_string())?;
        let mut out = Vec::with_capacity(ct.len() + 12 + body.len());
        out.extend_from_slice(&ct);
        out.extend_from_slice(&nonce);
        out.extend_from_slice(&body);
        Ok(out)
    }

    pub fn open_with_kem_seed(
        seed_32: &[u8; 32],
        ctx: &[u8],
        sealed: &[u8],
    ) -> Result<Vec<u8>, String> {
        if sealed.len() < HYBRID_KEM_CT_LEN + 12 + 16 {
            return Err("truncated KEM sealed box".into());
        }
        let (ct, rest) = sealed.split_at(HYBRID_KEM_CT_LEN);
        let (nonce, body) = rest.split_at(12);
        let mut ss = kem_decapsulate(seed_32, ct, ctx)?;
        let aead_key = hkdf_32(&ss, b"subverse-hybrid-kem-box-v1", ctx);
        ss.zeroize();
        let cipher = ChaCha20Poly1305::new(Key::from_slice(&aead_key));
        cipher
            .decrypt(Nonce::from_slice(nonce), Payload { msg: body, aad: ctx })
            .map_err(|e| e.to_string())
    }
}

pub fn hash(i: Item) -> ItemResult {
    let b = Bytes::try_derive(i)?;
    Ok(Sha256::digest(&b).to_vec().fit())
}

/// `key`: `( seed_bytes -- signing_key_assoc )`
/// Deterministically derives an `ML-DSA-65` keypair (`32`-byte `[secret]` seed, `1952`-byte `[public]` key).
pub fn key(seed: Item) -> ItemResult {
    let sbs: Bytes = seed.try_fit().map_err(Error::derive)?;
    let (seed_32, pubkey) = pq_backend::signing_keypair_from_seed(&sbs);

    Ok(Arc::new(
        [
            (fit!("type"), fit!("signing-key")),
            (fit!("algorithm"), "ml-dsa-65".to_string().fit()),
            (fit!("secret"), seed_32.to_vec().fit()),
            (fit!("public"), pubkey.fit()),
        ]
        .rewrap::<assoc::AssociationContent, assoc::Entry>(),
    )
    .fit())
}

/// `root-key`: `( seed_bytes -- slh_dsa_key_assoc )`
/// Deterministically derives a pure-SHA-256 `SLH-DSA-SHA2-192s` cold root keypair
/// (`32`-byte `[secret]` seed, `48`-byte `[public]` key).
pub fn root_key(seed: Item) -> ItemResult {
    let sbs: Bytes = seed.try_fit().map_err(Error::derive)?;
    let (seed_32, pubkey) = pq_backend::slh_dsa_keypair_from_seed(&sbs);

    Ok(Arc::new(
        [
            (fit!("type"), fit!("slh-dsa-key")),
            (fit!("algorithm"), "slh-dsa-sha2-192s".to_string().fit()),
            (fit!("secret"), seed_32.to_vec().fit()),
            (fit!("public"), pubkey.fit()),
        ]
        .rewrap::<assoc::AssociationContent, assoc::Entry>(),
    )
    .fit())
}

fn is_slh_dsa_assoc(a: &assoc::Associative, pub_len_opt: Option<usize>) -> bool {
    if let Some(alg) = a.get(&fit!("algorithm")) {
        if let Ok(s) = String::try_derive(alg) {
            if s.starts_with("slh-dsa") {
                return true;
            }
            if s.starts_with("ml-dsa") {
                return false;
            }
        }
    }
    if a.get(&fit!("type")) == Some(fit!("slh-dsa-key")) {
        return true;
    }
    pub_len_opt == Some(SLH_DSA_192S_PK_LEN)
}

fn is_signing_type_tag(a: &assoc::Associative) -> bool {
    matches!(
        a.get(&fit!("type")),
        Some(v)
            if v == fit!("signing-key")
                || v == fit!("slh-dsa-key")
                || v == fit!("elliptic-curve-key")
    )
}

pub fn sign(k: Item, m: Item) -> ItemResult {
    let a = assoc::Associative::try_derive(k)?;
    if !is_signing_type_tag(&a) {
        return Err(Error::expected(fit!("signing-key"), a));
    }
    let raw_sec = Bytes::try_derive(
        a.get(&fit!("secret"))
            .ok_or_else(|| Error::expected(fit!("secret"), a.clone()))?,
    )?;
    let seed_32: [u8; 32] = raw_sec
        .try_into()
        .map_err(|_| Error::expected(fit!("secret-key"), Item::default()))?;
    let pub_len = a
        .get(&fit!("public"))
        .and_then(|v| Bytes::try_derive(v).ok())
        .map(|b| b.len());
    let message: Bytes = m.try_fit().map_err(Error::derive)?;

    let sig_bytes = if is_slh_dsa_assoc(&a, pub_len) {
        pq_backend::slh_dsa_sign(&seed_32, &message)
            .map_err(|e| crypto_err(&format!("slh-dsa sign failed: {e}")))?
    } else {
        pq_backend::ml_dsa_sign(&seed_32, &message)
            .map_err(|e| crypto_err(&format!("ml-dsa sign failed: {e}")))?
    };
    Ok(sig_bytes.fit())
}

pub fn verify(k: Item, m: Item, s: Item) -> ItemResult {
    let mret = m.clone();
    let a = assoc::Associative::try_derive(k)?;
    if !is_signing_type_tag(&a) {
        return Err(Error::expected(fit!("public-key"), Item::derive(a)));
    }
    let pub_bytes = Bytes::try_derive(
        a.get(&fit!("public"))
            .ok_or_else(|| Error::expected(fit!("public"), Item::default()))?,
    )?;
    let mbs: Bytes = m.try_fit().map_err(Error::derive)?;
    let sbs: Bytes = s.try_fit().map_err(Error::derive)?;

    let verified = if is_slh_dsa_assoc(&a, Some(pub_bytes.len())) {
        pq_backend::slh_dsa_verify(&pub_bytes, &mbs, &sbs).is_ok()
    } else {
        pq_backend::ml_dsa_verify(&pub_bytes, &mbs, &sbs).is_ok()
    };
    Ok(if verified { mret } else { Item::default() })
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

fn extract_var_bytes(item: Item, assoc_field: &str) -> Result<Vec<u8>, Error> {
    match item {
        Item::Bytes(b) => Ok(*b),
        other => {
            if let Ok(a) = assoc::Associative::try_derive(other.clone()) {
                let k = assoc::KeyItem::try_derive(assoc_field)?;
                let field_val = a
                    .get(&k)
                    .ok_or_else(|| Error::expected(fit!("bytes"), a))?;
                Bytes::try_derive(field_val)
            } else {
                Bytes::try_derive(other)
            }
        }
    }
}

fn extract_32_bytes(item: Item, assoc_field: &str) -> Result<[u8; 32], Error> {
    let raw = extract_var_bytes(item, assoc_field)?;
    raw.try_into()
        .map_err(|_| crypto_err("expected exactly 32-byte key"))
}

/// `kem-key`: `( seed_bytes -- kem_keypair_assoc )`
/// Deterministically derives a Hybrid `ML-KEM-1024 + P-384` keypair from `seed`
/// (`32`-byte `[secret]` seed, `1617`-byte `[public]` key; use `32 random kem-key` for random keys).
pub fn kem_key(seed: Item) -> ItemResult {
    let seed_bytes: Bytes = seed.try_fit().map_err(Error::derive)?;
    let (seed_32, pubkey) = pq_backend::kem_keypair_from_seed(&seed_bytes);

    Ok(Arc::new(
        [
            (fit!("type"), fit!("kem-key")),
            (fit!("algorithm"), "ml-kem-1024-p384".to_string().fit()),
            (fit!("secret"), seed_32.to_vec().fit()),
            (fit!("public"), pubkey.fit()),
        ]
        .rewrap::<assoc::AssociationContent, assoc::Entry>(),
    )
    .fit())
}

/// `kem-encap`: `( recipient_kem_assoc_or_public context_or_empty -- [ciphertext_bytes shared_32_bytes] )`
pub fn kem_encap(recip_item: Item, context_item: Item) -> ItemResult {
    let recip_pk = extract_var_bytes(recip_item, "public")?;
    let context = opt_bytes_or_str(context_item)?;
    let (ct, shared_32) = pq_backend::kem_encapsulate(&recip_pk, &context)
        .map_err(|e| crypto_err(&format!("kem-encap failed: {e}")))?;
    let ct_item: Item = ct.fit();
    let ss_item: Item = shared_32.to_vec().fit();
    Ok(list!(ct_item, ss_item).fit())
}

/// `kem-decap`: `( my_kem_assoc_or_secret ciphertext_bytes context_or_empty -- shared_32_bytes_or_🔳 )`
pub fn kem_decap(my_kem_item: Item, ct_item: Item, context_item: Item) -> ItemResult {
    let seed_32 = extract_32_bytes(my_kem_item, "secret")?;
    let ct: Bytes = ct_item.try_fit()?;
    let context = opt_bytes_or_str(context_item)?;
    match pq_backend::kem_decapsulate(&seed_32, &ct, &context) {
        Ok(shared_32) => Ok(shared_32.to_vec().fit()),
        Err(_) => Ok(Item::default()),
    }
}

/// `kem-seal`: `( recipient_kem_assoc_or_public context_or_empty plaintext_bytes_or_str -- sealed_box_bytes )`
pub fn kem_seal(recip_item: Item, context_item: Item, plaintext_item: Item) -> ItemResult {
    let recip_pk = extract_var_bytes(recip_item, "public")?;
    let context = opt_bytes_or_str(context_item)?;
    let plaintext = opt_bytes_or_str(plaintext_item)?;
    let sealed = pq_backend::seal_for_kem_pubkey(&recip_pk, &context, &plaintext)
        .map_err(|e| crypto_err(&format!("kem-seal failed: {e}")))?;
    Ok(sealed.fit())
}

/// `kem-open`: `( my_kem_assoc_or_secret context_or_empty sealed_box_bytes -- plaintext_bytes_or_🔳 )`
pub fn kem_open(my_kem_item: Item, context_item: Item, sealed_item: Item) -> ItemResult {
    let seed_32 = extract_32_bytes(my_kem_item, "secret")?;
    let context = opt_bytes_or_str(context_item)?;
    let sealed: Bytes = sealed_item.try_fit()?;
    match pq_backend::open_with_kem_seed(&seed_32, &context, &sealed) {
        Ok(pt) => Ok(pt.fit()),
        Err(_) => Ok(Item::default()),
    }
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
