use super::utils::adjust_password;
use crate::error::Result;
use chacha20poly1305::aead::{Aead, KeyInit};
use chacha20poly1305::{Key, XChaCha20Poly1305, XNonce};
use rand::random;
use std::io::{Read, Write};

type Cipher = XChaCha20Poly1305;

pub fn decrypt(source: &mut dyn Read, password: &str) -> Result<Vec<u8>> {
    let mut nonce = XNonce::default();
    source.read_exact(&mut nonce)?;

    let mut ciphertext = Vec::new();
    source.read_to_end(&mut ciphertext)?;

    let key: Key = adjust_password(password).into();
    let cipher = Cipher::new(&key);

    let decrypted = cipher
        .decrypt(&nonce, ciphertext.as_ref())
        .map_err(|_| "File cannot be decrypted")?;

    Ok(decrypted)
}

pub fn encrypt(writer: &mut dyn Write, data: &[u8], password: &str) -> Result<()> {
    let key: Key = adjust_password(password).into();
    let cipher = Cipher::new(&key);

    let nonce: XNonce = random::<[u8; 24]>().into();

    let encrypted = cipher
        .encrypt(&nonce, data)
        .map_err(|_| "File cannot be encrypted")?;

    writer.write_all(&nonce)?;
    writer.write_all(&encrypted)?;
    Ok(())
}

#[cfg(test)]
mod test {
    use super::*;
    use std::io::Cursor;

    #[test]
    fn test_encrypt_and_decrypt_back() {
        let password = "qwerty123456";
        let data = b"Hello, World!";
        let mut encrypted = Vec::new();
        encrypt(&mut encrypted, data, password).unwrap();
        let decrypted = decrypt(&mut Cursor::new(&encrypted), password).unwrap();
        assert_eq!(decrypted, data);
    }
}
