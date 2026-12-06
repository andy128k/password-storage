use rand::{RngExt, rng, seq::IndexedRandom};

#[rustfmt::skip]
const GENERATE_PASSWORD_ALPHABET: &[char] = &[
    'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k',      'm', 'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w', 'x', 'y', 'z',
    'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H',      'J', 'K', 'L', 'M', 'N',      'P', 'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z',
    '1', '2', '3', '4', '5', '6', '7', '8', '9',
    '!', '#', '$', '%', '(', ')', '*', '+', ',', '-', '.', '/',
    ':', ';', '?', '@', '[', ']', '^', '_', '{', '}', '~',
];

const GENERATE_PASSWORD_LENGTH: usize = 24;

#[rustfmt::skip]
const GENERATE_PASSWORD_VOWELS: &[&str] = &[
    "a", "e", "i", "o", "u", "y",
    "ae", "ai", "ao", "au", "ay",
    "ei", "eo", "eu", "ey",
    "io", "iu", "iy",
    "ou", "oy",
    "uy",
];

#[rustfmt::skip]
const GENERATE_PASSWORD_CONSONANTS: &[&str] = &[
    "b", "c", "d", "f", "g", "h", "j", "k", "l", "m", "n", "p", "q", "r", "s", "t", "v", "w", "x", "z",
];

pub fn generate_password() -> String {
    GENERATE_PASSWORD_ALPHABET
        .sample(&mut rng(), GENERATE_PASSWORD_LENGTH)
        .copied()
        .collect()
}

/// Бесконечный итератор, генерирующий случайные 0 и 1,
/// гарантируя что одинаковые значения никогда не идут более двух раз подряд.
pub struct NoTripleBitIterator {
    prev: Option<bool>,
    count: u8,
}

impl NoTripleBitIterator {
    pub fn new() -> Self {
        Self {
            prev: None,
            count: 0,
        }
    }
}

impl Iterator for NoTripleBitIterator {
    type Item = u8;

    fn next(&mut self) -> Option<Self::Item> {
        if self.count == 2 {
            // После двух одинаковых подряд — обязаны переключить
            self.prev = Some(!self.prev.unwrap());
            self.count = 1;
        } else {
            let val = rng().random();
            if self.prev == Some(val) {
                self.count += 1;
            } else {
                self.prev = Some(val);
                self.count = 1;
            }
        }
        Some(self.prev.unwrap() as u8)
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn test_length() {
        assert_eq!(generate_password().len(), GENERATE_PASSWORD_LENGTH);
    }

    #[test]
    fn test_no_triple_bits() {
        let bits = NoTripleBitIterator::new();
        let chunk: Vec<u8> = bits.take(1000).collect();
        for window in chunk.windows(3) {
            assert!(
                !(window[0] == window[1] && window[1] == window[2]),
                "three identical bits in a row: {}{}{}",
                window[0],
                window[1],
                window[2]
            );
        }
    }

    #[test]
    fn test_spanish_algorithm() {
        let bits = NoTripleBitIterator::new();
        let mut rng = rng();
        let password: String = bits
            .filter_map(|b| {
                if b != 0 {
                    GENERATE_PASSWORD_CONSONANTS
                } else {
                    GENERATE_PASSWORD_VOWELS
                }
                .choose(&mut rng)
            })
            .flat_map(|s| s.chars())
            .map(|c| {
                if rng.random_bool(0.25) {
                    c.to_ascii_uppercase()
                } else {
                    c
                }
            })
            .take(20)
            .collect();
        assert_eq!(password, "");
    }
}
