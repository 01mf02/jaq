//! Low-level logfmt line parser.
//!
//! This is an adapted version of
//! <https://github.com/brandur/logfmt/blob/a9b2c1a225b023cabc8bfd456040dfc466ae4c11/src/lib.rs>
//! that can deal with non-UTF-8 strings.

#[derive(Clone, Debug, PartialEq)]
pub struct Pair {
    pub key: Vec<u8>,
    pub val: Option<Vec<u8>>,
}

fn complete_pair(buf: Vec<u8>, pair: Option<Pair>) -> Pair {
    match pair {
        Some(Pair { key: k, val: _ }) => Pair {
            key: k,
            val: Some(buf),
        },
        None => Pair {
            key: buf,
            val: None,
        },
    }
}

pub fn parse(message: &[u8]) -> Vec<Pair> {
    let mut pair: Option<Pair> = None;
    let mut pairs: Vec<Pair> = Vec::new();
    let mut buf = Vec::new();

    let mut escape = false;
    let mut garbage = false;
    let mut quoted = false;

    for c in message {
        match (quoted, c) {
            (false, b' ') => {
                if !buf.is_empty() {
                    if !garbage {
                        // the buffer that we just processed is either a value
                        // or a valueless key depending on the current state of
                        // `pair`
                        pairs.push(complete_pair(buf, pair));
                        pair = None;
                    }
                    buf = Vec::new();
                }
                garbage = false;
            }
            (false, b'=') => {
                if !buf.is_empty() {
                    pair = Some(Pair {
                        key: buf,
                        val: None,
                    });
                    buf = Vec::new();
                } else {
                    garbage = true;
                }
            }
            (true, b'\\') => {
                escape = true;
            }
            (_, b'"') => {
                if escape {
                    buf.push(*c);
                    escape = false;
                } else {
                    quoted = !quoted;
                }
            }
            _ => {
                // if the last character we read was an escape, but this
                // character was not a quote, then store the escape back into the
                // buffer
                if escape {
                    buf.push(b'\\');
                    escape = false;
                }
                buf.push(*c);
            }
        }
    }

    // and process one final time at the end of the message to get the last
    // data point
    if !garbage {
        pairs.push(complete_pair(buf, pair));
    }

    pairs
}
