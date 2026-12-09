//! logfmt support.
//!
//! For more details about the format, see:
//!
//! - <https://www.brandur.org/logfmt>
//! - <https://grafana.com/docs/loki/latest/query/log_queries/#logfmt>
//! - <https://docs.appsignal.com/logging/formatting/logfmt>

use super::logfmt_bytes::{parse, Pair};
use jaq_json::{read::parse_single_num, Val};
use std::io;

pub(crate) const UNESCAPED: [&str; 5] = ["\n", "\r", "\t", "\\", "\""];
pub(crate) const ESCAPED: [&str; 5] = ["\\n", "\\r", "\\t", "\\\\", "\\\""];

fn parse_val(val: Vec<u8>) -> Val {
    if val == b"null" {
        Val::Null
    } else if val == b"true" {
        Val::Bool(true)
    } else if val == b"false" {
        Val::Bool(false)
    } else if let Some(num) = parse_single_num(&val) {
        Val::Num(num)
    } else if val.contains(&b'\\') {
        let ac = aho_corasick::AhoCorasick::new(ESCAPED).unwrap();
        Val::utf8_str(ac.replace_all_bytes(&val, &UNESCAPED))
    } else {
        Val::utf8_str(val)
    }
}

fn val_of_row(row: impl Iterator<Item = Pair>) -> Val {
    // ignore all pairs that have no value
    let from_pair = |pair: Pair| Some((Val::utf8_str(pair.key), parse_val(pair.val?)));
    Val::obj(row.filter_map(from_pair).collect())
}

/// Split input into lines, separated by `\n` or `\r\n`.
///
/// Omits the last line if its empty.
fn read_lines(mut read: impl io::BufRead) -> impl Iterator<Item = io::Result<Vec<u8>>> {
    core::iter::from_fn(move || {
        let mut line = Vec::new();
        match read.read_until(b'\n', &mut line) {
            Ok(0) => None,
            Ok(_n) => {
                if line.last() == Some(&b'\n') {
                    line.pop();
                    if line.last() == Some(&b'\r') {
                        line.pop();
                    }
                }
                Some(Ok(line))
            }
            Err(e) => Some(Err(e)),
        }
    })
}

/// Parse a sequence of logfmt values.
pub fn parse_many(b: &[u8]) -> impl Iterator<Item = Val> + '_ {
    use bstr::ByteSlice;
    b.lines().map(|l| val_of_row(parse(l)))
}

/// Read a sequence of logfmt values.
pub fn read_many(read: impl io::BufRead) -> impl Iterator<Item = io::Result<Val>> {
    read_lines(read).map(|r| r.map(|l| val_of_row(parse(&l))))
}

#[cfg(test)]
mod tests {
    use super::parse;

    #[test]
    fn simple() {
        let input = b"the_key=val";
        let [kv] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"the_key");
        assert_eq!(kv.val.as_deref(), Some(b"val".as_slice()));
    }

    #[test]
    fn with_spaces() {
        let input = b"   key=val   ";
        let [kv] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"key");
        assert_eq!(kv.val.as_deref(), Some(b"val".as_slice()));
    }

    #[test]
    fn with_garbage() {
        let input = b" \"not this\"  WRONG PI=3.1415 also_incorrect  ";
        let [_, _, kv, _] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"PI");
        assert_eq!(kv.val.as_deref(), Some(b"3.1415".as_slice()));
    }

    #[test]
    fn multi_eq() {
        let input = b"a=b=c";
        let [kv] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"b");
        assert_eq!(kv.val.as_deref(), Some(b"c".as_slice()));
    }

    #[test]
    fn quoted_value() {
        let input = b"message=\"hello, world!\"";
        let [kv] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"message");
        assert_eq!(kv.val.as_deref(), Some(b"hello, world!".as_slice()));
    }

    #[test]
    fn quoted_key() {
        let input = b"\"first name\"=Tim";
        let [kv] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"first name");
        assert_eq!(kv.val.as_deref(), Some(b"Tim".as_slice()));
    }

    #[test]
    fn mixed_quotes() {
        let input = b"WRONG\"key\"=val\"INCORRECT\"";
        let [kv] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"WRONGkey");
        assert_eq!(kv.val.as_deref(), Some(b"valINCORRECT".as_slice()));
    }

    #[test]
    fn missing_spaces() {
        // edge case: quoted fields are mixed with non-quoted and delimiting spaces are missing
        let input = b"\"key1\"=val1\"key2\"=val2";
        let [kv] = parse(input).collect::<Vec<_>>().try_into().unwrap();
        assert_eq!(kv.key, b"val1key2");
        assert_eq!(kv.val.as_deref(), Some(b"val2".as_slice()));
    }

    #[test]
    fn empty_key() {
        // an empty key is considered as garbage
        let input = b"\"\"=val";
        let [] = parse(input).collect::<Vec<_>>().try_into().unwrap();
    }
}
