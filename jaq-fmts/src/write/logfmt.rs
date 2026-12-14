//! logfmt support.
//!
//! See [`crate::read::logfmt`].

use bytes::Bytes;
use core::fmt::{self, Display, Formatter};
use jaq_json::{Num, Val};
use std::io;

/// Sequence of key-value pairs.
pub struct Row<'a>(Vec<(&'a Bytes, Value<'a>)>);

enum Value<'a> {
    Null,
    Bool(bool),
    Num(&'a Num),
    Str(&'a Bytes),
}

/// Serialisation error.
#[derive(Debug)]
pub enum Error {
    /// non-object value as row
    Row(Val),
    /// non-string key in object
    Key(Val),
    /// byte string, array, or object
    Val(Val),
}

impl Display for Error {
    fn fmt(&self, f: &mut Formatter) -> fmt::Result {
        match self {
            Self::Row(v) => write!(f, "logfmt rows must be objects, found: {v}"),
            Self::Key(v) => write!(f, "logfmt keys must be non-empty strings, found: {v}"),
            Self::Val(v) => write!(f, "could not encode {v} as logfmt value"),
        }
    }
}

impl<'a> TryFrom<&'a Val> for Row<'a> {
    type Error = Error;
    fn try_from(v: &'a Val) -> Result<Self, Self::Error> {
        let from_val = |v: &'a Val| match v {
            Val::Null => Ok(Value::Null),
            Val::Bool(b) => Ok(Value::Bool(*b)),
            Val::Num(n) => Ok(Value::Num(n)),
            Val::TStr(s) if !s.is_empty() => Ok(Value::Str(s)),
            _ => Err(Error::Val(v.clone())),
        };
        let from_field = |(k, v): (&'a Val, &'a Val)| match k {
            Val::TStr(k) if !k.is_empty() => Ok((&**k, from_val(v)?)),
            _ => Err(Error::Key(k.clone())),
        };
        match v {
            Val::Obj(o) => o.iter().map(from_field).collect::<Result<_, _>>().map(Row),
            _ => Err(Error::Row(v.clone())),
        }
    }
}

impl<'a> Row<'a> {
    /// Write a logfmt row.
    pub fn write(&self, w: &mut dyn io::Write) -> io::Result<()> {
        let mut first = true;
        self.0.iter().try_for_each(|(k, v)| {
            if !core::mem::take(&mut first) {
                write!(w, " ")?;
            }
            write_str(k, w)?;
            write!(w, "=")?;
            v.write(w)
        })
    }
}

impl Value<'_> {
    fn write(&self, w: &mut dyn io::Write) -> io::Result<()> {
        match self {
            Value::Null => write!(w, "null"),
            Value::Bool(b) => write!(w, "{b}"),
            Value::Num(n) => write!(w, "{n}"),
            Value::Str(s) => write_str(s, w),
        }
    }
}

fn write_str(s: &[u8], w: &mut dyn io::Write) -> io::Result<()> {
    use crate::read::logfmt::{ESCAPED, UNESCAPED};
    let chars = UNESCAPED.map(|c| *c.as_bytes().first().unwrap());
    let is_special = |c: &u8| matches!(*c, b'=' | b' ') || chars.contains(c);
    if s.iter().any(is_special) {
        let ac = aho_corasick::AhoCorasick::new(UNESCAPED).unwrap();
        write!(w, "\"")?;
        w.write_all(&ac.replace_all_bytes(s, &ESCAPED))?;
        write!(w, "\"")
    } else {
        w.write_all(s)
    }
}

#[cfg(test)]
mod tests {
    fn str_esc(s: &[u8]) -> Vec<u8> {
        let mut buf = Vec::new();
        super::write_str(s, &mut buf).unwrap();
        buf
    }

    #[test]
    fn str_escape_none() {
        let url = b"https://github.com/01mf02/jaq#installation";
        for s in [url.as_slice(), b"null", b"true", b"3.14", b"fooBar_baz"] {
            assert_eq!(str_esc(s), s)
        }
    }

    #[test]
    fn str_escape_some() {
        assert_eq!(str_esc(b"hello, world!"), b"\"hello, world!\"");
        assert_eq!(str_esc(b"2=2"), b"\"2=2\"");
        assert_eq!(str_esc(b"message=\"hello\""), b"\"message=\\\"hello\\\"\"");
        let input = b"{a: 1, b: \"hello\", c: [1,2,3]}";
        assert_eq!(str_esc(input), b"\"{a: 1, b: \\\"hello\\\", c: [1,2,3]}\"");
    }
}
