use super::*;
use crate::{invalid_data, Format};
use jaq_json::Val;
use std::io::{self, Write};

type Result<T = (), E = io::Error> = core::result::Result<T, E>;

fn map_err_to_string<T, E: core::fmt::Display>(r: Result<T, E>) -> Result<T> {
    r.map_err(|e| invalid_data(e.to_string()))
}

/// Write value.
pub fn write(w: &mut dyn Write, writer: &Writer, val: &Val) -> Result {
    let Writer { format, pp, join } = writer;

    let yaml_doc = !join && matches!(format, Format::Yaml);
    if yaml_doc {
        // start of YAML document
        writeln!(w, "---")?
    }

    match (val, format) {
        (Val::BStr(b) | Val::TStr(b), Format::Raw0) if b.contains(&b'\0') => {
            let nul_err = "cannot dump a string containing NUL with `--to raw0` or `--raw-output0`";
            return Err(io::Error::new(io::ErrorKind::InvalidData, nul_err));
        }
        (Val::BStr(b) | Val::TStr(b), Format::Raw | Format::Raw0) => w.write_all(b)?,
        (_, Format::Cbor) => cbor::write(w, val)?,
        (_, Format::Json | Format::Raw | Format::Raw0) => jaq_json::write::write(w, pp, 0, val)?,
        (_, Format::Yaml) => yaml::write(w, pp, 0, val)?,
        (_, Format::Toml) => write!(w, "{}", map_err_to_string(toml::Root::try_from(val))?)?,
        (_, Format::Xml) => map_err_to_string(xml::Xml::try_from(val))?.write(w)?,
        (_, Format::Csv) => map_err_to_string(tabular::Row::try_from(val))?.write_csv(w)?,
        (_, Format::Tsv) => map_err_to_string(tabular::Row::try_from(val))?.write_tsv(w)?,
        (_, Format::LogFmt) => map_err_to_string(logfmt::Row::try_from(val))?.write(w)?,
    };

    let end: &[u8] = match format {
        Format::Cbor | Format::Toml => b"",
        Format::Yaml | Format::LogFmt | Format::Csv | Format::Tsv => b"\n",
        Format::Json | Format::Raw | Format::Raw0 | Format::Xml if *join => b"",
        Format::Json | Format::Raw | Format::Xml => b"\n",
        Format::Raw0 => b"\0",
    };

    w.write_all(end)?;

    if yaml_doc {
        // end of YAML document
        writeln!(w, "...")?;
    }

    // consoles usually flush when printing "\n"
    // if we did not print "\n" at the end, flush manually
    // when running `jaq -jn '"prompt> " | (., input)'`,
    // this flush is necessary to make "prompt> " appear first
    if end == b"\n" {
        // this case is critical when writing to files; e.g.,
        // `seq 1000 | strace -ce trace=write jaq  > foo` and
        // `seq 1000 | strace -ce trace=write jaq -o foo`
        // both show a single `write` syscall due to not flushing here
        Ok(())
    } else {
        w.flush()
    }
}
