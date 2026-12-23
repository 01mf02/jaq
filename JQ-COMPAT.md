# jq-compatible jaq (local fork)

This branch changes jaq where it silently gives a different answer than jq 1.8.
The manual in `docs/` still describes upstream jaq; this file lists what differs from it.

Changed to match jq:

- Updates: missing paths are created, arrays are padded with null, only the
  first output is used, and empty outputs are deleted together at the end.
- `del` and `delpaths` interpret all paths relative to the original input and keep key order.
- `pick` supports arrays; `flatten`, `from_entries`, `has`, `join` and `match` follow jq.
- `f + g` varies `f` fastest. The same goes for other operators and string interpolation.
- Computed numbers print like in jq (`4/2` is `2`), NaN prints as `null`.
- Division by zero is an error, and `%` truncates its operands to integers.
- Regular expressions support Unicode classes and case folding.
- `-s` and `-n` with several files run the filter once.
- New filters: `INDEX`, `IN`, `tostream`, `fromstream`, `truncate_stream`.

Still different from jq, without an error:

- Objects can have non-string keys, so `{} | .[0] = 1` prints `{0:1}`, which is not JSON.
- Number literals keep their spelling (`1e5` instead of `1E+5`), and `-0` is read as `0`.
- Integers are exact instead of being rounded to 64-bit floats.
- `reduce`/`foreach` whose update yields zero or several outputs.
- `$` in a regex does not match before a final newline.
- `todate` keeps fractional seconds.
- `gsub` with a replacement that yields several outputs, `limit` with a negative count.
- `"nan"`, `".5" | tonumber` fail.
- Comments in JSON input are accepted.

Missing (error): `--stream`, `--seq`, `--jsonargs`, `-a`, `--unbuffered`,
`input_line_number`, `$__loc__`, `@base32d`, `trimstr`, `have_decnum`, and literals such as `.5`.
