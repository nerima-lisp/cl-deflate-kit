# Changelog

## Unreleased

## 0.5.0

- Print `checksum-error` reports. Printing one used to signal
  `no-applicable-method-error`, and `deflate-error-message` was unbound. The
  condition now has `deflate-error-format` and `deflate-error-reason`, and
  reads `Invalid GZIP checksum (expected 0000002A, got 0000002B)`.
- Define `gzip-member-header-extra`, the documented alias of
  `gzip-member-header-fextra`. The symbol was exported but had no function.
- Signal `type-error` from `gzip-encode` when `:mtime` is not an unsigned 32-bit
  integer. It used to keep the low 32 bits, so `-1` became `4294967295` and
  `4294967296` became `0`.
- Validate the `:start` and `:end` of `crc32` and `adler32`. A range outside the
  input now signals `inflate-invalid-data` with reason `:invalid-input-range`,
  as `inflate` does. `crc32` used to return the checksum of nothing for
  `:start` past `:end` and an array-index error for `:end` past the end;
  `adler32` signaled a bounding-indices error.
- Report the whole decode in the `inflate-size-limit-exceeded` that `gzip-decode`
  signals for a multi-member stream. `deflate-output-limit-limit` was the budget
  left for the failing member and `inflate-error-observed` its own size. They are
  now the limit the caller set and the total output size, including the literal
  or back-reference copy that was refused.
- Signal `deflate-error` when `inflate` or `make-inflate-stream` gets both
  `:max-output` and `:max-output-bytes`, as `gzip-decode` and `zlib-decode`
  already do. Naming both is the conflict even when one value is `nil`.
  `inflate` used to take `:max-output` and ignore the other.
- Return a message from `deflate-error-message` for `invalid-container-error` and
  `unsupported-container-error`. It signaled an unbound slot because gzip, zlib
  and Zstandard container errors carry a format and a reason but no message. The
  message is the report, such as `Invalid GZIP stream: truncated member header`.

## 0.4.0

- Add the public Brotli decoder API: `brotli-decode`, `make-brotli-stream`,
  `brotli-stream-push`, and `brotli-stream-finish`.
- Support `:max-output-bytes`, its `:max-output` alias, `:max-input-bytes`, and
  `:unbounded` for Brotli decoding. One-shot decoding accepts the output-limit
  options; stream construction also accepts the compressed-input limit.
- Report malformed data as `brotli-invalid-data`, output overflow as
  `brotli-size-limit-exceeded`, and compressed-input overflow as
  `brotli-input-limit-exceeded`. Their readers and parent conditions are listed
  in the README.
- Add the public Zstandard decoder API: `zstd-decode`, `make-zstd-stream`,
  `zstd-stream-push`, and `zstd-stream-finish`.
- Support `:max-output-bytes`, its `:max-output` alias, `:max-input-bytes`,
  `:max-window-size-bytes`, and `:unbounded` for Zstandard decoding.
- Require Zstandard output, input, and window limits to be nonnegative integers.
- Report the failing byte position for Zstandard checksum and unsupported
  dictionary-ID errors.
- Reduce overhead in Zstandard bitstream decoding, Brotli bit reading, and
  Brotli reference decoding.

## 0.3.0

- Improve raw DEFLATE and INFLATE throughput against the `aitools` codec at
  revision `1b20c3ab` on 2 MiB high-entropy and text inputs.
- Add explicit `:unbounded t` mode to raw INFLATE, streaming INFLATE, and gzip decode while retaining the 16 MiB default limit.
- Add gzip header parsing at an input offset and bounded first-member prefix decoding.
- Add malformed-input, output-limit, concatenated-member, and property-based round-trip tests.

## 0.2.0

- Expose parsed gzip member headers as the second value from `gzip-decode`.
- Add opt-in support for trailing padding made only of zero-valued bytes after
  one or more gzip members.

## 0.1.2

- Standardized CI and release verification on Ubuntu x86_64 runners.

## 0.1.1

- Reject reserved RFC 1951 dynamic Huffman counts.
- Reject `:raw nil` and `:sync-flush t` in one-shot `deflate`; `deflater-flush`
  supports only the default `:sync t`.

## 0.1.0

- Added pure Common Lisp RFC 1951 DEFLATE, RFC 1950 zlib, and RFC 1952 gzip codecs.
- Added bounded decompression with explicit output-limit conditions.
- Added one-shot and chunk-accumulating stream APIs.
- Added checksum validation, malformed-input checks, external gzip interoperability tests, and Nix-based CI.
