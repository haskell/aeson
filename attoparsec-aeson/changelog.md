# Changelog for attoparsec-aeson

For the latest version of this document, please see [https://github.com/haskell/aeson/blob/master/attoparsec-aeson/changelog.md](https://github.com/haskell/aeson/blob/master/attoparsec-aeson/changelog.md).

## 2.2.2.2 - Upcoming

- Reject unescaped control characters in strings that also contain an
  escape or a non-ASCII character, as aeson does since 2.2.4.0 (#1139).
- Reject exponents outside the range of `Int` in numbers, as
  aeson does since 2.3.3.0. Previously they overflowed.
- Reject malformed exponents: `e` or `E` not followed by an integer.
  Previously, the parser would return the mantissa without consuming the `e` or `E`.
