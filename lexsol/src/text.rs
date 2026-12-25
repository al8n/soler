//! Source text abstraction and shared lexical readers for Solidity and Yul.

use core::fmt;

use tokora::{
  Slice, Source,
  utils::{CharLen, DisplayHuman},
};

#[cfg(any(feature = "yul", feature = "solidity"))]
use tokora::{
  ReadFrontier, SimpleSpan,
  error::{Errors as TokoraErrors, UnexpectedLexeme},
  utils::{EscapedLexeme, Lexeme, PositionedChar, knowledge::LineTerminator},
};

#[cfg(any(feature = "yul", feature = "solidity"))]
use crate::{
  error::{EscapeSequenceError, HexStringError, StringError},
  tk::{Aside, Scan},
  types::LitStrDelimiterKind,
};

/// Cold error emitter that keeps fat `TokoraErrors` containers off hot scanner stack frames.
#[cfg(any(feature = "yul", feature = "solidity"))]
#[cold]
#[inline(never)]
pub(crate) fn emit_scan_error<K, Tok, E, OutErr>(
  out: &mut Aside<Tok, OutErr>,
  errors: E,
  wrap: fn(E) -> OutErr,
  start: usize,
  end: usize,
  looked: usize,
) -> Scan<K> {
  let scan = out.error(wrap(errors), start, end);
  if looked > end {
    scan.looked(ReadFrontier::ReadTo(looked))
  } else {
    scan
  }
}

mod sealed {
  pub trait SealedUnit {}
  impl SealedUnit for char {}
  impl SealedUnit for u8 {}

  pub trait SealedText<'inp> {}
  impl<'inp, S> SealedText<'inp> for S
  where
    S: tokora::Source<usize>
      + AsRef<<<S::Slice<'inp> as tokora::Slice<'inp>>::Char as super::CharUnit>::Text>
      + ?Sized
      + 'inp,
    S::Slice<'inp>: Clone,
    <S::Slice<'inp> as tokora::Slice<'inp>>::Char: super::CharUnit,
  {
  }
}

/// The character unit of a lexed source: `char` for UTF-8 text, `u8` for raw byte slices.
pub trait CharUnit:
  sealed::SealedUnit + CharLen + DisplayHuman + Copy + Eq + fmt::Debug + 'static
{
  /// Underlying unsized text slice (`str` for `char`, `[u8]` for `u8`).
  type Text: ?Sized;

  /// Converts an ASCII byte into this unit.
  fn from_ascii(byte: u8) -> Self;

  /// Views `text` as raw bytes.
  fn as_bytes(text: &Self::Text) -> &[u8];

  /// Reads one unit starting at byte offset `at` (which must be a valid unit boundary).
  fn read_at(text: &Self::Text, at: usize) -> Self;
}

impl CharUnit for char {
  type Text = str;

  #[inline(always)]
  fn from_ascii(byte: u8) -> Self {
    byte as char
  }

  #[inline(always)]
  fn as_bytes(text: &str) -> &[u8] {
    text.as_bytes()
  }

  #[inline(always)]
  fn read_at(text: &str, at: usize) -> Self {
    text[at..]
      .chars()
      .next()
      .expect("offset is a valid UTF-8 boundary before end of source")
  }
}

impl CharUnit for u8 {
  type Text = [u8];

  #[inline(always)]
  fn from_ascii(byte: u8) -> Self {
    byte
  }

  #[inline(always)]
  fn as_bytes(text: &[u8]) -> &[u8] {
    text
  }

  #[inline(always)]
  fn read_at(text: &[u8], at: usize) -> Self {
    text[at]
  }
}

/// A source text supported by `lexsol`: `str`, `[u8]`, `bytes::Bytes`, `hipstr::HipStr`,
/// `hipstr::HipByt`, or `packvec` 0.2 text/byte vectors.
pub trait SourceText<'inp>:
  sealed::SealedText<'inp>
  + Source<usize, Slice<'inp> = <Self as SourceText<'inp>>::Piece>
  + AsRef<<<Self as SourceText<'inp>>::Unit as CharUnit>::Text>
  + 'inp
{
  /// Slice type stored in tokens.
  type Piece: Slice<'inp, Char = Self::Unit> + Clone;
  /// Character unit (`char` or `u8`).
  type Unit: CharUnit;

  /// Views the source as raw bytes.
  #[inline(always)]
  fn octets(&self) -> &[u8] {
    Self::Unit::as_bytes(self.as_ref())
  }

  /// Views the source as its underlying `str` or `[u8]`.
  #[inline(always)]
  fn text(&self) -> &<Self::Unit as CharUnit>::Text {
    self.as_ref()
  }

  /// Reads the unit beginning at byte offset `at`.
  #[inline(always)]
  fn unit_at(&self, at: usize) -> Self::Unit {
    Self::Unit::read_at(self.text(), at)
  }
}

impl<'inp, S> SourceText<'inp> for S
where
  S: Source<usize>
    + AsRef<<<S::Slice<'inp> as Slice<'inp>>::Char as CharUnit>::Text>
    + ?Sized
    + 'inp,
  S::Slice<'inp>: Clone,
  <S::Slice<'inp> as Slice<'inp>>::Char: CharUnit,
{
  type Piece = S::Slice<'inp>;
  type Unit = <S::Slice<'inp> as Slice<'inp>>::Char;
}

// ── Byte classification table ────────────────────────────────────────────────────────────────────

/// `[a-zA-Z$_]`
#[cfg(any(feature = "yul", feature = "solidity"))]
pub(crate) const IDENT_START: u8 = 1 << 0;
/// `[a-zA-Z0-9$_]`
#[cfg(any(feature = "yul", feature = "solidity"))]
pub(crate) const IDENT_CONT: u8 = 1 << 1;
/// `[0-9]`
#[cfg(any(feature = "yul", feature = "solidity"))]
pub(crate) const DIGIT: u8 = 1 << 2;
/// `[0-9a-fA-F]`
#[cfg(any(feature = "yul", feature = "solidity"))]
pub(crate) const HEX_DIGIT: u8 = 1 << 3;
/// `' ' | '\t' | '\r' | '\n' | '\x0C'`
#[cfg(any(feature = "yul", feature = "solidity"))]
pub(crate) const WHITESPACE: u8 = 1 << 4;
/// Printable ASCII `0x20..=0x7E`
#[cfg(any(feature = "yul", feature = "solidity"))]
pub(crate) const PRINTABLE_ASCII: u8 = 1 << 5;

#[cfg(any(feature = "yul", feature = "solidity"))]
pub(crate) static CLASSES: [u8; 256] = {
  let mut table = [0u8; 256];
  let mut i = 0usize;
  while i < 256 {
    let b = i as u8;
    let mut flags = 0u8;
    if matches!(b, b'a'..=b'z' | b'A'..=b'Z' | b'_' | b'$') {
      flags |= IDENT_START | IDENT_CONT;
    }
    if b.is_ascii_digit() {
      flags |= IDENT_CONT | DIGIT | HEX_DIGIT;
    }
    if matches!(b, b'a'..=b'f' | b'A'..=b'F') {
      flags |= HEX_DIGIT;
    }
    if matches!(b, b' ' | b'\t' | b'\r' | b'\n' | 0x0C) {
      flags |= WHITESPACE;
    }
    if b >= 0x20 && b <= 0x7E {
      flags |= PRINTABLE_ASCII;
    }
    table[i] = flags;
    i += 1;
  }
  table
};

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
pub(crate) fn is_ident_cont(b: u8) -> bool {
  CLASSES[b as usize] & IDENT_CONT != 0
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
pub(crate) fn is_digit(b: u8) -> bool {
  CLASSES[b as usize] & DIGIT != 0
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
pub(crate) fn is_hex_digit(b: u8) -> bool {
  CLASSES[b as usize] & HEX_DIGIT != 0
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
pub(crate) fn is_printable_ascii(b: u8) -> bool {
  CLASSES[b as usize] & PRINTABLE_ASCII != 0
}

/// Scans an identifier run starting at `at` (where `bytes[at]` is `IDENT_START`).
#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
pub(crate) fn ident_end(bytes: &[u8], at: usize) -> usize {
  let mut end = at + 1;
  while end < bytes.len() && is_ident_cont(bytes[end]) {
    end += 1;
  }
  end
}

/// Scans a `//...` line comment starting at `at`, stopping before `\r`, `\n`, or EOF.
#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
pub(crate) fn line_comment_end(bytes: &[u8], at: usize) -> usize {
  let mut i = at + 2;
  while i < bytes.len() && bytes[i] != b'\n' && bytes[i] != b'\r' {
    i += 1;
  }
  i
}

/// Scans a `/* ... */` block comment starting at `at`.
///
/// Returns `Ok(end)` (exclusive of `*/`) when closed, or `Err(bytes.len())` when unclosed.
#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline]
pub(crate) fn block_comment_end(bytes: &[u8], at: usize) -> Result<usize, usize> {
  let mut i = at + 2;
  while i + 1 < bytes.len() {
    if bytes[i] == b'*' && bytes[i + 1] == b'/' {
      return Ok(i + 2);
    }
    i += 1;
  }
  Err(bytes.len())
}

// ── String literal readers ───────────────────────────────────────────────────────────────────────

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
fn delimiter_of(quote: u8) -> LitStrDelimiterKind {
  if quote == b'\'' {
    LitStrDelimiterKind::Single
  } else {
    LitStrDelimiterKind::Double
  }
}

/// Fast-path escape check at `slash` (`bytes[slash] == b'\\'`).
/// Returns `Some(next_index)` if valid, or `None` if malformed / at EOF.
#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
fn valid_escape_end(bytes: &[u8], slash: usize) -> Option<usize> {
  match *bytes.get(slash + 1)? {
    b'\'' | b'"' | b'\\' | b'n' | b'r' | b't' | b'\n' | b'\r' => Some(slash + 2),
    b'x' => {
      if bytes.get(slash + 2).copied().is_some_and(is_hex_digit)
        && bytes.get(slash + 3).copied().is_some_and(is_hex_digit)
      {
        Some(slash + 4)
      } else {
        None
      }
    }
    b'u' => {
      if bytes.get(slash + 2).copied().is_some_and(is_hex_digit)
        && bytes.get(slash + 3).copied().is_some_and(is_hex_digit)
        && bytes.get(slash + 4).copied().is_some_and(is_hex_digit)
        && bytes.get(slash + 5).copied().is_some_and(is_hex_digit)
      {
        Some(slash + 6)
      } else {
        None
      }
    }
    _ => None,
  }
}

/// Cold-path escape scanner at `slash` (`bytes[slash] == b'\\'`).
#[cfg(any(feature = "yul", feature = "solidity"))]
#[cold]
fn scan_escape_cold<U: CharUnit>(
  text: &U::Text,
  bytes: &[u8],
  slash: usize,
) -> (usize, Option<EscapeSequenceError<U>>) {
  let Some(&next) = bytes.get(slash + 1) else {
    return (slash + 1, None);
  };
  match next {
    b'\'' | b'"' | b'\\' | b'n' | b'r' | b't' | b'\n' | b'\r' => (slash + 2, None),
    b'x' => {
      let mut n = 0usize;
      while n < 2 && bytes.get(slash + 2 + n).copied().is_some_and(is_hex_digit) {
        n += 1;
      }
      let end = slash + 2 + n;
      if n == 2 {
        (end, None)
      } else {
        (
          end,
          Some(EscapeSequenceError::incomplete_hex(SimpleSpan::new(
            slash, end,
          ))),
        )
      }
    }
    b'u' => {
      let mut n = 0usize;
      while n < 4 && bytes.get(slash + 2 + n).copied().is_some_and(is_hex_digit) {
        n += 1;
      }
      let end = slash + 2 + n;
      if n == 4 {
        (end, None)
      } else {
        (
          end,
          Some(EscapeSequenceError::incomplete_unicode(SimpleSpan::new(
            slash, end,
          ))),
        )
      }
    }
    _ => {
      let ch = U::read_at(text, slash + 1);
      let end = slash + 1 + ch.char_len();
      let err = EscapeSequenceError::unsupported(EscapedLexeme::from_positioned_char(
        SimpleSpan::new(slash, end),
        PositionedChar::with_position(ch, slash + 1),
      ));
      (end, Some(err))
    }
  }
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
fn line_terminator_error<U: CharUnit>(
  bytes: &[u8],
  pos: usize,
) -> (usize, UnexpectedLexeme<U, LineTerminator>) {
  if bytes[pos] == b'\r' {
    if bytes.get(pos + 1) == Some(&b'\n') {
      (
        pos + 2,
        UnexpectedLexeme::new(
          Lexeme::Range(SimpleSpan::new(pos, pos + 2)),
          LineTerminator::CarriageReturnNewLine,
        ),
      )
    } else {
      (
        pos + 1,
        UnexpectedLexeme::new(
          Lexeme::Char(PositionedChar::with_position(U::from_ascii(b'\r'), pos)),
          LineTerminator::CarriageReturn,
        ),
      )
    }
  } else {
    (
      pos + 1,
      UnexpectedLexeme::new(
        Lexeme::Char(PositionedChar::with_position(U::from_ascii(b'\n'), pos)),
        LineTerminator::NewLine,
      ),
    )
  }
}

/// Fast path for a regular string literal (`"..."` or `'...'`).
///
/// Returns `Some((end, is_empty))` for a valid literal, or `None` when malformed/unclosed.
#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline]
pub(crate) fn scan_regular_string_fast(
  bytes: &[u8],
  start: usize,
  quote: u8,
) -> Option<(usize, bool)> {
  let mut i = start + 1;
  if bytes.get(i) == Some(&quote) {
    return Some((i + 1, true));
  }

  let len = bytes.len();
  while i < len {
    let b = bytes[i];
    if b == quote {
      return Some((i + 1, false));
    }
    if b == b'\\' {
      i = valid_escape_end(bytes, i)?;
      continue;
    }
    if is_printable_ascii(b) {
      i += 1;
      continue;
    }
    return None;
  }

  None
}

/// Cold error path for a malformed or unclosed regular string literal.
#[cfg(any(feature = "yul", feature = "solidity"))]
#[cold]
#[inline(never)]
pub(crate) fn scan_regular_string_err<U, E, K, Tok, OutErr>(
  text: &U::Text,
  bytes: &[u8],
  start: usize,
  quote: u8,
  out: &mut Aside<Tok, OutErr>,
  wrap: fn(TokoraErrors<E>) -> OutErr,
) -> Scan<K>
where
  U: CharUnit,
  E: From<StringError<U>>,
{
  let (end, errors) = scan_regular_string_cold::<U, E>(text, bytes, start, quote);
  emit_scan_error(out, errors, wrap, start, end, end)
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[cold]
#[inline(never)]
fn scan_regular_string_cold<U, E>(
  text: &U::Text,
  bytes: &[u8],
  start: usize,
  quote: u8,
) -> (usize, TokoraErrors<E>)
where
  U: CharUnit,
  E: From<StringError<U>>,
{
  let mut errors = TokoraErrors::new();
  let mut i = start + 1;

  while i < bytes.len() {
    let b = bytes[i];
    if b == quote {
      return (i + 1, errors);
    }
    if b == b'\r' || b == b'\n' {
      let (next, err) = line_terminator_error::<U>(bytes, i);
      errors.push(StringError::unexpected_line_terminator(err).into());
      i = next;
      continue;
    }
    if b == b'\\' {
      let (next, err) = scan_escape_cold::<U>(text, bytes, i);
      if let Some(err) = err {
        errors.push(StringError::EscapeSequenceError(err).into());
      }
      i = next;
      continue;
    }
    if is_printable_ascii(b) {
      i += 1;
      continue;
    }

    // Group consecutive unsupported units.
    let run_start = i;
    let first = U::read_at(text, i);
    let mut count = 1usize;
    i += first.char_len();
    while i < bytes.len() {
      let nb = bytes[i];
      if nb == quote || nb == b'\\' || nb == b'\r' || nb == b'\n' || is_printable_ascii(nb) {
        break;
      }
      let ch = U::read_at(text, i);
      i += ch.char_len();
      count += 1;
    }
    if count == 1 {
      errors.push(
        StringError::unsupported_character(PositionedChar::with_position(first, run_start)).into(),
      );
    } else {
      errors.push(StringError::unsupported_characters(SimpleSpan::new(run_start, i)).into());
    }
  }

  errors
    .push(StringError::unclosed(SimpleSpan::new(start, bytes.len()), delimiter_of(quote)).into());
  (bytes.len(), errors)
}

/// Fast path for a Solidity unicode string literal (`unicode"..."` or `unicode'...'`).
#[cfg(feature = "solidity")]
#[inline]
pub(crate) fn scan_unicode_string_fast(bytes: &[u8], start: usize, quote: u8) -> Option<usize> {
  let mut i = start + 8;
  let len = bytes.len();
  while i < len {
    let b = bytes[i];
    if b == quote {
      return Some(i + 1);
    }
    if b == b'\\' {
      i = valid_escape_end(bytes, i)?;
      continue;
    }
    if b == b'\r' || b == b'\n' {
      return None;
    }
    i += 1;
  }
  None
}

/// Cold error path for a Solidity unicode string literal.
#[cfg(feature = "solidity")]
#[cold]
#[inline(never)]
pub(crate) fn scan_unicode_string_err<U, K, Tok, OutErr>(
  text: &U::Text,
  bytes: &[u8],
  start: usize,
  quote: u8,
  out: &mut Aside<Tok, OutErr>,
  wrap: fn(crate::error::sol::Errors<U>) -> OutErr,
) -> Scan<K>
where
  U: CharUnit,
{
  let (end, errors) = scan_unicode_string_cold::<U>(text, bytes, start, quote);
  emit_scan_error(out, errors, wrap, start, end, end)
}

#[cfg(feature = "solidity")]
#[cold]
#[inline(never)]
fn scan_unicode_string_cold<U>(
  text: &U::Text,
  bytes: &[u8],
  start: usize,
  quote: u8,
) -> (usize, crate::error::sol::Errors<U>)
where
  U: CharUnit,
{
  use crate::error::sol::UnicodeStringError;

  let mut errors = TokoraErrors::new();
  let mut i = start + 8;

  while i < bytes.len() {
    let b = bytes[i];
    if b == quote {
      return (i + 1, errors);
    }
    if b == b'\r' || b == b'\n' {
      let (next, err) = line_terminator_error::<U>(bytes, i);
      errors.push(UnicodeStringError::unexpected_line_terminator(err).into());
      i = next;
      continue;
    }
    if b == b'\\' {
      let (next, err) = scan_escape_cold::<U>(text, bytes, i);
      if let Some(err) = err {
        errors.push(UnicodeStringError::EscapeSequenceError(err).into());
      }
      i = next;
      continue;
    }
    i += 1;
  }

  errors.push(
    UnicodeStringError::unclosed(SimpleSpan::new(start, bytes.len()), delimiter_of(quote)).into(),
  );
  (bytes.len(), errors)
}

/// Fast path for a hex string literal (`hex"..."` or `hex'...'`).
#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline]
pub(crate) fn scan_hex_string_fast(bytes: &[u8], start: usize, quote: u8) -> Option<usize> {
  let mut i = start + 4;
  if bytes.get(i) == Some(&quote) {
    return Some(i + 1);
  }

  if bytes.get(i).copied().is_some_and(is_hex_digit)
    && bytes.get(i + 1).copied().is_some_and(is_hex_digit)
  {
    i += 2;
    loop {
      match bytes.get(i) {
        Some(&b) if b == quote => return Some(i + 1),
        Some(&b'_') => {
          if bytes.get(i + 1).copied().is_some_and(is_hex_digit)
            && bytes.get(i + 2).copied().is_some_and(is_hex_digit)
          {
            i += 3;
            continue;
          }
          return None;
        }
        Some(&b) if is_hex_digit(b) => {
          if bytes.get(i + 1).copied().is_some_and(is_hex_digit) {
            i += 2;
            continue;
          }
          return None;
        }
        _ => return None,
      }
    }
  }

  None
}

/// Cold error path for a hex string literal.
#[cfg(any(feature = "yul", feature = "solidity"))]
#[cold]
#[inline(never)]
pub(crate) fn scan_hex_string_err<U, E, K, Tok, OutErr>(
  text: &U::Text,
  bytes: &[u8],
  start: usize,
  quote: u8,
  out: &mut Aside<Tok, OutErr>,
  wrap: fn(TokoraErrors<E>) -> OutErr,
) -> Scan<K>
where
  U: CharUnit,
  E: From<HexStringError<U>>,
{
  let (end, errors) = scan_hex_string_cold::<U, E>(text, bytes, start, quote);
  emit_scan_error(out, errors, wrap, start, end, end)
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[cold]
#[inline(never)]
fn scan_hex_string_cold<U, E>(
  text: &U::Text,
  bytes: &[u8],
  start: usize,
  quote: u8,
) -> (usize, TokoraErrors<E>)
where
  U: CharUnit,
  E: From<HexStringError<U>>,
{
  let mut errors = TokoraErrors::new();
  let mut i = start + 4;
  let mut had_content = false;
  let mut pending_trailing_underscore: Option<usize> = None;

  while i < bytes.len() {
    let b = bytes[i];
    if b == quote {
      if let Some(pos) = pending_trailing_underscore {
        errors.push(
          HexStringError::trailing_underscore(PositionedChar::with_position(
            U::from_ascii(b'_'),
            pos,
          ))
          .into(),
        );
      }
      return (i + 1, errors);
    }
    if b == b'\r' || b == b'\n' {
      pending_trailing_underscore = None;
      had_content = true;
      let (next, err) = line_terminator_error::<U>(bytes, i);
      errors.push(HexStringError::unexpected_line_terminator(err).into());
      i = next;
      continue;
    }
    if b == b'_' {
      let run_start = i;
      i += 1;
      while i < bytes.len() && bytes[i] == b'_' {
        i += 1;
      }
      let len = i - run_start;
      if !had_content {
        had_content = true;
        pending_trailing_underscore = None;
        if len == 1 {
          errors.push(
            HexStringError::leading_underscore(PositionedChar::with_position(
              U::from_ascii(b'_'),
              run_start,
            ))
            .into(),
          );
        } else {
          errors.push(HexStringError::leading_underscores(SimpleSpan::new(run_start, i)).into());
        }
      } else if len >= 2 {
        pending_trailing_underscore = None;
        if bytes.get(i) == Some(&quote) {
          errors.push(HexStringError::trailing_underscores(SimpleSpan::new(run_start, i)).into());
        } else {
          errors
            .push(HexStringError::consecutive_underscores(SimpleSpan::new(run_start, i)).into());
        }
      } else {
        pending_trailing_underscore = Some(run_start);
      }
      continue;
    }
    if is_hex_digit(b) {
      pending_trailing_underscore = None;
      had_content = true;
      if bytes.get(i + 1).copied().is_some_and(is_hex_digit) {
        i += 2;
      } else {
        errors.push(
          HexStringError::unpaired(PositionedChar::with_position(U::from_ascii(b), i)).into(),
        );
        i += 1;
      }
      continue;
    }

    pending_trailing_underscore = None;
    had_content = true;
    let run_start = i;
    let first = U::read_at(text, i);
    let mut count = 1usize;
    i += first.char_len();
    while i < bytes.len() {
      let nb = bytes[i];
      if nb == quote || nb == b'_' || nb == b'\r' || nb == b'\n' || is_hex_digit(nb) {
        break;
      }
      let ch = U::read_at(text, i);
      i += ch.char_len();
      count += 1;
    }
    if count == 1 {
      errors.push(
        HexStringError::unsupported_character(PositionedChar::with_position(first, run_start))
          .into(),
      );
    } else {
      errors.push(HexStringError::unsupported_characters(SimpleSpan::new(run_start, i)).into());
    }
  }

  errors.push(
    HexStringError::unclosed(SimpleSpan::new(start, bytes.len()), delimiter_of(quote)).into(),
  );
  (bytes.len(), errors)
}

// ── Numeric literal readers ──────────────────────────────────────────────────────────────────────

/// Outcome of scanning a Solidity numeric literal on the slow path.
#[cfg(feature = "solidity")]
enum NumberScan<E> {
  /// Valid decimal or hexadecimal literal ending at `end`, having probed up to `looked`.
  Valid {
    is_hex: bool,
    end: usize,
    looked: usize,
  },
  /// Refused numeric literal ending at `end`, having probed up to `looked`.
  Error {
    end: usize,
    looked: usize,
    errors: TokoraErrors<E>,
  },
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
fn ident_suffix_lexeme<U: CharUnit>(bytes: &[u8], start: usize) -> Option<(usize, Lexeme<U>)> {
  let mut end = start;
  while end < bytes.len() && is_ident_cont(bytes[end]) {
    end += 1;
  }
  match end - start {
    0 => None,
    1 => Some((
      end,
      Lexeme::Char(PositionedChar::with_position(
        U::from_ascii(bytes[start]),
        start,
      )),
    )),
    _ => Some((end, Lexeme::Range(SimpleSpan::new(start, end)))),
  }
}

#[cfg(any(feature = "yul", feature = "solidity"))]
#[inline(always)]
fn leading_zero_lexeme<U: CharUnit>(bytes: &[u8], start: usize) -> Lexeme<U> {
  let mut zeros = 0usize;
  while start + zeros < bytes.len() && bytes[start + zeros] == b'0' {
    zeros += 1;
  }
  if zeros <= 1 {
    Lexeme::Char(PositionedChar::with_position(U::from_ascii(b'0'), start))
  } else {
    Lexeme::Range(SimpleSpan::new(start, start + zeros))
  }
}

/// Fast path for a Yul numeric literal starting at `at` (`bytes[at]` is an ASCII digit).
/// Returns `Some((is_hex, end))` on valid decimal/hex literals, or `None` on error.
#[cfg(feature = "yul")]
#[inline(always)]
pub(crate) fn scan_yul_number_fast(bytes: &[u8], at: usize) -> Option<(bool, usize)> {
  let b0 = bytes[at];
  let len = bytes.len();
  if b0 != b'0' {
    let mut i = at + 1;
    while i < len && is_digit(bytes[i]) {
      i += 1;
    }
    if i == len || !is_ident_cont(bytes[i]) {
      return Some((false, i));
    }
    return None;
  }

  if at + 1 >= len {
    return Some((false, at + 1));
  }
  let b1 = bytes[at + 1];
  if b1 == b'x' {
    let mut i = at + 2;
    while i < len && is_hex_digit(bytes[i]) {
      i += 1;
    }
    if i > at + 2 && (i == len || !is_ident_cont(bytes[i])) {
      return Some((true, i));
    }
    return None;
  }
  if is_ident_cont(b1) {
    None
  } else {
    Some((false, at + 1))
  }
}

/// Cold error path for a malformed Yul numeric literal.
#[cfg(feature = "yul")]
#[cold]
#[inline(never)]
pub(crate) fn scan_yul_number_err<U, K, Tok, OutErr>(
  bytes: &[u8],
  at: usize,
  out: &mut Aside<Tok, OutErr>,
  wrap: fn(crate::error::yul::Errors<U>) -> OutErr,
) -> Scan<K>
where
  U: CharUnit,
{
  let (end, errors) = scan_yul_number_cold::<U>(bytes, at);
  emit_scan_error(out, errors, wrap, at, end, end)
}

#[cfg(feature = "yul")]
#[cold]
#[inline(never)]
fn scan_yul_number_cold<U: CharUnit>(
  bytes: &[u8],
  at: usize,
) -> (usize, crate::error::yul::Errors<U>) {
  use crate::error::yul::{DecimalError, Error, HexadecimalError};

  let mut errors = TokoraErrors::new();
  if bytes[at] == b'0' {
    match bytes.get(at + 1).copied() {
      Some(b'x') => {
        let mut i = at + 2;
        while i < bytes.len() && is_hex_digit(bytes[i]) {
          i += 1;
        }
        if i == at + 2 {
          // No hex digit right after `0x`.
          let mut end = at + 2;
          while end < bytes.len() && is_ident_cont(bytes[end]) {
            end += 1;
          }
          if end == at + 2 {
            errors.push(HexadecimalError::incomplete(SimpleSpan::new(at, end)).into());
          } else {
            errors.push(HexadecimalError::malformed(SimpleSpan::new(at, end)).into());
          }
          return (end, errors);
        }

        // Some hex digits followed by an ident-continue byte (`_` or non-hex letter/`$`).
        if bytes.get(i) == Some(&b'_') {
          let mut end = i;
          while end < bytes.len() && is_ident_cont(bytes[end]) {
            end += 1;
          }
          errors.push(HexadecimalError::malformed(SimpleSpan::new(at, end)).into());
          return (end, errors);
        }

        let (end, suffix) = ident_suffix_lexeme::<U>(bytes, i)
          .expect("cold path entered with ident-continue byte after hex digits");
        errors.push(HexadecimalError::unexpected_suffix(SimpleSpan::new(at, i), suffix).into());
        return (end, errors);
      }
      Some(b'X') => {
        let mut end = at + 2;
        while end < bytes.len() && is_ident_cont(bytes[end]) {
          end += 1;
        }
        if end > at + 2 {
          errors.push(HexadecimalError::malformed(SimpleSpan::new(at, end)).into());
        } else {
          let suffix = Lexeme::Char(PositionedChar::with_position(U::from_ascii(b'X'), at + 1));
          errors.push(DecimalError::unexpected_suffix(SimpleSpan::new(at, at + 1), suffix).into());
        }
        return (end, errors);
      }
      Some(b) if is_digit(b) => {
        let mut num_end = at + 1;
        while num_end < bytes.len() && is_digit(bytes[num_end]) {
          num_end += 1;
        }
        errors.push(Error::Decimal(DecimalError::LeadingZeros(
          leading_zero_lexeme::<U>(bytes, at),
        )));
        let end = if let Some((suffix_end, suffix)) = ident_suffix_lexeme::<U>(bytes, num_end) {
          errors.push(DecimalError::unexpected_suffix(SimpleSpan::new(at, num_end), suffix).into());
          suffix_end
        } else {
          num_end
        };
        return (end, errors);
      }
      _ => {
        let (end, suffix) = ident_suffix_lexeme::<U>(bytes, at + 1)
          .expect("cold path entered with ident-continue byte after 0");
        errors.push(DecimalError::unexpected_suffix(SimpleSpan::new(at, at + 1), suffix).into());
        return (end, errors);
      }
    }
  }

  // Non-zero digit followed by `_` or an identifier suffix.
  let mut digits_end = at + 1;
  while digits_end < bytes.len() && is_digit(bytes[digits_end]) {
    digits_end += 1;
  }
  if bytes.get(digits_end) == Some(&b'_') {
    let mut mal_end = digits_end;
    while mal_end < bytes.len() && (is_digit(bytes[mal_end]) || bytes[mal_end] == b'_') {
      mal_end += 1;
    }
    errors.push(DecimalError::malformed(SimpleSpan::new(at, mal_end)).into());
    let end = if let Some((suffix_end, suffix)) = ident_suffix_lexeme::<U>(bytes, mal_end) {
      errors.push(DecimalError::unexpected_suffix(SimpleSpan::new(at, mal_end), suffix).into());
      suffix_end
    } else {
      mal_end
    };
    return (end, errors);
  }

  let (end, suffix) = ident_suffix_lexeme::<U>(bytes, digits_end)
    .expect("cold path entered with ident-continue byte after digits");
  errors.push(DecimalError::unexpected_suffix(SimpleSpan::new(at, digits_end), suffix).into());
  (end, errors)
}

/// Scans a Solidity digit-with-underscores run (`[0-9_]+`) starting at an ASCII digit.
/// Returns `(end, well_formed)` where `well_formed` is `true` iff there are no consecutive
/// underscores and no trailing underscore.
#[cfg(feature = "solidity")]
#[inline]
fn scan_sol_digits(bytes: &[u8], start: usize) -> (usize, bool) {
  let mut i = start + 1;
  let mut prev_underscore = false;
  let mut valid = true;
  while i < bytes.len() {
    let b = bytes[i];
    if is_digit(b) {
      prev_underscore = false;
      i += 1;
    } else if b == b'_' {
      if prev_underscore {
        valid = false;
      }
      prev_underscore = true;
      i += 1;
    } else {
      break;
    }
  }
  if prev_underscore {
    valid = false;
  }
  (i, valid)
}

/// Scans a Solidity numeric literal starting at `at` (`bytes[at]` is an ASCII digit, or `b'.'`
/// immediately followed by an ASCII digit), returning a compact `Scan<K>` without placing
/// `TokoraErrors` on the hot stack frame.
#[cfg(feature = "solidity")]
#[inline(always)]
pub(crate) fn scan_sol_number_into<U, K, Tok, OutErr>(
  bytes: &[u8],
  at: usize,
  decimal_kind: K,
  hex_kind: K,
  out: &mut Aside<Tok, OutErr>,
  wrap: fn(crate::error::sol::Errors<U>) -> OutErr,
) -> Scan<K>
where
  U: CharUnit,
{
  let b0 = bytes[at];
  let len = bytes.len();

  // Fast path: plain non-zero decimal integer without underscores, fraction, exponent, or suffix.
  if b0 != b'0' && b0 != b'.' {
    let mut i = at + 1;
    while i < len && is_digit(bytes[i]) {
      i += 1;
    }
    if i == len || (bytes[i] != b'.' && !is_ident_cont(bytes[i])) {
      return Scan::Token {
        kind: decimal_kind,
        start: at,
        end: i,
      };
    }
    return scan_sol_number_slow(bytes, at, decimal_kind, hex_kind, out, wrap);
  }

  // Fast path for plain `0`.
  if b0 == b'0' && (at + 1 == len || (bytes[at + 1] != b'.' && !is_ident_cont(bytes[at + 1]))) {
    return Scan::Token {
      kind: decimal_kind,
      start: at,
      end: at + 1,
    };
  }

  scan_sol_number_slow(bytes, at, decimal_kind, hex_kind, out, wrap)
}

#[cfg(feature = "solidity")]
#[inline(never)]
fn scan_sol_number_slow<U, K, Tok, OutErr>(
  bytes: &[u8],
  at: usize,
  decimal_kind: K,
  hex_kind: K,
  out: &mut Aside<Tok, OutErr>,
  wrap: fn(crate::error::sol::Errors<U>) -> OutErr,
) -> Scan<K>
where
  U: CharUnit,
{
  match scan_sol_number_full::<U>(bytes, at) {
    NumberScan::Valid {
      is_hex,
      end,
      looked,
    } => {
      let scan = Scan::Token {
        kind: if is_hex { hex_kind } else { decimal_kind },
        start: at,
        end,
      };
      if looked > end {
        scan.looked(ReadFrontier::ReadTo(looked))
      } else {
        scan
      }
    }
    NumberScan::Error {
      end,
      looked,
      errors,
    } => emit_scan_error(out, errors, wrap, at, end, looked),
  }
}

#[cfg(feature = "solidity")]
#[inline(never)]
fn scan_sol_number_full<U: CharUnit>(
  bytes: &[u8],
  at: usize,
) -> NumberScan<crate::error::sol::Error<U>> {
  use crate::error::sol::{DecimalError, Error, HexadecimalError};

  let b0 = bytes[at];

  // Hexadecimal branch (`0x...` or `0X...`).
  if b0 == b'0' {
    if bytes.get(at + 1) == Some(&b'x') {
      return scan_sol_hex::<U>(bytes, at);
    }
    if bytes.get(at + 1) == Some(&b'X') {
      let mut end = at + 2;
      while end < bytes.len() && is_ident_cont(bytes[end]) {
        end += 1;
      }
      let mut errors = TokoraErrors::new();
      if end > at + 2 {
        errors.push(HexadecimalError::malformed(SimpleSpan::new(at, end)).into());
      } else {
        let suffix = Lexeme::Char(PositionedChar::with_position(U::from_ascii(b'X'), at + 1));
        errors.push(DecimalError::unexpected_suffix(SimpleSpan::new(at, at + 1), suffix).into());
      }
      return NumberScan::Error {
        end,
        looked: end,
        errors,
      };
    }
  }

  let mut i;
  let mut looked = at;
  let mut leading_zero = false;
  let mut malformed = false;

  if b0 == b'.' {
    // Leading-dot rational literal (`.5`, `.5e2`): caller verified `bytes[at + 1]` is a digit.
    let (frac_end, frac_ok) = scan_sol_digits(bytes, at + 1);
    i = frac_end;
    if !frac_ok {
      malformed = true;
    }
  } else {
    if b0 == b'0' && bytes.get(at + 1).copied().is_some_and(is_digit) {
      leading_zero = true;
    }
    let (int_end, int_ok) = scan_sol_digits(bytes, at);
    i = int_end;
    if !int_ok {
      malformed = true;
    }

    // Optional fractional part: `.` followed by an ASCII digit.
    if bytes.get(i) == Some(&b'.') {
      if bytes.get(i + 1).copied().is_some_and(is_digit) {
        let (frac_end, frac_ok) = scan_sol_digits(bytes, i + 1);
        i = frac_end;
        if !frac_ok {
          malformed = true;
        }
      } else {
        // Peeked past `.` to confirm no digit follows.
        looked = looked.max(i + 1);
      }
    }
  }

  // Optional exponent part: `[eE][+-]?[0-9](_?[0-9])*`.
  if matches!(bytes.get(i), Some(b'e' | b'E')) {
    let after_e = i + 1;
    let has_sign = matches!(bytes.get(after_e), Some(b'+' | b'-'));
    let dig_start = after_e + usize::from(has_sign);
    if bytes.get(dig_start).copied().is_some_and(is_digit) {
      let (exp_end, exp_ok) = scan_sol_digits(bytes, dig_start);
      i = exp_end;
      if !exp_ok {
        malformed = true;
      }
    } else {
      // Peeked to `dig_start` to confirm no exponent digit follows.
      looked = looked.max(dig_start);
    }
  }

  let num_end = i;
  let suffix = ident_suffix_lexeme::<U>(bytes, num_end);
  let end = suffix.as_ref().map_or(num_end, |(e, _)| *e);
  looked = looked.max(end);

  if !leading_zero && !malformed && suffix.is_none() {
    return NumberScan::Valid {
      is_hex: false,
      end,
      looked,
    };
  }

  let mut errors = TokoraErrors::new();
  if leading_zero {
    errors.push(Error::Decimal(DecimalError::LeadingZeros(
      leading_zero_lexeme::<U>(bytes, at),
    )));
  } else if malformed {
    errors.push(DecimalError::malformed(SimpleSpan::new(at, num_end)).into());
  }
  if let Some((_, suffix_lexeme)) = suffix {
    errors
      .push(DecimalError::unexpected_suffix(SimpleSpan::new(at, num_end), suffix_lexeme).into());
  }
  NumberScan::Error {
    end,
    looked,
    errors,
  }
}

#[cfg(feature = "solidity")]
#[inline]
fn scan_sol_hex<U: CharUnit>(bytes: &[u8], at: usize) -> NumberScan<crate::error::sol::Error<U>> {
  use crate::error::sol::HexadecimalError;

  let mut i = at + 2;
  if !bytes.get(i).copied().is_some_and(is_hex_digit) {
    let mut end = i;
    while end < bytes.len() && is_ident_cont(bytes[end]) {
      end += 1;
    }
    let mut errors = TokoraErrors::new();
    if end == at + 2 {
      errors.push(HexadecimalError::incomplete(SimpleSpan::new(at, end)).into());
    } else {
      errors.push(HexadecimalError::malformed(SimpleSpan::new(at, end)).into());
    }
    return NumberScan::Error {
      end,
      looked: end,
      errors,
    };
  }

  let mut prev_underscore = false;
  let mut malformed = false;
  i += 1;
  while i < bytes.len() {
    let b = bytes[i];
    if is_hex_digit(b) {
      prev_underscore = false;
      i += 1;
    } else if b == b'_' {
      if prev_underscore {
        malformed = true;
      }
      prev_underscore = true;
      i += 1;
    } else {
      break;
    }
  }
  if prev_underscore {
    malformed = true;
  }

  let hex_end = i;
  let suffix = ident_suffix_lexeme::<U>(bytes, hex_end);
  let end = suffix.as_ref().map_or(hex_end, |(e, _)| *e);

  if !malformed && suffix.is_none() {
    return NumberScan::Valid {
      is_hex: true,
      end,
      looked: end,
    };
  }

  let mut errors = TokoraErrors::new();
  if malformed {
    errors.push(HexadecimalError::malformed(SimpleSpan::new(at, end)).into());
  } else if let Some((_, suffix_lexeme)) = suffix {
    errors.push(
      HexadecimalError::unexpected_suffix(SimpleSpan::new(at, hex_end), suffix_lexeme).into(),
    );
  }
  NumberScan::Error {
    end,
    looked: end,
    errors,
  }
}
