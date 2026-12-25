//! Zero-allocation Solidity comment and NatSpec reachability over source spans.
//!
//! Syntactic parsing skips whitespace and comments so the hot path allocates nothing for
//! uncommented nodes. Every AST node records its exact [`SimpleSpan`] byte range into the source
//! `S`, so callers can inspect all comments or attached NatSpec doc comments in any gap between
//! AST spans via [`comments_in`] and [`leading_natspec`] — without heap allocation and across
//! every [`SourceText`] backing (`str`, `[u8]`, `bytes`, `hipstr`, `packvec`).

use derive_more::IsVariant;
use lexsol::SourceText;
use tokora::{SimpleSpan, span::AsSpan};

/// Classification of a Solidity comment token.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum CommentKind {
  /// Regular single-line comment (`// ...`, including `//// ...`).
  Line,
  /// Regular block comment (`/* ... */`, including `/**/` and `/*** ... */`).
  Block,
  /// Single-line NatSpec doc comment (`/// ...` where the fourth byte is not `/`).
  NatSpecLine,
  /// Block NatSpec doc comment (`/** ... */` where the fourth byte is not `*` and not empty `/**/`).
  NatSpecBlock,
}

impl CommentKind {
  /// Returns `true` if this comment is a NatSpec doc comment (`///` or `/**`).
  #[inline(always)]
  pub const fn is_natspec(self) -> bool {
    matches!(self, Self::NatSpecLine | Self::NatSpecBlock)
  }
}

/// A single comment or NatSpec doc comment sliced directly from the source text.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct Comment<S, Span = SimpleSpan> {
  span: Span,
  kind: CommentKind,
  raw: S,
}

impl<S, Span> AsSpan<Span> for Comment<S, Span> {
  #[inline(always)]
  fn as_span(&self) -> &Span {
    &self.span
  }
}

impl<S, Span> Comment<S, Span> {
  /// Creates a new comment leaf.
  #[inline(always)]
  pub const fn new(span: Span, kind: CommentKind, raw: S) -> Self {
    Self { span, kind, raw }
  }

  /// Returns a copy of the byte span.
  #[inline(always)]
  pub const fn span(&self) -> Span
  where
    Span: Copy,
  {
    self.span
  }

  /// Returns a reference to the byte span.
  #[inline(always)]
  pub const fn span_ref(&self) -> &Span {
    &self.span
  }

  /// Returns the comment classification.
  #[inline(always)]
  pub const fn kind(&self) -> CommentKind {
    self.kind
  }

  /// Returns `true` if this comment is a NatSpec doc comment.
  #[inline(always)]
  pub const fn is_natspec(&self) -> bool {
    self.kind.is_natspec()
  }

  /// Returns a reference to the raw source slice including delimiters (`//`, `///`, `/*`, `/**`).
  #[inline(always)]
  pub const fn raw_ref(&self) -> &S {
    &self.raw
  }

  /// Consumes the comment and returns its raw source slice.
  #[inline(always)]
  pub fn into_raw(self) -> S {
    self.raw
  }
}

/// Zero-allocation iterator yielding [`Comment`]s in a trivia byte range of `src`.
pub struct CommentIter<'inp, S: SourceText<'inp> + ?Sized> {
  src: &'inp S,
  pos: usize,
  end: usize,
  natspec_only: bool,
}

impl<'inp, S: SourceText<'inp> + ?Sized> CommentIter<'inp, S> {
  #[inline]
  fn new(src: &'inp S, start: usize, end: usize, natspec_only: bool) -> Self {
    let len = src.octets().len();
    let end = end.min(len);
    let pos = start.min(end);
    Self {
      src,
      pos,
      end,
      natspec_only,
    }
  }
}

#[inline]
const fn is_ws(b: u8) -> bool {
  matches!(b, b' ' | b'\t' | b'\r' | b'\n' | 0x0C)
}

#[inline]
fn scan_comment_at(bytes: &[u8], start: usize, limit: usize) -> Option<(usize, CommentKind)> {
  if start + 1 >= limit || bytes[start] != b'/' {
    return None;
  }
  match bytes[start + 1] {
    b'/' => {
      let mut i = start + 2;
      while i < limit && bytes[i] != b'\n' && bytes[i] != b'\r' {
        i += 1;
      }
      // `///` is NatSpec unless followed by another `/` (`////...`), staying within `i <= limit`.
      let is_natspec =
        start + 2 < i && bytes[start + 2] == b'/' && (start + 3 >= i || bytes[start + 3] != b'/');
      let kind = if is_natspec {
        CommentKind::NatSpecLine
      } else {
        CommentKind::Line
      };
      Some((i, kind))
    }
    b'*' => {
      let mut i = start + 2;
      while i + 1 < limit {
        if bytes[i] == b'*' && bytes[i + 1] == b'/' {
          let end = i + 2;
          // `/** ... */` is NatSpec when not empty (`/**/`) and not `/***...`.
          let is_natspec = end >= start + 5 && bytes[start + 2] == b'*' && bytes[start + 3] != b'*';
          let kind = if is_natspec {
            CommentKind::NatSpecBlock
          } else {
            CommentKind::Block
          };
          return Some((end, kind));
        }
        i += 1;
      }
      Some((limit, CommentKind::Block))
    }
    _ => None,
  }
}

impl<'inp, S: SourceText<'inp> + ?Sized> Iterator for CommentIter<'inp, S> {
  type Item = Comment<S::Piece, SimpleSpan>;

  fn next(&mut self) -> Option<Self::Item> {
    let bytes = self.src.octets();
    while self.pos < self.end {
      while self.pos < self.end && is_ws(bytes[self.pos]) {
        self.pos += 1;
      }
      if self.pos >= self.end {
        return None;
      }
      let start = self.pos;
      let Some((end, kind)) = scan_comment_at(bytes, start, self.end) else {
        // Non-trivia byte reached; stop scanning this trivia gap.
        self.pos = self.end;
        return None;
      };
      self.pos = end;
      if self.natspec_only && !kind.is_natspec() {
        continue;
      }
      let raw = self.src.slice(start..end)?;
      return Some(Comment::new(SimpleSpan::new(start, end), kind, raw));
    }
    None
  }
}

/// Returns an iterator over all comments (regular and NatSpec) inside the trivia range `range` of
/// `src` (for example, between the end of the previous AST node and the start of the next one).
#[inline]
pub fn comments_in<'inp, S: SourceText<'inp> + ?Sized>(
  src: &'inp S,
  range: SimpleSpan,
) -> CommentIter<'inp, S> {
  CommentIter::new(src, range.start(), range.end(), false)
}

/// Returns an iterator over the contiguous NatSpec doc comment group immediately preceding
/// `node_start` within `[search_start..node_start]` of `src`.
///
/// Matches Solidity's NatSpec attachment rules:
/// - a contiguous run of `///` lines (separated by single line breaks) immediately before the node,
///   or
/// - a single `/** ... */` block immediately before the node.
///
/// Regular comments (`//`, `/*`), blank lines between `///` runs, or non-trivia tokens reset the
/// attached group.
pub fn leading_natspec<'inp, S: SourceText<'inp> + ?Sized>(
  src: &'inp S,
  search_start: usize,
  node_start: usize,
) -> CommentIter<'inp, S> {
  let bytes = src.octets();
  let limit = node_start.min(bytes.len());
  let mut pos = search_start.min(limit);

  let mut group_start: Option<usize> = None;
  let mut in_line_run = false;

  while pos < limit {
    let mut newlines = 0usize;
    while pos < limit && is_ws(bytes[pos]) {
      if bytes[pos] == b'\n' {
        newlines += 1;
      } else if bytes[pos] == b'\r' && bytes.get(pos + 1) != Some(&b'\n') {
        newlines += 1;
      }
      pos += 1;
    }
    if pos >= limit {
      break;
    }
    if in_line_run && newlines > 1 {
      group_start = None;
      in_line_run = false;
    }
    let c_start = pos;
    let Some((c_end, kind)) = scan_comment_at(bytes, c_start, limit) else {
      group_start = None;
      in_line_run = false;
      pos += 1;
      continue;
    };
    pos = c_end;
    match kind {
      CommentKind::NatSpecLine => {
        if !in_line_run {
          group_start = Some(c_start);
          in_line_run = true;
        }
      }
      CommentKind::NatSpecBlock => {
        group_start = Some(c_start);
        in_line_run = false;
      }
      CommentKind::Line | CommentKind::Block => {
        group_start = None;
        in_line_run = false;
      }
    }
  }

  let start = group_start.unwrap_or(limit);
  CommentIter::new(src, start, limit, true)
}
