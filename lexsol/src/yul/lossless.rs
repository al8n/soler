use core::marker::PhantomData;

use derive_more::{Display, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  ScanLookahead, SimpleSpan, Slice,
  punct::{Arrow, CloseBrace, CloseParen, ColonEqual, Comma, Dot, OpenBrace, OpenParen},
  token::{IdentifierToken, KeywordToken, LitToken, PunctuatorToken},
  utils::CharLen,
};

#[cfg(feature = "evm")]
use super::EvmBuiltinFunction;
use super::{Lit, syntactic::TokenKind as SynKind};
use crate::{
  EvmVersion, State,
  error::yul as error,
  text::{
    SourceText, block_comment_end, emit_scan_error, ident_end, line_comment_end,
    scan_hex_string_err, scan_hex_string_fast, scan_regular_string_err, scan_regular_string_fast,
    scan_yul_number_err, scan_yul_number_fast,
  },
  tk::{self, Aside, Scan},
  types::{LitBool, LitNumber},
};

/// The lossless lexer for Yul.
pub struct Lexer<S: ?Sized = str>(PhantomData<fn(&S)>);

impl<S: ?Sized> Clone for Lexer<S> {
  #[inline(always)]
  fn clone(&self) -> Self {
    *self
  }
}

impl<S: ?Sized> Copy for Lexer<S> {}

impl<S: ?Sized> Default for Lexer<S> {
  #[inline(always)]
  fn default() -> Self {
    Self(PhantomData)
  }
}

impl<S: ?Sized> core::fmt::Debug for Lexer<S> {
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.write_str("yul::lossless::Lexer")
  }
}

/// The character unit of lossless Yul tokens for source `S`.
pub type Char<'a, S> = <S as SourceText<'a>>::Unit;
/// The error type for lossless Yul lexing over source `S`.
pub type Error<'a, S> = error::Error<Char<'a, S>>;
/// The error collection for lossless Yul lexing over source `S`.
pub type Errors<'a, S> = error::Errors<Char<'a, S>>;

/// A lossless token of Yul (includes whitespace and comments).
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant, TryUnwrap, Unwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Token<S> {
  /// `' '`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Space,
  /// `'\t'`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Tab,
  /// `'\n'`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  NewLine,
  /// `'\r'`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  CarriageReturn,
  /// `"\r\n"`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  CarriageReturnNewLine,
  /// `'\x0C'` (form feed)
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  FormFeed,

  /// `:=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  ColonAssign,
  /// `->`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  ThinArrow,
  /// `{`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LBrace,
  /// `}`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RBrace,
  /// `(`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LParen,
  /// `)`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RParen,
  /// `.`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Dot,
  /// `,`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Comma,
  /// `leave`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Leave,
  /// `continue`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Continue,
  /// `break`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Break,
  /// `switch`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Switch,
  /// `case`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Case,
  /// `default`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Default,
  /// `function`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Function,
  /// `let`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Let,
  /// `if`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  If,
  /// `for`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  For,

  /// Yul line comment (`//...`).
  LineComment(S),
  /// Yul multi-line comment (`/* ... */`).
  MultiLineComment(S),
  /// Yul identifier.
  Identifier(S),
  /// Yul literal.
  Lit(Lit<S>),
  /// Yul EVM built-in function.
  #[cfg(feature = "evm")]
  #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
  EvmBuiltin(EvmBuiltinFunction<S>),
}

/// The payload-free kind of a Yul lossless token.
#[derive(Debug, Display, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum TokenKind {
  /// `' '`
  #[display(" ")]
  Space,
  /// `'\t'`
  #[display("\\t")]
  Tab,
  /// `'\n'`
  #[display("\\n")]
  NewLine,
  /// `'\r'`
  #[display("\\r")]
  CarriageReturn,
  /// `"\r\n"`
  #[display("\\r\\n")]
  CarriageReturnNewLine,
  /// `'\x0C'`
  #[display("\\f")]
  FormFeed,

  /// `:=`
  #[display(":=")]
  ColonAssign,
  /// `->`
  #[display("->")]
  ThinArrow,
  /// `{`
  #[display("{{")]
  LBrace,
  /// `}`
  #[display("}}")]
  RBrace,
  /// `(`
  #[display("(")]
  LParen,
  /// `)`
  #[display(")")]
  RParen,
  /// `.`
  #[display(".")]
  Dot,
  /// `,`
  #[display(",")]
  Comma,
  /// `leave`
  #[display("leave")]
  Leave,
  /// `continue`
  #[display("continue")]
  Continue,
  /// `break`
  #[display("break")]
  Break,
  /// `switch`
  #[display("switch")]
  Switch,
  /// `case`
  #[display("case")]
  Case,
  /// `default`
  #[display("default")]
  Default,
  /// `function`
  #[display("function")]
  Function,
  /// `let`
  #[display("let")]
  Let,
  /// `if`
  #[display("if")]
  If,
  /// `for`
  #[display("for")]
  For,

  /// Yul line comment.
  #[display("line comment")]
  LineComment,
  /// Yul multi-line comment.
  #[display("multi-line comment")]
  MultiLineComment,
  /// Yul identifier.
  #[display("identifier")]
  Identifier,
  /// Yul literal.
  Lit(Lit),
  /// Yul EVM built-in function.
  #[cfg(feature = "evm")]
  #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
  EvmBuiltin(EvmBuiltinFunction),
}

impl From<SynKind> for TokenKind {
  #[inline(always)]
  fn from(kind: SynKind) -> Self {
    match kind {
      SynKind::ColonAssign => Self::ColonAssign,
      SynKind::ThinArrow => Self::ThinArrow,
      SynKind::LBrace => Self::LBrace,
      SynKind::RBrace => Self::RBrace,
      SynKind::LParen => Self::LParen,
      SynKind::RParen => Self::RParen,
      SynKind::Dot => Self::Dot,
      SynKind::Comma => Self::Comma,
      SynKind::Leave => Self::Leave,
      SynKind::Continue => Self::Continue,
      SynKind::Break => Self::Break,
      SynKind::Switch => Self::Switch,
      SynKind::Case => Self::Case,
      SynKind::Default => Self::Default,
      SynKind::Function => Self::Function,
      SynKind::Let => Self::Let,
      SynKind::If => Self::If,
      SynKind::For => Self::For,
      SynKind::Identifier => Self::Identifier,
      SynKind::Lit(lit) => Self::Lit(lit),
      #[cfg(feature = "evm")]
      SynKind::EvmBuiltin(b) => Self::EvmBuiltin(b),
    }
  }
}

impl From<OpenBrace> for TokenKind {
  #[inline(always)]
  fn from(_: OpenBrace) -> Self {
    Self::LBrace
  }
}

impl From<CloseBrace> for TokenKind {
  #[inline(always)]
  fn from(_: CloseBrace) -> Self {
    Self::RBrace
  }
}

impl From<OpenParen> for TokenKind {
  #[inline(always)]
  fn from(_: OpenParen) -> Self {
    Self::LParen
  }
}

impl From<CloseParen> for TokenKind {
  #[inline(always)]
  fn from(_: CloseParen) -> Self {
    Self::RParen
  }
}

impl From<Comma> for TokenKind {
  #[inline(always)]
  fn from(_: Comma) -> Self {
    Self::Comma
  }
}

impl From<Dot> for TokenKind {
  #[inline(always)]
  fn from(_: Dot) -> Self {
    Self::Dot
  }
}

impl From<ColonEqual> for TokenKind {
  #[inline(always)]
  fn from(_: ColonEqual) -> Self {
    Self::ColonAssign
  }
}

impl From<Arrow> for TokenKind {
  #[inline(always)]
  fn from(_: Arrow) -> Self {
    Self::ThinArrow
  }
}

impl<S> Token<S> {
  /// Returns the payload-free kind of this token.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn kind(&self) -> TokenKind {
    match self {
      Self::Space => TokenKind::Space,
      Self::Tab => TokenKind::Tab,
      Self::NewLine => TokenKind::NewLine,
      Self::CarriageReturn => TokenKind::CarriageReturn,
      Self::CarriageReturnNewLine => TokenKind::CarriageReturnNewLine,
      Self::FormFeed => TokenKind::FormFeed,
      Self::ColonAssign => TokenKind::ColonAssign,
      Self::ThinArrow => TokenKind::ThinArrow,
      Self::LBrace => TokenKind::LBrace,
      Self::RBrace => TokenKind::RBrace,
      Self::LParen => TokenKind::LParen,
      Self::RParen => TokenKind::RParen,
      Self::Dot => TokenKind::Dot,
      Self::Comma => TokenKind::Comma,
      Self::Leave => TokenKind::Leave,
      Self::Continue => TokenKind::Continue,
      Self::Break => TokenKind::Break,
      Self::Switch => TokenKind::Switch,
      Self::Case => TokenKind::Case,
      Self::Default => TokenKind::Default,
      Self::Function => TokenKind::Function,
      Self::Let => TokenKind::Let,
      Self::If => TokenKind::If,
      Self::For => TokenKind::For,
      Self::LineComment(_) => TokenKind::LineComment,
      Self::MultiLineComment(_) => TokenKind::MultiLineComment,
      Self::Identifier(_) => TokenKind::Identifier,
      Self::Lit(lit) => TokenKind::Lit(lit.unit()),
      #[cfg(feature = "evm")]
      Self::EvmBuiltin(f) => TokenKind::EvmBuiltin(f.unit()),
    }
  }

  /// Returns `true` if this token is whitespace or a comment.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn is_trivia(&self) -> bool {
    matches!(
      self,
      Self::Space
        | Self::Tab
        | Self::NewLine
        | Self::CarriageReturn
        | Self::CarriageReturnNewLine
        | Self::FormFeed
        | Self::LineComment(_)
        | Self::MultiLineComment(_)
    )
  }
}

impl<'inp, S> tokora::Token<'inp> for Token<S>
where
  S: Slice<'inp> + Clone + core::fmt::Debug + 'inp,
  S::Char: crate::text::CharUnit,
{
  type Kind = TokenKind;
  type Error = error::Errors<S::Char>;

  const SURFACES_TRIVIA: bool = true;
  const SCAN_LOOKAHEAD: ScanLookahead = ScanLookahead::Unbounded;

  #[inline(always)]
  fn kind(&self) -> Self::Kind {
    Token::kind(self)
  }

  #[inline(always)]
  fn is_trivia(&self) -> bool {
    Token::is_trivia(self)
  }
}

impl<'a, S: 'a> PunctuatorToken<'a> for Token<S>
where
  Token<S>: tokora::Token<'a, Kind = TokenKind>,
{
  #[inline(always)]
  fn open_brace() -> Option<Self::Kind> {
    Some(TokenKind::LBrace)
  }

  #[inline(always)]
  fn close_brace() -> Option<Self::Kind> {
    Some(TokenKind::RBrace)
  }

  #[inline(always)]
  fn open_paren() -> Option<Self::Kind> {
    Some(TokenKind::LParen)
  }

  #[inline(always)]
  fn close_paren() -> Option<Self::Kind> {
    Some(TokenKind::RParen)
  }

  #[inline(always)]
  fn dot() -> Option<Self::Kind> {
    Some(TokenKind::Dot)
  }

  #[inline(always)]
  fn comma() -> Option<Self::Kind> {
    Some(TokenKind::Comma)
  }

  #[inline(always)]
  fn colon_equal() -> Option<Self::Kind> {
    Some(TokenKind::ColonAssign)
  }

  #[inline(always)]
  fn arrow() -> Option<Self::Kind> {
    Some(TokenKind::ThinArrow)
  }
}

impl<'a, S: 'a> LitToken<'a> for Token<S>
where
  Token<S>: tokora::Token<'a>,
{
  #[inline(always)]
  fn is_literal(&self) -> bool {
    matches!(self, Self::Lit(_))
  }

  #[inline(always)]
  fn is_decimal_literal(&self) -> bool {
    matches!(self, Self::Lit(Lit::Number(LitNumber::Decimal(_))))
  }

  #[inline(always)]
  fn is_hexadecimal_literal(&self) -> bool {
    matches!(self, Self::Lit(Lit::Number(LitNumber::Hexadecimal(_))))
  }

  #[inline(always)]
  fn is_boolean_literal(&self) -> bool {
    matches!(self, Self::Lit(Lit::Boolean(_)))
  }

  #[inline(always)]
  fn is_true_literal(&self) -> bool {
    matches!(self, Self::Lit(Lit::Boolean(LitBool::True(_))))
  }

  #[inline(always)]
  fn is_false_literal(&self) -> bool {
    matches!(self, Self::Lit(Lit::Boolean(LitBool::False(_))))
  }

  #[inline(always)]
  fn is_string_literal(&self) -> bool {
    matches!(self, Self::Lit(Lit::String(_)))
  }

  #[inline(always)]
  fn is_inline_string_literal(&self) -> bool {
    matches!(self, Self::Lit(Lit::String(_)))
  }
}

impl<'a, S: 'a> IdentifierToken<'a> for Token<S>
where
  Token<S>: tokora::Token<'a>,
{
  #[inline(always)]
  fn is_identifier(&self) -> bool {
    matches!(self, Self::Identifier(_))
  }
}

impl<'a, S: 'a> KeywordToken<'a> for Token<S>
where
  Token<S>: tokora::Token<'a>,
{
  #[inline(always)]
  fn keyword(&self) -> Option<&'static str> {
    match self {
      Self::Leave => Some("leave"),
      Self::Continue => Some("continue"),
      Self::Break => Some("break"),
      Self::Switch => Some("switch"),
      Self::Case => Some("case"),
      Self::Default => Some("default"),
      Self::Function => Some("function"),
      Self::Let => Some("let"),
      Self::If => Some("if"),
      Self::For => Some("for"),
      #[cfg(feature = "evm")]
      Self::EvmBuiltin(f) => Some(f.as_str()),
      _ => None,
    }
  }
}

#[cfg(feature = "evm")]
#[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
impl<S> TryFrom<Token<S>> for EvmBuiltinFunction<S> {
  type Error = Token<S>;

  #[inline(always)]
  fn try_from(value: Token<S>) -> Result<Self, Self::Error> {
    value.try_unwrap_evm_builtin().map_err(|e| e.input)
  }
}

/// Core Yul lossless scanning function, reused by the combined mode-switching lexer.
#[inline(always)]
pub(crate) fn scan_yul_lossless<'inp, S, K, Tok, OutErr>(
  src: &'inp S,
  at: usize,
  evm_version: EvmVersion,
  out: &mut Aside<Tok, OutErr>,
  map_kind: fn(TokenKind) -> K,
  wrap_err: fn(error::Errors<S::Unit>) -> OutErr,
) -> Scan<K>
where
  S: SourceText<'inp> + ?Sized,
{
  let bytes = src.octets();
  let Some(&byte) = bytes.get(at) else {
    return Scan::End { at };
  };

  match byte {
    b'a'..=b'z' | b'A'..=b'Z' | b'_' | b'$' => {
      let end = ident_end(bytes, at);
      let word = &bytes[at..end];
      if word.len() == 3
        && word == b"hex"
        && let Some(&quote @ (b'"' | b'\'')) = bytes.get(end)
      {
        return match scan_hex_string_fast(bytes, at, quote) {
          Some(hex_end) => Scan::Token {
            kind: map_kind(if quote == b'"' {
              TokenKind::Lit(Lit::lit_double_quoted_hex_string(()))
            } else {
              TokenKind::Lit(Lit::lit_single_quoted_hex_string(()))
            }),
            start: at,
            end: hex_end,
          },
          None => scan_hex_string_err::<S::Unit, error::Error<S::Unit>, _, _, _>(
            src.text(),
            bytes,
            at,
            quote,
            out,
            wrap_err,
          ),
        };
      }
      return Scan::Token {
        kind: map_kind(super::syntactic::classify_yul_word(word, evm_version).into()),
        start: at,
        end,
      };
    }
    b' ' => {
      return Scan::Token {
        kind: map_kind(TokenKind::Space),
        start: at,
        end: at + 1,
      };
    }
    b'\t' => {
      return Scan::Token {
        kind: map_kind(TokenKind::Tab),
        start: at,
        end: at + 1,
      };
    }
    b'\n' => {
      return Scan::Token {
        kind: map_kind(TokenKind::NewLine),
        start: at,
        end: at + 1,
      };
    }
    b'\r' => {
      if bytes.get(at + 1) == Some(&b'\n') {
        return Scan::Token {
          kind: map_kind(TokenKind::CarriageReturnNewLine),
          start: at,
          end: at + 2,
        };
      }
      return Scan::Token {
        kind: map_kind(TokenKind::CarriageReturn),
        start: at,
        end: at + 1,
      };
    }
    0x0C => {
      return Scan::Token {
        kind: map_kind(TokenKind::FormFeed),
        start: at,
        end: at + 1,
      };
    }
    b'{' => {
      return Scan::Token {
        kind: map_kind(TokenKind::LBrace),
        start: at,
        end: at + 1,
      };
    }
    b'}' => {
      return Scan::Token {
        kind: map_kind(TokenKind::RBrace),
        start: at,
        end: at + 1,
      };
    }
    b'(' => {
      return Scan::Token {
        kind: map_kind(TokenKind::LParen),
        start: at,
        end: at + 1,
      };
    }
    b')' => {
      return Scan::Token {
        kind: map_kind(TokenKind::RParen),
        start: at,
        end: at + 1,
      };
    }
    b',' => {
      return Scan::Token {
        kind: map_kind(TokenKind::Comma),
        start: at,
        end: at + 1,
      };
    }
    b'.' => {
      return Scan::Token {
        kind: map_kind(TokenKind::Dot),
        start: at,
        end: at + 1,
      };
    }
    b'0'..=b'9' => {
      return match scan_yul_number_fast(bytes, at) {
        Some((is_hex, end)) => Scan::Token {
          kind: map_kind(if is_hex {
            TokenKind::Lit(Lit::lit_hexadecimal(()))
          } else {
            TokenKind::Lit(Lit::lit_decimal(()))
          }),
          start: at,
          end,
        },
        None => scan_yul_number_err::<S::Unit, _, _, _>(bytes, at, out, wrap_err),
      };
    }
    b':' if bytes.get(at + 1) == Some(&b'=') => {
      return Scan::Token {
        kind: map_kind(TokenKind::ColonAssign),
        start: at,
        end: at + 2,
      };
    }
    b'-' if bytes.get(at + 1) == Some(&b'>') => {
      return Scan::Token {
        kind: map_kind(TokenKind::ThinArrow),
        start: at,
        end: at + 2,
      };
    }
    b'"' | b'\'' => {
      return match scan_regular_string_fast(bytes, at, byte) {
        Some((end, false)) => Scan::Token {
          kind: map_kind(if byte == b'"' {
            TokenKind::Lit(Lit::lit_double_quoted_regular_string(()))
          } else {
            TokenKind::Lit(Lit::lit_single_quoted_regular_string(()))
          }),
          start: at,
          end,
        },
        Some((end, true)) => {
          let span = SimpleSpan::new(at, end);
          let err = if byte == b'"' {
            error::Error::empty_double_quote(span)
          } else {
            error::Error::empty_single_quote(span)
          };
          emit_scan_error(out, err.into(), wrap_err, at, end, end)
        }
        None => scan_regular_string_err::<S::Unit, error::Error<S::Unit>, _, _, _>(
          src.text(),
          bytes,
          at,
          byte,
          out,
          wrap_err,
        ),
      };
    }
    b'/' => match bytes.get(at + 1) {
      Some(&b'/') => {
        return Scan::Token {
          kind: map_kind(TokenKind::LineComment),
          start: at,
          end: line_comment_end(bytes, at),
        };
      }
      Some(&b'*') => {
        return match block_comment_end(bytes, at) {
          Ok(end) => Scan::Token {
            kind: map_kind(TokenKind::MultiLineComment),
            start: at,
            end,
          },
          Err(end) => {
            let err = error::Error::unclosed_block_comment(SimpleSpan::new(at, end));
            emit_scan_error(out, err.into(), wrap_err, at, end, end)
          }
        };
      }
      _ => {}
    },
    _ => {}
  }

  let ch = src.unit_at(at);
  let end = at + ch.char_len();
  let looked = if matches!(byte, b':' | b'-' | b'/') {
    end.max(at + 1)
  } else {
    end
  };
  emit_scan_error(
    out,
    error::Error::unknown_char(ch, at).into(),
    wrap_err,
    at,
    end,
    looked,
  )
}

/// Builds a Yul lossless [`Token`] from its kind and source slice.
#[inline(always)]
pub(crate) fn make_yul_lossless_token<S>(kind: TokenKind, text: S) -> Token<S> {
  match kind {
    TokenKind::Space => Token::Space,
    TokenKind::Tab => Token::Tab,
    TokenKind::NewLine => Token::NewLine,
    TokenKind::CarriageReturn => Token::CarriageReturn,
    TokenKind::CarriageReturnNewLine => Token::CarriageReturnNewLine,
    TokenKind::FormFeed => Token::FormFeed,
    TokenKind::ColonAssign => Token::ColonAssign,
    TokenKind::ThinArrow => Token::ThinArrow,
    TokenKind::LBrace => Token::LBrace,
    TokenKind::RBrace => Token::RBrace,
    TokenKind::LParen => Token::LParen,
    TokenKind::RParen => Token::RParen,
    TokenKind::Dot => Token::Dot,
    TokenKind::Comma => Token::Comma,
    TokenKind::Leave => Token::Leave,
    TokenKind::Continue => Token::Continue,
    TokenKind::Break => Token::Break,
    TokenKind::Switch => Token::Switch,
    TokenKind::Case => Token::Case,
    TokenKind::Default => Token::Default,
    TokenKind::Function => Token::Function,
    TokenKind::Let => Token::Let,
    TokenKind::If => Token::If,
    TokenKind::For => Token::For,
    TokenKind::LineComment => Token::LineComment(text),
    TokenKind::MultiLineComment => Token::MultiLineComment(text),
    TokenKind::Identifier => Token::Identifier(text),
    TokenKind::Lit(lit) => Token::Lit(lit.map(|()| text)),
    #[cfg(feature = "evm")]
    TokenKind::EvmBuiltin(builtin) => Token::EvmBuiltin(builtin.map(|()| text)),
  }
}

impl<'inp, S> tk::Lexer<'inp> for Lexer<S>
where
  S: SourceText<'inp> + ?Sized,
{
  type Offset = usize;
  type Source = S;
  type Token = Token<S::Piece>;
  type State = State;
  type Scratch = ();
  type Span = SimpleSpan;

  #[inline(always)]
  fn scan(
    src: &'inp Self::Source,
    at: Self::Offset,
    state: &mut Self::State,
    out: &mut Aside<Self::Token, tk::LexErrorOf<'inp, Self>>,
    (): &mut Self::Scratch,
  ) -> Scan<TokenKind> {
    scan_yul_lossless(
      src,
      at,
      state.evm_version(),
      out,
      core::convert::identity,
      core::convert::identity,
    )
  }

  #[inline(always)]
  fn token(kind: TokenKind, text: S::Piece) -> Self::Token {
    make_yul_lossless_token(kind, text)
  }
}

super::syntax_kind!(
  /// Syntax kinds for lossless Yul trees.
  enum SyntaxKind {
    @evm: [
      "stop",
      "add",
      "sub",
      "mul",
      "div",
      "sdiv",
      "mod",
      "smod",
      "exp",
      "not",
      "lt",
      "gt",
      "slt",
      "sgt",
      "eq",
      "iszero",
      "and",
      "or",
      "xor",
      "byte",
      "shl",
      "shr",
      "sar",
      "clz",
      "addmod",
      "mulmod",
      "signextend",
      "keccak256",
      "pop",
      "mload",
      "mstore",
      "mstore8",
      "sload",
      "sstore",
      "tload",
      "tstore",
      "msize",
      "gas",
      "address",
      "balance",
      "selfbalance",
      "caller",
      "callvalue",
      "calldataload",
      "calldatasize",
      "calldatacopy",
      "extcodesize",
      "extcodecopy",
      "returndatasize",
      "returndatacopy",
      "mcopy",
      "extcodehash",
      "create",
      "create2",
      "call",
      "callcode",
      "delegatecall",
      "staticcall",
      "return",
      "revert",
      "selfdestruct",
      "invalid",
      "log0",
      "log1",
      "log2",
      "log3",
      "log4",
      "chainid",
      "origin",
      "gasprice",
      "blockhash",
      "blobhash",
      "coinbase",
      "timestamp",
      "number",
      "difficulty",
      "prevrandao",
      "gaslimit",
      "basefee",
      "blobbasefee",
      "slotnum",
    ]
    /// Line comment syntax kind.
    LineComment,
    /// Multi-line comment syntax kind.
    MultiLineComment,
  }
);

#[cfg(not(feature = "rowan_0_17"))]
impl tokora::syntax::Language for super::Yul<SyntaxKind> {
  type SyntaxKind = SyntaxKind;
}

#[cfg(feature = "rowan_0_17")]
#[cfg_attr(docsrs, doc(cfg(feature = "rowan")))]
const _: () = {
  use rowan_0_17::{Language, SyntaxKind as RowanSyntaxKind};

  impl Language for super::Yul<SyntaxKind> {
    type Kind = SyntaxKind;

    #[cfg_attr(not(tarpaulin), inline(always))]
    fn kind_from_raw(raw: RowanSyntaxKind) -> Self::Kind {
      SyntaxKind::from_raw(raw.0).expect("valid Yul lossless syntax kind")
    }

    #[cfg_attr(not(tarpaulin), inline(always))]
    fn kind_to_raw(kind: Self::Kind) -> RowanSyntaxKind {
      RowanSyntaxKind(kind as u16)
    }
  }
};
