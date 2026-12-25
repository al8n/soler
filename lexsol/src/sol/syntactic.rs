use core::marker::PhantomData;

use derive_more::{Display, IsVariant, TryUnwrap, Unwrap};
use tokora::{
  ScanLookahead, SimpleSpan, Slice,
  punct::{
    Ampersand, AmpersandEqual, Arrow, Asterisk, AsteriskEqual, Caret, CaretEqual, CloseAngle,
    CloseBrace, CloseBracket, CloseParen, Colon, Comma, Decrement, Dot, Equal, Exclamation,
    Exponentiation, FatArrow, GreaterThanOrEqual, Hyphen, HyphenEqual, Increment, LessThanOrEqual,
    LogicalAnd, LogicalEqual, LogicalNotEqual, LogicalOr, OpenAngle, OpenBrace, OpenBracket,
    OpenParen, Percent, PercentEqual, Pipe, PipeEqual, Plus, PlusEqual, Question, SarEqual,
    Semicolon, ShiftArithmeticRight, ShiftLeft, ShiftRight, ShlEqual, ShrEqual, Slash, SlashEqual,
    Tilde,
  },
  token::{IdentifierToken, KeywordToken, LitToken, PunctuatorToken},
  utils::CharLen,
};

use super::{Denomination, FixedBytes, Int, Lit, Uint};
use crate::{
  error::sol as error,
  text::{
    CLASSES, SourceText, WHITESPACE, block_comment_end, emit_scan_error, ident_end, is_digit,
    line_comment_end, scan_hex_string_err, scan_hex_string_fast, scan_regular_string_err,
    scan_regular_string_fast, scan_sol_number_into, scan_unicode_string_err,
    scan_unicode_string_fast,
  },
  tk::{self, Aside, Scan},
  types::{LitBool, LitNumber},
};

/// The syntactic lexer for Solidity.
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
    f.write_str("sol::syntactic::Lexer")
  }
}

/// The character unit of syntactic Solidity tokens for source `S`.
pub type Char<'a, S> = <S as SourceText<'a>>::Unit;
/// The error type for syntactic Solidity lexing over source `S`.
pub type Error<'a, S> = error::Error<Char<'a, S>>;
/// The error collection for syntactic Solidity lexing over source `S`.
pub type Errors<'a, S> = error::Errors<Char<'a, S>>;

/// A syntactic token for Solidity.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant, TryUnwrap, Unwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Token<S> {
  // ----- Keywords -----
  /// `abstract`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Abstract,
  /// `address`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Address,
  /// `anonymous`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Anonymous,
  /// `as`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  As,
  /// `assembly`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Assembly,
  /// `bool`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Bool,
  /// `break`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Break,
  /// `bytes`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Bytes,
  /// `calldata`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Calldata,
  /// `catch`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Catch,
  /// `constant`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Constant,
  /// `constructor`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Constructor,
  /// `continue`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Continue,
  /// `contract`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Contract,
  /// `delete`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Delete,
  /// `do`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Do,
  /// `else`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Else,
  /// `emit`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Emit,
  /// `enum`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Enum,
  /// `event`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Event,
  /// `external`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  External,
  /// `fallback`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Fallback,
  /// `for`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  For,
  /// `function`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Function,
  /// `if`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  If,
  /// `immutable`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Immutable,
  /// `import`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Import,
  /// `indexed`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Indexed,
  /// `interface`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Interface,
  /// `internal`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Internal,
  /// `is`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Is,
  /// `library`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Library,
  /// `mapping`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Mapping,
  /// `memory`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Memory,
  /// `modifier`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Modifier,
  /// `new`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  New,
  /// `override`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Override,
  /// `payable`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Payable,
  /// `private`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Private,
  /// `public`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Public,
  /// `pure`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Pure,
  /// `pragma`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Pragma,
  /// `receive`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Receive,
  /// `return`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Return,
  /// `returns`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Returns,
  /// `storage`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Storage,
  /// `string`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  String,
  /// `struct`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Struct,
  /// `try`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Try,
  /// `type`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Type,
  /// `unchecked`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Unchecked,
  /// `using`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Using,
  /// `view`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  View,
  /// `virtual`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Virtual,
  /// `while`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  While,

  // ----- Delimiters & punctuation -----
  /// `(`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LParen,
  /// `)`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RParen,
  /// `[`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LBracket,
  /// `]`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RBracket,
  /// `{`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  LBrace,
  /// `}`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  RBrace,
  /// `:`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Colon,
  /// `;`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Semicolon,
  /// `.`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Dot,
  /// `?`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Question,
  /// `=>`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  FatArrow,
  /// `->`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  ThinArrow,
  /// `=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Assign,

  // ----- Compound assignment operators -----
  /// `|=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  BitOrAssign,
  /// `&=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  BitAndAssign,
  /// `^=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  BitXorAssign,
  /// `<<=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  ShlAssign,
  /// `>>=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  SarAssign,
  /// `>>>=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  ShrAssign,
  /// `+=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  AddAssign,
  /// `-=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  SubAssign,
  /// `*=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  MulAssign,
  /// `/=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  DivAssign,
  /// `%=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  ModAssign,
  /// `,`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Comma,

  // ----- Logical & bitwise operators -----
  /// `||`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Or,
  /// `&&`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  And,
  /// `|`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  BitOr,
  /// `&`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  BitAnd,
  /// `^`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  BitXor,
  /// `<<`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Shl,
  /// `>>`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Sar,
  /// `>>>`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Shr,

  // ----- Arithmetic operators -----
  /// `+`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Add,
  /// `-`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Sub,
  /// `*`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Mul,
  /// `/`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Div,
  /// `%`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Mod,
  /// `**`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Exp,

  // ----- Comparison operators -----
  /// `==`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Eq,
  /// `!=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Ne,
  /// `<`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Lt,
  /// `<=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Le,
  /// `>`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Gt,
  /// `>=`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Ge,

  // ----- Unary operators -----
  /// `!`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Not,
  /// `~`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  BitNot,
  /// `++`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Inc,
  /// `--`
  #[unwrap(ignore)]
  #[try_unwrap(ignore)]
  Dec,

  // ----- Type-like tokens with payloads -----
  /// Fixed-size `bytes1`..`bytes32` type keyword.
  FixedBytes(FixedBytes),
  /// Number unit denomination (`wei`, `gwei`, `ether`, time units).
  Denomination(Denomination),
  /// Signed integer type keyword (`int`, `int8`..`int256`).
  Int(Int),
  /// Unsigned integer type keyword (`uint`, `uint8`..`uint256`).
  Uint(Uint),
  /// Signed fixed-point type keyword (`fixed`, `fixedMxN`).
  Fixed(S),
  /// Unsigned fixed-point type keyword (`ufixed`, `ufixedMxN`).
  UFixed(S),

  // ----- Literals & identifiers -----
  /// Solidity literal.
  Lit(Lit<S>),
  /// Identifier.
  Identifier(S),
}

/// The payload-free kind of a Solidity syntactic token.
#[derive(Debug, Display, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
#[non_exhaustive]
pub enum TokenKind {
  /// `abstract`
  #[display("abstract")]
  Abstract,
  /// `address`
  #[display("address")]
  Address,
  /// `anonymous`
  #[display("anonymous")]
  Anonymous,
  /// `as`
  #[display("as")]
  As,
  /// `assembly`
  #[display("assembly")]
  Assembly,
  /// `bool`
  #[display("bool")]
  Bool,
  /// `break`
  #[display("break")]
  Break,
  /// `bytes`
  #[display("bytes")]
  Bytes,
  /// `calldata`
  #[display("calldata")]
  Calldata,
  /// `catch`
  #[display("catch")]
  Catch,
  /// `constant`
  #[display("constant")]
  Constant,
  /// `constructor`
  #[display("constructor")]
  Constructor,
  /// `continue`
  #[display("continue")]
  Continue,
  /// `contract`
  #[display("contract")]
  Contract,
  /// `delete`
  #[display("delete")]
  Delete,
  /// `do`
  #[display("do")]
  Do,
  /// `else`
  #[display("else")]
  Else,
  /// `emit`
  #[display("emit")]
  Emit,
  /// `enum`
  #[display("enum")]
  Enum,
  /// `event`
  #[display("event")]
  Event,
  /// `external`
  #[display("external")]
  External,
  /// `fallback`
  #[display("fallback")]
  Fallback,
  /// `for`
  #[display("for")]
  For,
  /// `function`
  #[display("function")]
  Function,
  /// `if`
  #[display("if")]
  If,
  /// `immutable`
  #[display("immutable")]
  Immutable,
  /// `import`
  #[display("import")]
  Import,
  /// `indexed`
  #[display("indexed")]
  Indexed,
  /// `interface`
  #[display("interface")]
  Interface,
  /// `internal`
  #[display("internal")]
  Internal,
  /// `is`
  #[display("is")]
  Is,
  /// `library`
  #[display("library")]
  Library,
  /// `mapping`
  #[display("mapping")]
  Mapping,
  /// `memory`
  #[display("memory")]
  Memory,
  /// `modifier`
  #[display("modifier")]
  Modifier,
  /// `new`
  #[display("new")]
  New,
  /// `override`
  #[display("override")]
  Override,
  /// `payable`
  #[display("payable")]
  Payable,
  /// `private`
  #[display("private")]
  Private,
  /// `public`
  #[display("public")]
  Public,
  /// `pure`
  #[display("pure")]
  Pure,
  /// `pragma`
  #[display("pragma")]
  Pragma,
  /// `receive`
  #[display("receive")]
  Receive,
  /// `return`
  #[display("return")]
  Return,
  /// `returns`
  #[display("returns")]
  Returns,
  /// `storage`
  #[display("storage")]
  Storage,
  /// `string`
  #[display("string")]
  String,
  /// `struct`
  #[display("struct")]
  Struct,
  /// `try`
  #[display("try")]
  Try,
  /// `type`
  #[display("type")]
  Type,
  /// `unchecked`
  #[display("unchecked")]
  Unchecked,
  /// `using`
  #[display("using")]
  Using,
  /// `view`
  #[display("view")]
  View,
  /// `virtual`
  #[display("virtual")]
  Virtual,
  /// `while`
  #[display("while")]
  While,

  /// `(`
  #[display("(")]
  LParen,
  /// `)`
  #[display(")")]
  RParen,
  /// `[`
  #[display("[")]
  LBracket,
  /// `]`
  #[display("]")]
  RBracket,
  /// `{`
  #[display("{{")]
  LBrace,
  /// `}`
  #[display("}}")]
  RBrace,
  /// `:`
  #[display(":")]
  Colon,
  /// `;`
  #[display(";")]
  Semicolon,
  /// `.`
  #[display(".")]
  Dot,
  /// `?`
  #[display("?")]
  Question,
  /// `=>`
  #[display("=>")]
  FatArrow,
  /// `->`
  #[display("->")]
  ThinArrow,
  /// `=`
  #[display("=")]
  Assign,
  /// `|=`
  #[display("|=")]
  BitOrAssign,
  /// `&=`
  #[display("&=")]
  BitAndAssign,
  /// `^=`
  #[display("^=")]
  BitXorAssign,
  /// `<<=`
  #[display("<<=")]
  ShlAssign,
  /// `>>=`
  #[display(">>=")]
  SarAssign,
  /// `>>>=`
  #[display(">>>=")]
  ShrAssign,
  /// `+=`
  #[display("+=")]
  AddAssign,
  /// `-=`
  #[display("-=")]
  SubAssign,
  /// `*=`
  #[display("*=")]
  MulAssign,
  /// `/=`
  #[display("/=")]
  DivAssign,
  /// `%=`
  #[display("%=")]
  ModAssign,
  /// `,`
  #[display(",")]
  Comma,
  /// `||`
  #[display("||")]
  Or,
  /// `&&`
  #[display("&&")]
  And,
  /// `|`
  #[display("|")]
  BitOr,
  /// `&`
  #[display("&")]
  BitAnd,
  /// `^`
  #[display("^")]
  BitXor,
  /// `<<`
  #[display("<<")]
  Shl,
  /// `>>`
  #[display(">>")]
  Sar,
  /// `>>>`
  #[display(">>>")]
  Shr,
  /// `+`
  #[display("+")]
  Add,
  /// `-`
  #[display("-")]
  Sub,
  /// `*`
  #[display("*")]
  Mul,
  /// `/`
  #[display("/")]
  Div,
  /// `%`
  #[display("%")]
  Mod,
  /// `**`
  #[display("**")]
  Exp,
  /// `==`
  #[display("==")]
  Eq,
  /// `!=`
  #[display("!=")]
  Ne,
  /// `<`
  #[display("<")]
  Lt,
  /// `<=`
  #[display("<=")]
  Le,
  /// `>`
  #[display(">")]
  Gt,
  /// `>=`
  #[display(">=")]
  Ge,
  /// `!`
  #[display("!")]
  Not,
  /// `~`
  #[display("~")]
  BitNot,
  /// `++`
  #[display("++")]
  Inc,
  /// `--`
  #[display("--")]
  Dec,

  /// `bytesN`
  FixedBytes(FixedBytes),
  /// Denomination
  Denomination(Denomination),
  /// `intN`
  Int(Int),
  /// `uintN`
  Uint(Uint),
  /// `fixed` / `fixedMxN`
  #[display("fixed")]
  Fixed,
  /// `ufixed` / `ufixedMxN`
  #[display("ufixed")]
  UFixed,
  /// Literal
  Lit(Lit),
  /// Identifier
  #[display("identifier")]
  Identifier,
}

macro_rules! impl_punct_from {
  ($($punct:ty => $variant:ident),+ $(,)?) => {
    $(
      impl From<$punct> for TokenKind {
        #[inline(always)]
        fn from(_: $punct) -> Self {
          Self::$variant
        }
      }
    )+
  };
}

impl_punct_from! {
  OpenParen => LParen,
  CloseParen => RParen,
  OpenBracket => LBracket,
  CloseBracket => RBracket,
  OpenBrace => LBrace,
  CloseBrace => RBrace,
  Colon => Colon,
  Semicolon => Semicolon,
  Dot => Dot,
  Question => Question,
  FatArrow => FatArrow,
  Arrow => ThinArrow,
  Equal => Assign,
  PipeEqual => BitOrAssign,
  AmpersandEqual => BitAndAssign,
  CaretEqual => BitXorAssign,
  ShlEqual => ShlAssign,
  ShrEqual => SarAssign,
  SarEqual => ShrAssign,
  PlusEqual => AddAssign,
  HyphenEqual => SubAssign,
  AsteriskEqual => MulAssign,
  SlashEqual => DivAssign,
  PercentEqual => ModAssign,
  Comma => Comma,
  LogicalOr => Or,
  LogicalAnd => And,
  Pipe => BitOr,
  Ampersand => BitAnd,
  Caret => BitXor,
  ShiftLeft => Shl,
  ShiftRight => Sar,
  ShiftArithmeticRight => Shr,
  Plus => Add,
  Hyphen => Sub,
  Asterisk => Mul,
  Slash => Div,
  Percent => Mod,
  Exponentiation => Exp,
  LogicalEqual => Eq,
  LogicalNotEqual => Ne,
  OpenAngle => Lt,
  LessThanOrEqual => Le,
  CloseAngle => Gt,
  GreaterThanOrEqual => Ge,
  Exclamation => Not,
  Tilde => BitNot,
  Increment => Inc,
  Decrement => Dec,
}

impl<S> From<&Token<S>> for TokenKind {
  #[inline]
  fn from(token: &Token<S>) -> Self {
    token.kind()
  }
}

impl<S> From<Token<S>> for TokenKind {
  #[inline]
  fn from(token: Token<S>) -> Self {
    token.kind()
  }
}

impl<S> Token<S> {
  /// Returns the payload-free kind of this token.
  #[inline]
  pub const fn kind(&self) -> TokenKind {
    match self {
      Self::Abstract => TokenKind::Abstract,
      Self::Address => TokenKind::Address,
      Self::Anonymous => TokenKind::Anonymous,
      Self::As => TokenKind::As,
      Self::Assembly => TokenKind::Assembly,
      Self::Bool => TokenKind::Bool,
      Self::Break => TokenKind::Break,
      Self::Bytes => TokenKind::Bytes,
      Self::Calldata => TokenKind::Calldata,
      Self::Catch => TokenKind::Catch,
      Self::Constant => TokenKind::Constant,
      Self::Constructor => TokenKind::Constructor,
      Self::Continue => TokenKind::Continue,
      Self::Contract => TokenKind::Contract,
      Self::Delete => TokenKind::Delete,
      Self::Do => TokenKind::Do,
      Self::Else => TokenKind::Else,
      Self::Emit => TokenKind::Emit,
      Self::Enum => TokenKind::Enum,
      Self::Event => TokenKind::Event,
      Self::External => TokenKind::External,
      Self::Fallback => TokenKind::Fallback,
      Self::For => TokenKind::For,
      Self::Function => TokenKind::Function,
      Self::If => TokenKind::If,
      Self::Immutable => TokenKind::Immutable,
      Self::Import => TokenKind::Import,
      Self::Indexed => TokenKind::Indexed,
      Self::Interface => TokenKind::Interface,
      Self::Internal => TokenKind::Internal,
      Self::Is => TokenKind::Is,
      Self::Library => TokenKind::Library,
      Self::Mapping => TokenKind::Mapping,
      Self::Memory => TokenKind::Memory,
      Self::Modifier => TokenKind::Modifier,
      Self::New => TokenKind::New,
      Self::Override => TokenKind::Override,
      Self::Payable => TokenKind::Payable,
      Self::Private => TokenKind::Private,
      Self::Public => TokenKind::Public,
      Self::Pure => TokenKind::Pure,
      Self::Pragma => TokenKind::Pragma,
      Self::Receive => TokenKind::Receive,
      Self::Return => TokenKind::Return,
      Self::Returns => TokenKind::Returns,
      Self::Storage => TokenKind::Storage,
      Self::String => TokenKind::String,
      Self::Struct => TokenKind::Struct,
      Self::Try => TokenKind::Try,
      Self::Type => TokenKind::Type,
      Self::Unchecked => TokenKind::Unchecked,
      Self::Using => TokenKind::Using,
      Self::View => TokenKind::View,
      Self::Virtual => TokenKind::Virtual,
      Self::While => TokenKind::While,
      Self::LParen => TokenKind::LParen,
      Self::RParen => TokenKind::RParen,
      Self::LBracket => TokenKind::LBracket,
      Self::RBracket => TokenKind::RBracket,
      Self::LBrace => TokenKind::LBrace,
      Self::RBrace => TokenKind::RBrace,
      Self::Colon => TokenKind::Colon,
      Self::Semicolon => TokenKind::Semicolon,
      Self::Dot => TokenKind::Dot,
      Self::Question => TokenKind::Question,
      Self::FatArrow => TokenKind::FatArrow,
      Self::ThinArrow => TokenKind::ThinArrow,
      Self::Assign => TokenKind::Assign,
      Self::BitOrAssign => TokenKind::BitOrAssign,
      Self::BitAndAssign => TokenKind::BitAndAssign,
      Self::BitXorAssign => TokenKind::BitXorAssign,
      Self::ShlAssign => TokenKind::ShlAssign,
      Self::SarAssign => TokenKind::SarAssign,
      Self::ShrAssign => TokenKind::ShrAssign,
      Self::AddAssign => TokenKind::AddAssign,
      Self::SubAssign => TokenKind::SubAssign,
      Self::MulAssign => TokenKind::MulAssign,
      Self::DivAssign => TokenKind::DivAssign,
      Self::ModAssign => TokenKind::ModAssign,
      Self::Comma => TokenKind::Comma,
      Self::Or => TokenKind::Or,
      Self::And => TokenKind::And,
      Self::BitOr => TokenKind::BitOr,
      Self::BitAnd => TokenKind::BitAnd,
      Self::BitXor => TokenKind::BitXor,
      Self::Shl => TokenKind::Shl,
      Self::Sar => TokenKind::Sar,
      Self::Shr => TokenKind::Shr,
      Self::Add => TokenKind::Add,
      Self::Sub => TokenKind::Sub,
      Self::Mul => TokenKind::Mul,
      Self::Div => TokenKind::Div,
      Self::Mod => TokenKind::Mod,
      Self::Exp => TokenKind::Exp,
      Self::Eq => TokenKind::Eq,
      Self::Ne => TokenKind::Ne,
      Self::Lt => TokenKind::Lt,
      Self::Le => TokenKind::Le,
      Self::Gt => TokenKind::Gt,
      Self::Ge => TokenKind::Ge,
      Self::Not => TokenKind::Not,
      Self::BitNot => TokenKind::BitNot,
      Self::Inc => TokenKind::Inc,
      Self::Dec => TokenKind::Dec,
      Self::FixedBytes(v) => TokenKind::FixedBytes(*v),
      Self::Denomination(v) => TokenKind::Denomination(*v),
      Self::Int(v) => TokenKind::Int(*v),
      Self::Uint(v) => TokenKind::Uint(*v),
      Self::Fixed(_) => TokenKind::Fixed,
      Self::UFixed(_) => TokenKind::UFixed,
      Self::Lit(v) => TokenKind::Lit(v.unit()),
      Self::Identifier(_) => TokenKind::Identifier,
    }
  }
}

impl<'inp, S> tokora::Token<'inp> for Token<S>
where
  S: Slice<'inp> + Clone + core::fmt::Debug + 'inp,
  S::Char: crate::text::CharUnit,
{
  type Kind = TokenKind;
  type Error = error::Errors<S::Char>;

  const SURFACES_TRIVIA: bool = false;
  const SCAN_LOOKAHEAD: ScanLookahead = ScanLookahead::Unbounded;

  #[inline(always)]
  fn kind(&self) -> Self::Kind {
    Token::kind(self)
  }

  #[inline(always)]
  fn is_trivia(&self) -> bool {
    false
  }
}

impl<'a, S: 'a> PunctuatorToken<'a> for Token<S>
where
  Token<S>: tokora::Token<'a, Kind = TokenKind>,
{
  #[inline(always)]
  fn open_paren() -> Option<Self::Kind> {
    Some(TokenKind::LParen)
  }
  #[inline(always)]
  fn close_paren() -> Option<Self::Kind> {
    Some(TokenKind::RParen)
  }
  #[inline(always)]
  fn open_bracket() -> Option<Self::Kind> {
    Some(TokenKind::LBracket)
  }
  #[inline(always)]
  fn close_bracket() -> Option<Self::Kind> {
    Some(TokenKind::RBracket)
  }
  #[inline(always)]
  fn open_brace() -> Option<Self::Kind> {
    Some(TokenKind::LBrace)
  }
  #[inline(always)]
  fn close_brace() -> Option<Self::Kind> {
    Some(TokenKind::RBrace)
  }
  #[inline(always)]
  fn colon() -> Option<Self::Kind> {
    Some(TokenKind::Colon)
  }
  #[inline(always)]
  fn semicolon() -> Option<Self::Kind> {
    Some(TokenKind::Semicolon)
  }
  #[inline(always)]
  fn dot() -> Option<Self::Kind> {
    Some(TokenKind::Dot)
  }
  #[inline(always)]
  fn question() -> Option<Self::Kind> {
    Some(TokenKind::Question)
  }
  #[inline(always)]
  fn comma() -> Option<Self::Kind> {
    Some(TokenKind::Comma)
  }
  #[inline(always)]
  fn fat_arrow() -> Option<Self::Kind> {
    Some(TokenKind::FatArrow)
  }
  #[inline(always)]
  fn arrow() -> Option<Self::Kind> {
    Some(TokenKind::ThinArrow)
  }
  #[inline(always)]
  fn equal() -> Option<Self::Kind> {
    Some(TokenKind::Assign)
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
    Some(match self {
      Self::Abstract => "abstract",
      Self::Address => "address",
      Self::Anonymous => "anonymous",
      Self::As => "as",
      Self::Assembly => "assembly",
      Self::Bool => "bool",
      Self::Break => "break",
      Self::Bytes => "bytes",
      Self::Calldata => "calldata",
      Self::Catch => "catch",
      Self::Constant => "constant",
      Self::Constructor => "constructor",
      Self::Continue => "continue",
      Self::Contract => "contract",
      Self::Delete => "delete",
      Self::Do => "do",
      Self::Else => "else",
      Self::Emit => "emit",
      Self::Enum => "enum",
      Self::Event => "event",
      Self::External => "external",
      Self::Fallback => "fallback",
      Self::For => "for",
      Self::Function => "function",
      Self::If => "if",
      Self::Immutable => "immutable",
      Self::Import => "import",
      Self::Indexed => "indexed",
      Self::Interface => "interface",
      Self::Internal => "internal",
      Self::Is => "is",
      Self::Library => "library",
      Self::Mapping => "mapping",
      Self::Memory => "memory",
      Self::Modifier => "modifier",
      Self::New => "new",
      Self::Override => "override",
      Self::Payable => "payable",
      Self::Private => "private",
      Self::Public => "public",
      Self::Pure => "pure",
      Self::Pragma => "pragma",
      Self::Receive => "receive",
      Self::Return => "return",
      Self::Returns => "returns",
      Self::Storage => "storage",
      Self::String => "string",
      Self::Struct => "struct",
      Self::Try => "try",
      Self::Type => "type",
      Self::Unchecked => "unchecked",
      Self::Using => "using",
      Self::View => "view",
      Self::Virtual => "virtual",
      Self::While => "while",
      _ => return None,
    })
  }
}

/// Checks whether `rest` matches `[1-9][0-9]*x[1-9][0-9]*`.
#[inline]
fn is_fixed_dims(rest: &[u8]) -> bool {
  let Some(&b0) = rest.first() else {
    return false;
  };
  if !matches!(b0, b'1'..=b'9') {
    return false;
  }
  let mut i = 1usize;
  while i < rest.len() && is_digit(rest[i]) {
    i += 1;
  }
  if rest.get(i) != Some(&b'x') {
    return false;
  }
  i += 1;
  let Some(&b1) = rest.get(i) else {
    return false;
  };
  if !matches!(b1, b'1'..=b'9') {
    return false;
  }
  i += 1;
  while i < rest.len() && is_digit(rest[i]) {
    i += 1;
  }
  i == rest.len()
}

/// Parses an integer bit width `8, 16, ..., 256` from ASCII decimal bytes with no leading zeros.
#[inline]
fn parse_int_bits(digits: &[u8]) -> Option<u16> {
  let mut val = 0u16;
  if digits.is_empty() || digits.len() > 3 || digits[0] == b'0' {
    return None;
  }
  for &b in digits {
    if !is_digit(b) {
      return None;
    }
    val = val * 10 + u16::from(b - b'0');
  }
  if (8..=256).contains(&val) && val.is_multiple_of(8) {
    Some(val)
  } else {
    None
  }
}

#[inline]
fn int_from_bits(bits: u16) -> Option<Int> {
  Some(match bits {
    8 => Int::I8,
    16 => Int::I16,
    24 => Int::I24,
    32 => Int::I32,
    40 => Int::I40,
    48 => Int::I48,
    56 => Int::I56,
    64 => Int::I64,
    72 => Int::I72,
    80 => Int::I80,
    88 => Int::I88,
    96 => Int::I96,
    104 => Int::I104,
    112 => Int::I112,
    120 => Int::I120,
    128 => Int::I128,
    136 => Int::I136,
    144 => Int::I144,
    152 => Int::I152,
    160 => Int::I160,
    168 => Int::I168,
    176 => Int::I176,
    184 => Int::I184,
    192 => Int::I192,
    200 => Int::I200,
    208 => Int::I208,
    216 => Int::I216,
    224 => Int::I224,
    232 => Int::I232,
    240 => Int::I240,
    248 => Int::I248,
    256 => Int::I256,
    _ => return None,
  })
}

#[inline]
fn uint_from_bits(bits: u16) -> Option<Uint> {
  Some(match bits {
    8 => Uint::U8,
    16 => Uint::U16,
    24 => Uint::U24,
    32 => Uint::U32,
    40 => Uint::U40,
    48 => Uint::U48,
    56 => Uint::U56,
    64 => Uint::U64,
    72 => Uint::U72,
    80 => Uint::U80,
    88 => Uint::U88,
    96 => Uint::U96,
    104 => Uint::U104,
    112 => Uint::U112,
    120 => Uint::U120,
    128 => Uint::U128,
    136 => Uint::U136,
    144 => Uint::U144,
    152 => Uint::U152,
    160 => Uint::U160,
    168 => Uint::U168,
    176 => Uint::U176,
    184 => Uint::U184,
    192 => Uint::U192,
    200 => Uint::U200,
    208 => Uint::U208,
    216 => Uint::U216,
    224 => Uint::U224,
    232 => Uint::U232,
    240 => Uint::U240,
    248 => Uint::U248,
    256 => Uint::U256,
    _ => return None,
  })
}

#[inline]
fn fixed_bytes_from_len(digits: &[u8]) -> Option<FixedBytes> {
  let n = match digits {
    [d] if matches!(d, b'1'..=b'9') => *d - b'0',
    [d0, d1] if matches!(d0, b'1'..=b'3') && is_digit(*d1) => (d0 - b'0') * 10 + (d1 - b'0'),
    _ => return None,
  };
  Some(match n {
    1 => FixedBytes::Bytes1,
    2 => FixedBytes::Bytes2,
    3 => FixedBytes::Bytes3,
    4 => FixedBytes::Bytes4,
    5 => FixedBytes::Bytes5,
    6 => FixedBytes::Bytes6,
    7 => FixedBytes::Bytes7,
    8 => FixedBytes::Bytes8,
    9 => FixedBytes::Bytes9,
    10 => FixedBytes::Bytes10,
    11 => FixedBytes::Bytes11,
    12 => FixedBytes::Bytes12,
    13 => FixedBytes::Bytes13,
    14 => FixedBytes::Bytes14,
    15 => FixedBytes::Bytes15,
    16 => FixedBytes::Bytes16,
    17 => FixedBytes::Bytes17,
    18 => FixedBytes::Bytes18,
    19 => FixedBytes::Bytes19,
    20 => FixedBytes::Bytes20,
    21 => FixedBytes::Bytes21,
    22 => FixedBytes::Bytes22,
    23 => FixedBytes::Bytes23,
    24 => FixedBytes::Bytes24,
    25 => FixedBytes::Bytes25,
    26 => FixedBytes::Bytes26,
    27 => FixedBytes::Bytes27,
    28 => FixedBytes::Bytes28,
    29 => FixedBytes::Bytes29,
    30 => FixedBytes::Bytes30,
    31 => FixedBytes::Bytes31,
    32 => FixedBytes::Bytes32,
    _ => return None,
  })
}

#[inline(always)]
pub(crate) fn classify_sol_word(word: &[u8]) -> TokenKind {
  match word.len() {
    2 => match word {
      b"as" => return TokenKind::As,
      b"do" => return TokenKind::Do,
      b"if" => return TokenKind::If,
      b"is" => return TokenKind::Is,
      _ => return TokenKind::Identifier,
    },
    3 => match word {
      b"for" => return TokenKind::For,
      b"new" => return TokenKind::New,
      b"try" => return TokenKind::Try,
      b"wei" => return TokenKind::Denomination(Denomination::Wei),
      b"int" => return TokenKind::Int(Int::I256),
      _ => return TokenKind::Identifier,
    },
    4 => match word {
      b"bool" => return TokenKind::Bool,
      b"else" => return TokenKind::Else,
      b"emit" => return TokenKind::Emit,
      b"enum" => return TokenKind::Enum,
      b"pure" => return TokenKind::Pure,
      b"type" => return TokenKind::Type,
      b"view" => return TokenKind::View,
      b"true" => return TokenKind::Lit(Lit::lit_true(())),
      b"gwei" => return TokenKind::Denomination(Denomination::Gwei),
      b"days" => return TokenKind::Denomination(Denomination::Days),
      b"uint" => return TokenKind::Uint(Uint::U256),
      _ => {}
    },
    5 => match word {
      b"break" => return TokenKind::Break,
      b"bytes" => return TokenKind::Bytes,
      b"catch" => return TokenKind::Catch,
      b"event" => return TokenKind::Event,
      b"using" => return TokenKind::Using,
      b"while" => return TokenKind::While,
      b"false" => return TokenKind::Lit(Lit::lit_false(())),
      b"ether" => return TokenKind::Denomination(Denomination::Ether),
      b"hours" => return TokenKind::Denomination(Denomination::Hours),
      b"weeks" => return TokenKind::Denomination(Denomination::Weeks),
      b"years" => return TokenKind::Denomination(Denomination::Years),
      b"fixed" => return TokenKind::Fixed,
      _ => {}
    },
    6 => match word {
      b"delete" => return TokenKind::Delete,
      b"import" => return TokenKind::Import,
      b"memory" => return TokenKind::Memory,
      b"public" => return TokenKind::Public,
      b"pragma" => return TokenKind::Pragma,
      b"return" => return TokenKind::Return,
      b"string" => return TokenKind::String,
      b"struct" => return TokenKind::Struct,
      b"ufixed" => return TokenKind::UFixed,
      _ => {}
    },
    7 => match word {
      b"address" => return TokenKind::Address,
      b"indexed" => return TokenKind::Indexed,
      b"library" => return TokenKind::Library,
      b"mapping" => return TokenKind::Mapping,
      b"payable" => return TokenKind::Payable,
      b"private" => return TokenKind::Private,
      b"receive" => return TokenKind::Receive,
      b"returns" => return TokenKind::Returns,
      b"storage" => return TokenKind::Storage,
      b"virtual" => return TokenKind::Virtual,
      b"seconds" => return TokenKind::Denomination(Denomination::Seconds),
      b"minutes" => return TokenKind::Denomination(Denomination::Minutes),
      _ => {}
    },
    8 => match word {
      b"abstract" => return TokenKind::Abstract,
      b"assembly" => return TokenKind::Assembly,
      b"calldata" => return TokenKind::Calldata,
      b"constant" => return TokenKind::Constant,
      b"continue" => return TokenKind::Continue,
      b"contract" => return TokenKind::Contract,
      b"external" => return TokenKind::External,
      b"fallback" => return TokenKind::Fallback,
      b"function" => return TokenKind::Function,
      b"internal" => return TokenKind::Internal,
      b"modifier" => return TokenKind::Modifier,
      b"override" => return TokenKind::Override,
      _ => {}
    },
    9 => match word {
      b"anonymous" => return TokenKind::Anonymous,
      b"immutable" => return TokenKind::Immutable,
      b"interface" => return TokenKind::Interface,
      b"unchecked" => return TokenKind::Unchecked,
      _ => {}
    },
    11 if word == b"constructor" => return TokenKind::Constructor,
    1 => return TokenKind::Identifier,
    _ => {}
  }

  match word[0] {
    b'u' => {
      if let Some(rest) = word.strip_prefix(b"uint")
        && let Some(bits) = parse_int_bits(rest)
        && let Some(u) = uint_from_bits(bits)
      {
        return TokenKind::Uint(u);
      }
      if let Some(rest) = word.strip_prefix(b"ufixed")
        && is_fixed_dims(rest)
      {
        return TokenKind::UFixed;
      }
    }
    b'i' => {
      if let Some(rest) = word.strip_prefix(b"int")
        && let Some(bits) = parse_int_bits(rest)
        && let Some(i) = int_from_bits(bits)
      {
        return TokenKind::Int(i);
      }
    }
    b'b' => {
      if let Some(rest) = word.strip_prefix(b"bytes")
        && let Some(fb) = fixed_bytes_from_len(rest)
      {
        return TokenKind::FixedBytes(fb);
      }
    }
    b'f' => {
      if let Some(rest) = word.strip_prefix(b"fixed")
        && is_fixed_dims(rest)
      {
        return TokenKind::Fixed;
      }
    }
    _ => {}
  }
  TokenKind::Identifier
}

/// Scans a Solidity operator or punctuator starting at `at` (excluding `/` comments and `.digit`
/// rationals, which callers handle before invoking this).
#[inline(always)]
pub(crate) fn scan_sol_punct(bytes: &[u8], at: usize, byte: u8) -> Option<(TokenKind, usize)> {
  let (kind, len) = match byte {
    b'(' => (TokenKind::LParen, 1),
    b')' => (TokenKind::RParen, 1),
    b'[' => (TokenKind::LBracket, 1),
    b']' => (TokenKind::RBracket, 1),
    b'{' => (TokenKind::LBrace, 1),
    b'}' => (TokenKind::RBrace, 1),
    b':' => (TokenKind::Colon, 1),
    b';' => (TokenKind::Semicolon, 1),
    b'.' => (TokenKind::Dot, 1),
    b'?' => (TokenKind::Question, 1),
    b',' => (TokenKind::Comma, 1),
    b'~' => (TokenKind::BitNot, 1),
    b'=' => match bytes.get(at + 1) {
      Some(&b'>') => (TokenKind::FatArrow, 2),
      Some(&b'=') => (TokenKind::Eq, 2),
      _ => (TokenKind::Assign, 1),
    },
    b'-' => match bytes.get(at + 1) {
      Some(&b'>') => (TokenKind::ThinArrow, 2),
      Some(&b'=') => (TokenKind::SubAssign, 2),
      Some(&b'-') => (TokenKind::Dec, 2),
      _ => (TokenKind::Sub, 1),
    },
    b'+' => match bytes.get(at + 1) {
      Some(&b'=') => (TokenKind::AddAssign, 2),
      Some(&b'+') => (TokenKind::Inc, 2),
      _ => (TokenKind::Add, 1),
    },
    b'*' => match bytes.get(at + 1) {
      Some(&b'=') => (TokenKind::MulAssign, 2),
      Some(&b'*') => (TokenKind::Exp, 2),
      _ => (TokenKind::Mul, 1),
    },
    b'/' => match bytes.get(at + 1) {
      Some(&b'=') => (TokenKind::DivAssign, 2),
      _ => (TokenKind::Div, 1),
    },
    b'%' => match bytes.get(at + 1) {
      Some(&b'=') => (TokenKind::ModAssign, 2),
      _ => (TokenKind::Mod, 1),
    },
    b'!' => match bytes.get(at + 1) {
      Some(&b'=') => (TokenKind::Ne, 2),
      _ => (TokenKind::Not, 1),
    },
    b'|' => match bytes.get(at + 1) {
      Some(&b'|') => (TokenKind::Or, 2),
      Some(&b'=') => (TokenKind::BitOrAssign, 2),
      _ => (TokenKind::BitOr, 1),
    },
    b'&' => match bytes.get(at + 1) {
      Some(&b'&') => (TokenKind::And, 2),
      Some(&b'=') => (TokenKind::BitAndAssign, 2),
      _ => (TokenKind::BitAnd, 1),
    },
    b'^' => match bytes.get(at + 1) {
      Some(&b'=') => (TokenKind::BitXorAssign, 2),
      _ => (TokenKind::BitXor, 1),
    },
    b'<' => match bytes.get(at + 1) {
      Some(&b'<') => {
        if bytes.get(at + 2) == Some(&b'=') {
          (TokenKind::ShlAssign, 3)
        } else {
          (TokenKind::Shl, 2)
        }
      }
      Some(&b'=') => (TokenKind::Le, 2),
      _ => (TokenKind::Lt, 1),
    },
    b'>' => match bytes.get(at + 1) {
      Some(&b'>') => match bytes.get(at + 2) {
        Some(&b'>') => {
          if bytes.get(at + 3) == Some(&b'=') {
            (TokenKind::ShrAssign, 4)
          } else {
            (TokenKind::Shr, 3)
          }
        }
        Some(&b'=') => (TokenKind::SarAssign, 3),
        _ => (TokenKind::Sar, 2),
      },
      Some(&b'=') => (TokenKind::Ge, 2),
      _ => (TokenKind::Gt, 1),
    },
    _ => return None,
  };
  Some((kind, at + len))
}

/// Core Solidity syntactic scanning function, reused by the combined mode-switching lexer.
#[inline(always)]
pub(crate) fn scan_sol<'inp, S, K, Tok, OutErr>(
  src: &'inp S,
  mut at: usize,
  out: &mut Aside<Tok, OutErr>,
  map_kind: fn(TokenKind) -> K,
  wrap_err: fn(error::Errors<S::Unit>) -> OutErr,
) -> Scan<K>
where
  S: SourceText<'inp> + ?Sized,
{
  let bytes = src.octets();
  let len = bytes.len();
  loop {
    while at < len && CLASSES[bytes[at] as usize] & WHITESPACE != 0 {
      at += 1;
    }
    if at == len {
      return Scan::End { at };
    }
    let byte = bytes[at];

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
        if word.len() == 7
          && word == b"unicode"
          && let Some(&quote @ (b'"' | b'\'')) = bytes.get(end)
        {
          return match scan_unicode_string_fast(bytes, at, quote) {
            Some(uni_end) => Scan::Token {
              kind: map_kind(if quote == b'"' {
                TokenKind::Lit(Lit::lit_double_quoted_unicode_string(()))
              } else {
                TokenKind::Lit(Lit::lit_single_quoted_unicode_string(()))
              }),
              start: at,
              end: uni_end,
            },
            None => scan_unicode_string_err::<S::Unit, _, _, _>(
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
          kind: map_kind(classify_sol_word(word)),
          start: at,
          end,
        };
      }
      b'0'..=b'9' => {
        return scan_sol_number_into(
          bytes,
          at,
          map_kind(TokenKind::Lit(Lit::lit_decimal(()))),
          map_kind(TokenKind::Lit(Lit::lit_hexadecimal(()))),
          out,
          wrap_err,
        );
      }
      b'.' if bytes.get(at + 1).copied().is_some_and(is_digit) => {
        return scan_sol_number_into(
          bytes,
          at,
          map_kind(TokenKind::Lit(Lit::lit_decimal(()))),
          map_kind(TokenKind::Lit(Lit::lit_hexadecimal(()))),
          out,
          wrap_err,
        );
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
          Some((end, true)) => Scan::Token {
            kind: map_kind(if byte == b'"' {
              TokenKind::Lit(Lit::lit_empty_double_quoted_string(()))
            } else {
              TokenKind::Lit(Lit::lit_empty_single_quoted_string(()))
            }),
            start: at,
            end,
          },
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
          at = line_comment_end(bytes, at);
          continue;
        }
        Some(&b'*') => match block_comment_end(bytes, at) {
          Ok(end) => {
            at = end;
            continue;
          }
          Err(end) => {
            let err = error::Error::unclosed_block_comment(SimpleSpan::new(at, end));
            return emit_scan_error(out, err.into(), wrap_err, at, end, end);
          }
        },
        Some(&b'=') => {
          return Scan::Token {
            kind: map_kind(TokenKind::DivAssign),
            start: at,
            end: at + 2,
          };
        }
        _ => {
          return Scan::Token {
            kind: map_kind(TokenKind::Div),
            start: at,
            end: at + 1,
          };
        }
      },
      _ => {
        if let Some((kind, end)) = scan_sol_punct(bytes, at, byte) {
          return Scan::Token {
            kind: map_kind(kind),
            start: at,
            end,
          };
        }
      }
    }

    let ch = src.unit_at(at);
    let end = at + ch.char_len();
    return emit_scan_error(
      out,
      error::Error::unknown_char(ch, at).into(),
      wrap_err,
      at,
      end,
      end,
    );
  }
}

/// Builds a Solidity syntactic [`Token`] from its kind and source slice.
#[inline(always)]
pub(crate) fn make_sol_token<S>(kind: TokenKind, text: S) -> Token<S> {
  match kind {
    TokenKind::Abstract => Token::Abstract,
    TokenKind::Address => Token::Address,
    TokenKind::Anonymous => Token::Anonymous,
    TokenKind::As => Token::As,
    TokenKind::Assembly => Token::Assembly,
    TokenKind::Bool => Token::Bool,
    TokenKind::Break => Token::Break,
    TokenKind::Bytes => Token::Bytes,
    TokenKind::Calldata => Token::Calldata,
    TokenKind::Catch => Token::Catch,
    TokenKind::Constant => Token::Constant,
    TokenKind::Constructor => Token::Constructor,
    TokenKind::Continue => Token::Continue,
    TokenKind::Contract => Token::Contract,
    TokenKind::Delete => Token::Delete,
    TokenKind::Do => Token::Do,
    TokenKind::Else => Token::Else,
    TokenKind::Emit => Token::Emit,
    TokenKind::Enum => Token::Enum,
    TokenKind::Event => Token::Event,
    TokenKind::External => Token::External,
    TokenKind::Fallback => Token::Fallback,
    TokenKind::For => Token::For,
    TokenKind::Function => Token::Function,
    TokenKind::If => Token::If,
    TokenKind::Immutable => Token::Immutable,
    TokenKind::Import => Token::Import,
    TokenKind::Indexed => Token::Indexed,
    TokenKind::Interface => Token::Interface,
    TokenKind::Internal => Token::Internal,
    TokenKind::Is => Token::Is,
    TokenKind::Library => Token::Library,
    TokenKind::Mapping => Token::Mapping,
    TokenKind::Memory => Token::Memory,
    TokenKind::Modifier => Token::Modifier,
    TokenKind::New => Token::New,
    TokenKind::Override => Token::Override,
    TokenKind::Payable => Token::Payable,
    TokenKind::Private => Token::Private,
    TokenKind::Public => Token::Public,
    TokenKind::Pure => Token::Pure,
    TokenKind::Pragma => Token::Pragma,
    TokenKind::Receive => Token::Receive,
    TokenKind::Return => Token::Return,
    TokenKind::Returns => Token::Returns,
    TokenKind::Storage => Token::Storage,
    TokenKind::String => Token::String,
    TokenKind::Struct => Token::Struct,
    TokenKind::Try => Token::Try,
    TokenKind::Type => Token::Type,
    TokenKind::Unchecked => Token::Unchecked,
    TokenKind::Using => Token::Using,
    TokenKind::View => Token::View,
    TokenKind::Virtual => Token::Virtual,
    TokenKind::While => Token::While,
    TokenKind::LParen => Token::LParen,
    TokenKind::RParen => Token::RParen,
    TokenKind::LBracket => Token::LBracket,
    TokenKind::RBracket => Token::RBracket,
    TokenKind::LBrace => Token::LBrace,
    TokenKind::RBrace => Token::RBrace,
    TokenKind::Colon => Token::Colon,
    TokenKind::Semicolon => Token::Semicolon,
    TokenKind::Dot => Token::Dot,
    TokenKind::Question => Token::Question,
    TokenKind::FatArrow => Token::FatArrow,
    TokenKind::ThinArrow => Token::ThinArrow,
    TokenKind::Assign => Token::Assign,
    TokenKind::BitOrAssign => Token::BitOrAssign,
    TokenKind::BitAndAssign => Token::BitAndAssign,
    TokenKind::BitXorAssign => Token::BitXorAssign,
    TokenKind::ShlAssign => Token::ShlAssign,
    TokenKind::SarAssign => Token::SarAssign,
    TokenKind::ShrAssign => Token::ShrAssign,
    TokenKind::AddAssign => Token::AddAssign,
    TokenKind::SubAssign => Token::SubAssign,
    TokenKind::MulAssign => Token::MulAssign,
    TokenKind::DivAssign => Token::DivAssign,
    TokenKind::ModAssign => Token::ModAssign,
    TokenKind::Comma => Token::Comma,
    TokenKind::Or => Token::Or,
    TokenKind::And => Token::And,
    TokenKind::BitOr => Token::BitOr,
    TokenKind::BitAnd => Token::BitAnd,
    TokenKind::BitXor => Token::BitXor,
    TokenKind::Shl => Token::Shl,
    TokenKind::Sar => Token::Sar,
    TokenKind::Shr => Token::Shr,
    TokenKind::Add => Token::Add,
    TokenKind::Sub => Token::Sub,
    TokenKind::Mul => Token::Mul,
    TokenKind::Div => Token::Div,
    TokenKind::Mod => Token::Mod,
    TokenKind::Exp => Token::Exp,
    TokenKind::Eq => Token::Eq,
    TokenKind::Ne => Token::Ne,
    TokenKind::Lt => Token::Lt,
    TokenKind::Le => Token::Le,
    TokenKind::Gt => Token::Gt,
    TokenKind::Ge => Token::Ge,
    TokenKind::Not => Token::Not,
    TokenKind::BitNot => Token::BitNot,
    TokenKind::Inc => Token::Inc,
    TokenKind::Dec => Token::Dec,
    TokenKind::FixedBytes(fb) => Token::FixedBytes(fb),
    TokenKind::Denomination(d) => Token::Denomination(d),
    TokenKind::Int(i) => Token::Int(i),
    TokenKind::Uint(u) => Token::Uint(u),
    TokenKind::Fixed => Token::Fixed(text),
    TokenKind::UFixed => Token::UFixed(text),
    TokenKind::Lit(lit) => Token::Lit(lit.map(|()| text)),
    TokenKind::Identifier => Token::Identifier(text),
  }
}

impl<'inp, S> tk::Lexer<'inp> for Lexer<S>
where
  S: SourceText<'inp> + ?Sized,
{
  type Offset = usize;
  type Source = S;
  type Token = Token<S::Piece>;
  type State = ();
  type Scratch = ();
  type Span = SimpleSpan;

  #[inline(always)]
  fn scan(
    src: &'inp Self::Source,
    at: Self::Offset,
    (): &mut Self::State,
    out: &mut Aside<Self::Token, tk::LexErrorOf<'inp, Self>>,
    (): &mut Self::Scratch,
  ) -> Scan<TokenKind> {
    scan_sol(
      src,
      at,
      out,
      core::convert::identity,
      core::convert::identity,
    )
  }

  #[inline(always)]
  fn token(kind: TokenKind, text: S::Piece) -> Self::Token {
    make_sol_token(kind, text)
  }
}

super::syntax_kind!(
  /// Syntax kinds for syntactic Solidity trees.
  enum SyntaxKind {}
);

#[cfg(not(feature = "rowan_0_17"))]
impl tokora::syntax::Language for super::Solidity<SyntaxKind> {
  type SyntaxKind = SyntaxKind;
}

#[cfg(feature = "rowan_0_17")]
#[cfg_attr(docsrs, doc(cfg(feature = "rowan")))]
const _: () = {
  use rowan_0_17::{Language, SyntaxKind as RowanSyntaxKind};

  impl Language for super::Solidity<SyntaxKind> {
    type Kind = SyntaxKind;

    #[cfg_attr(not(tarpaulin), inline(always))]
    fn kind_from_raw(raw: RowanSyntaxKind) -> Self::Kind {
      SyntaxKind::from_raw(raw.0).expect("valid Solidity syntactic syntax kind")
    }

    #[cfg_attr(not(tarpaulin), inline(always))]
    fn kind_to_raw(kind: Self::Kind) -> RowanSyntaxKind {
      RowanSyntaxKind(kind as u16)
    }
  }
};
