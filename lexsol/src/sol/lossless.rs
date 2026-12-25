use core::marker::PhantomData;

use derive_more::{Display, IsVariant, TryUnwrap, Unwrap};
use tokora::{ScanLookahead, SimpleSpan, Slice, utils::CharLen};

use super::{
  Denomination, FixedBytes, Int, Lit, Uint,
  syntactic::{TokenKind as SynKind, classify_sol_word, scan_sol_punct},
};
use crate::{
  error::sol as error,
  text::{
    SourceText, block_comment_end, emit_scan_error, ident_end, is_digit, line_comment_end,
    scan_hex_string_err, scan_hex_string_fast, scan_regular_string_err, scan_regular_string_fast,
    scan_sol_number_into, scan_unicode_string_err, scan_unicode_string_fast,
  },
  tk::{self, Aside, Scan},
};

/// The lossless lexer for Solidity.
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
    f.write_str("sol::lossless::Lexer")
  }
}

/// The character unit of lossless Solidity tokens for source `S`.
pub type Char<'a, S> = <S as SourceText<'a>>::Unit;
/// The error type for lossless Solidity lexing over source `S`.
pub type Error<'a, S> = error::Error<Char<'a, S>>;
/// The error collection for lossless Solidity lexing over source `S`.
pub type Errors<'a, S> = error::Errors<Char<'a, S>>;

/// A lossless token of Solidity (includes whitespace and comments).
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

  // ----- Delimiters & operators -----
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
  /// `bytes1`..`bytes32`
  FixedBytes(FixedBytes),
  /// Number unit denomination
  Denomination(Denomination),
  /// `int` / `int8`..`int256`
  Int(Int),
  /// `uint` / `uint8`..`uint256`
  Uint(Uint),
  /// `fixed` / `fixedMxN`
  Fixed(S),
  /// `ufixed` / `ufixedMxN`
  UFixed(S),

  // ----- Comments, literals & identifiers -----
  /// Solidity line comment (`//...`).
  LineComment(S),
  /// Solidity multi-line comment (`/* ... */`).
  MultiLineComment(S),
  /// Solidity literal.
  Lit(Lit<S>),
  /// Identifier.
  Identifier(S),
}

/// The payload-free kind of a Solidity lossless token.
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
  /// Line comment.
  #[display("line comment")]
  LineComment,
  /// Multi-line comment.
  #[display("multi-line comment")]
  MultiLineComment,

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

impl From<SynKind> for TokenKind {
  #[inline(always)]
  fn from(kind: SynKind) -> Self {
    match kind {
      SynKind::Abstract => Self::Abstract,
      SynKind::Address => Self::Address,
      SynKind::Anonymous => Self::Anonymous,
      SynKind::As => Self::As,
      SynKind::Assembly => Self::Assembly,
      SynKind::Bool => Self::Bool,
      SynKind::Break => Self::Break,
      SynKind::Bytes => Self::Bytes,
      SynKind::Calldata => Self::Calldata,
      SynKind::Catch => Self::Catch,
      SynKind::Constant => Self::Constant,
      SynKind::Constructor => Self::Constructor,
      SynKind::Continue => Self::Continue,
      SynKind::Contract => Self::Contract,
      SynKind::Delete => Self::Delete,
      SynKind::Do => Self::Do,
      SynKind::Else => Self::Else,
      SynKind::Emit => Self::Emit,
      SynKind::Enum => Self::Enum,
      SynKind::Event => Self::Event,
      SynKind::External => Self::External,
      SynKind::Fallback => Self::Fallback,
      SynKind::For => Self::For,
      SynKind::Function => Self::Function,
      SynKind::If => Self::If,
      SynKind::Immutable => Self::Immutable,
      SynKind::Import => Self::Import,
      SynKind::Indexed => Self::Indexed,
      SynKind::Interface => Self::Interface,
      SynKind::Internal => Self::Internal,
      SynKind::Is => Self::Is,
      SynKind::Library => Self::Library,
      SynKind::Mapping => Self::Mapping,
      SynKind::Memory => Self::Memory,
      SynKind::Modifier => Self::Modifier,
      SynKind::New => Self::New,
      SynKind::Override => Self::Override,
      SynKind::Payable => Self::Payable,
      SynKind::Private => Self::Private,
      SynKind::Public => Self::Public,
      SynKind::Pure => Self::Pure,
      SynKind::Pragma => Self::Pragma,
      SynKind::Receive => Self::Receive,
      SynKind::Return => Self::Return,
      SynKind::Returns => Self::Returns,
      SynKind::Storage => Self::Storage,
      SynKind::String => Self::String,
      SynKind::Struct => Self::Struct,
      SynKind::Try => Self::Try,
      SynKind::Type => Self::Type,
      SynKind::Unchecked => Self::Unchecked,
      SynKind::Using => Self::Using,
      SynKind::View => Self::View,
      SynKind::Virtual => Self::Virtual,
      SynKind::While => Self::While,
      SynKind::LParen => Self::LParen,
      SynKind::RParen => Self::RParen,
      SynKind::LBracket => Self::LBracket,
      SynKind::RBracket => Self::RBracket,
      SynKind::LBrace => Self::LBrace,
      SynKind::RBrace => Self::RBrace,
      SynKind::Colon => Self::Colon,
      SynKind::Semicolon => Self::Semicolon,
      SynKind::Dot => Self::Dot,
      SynKind::Question => Self::Question,
      SynKind::FatArrow => Self::FatArrow,
      SynKind::ThinArrow => Self::ThinArrow,
      SynKind::Assign => Self::Assign,
      SynKind::BitOrAssign => Self::BitOrAssign,
      SynKind::BitAndAssign => Self::BitAndAssign,
      SynKind::BitXorAssign => Self::BitXorAssign,
      SynKind::ShlAssign => Self::ShlAssign,
      SynKind::SarAssign => Self::SarAssign,
      SynKind::ShrAssign => Self::ShrAssign,
      SynKind::AddAssign => Self::AddAssign,
      SynKind::SubAssign => Self::SubAssign,
      SynKind::MulAssign => Self::MulAssign,
      SynKind::DivAssign => Self::DivAssign,
      SynKind::ModAssign => Self::ModAssign,
      SynKind::Comma => Self::Comma,
      SynKind::Or => Self::Or,
      SynKind::And => Self::And,
      SynKind::BitOr => Self::BitOr,
      SynKind::BitAnd => Self::BitAnd,
      SynKind::BitXor => Self::BitXor,
      SynKind::Shl => Self::Shl,
      SynKind::Sar => Self::Sar,
      SynKind::Shr => Self::Shr,
      SynKind::Add => Self::Add,
      SynKind::Sub => Self::Sub,
      SynKind::Mul => Self::Mul,
      SynKind::Div => Self::Div,
      SynKind::Mod => Self::Mod,
      SynKind::Exp => Self::Exp,
      SynKind::Eq => Self::Eq,
      SynKind::Ne => Self::Ne,
      SynKind::Lt => Self::Lt,
      SynKind::Le => Self::Le,
      SynKind::Gt => Self::Gt,
      SynKind::Ge => Self::Ge,
      SynKind::Not => Self::Not,
      SynKind::BitNot => Self::BitNot,
      SynKind::Inc => Self::Inc,
      SynKind::Dec => Self::Dec,
      SynKind::FixedBytes(fb) => Self::FixedBytes(fb),
      SynKind::Denomination(d) => Self::Denomination(d),
      SynKind::Int(i) => Self::Int(i),
      SynKind::Uint(u) => Self::Uint(u),
      SynKind::Fixed => Self::Fixed,
      SynKind::UFixed => Self::UFixed,
      SynKind::Lit(lit) => Self::Lit(lit),
      SynKind::Identifier => Self::Identifier,
    }
  }
}

impl<S> Token<S> {
  /// Returns the payload-free kind of this token.
  #[inline]
  pub const fn kind(&self) -> TokenKind {
    match self {
      Self::Space => TokenKind::Space,
      Self::Tab => TokenKind::Tab,
      Self::NewLine => TokenKind::NewLine,
      Self::CarriageReturn => TokenKind::CarriageReturn,
      Self::CarriageReturnNewLine => TokenKind::CarriageReturnNewLine,
      Self::FormFeed => TokenKind::FormFeed,
      Self::LineComment(_) => TokenKind::LineComment,
      Self::MultiLineComment(_) => TokenKind::MultiLineComment,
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

/// Core Solidity lossless scanning function, reused by the combined mode-switching lexer.
#[inline(always)]
pub(crate) fn scan_sol_lossless<'inp, S, K, Tok, OutErr>(
  src: &'inp S,
  at: usize,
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
          None => {
            scan_unicode_string_err::<S::Unit, _, _, _>(src.text(), bytes, at, quote, out, wrap_err)
          }
        };
      }
      return Scan::Token {
        kind: map_kind(classify_sol_word(word).into()),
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
          kind: map_kind(kind.into()),
          start: at,
          end,
        };
      }
    }
  }

  let ch = src.unit_at(at);
  let end = at + ch.char_len();
  emit_scan_error(
    out,
    error::Error::unknown_char(ch, at).into(),
    wrap_err,
    at,
    end,
    end,
  )
}

/// Builds a Solidity lossless [`Token`] from its kind and source slice.
#[inline(always)]
pub(crate) fn make_sol_lossless_token<S>(kind: TokenKind, text: S) -> Token<S> {
  match kind {
    TokenKind::Space => Token::Space,
    TokenKind::Tab => Token::Tab,
    TokenKind::NewLine => Token::NewLine,
    TokenKind::CarriageReturn => Token::CarriageReturn,
    TokenKind::CarriageReturnNewLine => Token::CarriageReturnNewLine,
    TokenKind::FormFeed => Token::FormFeed,
    TokenKind::LineComment => Token::LineComment(text),
    TokenKind::MultiLineComment => Token::MultiLineComment(text),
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
    scan_sol_lossless(
      src,
      at,
      out,
      core::convert::identity,
      core::convert::identity,
    )
  }

  #[inline(always)]
  fn token(kind: TokenKind, text: S::Piece) -> Self::Token {
    make_sol_lossless_token(kind, text)
  }
}

super::syntax_kind!(
  /// Syntax kinds for lossless Solidity trees.
  enum SyntaxKind {
    /// Line comment syntax kind.
    LineComment,
    /// Multi-line comment syntax kind.
    MultiLineComment,
  }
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
      SyntaxKind::from_raw(raw.0).expect("valid Solidity lossless syntax kind")
    }

    #[cfg_attr(not(tarpaulin), inline(always))]
    fn kind_to_raw(kind: Self::Kind) -> RowanSyntaxKind {
      RowanSyntaxKind(kind as u16)
    }
  }
};
