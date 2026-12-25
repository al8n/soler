use core::marker::PhantomData;

use derive_more::Display;

pub use ty::*;

/// Lossless Solidity lexer (preserves all whitespace and comments).
pub mod lossless;
/// Syntactic Solidity lexer (skips whitespace and comments).
pub mod syntactic;

mod ty;

/// The Solidity language marker.
#[derive(Display)]
#[display("solidity")]
pub struct Solidity<Kind = ()>(PhantomData<Kind>);

impl<Kind> Clone for Solidity<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn clone(&self) -> Self {
    *self
  }
}

impl<Kind> Copy for Solidity<Kind> {}

impl<Kind> PartialEq for Solidity<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn eq(&self, _: &Self) -> bool {
    true
  }
}

impl<Kind> Eq for Solidity<Kind> {}

impl<Kind> PartialOrd for Solidity<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn partial_cmp(&self, other: &Self) -> Option<core::cmp::Ordering> {
    Some(self.cmp(other))
  }
}

impl<Kind> Ord for Solidity<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn cmp(&self, _: &Self) -> core::cmp::Ordering {
    core::cmp::Ordering::Equal
  }
}

impl<Kind> core::hash::Hash for Solidity<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn hash<H: core::hash::Hasher>(&self, _: &mut H) {}
}

impl<Kind> Default for Solidity<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn default() -> Self {
    Self::new()
  }
}

impl<Kind> Solidity<Kind> {
  /// Creates a new Solidity language marker.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn new() -> Self {
    Self(PhantomData)
  }
}

impl<Kind> core::fmt::Debug for Solidity<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.write_str("Solidity")
  }
}

impl<Kind: 'static> crate::sealed::Sealed for Solidity<Kind> {
  const INIT: Self = Self::new();
  const NAME: &'static str = "solidity";
  const DECIMAL_NUMBER_PATTERN: &'static str = r"0|[1-9](_?[0-9])*";
  const HEX_NUMBER_PATTERN: &'static str = r"0x[0-9a-fA-F](_?[0-9a-fA-F])*";
}

macro_rules! syntax_kind {
  (
    $(#[$meta:meta])*
    enum $kind:ident {
      $(
        $(#[$variant_meta:meta])*
        $name:ident,
      )*
    }
  ) => {
    $(#[$meta])*
    #[derive(Debug, Copy, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, derive_more::IsVariant)]
    #[non_exhaustive]
    #[repr(u16)]
    #[allow(non_camel_case_types)]
    pub enum $kind {
      $(
        $(#[$variant_meta])*
        $name,
      )*

      /// Left brace `{`.
      LBrace,
      /// Right brace `}`.
      RBrace,
      /// Left parenthesis `(`.
      LParen,
      /// Right parenthesis `)`.
      RParen,
      /// Left bracket `[`.
      LBracket,
      /// Right bracket `]`.
      RBracket,
      /// Comma `,`.
      Comma,
      /// Dot `.`.
      Dot,
      /// Colon `:`.
      Colon,
      /// Semicolon `;`.
      Semicolon,
      /// Identifier.
      Identifier,
      /// Literal.
      Lit,
      /// Statement.
      Statement,
      /// Block.
      Block,
      /// Expression.
      Expression,
    }

    impl $kind {
      /// Converts a raw `u16` discriminant back into a syntax kind without `unsafe`.
      #[cfg_attr(not(tarpaulin), inline)]
      pub const fn from_raw(raw: u16) -> Option<Self> {
        match raw {
          $( x if x == Self::$name as u16 => Some(Self::$name), )*
          x if x == Self::LBrace as u16 => Some(Self::LBrace),
          x if x == Self::RBrace as u16 => Some(Self::RBrace),
          x if x == Self::LParen as u16 => Some(Self::LParen),
          x if x == Self::RParen as u16 => Some(Self::RParen),
          x if x == Self::LBracket as u16 => Some(Self::LBracket),
          x if x == Self::RBracket as u16 => Some(Self::RBracket),
          x if x == Self::Comma as u16 => Some(Self::Comma),
          x if x == Self::Dot as u16 => Some(Self::Dot),
          x if x == Self::Colon as u16 => Some(Self::Colon),
          x if x == Self::Semicolon as u16 => Some(Self::Semicolon),
          x if x == Self::Identifier as u16 => Some(Self::Identifier),
          x if x == Self::Lit as u16 => Some(Self::Lit),
          x if x == Self::Statement as u16 => Some(Self::Statement),
          x if x == Self::Block as u16 => Some(Self::Block),
          x if x == Self::Expression as u16 => Some(Self::Expression),
          _ => None,
        }
      }
    }
  };
}

use syntax_kind;
