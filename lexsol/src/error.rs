pub use decimal_number::*;
pub use escape_sequence::*;
pub use hex_number::*;
pub use hex_string::*;
pub use string::*;

mod decimal_number;
mod escape_sequence;
mod hex_number;
mod hex_string;
mod string;

/// Delimiter marker for an unclosed `/* ... */` block comment.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BlockComment;

/// Error types for the Yul lexer.
#[cfg(feature = "yul")]
#[cfg_attr(docsrs, doc(cfg(feature = "yul")))]
pub mod yul;

/// Error types for the Solidity lexer.
#[cfg(feature = "solidity")]
#[cfg_attr(docsrs, doc(cfg(feature = "solidity")))]
pub mod sol;

#[cfg(all(feature = "solidity", feature = "yul"))]
#[cfg_attr(docsrs, doc(cfg(all(feature = "solidity", feature = "yul"))))]
pub use combined::{Error, Errors};

#[cfg(all(feature = "solidity", feature = "yul"))]
mod combined {
  use derive_more::{From, IsVariant, TryUnwrap, Unwrap};
  use tokora::{
    error::{DefaultContainer, Errors as TokoraErrors},
    utils::{CharLen, DisplayHuman},
  };

  use super::{sol, yul};

  /// Lexing error produced by the combined Solidity/Yul lexer.
  #[derive(Debug, PartialEq, Eq, Clone, From, IsVariant, Unwrap, TryUnwrap)]
  #[non_exhaustive]
  #[unwrap(ref, ref_mut)]
  #[try_unwrap(ref, ref_mut)]
  pub enum Error<Char = char> {
    /// Error emitted while lexing Solidity.
    Sol(sol::Error<Char>),
    /// Error emitted while lexing Yul.
    Yul(yul::Error<Char>),
  }

  impl<Char> core::fmt::Display for Error<Char>
  where
    Char: DisplayHuman + CharLen,
  {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
      match self {
        Self::Sol(err) => err.fmt(f),
        Self::Yul(err) => err.fmt(f),
      }
    }
  }

  impl<Char> core::error::Error for Error<Char>
  where
    Char: DisplayHuman + CharLen + core::fmt::Debug + 'static,
  {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
      match self {
        Self::Sol(err) => Some(err),
        Self::Yul(err) => Some(err),
      }
    }
  }

  /// A collection of combined Solidity/Yul lexing errors.
  pub type Errors<Char = char, Container = DefaultContainer<Error<Char>>> =
    TokoraErrors<Error<Char>, Container>;
}
