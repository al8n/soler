use derive_more::{Display, From, IsVariant, TryUnwrap, Unwrap};
use tokora::types::{LitFalse, LitTrue};

use crate::types::{
  LitBool, LitDecimal, LitHexStr, LitHexadecimal, LitNumber, LitRegularStr, LitStrDelimiterKind,
};

/// The kind of a Yul string literal.
#[derive(Debug, Display, Copy, Clone, PartialEq, Eq, Hash, IsVariant)]
pub enum LitStrKind {
  /// Regular non-empty string literal.
  #[display("string")]
  Regular,
  /// Hex string literal.
  #[display("hex string")]
  Hex,
}

/// A Yul string literal.
///
/// Spec:
/// - [Yul string literal](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.YulStringLiteral)
/// - [hex string](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.HexString)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, From, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum LitStr<S = (), Lang: ?Sized = ()> {
  /// Regular non-empty string literal.
  Regular(LitRegularStr<S, Lang>),
  /// Hex string literal.
  Hex(LitHexStr<S, Lang>),
}

impl<S, Lang: ?Sized> core::fmt::Display for LitStr<S, Lang> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match (self.kind(), self.delimiter_kind()) {
      (LitStrKind::Regular, LitStrDelimiterKind::Single) => {
        f.write_str("single-quoted string literal")
      }
      (LitStrKind::Regular, LitStrDelimiterKind::Double) => {
        f.write_str("double-quoted string literal")
      }
      (LitStrKind::Hex, LitStrDelimiterKind::Single) => {
        f.write_str("single-quoted hex string literal")
      }
      (LitStrKind::Hex, LitStrDelimiterKind::Double) => {
        f.write_str("double-quoted hex string literal")
      }
    }
  }
}

impl<S, Lang: ?Sized> From<LitStr<S, Lang>> for LitStrKind {
  #[inline]
  fn from(s: LitStr<S, Lang>) -> Self {
    s.kind()
  }
}

impl<S, Lang: ?Sized> From<&LitStr<S, Lang>> for LitStrKind {
  #[inline]
  fn from(s: &LitStr<S, Lang>) -> Self {
    s.kind()
  }
}

impl<S, Lang: ?Sized> LitStr<S, Lang> {
  /// Returns the quote delimiter kind.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn delimiter_kind(&self) -> LitStrDelimiterKind {
    match self {
      Self::Regular(non_empty) => non_empty.delimiter_kind(),
      Self::Hex(hex) => hex.delimiter_kind(),
    }
  }

  /// Returns the kind of the string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn kind(&self) -> LitStrKind {
    match self {
      Self::Regular(_) => LitStrKind::Regular,
      Self::Hex(_) => LitStrKind::Hex,
    }
  }

  /// Returns a reference to the inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    match self {
      Self::Regular(non_empty) => non_empty.source_ref(),
      Self::Hex(hex) => hex.source_ref(),
    }
  }

  /// Returns a payload-free copy of this string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> LitStr<(), Lang> {
    match self {
      Self::Regular(non_empty) => LitStr::Regular(non_empty.unit()),
      Self::Hex(hex) => LitStr::Hex(hex.unit()),
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    match self {
      Self::Regular(non_empty) => non_empty.into_data(),
      Self::Hex(hex) => hex.into_data(),
    }
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> LitStr<U, Lang>
  where
    F: FnOnce(S) -> U,
  {
    match self {
      Self::Regular(non_empty) => LitStr::Regular(non_empty.map(f)),
      Self::Hex(hex) => LitStr::Hex(hex.map(f)),
    }
  }
}

/// A Yul literal.
///
/// Spec: [Yul literals](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulLiteral)
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, IsVariant, Unwrap, TryUnwrap)]
#[non_exhaustive]
#[unwrap(ref, ref_mut)]
#[try_unwrap(ref, ref_mut)]
pub enum Lit<S = (), Lang: ?Sized = ()> {
  /// Boolean literal (`true` or `false`).
  Boolean(LitBool<S, Lang>),
  /// String literal (`"..."`, `'...'`, `hex"..."`, or `hex'...'`).
  String(LitStr<S, Lang>),
  /// Number literal (decimal or hexadecimal).
  Number(LitNumber<S, Lang>),
}

impl<S, Lang: ?Sized> core::fmt::Display for Lit<S, Lang> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    match self {
      Self::Boolean(b) => b.fmt(f),
      Self::String(s) => s.fmt(f),
      Self::Number(n) => n.kind().fmt(f),
    }
  }
}

impl<S, Lang: ?Sized> From<LitBool<S, Lang>> for Lit<S, Lang> {
  #[inline]
  fn from(lit: LitBool<S, Lang>) -> Self {
    Self::Boolean(lit)
  }
}

impl<S, Lang: ?Sized> From<LitNumber<S, Lang>> for Lit<S, Lang> {
  #[inline]
  fn from(lit: LitNumber<S, Lang>) -> Self {
    Self::Number(lit)
  }
}

impl<S, Lang: ?Sized> From<LitStr<S, Lang>> for Lit<S, Lang> {
  #[inline]
  fn from(lit: LitStr<S, Lang>) -> Self {
    Self::String(lit)
  }
}

impl<S, Lang: ?Sized> From<LitRegularStr<S, Lang>> for Lit<S, Lang> {
  #[inline]
  fn from(lit: LitRegularStr<S, Lang>) -> Self {
    Self::String(lit.into())
  }
}

impl<S, Lang: ?Sized> From<LitHexStr<S, Lang>> for Lit<S, Lang> {
  #[inline]
  fn from(lit: LitHexStr<S, Lang>) -> Self {
    Self::String(lit.into())
  }
}

impl<S, Lang: ?Sized> Lit<S, Lang> {
  /// Creates a `true` literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_true(s: S) -> Self {
    Self::Boolean(LitBool::True(LitTrue::new((), s)))
  }

  /// Creates a `false` literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_false(s: S) -> Self {
    Self::Boolean(LitBool::False(LitFalse::new((), s)))
  }

  /// Creates a decimal number literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_decimal(s: S) -> Self {
    Self::Number(LitNumber::Decimal(LitDecimal::new(s)))
  }

  /// Creates a hexadecimal number literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_hexadecimal(s: S) -> Self {
    Self::Number(LitNumber::Hexadecimal(LitHexadecimal::new(s)))
  }

  /// Creates a single-quoted regular string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_single_quoted_regular_string(s: S) -> Self {
    Self::String(LitStr::Regular(LitRegularStr::single(s)))
  }

  /// Creates a double-quoted regular string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_double_quoted_regular_string(s: S) -> Self {
    Self::String(LitStr::Regular(LitRegularStr::double(s)))
  }

  /// Creates a single-quoted hex string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_single_quoted_hex_string(s: S) -> Self {
    Self::String(LitStr::Hex(LitHexStr::single(s)))
  }

  /// Creates a double-quoted hex string literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn lit_double_quoted_hex_string(s: S) -> Self {
    Self::String(LitStr::Hex(LitHexStr::double(s)))
  }

  /// Returns a reference to the inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn source_ref(&self) -> &S {
    match self {
      Self::Boolean(b) => b.source_ref(),
      Self::String(s) => s.source_ref(),
      Self::Number(n) => n.source_ref(),
    }
  }

  /// Maps the inner source slice to another value.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn map<F, U>(self, f: F) -> Lit<U, Lang>
  where
    F: FnOnce(S) -> U,
  {
    match self {
      Self::Boolean(b) => Lit::Boolean(b.map(f)),
      Self::String(s) => Lit::String(s.map(f)),
      Self::Number(n) => Lit::Number(n.map(f)),
    }
  }

  /// Consumes the literal and returns its inner source slice.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub fn into_data(self) -> S {
    match self {
      Self::Boolean(b) => b.into_data(),
      Self::String(s) => s.into_data(),
      Self::Number(n) => n.into_data(),
    }
  }

  /// Returns a payload-free copy of this literal.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn unit(&self) -> Lit<(), Lang> {
    match self {
      Self::Boolean(b) => Lit::Boolean(b.unit()),
      Self::String(s) => Lit::String(s.unit()),
      Self::Number(n) => Lit::Number(n.unit()),
    }
  }
}

#[cfg(feature = "evm")]
#[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
pub use evm::*;

#[cfg(feature = "evm")]
mod evm {
  macro_rules! builtin {
    ($($name:literal),+$(,)?) => {
      paste::paste! {
        /// EVM built-in functions recognized by Yul.
        ///
        /// Spec: [Yul built-in functions](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityLexer.YulEVMBuiltin)
        #[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, derive_more::IsVariant)]
        #[non_exhaustive]
        #[cfg(feature = "evm")]
        #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
        pub enum EvmBuiltinFunction<S = ()> {
          $(
            #[doc = "`" $name "`"]
            [<$name:camel>](S),
          )+
        }

        impl<S> core::fmt::Display for EvmBuiltinFunction<S> {
          #[cfg_attr(not(tarpaulin), inline(always))]
          fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
            self.as_str().fmt(f)
          }
        }

        impl EvmBuiltinFunction {
          $(
            #[doc = "Unit constant for the built-in function `" $name "`."]
            pub const [<$name:upper>]: Self = Self::[<$name:camel>](());
          )+
        }

        impl<S> EvmBuiltinFunction<S> {
          /// Returns the canonical name of the built-in function.
          #[cfg_attr(not(tarpaulin), inline(always))]
          pub const fn as_str(&self) -> &'static str {
            match self {
              $(
                Self::[<$name:camel>](_) => $name,
              )+
            }
          }

          /// Returns `true` if `s` is an EVM built-in function name.
          #[cfg_attr(not(tarpaulin), inline(always))]
          pub fn is_builtin(s: &str) -> bool {
            EvmBuiltinFunction::from_bytes(s.as_bytes()).is_some()
          }

          /// Maps the inner source slice to another value.
          #[cfg_attr(not(tarpaulin), inline(always))]
          pub fn map<U, F>(self, f: F) -> EvmBuiltinFunction<U>
          where
            F: FnOnce(S) -> U,
          {
            match self {
              $(
                Self::[<$name:camel>](s) => EvmBuiltinFunction::[<$name:camel>](f(s)),
              )+
            }
          }

          /// Returns a payload-free copy of this built-in function.
          #[cfg_attr(not(tarpaulin), inline(always))]
          pub const fn unit(&self) -> EvmBuiltinFunction<()> {
            match self {
              $(
                Self::[<$name:camel>](_) => EvmBuiltinFunction::[<$name:camel>](()),
              )+
            }
          }

          /// Consumes the built-in function and returns its inner source slice.
          #[cfg_attr(not(tarpaulin), inline(always))]
          pub fn into_inner(self) -> S {
            match self {
              $(
                Self::[<$name:camel>](s) => s,
              )+
            }
          }

          /// Returns a reference to the inner source slice.
          #[cfg_attr(not(tarpaulin), inline(always))]
          pub const fn as_inner(&self) -> &S {
            match self {
              $(
                Self::[<$name:camel>](s) => s,
              )+
            }
          }

          /// Returns a mutable reference to the inner source slice.
          #[cfg_attr(not(tarpaulin), inline(always))]
          pub const fn as_inner_mut(&mut self) -> &mut S {
            match self {
              $(
                Self::[<$name:camel>](s) => s,
              )+
            }
          }
        }
      }
    };
  }

  builtin!(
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
  );

  impl<S> EvmBuiltinFunction<S> {
    /// Returns the earliest [`EvmVersion`](crate::EvmVersion) in which `solc` reserves this
    /// built-in as a Yul instruction rather than an ordinary identifier.
    ///
    /// Built-ins without a version exception in `solc` return
    /// [`EvmVersion::Homestead`](crate::EvmVersion::Homestead).
    #[cfg_attr(not(tarpaulin), inline(always))]
    pub const fn min_evm_version(&self) -> crate::EvmVersion {
      match self {
        Self::Basefee(_) => crate::EvmVersion::London,
        Self::Prevrandao(_) => crate::EvmVersion::Paris,
        Self::Blobhash(_)
        | Self::Blobbasefee(_)
        | Self::Mcopy(_)
        | Self::Tload(_)
        | Self::Tstore(_) => crate::EvmVersion::Cancun,
        Self::Clz(_) => crate::EvmVersion::Osaka,
        Self::Slotnum(_) => crate::EvmVersion::Amsterdam,
        _ => crate::EvmVersion::Homestead,
      }
    }

    /// Returns `true` if this built-in is reserved as a Yul instruction in `version`.
    #[cfg_attr(not(tarpaulin), inline(always))]
    pub const fn is_active_in(&self, version: crate::EvmVersion) -> bool {
      (version as u8) >= (self.min_evm_version() as u8)
    }
  }

  impl EvmBuiltinFunction {
    /// Matches an ASCII byte slice to its unit [`EvmBuiltinFunction`], if any.
    #[cfg_attr(not(tarpaulin), inline(always))]
    pub fn from_bytes(bytes: &[u8]) -> Option<Self> {
      Some(match bytes.len() {
        2 => match bytes {
          b"lt" => Self::LT,
          b"gt" => Self::GT,
          b"eq" => Self::EQ,
          b"or" => Self::OR,
          _ => return None,
        },
        3 => match bytes {
          b"add" => Self::ADD,
          b"sub" => Self::SUB,
          b"mul" => Self::MUL,
          b"div" => Self::DIV,
          b"mod" => Self::MOD,
          b"exp" => Self::EXP,
          b"not" => Self::NOT,
          b"slt" => Self::SLT,
          b"sgt" => Self::SGT,
          b"and" => Self::AND,
          b"xor" => Self::XOR,
          b"shl" => Self::SHL,
          b"shr" => Self::SHR,
          b"sar" => Self::SAR,
          b"clz" => Self::CLZ,
          b"pop" => Self::POP,
          b"gas" => Self::GAS,
          _ => return None,
        },
        4 => match bytes {
          b"stop" => Self::STOP,
          b"sdiv" => Self::SDIV,
          b"smod" => Self::SMOD,
          b"byte" => Self::BYTE,
          b"call" => Self::CALL,
          b"log0" => Self::LOG0,
          b"log1" => Self::LOG1,
          b"log2" => Self::LOG2,
          b"log3" => Self::LOG3,
          b"log4" => Self::LOG4,
          _ => return None,
        },
        5 => match bytes {
          b"mload" => Self::MLOAD,
          b"sload" => Self::SLOAD,
          b"tload" => Self::TLOAD,
          b"msize" => Self::MSIZE,
          b"mcopy" => Self::MCOPY,
          _ => return None,
        },
        6 => match bytes {
          b"iszero" => Self::ISZERO,
          b"addmod" => Self::ADDMOD,
          b"mulmod" => Self::MULMOD,
          b"mstore" => Self::MSTORE,
          b"sstore" => Self::SSTORE,
          b"tstore" => Self::TSTORE,
          b"caller" => Self::CALLER,
          b"create" => Self::CREATE,
          b"return" => Self::RETURN,
          b"revert" => Self::REVERT,
          b"origin" => Self::ORIGIN,
          b"number" => Self::NUMBER,
          _ => return None,
        },
        7 => match bytes {
          b"mstore8" => Self::MSTORE8,
          b"address" => Self::ADDRESS,
          b"balance" => Self::BALANCE,
          b"create2" => Self::CREATE2,
          b"invalid" => Self::INVALID,
          b"chainid" => Self::CHAINID,
          b"basefee" => Self::BASEFEE,
          b"slotnum" => Self::SLOTNUM,
          _ => return None,
        },
        8 => match bytes {
          b"callcode" => Self::CALLCODE,
          b"gasprice" => Self::GASPRICE,
          b"blobhash" => Self::BLOBHASH,
          b"coinbase" => Self::COINBASE,
          b"gaslimit" => Self::GASLIMIT,
          _ => return None,
        },
        9 => match bytes {
          b"keccak256" => Self::KECCAK256,
          b"callvalue" => Self::CALLVALUE,
          b"blockhash" => Self::BLOCKHASH,
          b"timestamp" => Self::TIMESTAMP,
          _ => return None,
        },
        10 => match bytes {
          b"signextend" => Self::SIGNEXTEND,
          b"staticcall" => Self::STATICCALL,
          b"difficulty" => Self::DIFFICULTY,
          b"prevrandao" => Self::PREVRANDAO,
          _ => return None,
        },
        11 => match bytes {
          b"selfbalance" => Self::SELFBALANCE,
          b"extcodesize" => Self::EXTCODESIZE,
          b"extcodecopy" => Self::EXTCODECOPY,
          b"extcodehash" => Self::EXTCODEHASH,
          b"blobbasefee" => Self::BLOBBASEFEE,
          _ => return None,
        },
        12 => match bytes {
          b"calldataload" => Self::CALLDATALOAD,
          b"calldatasize" => Self::CALLDATASIZE,
          b"calldatacopy" => Self::CALLDATACOPY,
          b"delegatecall" => Self::DELEGATECALL,
          b"selfdestruct" => Self::SELFDESTRUCT,
          _ => return None,
        },
        14 => match bytes {
          b"returndatasize" => Self::RETURNDATASIZE,
          b"returndatacopy" => Self::RETURNDATACOPY,
          _ => return None,
        },
        _ => return None,
      })
    }
  }
}
