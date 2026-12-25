use core::marker::PhantomData;

use derive_more::Display;

pub use types::*;

/// Lossless Yul lexer (preserves all whitespace and comments).
pub mod lossless;
/// Syntactic Yul lexer (skips whitespace and comments).
pub mod syntactic;

mod types;

/// The Yul language marker.
#[derive(Display)]
#[display("yul")]
pub struct Yul<Kind = ()>(PhantomData<Kind>);

impl<Kind> Clone for Yul<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn clone(&self) -> Self {
    *self
  }
}

impl<Kind> Copy for Yul<Kind> {}

impl<Kind> PartialEq for Yul<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn eq(&self, _: &Self) -> bool {
    true
  }
}

impl<Kind> Eq for Yul<Kind> {}

impl<Kind> PartialOrd for Yul<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn partial_cmp(&self, other: &Self) -> Option<core::cmp::Ordering> {
    Some(self.cmp(other))
  }
}

impl<Kind> Ord for Yul<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn cmp(&self, _: &Self) -> core::cmp::Ordering {
    core::cmp::Ordering::Equal
  }
}

impl<Kind> core::hash::Hash for Yul<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn hash<H: core::hash::Hasher>(&self, _: &mut H) {}
}

impl<Kind> Default for Yul<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn default() -> Self {
    Self::new()
  }
}

impl<Kind> Yul<Kind> {
  /// Creates a new Yul language marker.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn new() -> Self {
    Self(PhantomData)
  }
}

impl<Kind> core::fmt::Debug for Yul<Kind> {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.write_str("Yul")
  }
}

impl<Kind: 'static> crate::sealed::Sealed for Yul<Kind> {
  const INIT: Self = Self::new();
  const NAME: &'static str = "yul";
  const DECIMAL_NUMBER_PATTERN: &'static str = r"0|[1-9][0-9]*";
  const HEX_NUMBER_PATTERN: &'static str = r"0x[0-9a-fA-F]+";
}

macro_rules! syntax_kind {
  (
    $(#[$meta:meta])*
    enum $kind:ident {
      $(@evm: [
        $($evm:literal),+$(,)?
      ])?
      $(
        $(#[$variant_meta:meta])*
        $name:ident,
      )*
    }
  ) => {
    paste::paste! {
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

        // ========= Punctuation =========
        /// Yul left brace `{`.
        LBrace,
        /// Yul right brace `}`.
        RBrace,
        /// Yul left parenthesis `(`.
        LParen,
        /// Yul right parenthesis `)`.
        RParen,
        /// Yul comma `,`.
        Comma,
        /// Yul dot `.`.
        Dot,

        // ========= Operators =========
        /// Yul assignment operator `:=`.
        ColonAssign,
        /// Yul thin arrow `->`.
        ThinArrow,

        // ========= Keywords =========
        /// Yul keyword `function`.
        function_KW,
        /// Yul keyword `switch`.
        switch_KW,
        /// Yul keyword `case`.
        case_KW,
        /// Yul keyword `default`.
        default_KW,
        /// Yul keyword `for`.
        for_KW,
        /// Yul keyword `if`.
        if_KW,
        /// Yul keyword `let`.
        let_KW,
        /// Yul keyword `break`.
        break_KW,
        /// Yul keyword `continue`.
        continue_KW,
        /// Yul keyword `leave`.
        leave_KW,

        /// Yul switch case keyword, either `case` or `default`.
        SwitchCaseKeyword,

        // ========= Nodes =========
        /// Yul statement.
        Statement,
        /// Yul block.
        Block,
        /// Single variable declaration.
        SingleVariableDeclaration,
        /// Multiple variables declaration.
        MultipleVariablesDeclaration,
        /// Variable declaration.
        VariableDeclaration,
        /// Single target assignment.
        SingleTargetAssignment,
        /// Multiple targets assignment.
        MultipleTargetsAssignment,
        /// Assignment.
        Assignment,
        /// If statement.
        IfStatement,
        /// For statement.
        ForStatement,
        /// Switch statement.
        SwitchStatement,
        /// Function definition.
        FunctionDefinition,
        /// Path segment.
        PathSegment,
        /// Path.
        Path,
        /// Function call name.
        FunctionName,
        /// Function call.
        FunctionCall,
        /// Boolean literal.
        LitBool,
        /// Decimal literal.
        LitDecimal,
        /// Hexadecimal literal.
        LitHexadecimal,
        /// String literal.
        LitString,
        /// Hex string literal.
        LitHexString,
        /// Literal.
        Lit,
        /// Expression.
        Expression,
        /// Identifier.
        Identifier,

        /// Sentinel discriminant for EVM built-in functions.
        #[cfg(feature = "evm")]
        #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
        #[doc(hidden)]
        #[is_variant(ignore)]
        __EvmBuiltinFunction = 65000,

        $(
          $(
            #[doc = "EVM built-in function `" $evm "`."]
            #[cfg(feature = "evm")]
            #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
            [< $evm:snake _EVM >],
          )*
        )?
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
            x if x == Self::Comma as u16 => Some(Self::Comma),
            x if x == Self::Dot as u16 => Some(Self::Dot),
            x if x == Self::ColonAssign as u16 => Some(Self::ColonAssign),
            x if x == Self::ThinArrow as u16 => Some(Self::ThinArrow),
            x if x == Self::function_KW as u16 => Some(Self::function_KW),
            x if x == Self::switch_KW as u16 => Some(Self::switch_KW),
            x if x == Self::case_KW as u16 => Some(Self::case_KW),
            x if x == Self::default_KW as u16 => Some(Self::default_KW),
            x if x == Self::for_KW as u16 => Some(Self::for_KW),
            x if x == Self::if_KW as u16 => Some(Self::if_KW),
            x if x == Self::let_KW as u16 => Some(Self::let_KW),
            x if x == Self::break_KW as u16 => Some(Self::break_KW),
            x if x == Self::continue_KW as u16 => Some(Self::continue_KW),
            x if x == Self::leave_KW as u16 => Some(Self::leave_KW),
            x if x == Self::SwitchCaseKeyword as u16 => Some(Self::SwitchCaseKeyword),
            x if x == Self::Statement as u16 => Some(Self::Statement),
            x if x == Self::Block as u16 => Some(Self::Block),
            x if x == Self::SingleVariableDeclaration as u16 => Some(Self::SingleVariableDeclaration),
            x if x == Self::MultipleVariablesDeclaration as u16 => Some(Self::MultipleVariablesDeclaration),
            x if x == Self::VariableDeclaration as u16 => Some(Self::VariableDeclaration),
            x if x == Self::SingleTargetAssignment as u16 => Some(Self::SingleTargetAssignment),
            x if x == Self::MultipleTargetsAssignment as u16 => Some(Self::MultipleTargetsAssignment),
            x if x == Self::Assignment as u16 => Some(Self::Assignment),
            x if x == Self::IfStatement as u16 => Some(Self::IfStatement),
            x if x == Self::ForStatement as u16 => Some(Self::ForStatement),
            x if x == Self::SwitchStatement as u16 => Some(Self::SwitchStatement),
            x if x == Self::FunctionDefinition as u16 => Some(Self::FunctionDefinition),
            x if x == Self::PathSegment as u16 => Some(Self::PathSegment),
            x if x == Self::Path as u16 => Some(Self::Path),
            x if x == Self::FunctionName as u16 => Some(Self::FunctionName),
            x if x == Self::FunctionCall as u16 => Some(Self::FunctionCall),
            x if x == Self::LitBool as u16 => Some(Self::LitBool),
            x if x == Self::LitDecimal as u16 => Some(Self::LitDecimal),
            x if x == Self::LitHexadecimal as u16 => Some(Self::LitHexadecimal),
            x if x == Self::LitString as u16 => Some(Self::LitString),
            x if x == Self::LitHexString as u16 => Some(Self::LitHexString),
            x if x == Self::Lit as u16 => Some(Self::Lit),
            x if x == Self::Expression as u16 => Some(Self::Expression),
            x if x == Self::Identifier as u16 => Some(Self::Identifier),
            $(
              $(
                #[cfg(feature = "evm")]
                x if x == Self::[< $evm:snake _EVM >] as u16 => Some(Self::[< $evm:snake _EVM >]),
              )*
            )?
            _ => None,
          }
        }

        /// Returns the syntax kinds of all EVM built-in functions.
        #[cfg(feature = "evm")]
        #[cfg_attr(not(tarpaulin), inline(always))]
        #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
        pub const fn evm_builtin_fns() -> &'static [$kind] {
          &[
            $(
              $(
                $kind::[< $evm:snake _EVM >],
              )*
            )?
          ]
        }

        /// Returns `true` if the syntax kind is an EVM built-in function.
        #[cfg(feature = "evm")]
        #[cfg_attr(not(tarpaulin), inline(always))]
        #[cfg_attr(docsrs, doc(cfg(feature = "evm")))]
        pub const fn is_evm_builtin_fn(&self) -> bool {
          match self {
            $(
              $(
                Self::[< $evm:snake _EVM >] => true,
              )*
            )?
            _ => false,
          }
        }
      }
    }
  };
}

use syntax_kind;
