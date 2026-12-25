//! Non-allocating Yul AST leaf types.

use core::fmt;

use tokora::{
  SimpleSpan,
  span::{AsSpan, Span},
  types::Ident,
};

macro_rules! ident_wrapper {
  (
    $(#[$meta:meta])*
    pub struct $name:ident;
  ) => {
    $(#[$meta])*
    #[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
    pub struct $name<S, Sp = SimpleSpan> {
      ident: Ident<S, Sp>,
    }

    impl<S, Sp> AsSpan<Sp> for $name<S, Sp> {
      #[inline(always)]
      fn as_span(&self) -> &Sp {
        self.ident.span_ref()
      }
    }

    impl<S, Sp> From<Ident<S, Sp>> for $name<S, Sp> {
      #[inline(always)]
      fn from(ident: Ident<S, Sp>) -> Self {
        Self::new(ident)
      }
    }

    impl<S, Sp> From<$name<S, Sp>> for Ident<S, Sp> {
      #[inline(always)]
      fn from(value: $name<S, Sp>) -> Self {
        value.ident
      }
    }

    impl<S: fmt::Display, Sp> fmt::Display for $name<S, Sp> {
      fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(self.ident.source_ref(), f)
      }
    }

    impl<S, Sp> $name<S, Sp> {
      /// Creates a new wrapper around `ident`.
      #[inline(always)]
      pub const fn new(ident: Ident<S, Sp>) -> Self {
        Self { ident }
      }

      /// Returns a copy of the span.
      #[inline(always)]
      pub const fn span(&self) -> Sp
      where
        Sp: Copy,
      {
        self.ident.span()
      }

      /// Returns a reference to the span.
      #[inline(always)]
      pub const fn span_ref(&self) -> &Sp {
        self.ident.span_ref()
      }

      /// Returns a mutable reference to the span.
      #[inline(always)]
      pub const fn span_mut(&mut self) -> &mut Sp {
        self.ident.span_mut()
      }

      /// Bumps the span by `by`.
      #[inline(always)]
      pub fn bump(&mut self, by: &Sp::Offset) -> &mut Self
      where
        Sp: Span,
        Sp::Offset: for<'a> core::ops::AddAssign<&'a Sp::Offset>,
      {
        self.ident.span_mut().bump(by);
        self
      }

      /// Returns a reference to the underlying [`Ident`].
      #[inline(always)]
      pub const fn ident(&self) -> &Ident<S, Sp> {
        &self.ident
      }

      /// Consumes the wrapper and returns the underlying [`Ident`].
      #[inline(always)]
      pub fn into_ident(self) -> Ident<S, Sp> {
        self.ident
      }

      /// Returns a reference to the source slice.
      #[inline(always)]
      pub const fn source_ref(&self) -> &S {
        self.ident.source_ref()
      }
    }
  };
}

ident_wrapper! {
  /// A single segment of a Yul path (e.g., `x` or `offset` in `x.offset`).
  ///
  /// Spec: [Yul Path](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulPath)
  pub struct PathSegment;
}

ident_wrapper! {
  /// A Yul function name (call target or function definition name).
  ///
  /// Spec: [Yul Function Call](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulFunctionCall)
  pub struct FunctionName;
}

ident_wrapper! {
  /// A Yul variable or parameter identifier.
  ///
  /// Spec: [Yul Variable Declaration](https://docs.soliditylang.org/en/latest/grammar.html#syntax-rule-SolidityParser.yulVariableDeclaration)
  pub struct VariableName;
}
