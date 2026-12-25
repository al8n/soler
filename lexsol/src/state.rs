/// The active language of a [`State`].
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Language {
  /// Solidity source text.
  #[default]
  Solidity,
  /// Yul source text.
  Yul,
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
enum Mode {
  #[default]
  Solidity,
  /// Standalone Yul; closing braces stay in Yul.
  Yul,
  /// Inline Yul inside a Solidity `assembly { ... }` block.
  ///
  /// Starts at `0` before the opening `{`, increments on `{`, decrements on `}`, and
  /// returns to [`Mode::Solidity`] when the outermost `{` closes (`1 -> 0`, or on a stray `}` at `0`).
  Assembly(usize),
}

/// The lexer state: which language is active, and how deep the braces of an inline
/// `assembly` block are.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub struct State {
  mode: Mode,
}

impl State {
  /// Returns the Solidity state.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn solidity() -> Self {
    Self {
      mode: Mode::Solidity,
    }
  }

  /// Returns the standalone Yul state.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn yul() -> Self {
    Self { mode: Mode::Yul }
  }

  /// Returns the inline `assembly` state, positioned before the opening `{` at depth `0`.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn assembly() -> Self {
    Self {
      mode: Mode::Assembly(0),
    }
  }

  /// Returns the inline `assembly` state at a specific brace depth.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn assembly_with_depth(depth: usize) -> Self {
    Self {
      mode: Mode::Assembly(depth),
    }
  }

  /// Returns the currently active language.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn language(&self) -> Language {
    match self.mode {
      Mode::Solidity => Language::Solidity,
      Mode::Yul | Mode::Assembly(_) => Language::Yul,
    }
  }

  /// Returns `true` if Solidity is active.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn is_solidity(&self) -> bool {
    matches!(self.mode, Mode::Solidity)
  }

  /// Returns `true` if Yul is active (either standalone or inside `assembly`).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn is_yul(&self) -> bool {
    matches!(self.mode, Mode::Yul | Mode::Assembly(_))
  }

  /// Returns `true` if lexing an inline Solidity `assembly` block.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn is_assembly(&self) -> bool {
    matches!(self.mode, Mode::Assembly(_))
  }

  /// Returns the current brace nesting depth inside an inline `assembly` block (`0` outside).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn assembly_depth(&self) -> usize {
    match self.mode {
      Mode::Assembly(depth) => depth,
      Mode::Solidity | Mode::Yul => 0,
    }
  }

  /// Advances brace depth when scanning `{` in Yul mode.
  #[cfg(all(feature = "solidity", feature = "yul"))]
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub(crate) const fn on_yul_lbrace(&mut self) {
    if let Mode::Assembly(depth) = &mut self.mode {
      *depth = depth.saturating_add(1);
    }
  }

  /// Decrements brace depth when scanning `}` in Yul mode, returning to Solidity when the
  /// outermost `assembly` block closes.
  #[cfg(all(feature = "solidity", feature = "yul"))]
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub(crate) const fn on_yul_rbrace(&mut self) {
    if let Mode::Assembly(depth) = self.mode {
      if depth <= 1 {
        self.mode = Mode::Solidity;
      } else {
        self.mode = Mode::Assembly(depth - 1);
      }
    }
  }
}
