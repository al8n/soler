/// Target EVM version controlling version-gated Yul built-in instructions.
///
/// Matches `solc` v0.8.39's EVM version ladder: the default is [`EvmVersion::Osaka`].
/// Only the nine built-ins that `solc` explicitly gates by EVM version (`basefee`, `prevrandao`,
/// `blobhash`, `blobbasefee`, `mcopy`, `tload`, `tstore`, `clz`, and `slotnum`) depend on this
/// setting; all other EVM built-ins remain reserved in every version, and Solidity's own tokens
/// do not depend on it.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
#[repr(u8)]
pub enum EvmVersion {
  /// Homestead.
  Homestead = 0,
  /// Tangerine Whistle (EIP-150).
  TangerineWhistle = 1,
  /// Spurious Dragon.
  SpuriousDragon = 2,
  /// Byzantium.
  Byzantium = 3,
  /// Constantinople.
  Constantinople = 4,
  /// Petersburg.
  Petersburg = 5,
  /// Istanbul.
  Istanbul = 6,
  /// Berlin.
  Berlin = 7,
  /// London (activates `basefee`).
  London = 8,
  /// Paris (activates `prevrandao`).
  Paris = 9,
  /// Shanghai.
  Shanghai = 10,
  /// Cancun (activates `blobhash`, `blobbasefee`, `mcopy`, `tload`, `tstore`).
  Cancun = 11,
  /// Prague.
  Prague = 12,
  /// Osaka (default, matching `solc` v0.8.39; activates `clz`).
  #[default]
  Osaka = 13,
  /// Amsterdam (activates `slotnum`).
  Amsterdam = 14,
}

impl EvmVersion {
  /// Returns the canonical `solc` name for this EVM version.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn as_str(&self) -> &'static str {
    match self {
      Self::Homestead => "homestead",
      Self::TangerineWhistle => "tangerineWhistle",
      Self::SpuriousDragon => "spuriousDragon",
      Self::Byzantium => "byzantium",
      Self::Constantinople => "constantinople",
      Self::Petersburg => "petersburg",
      Self::Istanbul => "istanbul",
      Self::Berlin => "berlin",
      Self::London => "london",
      Self::Paris => "paris",
      Self::Shanghai => "shanghai",
      Self::Cancun => "cancun",
      Self::Prague => "prague",
      Self::Osaka => "osaka",
      Self::Amsterdam => "amsterdam",
    }
  }
}

impl core::fmt::Display for EvmVersion {
  #[cfg_attr(not(tarpaulin), inline(always))]
  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
    f.write_str(self.as_str())
  }
}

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
#[repr(u8)]
enum Mode {
  #[default]
  Solidity = 0,
  /// Standalone Yul; closing braces stay in Yul.
  Yul = 1,
  /// Inline Yul inside a Solidity `assembly { ... }` block.
  ///
  /// Starts at depth `0` before the opening `{`, increments on `{`, decrements on `}`, and
  /// returns to [`Mode::Solidity`] when the outermost `{` closes (`1 -> 0`, or on a stray `}` at `0`).
  Assembly = 2,
}

/// The lexer state: active language, inline `assembly` brace depth, and target [`EvmVersion`].
///
/// Kept within two machine words so copying on every scan stays cheap.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub struct State {
  depth: usize,
  mode: Mode,
  evm_version: EvmVersion,
}

const _: () = assert!(core::mem::size_of::<State>() <= 2 * core::mem::size_of::<usize>());

impl State {
  /// Returns the Solidity state with the default [`EvmVersion`] ([`EvmVersion::Osaka`]).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn solidity() -> Self {
    Self {
      depth: 0,
      mode: Mode::Solidity,
      evm_version: EvmVersion::Osaka,
    }
  }

  /// Returns the standalone Yul state with the default [`EvmVersion`] ([`EvmVersion::Osaka`]).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn yul() -> Self {
    Self {
      depth: 0,
      mode: Mode::Yul,
      evm_version: EvmVersion::Osaka,
    }
  }

  /// Returns the inline `assembly` state, positioned before the opening `{` at depth `0`,
  /// with the default [`EvmVersion`] ([`EvmVersion::Osaka`]).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn assembly() -> Self {
    Self {
      depth: 0,
      mode: Mode::Assembly,
      evm_version: EvmVersion::Osaka,
    }
  }

  /// Returns the inline `assembly` state at a specific brace depth, with the default
  /// [`EvmVersion`] ([`EvmVersion::Osaka`]).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn assembly_with_depth(depth: usize) -> Self {
    Self {
      depth,
      mode: Mode::Assembly,
      evm_version: EvmVersion::Osaka,
    }
  }

  /// Returns a copy of this state using `evm_version`.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn with_evm_version(self, evm_version: EvmVersion) -> Self {
    Self {
      evm_version,
      ..self
    }
  }

  /// Returns the target [`EvmVersion`] of this state.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn evm_version(&self) -> EvmVersion {
    self.evm_version
  }

  /// Transitions into inline `assembly` mode at brace depth `0` while preserving [`Self::evm_version`].
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn enter_assembly(self) -> Self {
    Self {
      depth: 0,
      mode: Mode::Assembly,
      evm_version: self.evm_version,
    }
  }

  /// Returns the currently active language.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn language(&self) -> Language {
    match self.mode {
      Mode::Solidity => Language::Solidity,
      Mode::Yul | Mode::Assembly => Language::Yul,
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
    matches!(self.mode, Mode::Yul | Mode::Assembly)
  }

  /// Returns `true` if lexing an inline Solidity `assembly` block.
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn is_assembly(&self) -> bool {
    matches!(self.mode, Mode::Assembly)
  }

  /// Returns the current brace nesting depth inside an inline `assembly` block (`0` outside).
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub const fn assembly_depth(&self) -> usize {
    match self.mode {
      Mode::Assembly => self.depth,
      Mode::Solidity | Mode::Yul => 0,
    }
  }

  /// Advances brace depth when scanning `{` in Yul mode.
  #[cfg(all(feature = "solidity", feature = "yul"))]
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub(crate) const fn on_yul_lbrace(&mut self) {
    if matches!(self.mode, Mode::Assembly) {
      self.depth = self.depth.saturating_add(1);
    }
  }

  /// Decrements brace depth when scanning `}` in Yul mode, returning to Solidity when the
  /// outermost `assembly` block closes while preserving [`Self::evm_version`].
  #[cfg(all(feature = "solidity", feature = "yul"))]
  #[cfg_attr(not(tarpaulin), inline(always))]
  pub(crate) const fn on_yul_rbrace(&mut self) {
    if matches!(self.mode, Mode::Assembly) {
      if self.depth <= 1 {
        self.mode = Mode::Solidity;
        self.depth = 0;
      } else {
        self.depth -= 1;
      }
    }
  }
}
