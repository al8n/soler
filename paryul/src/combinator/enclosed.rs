//! Delimiter-enclosed list combinator allocating into the parse context's allocator `C::Alloc`.

use core::alloc::Allocator;
use std::vec::Vec;

use lexsol::tk::{
  Context, Failure, Input, Lexer, PResult, ParseInput,
  input::Tok,
  problem::{UnclosedOf, UnexpectedEndOf, UnexpectedTokenOf},
  punct::{Pair, Punct},
};
use tokora::{SimpleSpan, error::Unclosed, span::Spanned};

/// Spanned list allocated in the parse context's allocator `C::Alloc`.
pub type EnclosedItems<'inp, T, C> = Spanned<Vec<T, <C as Context<'inp>>::Alloc>, SimpleSpan>;

/// Parses a sequence of `item` elements enclosed by delimiter pair `D` (e.g., `{ ... }` or
/// `( ... )`), allocating the resulting [`Vec`] in `inp.alloc()`.
///
/// - If the opening delimiter is absent, fails with `UnexpectedToken` or `UnexpectedEnd`.
/// - If the source ends before the closing delimiter, emits `Unclosed` at the opening delimiter
///   span (stopping under `Fatal`, or returning the items collected so far under `Verbose`).
/// - If an item fails with a grammar error, emits it and advances past at least one token (unless
///   already at the closing delimiter) so recovery cannot spin forever.
/// - Any `Halt` (budget, depth, memory, incomplete) is propagated unchanged.
pub fn enclosed<'inp, C, D, P>(
  inp: &mut Input<'inp, C>,
  mut item: P,
) -> PResult<'inp, EnclosedItems<'inp, P::Output, C>, C>
where
  C: Context<'inp>,
  C::Lexer: Lexer<'inp, Offset = usize, Span = SimpleSpan>,
  C::Alloc: Allocator,
  C::Error:
    From<UnexpectedTokenOf<'inp, C>> + From<UnexpectedEndOf<'inp, C>> + From<UnclosedOf<'inp, C>>,
  D: Pair<'inp, Tok<'inp, C>>,
  P: ParseInput<'inp, C>,
{
  let open_kind = <D::Open as Punct<'inp, Tok<'inp, C>>>::kind();
  let start = inp.here()?;
  let open = match inp.peek()? {
    Some(kind) if D::is_open(&kind) => inp.take(),
    _ => return Err(inp.unexpected(open_kind)),
  };

  let mut items = Vec::new_in(inp.alloc());
  loop {
    match inp.peek()? {
      None => {
        let problem = Unclosed::of(open, D::KIND, D::name());
        inp.problem::<UnclosedOf<'inp, C>>(open, problem)?;
        break;
      }
      Some(kind) if D::is_close(&kind) => {
        inp.take();
        break;
      }
      Some(_) => {
        let before = inp.offset();
        match item.parse_input(inp) {
          Ok(elem) => inp.push_into(&mut items, elem)?,
          Err(Failure::Halt(halt)) => return Err(Failure::Halt(halt)),
          Err(Failure::Error(err)) => {
            let err_span = match inp.head()? {
              Some(head) => head.span(),
              None => {
                let at = inp.offset();
                SimpleSpan::new(at, at)
              }
            };
            inp.emit(err_span, err)?;
            if inp.offset() == before {
              match inp.peek()? {
                Some(kind) if !D::is_close(&kind) => {
                  inp.take();
                }
                _ => break,
              }
            }
          }
        }
      }
    }
  }

  Ok(Spanned::new(inp.since(start), items))
}
