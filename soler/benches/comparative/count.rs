//! Competitor instruction-count and wall-clock benchmark binary for `al8n/soler`.
//!
//! Driven by `ci/perf/comparative.py`:
//! - `--list`: prints `<parser>@<text> <class> <iterations> <bytes>` for each accepted pair.
//! - `--only <row> --size lo --iterations <n>`: runs `<row>` `n` times untimed for callgrind
//!   (`(Ir(3n) - Ir(n)) / 2n`), printing `<row> lo <n>`.
//! - `--time --rounds <r>`: interleaves all pairs across `r` rounds and prints
//!   `<row> <q1> <median> <q3>` in nanoseconds per parse.

use std::{
  hint::black_box,
  time::{Duration, Instant},
};

mod parsers;

use parsers::{Subject, Text, row_name, rows};

/// Target duration of one timed batch.
const BATCH: Duration = Duration::from_millis(10);

fn main() {
  let args: Vec<String> = std::env::args().skip(1).collect();
  let value = |flag: &str| {
    args
      .iter()
      .position(|arg| arg == flag)
      .and_then(|at| args.get(at + 1))
  };
  if args.iter().any(|arg| arg == "--list") {
    list();
  } else if let Some(row) = value("--only") {
    let iterations = value("--iterations")
      .and_then(|n| n.parse().ok())
      .expect("--only needs --iterations <n>");
    count(row, iterations);
  } else {
    time(value("--rounds").and_then(|r| r.parse().ok()).unwrap_or(11));
  }
}

/// Iteration baseline scaled inversely with input byte length.
fn iterations(bytes: usize) -> u64 {
  match bytes {
    1_000_000.. => 1,
    100_000.. => 2,
    10_000.. => 5,
    _ => 20,
  }
}

fn accepted() -> impl Iterator<Item = (&'static str, &'static Subject, &'static Text)> {
  rows()
    .filter(|(_, subject, text)| (subject.check)(text.source).is_ok())
    .map(|(class, subject, text)| (class.name, subject, text))
}

fn list() {
  for (class, subject, text) in accepted() {
    println!(
      "{} {class} {} {}",
      row_name(subject, text),
      iterations(text.source.len()),
      text.source.len()
    );
  }
}

fn count(row: &str, iterations: u64) {
  let (_, subject, text) = rows()
    .find(|(_, subject, text)| row_name(subject, text) == row)
    .unwrap_or_else(|| panic!("no row is named `{row}`"));
  for _ in 0..iterations {
    assert!((subject.parse)(black_box(text.source)), "{row} was refused");
  }
  println!("{row} lo {iterations}");
}

fn time(rounds: usize) {
  let rounds = rounds.max(1);
  let pairs: Vec<_> = accepted()
    .map(|(_, subject, text)| {
      let probe = Instant::now();
      black_box((subject.parse)(black_box(text.source)));
      let single = probe.elapsed().as_nanos().max(1);
      let batch = (BATCH.as_nanos() / single).clamp(1, 100_000) as u32;
      (subject, text, batch)
    })
    .collect();

  let mut samples = vec![Vec::with_capacity(rounds); pairs.len()];
  for round in 0..rounds {
    for step in 0..pairs.len() {
      let at = (step + round * pairs.len() / rounds.max(1)) % pairs.len();
      let (subject, text, batch) = pairs[at];
      let started = Instant::now();
      for _ in 0..batch {
        black_box((subject.parse)(black_box(text.source)));
      }
      samples[at].push(started.elapsed().as_nanos() as f64 / f64::from(batch));
    }
  }

  for ((subject, text, _), mut taken) in pairs.into_iter().zip(samples) {
    taken.sort_by(f64::total_cmp);
    let quantile = |quarter: usize| taken[(taken.len() - 1) * quarter / 4];
    println!(
      "{} {:.1} {:.1} {:.1}",
      row_name(subject, text),
      quantile(1),
      quantile(2),
      quantile(3)
    );
  }
}
