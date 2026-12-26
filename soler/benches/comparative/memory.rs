//! Competitor peak-memory, allocation-count, and structural-parity benchmark binary.
//!
//! Separate from `comparative_count` so the counting `#[global_allocator]` never perturbs
//! instruction counts or wall-clock timings. Prints one tab-separated record per pair:
//! - `row\t<class>\t<parser>\t<text>\t<bytes>\t<items>\t<members or ->\t<peak>\t<allocations>`
//! - `refused\t<class>\t<parser>\t<text>\t<why>`

use std::hint::black_box;

#[path = "../support/counting.rs"]
mod counting;

mod parsers;

use parsers::rows;

fn main() {
  for (class, subject, text) in rows() {
    match (subject.check)(text.source) {
      Ok(counts) => {
        let parse = || {
          black_box((subject.parse)(black_box(text.source)));
        };
        let peak = counting::peak_bytes(parse);
        let allocations = counting::allocations(parse);
        let members = counts
          .members
          .map_or_else(|| "-".to_owned(), |members| members.to_string());
        println!(
          "row\t{}\t{}\t{}\t{}\t{}\t{members}\t{peak}\t{allocations}",
          class.name,
          subject.name,
          text.name,
          text.source.len(),
          counts.items,
        );
      }
      Err(why) => {
        let why: String = why.split_whitespace().collect::<Vec<_>>().join(" ");
        let why: String = why.chars().take(160).collect();
        println!(
          "refused\t{}\t{}\t{}\t{why}",
          class.name, subject.name, text.name
        );
      }
    }
  }
}
