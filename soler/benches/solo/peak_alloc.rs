//! Peak live bytes per workload at two sizes (`lo` and `hi = 2 * lo`).
//!
//! Usage:
//! - `cargo bench -p soler --bench peak_alloc`
//! - `cargo bench -p soler --bench peak_alloc -- --json out.json`

#[path = "../support/counting.rs"]
mod counting;

mod perf;

use counting::peak_bytes;
use perf::{Reading, WORKLOADS};

fn main() {
  let args: Vec<String> = std::env::args().skip(1).collect();
  let destination = perf::json_destination(&args);

  perf::warm_up();
  let _ = peak_bytes(|| {});

  let readings: Vec<Reading> = WORKLOADS
    .iter()
    .map(|workload| {
      perf::assert_doubling(workload);
      let lo = measure(workload.run, workload.lo);
      let hi = measure(workload.run, workload.hi);
      Reading {
        name: workload.name,
        family: workload.family,
        lo_size: workload.lo,
        hi_size: workload.hi,
        lo: lo as f64,
        hi: hi as f64,
      }
    })
    .collect();

  perf::print_table("bytes", &readings);

  if let Some(path) = destination {
    let json = perf::emit_json("peak_alloc", "bytes", 1, &readings);
    std::fs::write(&path, json).unwrap_or_else(|error| panic!("cannot write {path}: {error}"));
    println!("peak_alloc: wrote {path}");
  }
}

fn measure(run: fn(usize, &mut perf::Region<'_>), size: usize) -> usize {
  let mut peak = 0usize;
  run(size, &mut |body: &mut dyn FnMut()| {
    peak = peak_bytes(body);
  });
  peak
}
