//! Usage: cargo run --release --bin ch13_worker
//!
//! Writes `temp/*.json` and `result.json` to the current directory.

use grokking_concurrency_rust::ch13::protocol::ADDRESS;
use grokking_concurrency_rust::ch13::worker::Worker;
use std::net::TcpStream;

fn main() -> std::io::Result<()> {
    let worker = Worker::new("temp".into(), "result.json".into());
    worker.run(TcpStream::connect(ADDRESS)?)
}
