//! Usage: cargo run --release --bin ch13_wordcount_seq -- <input directory>

use grokking_concurrency_rust::ch13::wordcount_seq::{text_files, word_count};
use std::path::Path;

fn main() -> std::io::Result<()> {
    let dir = std::env::args()
        .nth(1)
        .unwrap_or_else(|| "input_files".to_string());
    let counts = word_count(&text_files(Path::new(&dir))?)?;
    println!(
        "{} words, {} unique",
        counts.values().sum::<usize>(),
        counts.len()
    );
    Ok(())
}
