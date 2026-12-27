//! Usage: cargo run --release --bin ch13_server -- <input directory>

use grokking_concurrency_rust::ch13::protocol::ADDRESS;
use grokking_concurrency_rust::ch13::server::serve;
use grokking_concurrency_rust::ch13::wordcount_seq::text_files;
use std::path::Path;
use tokio::net::TcpListener;

#[tokio::main]
async fn main() -> std::io::Result<()> {
    let dir = std::env::args()
        .nth(1)
        .unwrap_or_else(|| "input_files".to_string());
    let files = text_files(Path::new(&dir))?;
    let listener = TcpListener::bind(ADDRESS).await?;
    println!("Serving {} files on {ADDRESS}", files.len());
    serve(listener, files).await?;
    println!("FINISHED.");
    Ok(())
}
