//! Usage: cargo run --release --bin ch13_matmul_bench
//!
//! Prints the median of 5 runs after a warm-up run, as CSV.

use grokking_concurrency_rust::ch13::matmul::{
    multiply, multiply_par, DimensionError, Matrix, Row,
};
use std::hint::black_box;
use std::time::Instant;

const SIZES: [usize; 5] = [32, 64, 128, 256, 512];
const RUNS: usize = 5;

fn main() {
    println!("language,size,sequential_s,concurrent_s");
    for size in SIZES {
        let (a, b) = (matrix(size, 3), matrix(size, 7));
        println!(
            "rust,{size},{:.6},{:.6}",
            median_seconds(multiply, &a, &b),
            median_seconds(multiply_par, &a, &b)
        );
    }
}

type Multiply = fn(&[Row], &[Row]) -> Result<Matrix, DimensionError>;

fn median_seconds(multiply: Multiply, a: &Matrix, b: &Matrix) -> f64 {
    let run = || {
        let start = Instant::now();
        black_box(multiply(black_box(a), black_box(b))).expect("square matrices");
        start.elapsed().as_secs_f64()
    };
    run();
    let mut seconds: Vec<f64> = (0..RUNS).map(|_| run()).collect();
    seconds.sort_by(f64::total_cmp);
    seconds[RUNS / 2]
}

/// Values from 0 to 10. The formula is the same in all three languages.
fn matrix(size: usize, seed: usize) -> Matrix {
    let value = |i, j| ((i * 31 + j * 17 + seed) % 11) as i64;
    (0..size)
        .map(|i| (0..size).map(|j| value(i, j)).collect())
        .collect()
}
