//! Matrix multiplication, sequential and parallel.

use rayon::prelude::*;
use std::fmt;

pub type Row = Vec<i64>;
pub type Matrix = Vec<Row>;

/// The inner dimensions of the two matrices do not match.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DimensionError {
    pub a: (usize, usize),
    pub b: (usize, usize),
}

impl fmt::Display for DimensionError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "Invalid dimensions; Cannot multiply {}x{}*{}x{}",
            self.a.0, self.a.1, self.b.0, self.b.1
        )
    }
}

impl std::error::Error for DimensionError {}

/// Multiply two matrices one row after another.
pub fn multiply(a: &[Row], b: &[Row]) -> Result<Matrix, DimensionError> {
    check_dimensions(a, b)?;
    Ok(a.iter().map(|row| process_row(row, b)).collect())
}

/// Multiply two matrices, calculating each row of the result in parallel.
pub fn multiply_par(a: &[Row], b: &[Row]) -> Result<Matrix, DimensionError> {
    check_dimensions(a, b)?;
    Ok(a.par_iter().map(|row| process_row(row, b)).collect())
}

/// Calculate one row of the result.
fn process_row(row: &[i64], b: &[Row]) -> Row {
    let num_cols_b = b.first().map_or(0, Vec::len);
    let mut result = vec![0; num_cols_b];
    for j in 0..num_cols_b {
        for k in 0..row.len() {
            result[j] += row[k] * b[k][j];
        }
    }
    result
}

fn check_dimensions(a: &[Row], b: &[Row]) -> Result<(), DimensionError> {
    let shape = |m: &[Row]| (m.len(), m.first().map_or(0, Vec::len));
    let (a, b) = (shape(a), shape(b));
    if a.1 == b.0 {
        Ok(())
    } else {
        Err(DimensionError { a, b })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn multiplies_rectangular_matrices() {
        let a = vec![vec![1, 2, 3], vec![4, 5, 6]];
        let b = vec![vec![7, 8], vec![9, 10], vec![11, 12]];
        let expected = vec![vec![58, 64], vec![139, 154]];
        assert_eq!(multiply(&a, &b), Ok(expected.clone()));
        assert_eq!(multiply_par(&a, &b), Ok(expected));
    }

    #[test]
    fn rejects_mismatched_dimensions() {
        let a = vec![vec![1, 2, 3]];
        let b = vec![vec![1, 2], vec![3, 4]];
        let error = DimensionError {
            a: (1, 3),
            b: (2, 2),
        };
        assert_eq!(multiply(&a, &b), Err(error.clone()));
        assert_eq!(multiply_par(&a, &b), Err(error.clone()));
        assert_eq!(
            error.to_string(),
            "Invalid dimensions; Cannot multiply 1x3*2x2"
        );
    }

    #[test]
    fn parallel_result_equals_sequential_result() {
        let matrix = |seed: i64| -> Matrix {
            (0..40)
                .map(|i| (0..40).map(|j| (i * 31 + j * 17 + seed) % 11).collect())
                .collect()
        };
        let (a, b) = (matrix(3), matrix(7));
        assert_eq!(multiply(&a, &b), multiply_par(&a, &b));
    }
}
