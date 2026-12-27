---
title: Part II - 行列の乗算
description: 行列乗算の並列化を Python・Scala・Rust で比較する
published: true
date: 2026-12-27T07:00:00.000Z
tags: concurrency, matrix, multiprocessing, rayon, parallel-collections
editor: markdown
dateCreated: 2026-12-27T07:00:00.000Z
---

# Part II: 行列の乗算

## 概要

本章では、行列の乗算に Foster の方法論を適用し、3 言語で実装します。同じ「行ごとの並列化」でも、行列をタスクにどう渡すかが言語によって異なります。

---

## 問題

n×k の行列 A と k×m の行列 B の積 C は、n×m の行列です。C の i 行 j 列は、A の i 行と B の j 列の、対応する要素の積の合計です。

```
c[2][3] = a[2][1] × b[1][3] + a[2][2] × b[2][3]
```

A の列数と B の行数が異なる場合、積は計算できません。

---

## 設計

### 1. 分割

C の各要素は、他の要素に関係なく計算できます。1 要素を 1 タスクとすると、タスクは n×m 個です。

### 2. 通信

1 要素の計算には、A の 1 行と B の 1 列が必要です。A と B は読むだけで、書き込む先はタスクごとに別です。そのため、行列を共有してもロックはいりません。

### 3. 凝集化

n×m 個のタスクは細かすぎます。1 要素の計算より、タスクを渡す手間のほうが大きくなるためです。C の 1 行分をまとめ、n 個のタスクにします。

```mermaid
flowchart LR
    subgraph F[分割: 1 要素 = 1 タスク]
        e1[c11] ~~~ e4[c21]
        e2[c12] ~~~ e5[c22]
        e3[c13] ~~~ e6[c23]
    end
    subgraph G[凝集化: 1 行 = 1 タスク]
        r1["行 1: c11 c12 c13"]
        r2["行 2: c21 c22 c23"]
        r1 ~~~ r2
    end
    F --> G
```

### 4. マッピング

どの行をどのコアで計算しても結果は同じなので、割り当てはプールに任せます。

---

## 実装

### 逐次処理版

比較の基準となる、3 重ループの実装です。

**Python**

```python
def matrix_multiply(matrix_a: Matrix, matrix_b: Matrix) -> Matrix:
    """ Multiply two matrices as a sequential calculation """
    num_rows_a = len(matrix_a)
    num_cols_a = len(matrix_a[0])
    num_rows_b = len(matrix_b)
    num_cols_b = len(matrix_b[0])
    if num_cols_a != num_rows_b:
        raise ArithmeticError(
            f"Invalid dimensions; Cannot multiply "
            f"{num_rows_a}x{num_cols_a}*{num_rows_b}x{num_cols_b}"
        )
    solution_matrix = [[0] * num_cols_b for _ in range(num_rows_a)]
    for i in range(num_rows_a):         # for each row in matrix_a
        for j in range(num_cols_b):     # for each col in matrix_b
            for k in range(num_cols_a):  # for each col in matrix a
                solution_matrix[i][j] += matrix_a[i][k] * matrix_b[k][j]
    return solution_matrix
```

Scala と Rust では、1 行を計算する関数を逐次版と並行版で共有します。

**Scala**

```scala
/** Multiply two matrices one row after another */
def multiply(a: Matrix, b: Matrix): Either[DimensionError, Matrix] =
  checkDimensions(a, b).map(_ => a.map(row => processRow(row, b)))

/** Calculate one row of the result */
private def processRow(row: Row, b: Matrix): Row =
  val numColsB = numCols(b)
  val result = new Array[Long](numColsB)
  var j = 0
  while j < numColsB do
    var k = 0
    while k < row.length do
      result(j) += row(k) * b(k)(j)
      k += 1
    j += 1
  IArray.unsafeFromArray(result)
```

**Rust**

```rust
/// Multiply two matrices one row after another.
pub fn multiply(a: &[Row], b: &[Row]) -> Result<Matrix, DimensionError> {
    check_dimensions(a, b)?;
    Ok(a.iter().map(|row| process_row(row, b)).collect())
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
```

### 並行処理版

**Python**: プロセスプールを使います。CPython の通常版には GIL（一度に 1 つのスレッドだけが Python コードを実行する仕組み）があり、スレッドを増やしても計算は速くならないためです。

```python
    pool = Pool()
    results = pool.map(
        process_column,
        [(matrix_a, matrix_b, i) for i in range(num_rows_a)])
    pool.close()
    pool.join()
    return results


def process_column(args: tuple) -> Column:
    """ Creates 1 column of the solution_matrix """
    matrix_a, matrix_b, row_idx = args
    num_cols_a = len(matrix_a[0])
    num_cols_b = len(matrix_b[0])

    result_col = [0] * num_cols_b
    for j in range(num_cols_b):  # for each col in matrix_b
        for k in range(num_cols_a):  # for each col in matrix a
            result_col[j] += matrix_a[row_idx][k] * matrix_b[k][j]
    return result_col
```

関数名は `process_column` ですが、計算しているのは結果の 1 **行**です。

**Scala**: 並列コレクションを使います。行番号の範囲に `.par` を付けるだけです。

```scala
/** Multiply two matrices, calculating each row of the result in parallel */
def multiplyPar(a: Matrix, b: Matrix): Either[DimensionError, Matrix] =
  checkDimensions(a, b).map: _ =>
    IArray.from(a.indices.par.map(i => processRow(a(i), b)).seq)
```

**Rust**: Rayon を使います。逐次版との違いは、`iter` が `par_iter` になる点だけです。

```rust
/// Multiply two matrices, calculating each row of the result in parallel.
pub fn multiply_par(a: &[Row], b: &[Row]) -> Result<Matrix, DimensionError> {
    check_dimensions(a, b)?;
    Ok(a.par_iter().map(|row| process_row(row, b)).collect())
}
```

---

## 3 言語の比較

| 観点 | Python | Scala | Rust |
|------|--------|-------|------|
| 並行処理の単位 | プロセス | スレッド | スレッド |
| 行列の渡し方 | プロセスへコピー | 参照を共有 | 参照を共有 |
| 変更できない保証 | コピーなので元の行列に影響しない | `IArray`（不変配列） | `&` 参照（借用中は変更できない） |
| 次元の不一致 | 例外 `ArithmeticError` | `Either` の `Left` | `Result` の `Err` |

通信のステップで決めた「行列は読むだけ」という約束を、Scala は不変の型で、Rust は借用の規則で表しています。どちらも、約束を破るコードはコンパイルできません。Python はコピーで分離するため安全ですが、行ごとに行列 A と B の全体を渡すコストがかかります。

---

## 計測結果

4 コア（Intel Xeon 2.30GHz）で、ウォームアップ後に 5 回計測した中央値です。単位はミリ秒です。

| 一辺 | Python 逐次 | Python 並行 | 倍率 | Scala 逐次 | Scala 並行 | 倍率 | Rust 逐次 | Rust 並行 | 倍率 |
|-----:|-----:|-----:|-----:|-----:|-----:|-----:|-----:|-----:|-----:|
| 32 | 2.1 | 6.4 | 0.33 | 0.03 | 0.09 | 0.31 | 0.03 | 0.06 | 0.64 |
| 64 | 11.4 | 12.6 | 0.91 | 0.12 | 0.13 | 0.95 | 0.31 | 0.17 | 1.88 |
| 128 | 145 | 48.5 | 2.98 | 1.1 | 0.78 | 1.46 | 3.0 | 0.94 | 3.14 |
| 256 | 714 | 291 | 2.45 | 11.4 | 5.9 | 1.93 | 25.5 | 6.7 | 3.83 |
| 512 | 6,686 | 1,685 | 3.97 | 227 | 72.3 | 3.14 | 225 | 58.0 | 3.88 |

「倍率」は逐次 ÷ 並行で、1 を超えると並行版のほうが速いことを示します。

### 読み取れること

- **小さい行列では並行版が遅い**。並行版が逐次版を上回るのは、Rust が一辺 64、Python と Scala が 128 からです。タスクを渡すコストが、計算の短縮分を上回るためです。
- **損益分岐点は、計算の速さと渡すコストの両方で決まる**。Python は計算に時間がかかるので、プロセスへのコピーという大きなコストがあっても 128 で元が取れます。
- **大きい行列では、どの言語も 4 コアで 3 倍以上になる**。行ごとの計算が独立しているためです。
- **並列化の倍率と、実際の速さは別の指標**。一辺 512 の倍率は Python が最も高い一方、処理時間は Rust の約 29 倍です。Rust の逐次版は、Python の並行版より速く終わります。

整数の 3 重ループで条件を揃えた比較です。実務で行列を計算するなら、どの言語でも専用の数値計算ライブラリを使ってください。

---

## まとめ

- 結果の各要素が独立しているので、行列の乗算は並列化しやすい。
- 1 要素ではなく 1 行を単位にまとめ、タスクを渡すコストを抑える。
- 並列化の前に、問題の大きさがコストに見合うかを計測する。

次の [Part III](part-3.md) では、プロセス間の通信とスケジューリングが必要な問題を扱います。

---

## 参考コード

- [apps/python/Chapter 13/matmul](https://github.com/k2works/grokking-concurrency-exercise/tree/main/apps/python/Chapter%2013/matmul)
- [apps/scala の matmul](https://github.com/k2works/grokking-concurrency-exercise/tree/main/apps/scala/src/main/scala/concurrency/ch13/matmul)
- [apps/rust の matmul.rs](https://github.com/k2works/grokking-concurrency-exercise/blob/main/apps/rust/src/ch13/matmul.rs)

---

## 参考資料

- 『なっとく!並行処理プログラミング』13.3
- [Python multiprocessing](https://docs.python.org/3/library/multiprocessing.html)
- [Scala Parallel Collections](https://docs.scala-lang.org/overviews/parallel-collections/overview.html)
- [Rayon](https://docs.rs/rayon/)
