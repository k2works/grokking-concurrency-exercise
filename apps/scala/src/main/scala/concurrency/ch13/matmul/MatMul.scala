package concurrency.ch13.matmul

import scala.collection.parallel.CollectionConverters.*

type Row = IArray[Long]
type Matrix = IArray[Row]

/** The inner dimensions of the two matrices do not match. */
final case class DimensionError(a: (Int, Int), b: (Int, Int)):
  def message: String =
    s"Invalid dimensions; Cannot multiply ${a._1}x${a._2}*${b._1}x${b._2}"

object MatMul:

  /** Multiply two matrices one row after another */
  def multiply(a: Matrix, b: Matrix): Either[DimensionError, Matrix] =
    checkDimensions(a, b).map(_ => a.map(row => processRow(row, b)))

  /** Multiply two matrices, calculating each row of the result in parallel */
  def multiplyPar(a: Matrix, b: Matrix): Either[DimensionError, Matrix] =
    checkDimensions(a, b).map: _ =>
      IArray.from(a.indices.par.map(i => processRow(a(i), b)).seq)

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

  private def checkDimensions(a: Matrix, b: Matrix): Either[DimensionError, Unit] =
    Either.cond(
      numCols(a) == b.length,
      (),
      DimensionError((a.length, numCols(a)), (b.length, numCols(b)))
    )

  private def numCols(matrix: Matrix): Int =
    if matrix.isEmpty then 0 else matrix(0).length
