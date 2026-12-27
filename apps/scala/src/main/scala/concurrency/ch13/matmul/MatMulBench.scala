package concurrency.ch13.matmul

import java.util.Locale

/** Usage: sbt "runMain concurrency.ch13.matmul.matMulBench"
  *
  * Prints the median of 5 runs after warming up the JIT compiler, as CSV.
  */
@main def matMulBench(): Unit =
  val sizes = List(32, 64, 128, 256, 512)
  println("language,size,sequential_s,concurrent_s")
  for size <- sizes do
    val (a, b) = (matrix(size, 3), matrix(size, 7))
    val sequential = medianSeconds(MatMul.multiply(a, b))
    val concurrent = medianSeconds(MatMul.multiplyPar(a, b))
    println("scala,%d,%.6f,%.6f".formatLocal(Locale.ROOT, size, sequential, concurrent))

private def medianSeconds(multiply: => Either[DimensionError, Matrix]): Double =
  val runs = 5
  val warmUpNanos = 1_000_000_000L

  def run(): Double =
    val start = System.nanoTime()
    multiply.fold(error => sys.error(error.message), identity)
    (System.nanoTime() - start) / 1e9

  val start = System.nanoTime()
  while
    run()
    System.nanoTime() - start < warmUpNanos
  do ()
  List.fill(runs)(run()).sorted.apply(runs / 2)

/** Values from 0 to 10. The formula is the same in all three languages. */
private def matrix(size: Int, seed: Int): Matrix =
  IArray.tabulate(size)(i => IArray.tabulate(size)(j => ((i * 31 + j * 17 + seed) % 11).toLong))
