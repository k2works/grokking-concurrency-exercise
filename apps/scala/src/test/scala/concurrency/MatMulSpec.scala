package concurrency

import concurrency.ch13.matmul.{DimensionError, MatMul, Matrix}
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class MatMulSpec extends AnyFunSuite with Matchers:

  private def matrix(rows: List[Long]*): Matrix =
    IArray.from(rows.map(row => IArray.from(row)))

  // Arrays compare by reference, so compare the values as lists.
  private def values(result: Either[DimensionError, Matrix]): Either[DimensionError, List[List[Long]]] =
    result.map(_.toList.map(_.toList))

  test("multiply should calculate the product of rectangular matrices"):
    val a = matrix(List(1, 2, 3), List(4, 5, 6))
    val b = matrix(List(7, 8), List(9, 10), List(11, 12))
    val expected = Right(List(List(58L, 64L), List(139L, 154L)))
    values(MatMul.multiply(a, b)) shouldBe expected
    values(MatMul.multiplyPar(a, b)) shouldBe expected

  test("multiply should reject mismatched dimensions"):
    val a = matrix(List(1, 2, 3))
    val b = matrix(List(1, 2), List(3, 4))
    val error = DimensionError((1, 3), (2, 2))
    values(MatMul.multiply(a, b)) shouldBe Left(error)
    values(MatMul.multiplyPar(a, b)) shouldBe Left(error)
    error.message shouldBe "Invalid dimensions; Cannot multiply 1x3*2x2"

  test("multiplyPar should return the same result as multiply"):
    def sample(seed: Int): Matrix =
      IArray.tabulate(40)(i => IArray.tabulate(40)(j => ((i * 31 + j * 17 + seed) % 11).toLong))
    values(MatMul.multiplyPar(sample(3), sample(7))) shouldBe values(MatMul.multiply(sample(3), sample(7)))
