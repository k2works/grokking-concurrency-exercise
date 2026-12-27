package concurrency.ch13.mapreduce

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.Locale
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Using

type Occurrences = Map[String, Int]

object WordCountSeq:

  // Python's `\W+` keeps every numeric character, such as `¾`, inside a word.
  // `\W` of java.util.regex does not, even with UNICODE_CHARACTER_CLASS.
  private val NonWord = "[^\\p{L}\\p{N}_]+".r

  /** Count the words of all files, one file after another */
  def wordCount(files: Seq[Path]): Occurrences =
    sumCounts(files.iterator.flatMap(file => words(readLatin1(file))).map(_ -> 1))

  /** Add up the counts of each word without keeping all pairs in memory */
  def sumCounts(pairs: Iterator[(String, Int)]): Occurrences =
    val counts = mutable.HashMap.empty[String, Int]
    for (word, count) <- pairs do counts(word) = counts.getOrElse(word, 0) + count
    counts.toMap

  /** Split a text into lower-case words */
  def words(text: String): Array[String] =
    NonWord.split(text).filter(_.nonEmpty).map(_.toLowerCase(Locale.ROOT))

  def readLatin1(file: Path): String =
    Files.readString(file, StandardCharsets.ISO_8859_1)

  /** List the `.txt` files of a directory in name order */
  def textFiles(dir: Path): Vector[Path] =
    Using.resource(Files.list(dir)): paths =>
      paths.iterator.asScala.filter(_.toString.endsWith(".txt")).toVector.sorted

/** Usage: sbt "runMain concurrency.ch13.mapreduce.wordCountSeq <input directory>" */
@main def wordCountSeq(inputDir: String): Unit =
  val counts = WordCountSeq.wordCount(WordCountSeq.textFiles(Path.of(inputDir)))
  println(s"${counts.values.sum} words, ${counts.size} unique")
