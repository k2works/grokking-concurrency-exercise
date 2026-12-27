package concurrency.ch13.mapreduce

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.util.Using

type Occurrences = Map[String, Int]

object WordCountSeq:

  // Python's `\W+` keeps every numeric character, such as `¾`, inside a word.
  // `\W` of java.util.regex does not, even with UNICODE_CHARACTER_CLASS.
  private val NonWord = "[^\\p{L}\\p{N}_]+".r

  /** Count the words of all files, one file after another */
  def wordCount(files: Seq[Path]): Occurrences =
    files.iterator.flatMap(file => words(readLatin1(file))).toSeq.groupMapReduce(identity)(_ => 1)(_ + _)

  /** Split a text into lower-case words */
  def words(text: String): Array[String] =
    NonWord.split(text).filter(_.nonEmpty).map(_.toLowerCase(Locale.ROOT))

  def readLatin1(file: Path): String =
    Files.readString(file, StandardCharsets.ISO_8859_1)

  /** List the `.txt` files of a directory in name order */
  def textFiles(dir: Path): Vector[Path] =
    Using.resource(Files.list(dir)): paths =>
      paths.iterator.asScala.filter(_.toString.endsWith(".txt")).toVector.sorted
