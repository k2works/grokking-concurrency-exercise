package concurrency.ch13.mapreduce

import java.io.IOException
import java.net.Socket
import java.nio.file.{Files, Path}
import java.util.UUID
import scala.util.Using

/** The worker: runs map and reduce tasks for the server */
final class Worker(tempDir: Path, resultFile: Path):

  /** Execute the commands of the server until it says disconnect */
  def run(socket: Socket): Unit =
    Files.createDirectories(tempDir)
    Using.resource(socket): _ =>
      val connection = Connection(socket)
      connection.foreachFrame: frame =>
        execute(frame) match
          case Some(reply) =>
            connection.send(Protocol.encode(reply))
            true
          case None => false

  /** Run one command. None means that the server has no more tasks. */
  private def execute(frame: String): Option[Reply] =
    Protocol.decodeCommand(frame) match
      case Right(Command.MapTask(id, file)) => Some(handleMap(id, Path.of(file)))
      case Right(Command.ReduceTask(files)) => Some(handleReduce(files))
      case Right(Command.Disconnect)        => None
      case Left(error) => throw IOException(s"Unknown message received: ${error.frame}")

  private def handleMap(id: Int, file: Path): Reply =
    val results = Worker.combineFn(Worker.mapFn(WordCountSeq.readLatin1(file)))
    // Absolute, because the reduce task can run in another directory.
    val tempFile = tempDir.resolve(s"${UUID.randomUUID()}.json").toAbsolutePath
    Worker.writeOccurrences(tempFile, results)
    Reply.MapDone(id, tempFile.toString)

  private def handleReduce(files: MapResults): Reply =
    Worker.writeOccurrences(resultFile, Worker.reduceFn(files.values.map(Path.of(_))))
    Reply.ReduceDone(resultFile.toString)

object Worker:

  /** Map: emit a 1 for each occurrence of a word */
  def mapFn(text: String): Map[String, Seq[Int]] =
    WordCountSeq.words(text).toSeq.groupMap(identity)(_ => 1)

  /** Combine: add up the ones locally, so that less data goes to the reduce task */
  def combineFn(results: Map[String, Seq[Int]]): Occurrences =
    results.map((word, ones) => word -> ones.sum)

  /** Reduce: merge the intermediate files into one result */
  def reduceFn(files: Iterable[Path]): Occurrences =
    files.iterator.flatMap(readOccurrences).toSeq.groupMapReduce(_._1)(_._2)(_ + _)

  def readOccurrences(file: Path): Occurrences =
    upickle.default.read[Map[String, Int]](Files.readString(file))

  private def writeOccurrences(file: Path, results: Occurrences): Unit =
    Files.writeString(file, upickle.default.write(results))

/** Usage: sbt "runMain concurrency.ch13.mapreduce.wordCountWorker"
  *
  * Writes the `temp` directory and `result.json` to the current directory.
  */
@main def wordCountWorker(): Unit =
  Worker(Path.of("temp"), Path.of("result.json")).run(Socket(Protocol.Host, Protocol.Port))
