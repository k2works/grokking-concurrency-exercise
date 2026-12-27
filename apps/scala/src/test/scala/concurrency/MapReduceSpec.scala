package concurrency

import concurrency.ch13.mapreduce.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import java.net.{InetAddress, ServerSocket, Socket}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.concurrent.duration.*
import scala.concurrent.{blocking, Await, ExecutionContext, Future}

class MapReduceSpec extends AnyFunSuite with Matchers:

  import ExecutionContext.Implicits.global

  /** The book's sample files, shared with the Python version */
  private lazy val sampleFiles =
    WordCountSeq.textFiles(Path.of("../python/Chapter 13/wordcount/input_files"))

  /** Compare with the result of the Python version for the sample files */
  private def assertMatchesPython(counts: Occurrences): Unit =
    counts.size shouldBe 25146
    counts.values.sum shouldBe 541818
    counts("the") shouldBe 21877
    counts("of") shouldBe 14271
    counts("to") shouldBe 12158

  private def text(bytes: Array[Byte]): String = new String(bytes, UTF_8)

  private def frame(bytes: Array[Byte]): String =
    val buffer = FrameBuffer()
    buffer.push(bytes)
    buffer.nextFrame().get

  // Sequential version

  test("words should split like Python"):
    WordCountSeq.words("99 Little_bugs, in THE\u00a0code... â¾x").toList shouldBe
      List("99", "little_bugs", "in", "the", "code", "â¾x")

  test("wordCount should count the sample files like Python"):
    assertMatchesPython(WordCountSeq.wordCount(sampleFiles))

  // Protocol

  test("encode should use the wire format of the Python version"):
    text(Protocol.encode(Command.MapTask(0, "a.txt"))) shouldBe """map:[0,"a.txt"]EOF"""
    text(Protocol.encode(Command.ReduceTask(Map(0 -> "x.json")))) shouldBe """reduce:{"0":"x.json"}EOF"""
    text(Protocol.encode(Command.Disconnect)) shouldBe "disconnectEOF"
    text(Protocol.encode(Reply.ReduceDone("result.json"))) shouldBe """reducedone:["0","result.json"]EOF"""

  test("decode should restore what encode wrote"):
    for command <- List(
        Command.MapTask(1, "é.txt"),
        Command.ReduceTask(Map(0 -> "x", 12 -> "y")),
        Command.ReduceTask(Map.empty),
        Command.Disconnect
      )
    do Protocol.decodeCommand(frame(Protocol.encode(command))) shouldBe Right(command)
    for reply <- List(Reply.MapDone(3, "x.json"), Reply.ReduceDone("result.json"))
    do Protocol.decodeReply(frame(Protocol.encode(reply))) shouldBe Right(reply)

  test("decode should reject unknown messages"):
    for frame <- List("dance", "map:[", """map:["x", 1]""", "map") do
      Protocol.decodeCommand(frame) shouldBe Left(ProtocolError(frame))
      Protocol.decodeReply(frame) shouldBe Left(ProtocolError(frame))

  test("FrameBuffer should join a message that arrives byte by byte"):
    val buffer = FrameBuffer()
    val message = Protocol.encode(Command.MapTask(1, "é.txt"))
    for byte <- message.init do
      buffer.push(Array(byte))
      buffer.nextFrame() shouldBe None
    buffer.push(Array(message.last))
    buffer.nextFrame().map(Protocol.decodeCommand) shouldBe Some(Right(Command.MapTask(1, "é.txt")))

  test("FrameBuffer should separate messages that arrive together"):
    val buffer = FrameBuffer()
    buffer.push(Protocol.encode(Command.MapTask(1, "a")) ++ Protocol.encode(Command.Disconnect))
    buffer.nextFrame() shouldBe Some("""map:[1,"a"]""")
    buffer.nextFrame() shouldBe Some("disconnect")
    buffer.nextFrame() shouldBe None

  // Scheduler

  test("Scheduler should walk through all states"):
    val scheduler = Scheduler(List("a", "b"))
    scheduler.state shouldBe State.Start
    scheduler.nextTask() shouldBe Command.MapTask(0, "a")
    scheduler.state shouldBe State.Mapping
    scheduler.nextTask() shouldBe Command.MapTask(1, "b")

    scheduler.mapDone(1, "b.json")
    scheduler.nextTask() shouldBe Command.Disconnect
    scheduler.state shouldBe State.Mapping

    scheduler.mapDone(0, "a.json")
    scheduler.nextTask() shouldBe Command.ReduceTask(Map(0 -> "a.json", 1 -> "b.json"))
    scheduler.state shouldBe State.Reducing

    scheduler.reduceDone()
    scheduler.state shouldBe State.Finished
    scheduler.nextTask() shouldBe Command.Disconnect

  test("Scheduler should assign the reduce task only once"):
    val scheduler = Scheduler(Nil)
    scheduler.nextTask() shouldBe Command.ReduceTask(Map.empty)
    scheduler.nextTask() shouldBe Command.Disconnect

  test("Scheduler should ignore results that were not asked for"):
    val scheduler = Scheduler(List("a"))
    scheduler.nextTask()
    scheduler.mapDone(9, "x.json")
    scheduler.reduceDone()
    scheduler.state shouldBe State.Mapping
    scheduler.nextTask() shouldBe Command.Disconnect

  // Worker

  test("mapFn and combineFn should count the words of one text"):
    val mapped = Worker.mapFn("99 little bugs in the code, 127 LITTLE bugs")
    mapped("little") shouldBe List(1, 1)
    val combined = Worker.combineFn(mapped)
    combined("little") shouldBe 2
    combined("bugs") shouldBe 2
    combined("code") shouldBe 1
    combined.size shouldBe 7

  test("three workers should count like the sequential version"):
    val dir = Files.createTempDirectory("ch13-scala")
    val resultFile = dir.resolve("result.json")
    val listener = ServerSocket(0, 50, InetAddress.getLoopbackAddress)

    // Connected before the server starts, so that no worker comes too late.
    val workers = List.fill(3)(Socket(listener.getInetAddress, listener.getLocalPort)).map: socket =>
      Future(blocking(Worker(dir.resolve("temp"), resultFile).run(socket)))
    val server = Future(blocking(Server.serve(listener, sampleFiles.map(_.toString))))
    Await.result(Future.sequence(server :: workers), 60.seconds)

    val counts = Worker.readOccurrences(resultFile)
    assertMatchesPython(counts)
    counts shouldBe WordCountSeq.wordCount(sampleFiles)
