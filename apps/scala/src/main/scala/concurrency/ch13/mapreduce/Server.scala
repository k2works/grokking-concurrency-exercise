package concurrency.ch13.mapreduce

import java.io.IOException
import java.net.{InetAddress, ServerSocket, Socket, SocketException}
import java.nio.file.Path
import scala.annotation.tailrec
import scala.concurrent.duration.Duration
import scala.concurrent.{blocking, Await, ExecutionContext, Future}
import scala.util.Using

/** The server: hands the tasks of the scheduler to the connected workers */
object Server:

  /** Serve workers until the reduce task is done.
    *
    * A task of a worker that fails is not assigned again, as in the Python version, so the server
    * then keeps waiting.
    */
  def serve(listener: ServerSocket, files: Seq[String])(using ExecutionContext): Unit =
    val scheduler = Scheduler(files)

    // Closing the listener ends the loop, because accept() then throws.
    @tailrec
    def acceptWorkers(workers: List[Future[Unit]]): List[Future[Unit]] =
      val connection =
        try Some(listener.accept())
        catch case _: SocketException if listener.isClosed => None
      connection match
        case None => workers
        case Some(socket) =>
          val worker = Future(blocking(handleWorker(socket, scheduler))).recover:
            case error: IOException => Console.err.println(s"Lost a worker: ${error.getMessage}")
          worker.foreach(_ => if scheduler.state == State.Finished then listener.close())
          acceptWorkers(worker :: workers)

    // The other workers may still be reading their disconnect command.
    Await.result(Future.sequence(acceptWorkers(Nil)), Duration.Inf)

  /** Give tasks to one worker until it disconnects */
  private def handleWorker(socket: Socket, scheduler: Scheduler): Unit =
    Using.resource(socket): _ =>
      val connection = Connection(socket)
      connection.send(Protocol.encode(scheduler.nextTask()))
      connection.foreachFrame: frame =>
        Protocol.decodeReply(frame) match
          case Right(Reply.MapDone(id, file)) => scheduler.mapDone(id, file)
          case Right(Reply.ReduceDone(_))     => scheduler.reduceDone()
          case Left(error) => throw IOException(s"Unknown message received: ${error.frame}")
        connection.send(Protocol.encode(scheduler.nextTask()))
        true

/** Sends and receives whole messages over a socket */
private[mapreduce] final class Connection(socket: Socket):
  private val frames = FrameBuffer()

  def send(message: Array[Byte]): Unit =
    socket.getOutputStream.write(message)

  /** Handle messages until the peer closes the connection or `handle` returns false */
  @tailrec
  def foreachFrame(handle: String => Boolean): Unit =
    frames.nextFrame() match
      case Some(frame) => if handle(frame) then foreachFrame(handle)
      case None =>
        val chunk = new Array[Byte](4096)
        val received = socket.getInputStream.read(chunk)
        if received >= 0 then
          frames.push(chunk.take(received))
          foreachFrame(handle)

/** Usage: sbt "runMain concurrency.ch13.mapreduce.wordCountServer <input directory>" */
@main def wordCountServer(inputDir: String): Unit =
  import ExecutionContext.Implicits.global
  val files = WordCountSeq.textFiles(Path.of(inputDir)).map(_.toAbsolutePath.toString)
  Using.resource(ServerSocket(Protocol.Port, 50, InetAddress.getByName(Protocol.Host))): listener =>
    println(s"Serving ${files.size} files on ${Protocol.Host}:${Protocol.Port}")
    Server.serve(listener, files)
  println("FINISHED.")
