package concurrency.ch13.mapreduce

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Try

/** Intermediate files by the id of the input file they were made from */
type MapResults = Map[Int, String]

/** Sent by the server */
enum Command:
  case MapTask(id: Int, file: String)
  case ReduceTask(files: MapResults)
  case Disconnect

/** Sent by a worker */
enum Reply:
  case MapDone(id: Int, file: String)
  case ReduceDone(file: String)

/** A message that does not follow the protocol */
final case class ProtocolError(frame: String)

/** Messages between the server and the workers.
  *
  * The wire format is the one of the Python version: `command:json` or `command`, followed by
  * `EOF`. A file path that contains `EOF` is therefore not supported.
  */
object Protocol:

  val Host = "127.0.0.1"
  val Port = 12345
  private[mapreduce] val EndMessage = "EOF".getBytes(UTF_8)

  def encode(command: Command): Array[Byte] = command match
    case Command.MapTask(id, file) => message("map", Some(ujson.Arr(id, file)))
    case Command.ReduceTask(files) =>
      message("reduce", Some(ujson.Obj.from(files.toSeq.sorted.map((id, file) => id.toString -> ujson.Str(file)))))
    case Command.Disconnect => message("disconnect", None)

  def encode(reply: Reply): Array[Byte] = reply match
    case Reply.MapDone(id, file)  => message("mapdone", Some(ujson.Arr(id, file)))
    case Reply.ReduceDone(file) => message("reducedone", Some(ujson.Arr("0", file)))

  def decodeCommand(frame: String): Either[ProtocolError, Command] =
    decode(frame):
      case ("map", Some(data)) => Command.MapTask(data(0).num.toInt, data(1).str)
      case ("reduce", Some(data)) =>
        Command.ReduceTask(data.obj.map((id, file) => id.toInt -> file.str).toMap)
      case ("disconnect", None) => Command.Disconnect

  def decodeReply(frame: String): Either[ProtocolError, Reply] =
    decode(frame):
      case ("mapdone", Some(data))    => Reply.MapDone(data(0).num.toInt, data(1).str)
      case ("reducedone", Some(data)) => Reply.ReduceDone(data(1).str)

  private def message(command: String, data: Option[ujson.Value]): Array[Byte] =
    val text = command + data.fold("")(value => ":" + ujson.write(value))
    text.getBytes(UTF_8) ++ EndMessage

  private def decode[A](frame: String)(
      read: PartialFunction[(String, Option[ujson.Value]), A]
  ): Either[ProtocolError, A] =
    Try:
      val message = frame.split(":", 2) match
        case Array(command, data) => (command, Some(ujson.read(data)))
        case _                    => (frame, None)
      read.lift(message)
    .toOption.flatten.toRight(ProtocolError(frame))

/** Collects received bytes and cuts them into messages.
  *
  * TCP is a byte stream: one read can return a part of a message or several messages at once. Used
  * by a single thread.
  */
final class FrameBuffer:
  private var bytes = Array.emptyByteArray

  def push(received: Array[Byte]): Unit =
    bytes = bytes ++ received

  /** Remove the next complete message, without its end marker */
  def nextFrame(): Option[String] =
    bytes.indexOfSlice(Protocol.EndMessage) match
      case -1 => None
      case end =>
        val frame = new String(bytes, 0, end, UTF_8)
        bytes = bytes.drop(end + Protocol.EndMessage.length)
        Some(frame)
