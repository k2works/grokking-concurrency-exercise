package concurrency.ch13.mapreduce

import scala.collection.mutable

enum State:
  case Start, Mapping, Reducing, Finished

/** The central scheduler: decides which task a worker gets next.
  *
  * It does no I/O, so it can be tested without a network. Worker threads share it, so every access
  * to its state is synchronized.
  */
final class Scheduler(files: Seq[String]):
  private var currentState = State.Start
  private val waiting = mutable.Queue.from(files.zipWithIndex)
  private val working = mutable.Set.empty[Int]
  private var mapResults: MapResults = Map.empty

  def state: State = synchronized(currentState)

  /** The next task for a worker that has nothing to do */
  def nextTask(): Command = synchronized:
    if currentState == State.Start then currentState = State.Mapping
    currentState match
      case State.Start | State.Mapping =>
        waiting.removeHeadOption() match
          case Some((file, id)) =>
            working += id
            Command.MapTask(id, file)
          // Another worker still maps. The last one gets the reduce task.
          case None if working.nonEmpty => Command.Disconnect
          case None =>
            currentState = State.Reducing
            Command.ReduceTask(mapResults)
      // There is only one reduce task, and it is already assigned.
      case State.Reducing | State.Finished => Command.Disconnect

  /** Record the intermediate file of a map task. Unknown ids are ignored. */
  def mapDone(id: Int, file: String): Unit = synchronized:
    if working.remove(id) then mapResults += id -> file

  def reduceDone(): Unit = synchronized:
    if currentState == State.Reducing then currentState = State.Finished
