package de.dnpm.dip.similarity.dip


import de.dnpm.dip.model.{
  PatientRecord,
  Snapshot
}
import de.dnpm.dip.similarity.core.{
  CohortSource,
  Scoring
}
import de.dnpm.dip.util.Logging
import scala.concurrent.ExecutionContext
import scala.util.{
  Failure,
  Success,
  Try
}
import scala.util.control.NonFatal


/** Reads and diffs the database under one lock; unequal timestamps replace entries regardless of clock order. */
final class RecordIndex[T <: PatientRecord,X]
(
  extract: T => X,
  patientId: X => String,
  records: () => Seq[Snapshot[T]]
)
extends CohortSource[X]
with Logging
{
  import RecordIndex._
  private val lock = new Object
  @volatile private var current: State = Idle
  private var entries = Map.empty[String,(Long,Option[X])]
  private var version = 0L
  private var cached: IndexedSeq[X] = Vector.empty


  def state: State = current


  def ensureStarted()(
    implicit
    ec: ExecutionContext
  ): State = synchronized {
    current match {
      case Idle | Failed(_) =>
        current = Building
        ec.execute(() => {
          try lock.synchronized {
            refresh(): Unit
            current = Ready
          }
          catch {
            case NonFatal(error) =>
              current = Failed(Option(error.getMessage).getOrElse(error.getClass.getName))
              log.error("Index build failed",error)
          }
        })
        Building
      case other => other
    }
  }


  private def refresh(): (Long,IndexedSeq[X]) = {
    val snapshots = records()
    val next = snapshots.iterator.map { snapshot =>
      val id = snapshot.data.patient.id.value
      val value = entries.get(id) match {
        case Some(stored) if stored._1 == snapshot.timestamp => stored
        case _ => snapshot.timestamp -> extractEntry(snapshot)
      }
      id -> value
    }.toMap
    val changed = next.size != entries.size || next.exists {
      case (id,(timestamp,_)) => !entries.get(id).exists(_._1 == timestamp)
    }
    if (changed) {
      entries = next
      cached = entries.toVector
        .sortBy(_._1)(Scoring.codePointOrdering)
        .flatMap(_._2._2)
      version += 1
    }
    version -> cached
  }


  /** Requires an in-memory database. The first snapshot after a write pays for re-extracting changed records. */
  override def snapshot: Option[(Long,IndexedSeq[X])] =
    if (current != Ready) None
    else Some(lock.synchronized(refresh()))


  private def extractEntry(
    snapshot: Snapshot[T]
  ): Option[X] = {
    val id = snapshot.data.patient.id.value
    val extracted =
      try Try {
        val entry = extract(snapshot.data)
        require(patientId(entry) == id,s"Index patient id mismatch for $id: ${patientId(entry)}")
        entry
      }
      // Try excludes VirtualMachineError; a pathologically nested record must not stop indexing.
      catch { case error: StackOverflowError => Failure(error) }
    extracted match {
      case Success(entry) => Some(entry)
      case Failure(error) =>
        log.error(s"Index entry failed for patient $id",error)
        None
    }
  }

}


object RecordIndex
{
  sealed trait State
  case object Idle
  extends State
  case object Building
  extends State
  case object Ready
  extends State


  final case class Failed
  (
    reason: String
  )
  extends State

}
