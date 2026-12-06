package de.dnpm.dip.similarity.core


import java.lang.Double.isFinite
import java.util.{
  Arrays,
  BitSet
}
import scala.collection.immutable.ArraySeq
import scala.collection.mutable


/** Explanation-free scores of the accepted candidates of one scan,
  * rows in the order score(...) lists them. Immutable. */
final class ScoreTable private
(
  val version: Long,
  val cohortSize: Int,
  val modalities: Int,
  val hasTotal: Boolean,
  positions: Array[Int],
  labels: Array[Int],
  scores: Array[Double],
  flags: Array[Byte],
  totals: Array[Double]
)
{
  def size: Int =
    positions.length
  def position(
    row: Int
  ): Int =
    positions(row)

  /** Index into descriptor.labels. */
  def labelIndex(
    row: Int
  ): Int =
    labels(row)
  def s(
    row: Int,
    modality: Int
  ): Option[Double] = {
    val offset = row * modalities + modality
    if ((flags(offset) & ScoreTable.Present) != 0)
      Some(scores(offset))
    else
      None
  }
  def assessable(
    row: Int,
    modality: Int
  ): Boolean =
    (flags(row * modalities + modality) & ScoreTable.Assessable) != 0
  def total(
    row: Int
  ): Option[Double] =
    if (hasTotal)
      Some(totals(row))
    else
      None
  def positionsInOrder: IndexedSeq[Int] =
    ArraySeq.unsafeWrapArray(positions)

  /** Retained bytes of this table (headers and payload). Reported in tests and measurements. */
  private[core] def bytes: Long =
    ScoreTable.ObjectBytes + ScoreTable.arrayBytes(positions.length,4) +
      ScoreTable.arrayBytes(labels.length,4) + ScoreTable.arrayBytes(scores.length,8) +
      ScoreTable.arrayBytes(flags.length,1) + ScoreTable.arrayBytes(totals.length,8)
}

object ScoreTable
{
  private[core] final val Present = 1
  private[core] final val Assessable = 2
  private val ObjectBytes: Long = 64L
  private def arrayBytes(
    rowCount: Int,
    width: Int
  ): Long =
    16L + ((rowCount.toLong * width + 7L) / 8L) * 8L

  def builder(
    descriptor: MetricDescriptor,
    cohort: Cohort[_]
  ): Builder =
    new Builder(descriptor,cohort.version,cohort.ids.size)

  /** Single use. add throws IllegalStateException on a position outside the cohort, a duplicate position, an unknown
    * label, a wrong modality count, a non-finite value, a total outside [-1e9,1e9],
    * or total presence differing from METRIC_TOTAL. */
  final class Builder private[ScoreTable]
  (
    descriptor: MetricDescriptor,
    version: Long,
    cohortSize: Int
  )
  {
    private val modalityCount = descriptor.modalities.size
    private val hasTotal = descriptor.aggregation.kind == MetricTotal.kind
    private val labelIndex: Map[String,Int] =
      descriptor.labels.map(_.id)
        .zipWithIndex
        .toMap
    private val seen = new BitSet(cohortSize)
    // Hot path: mutable builder arrays avoid allocating an object for every score.
    private var rowCount = 0
    private var done = false
    private var positions = new Array[Int](16)
    private var labels = new Array[Int](16)
    private var scores = new Array[Double](16 * modalityCount)
    private var flags = new Array[Byte](16 * modalityCount)
    private var totals =
      new Array[Double](
        if (hasTotal)
          16
        else
          0
      )
    private def fail(
      reason: String
    ): Nothing =
      throw new IllegalStateException(s"${descriptor.id}: $reason")
    private def grow(): Unit = {
      val capacity = positions.length * 2
      positions = Arrays.copyOf(positions,capacity)
      labels = Arrays.copyOf(labels,capacity)
      scores = Arrays.copyOf(scores,capacity * modalityCount)
      flags = Arrays.copyOf(flags,capacity * modalityCount)
      if (hasTotal)
        totals = Arrays.copyOf(totals,capacity)
    }
    def add(
      position: Int,
      label: String,
      s: IndexedSeq[Option[Double]],
      assessable: IndexedSeq[Boolean],
      total: Option[Double]
    ): Unit = {
      if (done)
        fail("builder used after result")
      if (position < 0 || position >= cohortSize)
        fail(s"position $position outside the cohort")
      if (seen.get(position))
        fail(s"duplicate candidate at position $position")
      val labelPosition = labelIndex.getOrElse(label,fail(s"unknown label $label"))
      if (s.size != modalityCount || assessable.size != modalityCount)
        fail("modality count")
      if (total.isDefined != hasTotal)
        fail("total presence")
      if (!total.forall(isFinite) || !s.forall(_.forall(isFinite)))
        fail("non-finite score")
      if (total.exists(value => math.abs(value) > 1e9))
        fail("total outside [-1e9,1e9]")
      if (rowCount == positions.length)
        grow()
      seen.set(position)
      positions(rowCount) = position
      labels(rowCount) = labelPosition
      var modalityIndex = 0
      while (modalityIndex < modalityCount) {
        val offset = rowCount * modalityCount + modalityIndex
        scores(offset) = s(modalityIndex)
          .getOrElse(0.0)
        flags(offset) =
          ((if (
              s(modalityIndex)
                .isDefined
            )
              Present
            else
              0) |
            (if (assessable(modalityIndex))
               Assessable
             else
               0))
            .toByte
        modalityIndex += 1
      }
      if (hasTotal)
        totals(rowCount) = total.get
      rowCount += 1
    }
    def result(): ScoreTable = {
      if (done)
        fail("builder used after result")
      done = true
      new ScoreTable(
        version,
        cohortSize,
        modalityCount,
        hasTotal,
        Arrays.copyOf(positions,rowCount),
        Arrays.copyOf(labels,rowCount),
        Arrays.copyOf(scores,rowCount * modalityCount),
        Arrays.copyOf(flags,rowCount * modalityCount),
        if (hasTotal)
          Arrays.copyOf(totals,rowCount)
        else
          Array.emptyDoubleArray
      )
    }
  }

  /** Position of every cohort id, in one pass; any id order. Throws IllegalStateException on a duplicate id. */
  private[core] def positionsOf(
    descriptor: MetricDescriptor,
    cohort: Cohort[_]
  ): mutable.HashMap[String,Int] = {
    val index = new mutable.HashMap[String,Int](cohort.ids.size * 2,mutable.HashMap.defaultLoadFactor)
    cohort.ids.zipWithIndex
      .foreach {
      case (id,position) =>
        if (
          index.put(id,position)
            .isDefined
        )
          throw new IllegalStateException(s"${descriptor.id}: duplicate cohort id at position $position")
    }
    index
  }

  /** Table of a full result. Throws IllegalStateException on an id outside the cohort, modality ids differing from the
    * descriptor, a duplicate cohort id, or any Builder check. */
  def from(
    descriptor: MetricDescriptor,
    cohort: Cohort[_],
    result: MetricResult
  ): ScoreTable = {
    val resultBuilder = builder(descriptor,cohort)
    val index = positionsOf(descriptor,cohort)
    val modalityIds = descriptor.modalities.map(_.id)
    result.candidates.foreach { c =>
      val position = index.getOrElse(
        c.patientId,
        throw new IllegalStateException(s"${descriptor.id}: candidate outside the cohort")
      )
      if (c.modalities.map(_.modality) != modalityIds)
        throw new IllegalStateException(s"${descriptor.id}: modality order")
      resultBuilder.add(position,c.label,c.modalities.map(_.s),c.modalities.map(_.assessable),c.total)
    }
    resultBuilder.result()
  }
}

/** Result of one scan. Used by one thread within one search; never cached. */
final class Scan
(
  val table: ScoreTable,
  val warnings: List[Warning],
  explainer: IndexedSeq[Int] => IndexedSeq[CandidateScore]
)
{

  /** CandidateScores with explanations for distinct table positions, in the given order. */
  def explain(
    positions: IndexedSeq[Int]
  ): IndexedSeq[CandidateScore] =
    explainer(positions)
}

object Scan
{

  /** Adapter for metrics without their own scan: table from the result; explanations picked from it by position. */
  def of(
    descriptor: MetricDescriptor,
    cohort: Cohort[_],
    result: MetricResult
  ): Scan = {
    val table = ScoreTable.from(descriptor,cohort,result)
    val rowOf = Array.fill(cohort.ids.size)(-1)
    (0 until table.size)
      .foreach(row => rowOf(table.position(row)) = row)
    new Scan(
      table,
      result.warnings,
      positions =>
        positions.map { p =>
          if (p < 0 || p >= rowOf.length || rowOf(p) < 0)
            throw new IllegalStateException(s"${descriptor.id}: no candidate at position $p")
          result.candidates(rowOf(p))
        }
    )
  }
}
