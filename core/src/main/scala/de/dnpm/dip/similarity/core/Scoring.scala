package de.dnpm.dip.similarity.core


import java.lang.Integer.{
  compare => compareIntegers
}
import java.lang.Double.doubleToRawLongBits
import java.lang.Boolean.{
  compare => compareBooleans
}
import scala.collection.immutable.{
  ListMap,
  SeqMap
}
import scala.jdk.CollectionConverters._


object Scoring
{
  private[core] def bits(
    value: Option[Double]
  ): Option[Long] =
    value.map(doubleToRawLongBits)
  private[core] def sameScores(
    left: CandidateScore,
    right: CandidateScore
  ): Boolean =
    left.patientId == right.patientId && left.label == right.label && bits(left.total) == bits(right.total) &&
      left.modalities.size == right.modalities.size && left.modalities.zip(right.modalities)
        .forall {
          case (leftValue,rightValue) =>
            leftValue.modality == rightValue.modality && bits(leftValue.s) == bits(rightValue.s) &&
            leftValue.assessable == rightValue.assessable
        }

  // Round to 1e-9 for stable Scala/portal ties; this conversion is safe for |score| < 9e9.
  def scoreKey(
    score: Double
  ): Long =
    math.floor(score * 1e9 + 0.5)
      .toLong
  // Match portal Unicode code-point order; String.compareTo instead compares UTF-16 units.
  val codePointOrdering: Ordering[String] =
    new Ordering[String] {
      def compare(
        left: String,
        right: String
      ): Int = {
        val leftPoints =
          left.codePoints()
            .iterator()
            .asScala
        val rightPoints =
          right.codePoints()
            .iterator()
            .asScala
        val difference = leftPoints.zip(rightPoints)
          .map {
            case (leftValue,rightValue) => compareIntegers(leftValue,rightValue)
          }
          .find(_ != 0)
        difference.getOrElse(compareBooleans(leftPoints.hasNext,rightPoints.hasNext))
      }
    }
  private[core] def precedes(
    left: Double,
    leftId: String,
    right: Double,
    rightId: String
  ): Boolean =
    if (scoreKey(left) != scoreKey(right))
      scoreKey(left) > scoreKey(right)
    else
      codePointOrdering.lt(leftId,rightId)
  def sort(
    descriptor: MetricDescriptor,
    rows: IndexedSeq[AggregatedRow],
    mode: SortMode.Value
  ): IndexedSeq[AggregatedRow] = {
    val ranks = descriptor.rankOf
    rows.sortWith { (left,right) =>
      if (mode == SortMode.LABEL && ranks(left.candidate.label) != ranks(right.candidate.label))
        ranks(left.candidate.label) > ranks(right.candidate.label)
      else if (scoreKey(left.S) == scoreKey(right.S) && scoreKey(left.tie) != scoreKey(right.tie))
        scoreKey(left.tie) > scoreKey(right.tie)
      else
        precedes(left.S,left.candidate.patientId,right.S,right.candidate.patientId)
    }
  }
  def counts(
    descriptor: MetricDescriptor,
    rows: IndexedSeq[AggregatedRow]
  ): SeqMap[String,Int] =
    ListMap
      .from(
        descriptor.labels.sortBy(label => -label.rank)
          .map(label => label.id -> rows.count(_.candidate.label == label.id))
      )
}
