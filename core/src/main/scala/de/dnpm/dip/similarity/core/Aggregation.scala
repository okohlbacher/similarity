package de.dnpm.dip.similarity.core


import java.util.ServiceLoader
import play.api.libs.json._
import scala.jdk.CollectionConverters._


/** Thread-safe aggregation extension; strategies returning a pool also need a client reranking implementation. */
trait AggregationStrategy
{
  /** Identifies the descriptor aggregation kind and client registry entry. */
  def kind: String
  /** Reports descriptor defects before the engine accepts a metric. */
  def checkDescriptor(
    descriptor: MetricDescriptor
  ): List[String]
  /** Reports invalid completed parameter values before scoring. */
  def checkRequest(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue]
  ): List[String]
  /** Deterministically derives totals and modality contributions without changing the candidate or its labels. */
  def aggregate(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue],
    candidate: CandidateScore
  ): AggregatedRow
  /** Selects rows and bound metadata for client reranking, or None when unsupported or blocked. */
  def pool(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue],
    rows: IndexedSeq[AggregatedRow]
  ): Option[(IndexedSeq[AggregatedRow],JsObject)]
}
final case class ModalityAggregate
(
  score: Option[Double],
  step: Option[Int],
  weight: Option[Int],
  contribution: Option[Double]
)
final case class AggregatedRow
(
  candidate: CandidateScore,
  S: Double,
  C: Option[Double],
  perModality: IndexedSeq[ModalityAggregate],
  /** Second sort key at equal S: the standard total when SNF or SCALED replaced S, else 0. */
  tie: Double = 0.0
)
/** Loads built-in and build-time SPI strategies once. */
object AggregationStrategy
{
  /** Shared registry rejects duplicate aggregation kinds. */
  lazy val registry: Map[String,AggregationStrategy] = {
    val all =
      Seq(WeightedSum,MetricTotal) ++ ServiceLoader.load(classOf[AggregationStrategy])
        .iterator
        .asScala
        .toSeq
    require(
      all.map(_.kind)
        .distinct
        .size == all.size,
      "Duplicate aggregation kind"
    )
    all.map(a => a.kind -> a)
      .toMap
  }
}
object MetricTotal extends AggregationStrategy
{
  val kind = "METRIC_TOTAL"
  def checkDescriptor(
    descriptor: MetricDescriptor
  ): List[String] =
    Nil
  def checkRequest(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue]
  ): List[String] =
    Nil
  def aggregate(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue],
    candidate: CandidateScore
  ): AggregatedRow =
    AggregatedRow(
      candidate,
      candidate.total.get,
      None,
      candidate.modalities.map(modality => ModalityAggregate(modality.s,None,None,None))
    )
  def pool(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue],
    rows: IndexedSeq[AggregatedRow]
  ): Option[(IndexedSeq[AggregatedRow],JsObject)] =
    None
}
object WeightedSum extends AggregationStrategy
{
  private final case class ModalityPool
  (
    list: PoolList,
    rows: IndexedSeq[AggregatedRow]
  )

  val kind = "WEIGHTED_SUM"
  def weightParameters(
    descriptor: MetricDescriptor
  ): IndexedSeq[ParameterSpec] =
    descriptor.modalities.map(modality =>
      descriptor.parameters
        .find(parameter => parameter.kind == "WEIGHT_STEP" && parameter.modality.contains(modality.id))
        .get
    )
  def weights(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue]
  ): IndexedSeq[Int] =
    weightParameters(
      descriptor
    )
      .map(parameter =>
        descriptor.aggregation.stepWeights.get(values(parameter.id)
          .as[Int])
      )
  def checkDescriptor(
    descriptor: MetricDescriptor
  ): List[String] = {
    val aggregation = descriptor.aggregation
    List(
      Option.when(aggregation.stepWeights.forall(totalWeight =>
        totalWeight.isEmpty || totalWeight.exists(_ < 0) || !totalWeight.exists(_ > 0)
      ))("Invalid stepWeights"),
      Option.when(descriptor.modalities.isEmpty)("WEIGHTED_SUM requires modalities"),
      Option.when(aggregation.poolListSize.forall(_ <= 0))("Invalid poolListSize"),
      Option.when(
        descriptor.parameters
          .exists(parameter => parameter.kind == "WEIGHT_STEP" && parameter.modality.isEmpty)
      )("WEIGHT_STEP requires a modality")
    )
      .flatten ++ descriptor.modalities.flatMap { modality =>
      val modalityParameters = descriptor.parameters
        .filter(parameter => parameter.kind == "WEIGHT_STEP" && parameter.modality.contains(modality.id))
      if (modalityParameters.size != 1)
        List(s"${modality.id}: expected exactly one WEIGHT_STEP")
      else if (
        !modalityParameters.head
          .options.exists(
          _.map(_.value) ==
            aggregation.stepWeights.toIndexedSeq
              .flatten
              .indices
              .map(modalityIndex => JsNumber(BigDecimal(modalityIndex)))
        )
      )
        List(s"${modalityParameters.head.id}: invalid weight options")
      else
        Nil
    }
  }
  def checkRequest(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue]
  ): List[String] =
    if (
      weights(descriptor,values)
        .exists(_ > 0)
    )
      Nil
    else
      List("Mindestens ein Gewicht muss größer als null sein.")
  def aggregate(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue],
    candidate: CandidateScore
  ): AggregatedRow = {
    val modalityWeights = weights(descriptor,values)
    val totalWeight = modalityWeights.foldLeft(0.0)((sum,weight) => sum + weight.toDouble)
    val terms = candidate.modalities.zip(modalityWeights)
    def s(modality: ModalityScore): Double =
      if (modality.assessable)
        modality.s.getOrElse(0.0)
      else
        0.0
    val measure = Measure.of(values)
    val totalScore = measure match {
      case Measure.GOWER | Measure.CHAMFER =>
        // Gower: criteria missing in either patient leave numerator and denominator.
        val known = terms.filter { case (modality,weight) => weight > 0 && modality.assessable && modality.s.isDefined }
        val knownWeight = known.map(_._2.toDouble).sum
        if (knownWeight == 0) 0.0 else known.map { case (modality,weight) => weight * s(modality) }.sum / knownWeight
      case Measure.EUCLIDEAN =>
        1.0 - math.sqrt(terms.map { case (modality,weight) => weight * math.pow(1.0 - s(modality),2) }.sum / totalWeight)
      case _ =>
        terms.foldLeft(0.0) { case (sum,(modality,weight)) => sum + weight.toDouble * s(modality) } / totalWeight
    }
    val coverage =
      terms.foldLeft(0.0) {
        case (sum,(modality,weight)) =>
          sum +
            (if (modality.assessable)
               weight.toDouble
             else
               0.0)
      } / totalWeight
    val perModality = terms.zip(weightParameters(descriptor))
      .map {
        case ((modality,weight),parameter) =>
          ModalityAggregate(
            modality.s,
            Some(values(parameter.id)
              .as[Int]),
            Some(weight),
            // ponytail: contribution is the linear share; for GOWER/EUCLIDEAN/CHAMFER/SNF it is indicative only.
            Some(weight.toDouble * s(modality) / totalWeight)
          )
      }
    AggregatedRow(candidate,totalScore,Some(coverage),perModality)
  }
  def pool(
    descriptor: MetricDescriptor,
    values: Map[String,JsValue],
    rows: IndexedSeq[AggregatedRow]
  ): Option[(IndexedSeq[AggregatedRow],JsObject)] = {
    if (
      !Measure.weightedSum(Measure.of(values)) ||
      descriptor.aggregation.localRerankBlockedBy.exists(id =>
        values.get(id)
          .contains(JsBoolean(true))
      )
    )
      None
    else {
      val poolSize = descriptor.aggregation.poolListSize.get
      val top = Scoring.sort(descriptor,rows,SortMode.SCORE)
        .take(poolSize)
      val lists = weights(descriptor,values)
        .zipWithIndex
        .map {
          case (totalWeight,modalityIndex) =>
            if (totalWeight == 0)
              ModalityPool(
                PoolList(
                  descriptor.modalities(modalityIndex)
                    .id,
                  None,
                  None,
                  None
                ),
                Vector.empty[AggregatedRow]
              )
            else {
              val all = rows.filter(row =>
                row.candidate.modalities(modalityIndex)
                  .assessable && row.perModality(modalityIndex)
                  .score.isDefined
              )
                .sortWith { (leftRow,rightRow) =>
                  Scoring.precedes(
                    leftRow.perModality(modalityIndex)
                      .score.get,
                    leftRow.candidate.patientId,
                    rightRow.perModality(modalityIndex)
                      .score.get,
                    rightRow.candidate.patientId
                  )
                }
              // Maximum outside evidence makes the bound sound within a rounded-key tie.
              val outside = all.drop(poolSize)
              val tau =
                if (outside.isEmpty)
                  0.0
                else
                  outside.map(_.perModality(modalityIndex)
                    .score.get)
                    .max
              val overflow =
                if (outside.isEmpty)
                  0
                else
                  outside.count(row =>
                    Scoring.scoreKey(row.perModality(modalityIndex)
                      .score.get) ==
                      Scoring.scoreKey(all(poolSize - 1)
                        .perModality(modalityIndex)
                        .score.get)
                  )
              ModalityPool(
                PoolList(
                  descriptor.modalities(modalityIndex)
                    .id,
                  Some(all.size.min(poolSize)),
                  Some(tau),
                  Some(overflow)
                ),
                all.take(poolSize)
              )
            }
        }
      val ids =
        (top ++ lists.flatMap(_.rows))
          .map(_.candidate.patientId)
          .toSet
      Some(
        Scoring.sort(descriptor,rows.filter(row => ids(row.candidate.patientId)),SortMode.SCORE) ->
          Json.toJsObject(WeightedSumPool(top.size,lists.map(_.list)))
      )
    }
  }
  def rerank(
    descriptor: MetricDescriptor,
    rows: IndexedSeq[CompactRow],
    profile: EffectiveProfile
  ): IndexedSeq[CompactRow] = {
    if (
      !weights(descriptor,profile.parameters)
        .exists(_ > 0)
    )
      throw new IllegalStateException("At least one active weight required")
    val empty = Explanation(Vector.empty,Vector.empty,Vector.empty,None)
    val original =
      rows.map(row => row.patientId -> row)
        .toMap
    val aggregated = rows.map(row =>
      aggregate(
        descriptor,
        profile.parameters,
        CandidateScore(
          row.patientId,
          row.label,
          row.modalities.zipWithIndex
            .map {
            case (modality,modalityIndex) =>
              ModalityScore(modality.modality,modality.g,modality.assessable,modalityIndex,empty)
          },
          None,
          None
        )
      )
    )
    Scoring.sort(
      descriptor,
      aggregated,
      descriptor.presets.find(_.id == profile.preset)
        .get
        .sortMode
    )
      .zipWithIndex
      .map {
        case (aggregate,modalityIndex) =>
          val row = original(aggregate.candidate.patientId)
          row.copy(
            rank = modalityIndex + 1,
            S = aggregate.S,
            C = aggregate.C,
            modalities = row.modalities.zip(aggregate.perModality)
              .map {
                case (modality,modalityAggregate) =>
                  modality.copy(
                    step = modalityAggregate.step,
                    w = modalityAggregate.weight,
                    contribution = modalityAggregate.contribution
                  )
              }
          )
      }
  }
}
