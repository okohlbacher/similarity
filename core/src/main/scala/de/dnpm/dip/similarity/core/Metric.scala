package de.dnpm.dip.similarity.core


import play.api.libs.json._


/** Deterministic and thread-safe. Cohort state belongs exclusively to Prepared. */
trait SimilarityMetric[R]
{
  /** Immutable per-patient representation, derived only from the record. */
  type Repr
  /** Immutable cohort state shared by concurrent searches. */
  type Prepared

  /** Declared when threshold labelling is used, allowing construction-time aggregation checks. */
  def thresholdLabeler: Option[ThresholdLabeler] =
    None
  /** Declares parameters, presets, labels, aggregation and resource versions. */
  def descriptor: MetricDescriptor
  /** May throw; the patient is then absent from this metric's cohort and the failure is retained. */
  def represent(
    record: R
  ): Repr
  /** Runs under the metric lock per retained cohort version; successful immutable results are shared, failures retried. */
  def prepare(
    cohort: Cohort[Repr]
  ): Prepared
  /** Returns unique feature ids whose optional modality names a descriptor modality. */
  def queryFeatures(
    query: Repr,
    request: MetricRequest
  ): QueryDescription
  /** Returns a preset id declared by the descriptor. */
  def defaultPreset(
    query: Repr
  ): String
  /** Supplies preset feature states when the request omits them; absent features default to ON. */
  def defaultFeatureStates(
    query: Repr,
    preset: String
  ): Map[String,FeatureState.Value] =
    Map.empty
  /** Checks completed parameter and filter values, returning German issue messages. */
  def validate(
    parameters: Map[String,JsValue]
  ): List[String] =
    Nil

  /** Scores only eligible candidates (all if exhaustive), with descriptor labels, ordered modalities and finite totals in [-1e9,1e9]; never calls scan or explain. */
  def score(
    cohort: Cohort[Repr],
    prepared: Prepared,
    query: Repr,
    request: MetricRequest
  ): Either[SimilarityError,MetricResult]

  /** Explanation-free table and a request-local explainer. Default: one reference score call. */
  def scan(
    cohort: Cohort[Repr],
    prepared: Prepared,
    query: Repr,
    request: MetricRequest
  ): Either[SimilarityError,Scan] =
    score(cohort,prepared,query,request)
      .map(Scan.of(descriptor,cohort,_))

  /** Explains distinct cohort positions in request order with scores identical to scan; defaults to scan's explainer. */
  def explain(
    cohort: Cohort[Repr],
    prepared: Prepared,
    query: Repr,
    request: MetricRequest,
    positions: IndexedSeq[Int]
  ): Either[SimilarityError,IndexedSeq[CandidateScore]] =
    scan(cohort,prepared,query,request)
      .map(_.explain(positions))

}
/** A metric without cohort preparation. */
trait Unprepared[R] extends SimilarityMetric[R]
{
  /** No cohort state is retained. */
  final type Prepared = Unit
  /** Returns the empty preparation value. */
  final def prepare(
    cohort: Cohort[Repr]
  ): Unit =
    ()
}
/** Parallel ids and members include the query; ids ascend by Unicode code point and version identifies the content. */
final case class Cohort[R]
(
  // Content identity, increasing whenever members change.
  version: Long,
  // Patient ids ascending by Unicode code point, parallel to members.
  ids: IndexedSeq[String],
  // Immutable representations including the index patient.
  members: IndexedSeq[R]
)
/** Parameters are complete (metric then filters), feature states canonical; limit and minLabel bind only non-exhaustive metrics. */
final case class MetricRequest
(
  // Completed metric parameters followed by adapter filters.
  parameters: Map[String,JsValue],
  // Canonical MUST/IGNORE overrides on known query features; absent means ON.
  featureStates: Map[String,FeatureState.Value],
  // Result limit, binding scoring only for non-exhaustive metrics.
  limit: Int,
  // Minimum label id, binding scoring only for non-exhaustive metrics.
  minLabel: String,
  // Candidate predicate already excluding the index patient and adapter-ineligible records.
  eligible: String => Boolean
)
final case class MetricResult
(
  candidates: IndexedSeq[CandidateScore],
  warnings: List[Warning]
)
final case class CandidateScore
(
  patientId: String,
  label: String,
  modalities: IndexedSeq[ModalityScore],
  total: Option[Double],
  explanation: Option[Explanation]
)
final case class ModalityScore
(
  modality: String,
  s: Option[Double],
  assessable: Boolean,
  order: Int,
  explanation: Explanation
)
final case class QueryDescription
(
  features: IndexedSeq[QueryFeature],
  warnings: List[Warning],
  labelLegend: Option[String]
)
final case class QueryFeature
(
  id: String,
  modality: Option[String],
  display: String,
  group: Option[String],
  active: Boolean,
  settable: Boolean,
  extra: Option[JsObject]
)
/** Build-time SPI supplying metrics for exactly one use case. */
trait SimilarityMetricProvider[R]
{
  /** Names the record model's use case, such as MTB or RD. */
  def useCase: String
  /** Supplies reusable thread-safe metric instances with distinct ids. */
  def metrics: Seq[SimilarityMetric[R]]
}
