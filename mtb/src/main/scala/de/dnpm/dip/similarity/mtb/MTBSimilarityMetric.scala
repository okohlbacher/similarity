package de.dnpm.dip.similarity.mtb


import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core._
import play.api.libs.json._

/** Default dip-mtb-v0 metric, scoring specification sections 3 and 5.1; labels are independent of weights. */
final class MTBSimilarityMetric
(
  resources: MTBResources
)
extends Unprepared[MTBPatientRecord]
{
  type Repr = MTBRepr
  val descriptor: MetricDescriptor = MTBDescriptor.load().copy(resources = resources.versions)
  def represent(
    record: MTBPatientRecord
  ): MTBRepr =
    Extraction.represent(record,resources)
  def queryFeatures(
    query: MTBRepr,
    request: MetricRequest
  ): QueryDescription =
    MTBScoring.features(query,request)
  def defaultPreset(
    query: MTBRepr
  ): String =
    "GENE_PATHWAY"
  def score(
    cohort: Cohort[MTBRepr],
    prepared: Unit,
    query: MTBRepr,
    request: MetricRequest
  ): Either[SimilarityError,MetricResult] =
    Right(MTBScoring.score(resources,cohort,query,request))
  override def scan(
    cohort: Cohort[MTBRepr],
    prepared: Unit,
    query: MTBRepr,
    request: MetricRequest
  ): Either[SimilarityError,Scan] =
    Right(MTBScoring.scan(resources,descriptor,cohort,query,request))
  /** Positions must belong to this request's scan; invalid or filtered positions throw IllegalStateException. */
  override def explain(
    cohort: Cohort[MTBRepr],
    prepared: Unit,
    query: MTBRepr,
    request: MetricRequest,
    positions: IndexedSeq[Int]
  ): Either[SimilarityError,IndexedSeq[CandidateScore]] =
    Right(
      MTBScoring.explain(resources,cohort,query,request,positions)
    )
}
/** SPI provider for the default MTB metric and its bundled immutable resources. */
final class MTBSimilarityMetricProviderImpl extends SimilarityMetricProvider[MTBPatientRecord]
{
  val useCase = "MTB"
  lazy val metrics: Seq[SimilarityMetric[MTBPatientRecord]] = Seq(new MTBSimilarityMetric(MTBResources.load()))
}
/** Loader for the default MTB metric's parameter and preset descriptor. */
object MTBDescriptor
{
  def load(): MetricDescriptor = {
    val in = getClass.getResourceAsStream("/similarity/dip-mtb-v0.json")
    require(in != null,"Missing MTB descriptor")
    try Json.parse(in).as[MetricDescriptor]
    finally in.close()
  }
}
