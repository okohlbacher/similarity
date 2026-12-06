package de.dnpm.dip.similarity.core


/** Use-case similarity operations in the caller's effect type. */
trait SimilarityService[F[_]]
{
  /** Returns descriptors, filters, limits and the selected default metric. */
  def config: SimilarityConfig
  /** Returns the query patient's summary and effective default profile for the requested metric. */
  def indexPatient(
    patientId: String,
    metric: Option[String],
    user: String
  ): F[Either[SimilarityError,IndexPatientView]]
  /** Searches eligible local patients using a completed and validated profile. */
  def search(
    request: SearchRequest,
    user: String
  ): F[Either[SimilarityError,SearchResult]]
  /** Explains a visible result row, optionally after a permitted local weight rerank. */
  def explain(
    request: ExplanationRequest,
    user: String
  ): F[Either[SimilarityError,ExplanationResult]]
}
/** Service failures mapped by HTTP callers to 400, 404, 409 or 503. */
sealed trait SimilarityError
/** Failure variants and their HTTP mappings. */
object SimilarityError
{
  /** Missing patient, invisible candidate or disabled feature; HTTP 404. */
  final case class NotFound
  (
    what: String
  ) extends SimilarityError
  /** Invalid request or unavailable patient representation; HTTP 400. */
  final case class Invalid
  (
    messages: List[String]
  ) extends SimilarityError
  /** Unsupported JSON contract version; HTTP 409. */
  final case class Incompatible
  (
    supported: List[String]
  ) extends SimilarityError
  /** Index building or service initialization unavailable; HTTP 503. */
  case object NotReady extends SimilarityError
}
