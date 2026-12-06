package de.dnpm.dip.similarity.dip


import cats.Applicative
import de.dnpm.dip.model.PatientRecord
import de.dnpm.dip.service.query.LocalDB
import de.dnpm.dip.similarity.core._
import de.dnpm.dip.util.Logging
import java.io.File
import play.api.libs.json.{
  JsValue,
  Json
}
import scala.concurrent.{
  Await,
  ExecutionContext,
  Future
}
import scala.concurrent.duration.Duration
import scala.util.{
  Failure,
  Success
}


/** Adds lifecycle, isolation and audit to a record-independent engine. */
class IndexedSimilarityService[C[M[_]] <: Applicative[M],Criteria,T <: PatientRecord,E]
(
  useCase: String,
  db: LocalDB[Future,C[Future],Criteria,T],
  newEngine: () => SimilarityEngine[T,E],
  mkEnv: ExecutionContext => C[Future],
  auditDir: Option[File],
  enabled: () => Boolean
)
extends SimilarityService[Future]
with Logging
{
  private implicit lazy val ec: ExecutionContext = SimilarityExecutor.executionContext
  // DB Future continuations must run even when every similarity worker is waiting for a snapshot.
  private implicit lazy val env: C[Future]       = mkEnv(ExecutionContext.global)
  private lazy val engine                        = newEngine()
  private lazy val index = new RecordIndex[T,EngineEntry[E]](
    extractLogged,
    _.patientId,
    () => Await.result(db.?(Option.empty[Criteria]),Duration.Inf)
      .fold(reason => throw new IllegalStateException(reason),_.map(_.record))
  )
  private lazy val bound                         = engine.bind(index)
  private lazy val audit                         = new AuditLog(auditDir,useCase)


  if (enabled()) {
    engine: Unit
    index.ensureStarted(): Unit
  }


  private[dip] def extractLogged(
    record: T
  ): EngineEntry[E] = {
    val entry = engine.entry(record)
    entry.representationFailures.zip(engine.metricIds).foreach {
      case (Some(cause),metric) =>
        log.warn(s"$useCase representation failed for patient ${entry.patientId}, metric $metric",cause)
      case _ => ()
    }
    entry.copy(representationFailures = Vector.empty)
  }


  def indexState: RecordIndex.State =
    index.state


  def config: SimilarityConfig =
    bound.config


  private def outcome(
    error: SimilarityError
  ): String =
    error match {
      case SimilarityError.NotFound(_)     => "NOT_FOUND"
      case SimilarityError.Invalid(_)      => "INVALID"
      case SimilarityError.Incompatible(_) => "INCOMPATIBLE"
      case SimilarityError.NotReady        => "NOT_READY"
    }


  private def call[A](
    action: AuditLog.Action.Value,
    id: String,
    metric: Option[String],
    user: String,
    request: Option[JsValue],
    candidate: Option[String],
    responseMetric: A => String,
    count: A => Option[Int]
  )(
    run: => Either[SimilarityError,A]
  ): Future[Either[SimilarityError,A]] = {
    if (!enabled()) Future.successful(Left(SimilarityError.NotFound("similarity search disabled")))
    else {
      val ready = index.ensureStarted() == RecordIndex.Ready
      val response: Future[Either[SimilarityError,A]] =
        if (ready) Future(run)
        else Future.successful(Left(SimilarityError.NotReady))
      response.transform { result =>
        val (status,selected,size) = result match {
          case Success(Right(value)) => ("OK",Some(responseMetric(value)),count(value))
          case Success(Left(error))  => (outcome(error),metric,None)
          case Failure(_)            => ("ERROR",metric,None)
        }
        audit.record(AuditLog.Entry(user,action,id,selected,request,candidate,status,size))
        result
      }(if (ready) ec else ExecutionContext.global)
    }
  }


  def indexPatient(
    patientId: String,
    metric: Option[String],
    user: String
  ): Future[Either[SimilarityError,IndexPatientView]] =
    call[IndexPatientView](
      AuditLog.Action.IndexPatient,
      patientId,
      metric,
      user,
      None,
      None,
      _.metric,
      _ => None
    )(bound.indexPatient(patientId,metric,user))


  def search(
    request: SearchRequest,
    user: String
  ): Future[Either[SimilarityError,SearchResult]] =
    call[SearchResult](
      AuditLog.Action.Search,
      request.indexPatientId,
      request.metric,
      user,
      Some(Json.toJson(request)),
      None,
      _.metric,
      result => Some(result.results.size)
    )(bound.search(request,user))


  def explain(
    request: ExplanationRequest,
    user: String
  ): Future[Either[SimilarityError,ExplanationResult]] =
    call[ExplanationResult](
      AuditLog.Action.Explain,
      request.search.indexPatientId,
      request.search.metric,
      user,
      Some(Json.toJson(request)),
      Some(request.patientId),
      _.metric,
      _ => Some(1)
    )(bound.explain(request,user))

}
