package de.dnpm.dip.similarity.dip


import java.util.concurrent.CopyOnWriteArrayList
import java.util.concurrent.atomic.AtomicInteger

import cats.Monad
import cats.instances.future._
import de.dnpm.dip.model.{
  Id,
  Patient,
  Site,
  Snapshot
}
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.mtb.gens.Generators._
import de.ekut.tbi.generators.Gen
import de.dnpm.dip.service.query.{
  LocalDB,
  Query,
  QueryService
}
import de.dnpm.dip.service.controlling.{
  Controlling,
  PatientDataCounts
}
import de.dnpm.dip.similarity.core._
import play.api.libs.json._
import scala.collection.immutable.ListMap
import scala.collection.mutable
import scala.concurrent.{
  ExecutionContext,
  Future,
  Promise
}
import scala.util.Random


object IndexTestKit
{
  System.setProperty(Site.PROP,"UKX:Musterlingen")
  private implicit val random: Random = new Random(42L)
  private lazy val base               = Gen.of[MTBPatientRecord].next


  def record(
    id: String
  ): MTBPatientRecord = base.copy(patient = base.patient.copy(id = Id[Patient](id)))


  def snapshot(
    id: String,
    time: Long
  ): Snapshot[MTBPatientRecord] = Snapshot.of(record(id)).copy(timestamp = time)


  def environment(
    ec: ExecutionContext
  ): Monad[Future] = {
    implicit val executionContext: ExecutionContext = ec
    implicitly[Monad[Future]]
  }


  class DB
  extends LocalDB[Future,Monad[Future],String,MTBPatientRecord]
  {
    val data: mutable.Map[String,Snapshot[MTBPatientRecord]] = mutable.Map.empty
    @volatile var initial: Option[Promise[Either[String,Seq[Query.Match[MTBPatientRecord,String]]]]] = None
    @volatile var nextSnapshot: Option[Snapshot[MTBPatientRecord]]                                     = None
    @volatile var saveError                                                                            = false
    @volatile var deleteError                                                                          = false
    @volatile var queryError                                                                           = false
    @volatile var beforeDelete: () => Unit = () => ()
    val queries = new AtomicInteger
    val deletes = new AtomicInteger
    val counts  = new AtomicInteger


    def seed(
      s: Snapshot[MTBPatientRecord]
    ): Unit =
      data.synchronized {
        data.update(s.data.patient.id.value,s)
      }


    def members: Vector[Snapshot[MTBPatientRecord]] =
      data.synchronized(data.values.toVector)


    override def save(
      r: MTBPatientRecord
    )(
      implicit
      env: Monad[Future]
    ): Future[Either[String,QueryService.Saved[MTBPatientRecord]]] = {
      val result = data.synchronized {
        if (saveError) Left("save failed")
        else {
          val s = nextSnapshot.getOrElse(Snapshot.of(r))
          data.update(r.patient.id.value,s)
          Right(QueryService.Saved(s))
        }
      }
      env.pure(result)
    }


    override def delete(
      id: Id[Patient]
    )(
      implicit
      env: Monad[Future]
    ): Future[Either[String,QueryService.Deleted]] = {
      beforeDelete()
      (deletes.incrementAndGet()): Unit
      if (deleteError) env.pure(Left("delete failed"))
      else {
        data.synchronized { (data.remove(id.value)): Unit }
        env.pure(Right(QueryService.Deleted(id)))
      }
    }


    override def ?(
      c: Option[String]
    )(
      implicit
      env: Monad[Future]
    ): Future[Either[String,Seq[Query.Match[MTBPatientRecord,String]]]] = {
      (queries.incrementAndGet()): Unit
      initial.fold(
        env.pure[Either[String,Seq[Query.Match[MTBPatientRecord,String]]]](
          if (queryError) Left("query failed") else Right(members.map(s => Query.Match(s,c)))
        )
      )(_.future)
    }


    override def ?(
      id: Id[Patient],
      time: Option[Long] = None
    )(
      implicit
      env: Monad[Future]
    ): Future[Option[Snapshot[MTBPatientRecord]]] =
      env.pure(data.synchronized(data.get(id.value).filter(s => time.forall(_ == s.timestamp))))


    override def patientDataCounts(
      c: Option[Controlling.Criteria]
    )(
      implicit
      env: Monad[Future]
    ): Future[PatientDataCounts] = {
      (counts.incrementAndGet()): Unit
      env.pure(PatientDataCounts(members.size,c.map(_ => members.size)))
    }

  }


  class Adapter
  (
    broken: String = "adapter-broken"
  )
  extends UseCaseAdapter[MTBPatientRecord,String]
  {
    val useCase = "MTB"


    def patientId(
      r: MTBPatientRecord
    ): String =
      r.patient.id.value


    def entry(
      r: MTBPatientRecord
    ): String = {
      require(patientId(r) != broken,"Test adapter failure")
      patientId(r)
    }


    def summary(
      e: String
    ): JsObject =
      Json.obj("id" -> e)


    def overview(
      hits: IndexedSeq[String]
    ): JsObject =
      Json.obj("hits" -> hits.size)


    val filters: Seq[ParameterSpec]  = Seq.empty
    val constraints: Seq[Constraint] = Seq.empty


    def admits(
      candidate: String,
      query: String,
      values: Map[String,JsValue]
    ): Boolean =
      true

  }


  class Metric
  (
    id: String,
    broken: Set[String] = Set.empty
  )
  extends Unprepared[MTBPatientRecord]
  {
    type Repr = String
    @volatile var failScore = false
    val threads = new CopyOnWriteArrayList[String]()
    val cohorts = new CopyOnWriteArrayList[IndexedSeq[String]]()


    val descriptor = MetricDescriptor(
      id,
      "1",
      "Test",
      "Testmetrik",
      true,
      Vector.empty,
      ModalityScale(ScaleKind.NONE,None),
      Vector.empty,
      Vector.empty,
      Vector(Preset("all","Alle",SortMode.SCORE,ListMap.empty,false)),
      Vector(Label("hit",1,"Treffer","",LabelTone.HIGH)),
      1,
      "hit",
      Aggregation("METRIC_TOTAL",None,None,Vector.empty),
      FeatureStateSpec(Vector.empty,0),
      ListMap.empty
    )


    def represent(
      r: MTBPatientRecord
    ): String = {
      (threads.add(Thread.currentThread().getName)): Unit
      require(!broken(r.patient.id.value),"Test representation failure")
      r.patient.id.value
    }


    def defaultPreset(
      q: String
    ): String =
      "all"


    def queryFeatures(
      q: String,
      r: MetricRequest
    ): QueryDescription =
      QueryDescription(Vector.empty,Nil,None)


    def score(
      c: Cohort[String],
      p: Unit,
      q: String,
      r: MetricRequest
    ): Either[SimilarityError,MetricResult] = {
      (threads.add(Thread.currentThread().getName)): Unit
      (cohorts.add(c.ids)): Unit
      if (failScore) throw new IllegalStateException("Test metric failure")
      Right(
        MetricResult(
          c.ids.filter(r.eligible).map(id => CandidateScore(id,"hit",Vector.empty,Some(1.0),None)),
          Nil
        )
      )
    }

  }


  def engine(
    a: Adapter,
    metrics: Metric*
  ): SimilarityEngine[MTBPatientRecord,String] =
    new SimilarityEngine(a,metrics,metrics.head.descriptor.id,Limits())


  def request(
    id: String,
    metric: Option[String] = None
  ): SearchRequest =
    SearchRequest(Validation.Contract,UseCase.MTB,id,metric,None,Map.empty,None,None,None)

}
