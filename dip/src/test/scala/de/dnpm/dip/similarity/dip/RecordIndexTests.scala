package de.dnpm.dip.similarity.dip


import cats.Monad
import de.dnpm.dip.model.{
  Id,
  Patient
}
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core.{
  EngineEntry,
  SimilarityError
}
import java.util.concurrent.{
  CountDownLatch,
  TimeUnit
}
import java.util.concurrent.atomic.AtomicInteger
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import org.scalatest.time.{
  Millis,
  Seconds,
  Span
}
import scala.concurrent.{
  Await,
  ExecutionContext,
  Future
}
import scala.concurrent.duration._


class RecordIndexTests
extends AnyFlatSpec
with Eventually
{
  import IndexTestKit._
  private implicit val ec: ExecutionContext = ExecutionContext.global
  private implicit val env: Monad[Future] = environment(ec)
  implicit override val patienceConfig: PatienceConfig = PatienceConfig(Span(15,Seconds),Span(10,Millis))


  private def await[A](
    value: Future[A]
  ): A = Await.result(value,20.seconds)


  private def index(
    db: DB,
    extract: MTBPatientRecord => String
  ): RecordIndex[MTBPatientRecord,String] =
    new RecordIndex(extract,identity[String],() =>
      await(db.?(Option.empty[String])).fold(reason => throw new IllegalStateException(reason),_.map(_.record))
    )


  "RecordIndex" must "reflect saves, newer and older updates, deletes and direct writes on the next snapshot" in {
    val db = new DB
    val extractions = new AtomicInteger
    val idx = index(db,r => {
      extractions.incrementAndGet(): Unit
      r.patient.id.value
    })
    idx.snapshot mustBe None
    idx.ensureStarted(): Unit
    eventually { idx.state mustBe RecordIndex.Ready }
    idx.snapshot mustBe Some(0L -> Vector.empty)
    extractions.get mustBe 0

    db.nextSnapshot = Some(snapshot("p",2000))
    await(db.save(record("p"))).isRight mustBe true
    idx.snapshot mustBe Some(1L -> Vector("p"))
    extractions.get mustBe 1
    idx.snapshot mustBe Some(1L -> Vector("p"))
    extractions.get mustBe 1

    db.seed(snapshot("unchanged",1))
    idx.snapshot mustBe Some(2L -> Vector("p","unchanged"))
    extractions.get mustBe 2
    for ((timestamp,version) <- Vector(3000L -> 3L,1000L -> 4L)) {
      db.nextSnapshot = Some(snapshot("p",timestamp))
      await(db.save(record("p"))).isRight mustBe true
      idx.snapshot mustBe Some(version -> Vector("p","unchanged"))
      extractions.get mustBe version.toInt
    }
    await(db.delete(Id[Patient]("p"))).isRight mustBe true
    idx.snapshot mustBe Some(5L -> Vector("unchanged"))
    extractions.get mustBe 4
    idx.snapshot mustBe Some(5L -> Vector("unchanged"))
    extractions.get mustBe 4
    db.queries.get mustBe 9
  }


  it must "publish replacement data even when its timestamp is older" in {
    val db = new DB
    val original = snapshot("p",2000)
    db.seed(original)
    val idx = new RecordIndex[MTBPatientRecord,MTBPatientRecord](identity,_.patient.id.value,() => db.members)
    idx.ensureStarted(): Unit
    eventually { idx.state mustBe RecordIndex.Ready }
    idx.snapshot.get._2 mustBe Vector(original.data)
    val updated = original.copy(
      timestamp = 1000,
      data = original.data.copy(patient = original.data.patient.copy(
        birthDate = original.data.patient.birthDate.minusYears(1)
      ))
    )
    db.seed(updated)
    idx.snapshot mustBe Some(2L -> Vector(updated.data))
  }


  it must "remember failed extractions until the record changes and recover after deletion" in {
    val db = new DB
    db.seed(snapshot("p",1))
    val attempts = new AtomicInteger
    val idx = index(db,_ => {
      attempts.incrementAndGet(): Unit
      throw new StackOverflowError("Test extraction failure")
    })
    // The failed timestamp is retained even though no cohort member can be published.
    idx.ensureStarted(): Unit
    eventually { idx.state mustBe RecordIndex.Ready }
    idx.snapshot mustBe Some(1L -> Vector.empty)
    idx.snapshot mustBe Some(1L -> Vector.empty)
    attempts.get mustBe 1
    db.seed(snapshot("p",2))
    idx.snapshot mustBe Some(2L -> Vector.empty)
    attempts.get mustBe 2
    await(db.delete(Id[Patient]("p"))): Unit
    idx.snapshot mustBe Some(3L -> Vector.empty)
  }


  it must "retry a failed warm-up and keep the last published cohort on a query failure" in {
    val db = new DB
    db.queryError = true
    val idx = index(db,_.patient.id.value)
    idx.ensureStarted(): Unit
    eventually { idx.state mustBe RecordIndex.Failed("query failed") }
    idx.snapshot mustBe None
    db.queryError = false
    db.seed(snapshot("p",1))
    idx.ensureStarted(): Unit
    eventually { idx.state mustBe RecordIndex.Ready }
    idx.snapshot mustBe Some(1L -> Vector("p"))
    db.queryError = true
    intercept[IllegalStateException](idx.snapshot)
    db.queryError = false
    idx.snapshot mustBe Some(1L -> Vector("p"))
  }


  it must "serialize snapshots while concurrent searches use complete immutable cohorts" in {
    val db = new DB
    db.seed(snapshot("q",1))
    db.seed(snapshot("p",1))
    val entered = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val e = engine(new Adapter,new Metric("test"))
    val idx = new RecordIndex(
      (r: MTBPatientRecord) => {
        if (r.patient.id.value == "new") {
          entered.countDown()
          require(release.await(10,TimeUnit.SECONDS),"Test extraction timed out")
        }
        e.entry(r)
      },
      (entry: EngineEntry[String]) => entry.patientId,
      () => db.members
    )
    val service = e.bind(idx)
    idx.ensureStarted(): Unit
    eventually { idx.state mustBe RecordIndex.Ready }
    service.search(request("q"),"u").toOption.get.results.map(_.patientId) mustBe Vector("p")
    db.seed(snapshot("new",1))
    val first = Future(service.search(request("q"),"u"))
    try {
      entered.await(10,TimeUnit.SECONDS) mustBe true
      val searches = Vector.fill(12)(Future(service.search(request("q"),"u")))
      release.countDown()
      await(Future.sequence(first +: searches)).foreach { result =>
        result.left.toOption must not contain SimilarityError.NotReady
        result.toOption.get.results.map(_.patientId).toSet mustBe Set("p","new")
      }
      idx.snapshot.get._1 mustBe 2L
    } finally release.countDown()
  }

}
