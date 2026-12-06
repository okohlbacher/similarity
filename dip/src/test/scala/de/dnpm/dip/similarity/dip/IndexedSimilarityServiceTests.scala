package de.dnpm.dip.similarity.dip


import java.io.File
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.security.MessageDigest
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.atomic.AtomicReference
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import org.slf4j.Logger

import cats.Monad
import de.dnpm.dip.model.{
  Id,
  Patient
}
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.service.query.Query
import de.dnpm.dip.similarity.core._
import java.net.URLClassLoader
import java.nio.file.{
  Files,
  Paths
}
import org.scalatest.concurrent.Eventually
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import org.scalatest.time.{
  Millis,
  Seconds,
  Span
}
import play.api.libs.json._
import scala.concurrent.{
  Await,
  Future,
  Promise
}
import scala.concurrent.duration._
import scala.jdk.CollectionConverters._


class IndexedSimilarityServiceTests
extends AnyFlatSpec
with Eventually
{
  import IndexTestKit._
  implicit override val patienceConfig: PatienceConfig = PatienceConfig(Span(15,Seconds),Span(10,Millis))


  private def await[A](
    f: Future[A]
  ): A =
    Await.result(f,20.seconds)


  private def service(
    db: DB,
    dir: Path,
    metrics: Metric*
  ): IndexedSimilarityService[Monad,String,MTBPatientRecord,String] =
    new IndexedSimilarityService[Monad,String,MTBPatientRecord,String](
      "MTB",
      db,
      () => engine(new Adapter,metrics: _*),
      environment,
      Some(dir.toFile),
      () => true
    )


  // Thread creation and executor sizing are process-global, so each lifecycle check needs a child JVM.
  private def probe(
    mode: String
  ): Unit = {
    def urls(
      loader: ClassLoader
    ): Vector[String] =
      if (loader == null) Vector.empty
      else {
        val current = loader match {
          case l: URLClassLoader =>
            l.getURLs.toVector.filter(_.getProtocol == "file").map(u => Paths.get(u.toURI).toString)
          case _ => Vector.empty
        }
        current ++ urls(loader.getParent)
      }
    val classpath = (urls(getClass.getClassLoader) ++ sys
      .props("java.class.path")
      .split(File.pathSeparator)).distinct.mkString(File.pathSeparator)
    val output  = AuditTestFiles.directory().resolve("probe.log")
    val process = new ProcessBuilder(
      Paths.get(sys.props("java.home"),"bin","java").toString,
      (if (mode == "readiness") "-XX:ActiveProcessorCount=2" else "-XX:ActiveProcessorCount=4"),
      "-cp",
      classpath,
      "de.dnpm.dip.similarity.dip.ServiceProbe",
      mode
    )
      .redirectErrorStream(true)
      .redirectOutput(output.toFile)
      .start()
    withClue("probe timed out") { (process.waitFor(30,TimeUnit.SECONDS)) mustBe true }
    withClue(new String(Files.readAllBytes(output),StandardCharsets.UTF_8)) {
      (process.exitValue() == 0) mustBe true
    }
    ()
  }


  "IndexedSimilarityService" must "disabled service never invokes the factory, starts the index or creates similarity threads (fresh JVM)" in {
    probe("disabled")
  }


  "IndexedSimilarityService" must "executor has exactly cores-minus-one named daemon workers (fresh JVM)" in {
    probe("executor")
  }


  it must "answer not ready while its sole worker is extracting the warm-up cohort (fresh JVM)" in {
    probe("readiness")
  }


  "IndexedSimilarityService" must "disabled service leaves the similarity data directory absent" in {
    val data       = AuditTestFiles.directory()
    val similarity = data.resolve("similarity")
    val audit      = similarity.resolve("audit").resolve("mtb")
    val s          = new IndexedSimilarityService[Monad,String,MTBPatientRecord,String](
      "MTB",
      new DB,
      () => throw new AssertionError("factory called"),
      environment,
      Some(audit.toFile),
      () => false
    )
    (!Files.exists(similarity)) mustBe true
    (await(s.indexPatient("p",None,"u")).isLeft) mustBe true
    (await(s.search(request("p"),"u")).isLeft) mustBe true
    (await(s.explain(ExplanationRequest.of(request("p"),Map.empty,"candidate"),"u")).isLeft) mustBe true
    s.indexState mustBe (RecordIndex.Idle)
    (!Files.exists(similarity)) mustBe true
  }


  "IndexedSimilarityService" must "eager build returns NotReady until the database promise completes, then audits every outcome exactly once" in {
    val db      = new DB
    val initial = Promise[Either[String,Seq[Query.Match[MTBPatientRecord,String]]]]()
    db.initial = Some(initial)
    val dir    = AuditTestFiles.directory()
    val metric = new Metric("test-first")
    val s      = service(db,dir,metric,new Metric("test-second",Set("partial")))
    eventually { db.queries.get mustBe (1) }
    s.indexState mustBe (RecordIndex.Building)
    s.config.defaultMetric mustBe ("test-first")
    (AuditTestFiles.lines(dir).isEmpty) mustBe true
    await(s.indexPatient("q",None,"u")) mustBe (Left(SimilarityError.NotReady))
    await(s.search(request("q"),"u")) mustBe (Left(SimilarityError.NotReady))
    AuditTestFiles.lines(dir).size mustBe (2)
    initial.success(
      Right(Vector("q","partial","adapter-broken").map(id => Query.Match(snapshot(id,1),None)))
    )
    eventually { s.indexState mustBe (RecordIndex.Ready) }
    val view = await(s.indexPatient("partial",None,"u")).toOption.get
    (view.metric == "test-first" && (view.patient \ "id").as[String] == "partial") mustBe true
    await(s.search(request("q"),"u")).toOption.get.results.map(_.patientId) mustBe (Vector("partial"))
    (await(s.indexPatient("partial",Some("test-second"),"u")).left.toOption
      .exists(_.isInstanceOf[SimilarityError.Invalid])) mustBe true
    (await(s.search(request("q",Some("unknown")),"u")).left.toOption
      .exists(_.isInstanceOf[SimilarityError.Invalid])) mustBe true
    (await(s.search(request("q").copy(contract = "old"),"u")).left.toOption
      .exists(_.isInstanceOf[SimilarityError.Incompatible])) mustBe true
    (await(s.indexPatient("absent",None,"u")).left.toOption
      .exists(_.isInstanceOf[SimilarityError.NotFound])) mustBe true
    (await(s.indexPatient("adapter-broken",None,"u")).left.toOption
      .exists(_.isInstanceOf[SimilarityError.NotFound])) mustBe true
    metric.failScore = true
    intercept[IllegalStateException] { await(s.search(request("partial"),"u")) }
    val logs = AuditTestFiles.lines(dir).map(Json.parse)
    logs.size mustBe (10)
    logs.map(j => (j \ "outcome").as[String]) mustBe (Vector(
      "NOT_READY",
      "NOT_READY",
      "OK",
      "OK",
      "INVALID",
      "INVALID",
      "INCOMPATIBLE",
      "NOT_FOUND",
      "NOT_FOUND",
      "ERROR"
    ))
    logs.map(j => (j \ "metric").get) mustBe (Vector(
      JsNull,
      JsNull,
      JsString("test-first"),
      JsString("test-first"),
      JsString("test-second"),
      JsString("unknown"),
      JsNull,
      JsNull,
      JsNull,
      JsNull
    ))
    (logs(3) \ "resultCount").as[Int] mustBe (1)
    (logs.zipWithIndex.forall {
      case (j,i) => (j \ "requestHmac").get != JsNull == Set(1,3,5,6,9)(i)
    }) mustBe true
    (metric.threads.asScala.nonEmpty && metric.threads.asScala.forall(
      _.matches("similarity-\\d+")
    )) mustBe true
    (s.config): Unit
    AuditTestFiles.lines(dir).size mustBe (10)
  }


  "IndexedSimilarityService" must "failed representations log once with their cause; adapter failures are left to the index logger" in {
    val db      = new DB
    val initial = Promise[Either[String,Seq[Query.Match[MTBPatientRecord,String]]]]()
    db.initial = Some(initial)
    val captured     = new CapturedLogger
    val indexedEntry = new AtomicReference[EngineEntry[String]]
    val dir          = AuditTestFiles.directory()
    val s            = new IndexedSimilarityService[Monad,String,MTBPatientRecord,String](
      "MTB",
      db,
      () => engine(new Adapter,new Metric("test-first",Set("partial")),new Metric("test-second")),
      environment,
      Some(dir.toFile),
      () => true
    ) {
      override val log: Logger = captured.logger
      override private[dip] def extractLogged(
        record: MTBPatientRecord
      ): EngineEntry[String] = {
        val entry = super.extractLogged(record)
        indexedEntry.set(entry)
        entry
      }
    }
    initial.success(Right(Vector("partial","adapter-broken").map(id => Query.Match(snapshot(id,1),None))))
    eventually { s.indexState mustBe (RecordIndex.Ready) }
    captured.lines.count(line =>
      line.contains("MTB") && line.contains("partial") && line.contains("test-first")
    ) mustBe (1)
    (!captured.lines.exists(_.contains("adapter-broken"))) mustBe true
    captured.lines.size mustBe (1)
    captured.throwables.size mustBe (1)
    (captured.throwables.head.getMessage.contains("Test representation failure")) mustBe true
    (!captured.lines.exists(_.contains("test-second"))) mustBe true
    (await(s.indexPatient("partial",Some("test-second"),"u")).isRight) mustBe true
    val extracted = indexedEntry.get
    (extracted.representationFailures.isEmpty) mustBe true
    extracted.reprs mustBe (Vector(None,Some("partial")))
    extracted.adapter mustBe ("partial")
    extracted.patientId mustBe ("partial")
    (await(s.indexPatient("partial",Some("test-second"),"u")).isRight) mustBe true
    captured.lines.size mustBe 1
    db.initial = None
    db.seed(snapshot("partial",2))
    (await(s.indexPatient("partial",Some("test-second"),"u")).isRight) mustBe true
    captured.lines.size mustBe 2
  }


  it must "refresh cached searches after plain database saves, deletes and direct writes" in {
    val db = new DB
    db.seed(snapshot("q",1))
    val s = service(db,AuditTestFiles.directory(),new Metric("test"))
    eventually { s.indexState mustBe RecordIndex.Ready }
    await(s.search(request("q"),"u")).toOption.get.results mustBe empty
    implicit val env: Monad[Future] = environment(SimilarityExecutor.executionContext)
    await(db.save(record("saved"))).isRight mustBe true
    await(s.search(request("q"),"u")).toOption.get.results.map(_.patientId) mustBe Vector("saved")
    await(db.delete(Id[Patient]("saved"))).isRight mustBe true
    await(s.search(request("q"),"u")).toOption.get.results mustBe empty
    db.seed(snapshot("direct",1))
    await(s.search(request("q"),"u")).toOption.get.results.map(_.patientId) mustBe Vector("direct")
  }


  "IndexedSimilarityService" must "flag is read for every call and a disabled instance can start when enabled" in {
    val db = new DB
    db.seed(snapshot("q",1))
    val dir     = AuditTestFiles.directory()
    val calls   = new AtomicInteger
    var enabled = false
    val s       = new IndexedSimilarityService[Monad,String,MTBPatientRecord,String](
      "MTB",
      db,
      () => {
        (calls.incrementAndGet()): Unit
        engine(new Adapter,new Metric("test"))
      },
      environment,
      Some(dir.toFile),
      () => enabled
    )
    (s.indexState == RecordIndex.Idle && calls.get == 0) mustBe true
    await(s.indexPatient("q",None,"u")) mustBe (Left(
      SimilarityError.NotFound("similarity search disabled")
    ))
    await(s.search(request("q"),"u")) mustBe (Left(SimilarityError.NotFound("similarity search disabled")))
    (await(s.explain(ExplanationRequest.of(request("q"),Map.empty,"candidate"),"u")).isLeft) mustBe true
    (AuditTestFiles.lines(dir).isEmpty && calls.get == 0) mustBe true
    enabled = true
    (await(s.indexPatient("q",None,"u"))): Unit
    eventually { s.indexState mustBe (RecordIndex.Ready) }
    (await(s.indexPatient("q",None,"u")).isRight && calls.get == 1) mustBe true
    val before = AuditTestFiles.lines(dir).size
    enabled = false
    (await(s.search(request("q"),"u")).isLeft) mustBe true
    AuditTestFiles.lines(dir).size mustBe (before)
  }


  "IndexedSimilarityService" must "engine construction failure propagates from an enabled constructor" in {
    val db = new DB
    intercept[IllegalArgumentException] {
      new IndexedSimilarityService[Monad,String,MTBPatientRecord,String](
        "MTB",
        db,
        () => throw new IllegalArgumentException("bad engine"),
        environment,
        None,
        () => true
      )
    }
  }


  "IndexedSimilarityService" must "EXPLAIN audits one ordered, candidate-bound line for each service outcome and chains across actions" in {
    val db      = new DB
    val initial = Promise[Either[String,Seq[Query.Match[MTBPatientRecord,String]]]]()
    db.initial = Some(initial)
    val dir       = AuditTestFiles.directory()
    val metric    = new Metric("test")
    val s         = service(db,dir,metric)
    val candidate = "private-comparison-candidate"
    val r         = ExplanationRequest.of(request("q"),Map.empty,candidate)
    await(s.explain(r,"u")) mustBe (Left(SimilarityError.NotReady))
    initial.success(
      Right(Vector("q","other-query",candidate).map(id => Query.Match(snapshot(id,1),None)))
    )
    eventually { s.indexState mustBe (RecordIndex.Ready) }
    (await(s.indexPatient("q",None,"u")).isRight) mustBe true
    (await(s.search(request("q"),"u")).isRight) mustBe true
    (await(s.explain(r,"u")).isRight) mustBe true
    (await(s.explain(r.copy(patientId = "private-absent"),"u")).left.toOption
      .exists(_.isInstanceOf[SimilarityError.NotFound])) mustBe true
    (await(s.explain(r.copy(rerank = Map("bad" -> JsNumber(1))),"u")).left.toOption
      .exists(_.isInstanceOf[SimilarityError.Invalid])) mustBe true
    await(s.explain(r.copy(search = r.search.copy(contract = "v0.2")),"u")) mustBe (Left(
      SimilarityError.Incompatible(List(Validation.Contract))
    ))
    metric.failScore = true
    intercept[IllegalStateException] {
      await(s.explain(r.copy(search = r.search.copy(indexPatientId = "other-query")),"u"))
    }
    val lines   = AuditTestFiles.lines(dir)
    val json    = lines.map(x => Json.parse(x).as[JsObject])
    val explain = json.filter(x => (x \ "action").as[String] == "EXPLAIN")
    explain.map(x => (x \ "outcome").as[String]) mustBe (Vector(
      "NOT_READY",
      "OK",
      "NOT_FOUND",
      "INVALID",
      "INCOMPATIBLE",
      "ERROR"
    ))
    val members = Vector(
      "ts",
      "user",
      "useCase",
      "action",
      "metric",
      "patientId",
      "outcome",
      "requestHmac",
      "candidateHmac",
      "resultCount",
      "prevHash"
    )
    (json.forall(_.fields.map(_._1) == members)) mustBe true
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(Files.readAllBytes(dir.resolve("audit.key")),"HmacSHA256"))
    explain.zipWithIndex.foreach {
      case (j,i) =>
        val id = if (i == 2) "private-absent" else candidate
        (j \ "candidateHmac").as[String] mustBe (AuditTestFiles.hex(
          mac.doFinal(id.getBytes(StandardCharsets.UTF_8))
        ))
        (j \ "resultCount").get mustBe ((if (i == 1) JsNumber(1) else JsNull))
    }
    (json
      .filterNot(x => (x \ "action").as[String] == "EXPLAIN")
      .forall(x => (x \ "candidateHmac").get == JsNull)) mustBe true
    (lines.forall(x => !x.contains(candidate) && !x.contains("private-absent"))) mustBe true
    lines.sliding(2).foreach { pair =>
      val expected = AuditTestFiles.hex(
        MessageDigest
          .getInstance("SHA-256")
          .digest(pair.head.getBytes(StandardCharsets.UTF_8))
      )
      (Json.parse(pair.last) \ "prevHash").as[String] mustBe (expected)
    }
  }

}
