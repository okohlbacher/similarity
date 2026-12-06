package de.dnpm.dip.similarity.dip


import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicReference

import de.dnpm.dip.similarity.core.{
  ExplanationRequest,
  FeatureState,
  SearchRequest,
  UseCase,
  Validation
}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{
  Files,
  StandardOpenOption
}
import java.security.MessageDigest
import java.time.{
  Clock,
  Instant,
  ZoneId,
  ZoneOffset
}
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
import play.api.libs.json._
import scala.collection.immutable.ListMap
import scala.jdk.CollectionConverters._


class AuditLogTests
extends AnyFlatSpec
{
  import AuditTestFiles._


  class TestClock
  (
    var now: Instant
  )
  extends Clock
  {

    override def instant(): Instant =
      now


    override def getZone: ZoneId =
      ZoneOffset.UTC


    override def withZone(
      zone: ZoneId
    ): Clock =
      Clock.fixed(now,zone)

  }


  private val request = Json.obj(
    "featureStates" -> Json.obj("private-gene-symbol" -> "MUST"),
    "parameters"    -> Json.obj("private-code" -> "private-display-text")
  )


  private def entry(
    metric: Option[String] = Some("test-metric")
  ): AuditLog.Entry =
    AuditLog.Entry("user",AuditLog.Action.Search,"p",metric,Some(request),None,"OK",Some(2))


  "AuditLog" must "fallback explanation line has null digests and never discloses the candidate" in {
    val captured = new CapturedLogger
    val audit    = new AuditLog(None,"MTB",logger = Some(captured.logger))
    audit.record(entry().copy(action = AuditLog.Action.Explain,candidate = Some("private-candidate")))
    val json = captured.lines.filter(_.startsWith("{")).map(Json.parse)
    json.size mustBe (1)
    ((json.head \ "requestHmac").get == JsNull && (json.head \ "candidateHmac").get == JsNull) mustBe true
    (!captured.lines.exists(_.contains("private-candidate"))) mustBe true
    captured.errors.count(_.startsWith("{")) mustBe (1)
    (captured.infos.isEmpty) mustBe true
  }


  "AuditLog" must "ordered compact records use a request HMAC, owner-only persistent key, and a chain across days/restarts" in {
    val dir   = directory()
    val clock = new TestClock(Instant.parse("2026-12-03T23:59:59.123Z"))
    val audit = new AuditLog(Some(dir.toFile),"MTB",clock)
    audit.record(entry())
    val key      = Files.readAllBytes(dir.resolve("audit.key"))
    val creation = Files.getLastModifiedTime(dir.resolve("audit.key"))
    key.length mustBe (32)
    if (AuditTestPermissions.supportsPosix(dir))
      AuditTestPermissions.check(dir.resolve("audit.key"),"rw-------")
    audit.record(entry(None).copy(outcome = "INVALID",resultCount = None))
    clock.now = Instant.parse("2026-12-04T00:00:00Z")
    audit.record(entry())
    new AuditLog(Some(dir.toFile),"MTB",clock)
      .record(entry().copy(action = AuditLog.Action.IndexPatient,request = None))
    Files.readAllBytes(dir.resolve("audit.key")).toVector mustBe (key.toVector)
    Files.getLastModifiedTime(dir.resolve("audit.key")) mustBe (creation)
    val all = lines(dir)
    all.size mustBe (4)
    Files.readAllLines(dir.resolve("audit-2026-12-03.jsonl")).size mustBe (2)
    Files.readAllLines(dir.resolve("audit-2026-12-04.jsonl")).size mustBe (2)
    val json = all.map(s => Json.parse(s).as[JsObject])
    (json.head \ "ts").as[String] mustBe ("2026-12-03T23:59:59.123Z")
    (json(2) \ "ts").as[String] mustBe ("2026-12-04T00:00:00.000Z")
    (json.forall(
      _.keys == Set(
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
    )) mustBe true
    json.head.fields.map(_._1) mustBe (Vector(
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
    ))
    (json.head \ "prevHash").as[String] mustBe ("0" * 64)
    all.sliding(2).foreach { pair =>
      val expected = hex(MessageDigest.getInstance("SHA-256").digest(pair.head.getBytes(UTF_8)))
      (Json.parse(pair.last) \ "prevHash").as[String] mustBe (expected)
    }
    val mac = Mac.getInstance("HmacSHA256")
    mac.init(new SecretKeySpec(key,"HmacSHA256"))
    val canonical = Json.obj(
      "parameters"    -> (request \ "parameters").get,
      "featureStates" -> (request \ "featureStates").get
    )
    (json.head \ "requestHmac").as[String] mustBe (hex(
      mac.doFinal(Json.stringify(canonical).getBytes(UTF_8))
    ))
    ((json(1) \ "metric").get == JsNull && (json(1) \ "resultCount").get == JsNull) mustBe true
    (json.last \ "requestHmac").get mustBe (JsNull)
    (all.forall(s =>
      !s.contains("private-") && !s.contains("featureStates") && !s.contains("parameters")
    )) mustBe true
    (all.forall(s => s == Json.stringify(Json.parse(s)))) mustBe true
  }


  "AuditLog" must "an unwritable directory is retried and recovery is logged once" in {
    val dir = directory()
    assume(AuditTestPermissions.supportsPosix(dir))
    val captured = new CapturedLogger
    val audit    = new AuditLog(Some(dir.toFile),"MTB",logger = Some(captured.logger))
    AuditTestPermissions.withoutWrite(dir) {
      assume(!Files.isWritable(dir))
      audit.record(entry().copy(patientId = "failed"))
    }
    audit.record(entry().copy(patientId = "recovered"))
    audit.record(entry().copy(patientId = "following"))
    val all = lines(dir).map(Json.parse)
    all.map(json => (json \ "patientId").as[String]) mustBe (Vector("recovered","following"))
    captured.errors.map(Json.parse).map(json => (json \ "patientId").as[String]) mustBe (Vector("failed"))
    captured.infos mustBe (Vector("Audit file writing resumed"))
  }


  "AuditLog" must "a directory creation failure is retried on the next record" in {
    val dir = directory().resolve("audit")
    (Files.createFile(dir)): Unit
    val captured = new CapturedLogger
    val audit    = new AuditLog(Some(dir.toFile),"MTB",logger = Some(captured.logger))
    audit.record(entry())
    Files.delete(dir)
    audit.record(entry())
    lines(dir).size mustBe (1)
    captured.errors.size mustBe (1)
    captured.infos.size mustBe (1)
  }


  "AuditLog" must "an unterminated day file is separated before appending and chains its last bytes" in {
    for (fragment <- Vector(false,true)) {
      val dir   = directory()
      val clock = Clock.fixed(Instant.parse("2026-12-04T12:00:00Z"),ZoneOffset.UTC)
      val audit = new AuditLog(Some(dir.toFile),"MTB",clock)
      audit.record(entry())
      val day     = dir.resolve("audit-2026-12-04.jsonl")
      val first   = lines(dir).head
      val tail    = if (fragment) "{\"ts\":\"interrupted" else first
      val content = if (fragment) first + "\n" + tail else tail
      (Files.write(day,content.getBytes(UTF_8),StandardOpenOption.TRUNCATE_EXISTING)): Unit
      audit.record(entry())
      val all = lines(dir)
      all.size mustBe ((if (fragment) 3 else 2))
      all(all.size - 2) mustBe (tail)
      val expected = hex(MessageDigest.getInstance("SHA-256").digest(tail.getBytes(UTF_8)))
      (Json.parse(all.last) \ "prevHash").as[String] mustBe (expected)
      Files.readAllBytes(day).last mustBe ('\n'.toByte)
    }
  }


  "AuditLog" must "an incomplete UTF-8 tail allows a complete chained record on the same or next day" in {
    for (nextDay <- Vector(false,true)) {
      val dir      = directory()
      val clock    = new TestClock(Instant.parse("2026-12-04T12:00:00Z"))
      val captured = new CapturedLogger
      val audit    = new AuditLog(Some(dir.toFile),"MTB",clock,Some(captured.logger))
      audit.record(entry().copy(user = "Jörg"))
      val day      = dir.resolve("audit-2026-12-04.jsonl")
      val fragment = "{\"user\":\"".getBytes(UTF_8) ++ Array(0xc3.toByte)
      (Files.write(day,fragment,StandardOpenOption.APPEND)): Unit
      val before = Files.readAllBytes(day)
      if (nextDay) clock.now = clock.now.plusSeconds(86400)
      audit.record(entry().copy(patientId = "after-fragment"))
      val output = if (nextDay) dir.resolve("audit-2026-12-05.jsonl") else day
      val bytes  = Files.readAllBytes(output)
      bytes.last mustBe ('\n'.toByte)
      val start = bytes.lastIndexOf('\n'.toByte,bytes.length - 2) + 1
      val line  = Json.parse(bytes.slice(start,bytes.length - 1))
      (line \ "patientId").as[String] mustBe ("after-fragment")
      (line \ "prevHash").as[String] mustBe (hex(MessageDigest.getInstance("SHA-256").digest(fragment)))
      if (nextDay) Files.readAllBytes(day).toVector mustBe (before.toVector)
      else bytes.take(before.length + 1).toVector mustBe ((before :+ '\n'.toByte).toVector)
      (captured.errors.isEmpty) mustBe true
    }
  }


  for (action <- Vector(AuditLog.Action.Search,AuditLog.Action.Explain)) {
    "AuditLog" must s"$action request HMAC uses table order and code-point-sorted maps without changing the audit line" in {
      val dir   = directory()
      val clock = Clock.fixed(Instant.parse("2026-12-05T12:00:00Z"),ZoneOffset.UTC)
      val audit = new AuditLog(Some(dir.toFile),"MTB",clock)
      // Eight keys exceed Scala's small-map representation; the last two distinguish
      // code-point order from UTF-16 order. Include a shared prefix as well.
      val keys = Vector("a","aa","b","c","d","z","\uE000","\uD800\uDC00")
      def body(
        order: Vector[String]
      ): JsObject = {
        val parameters = ListMap.from(order.map(_ -> JsNumber(1)))
        val states     = ListMap.from(order.map(_ -> FeatureState.IGNORE))
        val search     = SearchRequest(
          Validation.Contract,
          UseCase.MTB,
          "p",
          Some("test-metric"),
          Some("preset"),
          parameters,
          Some(states),
          Some("LOW"),
          Some(50)
        )
        if (action == AuditLog.Action.Search) Json.toJson(search).as[JsObject]
        else Json.toJson(ExplanationRequest.of(search,parameters,"private-candidate")).as[JsObject]
      }
      val original  = body(keys)
      val reordered = body(keys.reverse)
      original mustBe (reordered)
      (Json.stringify(original) != Json.stringify(reordered)) mustBe true
      val canonical = Json.obj(
        "contract"       -> Validation.Contract,
        "useCase"        -> "MTB",
        "indexPatientId" -> "p",
        "metric"         -> "test-metric",
        "preset"         -> "preset",
        "parameters"     -> JsObject(keys.map(_ -> JsNumber(1))),
        "featureStates"  -> JsObject(keys.map(_ -> JsString("IGNORE"))),
        "minLabel"       -> "LOW",
        "limit"          -> 50
      ) ++
        (if (action == AuditLog.Action.Explain)
           Json.obj("rerank" -> JsObject(keys.map(_ -> JsNumber(1))),"patientId" -> "private-candidate")
         else Json.obj())
      val maps =
        if (action == AuditLog.Action.Explain) Vector("parameters","featureStates","rerank")
        else Vector("parameters","featureStates")
      val changed = maps.map { name =>
        val value = if (name == "featureStates") JsString("MUST") else JsNumber(2)
        original + (name -> (original.value(name).as[JsObject] + ("a" -> value)))
      }
      val requests = Vector(original,reordered,JsObject(reordered.fields.reverse)) ++ changed
      requests.foreach(r =>
        audit.record(
          entry().copy(
            action = action,
            request = Some(r),
            candidate = if (action == AuditLog.Action.Explain) Some("private-candidate") else None
          )
        )
      )
      val all = lines(dir)
      all.size mustBe (requests.size)
      val json = all.map(s => Json.parse(s).as[JsObject])
      val mac  = Mac.getInstance("HmacSHA256")
      mac.init(new SecretKeySpec(Files.readAllBytes(dir.resolve("audit.key")),"HmacSHA256"))
      val expected = hex(mac.doFinal(Json.stringify(canonical).getBytes(UTF_8)))
      (json.take(3).forall(j => (j \ "requestHmac").as[String] == expected)) mustBe true
      (json.drop(3).forall(j => (j \ "requestHmac").as[String] != expected)) mustBe true
      val candidate =
        if (action == AuditLog.Action.Explain)
          JsString(hex(mac.doFinal("private-candidate".getBytes(UTF_8))))
        else JsNull
      json.zipWithIndex.foreach {
        case (line,i) =>
          val prev =
            if (i == 0) "0" * 64
            else hex(MessageDigest.getInstance("SHA-256").digest(all(i - 1).getBytes(UTF_8)))
          val expectedLine = Json.obj(
            "ts"            -> "2026-12-05T12:00:00.000Z",
            "user"          -> "user",
            "useCase"       -> "MTB",
            "action"        -> action.toString,
            "metric"        -> "test-metric",
            "patientId"     -> "p",
            "outcome"       -> "OK",
            "requestHmac"   -> (line \ "requestHmac").get,
            "candidateHmac" -> candidate,
            "resultCount"   -> 2,
            "prevHash"      -> prev
          )
          all(i) mustBe (Json.stringify(expectedLine))
      }
    }
  }


  "AuditLog" must "first use of a new day resumes the most recent earlier nonempty file" in {
    val dir   = directory()
    val first = Instant.parse("2026-12-01T00:00:00Z")
    new AuditLog(Some(dir.toFile),"RD",Clock.fixed(first,ZoneOffset.UTC)).record(entry())
    (Files.createFile(dir.resolve("audit-2026-12-02.jsonl"))): Unit
    new AuditLog(Some(dir.toFile),"RD",Clock.fixed(first.plusSeconds(3 * 86400L),ZoneOffset.UTC))
      .record(entry())
    val all = lines(dir)
    all.size mustBe (2)
    (Json.parse(all.last) \ "prevHash").as[String] mustBe (hex(
      MessageDigest.getInstance("SHA-256").digest(all.head.getBytes(UTF_8))
    ))
  }


  "AuditLog" must "new audit day files have owner-only read/write permissions on POSIX filesystems" in {
    val root  = directory()
    val dir   = root.resolve("parent").resolve("audit")
    val clock = Clock.fixed(Instant.parse("2026-12-04T12:00:00Z"),ZoneOffset.UTC)
    val day   = dir.resolve("audit-2026-12-04.jsonl")
    (!Files.exists(day)) mustBe true
    new AuditLog(Some(dir.toFile),"MTB",clock).record(entry())
    Files.readAllLines(day).size mustBe (1)
    if (AuditTestPermissions.supportsPosix(dir)) {
      AuditTestPermissions.check(dir,"rwx------")
      AuditTestPermissions.check(dir.getParent,"rwx------")
      AuditTestPermissions.check(day,"rw-------")
      AuditTestPermissions.check(dir.resolve("audit.key"),"rw-------")
    }
  }


  "AuditLog" must "key publication preserves an existing valid key even after the initial existence check races" in {
    val dir    = directory()
    val path   = dir.resolve("audit.key")
    val winner = Array.fill[Byte](32)(7)
    (Files.write(path,winner)): Unit
    AuditLog.publishKey(path)
    Files.readAllBytes(path).toVector mustBe (winner.toVector)
    val files = Files.list(dir)
    try files.iterator().asScala.map(_.getFileName.toString).toSet mustBe (Set("audit.key"))
    finally files.close()
  }


  "AuditLog" must "concurrent calls each append one valid chained line" in {
    val dir     = directory()
    val audit   = new AuditLog(Some(dir.toFile),"MTB")
    val threads = (1 to 12).map { _ => new Thread(() => (1 to 10).foreach(_ => audit.record(entry()))) }
    threads.foreach(_.start())
    threads.foreach(_.join())
    val all = lines(dir)
    all.size mustBe (120)
    all.sliding(2).foreach { pair =>
      (Json.parse(pair.last) \ "prevHash")
        .as[String] mustBe (hex(MessageDigest.getInstance("SHA-256").digest(pair.head.getBytes(UTF_8))))
    }
  }


  "AuditLog" must "missing/uncreatable directories and corrupt keys never escape record" in {
    new AuditLog(None,"MTB").record(entry())
    val dir   = directory()
    val file  = Files.createFile(dir.resolve("regular-file"))
    val audit = new AuditLog(Some(file.toFile),"MTB")
    audit.record(entry())
    audit.record(entry())
    (Files.write(dir.resolve("audit.key"),Array[Byte](1,2))): Unit
    new AuditLog(Some(dir.toFile),"MTB").record(entry())
    (lines(dir).isEmpty) mustBe true
  }


  "AuditLog" must "an append failure falls back once and the next call resumes the last persisted hash" in {
    val dir   = directory()
    val clock = Clock.fixed(Instant.parse("2026-12-04T12:00:00Z"),ZoneOffset.UTC)
    val audit = new AuditLog(Some(dir.toFile),"MTB",clock)
    audit.record(entry())
    val path  = dir.resolve("audit-2026-12-04.jsonl")
    val saved = dir.resolve("saved-line")
    (Files.move(path,saved)): Unit
    Files.createDirectory(path): Unit // Deterministic append failure even when run as root.
    audit.record(entry().copy(outcome = "ERROR"))
    Files.delete(path)
    (Files.move(saved,path)): Unit
    audit.record(entry())
    val all = lines(dir)
    all.size mustBe (2)
    (Json.parse(all.last) \ "prevHash").as[String] mustBe (hex(
      MessageDigest.getInstance("SHA-256").digest(all.head.getBytes(UTF_8))
    ))
  }


  "AuditLog" must "two instances sharing a normalized directory append one chain" in {
    val dir    = directory()
    val first  = new AuditLog(Some(dir.toFile),"MTB")
    val second = new AuditLog(Some(dir.resolve(".").toFile),"RD")
    first.record(entry())
    second.record(entry())
    val threads = Vector(first,second).map(a => new Thread(() => (1 to 30).foreach(_ => a.record(entry()))))
    threads.foreach(_.start())
    threads.foreach(_.join())
    val all = lines(dir)
    all.size mustBe (62)
    all.sliding(2).foreach { pair =>
      (Json.parse(pair.last) \ "prevHash")
        .as[String] mustBe (hex(MessageDigest.getInstance("SHA-256").digest(pair.head.getBytes(UTF_8))))
    }
  }


  "AuditLog" must "an empty key falls back without throwing and a repaired key is retried" in {
    val dir = directory()
    (Files.createFile(dir.resolve("audit.key"))): Unit
    val audit = new AuditLog(Some(dir.toFile),"MTB")
    audit.record(entry())
    audit.record(entry())
    (lines(dir).isEmpty) mustBe true
    (Files.write(dir.resolve("audit.key"),Array.fill[Byte](32)(7))): Unit
    audit.record(entry())
    lines(dir).size mustBe (1)
  }


  "AuditLog" must "key publication never exposes an empty or partially written key" in {
    val failure = new AtomicReference[Throwable]()
    for (_ <- 1 to 40) {
      val dir      = directory()
      val done     = new AtomicBoolean(false)
      val ready    = new CountDownLatch(1)
      val observer = new Thread(() => {
        ready.countDown()
        while (!done.get()) {
          val key = dir.resolve("audit.key")
          if (Files.exists(key)) {
            try Files.readAllBytes(key).length mustBe (32)
            catch { case t: Throwable => failure.compareAndSet(null,t); () }
          }
        }
      })
      observer.start()
      ready.await()
      try new AuditLog(Some(dir.toFile),"MTB").record(entry())
      finally { done.set(true); observer.join() }
    }
    withClue(Option(failure.get()).map(_.toString).getOrElse("")) { (failure.get() == null) mustBe true }
  }

}
