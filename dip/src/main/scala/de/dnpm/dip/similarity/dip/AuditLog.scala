package de.dnpm.dip.similarity.dip


import de.dnpm.dip.util.Logging
import java.io.File
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{
  FileAlreadyExistsException,
  Files,
  Path,
  StandardOpenOption
}
import java.nio.file.attribute.{
  FileAttribute,
  PosixFilePermissions
}
import java.security.{
  MessageDigest,
  SecureRandom
}
import java.time.{
  Clock,
  ZoneOffset
}
import java.time.format.DateTimeFormatterBuilder
import java.util.Arrays
import java.util.concurrent.ConcurrentHashMap
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec
import org.slf4j.Logger
import play.api.libs.json._
import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal


/** Appends synchronous DSYNC JSON lines in README field order; request content and candidate ids use keyed digests. */
// Plain SHA-256 links expose middle edits/deletions but cannot prove an unrewritten history or an intact tail.
// Back up audit.key beside the daily files to retain HMAC verification; file failures fall back to error logging and retry.
final class AuditLog
(
  dir: Option[File],
  useCase: String,
  clock: Clock = Clock.systemUTC(),
  logger: Option[Logger] = None
)
extends Logging
{
  private val timestamp = new DateTimeFormatterBuilder()
    .appendInstant(3)
    .toFormatter
  private val auditLogger = logger.getOrElse(log)
  private var failed      = false
  private val warned      = mutable.Set.empty[String]
  private val directory   = dir.map { file =>
    file.toPath
      .toAbsolutePath
      .normalize()
  }


  private val state = directory
    .map(AuditLog.states.computeIfAbsent(_,_ => new AuditLog.DirState))
    .getOrElse(new AuditLog.DirState)


  private lazy val key: Array[Byte] = {
    val path = directory.get.resolve("audit.key")
    if (!Files.exists(path)) AuditLog.publishKey(path)
    val bytes = Files.readAllBytes(path)
    require(bytes.length == 32,"Invalid audit key length")
    bytes
  }


  private def hex(
    bytes: Array[Byte]
  ): String =
    bytes
      .map(byte => f"${byte & 0xff}%02x")
      .mkString


  private def digest(
    line: Array[Byte]
  ): String =
    hex(MessageDigest.getInstance("SHA-256").digest(line))


  private def lastLine(
    path: Path
  ): Option[Array[Byte]] = {
    val bytes = Files.readAllBytes(path)
    val end   = bytes.lastIndexWhere(_ != '\n'.toByte) + 1
    if (end == 0) None
    else {
      val start = bytes.lastIndexOf('\n'.toByte,end - 1) + 1
      Some(bytes.slice(start,end))
    }
  }


  private def previous(
    directory: Path,
    today: String
  ): String = {
    val files = Files.list(directory)
    val candidates =
      try
        files
          .iterator()
          .asScala
          .filter { path =>
            val name = path.getFileName.toString
            name.matches("audit-\\d{4}-\\d{2}-\\d{2}\\.jsonl") && name <= today
          }
          .toVector
          .sortBy(_.getFileName.toString)
          .reverse
      finally files.close()
    candidates.iterator
      .flatMap(lastLine)
      .take(1)
      .toVector
      .headOption
      .map(digest)
      .getOrElse("0" * 64)
  }


  private def fields(
    entry: AuditLog.Entry,
    ts: String,
    hmac: Option[String],
    candidate: Option[String]
  ): JsObject = Json.obj(
    "ts"            -> ts,
    "user"          -> entry.user,
    "useCase"       -> useCase,
    "action"        -> entry.action.toString,
    "metric"        -> entry.metric.fold[JsValue](JsNull)(JsString.apply),
    "patientId"     -> entry.patientId,
    "outcome"       -> entry.outcome,
    "requestHmac"   -> hmac.fold[JsValue](JsNull)(JsString.apply),
    "candidateHmac" -> candidate.fold[JsValue](JsNull)(JsString.apply),
    "resultCount"   -> entry.resultCount.fold[JsValue](JsNull)(n => JsNumber(n))
  )


  def record(
    entry: AuditLog.Entry
  ): Unit =
    state.lock.synchronized {
      try {
        val now = clock.instant()
        val ts  = timestamp.format(now)
        if (dir.isEmpty) {
          warn("no writable audit directory")
          fallback(entry,ts)
        } else
          try {
            val path = directory.get
            Files.createDirectories(path,AuditLog.ownerOnly(path,"rwx------"): _*): Unit
            // Create the key before the first audited call, even when it has no request digest.
            val mac = Mac.getInstance("HmacSHA256")
            mac.init(new SecretKeySpec(key,"HmacSHA256"))
            val hmac = entry.request.map { request =>
              val canonical = Json.stringify(AuditLog.canonicalRequest(request))
              hex(mac.doFinal(canonical.getBytes(UTF_8)))
            }
            val name    = s"audit-${now.atZone(ZoneOffset.UTC).toLocalDate}.jsonl"
            val day     = path.resolve(name)
            val options = Set(
              StandardOpenOption.CREATE,
              StandardOpenOption.WRITE,
              StandardOpenOption.APPEND,
              StandardOpenOption.DSYNC
            )
            val channel = Files.newByteChannel(day,options.asJava,AuditLog.ownerOnly(path): _*)
            try {
              val needsNewline = {
                val reader = FileChannel.open(day,StandardOpenOption.READ)
                try {
                  val size = reader.size()
                  val tail = ByteBuffer.allocate(1)
                  size > 0 && reader.read(tail,size - 1) == 1 && tail.get(0) != '\n'.toByte
                } finally reader.close()
              }
              val prevHash = state.chain
                .collect { case (file,hash) if file == name && !needsNewline => hash }
                .getOrElse(previous(path,name))
              val candidate = entry.candidate
                .filter(_ => entry.action == AuditLog.Action.Explain)
                .map(id => hex(mac.doFinal(id.getBytes(UTF_8))))
              val line =
                Json.stringify(fields(entry,ts,hmac,candidate) + ("prevHash" -> JsString(prevHash)))
              val prefix = if (needsNewline) "\n" else ""
              val bytes  = ByteBuffer.wrap((prefix + line + "\n").getBytes(UTF_8))
              while (bytes.hasRemaining) channel.write(bytes): Unit
              state.chain = Some(name -> digest(line.getBytes(UTF_8)))
              if (failed) {
                auditLogger.info("Audit file writing resumed")
                failed = false
              }
            } finally channel.close()
          } catch {
            case NonFatal(e) =>
              state.chain = None
              warn(e.getClass.getName + ": " + Option(e.getMessage).getOrElse(""))
              fallback(entry,ts)
          }
      } catch { case NonFatal(e) => auditLogger.error("Audit record failed",e) }
    }


  private def warn(
    reason: String
  ): Unit =
    if (warned.add(reason)) {
      auditLogger.warn(s"Audit file unavailable: $reason")
    }


  private def fallback(
    entry: AuditLog.Entry,
    ts: String
  ): Unit = {
    failed = true
    auditLogger.error(Json.stringify(fields(entry,ts,None,None)))
  }

}


object AuditLog
{

  private val requestMembers = Vector(
    "contract",
    "useCase",
    "indexPatientId",
    "metric",
    "preset",
    "parameters",
    "featureStates",
    "minLabel",
    "limit",
    "rerank",
    "patientId"
  )


  private val requestMaps = Set("parameters","featureStates","rerank")


  // Audit canonicalisation is independent of descriptor order and wire member order.
  // Non-BMP ids must retain code-point order so existing request HMACs remain stable.
  private def canonicalRequest(
    request: JsValue
  ): JsValue =
    request match {
      case obj: JsObject =>
        val ordered = requestMembers.flatMap { name =>
          val member = obj.value.get(name)
          member.map { value =>
            val canonical = value match {
              case map: JsObject if requestMaps(name) =>
                JsObject(map.fields.sortWith {
                  case ((left,_),(right,_)) =>
                    Arrays.compare(left.codePoints().toArray,right.codePoints().toArray) < 0
                })
              case other => other
            }
            name -> canonical
          }
        }
        val remaining = obj.fields.filterNot { case (name,_) => requestMembers.contains(name) }
        JsObject(ordered ++ remaining)
      case other => other
    }


  private def ownerOnly(
    directory: Path,
    permissions: String = "rw-------"
  ): Array[FileAttribute[_]] = {
    val existing = Iterator
      .iterate(directory)(_.getParent)
      .takeWhile(_ != null)
      .find(Files.exists(_))
      .get
    if (Files.getFileStore(existing).supportsFileAttributeView("posix"))
      Array(PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString(permissions)))
    else Array.empty[FileAttribute[_]]
  }


  // A hard link publishes the complete key atomically and never replaces a winner
  // from another process. The temporary file is on the same filesystem.
  private[dip] def publishKey(
    path: Path
  ): Unit = {
    val bytes = new Array[Byte](32)
    new SecureRandom().nextBytes(bytes)
    val tmp = Files.createTempFile(path.getParent,".audit-key-",".tmp",ownerOnly(path.getParent): _*)
    try {
      Files.write(tmp,bytes,StandardOpenOption.WRITE): Unit
      try { Files.createLink(path,tmp): Unit }
      catch { case _: FileAlreadyExistsException => () }
    } finally { Files.deleteIfExists(tmp): Unit }
  }


  private final class DirState
  {
    val lock                           = new Object
    var chain: Option[(String,String)] = None
  }


  private val states = new ConcurrentHashMap[Path,DirState]()


  object Action
  extends Enumeration
  {
    val IndexPatient = Value("INDEX_PATIENT")
    val Search       = Value("SEARCH")
    val Explain      = Value("EXPLAIN")
  }


  final case class Entry
  (
    user: String,
    action: Action.Value,
    patientId: String,
    metric: Option[String],
    request: Option[JsValue],
    candidate: Option[String],
    outcome: String,
    resultCount: Option[Int]
  )

}
