package de.dnpm.dip.similarity.dip


import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{
  Files,
  Path
}
import scala.jdk.CollectionConverters._


object AuditTestFiles
{
  private val root = Files.createTempDirectory("audit-")


  sys.addShutdownHook {
    val paths = Files.walk(root)
    try paths.iterator().asScala.toVector.reverse.foreach(Files.delete(_))
    finally paths.close()
  }


  def directory(): Path =
    Files.createTempDirectory(root,"audit-")


  def lines(
    dir: Path
  ): Vector[String] = {
    val paths = Files.list(dir)
    try
      paths
        .iterator()
        .asScala
        .filter(_.getFileName.toString.endsWith(".jsonl"))
        .toVector
        .sortBy(_.getFileName.toString)
        .flatMap(p => Files.readAllLines(p,UTF_8).asScala)
    finally paths.close()
  }


  def hex(
    bytes: Array[Byte]
  ): String =
    bytes.map(b => f"${b & 0xff}%02x").mkString

}
