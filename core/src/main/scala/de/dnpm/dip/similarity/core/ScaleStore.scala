package de.dnpm.dip.similarity.core


import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files,Path,Paths,StandardCopyOption}
import scala.jdk.CollectionConverters._
import scala.util.Try


/** Disk copy of the SCALED neighbourhood scales, one file per content digest, in the directory named by the system
  * property dnpm.dip.similarity.scales.dir (no persistence when unset). Lines: patient id, then one scale per
  * criterion, tab-separated. A missing or unreadable file means recomputation. */
object ScaleStore
{
  val property = "dnpm.dip.similarity.scales.dir"

  private def file(digest: String): Option[Path] =
    Option(System.getProperty(property)).filter(_.nonEmpty).map(Paths.get(_).resolve(s"scales-$digest.tsv"))

  def load(digest: String): Option[Map[String,Array[Double]]] =
    file(digest).filter(Files.isRegularFile(_)).flatMap(path =>
      Try(
        Files.readAllLines(path,UTF_8).asScala.map { line =>
          val fields = line.split('\t')
          fields.head -> fields.tail.map(_.toDouble)
        }.toMap
      ).toOption
    )

  // ponytail: one file per digest, never pruned; old files stay until the directory is cleaned.
  def save(digest: String, scales: Map[String,Array[Double]]): Unit =
    file(digest).foreach(path =>
      Try {
        Files.createDirectories(path.getParent)
        val tmp = Files.createTempFile(path.getParent,"scales-",".tmp")
        Files.write(tmp,scales.toSeq.sortBy(_._1).map { case (id,values) => (id +: values.map(_.toString)).mkString("\t") }.asJava,UTF_8)
        Files.move(tmp,path,StandardCopyOption.ATOMIC_MOVE,StandardCopyOption.REPLACE_EXISTING)
      }
    )
}
