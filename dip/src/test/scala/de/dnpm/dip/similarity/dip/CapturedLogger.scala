package de.dnpm.dip.similarity.dip


import java.util.concurrent.CopyOnWriteArrayList
import org.slf4j.{
  Logger,
  Marker
}
import org.slf4j.event.Level
import org.slf4j.helpers.LegacyAbstractLogger
import scala.jdk.CollectionConverters._


/** A test logger avoids adding a logging backend to the library's dependencies. */
final class CapturedLogger
{
  private val messages = new CopyOnWriteArrayList[(Level,String)]()
  private val causes   = new CopyOnWriteArrayList[Throwable]()


  val logger: Logger = new LegacyAbstractLogger {
    override protected def getFullyQualifiedCallerName: String =
      null
    override def isTraceEnabled: Boolean =
      true
    override def isDebugEnabled: Boolean =
      true
    override def isInfoEnabled: Boolean =
      true
    override def isWarnEnabled: Boolean =
      true
    override def isErrorEnabled: Boolean =
      true
    override protected def handleNormalizedLoggingCall(
      level: Level,
      marker: Marker,
      message: String,
      arguments: Array[AnyRef],
      throwable: Throwable
    ): Unit = {
      messages.add(level -> message)
      if (throwable != null) causes.add(throwable)
      ()
    }
  }


  def lines: Vector[String] =
    messages.asScala.toVector.map(_._2)


  def errors: Vector[String] =
    messages.asScala.collect { case (Level.ERROR,message) => message }.toVector


  def infos: Vector[String] =
    messages.asScala.collect { case (Level.INFO,message) => message }.toVector


  def throwables: Vector[Throwable] =
    causes.asScala.toVector

}
