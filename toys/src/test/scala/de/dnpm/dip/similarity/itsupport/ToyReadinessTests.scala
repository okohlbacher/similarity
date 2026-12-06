package de.dnpm.dip.similarity.itsupport


import java.util.concurrent.TimeUnit
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._


class ToyReadinessTests
extends AnyFlatSpec
{

  private class DelayedGeneJaccard
  extends ToyGeneJaccard[Set[String]](identity)
  {
    var delayMs: Long = 0L


    override def represent(
      record: Set[String]
    ): Repr = {
      Thread.sleep(delayMs)
      super.represent(record)
    }

  }


  "ToyReadiness" must "delayed representation preserves the genes and can be turned off" in {
    val metric    = new DelayedGeneJaccard
    val genes     = Set("TP53","KRAS")
    val unchanged = metric.represent(genes)
    val delayMs   = 80L
    metric.delayMs = delayMs
    val start   = System.nanoTime()
    val actual  = metric.represent(genes)
    val elapsed = System.nanoTime() - start
    withClue(s"Only waited $elapsed ns") { (elapsed >= TimeUnit.MILLISECONDS.toNanos(delayMs)) mustBe true }
    actual mustBe (unchanged)
    metric.delayMs = 0L
    metric.represent(genes) mustBe (unchanged)
  }

}
