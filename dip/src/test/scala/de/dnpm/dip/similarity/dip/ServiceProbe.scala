package de.dnpm.dip.similarity.dip


import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit

import cats.Monad
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.similarity.core.{
  ExplanationRequest,
  SimilarityError
}
import scala.concurrent.Await
import scala.concurrent.duration._
import scala.jdk.CollectionConverters._


/** Runs lifecycle checks in a VM where another suite cannot have initialized the singleton pool. */
object ServiceProbe
{
  import IndexTestKit._


  def main(
    args: Array[String]
  ): Unit = {
    def threads =
      Thread.getAllStackTraces.keySet().asScala.filter(_.getName.matches("similarity-\\d+")).toVector
    assert(threads.isEmpty)
    if (args.head == "disabled") {
      val s = new IndexedSimilarityService[Monad,String,MTBPatientRecord,String](
        "MTB",
        new DB,
        () => throw new AssertionError("factory called"),
        environment,
        None,
        () => false
      )
      assert(s.indexState == RecordIndex.Idle)
      assert(Await.result(s.indexPatient("p",None,"u"),5.seconds).isLeft)
      assert(Await.result(s.search(request("p"),"u"),5.seconds).isLeft)
      assert(
        Await
          .result(s.explain(ExplanationRequest.of(request("p"),Map.empty,"candidate"),"u"),5.seconds)
          .isLeft
      )
      assert(s.indexState == RecordIndex.Idle && threads.isEmpty)
    } else if (args.head == "readiness") {
      val entered = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      val db = new DB
      db.seed(snapshot("p",1))
      val adapter = new Adapter {
        override def entry(
          record: MTBPatientRecord
        ): String = {
          entered.countDown()
          require(release.await(10,TimeUnit.SECONDS),"Test warm-up timed out")
          super.entry(record)
        }
      }
      val service = new IndexedSimilarityService[Monad,String,MTBPatientRecord,String](
        "MTB",
        db,
        () => engine(adapter,new Metric("test")),
        environment,
        None,
        () => true
      )
      try {
        assert(entered.await(10,TimeUnit.SECONDS))
        assert(Await.result(service.indexPatient("p",None,"u"),5.seconds) == Left(SimilarityError.NotReady))
        assert(Await.result(service.search(request("p"),"u"),5.seconds) == Left(SimilarityError.NotReady))
      } finally release.countDown()
      val deadline = 10.seconds.fromNow
      while (service.indexState != RecordIndex.Ready && deadline.hasTimeLeft()) Thread.sleep(10)
      assert(service.indexState == RecordIndex.Ready)
      assert(Await.result(service.indexPatient("p",None,"u"),5.seconds).isRight)
      assert(db.queries.get == 2)
      // Model generators start a non-daemon scheduler in this isolated test VM.
      System.exit(0)
    } else {
      val n       = math.max(1,Runtime.getRuntime.availableProcessors() - 1)
      val entered = new CountDownLatch(n)
      val release = new CountDownLatch(1)
      val extra   = new CountDownLatch(1)
      val ec      = SimilarityExecutor.executionContext
      try {
        (1 to n).foreach { _ =>
          ec.execute(() => {
            entered.countDown()
            assert(release.await(10,TimeUnit.SECONDS))
          })
        }
        assert(entered.await(10,TimeUnit.SECONDS))
        ec.execute(() => extra.countDown())
        assert(!extra.await(100,TimeUnit.MILLISECONDS))
        assert(threads.size == n && threads.forall(_.isDaemon))
        assert(threads.map(_.getName).toSet == (1 to n).map(i => s"similarity-$i").toSet)
      } finally release.countDown()
      assert(extra.await(10,TimeUnit.SECONDS))
      ec.shutdown()
    }
  }

}
