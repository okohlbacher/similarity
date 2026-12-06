package de.dnpm.dip.similarity.dip


import java.util.concurrent.{
  Executors,
  ThreadFactory
}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{
  ExecutionContext,
  ExecutionContextExecutorService
}


/** Keeps CPU-bound scoring off Play's dispatcher with max(1, processors - 1) daemon threads and an unbounded queue. */
object SimilarityExecutor
{

  lazy val executionContext: ExecutionContextExecutorService = {
    val counter = new AtomicInteger(0)
    val factory = new ThreadFactory {
      def newThread(
        runnable: Runnable
      ): Thread = {
        val thread = new Thread(runnable,s"similarity-${counter.incrementAndGet()}")
        thread.setDaemon(true)
        thread
      }
    }
    ExecutionContext.fromExecutorService(
      Executors.newFixedThreadPool(math.max(1,Runtime.getRuntime.availableProcessors() - 1),factory)
    )
  }

}
