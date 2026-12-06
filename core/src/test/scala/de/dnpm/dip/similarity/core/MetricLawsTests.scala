package de.dnpm.dip.similarity.core


import scala.collection.immutable.ListMap
import scala.collection.mutable.ArrayBuffer
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._
import TestKit._


// Explanations equal visible rows; invisible candidates yield NotFound, and reranking without a pool yields Invalid.
class MetricLawsTests extends AnyFlatSpec with Matchers
{
  "MetricLaws" must "name the property when row sampling configuration is malformed" in {
    val e = engine(new Weighted)
    val service = e.bind(new Source(e))
    val r = request()
    val result =
      service.search(r,"")
        .toOption
        .get
    withRows("invalid") {
      val error = intercept[IllegalArgumentException] {
        MetricLaws.rowsLaws(service,r,result,e.config.metrics.head,1L)
      }
      (error.getMessage.contains(MetricLaws.rowSampleProperty)) mustBe true
    }
  }
  private def withRows[A](
    value: String
  )(
      run: => A
  ): A = {
    val before = sys.props.get(MetricLaws.rowSampleProperty)
    sys.props.update(MetricLaws.rowSampleProperty,value)
    try run
    finally
      before match {
        case Some(v) => sys.props.update(MetricLaws.rowSampleProperty,v)
        case None =>
          sys.props.remove(MetricLaws.rowSampleProperty)
          ()
      }
  }
  "MetricLaws" must "sample boundary and seeded interior rows and visit every row when configured" in {
    val base = descriptor("weighted",true)
    val m = new Weighted(base.copy(aggregation = base.aggregation.copy(poolListSize = Some(100))))
    val e = engine(m)
    val cohort =
      records ++ (0 until 20)
        .map(i => TestRecord(f"extra-$i%02d",Set("A"),"x"))
    val s = e.bind(new Source(e,cohort))
    val r = request()
    val result =
      s.search(r,"")
        .toOption
        .get
    val visited = ArrayBuffer.empty[(Map[String,JsValue],String)]
    val counting =
      new SimilarityService[SimilarityEngine.Id] {
        def config: SimilarityConfig =
          s.config
        def indexPatient(
          id: String,
          metric: Option[String],
          user: String
        ): Either[SimilarityError,IndexPatientView] =
          s.indexPatient(id,metric,user)
        def search(
          r: SearchRequest,
          user: String
        ): Either[SimilarityError,SearchResult] =
          s.search(r,user)
        def explain(
          r: ExplanationRequest,
          user: String
        ): Either[SimilarityError,ExplanationResult] = {
          val answer = s.explain(r,user)
          if (answer.isRight)
            visited += r.rerank -> r.patientId
          answer
        }
      }
    def check(
      value: String,
      seed: Long
    ): Vector[(Map[String,JsValue],String)] =
      withRows(value) {
        visited.clear()
        (MetricLaws.rowsLaws(counting,r,result,m.descriptor,seed)
          .isEmpty) mustBe true
        visited.toVector
      }
    val sampled = check("3",7L)
    sampled mustBe check("3",7L)
    (sampled != check("3",8L)) mustBe true
    (sampled.size == 10 && sampled.distinct
      .size == 10) mustBe true
    for (
      group <-
        sampled.groupBy(_._1)
          .values
    ) {
      val rows =
        if (group.head
          ._1.isEmpty)
          result.results
        else {
          val profile = result.request.copy(parameters = result.request.parameters ++ group.head
            ._1)
          WeightedSum.rerank(m.descriptor,result.pool.get
            .entries,profile)
            .take(profile.limit)
            .zipWithIndex
            .map {
              case (x,i) => x.copy(rank = i + 1)
            }
        }
      (group.map(_._2)
        .contains(rows.head
        .patientId)) mustBe true
      (group.map(_._2)
        .contains(rows.last
        .patientId)) mustBe true
    }
    check("0",7L)
      .size mustBe 4
    check("all",7L)
      .size mustBe 2 * result.results.size
    check("100",7L) mustBe check("all",7L)
  }
  "MetricLaws" must "reject changed signed zero and changed profile member order" in {
    val m =
      new Weighted {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          super.score(c,p,q,r)
            .map(x =>
              x.copy(candidates =
                x.candidates.map(c => c.copy(modalities = c.modalities.map(_.copy(s = Some(0.0)))))
              )
            )
      }
    val e = engine(m)
    val s = e.bind(new Source(e))
    val r = request()
    val result =
      s.search(r,"")
        .toOption
        .get
    def changed(
      zero: Boolean
    ) =
      new SimilarityService[SimilarityEngine.Id] {
        def config: SimilarityConfig =
          s.config
        def indexPatient(
          id: String,
          metric: Option[String],
          user: String
        ): Either[SimilarityError,IndexPatientView] =
          s.indexPatient(id,metric,user)
        def search(
          r: SearchRequest,
          user: String
        ): Either[SimilarityError,SearchResult] =
          s.search(r,user)
        def explain(
          r: ExplanationRequest,
          user: String
        ): Either[SimilarityError,ExplanationResult] =
          s
            .explain(r,user)
            .map { x =>
              if (zero)
                x.copy(row = x.row.copy(modalities = x.row.modalities.map(_.copy(s = Some(-0.0)))))
              else if (r.rerank.nonEmpty)
                x.copy(request =
                  x.request.copy(parameters =
                    ListMap.from(x.request.parameters.toSeq
                      .reverse)
                  )
                )
              else
                x
            }
      }
    for (zero <- Vector(true,false)) {
      (MetricLaws.rowsLaws(changed(zero),r,result,m.descriptor,7L)
        .contains("law 5/6: explained row differs from visible row")) mustBe true
    }
  }
  "MetricLaws" must "detect scan warnings differing from the reference score" in {
    val m =
      new Weighted {
        override def scan(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,Scan] =
          super.scan(c,p,q,r)
            .map(s => new Scan(s.table,Nil,s.explain))
      }
    (MetricLaws.check(new Adapter,m,records,7L)
      .exists(_.startsWith("law 1:"))) mustBe true
  }
  "MetricLaws" must "compare raw bits including signed zero in explanations" in {
    val m =
      new Weighted {
        override def score(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,MetricResult] =
          super.score(c,p,q,r)
            .map(x =>
              x.copy(candidates =
                x.candidates.map(c => c.copy(modalities = c.modalities.map(_.copy(s = Some(0.0)))))
              )
            )
        override def explain(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest,
          ps: IndexedSeq[Int]
        ): Either[SimilarityError,IndexedSeq[CandidateScore]] =
          super.explain(c,p,q,r,ps)
            .map(_.map(c => c.copy(modalities = c.modalities.map(_.copy(s = Some(-0.0))))))
      }
    (MetricLaws.check(new Adapter,m,records,7L)
      .exists(_.startsWith("law 2:"))) mustBe true
  }
  "MetricLaws" must "catch cycles originating in scan, explain and score" in {
    val metrics = Vector(
      new Weighted {
        override def scan(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest
        ): Either[SimilarityError,Scan] =
          scan(c,p,q,r)
            .map(identity)
      },
      new Weighted {
        override def explain(
          c: Cohort[TestRecord],
          p: Unit,
          q: TestRecord,
          r: MetricRequest,
          ps: IndexedSeq[Int]
        ): Either[SimilarityError,IndexedSeq[CandidateScore]] =
          explain(c,p,q,r,ps)
            .map(identity)
      }
    )
    metrics.foreach(m =>
      (MetricLaws.check(new Adapter,m,records,7L)
        .exists(_.contains("define score directly"))) mustBe true
    )
  }
}
