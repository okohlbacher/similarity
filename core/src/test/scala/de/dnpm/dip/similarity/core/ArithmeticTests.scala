package de.dnpm.dip.similarity.core


import scala.collection.immutable.SeqMap
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._
import TestKit._


class ArithmeticTests extends AnyFlatSpec with Matchers
{
  private val d = descriptor("arithmetic",true)
  private def values(
    steps: IndexedSeq[Int]
  ): Map[String,JsValue] =
    d.parameters.map(p => p.id -> p.default)
      .toMap ++ modalities.zip(steps)
      .map {
        case (m,s) => "w." + m.id -> JsNumber(s)
      }
  private def candidate(
    id: String,
    scores: IndexedSeq[Option[Double]],
    label: String = "no"
  ): CandidateScore =
    CandidateScore(
      id,
      label,
      modalities.zip(scores)
        .zipWithIndex
        .map {
          case ((m,s),i) => ModalityScore(m.id,s,s.isDefined,i,explanation)
        },
      None,
      None
    )
  private def aggregate(
    id: String,
    scores: IndexedSeq[Option[Double]],
    steps: IndexedSeq[Int] = Vector(1,1,1)
  ): AggregatedRow =
    WeightedSum.aggregate(d,values(steps),candidate(id,scores))
  "Arithmetic" must "match weighted scores with exact intermediate inputs" in {
    val vectors = Vector(
      (Vector(2,3,2,0,1),Vector(Some(0.7),Some(0.4),Some(1.0),None,Some(0.92)),0.668333,1.0),
      (
        Vector(2,3,2,0,1),
        Vector(Some(0.0),Some(0.35 / (0.35 + 1.65 + 0.825)),Some(0.5),None,Some(0.34)),
        0.204956,
        1.0
      ),
      (Vector(2,3,1,0,1),Vector(Some(0.7),Some(0.5),Some(1.0),None,Some(0.88)),0.648,1.0),
      (Vector(0,3,3,0,1),Vector(Some(0.4),Some(1.0),Some(1.0),None,Some(0.2)),0.927273,1.0),
      (
        Vector(2,2,1,3,1),
        Vector(Some(0.7),Some(1.35 / (1.35 + 0.65 + 0.825)),Some(0.0),Some(2.0 / 3),Some(0.84)),
        0.592843,
        1.0
      ),
      (Vector(2,2,2,2,1),Vector(Some(1.0),Some(0.0),Some(1.0),Some(0.0),Some(0.94)),0.533846,1.0),
      (
        Vector(2,3,2,0,1),
        Vector(Some(0.7),Some(1.3 / (1.3 + 1.7 + 0.85)),None,None,Some(0.92)),
        0.392359,
        0.75
      ),
      (Vector(2,3,2,0,1),Vector(Some(0.7),None,None,None,Some(0.64)),0.228333,1.0 / 3),
      (
        Vector(2,3,1,0,1),
        Vector(Some(1.0),Some(0.6 / (0.6 + 1.4 + 0.7)),Some(0.0),None,Some(0.92)),
        0.503111,
        1.0
      ),
      (Vector(2,3,1,0,1),Vector(Some(0.0),Some(0.0),Some(0.0),None,Some(0.06)),0.006,1.0)
    )
    vectors.foreach {
      case (steps,scores,s,c) =>
        val mods = scores.indices
          .map(i => Modality(s"m$i",s"M$i","x"))
        val ps = mods.map(m => d.parameters.head
          .copy(id = m.id,modality = Some(m.id)))
        val desc = d.copy(modalities = mods,parameters = ps)
        val v =
          ps.zip(steps)
            .map {
              case (p,step) => p.id -> JsNumber(step)
            }
            .toMap
        val cs = CandidateScore(
          "p",
          "no",
          mods.zip(scores)
            .zipWithIndex
            .map {
              case ((m,x),i) => ModalityScore(m.id,x,x.isDefined,i,explanation)
            },
          None,
          None
        )
        val a = WeightedSum.aggregate(desc,v,cs)
        (math.abs(a.S - s) < 1e-6) mustBe true
        (math.abs(a.C.get - c) < 1e-12) mustBe true
        val engineDescriptor = desc
          .copy(presets = Vector(Preset("score","Standard",SortMode.SCORE,SeqMap.empty,false)))
        val metric =
          new Weighted(engineDescriptor) {
            override def queryFeatures(
              q: TestRecord,
              r: MetricRequest
            ): QueryDescription =
              QueryDescription(
                mods.map(m => QueryFeature(m.id,Some(m.id),m.label,None,true,false,None)),
                Nil,
                None
              )
            override def score(
              cohort: Cohort[TestRecord],
              prepared: Unit,
              q: TestRecord,
              r: MetricRequest
            ): Either[SimilarityError,MetricResult] =
              Right(
                MetricResult(
                  cohort.ids.filter(r.eligible)
                    .map(id => cs.copy(patientId = id)),
                  Nil
                )
              )
          }
        val e = engine(metric)
        val result =
          e.bind(new Source(e))
            .search(
              request("arithmetic")
                .copy(parameters = v),
              ""
            )
            .toOption
            .get
        (math.abs(result.results.head
          .S - s) < 1e-6) mustBe true
        (math.abs(result.results.head
          .C.get - c) < 1e-12) mustBe true
    }
    // Exact phenotype derivation with fixed denominator 9.
    val phenotype = ((4.0 / 3) / 3 + 2.0 / 3.375) / 2
    val rd = WeightedSum
      .aggregate(d,values(Vector(3,2,1)),candidate("r",Vector(Some(phenotype),Some(0.7),Some(0.25))))
    (math.abs(rd.S - 0.549177) < 1e-6) mustBe true
  }
  "Arithmetic" must "accumulate weights without integer overflow" in {
    val desc = d.copy(aggregation =
      d.aggregation.copy(stepWeights = Some(Vector(0,1500000000,1500000001,Int.MaxValue)))
    )
    val v = values(Vector(1,1,1))
    (WeightedSum.checkRequest(desc,v)
      .isEmpty) mustBe true
    val a = WeightedSum.aggregate(desc,v,candidate("p",Vector(Some(1),None,Some(0.5))))
    (a.S == 0.5 && a.C.contains(2.0 / 3)) mustBe true
  }
  "Arithmetic" must "use exact phenotype fractions and fixed denominators" in {
    val mods = (0 until 4)
      .map(i => Modality(s"r$i",s"R$i","x"))
    val ps = mods.map(m => d.parameters.head
      .copy(id = m.id,modality = Some(m.id)))
    val desc = d.copy(modalities = mods,parameters = ps)
    val diagnose = Vector(0,3,2,1)
    val matchmake = Vector(0,2,3,1)
    val same = Vector(3,2,1,1)
    val r5 = (2.9375 / 3.1875 + 2.9375 / 3.25) / 2
    val r6 = 2.875 / 3.1875
    val r7 = (2.625 / 3.125 + 2.625 / 3.25) / 2
    val vectors = Vector(
      (diagnose,Vector(None,Some(1.0),Some(1.0),Some(1.0)),1.0,1.0),
      (diagnose,Vector(None,Some(((4.0 / 3) / 3 + 2.0 / 3.375) / 2),Some(0.7),Some(0.25)),0.549177,1.0),
      (diagnose,Vector(None,Some(0.0),None,Some(0.5)),0.055556,2.0 / 3),
      (matchmake,Vector(None,Some(7.0 / 9),Some(0.7),Some(0.5)),0.703704,1.0),
      (diagnose,Vector(None,Some(r5),Some(0.3),Some(0.5)),0.662615,1.0),
      (matchmake,Vector(None,Some(r6),Some(0.3),Some(0.75)),0.550654,1.0),
      (same,Vector(Some(1.0),Some(r7),Some(0.7),Some(0.25)),0.842154,1.0),
      (diagnose,Vector(None,Some(1.0),Some(1.0),Some(0.5)),0.944444,1.0),
      (matchmake,Vector(None,None,Some(0.7),Some(0.5)),0.444444,2.0 / 3)
    )
    vectors.foreach {
      case (steps,scores,s,c) =>
        val v =
          ps.zip(steps)
            .map {
              case (p,step) => p.id -> JsNumber(step)
            }
            .toMap
        val cs = CandidateScore(
          "p",
          "no",
          mods.zip(scores)
            .zipWithIndex
            .map {
              case ((m,x),i) => ModalityScore(m.id,x,x.isDefined,i,explanation)
            },
          None,
          None
        )
        val a = WeightedSum.aggregate(desc,v,cs)
        (math.abs(a.S - s) < 1e-6) mustBe true
        (math.abs(a.C.get - c) < 1e-12) mustBe true
    }
  }
  "Arithmetic" must "emit null inactive lists, zero exhausted bounds and complete pool labels" in {
    val v = values(Vector(1,0,1))
    val rows = Vector(
      aggregate("a",Vector(Some(1),None,None)),
      aggregate("b",Vector(Some(0.5),None,None))
    )
    val (entries,data) =
      WeightedSum.pool(d,v,rows)
        .get
    val pool = data.as[WeightedSumPool]
    (pool.scoreListSize == 2 && entries.size == 2) mustBe true
    pool.lists(1) mustBe PoolList("two",None,None,None)
    pool.lists.head mustBe PoolList("one",Some(2),Some(0),Some(0))
    pool.lists(2) mustBe PoolList("three",Some(0),Some(0),Some(0))
  }
  "Arithmetic" must "apply the configured pool size at candidate and overflow boundaries" in {
    val desc = d.copy(aggregation = d.aggregation.copy(poolListSize = Some(200)))
    val v = values(Vector(1,0,0))
    def rows(
      n: Int
    ) =
      (1 to n)
        .map(i => aggregate(f"p$i%04d",Vector(Some(0.5),None,None)))
    val (_,exhausted) =
      WeightedSum.pool(desc,v,rows(200))
        .get
    exhausted.as[WeightedSumPool]
      .lists.head mustBe PoolList("one",Some(200),Some(0),Some(0))
    val (_,oneOutside) =
      WeightedSum.pool(desc,v,rows(201))
        .get
    oneOutside.as[WeightedSumPool]
      .lists.head mustBe PoolList("one",Some(200),Some(0.5),Some(1))
    for (n <- Vector(400,401)) {
      val (_,data) =
        WeightedSum.pool(desc,v,rows(n))
          .get
      val lists =
        data.as[WeightedSumPool]
          .lists
      (lists.head
        .tieOverflow.contains(n - 200)) mustBe true
    }
  }
  "Arithmetic" must "bound rounded score ties using the maximum raw score outside the pool" in {
    val v = values(Vector(1,0,0))
    val rows = Vector(
      aggregate("a",Vector(Some(0.400000003),None,None)),
      aggregate("b",Vector(Some(0.400000003),None,None)),
      aggregate("z",Vector(Some(0.40000000349),None,None))
    )
    val (_,data) =
      WeightedSum.pool(d,v,rows)
        .get
    val lists =
      data.as[WeightedSumPool]
        .lists
    (lists.head
      .tau.contains(0.40000000349)) mustBe true
    (lists.head
      .tieOverflow.contains(1)) mustBe true
  }
  "Arithmetic" must "preserve scores, assessability and explanations when reranking" in {
    val e = engine(new Weighted)
    val r =
      e.bind(new Source(e))
        .search(request(),"")
        .toOption
        .get
    val p = r.request.copy(parameters = r.request.parameters ++ Map("w.one" -> JsNumber(3)))
    val rows = WeightedSum.rerank(d,r.pool.get
      .entries,p)
    rows.foreach { row =>
      val old =
        r.pool.get
          .entries.find(_.patientId == row.patientId)
          .get
      row.label mustBe old.label
      (row.modalities.zip(old.modalities)
        .forall {
          case (a,b) => a.s == b.s && a.g == b.g && a.assessable == b.assessable && a.rowItems == b.rowItems
        }) mustBe true
    }
  }
}
