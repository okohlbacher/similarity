package de.dnpm.dip.similarity.rd


import scala.util.Random
import TestData._
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._


class RDPropertiesTests
extends AnyFlatSpec
with Matchers
{
  private lazy val c = cohort()


  private lazy val prepared = metric.prepare(c)


  private def repr(id: String): RDRepr =
    c.members(c.ids.indexOf(id))


  private def score(query: RDRepr,record: MetricRequest): IndexedSeq[CandidateScore] =
    metric.score(c,prepared,query,record).toOption.get.candidates


  private def allRequest(
    query: String = "RD-Q1",
    overrides: Map[String,JsValue] = Map.empty,
    states: Map[String,FeatureState.Value] = Map.empty
  ): MetricRequest =
    request("BALANCED",query,overrides,states)


  private def number(c: CandidateScore,scoringMetric: Int): Double =
    c.modalities(scoringMetric).s.get
  "RDProperties" must
    "labels and exhaustive counts are invariant under seeded weight vectors, including zero steps" in {
      val similarityService = service()
      val baseline = similarityService.search(search("RD-Q1","BALANCED"),"test").toOption.get
      val labels = baseline.results.map(record => record.patientId -> record.label).toMap
      val vectors =
        for {
          diagnosis <- 0 to 3
          phenotype <- 0 to 3
          genotype <- 0 to 3
          cl <- 0 to 3
          if diagnosis + phenotype + genotype + cl > 0
        }
          yield Vector(diagnosis,phenotype,genotype,cl)
      new Random(813L)
        .shuffle(vectors)
        .take(TestSettings.weightVectorCount)
        .foreach { weights =>
          val parameters =
            Vector("diagnosis","phenotype","genotype","clinical")
              .zip(weights)
              .map { case (scoringMetric,v) =>
                "weight." + scoringMetric -> JsNumber(v)
              }
              .toMap
          val changed = similarityService.search(search("RD-Q1","BALANCED",parameters),"test").toOption.get
          (changed.counts) mustBe (baseline.counts)
          (changed.results.map(record => record.patientId -> record.label).toMap) mustBe (labels)
        }
    }
  "RDProperties" must
    "MUST is conjunctive, respects each phenotype/genotype/clinical/diagnosis rule, and rejects four states" in {
      val query = repr("RD-Q1")
      val base = score(query,allRequest()).map(_.patientId).toSet
      val conditions = Vector("ph:T:S1.M1.L1","ge:SCN1A|c.1A>G","clin:age","clin:sex")
      val finalHits =
        conditions
          .take(3)
          .indices
          .foldLeft(base) { (previous,i) =>
            val states = conditions.take(i + 1).map(_ -> FeatureState.MUST).toMap
            val hits = score(query,allRequest(states = states))
            (hits.map(_.patientId).toSet.subsetOf(previous)) mustBe true
            hits.foreach { hit =>
              val candidate = repr(hit.patientId)
              (hpo.closure(candidate.leaves.map(_.code))("T:S1.M1.L1")) mustBe true
              if (i >= 1)
                (candidate.genotype.exists(_.gene == "SCN1A")) mustBe true
              if (i >= 2)
                (candidate.ageBand) mustBe (query.ageBand)
            }
            hits.map(_.patientId).toSet
          }
      finalHits.subsetOf(base) mustBe true
      (service()
        .search(search("RD-Q1","BALANCED",states = Some(conditions.map(_ -> FeatureState.MUST).toMap)),"test")
        .left
        .toOption
        .get
        .isInstanceOf[SimilarityError.Invalid]) mustBe true
      val dxQuery = repr("RD-P6")
      (score(dxQuery,allRequest("RD-P6",states = Map("dx:ORPHA:1234" -> FeatureState.MUST))).forall(hit =>
        Extraction.diagnosisCodes(repr(hit.patientId).diagnoses).exists(_.code == "ORPHA:1234")
      )) mustBe true
      val cap1 = allRequest(
        overrides = Map("genotype.maxRung" -> JsNumber(1)),
        states = Map("ge:SCN1A|c.1A>G" -> FeatureState.MUST)
      )
      (score(query,cap1).map(_.patientId)) mustBe (Vector("RD-P1"))
    }
  "RDProperties" must "IGNORE removes leaves after reduction and leaves the cohort null multiset unchanged" in {
    val query = repr("RD-Q1")
    val ignored = allRequest(states = Map("ph:T:S1.M1.L1" -> FeatureState.IGNORE))
    val a = score(query,ignored)
    val b = score(query.copy(leaves = query.leaves.filterNot(_.code == "T:S1.M1.L1")),allRequest())
    (a) mustBe (b)
    (metric.prepare(c)) mustBe (prepared)
    (metric.represent(records.find(adapter.patientId(_) == "RD-P1").get).leaves.map(_.code)) mustBe
      (query.leaves.map(_.code))
    val g = allRequest(states = Map("ge:SCN1A|c.1A>G" -> FeatureState.IGNORE))
    def scoreContent(candidates: IndexedSeq[CandidateScore]): IndexedSeq[CandidateScore] =
      candidates.map { candidate =>
        val modalities = candidate.modalities.map { modality =>
          modality.copy(explanation = modality.explanation.copy(notes = Vector.empty))
        }
        candidate.copy(modalities = modalities)
      }
    // The contract distinguishes ALL_IGNORED from NO_QUERY_DATA in its explanatory note.
    (scoreContent(score(query,g))) mustBe (scoreContent(score(query.copy(genotype = Vector.empty),allRequest())))
  }
  "RDProperties" must
    "raw phenotype, diagnosis and clinical are symmetric, self-similarity is one, and ladder scores are monotone" in {
      val record = allRequest()
      val query = repr("RD-Q1")
      Vector("RD-P1","RD-P2","RD-P3","RD-P4").foreach { id =>
        val candidate = repr(id)
        val ab = score(query,record).find(_.patientId == id).get
        val ba = score(candidate,record.copy(eligible = _ == "RD-Q1")).head
        Vector(0,1,3).foreach(i => (ab.modalities(i).s) mustBe (ba.modalities(i).s))
        val cap1 =
          score(query,allRequest(overrides = Map("genotype.maxRung" -> JsNumber(1)))).find(_.patientId == id).get
        (cap1.modalities(2).s.getOrElse(0.0) <= ab.modalities(2).s.getOrElse(0.0)) mustBe true
      }
      Vector("SYMMETRIC","ONE_SIDED").foreach { mode =>
        val self =
          score(query,allRequest(overrides = Map("phenotype.mode" -> JsString(mode))))
            .find(_.patientId == "RD-P1")
            .get
        Vector(1,2,3).foreach(i => (number(self,i)) mustBe (1))
      }
      val dxSelf = score(repr("RD-P5"),allRequest("RD-P5").copy(eligible = _ == "RD-P5")).head
      (dxSelf.modalities.forall(_.s.contains(1.0))) mustBe true
    }
  "RDProperties" must "phenotype bounds and null evidence are deterministic and monotone" in {
    val query = repr("RD-Q1")
    val base = score(query,allRequest())
    score(query,allRequest()) mustBe base
    val details = base.map(_.modalities(1).explanation.extra.get.as[RDPhenotypeDetail])
    details.foreach { d =>
      (d.dirQP.forall(v => v >= 0 && v <= 1)) mustBe true
      (d.negLog10p.forall(e => math.pow(10,-e) >= 1.0 / 2001 - 1e-12 && math.pow(10,-e) <= 1)) mustBe true
    }
    details
      .groupBy(_.nullBucket)
      .values
      .foreach { ds =>
        ds.filter(_.s.nonEmpty)
          .sortBy(_.s.get)
          .sliding(2)
          .foreach { pair =>
            if (pair.size == 2)
              (pair.head.negLog10p.get <= pair.last.negLog10p.get) mustBe true
          }
      }
  }
  "RDProperties" must
    "expert filter uses exactly step >= 2 and score >= 0.3; matchmaking shares a passing gene" in {
      def ms(scoringMetric: String,s: Option[Double]): (String,Option[Double],Boolean) =
        (scoringMetric,s,s.nonEmpty)
      (ExpertFilter.acceptsScores(
        Vector(ms("phenotype",Some(0.3))),
        Map("weight.phenotype" -> JsNumber(2))
      )) mustBe true
      (!ExpertFilter.acceptsScores(
        Vector(ms("phenotype",Some(0.299999))),
        Map("weight.phenotype" -> JsNumber(2))
      )) mustBe true
      (!ExpertFilter.acceptsScores(Vector(ms("phenotype",None)),Map("weight.phenotype" -> JsNumber(3)))) mustBe
        true
      (ExpertFilter.acceptsScores(Vector(ms("phenotype",None)),Map("weight.phenotype" -> JsNumber(1)))) mustBe
        true
      val similarityService = service()
      val expert =
        similarityService
          .search(search("RD-Q1","BALANCED",Map("allModalitiesMustMatch" -> JsBoolean(true))),"test")
          .toOption
          .get
      (expert.pool.isEmpty) mustBe true
      (expert.results.forall(_.modalities.filter(_.step.exists(_ >= 2)).forall(_.s.exists(_ >= 0.3)))) mustBe true
      val mm = score(repr("RD-Q2"),request("MATCHMAKING","RD-Q2"))
      (mm.forall(c => repr(c.patientId).genotype.exists(_.gene == "GENEA"))) mustBe true
      (mm.exists(_.patientId == "RD-P6")) mustBe true // incompatible inheritance remains eligible
    }
  "RDProperties" must
    "fixed denominator and dominance hold for generated weight vectors; pool reranking agrees with a fresh query" in {
      val similarityService = service()
      val base = similarityService.search(search("RD-Q1","BALANCED"),"test").toOption.get
      val random = new Random(99L)
      (0 until 12).foreach { _ =>
        val parameters =
          Vector("diagnosis","phenotype","genotype","clinical")
            .map(scoringMetric => "weight." + scoringMetric -> JsNumber(1 + random.nextInt(3)))
            .toMap
        val fresh = similarityService.search(search("RD-Q1","BALANCED",parameters),"test").toOption.get
        val profile = fresh.request
        val local = WeightedSum.rerank(metric.descriptor,base.pool.get.entries,profile)
        local.map(record => (record.patientId,record.S)) mustBe
          fresh.results.map(record => (record.patientId,record.S))
        val rows = fresh.results
        rows.foreach(a =>
          rows.foreach { b =>
            if (
              a.modalities
                .zip(b.modalities)
                .forall { case (x,y) =>
                  x.g.getOrElse(0.0) >= y.g.getOrElse(0.0)
                }
            )
              (a.S + 1e-12 >= b.S) mustBe true
          }
        )
      }
      val candidate = score(repr("RD-Q1"),allRequest()).find(_.patientId == "RD-P3").get
      val params = allRequest().parameters
      val before = WeightedSum.aggregate(metric.descriptor,params,candidate)
      val after = WeightedSum.aggregate(
        metric.descriptor,
        params,
        candidate.copy(modalities =
          candidate.modalities.updated(2,candidate.modalities(2).copy(s = Some(0),assessable = true))
        )
      )
      (before.S == after.S && before.C.get < after.C.get) mustBe true
    }
  "RDProperties" must
    "adding a descendant cannot lower one-sided phenotype direction; bucket boundaries include sizes above twenty" in {
      val query = repr("RD-Q1")
      val metricRequest = allRequest(overrides = Map("phenotype.mode" -> JsString("ONE_SIDED"))).copy(eligible =
        _ != "RD-Q1"
      )
      val sizes = Vector(1,3,5,7,10,15,21)
      val members = sizes.map(n => query.copy(leaves = leaf.take(n).map(id => Coded(id,hpo.terms(id).label))))
      val cc = Cohort(2L,Vector("RD-Q1") ++ sizes.map(n => s"size-$n"),Vector(query) ++ members)
      val result = metric.score(cc,metric.prepare(cc),query,metricRequest).toOption.get.candidates
      (result.map(_.modalities(1).explanation.extra.get.as[RDPhenotypeDetail].nullBucket.get.toString)) mustBe
        (Vector("1-2","3-4","5-6","7-9","10-14","15-20","15-20"))
      def directionFor(terms: Vector[String]): Double = {
        val candidate = query.copy(leaves = hpo.leaves(terms).map(id => Coded(id,hpo.terms(id).label)))
        val pair = Cohort(3L,Vector("RD-Q1","candidate"),Vector(query,candidate))
        metric
          .score(pair,metric.prepare(pair),query,metricRequest)
          .toOption
          .get
          .candidates
          .head
          .modalities(1)
          .explanation
          .extra
          .get
          .as[RDPhenotypeDetail]
          .dirQP
          .get
      }
      (directionFor(Vector("T:S1.M1","T:S1.M1.L1")) >= directionFor(Vector("T:S1.M1"))) mustBe true
    }

}
