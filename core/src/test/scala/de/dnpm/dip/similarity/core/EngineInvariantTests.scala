package de.dnpm.dip.similarity.core


import scala.collection.immutable.SeqMap
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._
import TestKit._


class EngineInvariantTests extends AnyFlatSpec with Matchers
{
  "Effective defaults" must "validate searches and explanations against the selected preset" in {
    val original = descriptor("weighted",true)
    val configured = original.copy(
      parameters = original.parameters.map(p =>
        if (p.kind == "WEIGHT_STEP")
          p.copy(default = JsNumber(0))
        else
          p
      ),
      presets = original.presets.map(p =>
        p.copy(values =
          p.values
            .updated("w.one",JsNumber(1))
        )
      )
    )
    val metric =
      new Weighted(configured) {
        override def validate(
          values: Map[String,JsValue]
        ): List[String] =
          if (values("w.one") == JsNumber(1))
            Nil
          else
            List("Ungültiges Gewicht.")
        override def queryFeatures(
          query: TestRecord,
          request: MetricRequest
        ): QueryDescription = {
          validate(request.parameters) mustBe Nil
          super.queryFeatures(query,request)
        }
      }
    val instance = engine(metric)
    val service = instance.bind(new Source(instance))
    val implicitPreset = request()
      .copy(preset = None)
    service.search(implicitPreset,"")
      .isRight mustBe true
    service.explain(ExplanationRequest.of(implicitPreset,Map.empty,"a"),"")
      .isRight mustBe true
    service.search(implicitPreset.copy(parameters = Map("w.one" -> JsNumber(0))),"")
      .isLeft mustBe true
    service.explain(
      ExplanationRequest.of(implicitPreset.copy(parameters = Map("w.one" -> JsNumber(0))),Map.empty,"a"),
      ""
    )
      .isLeft mustBe true
    service.explain(ExplanationRequest.of(implicitPreset,Map("w.one" -> JsNumber(0)),"a"),"")
      .isLeft mustBe
      true
  }

  "Preparation" must "retry after a transient failure without a cohort change" in {
    val failure = new IllegalStateException("temporary preparation failure")
    val metric =
      new TopK {
        override def prepare(
          cohort: Cohort[TestRecord]
        ): Prepared = {
          if (prepares.incrementAndGet() == 1)
            throw failure
          TestKit.Prepared(cohort.ids)
        }
      }
    val instance = engine(metric)
    val service = instance.bind(new Source(instance))
    intercept[IllegalStateException](service.search(request("top"),"")) mustBe failure
    service.search(request("top"),"")
      .isRight mustBe true
    service.search(request("top"),"")
      .isRight mustBe true
    metric.prepares.get mustBe 2
  }

  "Representations" must "retain the original failure beside each unavailable representation" in {
    val failure = new IllegalArgumentException("representation failure")
    val broken =
      new Weighted {
        override def represent(
          record: TestRecord
        ): TestRecord =
          throw failure
      }
    val entry = engine(broken,new Total)
      .entry(records.head)
    entry.reprs mustBe Vector(None,Some(records.head))
    entry.representationFailures mustBe Vector(Some(failure),None)
  }

  "Weighted descriptors" must "reject zero step weights and empty modalities at construction" in {
    val original = descriptor("weighted",true)
    val invalid = Vector(
      original.copy(aggregation = original.aggregation.copy(stepWeights = Some(Vector(0,0,0,0)))),
      original
        .copy(modalities = Vector.empty,parameters = original.parameters.filterNot(_.kind == "WEIGHT_STEP"))
    )
    invalid.foreach { configured =>
      intercept[IllegalArgumentException](engine(new Weighted(configured)))
    }
  }

  it must "report one weight error for missing or empty step weights" in {
    val original = descriptor("weighted",true)
    Vector(None,Some(Vector.empty[Int]))
      .foreach { weights =>
        val configured = original.copy(aggregation = original.aggregation.copy(stepWeights = weights))
        WeightedSum.checkDescriptor(configured)
          .filter(_.contains("stepWeights")) mustBe
          List("Invalid stepWeights")
        intercept[IllegalArgumentException](engine(new Weighted(configured)))
      }
  }

  "Request invariants" must "report invalid default presets as server failures on every path" in {
    val metric =
      new Weighted {
        override def defaultPreset(
          query: TestRecord
        ): String =
          "absent"
      }
    val instance = engine(metric)
    val service = instance.bind(new Source(instance))
    val query = request()
      .copy(preset = None)
    intercept[IllegalStateException](service.indexPatient("q",None,""))
    intercept[IllegalStateException](service.search(query,""))
    intercept[IllegalStateException](service.explain(ExplanationRequest.of(query,Map.empty,"a"),""))
  }

  "Query features" must "reject unknown modalities and duplicate ids on every path" in {
    val feature = QueryFeature("feature",Some("one"),"Feature",None,true,true,None)
    Vector(Vector(feature.copy(modality = Some("absent"))),Vector(feature,feature))
      .foreach { features =>
        val metric =
          new Weighted {
            override def queryFeatures(
              query: TestRecord,
              request: MetricRequest
            ): QueryDescription =
              QueryDescription(features,Nil,None)
          }
        val instance = engine(metric)
        val service = instance.bind(new Source(instance))
        intercept[IllegalStateException](service.indexPatient("q",None,""))
        intercept[IllegalStateException](service.search(request(),""))
        intercept[IllegalStateException](service.explain(
          ExplanationRequest.of(request(),Map.empty,"a"),
          ""
        ))
      }
  }
  "Exhaustive scans" must "reuse the score table when paging or changing the minimum label" in {
    val metric = new Probe
    val instance = engine(metric)
    val service = instance.bind(new Source(instance))
    service.search(
      request()
        .copy(limit = Some(1)),
      ""
    )
      .toOption
      .get.results.size mustBe 1
    service.search(
      request()
        .copy(limit = Some(3)),
      ""
    )
      .toOption
      .get.results.size mustBe 3
    service.search(
      request()
        .copy(limit = Some(3),minLabel = Some("yes")),
      ""
    )
      .toOption
      .get.results
      .size mustBe 2
    metric.scans mustBe 1
    instance.cacheEntries mustBe 1
  }

  "Score totals" must "accept the boundaries and reject larger magnitudes" in {
    val configured = descriptor("total",false)
    val cohort = Cohort(1L,Vector("private-patient"),Vector(()))
    Vector(-1e9,1e9)
      .foreach { total =>
        val builder = ScoreTable.builder(configured,cohort)
        builder.add(0,"yes",Vector.empty,Vector.empty,Some(total))
        builder.result()
          .total(0) mustBe Some(total)
      }
    Vector(-1e9 - 1,1e9 + 1)
      .foreach { total =>
        val builder = ScoreTable.builder(configured,cohort)
        intercept[IllegalStateException](builder.add(0,"yes",Vector.empty,Vector.empty,Some(total)))
      }
  }

  "Cohort errors" must "omit patient identifiers from exception messages" in {
    val configured = descriptor("total",false)
    val patient = "private-patient"
    val duplicate = Cohort(1L,Vector(patient,patient),Vector((),()))
    intercept[IllegalStateException](ScoreTable.positionsOf(configured,duplicate))
      .getMessage must
      not include patient
    val candidate = CandidateScore(patient,"yes",Vector.empty,Some(0.5),None)
    val empty = Cohort(1L,Vector.empty[String],Vector.empty[Unit])
    intercept[IllegalStateException](ScoreTable.from(configured,empty,MetricResult(Vector(candidate),Nil)))
      .getMessage must not include patient
  }

  "Numeric configuration" must "name malformed and negative result cache properties" in {
    val property = "dnpm.dip.similarity.cache.results"
    Vector("invalid","-1")
      .foreach { value =>
        TestKit.withCache(Some(value)) {
          intercept[IllegalArgumentException](engine(new Weighted))
            .getMessage must include(property)
        }
      }
  }

  "Aggregation strategies" must "resolve the registry once while retaining providers" in {
    val first = AggregationStrategy.registry
    (AggregationStrategy.registry eq first) mustBe true
    first.contains("TEST_SUM") mustBe true
  }

  "Pool invariants" must "throw server failures for missing active weights" in {
    val configured = descriptor("weighted",true)
    val parameters = Validation.complete(
      configured,
      Seq.empty,
      Some("score"),
      configured.parameters.filter(_.kind == "WEIGHT_STEP")
        .map(_.id -> JsNumber(0))
        .toMap
    )
    val profile = EffectiveProfile(configured.id,"score",parameters,SeqMap.empty,"no",1)
    intercept[IllegalStateException](WeightedSum.rerank(configured,Vector.empty,profile))
  }
}
