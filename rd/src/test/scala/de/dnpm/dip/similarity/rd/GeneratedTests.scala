package de.dnpm.dip.similarity.rd


import scala.util.Random
import TestData._
import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._


class GeneratedTests
extends AnyFlatSpec
with Matchers
{
  "Generated" must "extraction on generated records is canonical and independent of record feature order" in {
    val scoringMetric = new DipRDV0(RDResources.load())
    GeneratedRecords
      .generatedRecords
      .foreach { record =>
        val repr = scoringMetric.represent(record)
        (repr.genotype.nonEmpty) mustBe true
        (repr.genotype.exists(_.gene == "SCN1A")) mustBe true
        (repr.leaves.map(_.code)) mustBe (repr.leaves.map(_.code).distinct.sorted(Scoring.codePointOrdering))
        val recordJson = Json.toJsObject(record)
        val shuffled =
          (
            recordJson ++
              Json.obj(
                "diagnoses" -> (recordJson \ "diagnoses").as[Vector[JsValue]].reverse,
                "hpoTerms" -> (recordJson \ "hpoTerms").as[Vector[JsValue]].reverse,
                "ngsReports" -> (recordJson \ "ngsReports").as[Vector[JsValue]].reverse
              )
          ).as[RDPatientRecord]
        (scoringMetric.represent(shuffled)) mustBe (repr)
        (adapter.entry(shuffled)) mustBe (adapter.entry(record))
      }
  }
  "Generated" must "MetricLaws on generated RD records reports no violations" in {
    (
      MetricLaws.check(new RDAdapter,new DipRDV0(RDResources.load()),GeneratedRecords.generatedRecords,813L)
    ) mustBe (Nil)
  }
  "Generated" must "law queries exercise every preset and varying genotype scores with default feature states" in {
    val scoringMetric = new DipRDV0(RDResources.load())
    val patientRecords = GeneratedRecords.generatedRecords
    val similarityService = service(patientRecords,scoringMetric)
    val queries = patientRecords.sortBy(adapter.patientId)(Scoring.codePointOrdering).take(5)
    val results = scoringMetric
      .descriptor
      .presets
      .flatMap { preset =>
        val searches = queries.map(query =>
          similarityService.search(search(adapter.patientId(query),preset.id,states = None),"coverage").toOption.get
        )
        withClue(preset.id) {
          (searches.exists(_.counts.eligible.exists(_ > 0))) mustBe true
        }
        searches
      }
    (results
      .flatMap(_.results)
      .flatMap(_.modalities.filter(_.modality == "genotype").flatMap(_.s))
      .distinct
      .size >= 2) mustBe true
  }
  "Generated" must
    "shuffled cohort yields identical JSON and generated scores obey range, self exclusion and count laws" in {
      val patientRecords = GeneratedRecords.generatedRecords.take(30)
      val scoringMetric = new DipRDV0(RDResources.load())
      val a = service(patientRecords,scoringMetric)
      val b = service(new Random(23L).shuffle(patientRecords),scoringMetric)
      val metricRequest = search(adapter.patientId(patientRecords.head),"BALANCED")
      val first = a.search(metricRequest,"test").toOption.get
      (Json.stringify(Json.toJson(first))) mustBe (Json.stringify(Json.toJson(b.search(metricRequest,"test").toOption.get)))
      (first.counts.checked) mustBe (29)
      (first.counts.byLabel.get.values.sum) mustBe (first.counts.eligible.get)
      (!first.results.exists(_.patientId == metricRequest.indexPatientId)) mustBe true
      (!first.pool.get.entries.exists(_.patientId == metricRequest.indexPatientId)) mustBe true
      first
        .results
        .foreach { record =>
          (record.S >= 0 && record.S <= record.C.get && record.C.get <= 1) mustBe true
          record.modalities.foreach(s => (s.s.forall(v => v >= 0 && v <= 1) && s.g == s.s) mustBe true)
        }
    }
}
