package de.dnpm.dip.similarity.rd


import org.scalatest.Assertion
import TestData._
import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._


class ViewsJsonTests
extends AnyFlatSpec
with Matchers
{
  // Expected resources hold full explanations of the contract-example rows.
  private def example(name: String,directory: String = "contract-examples"): JsValue = {
    val in = getClass.getResourceAsStream(s"/$directory/$name")
    try Json.parse(in)
    finally in.close()
  }


  private def members(recordJson: JsValue): Vector[Vector[String]] =
    recordJson match {
      case o: JsObject =>
        Vector(o.keys.toVector) ++ o.values.toVector.flatMap(members)
      case JsArray(xs) =>
        xs.toVector.flatMap(members)
      case _ =>
        Vector.empty
    }


  private def roundTrip[A: Format](recordJson: JsValue): Assertion = {
    val written = Json.toJson(recordJson.as[A])
    (written) mustBe (recordJson)
    (members(written)) mustBe (members(recordJson))
  }


  private def detailRoundTrip[A: Format](recordJson: JsValue): Assertion = {
    val format = implicitly[Format[A]]
    val extra = recordJson.as[JsObject]
    (format.reads(extra - "type").isError) mustBe true
    (format.reads(extra ++ Json.obj("type" -> "unknown")).isError) mustBe true
    (format.reads(extra ++ Json.obj("type" -> JsNull)).isError) mustBe true
    (Json.stringify(format.writes(recordJson.as[A])).startsWith("{\"type\":")) mustBe true
    roundTrip[A](recordJson)
  }
  "ViewsJson" must
    "typed RD summary, overview and all extras round-trip the contract examples including member order" in {
      val index = example("rd-index-patient.json")
      roundTrip[RDSummary]((index \ "patient").get)
      val result = example("rd-search-result.json")
      roundTrip[RDOverview]((result \ "overview").get)
      val rows = (result \ "results").as[Vector[JsValue]] ++ (result \ "pool" \ "entries").as[Vector[JsValue]]
      rows.foreach { record =>
        roundTrip[RDSummary]((record \ "summary").get)
      }
      val explained = example("rd-explanation-result.json")
      roundTrip[ExplanationResult](explained)
      (example("rd-search-result.json","expected").as[Vector[JsValue]] :+ (explained \ "row").get).foreach { record =>
        (record \ "modalities")
          .as[Vector[JsValue]]
          .foreach { scoringMetric =>
            val extra = (scoringMetric \ "explanation" \ "extra").get
            (extra \ "type").as[String] match {
              case "rd-diagnosis" =>
                detailRoundTrip[RDDiagnosisDetail](extra)
              case "rd-phenotype" =>
                detailRoundTrip[RDPhenotypeDetail](extra)
              case "rd-genotype" =>
                detailRoundTrip[RDGenotypeDetail](extra)
              case "rd-clinical" =>
                detailRoundTrip[RDClinicalDetail](extra)
              case t =>
                fail(t)
            }
          }
      }
      roundTrip[SearchRequest](example("rd-search-request.json"))
    }
  "ViewsJson" must
    "engine config equals contract example; fixed index agrees in every data-independent member" in {
      val engine = new SimilarityEngine(adapter,Seq(metric),metric.descriptor.id,Limits())
      val expected = example("rd-config.json")
      (Json.toJson(engine.config)) mustBe (expected)
      (members(Json.toJson(engine.config))) mustBe (members(expected))
      val actual = Json.toJson(service().indexPatient("RD-Q1",None,"test").toOption.get)
      val index = example("rd-index-patient.json")
      Vector(
        "contract",
        "useCase",
        "patientId",
        "metric",
        "resources",
        "defaultPreset",
        "request",
        "presetFeatureStates",
        "labelLegend",
        "queryAssessable",
        "warnings"
      ).foreach(k =>
        withClue(k) {
          ((actual \ k).get) mustBe ((index \ k).get)
        }
      )
      val actualFeatures = (actual \ "queryFeatures").as[Vector[JsObject]]
      val expectedFeatures = (index \ "queryFeatures").as[Vector[JsObject]]
      (actualFeatures.map(_ - "display")) mustBe (expectedFeatures.map(_ - "display"))
      (members(actual)) mustBe (members(index))
    }
  "ViewsJson" must "engine search reproduces contract rows and warnings on the full spec cohort" in {
    val similarityService = service()
    val request = example("rd-search-request.json").as[SearchRequest]
    val result = similarityService.search(request,"contract").toOption.get
    val actual = Json.toJson(result)
    val explained = MetricLaws.explainedRows(similarityService,request,result)
    val expectedExplained = example("rd-search-result.json","expected").as[Vector[Row]]
    val expected = example("rd-search-result.json")
    // Record displays and summaries vary with the DTO fixture; metric-owned texts remain checked.
    def normalized(recordJson: JsValue): JsValue =
      recordJson match {
        case o: JsObject =>
          JsObject(
            o.fields
              .filterNot { case (k,_) =>
                Set("display","summary","proteinChange")(k) || (k == "text" && o.keys == Set("code","text"))
              }
              .map { case (k,v) =>
                // COMMON_ANCESTOR embeds the table's display after the colon.
                k ->
                  (if (k == "text" && (o \ "code").asOpt[String].contains("COMMON_ANCESTOR"))
                     JsString(v.as[String].takeWhile(_ != ':'))
                   else
                     normalized(v))
              }
          )
        case JsArray(xs) =>
          JsArray(xs.map(normalized))
        case v =>
          v
      }
    def compare(a: JsValue,b: JsValue): Unit =
      (a,b) match {
        case (JsNumber(x),JsNumber(y)) =>
          withClue(s"$x != $y") {
            ((x - y).abs <= BigDecimal("1e-9")) mustBe true
            ()
          }
        case (x: JsObject,y: JsObject) =>
          (x.keys) mustBe (y.keys)
          x.fields
            .foreach { case (k,v) =>
              withClue(k + ": ") {
                compare(v,y.value(k))
              }
            }
        case (JsArray(x),JsArray(y)) =>
          (x.size) mustBe (y.size)
          x.zip(y)
            .foreach { case (v,w) =>
              compare(v,w)
            }
        case _ =>
          (a) mustBe (b)
          ()
      }
    Vector("RD-P1","RD-P2").foreach { id =>
      def row(recordJson: JsValue): JsValue =
        (recordJson \ "results")
          .as[Vector[JsValue]]
          .find(record => (record \ "patientId").as[String] == id)
          .get
        withClue(id + ": ") {
          compare(normalized(row(actual)),normalized(row(expected)))
        }
        withClue(id + " explanation: ") {
          compare(
            normalized(Json.toJson(explained.find(_.patientId == id).get)),
            normalized(Json.toJson(expectedExplained.find(_.patientId == id).get))
          )
        }
    }
    Vector("labelLegend","queryAssessable","request","warnings").foreach(k =>
      withClue(k) {
        ((actual \ k).get) mustBe ((expected \ k).get)
      }
    )
    Vector("MEDIUM","LOW").foreach(l => ((actual \ "counts" \ "byLabel" \ l).as[Int]) mustBe (1))
  }
}
