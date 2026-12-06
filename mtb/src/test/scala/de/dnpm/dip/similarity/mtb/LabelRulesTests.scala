package de.dnpm.dip.similarity.mtb


import scala.io.Source
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers._
class LabelRulesTests extends AnyFlatSpec
{
  "MTB labels" must "follow the exhaustive label truth table including ignored entity evidence" in {
    for {
      rung <- Vector(None,Some(1),Some(2),Some(3),Some(4))
      conc <- Vector(false,true)
      agnostic <- Vector(false,true)
      ignored <- Vector(false,true)
      defining <- Vector(false,true)
      therapy <- Vector(None,Some(0.0),Some(0.001))
      clinical <- Vector(None,Some(0.899999),Some(0.9))
      parts <- 0 to 2
    } {
      val high = rung.exists(Set(1,2)) && (conc || agnostic || ignored)
      val medium = rung.exists(Set(1,2,3)) || defining
      val low =
        rung.contains(4) ||
          (conc && !ignored) || therapy.exists(_ > 0) ||
          (parts >= 2 && clinical.exists(_ >= 0.9))
      val expected =
        if (high)
          "HIGH"
        else if (medium)
          "MEDIUM"
        else if (low)
          "LOW"
        else
          "NONE"
      LabelRules.label(rung,conc,agnostic,ignored,defining,therapy,clinical,parts) mustBe expected
    }
    LabelRules.label(None,true,false,true,false,None,None,0) mustBe "NONE"
  }
  "MTB labels" must "load the versioned descriptor and bundled resources" in {
    val d = MTBDescriptor.load()
    (d.version == "0.2.0" && d.presets.size == 5 && d.resources.isEmpty) mustBe true
    val in = getClass.getResourceAsStream("/mtb-role-table-v0.json")
    try (play.api.libs.json.Json.parse(in) \ "tableVersion").as[String] mustBe "0.1.0-initial"
    finally in.close()
    val tsv = Source.fromResource("icd10-blocks-v0.tsv")
    try {
      val lines = tsv.getLines().toVector
      (lines.size == 19 && lines.forall(_.split("\t").length == 3)) mustBe true
    } finally tsv.close()
  }
}
