package de.dnpm.dip.similarity.rd


import de.dnpm.dip.rd.model.RDPatientRecord
import de.dnpm.dip.similarity.core.Coded
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import play.api.libs.json._


class ResourceValidationTests
extends AnyFlatSpec
with Matchers
{
  "HPO loading" must "identify malformed rows and missing headers by line" in {
    val header = Vector("# hpo-table v0\thpo=test","# id\tparents\tic\tlabel\treplaced_by")
    Vector("invalid","NaN","Infinity","-1").foreach { ic =>
      val row = s"ROOT\t\t$ic\tRoot\t"
      val error = intercept[IllegalArgumentException](HPOTable.parse((header :+ row).iterator))
      error.getMessage must include("line 3")
      error.getMessage must include(row)
    }
    val shortRow = "ROOT\tRoot"
    intercept[IllegalArgumentException](HPOTable.parse((header :+ shortRow).iterator)).getMessage must
      include("line 3")
    intercept[IllegalArgumentException](HPOTable.parse(Iterator.empty)).getMessage must include("line 1")
    intercept[IllegalArgumentException](HPOTable.parse(header.take(1).iterator)).getMessage must include("line 2")
    val root = "ROOT\t\t0\tRoot\t"
    Vector(root,"CHILD\tmissing\t1\tChild\t","CHILD\tCHILD\t1\tChild\t","OLD\t\t0\tOld\tOLD").foreach { row =>
      intercept[IllegalArgumentException](HPOTable.parse((header ++ Vector(root,row)).iterator)).getMessage must
        include("line 4")
    }
  }

  it must "reject replacements to unknown or replaced ids with one line context" in {
    val header = Vector("# hpo-table v0\thpo=test","# id\tparents\tic\tlabel\treplaced_by")
    val root = "ROOT\t\t0\tRoot\t"
    Vector("missing","ALT").foreach { target =>
      val rows = Vector(root,s"OLD\t\t0\tOld\t$target","ALT\t\t0\tAlternative\tROOT")
      val message = intercept[IllegalArgumentException](HPOTable.parse((header ++ rows).iterator)).getMessage
      message must include("OLD")
      message must include(target)
      message must include("not current")
      message must include("line 4")
      "line ".r.findAllIn(message).size mustBe 1
    }
    val table = HPOTable.parse((header ++ Vector(root,"OLD\t\t0\tOld\tROOT")).iterator)
    table.replacement("OLD") mustBe Some("ROOT")
    table.replacement("ROOT") mustBe Some("ROOT")
    table.replacement("missing") mustBe None
  }

  "Main verification status" must "order all model statuses before unknown codes" in {
    val diagnoses = Vector("future","unconfirmed","provisional","partial","confirmed").map(code =>
      RDDiagnosis(Vector.empty,Coded(code,code))
    )
    diagnoses
      .indices
      .foreach { index =>
        Extraction.mainStatus(diagnoses.take(index + 1)).get.code mustBe diagnoses(index).verificationStatus.code
      }
    diagnoses
      .tail
      .foreach { listed =>
        Extraction.mainStatus(Vector(diagnoses.head,listed)) mustBe Some(listed.verificationStatus)
        Extraction.mainStatus(Vector(listed,diagnoses.head)) mustBe Some(listed.verificationStatus)
      }
    Extraction.mainStatus(Vector.empty) mustBe None
  }

  "HPO ancestor ordering" must "prefer greater information content and break ties by code point" in {
    val terms = Vector(
      HPOTerm("ROOT",Vector.empty,0,"Root"),
      HPOTerm("\uE000",Vector("ROOT"),2,"First"),
      HPOTerm("\uD800\uDC00",Vector("ROOT"),2,"Second"),
      HPOTerm("LEAF",Vector("\uD800\uDC00","\uE000"),3,"Leaf")
    )
    val table = HPOTable("test",terms.map(term => term.id -> term).toMap)
    table.ancestorsByIc("LEAF") mustBe Vector("LEAF","\uE000","\uD800\uDC00","ROOT")
  }

  "Genotype extraction" must "list a variant reported under different ids only once" in {
    val variant = TestData.variant("GENE","c.1A>G")
    val source = TestData.record("Q",Vector(TestData.leaf.head),variants = Vector(variant))
    val json = Json.toJsObject(source)
    val report = (json \ "ngsReports").as[Vector[JsObject]].head
    val repeated =
      report ++
        Json.obj(
          "id" -> "second-report",
          "results" -> Json.obj("smallVariants" -> Vector(variant ++ Json.obj("id" -> "second-variant")))
        )
    val record = (json ++ Json.obj("ngsReports" -> Vector(report,repeated))).as[RDPatientRecord]
    val genotype = Extraction.genotype(record)
    genotype mustBe Extraction.genotype(source)
    genotype.head.variants.size mustBe 1
  }
}
