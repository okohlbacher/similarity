package de.dnpm.dip.similarity.rd


import de.dnpm.dip.similarity.core._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers


class HPOReplacementTests
extends AnyFlatSpec
with Matchers
{
  "HPO construction" must "reject non-current replacement targets through constructors and copies" in {
    val table = TestData.hpo
    val replacements = Map("old" -> "missing")
    intercept[IllegalArgumentException](HPOTable(table.version,table.terms,replacements)).getMessage must
      include("missing")
    intercept[IllegalArgumentException](table.copy(replacements = replacements)).getMessage must include("missing")
  }

  "HPO replacement" must "normalize obsolete and alternative ids before leaf reduction and scoring" in {
    val resources = RDResources.load()
    val metric = new DipRDV0(resources)
    resources.hpo.replacement("HP:0000676") mustBe Some("HP:0011063")
    resources.hpo.replacement("HP:0004715") mustBe Some("HP:0000003")
    val source = TestData.record("Q",Vector("HP:0000676","HP:0004715"))
    val query = metric.represent(source)
    query.leaves.map(_.code) mustBe Vector("HP:0000003","HP:0011063")
    query.unknownTerms mustBe empty
    val canonical = metric.represent(TestData.record("P",Vector("HP:0000003","HP:0011063")))
    query mustBe canonical
    val cohort = Cohort(1L,Vector("P"),Vector(canonical))
    val request = TestData.request("DIAGNOSE_ME","RD-Q1").copy(eligible = _ => true)
    val prepared = metric.prepare(cohort)
    metric.score(cohort,prepared,query,request) mustBe metric.score(cohort,prepared,canonical,request)
    val description = metric.queryFeatures(query,request)
    description.features.filter(_.modality.contains("phenotype")).map(_.id).toSet mustBe
      Set("ph:HP:0000003","ph:HP:0011063")
    description.warnings.exists(_.code == "UNKNOWN_TERMS") mustBe false
    val unknown = metric.represent(TestData.record("Q",Vector("HP:0000535")))
    unknown.leaves mustBe empty
    unknown.unknownTerms mustBe Vector("HP:0000535")
    metric.queryFeatures(unknown,request).warnings.find(_.code == "UNKNOWN_TERMS").get.items mustBe
      List("HP:0000535")
  }

}
