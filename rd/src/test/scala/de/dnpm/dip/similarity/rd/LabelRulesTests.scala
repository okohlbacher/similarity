package de.dnpm.dip.similarity.rd


import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers


class LabelRulesTests
extends AnyFlatSpec
with Matchers
{
  "LabelRules" must "RD truth tables use active query leaves rather than null phenotype" in {
    val levels = Vector(PhenotypeLevel.NONE,PhenotypeLevel.LOW,PhenotypeLevel.MEDIUM,PhenotypeLevel.HIGH)
    for {
      i <- levels.indices
      gene <- Vector(false,true)
      compatible <- Vector(false,true)
      column <- Vector(false,true)
    } {
      val expected =
        if (column) {
          if (!gene)
            "NONE"
          else if (!compatible)
            "LOW"
          else if (i >= 2)
            "HIGH"
          else
            "MEDIUM"
        } else if (i == 3) {
          if (gene && compatible)
            "HIGH"
          else
            "MEDIUM"
        } else if (i == 2 && gene)
          "MEDIUM"
        else if (i >= 1 || gene)
          "LOW"
        else
          "NONE"
      (LabelRules.label(levels(i),gene,compatible,column,false)) mustBe (expected)
      (LabelRules.label(levels(i),gene,compatible,false,column)) mustBe (expected)
    }
    (LabelRules.label(PhenotypeLevel.NONE,true,true,false,false)) mustBe ("LOW")
  }
  "LabelRules" must "RD descriptor and HPO resource are bundled" in {
    val d = DipRDV0.load()
    (d.version == "0.2.0" && d.presets.size == 4 && d.resources.isEmpty) mustBe true
    val in = getClass.getResourceAsStream("/de/dnpm/dip/similarity/rd/hpo-table.tsv")
    (in != null) mustBe true
    in.close()
  }
}
