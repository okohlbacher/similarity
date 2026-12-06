package de.dnpm.dip.similarity.core


import java.lang.Double.doubleToRawLongBits
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import TestKit._


class ScoreTableTests extends AnyFlatSpec with Matchers
{
  "ScoreTable" must "preserve unsorted cohort positions and arbitrary explanation order" in {
    val m = new Weighted
    val rs = Vector("size-1","size-3","size-10","q")
      .map(id => TestRecord(id,Set("A"),"x"))
    val c = Cohort(17L,rs.map(_.id),rs)
    val r = MetricRequest(Map.empty,Map.empty,50,"no",_ != "q")
    val result =
      m.score(c,(),rs.last,r)
        .toOption
        .get
    val table = ScoreTable.from(m.descriptor,c,result)
    val scan =
      m.scan(c,(),rs.last,r)
        .toOption
        .get
    table.positionsInOrder mustBe Vector(0,1,2)
    scan.table.positionsInOrder mustBe table.positionsInOrder
    scan.explain(Vector(2,0)) mustBe Vector(result.candidates(2),result.candidates(0))
    m.explain(c,(),rs.last,r,Vector(1,2))
      .toOption
      .get mustBe result.candidates.slice(1,3)
    (scan.table.version == 17L && scan.table.cohortSize == 4 && scan.warnings == result.warnings) mustBe true
    result.candidates.indices
      .foreach { row =>
        table.labelIndex(row) mustBe m.descriptor.labels.indexWhere(_.id == result.candidates(row)
          .label)
        m.descriptor.modalities.indices
          .foreach { k =>
            table.s(row,k) mustBe result.candidates(row)
              .modalities(k)
              .s
            table.assessable(row,k) mustBe result.candidates(row)
              .modalities(k)
              .assessable
          }
      }
  }
  "ScoreTable" must "reject duplicate cohort ids in indexing, table construction and default scans" in {
    val m = new Weighted
    val rs = Vector(records.head,records.head)
    val c = Cohort(1L,rs.map(_.id),rs)
    val r = MetricRequest(Map.empty,Map.empty,1,"no",_ => false)
    intercept[IllegalStateException] { ScoreTable.positionsOf(m.descriptor,c) }
    intercept[IllegalStateException] {
      ScoreTable.from(m.descriptor,c,MetricResult(Vector.empty,Nil))
    }
    intercept[IllegalStateException] { m.scan(c,(),rs.head,r) }
  }
  "ScoreTable" must "grow builder arrays while preserving raw bits and flags" in {
    val d = descriptor("table",true)
    val c = Cohort(
      2L,
      (0 until 40)
        .map(_.toString),
      Vector.fill(40)(())
    )
    val b = ScoreTable.builder(d,c)
    (0 until 40)
      .reverse
      .foreach(p => b.add(p,"yes",Vector(Some(-0.0),None,Some(0.75)),Vector(true,false,false),None))
    val t = b.result()
    (t.size == 40 && t.positionsInOrder == (0 until 40)
      .reverse) mustBe true
    (t.modalities == 3 && !t.hasTotal && t.total(0)
      .isEmpty) mustBe true
    doubleToRawLongBits(t.s(0,0)
      .get) mustBe doubleToRawLongBits(-0.0)
    (t.s(0,1)
      .isEmpty && !t.assessable(0,1) && t.s(0,2)
      .contains(0.75) && !t.assessable(0,2)) mustBe true
    t.bytes mustBe 64L + 5L * 16L + 40L * 8L + 40L * 3L * 8L + 120L
    intercept[IllegalStateException] { b.result() }
    intercept[IllegalStateException] { b.add(0,"yes",Vector.fill(3)(None),Vector.fill(3)(false),None) }
    val total = ScoreTable.builder(descriptor("total-table",false),c)
    total.add(3,"no",Vector.empty,Vector.empty,Some(-0.0))
    val tt = total.result()
    (tt.hasTotal && doubleToRawLongBits(tt.total(0)
      .get) == doubleToRawLongBits(-0.0)) mustBe true
    tt.bytes mustBe 168L
  }
  "ScoreTable" must
    "reject invalid positions, duplicate rows, labels, dimensions, totals and nonfinite scores" in {
      val d = descriptor("table",true)
      val c = Cohort(1L,Vector("a"),Vector(()))
      def add(
        b: ScoreTable.Builder,
        p: Int = 0,
        l: String = "yes",
        s: IndexedSeq[Option[Double]] = Vector.fill(3)(Some(1.0)),
        a: IndexedSeq[Boolean] = Vector.fill(3)(true),
        total: Option[Double] = None
      ): Unit =
        b.add(p,l,s,a,total)
      val bads = Vector[ScoreTable.Builder => Unit](
        b => add(b,p = -1),
        b => add(b,p = 1),
        b => add(b,l = "unknown"),
        b => add(b,s = Vector.empty),
        b => add(b,a = Vector.empty),
        b => add(b,total = Some(0.0)),
        b => add(b,s = Vector.fill(3)(Some(Double.NaN))),
        b => add(b,s = Vector.fill(3)(Some(Double.PositiveInfinity)))
      )
      bads.foreach(f => intercept[IllegalStateException] { f(ScoreTable.builder(d,c)) })
      val b = ScoreTable.builder(d,c)
      add(b)
      intercept[IllegalStateException] { add(b) }
      val total = ScoreTable.builder(descriptor("total-table",false),c)
      intercept[IllegalStateException] { total.add(0,"yes",Vector.empty,Vector.empty,None) }
      intercept[IllegalStateException] {
        total.add(0,"yes",Vector.empty,Vector.empty,Some(Double.NegativeInfinity))
      }
    }
  "ScoreTable" must
    "reject unknown candidates, duplicate candidates, incorrect modality order and absent scan positions" in {
      val m = new Weighted
      val c = Cohort(1L,records.map(_.id),records)
      val r = MetricRequest(Map.empty,Map.empty,50,"no",_ != "q")
      val result =
        m.score(c,(),records.head,r)
          .toOption
          .get
      val head = result.candidates.head
      val bads = Vector(
        result.copy(candidates = Vector(head.copy(patientId = "missing"))),
        result.copy(candidates = Vector(head,head)),
        result.copy(candidates = Vector(head.copy(modalities = head.modalities.reverse)))
      )
      bads.foreach(x => intercept[IllegalStateException] { ScoreTable.from(m.descriptor,c,x) })
      val scan = Scan.of(m.descriptor,c,result)
      Vector(-1,0,4)
        .foreach(p => intercept[IllegalStateException] { scan.explain(Vector(p)) })
    }
}
