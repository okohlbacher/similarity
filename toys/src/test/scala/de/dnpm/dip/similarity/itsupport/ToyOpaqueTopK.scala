package de.dnpm.dip.similarity.itsupport


import de.dnpm.dip.similarity.core._
import scala.collection.immutable.{
  SeqMap,
  SortedSet
}


class ToyOpaqueTopK[R]
(
  genes: R => Set[String]
)
extends SimilarityMetric[R]
{
  type Repr     = Set[String]
  type Prepared = Map[String,Vector[Int]]


  val descriptor: MetricDescriptor = MetricDescriptor(
    "toy-opaque-topk",
    "0.1.0",
    "Gen-Treffer Top-k (Test)",
    "Testmetrik: Die besten Kandidaten mit gemeinsamen Genen.",
    false,
    Vector.empty,
    ModalityScale(ScaleKind.NONE,None),
    Vector.empty,
    Vector.empty,
    Vector(Preset("STANDARD","Standard",SortMode.SCORE,SeqMap.empty,false)),
    Vector(
      Label("TOP",1,"Treffer","",LabelTone.MEDIUM),
      Label("NONE",0,"kein Treffer","",LabelTone.NONE)
    ),
    1,
    "TOP",
    Aggregation("METRIC_TOTAL",None,None,Vector.empty),
    FeatureStateSpec(Vector.empty,0),
    SeqMap.empty
  )


  def represent(
    record: R
  ): Repr =
    SortedSet.from(genes(record))(Scoring.codePointOrdering)


  def defaultPreset(
    query: Repr
  ): String =
    "STANDARD"


  def queryFeatures(
    query: Repr,
    request: MetricRequest
  ): QueryDescription =
    QueryDescription(Vector.empty,ToyGenes.warnings(query),None)


  def prepare(
    cohort: Cohort[Repr]
  ): Prepared =
    cohort.members.zipWithIndex.foldLeft(Map.empty[String,Vector[Int]]) {
      case (index,(member,position)) =>
        ToyGenes.ordered(member).foldLeft(index) {
          (acc,
              gene
            ) =>
            acc.updated(gene,acc.getOrElse(gene,Vector.empty) :+ position)
        }
    }


  def score(
    cohort: Cohort[Repr],
    prepared: Prepared,
    query: Repr,
    request: MetricRequest
  ): Either[SimilarityError,MetricResult] = {
    val positions  = ToyGenes.ordered(query).flatMap(g => prepared.getOrElse(g,Vector.empty)).distinct.sorted
    val candidates = positions
      .filter(i => request.eligible(cohort.ids(i)))
      .map { i =>
        val shared = query.intersect(cohort.members(i))
        CandidateScore(
          cohort.ids(i),
          "TOP",
          Vector.empty,
          Some(shared.size.toDouble / query.size.toDouble),
          Some(Explanation(ToyGenes.shared(shared),Vector.empty,Vector.empty,None))
        )
      }
      .sortBy(c => (-Scoring.scoreKey(c.total.get),c.patientId))(
        Ordering.Tuple2(Ordering.Long,Scoring.codePointOrdering)
      )
      .take(request.limit)
    Right(MetricResult(candidates,ToyGenes.warnings(query)))
  }

}
