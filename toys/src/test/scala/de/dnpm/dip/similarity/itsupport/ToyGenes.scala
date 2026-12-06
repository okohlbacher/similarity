package de.dnpm.dip.similarity.itsupport


import de.dnpm.dip.similarity.core._
import scala.collection.immutable.SortedSet


private[itsupport] object ToyGenes
{

  def ordered(
    genes: Set[String]
  ): IndexedSeq[String] =
    genes match {
      case sorted: SortedSet[String] if sorted.ordering == Scoring.codePointOrdering => sorted.toVector
      case _ => genes.toVector.sorted(Scoring.codePointOrdering)
    }


  def ref(
    g: String
  ): FeatureRef =
    FeatureRef(Some(s"gene:$g"),g,Some(g),None)


  def shared(
    genes: Set[String]
  ): IndexedSeq[Match] =
    ordered(genes).map(g =>
      Match(
        Some(ref(g)),
        Some(ref(g)),
        Some(Relation("SAME_GENE","gleiches Gen",RelationTone.EXACT,None)),
        None,
        true,
        None
      )
    )


  def warnings(
    genes: Set[String]
  ): List[Warning] =
    if (genes.isEmpty) List(Warning("NO_GENES","Der Indexpatient hat keine Gene.",Nil)) else Nil

}
