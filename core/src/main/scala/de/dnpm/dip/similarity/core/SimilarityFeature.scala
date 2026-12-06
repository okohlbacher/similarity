package de.dnpm.dip.similarity.core


object SimilarityFeature
{
  val property = "dnpm.dip.similarity.enabled"
  def enabled: Boolean =
    sys.props.get(property)
      .exists(_.trim.equalsIgnoreCase("true"))
}
