package de.dnpm.dip.similarity.mtb


import scala.util.Random
import de.dnpm.dip.mtb.model.MTBPatientRecord
import de.dnpm.dip.mtb.gens.Generators._
import de.dnpm.dip.mtb.model.Completers._
import de.dnpm.dip.util.Completer.syntax._
import de.dnpm.dip.model.Site
import de.ekut.tbi.generators.Gen

private[mtb] object GeneratedRecords
{
  private val generationLock = new Object
  def apply(
    n: Int,
    seed: Long
  ): Vector[MTBPatientRecord] =
    generationLock.synchronized {
      val previous = sys.props.get(Site.PROP)
      sys.props.update(Site.PROP,sys.props.getOrElse(Site.PROP,"TEST:Generated test site"))
      try {
        implicit val random: Random =
          new Random(seed)
        Vector.fill(n)(Gen.of[MTBPatientRecord].next.complete)
      } finally
        previous.fold(sys.props.remove(Site.PROP).foreach(_ => ()))(site => sys.props.update(Site.PROP,site))
    }
}
