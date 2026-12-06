package de.dnpm.dip.similarity.mtb


import scala.collection.immutable.{
  ListMap,
  SeqMap
}
import scala.io.Source
import play.api.libs.json._

/** Ordered kind and allele-pattern rule defining a molecular equivalence group (scoring specification 3.2.2). */
final case class AlleleGroup
(
  id: String,
  kinds: List[String],
  proteinRegex: Option[String],
  cdnaRegex: Option[String],
  lof: Boolean = false
)
{
  private[mtb] val proteinPattern = proteinRegex.map(_.r)
  private[mtb] val cdnaPattern = cdnaRegex.map(_.r)
}
/** Per-gene ordered allele groups and resistance alleles from the role table. */
final case class GeneEntry
(
  alleleGroups: List[AlleleGroup],
  resistance: List[String] = Nil
)
/** Protein, cDNA and CNV loss-of-function matchers used by allele groups. */
final case class LofRule
(
  proteinRegex: String,
  cdnaRegex: String,
  cnvTypes: List[String]
)
{
  private[mtb] val proteinPattern = proteinRegex.r
  private[mtb] val cdnaPattern = cdnaRegex.r
}
/** Initial, not clinically validated molecular rules; curator and release procedure remain to be named. */
final case class RoleTable
(
  tableVersion: String,
  lofRule: LofRule,
  genes: Map[String,GeneEntry],
  fusionDrivers: List[String],
  pathways: Map[String,List[String]]
)
/** Inclusive category range in the fixed ICD-10-GM 2025 neoplasm block table. */
final case class IcdBlock
(
  from: String,
  to: String
)
/** Immutable role rules, ICD-10 blocks and response provenance for the default MTB metric. */
final case class MTBResources
(
  roleTable: RoleTable,
  blocks: IndexedSeq[IcdBlock],
  versions: SeqMap[String,String]
)
object MTBResources
{

  /** Loads bundled role/block tables; record-display describes the gene source, not an HGNC release (amendment A10). */
  def load(): MTBResources = {
    def read(
      path: String
    ): String = {
      val in = getClass.getResourceAsStream(path)
      require(in != null,s"Missing MTB resource $path")
      val source = Source.fromInputStream(in,"UTF-8")
      try source.mkString
      finally source.close()
    }
    load(read)
  }
  private[mtb] def load(
    read: String => String
  ): MTBResources = {
    implicit val groupFormat: OFormat[AlleleGroup] =
      Json.using[Json.WithDefaultValues].format[AlleleGroup]
    implicit val geneFormat: OFormat[GeneEntry] =
      Json.using[Json.WithDefaultValues].format[GeneEntry]
    implicit val lofFormat: OFormat[LofRule] =
      Json.format[LofRule]
    implicit val tableFormat: OFormat[RoleTable] =
      Json.format[RoleTable]
    val table = Json.parse(read("/mtb-role-table-v0.json")).as[RoleTable]
    val lines = read("/icd10-blocks-v0.tsv").linesIterator.toVector
    require(lines.headOption.contains("from\tto\tlabel"),"Malformed ICD block header")
    // Scoring specification 3.1: fixed ICD-10-GM 2025 neoplasm blocks, not a hierarchy for other editions/codes.
    val blocks = lines
      .tail
      .map { line =>
        val fields = line.split("\t",-1)
        require(
          fields.length == 3 && fields(0).matches("[CD][0-9]{2}") && fields(1).matches("[CD][0-9]{2}") &&
            fields(0) <= fields(1) && fields(2).nonEmpty,
          s"Malformed ICD block row: $line"
        )
        IcdBlock(fields(0),fields(1))
      }
    MTBResources(
      table,
      blocks,
      ListMap("roleTable" -> table.tableVersion,"icd10Blocks" -> "v0-gm2025","hgnc" -> "record-display")
    )
  }
}
