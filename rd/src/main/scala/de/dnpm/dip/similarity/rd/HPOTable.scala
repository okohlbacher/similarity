package de.dnpm.dip.similarity.rd


import scala.collection.mutable
import scala.io.Source


/** Current HPO term with direct parents, disease-derived information content and display label. */
final case class HPOTerm
(
  id: String,
  parents: IndexedSeq[String],
  ic: Double,
  label: String
)


/** Bundled HPO hierarchy, release and obsolete/alternative-id mappings (scoring specification 4.2.1). */
final case class HPOTable
(
  version: String,
  terms: Map[String,HPOTerm],
  replacements: Map[String,String] = Map.empty
)
{
  replacements.foreach { case (id,target) =>
    require(terms.contains(target),s"HPO replacement target $target is not current for $id")
  }


  def replacement(id: String): Option[String] =
    if (terms.contains(id))
      Some(id)
    else
      replacements.get(id)
  // Reflexive ancestor sets, built once; construction fails on unknown parents or cycles.
  val ancestors: Map[String,Set[String]] = {
    val done = mutable.Map.empty[String,Set[String]]
    def visit(id: String,path: Set[String]): Set[String] =
      done.getOrElseUpdate(
      id,{
        require(!path(id),s"HPO cycle at $id")
        val term = terms.getOrElse(id,throw new IllegalArgumentException(s"Unknown HPO parent $id"))
        Set(id) ++ term.parents.flatMap(p => visit(p,path + id))
      }
    )
    terms
      .keys
      .toVector
      .sorted(Extraction.ordering)
      .foreach(id => {
        visit(id,Set.empty)
        ()
      })
    done.toMap
  }


  val ancestorsByIc: Map[String,IndexedSeq[String]] = ancestors.map { case (id,ids) =>
    id ->
      ids
        .toIndexedSeq
        .sortBy(term => (-terms(term).ic,term))(
          Ordering.Tuple2(Ordering.Double.TotalOrdering,Extraction.ordering)
        )
  }


  def leaves(ids: Iterable[String]): IndexedSeq[String] = {
    val known = ids.flatMap(replacement).toSet
    val nonLeaves = known.flatMap(id => ancestors(id) - id)
    (known -- nonLeaves).toIndexedSeq.sorted(Extraction.ordering)
  }


  def closure(ids: Iterable[String]): Set[String] =
    ids.flatMap(ancestors).toSet
}


object HPOTable
{
  // Resnik needs one root to guarantee a common ancestor; direction's find(...).get relies on this.
  def validate(table: HPOTable): Unit =
    require(
      table.terms.values.count(_.parents.isEmpty) == 1,
      "HPO table must have exactly one root"
    )


  def load(): HPOTable = {
    val in = getClass.getResourceAsStream("/de/dnpm/dip/similarity/rd/hpo-table.tsv")
    require(in != null,"Missing HPO table")
    val source = Source.fromInputStream(in,"UTF-8")
    try parse(source.getLines())
    finally source.close()
  }


  private[rd] def parse(input: Iterator[String]): HPOTable = {
    val lines = input.zipWithIndex
    def nextLine(description: String): String = {
      require(
        lines.hasNext,
        s"Missing HPO $description at line ${if (description == "header")
            1
          else
            2}"
      )
      lines.next()._1
    }
    val header = nextLine("header")
    require(header.startsWith("# hpo-table"),s"Invalid HPO header at line 1: $header")
    val version = header
      .split("\\t")
      .find(_.startsWith("hpo="))
      .getOrElse(throw new IllegalArgumentException(s"Missing HPO version at line 1: $header"))
      .stripPrefix("hpo=")
    val columns = nextLine("columns")
    require(columns == "# id\tparents\tic\tlabel\treplaced_by",s"Invalid HPO columns at line 2: $columns")
    val seen = mutable.Set.empty[String]
    val rows =
      lines
        .map { case (line,index) =>
          val context = s"at line ${index + 1}: $line"
          val cols = line.split("\\t",-1)
          require(cols.length == 5,s"Malformed HPO row $context")
          val ic = cols(2)
            .toDoubleOption
            .filter(v => v.isFinite && v >= 0)
            .getOrElse(throw new IllegalArgumentException(s"Invalid HPO IC $context"))
          require(seen.add(cols(0)),s"Duplicate HPO term $context")
          (HPOTerm(cols(0),cols(1).split(";").filter(_.nonEmpty).toIndexedSeq,ic,cols(3)),cols(4))
        }
        .toVector
    val rowContexts =
      rows
        .zipWithIndex
        .map { case ((term,_),index) =>
          term.id -> s"line ${index + 3}: ${term.id}"
        }
        .toMap
    val currentIds =
      rows
        .collect { case (term,"") =>
          term.id
        }
        .toSet
    rows.foreach { case (term,target) =>
      if (target.isEmpty)
        term
          .parents
          .foreach { parent =>
            require(currentIds(parent),s"Unknown HPO parent $parent at ${rowContexts(term.id)}")
          }
    }
    try {
      val table = HPOTable(
        version,
        rows
          .collect { case (term,"") =>
            term.id -> term
          }
          .toMap,
        rows
          .collect {
            case (term,target) if target.nonEmpty =>
              term.id -> target
          }
          .toMap
      )
      validate(table)
      table
    } catch {
      case error: IllegalArgumentException =>
        val id = error.getMessage.split(" ").last
        val roots = rows.collect {
          case (term,"") if term.parents.isEmpty =>
            rowContexts(term.id)
        }
        val context = rowContexts.getOrElse(
          id,
          if (roots.isEmpty)
            "line 2: no current root"
          else
            roots.mkString(", ")
        )
        throw new IllegalArgumentException(s"${error.getMessage} ($context)",error)
    }
  }
}
