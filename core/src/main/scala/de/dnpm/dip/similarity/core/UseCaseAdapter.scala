package de.dnpm.dip.similarity.core


import play.api.libs.json.{
  JsObject,
  JsValue
}


/** Thread-safe record-model projection and eligibility rules independent of any metric. */
trait UseCaseAdapter[R,E]
{
  /** Names the wire use case exactly, such as MTB or RD. */
  def useCase: String
  /** Returns the stable patient id used for cohort membership and tie ordering. */
  def patientId(
    record: R
  ): String
  /** Builds an immutable adapter entry once per record version; failure excludes the record from the index. */
  def entry(
    record: R
  ): E
  /** Returns the typed patient summary JSON defined by JSON contract section 2.7. */
  def summary(
    e: E
  ): JsObject
  /** Returns the typed overview JSON over all eligible hits, as defined by JSON contract section 2.8. */
  def overview(
    hits: IndexedSeq[E]
  ): JsObject
  /** Declares use-case eligibility parameters, with ids distinct from metric parameters. */
  def filters: Seq[ParameterSpec]
  /** Declares checks on the completed filter and metric parameter values. */
  def constraints: Seq[Constraint]
  /** Tests completed values for candidate eligibility; the query itself is never a candidate. */
  def admits(
    candidate: E,
    query: E,
    values: Map[String,JsValue]
  ): Boolean
}
