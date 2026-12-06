package de.dnpm.dip.similarity.core


final case class EngineEntry[E]
(
  patientId: String,
  adapter: E,
  reprs: Vector[Option[Any]],
  representationFailures: Vector[Option[Throwable]] = Vector.empty
)
