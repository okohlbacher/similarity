package de.dnpm.dip.similarity.core


import java.lang.Boolean.getBoolean


object TestSettings
{
  private val deepProperty = "dnpm.dip.similarity.tests.deep"
  private val legacyDeepProperty = "similarity.tests.deep"
  private val deep = getBoolean(deepProperty) || getBoolean(legacyDeepProperty)
  val generatedRecordCount: Int =
    if (deep)
      200
    else
      50
  val weightVectorCount: Int =
    if (deep)
      255
    else
      20
}
