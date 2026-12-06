package de.dnpm.dip.similarity.rd


import play.api.libs.json._


object PhenotypeMode
extends Enumeration
{
  val SYMMETRIC = Value("SYMMETRIC")


  val ONE_SIDED = Value("ONE_SIDED")


  implicit val format: Format[Value] = Json.formatEnum(this)
}


object PhenotypeLevel
extends Enumeration
{
  val HIGH = Value("HIGH")


  val MEDIUM = Value("MEDIUM")


  val LOW = Value("LOW")


  val NONE = Value("NONE")


  implicit val format: Format[Value] = Json.formatEnum(this)
}


object NullBucket
extends Enumeration
{
  val Bucket0 = Value("1-2")


  val Bucket1 = Value("3-4")


  val Bucket2 = Value("5-6")


  val Bucket3 = Value("7-9")


  val Bucket4 = Value("10-14")


  val Bucket5 = Value("15-20")


  implicit val format: Format[Value] = Json.formatEnum(this)
}


object InheritanceMode
extends Enumeration
{
  val AD = Value("AD")


  val AR = Value("AR")


  val XLR = Value("XLR")


  val MT = Value("MT")


  val OTHER = Value("OTHER")


  implicit val format: Format[Value] = Json.formatEnum(this)
}


object ClinicalKey
extends Enumeration
{
  val age = Value("age")


  val sex = Value("sex")


  implicit val format: Format[Value] = Json.formatEnum(this)
}


object AgeBand
extends Enumeration
{
  val Band0 = Value("0-1")


  val Band1 = Value("1-5")


  val Band2 = Value("6-12")


  val Band3 = Value("13-17")


  val Band4 = Value("18-39")


  val Band5 = Value("40+")


  implicit val format: Format[Value] = Json.formatEnum(this)
}


object DiagnosisSystem
extends Enumeration
{
  val ORPHANET = Value("ORPHANET")


  val ICD10GM = Value("ICD10GM")


  val ALPHA_ID_SE = Value("ALPHA_ID_SE")


  implicit val format: Format[Value] = Json.formatEnum(this)
}
