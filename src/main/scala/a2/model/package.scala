package a2.model

/** Represents a single validated food order record in the dataset */
case class FoodOrder(
  restaurantName:String,
  costOfOrder: Double,
  dayOfWeek: String,
  prepTime: Double,
  deliveryTime: Double
)

/** Rejection cases during parsing with error message */
sealed trait ParseError:
  /** Description of the validation failure. */
  def message: String

/** Error raised when a CSV row has a different column count than the header row. */
case class WrongColumnCount(expected: Int, actual: Int) extends ParseError:
  val message: String = s"Expected columns: $expected, actual columns: $actual"

/** Error raised when a required column is missing or blank. */
case class MissingField(columnName:String) extends ParseError:
  val message: String = s"Missing required column: $columnName"

/** Error raised when a numeric column cannot be parsed as a finite number. */
case class BadNumber(columnName: String, rawValue: String) extends ParseError:
  val message: String = s"Invalid number: '$rawValue' in column: $columnName'"

/** Error raised when an identical valid raw record appears more than once. */
case class DuplicateFound(rawRecord: String) extends ParseError:
  val message: String = s"Duplicate record found: $rawRecord"

/** Summarizes row counts and per-error tallies produced during CSV loading. */
case class DataQuality(
  read: Int,
  accepted: Int,
  rejected: Int,
  errorCounts: Map[ParseError, Int] = Map.empty

)

/** Represents a validated agricultural crop production record for Distinction Challenge D2. */
case class CropRecord(
  state: String,
  district: String,
  crop: String,
  season: String,
  area: Double,
  production: Double
)