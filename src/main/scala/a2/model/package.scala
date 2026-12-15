package a2.model

// Represents a food order record in the dataset
case class FoodOrder(
  restaurantName:String,
  costOfOrder: Double,
  dayOfWeek: String,
  prepTime: Double,
  deliveryTime: Double
)

// Rejection cases during parsing with error message
sealed trait ParseError:
  def message: String
case class WrongColumnCount(expected: Int, actual: Int) extends ParseError:
  val message: String = s"Expected columns: $expected, actual columns: $actual"
case class MissingField(columnName:String) extends ParseError:
  val message: String = s"Missing required column: $columnName"
case class BadNumber(columnName: String, rawValue: String) extends ParseError:
  val message: String = s"Invalid number: '$rawValue' in column: $columnName'"
case class DuplicateFound(rawRecord: String) extends ParseError:
  val message: String = s"Duplicate record found: $rawRecord"

// Summarizes parsing results for a2.report
case class DataQuality(
  read: Int,
  accepted: Int,
  rejected: Int,
  errorCounts: Map[ParseError, Int] = Map.empty

)

//D2
case class CropRecord(
  state: String,
  district: String,
  crop: String,
  season: String,
  area: Double,
  production: Double
)