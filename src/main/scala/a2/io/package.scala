package a2.io

import a2.model.*
import scala.io.Source
import scala.util.Using

/** Load and validate CSV food order records with respect to RFC 4180 rules*/
object CsvLoader:
  def load(path:String): (List[FoodOrder], DataQuality) =
    // raw lines from dataset.csv
    val lines = Using.resource(Source.fromFile(path, "UTF-8"))(_.getLines().toList)
    parseLines(lines)

  def parseLines(lines: List[String]): (List[FoodOrder], DataQuality) = {
    // remove empty lines
    lines.filter(_.trim.nonEmpty) match {
      // if empty file return 0 parsed rows
      case Nil =>
        (Nil, DataQuality(0,0,0))
      //split the header from the records
      case headerLine :: dataLines =>
        val headers = splitCsvLine(headerLine).map(_.trim)
        // pair each column name with its index number to create lookup table
        val colIndex = headers.zipWithIndex.toMap
        
        val (validRows, _, errMap) =
          dataLines.foldLeft((Vector.empty[FoodOrder], Set.empty[String], Map.empty[ParseError, Int])) {
            case ((acc, seen, errs), line) =>
              validateRow(splitCsvLine(line), line, headers.length, colIndex, seen) match
                case Right(order) => (acc :+ order, seen + line, errs) // if right, add the FoodOrder to the accumulator
                case Left(err)    => (acc, seen, errs.updated(err, errs.getOrElse(err, 0) + 1)) // if left, increment error count
          }

        val accepted = validRows.size // number of validated rows
        val rejected = errMap.values.sum // number of errors 
        // returns cleaned list of food orders and data quality report
        (validRows.toList, DataQuality(accepted + rejected, accepted, rejected, errMap))
    }
  }

  private def validateRow(
    fields: Vector[String],
    rawLine: String,
    expectedCols: Int,
    colIndex: Map[String, Int],
    seen: Set[String]
  ): Either[ParseError, FoodOrder] = {
    if fields.length != expectedCols then Left(WrongColumnCount(expectedCols, fields.length))
    else
      //check if required fields are missing - raise MissingField error
      def req(col: String): Either[ParseError, String] =
        colIndex.get(col).flatMap(fields.lift).map(_.trim).filter(_.nonEmpty).toRight(MissingField(col))
      // convert string into double for the numeric columns  
      def num(col: String, raw: String): Either[ParseError, Double] =
        raw.toDoubleOption.filter(_.isFinite).toRight(BadNumber(col, raw))
      
      // if left, then return ParseError
      for
        name <- req("restaurant_name")
        costStr <- req("cost_of_the_order")
        day <- req("day_of_the_week")
        prepStr <- req("food_preparation_time")
        delStr <- req("delivery_time")
        cost <- num("cost_of_the_order", costStr)
        prep <- num("food_preparation_time", prepStr)
        deliv <- num("delivery_time", delStr)
        
        // checks if this line has not been accepted yet, or else raise DuplicateFound error (left)
        _ <- Either.cond(!seen.contains(rawLine), (), DuplicateFound(rawLine))
      // FoodOrder validated successfully if no Left(error) detected
      yield FoodOrder(name, cost, day, prep, deliv)
  }

  // splits a single row into individual column strings + handles double quoted fields and commas
  def splitCsvLine(line: String): Vector[String] =
    val (fields, lastBuf, _) = {
      // pair each character with its index position and iterate through each character of the line
      line.zipWithIndex.foldLeft((Vector.empty[String], new StringBuilder, false)) {
        case ((acc, buf, inQuotes), (ch, i)) =>
          if ch == '"' && inQuotes && line.lift(i + 1).contains('"') then
            (acc, buf.append('"'), inQuotes) // handle double quotes in csv
          else if ch == '"' && i > 0 && line.lift(i - 1).contains('"') && inQuotes then
            (acc, buf, inQuotes) // skip appending the second quote of ""
          else if ch == '"' then 
            (acc, buf, !inQuotes) // normal opening or closing quote
          else if ch == ',' && !inQuotes then
            (acc :+ buf.toString, new StringBuilder, false) // if reached a comma, reset buffer and move on to next column field
          else
            (acc, buf.append(ch), inQuotes)
      }
    }
    fields :+ lastBuf.toString // append the last column to fields
