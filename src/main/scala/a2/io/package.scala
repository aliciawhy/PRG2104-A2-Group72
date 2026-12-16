
package a2.io

import a2.model.*
import scala.io.Source
import scala.util.Using

/** Loads and validates CSV records. */
object CsvLoader:
  /**Loads records from a UTF-8 CSV file.
   * @param path the path to the CSV file
   * @return the accepted food orders and their data quality summary
   */
  def load(path: String): (List[FoodOrder], DataQuality) =
    // ai-assisted: #1 (E)
    val text =
      Using.resource(Source.fromFile(path, "UTF-8"))(_.mkString)
    parseText(text)

  /** Parses CSV content supplied as individual lines.
   * @param lines the CSV content represented as a list of lines
   * @return the accepted food orders and their data quality summary
   */
  def parseLines(lines: List[String]): (List[FoodOrder], DataQuality) =
    parseText(lines.mkString("\n"))

  /**  Parses and validates CSV content, including quoted fields and embedded newlines
   * @param text the complete CSV content
   * @return the accepted food orders and their data quality summary
   */
  def parseText(text: String): (List[FoodOrder], DataQuality) =
    val records = parseCsvRecords(text)
      .filterNot { case (_, raw) => raw.trim.isEmpty }

    if records.isEmpty then
      return (Nil, DataQuality(0, 0, 0))

    val header = records.head
    val data = records.tail

    val headers = header._1.map(_.trim)
    val indexes = headers.zipWithIndex.toMap

    val (acceptedRows, rejected, errors, _) =
      data.foldLeft(
        (
          List.empty[FoodOrder],
          0,
          Map.empty[ParseError, Int],
          Set.empty[String]
        )
      ) {
        case ((accepted, rejectedCount, errorCounts, acceptedRaw), (fields, raw)) =>
          validate(fields, headers, indexes) match
            case Right(order) =>
              if acceptedRaw.contains(raw) then
                val error = DuplicateFound(raw)
                (
                  accepted,
                  rejectedCount + 1,
                  errorCounts.updated(
                    error,
                    errorCounts.getOrElse(error, 0) + 1
                  ),
                  acceptedRaw
                )
              else
                (
                  accepted :+ order,
                  rejectedCount,
                  errorCounts,
                  acceptedRaw + raw
                )

            case Left(error) =>
              (
                accepted,
                rejectedCount + 1,
                errorCounts.updated(
                  error,
                  errorCounts.getOrElse(error, 0) + 1
                ),
                acceptedRaw
              )
      }

    val read = data.size

    (
      acceptedRows,
      DataQuality(read, acceptedRows.size, rejected, errors)
    )

  private def validate(
      fields: Vector[String],
      headers: Vector[String],
      indexes: Map[String, Int]
  ): Either[ParseError, FoodOrder] =

    if fields.size != headers.size then
      Left(WrongColumnCount(headers.size, fields.size))
    else
      def required(column: String): Either[ParseError, String] =
        indexes
          .get(column)
          .flatMap(fields.lift)
          .map(_.trim)
          .filter(_.nonEmpty)
          .toRight(MissingField(column))

      def numeric(
          column: String,
          value: String
      ): Either[ParseError, Double] =
        value.trim
          .toDoubleOption
          .filter(_.isFinite)
          .toRight(BadNumber(column, value))

      for
        restaurant <- required("restaurant_name")
        costText <- required("cost_of_the_order")
        day <- required("day_of_the_week")
        prepText <- required("food_preparation_time")
        deliveryText <- required("delivery_time")

        cost <- numeric("cost_of_the_order", costText)
        prep <- numeric("food_preparation_time", prepText)
        delivery <- numeric("delivery_time", deliveryText)
      yield FoodOrder(
        restaurant,
        cost,
        day,
        prep,
        delivery
      )

  /** Parses CSV records, including quoted commas and embedded newlines.
   * @param input the raw CSV content
   * @return a vector of parsed fields paired with their original record text
   */
  def parseCsvRecords(
      input: String
  ): Vector[(Vector[String], String)] =

    val records = Vector.newBuilder[(Vector[String], String)]

    val field = new StringBuilder
    val raw = new StringBuilder

    var fields = Vector.empty[String]
    var inQuotes = false
    var i = 0

    def finishField(): Unit =
      fields = fields :+ field.toString
      field.clear()

    def finishRecord(): Unit =
      finishField()
      records += ((fields, raw.toString))
      fields = Vector.empty
      raw.clear()

    while i < input.length do
      val ch = input.charAt(i)

      if inQuotes then
        raw.append(ch)

        if ch == '"' &&
            i + 1 < input.length &&
            input.charAt(i + 1) == '"' then
          field.append('"')
          raw.append('"')
          i += 1
        else if ch == '"' then
          inQuotes = false
        else
          field.append(ch)

      else
        ch match
          case '"' =>
            inQuotes = true
            raw.append(ch)

          case ',' =>
            finishField()
            raw.append(ch)

          case '\n' =>
            finishRecord()

          case '\r' =>
            if i + 1 < input.length &&
                input.charAt(i + 1) == '\n' then
              i += 1
            finishRecord()

          case other =>
            field.append(other)
            raw.append(other)

      i += 1

    if raw.nonEmpty || field.nonEmpty || fields.nonEmpty then
      finishRecord()

    records.result()
