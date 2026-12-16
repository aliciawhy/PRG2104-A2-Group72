
package a2.io

import a2.model.CropRecord
import scala.io.Source
import scala.util.Using

/** Loads and validates Crop Production Statistics records. */
object CropCsvLoader:

  /** Reads a UTF-8 CSV file from `path` and returns validated [[CropRecord]] entries. */
  def load(path: String): List[CropRecord] =
    val text =
      Using.resource(Source.fromFile(path, "UTF-8"))(_.mkString)
    parseText(text)

  /** Parses raw CSV text into validated [[CropRecord]] entries. */
  def parseText(text: String): List[CropRecord] =
    val records = CsvLoader.parseCsvRecords(text)
      .filterNot { case (_, raw) => raw.trim.isEmpty }

    if records.isEmpty then
      return Nil

    // Trim headers to handle names such as "District " and "Area ".
    val headers = records.head._1.map(
      _.trim.stripPrefix("\uFEFF")
    )

    val indexes = headers.zipWithIndex.toMap

    val requiredColumns = List(
      "State",
      "District",
      "Crop",
      "Season",
      "Area",
      "Production"
    )

    val missingColumns = requiredColumns.filterNot(indexes.contains)

    if missingColumns.nonEmpty then
      throw new IllegalArgumentException(
        s"Missing required CSV columns: ${missingColumns.mkString(", ")}"
      )

    records.tail.flatMap { case (fields, _) =>
  validate(fields, headers, indexes)
}.toList

  private def validate(
      fields: Vector[String],
      headers: Vector[String],
      indexes: Map[String, Int]
  ): Option[CropRecord] =

    if fields.size != headers.size then
      None
    else
      def required(column: String): Option[String] =
        indexes
          .get(column)
          .flatMap(fields.lift)
          .map(_.trim)
          .filter(_.nonEmpty)

      def numeric(column: String): Option[Double] =
        required(column)
          .flatMap(_.toDoubleOption)
          .filter(_.isFinite)

      for
        state <- required("State")
        district <- required("District")
        crop <- required("Crop")
        season <- required("Season")
        area <- numeric("Area")
        production <- numeric("Production")
      yield CropRecord(
        state,
        district,
        crop,
        season,
        area,
        production
      )
