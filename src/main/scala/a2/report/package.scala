package a2.report

import a2.model.*
import java.util.Locale

/** Formats data quality and Q1–Q4 analysis results into five sections */ 
object ReportFormatter:

  /** Formats a Double to 2 decimal places using standard US decimal point (no comma) */
  def formatNum(value: Double): String =
    String.format(Locale.US, "%.2f", value)

  /** Formats the Data Quality section */
  def formatDataQuality(quality: DataQuality): Seq[String] =
    val qualitySummary = Seq(
      "== DATA QUALITY ==",
      s"read|${quality.read}",
      s"accepted|${quality.accepted}",
      s"rejected|${quality.rejected}"
    )
    // Error count for each ParseError category 
    val errorBreakdown =
      quality.errorCounts.toSeq
        .groupMapReduce(_._1.getClass.getSimpleName.stripSuffix("$"))(_._2)(_ + _)
        .toSeq
        .sortBy(_._1)
        .map { case (errorName, count) => s"$errorName|$count" }

    qualitySummary ++ errorBreakdown

  /** Formats a named section title with its result lines */
  def formatSection(sectionTitle: String, lines: Seq[String]): Seq[String] =
    s"== $sectionTitle ==" +: lines

  /** Combines the data quality section and all analysis sections into the report */
  def formatFullReport(
    quality: DataQuality,
    sections: Seq[(String, Seq[String])]
  ): String =
    val dqSection = formatDataQuality(quality)
    val analysisSections = sections.flatMap { case (title, lines) =>
      formatSection(title, lines)
    }
    (dqSection ++ analysisSections).mkString("\n")
