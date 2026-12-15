
package a2

import a2.io.CsvLoader
import a2.analysis.*
import a2.report.ReportFormatter

/** Entry point for the assignment. */
@main def analyse(args: String*): Unit =
  val path = args.headOption.getOrElse("data/dataset.csv")

  val (orders, quality) = CsvLoader.load(path)

  val sections = Seq(
    ("Q1", Q1Analysis.run(orders)),
    ("Q2", Q2Analysis.run(orders)),
    ("Q3", Q3Analysis.run(orders)),
    ("Q4", Q4Analysis.run(orders))
  )

  println(
    ReportFormatter.formatFullReport(quality, sections)
  )
