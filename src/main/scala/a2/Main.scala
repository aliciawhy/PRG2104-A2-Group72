
package a2

import a2.io.{CropCsvLoader, CsvLoader}
import a2.analysis.*
import a2.model.CropRecord
import a2.report.ReportFormatter

@main def analyse(args: String*): Unit =

  val path = args.headOption.getOrElse("data/dataset.csv")

  // Dataset 1: NYC Restaurants.
  val (orders, quality) = CsvLoader.load(path)

  val restaurantSections = Seq(
    ("Q1", Q1Analysis.run(orders)),
    ("Q2", Q2Analysis.run(orders)),
    ("Q3", Q3Analysis.run(orders)),
    ("Q4", Q4Analysis.run(orders))
  )

  println("========================================")
  println("DATASET 1: NYC RESTAURANTS")
  println("========================================")

  println(ReportFormatter.formatFullReport(quality, restaurantSections))

  // Dataset 2: Crop Production Statistics.
  args.lift(1).foreach { cropPath =>

    val crops: List[CropRecord] = CropCsvLoader.load(cropPath)

    val cropSections = Seq(
      ("Q1", GenericAnalyses.q1(crops, 5)),
      ("Q2", GenericAnalyses.q2(crops)),
      ("Q3", GenericAnalyses.q3(crops))
    )

    println()
    println("========================================")
    println("DATASET 2: CROP PRODUCTION STATISTICS")
    println("========================================")

    cropSections.foreach { case (name, results) =>
      println(s"== $name ==")
      results.foreach(println)
    }

    println(s"Accepted crop records: ${crops.size}")
  }
