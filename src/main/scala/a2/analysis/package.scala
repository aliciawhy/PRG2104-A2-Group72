package a2.analysis

import a2.model.FoodOrder
import java.util.Locale

// ai-assisted: #1 (B)
// Common interface for all four analyses.
trait Analysis[R]:
  def name: String
  def run(rows: Seq[FoodOrder]): R

// ai-assisted: #1 (B)
// Reusable generic helper: returns the N items with the highest key.
object AnalysisHelpers:

  def topN[A, K: Ordering](
      xs: Seq[A],
      n: Int
  )(key: A => K): Seq[A] =
    xs.sortBy(key)(using summon[Ordering[K]].reverse).take(n)

  def formatNum(value: Double): String =
    String.format(Locale.US, "%.2f", Double.box(value))

// ai-assisted: #1 (B)
// Q1: Top 5 restaurants by total order cost.
object Q1Analysis extends Analysis[Seq[String]]:

  val name = "Q1"

  def run(rows: Seq[FoodOrder]): Seq[String] =
    val totals = rows.groupMapReduce(_.restaurantName)(_.costOfOrder)(_ + _)

    val sortedByName = totals.toSeq.sortBy(_._1)

    val result = AnalysisHelpers.topN(sortedByName, 5) {
      case (_, total) => math.round(total * 100.0)
    }

    result.zipWithIndex.map { case ((restaurant, total), index) =>
      s"${index + 1}|$restaurant|${AnalysisHelpers.formatNum(total)}"
    }

// ai-assisted: #1 (B)
// Q2: Mean food preparation time for each restaurant.
object Q2Analysis extends Analysis[Seq[String]]:

  val name = "Q2"

  def run(rows: Seq[FoodOrder]): Seq[String] =
    rows
      .groupMap(_.restaurantName)(_.prepTime)
      .toSeq
      .sortBy(_._1)
      .map { case (restaurant, times) =>
        val mean = times.sum / times.size
        s"$restaurant|${AnalysisHelpers.formatNum(mean)}"
      }

// ai-assisted: #1 (B)
// Q3: Select the top 20% of restaurants by mean order cost,
// then keep restaurants whose mean delivery time is below
// the overall mean delivery time across all restaurants.
object Q3Analysis extends Analysis[Seq[String]]:

  val name = "Q3"

  def run(rows: Seq[FoodOrder]): Seq[String] =
    val grouped = rows.groupMap(_.restaurantName) { row =>
      (row.costOfOrder, row.deliveryTime)
    }

    val averages = grouped.toSeq.map { case (restaurant, values) =>
      val meanCost = values.map(_._1).sum / values.size
      val meanDelivery = values.map(_._2).sum / values.size
      (restaurant, meanCost, meanDelivery)
    }

    if averages.isEmpty then
      Seq.empty
    else
      val overallMeanDelivery =
        averages.map(_._3).sum / averages.size

      val k = math.ceil(0.20 * averages.size).toInt

      val sortedByName = averages.sortBy(_._1)

      val topRestaurants =
        AnalysisHelpers.topN(sortedByName, k) {
          case (_, meanCost, _) => math.round(meanCost * 100.0)
        }

      topRestaurants
        .filter(_._3 < overallMeanDelivery)
        .map { case (restaurant, meanCost, meanDelivery) =>
          s"$restaurant|${AnalysisHelpers.formatNum(meanCost)}|${AnalysisHelpers.formatNum(meanDelivery)}"
        }

// ai-assisted: #1 (B)
// Q4: Percentage change in total order cost between weekdays.
object Q4Analysis extends Analysis[Seq[String]]:

  val name = "Q4"

  def run(rows: Seq[FoodOrder]): Seq[String] =
    val totals = rows.groupMapReduce(_.dayOfWeek)(_.costOfOrder)(_ + _)

    val periods = totals.toSeq.sortBy(_._1)

    periods
      .sliding(2)
      .collect {
        case Seq((_, previous), (currentPeriod, current)) =>
          val change =
            if previous == 0.0 then
              "n/a"
            else
              val percentageChange =
                ((current - previous) / previous) * 100.0

              AnalysisHelpers.formatNum(percentageChange)

          s"$currentPeriod|$change"
      }
      .toSeq