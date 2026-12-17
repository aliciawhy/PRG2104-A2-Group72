
package a2.analysis

import a2.model.{CropRecord, FoodOrder}
import java.util.Locale

/** D2: Type class for dataset-specific metric mappings. */
trait Metrics[T]:
  def q1Entity(row: T): String
  def q1Value(row: T): Double

  def q2Entity(row: T): String
  def q2Value(row: T): Double

  def q3Entity(row: T): String
  def q3Value1(row: T): Double
  def q3Value2(row: T): Double

/** Companion object providing [[Metrics]] instances for [[FoodOrder]] and [[CropRecord]]. */
object Metrics:

  // Metrics for the original NYC Restaurants dataset.
  given Metrics[FoodOrder] with
    def q1Entity(row: FoodOrder): String = row.restaurantName
    def q1Value(row: FoodOrder): Double = row.costOfOrder

    def q2Entity(row: FoodOrder): String = row.restaurantName
    def q2Value(row: FoodOrder): Double = row.prepTime

    def q3Entity(row: FoodOrder): String = row.restaurantName
    def q3Value1(row: FoodOrder): Double = row.costOfOrder
    def q3Value2(row: FoodOrder): Double = row.deliveryTime

  // Metrics for the Crop Production dataset.
  given Metrics[CropRecord] with
    def q1Entity(row: CropRecord): String = row.crop
    def q1Value(row: CropRecord): Double = row.production

    def q2Entity(row: CropRecord): String = row.state
    def q2Value(row: CropRecord): Double = row.production

    def q3Entity(row: CropRecord): String = row.district
    def q3Value1(row: CropRecord): Double = row.production
    def q3Value2(row: CropRecord): Double = row.area


/** Common interface for the original analyses. */
trait Analysis[R]:
  def name: String
  def run(rows: Seq[FoodOrder]): R


/** Reusable generic helper functions for ranking and number formatting. */
object AnalysisHelpers:

  /** Selects the top `n` elements ordered descending by `key`, preserving existing order on ties. */
  def topN[A, K: Ordering](
      xs: Seq[A],
      n: Int
  )(key: A => K): Seq[A] =
    xs.sortBy(key)(using summon[Ordering[K]].reverse).take(n)

  /** Formats a Double to 2 decimal places using a standard US decimal point. */
  def formatNum(value: Double): String =
    String.format(Locale.US, "%.2f", Double.box(value))


// ai-assisted: #3 (D)
/** D2: Generic Q1-Q3 algorithms shared by different datasets.*/
object GenericAnalyses:

  /** Q1: Sum metric values and return the top N entities. */
  def q1[T](rows: Seq[T], n: Int)(using m: Metrics[T]): Seq[String] =
    val totals =
      rows.groupMapReduce(m.q1Entity)(m.q1Value)(_ + _)

    val sortedByName = totals.toSeq.sortBy(_._1)

    val result = AnalysisHelpers.topN(sortedByName, n) {
      case (_, total) => math.round(total * 100.0)
    }

    result.zipWithIndex.map { case ((entity, total), index) =>
      s"${index + 1}|$entity|${AnalysisHelpers.formatNum(total)}"
    }

  /** Q2: Calculate the mean metric value for each entity.*/
  def q2[T](rows: Seq[T])(using m: Metrics[T]): Seq[String] =
    rows
      .groupMap(m.q2Entity)(m.q2Value)
      .toSeq
      .sortBy(_._1)
      .map { case (entity, values) =>
        val mean = values.sum / values.size
        s"$entity|${AnalysisHelpers.formatNum(mean)}"
      }

  /** Q3: Select the top percentage by the first mean, then filter using the overall mean of the second metric. */
  def q3[T](
      rows: Seq[T],
      percentage: Double = 0.20
  )(using m: Metrics[T]): Seq[String] =

    val grouped = rows.groupMap(m.q3Entity) { row =>
      (m.q3Value1(row), m.q3Value2(row))
    }

    val averages = grouped.toSeq.map { case (entity, values) =>
      val mean1 = values.map(_._1).sum / values.size
      val mean2 = values.map(_._2).sum / values.size
      (entity, mean1, mean2)
    }

    if averages.isEmpty then
      Seq.empty
    else
      val overallMean = averages.map(_._3).sum / averages.size
      val k = math.ceil(percentage * averages.size).toInt

      val sortedByName = averages.sortBy(_._1)

      val topEntities = AnalysisHelpers.topN(sortedByName, k) {
        case (_, mean1, _) => math.round(mean1 * 100.0)
      }

      topEntities
        .filter(_._3 < overallMean)
        .map { case (entity, mean1, mean2) =>
          s"$entity|${AnalysisHelpers.formatNum(mean1)}|${AnalysisHelpers.formatNum(mean2)}"
        }


/** Q1: Top 5 restaurants by total order cost. */
object Q1Analysis extends Analysis[Seq[String]]:

  val name = "Q1"

  def run(rows: Seq[FoodOrder]): Seq[String] =
    GenericAnalyses.q1(rows, 5)


/** Q2: Mean food preparation time for each restaurant.*/
object Q2Analysis extends Analysis[Seq[String]]:

  val name = "Q2"

  def run(rows: Seq[FoodOrder]): Seq[String] =
    GenericAnalyses.q2(rows)


/** Q3: Top 20% of restaurants by mean order cost, filtered by below-average mean delivery time.*/
object Q3Analysis extends Analysis[Seq[String]]:

  val name = "Q3"

  def run(rows: Seq[FoodOrder]): Seq[String] =
    GenericAnalyses.q3(rows)


/** Q4: Percentage change in total order cost between weekdays. */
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
