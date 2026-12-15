
package a2

import munit.FunSuite
import a2.io.{CsvLoader, CropCsvLoader}
import a2.model.*
import a2.analysis.*

class ExampleSuite extends FunSuite:

  private val header =
    "restaurant_name,cost_of_the_order,day_of_the_week,food_preparation_time,delivery_time"

  private def row(
      name: String,
      cost: String,
      day: String,
      prep: String,
      delivery: String
  ): String =
    s"$name,$cost,$day,$prep,$delivery"

  private val sampleRows = List(
    FoodOrder("Alpha", 20.0, "Weekday", 10.0, 20.0),
    FoodOrder("Alpha", 30.0, "Weekend", 20.0, 30.0),
    FoodOrder("Beta", 40.0, "Weekday", 30.0, 10.0),
    FoodOrder("Gamma", 10.0, "Weekend", 40.0, 40.0)
  )

  // Sample data for D2 generic analysis tests.
  private val cropRows = List(
    CropRecord("StateA", "District1", "Rice", "Kharif", 10.0, 100.0),
    CropRecord("StateA", "District1", "Rice", "Rabi", 20.0, 300.0),
    CropRecord("StateB", "District2", "Wheat", "Rabi", 5.0, 250.0),
    CropRecord("StateC", "District3", "Maize", "Kharif", 8.0, 50.0),
    CropRecord("StateD", "District4", "Rice", "Kharif", 7.0, 80.0),
    CropRecord("StateE", "District5", "Barley", "Rabi", 9.0, 40.0)
  )

  test("1. Parses a valid CSV record"):
    val (orders, quality) =
      CsvLoader.parseLines(List(
        header,
        row("Alpha", "20.0", "Weekday", "10", "20")
      ))

    assertEquals(orders.size, 1)
    assertEquals(orders.head.restaurantName, "Alpha")
    assertEquals(quality.read, 1)
    assertEquals(quality.accepted, 1)
    assertEquals(quality.rejected, 0)

  test("2. Parses quoted commas in restaurant names"):
    val (orders, _) =
      CsvLoader.parseLines(List(
        header,
        row("\"Alpha, Restaurant\"", "20", "Weekday", "10", "20")
      ))

    assertEquals(orders.head.restaurantName, "Alpha, Restaurant")

  test("3. Rejects records with the wrong number of columns"):
    val (orders, quality) =
      CsvLoader.parseLines(List(
        header,
        "Alpha,20,Weekday,10"
      ))

    assertEquals(orders.size, 0)
    assertEquals(quality.rejected, 1)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[WrongColumnCount]))

  test("4. Rejects records with missing required fields"):
    val (orders, quality) =
      CsvLoader.parseLines(List(
        header,
        row("Alpha", "20", "", "10", "20")
      ))

    assertEquals(orders.size, 0)
    assertEquals(quality.rejected, 1)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[MissingField]))

  test("5. Rejects invalid numeric values"):
    val (orders, quality) =
      CsvLoader.parseLines(List(
        header,
        row("Alpha", "not-a-number", "Weekday", "10", "20")
      ))

    assertEquals(orders.size, 0)
    assertEquals(quality.rejected, 1)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[BadNumber]))

  test("6. Rejects duplicate valid records"):
    val record = row("Alpha", "20", "Weekday", "10", "20")

    val (orders, quality) =
      CsvLoader.parseLines(List(header, record, record))

    assertEquals(orders.size, 1)
    assertEquals(quality.accepted, 1)
    assertEquals(quality.rejected, 1)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[DuplicateFound]))

  test("7. Q1 returns restaurants by total cost"):
    val result = Q1Analysis.run(sampleRows)

    // Alpha = 20 + 30 = 50; Beta = 40; Gamma = 10.
    assertEquals(result.head, "1|Alpha|50.00")

  test("8. Q2 calculates mean preparation time"):
    val result = Q2Analysis.run(sampleRows)

    // Alpha = (10 + 20) / 2 = 15.
    assertEquals(
      result.find(_.startsWith("Alpha|")),
      Some("Alpha|15.00")
    )

  test("9. Q3 filters restaurants using overall mean delivery time"):
    val result = Q3Analysis.run(sampleRows)

    // Beta has the highest mean cost and below-average delivery time.
    assertEquals(result, Seq("Beta|40.00|10.00"))

  test("10. Q4 calculates percentage change"):
    val result = Q4Analysis.run(sampleRows)

    // Weekday = 60; Weekend = 40; change = -33.33%.
    assertEquals(result, Seq("Weekend|-33.33"))

  test("11. Empty input produces no analysis results"):
    assertEquals(Q1Analysis.run(Seq.empty), Seq.empty)
    assertEquals(Q2Analysis.run(Seq.empty), Seq.empty)
    assertEquals(Q3Analysis.run(Seq.empty), Seq.empty)
    assertEquals(Q4Analysis.run(Seq.empty), Seq.empty)

  // D2: Generic analysis tests using CropRecord.

  test("12. Generic Q1 calculates total production by crop"):
    val result = GenericAnalyses.q1(cropRows, 3)

    assertEquals(
      result,
      Seq(
        "1|Rice|480.00",
        "2|Wheat|250.00",
        "3|Maize|50.00"
      )
    )

  test("13. Generic Q2 calculates mean production by state"):
    val result = GenericAnalyses.q2(cropRows)

    assertEquals(
      result.find(_.startsWith("StateA|")),
      Some("StateA|200.00")
    )

    assertEquals(
      result.find(_.startsWith("StateB|")),
      Some("StateB|250.00")
    )

  test("14. Generic Q3 filters districts using mean area"):
    val result = GenericAnalyses.q3(cropRows)

    // District2 has the highest mean production (250).
    // Its mean area (5) is below the overall mean area (8.8).
    assertEquals(
      result,
      Seq("District2|250.00|5.00")
    )

  test("15. Crop CSV loader handles spaced headers and missing values"):
    val cropHeader =
      "State,District ,Crop,Crop_Year,Season,Area ,Production,Yield"

    val cropCsv =
      cropHeader + "\n" +
      "StateA,DistrictA,Rice,2020,Kharif ,10,100,10\n" +
      "StateB,DistrictB,Wheat,2020,Rabi,20,,5"

    val crops = CropCsvLoader.parseText(cropCsv)

    assertEquals(crops.size, 1)
    assertEquals(crops.head.state, "StateA")
    assertEquals(crops.head.district, "DistrictA")
    assertEquals(crops.head.crop, "Rice")
    assertEquals(crops.head.season, "Kharif")
    assertEquals(crops.head.production, 100.0)
