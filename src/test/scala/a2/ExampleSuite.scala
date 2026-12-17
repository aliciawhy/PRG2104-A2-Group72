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

  // One valid record: read = 1, accepted = 1, rejected = 0.
  // The restaurant name in the record is Alpha.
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

    // The comma inside quotes belongs to the restaurant name.
    // Expected restaurant name: Alpha, Restaurant.
    assertEquals(orders.head.restaurantName, "Alpha, Restaurant")

  test("3. Rejects records with the wrong number of columns"):
    val (orders, quality) =
      CsvLoader.parseLines(List(
        header,
        "Alpha,20,Weekday,10"
      ))

    // Header has 5 columns but the record has only 4.
    // Accepted = 0, rejected = 1.
    assertEquals(orders.size, 0)
    assertEquals(quality.rejected, 1)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[WrongColumnCount]))

  test("4. Rejects records with missing required fields"):
    val (orders, quality) =
      CsvLoader.parseLines(List(
        header,
        row("Alpha", "20", "", "10", "20")
      ))

    // The day_of_the_week field is empty.
    // Accepted = 0, rejected = 1.
    assertEquals(orders.size, 0)
    assertEquals(quality.rejected, 1)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[MissingField]))

  test("5. Rejects invalid numeric values"):
    val (orders, quality) =
      CsvLoader.parseLines(List(
        header,
        row("Alpha", "not-a-number", "Weekday", "10", "20")
      ))

    // The cost value "not-a-number" cannot be parsed as a Double.
    // Accepted = 0, rejected = 1.
    assertEquals(orders.size, 0)
    assertEquals(quality.rejected, 1)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[BadNumber]))

  test("6. Rejects duplicate valid records"):
    val record = row("Alpha", "20", "Weekday", "10", "20")

    val (orders, quality) =
      CsvLoader.parseLines(List(header, record, record))

    // Two identical records: the first is accepted and the second rejected.
    // Accepted = 1, rejected = 1.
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

    // Mean costs: Alpha = (20 + 30) / 2 = 25,
    // Beta = 40, Gamma = 10.
    // Top 20%: ceil(0.20 * 3) = 1 restaurant, which is Beta.
    // Mean delivery times: Alpha = (20 + 30) / 2 = 25,
    // Beta = 10, Gamma = 40.
    // Overall mean delivery = (25 + 10 + 40) / 3 = 25.
    // Beta qualifies because 10 < 25.
    assertEquals(result, Seq("Beta|40.00|10.00"))

  test("10. Q4 calculates percentage change"):
    val result = Q4Analysis.run(sampleRows)

    // Weekday total = 20 + 40 = 60.
    // Weekend total = 30 + 10 = 40.
    // Percentage change = ((40 - 60) / 60) * 100 = -33.33%.
    assertEquals(result, Seq("Weekend|-33.33"))

  test("11. Empty input produces no analysis results"):

    // Zero input records produce zero results for all four analyses
    assertEquals(Q1Analysis.run(Seq.empty), Seq.empty)
    assertEquals(Q2Analysis.run(Seq.empty), Seq.empty)
    assertEquals(Q3Analysis.run(Seq.empty), Seq.empty)
    assertEquals(Q4Analysis.run(Seq.empty), Seq.empty)

  // D2: Generic analysis tests using CropRecord.

  test("12. Generic Q1 calculates total production by crop"):
    val result = GenericAnalyses.q1(cropRows, 3)

    // Rice = 100 + 300 + 80 = 480.
    // Wheat = 250, Maize = 50, Barley = 40.
    // Top 3 in descending order: Rice, Wheat, Maize.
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

    // StateA mean production = (100 + 300) / 2 = 200.
    assertEquals(
      result.find(_.startsWith("StateA|")),
      Some("StateA|200.00")
    )

    // StateB has one record: mean production = 250 / 1 = 250.
    assertEquals(
      result.find(_.startsWith("StateB|")),
      Some("StateB|250.00")
    )

  test("14. Generic Q3 filters districts using mean area"):
    val result = GenericAnalyses.q3(cropRows)

    // Mean production: District1 = (100 + 300) / 2 = 200,
    // District2 = 250, District3 = 50, District4 = 80,
    // District5 = 40.
    // Top 20%: ceil(0.20 * 5) = 1 district (District2).
    // District1 mean area = (10 + 20) / 2 = 15.
    // Overall mean area = (15 + 5 + 8 + 7 + 9) / 5 = 8.8.
    // District2 qualifies because its mean area of 5 is below 8.8.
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
    // Two records: StateA is valid, StateB has missing production.
    // Accepted records = 2 - 1 = 1.
    // StateA's fields are retained and trailing spaces are trimmed.
    // Its production value is 100.0.
    assertEquals(crops.size, 1)
    assertEquals(crops.head.state, "StateA")
    assertEquals(crops.head.district, "DistrictA")
    assertEquals(crops.head.crop, "Rice")
    assertEquals(crops.head.season, "Kharif")
    assertEquals(crops.head.production, 100.0)

  // ai-assisted: #7 (T)
  test("16. Loads valid CSV fixture"):
    val (orders, quality) =
      CsvLoader.load("src/test/resources/fixtures/valid_orders.csv")

    // Four valid records in the fixture.
    // Read = 4, accepted = 4, rejected = 4 - 4 = 0.
    assertEquals(orders.size, 4)
    assertEquals(quality.read, 4)
    assertEquals(quality.accepted, 4)
    assertEquals(quality.rejected, 0)

  // ai-assisted: #8 (D)
  test("17. Loads malformed CSV fixture"):
    val (orders, quality) =
      CsvLoader.load("src/test/resources/fixtures/malformed_orders.csv")

    // Seven records excluding the header and blank line.
    // Accepted = 2: Alpha and Beta, Restaurant.
    // Rejected = 1 wrong column count + 1 missing field
    // + 2 bad numbers + 1 duplicate = 5.
    // Read = 2 + 5 = 7.
    assertEquals(quality.read, 7)
    assertEquals(quality.accepted, 2)
    assertEquals(quality.rejected, 5)
    assertEquals(orders.size, 2)
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[WrongColumnCount]))
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[MissingField]))
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[BadNumber]))
    assert(quality.errorCounts.keys.exists(_.isInstanceOf[DuplicateFound]))

   
  test("18. Q1 resolves tied totals alphabetically"):
    val tiedRows = List(
      FoodOrder("Beta", 20.0, "Weekday", 10.0, 20.0),
      FoodOrder("Alpha", 20.0, "Weekday", 10.0, 20.0),
      FoodOrder("Gamma", 50.0, "Weekend", 15.0, 25.0)
    )

    val result = Q1Analysis.run(tiedRows)

    // Gamma = 50, Alpha = 20, Beta = 20.
    // Alpha and Beta have equal totals.
    // Alphabetical tie-breaking places Alpha before Beta.
    assertEquals(
      result,
      Seq(
        "1|Gamma|50.00",
        "2|Alpha|20.00",
        "3|Beta|20.00"
      )
    )
  
  test("19. Q1 resolves ties after rounding"):
    val roundedRows = List(
      FoodOrder("Beta", 20.004, "Weekday", 10.0, 20.0),
      FoodOrder("Alpha", 20.001, "Weekday", 10.0, 20.0)
    )

    val result = Q1Analysis.run(roundedRows)

    // Beta = 20.004 rounded to 20.00.
    // Alpha = 20.001 rounded to 20.00.
    // Both totals are equal at 2 decimal places.
    // Alphabetical order places Alpha before Beta.
    assertEquals(
      result,
      Seq(
        "1|Alpha|20.00",
        "2|Beta|20.00"
      )
    )

  test("20. Q1 calculates total costs from CSV fixture"):
    val (orders, _) =
      CsvLoader.load("src/test/resources/fixtures/valid_orders.csv")

    // Alpha = 20 + 30 = 50, Beta = 40, Gamma = 10.
    assertEquals(
      Q1Analysis.run(orders),
      Seq("1|Alpha|50.00", "2|Beta|40.00", "3|Gamma|10.00")
    )

  test("21. Q2 calculates mean preparation time from CSV fixture"):
    val (orders, _) =
      CsvLoader.load("src/test/resources/fixtures/valid_orders.csv")

    // Alpha = (10 + 20) / 2 = 15.
    // Beta = 30 / 1 = 30, Gamma = 40 / 1 = 40.
    assertEquals(
      Q2Analysis.run(orders),
      Seq("Alpha|15.00", "Beta|30.00", "Gamma|40.00")
    )

  test("22. Q3 filters restaurants from CSV fixture"):
    val (orders, _) =
      CsvLoader.load("src/test/resources/fixtures/valid_orders.csv")

    // Top 20% = ceil(0.20 * 3) = 1.
    // Beta has the highest mean cost of 40.
    // Overall mean delivery = (25 + 10 + 40) / 3 = 25.
    // Beta qualifies because 10 < 25.
    assertEquals(
      Q3Analysis.run(orders),
      Seq("Beta|40.00|10.00")
    )

  test("23. Q4 calculates percentage change from CSV fixture"):
    val (orders, _) =
      CsvLoader.load("src/test/resources/fixtures/valid_orders.csv")

    // Weekday = 20 + 40 = 60.
    // Weekend = 30 + 10 = 40.
    // Change = ((40 - 60) / 60) * 100 = -33.33%.
    assertEquals(
      Q4Analysis.run(orders),
      Seq("Weekend|-33.33")
    )

  test("24. Q1 excludes rejected records from malformed CSV fixture"):
    val (orders, _) =
      CsvLoader.load("src/test/resources/fixtures/malformed_orders.csv")

    // Only two valid records remain.
    // Beta, Restaurant = 30, Alpha = 20.
    // The duplicate Alpha record must not increase its total.
    assertEquals(
      Q1Analysis.run(orders),
      Seq("1|Beta, Restaurant|30.00", "2|Alpha|20.00")
    )

  test("25. Q4 excludes rejected records from malformed CSV fixture"):
    val (orders, _) =
      CsvLoader.load("src/test/resources/fixtures/malformed_orders.csv")

    // Accepted weekday total = 20.
    // Accepted weekend total = 30.
    // Change = ((30 - 20) / 20) * 100 = 50%.
    assertEquals(
      Q4Analysis.run(orders),
      Seq("Weekend|50.00")
    )
