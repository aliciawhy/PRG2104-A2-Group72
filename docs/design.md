# Design (write before your first AI prompt)

Date:12 December 2026



1. **Package Structure**
* model: Holds case class FoodOrder(restaurantName: String, costOfOrder: Double, dayOfWeek: String, prepTime: Double, deliveryTime: Double) which represents one immutable food order record. Defines ParseError ADT as a sealed trait with error cases WrongColumnCount, MissingField, BadNumber, and DuplicateFound.
* io - Opens dataset.csv, parses and validates each row returning Either\[ParseError, FoodOrder]
* analysis: Takes the cleaned rows from model and runs calculations for Q1, Q2, Q3 and Q4 without importing from io or report. Holds a generic helper function topN\[A,K:Ordering] to be reused for Q1 and Q3, and a trait Analysis\[R] with name and run(rows: Seq\[FoodOrder]): R.
* report: Formats the calculation output from analysis into five sections: == DATA QUALITY ==, == Q1 ==, == Q2 ==, == Q3 ==, == Q4 ==
* Main: Calls io to load and parse dataset.csv, passes cleaned rows to analysis, and prints the report. Reads args(0) or defaults to data/dataset.csv.



**2. Distinction Challenge: D2 Dataset-generic analyses**

