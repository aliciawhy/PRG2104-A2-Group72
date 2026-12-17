# Distinction Challenge: D2 — Dataset-Generic Analyses
<!-- ai-assisted: #10 (R) -->
This project implements D2 using a `Metrics[T]` type class to allow the same Q1–Q3 analysis algorithms to operate on two different datasets without duplicating the analysis logic.

The `Metrics[T]` trait defines the fields required by each analysis, including entity names and numerical values. Given instances are provided for `FoodOrder` and `CropRecord`, mapping the NYC restaurant dataset and Crop Production Statistics dataset to the shared analytical operations.

The `GenericAnalyses` object contains the reusable implementations of Q1, Q2 and Q3. These algorithms perform grouping, aggregation, sorting and filtering independently of the underlying dataset. The original `Q1Analysis`, `Q2Analysis` and `Q3Analysis` objects remain as wrappers, preserving the original interface. Q4 remains specific to the restaurant dataset because its weekday-based calculation does not have an equivalent requirement in the second dataset.

One trade-off is that each new dataset requires its own `Metrics` instance. However, this provides explicit compile-time mappings and avoids duplicating the analytical algorithms.

The second dataset also uses a separate CSV loader to handle its column names and incomplete records.

The marker can run both datasets using:

`sbt "run data/dataset.csv data/APY.csv"`

This demonstrates parametric polymorphism, abstraction and separation of analytical logic from dataset-specific data.
