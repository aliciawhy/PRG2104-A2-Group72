# PRG2104 Assignment 2 — Group 72
<!-- ai-assisted: #8 -->
* Dataset: #4 — NYC Restaurants — Food Ordering & Delivery
* Source: https://www.kaggle.com/datasets/ahsan81/food-ordering-and-delivery-app-dataset
* Licence: CC0 — Public Domain
* data/dataset.csv: Full downloaded dataset (1,898 records)
* Roles: Architect — Wong Hui Yue; Coder — Samyuktha Robert; Documenter — Jaspreet Kaur
* Group Parameters: N = 5, AGG = mean, P = 20%, Q4 twist = change
* Q4 interpretation: The total order cost on weekends was 150.98% higher than on weekdays.

## Distinction Challenge

* Challenge: D2 — Dataset-generic analyses
* Secondary dataset: #3 — India Crop Production
* Dataset file: data/APY.csv
* Generic analyses: Q1, Q2 and Q3 are reused across both datasets through the Metrics type class.

## How to run

Run the primary dataset:
sbt "run data/dataset.csv"
Run both datasets for the Distinction Challenge:
sbt "run data/dataset.csv data/APY.csv"

## How to run tests

sbt test
