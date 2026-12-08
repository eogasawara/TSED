# Required packages
library(daltoolbox)
library(harbinger)

## ------------------------------------------------------------
## Didactic example: THE CORE DETECTION WORKFLOW
## ------------------------------------------------------------
# The whole Harbinger workflow in four steps:
#   1) choose a detector   2) fit it on a series
#   3) detect events       4) evaluate against the ground-truth labels.
# Here we use FBIAD (a simple anomaly detector) on one GECCO series.

## ------------------------------------------------------------
## Data ----
## ------------------------------------------------------------
data(gecco)                   # mini version shipped with harbinger
gecco <- loadfulldata(gecco)  # full dataset (list of labelled series)

serie <- gecco[[1]][16500:18000, ]  # one series; $value is the signal, $event the labels

## ------------------------------------------------------------
## 1-2) Choose a detector and fit it ----
## ------------------------------------------------------------
model <- hanr_fbiad()
model <- fit(model, serie$value)

## ------------------------------------------------------------
## 3) Detect events ----
## ------------------------------------------------------------
detection <- detect(model, serie$value)

cat(sprintf("Detected events: %d   |   True events: %d\n",
            sum(detection$event, na.rm = TRUE), sum(serie$event)))
cat("\nFirst detected events (row index within the slice):\n")
print(head(detection[detection$event, ], 10), row.names = FALSE)

## ------------------------------------------------------------
## 4) Evaluate (soft evaluation with a tolerance window) ----
## ------------------------------------------------------------
ev <- evaluate(har_eval_soft(sw_size = 15), detection$event, serie$event)
cat(sprintf("\nSoftED (sw_size=15):  precision=%.3f  recall=%.3f  F1=%.3f\n",
            ev$precision, ev$recall, ev$F1))

## ------------------------------------------------------------
## Optional: save a plot of the detection ----
## ------------------------------------------------------------
dir.create("results", showWarnings = FALSE, recursive = TRUE)
grf <- har_plot(model, serie$value, detection, serie$event)
ggplot2::ggsave(file.path("results", "example_detect.png"), grf, width = 10, height = 4, dpi = 120)
cat("\nPlot saved to results/example_detect.png\n")
