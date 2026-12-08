# Required packages
library(daltoolbox)
library(harbinger)

## ------------------------------------------------------------
## Didactic example: HARD vs SOFT EVALUATION
## ------------------------------------------------------------
# A detection rarely lands on the exact labelled timestamp. HARD evaluation
# (har_eval) only rewards exact hits, so it is pessimistic. SOFT evaluation
# (har_eval_soft, "SoftED") gives partial credit to detections that fall within
# a tolerance window of size `sw_size` around a true event.
# This example runs ONE detection and scores it with hard evaluation and with
# soft evaluation at several tolerance windows, so you can see the effect.

## ------------------------------------------------------------
## Data and one detection ----
## ------------------------------------------------------------
data(gecco)                   # mini version shipped with harbinger
gecco <- loadfulldata(gecco)  # full dataset (list of labelled series)

serie <- gecco[[1]][16500:18000, ]

model     <- fit(hanr_fbiad(), serie$value)
detection <- detect(model, serie$value)

## ------------------------------------------------------------
## Score the SAME detection with hard and soft evaluation ----
## ------------------------------------------------------------
rows <- list()

# Hard evaluation: exact matches only.
h <- evaluate(har_eval(), detection$event, serie$event)
rows[[1]] <- data.frame(eval = "hard", sw_size = 0,
                        precision = h$precision, recall = h$recall, F1 = h$F1)

# Soft evaluation: partial credit within a growing tolerance window.
for (w in c(5, 10, 20, 50)) {
  s <- evaluate(har_eval_soft(sw_size = w), detection$event, serie$event)
  rows[[length(rows) + 1]] <- data.frame(eval = "soft", sw_size = w,
                                          precision = s$precision, recall = s$recall, F1 = s$F1)
}

result <- do.call(rbind, rows)

cat("Same FBIAD detection scored under hard vs soft evaluation:\n")
cat("(larger sw_size = more temporal tolerance = more partial credit)\n\n")
print(result, row.names = FALSE, digits = 4)

dir.create("results", showWarnings = FALSE, recursive = TRUE)
write.csv(result, file = file.path("results", "example_soft_eval.csv"), row.names = FALSE)
