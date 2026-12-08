# Required packages
library(daltoolbox)
library(harbinger)

## ------------------------------------------------------------
## Didactic example: COMPARING DETECTOR FAMILIES
## ------------------------------------------------------------
# Different detectors look for different things. Here we run three families on
# the SAME series and compare them with soft evaluation:
#   - hanr_fbiad : anomalies from a feature-based iterative approach
#   - hanr_fft   : anomalies from the frequency (spectral) domain
#   - hcp_scp    : change points (shifts in regime), not point anomalies
# Same data + same metric -> the differences are purely the detector.

## ------------------------------------------------------------
## Data ----
## ------------------------------------------------------------
data(gecco)                   # mini version shipped with harbinger
gecco <- loadfulldata(gecco)  # full dataset (list of labelled series)

serie <- gecco[[1]][16500:18000, ]

## ------------------------------------------------------------
## Detectors to compare ----
## ------------------------------------------------------------
detectors <- list(
  fbiad = hanr_fbiad(),
  fft   = hanr_fft(),
  scp   = hcp_scp()
)

## ------------------------------------------------------------
## Fit, detect and evaluate each one ----
## ------------------------------------------------------------
rows <- list()
for (j in seq_along(detectors)) {
  name <- names(detectors)[j]
  res <- tryCatch({
    model     <- fit(detectors[[j]], serie$value)
    detection <- detect(model, serie$value)
    ev <- evaluate(har_eval_soft(sw_size = 15), detection$event, serie$event)
    data.frame(detector = name, events = sum(detection$event, na.rm = TRUE),
               precision = ev$precision, recall = ev$recall, F1 = ev$F1)
  }, error = function(e) { message(sprintf("%s failed: %s", name, e$message)); NULL })
  if (!is.null(res)) rows[[length(rows) + 1]] <- res
}

result <- do.call(rbind, rows)

cat(sprintf("Detectors on one series (%d points), SoftED sw_size=15:\n\n", nrow(serie)))
print(result, row.names = FALSE, digits = 4)

dir.create("results", showWarnings = FALSE, recursive = TRUE)
write.csv(result, file = file.path("results", "example_detectors.csv"), row.names = FALSE)
