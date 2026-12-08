# Required packages
library(daltoolbox)
library(tspredit)

## ------------------------------------------------------------
## Didactic example: ROLLING FORECAST ORIGIN
## ------------------------------------------------------------
# Instead of a single holdout, we evaluate the model at several "origins":
# we repeatedly move the cut-off forward by `horizon` points, each time
# training on everything up to the origin and forecasting the next `horizon`
# points. Averaging the metrics across origins gives a more robust estimate.
#
# Key idea: one origin is just a forecast on the series TRUNCATED at that origin.
# So we reuse a single-holdout helper and call it on growing truncations.

## Single-holdout, multi-step forecast on one series (same helper as the benchmarks).
run_forecast <- function(model, serie, sw_size, horizon) {
  if (inherits(model, "ts_arima")) {
    ts   <- ts_data(serie, 1)
    samp <- ts_sample(ts, test_size = horizon)
    fitted     <- fit(model, x = samp$train)
    prediction <- as.vector(predict(fitted, x = samp$test[1, ], steps_ahead = horizon))
    output     <- as.vector(samp$test)[1:horizon]
  } else {
    ts   <- ts_data(serie, sw_size)
    samp <- ts_sample(ts, test_size = horizon)
    io_train <- ts_projection(samp$train)
    io_test  <- ts_projection(samp$test)
    fitted     <- fit(model, x = io_train$input, y = io_train$output)
    prediction <- as.vector(predict(fitted, x = io_test$input[1, ], steps_ahead = horizon))
    output     <- as.vector(io_test$output)[1:horizon]
  }
  ev <- evaluate(fitted, output, prediction)
  list(mse = ev$mse, smape = ev$smape, R2 = ev$R2)
}

## One method over a rolling origin: returns one metric row per origin.
rolling_origin <- function(model, model_name, serie, sw_size, horizon, n_origins) {
  n <- length(serie)
  rows <- list()
  for (o in seq_len(n_origins)) {
    # Origin o trains on serie[1:trunc] and tests the next `horizon` points.
    # o = n_origins uses the full series (last `horizon` as test);
    # earlier origins step the cut-off back by `horizon` each time.
    trunc <- n - (n_origins - o) * horizon
    serie_o <- serie[1:trunc]

    res <- tryCatch(run_forecast(model, serie_o, sw_size, horizon),
                    error = function(e) { message(e$message); NULL })
    if (is.null(res)) next
    rows[[length(rows) + 1]] <- data.frame(
      method = model_name, origin = o, train_end = trunc,
      mse = res$mse, smape = res$smape, R2 = res$R2,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

## ------------------------------------------------------------
## Data and parameters ----
## ------------------------------------------------------------
data(fertilizers)                       # mini version shipped with tspredit
fertilizers <- loadfulldata(fertilizers)  # full dataset (list of series)

serie      <- as.numeric(fertilizers[[1]])   # a single series, for clarity
serie_name <- names(fertilizers)[1]

sw_size   <- 10   # sliding-window length for the window-based learner
horizon   <- 5    # forecast horizon at each origin
n_origins <- 5    # number of rolling origins

# A couple of methods keep the example readable.
methods <- list(
  arima = ts_arima(),
  elm   = ts_elm(ts_norm_gminmax(), input_size = 7, nhid = 5, actfun = "sig")
)

## ------------------------------------------------------------
## Run the rolling-origin evaluation ----
## ------------------------------------------------------------
detail <- do.call(rbind, lapply(seq_along(methods), function(j) {
  rolling_origin(methods[[j]], names(methods)[j], serie, sw_size, horizon, n_origins)
}))

cat(sprintf("Rolling-origin evaluation on series '%s' (%d origins, horizon %d)\n\n",
            serie_name, n_origins, horizon))
print(detail, row.names = FALSE)

## Average metrics per method across origins.
summary_ro <- aggregate(cbind(mse, smape, R2) ~ method, data = detail, FUN = mean)
cat("\nMean across origins:\n")
print(summary_ro, row.names = FALSE)

dir.create("results", showWarnings = FALSE, recursive = TRUE)
write.csv(detail,     file = file.path("results", "rolling_origin_detail.csv"),  row.names = FALSE)
write.csv(summary_ro, file = file.path("results", "rolling_origin_summary.csv"), row.names = FALSE)
