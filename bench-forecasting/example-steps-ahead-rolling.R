# Required packages
library(daltoolbox)
library(tspredit)

## ------------------------------------------------------------
## Didactic example: STEPS-AHEAD ERROR OVER A ROLLING ORIGIN
## ------------------------------------------------------------
# This combines the two previous examples. For each rolling origin we forecast
# `horizon` steps ahead and record the error at EACH step. Aggregating across
# origins gives, per step h, the MEAN and the SPREAD (sd) of the error.
# This shows not only that the error grows with the horizon, but how variable
# the h-step-ahead error is across different origins.

## Train on everything but the last `horizon` points, then forecast them.
## Returns the actual vs predicted vectors aligned by step (1..horizon).
forecast_steps <- function(model, serie, sw_size, horizon) {
  if (inherits(model, "ts_arima")) {
    ts   <- ts_data(serie, 1)
    samp <- ts_sample(ts, test_size = horizon)
    fitted     <- fit(model, x = samp$train)
    prediction <- as.vector(predict(fitted, x = samp$test[1, ], steps_ahead = horizon))
    actual     <- as.vector(samp$test)[1:horizon]
  } else {
    ts   <- ts_data(serie, sw_size)
    samp <- ts_sample(ts, test_size = horizon)
    io_train <- ts_projection(samp$train)
    io_test  <- ts_projection(samp$test)
    fitted     <- fit(model, x = io_train$input, y = io_train$output)
    prediction <- as.vector(predict(fitted, x = io_test$input[1, ], steps_ahead = horizon))
    actual     <- as.vector(io_test$output)[1:horizon]
  }
  data.frame(step = seq_len(horizon), actual = actual, predicted = prediction)
}

## Per-step error across rolling origins: returns mean and sd of the absolute
## percentage error for each step h (1..horizon), aggregated over origins.
steps_over_origins <- function(model, model_name, serie, sw_size, horizon, n_origins) {
  n <- length(serie)
  per_origin <- list()
  for (o in seq_len(n_origins)) {
    trunc <- n - (n_origins - o) * horizon          # truncate the series at this origin
    df <- tryCatch(forecast_steps(model, serie[1:trunc], sw_size, horizon),
                   error = function(e) { message(e$message); NULL })
    if (is.null(df)) next
    df$ape    <- 100 * abs(df$actual - df$predicted) / abs(df$actual)
    df$origin <- o
    per_origin[[length(per_origin) + 1]] <- df
  }
  stacked <- do.call(rbind, per_origin)

  # Aggregate the per-step error across origins.
  do.call(rbind, lapply(sort(unique(stacked$step)), function(s) {
    v <- stacked$ape[stacked$step == s]
    data.frame(method = model_name, step = s,
               mean_ape = mean(v), sd_ape = stats::sd(v), n_origins = length(v),
               stringsAsFactors = FALSE)
  }))
}

## ------------------------------------------------------------
## Data and parameters ----
## ------------------------------------------------------------
data(fertilizers)                       # mini version shipped with tspredit
fertilizers <- loadfulldata(fertilizers)  # full dataset (list of series)

serie      <- as.numeric(fertilizers[[1]])   # a single series, for clarity
serie_name <- names(fertilizers)[1]

sw_size   <- 10   # sliding-window length for the window-based learner
horizon   <- 5    # steps ahead forecast at each origin
n_origins <- 6    # number of rolling origins to average the per-step error over

methods <- list(
  arima = ts_arima(),
  elm   = ts_elm(ts_norm_gminmax(), input_size = 7, nhid = 5, actfun = "sig")
)

## ------------------------------------------------------------
## Run and report per-step error (mean +/- sd across origins) ----
## ------------------------------------------------------------
result <- do.call(rbind, lapply(seq_along(methods), function(j) {
  steps_over_origins(methods[[j]], names(methods)[j], serie, sw_size, horizon, n_origins)
}))

cat(sprintf("Per-step error over %d rolling origins | series '%s' | horizon %d\n",
            n_origins, serie_name, horizon))
cat("(mean_ape = average absolute %% error at step h; sd_ape = its spread across origins)\n\n")
print(result, row.names = FALSE, digits = 4)

dir.create("results", showWarnings = FALSE, recursive = TRUE)
write.csv(result, file = file.path("results", "steps_ahead_rolling.csv"), row.names = FALSE)
