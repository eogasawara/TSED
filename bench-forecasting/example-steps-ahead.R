# Required packages
library(daltoolbox)
library(tspredit)

## ------------------------------------------------------------
## Didactic example: STEPS-AHEAD (multi-step) forecasting
## ------------------------------------------------------------
# A model is trained once, then asked to forecast `horizon` points into the
# future in one shot (`steps_ahead = horizon`). Because each step is predicted
# without seeing the true value of the previous step, the error typically GROWS
# with the horizon. This example makes that growth visible step by step.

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

## Per-step absolute percentage error and sMAPE accumulated up to each step.
add_errors <- function(df) {
  df$abs_pct_error <- 100 * abs(df$actual - df$predicted) / abs(df$actual)
  smape_step <- 200 * abs(df$actual - df$predicted) / (abs(df$actual) + abs(df$predicted))
  df$cum_smape <- cumsum(smape_step) / seq_along(smape_step)  # mean sMAPE over steps 1..k
  df
}

## ------------------------------------------------------------
## Data and parameters ----
## ------------------------------------------------------------
data(fertilizers)                       # mini version shipped with tspredit
fertilizers <- loadfulldata(fertilizers)  # full dataset (list of series)

serie      <- as.numeric(fertilizers[[1]])   # a single series, for clarity
serie_name <- names(fertilizers)[1]

sw_size <- 10    # sliding-window length for the window-based learner
horizon <- 10    # how many steps ahead to forecast

## Two learners, to see how the error-vs-horizon profile differs.
methods <- list(
  arima = ts_arima(),
  elm   = ts_elm(ts_norm_gminmax(), input_size = 7, nhid = 5, actfun = "sig")
)

## ------------------------------------------------------------
## Forecast `horizon` steps ahead and show the per-step error ----
## ------------------------------------------------------------
dir.create("results", showWarnings = FALSE, recursive = TRUE)
all_steps <- list()

for (j in seq_along(methods)) {
  model_name <- names(methods)[j]
  df <- add_errors(forecast_steps(methods[[j]], serie, sw_size, horizon))

  cat(sprintf("\n==== %s | series '%s' | %d steps ahead ====\n",
              toupper(model_name), serie_name, horizon))
  print(df, row.names = FALSE, digits = 4)

  df$method <- model_name
  all_steps[[j]] <- df
}

steps_table <- do.call(rbind, all_steps)
write.csv(steps_table, file = file.path("results", "steps_ahead_detail.csv"), row.names = FALSE)

cat("\nNote: 'cum_smape' is the mean sMAPE over steps 1..k; it usually rises with the horizon.\n")
