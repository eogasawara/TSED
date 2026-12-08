# Required packages
library(daltoolbox)
library(tspredit)
# library(daltoolboxdp)  # only needed for the torch models (ts_lstm, ts_conv1d)

safe_get <- function(lst, i) {
  if (i > 0 && i <= length(lst)) {
    lst[[i]]
  } else {
    NULL
  }
}

## ------------------------------------------------------------
## Evaluation protocol (single holdout, multi-step forecast) ----
## ------------------------------------------------------------
# Fits one model on a series and forecasts the last `horizon` points.
# ARIMA works on the raw series; the window-based learners (MLP/ELM/SVM/RF)
# use a sliding window of `sw_size` with `input_size` lags selected in the model.
run_forecast <- function(model, serie, sw_size, horizon) {
  if (inherits(model, "ts_arima")) {
    ts   <- ts_data(serie, 1)
    samp <- ts_sample(ts, test_size = horizon)
    start_time  <- Sys.time()
    fitted      <- fit(model, x = samp$train)
    fit_time    <- as.double(Sys.time() - start_time, units = "secs")
    prediction  <- as.vector(predict(fitted, x = samp$test[1, ], steps_ahead = horizon))
    output      <- as.vector(samp$test)[1:horizon]
  } else {
    ts   <- ts_data(serie, sw_size)
    samp <- ts_sample(ts, test_size = horizon)
    io_train <- ts_projection(samp$train)
    io_test  <- ts_projection(samp$test)
    start_time  <- Sys.time()
    fitted      <- fit(model, x = io_train$input, y = io_train$output)
    fit_time    <- as.double(Sys.time() - start_time, units = "secs")
    prediction  <- as.vector(predict(fitted, x = io_test$input[1, ], steps_ahead = horizon))
    output      <- as.vector(io_test$output)[1:horizon]
  }
  ev <- evaluate(fitted, output, prediction)
  list(mse = ev$mse, smape = ev$smape, R2 = ev$R2, fit_time = fit_time)
}

## ------------------------------------------------------------
## 1) Methods setup (fixed preprocessing, no tuning) ----
## ------------------------------------------------------------
# All learners share the SAME fixed preprocessing (global min-max) and fixed
# hyperparameters, so the comparison isolates the effect of the METHOD.
preproc    <- ts_norm_gminmax
input_size <- 7

methods <- list(
  arima = ts_arima(),                                                                 # baseline
  mlp   = ts_mlp(preproc(), input_size = input_size, size = 5, decay = 0.01, maxit = 1000),
  elm   = ts_elm(preproc(), input_size = input_size, nhid = 5, actfun = "sig"),
  svm   = ts_svm(preproc(), input_size = input_size, kernel = "radial", epsilon = 0.1, cost = 10),
  rf    = ts_rf(preproc(),  input_size = input_size, nodesize = 1, ntree = 100)
  # To add the torch learners, uncomment library(daltoolboxdp) above and:
  # lstm   = ts_lstm(preproc(),   input_size = input_size, epochs = 500),
  # conv1d = ts_conv1d(preproc(), input_size = input_size, epochs = 500)
)

## ------------------------------------------------------------
## 2) Data preparation ----
## ------------------------------------------------------------
dataset_name <- "fertilizers"
data(fertilizers)                       # mini version shipped with tspredit
fertilizers <- loadfulldata(fertilizers)  # download/load the full dataset (list of series)

sw_size <- 10   # sliding-window length for the window-based learners
horizon <- 5    # forecasting horizon (last `horizon` points are the test set)

# Number of series to benchmark. Use length(fertilizers) to run them all.
n_series <- 3

series_ts <- vector("list", n_series)
for (i in seq_along(series_ts)) {
  series_name <- names(fertilizers)[i]
  serie       <- as.numeric(fertilizers[[i]])
  if (length(serie) < sw_size + horizon + 1) {
    stop(sprintf("Series %s is too short (%d points) for sw_size=%d and horizon=%d.",
                 series_name, length(serie), sw_size, horizon))
  }
  series_ts[[i]] <- serie
  names(series_ts)[i] <- series_name
}

dir.create("results", showWarnings = FALSE, recursive = TRUE)

## ------------------------------------------------------------
## 3) Run each method on each series (with per-method cache) ----
## ------------------------------------------------------------
all_details <- list()

for (j in seq_along(methods)) {
  current_model <- methods[[j]]
  model_name    <- names(methods)[j]
  model_details <- list()

  cache_file <- file.path("results", sprintf("methods_%s.RData", model_name))
  if (file.exists(cache_file)) {
    load(file = cache_file)  # restores 'model_details'
  }

  for (i in seq_along(series_ts)) {
    series_name <- names(series_ts)[i]
    result <- safe_get(model_details, i)

    if (is.null(result)) {
      model_details[[i]] <- tryCatch({
        rf <- run_forecast(current_model, series_ts[[i]], sw_size, horizon)
        list(
          method      = model_name,
          dataset     = dataset_name,
          series      = series_name,
          mse         = rf$mse,
          smape       = rf$smape,
          R2          = rf$R2,
          time_fit    = rf$fit_time
        )
      }, error = function(e) {
        message(sprintf("Error in %s - %s: %s", model_name, series_name, e$message))
        NULL
      })
    }
    save(model_details, file = cache_file, compress = "xz")
  }

  all_details <- c(all_details, model_details)
}

## ------------------------------------------------------------
## 4) Performance summary ----
## ------------------------------------------------------------
summary_rows <- vector("list", length(all_details))
for (k in seq_along(all_details)) {
  exp_k <- all_details[[k]]
  if (is.null(exp_k)) next   # skip methods/series that failed
  summary_rows[[k]] <- data.frame(
    method   = exp_k$method,
    dataset  = exp_k$dataset,
    series   = exp_k$series,
    mse      = exp_k$mse,
    smape    = exp_k$smape,
    R2       = exp_k$R2,
    time_fit = exp_k$time_fit,
    stringsAsFactors = FALSE
  )
}

experiments_summary <- do.call(rbind, summary_rows)

## ------------------------------------------------------------
## 5) Persist summary ----
## ------------------------------------------------------------
save(experiments_summary, file = file.path("results", "summary_methods.RData"), compress = "xz")
write.csv(experiments_summary, file = file.path("results", "summary_methods.csv"), row.names = FALSE)

print(experiments_summary)
