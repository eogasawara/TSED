# TSPredIT Benchmarks & Examples

A small, self-contained set of R scripts for time-series forecasting with
[`tspredit`](https://github.com/cefet-rj-dal/tspredit), kept deliberately simple
(close in style to the Harbinger benchmark) so the learning curve is gentle.

The files are meant to be read **in order of increasing complexity**: start with
the examples to learn one concept at a time, then move to the benchmarks that put
everything together.

---

## Learning path (easiest → hardest)

### 1. `example-steps-ahead.R` — what is a multi-step forecast?
**Objective:** show how a model, trained **once**, forecasts `horizon` points in a
single shot (`steps_ahead = horizon`), and make it clear that the error usually
**grows with the horizon**.
**Teaches:** `ts_data` → `ts_sample` → `ts_projection` → `fit`/`predict`/`evaluate`,
and the per-step error (a step-by-step table of actual vs predicted).
**Scope:** one series, two learners (ARIMA, ELM), a single train/test split.
**Output:** printed per-step table; `results/steps_ahead_detail.csv`.

### 2. `example-rolling-origin.R` — how to evaluate more robustly
**Objective:** instead of a single split, evaluate the model at several
**origins** (the cut-off moves forward by `horizon` each time) and average the
metrics. This is the protocol the big DAI2M benchmark uses, in a few lines.
**Teaches:** that one origin is just a forecast on the series **truncated** at
that origin, so rolling origin = looping the single-holdout helper over growing
truncations.
**Scope:** one series, two learners, several origins.
**Output:** per-origin metrics + mean per method; `results/rolling_origin_detail.csv`,
`results/rolling_origin_summary.csv`.

### 3. `example-steps-ahead-rolling.R` — combining the two ideas
**Objective:** forecast `horizon` steps ahead at **each** rolling origin and
aggregate the error **per step** across origins, reporting its mean **and spread**
(sd). Shows not only that the h-step error grows, but how variable it is.
**Teaches:** how to summarise a forecasting method by `(step → mean ± sd error)`.
**Scope:** one series, two learners, several origins × `horizon` steps.
**Output:** per-step mean/sd table; `results/steps_ahead_rolling.csv`.

### 4. `benchmark-methods.R` — fixed preprocessing, compare methods
**Objective:** benchmark several learners on the same footing. All share the
**same fixed preprocessing** (`ts_norm_gminmax`) and fixed hyperparameters, so the
comparison isolates the effect of the **method**: ARIMA (baseline), MLP, ELM,
SVM, RF.
**Teaches:** the benchmark loop over methods × series, with a resumable per-method
cache and a tidy summary.
**Scope:** first `n_series` series (default 3), single holdout per series.
**Output:** `results/methods_<method>.RData` (cache); `results/summary_methods.{RData,csv}`.

### 5. `benchmark-preprocessing.R` — preprocessing with / without tuning
**Objective:** with the **same learner** (ELM), compare two configurations:
- `fixed_gminmax`: fixed preprocessing (`ts_norm_gminmax`), fixed hyperparameters,
  **no** tuning.
- `tuned_an`: **integrated tuning** (`ts_tune`) with a **different** preprocessing
  (`ts_norm_an`), searching `input_size` and ELM hyperparameters.
This isolates the effect of "fixed preproc, no tuning" vs "another preproc, with
integrated tuning" — the central idea of TSPredIT. (Most complex: adds the
cross-validated search, so it is also the slowest.)
**Teaches:** `ts_tune` (integrated tuning) alongside plain fixed models.
**Scope:** first `n_series` series (default 3).
**Output:** `results/preproc_<config>.RData` (cache); `results/summary_preprocessing.{RData,csv}`.

---

## Conventions shared by all scripts

- **Dataset:** `fertilizers`, loaded with `data(fertilizers)` (a mini sample shipped
  with `tspredit`) and then `fertilizers <- loadfulldata(fertilizers)` to download
  the full list of series. Swap it for any other `tspredit` collection
  (`bioenergy`, `gdp`, `NN3`, `climate`, ...) — same mechanism.
- **Protocol:** the last `horizon` points are the test set; forecasting is
  multi-step (`steps_ahead = horizon`). ARIMA works on the raw series; the
  window-based learners (MLP/ELM/SVM/RF) use a sliding window of `sw_size` and
  select `input_size` lags.
- **Metrics:** `evaluate()` returns `mse`, `smape`, `R2`.

## Requirements

- R (>= 4.1 recommended)
- Packages: `daltoolbox`, `tspredit`
- Internet access on first run (so `loadfulldata()` can download the full dataset)
- Optional: `daltoolboxdp` for the torch learners (`ts_lstm`, `ts_conv1d`), which
  need a Python backend via `reticulate`.

```r
install.packages(c("daltoolbox", "tspredit"))
```

## How to run

From this folder (so results land in `./results/`), in the same easy→hard order:

```sh
Rscript example-steps-ahead.R
Rscript example-rolling-origin.R
Rscript example-steps-ahead-rolling.R
Rscript benchmark-methods.R
Rscript benchmark-preprocessing.R
# or inside R, e.g.: source("example-steps-ahead.R")
```

## Results and caching

- Examples write CSV tables under `results/`.
- Benchmarks additionally cache per-method/config details (`results/methods_*.RData`,
  `results/preproc_*.RData`) so interrupted runs resume without recomputing finished
  series. Delete the relevant files in `results/` to force a fresh run.

## Customization

- **Series count:** set `n_series <- length(fertilizers)` to run them all (benchmarks).
- **Window / horizon:** adjust `sw_size` and `horizon` at the top of each script;
  `sw_size` must exceed the largest `input_size` used or searched.
- **Methods / preprocessing:** edit the `methods` list. Preprocessing options
  include `ts_norm_none`, `ts_norm_gminmax`, `ts_norm_swminmax`, `ts_norm_an`,
  `ts_norm_diff`; learners include `ts_arima`, `ts_mlp`, `ts_elm`, `ts_svm`,
  `ts_rf` (and `ts_lstm` / `ts_conv1d` from `daltoolboxdp`).

## Reference

- Salles, R., Pacitti, E., Bezerra, E., Marques, C., Pacheco, C., Oliveira, C.,
  Porto, F., Ogasawara, E. (2023). TSPredIT: Integrated Tuning of Data
  Preprocessing and Time Series Prediction Models. Lecture Notes in Computer Science.
