# Harbinger Benchmarks & Examples

A small, self-contained set of R scripts for time-series **event/anomaly
detection** with [`harbinger`](https://github.com/cefet-rj-dal/harbinger), kept
deliberately simple so the learning curve is gentle.

Read the files **in order of increasing complexity**: start with the examples to
learn one concept at a time, then move to the benchmarks that put everything
together. (The same layout is used in the sibling `tspredit/` folder for
forecasting.)

---

## Learning path (easiest → hardest)

### 1. `example-detect.R` — the core detection workflow
**Objective:** show the whole Harbinger workflow in four steps — choose a
detector, `fit` it on a series, `detect` events, and `evaluate` against the
ground-truth labels.
**Teaches:** `fit` → `detect` → `evaluate` with `har_eval_soft`, plus `har_plot`.
**Scope:** one detector (FBIAD) on one GECCO series.
**Output:** printed events + metrics; `results/example_detect.png`.

### 2. `example-soft-eval.R` — hard vs soft evaluation
**Objective:** show why detection uses **soft** evaluation. A detection rarely
lands on the exact labelled timestamp; hard evaluation rewards only exact hits,
while SoftED gives partial credit within a tolerance window `sw_size`.
**Teaches:** `har_eval` (hard) vs `har_eval_soft` (soft) and the effect of the
tolerance window.
**Scope:** one detection, scored hard and soft at several `sw_size` values.
**Output:** a precision/recall/F1 table; `results/example_soft_eval.csv`.

### 3. `example-detectors.R` — comparing detector families
**Objective:** run three detector families on the **same** series and compare
them: `hanr_fbiad` (anomalies), `hanr_fft` (spectral anomalies), `hcp_scp`
(change points). Same data + same metric, so differences are purely the detector.
**Teaches:** that detectors target different phenomena, and the comparison idea.
**Scope:** three detectors, one series, soft evaluation.
**Output:** a per-detector summary; `results/example_detectors.csv`.

### 4. `benchmark-methods.R` — compare methods across many series
**Objective:** benchmark two representative detectors (FBIAD and ARIMA) across
several series, with a resumable per-method cache and a tidy summary. Fast; no
Python needed.
**Teaches:** the benchmark loop over methods × series and incremental caching.
**Scope:** the 9 univariate GECCO series (`length(gecco) - 1`), slice `[16500:18000]`.
**Output:** `results/exp_detail_<method>.RData` (cache); `results/exp_summary.RData`.

### 5. `benchmark-tuning.R` — full suite with integrated tuning
**Objective:** the comprehensive run — ARIMA, an autoencoder, MLP/ELM/RF/SVM/
LSTM/Conv1D, and their **tuned** variants (`ts_tune` via `hanr_ml`).
**Teaches:** machine-learning detectors and integrated hyperparameter tuning.
**Scope:** 14 methods. It ships with **reduced hyperparameters for a fast first
run**: `n_series = 2`, torch models at `epochs = 10`, tiny search grids and
`folds = 3`. A header comment shows how to scale up to a real benchmark
(`n_series = length(gecco) - 1`, `epochs = 2000`, `input_size = 3:7`,
`folds = 10`, wider ranges).
**Output:** `results/exp_detail_<method>.RData` (cache); `results/exp_summary.RData`.
**Notes:**
- The autoencoder and the torch models (`ts_lstm`, `ts_conv1d`) come from
  `daltoolboxdp` and need a Python backend via `reticulate`; methods that fail
  are skipped in the summary rather than aborting the run.
- Torch models require **integer** arguments — pass `input_size = 4L`,
  `epochs = 10L` (a plain `10` is a double and raises
  `TypeError: 'float' object cannot be interpreted as an integer`). When tuning a
  torch LSTM with `ts_tune`, also set `hidden_size` on the base model (e.g.
  `ts_lstm(ts_norm_gminmax(), hidden_size = 4L)`), otherwise it is not resolved
  from the searched `input_size` and raises `hidden_size must be greater than zero`.

---

## Conventions shared by all scripts

- **Dataset:** `gecco`, loaded with `data(gecco)` (a mini sample shipped with
  `harbinger`) and then `gecco <- loadfulldata(gecco)` to download the full list
  of labelled series (9 univariate series + a multivariate `multi`). Each series
  is a data frame with `$value` (signal) and `$event` (ground-truth labels).
- **Evaluation:** SoftED via `evaluate(har_eval_soft(sw_size = ...), detection$event, serie$event)`,
  returning `precision`, `recall`, `F1` (and more).

## Requirements

- R (>= 4.1 recommended)
- Packages: `daltoolbox`, `daltoolboxdp`, `tspredit`, `harbinger`
- Internet access on first run (so `loadfulldata()` can download the full dataset)
- For `benchmark-tuning.R` only: a Python backend via `reticulate`
  (`pydaltoolboxdp`, `torch`) for the autoencoder / LSTM / Conv1D detectors.

```r
install.packages(c("daltoolbox", "daltoolboxdp", "tspredit", "harbinger"))
```

> `gecco` now lives inside `harbinger` (it used to come from the separate
> `united` package, which is no longer required).

## How to run

From this folder (so results land in `./results/`), in the same easy→hard order:

```sh
Rscript example-detect.R
Rscript example-soft-eval.R
Rscript example-detectors.R
Rscript benchmark-methods.R
Rscript benchmark-tuning.R
# or inside R, e.g.: source("example-detect.R")
```

## Results and caching

- Examples write a plot / CSV tables under `results/`.
- Benchmarks cache per-method details (`results/exp_detail_<method>.RData`) so
  interrupted runs resume without recomputing finished series, and write an
  overall `results/exp_summary.RData`. Delete those files to force a fresh run.

## Customization

- **Series count:** `benchmark-methods.R` uses `n_series <- length(gecco) - 1`
  (all 9), while `benchmark-tuning.R` defaults to `n_series <- 2` for a fast first
  run — raise it to `length(gecco) - 1` for the full suite.
- **Hyperparameters:** `benchmark-tuning.R` ships with small values (few epochs,
  tiny grids, `folds = 3`); scale them up as shown in its header comment for a
  real benchmark.
- **Slice:** adjust `start_row`/`end_row` (`[16500:18000]`) if series lengths differ.
- **Tolerance:** change `har_eval_soft(sw_size = ...)` to tune soft-evaluation tolerance.
- **Detectors:** edit the `methods` list; anomaly detectors are `hanr_*`, change-point
  detectors are `hcp_*`, and `hanr_ml(...)` wraps a `tspredit`/`daltoolboxdp` learner.
  Torch learners (`ts_lstm`, `ts_conv1d`) need **integer** args (`input_size = 4L`,
  `epochs = 10L`).

## Reference

- Ogasawara, E., Salles, R., Porto, F., Pacitti, E. (2025). *Event Detection in
  Time Series*. Springer. doi:10.1007/978-3-031-75941-3
- Salles, R. et al. (2024). *SoftED: Metrics for soft evaluation of time series
  event detection*. Computers and Industrial Engineering. doi:10.1016/j.cie.2024.110728
