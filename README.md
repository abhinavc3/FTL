# Repository Map (for the paper)
**Paper:** *Minimax and Adaptive Transfer Learning for Nonparametric Classification under Distributed Differential Privacy Constraints*

This repository has two components:
1) a **Real Data Analysis** on the UCI Heart Disease cohorts demonstrating (federated/private) transfer learning; and  
2) a **Simulation Study** suite that varies problem/privacy parameters and compares baseline, transfer, and adaptive kernel methods.

Use the map below to see **where everything lives** and **what each file does**. Paths are relative to the repo root `FTL/`.

---

## Top Level
- **Real Data Analysis/** — End-to-end UCI demo + helpers + bundled data.
- **Simulation-Study-hpc3/** — Six simulation drivers, helper functions, results, and plotting utilities.

---

## `Real Data Analysis/`
- **heart.R**  
  End-to-end script for the cross-site (server-wise) heart-disease experiment:
  - loads the four UCI cohorts (Cleveland, Hungary, Switzerland, Long Beach),
  - cleans/encodes features, sets up target/source splits,
  - runs the kernel-based adaptor and prints a train×test accuracy heatmap.

- **drift_detection.R**  
  Alternative analysis/diagnostics on the same data using the same function toolkit.

- **method-functions-fastcov.R**  
  Helper functions for the real-data scripts:
  - preprocessing utilities (scaling, label binarization),
  - kernel definitions (`triangular_kernel`, `rectangular_kernel`),
  - predictors/adaptors (`p_kernel`, `p_kern_adapt`),
  - simple evaluation helpers.

### `Real Data Analysis/heart+disease/` (UCI dataset bundle)
- **processed.cleveland.data**  
  **processed.hungarian.data**  
  **processed.switzerland.data**  
  **processed.va.data** — Pre-cleaned inputs consumed by `heart.R`.
- **heart-disease.names** — Official schema/attribute descriptions.
- **cleveland.data**, **hungarian.data**, **switzerland.data**, **long-beach-va.data**, **reprocessed.hungarian.data**, and ancillary files (**Index**, **WARNING**, **ask-detrano**, **bak**, **cleve.mod**, **new.data**).
- **costs/**  
  - **heart-disease.README**, **heart-disease.cost**, **heart-disease.delay**, **heart-disease.expense**, **heart-disease.group** — UCI cost/metadata artifacts.

---

## `Simulation-Study-hpc3/`
- **simulation-main-1.R** — *Simulation Study 1: Effect of ε (privacy)*  
  Compares **Histogram** vs **Kernel** baselines over an ε grid.  
  Calls: `do_all_sim_hist(...)`, `do_all_sim_kernel(...)`.  
  Output: `Results/sim-study-1.rda`.

- **simulation-main-2.R** — *Simulation Study 2: Effect of γ*  
  Sweeps problem parameter **γ** for Histogram vs Kernel.  
  Calls: `do_all_sim_hist(...)`, `do_all_sim_kernel(...)`.  
  Output: `Results/sim-study-2.rda`.

- **simulation-main-3.R** — *Simulation Study 3: Effect of m*  
  Varies **m** (e.g., number of partitions/clients/tasks) for Histogram vs Kernel.  
  Calls: `do_all_sim_hist(...)`, `do_all_sim_kernel(...)`.  
  Output: `Results/sim-study-3.rda`.

- **simulation-main-4.R** — *Simulation Study 4: Adaptive method, effect of ε*  
  Evaluates **Adaptive Kernel** across ε.  
  Calls: `do_all_sim_kern_adapt(...)`.  
  Output: `Results/sim-study-4.rda`.

- **simulation-main-5.R** — *Simulation Study 5: Source data vs ε (Transfer)*  
  Kernel-based **transfer learning** across ε and source usage.  
  Calls: `do_all_sim_kernel_TL(...)`.  
  Output: `Results/sim-study-5.rda`.

- **simulation-main-6.R** — *Simulation Study 6: Adaptive methods, effect of m*  
  Adaptive Kernel across **m**.  
  Calls: `do_all_sim_kern_adapt(...)`.  
  Output: `Results/sim-study-6.rda`.

- **sim-setup.R** — Shared simulation settings (parameter grids, shared options) sourced by the drivers.  
- **sim-across-parameters.R** — Convenience runner for sweeping parameter grids.  
- **method-functions.R**, **method-functions-fastcov.R** — Simulation helpers:
  - data-generating processes (target/source),
  - histogram/kernel estimators,
  - runners: `do_all_sim_hist`, `do_all_sim_kernel`, `do_all_sim_kern_adapt`, `do_all_sim_kernel_TL`.  
- **Plotter.R** — Loads `Results/sim-study-*.rda` and writes figures into `Plots/`.  
- **sim-study-1.sh … sim-study-6.sh** — Shell wrappers for batch/HPC runs.

### `Simulation-Study-hpc3/Results/`
- **sim-study-1.rda … sim-study-6.rda** — Serialized outputs produced by the six study drivers.

### `Simulation-Study-hpc3/Plots/`
- **accuracy-target-effect-expanded.pdf** — Example figure from results.  
- **accuracy-vs-eps-expanded.pdf** — ε–accuracy curves example.

---

### Minimal Usage Notes
- **Real data:** set working directory to `Real Data Analysis/` and run `source("heart.R")`.  
- **Simulations:** from repo root, e.g., `Rscript Simulation-Study-hpc3/simulation-main-1.R`; plot with `source("Simulation-Study-hpc3/Plotter.R")`.
