<div align="center">

# SIAD Project — Predicting Used Car Prices

**Group project for the SIAD course (Sistemas Integrados de Apoio à Decisão) — ISCTE 2026/2027**

[![Last commit](https://img.shields.io/github/last-commit/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](https://github.com/beatrizzfcosta/Projeto_SIAD/commits)
[![Top language](https://img.shields.io/github/languages/top/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](https://github.com/beatrizzfcosta/Projeto_SIAD)

<br/>

**Built with the tools and technologies:**

![R](https://img.shields.io/badge/R-276DC3?style=for-the-badge&logo=r&logoColor=white)
![RStudio](https://img.shields.io/badge/RStudio-75AADB?style=for-the-badge&logo=rstudioide&logoColor=white)
![CRISP-DM](https://img.shields.io/badge/CRISP--DM-555555?style=for-the-badge)

</div>

---

## Table of Contents
- [Overview](#overview)
- [Dataset](#dataset)
- [Methodology (CRISP-DM)](#methodology-crisp-dm)
- [Results](#results)
- [Tech Stack](#tech-stack)
- [Project Structure](#project-structure)
- [Getting Started](#getting-started)
- [Deliverables](#deliverables)
- [Key Dates](#key-dates)
- [Team](#team)

---

## Overview

A supervised **regression** project, following the **CRISP-DM** methodology end to end, that predicts the asking price of a used car from the characteristics in its listing (age, mileage, manufacturer, type, fuel, etc.).

**Business benefit:** in the used car market, sellers do not know how much to ask and buyers do not know whether a price is fair. A price prediction model, integrated in an online car marketplace, could:
- **help buyers**, by showing whether a listing is above the estimated market value;
- **help sellers**, by suggesting a price when they create a listing.

**Success criterion:** MAE below **$4,000** on the test set.

---

## Dataset

| Item                | Value                         |
|---------------------|-------------------------------|
| Source              | Kaggle (listings collected from Craigslist, USA) |
| Link                | https://www.kaggle.com/datasets/austinreese/craigslist-carstrucks-data |
| Instances           | 295,451 (raw) → 193,375 (after preparation) |
| Attributes          | 41 (raw) → 19 (after preparation) |
| Target variable     | `price` (USD)                 |
| Task type           | Regression                    |

The raw file `vehicles.csv` must be placed in `data/raw/` (it is not stored in the repository because of its size).

---

## Methodology (CRISP-DM)

| # | Phase                  | What was done                                              |
|---|------------------------|------------------------------------------------------------|
| 1 | Business Understanding | Problem, business benefit and success criterion (MAE < $4,000) |
| 2 | Data Understanding     | Missing values, duplicated cars (VIN), outliers in `price`, `odometer` and `year`, data types |
| 3 | Data Preparation       | Removed 17 columns without predictive value; filtered `price` ($500–$100,000), `year` (1950–2026) and `odometer` (≤ 350,000); created `car_age`; treated missing values (fixed value, mode, median, hot deck); grouped rare `model` names (25,253 → 822); kept only the most recent listing per VIN; attribute selection |
| 4 | Modeling               | Holdout 2/3 train – 1/3 test (`set.seed(42)`, same split for all models); SVM, neural network (MLP), decision tree, linear regression and random forest (rminer) |
| 5 | Evaluation             | MAE, MAPE and NMAE on the test set (64,459 cars), error by price range, predicted vs real, negative predictions |
| 6 | Deployment             | Proposal: price estimation service (REST API) for an online car marketplace |

### Iterations

The main iterations are documented in `data/processed/*.txt` and in the report:
- **SVM:** training sample of 2,000 → 40,000 rows (chosen: 20,000, balance between error and training time); test with fewer variables (6, 4 and 2) — all variables kept.
- **Neural network:** with `model` (966 inputs) vs without `model` (145 inputs) — `model` removed; sample of 2,000 → full training set (chosen: full training set).
- **Decision tree:** complexity parameter `cp` 0.01 → 0.001 → 0.0001 (chosen: 0.0001 for comparison); a small tree without `model` for interpretation.
- **Linear regression:** without `model` → with `model` → with `model` + `log(price)`.
- **Random forest:** 5,000 → 20,000 rows, with and without `log(price)`.

---

## Results

Test set (64,459 cars):

| Model                                   | MAE ($)  | MAPE (%) | NMAE |
|-----------------------------------------|----------|----------|------|
| **SVM** (20,000 rows, all variables)    | **3,781.2** | 52.9  | **3.80** |
| Neural network (full training, without `model`) | 4,163.9 | 59.9 | 4.18 |
| Random forest RF_2 (20,000 rows, top 50 models) | 4,219.2 | 61.9 | 4.24 |
| Random forest RF_3 (20,000 rows, top 50 + log)  | 4,343.5 | **45.4** | 4.37 |
| Decision tree (full training, cp = 0.0001)      | 4,485.5 | 62.2 | 4.51 |
| Linear regression LM_3 (with `model` + log)     | 5,003.8 | 58.1 | 5.03 |

The SVM is the only model that meets the success criterion (MAE < $4,000). `car_age` is the most important variable (SVM importance and first split of the decision tree).

---

## Tech Stack

| Area            | Technologies                         |
|-----------------|--------------------------------------|
| Language        | R                                    |
| IDE             | RStudio                              |
| Packages        | rminer, kknn, rpart, rpart.plot, randomForest |

---

## Project Structure

```
.
├── data/
│   ├── raw/                         # Original dataset (vehicles.csv, not in the repository)
│   └── processed/                   # Clean data, predictions (.rds, not in the repository) and notes (.txt)
│       ├── data_understanding.txt   # Data Understanding results
│       ├── data_preparation.txt     # Data Preparation results and decisions
│       └── data_modeling.txt        # Modeling and evaluation results and decisions
├── figuras/                         # Charts used in the report and presentation
├── R/
│   ├── 02_data_understanding.R      # Phase 2
│   ├── 03_data_preparation.R        # Phase 3, creates data/processed/vehicles_clean.rds
│   ├── 04_modeling_LM_RF.R          # Phases 4–5: linear regression and random forest (Letícia)
│   └── 04_modeling_SVM_MLP_Arvore.R # Phases 4–5: SVM, neural network, decision tree and comparison charts (Beatriz)
├── report/                          # Written report
├── documents/                    # Project Report and Presentation slides
└── README.md
```

Business Understanding (phase 1) and Deployment (phase 6) have no code; they are described in the report.

---

## Getting Started

### Prerequisites

- [R](https://cran.r-project.org/) (4.x recommended)
- [RStudio](https://posit.co/download/rstudio-desktop/) (optional but recommended)

### Setup

1. **Clone the repository:**

   ```bash
   git clone https://github.com/beatrizzfcosta/Projeto_SIAD.git
   cd Projeto_SIAD
   ```

2. **Install the required packages** (in an R console):

   ```r
   install.packages(c("rminer", "kknn", "rpart", "rpart.plot", "randomForest"))
   ```

3. **Add the dataset** (`vehicles.csv`) to `data/raw/`.

4. **Run the scripts in order, in the same R session** (working directory = project root):

   ```r
   source("R/02_data_understanding.R")       # Data Understanding
   source("R/03_data_preparation.R")         # creates data/processed/vehicles_clean.rds
   source("R/04_modeling_LM_RF.R")           # LM and RF, saves pred_lm.rds and pred_rf.rds
   source("R/04_modeling_SVM_MLP_Arvore.R")  # SVM, MLP and decision tree + comparison charts
   ```

### Modeling: run order

`R/04_modeling_LM_RF.R` (Letícia) must be run **before** `R/04_modeling_SVM_MLP_Arvore.R` (Beatriz).

The comparison charts in `R/04_modeling_SVM_MLP_Arvore.R` (`mae_por_modelo.png`, `real_vs_previsto.png`, `mae_por_faixa.png` and `mape_por_faixa.png`) also use the Random Forest (`P_rf2`) and Linear Regression (`P_lm3`) predictions, which are created by `R/04_modeling_LM_RF.R`. If that script has not been run first, the charts fail with `object 'P_rf2' not found`.

**Running time:** the modeling scripts take a long time (the SVM with 20,000 rows takes about 3 minutes, the full neural network about 8 minutes and each random forest with 20,000 rows about 12.5 minutes).

---

## Deliverables

All deliverables are sent to the lecturer by email by **2026-12-01**.

- [x] **Report** — describing all CRISP-DM phases and the iterations run
- [x] **R code** — commented, with every experiment and the CRISP-DM phases identified
- [x] **Presentation** — up to 30 minutes, every group member presents, followed by a short discussion with the lecturer

---

## Key Dates

| Date                     | Milestone                                        |
|--------------------------|--------------------------------------------------|
| 2026-10-31               | Groups formed                                    |
| 2026-12-01               | Deadline for all deliverables (by email)         |
| 2026-12-03               | Presentation                                     |

---

## Team

| Name            | Student number |
|-----------------|----------------|
| Beatriz Costa   | 136453         |
| Letícia Cascais | 120085         |
