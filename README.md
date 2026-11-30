<div align="center">

# SIAD Project

**Group project for the SIAD course (Sistemas Inteligentes de Apoio à Decisão) — ISCTE 2026/2027**

[![Last commit](https://img.shields.io/github/last-commit/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](https://github.com/beatrizzfcosta/Projeto_SIAD/commits)
[![Top language](https://img.shields.io/github/languages/top/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](https://github.com/beatrizzfcosta/Projeto_SIAD)
[![Languages](https://img.shields.io/github/languages/count/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](https://github.com/beatrizzfcosta/Projeto_SIAD)
[![License](https://img.shields.io/github/license/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](LICENSE)
[![Issues](https://img.shields.io/github/issues/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](https://github.com/beatrizzfcosta/Projeto_SIAD/issues)
[![Stars](https://img.shields.io/github/stars/beatrizzfcosta/Projeto_SIAD?style=for-the-badge)](https://github.com/beatrizzfcosta/Projeto_SIAD/stargazers)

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
- [Tech Stack](#tech-stack)
- [Project Structure](#project-structure)
- [Getting Started](#getting-started)
- [Deliverables](#deliverables)
- [Key Dates](#key-dates)
- [Team](#team)
- [License](#license)

---

## Overview

A Data Mining project that tackles a real-world **supervised learning** problem following the **CRISP-DM** methodology end to end. The project must clearly identify the **business benefit** that results from the solution.

> TODO: describe the business problem and the decision it supports.

---

## Dataset

| Item                | Value                         |
|---------------------|-------------------------------|
| Source              | _TODO (e.g. UCI ML Repository, Kaggle, company data)_ |
| Link                | _TODO_                        |
| Instances           | _TODO_                        |
| Attributes          | _TODO_                        |
| Target variable     | _TODO (dependent variable)_   |
| Task type           | _TODO (classification / regression)_ |

Requirements set by the course:
- The data must contain **missing values**.
- The data must have **some volume** (number of instances × number of attributes).
- The topic and dataset must be **validated by the lecturer**.

---

## Methodology (CRISP-DM)

Every phase is covered, both in the report and in the R code, and the iterations/cycles run during the project are documented.

| # | Phase                  | What is done                                              |
|---|------------------------|-----------------------------------------------------------|
| 1 | Business Understanding | Business problem, objectives and success criteria          |
| 2 | Data Understanding     | Analysis of all variables and instances                    |
| 3 | Data Preparation       | Full detail of cleaning, missing values, transformations   |
| 4 | Modeling               | Model selection and its justification                      |
| 5 | Evaluation             | Evaluation of the results                                  |
| 6 | Deployment             | Implementation proposal                                    |

### Iterations

> TODO: log each CRISP-DM cycle (what changed and why).

---

## Tech Stack

| Area            | Technologies                         |
|-----------------|--------------------------------------|
| Language        | R                                    |
| IDE             | RStudio                              |
| Packages        | _TODO (e.g. tidyverse, caret, rminer, rpart)_ |

---

## Project Structure

```
.
├── data/
│   ├── raw/                # Original dataset (unchanged)
│   └── processed/          # Prepared data
├── R/
│   ├── 01_business_understanding.R
│   ├── 02_data_understanding.R
│   ├── 03_data_preparation.R
│   ├── 04_modeling.R
│   ├── 05_evaluation.R
│   └── 06_deployment.R
├── report/                 # Written report (15–30 pages)
├── presentation/           # Presentation slides
└── README.md
```

> The R code must be properly commented, include every experiment run (data analysis and preparation, modeling and model evaluation) and identify the CRISP-DM phase each section belongs to.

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
   install.packages(c("tidyverse", "caret"))  # TODO: update with the final list
   ```

3. **Add the dataset** to `data/raw/`.

4. **Run the scripts in order**, from `R/01_...` to `R/06_...`:

   ```r
   source("R/01_business_understanding.R")
   ```

### Modeling: run order

`R/04_modeling_LM_RF.R` (Letícia) must be run **before** `R/04_modeling_SVM_MLP_Arvore.R` (Beatriz).

The comparison charts in `R/04_modeling_SVM_MLP_Arvore.R` (`mae_por_modelo.png`, `real_vs_previsto.png`, `mae_por_faixa.png` and `mape_por_faixa.png`) also use the Random Forest (`P_rf2`) and Linear Regression (`P_lm3`) predictions. These are created by `R/04_modeling_LM_RF.R`, which saves them to `data/processed/pred_rf.rds` and `data/processed/pred_lm.rds`. If that script has not been run first, the charts fail with `object 'P_rf2' not found`.

```r
source("R/03_data_preparation.R")       # creates data/processed/vehicles_clean.rds
source("R/04_modeling_LM_RF.R")         # LM and RF, saves pred_lm.rds and pred_rf.rds
source("R/04_modeling_SVM_MLP_Arvore.R") # SVM, MLP and decision tree + comparison charts
```

---

## Deliverables

All deliverables are sent to the lecturer by email by **2026-12-01**.

- [ ] **Report** — 15 to 30 pages (indicative), describing all CRISP-DM phases and the iterations run
- [ ] **R code** — commented, with every experiment and the CRISP-DM phases identified
- [ ] **Presentation** — up to 30 minutes, every group member presents, followed by a short discussion with the lecturer

---

## Key Dates

| Date                     | Milestone                                        |
|--------------------------|--------------------------------------------------|
| 2026-10-31               | Groups formed                                    |
| 2026-12-01               | Deadline for all deliverables (by email)         |
| 2026-12-03 / 2026-12-10  | Presentations, 18:00–21:00                       |

---

## Team

| Student number | Name |
|----------------|------|
|Beatriz Costa   | 136453 |
|Letícia Cascais | 120085 |


---

## License

> TODO
