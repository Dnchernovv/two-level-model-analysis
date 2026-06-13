# Rebel Governance and External Support in Civil Wars

Replication materials for a dissertation examining how rebel governance — political, social, and economic — shapes the likelihood of receiving external state support during civil conflicts.

## Research question

Do rebel organizations that provide governance to civilian populations attract more external support from foreign states? The analysis tests whether political, social, and economic governance activities signal organizational credibility and affect sponsor decisions.

## Repository structure

| File | Description |
|------|-------------|
| `data_processing_rebels.ipynb` | Data construction and merging pipeline (Python) |
| `data_analysis_rebels.R` | Main statistical models (logit, conditional logit) |
| `IRT.R` | Item Response Theory scaling of governance indicators |
| `veto_analysis.R` | Veto player robustness checks |
| `CCCL.R` | Constrained conditional choice logit models |
| `rebels_new.Rmd` | Exploratory analysis notebook |
| `rebel_eda.ipynb` | Exploratory data analysis (Python) |
| `factor_analysis.R` | Factor analysis of governance dimensions |

## Data sources

The following datasets are required but not included in this repository due to file size. Download them from the links below and place them in the project root before running the scripts.

| File | Source |
|------|--------|
| `vdem13.csv` | [V-Dem Dataset v13](https://www.v-dem.net/data/the-v-dem-dataset/) |
| `rebels_dyads_full.csv` | Constructed in `data_processing_rebels.ipynb` |
| `rebels_dyads_full_veto.csv` | Constructed in `data_processing_rebels.ipynb` |
| `rebel_dyad_choice.csv` | Constructed in `data_processing_rebels.ipynb` |

Smaller included datasets: UCDP External Support Dataset, ATOP, EPR-2021, Polity 5, SIPRI Military Expenditure, Maddison Project GDP, COW Contiguity, capital distances, rebel governance coding.

## Requirements

### R packages
```r
install.packages(c(
  "lme4", "lmerTest", "rio", "sandwich", "lmtest",
  "readxl", "dplyr", "psych", "lubridate", "brglm",
  "jtools", "interactions", "ggplot2", "xtable",
  "Hmisc", "texreg", "emmeans", "stargazer", "MASS",
  "survival", "ggsurvfit", "ggfortify", "pglm"
))
```

### Python
```
pandas, numpy, matplotlib, seaborn
```

## Workflow

1. Run `data_processing_rebels.ipynb` to construct the dyadic dataset
2. Run `IRT.R` to compute IRT-scaled governance scores
3. Run `data_analysis_rebels.R` for main regression tables
4. Run `CCCL.R` and `veto_analysis.R` for robustness checks
