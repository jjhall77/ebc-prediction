# EBC Holdout Concentration Analysis

**Testing spatial stability: Do 2020-2024 top-harm blocks predict 2025 crime concentration?**

## Overview

This project ranks NYC physical blocks by outdoor Crime Harm Index (CHI) using 2020-2024 training data, then tests how much 2025 crime concentrates on those same blocks. It answers two questions:

1. **Concentration**: If EBC designated the top 100, 200, or 400 blocks, what share of citywide crime would be covered?
2. **Impact**: What citywide reduction would a 10/20/30% on-block crime reduction produce?

## CHI Targeting Algorithm

**Felony outdoor violent only** (KY 101, 105, 106) — misd assault (344) is NOT in the targeting algorithm.

All weights sourced from `chi_harm_key.rds` (148 entries across 3 sources):

| Source | Category | Weight Source |
|---|---|---|
| `arrest` | Murder, robbery, felony assault subcategories | Empirical mean sentence (days) |
| `shooting` | Shooting (victim hit) | 5,475 days (flat) |
| `shots_fired` | Shots fired (no victim) | 3,376 days (all subcategories) |

**Block CHI** = Σ(complaint CHI weights by pd_desc) + (shootings × 5,475) + (shots fired × 3,376)

Unmatched `pd_desc` values (e.g., murder records with `(null)`) receive the n-weighted mean of their offense category from the harm key.

## Holdout Reporting Categories

| Group | Categories | Purpose |
|---|---|---|
| **Targeting** | Felony outdoor, murder, robbery, felony assault, shootings, shots fired, gun violence | What EBC directly targets |
| **Broader** | Misd assault (outdoor), all violent (outdoor), all violent (indoor+outdoor), all complaints | Assumption checking — how far does concentration extend? |

## Quick Start

```r
source("scripts/00_ebc_load.R")
source("scripts/01_holdout_concentration.R")
source("scripts/02_counterfactual_reduction.R")
```

## Scripts

### 00_ebc_load.R
Loads all data, computes CHI, ranks blocks, prepares holdout.

- Training: 2020-01-01 to 2024-12-31 (5 calendar years)
- Holdout: 2025
- Target Ns: 100, 200, 400
- Applies exclusions (NYCHA, precinct station houses, hospitals)

### 01_holdout_concentration.R
How much 2025 crime falls on top-ranked blocks?

- Concentration table across all categories (targeting + broader)
- Lorenz/concentration curves showing all crime types
- Training vs holdout temporal stability

**Figures:** `fig_01` through `fig_04`

### 02_counterfactual_reduction.R
If EBC intervention reduces crime on designated blocks, what's the citywide impact?

- Scenarios: 10/20/30% reduction × top 100/200/400
- Crimes averted counts and citywide reduction %
- Full heatmap across all categories

**Figures:** `fig_05` through `fig_07`

## Key Differences from Randomization Project

| Parameter | Randomization Project | This Project |
|---|---|---|
| Training period | 2020-10-01 to 2025-09-30 | 2020-01-01 to 2024-12-31 |
| CHI weights | Fixed (6 categories) | `chi_harm_key.rds` (148 entries, 3 sources) |
| Targeting crimes | All violent outdoor (101,105,106,344) | Felony outdoor only (101,105,106) |
| Shooting/SF weights | 5,475 / 3,380 | 5,475 / 3,376 (from harm key) |
| Target Ns | 200, 400 | 100, 200, 400 |
| Purpose | Randomization design | Holdout concentration test |

## Data Requirements

Same data folder as targeting/randomization analysis, plus:
- `chi_harm_key.rds` — empirical CHI weights by PD description
