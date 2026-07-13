<img width="1950" height="1050" alt="Figure2_StackedBar_2014" src="https://github.com/user-attachments/assets/f4303f27-739f-4a9c-a9ea-eff1ee6ac260" />

# Transport Expenditure in South Africa: Analysis of LCS 2008 & 2014

Author: Gomolemo Bokang Mogasoa  
Date: July 2026  
Data: Statistics South Africa Living Conditions Survey 2008-2009 & 2014-2015 via DataFirst, UCT

---

## Executive Summary

Using nationally representative household survey data, this analysis quantifies how transport costs changed in South Africa between 2008 and 2014.

**Key Findings:**
1.  Aggregate Increase: National share of expenditure on transport rose by **1.18 percentage points**, from **4.16% in 2008 to 5.34% in 2014**
2.  Drivers: The increase was broad-based. Vehicles +0.40pp, Operation/Fuel +0.39pp, Services +0.39pp
3.  Inequality: Transport is a luxury good. Burden rose from 3.39% for the poorest decile to 6.82% for the richest in 2014
4.  Composition: Lower-income households rely on Transport Services. Higher-income households drive the increase through Vehicle purchases and Operation costs

---

## Repository Structure

├── LICENSE
├── README.md
│   └── Transport Expenditure in South Africa: Analysis of LCS 2008 & 2014.pdf
├── r/
│   └── Transport 2014-15.R
└── charts/
    ├── Figure1_Transport_Burden_Decile.png
    └── Figure2_StackedBar_2014.png

    
---

## Methodology

**Data Source**: LCS 2008-2009 `LCS 2008-2009 Total LCS_v1.dta` and LCS 2014-2015 `lcs-2014-2015-total-v1.dta`

**Key Variables**:
- `valueannualized_adj` 2014, `Valueadjusted` 2008: Total annualized household expenditure
- `MainGroup == 7`: Transport 
- `COICOP` codes: 71=Vehicles, 72=Operation, 73=Services

**Method**: Expenditure shares calculated as `100 * Transport Expenditure / Total Expenditure`.  
This aggregate share method is preferred to avoid bias from small household denominators.

**Inequality**: Households grouped into expenditure deciles using `expenditure_decile` 2014 and `expedicile` 2008.

Packages used: `haven`, `dplyr`, `ggplot2`, `tidyr`

---

## Results

### Table 1: Aggregate Transport Expenditure Share

| Division | Description | 2008 Share (%) | 2014 Share (%) | Change (pp) |
| --- | --- | --- | --- | --- |
| Total | Transport | 4.16 | 5.34 | 1.18 |
| 71 | Vehicles | 1.80 | 2.20 | 0.40 |
| 72 | Operation | 1.45 | 1.84 | 0.39 |
| 73 | Services | 0.91 | 1.30 | 0.39 |

### Table 2: Transport Share by Income Decile

| Decile | 2008 Share (%) | 2014 Share (%) | Change (pp) |
| --- | --- | --- | --- |
| 1 - Poorest | 2.69 | 3.39 | 0.71 |
| 5 | 2.93 | 3.84 | 0.91 |
| 10 - Richest | 5.29 | 6.82 | 1.53 |

### Figures
<img width="2400" height="1500" alt="Figure1_Transport_Burden_Decile" src="https://github.com/user-attachments/assets/b65202a6-a528-46fc-a728-1c0984406ac7" />

*Transport expenditure as % of total household expenditure. 2008 vs 2014*

<img width="1950" height="1050" alt="Figure2_StackedBar_2014" src="https://github.com/user-attachments/assets/f4303f27-739f-4a9c-a9ea-eff1ee6ac260" />
*Decomposition by COICOP Division. Services are regressive, Vehicles/Operation are luxury*

---

## How to Reproduce

### R
```r
install.packages(c("haven", "dplyr", "ggplot2", "tidyr"))
source("r/Transport 2014-15.R")
