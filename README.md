# Intergenerational Human Capital Spillovers
### Replication and Extension of Mazumder, Rosales-Rueda & Triyana (2019)

**Enrico Madani** | University of Chicago | ECON 21110 Applied Microeconometrics (Winter 2026)

---

## Overview

This project replicates and extends Mazumder, Rosales-Rueda & Triyana (2019), which studies whether the educational gains from Indonesia's INPRES school construction program (1973–1979) transmitted to the next generation. The replication recovers all qualitative findings from the paper's two main tables. Point estimates are systematically ~15% below the paper's, a discrepancy fully explained by a difference in the construction of the INPRES intensity variable (`nin`).

---

## Research Questions

1. Did INPRES raise primary school completion for the directly exposed generation?
2. Did this improvement in parental education translate into better cognitive outcomes (national primary exam scores) for their children?

---

## Empirical Strategy

A **cohort-based difference-in-differences (DiD)** design with continuous treatment intensity, exploiting two sources of variation:

- **Cohort variation** — children born 1963–1972 were of primary school age when construction began; those born before 1963 were not.
- **District intensity variation** — `nin`, the number of INPRES schools built per 1,000 school-age children in 1971, varies across districts.

The key treatment variable is `young × nin`. All specifications include district fixed effects, birth-year fixed effects, and birth-year trends interacted with pre-program district characteristics (`en71`, `ch71`, `wsppc`) to address INPRES's inverse targeting.

---

## Data Sources

| Dataset | Description | Source |
|---|---|---|
| `roster.dta` | Individual-level IFLS data (Waves 1–6, 1993–2014) | [MRT Replication Package — OpenICPSR](https://www.openicpsr.org/openicpsr/project/116476/version/V1/view) |
| `children.dta` | Child–parent linkages and exam scores | [MRT Replication Package — OpenICPSR](https://www.openicpsr.org/openicpsr/project/116476/version/V1/view) |
| `edu.dta` | Standardized national primary exam scores by wave | [MRT Replication Package — OpenICPSR](https://www.openicpsr.org/openicpsr/project/116476/version/V1/view) |
| `inpresdata.dta` | District-level INPRES variables (`nin`, `ch71`, `en71`, `wsppc`) | [Duflo (2001) — GitHub](https://github.com/droodman/Duflo2001/blob/main/inpresdata.dta) |

> **Note:** The `inpres_distcode.dta` file provided in the MRT replication package has 100% missing values for all INPRES district variables. We reconstruct district-level variables by collapsing `inpresdata.dta` from Duflo (2001) to the district level and merging onto the IFLS data by birth district (`birth_provdist`).

---

## Repository Structure

```
.
├── data/
│   ├── roster.dta
│   ├── children.dta
│   ├── edu.dta
│   └── inpresdata.dta
├── output/
│   ├── table1_replication.txt
│   ├── table2_replication.txt
│   ├── fig1_raw_trends.pdf
│   ├── fig2_event_study_pooled.pdf
│   ├── fig3_event_study_by_sex.pdf
│   ├── fig4_placebo_test.pdf
│   ├── pretrends_power.pdf
│   └── education_ladder.pdf
├── Final_Project_ECON21110_EnricoMadani.R
└── README.md
```

---

## Dependencies

All analysis is conducted in **R**. The following packages are required:

```r
install.packages(c("tidyverse", "haven", "fixest", "modelsummary", "ggplot2"))
```

---

## How to Run

1. Clone this repository and place the four `.dta` files in the `data/` directory.
2. Update `project_path` at the top of `Final_Project_ECON21110_EnricoMadani.R` to your local path.
3. Run the script end-to-end. It is organized into sequential sections:
   - Data loading and INPRES district collapse
   - Outcome and covariate construction
   - Table 1 replication (first-generation primary completion)
   - Table 2 replication (intergenerational exam scores)
   - Extension 1: Parallel trends validation (event study, Wald test, power analysis, placebo)
   - Extension 2: INPRES effects along the education ladder

---

## Results

### Table 1 — First Generation: Effect of INPRES on Primary School Completion

The DiD coefficient on `Exposed × Inpres` is positive and significant in both panels, with effects concentrated among **women**.

| | All | Male | Female |
|---|---|---|---|
| **Panel A** (born 1950–1972) | 0.024* | 0.020 | 0.026* |
| **Panel B** (born 1957–62 or 1968–72) | 0.032*** | 0.022 | 0.040** |

- The Panel A all-sample coefficient implies that each additional INPRES school per 1,000 children raised primary completion by **2.4 pp** for the exposed cohort. At the mean treatment intensity (2.34 schools), this is an average district-level effect of ~**5.6 percentage points**.
- Our estimates are ~0.004–0.005 below the paper's throughout. Rescaling by the `nin` mean ratio (2.34 / 1.98 ≈ 0.85) recovers the paper's estimates exactly, confirming the discrepancy is purely a scaling artifact.

### Table 2 — Second Generation: Intergenerational Effect on Children's Exam Scores

Maternal INPRES exposure is positive and significant; paternal exposure is consistently near zero across all specifications.

| | Panel A — All | Panel A — Girls | Panel B — All | Panel B — Girls |
|---|---|---|---|---|
| **Maternal** | 0.073* | 0.105** | 0.091 | 0.174*** |
| **Paternal** | −0.006 | 0.029 | 0.010 | 0.039 |

- The maternal asymmetry rules out a household-wealth channel and supports an **education-specific mechanism**.
- The largest effects are for **daughters of exposed mothers** (Panel B: 0.174***), suggesting a maternal role-model or investment mechanism.

### Extension 1 — Parallel Trends Validation

| Test | Result |
|---|---|
| Raw pre-trend plot (Figure 1) | High- and low-intensity districts track closely 1950–1962 |
| Event study Wald test (Figure 2) | F(12, 14322) = 0.97, p = 0.48 — fail to reject parallel trends |
| Power analysis (Roth 2022) | 80% power against violations as small as 0.007 pp/year (~1/5 of the main DiD estimate) |
| Placebo test (Figure 4) | Fake cutoff at 1956 yields β̂ ≈ 0 across all subgroups |

### Extension 2 — INPRES Effects Along the Education Ladder

Effects decay monotonically up the education ladder:

| Level | Panel A | Panel B |
|---|---|---|
| Primary | 0.024* | 0.032*** |
| Secondary (junior+) | 0.015 | 0.025** |
| Higher (senior+) | 0.014 | 0.012 |

The stepping-stone pattern is consistent with INPRES's design: the program targeted primary schools, and its reach attenuated where other constraints (cost, distance, ability) bind. The **female advantage persists** at secondary level before converging to zero at senior secondary and above.

---

## References

- Mazumder, B., Rosales-Rueda, M., and Triyana, M. (2019). Intergenerational human capital spillovers: Indonesia's school construction and its effects on the next generation. *AEA Papers and Proceedings*, 109:243–249.
- Duflo, E. (2001). Schooling and labor market consequences of school construction in Indonesia: Evidence from an unusual policy experiment. *American Economic Review*, 91(4):795–813.
- Roth, J. (2022). Pre-test with caution: Event-study estimates after testing for parallel trends. *American Economic Review: Insights*, 4(3):305–322.
- Currie, J. and Moretti, E. (2003). Mother's education and the intergenerational transmission of human capital. *Quarterly Journal of Economics*, 118(4):1495–1532.
