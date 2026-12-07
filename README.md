# Public Debt and Fiscal Sustainability: Is There a Breaking Point?

*Evidence from the United States and the Euro Area*

**University of Geneva – Geneva School of Economics and Management (GSEM)**  
International Macroeconomics | Autumn 2026

**Authors:** Niccolò Maestri, Giulia Greco, Sarah-Marie Remmerie and Yue Li.

## Overview

This project investigates public debt dynamics and fiscal sustainability in the United States and the Euro Area over the period 1999–2025.

The empirical analysis combines two complementary approaches:

- **Descriptive analysis:** a comparative assessment of public debt dynamics, fiscal balances, financing conditions and fiscal sustainability.
- **Econometric analysis:** a Panel Smooth Transition Regression (PSTR) model with two-way fixed effects, investigating whether the sensitivity of long-term sovereign bond yields to public debt changes according to underlying fiscal conditions.

## Data

All data are obtained from the Annual Macroeconomic Database (AMECO), Autumn 2026 release, maintained by the European Commission (DG ECFIN).

## Repository Contents

- `ameco0_csv.zip` — Original AMECO database.
- `MACRO1def.R` — Data preparation and PSTR econometric analysis.
- `03_descriptive_analysis_baseR.R` — Descriptive analysis and graphical outputs.
- `Final_figures/` — Figures produced for the paper.
- Pesaran (2007) - Unit root test for Panel data
- Final PDF and .bib file
- Presentation Slides

## Replication

Download the repository, set the R working directory to its root folder and install the required packages: `tidyverse`, `ISOcodes`, `PSTR`, `ggrepel`, `patchwork` and `plm`.

Run the following scripts in order:

1. `MACRO1def.R` — Data preparation and PSTR econometric analysis.
2. `03_descriptive_analysis_baseR.R` — Descriptive analysis and graphical outputs.
3. `Pesaran_Unit_root_test.R` — Panel unit root tests accounting for cross-sectional dependence (Pesaran, 2007).
## Disclaimer

This project was conducted for academic purposes. The nonlinear econometric estimates should be interpreted as exploratory evidence rather than definitive identification of a fiscal breaking point.
