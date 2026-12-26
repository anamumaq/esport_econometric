# What Drives National Success in Esports? A Panel Data Analysis

![Status](https://img.shields.io/badge/Status-Completed-blue)
![R](https://img.shields.io/badge/R-plm-276DC3)
![Python](https://img.shields.io/badge/Python-3.x-3776AB)
![License](https://img.shields.io/badge/License-MIT-green)

> **TL;DR:** A country fixed-effects model on 92 countries (2017–2021) shows that players per capita and internet use are the factors most strongly associated with national esports prize earnings.

---

## Business & Research Context

- **Problem:** Esports is growing fast, but some countries earn far more prize money than others. Which socio-demographic and economic factors explain the difference?
- **Target Audience / Use Case:** Academic researchers, policymakers and esports organisations assessing where the ecosystem can grow.

### Core Questions
| ID | Question | Focus |
| :---: | :--- | :--- |
| **Q1** | Are economic conditions (GDP per capita, unemployment, inflation) associated with prize earnings? | Economy |
| **Q2** | Are connectivity and player base associated with prize earnings? | Access |
| **Q3** | How do countries differ from Spain once these factors are controlled for? | Country effects |

---

## 🔬 Methodology & Technical Rigor

- **Data Source:** Prize earnings and players from [Esports Earnings](https://www.esportsearnings.com); country indicators from the [World Bank](https://data.worldbank.org) (via `wbpy`). Balanced panel: 92 countries × 5 years (2017–2021), 460 observations.
- **Target:** Log of total prize earnings (USD).
- **Features:** Log GDP per capita, internet use, unemployment, inflation, log players per capita, log economically active population per capita, net migration per capita.
- **Model Selection:** Pooled OLS, random effects and fixed effects compared with F, Breusch-Pagan and Hausman tests. Fixed effects was selected (Hausman p = 0.0018).
- **Fit:** R² = 0.93 including country effects; within-country R² = 0.46.
- **Limitations:**
  - Results are associations, not causal effects.
  - The player count comes from the same source as earnings and reflects players who won prizes, so it is partly linked to the target by construction.
  - The homoskedasticity assumption was not met, so standard errors and p-values should be read with caution.

---

## Key Findings & Actionable Insights

At a 10% significance level, the most relevant factors are GDP per capita, internet access, unemployment, the number of players (per capita) and the economically active population. Coefficients hold the other variables constant.

| Variable | Coefficient | p-value | Reading |
| :--- | ---: | ---: | :--- |
| Log players per capita | 1.025 | < 0.001 | 1% more players per capita ≈ 1% higher earnings |
| Internet use (% of population) | 0.036 | < 0.001 | +1 percentage point ≈ 3.7% higher earnings |
| Log active population per capita | 12.474 | 0.024 | Positive, but imprecisely estimated |
| Log GDP per capita | 0.770 | 0.062 | Positive, significant only at 10% |
| Unemployment (%) | -0.066 | 0.060 | Negative, significant only at 10% |

Inflation and net migration were not significant.

- **Country differences (vs. Spain, 5% level):** 19 countries have significantly higher country effects (Pakistan, India and China lead), 32 significantly lower, and 40 show no significant difference.
- **Takeaway:** Differences between countries may depend on political and cultural factors, not only on economic and socio-demographic ones.
- **Next Step:** Add political and cultural variables and re-estimate with country-clustered standard errors.

---

## Repository Structure

```text
esport_econometric/
├── df_17_21_noclean.csv         # Merged dataset before cleaning
├── tfm_extract_data.ipynb       # Data extraction (Python, Google Colab)
├── modelo_tfm.Rmd               # Preprocessing, modelling and validation (R)
├── tfm_esports_econometria.pdf  # Results presentation (Spanish)
├── tfm_codes.Rproj
├── LICENSE
└── README.md
```

---

## Quickstart

```bash
git clone https://github.com/anamumaq/esport_econometric.git
cd esport_econometric
```

Open `tfm_codes.Rproj` in RStudio and run `modelo_tfm.Rmd` chunk by chunk.

```r
install.packages(c("dplyr", "psych", "ggplot2", "plm", "lmtest", "car",
                   "lubridate", "vtable", "ggthemes", "nortest", "multiColl"))
```

---

## 🛠️ Tech Stack

Python · pandas · wbpy · R · plm · lmtest · ggplot2

---

## 👤 Author

**Ana Muñoz Maquera** ([@anamumaq](https://github.com/anamumaq)) <!-- · [Portfolio](URL) -->

Quantitative Data Scientist · MSc Student in Economics, Finance & Computing

*Based on the Master’s Thesis for the MSc in Quantitative Techniques for Business Management, University of Granada (2024).*
