# Interactive Categorical Agreement & 2-Way Mosaic Analyzer (`CatAgreeApp`)

[![DOI](https://zenodo.org/badge/github/1501233238.svg)](https://doi.org/10.5281/zenodo.25348445)

An open-science **R Shiny + Plotly** dashboard for evaluating nominal and ordinal rater agreement, prevalence-adjusted reliability, directional misclassification bias, and subgroup agreement diagnostics.

* **Live Web Application (No R Required):** https://peterhart-catagreeapp.share.connect.posit.cloud
* **Archived Software DOI:** https://doi.org/10.5281/zenodo.25348445
* **Source Code Repository:** https://github.com/peterdhart/CatAgreeApp
* **Companion Continuous Tool (`LoAapp`):** https://peterhart-loaapp.share.connect.posit.cloud

---

## Overview & Key Features

Aggregate contingency tables frequently conceal asymmetric rater drift or prevalence-induced "Kappa paradoxes" within specific demographic or clinical subgroups. `CatAgreeApp` automates categorical agreement diagnostics in real time:

1. **Dynamic Subgroup Slicing:** Automatically detects categorical moderators (multi-select dropdowns) and continuous moderators (double-ended range sliders) from any uploaded CSV file.
2. **Interactive 2-Way Proportional Mosaic Plot:** Scales column widths to Reference marginal proportions and tile heights to Rater 1 conditional proportions, with bold borders highlighting exact diagonal agreement and hover tooltips displaying counts, conditional percentages, expected frequencies, and Pearson residuals.
3. **Prevalence-Adjusted & Chance-Corrected Reliability:** Computes Gwet's `AC1` (nominal) and quadratic-weighted `AC2` (ordinal) alongside unweighted, linear-weighted ($\kappa_w$), and quadratic-weighted ($\kappa_{qw}$) Cohen's Kappa with asymptotic 95% confidence intervals.
4. **Automated Guardrails (Symmetry & Kappa Paradox Alerts):** Automatically runs the McNemar–Bowker test of symmetry ($\chi^2$, $p$-value) to detect directional rater shifts ($p < .05$) and flags prevalence-induced Kappa paradoxes when raw agreement is high ($\ge 80\%$) but $\kappa$ lags Gwet's `AC1` by $\ge 0.25$.
5. **Bangdiwala’s Observer Agreement Chart & Matrix:** Visualizes exact diagonal agreement squares nested within marginal rectangles alongside the full $q \times q$ contingency matrix.
6. **Batch Subgroup Table (Table 1) & 300-DPI Export:** Generates a side-by-side comparison table across all levels of any selected categorical subgroup and exports 300-DPI PNG mosaic figures and CSV summary tables.

---

## How to Run Locally in RStudio (Recommended for Sensitive Clinical Data)

Researchers analyzing confidential or HIPAA-protected datasets can run the entire dashboard locally on their own machine with zero data transmission using base R and two packages (`shiny` and `plotly`):

```r
# 1. One-time package installation
install.packages(c("shiny", "plotly"))

# 2. Launch directly from GitHub on your local desktop
shiny::runGitHub("CatAgreeApp", "peterdhart")
```

---

## Data Privacy Notice

* **Local Execution:** When launched via `shiny::runGitHub()` or downloaded locally, all calculations execute 100% on your local computer; no data ever leaves your machine.
* **Cloud Web App:** When using the hosted Posit Connect Cloud web link, uploaded CSV files are processed strictly in temporary session memory (RAM) while your browser tab is active and are permanently discarded as soon as the session closes. No user data are logged or stored on disk.

---

## Citation

If you use this software in your research, please cite the Zenodo software archive and companion methodological paper:

* **Software (`CatAgreeApp`):** Hart, P. D. (2026). *CatAgreeApp: Interactive Categorical Agreement & 2-Way Mosaic Analyzer* (Version 1.0.0) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25348445
* **Companion Continuous Software (`LoAapp`):** Hart, P. D. (2026). *LoAapp: Interactive Subgroup Reliability & Bland-Altman LoA Analyzer* (Version 1.0.0) [Computer software]. Zenodo. https://peterhart-loaapp.share.connect.posit.cloud
* **Methodological Tutorial:** Hart, P. D. (2026). *Interactive subgroup reliability and Bland-Altman Limits of Agreement analysis*. Research in Psychology and Behavioral Sciences.
