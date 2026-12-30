# Interactive Categorical Agreement & 2-Way Mosaic Analyzer (`CatAgreeApp`)

[![DOI](https://zenodo.org/badge/github/1501233238.svg)](https://doi.org/10.5281/zenodo.25348445)

An open-science **R Shiny + Plotly** dashboard for evaluating nominal and ordinal rater agreement, prevalence-adjusted reliability, directional misclassification bias, and subgroup agreement diagnostics.

* **Live Web Application (No R Required):** https://peterhart-catagreeapp.share.connect.posit.cloud
* **Archived Software DOI:** https://doi.org/10.5281/zenodo.25348445
* **Source Code Repository:** https://github.com/peterdhart/CatAgreeApp
* **Companion Continuous Tool (`LoAapp`):** https://peterhart-loaapp.share.connect.posit.cloud

---

## Overview & Key Features (`v1.1.0`)

Aggregate contingency tables frequently conceal asymmetric rater drift, outlier panel raters, or prevalence-induced "Kappa paradoxes" within specific demographic or clinical subgroups. `CatAgreeApp` automates both pairwise and multi-rater agreement diagnostics in real time:

1. **Dual Analysis Modes (2-Rater Pairwise & 3+ Rater Multi-Rater Panel):** Seamlessly switch between pairwise method comparison and multi-rater panel evaluation ($R \ge 3$) with built-in demonstration datasets and custom CSV uploads.
2. **Dynamic Subgroup Slicing:** Automatically detects categorical moderators (multi-select dropdowns) and continuous moderators (double-ended range sliders) from any uploaded CSV file.
3. **Interactive 2-Way Proportional Mosaic & Bangdiwala Charts (2-Rater Mode):** Scales column widths to Reference marginal proportions and tile heights to Rater 1 conditional proportions, paired with Bangdiwala's observer agreement chart and full $q \times q$ contingency matrix.
4. **Multi-Rater Panel Visualizations ($R \ge 3$ Mode):** Displays a stacked marginal category proportion chart (to spot harsh/lenient rater drift) alongside an interactive $R \times R$ pairwise Gwet's `AC1` heatmap (to isolate outlier raters).
5. **Prevalence-Adjusted, Chance-Corrected & Missing-Data Tolerant Reliability:**
   * **2-Rater Mode:** Gwet's `AC1` & quadratic `AC2`, unweighted/linear/quadratic Cohen's $\kappa$ (with 95% CIs), Bangdiwala's $B$, and McNemar–Bowker symmetry $\chi^2$.
   * **Multi-Rater Mode ($R \ge 3$):** Multi-rater Gwet's `AC1` & quadratic `AC2` (with 95% CIs), Fleiss' $\kappa$ (with 95% CI), and nominal & ordinal Krippendorff's $\alpha$ (handling incomplete panel ratings natively).
6. **Automated Diagnostic Guardrails:** Flags directional rater shifts (Bowker $p < .05$), prevalence-induced Kappa paradoxes, incomplete panel designs, and outlier panel raters.
7. **Batch Subgroup Table (Table 1) & 300-DPI Export:** Generates a side-by-side comparison table across all levels of any selected categorical subgroup and exports 300-DPI PNG figures and CSV summary tables.

---

## How to Run Locally in RStudio (Recommended for Sensitive Clinical Data)

Researchers analyzing confidential or HIPAA-protected datasets can run the entire dashboard locally on their own machine with zero data transmission using base R and two packages (`shiny` and `plotly`):

```r
# 1. One-time package installation
install.packages(c("shiny", "plotly"))

# 2. Launch directly from GitHub on your local desktop
shiny::runGitHub("CatAgreeApp", "peterdhart")
```
**Alternative Offline Launch (For Firewalled Workstations):**
1. Click the green **Code** button at the top of this repository and select **Download ZIP** (or download the archived release from Zenodo).
2. Unzip the folder, open `app.R` in RStudio, and click **Run App** (or run `shiny::runApp("path/to/folder")`).

---

## Shared Practice Dataset (`perceived_anxiety_practice_data.csv`)

A simulated cross-app dataset ($N = 360$, 25 variables) is included in this repository so researchers and students can test both **`LoAapp`** and **`CatAgreeApp`** using a single unified file:

* **Demographic & Contextual Moderators:** `Sex` (`Female`, `Male`), `Age` (18–75 years), `Shift_Schedule` (`Day Shift`, `Night/Rotating`), `Clinical_Setting` (`Primary Care`, `Outpatient Clinic`, `Telehealth`), `Sleep_Quality` (`Good`, `Fair`, `Poor`), and `Exercise_Min_Wk` (0–420 min/week).
* **Scale Items & Continuous Measures (`LoAapp`):** Map `Anxiety_EMA_Cont` vs. `Anxiety_Ref_Cont` (0–40 scale) to uncover systematic upward bias in `Night/Rotating` shift workers and widened Limits of Agreement in `Telehealth` evaluations, and optionally select `Anx_Item1`–`Anx_Item8` (0–5 Likert items summing to `Anxiety_Ref_Cont`) to evaluate subgroup Cronbach's $\alpha$ and unidimensionality.
* **Pairwise Categorical Classifications (`CatAgreeApp`, 2-Rater Mode):** Map either `Anxiety_EMA_Binary` vs. `Anxiety_Ref_Binary` (`High Anxiety` vs. `Low Anxiety`, $2 \times 2$) or `Anxiety_EMA_Stage3` vs. `Anxiety_Ref_Stage3` (`1: Low`, `2: Moderate`, `3: High`, $3 \times 3$).
* **Multi-Rater Panel Ratings (`CatAgreeApp`, 3+ Rater Mode):** Map `Panel_Rater_1` through `Panel_Rater_4` (includes realistic missing ratings in Raters 3 and 4 alongside upward severity drift by `Panel_Rater_4` in `Telehealth` and `Poor` sleep subgroups).

## Data Privacy Notice

* **Local Execution:** When launched via `shiny::runGitHub()` or downloaded locally, all calculations execute 100% on your local computer; no data ever leaves your machine.
* **Cloud Web App:** When using the hosted Posit Connect Cloud web link, uploaded CSV files are processed strictly in temporary session memory (RAM) while your browser tab is active and are permanently discarded as soon as the session closes. No user data are logged or stored on disk.

---

## Citation

If you use this software in your research, please cite the Zenodo software archive and companion methodological paper:

* **Software (`CatAgreeApp`):** Hart, P. D. (2026). *CatAgreeApp: Interactive Categorical Agreement & 2-Way Mosaic Analyzer* (Version 1.1.0) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25348445
* **Companion Continuous Software (`LoAapp`):** Hart, P. D. (2026). *LoAapp: Interactive Subgroup Reliability & Bland-Altman LoA Analyzer* (Version 1.0.0) [Computer software]. [Zenodo](https://doi.org/10.5281/zenodo.25342567). https://peterhart-loaapp.share.connect.posit.cloud
* **Methodological Tutorial:** Hart, P. D. (2026). *Interactive subgroup reliability and Bland-Altman Limits of Agreement analysis*. Research in Psychology and Behavioral Sciences.
