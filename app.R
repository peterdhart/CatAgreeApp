library(shiny)
library(plotly)

# ==============================================================================
# 1. BUILT-IN DATASETS (Base R Generators)
# ==============================================================================

# Dataset A: Ordinal 4-Category Severity Staging (2 Raters, N = 400)
generate_ordinal_agree_data <- function() {
  set.seed(2026)
  n <- 400
  subject_id <- sprintf("SUBJ_%03d", 1:n)
  
  shift_work <- sample(c("Day Shift", "Night/Rotating"), n, replace = TRUE, prob = c(0.80, 0.20))
  sleep_qual <- sample(c("Good", "Fair", "Poor"), n, replace = TRUE, prob = c(0.40, 0.38, 0.22))
  gender <- sample(c("Female", "Male"), n, replace = TRUE, prob = c(0.55, 0.45))
  age <- round(runif(n, 22, 65))
  pain_score <- round(pmin(10, pmax(0, rnorm(n, 3.4, 2.5))))
  
  latent <- rnorm(n, 0, 1)
  cuts <- c(-Inf, -0.6, 0.3, 1.1, Inf)
  labels <- c("1: Minimal", "2: Mild", "3: Moderate", "4: Severe")
  
  gold_num <- as.integer(cut(latent + rnorm(n, 0, 0.35), breaks = cuts))
  bias_shift <- ifelse(shift_work == "Night/Rotating", 0.55, 0.0) +
    ifelse(sleep_qual == "Poor", 0.35, 0.0)
  ema_num <- as.integer(cut(latent + bias_shift + rnorm(n, 0, 0.42), breaks = cuts))
  
  data.frame(
    Subject_ID = subject_id,
    EMA_Stage = labels[ema_num],
    Clinician_Gold = labels[gold_num],
    Shift_Work = shift_work,
    Sleep_Quality = sleep_qual,
    Gender = gender,
    Age = age,
    Pain_Severity = pain_score,
    stringsAsFactors = FALSE
  )
}

# Dataset B: Kappa Paradox & Asymmetric Drift Showcase (2 Raters, 3x3, N = 360)
generate_paradox_data <- function() {
  set.seed(3030)
  n <- 360
  subject_id <- sprintf("CASE_%03d", 1:n)
  
  cohort <- rep(c("Group A: Balanced", "Group B: Skewed (Kappa Paradox)", "Group C: Upward Drift"), each = 120)
  rater_exp <- sample(c("Senior", "Junior"), n, replace = TRUE, prob = c(0.65, 0.35))
  age <- round(runif(n, 25, 75))
  
  labels <- c("Low", "Moderate", "High")
  r1 <- character(n)
  r2 <- character(n)
  
  for (i in 1:n) {
    if (cohort[i] == "Group A: Balanced") {
      true_c <- sample(1:3, 1, prob = c(0.34, 0.33, 0.33))
      r2[i] <- labels[true_c]
      r1[i] <- labels[ifelse(runif(1) < 0.84, true_c, sample(setdiff(1:3, true_c), 1))]
    } else if (cohort[i] == "Group B: Skewed (Kappa Paradox)") {
      true_c <- sample(1:3, 1, prob = c(0.90, 0.07, 0.03))
      r2[i] <- labels[true_c]
      r1[i] <- labels[ifelse(runif(1) < 0.92, true_c, sample(setdiff(1:3, true_c), 1))]
    } else {
      true_c <- sample(1:3, 1, prob = c(0.45, 0.35, 0.20))
      r2[i] <- labels[true_c]
      r1[i] <- if (runif(1) < 0.65) labels[true_c] else labels[min(3, true_c + 1)]
    }
  }
  
  data.frame(
    Subject_ID = subject_id,
    Rater_1 = r1,
    Rater_2_Ref = r2,
    Clinical_Cohort = cohort,
    Rater_Experience = rater_exp,
    Age = age,
    stringsAsFactors = FALSE
  )
}

# Dataset C: 4-Rater Clinical Panel Dataset (R = 4, N = 300, with realistic missing ratings)
generate_multirater_data <- function() {
  set.seed(4040)
  n <- 300
  subject_id <- sprintf("PT_%03d", 1:n)
  
  site <- sample(c("Site A: Academic", "Site B: Community", "Site C: Telehealth"), n, replace = TRUE, prob = c(0.45, 0.35, 0.20))
  complexity <- sample(c("Standard Case", "Complex Comorbid"), n, replace = TRUE, prob = c(0.72, 0.28))
  age <- round(runif(n, 20, 78))
  
  latent <- rnorm(n, 0, 1)
  cuts <- c(-Inf, -0.55, 0.35, 1.15, Inf)
  labels <- c("1: None", "2: Mild", "3: Moderate", "4: Severe")
  
  # Raters 1-3 well-calibrated; Rater 4 exhibits systematic upward severity drift on Complex/Telehealth cases
  r4_shift <- ifelse(complexity == "Complex Comorbid", 0.55, 0.15) +
    ifelse(site == "Site C: Telehealth", 0.35, 0.0)
  
  r1 <- labels[as.integer(cut(latent + rnorm(n, 0.00, 0.36), breaks = cuts))]
  r2 <- labels[as.integer(cut(latent + rnorm(n, -0.04, 0.38), breaks = cuts))]
  r3 <- labels[as.integer(cut(latent + rnorm(n, 0.05, 0.40), breaks = cuts))]
  r4 <- labels[as.integer(cut(latent + r4_shift + rnorm(n, 0, 0.48), breaks = cuts))]
  
  # Introduce ~8% realistic incomplete panel assignments (missing ratings handled by Gwet & Krippendorff)
  r3[sample(1:n, 14)] <- NA
  r4[sample(1:n, 18)] <- NA
  
  data.frame(
    Subject_ID = subject_id,
    Clinician_1 = r1,
    Clinician_2 = r2,
    Clinician_3 = r3,
    Clinician_4 = r4,
    Clinical_Site = site,
    Case_Complexity = complexity,
    Age = age,
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# 2A. PAIRWISE (2-RATER) CATEGORICAL AGREEMENT ENGINE
# ==============================================================================

compute_cat_stats <- function(r1, r2) {
  valid <- complete.cases(r1, r2)
  r1 <- as.character(r1[valid])
  r2 <- as.character(r2[valid])
  n <- length(r1)
  if (n < 3) return(NULL)
  
  cats <- sort(unique(c(r1, r2)))
  q <- length(cats)
  if (q < 2) return(NULL)
  
  f1 <- factor(r1, levels = cats)
  f2 <- factor(r2, levels = cats)
  
  mat <- as.matrix(table(f1, f2))
  p_mat <- mat / n
  row_p <- rowSums(p_mat)
  col_p <- colSums(p_mat)
  
  idx <- seq_len(q)
  dist_mat <- abs(outer(idx, idx, "-"))
  w_unw <- diag(1, q)
  w_lin <- 1 - dist_mat / (q - 1)
  w_quad <- 1 - (dist_mat^2) / ((q - 1)^2)
  
  calc_kappa <- function(W) {
    po <- sum(W * p_mat)
    pe_mat <- outer(row_p, col_p)
    pe <- sum(W * pe_mat)
    if (abs(1 - pe) < 1e-10) return(list(est = 1, low = 1, high = 1))
    kap <- (po - pe) / (1 - pe)
    
    w_row <- as.vector(W %*% col_p)
    w_col <- as.vector(t(W) %*% row_p)
    term_mat <- p_mat * (W - (outer(w_row, w_col, "+")) * (1 - kap))^2
    var_kap <- (sum(term_mat) - (kap - pe * (1 - kap))^2) / (n * ((1 - pe)^2))
    se_kap <- sqrt(max(1e-10, var_kap))
    list(est = kap, low = max(-1, kap - 1.96 * se_kap), high = min(1, kap + 1.96 * se_kap))
  }
  
  k_unw <- calc_kappa(w_unw)
  k_lin <- calc_kappa(w_lin)
  k_quad <- calc_kappa(w_quad)
  
  calc_gwet <- function(W) {
    po <- sum(W * p_mat)
    pi_k <- (row_p + col_p) / 2
    sum_w <- sum(W)
    pe <- (sum_w / (q * (q - 1))) * sum(pi_k * (1 - pi_k))
    if (abs(1 - pe) < 1e-10) return(list(est = 1, low = 1, high = 1))
    ac <- (po - pe) / (1 - pe)
    
    subj_w <- W[cbind(as.integer(f1), as.integer(f2))]
    subj_pi <- (pi_k[as.integer(f1)] + pi_k[as.integer(f2)]) / 2
    var_ac <- ((1 - ac)^2 * var(subj_w) +
                 ((sum_w / (q - 1))^2) * ((1 - po)^2) * var(1 - 2 * subj_pi)) /
      (n * ((1 - pe)^2))
    se_ac <- sqrt(max(1e-10, var_ac))
    list(est = ac, low = max(-1, ac - 1.96 * se_ac), high = min(1, ac + 1.96 * se_ac))
  }
  
  ac1 <- calc_gwet(w_unw)
  ac2_quad <- calc_gwet(w_quad)
  
  exact_pct <- sum(diag(p_mat)) * 100
  adj_pct <- sum(p_mat[dist_mat <= 1]) * 100
  
  bowker_stat <- 0
  bowker_df <- 0
  for (i in 1:(q - 1)) {
    for (j in (i + 1):q) {
      nij <- mat[i, j]
      nji <- mat[j, i]
      if ((nij + nji) > 0) {
        bowker_stat <- bowker_stat + ((nij - nji)^2) / (nij + nji)
        bowker_df <- bowker_df + 1
      }
    }
  }
  bowker_p <- if (bowker_df > 0) pchisq(bowker_stat, df = bowker_df, lower.tail = FALSE) else NA_real_
  
  row_n <- rowSums(mat)
  col_n <- colSums(mat)
  denom_b <- sum(row_n * col_n)
  b_exact <- if (denom_b > 0) sum(diag(mat)^2) / denom_b else NA_real_
  
  num_bw <- 0
  for (i in 1:q) {
    part_sum <- 0
    for (j in 1:q) part_sum <- part_sum + w_quad[i, j] * mat[i, j]
    num_bw <- num_bw + mat[i, i] * part_sum
  }
  b_weighted <- if (denom_b > 0) num_bw / denom_b else NA_real_
  
  exp_mat <- outer(row_n, col_n) / n
  resid_mat <- (mat - exp_mat) / sqrt(pmax(1e-8, exp_mat))
  
  list(
    n = n, q = q, cats = cats,
    mat = mat, p_mat = p_mat, exp_mat = exp_mat, resid_mat = resid_mat,
    row_p = row_p, col_p = col_p, row_n = row_n, col_n = col_n,
    exact_pct = exact_pct, adj_pct = adj_pct,
    k_unw = k_unw, k_lin = k_lin, k_quad = k_quad,
    ac1 = ac1, ac2_quad = ac2_quad,
    bowker_stat = bowker_stat, bowker_df = bowker_df, bowker_p = bowker_p,
    b_exact = b_exact, b_weighted = b_weighted
  )
}

# ==============================================================================
# 2B. MULTI-RATER (R >= 3) AGREEMENT ENGINE (Fleiss, Gwet AC1/AC2, Krippendorff)
# ==============================================================================

compute_multirater_stats <- function(rater_df) {
  R <- ncol(rater_df)
  if (R < 3) return(NULL)
  
  # Convert all rater columns to character and keep subjects with >= 2 ratings
  char_mat <- apply(rater_df, 2, as.character)
  n_raters_i <- rowSums(!is.na(char_mat) & char_mat != "")
  keep <- n_raters_i >= 2
  char_mat <- char_mat[keep, , drop = FALSE]
  n_raters_i <- n_raters_i[keep]
  n <- nrow(char_mat)
  if (n < 3) return(NULL)
  
  all_vals <- as.vector(char_mat)
  all_vals <- all_vals[!is.na(all_vals) & all_vals != ""]
  cats <- sort(unique(all_vals))
  q <- length(cats)
  if (q < 2) return(NULL)
  
  # Subject-by-category count matrix (n x q)
  n_ik <- matrix(0, nrow = n, ncol = q)
  colnames(n_ik) <- cats
  for (k in seq_len(q)) {
    n_ik[, k] <- rowSums(char_mat == cats[k], na.rm = TRUE)
  }
  
  idx <- seq_len(q)
  dist_mat <- abs(outer(idx, idx, "-"))
  w_unw <- diag(1, q)
  w_quad <- 1 - (dist_mat^2) / ((q - 1)^2)
  
  # Multi-rater Gwet's AC1 & AC2 (Gwet 2014, Ch. 5 - handles missing ratings naturally)
  calc_multi_gwet <- function(W) {
    n_ik_star <- n_ik %*% W
    pa_i <- rowSums(n_ik * (n_ik_star - 1)) / (n_raters_i * (n_raters_i - 1))
    pa <- mean(pa_i)
    
    pi_k <- colSums(n_ik / n_raters_i) / n
    sum_w <- sum(W)
    pe <- (sum_w / (q * (q - 1))) * sum(pi_k * (1 - pi_k))
    if (abs(1 - pe) < 1e-10) return(list(est = 1, low = 1, high = 1))
    ac <- (pa - pe) / (1 - pe)
    
    # Gwet (2014) subject-level linearized variance
    pe_i <- (sum_w / (q * (q - 1))) * as.vector((n_ik / n_raters_i) %*% (1 - pi_k))
    psi_i <- (pa_i - pe) / (1 - pe) - 2 * (1 - ac) * (pe_i - pe) / (1 - pe)
    var_ac <- var(psi_i) / n
    se_ac <- sqrt(max(1e-10, var_ac))
    list(est = ac, low = max(-1, ac - 1.96 * se_ac), high = min(1, ac + 1.96 * se_ac))
  }
  multi_ac1 <- calc_multi_gwet(w_unw)
  multi_ac2 <- calc_multi_gwet(w_quad)
  mean_pairwise_pct <- mean(rowSums(n_ik * (n_ik - 1)) / (n_raters_i * (n_raters_i - 1))) * 100

  # ==============================================================================
  # Fleiss' Kappa (computed on complete cases across all R raters for exact standard formula)
  # ==============================================================================
  
comp <- complete.cases(char_mat) & rowSums(char_mat == "", na.rm = TRUE) == 0
n_comp <- sum(comp)
if (n_comp >= 3) {
nik_c <- n_ik[comp, , drop = FALSE]
p_j <- colSums(nik_c) / (n_comp * R)
P_i <- (rowSums(nik_c^2) - R) / (R * (R - 1))
P_bar <- mean(P_i)
P_e <- sum(p_j^2)
fleiss_k <- if (abs(1 - P_e) < 1e-10) 1 else (P_bar - P_e) / (1 - P_e)
# Fleiss, Levin & Paik (2003) exact SE
denom_f <- n_comp * R * (R - 1) * ((1 - P_e)^2)
num_f <- 2 * (P_e^2 - sum(p_j^3)) + 2 * (1 - P_e) * (P_e - sum(p_j^2))
se_fleiss <- sqrt(max(1e-10, num_f / max(1e-10, denom_f)))
fleiss_res <- list(est = fleiss_k, low = max(-1, fleiss_k - 1.96 * se_fleiss), high = min(1, fleiss_k + 1.96 * se_fleiss))
} else {
fleiss_res <- list(est = NA_real_, low = NA_real_, high = NA_real_)
}

# ==============================================================================
# Krippendorff's Alpha (Nominal & Ordinal - exact coincidence matrix formulation)
# ==============================================================================

calc_kripp <- function(metric = c("nominal", "ordinal")) {
  metric <- match.arg(metric)
  coinc <- matrix(0, nrow = q, ncol = q)
  for (i in seq_len(n)) {
    m_i <- n_raters_i[i]
    if (m_i >= 2) {
      for (c1 in seq_len(q)) {
        for (c2 in seq_len(q)) {
          if (c1 == c2) {
            coinc[c1, c2] <- coinc[c1, c2] + n_ik[i, c1] * (n_ik[i, c1] - 1) / (m_i - 1)
          } else {
            coinc[c1, c2] <- coinc[c1, c2] + n_ik[i, c1] * n_ik[i, c2] / (m_i - 1)
          }
        }
      }
    }
  }
  n_c <- rowSums(coinc)
  n_tot <- sum(n_c)
  if (n_tot <= 1) return(NA_real_)
  delta2 <- matrix(0, nrow = q, ncol = q)
  if (metric == "nominal") {
    delta2 <- 1 - diag(1, q)
  } else {
    for (c1 in seq_len(q)) {
      for (c2 in seq_len(q)) {
        if (c1 != c2) {
          lo <- min(c1, c2)
          hi <- max(c1, c2)
          mid_sum <- sum(n_c[lo:hi]) - (n_c[c1] + n_c[c2]) / 2
          delta2[c1, c2] <- mid_sum^2
        }
      }
    }
  }
  D_o <- sum(coinc * delta2) / n_tot
  D_e <- sum(outer(n_c, n_c) * delta2) / (n_tot * (n_tot - 1))
  if (D_e <= 1e-12) return(1)
  1 - (D_o / D_e)
}
kripp_nom <- calc_kripp("nominal")
kripp_ord <- calc_kripp("ordinal")

# ==============================================================================
# Pairwise Rater Matrix (R x R Gwet's AC1) & Marginal Category Proportions by Rater
# ==============================================================================

r_names <- colnames(char_mat)
pair_ac1 <- diag(1, R)
rownames(pair_ac1) <- r_names
colnames(pair_ac1) <- r_names
for (a in 1:(R - 1)) {
for (b in (a + 1):R) {
sub_st <- compute_cat_stats(char_mat[, a], char_mat[, b])
val <- if (!is.null(sub_st)) sub_st$ac1$est else NA_real_
pair_ac1[a, b] <- val
pair_ac1[b, a] <- val
}
}
marg_mat <- matrix(0, nrow = R, ncol = q)
rownames(marg_mat) <- r_names
colnames(marg_mat) <- cats
for (r in seq_len(R)) {
v <- char_mat[, r]
v <- v[!is.na(v) & v != ""]
if (length(v) > 0) {
tab <- table(factor(v, levels = cats))
marg_mat[r, ] <- as.numeric(tab) / length(v)
}
}
list(
n = n, n_comp = n_comp, R = R, q = q, cats = cats, r_names = r_names,
mean_pairwise_pct = mean_pairwise_pct,
fleiss = fleiss_res,
ac1 = multi_ac1,
ac2 = multi_ac2,
kripp_nom = kripp_nom,
kripp_ord = kripp_ord,
pair_ac1 = pair_ac1,
marg_mat = marg_mat
)
}
 
# ==============================================================================
# 3. USER INTERFACE (UI)
# ==============================================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background-color: #f4f6f9; font-family: 'Segoe UI', Roboto, Arial, sans-serif; }
      .app-header {
        background: #1f2d3d; color: #ffffff; padding: 12px 20px;
        margin: -15px -15px 15px -15px; border-bottom: 3px solid #16a085;
      }
      .app-header h3 { margin: 0; font-size: 20px; font-weight: 600; }
      .app-header p { margin: 2px 0 0 0; font-size: 12px; color: #cfd8dc; }
      .kpi-box {
        background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px;
        padding: 10px 14px; margin-bottom: 12px; box-shadow: 0 1px 3px rgba(0,0,0,0.04);
      }
      .kpi-title {
        font-size: 11px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.4px;
        color: #34495e; border-bottom: 1px solid #eef2f6; padding-bottom: 4px; margin-bottom: 8px;
      }
      .kpi-grid { display: flex; justify-content: space-between; text-align: center; flex-wrap: wrap; }
      .kpi-item { flex: 1; min-width: 95px; padding: 2px 4px; }
      .kpi-label { font-size: 11px; color: #6c7a89; font-weight: 600; }
      .kpi-val { font-size: 15px; font-weight: 700; color: #1f2d3d; }
      .kpi-ci { font-size: 10px; color: #16a085; font-weight: 600; }
      .warn-banner {
        background-color: #fff8e6; border-left: 4px solid #f0ad4e; border-radius: 4px;
        padding: 8px 12px; margin-bottom: 10px; font-size: 12px; color: #664d03;
      }
      .well { background-color: #ffffff; border: 1px solid #d9e1e8; }
    "))
  ),
  
  div(class = "app-header",
      h3("Interactive Categorical Agreement & 2-Way Mosaic Analyzer (CatAgreeApp v1.1.0)"),
      p("Pairwise (2-Rater) & Multi-Rater (R ≥ 3) Subgroup Diagnostics, Gwet's AC1/AC2, Kappa & Krippendorff's α")
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Analysis Mode & Data", style = "margin-top:0; font-size:15px; font-weight:700;"),
      radioButtons("rater_mode", "Rater Design:",
                   choices = c("2 Raters (Pairwise & Mosaic)" = "two",
                               "3+ Raters (Multi-Rater Panel)" = "multi"),
                   inline = FALSE),
      radioButtons("data_source", "Dataset Source:",
                   choices = c("Built-in: Ordinal Clinical Staging (2 Raters)" = "ordinal",
                               "Built-in: Kappa Paradox & Drift Demo (2 Raters)" = "paradox",
                               "Built-in: 4-Rater Clinical Panel (4 Raters)" = "multirater",
                               "Upload Local CSV File" = "upload")),
      conditionalPanel(
        condition = "input.data_source == 'upload'",
        fileInput("csv_file", "Choose CSV File", accept = ".csv")
      ),
      hr(),
      h4("2. Rater / Method Mapping", style = "font-size:15px; font-weight:700;"),
      uiOutput("var_mapping_ui"),
      hr(),
      div(style = "display:flex; justify-content:space-between; align-items:center;",
          h4("3. Subgroup Filters", style = "font-size:15px; font-weight:700; margin:0;"),
          actionButton("reset_filters", "Reset All", class = "btn-default btn-xs")
      ),
      br(),
      uiOutput("dynamic_filters_ui"),
      hr(),
      downloadButton("download_plot_300dpi", "Download 300-DPI Figure (PNG)", class = "btn-info btn-sm btn-block"),
      br(),
      downloadButton("download_summary", "Download Active Summary (CSV)", class = "btn-primary btn-sm btn-block")
    ),
    
    mainPanel(
      width = 9,
      uiOutput("main_workspace_ui")
    )
  ),
  
  div(
    style = "margin-top: 18px; padding: 12px 16px; background: #ffffff; border-top: 2px solid #d9e1e8; font-size: 11.5px; color: #52606d; border-radius: 0 0 6px 6px;",
    HTML(paste0(
      "<b>Data Privacy:</b> Uploaded CSV files are processed strictly in temporary session RAM and are never saved or logged. ",
      "For sensitive clinical datasets, run locally in RStudio via <code>shiny::runGitHub(\"CatAgreeApp\", \"peterdhart\")</code>.<br>",
      "<b>Suggested Citation:</b> Hart, P. D. (2026). <i>CatAgreeApp: Interactive Categorical Agreement &amp; 2-Way Mosaic Analyzer</i> (v1.1.0). Zenodo. ",
      "<a href='https://doi.org/10.5281/zenodo.25348445' target='_blank'>10.5281/zenodo.25348445</a> | ",
      "Companion Continuous Tool (<code>LoAapp</code>): <a href='https://doi.org/10.5281/zenodo.25342567' target='_blank'>10.5281/zenodo.25342567</a>"
    ))
  )
)

# ==============================================================================
# 4. SERVER LOGIC
# ==============================================================================

server <- function(input, output, session) {
  
  # Automatically switch dataset when user selects Multi-Rater mode (if currently on a 2-rater demo)
  observeEvent(input$rater_mode, {
    if (input$rater_mode == "multi" && input$data_source %in% c("ordinal", "paradox")) {
      updateRadioButtons(session, "data_source", selected = "multirater")
    } else if (input$rater_mode == "two" && input$data_source == "multirater") {
      updateRadioButtons(session, "data_source", selected = "ordinal")
    }
  })
  
  # Automatically switch mode when user selects a built-in dataset
  observeEvent(input$data_source, {
    if (input$data_source == "multirater" && input$rater_mode != "multi") {
      updateRadioButtons(session, "rater_mode", selected = "multi")
    } else if (input$data_source %in% c("ordinal", "paradox") && input$rater_mode != "two") {
      updateRadioButtons(session, "rater_mode", selected = "two")
    }
  })
  
  raw_data <- reactive({
    if (input$data_source == "ordinal") {
      generate_ordinal_agree_data()
    } else if (input$data_source == "paradox") {
      generate_paradox_data()
    } else if (input$data_source == "multirater") {
      generate_multirater_data()
    } else {
      req(input$csv_file)
      read.csv(input$csv_file$datapath, stringsAsFactors = FALSE)
    }
  })
  
  output$var_mapping_ui <- renderUI({
    df <- raw_data()
    cols <- names(df)
    id_like <- grep("id$", cols, ignore.case = TRUE, value = TRUE)
    cand <- setdiff(cols, id_like)
    cat_like <- cand[sapply(df[cand], function(x) is.character(x) || is.factor(x) || length(unique(x)) <= 10)]
    if (length(cat_like) < 2) cat_like <- cand
    
    if (input$rater_mode == "two") {
      def_r1 <- if ("EMA_Stage" %in% cat_like) "EMA_Stage" else if ("Rater_1" %in% cat_like) "Rater_1" else cat_like[1]
      def_r2 <- if ("Clinician_Gold" %in% cat_like) "Clinician_Gold" else if ("Rater_2_Ref" %in% cat_like) "Rater_2_Ref" else cat_like[min(2, length(cat_like))]
      tagList(
        selectInput("r1_col", "Rater 1 / Test Method (Rows):", choices = cat_like, selected = def_r1),
        selectInput("r2_col", "Rater 2 / Reference (Columns):", choices = cat_like, selected = def_r2)
      )
    } else {
            clin_cols <- grep("clinician|rater|panel|judge|coder", cat_like, ignore.case = TRUE, value = TRUE)
      def_multi <- if (length(clin_cols) >= 3) clin_cols else tail(cat_like, min(4, length(cat_like)))
      selectInput("multi_cols", "Select 3 or More Rater Columns:",
                  choices = cat_like, selected = def_multi, multiple = TRUE)
    }
  })
  
  moderator_cols <- reactive({
    df <- raw_data()
    id_like <- grep("id$", names(df), ignore.case = TRUE, value = TRUE)
    mapped <- if (input$rater_mode == "two") c(input$r1_col, input$r2_col) else input$multi_cols
    exclude <- unique(c(mapped, id_like))
    rem <- setdiff(names(df), exclude)
    
    cat_cols <- rem[sapply(df[rem], function(x) is.character(x) || is.factor(x) || length(unique(x)) <= 8)]
    num_cols <- setdiff(rem[sapply(df[rem], is.numeric)], cat_cols)
    list(cat = cat_cols, num = num_cols)
  })
  
  output$dynamic_filters_ui <- renderUI({
    df <- raw_data()
    mods <- moderator_cols()
    
    cat_ui <- lapply(mods$cat, function(col) {
      vals <- sort(unique(as.character(df[[col]])))
      selectInput(paste0("flt_cat_", col), label = col, choices = vals, selected = vals, multiple = TRUE)
    })
    num_ui <- lapply(mods$num, function(col) {
      rng <- range(df[[col]], na.rm = TRUE)
      sliderInput(paste0("flt_num_", col), label = col, min = rng[1], max = rng[2], value = rng)
    })
    tagList(cat_ui, num_ui)
  })
  
  observeEvent(input$reset_filters, {
    df <- raw_data()
    mods <- moderator_cols()
    for (col in mods$cat) {
      vals <- sort(unique(as.character(df[[col]])))
      updateSelectInput(session, paste0("flt_cat_", col), selected = vals)
    }
    for (col in mods$num) {
      rng <- range(df[[col]], na.rm = TRUE)
      updateSliderInput(session, paste0("flt_num_", col), value = rng)
    }
  })
  
  filtered_data <- reactive({
    df <- raw_data()
    mods <- moderator_cols()
    for (col in mods$cat) {
      sel <- input[[paste0("flt_cat_", col)]]
      if (!is.null(sel)) df <- df[as.character(df[[col]]) %in% sel, , drop = FALSE]
    }
    for (col in mods$num) {
      rng <- input[[paste0("flt_num_", col)]]
      if (!is.null(rng)) df <- df[!is.na(df[[col]]) & df[[col]] >= rng[1] & df[[col]] <= rng[2], , drop = FALSE]
    }
    df
  })
  
  # Dynamic Main Workspace Switching (2-Rater vs. Multi-Rater Tabs)
  output$main_workspace_ui <- renderUI({
    if (input$rater_mode == "two") {
      tabsetPanel(
        id = "main_tabs_2",
        tabPanel("Interactive 2-Way Mosaic Plot",
                 br(),
                 uiOutput("diag_banner_2"),
                 uiOutput("top_card_2"),
                 div(style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 10px; margin-bottom: 12px;",
                     plotlyOutput("mosaic_plot", height = "480px")),
                 uiOutput("bottom_cards_2")
        ),
        tabPanel("Bangdiwala Agreement Chart & Matrix",
                 br(),

                 fluidRow(
                   column(7, div(style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 10px;",
                                 plotlyOutput("bangdiwala_plot", height = "440px"))),
                   column(5, div(class = "kpi-box",
                                 div(class = "kpi-title", "Contingency Matrix (Rows = Rater 1, Cols = Reference)"),
                                 div(style = "overflow-x: auto;", tableOutput("contingency_table"))))
                 )
        ),
        tabPanel("Batch Subgroup Table (Table 1)",
                 br(),
                 div(class = "kpi-box",
                     fluidRow(
                       column(6, uiOutput("batch_group_ui")),
                       column(6, div(style = "padding-top: 24px; text-align: right;",
                                     downloadButton("download_batch_table", "Export Table 1 (CSV)", class = "btn-success btn-sm")))
                     )
                 ),
                 div(style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 12px; overflow-x: auto;",
                     tableOutput("batch_table"))
        )
      )
    } else {
      tabsetPanel(
        id = "main_tabs_multi",
        tabPanel("Multi-Rater Panel Diagnostics (R ≥ 3)",
                 br(),
                 uiOutput("diag_banner_multi"),
                 uiOutput("top_card_multi"),
                 fluidRow(
                   column(6, div(style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 10px; margin-bottom: 12px;",
                                 plotlyOutput("multi_marginal_plot", height = "430px"))),
                   column(6, div(style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 10px; margin-bottom: 12px;",
                                 plotlyOutput("multi_heatmap_plot", height = "430px")))
                 ),
                 uiOutput("bottom_cards_multi")
        ),
        tabPanel("Batch Multi-Rater Subgroup Table (Table 1)",
                 br(),
                 div(class = "kpi-box",
                     fluidRow(
                       column(6, uiOutput("batch_group_ui")),
                       column(6, div(style = "padding-top: 24px; text-align: right;",
                                     downloadButton("download_batch_table", "Export Table 1 (CSV)", class = "btn-success btn-sm")))
                     )
                 ),
                 div(style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 12px; overflow-x: auto;",
                     tableOutput("batch_table"))
        )
      )
    }
  })
  
#  ----------------- 2-RATER REACTIVES & OUTPUTS -----------------
    
  stats_2 <- reactive({
    req(input$rater_mode == "two", input$r1_col, input$r2_col)
    df <- filtered_data()
    req(all(c(input$r1_col, input$r2_col) %in% names(df)))
    compute_cat_stats(df[[input$r1_col]], df[[input$r2_col]])
  })
  output$diag_banner_2 <- renderUI({
    st <- stats_2()
    if (is.null(st)) return(div(class = "warn-banner", "Fewer than 3 valid cases or 2 categories. Widen filters."))
    msgs <- c()
    if (st$n < 25) msgs <- c(msgs, sprintf("Small Subgroup Warning (n = %d < 25).", st$n))
    if (!is.na(st$bowker_p) && st$bowker_p < 0.05) {
      msgs <- c(msgs, sprintf("Directional Rater Shift Detected: Bowker Symmetry χ² = %.2f (p = %.4f).", st$bowker_stat, st$bowker_p))
    }
    if (st$exact_pct >= 80 && (st$ac1$est - st$k_unw$est) >= 0.25) {
      msgs <- c(msgs, sprintf("Prevalence Paradox Alert: High agreement (%.1f%%) but low Kappa (%.2f) — rely on Gwet's AC1 (%.2f).",
                              st$exact_pct, st$k_unw$est, st$ac1$est))
    }
    if (length(msgs) == 0) return(NULL)
    div(class = "warn-banner", HTML(paste(msgs, collapse = "  |  ")))
  })
  output$top_card_2 <- renderUI({
    st <- stats_2()
    req(st)
    p_txt <- if (is.na(st$bowker_p)) "N/A" else sprintf("p = %.4f", st$bowker_p)
    div(class = "kpi-box",
        div(class = "kpi-title", "Pairwise Categorical Agreement, Gwet's AC1 & Symmetry Summary"),
        div(class = "kpi-grid",
            div(class = "kpi-item", div(class = "kpi-label", "Sample (n)"), div(class = "kpi-val", st$n), div(class = "kpi-ci", sprintf("%d x %d Table", st$q, st$q))),
            div(class = "kpi-item", div(class = "kpi-label", "Exact Agreement"), div(class = "kpi-val", sprintf("%.1f%%", st$exact_pct)), div(class = "kpi-ci", sprintf("Adjacent (±1): %.1f%%", st$adj_pct))),
            div(class = "kpi-item", div(class = "kpi-label", "Gwet's AC1 (95% CI)"), div(class = "kpi-val", sprintf("%.2f", st$ac1$est)), div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$ac1$low, st$ac1$high))),
            div(class = "kpi-item", div(class = "kpi-label", "Bangdiwala B"), div(class = "kpi-val", sprintf("%.2f", st$b_exact)), div(class = "kpi-ci", sprintf("Weighted Bw: %.2f", st$b_weighted))),
            div(class = "kpi-item", div(class = "kpi-label", "Bowker Symmetry χ²"), div(class = "kpi-val", sprintf("%.2f", st$bowker_stat)), div(class = "kpi-ci", p_txt))
        )
    )
  })
  output$bottom_cards_2 <- renderUI({
    st <- stats_2()
    req(st)
    fluidRow(
      column(6, div(class = "kpi-box",
                    div(class = "kpi-title", "Nominal & Linear Chance-Corrected Reliability"),
                    div(class = "kpi-grid",
                        div(class = "kpi-item", div(class = "kpi-label", "Unweighted κ (95% CI)"), div(class = "kpi-val", sprintf("%.2f", st$k_unw$est)), div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$k_unw$low, st$k_unw$high))),
                        div(class = "kpi-item", div(class = "kpi-label", "Linear κ_w (95% CI)"), div(class = "kpi-val", sprintf("%.2f", st$k_lin$est)), div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$k_lin$low, st$k_lin$high)))
                    )
      )),
      column(6, div(class = "kpi-box",
                    div(class = "kpi-title", "Quadratic Ordinal Reliability (Disagreement Penalized)"),
                    div(class = "kpi-grid",
                        div(class = "kpi-item", div(class = "kpi-label", "Quadratic κ_qw (95% CI)"), div(class = "kpi-val", sprintf("%.2f", st$k_quad$est)), div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$k_quad$low, st$k_quad$high))),
                        div(class = "kpi-item", div(class = "kpi-label", "Gwet's AC2 Quad (95% CI)"), div(class = "kpi-val", sprintf("%.2f", st$ac2_quad$est)), div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$ac2_quad$low, st$ac2_quad$high)))
                    )
      ))
    )
  })
    output$mosaic_plot <- renderPlotly({
    st <- stats_2()
    req(st)
    q <- st$q; cats <- st$cats; col_p <- st$col_p; gap <- 0.015
    shapes <- list(); hover_x <- numeric(0); hover_y <- numeric(0)
    hover_txt <- character(0); hover_cat <- character(0); x_ticks <- numeric(q)
    pal <- rep(c("#0072B2", "#009E73", "#E69F00", "#D55E00", "#CC79A7", "#56B4E9"), length.out = q)
    
    curr_x <- 0
    for (j in 1:q) {
      w <- col_p[j] * (1 - gap * (q - 1))
      x0 <- curr_x; x1 <- curr_x + max(w, 0.005); x_ticks[j] <- (x0 + x1) / 2
      col_total <- st$col_n[j]; curr_y <- 0
      for (i in 1:q) {
        cond_p <- if (col_total > 0) st$mat[i, j] / col_total else 1 / q
        h <- cond_p * (1 - gap * (q - 1))
        y0 <- curr_y; y1 <- curr_y + max(h, 0.005)
        is_diag <- (i == j)
        rgb_col <- col2rgb(pal[i])
        fill_rgba <- sprintf("rgba(%d,%d,%d,%.2f)", rgb_col[1], rgb_col[2], rgb_col[3], ifelse(is_diag, 0.88, 0.45))
        shapes[[length(shapes) + 1]] <- list(
          type = "rect", x0 = x0, x1 = x1, y0 = y0, y1 = y1,
          fillcolor = fill_rgba, line = list(color = ifelse(is_diag, "#1f2d3d", "#ffffff"), width = ifelse(is_diag, 2.2, 1))
        )
        if (st$mat[i, j] > 0) {
          hover_x <- c(hover_x, (x0 + x1) / 2)
          hover_y <- c(hover_y, (y0 + y1) / 2)
          hover_cat <- c(hover_cat, paste0("R1: ", cats[i]))
          status_lbl <- if (is_diag) "EXACT AGREEMENT" else if (abs(i - j) == 1) "Adjacent (±1)" else "Off-Diagonal Disagreement"
          hover_txt <- c(hover_txt, sprintf(
            "<b>%s</b><br><b>%s (R1):</b> %s | <b>%s (Ref):</b> %s<br><b>Count (n):</b> %d (%.1f%% of Total)<br><b>Col Conditional %%:</b> %.1f%% | <b>Pearson Resid:</b> %+.2f",
            status_lbl, input$r1_col, cats[i], input$r2_col, cats[j],
            st$mat[i, j], st$p_mat[i, j] * 100, cond_p * 100, st$resid_mat[i, j]
          ))
        }
        curr_y <- y1 + gap
      }
      curr_x <- x1 + gap
    }
    
    hover_fac <- factor(hover_cat, levels = paste0("R1: ", cats))
    
    plot_ly(
      x = hover_x, y = hover_y, color = hover_fac, colors = pal,
      type = "scatter", mode = "markers",
      marker = list(size = 10, symbol = "square", opacity = 0.01),
      text = hover_txt, hoverinfo = "text", showlegend = TRUE
    ) %>% layout(
      title = list(text = "2-Way Proportional Mosaic Plot (Bold Borders = Exact Diagonal Agreement)", font = list(size = 13)),
      xaxis = list(title = paste0(input$r2_col, " (Reference Marginal Width)"), range = c(0, 1), tickvals = x_ticks,
                   ticktext = sprintf("%s<br>(n=%d)", cats, st$col_n), zeroline = FALSE, showgrid = FALSE),
      yaxis = list(title = paste0("Conditional Proportion of ", input$r1_col), range = c(0, 1), tickformat = ".0%", zeroline = FALSE, showgrid = FALSE),
      shapes = shapes, legend = list(orientation = "h", y = -0.22)
    )
  })
  output$bangdiwala_plot <- renderPlotly({
    st <- stats_2()
    req(st)
    q <- st$q; n <- st$n; mat <- st$mat; row_n <- st$row_n; col_n <- st$col_n
    shapes <- list(); cum_x <- 0; cum_y <- 0
    for (i in 1:q) {
      shapes[[length(shapes) + 1]] <- list(type = "rect", x0 = cum_x, x1 = cum_x + col_n[i], y0 = cum_y, y1 = cum_y + row_n[i],
                                           fillcolor = "rgba(236, 240, 241, 0.5)", line = list(color = "#34495e", width = 1.5))
      diag_n <- mat[i, i]; offset_x <- sum(mat[i, seq_len(i - 1)]); offset_y <- sum(mat[seq_len(i - 1), i])
      shapes[[length(shapes) + 1]] <- list(type = "rect", x0 = cum_x + offset_x, x1 = cum_x + offset_x + diag_n,
                                           y0 = cum_y + offset_y, y1 = cum_y + offset_y + diag_n,
                                           fillcolor = "rgba(22, 160, 133, 0.85)", line = list(color = "#0e6251", width = 1.5))
      cum_x <- cum_x + col_n[i]; cum_y <- cum_y + row_n[i]
    }
    plot_ly(x = c(0, n), y = c(0, n), type = "scatter", mode = "lines",
            line = list(color = "#95a5a6", dash = "dash", width = 1), hoverinfo = "none") %>%
      layout(title = list(text = sprintf("Bangdiwala Observer Agreement Chart (B = %.2f)", st$b_exact), font = list(size = 13)),
             xaxis = list(title = paste0(input$r2_col, " (Cumulative n)"), range = c(0, n), zeroline = FALSE),
             yaxis = list(title = paste0(input$r1_col, " (Cumulative n)"), range = c(0, n), zeroline = FALSE),
             shapes = shapes, showlegend = FALSE)
  })
  output$contingency_table <- renderTable({
    st <- stats_2()
    req(st)
    df_mat <- as.data.frame.matrix(st$mat)
    df_mat$Row_Total <- rowSums(st$mat)
    cbind(Rater_1 = rownames(df_mat), df_mat)
  }, striped = TRUE, bordered = TRUE, digits = 0)
  
#  ----------------- MULTI-RATER (R >= 3) REACTIVES & OUTPUTS -----------------
    
  stats_multi <- reactive({
    req(input$rater_mode == "multi", length(input$multi_cols) >= 3)
    df <- filtered_data()
    req(all(input$multi_cols %in% names(df)))
    compute_multirater_stats(df[, input$multi_cols, drop = FALSE])
  })

  output$diag_banner_multi <- renderUI({
    if (length(input$multi_cols) < 3) {
      return(div(class = "warn-banner", "Please select at least 3 rater columns in the sidebar to run Multi-Rater Panel analysis."))
    }
    st <- stats_multi()
    if (is.null(st)) return(div(class = "warn-banner", "Fewer than 3 valid subjects with ≥2 ratings in current filter selection."))
    msgs <- c()
    if (st$n_comp < st$n) {
      msgs <- c(msgs, sprintf("Incomplete Panel Design Detected: %d of %d subjects have missing rater entries (Gwet's AC1/AC2 & Krippendorff's α use all %d subjects; Fleiss' κ uses %d complete cases).",
                              st$n - st$n_comp, st$n, st$n, st$n_comp))
    }
    # Flag outlier rater whose mean pairwise AC1 is > 0.15 below panel average
    off_diag <- st$pair_ac1
    diag(off_diag) <- NA
    rater_means <- rowMeans(off_diag, na.rm = TRUE)
    panel_mean <- mean(rater_means, na.rm = TRUE)
    outliers <- names(rater_means)[(panel_mean - rater_means) > 0.12]
    if (length(outliers) > 0) {
      msgs <- c(msgs, sprintf("Outlier Rater Alert: %s exhibits noticeably lower pairwise agreement with the rest of the panel.", paste(outliers, collapse = ", ")))
    }
    if (length(msgs) == 0) return(NULL)
    div(class = "warn-banner", HTML(paste(msgs, collapse = "  |  ")))
  })
  output$top_card_multi <- renderUI({
    st <- stats_multi()
    req(st)
    div(class = "kpi-box",
        div(class = "kpi-title", sprintf("Multi-Rater Panel Reliability Summary (R = %d Raters, %d Categories)", st$R, st$q)),
        div(class = "kpi-grid",
            div(class = "kpi-item", div(class = "kpi-label", "Subjects (n)"), div(class = "kpi-val", st$n), div(class = "kpi-ci", sprintf("Complete: %d", st$n_comp))),
            div(class = "kpi-item", div(class = "kpi-label", "Mean Pairwise Agree"), div(class = "kpi-val", sprintf("%.1f%%", st$mean_pairwise_pct)), div(class = "kpi-ci", "Across All Pairs")),
            div(class = "kpi-item", div(class = "kpi-label", "Multi-Rater Gwet's AC1"), div(class = "kpi-val", sprintf("%.2f", st$ac1$est)), div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$ac1$low, st$ac1$high))),
            div(class = "kpi-item", div(class = "kpi-label", "Fleiss' Kappa (95% CI)"), div(class = "kpi-val", ifelse(is.na(st$fleiss$est), "N/A", sprintf("%.2f", st$fleiss$est))),
                div(class = "kpi-ci", ifelse(is.na(st$fleiss$est), "Need ≥3 Complete", sprintf("[%.2f, %.2f]", st$fleiss$low, st$fleiss$high))))
        )
    )
  })
  output$bottom_cards_multi <- renderUI({
    st <- stats_multi()
    req(st)
    fluidRow(
      column(6, div(class = "kpi-box",
                    div(class = "kpi-title", "Krippendorff's Alpha (Missing-Data Tolerant)"),
                    div(class = "kpi-grid",
                        div(class = "kpi-item", div(class = "kpi-label", "Krippendorff's α (Nominal)"), div(class = "kpi-val", sprintf("%.2f", st$kripp_nom))),
                        div(class = "kpi-item", div(class = "kpi-label", "Krippendorff's α (Ordinal)"), div(class = "kpi-val", sprintf("%.2f", st$kripp_ord)))
                    )
      )),
      column(6, div(class = "kpi-box",
                    div(class = "kpi-title", "Ordinal Multi-Rater Agreement"),
                    div(class = "kpi-grid",
                        div(class = "kpi-item", div(class = "kpi-label", "Gwet's AC2 Quadratic (95% CI)"), div(class = "kpi-val", sprintf("%.2f", st$ac2$est)),
                            div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$ac2$low, st$ac2$high)))
                    )
      ))
    )
  })
  output$multi_marginal_plot <- renderPlotly({
    st <- stats_multi()
    req(st)
    pal <- rep(c("#0072B2", "#009E73", "#E69F00", "#D55E00", "#CC79A7", "#56B4E9"), length.out = st$q)
    p <- plot_ly(type = "bar", orientation = "h")
    for (k in seq_len(st$q)) {
      p <- add_trace(p,
                     x = st$marg_mat[, k] * 100,
                     y = st$r_names,
                     name = st$cats[k],
                     marker = list(color = pal[k]),
                     hovertemplate = paste0("%{y}
", st$cats[k], ": %{x:.1f}%"))
    }
    p %>% layout(
      barmode = "stack",
      title = list(text = "Rater Category Proportions (Marginal Bias Check)", font = list(size = 13)),
      xaxis = list(title = "Percentage of Assigned Ratings (%)", range = c(0, 100)),
      yaxis = list(title = "", autorange = "reversed"),
      legend = list(orientation = "h", y = -0.28),
      margin = list(b = 75)
    )
  })
  output$multi_heatmap_plot <- renderPlotly({
    st <- stats_multi()
    req(st)
    z_mat <- round(st$pair_ac1, 2)
    plot_ly(
      x = st$r_names, y = st$r_names, z = z_mat,
      type = "heatmap", colorscale = "Teal", zmin = 0, zmax = 1,
      hovertemplate = "%{y} vs %{x}
Pairwise Gwet's AC1: %{z:.2f}"
    ) %>%
      add_annotations(
        x = rep(st$r_names, each = st$R),
        y = rep(st$r_names, times = st$R),
        text = sprintf("%.2f", as.vector(z_mat)),
        showarrow = FALSE, font = list(color = "#1f2d3d", size = 12, family = "Arial")
      ) %>%
      layout(
        title = list(text = "Pairwise Inter-Rater Agreement Matrix (Gwet's AC1)", font = list(size = 13)),
        xaxis = list(title = ""),
        yaxis = list(title = "", autorange = "reversed")
      )
  })
  
#  ----------------- SHARED EXPORTS & BATCH TABLE 1 -----------------
    
  output$download_plot_300dpi <- downloadHandler(
    filename = function() paste0("CatAgree_300DPI_", Sys.Date(), ".png"),
    content = function(file) {
      png(file, width = 7.5, height = 5.5, units = "in", res = 300)
      if (input$rater_mode == "two") {
        st <- stats_2(); req(st)
        q <- st$q; cats <- st$cats; col_p <- st$col_p; gap <- 0.015
        pal <- rep(c("#0072B2", "#009E73", "#E69F00", "#D55E00", "#CC79A7", "#56B4E9"), length.out = q)
        
        par(mar = c(5.8, 4.5, 3.0, 1.5))
        plot(NA, xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i",
             axes = FALSE, xlab = "", ylab = sprintf("Conditional Proportion of %s", input$r1_col),
             main = sprintf("2-Way Proportional Mosaic Plot (n = %d, AC1 = %.2f, κ = %.2f)", st$n, st$ac1$est, st$k_unw$est),
             cex.main = 1.05, cex.lab = 0.95)
        axis(2, at = seq(0, 1, 0.2), labels = paste0(seq(0, 100, 20), "%"), las = 1, cex.axis = 0.85)
        
        x_ticks <- numeric(q)
        curr_x <- 0
        for (j in 1:q) {
          w <- col_p[j] * (1 - gap * (q - 1))
          x0 <- curr_x; x1 <- curr_x + max(w, 0.005)
          x_ticks[j] <- (x0 + x1) / 2
          col_total <- st$col_n[j]
          curr_y <- 0
          for (i in 1:q) {
            cond_p <- if (col_total > 0) st$mat[i, j] / col_total else 1 / q
            h <- cond_p * (1 - gap * (q - 1))
            y0 <- curr_y; y1 <- curr_y + max(h, 0.005)
            is_diag <- (i == j)
            rgb_col <- col2rgb(pal[i])
            fill_col <- rgb(rgb_col[1], rgb_col[2], rgb_col[3], alpha = round(255 * ifelse(is_diag, 0.88, 0.45)), maxColorValue = 255)
            if (st$mat[i, j] > 0) {
              rect(x0, y0, x1, y1, col = fill_col,
                   border = ifelse(is_diag, "#1f2d3d", "#ffffff"),
                   lwd = ifelse(is_diag, 2.2, 0.8))
            }
            curr_y <- y1 + gap
          }
          curr_x <- x1 + gap
        }
        
        axis(1, at = x_ticks, labels = sprintf("%s\n(n=%d)", cats, st$col_n), tick = FALSE, line = 0.3, cex.axis = 0.82)
        mtext(sprintf("%s (Reference Marginal Width)", input$r2_col), side = 1, line = 2.7, cex = 0.95)
        legend("bottom", inset = c(0, -0.26), xpd = TRUE, horiz = TRUE, bty = "n",
               legend = paste0("R1: ", cats), fill = pal, border = "#34495e", cex = 0.8)
        
            } else {
        st <- stats_multi(); req(st)
        pal <- rep(c("#0072B2", "#009E73", "#E69F00", "#D55E00", "#CC79A7", "#56B4E9"), length.out = st$q)
        par(mfrow = c(1, 2), mar = c(6.6, 5.5, 3.0, 1.2))
        
        # Panel A: Rater Category Proportions (Top-to-Bottom Clinician_1..4)
        marg_rev <- t(st$marg_mat[rev(seq_len(st$R)), , drop = FALSE]) * 100
        barplot(marg_rev, beside = FALSE, horiz = TRUE, las = 1, col = pal,
                xlab = "Percentage of Assigned Ratings (%)",
                main = "A. Rater Category Proportions", cex.main = 1.0, cex.axis = 0.85, cex.names = 0.85)
        legend("bottom", inset = c(0, -0.34), xpd = TRUE, ncol = min(st$q, 2), bty = "n",
               legend = st$cats, fill = pal, border = "#34495e", cex = 0.78)
        
        # Panel B: Pairwise Inter-Rater Agreement Matrix (Matching Plotly Warm Coral-to-Crimson Scale)
        par(mar = c(6.6, 5.5, 3.0, 1.5))
        R <- st$R
        z_rev <- st$pair_ac1[rev(seq_len(R)), , drop = FALSE]
        warm_pal <- colorRampPalette(c("#e0e0e0", "#f4a582", "#d6604d", "#b2182b"))(100)
        image(1:R, 1:R, t(z_rev), zlim = c(0, 1), col = warm_pal, axes = FALSE,
              xlab = "", ylab = "", main = "B. Pairwise Gwet's AC1 Matrix", cex.main = 1.0)
        axis(1, at = 1:R, labels = st$r_names, las = 2, tick = FALSE, cex.axis = 0.82)
        axis(2, at = 1:R, labels = rev(st$r_names), las = 1, tick = FALSE, cex.axis = 0.82)
        for (r in 1:R) {
          for (c in 1:R) {
            text(c, r, sprintf("%.2f", z_rev[r, c]), cex = 0.85, font = 2,
                 col = ifelse(z_rev[r, c] > 0.75, "white", "#1f2d3d"))
          }
        }
        box(col = "#34495e")
      }
      dev.off()
    }
  )
  
  output$batch_group_ui <- renderUI({
    mods <- moderator_cols()
    selectInput("batch_cat_col", "Select Subgroup Variable for Side-by-Side Table 1:", choices = mods$cat)
  })
  
    batch_table_df <- reactive({
    df <- raw_data()
    req(input$batch_cat_col, input$batch_cat_col %in% names(df))
    if (input$rater_mode == "two") {
      req(input$r1_col, input$r2_col, all(c(input$r1_col, input$r2_col) %in% names(df)))
      format_row <- function(label, sub_df) {
        st <- compute_cat_stats(sub_df[[input$r1_col]], sub_df[[input$r2_col]])
        if (is.null(st)) return(NULL)
        data.frame(
          Cohort_Subgroup = label, n = st$n,
          Exact_Pct = sprintf("%.1f%%", st$exact_pct),
          Adj_Pct = sprintf("%.1f%%", st$adj_pct),
          Gwet_AC1_95CI = sprintf("%.2f [%.2f, %.2f]", st$ac1$est, st$ac1$low, st$ac1$high),
          Kappa_Unw_95CI = sprintf("%.2f [%.2f, %.2f]", st$k_unw$est, st$k_unw$low, st$k_unw$high),
          Kappa_Quad_95CI = sprintf("%.2f [%.2f, %.2f]", st$k_quad$est, st$k_quad$low, st$k_quad$high),
          AC2_Quad_95CI = sprintf("%.2f [%.2f, %.2f]", st$ac2_quad$est, st$ac2_quad$low, st$ac2_quad$high),
          Bowker_P = ifelse(is.na(st$bowker_p), "N/A", sprintf("%.4f", st$bowker_p)),
          stringsAsFactors = FALSE
        )
      }
    } else {
      req(length(input$multi_cols) >= 3, all(input$multi_cols %in% names(df)))
      format_row <- function(label, sub_df) {
        st <- compute_multirater_stats(sub_df[, input$multi_cols, drop = FALSE])
        if (is.null(st)) return(NULL)
        data.frame(
          Cohort_Subgroup = label, n = st$n, Complete_n = st$n_comp,
          Pairwise_Pct = sprintf("%.1f%%", st$mean_pairwise_pct),
          Gwet_AC1_95CI = sprintf("%.2f [%.2f, %.2f]", st$ac1$est, st$ac1$low, st$ac1$high),
          Fleiss_Kappa_95CI = ifelse(is.na(st$fleiss$est), "N/A", sprintf("%.2f [%.2f, %.2f]", st$fleiss$est, st$fleiss$low, st$fleiss$high)),
          Gwet_AC2_95CI = sprintf("%.2f [%.2f, %.2f]", st$ac2$est, st$ac2$low, st$ac2$high),
          Kripp_Alpha_Nom = sprintf("%.2f", st$kripp_nom),
          Kripp_Alpha_Ord = sprintf("%.2f", st$kripp_ord),
          stringsAsFactors = FALSE
        )
      }
    }
    rows <- list(format_row("Overall Sample", df))
    lvls <- sort(unique(as.character(df[[input$batch_cat_col]])))
    for (lv in lvls) {
      sub_d <- df[as.character(df[[input$batch_cat_col]]) == lv, , drop = FALSE]
      rows[[length(rows) + 1]] <- format_row(paste0(input$batch_cat_col, ": ", lv), sub_d)
    }
    do.call(rbind, rows)
  })
  
  output$batch_table <- renderTable({ batch_table_df() }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  output$download_batch_table <- downloadHandler(
    filename = function() paste0("CatAgree_Table1_Subgroups_", Sys.Date(), ".csv"),
    content = function(file) write.csv(batch_table_df(), file, row.names = FALSE)
  )
  
  output$download_summary <- downloadHandler(
    filename = function() paste0("CatAgree_Summary_", Sys.Date(), ".csv"),
    content = function(file) {
      if (input$rater_mode == "two") {
        st <- stats_2(); req(st)
        out_df <- data.frame(
          Mode = "2-Rater", n = st$n, Categories = st$q,
          Exact_Agree_Pct = round(st$exact_pct, 2), Adjacent_Agree_Pct = round(st$adj_pct, 2),
          Gwet_AC1 = round(st$ac1$est, 3), AC1_Low = round(st$ac1$low, 3), AC1_High = round(st$ac1$high, 3),
          Kappa_Unw = round(st$k_unw$est, 3), Kappa_Low = round(st$k_unw$low, 3), Kappa_High = round(st$k_unw$high, 3),
          Kappa_Lin = round(st$k_lin$est, 3), Kappa_Quad = round(st$k_quad$est, 3),
          Gwet_AC2_Quad = round(st$ac2_quad$est, 3), Bowker_Chi2 = round(st$bowker_stat, 3), Bowker_P = round(st$bowker_p, 4)
        )
      } else {
        st <- stats_multi(); req(st)
        out_df <- data.frame(
          Mode = "Multi-Rater", n = st$n, Complete_n = st$n_comp, Raters = st$R, Categories = st$q,
          Mean_Pairwise_Pct = round(st$mean_pairwise_pct, 2),
          Gwet_AC1 = round(st$ac1$est, 3), AC1_Low = round(st$ac1$low, 3), AC1_High = round(st$ac1$high, 3),
          Fleiss_Kappa = round(st$fleiss$est, 3), Fleiss_Low = round(st$fleiss$low, 3), Fleiss_High = round(st$fleiss$high, 3),
          Gwet_AC2_Quad = round(st$ac2$est, 3), AC2_Low = round(st$ac2$low, 3), AC2_High = round(st$ac2$high, 3),
          Krippendorff_Alpha_Nom = round(st$kripp_nom, 3), Krippendorff_Alpha_Ord = round(st$kripp_ord, 3)
        )
      }
      write.csv(out_df, file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
