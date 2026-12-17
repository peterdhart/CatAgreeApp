library(shiny)
library(plotly)

# ==============================================================================
# 1. BUILT-IN DATASETS (Base R Generators)
# ==============================================================================

# Dataset A: Ordinal 4-Category Severity Staging (N = 400)
generate_ordinal_agree_data <- function() {
  set.seed(2026)
  n <- 400
  subject_id <- sprintf("SUBJ_%03d", 1:n)
  
  shift_work <- sample(c("Day Shift", "Night/Rotating"), n, replace = TRUE, prob = c(0.80, 0.20))
  sleep_qual <- sample(c("Good", "Fair", "Poor"), n, replace = TRUE, prob = c(0.40, 0.38, 0.22))
  gender <- sample(c("Female", "Male"), n, replace = TRUE, prob = c(0.55, 0.45))
  age <- round(runif(n, 22, 65))
  pain_score <- round(pmin(10, pmax(0, rnorm(n, 3.4, 2.5))))
  
  # True latent severity (continuous)
  latent <- rnorm(n, 0, 1)
  cuts <- c(-Inf, -0.6, 0.3, 1.1, Inf)
  labels <- c("1: Minimal", "2: Mild", "3: Moderate", "4: Severe")
  
  gold_num <- as.integer(cut(latent + rnorm(n, 0, 0.35), breaks = cuts))
  
  # Night shift and poor sleep introduce upward rater shift (+0.55 SD)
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

# Dataset B: Kappa Paradox & Asymmetric Drift Showcase (3x3, N = 360)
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
      # 90% true Low prevalence -> ~92% agreement, low Kappa, high Gwet's AC1
      true_c <- sample(1:3, 1, prob = c(0.90, 0.07, 0.03))
      r2[i] <- labels[true_c]
      r1[i] <- labels[ifelse(runif(1) < 0.92, true_c, sample(setdiff(1:3, true_c), 1))]
    } else {
      # Systematic upward misclassification (Low -> Moderate, Moderate -> High)
      true_c <- sample(1:3, 1, prob = c(0.45, 0.35, 0.20))
      r2[i] <- labels[true_c]
      if (runif(1) < 0.65) {
        r1[i] <- labels[true_c]
      } else {
        r1[i] <- labels[min(3, true_c + 1)]
      }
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

# ==============================================================================
# 2. BASE R CATEGORICAL AGREEMENT & SYMMETRY MATH ENGINE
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
  
  # q x q Contingency table: rows = Rater 1, cols = Rater 2 (Reference)
  mat <- as.matrix(table(f1, f2))
  p_mat <- mat / n
  
  row_p <- rowSums(p_mat)
  col_p <- colSums(p_mat)
  
  # Weight matrices: Unweighted, Linear, Quadratic
  idx <- seq_len(q)
  dist_mat <- abs(outer(idx, idx, "-"))
  w_unw <- diag(1, q)
  w_lin <- 1 - dist_mat / (q - 1)
  w_quad <- 1 - (dist_mat^2) / ((q - 1)^2)
  
  # Helper for Weighted Kappa & Fleiss/Cohen Asymptotic SE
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
    list(
      est = kap,
      low = max(-1, kap - 1.96 * se_kap),
      high = min(1, kap + 1.96 * se_kap)
    )
  }
  
  k_unw <- calc_kappa(w_unw)
  k_lin <- calc_kappa(w_lin)
  k_quad <- calc_kappa(w_quad)
  
  # Helper for Gwet's AC1 (Unweighted) & AC2 (Weighted) + Gwet (2014) SE
  calc_gwet <- function(W) {
    po <- sum(W * p_mat)
    pi_k <- (row_p + col_p) / 2
    sum_w <- sum(W)
    pe <- (sum_w / (q * (q - 1))) * sum(pi_k * (1 - pi_k))
    if (abs(1 - pe) < 1e-10) return(list(est = 1, low = 1, high = 1))
    ac <- (po - pe) / (1 - pe)
    
    # Gwet (2014) delta-method variance approximation
    w_bar_k <- (rowSums(W) + colSums(W)) / (2 * q)
    # Subject-level agreement vector
    subj_w <- W[cbind(as.integer(f1), as.integer(f2))]
    subj_pi <- (pi_k[as.integer(f1)] + pi_k[as.integer(f2)]) / 2
    
    # Simplified consistent variance estimator (Gwet 2014 Eq. 5.3)
    var_ac <- ((1 - ac)^2 * var(subj_w) +
                 ((sum_w / (q - 1))^2) * ((1 - po)^2) * var(1 - 2 * subj_pi)) /
      (n * ((1 - pe)^2))
    se_ac <- sqrt(max(1e-10, var_ac))
    list(
      est = ac,
      low = max(-1, ac - 1.96 * se_ac),
      high = min(1, ac + 1.96 * se_ac)
    )
  }
  
  ac1 <- calc_gwet(w_unw)
  ac2_quad <- calc_gwet(w_quad)
  
  # Exact & Adjacent (+/- 1 category) Agreement %
  exact_pct <- sum(diag(p_mat)) * 100
  adj_pct <- sum(p_mat[dist_mat <= 1]) * 100
  
  # McNemar-Bowker Test of Symmetry (Tests off-diagonal directional bias)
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
  
  # Bangdiwala's Observer Agreement B-Statistic (Exact & Weighted)
  row_n <- rowSums(mat)
  col_n <- colSums(mat)
  denom_b <- sum(row_n * col_n)
  b_exact <- if (denom_b > 0) sum(diag(mat)^2) / denom_b else NA_real_
  
  # Weighted Bangdiwala B_w (includes off-diagonal partial credit)
  num_bw <- 0
  for (i in 1:q) {
    part_sum <- 0
    for (j in 1:q) {
      part_sum <- part_sum + w_quad[i, j] * mat[i, j]
    }
    num_bw <- num_bw + mat[i, i] * part_sum
  }
  b_weighted <- if (denom_b > 0) num_bw / denom_b else NA_real_
  
  # Expected counts & Pearson residuals for Mosaic tooltip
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
      h3("Interactive Categorical Agreement & 2-Way Mosaic Analyzer (CatAgreeApp)"),
      p("Subgroup Misclassification Diagnostics, Gwet's AC1/AC2, Weighted Kappa & Symmetry Testing")
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Data Source", style = "margin-top:0; font-size:15px; font-weight:700;"),
      radioButtons("data_source", NULL,
                   choices = c("Built-in: Ordinal Clinical Staging (4x4)" = "ordinal",
                               "Built-in: Kappa Paradox & Drift Demo (3x3)" = "paradox",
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
      downloadButton("download_mosaic_300dpi", "Download 300-DPI Mosaic (PNG)", class = "btn-info btn-sm btn-block"),
      br(),
      downloadButton("download_summary", "Download Active Summary (CSV)", class = "btn-primary btn-sm btn-block")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel("Interactive 2-Way Mosaic Plot",
                 br(),
                 uiOutput("diagnostic_banner"),
                 
                 # Top Card: Agreement, Gwet's AC1 & Bowker Symmetry
                 uiOutput("top_agreement_card"),
                 
                 # Centerpiece: Interactive Plotly 2-Way Mosaic Plot
                 div(
                   style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 10px; margin-bottom: 12px;",
                   plotlyOutput("mosaic_plot", height = "480px")
                 ),
                 
                 # Bottom Cards: Chance-Corrected & Ordinal Weighted Reliability
                 uiOutput("bottom_reliability_cards")
        ),
        
        tabPanel("Bangdiwala Agreement Chart & Matrix",
                 br(),
                 fluidRow(
                   column(7,
                          div(style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 10px;",
                              plotlyOutput("bangdiwala_plot", height = "440px")
                          )
                   ),
                   column(5,
                          div(class = "kpi-box",
                              div(class = "kpi-title", "Contingency Matrix (Rows = Rater 1, Cols = Reference)"),
                              div(style = "overflow-x: auto;", tableOutput("contingency_table")),
                              p("Diagonal counts represent exact agreement. Off-diagonal asymmetry indicates systematic rater shift.",
                                style = "font-size: 11px; color: #6c7a89; margin-top: 8px; margin-bottom: 0;")
                          )
                   )
                 )
        ),
        
        tabPanel("Batch Subgroup Table (Table 1)",
                 br(),
                 div(class = "kpi-box",
                     fluidRow(
                       column(6, uiOutput("batch_group_ui")),
                       column(6, div(style = "padding-top: 24px; text-align: right;",
                                     downloadButton("download_batch_table", "Export Table 1 (CSV)", class = "btn-success btn-sm")))
                     ),
                     p("Compares agreement, Gwet's AC1/AC2, Weighted Kappa, and Bowker symmetry across all levels of a subgroup.",
                       style = "font-size: 12px; color: #6c7a89; margin-bottom: 0;")
                 ),
                 div(
                   style = "background: #ffffff; border: 1px solid #d9e1e8; border-radius: 6px; padding: 12px; overflow-x: auto;",
                   tableOutput("batch_table")
                 )
        )
      )
    )
  ),
  
      div(
    style = "margin-top: 18px; padding: 12px 16px; background: #ffffff; border-top: 2px solid #d9e1e8; font-size: 11.5px; color: #52606d; border-radius: 0 0 6px 6px;",
    HTML(paste0(
      "<b>Data Privacy:</b> Uploaded CSV files are processed strictly in temporary session RAM and are never saved or logged. ",
      "For sensitive clinical datasets, run locally in RStudio via <code>shiny::runGitHub(\"CatAgreeApp\", \"peterdhart\")</code>.<br>",
      "<b>Suggested Citation:</b> Hart, P. D. (2026). <i>CatAgreeApp: Interactive Categorical Agreement &amp; 2-Way Mosaic Analyzer</i> (v1.0.0). Zenodo. ",
      "<a href='https://doi.org' target='_blank'>10.5281/zenodo.25348445</a> | ",
      "Companion Continuous Tool (<code>LoAapp</code>): <a href='https://doi.org' target='_blank'>10.5281/zenodo.25342567</a>"
    ))
  )
)

# ==============================================================================
# 4. SERVER LOGIC
# ==============================================================================

server <- function(input, output, session) {
  
  raw_data <- reactive({
    if (input$data_source == "ordinal") {
      generate_ordinal_agree_data()
    } else if (input$data_source == "paradox") {
      generate_paradox_data()
    } else {
      req(input$csv_file)
      read.csv(input$csv_file$datapath, stringsAsFactors = FALSE)
    }
  })
  
  output$var_mapping_ui <- renderUI({
    df <- raw_data()
    cols <- names(df)
    cat_like <- cols[sapply(df, function(x) is.character(x) || is.factor(x) || length(unique(x)) <= 10)]
    if (length(cat_like) < 2) cat_like <- cols
    
    def_r1 <- if ("EMA_Stage" %in% cat_like) "EMA_Stage" else if ("Rater_1" %in% cat_like) "Rater_1" else cat_like[1]
    def_r2 <- if ("Clinician_Gold" %in% cat_like) "Clinician_Gold" else if ("Rater_2_Ref" %in% cat_like) "Rater_2_Ref" else cat_like[min(2, length(cat_like))]
    
    tagList(
      selectInput("r1_col", "Rater 1 / Test Method (Rows):", choices = cat_like, selected = def_r1),
      selectInput("r2_col", "Rater 2 / Reference (Columns):", choices = cat_like, selected = def_r2)
    )
  })
  
  moderator_cols <- reactive({
    df <- raw_data()
    req(input$r1_col, input$r2_col)
    id_like <- grep("id$", names(df), ignore.case = TRUE, value = TRUE)
    exclude <- unique(c(input$r1_col, input$r2_col, id_like))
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
  
  stats_res <- reactive({
    df <- filtered_data()
    req(input$r1_col, input$r2_col)
    compute_cat_stats(df[[input$r1_col]], df[[input$r2_col]])
  })
  
  # Automated Guardrail Banner: Asymmetric Bias & Kappa Paradox Detection
  output$diagnostic_banner <- renderUI({
    st <- stats_res()
    if (is.null(st)) {
      return(div(class = "warn-banner", "Fewer than 3 valid cases or fewer than 2 active categories. Widen filters to compute agreement."))
    }
    msgs <- c()
    if (st$n < 25) msgs <- c(msgs, sprintf("Small Subgroup Warning (n = %d < 25): Asymptotic CIs are wide.", st$n))
    if (!is.na(st$bowker_p) && st$bowker_p < 0.05) {
      msgs <- c(msgs, sprintf("Directional Rater Shift Detected: Bowker Symmetry χ² = %.2f (p = %.4f).", st$bowker_stat, st$bowker_p))
    }
    if (st$exact_pct >= 80 && (st$ac1$est - st$k_unw$est) >= 0.25) {
      msgs <- c(msgs, sprintf("Prevalence Paradox Alert: High agreement (%.1f%%) but low Kappa (%.2f) due to skewed marginals — rely on Gwet's AC1 (%.2f).",
                              st$exact_pct, st$k_unw$est, st$ac1$est))
    }
    if (length(msgs) == 0) return(NULL)
    div(class = "warn-banner", HTML(paste(msgs, collapse = " &nbsp;|&nbsp; ")))
  })
  
  # Top Card: Overall Agreement, Gwet's AC1 & Symmetry Test
  output$top_agreement_card <- renderUI({
    st <- stats_res()
    req(st)
    
    p_txt <- if (is.na(st$bowker_p)) "N/A" else sprintf("p = %.4f", st$bowker_p)
    
    div(class = "kpi-box",
        div(class = "kpi-title", "Categorical Agreement, Prevalence-Adjusted AC1 & Symmetry Summary"),
        div(class = "kpi-grid",
            div(class = "kpi-item",
                div(class = "kpi-label", "Sample (n)"),
                div(class = "kpi-val", st$n),
                div(class = "kpi-ci", sprintf("%d x %d Table", st$q, st$q))),
            div(class = "kpi-item",
                div(class = "kpi-label", "Exact Agreement"),
                div(class = "kpi-val", sprintf("%.1f%%", st$exact_pct)),
                div(class = "kpi-ci", sprintf("Adjacent (±1): %.1f%%", st$adj_pct))),
            div(class = "kpi-item",
                div(class = "kpi-label", "Gwet's AC1 (95% CI)"),
                div(class = "kpi-val", sprintf("%.2f", st$ac1$est)),
                div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$ac1$low, st$ac1$high))),
            div(class = "kpi-item",
                div(class = "kpi-label", "Bangdiwala B (Exact)"),
                div(class = "kpi-val", sprintf("%.2f", st$b_exact)),
                div(class = "kpi-ci", sprintf("Weighted Bw: %.2f", st$b_weighted))),
            div(class = "kpi-item",
                div(class = "kpi-label", "Bowker Symmetry χ²"),
                div(class = "kpi-val", sprintf("%.2f", st$bowker_stat)),
                div(class = "kpi-ci", p_txt))
        )
    )
  })
  
  # Bottom Cards: Cohen's Kappa & Ordinal Weighted Reliability
  output$bottom_reliability_cards <- renderUI({
    st <- stats_res()
    req(st)
    
    fluidRow(
      column(6,
             div(class = "kpi-box",
                 div(class = "kpi-title", "Nominal & Linear Chance-Corrected Reliability"),
                 div(class = "kpi-grid",
                     div(class = "kpi-item",
                         div(class = "kpi-label", "Unweighted κ (95% CI)"),
                         div(class = "kpi-val", sprintf("%.2f", st$k_unw$est)),
                         div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$k_unw$low, st$k_unw$high))),
                     div(class = "kpi-item",
                         div(class = "kpi-label", "Linear κ_w (95% CI)"),
                         div(class = "kpi-val", sprintf("%.2f", st$k_lin$est)),
                         div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$k_lin$low, st$k_lin$high)))
                 )
             )
      ),
      column(6,
             div(class = "kpi-box",
                 div(class = "kpi-title", "Quadratic Ordinal Reliability (Disagreement Penalized)"),
                 div(class = "kpi-grid",
                     div(class = "kpi-item",
                         div(class = "kpi-label", "Quadratic κ_qw (95% CI)"),
                         div(class = "kpi-val", sprintf("%.2f", st$k_quad$est)),
                         div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$k_quad$low, st$k_quad$high))),
                     div(class = "kpi-item",
                         div(class = "kpi-label", "Gwet's AC2 Quad (95% CI)"),
                         div(class = "kpi-val", sprintf("%.2f", st$ac2_quad$est)),
                         div(class = "kpi-ci", sprintf("[%.2f, %.2f]", st$ac2_quad$low, st$ac2_quad$high)))
                 )
             )
      )
    )
  })
  
  # Interactive 2-Way Proportional Mosaic Plot
  output$mosaic_plot <- renderPlotly({
    st <- stats_res()
    req(st)
    
    q <- st$q
    cats <- st$cats
    col_p <- st$col_p
    gap <- 0.015
    
    shapes <- list()
    hover_x <- numeric(0)
    hover_y <- numeric(0)
    hover_txt <- character(0)
    x_ticks <- numeric(q)
    
    pal <- c("#0072B2", "#009E73", "#E69F00", "#D55E00", "#CC79A7", "#56B4E9")
    pal <- rep(pal, length.out = q)
    
    curr_x <- 0
    for (j in 1:q) {
      w <- col_p[j] * (1 - gap * (q - 1))
      x0 <- curr_x
      x1 <- curr_x + max(w, 0.005)
      x_ticks[j] <- (x0 + x1) / 2
      
      col_total <- st$col_n[j]
      curr_y <- 0
      
      for (i in 1:q) {
        cond_p <- if (col_total > 0) st$mat[i, j] / col_total else 1 / q
        h <- cond_p * (1 - gap * (q - 1))
        y0 <- curr_y
        y1 <- curr_y + max(h, 0.005)
        
        is_diag <- (i == j)
        border_col <- if (is_diag) "#1f2d3d" else "#ffffff"
        border_w <- if (is_diag) 2.2 else 1
        alpha_val <- if (is_diag) 0.88 else 0.45
        
        rgb_col <- col2rgb(pal[i])
        fill_rgba <- sprintf("rgba(%d,%d,%d,%.2f)", rgb_col[1], rgb_col[2], rgb_col[3], alpha_val)
        
        shapes[[length(shapes) + 1]] <- list(
          type = "rect", x0 = x0, x1 = x1, y0 = y0, y1 = y1,
          fillcolor = fill_rgba,
          line = list(color = border_col, width = border_w)
        )
        
        if (st$mat[i, j] > 0) {
          hover_x <- c(hover_x, (x0 + x1) / 2)
          hover_y <- c(hover_y, (y0 + y1) / 2)
          status_lbl <- if (is_diag) "EXACT AGREEMENT" else if (abs(i - j) == 1) "Adjacent (±1)" else "Off-Diagonal Disagreement"
          hover_txt <- c(hover_txt, sprintf(
            "<b>%s</b><br><b>%s (Rater 1):</b> %s<br><b>%s (Ref):</b> %s<br><b>Count (n):</b> %d (%.1f%% of Total)<br><b>Col Conditional %%:</b> %.1f%%<br><b>Expected n:</b> %.1f | <b>Pearson Resid:</b> %+.2f",
            status_lbl, input$r1_col, cats[i], input$r2_col, cats[j],
            st$mat[i, j], st$p_mat[i, j] * 100, cond_p * 100, st$exp_mat[i, j], st$resid_mat[i, j]
          ))
        }
        curr_y <- y1 + gap
      }
      curr_x <- x1 + gap
    }
    
    p <- plot_ly(
      x = hover_x, y = hover_y, type = "scatter", mode = "markers",
      marker = list(size = 14, opacity = 0),
      text = hover_txt, hoverinfo = "text", showlegend = FALSE
    )
    
    for (i in 1:q) {
      p <- add_trace(p, x = -1, y = -1, type = "scatter", mode = "markers",
                     marker = list(size = 10, color = pal[i], symbol = "square"),
                     name = paste0("R1: ", cats[i]), hoverinfo = "none", showlegend = TRUE)
    }
    
    p %>% layout(
      title = list(text = "2-Way Proportional Mosaic Plot (Bold Borders = Exact Diagonal Agreement)", font = list(size = 13)),
      xaxis = list(
        title = paste0(input$r2_col, " (Reference Marginal Width)"),
        range = c(0, 1), tickvals = x_ticks,
        ticktext = sprintf("%s<br>(n=%d)", cats, st$col_n),
        zeroline = FALSE, showgrid = FALSE
      ),
      yaxis = list(
        title = paste0("Conditional Proportion of ", input$r1_col),
        range = c(0, 1), tickformat = ".0%",
        zeroline = FALSE, showgrid = FALSE
      ),
      shapes = shapes,
      legend = list(orientation = "h", y = -0.22)
    )
  })
  
  # Bangdiwala's Observer Agreement Chart (Tab 2)
  output$bangdiwala_plot <- renderPlotly({
    st <- stats_res()
    req(st)
    
    q <- st$q
    n <- st$n
    mat <- st$mat
    row_n <- st$row_n
    col_n <- st$col_n
    
    shapes <- list()
    cum_x <- 0
    cum_y <- 0
    
    for (i in 1:q) {
      shapes[[length(shapes) + 1]] <- list(
        type = "rect",
        x0 = cum_x, x1 = cum_x + col_n[i],
        y0 = cum_y, y1 = cum_y + row_n[i],
        fillcolor = "rgba(236, 240, 241, 0.5)",
        line = list(color = "#34495e", width = 1.5)
      )
      diag_n <- mat[i, i]
      offset_x <- sum(mat[i, seq_len(i - 1)])
      offset_y <- sum(mat[seq_len(i - 1), i])
      shapes[[length(shapes) + 1]] <- list(
        type = "rect",
        x0 = cum_x + offset_x, x1 = cum_x + offset_x + diag_n,
        y0 = cum_y + offset_y, y1 = cum_y + offset_y + diag_n,
        fillcolor = "rgba(22, 160, 133, 0.85)",
        line = list(color = "#0e6251", width = 1.5)
      )
      cum_x <- cum_x + col_n[i]
      cum_y <- cum_y + row_n[i]
    }
    
    plot_ly(x = c(0, n), y = c(0, n), type = "scatter", mode = "lines",
            line = list(color = "#95a5a6", dash = "dash", width = 1),
            name = "45° Line of Symmetry", hoverinfo = "none") %>%
      layout(
        title = list(text = sprintf("Bangdiwala Observer Agreement Chart (B = %.2f)", st$b_exact), font = list(size = 13)),
        xaxis = list(title = paste0(input$r2_col, " (Cumulative n)"), range = c(0, n), zeroline = FALSE),
        yaxis = list(title = paste0(input$r1_col, " (Cumulative n)"), range = c(0, n), zeroline = FALSE),
        shapes = shapes,
        showlegend = FALSE
      )
  })
  
  output$contingency_table <- renderTable({
    st <- stats_res()
    req(st)
    df_mat <- as.data.frame.matrix(st$mat)
    df_mat$Row_Total <- rowSums(st$mat)
    df_mat <- cbind(Rater_1 = rownames(df_mat), df_mat)
    df_mat
  }, striped = TRUE, bordered = TRUE, digits = 0)
  
  # 300-DPI Static Mosaic PNG Export
  output$download_mosaic_300dpi <- downloadHandler(
    filename = function() paste0("MosaicAgreement_300DPI_", Sys.Date(), ".png"),
    content = function(file) {
      st <- stats_res()
      req(st)
      png(file, width = 7.5, height = 5.5, units = "in", res = 300)
      par(mar = c(4.5, 4.5, 3, 1.5))
      mosaicplot(t(st$mat),
                 main = sprintf("2-Way Categorical Agreement Mosaic (n = %d, AC1 = %.2f, κ = %.2f)",
                                st$n, st$ac1$est, st$k_unw$est),
                 xlab = input$r2_col, ylab = input$r1_col,
                 color = c("#0072B2", "#009E73", "#E69F00", "#D55E00", "#CC79A7")[seq_len(st$q)],
                 las = 1)
      dev.off()
    }
  )
  
  # Batch Subgroup Comparison Table (Table 1)
  output$batch_group_ui <- renderUI({
    mods <- moderator_cols()
    selectInput("batch_cat_col", "Select Subgroup Variable for Side-by-Side Table 1:", choices = mods$cat)
  })
  
  batch_table_df <- reactive({
    df <- raw_data()
    req(input$r1_col, input$r2_col, input$batch_cat_col)
    
    format_row <- function(label, sub_df) {
      st <- compute_cat_stats(sub_df[[input$r1_col]], sub_df[[input$r2_col]])
      if (is.null(st)) return(NULL)
      data.frame(
        Cohort_Subgroup = label,
        n = st$n,
        Exact_Pct = sprintf("%.1f%%", st$exact_pct),
        Adj_Pct = sprintf("%.1f%%", st$adj_pct),
        Gwet_AC1_95CI = sprintf("%.2f [%.2f, %.2f]", st$ac1$est, st$ac1$low, st$ac1$high),
        Kappa_Unw_95CI = sprintf("%.2f [%.2f, %.2f]", st$k_unw$est, st$k_unw$low, st$k_unw$high),
        Kappa_Quad_95CI = sprintf("%.2f [%.2f, %.2f]", st$k_quad$est, st$k_quad$low, st$k_quad$high),
        AC2_Quad_95CI = sprintf("%.2f [%.2f, %.2f]", st$ac2_quad$est, st$ac2_quad$low, st$ac2_quad$high),
        Bangdiwala_B = sprintf("%.2f", st$b_exact),
        Bowker_P = ifelse(is.na(st$bowker_p), "N/A", sprintf("%.4f", st$bowker_p)),
        stringsAsFactors = FALSE
      )
    }
    
    rows <- list(format_row("Overall Sample", df))
    lvls <- sort(unique(as.character(df[[input$batch_cat_col]])))
    for (lv in lvls) {
      sub_d <- df[as.character(df[[input$batch_cat_col]]) == lv, , drop = FALSE]
      rows[[length(rows) + 1]] <- format_row(paste0(input$batch_cat_col, ": ", lv), sub_d)
    }
    do.call(rbind, rows)
  })
  
  output$batch_table <- renderTable({
    batch_table_df()
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  output$download_batch_table <- downloadHandler(
    filename = function() paste0("CatAgree_Table1_Subgroups_", Sys.Date(), ".csv"),
    content = function(file) write.csv(batch_table_df(), file, row.names = FALSE)
  )
  
  output$download_summary <- downloadHandler(
    filename = function() paste0("CatAgree_Summary_", Sys.Date(), ".csv"),
    content = function(file) {
      st <- stats_res()
      req(st)
      out_df <- data.frame(
        n = st$n, Categories = st$q,
        Exact_Agree_Pct = round(st$exact_pct, 2),
        Adjacent_Agree_Pct = round(st$adj_pct, 2),
        Gwet_AC1 = round(st$ac1$est, 3), AC1_Low = round(st$ac1$low, 3), AC1_High = round(st$ac1$high, 3),
        Kappa_Unw = round(st$k_unw$est, 3), Kappa_Low = round(st$k_unw$low, 3), Kappa_High = round(st$k_unw$high, 3),
        Kappa_Lin = round(st$k_lin$est, 3), Kappa_Lin_Low = round(st$k_lin$low, 3), Kappa_Lin_High = round(st$k_lin$high, 3),
        Kappa_Quad = round(st$k_quad$est, 3), Kappa_Quad_Low = round(st$k_quad$low, 3), Kappa_Quad_High = round(st$k_quad$high, 3),
        Gwet_AC2_Quad = round(st$ac2_quad$est, 3), AC2_Low = round(st$ac2_quad$low, 3), AC2_High = round(st$ac2_quad$high, 3),
        Bangdiwala_B = round(st$b_exact, 3), Bangdiwala_Bw = round(st$b_weighted, 3),
        Bowker_Chi2 = round(st$bowker_stat, 3), Bowker_DF = st$bowker_df, Bowker_P = round(st$bowker_p, 4)
      )
      write.csv(out_df, file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)


