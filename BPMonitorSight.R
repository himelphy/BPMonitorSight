# ==============================================================================
# BPMonitorSight: Clinical Accuracy Validator for Automated BP Monitors
# Standard: AAMI/ESH/ISO 81060-2:2018 + Amd 1:2020 + Amd 2:2024
# License: MIT / Open-Source Academic Research Tool
# Prepared By: Dr. Himel Mondal
# Department of Physiology, All India Institute of Medical Sciences (AIIMS)
# Deoghar, Jharkhand, India. Email: himel.physiology@aiimsdeoghar.edu.in
# ==============================================================================

required_packages <- c("shiny", "bslib", "openxlsx", "ggplot2", "dplyr", "tidyr", "DT")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
  }
  library(pkg, character.only = TRUE)
}

# ==============================================================================
# ISO 81060-2:2018 / Amd 2:2024 Dynamic Criterion 2 Calculation Engine
# ==============================================================================
# Evaluates the maximum permissible standard deviation (S_max) of subject-level
# mean BP differences (Test - Reference) for sample size n >= 85 and mean bias
# |x_bar| <= 5.0 mmHg:
#   S_max = sqrt((10^2 - x_bar^2) / K_n)
#   K_n   = (z_0.925 + z_0.95 / sqrt(2 * (n - 1)))^2
# For n = 85 and |x_bar| = 0.0 mmHg, S_max = 6.95 mmHg; as n increases
# above 85, K_n decreases smoothly so larger cohorts are properly accommodated.

calculate_crit2_max_sd <- function(bias, n) {
  abs_bias <- abs(bias)
  if (is.na(abs_bias) || is.na(n) || n < 2 || abs_bias > 5.0) {
    return(0.00)
  }
  
  df_val <- n - 1
  z_cov <- qnorm(0.925)
  z_conf <- qnorm(0.95)
  k_factor <- (z_cov + z_conf / sqrt(2 * df_val))^2
  
  s_max <- sqrt(max(0, 100.0 - abs_bias^2) / k_factor)
  return(round(s_max, 2))
}

# Synthetic demonstration generator (seed 101; non-clinical simulated data only)
generate_example_template <- function(n_subjects = 85) {
  set.seed(101)
  df_list <- vector("list", n_subjects)
  for (i in 1:n_subjects) {
    base_s <- round(rnorm(1, 126, 22))
    base_d <- round(rnorm(1, 80, 14))
    
    r_s <- base_s + round(rnorm(5, 0, 2))
    r_d <- base_d + round(rnorm(5, 0, 2))
    
    t_s <- r_s[1:4] + round(rnorm(4, 1.1, 3.6))
    t_d <- r_d[1:4] + round(rnorm(4, -0.6, 3.3))
    
    df_list[[i]] <- data.frame(
      Subject_ID = i,
      Gender = sample(c("M", "F"), 1, prob = c(0.52, 0.48)),
      Arm_Circumference_cm = round(rnorm(1, 32.0, 4.5), 1),
      R0_SBP = r_s[1], T0_SBP = t_s[1],
      R1_SBP = r_s[2], T1_SBP = t_s[2],
      R2_SBP = r_s[3], T2_SBP = t_s[3],
      R3_SBP = r_s[4], T3_SBP = t_s[4],
      R4_SBP = r_s[5],
      R0_DBP = r_d[1], T0_DBP = t_d[1],
      R1_DBP = r_d[2], T1_DBP = t_d[2],
      R2_DBP = r_d[3], T2_DBP = t_d[3],
      R3_DBP = r_d[4], T3_DBP = t_d[4],
      R4_DBP = r_d[5],
      stringsAsFactors = FALSE
    )
  }
  bind_rows(df_list)
}

theme_publication <- function(base_size = 14) {
  theme_classic(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = rel(1.1), hjust = 0.5, margin = margin(b = 6)),
      plot.subtitle = element_text(size = rel(0.92), hjust = 0.5, margin = margin(b = 8)),
      axis.title = element_text(face = "bold", size = rel(0.95)),
      axis.text = element_text(face = "bold", color = "black", size = rel(0.85)),
      axis.line = element_line(linewidth = 0.8, color = "black"),
      axis.ticks = element_line(linewidth = 0.8, color = "black"),
      panel.grid.major = element_line(color = "#e5e5e5", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      legend.box = "vertical",
      legend.margin = margin(t = 4, b = 2)
    )
}

# ==========================================
# UI
# ==========================================
ui <- page_navbar(
  title = "BPMonitorSight",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1b4f72"),
  
  sidebar = sidebar(
    width = 330,
    title = "Control Panel",
    downloadButton("dl_template", "Download Example Excel Template", class = "btn-success w-100 mb-3"),
    fileInput("file_upload", "Upload Excel (.xlsx)", accept = ".xlsx"),
    actionButton("btn_analyze", "Analyze Uploaded Data", icon = icon("calculator"), class = "btn-primary w-100 mb-3"),
    downloadButton("dl_analyzed_excel", "Download Analyzed Audit Excel", class = "btn-outline-dark w-100 mb-3"),
    hr(),
    h6("Cuff Specification (Dynamic Cutoff)"),
    layout_columns(
      col_widths = c(6, 6),
      numericInput("cuff_min", "Cuff Min (cm)", value = 22.0, min = 10.0, max = 40.0, step = 0.5),
      numericInput("cuff_max", "Cuff Max (cm)", value = 42.0, min = 20.0, max = 60.0, step = 0.5)
    ),
    helpText("The 40%/40% distribution cutoff dynamically sets to the midpoint: (Min + Max) / 2."),
    hr(),
    h6("Journal Figure Export"),
    selectInput("export_format", "Format", choices = c("PNG", "TIFF", "JPG", "PDF")),
    layout_columns(
      col_widths = c(6, 6),
      numericInput("export_w", "Width (in)", value = 7, min = 4, max = 15, step = 0.5),
      numericInput("export_h", "Height (in)", value = 5, min = 4, max = 15, step = 0.5)
    ),
    numericInput("export_dpi", "DPI (Raster)", value = 300, min = 150, max = 600, step = 50)
  ),
  
  nav_panel("1. Raw Data", uiOutput("ui_raw_data")),
  nav_panel("2. Descriptives & Boxplots", uiOutput("ui_descriptives")),
  nav_panel("3. ISO 81060-2 (Amd 2:2024) Results", uiOutput("ui_iso_results")),
  nav_panel(
    "4. Testing Guide & About",
    card(
      card_header("Standard Validation Protocol & Clinical Measurement Guide"),
      card_body(
        h5("1. What to Measure"),
        tags$ul(
          tags$li(strong("Hemodynamics:"), " Systolic Blood Pressure (SBP) and Diastolic Blood Pressure (DBP) measured simultaneously by two certified human observers using a dual-head/Y-tube auscultatory teaching stethoscope (reference method) and an automated cuff-based device under test (test method)."),
          tags$li(strong("Limb Dimensions:"), " Mid-arm circumference (cm) measured midway between the acromion and olecranon."),
          tags$li(strong("Observer Agreement:"), " Auscultatory readings between Observer 1 and Observer 2 must remain within 4 mmHg for both SBP and DBP. Discrepant readings exceeding 4 mmHg must be excluded.")
        ),
        
        h5("2. Step-by-Step Procedure"),
        tags$ol(
          tags$li(strong("Conditioning:"), " Participants remain seated in a quiet room for at least 5 minutes prior to the first reading. Back supported, feet flat, uncrossed legs. No caffeine or nicotine."),
          tags$li(strong("Limb Alignment:"), " Tested arm supported at heart level (right atrium/sternal angle)."),
          tags$li(strong("Alternating Sequence:"), " Sequential measurements taken on the same arm with at least 60 seconds interval between deflation and reinflation:"),
          tags$p(style = "background: #eef2f7; padding: 12px; font-weight: bold; text-align: center; border-radius: 4px; font-size: 1.1rem; color: #1b4f72;",
                 "R0 -> T0 -> R1 -> T1 -> R2 -> T2 -> R3 -> T3 -> R4"),
          tags$li(strong("Baseline R0 and T0:"), " Verified for hemodynamic stability and proper cuff selection; excluded from accuracy calculations."),
          tags$li(strong("Reference Interpolation:"), " Reference pressure for each test cycle Tn is computed as (Rn + R{n+1}) / 2:"),
          tags$ul(
            tags$li("Pair 1: T1 compared to Reference 1 = (R1 + R2) / 2"),
            tags$li("Pair 2: T2 compared to Reference 2 = (R2 + R3) / 2"),
            tags$li("Pair 3: T3 compared to Reference 3 = (R3 + R4) / 2")
          ),
          tags$li(strong("Deflation Speed:"), " Reference auscultation deflation must proceed strictly at 2 to 3 mmHg per second.")
        ),
        
        h5("3. Key Refinements in Amendment 2:2024 & Extended Cohorts (N > 85)"),
        tags$ul(
          tags$li(strong("Dynamic Cuff Distribution (Midpoint Rule):"), " The lower-half and upper-half boundary is the exact midpoint of the cuff under test: Midpoint = (Cuff Min + Cuff Max) / 2. At least 40% of subjects must have an arm circumference <= Midpoint, and at least 40% >= Midpoint."),
          tags$li(strong("Extended Sample Sizes (N > 85):"), " ISO 81060-2:2018 + Amd 2:2024 permits validation cohorts larger than the minimum 85 subjects (255 paired determinations) without statistical penalty. Criterion 2 dynamically computes the maximum allowed subject-level SD via S_max = sqrt((100 - Mean_Bias^2) / K_N), where K_N = (z_0.925 + z_0.95 / sqrt(2*(N - 1)))^2, scaling smoothly for N > 85.")
        ),
        
        hr(),
        h5("4. Exported Excel Audit Workbook Structure"),
        p("When downloading the analyzed audit spreadsheet (", code("BPMonitorSight_Full_Audit_Analysis.xlsx"), "), the workbook generates six organized worksheets designed for regulatory compliance, data auditing, and statistical archiving:"),
        tags$div(
          class = "table-responsive",
          tags$table(
            class = "table table-bordered table-striped table-sm",
            tags$thead(
              class = "table-primary",
              tags$tr(
                tags$th("Sheet Name", style = "width: 22%;"),
                tags$th("Content & Clinical Purpose", style = "width: 38%;"),
                tags$th("Column Headings Included", style = "width: 40%;")
              )
            ),
            tags$tbody(
              tags$tr(
                tags$td(strong("1_Raw_Input_Sequence")),
                tags$td("Direct bedside measurement entries preserved in wide format for traceability."),
                tags$td(tags$code("Subject_ID, Gender, Arm_Circumference_cm, R0_SBP, T0_SBP, R1_SBP, T1_SBP, R2_SBP, T2_SBP, R3_SBP, T3_SBP, R4_SBP, R0_DBP, T0_DBP, R1_DBP, T1_DBP, R2_DBP, T2_DBP, R3_DBP, T3_DBP, R4_DBP"))
              ),
              tags$tr(
                tags$td(strong("2_Paired_Calculations")),
                tags$td("All 3 x N paired determinations (255 pairs for N = 85) with interpolated reference values and measurement errors (Test - Ref)."),
                tags$td(tags$code("Subject_ID, Gender, Arm_Circ, Pair, Ref_SBP, Test_SBP, Diff_SBP, Ref_DBP, Test_DBP, Diff_DBP, Mean_SBP, Mean_DBP"))
              ),
              tags$tr(
                tags$td(strong("3_Subject_Calculations")),
                tags$td("Subject-level mean blood pressure, individual mean difference (bias), and intra-subject variance across the 3 determinations."),
                tags$td(tags$code("Subject_ID, Gender, Arm_Circ, N_Pairs, Ref_SBP_Mean, Test_SBP_Mean, Subject_Diff_SBP, Subject_Var_SBP, Ref_DBP_Mean, Test_DBP_Mean, Subject_Diff_DBP, Subject_Var_DBP"))
              ),
              tags$tr(
                tags$td(strong("4_Descriptive_Statistics")),
                tags$td("Parametric and non-parametric distribution statistics (mean, SD, median, IQR, quartiles, range) for reference, test, and error parameters."),
                tags$td(tags$code("Variable, N, Mean, SD, Median, IQR, Q1, Q3, Min, Max"))
              ),
              tags$tr(
                tags$td(strong("5_ISO_Validation_Results")),
                tags$td("Formal ISO 81060-2:2018 and Amendment 2:2024 compliance results for Criterion 1 and Criterion 2 scaled dynamically to sample size N."),
                tags$td(tags$code("Standard_Criterion, Sample_N, Calculated_Mean_Bias_mmHg, Calculated_SD_mmHg, Permitted_SD_Threshold_mmHg, Evaluation_Standard, Validation_Outcome"))
              ),
              tags$tr(
                tags$td(strong("6_Cohort_Distribution_Audit")),
                tags$td("Regulatory audit checks for total sample size (>= 85), paired count, sex ratio, dynamic cuff midpoint coverage (>= 40%), and blood pressure gates."),
                tags$td(tags$code("Distribution_Parameter, Calculated_Observed_Value, ISO_Standard_Requirement, Gate_Status"))
              )
            )
          )
        ),
        
        hr(),
        p(strong("Protocol Reference Guidelines:"), " These testing specifications and procedural guidelines are derived from:"),
        tags$blockquote(
          tags$a(href = "https://pmc.ncbi.nlm.nih.gov/articles/PMC5796427/", 
                 "https://pmc.ncbi.nlm.nih.gov/articles/PMC5796427/", 
                 target = "_blank")
        ),
        
        hr(),
        div(
          style = "background: #f8f9fa; padding: 15px; border-left: 4px solid #1b4f72; border-radius: 4px;",
          h6(strong("Credit & Reproducibility Note:"), style = "margin-bottom: 5px; color: #1b4f72;"),
          p(style = "margin-bottom: 0;",
            "This Shiny application was prepared by ", strong("Dr. Himel Mondal"), 
            ", Department of Physiology, All India Institute of Medical Sciences (AIIMS), Deoghar, Jharkhand, India. ",
            "The built-in example template uses synthetic simulated data solely for demonstration.",
            br(),
            "Email: ", tags$a(href = "mailto:himel.physiology@aiimsdeoghar.edu.in", "himel.physiology@aiimsdeoghar.edu.in")
          )
        )
      )
    )
  )
)

# ==========================================
# Server
# ==========================================
server <- function(input, output, session) {
  
  raw_df <- reactiveVal(NULL)
  
  cuff_midpoint <- reactive({
    req(input$cuff_min, input$cuff_max)
    round((input$cuff_min + input$cuff_max) / 2, 1)
  })
  
  output$dl_template <- downloadHandler(
    filename = function() { "BPMonitorSight_Example_85_Template.xlsx" },
    content = function(file) {
      wb <- createWorkbook()
      addWorksheet(wb, "Data")
      writeData(wb, "Data", generate_example_template(85))
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  observeEvent(input$btn_analyze, {
    if (is.null(input$file_upload)) {
      showNotification("Please select an Excel (.xlsx) file first before clicking Analyze.", type = "warning")
      return()
    }
    
    tryCatch({
      uploaded <- read.xlsx(input$file_upload$datapath)
      req_cols <- c(
        "Subject_ID", "Gender", "Arm_Circumference_cm",
        "R0_SBP", "T0_SBP", "R1_SBP", "T1_SBP", "R2_SBP", "T2_SBP", "R3_SBP", "T3_SBP", "R4_SBP",
        "R0_DBP", "T0_DBP", "R1_DBP", "T1_DBP", "R2_DBP", "T2_DBP", "R3_DBP", "T3_DBP", "R4_DBP"
      )
      if (all(req_cols %in% colnames(uploaded))) {
        numeric_cols <- setdiff(req_cols, c("Subject_ID", "Gender"))
        
        for (col_nm in numeric_cols) {
          uploaded[[col_nm]] <- suppressWarnings(as.numeric(as.character(uploaded[[col_nm]])))
        }
        uploaded$Gender <- toupper(trimws(as.character(uploaded$Gender)))
        
        if (all(is.na(uploaded[, numeric_cols]))) {
          showNotification("The uploaded file contains no numerical determinations.", type = "error")
          return()
        }
        
        if (any(duplicated(uploaded$Subject_ID))) {
          showNotification("Warning: Duplicate Subject_IDs detected. Ensure each row represents a unique subject.", type = "warning")
        }
        
        raw_df(uploaded)
        showNotification("Data successfully loaded and analyzed.", type = "message")
      } else {
        missing <- setdiff(req_cols, colnames(uploaded))
        showNotification(paste("Missing required columns:", paste(missing, collapse = ", ")), type = "error")
      }
    }, error = function(e) {
      showNotification(paste("File reading error:", e$message), type = "error")
    })
  })
  
  paired_data <- reactive({
    df <- raw_df()
    req(df)
    
    valid_df <- df %>% 
      filter(
        !is.na(R1_SBP) & !is.na(T1_SBP) & !is.na(R2_SBP) & !is.na(T2_SBP) & 
        !is.na(R3_SBP) & !is.na(T3_SBP) & !is.na(R4_SBP) &
        !is.na(R1_DBP) & !is.na(T1_DBP) & !is.na(R2_DBP) & !is.na(T2_DBP) & 
        !is.na(R3_DBP) & !is.na(T3_DBP) & !is.na(R4_DBP)
      )
    
    if (nrow(valid_df) == 0) return(NULL)
    
    pair1 <- data.frame(
      Subject_ID = valid_df$Subject_ID,
      Gender = valid_df$Gender,
      Arm_Circ = valid_df$Arm_Circumference_cm,
      Pair = 1,
      Ref_SBP = (valid_df$R1_SBP + valid_df$R2_SBP) / 2,
      Test_SBP = valid_df$T1_SBP,
      Ref_DBP = (valid_df$R1_DBP + valid_df$R2_DBP) / 2,
      Test_DBP = valid_df$T1_DBP,
      stringsAsFactors = FALSE
    )
    
    pair2 <- data.frame(
      Subject_ID = valid_df$Subject_ID,
      Gender = valid_df$Gender,
      Arm_Circ = valid_df$Arm_Circumference_cm,
      Pair = 2,
      Ref_SBP = (valid_df$R2_SBP + valid_df$R3_SBP) / 2,
      Test_SBP = valid_df$T2_SBP,
      Ref_DBP = (valid_df$R2_DBP + valid_df$R3_DBP) / 2,
      Test_DBP = valid_df$T2_DBP,
      stringsAsFactors = FALSE
    )
    
    pair3 <- data.frame(
      Subject_ID = valid_df$Subject_ID,
      Gender = valid_df$Gender,
      Arm_Circ = valid_df$Arm_Circumference_cm,
      Pair = 3,
      Ref_SBP = (valid_df$R3_SBP + valid_df$R4_SBP) / 2,
      Test_SBP = valid_df$T3_SBP,
      Ref_DBP = (valid_df$R3_DBP + valid_df$R4_DBP) / 2,
      Test_DBP = valid_df$T3_DBP,
      stringsAsFactors = FALSE
    )
    
    bind_rows(pair1, pair2, pair3) %>%
      arrange(Subject_ID, Pair) %>%
      mutate(
        Diff_SBP = Test_SBP - Ref_SBP,
        Diff_DBP = Test_DBP - Ref_DBP,
        Mean_SBP = (Test_SBP + Ref_SBP) / 2,
        Mean_DBP = (Test_DBP + Ref_DBP) / 2
      )
  })
  
  subject_data <- reactive({
    df <- paired_data()
    req(df)
    df %>%
      group_by(Subject_ID) %>%
      summarise(
        Gender = first(Gender),
        Arm_Circ = first(Arm_Circ),
        N_Pairs = n(),
        Ref_SBP_Mean = mean(Ref_SBP, na.rm = TRUE),
        Test_SBP_Mean = mean(Test_SBP, na.rm = TRUE),
        Subject_Diff_SBP = mean(Diff_SBP, na.rm = TRUE),
        Subject_Var_SBP = var(Diff_SBP, na.rm = TRUE),
        Ref_DBP_Mean = mean(Ref_DBP, na.rm = TRUE),
        Test_DBP_Mean = mean(Test_DBP, na.rm = TRUE),
        Subject_Diff_DBP = mean(Diff_DBP, na.rm = TRUE),
        Subject_Var_DBP = var(Diff_DBP, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  output$dl_analyzed_excel <- downloadHandler(
    filename = function() { "BPMonitorSight_Full_Audit_Analysis.xlsx" },
    content = function(file) {
      req(paired_data(), subject_data())
      p_df <- paired_data()
      subj_df <- subject_data()
      wb <- createWorkbook()
      
      addWorksheet(wb, "1_Raw_Input_Sequence")
      writeData(wb, "1_Raw_Input_Sequence", raw_df())
      
      addWorksheet(wb, "2_Paired_Calculations")
      writeData(wb, "2_Paired_Calculations", p_df)
      
      addWorksheet(wb, "3_Subject_Calculations")
      writeData(wb, "3_Subject_Calculations", subj_df)
      
      calc_stats_df <- function(df_input) {
        vars <- list(
          "Ref SBP" = df_input$Ref_SBP,
          "Test SBP" = df_input$Test_SBP,
          "Diff SBP (Error)" = df_input$Diff_SBP,
          "Ref DBP" = df_input$Ref_DBP,
          "Test DBP" = df_input$Test_DBP,
          "Diff DBP (Error)" = df_input$Diff_DBP
        )
        out_list <- vector("list", length(vars))
        for (j in seq_along(vars)) {
          v <- vars[[j]]
          out_list[[j]] <- data.frame(
            Variable = names(vars)[j],
            N = sum(!is.na(v)),
            Mean = mean(v, na.rm = TRUE),
            SD = sd(v, na.rm = TRUE),
            Median = median(v, na.rm = TRUE),
            IQR = IQR(v, na.rm = TRUE),
            Q1 = as.numeric(quantile(v, 0.25, na.rm = TRUE)),
            Q3 = as.numeric(quantile(v, 0.75, na.rm = TRUE)),
            Min = min(v, na.rm = TRUE),
            Max = max(v, na.rm = TRUE),
            stringsAsFactors = FALSE
          )
        }
        bind_rows(out_list)
      }
      addWorksheet(wb, "4_Descriptive_Statistics")
      writeData(wb, "4_Descriptive_Statistics", calc_stats_df(p_df))
      
      n_subj <- nrow(subj_df)
      n_pairs <- nrow(p_df)
      
      m_s <- mean(p_df$Diff_SBP, na.rm = TRUE)
      sd_s <- sd(p_df$Diff_SBP, na.rm = TRUE)
      m_d <- mean(p_df$Diff_DBP, na.rm = TRUE)
      sd_d <- sd(p_df$Diff_DBP, na.rm = TRUE)
      
      subj_bias_s <- mean(subj_df$Subject_Diff_SBP, na.rm = TRUE)
      subj_sd_s <- sd(subj_df$Subject_Diff_SBP, na.rm = TRUE)
      subj_bias_d <- mean(subj_df$Subject_Diff_DBP, na.rm = TRUE)
      subj_sd_d <- sd(subj_df$Subject_Diff_DBP, na.rm = TRUE)
      
      max_sd_s <- calculate_crit2_max_sd(subj_bias_s, n_subj)
      max_sd_d <- calculate_crit2_max_sd(subj_bias_d, n_subj)
      
      iso_summary <- data.frame(
        Standard_Criterion = c(
          "Criterion 1 (Individual Error - SBP)",
          "Criterion 1 (Individual Error - DBP)",
          "Criterion 2 (Subject-Level Error - SBP)",
          "Criterion 2 (Subject-Level Error - DBP)"
        ),
        Sample_N = c(n_pairs, n_pairs, n_subj, n_subj),
        Calculated_Mean_Bias_mmHg = round(c(m_s, m_d, subj_bias_s, subj_bias_d), 3),
        Calculated_SD_mmHg = round(c(sd_s, sd_d, subj_sd_s, subj_sd_d), 3),
        Permitted_SD_Threshold_mmHg = c(8.000, 8.000, round(max_sd_s, 3), round(max_sd_d, 3)),
        Evaluation_Standard = rep("ISO 81060-2:2018 + Amd 2:2024", 4),
        Validation_Outcome = c(
          ifelse(abs(m_s) <= 5.0 && sd_s <= 8.0, "PASS", "FAIL"),
          ifelse(abs(m_d) <= 5.0 && sd_d <= 8.0, "PASS", "FAIL"),
          ifelse(abs(subj_bias_s) <= 5.0 && subj_sd_s <= max_sd_s, "PASS", "FAIL"),
          ifelse(abs(subj_bias_d) <= 5.0 && subj_sd_d <= max_sd_d, "PASS", "FAIL")
        ),
        stringsAsFactors = FALSE
      )
      addWorksheet(wb, "5_ISO_Validation_Results")
      writeData(wb, "5_ISO_Validation_Results", iso_summary)
      
      c_mid <- cuff_midpoint()
      p_cuff_low <- mean(subj_df$Arm_Circ <= c_mid, na.rm = TRUE) * 100
      p_cuff_high <- mean(subj_df$Arm_Circ >= c_mid, na.rm = TRUE) * 100
      
      p_male <- mean(subj_df$Gender == "M", na.rm = TRUE) * 100
      p_fem <- mean(subj_df$Gender == "F", na.rm = TRUE) * 100
      
      s_low <- mean(p_df$Ref_SBP <= 100, na.rm = TRUE) * 100
      s_high <- mean(p_df$Ref_SBP >= 160, na.rm = TRUE) * 100
      s_mod <- mean(p_df$Ref_SBP >= 140, na.rm = TRUE) * 100
      d_low <- mean(p_df$Ref_DBP <= 60, na.rm = TRUE) * 100
      d_high <- mean(p_df$Ref_DBP >= 100, na.rm = TRUE) * 100
      d_mod <- mean(p_df$Ref_DBP >= 85, na.rm = TRUE) * 100
      
      cohort_audit <- data.frame(
        Distribution_Parameter = c(
          "Total Subject Sample Size",
          "Total Paired Determinations",
          "Sex Representation: Male",
          "Sex Representation: Female",
          paste0("Arm Circumference in Lower Half (<= ", c_mid, " cm)"),
          paste0("Arm Circumference in Upper Half (>= ", c_mid, " cm)"),
          "Reference SBP <= 100 mmHg (All Readings)",
          "Reference SBP >= 160 mmHg (All Readings)",
          "Reference SBP >= 140 mmHg (All Readings)",
          "Reference DBP <= 60 mmHg (All Readings)",
          "Reference DBP >= 100 mmHg (All Readings)",
          "Reference DBP >= 85 mmHg (All Readings)"
        ),
        Calculated_Observed_Value = c(
          paste(n_subj, "Subjects"),
          paste(n_pairs, "Pairs"),
          sprintf("%.2f%%", p_male),
          sprintf("%.2f%%", p_fem),
          sprintf("%.2f%%", p_cuff_low),
          sprintf("%.2f%%", p_cuff_high),
          sprintf("%.2f%%", s_low),
          sprintf("%.2f%%", s_high),
          sprintf("%.2f%%", s_mod),
          sprintf("%.2f%%", d_low),
          sprintf("%.2f%%", d_high),
          sprintf("%.2f%%", d_mod)
        ),
        ISO_Standard_Requirement = c(
          ">= 85 Subjects", ">= 255 Pairs (3 x N)", ">= 30.0%", ">= 30.0%",
          ">= 40.0%", ">= 40.0%",
          ">= 5.0%", ">= 5.0%", ">= 20.0%",
          ">= 5.0%", ">= 5.0%", ">= 20.0%"
        ),
        Gate_Status = c(
          ifelse(n_subj >= 85, "PASS", "FAIL"),
          ifelse(n_pairs >= 255 && n_pairs == 3 * n_subj, "PASS", "FAIL"),
          ifelse(p_male >= 30, "PASS", "FAIL"),
          ifelse(p_fem >= 30, "PASS", "FAIL"),
          ifelse(p_cuff_low >= 40, "PASS", "FAIL"),
          ifelse(p_cuff_high >= 40, "PASS", "FAIL"),
          ifelse(s_low >= 5, "PASS", "FAIL"),
          ifelse(s_high >= 5, "PASS", "FAIL"),
          ifelse(s_mod >= 20, "PASS", "FAIL"),
          ifelse(d_low >= 5, "PASS", "FAIL"),
          ifelse(d_high >= 5, "PASS", "FAIL"),
          ifelse(d_mod >= 20, "PASS", "FAIL")
        ),
        stringsAsFactors = FALSE
      )
      addWorksheet(wb, "6_Cohort_Distribution_Audit")
      writeData(wb, "6_Cohort_Distribution_Audit", cohort_audit)
      
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
  
  empty_prompt <- function() {
    card(
      card_body(
        div(
          style = "text-align: center; padding: 40px; color: #7f8c8d;",
          icon("file-arrow-up", class = "fa-3x mb-3"),
          h4("No Clinical Data Loaded"),
          p("Download the example template, upload your completed .xlsx file on the sidebar, and click 'Analyze Uploaded Data'.")
        )
      )
    )
  }
  
  output$ui_raw_data <- renderUI({
    if (is.null(raw_df())) return(empty_prompt())
    card(
      card_header("Imported Sequence: R0 -> T0 -> R1 -> T1 -> R2 -> T2 -> R3 -> T3 -> R4"),
      DTOutput("table_raw")
    )
  })
  
  output$ui_descriptives <- renderUI({
    if (is.null(paired_data())) return(empty_prompt())
    tagList(
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Statistical Distribution Summary"), tableOutput("table_desc")),
        card(card_header("Cohort & Dynamic Cuff Distribution Checks (Amd 2:2024)"), tableOutput("table_cohort"))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Box & Whisker: Pressures",
            downloadButton("dl_box_pressures", "Download", class = "btn-sm btn-outline-secondary")
          ),
          plotOutput("plot_boxplot_pressures", height = "360px")
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Box & Whisker: Measurement Errors",
            downloadButton("dl_box_diffs", "Download", class = "btn-sm btn-outline-secondary")
          ),
          plotOutput("plot_boxplot_diffs", height = "360px")
        )
      ),
      card(
        card_header("Interpolated Paired Determinations"),
        DTOutput("table_pairs")
      )
    )
  })
  
  output$ui_iso_results <- renderUI({
    if (is.null(paired_data())) return(empty_prompt())
    tagList(
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("Criterion 1: Individual Reading Bias"), 
          tableOutput("table_iso_crit1"),
          card_footer("All paired readings (3 x N) evaluated. Requirement: |Mean error| <= 5.0 mmHg, SD <= 8.0 mmHg.")
        ),
        card(
          card_header("Criterion 2: Subject-Level Error (Amd 2:2024 Dynamic Engine)"), 
          tableOutput("table_iso_crit2"),
          card_footer("Subject-level mean error SD evaluated against exact sample-size adjusted threshold (N >= 85).")
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Bland-Altman: Systolic Pressure",
            downloadButton("dl_ba_sbp", "Download", class = "btn-sm btn-outline-secondary")
          ),
          plotOutput("plot_ba_sbp", height = "380px")
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            "Bland-Altman: Diastolic Pressure",
            downloadButton("dl_ba_dbp", "Download", class = "btn-sm btn-outline-secondary")
          ),
          plotOutput("plot_ba_dbp", height = "380px")
        )
      )
    )
  })
  
  output$table_raw <- renderDT({
    req(raw_df())
    datatable(raw_df(), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$table_desc <- renderTable({
    df <- paired_data()
    req(df)
    calc_stats <- function(x) {
      c(Mean = mean(x, na.rm = TRUE),
        SD = sd(x, na.rm = TRUE),
        Median = median(x, na.rm = TRUE),
        IQR = IQR(x, na.rm = TRUE),
        Min = min(x, na.rm = TRUE),
        Max = max(x, na.rm = TRUE))
    }
    res <- rbind(
      calc_stats(df$Ref_SBP), calc_stats(df$Test_SBP), calc_stats(df$Diff_SBP),
      calc_stats(df$Ref_DBP), calc_stats(df$Test_DBP), calc_stats(df$Diff_DBP)
    )
    data.frame(
      Variable = c("Ref SBP", "Test SBP", "Diff SBP (Error)", "Ref DBP", "Test DBP", "Diff DBP (Error)"),
      round(res, 2), check.names = FALSE
    )
  })
  
  output$table_cohort <- renderTable({
    df <- paired_data()
    subj_df <- subject_data()
    req(df, subj_df)
    
    n_subj <- nrow(subj_df)
    n_pairs <- nrow(df)
    p_male <- mean(subj_df$Gender == "M", na.rm = TRUE) * 100
    p_fem <- mean(subj_df$Gender == "F", na.rm = TRUE) * 100
    
    c_mid <- cuff_midpoint()
    p_cuff_low <- mean(subj_df$Arm_Circ <= c_mid, na.rm = TRUE) * 100
    p_cuff_high <- mean(subj_df$Arm_Circ >= c_mid, na.rm = TRUE) * 100
    
    s_low <- mean(df$Ref_SBP <= 100, na.rm = TRUE) * 100
    s_high <- mean(df$Ref_SBP >= 160, na.rm = TRUE) * 100
    s_mod <- mean(df$Ref_SBP >= 140, na.rm = TRUE) * 100
    
    d_low <- mean(df$Ref_DBP <= 60, na.rm = TRUE) * 100
    d_high <- mean(df$Ref_DBP >= 100, na.rm = TRUE) * 100
    d_mod <- mean(df$Ref_DBP >= 85, na.rm = TRUE) * 100
    
    data.frame(
      Parameter = c(
        "Total Sample Size", 
        "Total Paired Determinations",
        "Male representation", 
        "Female representation",
        paste0("Arm Circ. <= ", c_mid, " cm (Lower Half: <= midpoint)"),
        paste0("Arm Circ. >= ", c_mid, " cm (Upper Half: >= midpoint)"),
        "SBP <= 100 mmHg", 
        "SBP >= 160 mmHg", 
        "SBP >= 140 mmHg", 
        "DBP <= 60 mmHg", 
        "DBP >= 100 mmHg", 
        "DBP >= 85 mmHg"
      ),
      Observed = c(
        paste(n_subj, "Subjects"), 
        paste(n_pairs, "Pairs"),
        sprintf("%.1f%%", p_male), 
        sprintf("%.1f%%", p_fem),
        sprintf("%.1f%%", p_cuff_low),
        sprintf("%.1f%%", p_cuff_high),
        sprintf("%.1f%%", s_low), 
        sprintf("%.1f%%", s_high), 
        sprintf("%.1f%%", s_mod), 
        sprintf("%.1f%%", d_low), 
        sprintf("%.1f%%", d_high), 
        sprintf("%.1f%%", d_mod)
      ),
      Requirement = c(
        ">= 85 Subjects", ">= 255 Pairs (3 x N)", ">= 30.0%", ">= 30.0%",
        ">= 40.0%", ">= 40.0%",
        ">= 5.0%", ">= 5.0%", ">= 20.0%", 
        ">= 5.0%", ">= 5.0%", ">= 20.0%"
      ),
      Status = c(
        ifelse(n_subj >= 85, "PASS", "FAIL"),
        ifelse(n_pairs >= 255 && n_pairs == 3 * n_subj, "PASS", "FAIL"),
        ifelse(p_male >= 30, "PASS", "FAIL"),
        ifelse(p_fem >= 30, "PASS", "FAIL"),
        ifelse(p_cuff_low >= 40, "PASS", "FAIL"),
        ifelse(p_cuff_high >= 40, "PASS", "FAIL"),
        ifelse(s_low >= 5, "PASS", "FAIL"),
        ifelse(s_high >= 5, "PASS", "FAIL"),
        ifelse(s_mod >= 20, "PASS", "FAIL"),
        ifelse(d_low >= 5, "PASS", "FAIL"),
        ifelse(d_high >= 5, "PASS", "FAIL"),
        ifelse(d_mod >= 20, "PASS", "FAIL")
      ),
      check.names = FALSE
    )
  })
  
  output$table_pairs <- renderDT({
    req(paired_data())
    datatable(
      paired_data() %>% 
        select(Subject_ID, Gender, Arm_Circ, Pair, Ref_SBP, Test_SBP, Diff_SBP, Ref_DBP, Test_DBP, Diff_DBP),
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    ) %>% formatRound(columns = c("Ref_SBP", "Diff_SBP", "Ref_DBP", "Diff_DBP"), digits = 1)
  })
  
  build_plot_boxplot_pressures <- function() {
    df <- paired_data()
    req(df)
    plot_df <- data.frame(
      Pressure = c(df$Ref_SBP, df$Test_SBP, df$Ref_DBP, df$Test_DBP),
      Group = factor(c(rep("Ref SBP", nrow(df)), rep("Test SBP", nrow(df)),
                       rep("Ref DBP", nrow(df)), rep("Test DBP", nrow(df))),
                     levels = c("Ref SBP", "Test SBP", "Ref DBP", "Test DBP")),
      Type = c(rep("Systolic", nrow(df)*2), rep("Diastolic", nrow(df)*2))
    )
    ggplot(plot_df, aes(x = Group, y = Pressure, fill = Type)) +
      geom_boxplot(width = 0.45, linewidth = 0.8, outlier.size = 2, outlier.shape = 21, outlier.fill = "red") +
      scale_fill_manual(values = c("Systolic" = "#aed6f1", "Diastolic" = "#a3e4d7")) +
      theme_publication() +
      theme(legend.position = "none") +
      labs(title = "Reference vs. Test Pressure Distributions", x = "", y = "Blood Pressure (mmHg)")
  }
  
  build_plot_boxplot_diffs <- function() {
    df <- paired_data()
    req(df)
    plot_df <- data.frame(
      Error = c(df$Diff_SBP, df$Diff_DBP),
      Group = factor(c(rep("Systolic Error", nrow(df)), rep("Diastolic Error", nrow(df))),
                     levels = c("Systolic Error", "Diastolic Error"))
    )
    ggplot(plot_df, aes(x = Group, y = Error, fill = Group)) +
      geom_boxplot(width = 0.4, linewidth = 0.8, outlier.size = 2, outlier.shape = 21, outlier.fill = "red") +
      geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
      scale_fill_manual(values = c("Systolic Error" = "#d5dbdb", "Diastolic Error" = "#d5dbdb")) +
      theme_publication() +
      theme(legend.position = "none") +
      labs(title = "Measurement Error Distributions (Test - Ref)", x = "", y = "Error (mmHg)")
  }
  
  build_plot_ba_sbp <- function() {
    df <- paired_data()
    req(df)
    m <- mean(df$Diff_SBP, na.rm = TRUE)
    s <- sd(df$Diff_SBP, na.rm = TRUE)
    loa_upper <- m + 1.96 * s
    loa_lower <- m - 1.96 * s
    
    ggplot(df, aes(x = Mean_SBP, y = Diff_SBP)) +
      geom_point(alpha = 0.65, color = "#1b4f72", size = 2.4) +
      geom_hline(aes(yintercept = m, color = "Mean Bias", linetype = "Mean Bias"), linewidth = 1.1) +
      geom_hline(aes(yintercept = loa_upper, color = "95% Limits of Agreement", linetype = "95% Limits of Agreement"), linewidth = 1.0) +
      geom_hline(aes(yintercept = loa_lower, color = "95% Limits of Agreement", linetype = "95% Limits of Agreement"), linewidth = 1.0) +
      geom_hline(yintercept = 0, linetype = "dotted", color = "gray50", linewidth = 0.7) +
      scale_color_manual(
        name = NULL,
        values = c("Mean Bias" = "#0052cc", "95% Limits of Agreement" = "#d9534f")
      ) +
      scale_linetype_manual(
        name = NULL,
        values = c("Mean Bias" = "solid", "95% Limits of Agreement" = "dashed")
      ) +
      guides(
        color = guide_legend(nrow = 2, byrow = TRUE, keywidth = unit(2.0, "lines")),
        linetype = guide_legend(nrow = 2, byrow = TRUE, keywidth = unit(2.0, "lines"))
      ) +
      theme_publication() +
      labs(
        title = "Bland-Altman: Systolic Blood Pressure",
        subtitle = paste0("Mean Bias: ", sprintf("%.2f", m), " mmHg | 95% LoA: [", sprintf("%.1f", loa_lower), ", ", sprintf("%.1f", loa_upper), "] mmHg"),
        x = "Mean SBP: (Test + Reference) / 2 (mmHg)",
        y = "Difference: Test - Reference (mmHg)"
      )
  }
  
  build_plot_ba_dbp <- function() {
    df <- paired_data()
    req(df)
    m <- mean(df$Diff_DBP, na.rm = TRUE)
    s <- sd(df$Diff_DBP, na.rm = TRUE)
    loa_upper <- m + 1.96 * s
    loa_lower <- m - 1.96 * s
    
    ggplot(df, aes(x = Mean_DBP, y = Diff_DBP)) +
      geom_point(alpha = 0.65, color = "#1b4f72", size = 2.4) +
      geom_hline(aes(yintercept = m, color = "Mean Bias", linetype = "Mean Bias"), linewidth = 1.1) +
      geom_hline(aes(yintercept = loa_upper, color = "95% Limits of Agreement", linetype = "95% Limits of Agreement"), linewidth = 1.0) +
      geom_hline(aes(yintercept = loa_lower, color = "95% Limits of Agreement", linetype = "95% Limits of Agreement"), linewidth = 1.0) +
      geom_hline(yintercept = 0, linetype = "dotted", color = "gray50", linewidth = 0.7) +
      scale_color_manual(
        name = NULL,
        values = c("Mean Bias" = "#0052cc", "95% Limits of Agreement" = "#d9534f")
      ) +
      scale_linetype_manual(
        name = NULL,
        values = c("Mean Bias" = "solid", "95% Limits of Agreement" = "dashed")
      ) +
      guides(
        color = guide_legend(nrow = 2, byrow = TRUE, keywidth = unit(2.0, "lines")),
        linetype = guide_legend(nrow = 2, byrow = TRUE, keywidth = unit(2.0, "lines"))
      ) +
      theme_publication() +
      labs(
        title = "Bland-Altman: Diastolic Blood Pressure",
        subtitle = paste0("Mean Bias: ", sprintf("%.2f", m), " mmHg | 95% LoA: [", sprintf("%.1f", loa_lower), ", ", sprintf("%.1f", loa_upper), "] mmHg"),
        x = "Mean DBP: (Test + Reference) / 2 (mmHg)",
        y = "Difference: Test - Reference (mmHg)"
      )
  }
  
  output$plot_boxplot_pressures <- renderPlot({ build_plot_boxplot_pressures() })
  output$plot_boxplot_diffs <- renderPlot({ build_plot_boxplot_diffs() })
  output$plot_ba_sbp <- renderPlot({ build_plot_ba_sbp() })
  output$plot_ba_dbp <- renderPlot({ build_plot_ba_dbp() })
  
  save_plot_file <- function(file, plot_func) {
    fmt <- tolower(input$export_format)
    p <- plot_func()
    if (fmt == "pdf") {
      ggsave(file, plot = p, device = "pdf", width = input$export_w, height = input$export_h)
    } else {
      ggsave(file, plot = p, device = fmt, width = input$export_w, height = input$export_h, dpi = input$export_dpi)
    }
  }
  
  output$dl_box_pressures <- downloadHandler(
    filename = function() { paste0("Boxplot_Pressures.", tolower(input$export_format)) },
    content = function(file) { save_plot_file(file, build_plot_boxplot_pressures) }
  )
  
  output$dl_box_diffs <- downloadHandler(
    filename = function() { paste0("Boxplot_Errors.", tolower(input$export_format)) },
    content = function(file) { save_plot_file(file, build_plot_boxplot_diffs) }
  )
  
  output$dl_ba_sbp <- downloadHandler(
    filename = function() { paste0("BlandAltman_SBP.", tolower(input$export_format)) },
    content = function(file) { save_plot_file(file, build_plot_ba_sbp) }
  )
  
  output$dl_ba_dbp <- downloadHandler(
    filename = function() { paste0("BlandAltman_DBP.", tolower(input$export_format)) },
    content = function(file) { save_plot_file(file, build_plot_ba_dbp) }
  )
  
  output$table_iso_crit1 <- renderTable({
    df <- paired_data()
    req(df)
    n_pairs <- nrow(df)
    m_s <- mean(df$Diff_SBP, na.rm = TRUE)
    sd_s <- sd(df$Diff_SBP, na.rm = TRUE)
    m_d <- mean(df$Diff_DBP, na.rm = TRUE)
    sd_d <- sd(df$Diff_DBP, na.rm = TRUE)
    
    p_s <- abs(m_s) <= 5.0 && sd_s <= 8.0
    p_d <- abs(m_d) <= 5.0 && sd_d <= 8.0
    
    data.frame(
      Parameter = c("Systolic BP (SBP)", "Diastolic BP (DBP)"),
      `N Pairs` = c(n_pairs, n_pairs),
      `Mean Diff (mmHg)` = sprintf("%.2f", c(m_s, m_d)),
      `SD (mmHg)` = sprintf("%.2f", c(sd_s, sd_d)),
      Requirement = c("|Mean| <= 5.0, SD <= 8.0", "|Mean| <= 5.0, SD <= 8.0"),
      Result = c(ifelse(p_s, "PASS", "FAIL"), ifelse(p_d, "PASS", "FAIL")),
      check.names = FALSE
    )
  })
  
  output$table_iso_crit2 <- renderTable({
    subj <- subject_data()
    req(subj)
    
    n_subj <- nrow(subj)
    bias_s <- mean(subj$Subject_Diff_SBP, na.rm = TRUE)
    bias_d <- mean(subj$Subject_Diff_DBP, na.rm = TRUE)
    sd_s <- sd(subj$Subject_Diff_SBP, na.rm = TRUE)
    sd_d <- sd(subj$Subject_Diff_DBP, na.rm = TRUE)
    
    max_s <- calculate_crit2_max_sd(bias_s, n_subj)
    max_d <- calculate_crit2_max_sd(bias_d, n_subj)
    
    p_s <- abs(bias_s) <= 5.0 && sd_s <= max_s
    p_d <- abs(bias_d) <= 5.0 && sd_d <= max_d
    
    data.frame(
      Parameter = c("Systolic BP (SBP)", "Diastolic BP (DBP)"),
      `N Subjects` = c(n_subj, n_subj),
      `Mean Diff (mmHg)` = sprintf("%.2f", c(bias_s, bias_d)),
      `Subject SD (mmHg)` = sprintf("%.2f", c(sd_s, sd_d)),
      `Max Allowed SD (mmHg)` = sprintf("%.2f", c(max_s, max_d)),
      Result = c(ifelse(p_s, "PASS", "FAIL"), ifelse(p_d, "PASS", "FAIL")),
      check.names = FALSE
    )
  })
}

shinyApp(ui, server)