# BPMonitorSight
Shiny application to check accuracy of automated blood pressure monitor
================================================================================

1. SYSTEM REQUIREMENTS & INSTALLATION
--------------------------------------------------------------------------------
- Operating System: Windows, macOS, or Linux.
- Required Software:
  1. R (version 4.2.0 or higher) - https://cran.r-project.org/
  2. RStudio Desktop (recommended) - https://posit.co/download/rstudio-desktop/
- Required R Packages:
  shiny, bslib, openxlsx, ggplot2, dplyr, tidyr, DT
  (Note: An active internet connection is required ONLY on the very first run so
  the script can automatically install any missing packages. Subsequent runs
  work 100% offline.)

2. HOW TO LAUNCH THE APPLICATION
--------------------------------------------------------------------------------
Step 1: Open RStudio Desktop on your computer.
Step 2: Open the BPMonitorSight R script file (app.R) via File > Open File...
Step 3: Click the "Run App" button in the top-right corner of the RStudio script
        editor (or select all code and press Ctrl+Enter / Cmd+Enter).
Step 4: The BPMonitorSight web interface will open automatically in RStudio or
        your default web browser.

3. PREPARING YOUR CLINICAL DATA (.xlsx)
--------------------------------------------------------------------------------
Step 1: In the left-hand Control Panel sidebar, click "Download Example Excel
        Template" to save "BPMonitorSight_Example_85_Template.xlsx".
Step 2: Open the downloaded Excel file and replace the synthetic example rows
        with your actual study measurements (N >= 85 subjects recommended).
Step 3: Ensure the exact 21 column headers remain unchanged:
        - Subject_ID           : Unique participant identifier
        - Gender               : "M" for Male, "F" for Female
        - Arm_Circumference_cm : Mid-arm circumference in centimeters
        - R0_SBP, T0_SBP       : Baseline entry reference & test SBP (mmHg)
        - R1_SBP, T1_SBP       : Cycle 1 reference & test SBP (mmHg)
        - R2_SBP, T2_SBP       : Cycle 2 reference & test SBP (mmHg)
        - R3_SBP, T3_SBP       : Cycle 3 reference & test SBP (mmHg)
        - R4_SBP               : Final reference SBP (mmHg)
        - R0_DBP, T0_DBP       : Baseline entry reference & test DBP (mmHg)
        - R1_DBP, T1_DBP       : Cycle 1 reference & test DBP (mmHg)
        - R2_DBP, T2_DBP       : Cycle 2 reference & test DBP (mmHg)
        - R3_DBP, T3_DBP       : Cycle 3 reference & test DBP (mmHg)
        - R4_DBP               : Final reference DBP (mmHg)
Step 4: Save the spreadsheet as an Excel Workbook (.xlsx).
        (Note: R0 and T0 are retained for audit traceability and automatically
        excluded from accuracy calculations per ISO 81060-2.)

4. CONFIGURING CUFF SPECIFICATIONS & RUNNING ANALYSIS
--------------------------------------------------------------------------------
Step 1: Under "Cuff Specification (Dynamic Cutoff)" in the sidebar, enter the
        tested cuff's minimum ("Cuff Min (cm)") and maximum ("Cuff Max (cm)")
        arm circumference limits. The app automatically sets the Amendment 2:2024
        distribution boundary to the midpoint: (Min + Max) / 2.
Step 2: Click "Browse..." under "Upload Excel (.xlsx)" and select your completed
        data file.
Step 3: Click "Analyze Uploaded Data". A confirmation notification will appear
        once the data are processed.

5. INTERPRETING RESULTS ACROSS THE FOUR TABS
--------------------------------------------------------------------------------
- Tab 1 (1. Raw Data):
  Inspect your uploaded sequential dataset (R0 -> T0 -> R1 -> T1 -> R2 -> T2 ->
  R3 -> T3 -> R4) in a searchable table to verify data entry accuracy.

- Tab 2 (2. Descriptives & Boxplots):
  * Statistical Distribution Summary: Mean, SD, Median, IQR, Min, and Max for
    Reference, Test, and Error (Test - Reference) pressures.
  * Cohort & Dynamic Cuff Distribution Checks: Automated PASS/FAIL gates for
    sample size (N >= 85), paired count (3 x N), sex ratios (>= 30% M/F),
    dynamic cuff midpoint coverage (>= 40% lower half and >= 40% upper half),
    and reference SBP/DBP distribution thresholds.
  * Box & Whisker Plots: Visual distributions of pressures and measurement errors.
  * Interpolated Paired Determinations: Full table of all 3 x N paired values.

- Tab 3 (3. ISO 81060-2 (Amd 2:2024) Results):
  * Criterion 1 Table: Evaluates all 3 x N paired readings against |Mean| <= 5.0
    mmHg and SD <= 8.0 mmHg for SBP and DBP.
  * Criterion 2 Table: Evaluates subject-level mean differences against the
    dynamic sample-size-adjusted maximum allowed SD (S_max) for N >= 85.
  * Bland-Altman Plots: Agreement plots for SBP and DBP showing Mean Bias and
    95% Limits of Agreement.

- Tab 4 (4. Testing Guide & About):
  Contains clinical measurement protocols, reference interpolation rules,
  exported workbook schema, and citation details.

6. EXPORTING PUBLICATION FIGURES & REGULATORY AUDIT WORKBOOK
--------------------------------------------------------------------------------
- Exporting Journal-Ready Figures:
  1. In the sidebar under "Journal Figure Export", choose Format (PNG, TIFF,
     JPG, or PDF), Width (in), Height (in), and DPI (150-600 for raster formats).
  2. Click the "Download" button in the top-right corner of any plot card.

- Exporting the Complete Audit Spreadsheet:
  Click "Download Analyzed Audit Excel" in the sidebar to save
  "BPMonitorSight_Full_Audit_Analysis.xlsx", containing six worksheets:
  1. 1_Raw_Input_Sequence      - Original wide-format clinical data
  2. 2_Paired_Calculations     - All 3 x N interpolated pairs and errors
  3. 3_Subject_Calculations    - Subject-level means and intra-subject variance
  4. 4_Descriptive_Statistics  - Parametric and non-parametric summaries
  5. 5_ISO_Validation_Results  - Criterion 1 & Criterion 2 PASS/FAIL verdicts
  6. 6_Cohort_Distribution_Audit - Sample size, sex, cuff, and BP gate checks

--------------------------------------------------------------------------------
For questions or academic correspondence: himel.physiology@aiimsdeoghar.edu.in
--------------------------------------------------------------------------------
