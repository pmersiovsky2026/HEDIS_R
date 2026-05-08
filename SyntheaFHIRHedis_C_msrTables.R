############################################################
# HEDIS Demo Measure Builder
# Builds patient-level gap tables and sector-level summaries
############################################################

# ---- Packages ----

packages <- c(
  "data.table",
  "dplyr",
  "lubridate",
  "jsonlite"
)

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  
  library(pkg, character.only = TRUE)
}

############################################################
# ---- Helper functions ----
############################################################

make_dates <- function(measurement_year) {
  y <- as.integer(measurement_year)
  
  list(
    measurement_year = as.character(y),
    start   = as.Date(paste0(y, "-01-01")),
    end     = as.Date(paste0(y, "-12-31")),
    prior1  = as.Date(paste0(y - 1, "-01-01")),
    prior2  = as.Date(paste0(y - 2, "-01-01")),
    prior5  = as.Date(paste0(y - 5, "-01-01")),
    prior10 = as.Date(paste0(y - 10, "-01-01"))
  )
}

safe_rate <- function(num, den) {
  ifelse(den > 0, num / den, NA_real_)
}

summarize_measure <- function(df) {
  out <- aggregate(
    cbind(denominator_flag, numerator_flag, gap_flag) ~ 
      measurement_year + measure_id + sector,
    data = df,
    FUN = sum
  )
  
  out$rate <- safe_rate(out$numerator_flag, out$denominator_flag)
  
  out
}

############################################################
# ---- File locations ----
############################################################

project_dir <- "C:/Users/pmers/OneDrive/Desktop/professional/FHIR-to-HEDIS"

patient_tables_dir <- file.path(project_dir, "PatientTables")
results_dir <- file.path(project_dir, "results")

dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

############################################################
# ---- Load patient tables ----
############################################################

setwd(patient_tables_dir)

encounters    <- readRDS("encounters_dfx")
patients      <- readRDS("patients_dfx")
conditions    <- readRDS("conditions_dfx")
observations  <- readRDS("observations_dfx")
procedures    <- readRDS("procedures_dfx")

############################################################
# ---- Standardize IDs ----
############################################################

strip_uuid <- function(x) {
  sub("^urn:uuid:", "", x)
}

encounters$patient_id   <- strip_uuid(encounters$patient_id)
conditions$patient_id   <- strip_uuid(conditions$patient_id)
observations$patient_id <- strip_uuid(observations$patient_id)
patients$patient_id     <- strip_uuid(patients$patient_id)
procedures$patient_id   <- strip_uuid(procedures$patient_id)

############################################################
# ---- Standardize dates ----
############################################################

patients$birth_date <- as.Date(patients$birth_date)

conditions$onset_date <- as.Date(substr(conditions$onset_date, 1, 10))
conditions$recorded_date <- as.Date(substr(conditions$recorded_date, 1, 10))

observations$effective_date <- as.Date(substr(observations$effective_date, 1, 10))

procedures$performed_date <- as.Date(substr(procedures$performed_date, 1, 10))

############################################################
# ---- Add demo sector field ----
############################################################

set.seed(123)

patients$sector <- sample(
  c("red", "orange", "blue", "purple"),
  size = nrow(patients),
  replace = TRUE
)

############################################################
# ---- Measurement years ----
############################################################

measurement_years <- c("2012", "2013", "2014", "2015")

hedis_results <- data.frame()
measure_summary <- data.frame()

############################################################
# ---- Main measure loop ----
############################################################

for (measurement_year in measurement_years) {
  
  cat("\nProcessing measurement year:", measurement_year, "\n")
  
  dates <- make_dates(measurement_year)
  
  measurement_start <- dates$start
  measurement_end   <- dates$end
  
  ##########################################################
  # Patient age as of measurement year end
  ##########################################################
  
  patients_year <- patients
  
  patients_year$age <- floor(
    as.numeric(measurement_end - patients_year$birth_date) / 365.25
  )
  
  patients_year <- patients_year[
    !is.na(patients_year$age) & patients_year$age >= 0,
  ]
  
  ##########################################################
  # Measure 1: A1C Testing Demo
  ##########################################################
  
  diabetes_pts <- unique(
    conditions$patient_id[
      grepl("diabetes|diabetic", conditions$condition_display, ignore.case = TRUE) &
        (
          (!is.na(conditions$recorded_date) &
             conditions$recorded_date >= dates$prior1 &
             conditions$recorded_date <= measurement_end) |
            (!is.na(conditions$onset_date) &
               conditions$onset_date <= measurement_end)
        )
    ]
  )
  
  a1c_tests <- unique(
    observations$patient_id[
      grepl("hemoglobin a1c|hba1c|a1c", observations$observation_display, ignore.case = TRUE) &
        !is.na(observations$effective_date) &
        observations$effective_date >= measurement_start &
        observations$effective_date <= measurement_end
    ]
  )
  
  hedis_a1c <- data.frame(
    measurement_year  = dates$measurement_year,
    measure_id        = "A1C_TESTING_DEMO",
    patient_id        = patients_year$patient_id,
    sector            = patients_year$sector,
    denominator_flag  = patients_year$patient_id %in% diabetes_pts,
    numerator_flag    = patients_year$patient_id %in% a1c_tests,
    exclusion_flag    = FALSE
  )
  
  hedis_a1c$gap_flag <- with(
    hedis_a1c,
    denominator_flag & !numerator_flag & !exclusion_flag
  )
  
  a1c_summary <- summarize_measure(hedis_a1c)
  
  ##########################################################
  # Measure 2: BP Demo
  ##########################################################
  
  htn_pts <- unique(
    conditions$patient_id[
      grepl("hypertension", conditions$condition_display, ignore.case = TRUE) &
        (
          (!is.na(conditions$recorded_date) &
             conditions$recorded_date <= measurement_end) |
            (!is.na(conditions$onset_date) &
               conditions$onset_date <= measurement_end)
        )
    ]
  )
  
  bp_pts <- unique(
    observations$patient_id[
      grepl("systolic|diastolic|blood pressure", observations$observation_display, ignore.case = TRUE) &
        !is.na(observations$effective_date) &
        observations$effective_date >= measurement_start &
        observations$effective_date <= measurement_end
    ]
  )
  
  hedis_bp <- data.frame(
    measurement_year  = dates$measurement_year,
    measure_id        = "BP_DEMO",
    patient_id        = patients_year$patient_id,
    sector            = patients_year$sector,
    denominator_flag  = patients_year$patient_id %in% htn_pts &
      patients_year$age >= 18 &
      patients_year$age <= 85,
    numerator_flag    = patients_year$patient_id %in% bp_pts &
      patients_year$patient_id %in% htn_pts &
      patients_year$age >= 18 &
      patients_year$age <= 85,
    exclusion_flag    = FALSE
  )
  
  hedis_bp$gap_flag <- with(
    hedis_bp,
    denominator_flag & !numerator_flag & !exclusion_flag
  )
  
  bp_summary <- summarize_measure(hedis_bp)
  
  ##########################################################
  # Measure 3: CCS Demo
  ##########################################################
  
  ccs_screen_pts <- unique(
    procedures$patient_id[
      grepl("colon|colonoscopy|colorectal|fecal|fit|sigmoidoscopy",
            procedures$procedure_display,
            ignore.case = TRUE) &
        !is.na(procedures$performed_date) &
        procedures$performed_date >= dates$prior10 &
        procedures$performed_date <= measurement_end
    ]
  )
  
  hedis_ccs <- data.frame(
    measurement_year  = dates$measurement_year,
    measure_id        = "CCS_DEMO",
    patient_id        = patients_year$patient_id,
    sector            = patients_year$sector,
    denominator_flag  = patients_year$age >= 45 & patients_year$age <= 75,
    numerator_flag    = patients_year$patient_id %in% ccs_screen_pts,
    exclusion_flag    = FALSE
  )
  
  hedis_ccs$gap_flag <- with(
    hedis_ccs,
    denominator_flag & !numerator_flag & !exclusion_flag
  )
  
  ccs_summary <- summarize_measure(hedis_ccs)
  
  ##########################################################
  # Measure 4: BCS Demo
  ##########################################################
  
  bcs_screen_pts <- unique(c(
    procedures$patient_id[
      grepl("mammogram|mammography|breast screening",
            procedures$procedure_display,
            ignore.case = TRUE) &
        !is.na(procedures$performed_date) &
        procedures$performed_date >= dates$prior2 &
        procedures$performed_date <= measurement_end
    ],
    observations$patient_id[
      grepl("mammogram|mammography|breast screening",
            observations$observation_display,
            ignore.case = TRUE) &
        !is.na(observations$effective_date) &
        observations$effective_date >= dates$prior2 &
        observations$effective_date <= measurement_end
    ]
  ))
  
  hedis_bcs <- data.frame(
    measurement_year  = dates$measurement_year,
    measure_id        = "BCS_DEMO",
    patient_id        = patients_year$patient_id,
    sector            = patients_year$sector,
    denominator_flag  = patients_year$gender == "female" &
      patients_year$age >= 50 &
      patients_year$age <= 74,
    numerator_flag    = patients_year$patient_id %in% bcs_screen_pts,
    exclusion_flag    = FALSE
  )
  
  hedis_bcs$gap_flag <- with(
    hedis_bcs,
    denominator_flag & !numerator_flag & !exclusion_flag
  )
  
  bcs_summary <- summarize_measure(hedis_bcs)
  
  ##########################################################
  # Combine year results
  ##########################################################
  
  hedis_results_year <- rbind(
    hedis_a1c,
    hedis_ccs,
    hedis_bcs,
    hedis_bp
  )
  
  measure_summary_year <- rbind(
    a1c_summary,
    ccs_summary,
    bcs_summary,
    bp_summary
  )
  
  hedis_results <- rbind(hedis_results, hedis_results_year)
  measure_summary <- rbind(measure_summary, measure_summary_year)
  
  cat("Finished year:", measurement_year, "\n")
}

############################################################
# ---- Save outputs ----
############################################################

write.csv(
  hedis_results,
  file = file.path(results_dir, "hedis_results.csv"),
  row.names = FALSE
)

write.csv(
  measure_summary,
  file = file.path(results_dir, "measure_summary.csv"),
  row.names = FALSE
)

write.csv(
  patients,
  file = file.path(results_dir, "patients.csv"),
  row.names = FALSE
)

write.csv(
  observations,
  file = file.path(results_dir, "observations.csv"),
  row.names = FALSE
)

write.csv(
  conditions,
  file = file.path(results_dir, "conditions.csv"),
  row.names = FALSE
)

############################################################
# ---- Final check ----
############################################################

cat("\nDone.\n")
cat("Patient-level HEDIS rows:", nrow(hedis_results), "\n")
cat("Summary rows:", nrow(measure_summary), "\n")
cat("Results saved to:", normalizePath(results_dir), "\n")

print(measure_summary)