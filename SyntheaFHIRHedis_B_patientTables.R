############################################################
# FHIR Bundle Parser + Patient Table Builder
############################################################

# ---- Packages ----

packages <- c(
  "glmnet",
  "dplyr",
  "ggplot2",
  "quantmod",
  "crypto2",
  "binancer",
  "lubridate",
  "randomForest",
  "data.table",
  "TTR",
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

# Null-coalescing helper:
# Returns x unless x is NULL or length 0; otherwise returns y
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

# Extracts the final ID from a FHIR reference like "Patient/123"
get_ref_id <- function(ref) {
  if (is.null(ref) || length(ref) == 0) return(NA_character_)
  sub("^.*/", "", ref)
}

# Safely extracts the first coding object from a FHIR CodeableConcept
get_coding <- function(code_obj) {
  coding <- code_obj$coding[[1]] %||% list()
  
  list(
    system  = coding$system %||% NA_character_,
    code    = coding$code %||% NA_character_,
    display = coding$display %||% code_obj$text %||% NA_character_
  )
}

############################################################
# ---- Main parser function ----
############################################################

parse_bundle_to_dfs <- function(file) {
  
  bundle <- fromJSON(file, simplifyVector = FALSE)
  resources <- lapply(bundle$entry, function(e) e$resource)
  
  # ---- Patients ----
  
  patients_df <- rbindlist(lapply(resources, function(r) {
    if (r$resourceType != "Patient") return(NULL)
    
    data.table(
      patient_id = r$id %||% NA_character_,
      gender     = r$gender %||% NA_character_,
      birth_date = r$birthDate %||% NA_character_
    )
  }), fill = TRUE)
  
  # ---- Encounters ----
  
  encounters_df <- rbindlist(lapply(resources, function(r) {
    if (r$resourceType != "Encounter") return(NULL)
    
    coding <- get_coding(r$type[[1]] %||% list())
    
    data.table(
      encounter_id = r$id %||% NA_character_,
      patient_id   = get_ref_id(r$subject$reference %||% NA_character_),
      status       = r$status %||% NA_character_,
      class_code   = r$class$code %||% NA_character_,
      type_code    = coding$code,
      type_display = coding$display,
      start_date   = r$period$start %||% NA_character_,
      end_date     = r$period$end %||% NA_character_
    )
  }), fill = TRUE)
  
  # ---- Conditions ----
  
  conditions_df <- rbindlist(lapply(resources, function(r) {
    if (r$resourceType != "Condition") return(NULL)
    
    coding <- get_coding(r$code %||% list())
    
    data.table(
      condition_id      = r$id %||% NA_character_,
      patient_id        = get_ref_id(r$subject$reference %||% NA_character_),
      encounter_id      = get_ref_id(r$encounter$reference %||% NA_character_),
      clinical_status   = r$clinicalStatus %||% NA_character_,
      code_system       = coding$system,
      condition_code    = coding$code,
      condition_display = coding$display,
      onset_date        = r$onsetDateTime %||% NA_character_,
      recorded_date     = r$recordedDate %||% NA_character_
    )
  }), fill = TRUE)
  
  # ---- Observations ----
  
  observations_df <- rbindlist(lapply(resources, function(r) {
    if (r$resourceType != "Observation") return(NULL)
    
    coding <- get_coding(r$code %||% list())
    
    value <- r$valueQuantity$value %||%
      r$valueCodeableConcept$text %||%
      r$valueString %||%
      NA_character_
    
    unit <- r$valueQuantity$unit %||% NA_character_
    
    data.table(
      observation_id      = r$id %||% NA_character_,
      patient_id          = get_ref_id(r$subject$reference %||% NA_character_),
      encounter_id        = get_ref_id(r$encounter$reference %||% NA_character_),
      status              = r$status %||% NA_character_,
      code_system         = coding$system,
      observation_code    = coding$code,
      observation_display = coding$display,
      value               = as.character(value),
      unit                = unit,
      effective_date      = r$effectiveDateTime %||% NA_character_,
      issued_date         = r$issued %||% NA_character_
    )
  }), fill = TRUE)
  
  # ---- Procedures ----
  
  procedures_df <- rbindlist(lapply(resources, function(r) {
    if (r$resourceType != "Procedure") return(NULL)
    
    coding <- get_coding(r$code %||% list())
    
    data.table(
      procedure_id      = r$id %||% NA_character_,
      patient_id        = get_ref_id(r$subject$reference %||% NA_character_),
      encounter_id      = get_ref_id(r$encounter$reference %||% NA_character_),
      status            = r$status %||% NA_character_,
      code_system       = coding$system,
      procedure_code    = coding$code,
      procedure_display = coding$display,
      performed_date    = r$performedDateTime %||%
        r$performedPeriod$start %||%
        NA_character_
    )
  }), fill = TRUE)
  
  list(
    patients     = patients_df,
    encounters   = encounters_df,
    conditions   = conditions_df,
    observations = observations_df,
    procedures   = procedures_df
  )
}

############################################################
# ---- File locations ----
############################################################

project_dir <- "C:/Users/pmers/OneDrive/Desktop/professional/FHIR-to-HEDIS"

fhir_dir <- file.path(
  project_dir,
  "level2_sample",
  "output_1",
  "fhir"
)

output_dir <- file.path(
  project_dir,
  "PatientTables"
)

if (!dir.exists(fhir_dir)) {
  stop("FHIR directory does not exist: ", fhir_dir)
}

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

############################################################
# ---- Locate FHIR files ----
############################################################

fhir_files <- list.files(
  path       = fhir_dir,
  recursive  = TRUE,
  full.names = TRUE
)

nfiles <- length(fhir_files)

cat("FHIR files found:", nfiles, "\n")

if (nfiles == 0) {
  stop("No FHIR files found in: ", fhir_dir)
}

############################################################
# ---- Choose file range to process ----
############################################################

# Edit these two values when you want to process a specific chunk.
start_n <- 130791
end_n   <- nfiles

if (start_n < 1 || start_n > nfiles) {
  stop("start_n is outside the available file range.")
}

if (end_n < start_n || end_n > nfiles) {
  stop("end_n is outside the available file range.")
}

files_to_process <- fhir_files[start_n:end_n]

cat("Processing files", start_n, "through", end_n, "\n")
cat("Number of files to process:", length(files_to_process), "\n")

############################################################
# ---- Parse FHIR bundles ----
############################################################

parsed_list <- vector("list", length(files_to_process))

for (i in seq_along(files_to_process)) {
  
  file_index <- start_n + i - 1
  
  cat("Processing", file_index, "of", nfiles, ":", files_to_process[i], "\n")
  
  parsed_list[[i]] <- parse_bundle_to_dfs(files_to_process[i])
}

############################################################
# ---- Combine parsed tables ----
############################################################

patients_dfx <- rbindlist(
  lapply(parsed_list, `[[`, "patients"),
  fill = TRUE
)

encounters_dfx <- rbindlist(
  lapply(parsed_list, `[[`, "encounters"),
  fill = TRUE
)

conditions_dfx <- rbindlist(
  lapply(parsed_list, `[[`, "conditions"),
  fill = TRUE
)

observations_dfx <- rbindlist(
  lapply(parsed_list, `[[`, "observations"),
  fill = TRUE
)

procedures_dfx <- rbindlist(
  lapply(parsed_list, `[[`, "procedures"),
  fill = TRUE
)

############################################################
# ---- Optionally append previous saved tables ----
############################################################

append_existing <- TRUE

append_if_exists <- function(new_dt, file_name, dir_path) {
  
  file_path <- file.path(dir_path, file_name)
  
  if (!file.exists(file_path)) {
    return(new_dt)
  }
  
  old_dt <- readRDS(file_path)
  
  rbindlist(
    list(old_dt, new_dt),
    fill = TRUE
  )
}

if (append_existing) {
  
  encounters_dfx <- append_if_exists(encounters_dfx, "encounters_dfx", output_dir)
  patients_dfx <- append_if_exists(patients_dfx, "patients_dfx", output_dir)
  conditions_dfx <- append_if_exists(conditions_dfx, "conditions_dfx", output_dir)
  observations_dfx <- append_if_exists(observations_dfx, "observations_dfx", output_dir)
  procedures_dfx <- append_if_exists(procedures_dfx, "procedures_dfx", output_dir)
}

############################################################
# ---- Save final tables ----
############################################################

saveRDS(encounters_dfx, file = file.path(output_dir, "encounters_dfx"))
saveRDS(patients_dfx, file = file.path(output_dir, "patients_dfx"))
saveRDS(conditions_dfx, file = file.path(output_dir, "conditions_dfx"))
saveRDS(observations_dfx, file = file.path(output_dir, "observations_dfx"))
saveRDS(procedures_dfx, file = file.path(output_dir, "procedures_dfx"))

############################################################
# ---- Row count summary ----
############################################################

row_summary <- data.frame(
  table = c(
    "patients",
    "encounters",
    "conditions",
    "observations",
    "procedures"
  ),
  rows = c(
    nrow(patients_dfx),
    nrow(encounters_dfx),
    nrow(conditions_dfx),
    nrow(observations_dfx),
    nrow(procedures_dfx)
  )
)

print(row_summary)

cat("\nDone. Tables saved to:\n")
cat(normalizePath(output_dir), "\n")