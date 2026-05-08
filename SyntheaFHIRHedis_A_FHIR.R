############################################################
# Project startup: package loading + mockData extraction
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

# Install missing packages, then load all packages
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  
  library(pkg, character.only = TRUE)
}

############################################################
# ---- Working directory ----
############################################################

project_dir <- "C:/Users/pmers/OneDrive/Desktop/professional/FHIR-to-HEDIS"

if (!dir.exists(project_dir)) {
  stop("Project directory does not exist: ", project_dir)
}

setwd(project_dir)

############################################################
# ---- Archive setup ----
############################################################

outer_archive <- "mockData.gz"

if (!file.exists(outer_archive)) {
  stop("Archive not found: ", outer_archive)
}

# Inspect the outer archive before extracting
files_inside <- untar(outer_archive, list = TRUE)

cat("Files inside outer archive:\n")
print(head(files_inside, 20))

############################################################
# ---- Extract outer archive into level1 ----
############################################################

level1_dir <- "level1"

dir.create(level1_dir, showWarnings = FALSE)

untar(
  tarfile = outer_archive,
  exdir   = level1_dir
)

############################################################
# ---- Locate nested .tar.gz archives ----
############################################################

inner_archives <- list.files(
  path       = level1_dir,
  pattern    = "\\.tar\\.gz$",
  recursive  = TRUE,
  full.names = TRUE
)

cat("Number of inner archives found:", length(inner_archives), "\n")

if (length(inner_archives) == 0) {
  stop("No inner .tar.gz archives found inside ", level1_dir)
}

print(head(inner_archives))

############################################################
# ---- Extract FHIR files from the first inner archive ----
############################################################

level2_sample_dir <- "level2_sample"

dir.create(level2_sample_dir, showWarnings = FALSE)

# List files inside the first inner archive once
inner_files <- untar(inner_archives[1], list = TRUE)

# Keep only files/folders with "fhir" in the path/name
fhir_files <- inner_files[
  grepl("fhir", inner_files, ignore.case = TRUE)
]

cat("FHIR-related files found in first inner archive:", length(fhir_files), "\n")

if (length(fhir_files) == 0) {
  stop("No FHIR-related files found in: ", inner_archives[1])
}

untar(
  tarfile = inner_archives[1],
  exdir   = level2_sample_dir,
  files   = fhir_files
)

############################################################
# ---- Remove unwanted folders from extracted sample ----
############################################################

folders_to_remove <- file.path(
  level2_sample_dir,
  c("CCDA", "csv")
)

for (folder in folders_to_remove) {
  if (dir.exists(folder)) {
    unlink(folder, recursive = TRUE)
    cat("Removed folder:", folder, "\n")
  }
}

############################################################
# ---- Quick verification ----
############################################################

cat("\nExtraction complete.\n")
cat("Sample output folder:", normalizePath(level2_sample_dir), "\n")

extracted_files <- list.files(
  level2_sample_dir,
  recursive = TRUE,
  full.names = TRUE
)

cat("Total extracted files:", length(extracted_files), "\n")
print(head(extracted_files, 20))

system('"C:/Program Files/Git/bin/git.exe" config user.name "Paul Mersiovsky"')
system('"C:/Program Files/Git/bin/git.exe" config user.email "pmersi@sbcglobal.net"')
system('"C:/Program Files/Git/bin/git.exe" config --list')
