
####################################################################################################
# Author: Sebastien Demaneche
# DATA INCOMPLETENESS RISK ANALYSIS
# Data preparation - Reference 2020 and Projection 2025
# Version 20261202
#
# PURPOSE:
#   Import, validate and prepare source datasets.
#   2020 defines the reference population and PCA structure.
#   2025 observations will subsequently be projected into
#   the existing 2020 PCA space.
#
# METHODOLOGICAL PRINCIPLES:
#   - 2020 remains the reference dataset.
#   - 2025 is exclusively a projection dataset.
#   - The same 24 active variables are used in both datasets.
#   - Country_area_clust is retained.
#   - No PCA or HCPC is performed in this script.
####################################################################################################


# ================================================================================================
# 01. INITIALIZATION
# ================================================================================================

graphics.off()

project_dir <- getwd()

required_directories <- c(
  "Data",
  "R",
  "control",
  "outputs"
)

missing_directories <- required_directories[
  !dir.exists(file.path(project_dir, required_directories))
]

if (length(missing_directories) > 0) {
  stop(
    "Missing project directories: ",
    paste(missing_directories, collapse = ", "),
    "\nOpen the RStudio project from its root directory."
  )
}


# ================================================================================================
# 02. CONFIGURATION
# ================================================================================================

data_dir <- file.path(project_dir, "Data")

source_files <- c(
  Transcoding = file.path(
    data_dir,
    "REF_TRANSCODAGE_Countriesanonymised.csv"
  ),
  Reference_2020 = file.path(
    data_dir,
    "Perc_of_vessels_complet_basisData2020.csv"
  ),
  Projection_2025 = file.path(
    data_dir,
    "Perc_of_vessels_complet_2025.csv"
  )
)


# ================================================================================================
# 03. SOURCE FILE VALIDATION
# ================================================================================================

file_status <- data.frame(
  Dataset = names(source_files),
  Available = file.exists(source_files)
)

print(file_status)

if (!all(file_status$Available)) {
  stop("One or more source files are missing.")
}


# ================================================================================================
# 04. DATA IMPORT
# ================================================================================================

read_source <- function(path) {
  
  read.csv(
    file = path,
    header = TRUE,
    sep = ";",
    dec = ".",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
}

REF_TRSC_ano <- read_source(source_files["Transcoding"])
TABLE_2020 <- read_source(source_files["Reference_2020"])
TABLE_2025 <- read_source(source_files["Projection_2025"])


# ================================================================================================
# 05. INITIAL STRUCTURAL VALIDATION
# ================================================================================================

datasets <- list(
  Transcoding = REF_TRSC_ano,
  Reference_2020 = TABLE_2020,
  Projection_2025 = TABLE_2025
)

dataset_summary <- data.frame(
  Dataset = names(datasets),
  Rows = vapply(datasets, nrow, integer(1)),
  Columns = vapply(datasets, ncol, integer(1))
)

print(dataset_summary)


# ================================================================================================
# 06. IDENTIFIER VALIDATION
# ================================================================================================

required_id <- "Country_area"

check_identifiers <- function(data, dataset_name) {
  
  if (!required_id %in% names(data)) {
    stop(
      "Missing Country_area identifier in dataset: ",
      dataset_name
    )
  }
  
  identifiers <- trimws(as.character(data[[required_id]]))
  
  valid_ids <- identifiers[
    !is.na(identifiers) & identifiers != ""
  ]
  
  data.frame(
    Dataset = dataset_name,
    Observations = nrow(data),
    Missing_ID = sum(is.na(identifiers) | identifiers == ""),
    Duplicate_ID = sum(duplicated(valid_ids))
  )
}

identifier_summary <- do.call(
  rbind,
  lapply(names(datasets), function(dataset_name) {
    check_identifiers(datasets[[dataset_name]], dataset_name)
  })
)

print(identifier_summary)

if (any(identifier_summary$Missing_ID > 0)) {
  stop("Missing or empty Country_area identifiers detected.")
}

if (any(identifier_summary$Duplicate_ID > 0)) {
  stop("Duplicate Country_area identifiers detected.")
}


# ================================================================================================
# 07. TRANSCODING VALIDATION
# ================================================================================================

required_mapping_variables <- c(
  "Country_area",
  "Country_area_ano",
  "Country_area_clust"
)

if (!all(required_mapping_variables %in% names(REF_TRSC_ano))) {
  stop("Required transcoding variables are missing.")
}

mapping_ids <- as.character(REF_TRSC_ano$Country_area)
mapping_ano <- as.character(REF_TRSC_ano$Country_area_ano)

if (anyNA(mapping_ids) || any(trimws(mapping_ids) == "")) {
  stop("Missing identifiers in transcoding table.")
}

if (anyNA(mapping_ano) || any(trimws(mapping_ano) == "")) {
  stop("Missing anonymized identifiers in transcoding table.")
}

if (anyDuplicated(mapping_ids) > 0) {
  stop("Duplicate original identifiers in transcoding table.")
}

if (anyDuplicated(mapping_ano) > 0) {
  stop("Duplicate anonymized identifiers in transcoding table.")
}

if (anyNA(REF_TRSC_ano$Country_area_clust) ||
    any(trimws(as.character(REF_TRSC_ano$Country_area_clust)) == "")) {
  stop("Missing cluster identifiers in transcoding table.")
}

cat("\nTranscoding validation: PASS\n")


# ================================================================================================
# 08. PCA VARIABLE DEFINITION
# ================================================================================================

# Supplementary qualitative variable
supplementary_variables <- "Year"

# Active quantitative variables
active_variables <- c(
  
  # Cluster 1
  "CL1_ACT",
  "CL1_1-9",
  "CL1_10-49",
  "CL1_50-99",
  "CL1_100-149",
  "CL1_p150",
  
  # Cluster 2
  "CL2_ACT",
  "CL2_1-9",
  "CL2_10-49",
  "CL2_50-99",
  "CL2_100-149",
  "CL2_p150",
  
  # Cluster 3
  "CL3_ACT",
  "CL3_1-9",
  "CL3_10-49",
  "CL3_50-99",
  "CL3_100-149",
  "CL3_p150",
  
  # Cluster 4
  "CL4_ACT",
  "CL4_1-9",
  "CL4_10-49",
  "CL4_50-99",
  "CL4_100-149",
  "CL4_p150"
)

pca_variables <- c(
  supplementary_variables,
  active_variables
)

cat("\nNumber of active variables:", length(active_variables), "\n")
cat("Number of supplementary variables:", length(supplementary_variables), "\n")


# ================================================================================================
# 09. VARIABLE CONSISTENCY
# ================================================================================================

for (dataset_name in c("Reference_2020", "Projection_2025")) {
  
  data <- datasets[[dataset_name]]
  
  missing_variables <- setdiff(
    pca_variables,
    names(data)
  )
  
  if (length(missing_variables) > 0) {
    stop(
      "Missing PCA variables in ",
      dataset_name,
      ": ",
      paste(missing_variables, collapse = ", ")
    )
  }
  
}

numeric_checks <- data.frame(
  Variable = active_variables,
  Numeric_2020 = vapply(
    TABLE_2020[active_variables],
    is.numeric,
    logical(1)
  ),
  Numeric_2025 = vapply(
    TABLE_2025[active_variables],
    is.numeric,
    logical(1)
  )
)

print(numeric_checks)

if (!all(numeric_checks$Numeric_2020) ||
    !all(numeric_checks$Numeric_2025)) {
  stop("Some active PCA variables are not numeric.")
}

if (!is.atomic(TABLE_2020$Year) ||
    !is.atomic(TABLE_2025$Year)) {
  stop("Invalid Year variable.")
}


# ================================================================================================
# 10. DATASET PREPARATION AND TRANSCODING
# ================================================================================================

prepare_dataset <- function(data, mapping, dataset_name) {
  
  index <- match(
    as.character(data$Country_area),
    as.character(mapping$Country_area)
  )
  
  unmatched <- is.na(index)
  
  if (any(unmatched)) {
    stop(
      dataset_name,
      ": ",
      sum(unmatched),
      " identifiers could not be matched."
    )
  }
  
  result <- data
  
  # Retrieve anonymized identifiers
  result$Country_area_ano <- mapping$Country_area_ano[index]
  
  # Retrieve reference cluster identifiers
  result$Country_area_clust <- mapping$Country_area_clust[index]
  
  # Replace original identifier with anonymized identifier
  result$Country_area <- result$Country_area_ano
  
  # Remove redundant column
  result$Country_area_ano <- NULL
  
  result
}

DATA_2020 <- prepare_dataset(
  TABLE_2020,
  REF_TRSC_ano,
  "Reference 2020"
)

DATA_2025 <- prepare_dataset(
  TABLE_2025,
  REF_TRSC_ano,
  "Projection 2025"
)


# ================================================================================================
# 11. FINAL DATASET VALIDATION
# ================================================================================================

prepared_datasets <- list(
  Reference_2020 = DATA_2020,
  Projection_2025 = DATA_2025
)

prepared_summary <- data.frame(
  Dataset = names(prepared_datasets),
  
  Observations = vapply(
    prepared_datasets,
    nrow,
    integer(1)
  ),
  
  Unique_identifiers = vapply(
    prepared_datasets,
    function(x) length(unique(x$Country_area)),
    integer(1)
  ),
  
  Missing_identifiers = vapply(
    prepared_datasets,
    function(x) sum(is.na(x$Country_area)),
    integer(1)
  )
)

print(prepared_summary)

if (any(prepared_summary$Observations !=
        prepared_summary$Unique_identifiers)) {
  stop("Duplicate anonymized identifiers detected.")
}

if (any(prepared_summary$Missing_identifiers > 0)) {
  stop("Missing anonymized identifiers detected.")
}


# ================================================================================================
# 12. PCA INPUT PREPARATION
# ================================================================================================

ACP_INPUT_2020 <- DATA_2020[
  ,
  c("Country_area", pca_variables),
  drop = FALSE
]

ACP_INPUT_2025 <- DATA_2025[
  ,
  c("Country_area", pca_variables),
  drop = FALSE
]

# Year remains supplementary and qualitative
ACP_INPUT_2020$Year <- as.factor(ACP_INPUT_2020$Year)
ACP_INPUT_2025$Year <- as.factor(ACP_INPUT_2025$Year)

# Preserve anonymized identifiers as row names
rownames(ACP_INPUT_2020) <- ACP_INPUT_2020$Country_area
rownames(ACP_INPUT_2025) <- ACP_INPUT_2025$Country_area

# Remove identifiers from analytical inputs
ACP_INPUT_2020$Country_area <- NULL
ACP_INPUT_2025$Country_area <- NULL

# Extract active quantitative variables
PCA_DATA_2020 <- ACP_INPUT_2020[
  ,
  active_variables,
  drop = FALSE
]

PCA_DATA_2025 <- ACP_INPUT_2025[
  ,
  active_variables,
  drop = FALSE
]


# ================================================================================================
# 13. PCA INPUT QUALITY CHECKS
# ================================================================================================

pca_input_summary <- data.frame(
  Dataset = c("Reference 2020", "Projection 2025"),
  
  Observations = c(
    nrow(PCA_DATA_2020),
    nrow(PCA_DATA_2025)
  ),
  
  Active_variables = c(
    ncol(PCA_DATA_2020),
    ncol(PCA_DATA_2025)
  ),
  
  Missing_values = c(
    sum(is.na(PCA_DATA_2020)),
    sum(is.na(PCA_DATA_2025))
  )
)

print(pca_input_summary)

if (!identical(
  names(PCA_DATA_2020),
  names(PCA_DATA_2025)
)) {
  stop("2020 and 2025 PCA input structures are not identical.")
}

if (any(colSums(!is.na(PCA_DATA_2020)) == 0)) {
  stop("At least one active variable is entirely missing in 2020.")
}

if (any(colSums(!is.na(PCA_DATA_2025)) == 0)) {
  stop("At least one active variable is entirely missing in 2025.")
}


# ================================================================================================
# 14. FINAL SUMMARY
# ================================================================================================

cat("\n============================================================\n")
cat("DATA PREPARATION COMPLETED\n")
cat("============================================================\n")

cat("\nReference 2020 observations:", nrow(DATA_2020), "\n")
cat("Projection 2025 observations:", nrow(DATA_2025), "\n")

cat("\nNumber of active variables:", length(active_variables), "\n")

cat(
  "\nMissing values in PCA reference input:",
  sum(is.na(PCA_DATA_2020)),
  "\n"
)

cat(
  "Missing values in PCA projection input:",
  sum(is.na(PCA_DATA_2025)),
  "\n"
)

cat("\nReference cluster identifiers retained:\n")
print(sort(unique(DATA_2020$Country_area_clust)))

cat("\nNo PCA or HCPC calculation has been performed.\n")
cat("2020 remains the reference dataset.\n")
cat("2025 is prepared for subsequent projection.\n")

cat("\n============================================================\n")

