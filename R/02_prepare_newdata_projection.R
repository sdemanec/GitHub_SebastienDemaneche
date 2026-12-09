
####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 02_prepare_newdata_projection.R
# PURPOSE: Prepare new-year data for projection onto reference PCA 2020.
#
# VERSION: 2026-12-09
####################################################################################################

# ================================================================================================
# 1. INITIALIZATION
# ================================================================================================

source("./R/common/config.R")
source("./R/common/function.R")

message("Preparing new data for projection...")

# ================================================================================================
# 2. LOAD COUNTRY ANONYMISATION REFERENCE
# ================================================================================================

REF_TRSC_countriesano <- readRDS(
  file.path(DIR_RESULTS, "REF_TRSC_countriesano.RDS")
)

# ================================================================================================
# 3. READ NEW DATA
# ================================================================================================

New_DATA <- read_csv(FILE_PROJECTION)
print(head(New_DATA))
message("New dataset dimensions: ", paste(dim(New_DATA), collapse = " x "))

# ================================================================================================
# 4. VALIDATE INPUT DATA
# ================================================================================================

check_required_columns (New_DATA,c("Country_area",
                                       "Year",
                                       "Year_max",
                                       "Scientific_estimates",
                                       "LSF",
                                       PCA_VARIABLES[-1]),
                        data_name = "New Data")

if (anyNA(New_DATA$Country_area)) {
  stop("Missing Country_area identifiers in new data.")
}

if (anyDuplicated(New_DATA$Country_area)) {
  stop("Duplicate Country_area identifiers in new data.")
}

# ================================================================================================
# 5. MERGE WITH ANONYMISED COUNTRY REFERENCE
# ================================================================================================

New_DATA <- anonymise_countries(New_DATA,REF_TRSC_countriesano)
print(head(New_DATA))

# ================================================================================================
# 6. SELECT AND ORDER VARIABLES
# ================================================================================================

New_DATA <- New_DATA[
  ,
  c(metadata_variables, PCA_VARIABLES[-1]),
  drop = FALSE
]

New_DATA <- New_DATA[
  order(New_DATA$Country_area_ano),
]

rownames(New_DATA) <- New_DATA$Country_area_ano
print(head(New_DATA))

# ================================================================================================
# 7. PREPARE PCA DATASET
# ================================================================================================

New_DATA_PCA <- New_DATA[
  ,
  PCA_VARIABLES,
  drop = FALSE
]

rownames(New_DATA_PCA) <- New_DATA$Country_area_ano
print(head(New_DATA_PCA))

# ================================================================================================
# 8. CHECK COMPATIBILITY WITH REFERENCE PCA
# ================================================================================================

DATA_ref2020_PCA <- readRDS(
  file.path(DIR_RESULTS, "DATA_ref2020_PCA.RDS")
)

if (!identical(
  colnames(New_DATA_PCA),
  colnames(DATA_ref2020_PCA)
)) {
  
  stop(
    "PCA variables are not identical between reference 2020 and new data."
  )
}

if (!identical(
  class(New_DATA_PCA),
  class(DATA_ref2020_PCA)
)) {
  
  warning(
    "Data frame classes differ between reference and new data."
  )
}

for (var in PCA_VARIABLES) {
  
  if (!is.numeric(New_DATA_PCA[[var]])) {
    
    stop(
      paste(
        "Non-numeric variable detected in new PCA dataset:",
        var
      )
    )
  }
}

# ================================================================================================
# 9. SAVE PREPARED DATA
# ================================================================================================

saveRDS(
  New_DATA,
  file.path(DIR_RESULTS, "New_DATA_prepared.RDS")
)

saveRDS(
  New_DATA_PCA,
  file.path(DIR_RESULTS, "New_DATA_PCA.RDS")
)

write.csv(
  New_DATA,
  file.path(DIR_TABLES, "New_DATA_prepared.csv"),
  row.names = FALSE
)

write.csv(
  New_DATA_PCA,
  file.path(DIR_TABLES, "New_DATA_PCA.csv"),
  row.names = TRUE
)

# ================================================================================================
# 11. FINALIZATION
# ================================================================================================

message("New data successfully prepared.")
message("Individuals: ", nrow(New_DATA_PCA))
message("PCA variables: ", ncol(New_DATA_PCA))
message("Missing values: ", sum(is.na(New_DATA_PCA)))
message("PCA compatibility with reference 2020: OK")

cleanMem()