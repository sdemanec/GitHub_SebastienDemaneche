

####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: MULTIVARIATE DATA INCOMPLETENESS RISK ANALYSIS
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
  file.path(PATH_RESULTS, "REF_TRSC_countriesano.RDS")
)

# ================================================================================================
# 3. READ NEW DATA
# ================================================================================================

New_DATA <- read.csv(
  file = PATH_DATA_NEW,
  header = TRUE,
  sep = ";",
  dec = ".",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

message("New dataset dimensions: ", paste(dim(New_DATA), collapse = " x "))

# ================================================================================================
# 4. VALIDATE INPUT DATA
# ================================================================================================

check_required_columns(
  data = New_DATA,
  required_columns = c(
    "Country_area",
    "Year",
    "Year_max",
    "Scientific_estimates",
    "LSF"
  ),
  data_name = "New data"
)

if (anyNA(New_DATA$Country_area)) {
  stop("Missing Country_area identifiers in new data.")
}

if (anyDuplicated(New_DATA$Country_area)) {
  stop("Duplicate Country_area identifiers in new data.")
}

# ================================================================================================
# 5. MERGE WITH ANONYMISED COUNTRY REFERENCE
# ================================================================================================

New_DATA <- merge(
  New_DATA,
  REF_TRSC_countriesano,
  by = "Country_area",
  all.x = TRUE,
  sort = FALSE
)

unmatched_countries <- New_DATA[
  is.na(New_DATA$Country_area_ano),
  "Country_area",
  drop = TRUE
]

if (length(unmatched_countries) > 0) {
  stop(
    paste(
      "Some countries are missing from the anonymisation reference:",
      paste(unmatched_countries, collapse = ", ")
    )
  )
}

# ================================================================================================
# 6. SELECT AND ORDER VARIABLES
# ================================================================================================

metadata_variables <- c(
  "Country_area_ano",
  "Year",
  "Year_max",
  "Scientific_estimates",
  "LSF"
)

vessel_variables <- c(
  "CL1_1.9", "CL1_10.49", "CL1_50.99",
  "CL1_100.149", "CL1_p150", "CL1_INA",
  "CL1_ACT", "CL1_nbvessels",
  
  "CL2_1.9", "CL2_10.49", "CL2_50.99",
  "CL2_100.149", "CL2_p150", "CL2_INA",
  "CL2_ACT", "CL2_nbvessels",
  
  "CL3_1.9", "CL3_10.49", "CL3_50.99",
  "CL3_100.149", "CL3_p150", "CL3_INA",
  "CL3_ACT", "CL3_nbvessels",
  
  "CL4_1.9", "CL4_10.49", "CL4_50.99",
  "CL4_100.149", "CL4_p150", "CL4_INA",
  "CL4_ACT", "CL4_nbvessels"
)

check_required_columns(
  data = New_DATA,
  required_columns = c(metadata_variables, vessel_variables),
  data_name = "New data"
)

New_DATA <- New_DATA[
  ,
  c(metadata_variables, vessel_variables),
  drop = FALSE
]

New_DATA <- New_DATA[
  order(New_DATA$Country_area_ano),
]

rownames(New_DATA) <- New_DATA$Country_area_ano

# ================================================================================================
# 7. PREPARE PCA DATASET
# ================================================================================================

PCA_VARIABLES <- c(
  "Year",
  
  "CL1_ACT", "CL1_1.9", "CL1_10.49", "CL1_50.99",
  "CL1_100.149", "CL1_p150",
  
  "CL2_ACT", "CL2_1.9", "CL2_10.49", "CL2_50.99",
  "CL2_100.149", "CL2_p150",
  
  "CL3_ACT", "CL3_1.9", "CL3_10.49", "CL3_50.99",
  "CL3_100.149", "CL3_p150",
  
  "CL4_ACT", "CL4_1.9", "CL4_10.49", "CL4_50.99",
  "CL4_100.149", "CL4_p150"
)

New_DATA_PCA <- New_DATA[
  ,
  PCA_VARIABLES,
  drop = FALSE
]

rownames(New_DATA_PCA) <- New_DATA$Country_area_ano

# ================================================================================================
# 8. CHECK COMPATIBILITY WITH REFERENCE PCA
# ================================================================================================

DATA_ref2020_PCA <- readRDS(
  file.path(PATH_RESULTS, "DATA_ref2020_PCA.RDS")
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
# 9. MISSING VALUE CONTROLS
# ================================================================================================

missing_report <- data.frame(
  Variable = PCA_VARIABLES,
  Missing_values = colSums(is.na(New_DATA_PCA))
)

write.csv(
  missing_report,
  file.path(PATH_TABLES, "2025_projection_missing_values.csv"),
  row.names = FALSE
)

# ================================================================================================
# 10. SAVE PREPARED DATA
# ================================================================================================

saveRDS(
  New_DATA,
  file.path(PATH_RESULTS, "New_DATA_prepared.RDS")
)

saveRDS(
  New_DATA_PCA,
  file.path(PATH_RESULTS, "New_DATA_PCA.RDS")
)

write.csv(
  New_DATA,
  file.path(PATH_TABLES, "2025_new_data_prepared.csv"),
  row.names = FALSE
)

write.csv(
  New_DATA_PCA,
  file.path(PATH_TABLES, "2025_projection_PCA_input.csv"),
  row.names = TRUE
)


# ================================================================================================
# 11. CONTROL REPORT
# ================================================================================================

projection_control <- list(
  projection_year = 2025,
  reference_year = 2020,
  number_individuals = nrow(New_DATA_PCA),
  number_variables = ncol(New_DATA_PCA),
  variable_names = colnames(New_DATA_PCA),
  number_missing_values = sum(is.na(New_DATA_PCA)),
  duplicate_identifiers = anyDuplicated(rownames(New_DATA_PCA)),
  country_identifiers = rownames(New_DATA_PCA)
)

saveRDS(
  projection_control,
  file.path(PATH_RESULTS, "2025_projection_preparation_control.RDS")
)

capture.output(
  projection_control,
  file = file.path(PATH_TABLES, "2025_projection_preparation_control.txt")
)

# ================================================================================================
# 12. FINALIZATION
# ================================================================================================

message("New data successfully prepared.")
message("Individuals: ", nrow(New_DATA_PCA))
message("PCA variables: ", ncol(New_DATA_PCA))
message("Missing values: ", sum(is.na(New_DATA_PCA)))
message("PCA compatibility with reference 2020: OK")

cleanMem()

# ##### Read Data to project on the PCA ref2020
# path_file = paste ("./Data/New_Data/Perc_of_vessels_complet_2025.csv",sep="")
# path_file
# New_DATA <- read.csv(path_file,head=TRUE,sep=";",dec=".")
# head(New_DATA)
# dim(New_DATA)
# colnames(New_DATA)
# 
# ##### Anonymised countries - merge with "REF_TRSC_countriesano"
# dim(New_DATA)
# New_DATA <- merge(New_DATA,REF_TRSC_countriesano,nby=c("Country_area"))
# dim(New_DATA)
# head(New_DATA)
# colnames(New_DATA)
# 
# ##### Country_area_ano replaced Country_area
# colnames(New_DATA)
# dim(New_DATA)
# New_DATA <- New_DATA[,c("Country_area_ano","Year","Year_max","Scientific_estimates","LSF",
#                         "CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150","CL1_INA","CL1_ACT","CL1_nbvessels",
#                         "CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150","CL2_INA","CL2_ACT","CL2_nbvessels",
#                         "CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150","CL3_INA","CL3_ACT","CL3_nbvessels",
#                         "CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150","CL4_INA","CL4_ACT","CL4_nbvessels")]
# New_DATA <- New_DATA[order(New_DATA$Country_area_ano),]
# head(New_DATA)
# dim(New_DATA)
# colnames(New_DATA)
# 
# table(New_DATA$Country_area_ano)
# table(New_DATA$Year_max)
# table(New_DATA$Scientific_estimates)
# table(New_DATA$LSF)
# 
# ####  SELECTION OF VARIABLES for the Principal Component Analysis - New_DATA
# head(New_DATA)
# colnames(New_DATA)
# New_DATA_PCA <- New_DATA[,c("Year",
#                             "CL1_ACT","CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150",
#                             "CL2_ACT","CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150",
#                             "CL3_ACT","CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150",
#                             "CL4_ACT","CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150")]
# row.names(New_DATA_PCA) <- New_DATA$Country_area_ano
# head(New_DATA_PCA)
# dim(New_DATA_PCA)
