

####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: MULTIVARIATE DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 01_prepare_data_reference_2020.R
# PURPOSE: Prepare reference dataset 2020 for PCA.
#
# VERSION: 2026-12-09
####################################################################################################


# ================================================================================================
# 1. INITIALIZATION
# ================================================================================================

source("./R/common/config.R")
source("./R/common/function.R")

message("Preparing reference data 2020...")

# ================================================================================================
# 2. LOAD COUNTRY ANONYMISATION REFERENCE
# ================================================================================================

REF_TRSC_countriesano <- readRDS(
  file.path(PATH_RESULTS, "REF_TRSC_countriesano.RDS")
)

# ================================================================================================
# 3. READ REFERENCE DATA 2020
# ================================================================================================

DATA_ref2020 <- read.csv(
  file = PATH_DATA_REFERENCE,
  header = TRUE,
  sep = ";",
  dec = ".",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

message("Reference dataset dimensions: ", paste(dim(DATA_ref2020), collapse = " x "))

# ================================================================================================
# 4. VALIDATE INPUT DATA
# ================================================================================================

check_required_columns(
  data = DATA_ref2020,
  required_columns = c(
    "Country_area",
    "Year",
    "Year_max",
    "Scientific_estimates",
    "LSF"
  ),
  data_name = "Reference data 2020"
)

# Check original country identifiers

if (anyNA(DATA_ref2020$Country_area)) {
  stop("Missing Country_area identifiers in reference data 2020.")
}

if (anyDuplicated(DATA_ref2020$Country_area)) {
  stop("Duplicate Country_area identifiers in reference data 2020.")
}

# ================================================================================================
# 5. MERGE WITH ANONYMISED COUNTRY REFERENCE
# ================================================================================================

DATA_ref2020 <- merge(
  DATA_ref2020,
  REF_TRSC_countriesano,
  by = "Country_area",
  all.x = TRUE,
  sort = FALSE
)

# Check unmatched identifiers

unmatched_countries <- DATA_ref2020[
  is.na(DATA_ref2020$Country_area_ano),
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
  data = DATA_ref2020,
  required_columns = c(metadata_variables, vessel_variables),
  data_name = "Reference data 2020"
)

DATA_ref2020 <- DATA_ref2020[
  ,
  c(metadata_variables, vessel_variables),
  drop = FALSE
]

DATA_ref2020 <- DATA_ref2020[
  order(DATA_ref2020$Country_area_ano),
]

rownames(DATA_ref2020) <- DATA_ref2020$Country_area_ano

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

DATA_ref2020_PCA <- DATA_ref2020[
  ,
  PCA_VARIABLES,
  drop = FALSE
]

rownames(DATA_ref2020_PCA) <- DATA_ref2020$Country_area_ano

# ================================================================================================
# 8. DATA TYPE AND MISSING VALUE CONTROLS
# ================================================================================================

numeric_variables <- PCA_VARIABLES

for (var in numeric_variables) {
  
  if (!is.numeric(DATA_ref2020_PCA[[var]])) {
    
    stop(
      paste(
        "Non-numeric variable detected in reference PCA dataset:",
        var
      )
    )
  }
}

missing_report <- data.frame(
  Variable = PCA_VARIABLES,
  Missing_values = colSums(is.na(DATA_ref2020_PCA))
)

write.csv(
  missing_report,
  file.path(PATH_TABLES, "2020_reference_missing_values.csv"),
  row.names = FALSE
)


# ================================================================================================
# 9. SAVE PREPARED DATA
# ================================================================================================

saveRDS(
  DATA_ref2020,
  file.path(PATH_RESULTS, "DATA_ref2020_prepared.RDS")
)

saveRDS(
  DATA_ref2020_PCA,
  file.path(PATH_RESULTS, "DATA_ref2020_PCA.RDS")
)

write.csv(
  DATA_ref2020,
  file.path(PATH_TABLES, "2020_reference_prepared.csv"),
  row.names = FALSE
)

write.csv(
  DATA_ref2020_PCA,
  file.path(PATH_TABLES, "2020_reference_PCA_input.csv"),
  row.names = TRUE
)

# ================================================================================================
# 10. CONTROL REPORT
# ================================================================================================

reference_control <- list(
  reference_year = 2020,
  number_individuals = nrow(DATA_ref2020_PCA),
  number_variables = ncol(DATA_ref2020_PCA),
  variable_names = colnames(DATA_ref2020_PCA),
  number_missing_values = sum(is.na(DATA_ref2020_PCA)),
  duplicate_identifiers = anyDuplicated(rownames(DATA_ref2020_PCA)),
  country_identifiers = rownames(DATA_ref2020_PCA)
)

saveRDS(
  reference_control,
  file.path(PATH_RESULTS, "2020_reference_control_report.RDS")
)

capture.output(
  reference_control,
  file = file.path(PATH_TABLES, "2020_reference_control_report.txt")
)

# ================================================================================================
# 11. FINALIZATION
# ================================================================================================

message("Reference dataset 2020 successfully prepared.")
message("Individuals: ", nrow(DATA_ref2020_PCA))
message("PCA variables: ", ncol(DATA_ref2020_PCA))
message("Missing values: ", sum(is.na(DATA_ref2020_PCA)))

cleanMem()

# #### Read Data reference 2020
# path_file = paste ("./Data/Data_ref2020/Perc_of_vessels_complet_basisData2020.csv",sep="")
# path_file
# DATA_ref2020 <- read.csv(path_file,head=TRUE,sep=";",dec=".")
# head(DATA_ref2020)
# dim(DATA_ref2020)
# colnames(DATA_ref2020)
# 
# ##### Anonymised countries - merge with "REF_TRSC_countriesano"
# dim(DATA_ref2020)
# DATA_ref2020 <- merge(DATA_ref2020,REF_TRSC_countriesano,by=c("Country_area"))
# dim(DATA_ref2020)
# head(DATA_ref2020)
# colnames(DATA_ref2020)
# 
# ##### Country_area_ano replaced Country_area
# colnames(DATA_ref2020)
# dim(DATA_ref2020)
# DATA_ref2020 <- DATA_ref2020[,c("Country_area_ano","Year","Year_max","Scientific_estimates","LSF",
#                                 "CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150","CL1_INA","CL1_ACT","CL1_nbvessels",
#                                 "CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150","CL2_INA","CL2_ACT","CL2_nbvessels",
#                                 "CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150","CL3_INA","CL3_ACT","CL3_nbvessels",
#                                 "CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150","CL4_INA","CL4_ACT","CL4_nbvessels")]
# DATA_ref2020 <- DATA_ref2020[order(DATA_ref2020$Country_area_ano),]
# head(DATA_ref2020)
# dim(DATA_ref2020)
# colnames(DATA_ref2020)
# 
# table(DATA_ref2020$Country_area_ano)
# table(DATA_ref2020$Year_max)
# table(DATA_ref2020$Scientific_estimates)
# table(DATA_ref2020$LSF)
# 
# ####  SELECTION OF VARIABLES for the Principal Component Analysis - DATA_ref2020_ACP
# head(DATA_ref2020)
# colnames(DATA_ref2020)
# DATA_ref2020_PCA <- DATA_ref2020[,c("Year",
#                                     "CL1_ACT","CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150",
#                                     "CL2_ACT","CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150",
#                                     "CL3_ACT","CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150",
#                                     "CL4_ACT","CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150")]
# row.names(DATA_ref2020_PCA) <- DATA_ref2020$Country_area_ano
# head(DATA_ref2020_PCA)
# dim(DATA_ref2020_PCA)
