

####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: MULTIVARIATE DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 00_read_ref_countriesano.R
# PURPOSE: Read and validate anonymised country reference table.
#
# VERSION: 2026-12-09
####################################################################################################

# ================================================================================================
# 1. INITIALIZATION
# ================================================================================================

source("./R/common/config.R")
source("./R/common/function.R")

message("Loading anonymised country reference table...")

# ================================================================================================
# 2. READ REFERENCE DATA
# ================================================================================================

REF_TRSC_countriesano <- read.csv(
  file = PATH_COUNTRY_REFERENCE,
  header = TRUE,
  sep = ";",
  dec = ".",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# ================================================================================================
# 3. DATA VALIDATION
# ================================================================================================

required_columns <- c(
  "Country_area",
  "Country_area_ano"
)

check_required_columns(
  data = REF_TRSC_countriesano,
  required_columns = required_columns,
  data_name = "Country anonymisation reference"
)

# Check missing identifiers

if (anyNA(REF_TRSC_countriesano$Country_area) ||
    anyNA(REF_TRSC_countriesano$Country_area_ano)) {
  
  stop("Missing country identifiers in anonymisation reference.")
}

# Check duplicate original identifiers

if (anyDuplicated(REF_TRSC_countriesano$Country_area)) {
  
  stop("Duplicate Country_area identifiers in anonymisation reference.")
}

# Check duplicate anonymised identifiers

if (anyDuplicated(REF_TRSC_countriesano$Country_area_ano)) {
  
  warning(
    "Duplicate anonymised identifiers detected. Please check the reference."
  )
}

# ================================================================================================
# 4. SORT DATA
# ================================================================================================

REF_TRSC_countriesano <- REF_TRSC_countriesano[
  order(REF_TRSC_countriesano$Country_area),
]

rownames(REF_TRSC_countriesano) <- NULL

# ================================================================================================
# 5. SAVE RESULTS
# ================================================================================================

saveRDS(
  REF_TRSC_countriesano,
  file.path(PATH_RESULTS, "REF_TRSC_countriesano.RDS")
)

write.csv(
  REF_TRSC_countriesano,
  file.path(PATH_TABLES, "country_anonymisation_control.csv"),
  row.names = FALSE
)

# ================================================================================================
# 6. CONTROL REPORT
# ================================================================================================

country_control <- list(
  number_original_countries = nrow(REF_TRSC_countriesano),
  number_anonymised_countries = length(
    unique(REF_TRSC_countriesano$Country_area_ano)
  ),
  duplicate_original_identifiers = sum(
    duplicated(REF_TRSC_countriesano$Country_area)
  ),
  missing_original_identifiers = sum(
    is.na(REF_TRSC_countriesano$Country_area)
  ),
  missing_anonymised_identifiers = sum(
    is.na(REF_TRSC_countriesano$Country_area_ano)
  )
)

capture.output(
  country_control,
  file = file.path(PATH_TABLES, "country_anonymisation_report.txt")
)

# ================================================================================================
# 7. FINALIZATION
# ================================================================================================

message("Country anonymisation reference successfully loaded.")
message("Number of countries: ", nrow(REF_TRSC_countriesano))

cleanMem()

# #### Read reference file for anonymised countries
# path_file = paste ("./Data/Ref_Countriesanonymised/Ref_Transcoding_Countriesanonymised.csv",sep="")
# path_file
# REF_TRSC_countriesano <- read.csv(path_file,head=TRUE,sep=";",dec=".")
# head(REF_TRSC_countriesano)
# dim(REF_TRSC_countriesano)
# table(REF_TRSC_countriesano$Country_area)
# table(REF_TRSC_countriesano$Country_area_ano)
