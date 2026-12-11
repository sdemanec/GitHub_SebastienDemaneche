
####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: DATA INCOMPLETENESS RISK ANALYSIS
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

REF_TRSC_countriesano <- read_csv(REF_COUNTRIESANO)

# ================================================================================================
# 3. DATA VALIDATION
# ================================================================================================

check_required_columns (REF_TRSC_countriesano,c("Country_area",
                                                "Country_area_ano"),
                        data_name = "Country anonymisation reference table")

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
print(head(REF_TRSC_countriesano))

# ================================================================================================
# 5. SAVE RESULTS
# ================================================================================================

save_rds(REF_TRSC_countriesano,
         file.path(DIR_RESULTS, "REF_TRSC_countriesano.RDS"))

save_csv(REF_TRSC_countriesano,
         file.path(DIR_TABLES, "REF_TRSC_countriesano.csv"))

# ================================================================================================
# 6. FINALIZATION
# ================================================================================================

print(head(REF_TRSC_countriesano))
print(dim(REF_TRSC_countriesano))
print(table(REF_TRSC_countriesano$Country_area))
print(table(REF_TRSC_countriesano$Country_area_ano))

message("Country anonymisation reference table successfully loaded.")
message("Number of countries: ", nrow(REF_TRSC_countriesano))

cleanMem()
