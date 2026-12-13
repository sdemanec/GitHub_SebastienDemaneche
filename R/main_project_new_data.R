
#####################################################################
# MAIN_PROJECT_NEW_DATA.R
# New data projection on the Reference Data 2020
# Author : Sebastien Demaneche
#####################################################################

# 1. Project initialization
rm(list = ls())
source("R/common/config.R")
source("R/common/function.R")
source("R/common/data_functions.R")
source("R/common/projection_functions.R")

check_and_load_packages()
create_project_directories()

# 2. Ref Clusters anonymized 
source("R/00_read_ref_countriesano.R")

# 3. New data preparation
source("R/02_prepare_newdata_projection.R")

# 4. New Data projection
source("R/05_project_new_year.R")

# 5. Clean memory and Finalization
cleanMem()

message("New data Projection finalized.")
