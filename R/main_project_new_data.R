
#####################################################################
# MAIN_PROJECT_NEW_DATA.R
# Projection des nouvelles données sur la référence 2020
# Auteur : Sebastien Demaneche
#####################################################################

check_and_load_packages()
create_project_directories()

# 1. Initialisation du projet
rm(list = ls())
source("R/common/config.R")
source("R/common/function.R")

# 2. Lecture du référentiel pays
source("R/00_read_ref_countriesano.R")

# 3. Préparation des nouvelles données
source("R/02_prepare_newdata_projection.R")

# 4. Chargement de la référence ACP 2020
pca_file <- "Results/DATA_ref2020_resPCA.RDS"

if (!file.exists(pca_file)) {
  stop("ACP de référence 2020 introuvable. ",
       "Exécuter main_ref2020.R au préalable.")
}

res.pca_DATA_ref2020 <- readRDS(pca_file)

# 5. Chargement de la classification HCPC 2020
hcpc_file <- "Results/DATA_ref2020_resHCPC.RDS"

if (!file.exists(hcpc_file)) {
  stop("HCPC de référence 2020 introuvable. ",
       "Exécuter main_ref2020.R au préalable.")
}

res.hcpc_DATA_ref2020 <- readRDS(hcpc_file)

# 6. Projection des nouvelles données
source("R/05_project_new_year.R")

# 7. Nettoyage mémoire
cleanMem()

message("Projection des nouvelles données terminée.")
