
#####################################################################
# MAIN_REF2020.R
# Construction de la référence ACP + HCPC 2020
# Auteur : Sebastien Demaneche
#####################################################################

# 1. Initialisation du projet
rm(list = ls())
source("R/common/config.R")
source("R/common/function.R")
source("R/common/data_functions.R")

check_and_load_packages()
create_project_directories()

# 2. Lecture du référentiel pays
source("R/00_read_ref_countriesano.R")

# 3. Préparation des données de référence
source("R/01_prepare_data_reference_2020.R")

# 4. Calcul de l'ACP de référence
source("R/03_pca_reference_2020.R")

# 5. Classification HCPC de référence
source("R/04_hcpc_reference_2020.R")

# 6. Nettoyage mémoire
cleanMem()

message("Référence ACP + HCPC 2020 construite avec succès.")
