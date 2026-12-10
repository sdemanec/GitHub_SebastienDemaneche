
#####################################################################
# COMMON FUNCTIONS
# Project: DATA INCOMPLETENESS RISK ANALYSIS
#####################################################################

# -------------------------------------------------------------------
# 1. MEMORY MANAGEMENT
# -------------------------------------------------------------------

cleanMem <- function(n = 10) {
  
  for (i in seq_len(n)) {
    invisible(gc())
  }
  
}

# ================================================================================================
# FUNCTION: CHECK REQUIRED COLUMNS
# ================================================================================================

check_required_columns <- function(data, required_columns, data_name = "Dataset") {
  
  missing_columns <- setdiff(
    required_columns,
    colnames(data)
  )
  
  if (length(missing_columns) > 0) {
    
    stop(
      paste0(
        "Missing columns in ",
        data_name,
        ": ",
        paste(missing_columns, collapse = ", ")
      )
    )
  }
  
  invisible(TRUE)
}

# -------------------------------------------------------------------
# 2. DIRECTORY MANAGEMENT
# -------------------------------------------------------------------

create_project_directories <- function() {
  
  directories <- c(
    DIR_OUTPUTS,
    DIR_FIGURES,
    DIR_TABLES,
    DIR_RESULTS_REFERENCE,
    DIR_RESULTS_PROJECTION,
    DIR_REPORTS
  )
  
  for (directory in directories) {
    
    if (!dir.exists(directory)) {
      dir.create(
        directory,
        recursive = TRUE,
        showWarnings = FALSE
      )
    }
    
  }
  
  invisible(directories)
  
}

# -------------------------------------------------------------------
# 3. PACKAGE MANAGEMENT
# -------------------------------------------------------------------


check_and_load_packages <- function(
    packages = REQUIRED_PACKAGES,
    install_missing = FALSE
) {
  
  # 1. Identify missing packages
  missing_packages <- packages[
    !vapply(
      packages,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  
  # 2. Install missing packages if requested
  if (length(missing_packages) > 0) {
    
    message(
      "Missing packages: ",
      paste(missing_packages, collapse = ", ")
    )
    
    if (install_missing) {
      
      install.packages(missing_packages)
      
    } else {
      
      stop(
        "Please install the missing packages before continuing."
      )
      
    }
  }
  
  # 3. Load all packages
  invisible(
    lapply(
      packages,
      library,
      character.only = TRUE
    )
  )
  
  message("All required packages are installed and loaded.")
  
  invisible(TRUE)
  
}


# -------------------------------------------------------------------
# 4. DATA IMPORT
# -------------------------------------------------------------------

read_csv <- function(file) {
  
  if (!file.exists(file)) {
    stop("Input file not found: ", file)
  }
  
  read.csv(
    file = file,
    header = TRUE,
    sep = CSV_SEPARATOR,
    dec = CSV_DECIMAL,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
}

# -------------------------------------------------------------------
# 5. SAVE DATA CSV
# -------------------------------------------------------------------

save_csv <- function(data, filename,row.names = FALSE) {
  
  dir.create(
    dirname(filename),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  write.table(
    data,
    file = filename,
    row.names = row.names,
    sep = CSV_SEPARATOR,
    dec = CSV_DECIMAL)
  
  invisible(filename)
  
}

# -------------------------------------------------------------------
# 6. SAVE OBJECT RDS
# -------------------------------------------------------------------

save_rds <- function(object, filename) {
  
  dir.create(
    dirname(filename),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  saveRDS(object, filename)
  
  invisible(filename)
  
}
