

#####################################################################
# COMMON FUNCTIONS
# Project: Multivariate Data Incompleteness Risk Analysis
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

check_packages <- function(
    packages = REQUIRED_PACKAGES,
    install_missing = FALSE
) {
  
  missing_packages <- packages[
    !vapply(
      packages,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  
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
  
  invisible(TRUE)
  
}

# -------------------------------------------------------------------
# 4. DATA IMPORT
# -------------------------------------------------------------------

read_project_csv <- function(file) {
  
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
# 5. DATA EXPORT
# -------------------------------------------------------------------

save_project_table <- function(data, filename) {
  
  dir.create(
    dirname(filename),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  write.csv(
    data,
    file = filename,
    row.names = TRUE
  )
  
  invisible(filename)
  
}

# -------------------------------------------------------------------
# 6. OBJECT EXPORT
# -------------------------------------------------------------------

save_project_object <- function(object, filename) {
  
  dir.create(
    dirname(filename),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  saveRDS(object, filename)
  
  invisible(filename)
  
}


---------------------------------------------------------------
#### Imputation by annual mean - impute_by_column_mean
  impute_by_column_mean <- function(data, variables) {
    
    data_imputed <- data
    
    # Calculate means using the current dataset only
    means <- colMeans(
      data_imputed[, variables, drop = FALSE],
      na.rm = TRUE
    )
    
    # Identify columns without any available value
    invalid_columns <- names(means)[!is.finite(means)]
    
    if (length(invalid_columns) > 0) {
      stop(
        "Imputation impossible: no valid values for ",
        paste(invalid_columns, collapse = ", ")
      )
    }
    
    # Replace missing values by the corresponding mean
    for (variable in variables) {
      
      missing <- is.na(data_imputed[[variable]])
      
      data_imputed[[variable]][missing] <-
        means[[variable]]
    }
    
    # Return data and imputation information
    list(
      data = data_imputed,
      means = means,
      n_missing_before = sum(is.na(data)),
      n_missing_after = sum(is.na(data))
    )
  }
------------------------------------------------------------------------
    
