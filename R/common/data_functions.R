

#####################################################################
# DATA PREPARATION FUNCTIONS
#####################################################################

# Anonymisation des pays
anonymise_countries <- function(
    data,
    reference_countries) {
  
  required_data <- "Country_area"
  
  if (!required_data %in% names(data)) {
    stop("Country_area missing from input data.")
  }
  
  if (!all(
    c("Country_area", "Country_area_ano") %in%
    names(reference_countries)
  )) {
    stop("Invalid anonymisation reference.")
  }
  
  if (anyDuplicated(reference_countries$Country_area)) {
    stop("Duplicate Country_area in anonymisation table.")
  }
  
  result <- merge(
    data,
    reference_countries,
    by = "Country_area",
    all.x = TRUE,
    sort = FALSE
  )
  
  if (anyNA(result$Country_area_ano)) {
    warning("Some countries could not be anonymised.")
  }
  
  result
}

# Standardisation des données
prepare_country_data <- function(data) {
  
  required_columns <- c(
    "Country_area_ano",
    "Year",
    "Year_max",
    "Scientific_estimates",
    "LSF",
    PCA_VARIABLES[-1]
  )
  
  missing_columns <- setdiff(
    required_columns,
    names(data)
  )
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  data <- data[
    ,
    unique(c(required_columns)),
    drop = FALSE
  ]
  
  data <- data[
    order(data$Country_area_ano),
    ,
    drop = FALSE
  ]
  
  rownames(data) <- NULL
  
  data
}

# Extraction des variables ACP
prepare_pca_data <- function(data) {
  
  missing_variables <- setdiff(
    PCA_VARIABLES,
    names(data)
  )
  
  if (length(missing_variables) > 0) {
    stop(
      "PCA variables missing: ",
      paste(missing_variables, collapse = ", ")
    )
  }
  
  pca_data <- data[
    ,
    PCA_VARIABLES,
    drop = FALSE
  ]
  
  rownames(pca_data) <- data$Country_area_ano
  
  pca_data
}

# Vérification des données
check_pca_data <- function(data) {
  
  if (!all(vapply(data, is.numeric, logical(1)))) {
    stop("All PCA variables must be numeric.")
  }
  
  if (anyDuplicated(rownames(data))) {
    stop("Duplicate individual identifiers.")
  }
  
  if (any(is.infinite(as.matrix(data)))) {
    stop("Infinite values detected in PCA data.")
  }
  
  invisible(TRUE)
}
