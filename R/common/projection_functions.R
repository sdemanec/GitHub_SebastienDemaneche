

#####################################################################
# NEW DATA PROJECTION FUNCTIONS
#####################################################################

# Imputation par moyenne des données de projection
impute_missing_values <- function(
    data,
    variables = ACTIVE_VARIABLES) {
  
  data_imputed <- data
  
  imputation_report <- data.frame(
    variable = variables,
    missing_before = integer(length(variables)),
    imputation_mean = numeric(length(variables)),
    stringsAsFactors = FALSE
  )
  
  for (i in seq_along(variables)) {
    
    var <- variables[i]
    
    if (!var %in% names(data_imputed)) {
      stop("Variable missing: ", var)
    }
    
    values <- data_imputed[[var]]
    
    if (!is.numeric(values)) {
      stop("Non-numeric variable: ", var)
    }
    
    missing_count <- sum(is.na(values))
    
    mean_value <- mean(
      values,
      na.rm = TRUE
    )
    
    if (missing_count > 0 && !is.finite(mean_value)) {
      stop(
        "Cannot impute variable with no valid observations: ",
        var
      )
    }
    
    if (missing_count > 0) {
      values[is.na(values)] <- mean_value
    }
    
    data_imputed[[var]] <- values
    
    imputation_report$missing_before[i] <-
      missing_count
    
    imputation_report$imputation_mean[i] <-
      mean_value
    
  }
  
  if (anyNA(data_imputed[, variables, drop = FALSE])) {
    stop("Missing values remain after imputation.")
  }
  
  list(
    data = data_imputed,
    report = imputation_report
  )
}

# Projection sur l'ACP de référence
project_new_data <- function(
    reference_pca,
    new_data) {
  
  if (!inherits(reference_pca, "PCA")) {
    stop("Invalid reference PCA object.")
  }
  
  result <- predict(
    reference_pca,
    newdata = new_data
  )
  
  result
}

# Attribution des clusters de référence
assign_reference_clusters <- function(
    projected_countries,
    reference_clusters,
    country_mapping = NULL) {
  
  projected <- as.data.frame(
    projected_countries
  )
  
  projected$Country_area <- rownames(projected)
  
  if (!is.null(country_mapping)) {
    
    projected$Country_area <- ifelse(
      projected$Country_area %in% names(country_mapping),
      unname(country_mapping[projected$Country_area]),
      projected$Country_area
    )
    
  }
  
  result <- merge(
    projected,
    reference_clusters,
    by = "Country_area",
    all.x = TRUE,
    sort = FALSE
  )
  
  result$clust <- as.character(result$clust)
  
  result$clust[is.na(result$clust)] <- "X"
  
  result
}
