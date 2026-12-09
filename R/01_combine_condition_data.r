###################################################################################################
# Name: Combine CPRD, HES, and ONS Condition Data
# Project: COVID-19 diagnostic trends
# Author: Marleen
# Date: February 2026
# Description: Combines condition data from CPRD, HES, and ONS sources
#              Adds data_source column and saves combined parquet files
###################################################################################################

packages <- c("tidyverse", "data.table", "arrow")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)

#######################################################
setwd(Datadir_define)

# Configuration ----------------------------------------------------------------
conditions <- c("afib", "chd", "heart_failure", "hypertension", "pad", "stroke", 
                "dementia", "ra", "epilepsy", "smi", "depression", "asthma", 
                "copd", "breast_cancer", "prostate_cancer", "bowel_cancer", "lung_cancer", 
                "melanoma", "ckd", "fracture", "gastroenteritis", "uti", 
                "retinal_detachment", "diabetes")

# Create output directory if it doesn't exist
combined_dir <- file.path(Datadir_define, "linkage/combined")
if (!dir.exists(combined_dir)) {
  dir.create(combined_dir, recursive = TRUE)
  cat("Created directory:", combined_dir, "\n")
}

# Process each condition -------------------------------------------------------
cat("=== Combining CPRD, HES, and ONS data for all conditions ===\n\n")
start_time <- Sys.time()

for (i in seq_along(conditions)) {
  condition <- conditions[i]
  cat("Processing condition", i, "of", length(conditions), ":", condition, "\n")
  
  combined_list <- list()
  
  # Load CPRD data
  cprd_file <- file.path(Datadir_define, paste0(condition, "_Observation.parquet"))
  if (file.exists(cprd_file)) {
    cprd_data <- read_parquet(cprd_file, col_select = c("patid", "obsdate"))
    setDT(cprd_data)
    setnames(cprd_data, "obsdate", "eventdate")
    cprd_data[, data_source := "CPRD"]
    combined_list$cprd <- cprd_data
    cat("  CPRD:", nrow(cprd_data), "records\n")
    rm(cprd_data)
  } else {
    cat("  CPRD: file not found\n")
  }
  
  # Load HES data
  hes_file <- file.path(Datadir_define, "linkage/HES", paste0(condition, "_HES.parquet"))
  if (file.exists(hes_file)) {
    hes_data <- read_parquet(hes_file, col_select = c("patid", "eventdate"))
    setDT(hes_data)
    hes_data[, data_source := "HES"]
    combined_list$hes <- hes_data
    cat("  HES:", nrow(hes_data), "records\n")
    rm(hes_data)
  } else {
    cat("  HES: file not found\n")
  }
  
  # Load ONS data
  ons_file <- file.path(Datadir_define, "linkage/ONS", paste0(condition, "_ONS.parquet"))
  if (file.exists(ons_file)) {
    ons_data <- read_parquet(ons_file, col_select = c("patid", "eventdate"))
    setDT(ons_data)
    ons_data[, data_source := "ONS"]
    combined_list$ons <- ons_data
    cat("  ONS:", nrow(ons_data), "records\n")
    rm(ons_data)
  } else {
    cat("  ONS: file not found\n")
  }
  
  # Combine all available sources
  if (length(combined_list) > 0) {
    combined_data <- rbindlist(combined_list, use.names = TRUE)
    rm(combined_list)
    
    # Sort by patid and eventdate
    setorder(combined_data, patid, eventdate)
    
    # Save combined file
    output_file <- file.path(combined_dir, paste0(condition, "_combined.parquet"))
    write_parquet(combined_data, output_file)
    
    cat("  Combined:", nrow(combined_data), "total records\n")
    cat("  Saved to:", output_file, "\n")
    
    rm(combined_data)
  } else {
    cat("  No data found for this condition\n")
  }
  
  cat("Completed", i, "of", length(conditions), "conditions\n")
  cat("Elapsed time:", round(difftime(Sys.time(), start_time, units = "mins"), 2), "minutes\n\n")
  
  gc()
}

cat("\n=== Combining Complete ===\n")
cat("Total time:", round(difftime(Sys.time(), start_time, units = "mins"), 2), "minutes\n")
cat("Combined files saved to:", combined_dir, "\n")