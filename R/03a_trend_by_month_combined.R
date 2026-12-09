###################################################################################################
# Name: Monthly Analysis for Combined CPRD, HES, and ONS Data
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date: February 2026
# Description: Monthly analysis for combined data using monthly denominators
#              Processes combined files with all three data sources
###################################################################################################

packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "viridis", "furrr", "future")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)

#######################################################
setwd(Datadir_define)

# Load denominator file (same as CPRD analysis - same population)
denom_counts <- read_csv(file.path(Project_dir, "monthly_denominator_summary_long.csv"))
setDT(denom_counts)

# Configuration ----------------------------------------------------------------
conditions <- c("afib", "chd", "heart_failure", "hypertension", "pad", "stroke", 
                "dementia", "ra", "epilepsy", "smi", "depression", "asthma", 
                "copd", "breast_cancer", "prostate_cancer", "bowel_cancer", "lung_cancer", 
                "melanoma", "ckd", "fracture", "gastroenteritis", "uti", 
                "retinal_detachment", "diabetes")

start_date <- as.Date("2016-01-01")
end_date <- as.Date("2024-01-01")

# Create monthly sequence
all_months <- seq(floor_date(start_date, "month"), 
                  floor_date(end_date, "month"), 
                  by = "month")

# Prepare denominators data
denom_counts[, denom_count := as.numeric(denom_count)]
setnames(denom_counts, "age", "age_band", skip_absent = TRUE)
denom_counts[age_band == "All Ages", age_band := "Overall"]

# Use denominators as base 
all_monthly_results <- copy(denom_counts)
all_monthly_results[is.na(denom_count), denom_count := 0]
all_monthly_results[, month := as.Date(paste0(month, "-01"))]
all_monthly_results[, month := as.Date(month)]

# Load patient demographics from denominator file for age/gender calculation
denom_df <- read_parquet(file.path(Project_dir, "202412_Pat_Denominator.parquet"))
setDT(denom_df)

# Helper functions -------------------------------------------------------------
get_age_band <- function(dob, ref_date) {
  age <- as.numeric(floor((ref_date - dob) / 365.25))
  cut(age, breaks = c(-Inf, 30, 40, 50, 60, 70, 80, 90, Inf),
      labels = c("<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+"),
      right = FALSE)
}

convert_gender <- function(gender_code) {
  case_when(
    gender_code == "1" ~ "Male",
    gender_code == "2" ~ "Female",
    TRUE ~ "Other"
  )
}

# Optimized summary function
create_monthly_summaries <- function(data, count_type = "observations") {
  if (nrow(data) == 0) {
    return(data.table(month = as.Date(character()), gender = character(), age_band = character()))
  }
  
  summaries <- list()
  
  if (count_type == "patients") {
    summaries$base <- data[, .(count = length(unique(patid))), by = .(month, gender, age_band)]
  } else {
    summaries$base <- data[, .(count = .N), by = .(month, gender, age_band)]
  }
  
  if (count_type == "patients") {
    summaries$gender_overall <- data[, .(count = length(unique(patid))), by = .(month, age_band)][, gender := "Overall"]
  } else {
    summaries$gender_overall <- data[, .(count = .N), by = .(month, age_band)][, gender := "Overall"]
  }
  
  if (count_type == "patients") {
    summaries$age_overall <- data[, .(count = length(unique(patid))), by = .(month, gender)][, age_band := "Overall"]
  } else {
    summaries$age_overall <- data[, .(count = .N), by = .(month, gender)][, age_band := "Overall"]
  }
  
  if (count_type == "patients") {
    summaries$grand_overall <- data[, .(count = length(unique(patid))), by = .(month)][, `:=`(gender = "Overall", age_band = "Overall")]
  } else {
    summaries$grand_overall <- data[, .(count = .N), by = .(month)][, `:=`(gender = "Overall", age_band = "Overall")]
  }
  
  result <- rbindlist(summaries, use.names = TRUE)
  setDT(result)
  result <- unique(result, by = c("month", "gender", "age_band"))
  
  return(result)
}

# Incident diagnosis calculation for combined data
calculate_monthly_incident_diagnoses_combined <- function(df_combined, condition) {
  cat("Processing", condition, "(COMBINED) - applying 1-year washout period across all sources\n")
  
  # Remove if eventdate is NA and apply date filters
  df_combined <- df_combined[!is.na(eventdate) & eventdate < end_date]
  
  if (nrow(df_combined) == 0) {
    cat("  No valid records after date filtering\n")
    return(NULL)
  }
  
  # Sort by patid and eventdate (regardless of source)
  setorder(df_combined, patid, eventdate)
  
  # Add counter for number of events per patient (across all sources)
  df_combined[, event_count := seq_len(.N), by = patid]
  df_combined[, days_since_prev := as.numeric(eventdate - shift(eventdate, 1L)), by = patid]
  
  # Remove events before 2015
  df_combined <- df_combined[eventdate >= as.Date("2015-01-01")]
  
  # Merge with denominator data to get dob and gender
  if (!"dob" %in% names(df_combined)) {
  df_combined <- merge(df_combined, 
                       denom_df[, .(patid, dob, gender, regstartdate)], 
                       by = "patid", 
                       all.x = TRUE)
  }
  # Calculate age at event and apply age filter
  df_combined[, age_band := get_age_band(dob, eventdate)]
  df_combined[, age_at_event := as.numeric(floor((eventdate - dob) / 365.25))]
  df_combined <- df_combined[age_at_event >= 18]  # Adults only
  
  if (nrow(df_combined) == 0) {
    cat("  No valid records after age filtering\n")
    return(NULL)
  }
  
  # Sort again after merge
  setorder(df_combined, patid, eventdate)
  df_combined[, month := floor_date(eventdate, "month")]
  df_combined[, gender := convert_gender(as.character(gender))]
  
  # For first observations, replace NA days_since_prev with days since registration
  df_combined[event_count == 1, days_since_prev := as.numeric(eventdate - regstartdate)]
  
  # First incident ever (first event with >= 365 days since registration)
  df_first_incident_ever <- df_combined[event_count == 1 & days_since_prev >= 365]
  
  # All incident episodes (any event with >= 365 days since previous event, across all sources)
  df_all_incidents <- df_combined[is.na(days_since_prev) | days_since_prev >= 365]
  
  cat("  First incident diagnoses:", nrow(df_first_incident_ever), "\n")
  cat("  All incident episodes:", nrow(df_all_incidents), "\n")
  
  gc()
  
  return(list(
    all_observations = df_combined,
    first_incident_ever = df_first_incident_ever, 
    all_incidents = df_all_incidents
  ))
}

# Main processing function for combined data
process_condition_monthly_combined <- function(condition) {
  cat("Processing condition:", condition, "(COMBINED)\n")
  
  # Load combined data
  file_path <- file.path(Datadir_define, "linkage/combined", paste0(condition, "_combined.parquet"))
  
  if (!file.exists(file_path)) {
    cat("  File not found:", file_path, "\n")
    return(NULL)
  }
  
  df <- read_parquet(file_path)
  setDT(df)
  
  # Merge with denominator file on patid
  df <- semi_join(df, denom_df, by = "patid")
  
  if (nrow(df) == 0) {
    cat("  No data for this condition\n")
    return(NULL)
  }
  
  # Prepare data for raw counts
  df_for_raw_counts <- df[!is.na(eventdate) & eventdate >= start_date & eventdate < end_date]
  
  if (nrow(df_for_raw_counts) == 0) {
    cat("  No data in date range\n")
    return(NULL)
  }
  
  # Merge with denominator to get demographics
  df_for_raw_counts <- merge(df_for_raw_counts, 
                             denom_df[, .(patid, dob, gender)], 
                             by = "patid", 
                             all.x = TRUE)
  
  df_for_raw_counts[, age_band := get_age_band(dob, eventdate)]
  df_for_raw_counts[, age_at_event := as.numeric(floor((eventdate - dob) / 365.25))]
  df_for_raw_counts <- df_for_raw_counts[age_at_event >= 18] 
  
  df_for_raw_counts[, month := floor_date(eventdate, "month")]
  df_for_raw_counts[, gender := convert_gender(as.character(gender))]
  
  # Create all summaries
  all_obs <- create_monthly_summaries(df_for_raw_counts, "observations")
  setDT(all_obs)
  setnames(all_obs, "count", paste0("all_obs_", condition))
  
  all_pat <- create_monthly_summaries(df_for_raw_counts, "patients")
  setDT(all_pat)
  setnames(all_pat, "count", paste0("all_pat_", condition))
  
  all_obs[, month := as.Date(month)]
  all_pat[, month := as.Date(month)]
  
  # Incident analysis (across all sources)
  incident_data <- calculate_monthly_incident_diagnoses_combined(df, condition)
  
  if (!is.null(incident_data)) {
    first_pat <- create_monthly_summaries(incident_data$first_incident_ever, "observations")
    setDT(first_pat)
    setnames(first_pat, "count", paste0("first_pat_", condition))
    first_pat[, month := as.Date(month)]
    
    all_incident_pat <- create_monthly_summaries(incident_data$all_incidents, "observations")
    setDT(all_incident_pat)
    setnames(all_incident_pat, "count", paste0("all_incident_pat_", condition))
    all_incident_pat[, month := as.Date(month)]
    
    washout_obs <- create_monthly_summaries(incident_data$all_observations, "observations")
    setDT(washout_obs)
    setnames(washout_obs, "count", paste0("obs_", condition))
    washout_obs[, month := as.Date(month)]
    
    # Merge all metrics
    condition_summary <- Reduce(function(x, y) {
      merge(x, y, by = c("month", "gender", "age_band"), all = TRUE)
    }, list(all_obs, all_pat, first_pat, all_incident_pat, washout_obs))
    setDT(condition_summary)
  } else {
    # Only raw counts available
    condition_summary <- merge(all_obs, all_pat, by = c("month", "gender", "age_band"), all = TRUE)
    setDT(condition_summary)
  }
  
  # Handle NAs efficiently
  count_cols <- names(condition_summary)[!names(condition_summary) %in% c("month", "gender", "age_band")]
  for (col in count_cols) {
    condition_summary[is.na(get(col)), (col) := 0L]
  }
  
  gc()
  cat("Completed:", condition, "(COMBINED)\n\n")
  return(condition_summary)
}

# Process all conditions -------------------------------------------------------
cat("=== Processing COMBINED data for all conditions ===\n\n")
start_time <- Sys.time()

combined_summaries <- list()

for (i in seq_along(conditions)) {
  condition <- conditions[i]
  cat("=== Processing COMBINED condition", i, "of", length(conditions), ":", condition, "===\n")
  
  result <- process_condition_monthly_combined(condition)
  
  if (!is.null(result)) {
    combined_summaries[[condition]] <- result
    cat("Successfully processed:", condition, "(COMBINED)\n")
  } else {
    cat("Skipped:", condition, "(COMBINED - no data)\n")
  }
  
  cat("Completed", i, "of", length(conditions), "COMBINED conditions\n")
  cat("Elapsed time:", round(difftime(Sys.time(), start_time, units = "mins"), 2), "minutes\n\n")
}

# Remove NULL results
combined_summaries <- combined_summaries[!sapply(combined_summaries, is.null)]
cat("Successfully processed", length(combined_summaries), "COMBINED conditions\n")

# Merge results ---------------------------------------------------------------
if (length(combined_summaries) > 0) {
  cat("\n=== Merging COMBINED condition summaries ===\n")
  
  combined_final_result <- Reduce(function(x, y) {
    merge(x, y, by = c("month", "gender", "age_band"), all = TRUE)
  }, c(list(all_monthly_results), combined_summaries))
  setDT(combined_final_result)
  
  combined_final_result <- combined_final_result[gender %in% c("Male", "Female", "Overall")]
  
  # Calculate proportions
  cat("Adding COMBINED proportions...\n")
  for (condition in names(combined_summaries)) {
    count_cols <- names(combined_final_result)[grepl(paste0("_", condition, "$"), names(combined_final_result))]
    
    for (count_col in count_cols) {
      combined_final_result[is.na(get(count_col)), (count_col) := 0]
      
      prop_col <- paste0("prop_", count_col)
      combined_final_result[, (prop_col) := fifelse(
        denom_count > 0,
        (get(count_col) / denom_count) * 100,
        NA_real_
      )]
    }
  }
  
  # Suppress small counts
  cat("Suppressing small COMBINED counts...\n")
  count_cols_to_suppress <- names(combined_final_result)[grepl("^(obs|pat|first_pat|all_incident_pat|all_obs|all_pat)_", names(combined_final_result))]
  for (col in count_cols_to_suppress) {
    combined_final_result[get(col) < 5 & get(col) > 0, (col) := -1]
  }
  
  # Save COMBINED results
  cat("Saving COMBINED results...\n")
  combined_output_file <- file.path(Project_dir, "monthly_results_combined.csv")
  fwrite(combined_final_result, combined_output_file)
  write_parquet(combined_final_result, file.path(Project_dir, "monthly_results_combined.parquet"))
  
  cat("COMBINED results saved to:", combined_output_file, "\n")
  cat("COMBINED dataset:", nrow(combined_final_result), "rows x", ncol(combined_final_result), "columns\n")
}

# Summary statistics ----------------------------------------------------------
cat("\n=== Analysis Complete ===\n")
cat("Total processing time:", round(difftime(Sys.time(), start_time, units = "mins"), 2), "minutes\n")

if (length(combined_summaries) > 0) {
  cat("\nCOMBINED: Processed", length(combined_summaries), "conditions\n")
}

cat("\nFiles saved:\n")
if (length(combined_summaries) > 0) {
  cat("  - monthly_results_combined.csv\n")
  cat("  - monthly_results_combined.parquet\n")
}
