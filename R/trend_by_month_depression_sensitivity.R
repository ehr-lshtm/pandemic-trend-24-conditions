###################################################################################################
# Name: Monthly Analysis with Monthly Denominators - Sensitivity Analysis
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date Jul 2025
# Description: Compare full depression data vs excluding medcodeid 2164005017
###################################################################################################

packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "viridis", "furrr", "future")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)

#######################################################
setwd(Datadir_define)

# Load denominator file
denom_counts <- read_csv(file.path(Project_dir, "monthly_denominator_summary_long.csv"))
setDT(denom_counts)

# Configuration ----------------------------------------------------------------
condition <- "depression"
start_date <- as.Date("2015-01-01")
end_date <- as.Date("2024-01-01")

all_months <- seq(floor_date(start_date, "month"), 
                  floor_date(end_date, "month"), 
                  by = "month")

# Prepare denominators data
denom_counts[, denom_count := as.numeric(denom_count)]
setnames(denom_counts, "age", "age_band", skip_absent = TRUE)
denom_counts[age_band == "All Ages", age_band := "Overall"]

all_monthly_results <- copy(denom_counts)
all_monthly_results[is.na(denom_count), denom_count := 0]
all_monthly_results[, month := as.Date(paste0(month, "-01"))]

# Helper functions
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

create_monthly_summaries <- function(data, count_type = "observations") {
  if (nrow(data) == 0) {
    return(data.table(month = as.Date(character()), gender = character(), age_band = character()))
  }
  
  summaries <- list()
  
  if (count_type == "patients") {
    summaries$base <- data[, .(count = length(unique(patid))), by = .(month, gender, age_band)]
    summaries$gender_overall <- data[, .(count = length(unique(patid))), by = .(month, age_band)][, gender := "Overall"]
    summaries$age_overall <- data[, .(count = length(unique(patid))), by = .(month, gender)][, age_band := "Overall"]
    summaries$grand_overall <- data[, .(count = length(unique(patid))), by = .(month)][, `:=`(gender = "Overall", age_band = "Overall")]
  } else {
    summaries$base <- data[, .(count = .N), by = .(month, gender, age_band)]
    summaries$gender_overall <- data[, .(count = .N), by = .(month, age_band)][, gender := "Overall"]
    summaries$age_overall <- data[, .(count = .N), by = .(month, gender)][, age_band := "Overall"]
    summaries$grand_overall <- data[, .(count = .N), by = .(month)][, `:=`(gender = "Overall", age_band = "Overall")]
  }
  
  result <- rbindlist(summaries, use.names = TRUE)
  result <- unique(result, by = c("month", "gender", "age_band"))
  
  return(result)
}

calculate_monthly_incident_diagnoses <- function(df_combined, condition) {
  cat("Processing", condition, "- applying 1-year washout period\n")
  
  df_combined <- df_combined[!is.na(obsdate) & obsdate < end_date]
  df_combined[, obs_count := seq_len(.N), by = patid]
  df_combined[, days_since_prev := as.numeric(obsdate - shift(obsdate, 1L)), by = patid]
  df_combined <- df_combined[obsdate >= as.Date("2015-01-01")]
  
  df_combined[, age_band := get_age_band(dob, obsdate)]
  df_combined[, age_at_obs := as.numeric(floor((obsdate - dob) / 365.25))]
  df_combined <- df_combined[age_at_obs >= 18]
  
  setorder(df_combined, patid, obsdate)
  df_combined[, month := floor_date(obsdate, "month")]
  df_combined[, gender := convert_gender(as.character(gender))]
  
  df_combined[obs_count == 1, days_since_prev := as.numeric(obsdate - regstartdate)]
  
  df_first_incident_ever <- df_combined[obs_count == 1 & days_since_prev >= 365]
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

# MODIFIED: Main processing function with analysis_type parameter
process_condition_monthly <- function(condition, analysis_type = "full") {
  cat("Processing condition:", condition, "- Analysis type:", analysis_type, "\n")
  
  # Load data
  denom_df <- read_parquet(file.path(Project_dir, "202412_Pat_Denominator.parquet"))
  setDT(denom_df)
  file_path <- file.path(Datadir_define, paste0(condition, "_Observation.parquet"))
  df <- read_parquet(file_path)
  setDT(df)
  
  # Merge with denominator file on patid
  df <- semi_join(df, denom_df, by = "patid")
  
  # NEW: Apply exclusion if analysis_type is "excluded"
  if (analysis_type == "excluded") {
    original_rows <- nrow(df)
    df <- df[medcodeid != "2164005017"]
    cat("  Excluded code for \"depressed mood\":", original_rows - nrow(df), "rows removed\n")
  }
  
  df[, c("consid", "region", "obstypeid") := NULL]
  
  # Prepare data for raw counts
  df_for_raw_counts <- df[!is.na(obsdate) & obsdate >= start_date & obsdate < end_date]
  df_for_raw_counts[, age_band := get_age_band(dob, obsdate)]
  df_for_raw_counts[, age_at_obs := as.numeric(floor((obsdate - dob) / 365.25))]
  df_for_raw_counts <- df_for_raw_counts[age_at_obs >= 18] 
  
  df_for_raw_counts[, month := floor_date(obsdate, "month")]
  df_for_raw_counts[, gender := convert_gender(as.character(gender))]
  
  # Create all summaries with suffix based on analysis type
  suffix <- ifelse(analysis_type == "full", "", "_excl")
  
  all_obs <- create_monthly_summaries(df_for_raw_counts, "observations")
  setnames(all_obs, "count", paste0("all_obs_", condition, suffix))
  
  all_pat <- create_monthly_summaries(df_for_raw_counts, "patients")
  setnames(all_pat, "count", paste0("all_pat_", condition, suffix))
  
  # Incident analysis
  incident_data <- calculate_monthly_incident_diagnoses(df, condition)
  
  if (!is.null(incident_data)) {
    first_pat <- create_monthly_summaries(incident_data$first_incident_ever, "observations")
    setnames(first_pat, "count", paste0("first_pat_", condition, suffix))
    
    all_incident_pat <- create_monthly_summaries(incident_data$all_incidents, "observations")
    setnames(all_incident_pat, "count", paste0("all_incident_pat_", condition, suffix))
    
    washout_obs <- create_monthly_summaries(incident_data$all_observations, "observations")
    setnames(washout_obs, "count", paste0("obs_", condition, suffix))
    
    condition_summary <- Reduce(function(x, y) {
      merge(x, y, by = c("month", "gender", "age_band"), all = TRUE)
    }, list(all_obs, all_pat, first_pat, all_incident_pat, washout_obs))
  } else {
    condition_summary <- merge(all_obs, all_pat, by = c("month", "gender", "age_band"), all = TRUE)
  }
  
  count_cols <- names(condition_summary)[!names(condition_summary) %in% c("month", "gender", "age_band")]
  for (col in count_cols) {
    condition_summary[is.na(get(col)), (col) := 0L]
  }
  
  gc()
  cat("Completed:", condition, "-", analysis_type, "\n\n")
  return(condition_summary)
}

# NEW: Process both analyses
start_time <- Sys.time()

cat(strrep("=", 80), "\n")
cat("ANALYSIS 1: FULL DEPRESSION DATA\n")
cat(strrep("=", 80), "\n")
result_full <- process_condition_monthly(condition, analysis_type = "full")

cat("\n", strrep("=", 80), "\n")
cat("ANALYSIS 2: EXCLUDING MEDCODEID FOR DEPRESSED MOOD\n")
cat(strrep("=", 80), "\n")
result_excluded <- process_condition_monthly(condition, analysis_type = "excluded")

# Merge both results with denominators
cat("Merging results...\n")
final_result <- Reduce(function(x, y) {
  merge(x, y, by = c("month", "gender", "age_band"), all = TRUE)
}, list(all_monthly_results, result_full, result_excluded))

final_result <- final_result[gender %in% c("Male", "Female", "Overall")]

# Calculate proportions for both analyses
cat("Adding proportions...\n")
for (suffix in c("", "_excl")) {
  count_cols <- names(final_result)[grepl(paste0("_", condition, suffix, "$"), names(final_result))]
  
  for (count_col in count_cols) {
    final_result[is.na(get(count_col)), (count_col) := 0]
    
    prop_col <- paste0("prop_", count_col)
    final_result[, (prop_col) := fifelse(
      denom_count > 0,
      (get(count_col) / denom_count) * 1000,
      NA_real_
    )]
  }
}

# Suppress small counts
cat("Suppressing small counts...\n")
count_cols_to_suppress <- names(final_result)[grepl("^(obs|pat|first_pat|all_incident_pat|all_obs|all_pat)_", names(final_result))]
for (col in count_cols_to_suppress) {
  final_result[get(col) < 5 & get(col) > 0, (col) := -1]
}

# Save results
cat("Saving results...\n")
output_file <- file.path(Project_dir, "monthly_results_depression_sensitivity_analysis.csv")
write_csv(final_result, output_file)
write_parquet(final_result, file.path(Project_dir, "monthly_results_depression_sensitivity_analysis.parquet"))

# Prepare data for plotting
monthly_results_overall <- final_result[age_band == "Overall" & gender == "Overall"]
monthly_results_overall <- monthly_results_overall[month >= as.Date("2017-01-01") & month <= as.Date("2023-04-01")]

all_monthly_results_filtered <- monthly_results_overall %>%
  filter(denom_count >= 1000)

# Define plotting parameters
palette <- turbo(2)
common_x_scale <- scale_x_date(date_breaks = "12 months", date_labels = "%m-%Y", 
                               limits = as.Date(c("2017-01-01", "2023-03-31")))

# NEW: Comparison plots with both analyses

# Plot 1: Monthly Patient Counts - Comparison
all_monthly_results_filtered <- all_monthly_results_filtered[order(month)]

p1 <- ggplot(all_monthly_results_filtered, aes(x = month)) +
  geom_line(aes(y = all_pat_depression, color = "Full data"), linewidth = 1) +
  geom_line(aes(y = all_pat_depression_excl, color = "Excluding depressed mood"), 
            linewidth = 1, linetype = "dashed") +
  labs(title = "Monthly Patient Counts",
       subtitle = "Full data vs excluding code for depressed mood",
       x = "Month",
       y = "Number of Patients") +
  common_x_scale +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_blank(),
    legend.position = "bottom"
  )
print(p1)

ggsave(filename = file.path(Project_dir, "comparison_monthly_patient_total_overall.png"),
       plot = p1, width = 12, height = 8, dpi = 300)

# Plot 2: Monthly First Patient Counts - Comparison
p2 <- ggplot(all_monthly_results_filtered, aes(x = month)) +
  geom_line(aes(y = first_pat_depression, color = "Full data"), linewidth = 1) +
  geom_line(aes(y = first_pat_depression_excl, color = "Excluding depressed mood"), 
            linewidth = 1, linetype = "dashed") +
  labs(title = "Monthly First Patient Counts ",
       subtitle = "Full data vs excluding medcodeid for depressed mood",
       x = "Month",
       y = "Number of First Patients") +
  scale_y_continuous(labels = scales::comma) +
  common_x_scale +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_blank(),
    legend.position = "bottom"
  )

ggsave(filename = file.path(Project_dir, "comparison_first_diag_monthly_overall.png"),
       plot = p2, width = 12, height = 8, dpi = 300)

# Plot 3: Proportion of patients with first diagnosis - Comparison
p3 <- ggplot(all_monthly_results_filtered, aes(x = month)) +
  geom_line(aes(y = prop_first_pat_depression, color = "Main analysis"), linewidth = 1) +
  geom_line(aes(y = prop_first_pat_depression_excl, color = "Sensitivty analysis"), 
            linewidth = 1, linetype = "dashed") +
  labs(title = "Proportion of Patients with First Diagnosis of Depression in CPRD only",
       subtitle = "Main analysis vs sensivity analysis excluding depressed mood",
       x = "Month",
       y = "Rates per 1,000 patients") +
  scale_y_continuous(labels = scales::comma) +
  common_x_scale +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_blank(),
    legend.position = "bottom"
  )

ggsave(filename = file.path(Project_dir, "sensitivity_analysis_depression_code.png"),
       plot = p3, width = 12, height = 8, dpi = 300)

# Plot 4: First diagnoses after a year - Comparison
p4 <- ggplot(all_monthly_results_filtered, aes(x = month)) +
  geom_line(aes(y = prop_all_incident_pat_depression, color = "Full data"), linewidth = 1) +
  geom_line(aes(y = prop_all_incident_pat_depression_excl, color = "Excluding depressed mood"), 
            linewidth = 1, linetype = "dashed") +
  labs(title = "Proportion with First Diagnosis (1-year lookback)",
       subtitle = "Full data vs excluding medcodeid depressed mood",
       x = "Month",
       y = "% of patients with first diagnosis (1-year lookback)") +
  scale_y_continuous(labels = scales::comma) +
  common_x_scale +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_blank(),
    legend.position = "bottom"
  )

ggsave(filename = file.path(Project_dir, "comparison_prop_first_in_year_diag_monthly.png"),
       plot = p4, width = 12, height = 8, dpi = 300)

# Summary statistics
cat("\n", strrep("=", 80), "\n")
cat("SUMMARY STATISTICS\n")
cat(strrep("=", 80), "\n")
cat("Total patients (full data):", sum(all_monthly_results_filtered$all_pat_depression, na.rm = TRUE), "\n")
cat("Total patients (excluded):", sum(all_monthly_results_filtered$all_pat_depression_excl, na.rm = TRUE), "\n")
cat("Difference:", sum(all_monthly_results_filtered$all_pat_depression, na.rm = TRUE) - 
      sum(all_monthly_results_filtered$all_pat_depression_excl, na.rm = TRUE), "\n\n")

cat("Total first patients (full data):", sum(all_monthly_results_filtered$first_pat_depression, na.rm = TRUE), "\n")
cat("Total first patients (excluded):", sum(all_monthly_results_filtered$first_pat_depression_excl, na.rm = TRUE), "\n")
cat("Difference:", sum(all_monthly_results_filtered$first_pat_depression, na.rm = TRUE) - 
      sum(all_monthly_results_filtered$first_pat_depression_excl, na.rm = TRUE), "\n\n")

cat("Analysis complete!\n")
cat("Total processing time:", round(difftime(Sys.time(), start_time, units = "mins"), 2), "minutes\n")
cat("Saved to:", output_file, "\n")