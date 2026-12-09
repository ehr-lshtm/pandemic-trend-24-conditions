###################################################################################################
# Name: monthly_analysis_region.R
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date: Oct 2025
# Description: Monthly analysis by region using monthly denominators
###################################################################################################

packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "viridis", "RColorBrewer")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)

#######################################################
setwd(Datadir_define)

# Load denominator file by region
denom_counts_region <- read_csv(file.path(Project_dir, "monthly_denominator_summary_region.csv"))
setDT(denom_counts_region)

# Load region lookup to map region codes to region_name
region_lookup <- fread(file.path(lookup_dir, "Region.txt"))
region_lookup[, regionid := as.character(regionid)]
if ("Description" %in% names(region_lookup)) {
  setnames(region_lookup, "Description", "region_name")
}

# Configuration ----------------------------------------------------------------
conditions <- c("breast_cancer", "prostate_cancer", "afib", "chd", "heart_failure", "hypertension", "pad", "stroke", 
                "dementia", "ra", "epilepsy", "smi", "depression", "asthma", 
                "copd", "bowel_cancer", "lung_cancer", 
                "melanoma", "ckd", "fracture", "gastroenteritis", "uti", 
                "retinal_detachment", "diabetes")

start_date <- as.Date("2015-01-01")
end_date <- as.Date("2024-01-01")

# Create monthly sequence
all_months <- seq(floor_date(start_date, "month"), 
                  floor_date(end_date, "month"), 
                  by = "month")

# Prepare denominators data
denom_counts_region[, denom_count := as.numeric(denom_count)]
denom_counts_region[, month := as.Date(paste0(month_label, "-01"))]

# Use denominators as base 
all_monthly_results_region <- copy(denom_counts_region)
all_monthly_results_region[is.na(denom_count), denom_count := 0]
#remove Northern Ireland
all_monthly_results_region <- all_monthly_results_region[region_name != "Northern Ireland"]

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

# Optimized summary function for regional data
create_monthly_summaries_region <- function(data, count_type = "observations") {
  if (nrow(data) == 0) {
    return(data.table(month = as.Date(character()), region_name = character(), count = integer() ))
  }
  
  # Create summary by region_name (already mapped from region)
  if (count_type == "patients") {
    summary_data <- data[, .(count = length(unique(patid))), by = .(month, region_name)]
  } else {
    summary_data <- data[, .(count = .N), by = .(month, region_name)]
  }
  
  return(summary_data)
}

# Incident diagnosis calculation
calculate_monthly_incident_diagnoses <- function(df_combined, condition) {
  cat("Processing", condition, "- applying 1-year washout period\n")
  
  # Remove if obsdate is NA and apply date filters
  df_combined <- df_combined[!is.na(obsdate) & obsdate < end_date]
  
  # Add counter for number of observations per patient
  df_combined[, obs_count := seq_len(.N), by = patid]
  df_combined[, days_since_prev := as.numeric(obsdate - shift(obsdate, 1L)), by = patid]
  
  # Remove obsdates before 2015
  df_combined <- df_combined[obsdate >= as.Date("2015-01-01")]
  
  # Add age_band and apply age filter
  df_combined[, age_band := get_age_band(dob, obsdate)]
  df_combined[, age_at_obs := as.numeric(floor((obsdate - dob) / 365.25))]
  df_combined <- df_combined[age_at_obs >= 18]
  
  # Sort on patid and obsdate
  setorder(df_combined, patid, obsdate)
  df_combined[, month := floor_date(obsdate, "month")]
  df_combined[, gender := convert_gender(as.character(gender))]
  
  # For first observations, replace NA days_since_prev with days since registration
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

# Main processing function for regional data
process_condition_monthly_region <- function(condition) {
  cat("Processing condition:", condition, "\n")
  
  # Load data
  denom_df <- read_parquet(file.path(Project_dir, "202412_Pat_Denominator.parquet"))
  setDT(denom_df)
  file_path <- file.path(Datadir_define, paste0(condition, "_Observation.parquet"))
  df <- read_parquet(file_path)
  setDT(df)
  
  # Merge with denominator file on patid
  df <- semi_join(df, denom_df, by = "patid")
  
  # Filter observations with is_monitoring_invite = TRUE
  #df <- df[is.na(is_monitoring_invite) | is_monitoring_invite == FALSE]
  
  # Map region codes to region_name using the lookup table
  if ("region" %in% names(df)) {
    df[, region := as.character(region)]
    df <- merge(df, region_lookup, by.x = "region", by.y = "regionid", all.x = TRUE)
  } else {
    cat("Warning: 'region' column not found in data for", condition, "\n")
    return(NULL)
  }
  
  # Remove unnecessary variables
  df[, c("consid", "obstypeid", "region") := NULL]
  
  if (condition == "prostate_cancer") {
    df <- df[gender == 1]
  }
  
  if (condition == "breast_cancer") {
    df <- df[gender == 2]
  }
  
  # Prepare data for raw counts
  df_for_raw_counts <- df[!is.na(obsdate) & obsdate >= start_date & obsdate < end_date]
  df_for_raw_counts[, age_band := get_age_band(dob, obsdate)]
  df_for_raw_counts[, age_at_obs := as.numeric(floor((obsdate - dob) / 365.25))]
  df_for_raw_counts <- df_for_raw_counts[age_at_obs >= 18] 
  
  df_for_raw_counts[, month := floor_date(obsdate, "month")]
  df_for_raw_counts[, gender := convert_gender(as.character(gender))]
  
  # Create all summaries by region_name
  all_obs <- create_monthly_summaries_region(df_for_raw_counts, "observations")
  setnames(all_obs, "count", paste0("all_obs_", condition))
  
  all_pat <- create_monthly_summaries_region(df_for_raw_counts, "patients")
  setnames(all_pat, "count", paste0("all_pat_", condition))
  
  # Incident analysis
  incident_data <- calculate_monthly_incident_diagnoses(df, condition)
  
  if (!is.null(incident_data)) {
    first_pat <- create_monthly_summaries_region(incident_data$first_incident_ever, "observations")
    setnames(first_pat, "count", paste0("first_pat_", condition))
    
    all_incident_pat <- create_monthly_summaries_region(incident_data$all_incidents, "observations")
    setnames(all_incident_pat, "count", paste0("all_incident_pat_", condition))
    
    washout_obs <- create_monthly_summaries_region(incident_data$all_observations, "observations")
    setnames(washout_obs, "count", paste0("obs_", condition))
    
    # Merge all metrics by region_name
    condition_summary <- Reduce(function(x, y) {
      merge(x, y, by = c("month", "region_name"), all = TRUE)
    }, list(all_obs, all_pat, first_pat, all_incident_pat, washout_obs))
  } else {
    # Only raw counts available
    condition_summary <- merge(all_obs, all_pat, by = c("month", "region_name"), all = TRUE)
  }
  
  # Handle NAs efficiently
  count_cols <- names(condition_summary)[!names(condition_summary) %in% c("month", "region_name")]
  for (col in count_cols) {
    condition_summary[is.na(get(col)), (col) := 0L]
  }
  
  gc()
  cat("Completed:", condition, "\n\n")
  return(condition_summary)
}

# Process all conditions
cat("Processing", length(conditions), "conditions for regional monthly analysis...\n")
start_time <- Sys.time()

condition_summaries_region <- list()

for (i in seq_along(conditions)) {
  condition <- conditions[i]
  cat("=== Processing condition", i, "of", length(conditions), ":", condition, "===\n")
  
  result <- process_condition_monthly_region(condition)
  
  if (!is.null(result)) {
    condition_summaries_region[[condition]] <- result
    cat("Successfully processed:", condition, "\n")
  } else {
    cat("Skipped:", condition, "(no data)\n")
  }
  
  cat("Completed", i, "of", length(conditions), "conditions\n")
  cat("Elapsed time:", round(difftime(Sys.time(), start_time, units = "mins"), 2), "minutes\n\n")
}

# Remove NULL results and merge
condition_summaries_region <- condition_summaries_region[!sapply(condition_summaries_region, is.null)]
cat("Successfully processed", length(condition_summaries_region), "conditions\n")

cat("Merging all condition summaries...\n")
final_result_region <- Reduce(function(x, y) {
  merge(x, y, by = c("month", "region_name"), all = TRUE)
}, c(list(all_monthly_results_region), condition_summaries_region))

# Calculate proportions
cat("Adding proportions...\n")
for (condition in names(condition_summaries_region)) {
  count_cols <- names(final_result_region)[grepl(paste0("_", condition, "$"), names(final_result_region))]
  
  for (count_col in count_cols) {
    final_result_region[is.na(get(count_col)), (count_col) := 0]
    
    prop_col <- paste0("prop_", count_col)
    final_result_region[, (prop_col) := fifelse(
      denom_count > 0,
      (get(count_col) / denom_count) * 100,
      NA_real_
    )]
  }
}

# Suppress small counts
cat("Suppressing small counts...\n")
count_cols_to_suppress <- names(final_result_region)[grepl("^(obs|pat|first_pat|all_incident_pat|all_obs|all_pat)_", names(final_result_region))]
for (col in count_cols_to_suppress) {
  final_result_region[get(col) < 5 & get(col) > 0, (col) := -1]
}

# Save results
cat("Saving results...\n")
output_file <- file.path(Project_dir, "monthly_results_region.csv")
write_csv(final_result_region, output_file)
write_parquet(final_result_region, file.path(Project_dir, "monthly_results_region.parquet"))

# Filter for analysis period
monthly_results_region <- read_parquet(file.path(Project_dir, "monthly_results_region.parquet"))
monthly_results_region_filtered <- monthly_results_region[month >= as.Date("2017-01-01") & month <= as.Date("2023-04-01")]

# Apply final filters
cat("Applying final filters...\n")
monthly_results_region_filtered <- monthly_results_region_filtered %>%
  filter(denom_count >= 1000)  # Only include months with reasonable denominators

cat("Analysis complete!\n")
cat("Final regional dataset:", nrow(monthly_results_region_filtered), "rows x", ncol(monthly_results_region_filtered), "columns\n")
cat("Total processing time:", round(difftime(Sys.time(), start_time, units = "mins"), 2), "minutes\n")
cat("Saved to:", output_file, "\n")

# Optional: Create summary plots by region (exclude Overall)
monthly_results_region_plot <- monthly_results_region_filtered[region_name != "Overall"]

# Create a distinct color palette using RColorBrewer Set1 and Dark2 combined
n_regions <- length(unique(monthly_results_region_plot$region_name))

# Use a combination of color palettes for better distinction
if (n_regions <= 9) {
  palette <- RColorBrewer::brewer.pal(n_regions, "Set1")
} else if (n_regions <= 17) {
  palette <- c(RColorBrewer::brewer.pal(9, "Set1"), 
               RColorBrewer::brewer.pal(min(8, n_regions - 9), "Dark2"))
} else {
  # For many regions, use Paired palette which has good contrast
  palette <- colorRampPalette(RColorBrewer::brewer.pal(12, "Paired"))(n_regions)
}

# Define common x-axis scale
common_x_scale <- scale_x_date(date_breaks = "12 months", date_labels = "%m-%Y", 
                               limits = as.Date(c("2017-01-01", "2023-03-31")))

# Plot example: Denominator counts by region (excluding Overall)
p <- ggplot(monthly_results_region_plot, aes(x = month, y = denom_count, color = region_name)) +
  geom_line(linewidth = 1) +
  labs(title = "Monthly Denominator Counts by Region",
       x = "Month",
       y = "Denominator Count",
       color = "Region") +
  scale_y_continuous(labels = scales::comma, limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  common_x_scale +
  scale_color_manual(values = palette) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom",
    legend.text = element_text(size = 9)
  ) +
  guides(color = guide_legend(nrow = 2))

ggsave(
  filename = file.path(Project_dir, "monthly_denominator_region.png"),
  plot = p,
  width = 12,
  height = 8,
  dpi = 300
)

cat("\nRegional analysis complete and saved!\n")