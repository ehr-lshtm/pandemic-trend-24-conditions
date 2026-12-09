###################################################################################################
# Name: 02_gen_denominators_monthly_region
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date Jul 2025
# Description: Generate monthly denominator counts by region
###################################################################################################
install.packages("future", type = "binary")
library(furrr)
packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "viridis", "furrr", "future")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}
lapply(packages, library, character.only = TRUE)
#######################################################

# Load denominator file 
denom_df <- read_parquet(file.path(Project_dir, "202412_Pat_Denominator.parquet"))
setDT(denom_df)

# Remove unnecessary columns
denom_df[, c("cprd_ddate", "regstartdate", "regenddate") := NULL]

# Load region lookup
region_lookup <- fread(file.path(RF_dir, "Region.txt"))
region_lookup[, regionid := as.character(regionid)]

# Merge denom with region lookup to get region names
denom_df <- merge(denom_df, region_lookup, 
                  by.x = "region", by.y = "regionid", all.x = TRUE)

# Rename Description column to region_name for consistency
if ("Description" %in% names(denom_df)) {
  setnames(denom_df, "Description", "region_name")
}

# If dob doesn't exist in the data, create
if (!"dob" %in% names(denom_df)) {
  denom_df[, dob := fifelse(is.na(mob), as.IDate(paste0(yob, "-07-01")), as.IDate(paste(yob, mob, 15, sep = "-")))]
}

# List of months: 2017-01-01 - 2023-03-31
start_date <- as.Date("2017-01-01")
end_date <- as.Date("2023-03-31")

# Generate monthly sequence
months <- seq(from = start_date, to = end_date, by = "month")

cat("Generating monthly denominators by region for", length(months), "months\n")
cat("From:", min(months), "to:", max(months), "\n")

# Function to calculate age at a specific date
calculate_age <- function(dob, reference_date) {
  age_years <- as.numeric(difftime(reference_date, dob, units = "days")) / 365.25
  return(age_years)
}

monthly_results <- list()

# Loop through each month and calculate denominators by region
for (i in seq_along(months)) {
  current_month <- months[i]
  current_month_label <- format(current_month, "%Y-%m")
  
  cat("Processing month:", current_month_label, "(", i, "of", length(months), ")\n")
  
  # Filter patients who meet all criteria for this month:
  # 1. Were registered before or during this month (start_month <= current month)
  # 2. Were still registered during this month (end_month >= current month OR end_month is missing)
  # 3. Have a valid date of birth
  # 4. Are at least 18 years old at the start of this month
  
  eligible_patients <- denom_df[
    start_month <= current_month & 
      (is.na(end_month) | end_month > current_month) &
      !is.na(dob) &
      calculate_age(dob, current_month) >= 18
  ]
  
  # Count by region
  region_counts <- eligible_patients[, .(denom_count = .N), by = .(region_name)]
  
  # Add month information
  region_counts[, `:=`(month_date = current_month,
                       month_label = current_month_label)]
  
  # Also calculate overall total for this month
  total_count <- nrow(eligible_patients)
  
  overall_row <- data.table(
    region_name = "Overall",
    denom_count = total_count,
    month_date = current_month,
    month_label = current_month_label
  )
  
  # Combine region counts with overall total
  month_summary <- rbind(region_counts, overall_row)
  
  # Add to our results list
  monthly_results[[i]] <- month_summary
  
  # Memory cleanup every 50 months
  if (i %% 50 == 0) {
    gc()
    cat("Completed", i, "months, memory cleaned\n")
  }
}

# Combine all monthly results into one data frame
summary_data_long <- rbindlist(monthly_results)

# Reorder columns for clarity
setcolorder(summary_data_long, c("month_label", "month_date", "region_name", "denom_count"))

# Sort by month and region
setorder(summary_data_long, month_date, region_name)

# Save the long format data
write.csv(summary_data_long, file.path(Project_dir, "monthly_denominator_summary_region.csv"), row.names = FALSE)

cat("Saved monthly region summary with", nrow(summary_data_long), "rows\n")

# Display structure of final dataset
head(summary_data_long, 20)

# Display summary statistics
cat("\nSummary Statistics:\n")

# Get unique regions (excluding Overall)
unique_regions <- summary_data_long[region_name != "Overall", unique(region_name)]
cat("Number of regions:", length(unique_regions), "\n")
cat("Regions:", paste(unique_regions, collapse = ", "), "\n\n")

# Overall statistics
overall_monthly <- summary_data_long[region_name == "Overall"]
cat("Total months:", nrow(overall_monthly), "\n")
cat("Average monthly count (Overall):", round(mean(overall_monthly$denom_count), 0), "\n")
cat("Min monthly count (Overall):", min(overall_monthly$denom_count), "\n")
cat("Max monthly count (Overall):", max(overall_monthly$denom_count), "\n\n")

# Statistics by region
cat("Average monthly counts by region:\n")
region_avgs <- summary_data_long[region_name != "Overall", 
                                 .(avg_count = mean(denom_count),
                                   min_count = min(denom_count),
                                   max_count = max(denom_count)), 
                                 by = region_name][order(-avg_count)]
print(region_avgs)

# Create visualizations

# 1. Overall trend plot
overall_data_plot <- summary_data_long[region_name == "Overall"]

p1 <- ggplot(overall_data_plot, aes(x = month_date, y = denom_count)) +
  geom_line(color = "blue", linewidth = 0.7) +
  geom_point(color = "red", size = 0.3) +
  labs(
    title = "Monthly Denominator Counts (Overall)",
    subtitle = "Patients aged 18+ registered each month (2017-2023)",
    x = "Month",
    y = "Number of Patients"
  ) +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_date(date_breaks = "3 months", date_labels = "%Y-%m")

print(p1)
ggsave(file.path(Project_dir, "monthly_denominator_region_overall_plot.png"), 
       plot = p1, width = 12, height = 6, dpi = 300)

# 2. Region breakdown over time
region_data_plot <- summary_data_long[region_name != "Overall"]

p2 <- ggplot(region_data_plot, aes(x = month_date, y = denom_count, color = region_name)) +
  geom_line(linewidth = 0.7) +
  labs(
    title = "Monthly Denominator Counts by Region",
    subtitle = "Patients aged 18+ registered each month (2017-2023)",
    x = "Month",
    y = "Number of Patients",
    color = "Region"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom") +
  scale_y_continuous(labels = scales::comma) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  scale_color_viridis_d()

print(p2)
ggsave(file.path(Project_dir, "monthly_denominator_region_plot.png"), 
       plot = p2, width = 14, height = 8, dpi = 300)

# 3. Average counts by region (bar chart)
avg_by_region <- summary_data_long[region_name != "Overall", 
                                   .(avg_count = mean(denom_count)), 
                                   by = region_name][order(-avg_count)]

p3 <- ggplot(avg_by_region, aes(x = reorder(region_name, avg_count), y = avg_count, fill = region_name)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Average Monthly Denominator Counts by Region",
    subtitle = "Average across all months (2017-2023)",
    x = "Region",
    y = "Average Number of Patients"
  ) +
  scale_y_continuous(labels = scales::comma) +
  scale_fill_viridis_d() +
  theme_minimal() +
  theme(legend.position = "none")

print(p3)
ggsave(file.path(Project_dir, "monthly_denominator_region_avg_plot.png"), 
       plot = p3, width = 10, height = 8, dpi = 300)

# 4. Faceted plot by region
region_facet_data <- summary_data_long[region_name != "Overall"]

p4 <- ggplot(region_facet_data, aes(x = month_date, y = denom_count)) +
  geom_line(color = "steelblue", linewidth = 0.5) +
  facet_wrap(~region_name, scales = "free_y", ncol = 3) +
  labs(
    title = "Monthly Denominator Counts by Region (Faceted)",
    subtitle = "Patients aged 18+ registered each month (2017-2023)",
    x = "Month",
    y = "Number of Patients"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
        strip.text = element_text(face = "bold")) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_date(date_breaks = "12 months", date_labels = "%Y")

print(p4)
ggsave(file.path(Project_dir, "monthly_denominator_region_facet_plot.png"), 
       plot = p4, width = 16, height = 10, dpi = 300)

# 5. Proportion of total by region over time
proportion_data <- summary_data_long %>%
  filter(region_name != "Overall") %>%
  group_by(month_date) %>%
  mutate(total = sum(denom_count),
         proportion = denom_count / total * 100) %>%
  ungroup()

p5 <- ggplot(proportion_data, aes(x = month_date, y = proportion, fill = region_name)) +
  geom_area(alpha = 0.7) +
  labs(
    title = "Regional Distribution of Patients Over Time",
    subtitle = "Proportion of total patients by region (2017-2023)",
    x = "Month",
    y = "Percentage of Total Patients",
    fill = "Region"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom") +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  scale_fill_viridis_d()

print(p5)
ggsave(file.path(Project_dir, "monthly_denominator_region_proportion_plot.png"), 
       plot = p5, width = 14, height = 8, dpi = 300)

cat("\nFiles created:\n")
cat("- monthly_denominator_summary_region.csv (long format by region)\n")
cat("- monthly_denominator_region_overall_plot.png (overall trend)\n")
cat("- monthly_denominator_region_plot.png (all regions over time)\n")
cat("- monthly_denominator_region_avg_plot.png (average by region)\n")
cat("- monthly_denominator_region_facet_plot.png (faceted by region)\n")
cat("- monthly_denominator_region_proportion_plot.png (regional proportions)\n")

cat("\nMonthly processing by region complete!\n")
cat("Generated", nrow(summary_data_long), "region-month records\n")

gc()