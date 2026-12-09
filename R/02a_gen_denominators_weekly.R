###################################################################################################
# Name: 02_gen_denominators_weekly

# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date Jul 2025
# Description: Generate weekly denominator counts
###################################################################################################

packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "viridis")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)
#######################################################

# Load denominator file 
denom_df <- read_parquet(file.path(Project_dir, "202412_Pat_Denominator.parquet"))
setDT(denom_df)

# If dob doesn't exist in the data, create
if (!"dob" %in% names(denom_df)) {
  denom_df[, dob := fifelse(is.na(mob), as.IDate(paste0(yob, "-07-01")), as.IDate(paste(yob, mob, 15, sep = "-")))]
}

# Save denominator file as parquet file
write_parquet(denom_df, file.path(Project_dir, "202412_Pat_Denominator.parquet"))

# List of weeks: 2017-01-01 - 2023-03-31 (weekly intervals)
start_date <- as.Date("2017-01-01")
end_date <- as.Date("2023-03-31")

# Generate weekly sequence starting from Monday of first week
weeks <- seq(floor_date(start_date, "week"), 
             floor_date(end_date, "week"), 
             by = "week")

cat("Generating weekly denominators for", length(weeks), "weeks\n")
cat("From:", min(weeks), "to:", max(weeks), "\n")

# Function to calculate age at a specific date
calculate_age <- function(dob, reference_date) {
  age_years <- as.numeric(difftime(reference_date, dob, units = "days")) / 365.25
  return(age_years)
}

# Function to create age bands
create_age_bands <- function(age) {
  cut(age, 
      breaks = c(-Inf, 30, 40, 50, 60, 70, 80, 90, Inf),
      labels = c("<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+"),
      right = FALSE)
}

weekly_results <- list()

# Loop through each week and calculate denominators
for (i in seq_along(weeks)) {
  current_week <- weeks[i]
  current_week_label <- format(current_week, "%Y-%m-%d")
  
  cat("Processing week:", current_week_label, "(", i, "of", length(weeks), ")\n")
  
  # Filter patients who meet all criteria for this week:
  # 1. Were registered before or during this week (start_month <= current week)
  # 2. Were still registered during this week (end_month >= current week OR end_month is missing)
  # 3. Have a valid date of birth
  # 4. Are at least 18 years old at the start of this week
  
  eligible_patients <- denom_df[
    start_month <= current_week & 
      (is.na(end_month) | end_month >= current_week) &
      !is.na(dob) &
      calculate_age(dob, current_week) >= 18
  ]
  
  # Calculate ages for eligible patients
  eligible_patients[, age := calculate_age(dob, current_week)]
  
  # Create age bands
  eligible_patients[, age_band := create_age_bands(age)]
  
  # Count total eligible patients
  total_patients <- nrow(eligible_patients)
  
  # Count by gender (assuming "1" = male, "2" = female)
  male_count <- sum(eligible_patients$gender == "1", na.rm = TRUE)
  female_count <- sum(eligible_patients$gender == "2", na.rm = TRUE)
  
  # Count by age bands and gender combined
  age_gender_counts <- eligible_patients[, .N, by = .(age_band, gender)]
  
  # Count overall age bands
  age_band_counts <- eligible_patients[, .N, by = age_band]
  
  # Initialize all counters
  # Overall age bands
  age_under_30 <- age_30_39 <- age_40_49 <- age_50_59 <- 0
  age_60_69 <- age_70_79 <- age_80_89 <- age_90_plus <- 0
  
  # Male age bands
  age_under_30_male <- age_30_39_male <- age_40_49_male <- age_50_59_male <- 0
  age_60_69_male <- age_70_79_male <- age_80_89_male <- age_90_plus_male <- 0
  
  # Female age bands
  age_under_30_female <- age_30_39_female <- age_40_49_female <- age_50_59_female <- 0
  age_60_69_female <- age_70_79_female <- age_80_89_female <- age_90_plus_female <- 0
  
  # Fill in overall age band counts
  for (j in 1:nrow(age_band_counts)) {
    band <- as.character(age_band_counts$age_band[j])
    count <- age_band_counts$N[j]
    
    if (band == "<30") age_under_30 <- count
    else if (band == "30-39") age_30_39 <- count
    else if (band == "40-49") age_40_49 <- count
    else if (band == "50-59") age_50_59 <- count
    else if (band == "60-69") age_60_69 <- count
    else if (band == "70-79") age_70_79 <- count
    else if (band == "80-89") age_80_89 <- count
    else if (band == "90+") age_90_plus <- count
  }
  
  # Fill in gender-specific age band counts
  for (j in 1:nrow(age_gender_counts)) {
    band <- as.character(age_gender_counts$age_band[j])
    gender <- age_gender_counts$gender[j]
    count <- age_gender_counts$N[j]
    
    # Male counts (gender == "1")
    if (gender == "1") {
      if (band == "<30") age_under_30_male <- count
      else if (band == "30-39") age_30_39_male <- count
      else if (band == "40-49") age_40_49_male <- count
      else if (band == "50-59") age_50_59_male <- count
      else if (band == "60-69") age_60_69_male <- count
      else if (band == "70-79") age_70_79_male <- count
      else if (band == "80-89") age_80_89_male <- count
      else if (band == "90+") age_90_plus_male <- count
    }
    
    # Female counts (gender == "2")
    if (gender == "2") {
      if (band == "<30") age_under_30_female <- count
      else if (band == "30-39") age_30_39_female <- count
      else if (band == "40-49") age_40_49_female <- count
      else if (band == "50-59") age_50_59_female <- count
      else if (band == "60-69") age_60_69_female <- count
      else if (band == "70-79") age_70_79_female <- count
      else if (band == "80-89") age_80_89_female <- count
      else if (band == "90+") age_90_plus_female <- count
    }
  }
  
  # Create a summary row for this week
  weekly_summary <- data.frame(
    week_date = current_week,
    week_label = current_week_label,
    denominator_count = total_patients,
    male_denom = male_count,
    female_denom = female_count,
    # Overall age bands
    age_under_30 = age_under_30,
    age_30_39 = age_30_39,
    age_40_49 = age_40_49,
    age_50_59 = age_50_59,
    age_60_69 = age_60_69,
    age_70_79 = age_70_79,
    age_80_89 = age_80_89,
    age_90_plus = age_90_plus,
    # Male age bands
    age_under_30_male = age_under_30_male,
    age_30_39_male = age_30_39_male,
    age_40_49_male = age_40_49_male,
    age_50_59_male = age_50_59_male,
    age_60_69_male = age_60_69_male,
    age_70_79_male = age_70_79_male,
    age_80_89_male = age_80_89_male,
    age_90_plus_male = age_90_plus_male,
    # Female age bands
    age_under_30_female = age_under_30_female,
    age_30_39_female = age_30_39_female,
    age_40_49_female = age_40_49_female,
    age_50_59_female = age_50_59_female,
    age_60_69_female = age_60_69_female,
    age_70_79_female = age_70_79_female,
    age_80_89_female = age_80_89_female,
    age_90_plus_female = age_90_plus_female
  )
  
  # Add to our results list
  weekly_results[[i]] <- weekly_summary
  
  # Memory cleanup every 50 weeks
  if (i %% 50 == 0) {
    gc()
    cat("Completed", i, "weeks, memory cleaned\n")
  }
}

# Combine all weekly results into one data frame
summary_data <- do.call(rbind, weekly_results)

# Save the summary dataset
write.csv(summary_data, file.path(Project_dir, "weekly_denominator_summary.csv"), row.names = FALSE)

cat("Saved weekly summary with", nrow(summary_data), "weeks\n")

# Reshape to long format with ALL combinations
# 1. Overall data by age band
overall_age_data <- summary_data %>%
  select(week_label, starts_with("age_") & !ends_with("_male") & !ends_with("_female")) %>%
  pivot_longer(cols = starts_with("age_"), 
               names_to = "age_band", 
               values_to = "denom_count") %>%
  mutate(gender = "Overall")

# 2. Male data by age band
male_age_data <- summary_data %>%
  select(week_label, ends_with("_male")) %>%
  pivot_longer(cols = ends_with("_male"), 
               names_to = "age_band", 
               values_to = "denom_count") %>%
  mutate(gender = "Male",
         age_band = str_replace(age_band, "_male", ""))

# 3. Female data by age band
female_age_data <- summary_data %>%
  select(week_label, ends_with("_female")) %>%
  pivot_longer(cols = ends_with("_female"), 
               names_to = "age_band", 
               values_to = "denom_count") %>%
  mutate(gender = "Female",
         age_band = str_replace(age_band, "_female", ""))

# 4. Overall totals (all ages combined)
overall_total_data <- summary_data %>%
  select(week_label, denominator_count) %>%
  mutate(gender = "Overall",
         age_band = "All Ages",
         denom_count = denominator_count) %>%
  select(week_label, gender, age_band, denom_count)

# 5. Male totals (all ages combined)
male_total_data <- summary_data %>%
  select(week_label, male_denom) %>%
  mutate(gender = "Male",
         age_band = "All Ages",
         denom_count = male_denom) %>%
  select(week_label, gender, age_band, denom_count)

# 6. Female totals (all ages combined)
female_total_data <- summary_data %>%
  select(week_label, female_denom) %>%
  mutate(gender = "Female",
         age_band = "All Ages",
         denom_count = female_denom) %>%
  select(week_label, gender, age_band, denom_count)

# Combine all datasets
summary_data_long <- bind_rows(
  overall_age_data, male_age_data, female_age_data,
  overall_total_data, male_total_data, female_total_data
) %>%
  mutate(age_band = case_when(
    age_band == "All Ages" ~ "All Ages",
    TRUE ~ str_replace(age_band, "age_", "")
  )) %>%
  mutate(age_band = factor(age_band, 
                           levels = c("All Ages", "under_30", "30_39", "40_49", "50_59",
                                      "60_69", "70_79", "80_89", "90_plus"),
                           labels = c("All Ages", "<30", "30-39", "40-49", "50-59", 
                                      "60-69", "70-79", "80-89", "90+"))) %>%
  select(week = week_label, gender, age = age_band, denom_count) %>%
  arrange(week, gender, age)

# Save the long format data
write.csv(summary_data_long, file.path(Project_dir, "weekly_denominator_summary_long.csv"), row.names = FALSE)

# Display structure of final dataset
head(summary_data_long, 20)

# Display summary statistics using the long format data
cat("\nSummary Statistics:\n")

# Overall statistics (from "Overall" and "All Ages" combination)
overall_weekly <- summary_data_long %>%
  filter(gender == "Overall" & age == "All Ages")

cat("Total weeks:", nrow(overall_weekly), "\n")
cat("Average weekly count:", round(mean(overall_weekly$denom_count), 0), "\n")
cat("Min weekly count:", min(overall_weekly$denom_count), "\n")
cat("Max weekly count:", max(overall_weekly$denom_count), "\n")

# Create week_date for plotting (convert week back to date)
summary_data_long <- summary_data_long %>%
  mutate(week_date = as.Date(week))

# 1. Overall trend plot (All Ages, Overall gender) - sample every 4th week for readability
overall_data_plot <- summary_data_long %>%
  filter(gender == "Overall" & age == "All Ages") %>%
  slice(seq(1, n(), by = 4))  # Sample every 4th week

p1 <- ggplot(overall_data_plot, aes(x = week_date, y = denom_count)) +
  geom_line(color = "blue", linewidth = 0.7) +
  geom_point(color = "red", size = 0.3) +
  labs(
    title = "Weekly Denominator Counts",
    subtitle = "Patients aged 18+ registered each week (2017-2023) - Every 4th week shown",
    x = "Week",
    y = "Number of Patients"
  ) +
  scale_y_continuous(limits = c(10e6, 15e6), labels = scales::comma) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_date(date_breaks = "3 months", date_labels = "%Y-%m")

print(p1)
ggsave(file.path(Project_dir, "weekly_denominator_plot.png"), 
       plot = p1, width = 12, height = 6, dpi = 300)

# 2. Gender breakdown over time (All Ages by gender) - sample every 4th week
gender_data_plot <- summary_data_long %>%
  filter(age == "All Ages" & gender %in% c("Male", "Female")) %>%
  group_by(gender) %>%
  slice(seq(1, n(), by = 4)) %>%  # Sample every 4th week
  ungroup()

p2 <- ggplot(gender_data_plot, aes(x = week_date, y = denom_count, color = gender)) +
  geom_line(linewidth = 0.7) +
  labs(
    title = "Weekly Denominator Counts by Gender",
    subtitle = "Patients aged 18+ registered each week (2017-2023) - Every 4th week shown",
    x = "Week",
    y = "Number of Patients",
    color = "Gender"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(limits = c(0, 8000000), labels = scales::comma) +
  scale_x_date(date_breaks = "3 months", date_labels = "%Y-%m") +
  scale_color_manual(values = c("Male" = "blue", "Female" = "red"))

print(p2)
ggsave(file.path(Project_dir, "weekly_denominator_gender_plot.png"), 
       plot = p2, width = 12, height = 6, dpi = 300)

# 3. Age band visualization (Overall gender, by age bands) - sample every 8th week
age_data_plot <- summary_data_long %>%
  filter(gender == "Overall" & age != "All Ages") %>%
  group_by(age) %>%
  slice(seq(1, n(), by = 8)) %>%  # Sample every 8th week
  ungroup()

p3 <- ggplot(age_data_plot, aes(x = week_date, y = denom_count, color = age)) +
  geom_line(linewidth = 0.7) +
  labs(
    title = "Weekly Denominator Counts by Age Band",
    subtitle = "Patients aged 18+ registered each week (2017-2023) - Every 8th week shown",
    x = "Week",
    y = "Number of Patients",
    color = "Age Band"
  ) +
  scale_y_continuous(limits = c(0, 4000000), labels = scales::comma) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  scale_color_viridis_d()

print(p3)
ggsave(file.path(Project_dir, "weekly_denominator_age_plot.png"), 
       plot = p3, width = 12, height = 6, dpi = 300)

# 4. Heatmap showing all combinations (gender x age band)
heatmap_data <- summary_data_long %>%
  filter(age != "All Ages") %>%
  group_by(gender, age) %>%
  summarise(avg_denom_count = mean(denom_count), .groups = "drop")

p4 <- ggplot(heatmap_data, aes(x = age, y = gender, fill = avg_denom_count)) +
  geom_tile() +
  geom_text(aes(label = scales::comma(round(avg_denom_count, 0))), 
            color = "white", size = 3) +
  labs(
    title = "Average Weekly Denominator Counts by Gender and Age Band",
    subtitle = "Average across all weeks (2017-2023)",
    x = "Age Band",
    y = "Gender",
    fill = "Average Count"
  ) +
  scale_fill_viridis_c(labels = scales::comma) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p4)
ggsave(file.path(Project_dir, "weekly_denominator_heatmap.png"), 
       plot = p4, width = 10, height = 6, dpi = 300)

# 5. Monthly aggregation plot to compare with original monthly data
monthly_agg_data <- summary_data_long %>%
  filter(gender == "Overall" & age == "All Ages") %>%
  mutate(month = floor_date(week_date, "month")) %>%
  group_by(month) %>%
  summarise(avg_weekly_count = mean(denom_count), .groups = "drop")

p5 <- ggplot(monthly_agg_data, aes(x = month, y = avg_weekly_count)) +
  geom_line(color = "blue", linewidth = 1) +
  geom_point(color = "red", size = 0.8) +
  labs(
    title = "Monthly Average of Weekly Denominator Counts",
    subtitle = "Average weekly counts aggregated by month (2017-2023)",
    x = "Month",
    y = "Average Weekly Number of Patients"
  ) +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m")

print(p5)
ggsave(file.path(Project_dir, "weekly_denominator_monthly_agg_plot.png"), 
       plot = p5, width = 12, height = 6, dpi = 300)

cat("\nFiles created:\n")
cat("- weekly_denominator_summary.csv (wide format summary)\n")
cat("- weekly_denominator_summary_long.csv (long format with all combinations)\n")
cat("- weekly_denominator_plot.png (overall trend)\n")
cat("- weekly_denominator_gender_plot.png (gender totals over time)\n")
cat("- weekly_denominator_age_plot.png (age band totals over time)\n")
cat("- weekly_denominator_heatmap.png (average counts by gender x age)\n")
cat("- weekly_denominator_monthly_agg_plot.png (monthly aggregation for comparison)\n")

cat("\nWeekly processing complete!\n")
cat("Generated", nrow(summary_data), "weekly denominator records\n")
cat("Long format contains", nrow(summary_data_long), "rows\n")

gc()