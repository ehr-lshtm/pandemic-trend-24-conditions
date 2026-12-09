###################################################################################################
# Name: plotting_facets.R
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date: Oct 2025
# Description: Plots monthly trends for all conditions, split by age, gender, and region
###################################################################################################

packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "patchwork", "RColorBrewer")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)
#######################################################

# Read the data
monthly_data <- read_csv(file.path(Project_dir, "monthly_results_combined.csv"))
monthly_data_region <- read_csv(file.path(Project_dir, "monthly_results_region.csv"))

# Make month variable a date variable
monthly_data <- monthly_data %>% mutate(month = as.Date(month))
monthly_data_region <- monthly_data_region %>% mutate(month = as.Date(month))

# Filter out Overall and Northern Ireland from regional data for plotting
monthly_data_region_plot <- monthly_data_region %>% filter(region_name != "Overall" & region_name != "Northern Ireland")

# Define all conditions and their corresponding column names
conditions <- list(
  "Asthma" = "asthma",
  "Prostate Cancer" = "prostate_cancer", 
  "Bowel Cancer" = "bowel_cancer",
  "Breast Cancer" = "breast_cancer",
  "Lung Cancer" = "lung_cancer",
  "Melanoma" = "melanoma",
  "Gastroenteritis" = "gastroenteritis",
  "Fracture" = "fracture",
  "CHD" = "chd",
  "CKD" = "ckd",
  "Diabetes" = "diabetes",
  "COPD" = "copd",
  "Heart Failure" = "heart_failure",
  "Hypertension" = "hypertension",
  "PAD" = "pad",
  "Retinal Detachment" = "retinal_detachment",
  "UTI" = "uti",
  "Dementia" = "dementia",
  "Epilepsy" = "epilepsy",
  "Rheumatoid Arthritis" = "ra",
  "SMI" = "smi",
  "Depression" = "depression",
  "Stroke/TIA" = "stroke",
  "AFib" = "afib"
)

# Define condition groups
condition_groups <- list(
  "Cardiovascular" = c("CHD", "Heart Failure", "Hypertension", "PAD", "Stroke/TIA", "AFib"),
  "Cancer" = c("Prostate Cancer", "Bowel Cancer", "Breast Cancer", "Lung Cancer", "Melanoma"),
  "Mental Health & Neurological" = c("Dementia", "Epilepsy", "SMI", "Depression"),
  "Other Chronic" = c("COPD", "Asthma", "Diabetes", "CKD", "Rheumatoid Arthritis"),
  "Other Acute" = c("Fracture", "Gastroenteritis", "UTI", "Retinal Detachment")
)

# Define color palettes
gender_colors <- c("Male" = "#1f77b4", "Female" = "#ff7f0e")
age_colors <- viridis::turbo(8)
names(age_colors) <- c("<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+")

# Create region color palette with better distinction
n_regions <- length(unique(monthly_data_region_plot$region_name))
if (n_regions <= 9) {
  region_colors <- RColorBrewer::brewer.pal(n_regions, "Set1")
} else if (n_regions <= 17) {
  region_colors <- c(RColorBrewer::brewer.pal(9, "Set1"), 
                     RColorBrewer::brewer.pal(min(8, n_regions - 9), "Dark2"))
} else {
  region_colors <- colorRampPalette(RColorBrewer::brewer.pal(12, "Paired"))(n_regions)
}
names(region_colors) <- sort(unique(monthly_data_region_plot$region_name))

# Define important dates for vertical lines
christmas_dates <- as.Date(c("2017-12-25", "2018-12-25", "2019-12-25", "2020-12-25", "2021-12-25", "2022-12-25"))
lockdown_date <- as.Date("2020-03-16")

# Common x-axis scale
common_x_scale <- scale_x_date(
  date_breaks = "6 months", 
  date_labels = "%m-%Y", 
  limits = as.Date(c("2017-01-01", "2023-03-31"))
)

# Define metrics
metrics <- c("all_pat_", "prop_first_pat_", "prop_all_incident_pat_")
metric_labels <- c(
  "all_pat_" = "All Patients",
  "prop_first_pat_" = "Proportion First Patients", 
  "prop_all_incident_pat_" = "Proportion All Incident Patients"
)

# Function to add vertical lines for important dates
add_vertical_lines <- function(plot) {
  plot +
    geom_vline(xintercept = christmas_dates, linetype = "dashed", color = "red", alpha = 0.7, linewidth = 0.8) +
    geom_vline(xintercept = lockdown_date, linetype = "dashed", color = "darkblue", alpha = 0.8, linewidth = 1.0)
}

# Function to create combined gender and age plot for a specific condition
create_individual_condition_plot <- function(condition_name, condition_col, metric) {
  
  # Gender data (Overall age band)
  gender_data <- monthly_data %>%
    filter(age_band == "Overall") %>%
    filter(
      (condition_name == "Prostate Cancer" & gender == "Male") |
        (condition_name == "Breast Cancer" & gender == "Female") |
        (!condition_name %in% c("Prostate Cancer", "Breast Cancer") & gender %in% c("Male", "Female"))
    ) %>%
    dplyr::select(month, gender, all_of(paste0(metric, condition_col))) %>%
    rename(patient_count = 3) %>%
    filter(!is.na(patient_count)) %>%
    mutate(
      patient_count = if (grepl("prop_", metric)) patient_count else patient_count,
      plot_type = "By Gender",
      group_var = gender
    )
  
  # Age data (Overall gender, specific age bands)
  age_data <- monthly_data %>%
    filter(age_band %in% c("<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+") & 
             gender == "Overall") %>%
    dplyr::select(month, age_band, all_of(paste0(metric, condition_col))) %>%
    rename(patient_count = 3) %>%
    filter(!is.na(patient_count)) %>%
    mutate(
      patient_count = if (grepl("prop_", metric)) patient_count else patient_count,
      plot_type = "By Age Band",
      group_var = age_band
    )
  
  # Combine the data
  combined_data <- bind_rows(gender_data, age_data)
  
  # Ensure proper ordering
  combined_data$plot_type <- factor(combined_data$plot_type, levels = c("By Gender", "By Age Band"))
 
  all_levels <- c("Male", "Female", "<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+")
  
  valid_levels <- all_levels[all_levels %in% combined_data$group_var]
  
  combined_data$group_var <- factor(combined_data$group_var, levels = valid_levels)
  
  # Create color mapping for all groups
  all_colors <- c(gender_colors, age_colors)
  
  # Create the combined plot
  p <- ggplot(combined_data, aes(x = month, y = patient_count, color = group_var)) +
    geom_line(linewidth = 1.2) +
    facet_wrap(~ plot_type, scales = "free_y", ncol = 2) +
    scale_color_manual(values = all_colors) +
    labs(
      title = paste(
        metric_labels[[metric]], ":", condition_name,
        ifelse(condition_name == "Prostate Cancer", "(Male only)",
               ifelse(condition_name == "Breast Cancer", "(Female only)", ""))
      ),
      x = "Month",
      y = if (grepl("prop_", metric)) "Rate per 1,000 patients" else "Number of Patients",
      caption = "Dashed red lines: Christmas weeks | Dashed blue line: UK Lockdown start (16 Mar 2020)"
    ) +
    common_x_scale +
    scale_y_continuous(labels = scales::comma) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(size = 14, face = "bold"),
      plot.caption = element_text(size = 10, color = "gray50"),
      legend.position = "bottom",
      legend.title = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      legend.background = element_rect(fill = "white", color = NA),
      strip.background = element_rect(fill = "white", color = NA),

      panel.grid.minor = element_blank()
    )
  
  # Add vertical lines
  p <- add_vertical_lines(p)
  
  return(p)
}

# Function to create faceted plot by region (absolute + rates)
create_region_facet_plot <- function(condition_name, condition_col) {
  
  # Prepare absolute count data
  absolute_data <- monthly_data_region_plot %>%
    dplyr::select(month, region_name, all_of(paste0("all_pat_", condition_col))) %>%
    rename(patient_count = 3) %>%
    filter(!is.na(patient_count)) %>%
    mutate(metric_type = "Absolute Count")
  
  # Prepare rate data (per 1,000 patients)
  rate_data <- monthly_data_region_plot %>%
    dplyr::select(month, region_name, all_of(paste0("prop_all_incident_pat_", condition_col))) %>%
    rename(patient_count = 3) %>%
    filter(!is.na(patient_count)) %>%
    mutate(
      metric_type = "Rate per 100 patients"
    )
  
  # Combine both datasets
  combined_data <- bind_rows(absolute_data, rate_data)
  
  # Ensure proper ordering
  combined_data$metric_type <- factor(combined_data$metric_type, 
                                      levels = c("Absolute Count", "Rate per 100 patients"))
  
  # Create the faceted plot
  p <- ggplot(combined_data, aes(x = month, y = patient_count, color = region_name)) +
    geom_line(linewidth = 1.0) +
    facet_wrap(~ metric_type, scales = "free_y", ncol = 2) +
    scale_color_manual(values = region_colors) +
    labs(
      title = paste(condition_name, "- Regional Comparison"),
      x = "Month",
      y = "Count / Rate",
      caption = "Dashed red lines: Christmas weeks | Dashed blue line: UK Lockdown start (16 Mar 2020)"
    ) +
    common_x_scale +
    scale_y_continuous(labels = scales::comma) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(size = 14, face = "bold"),
      plot.caption = element_text(size = 10, color = "gray50"),
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(size = 9),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      legend.background = element_rect(fill = "white", color = NA),
      strip.background = element_rect(fill = "white", color = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(nrow = 2))
  
  # Add vertical lines
  p <- add_vertical_lines(p)
  
  return(p)
}

# Function to create individual plot for each condition group (overall only)
create_group_summary_plot <- function(group_name, metric) {
  group_conditions <- condition_groups[[group_name]]
  
  # Get data for all conditions in this group
  group_data_list <- list()
  
  for (condition_name in group_conditions) {
    condition_col <- conditions[[condition_name]]
    
    # Get overall data (overall gender and overall age)
    condition_data <- monthly_data %>%
      filter(
        age_band == "Overall",
        case_when(
          condition_name == "Prostate Cancer" ~ gender == "Male",
          condition_name == "Breast Cancer" ~ gender == "Female",
          TRUE ~ gender == "Overall"
        )
      ) %>%
      dplyr::select(month, all_of(paste0(metric, condition_col))) %>%
      rename(patient_count = 2) %>%
      filter(!is.na(patient_count)) %>%
      mutate(
        patient_count = patient_count,
        condition = condition_name
      )
    
    group_data_list[[condition_name]] <- condition_data
  }
  
  # Combine all conditions in this group
  group_data <- bind_rows(group_data_list)
  
  # Create distinct colors using viridis turbo palette
  n_conditions <- length(group_conditions)
  group_colors <- viridis::viridis(n_conditions)
  names(group_colors) <- group_conditions
  
  # Create the plot for this group
  p <- ggplot(group_data, aes(x = month, y = patient_count, color = condition)) +
    geom_line(linewidth = 1.2) +
    scale_color_manual(values = group_colors) +
    labs(
      title = paste(group_name),
      x = "Month",
      y = if (grepl("prop_", metric)) "Rate per 100 patients" else "Number of Patients",
      color = "Condition"
    ) +
    common_x_scale +
    scale_y_continuous(labels = scales::comma) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(size = 12, face = "bold"),
      legend.position = "bottom",
      legend.title = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      legend.background = element_rect(fill = "white", color = NA),
      strip.background = element_rect(fill = "white", color = NA),
      legend.text = element_text(size = 10),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(ncol = 2, override.aes = list(linewidth = 1.5)))
  
  # Add vertical lines
  p <- add_vertical_lines(p)
  
  return(p)
}

# Function to create combined plot with all group summaries
create_all_groups_summary_plot <- function(metric) {
  
  # Create individual plots for each group
  plot_list <- list()
  for (group_name in names(condition_groups)) {
    plot_list[[group_name]] <- create_group_summary_plot(group_name, metric)
  }
  
  # Arrange plots in a 2x3 grid
  combined_plot <- wrap_plots(plot_list, ncol = 3)
  
  # Add overall title and caption
  final_plot <- combined_plot + 
    plot_annotation(
      title = paste("Monthly", metric_labels[[metric]], "by Condition Group"),
      caption = "Dashed red lines: Christmas weeks | Dashed blue line: UK Lockdown start (16 Mar 2020)",
      theme = theme(
        plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        plot.caption = element_text(size = 12, color = "gray50", hjust = 0.5),
        panel.background = element_rect(fill = "white", color = NA),
        plot.background = element_rect(fill = "white", color = NA),
        legend.background = element_rect(fill = "white", color = NA),
        strip.background = element_rect(fill = "white", color = NA),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank()
      )
    )
  
  return(final_plot)
}

cat("Starting plot generation...\n")

# Generate individual condition plots (split by age and gender)
cat("\n=== GENERATING INDIVIDUAL CONDITION PLOTS (AGE & GENDER) ===\n")
for (condition_name in names(conditions)) {
  for (metric in metrics) {
    condition_col <- conditions[[condition_name]]
    
    cat("Processing:", condition_name, "- Metric:", metric, "...\n")
    
    # Create individual condition plot
    individual_plot <- create_individual_condition_plot(condition_name, condition_col, metric)
    
    # Save plot
    ggsave(
      filename = file.path(Project_dir, paste0(gsub("[/ ]", "_", tolower(condition_name)), "_", metric, "age_gender_monthly.png")),
      plot = individual_plot,
      width = 16,
      height = 6,
      dpi = 300
    )
    
    cat("  - Completed individual plot for:", condition_name, "- Metric:", metric, "\n")
  }
}

# Generate regional plots
cat("\n=== GENERATING REGIONAL FACET PLOTS ===\n")
for (condition_name in names(conditions)) {
  condition_col <- conditions[[condition_name]]
  
  cat("Processing:", condition_name, "(regional)...\n")
  
  # Create regional facet plot
  regional_plot <- create_region_facet_plot(condition_name, condition_col)
  
  # Save plot
  ggsave(
    filename = file.path(Project_dir, paste0(gsub("[/ ]", "_", tolower(condition_name)), "_region.png")),
    plot = regional_plot,
    width = 16,
    height = 7,
    dpi = 300
  )
  
  cat("  - Completed regional plot for:", condition_name, "\n")
}

# Generate grouped condition summary plots
cat("\n=== GENERATING GROUPED CONDITION SUMMARY PLOTS ===\n")
for (metric in metrics) {
  cat("Processing grouped summary for metric:", metric, "...\n")
  
  # Create grouped summary plot
  grouped_summary_plot <- create_all_groups_summary_plot(metric)
  
  # Save plot with larger dimensions to accommodate subplots
  ggsave(
    filename = file.path(Project_dir, paste0("grouped_conditions_summary_", metric, "overall_monthly.png")),
    plot = grouped_summary_plot,
    width = 24,
    height = 16,
    dpi = 300
  )
  
  cat("  - Completed grouped summary plot for metric:", metric, "\n")
}

# Generate standalone cancer plot
cat("\n=== GENERATING STANDALONE CANCER PLOT ===\n")
for (metric in metrics) {
  cat("Processing standalone cancer plot for metric:", metric, "...\n")
  
  # Create cancer-only plot using the existing function
  cancer_plot <- create_group_summary_plot("Cancer", metric)
  
  # Optionally enhance the title for standalone version
  cancer_plot <- cancer_plot +
    labs(
      title = paste("Cancer Diagnoses:", metric_labels[[metric]]),
      caption = "Dashed red lines: Christmas weeks | Dashed blue line: UK Lockdown start (16 Mar 2020)"
    ) +
    theme(plot.title = element_text(size = 14, face = "bold"))
  
  # Save plot
  ggsave(
    filename = file.path(Project_dir, paste0("cancer_only_", metric, "overall_monthly.png")),
    plot = cancer_plot,
    width = 12,
    height = 8,
    dpi = 300
  )
  
  cat("  - Completed standalone cancer plot for metric:", metric, "\n")
}

cat("\n=== ALL PLOTS COMPLETED ===\n")

