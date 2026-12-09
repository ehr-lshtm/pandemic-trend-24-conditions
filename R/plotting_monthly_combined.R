###################################################################################################
# Name: plotting_monthly_combined.R
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date: February 2026
# Description: Plots monthly trends for combined CPRD+HES+ONS data, split by age and gender
#              Data is deduplicated across all sources
###################################################################################################

packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "patchwork")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)
#######################################################

# Read the combined data
monthly_data <- read_csv(file.path(Project_dir, "monthly_results_combined.csv"))

# Make month variable a date variable
monthly_data <- monthly_data %>%
  mutate(month = as.Date(month))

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
  "Stroke" = "stroke",
  "AFib" = "afib"
)

# Define condition groups
condition_groups <- list(
  "Cardiovascular" = c("CHD", "Heart Failure", "Hypertension", "PAD", "Stroke", "AFib"),
  "Cancer" = c("Prostate Cancer", "Bowel Cancer", "Breast Cancer", "Lung Cancer", "Melanoma"),
  "Mental Health & Neurological" = c("Dementia", "Epilepsy", "SMI", "Depression"),
  "Other Chronic" = c("COPD", "Asthma", "Diabetes", "CKD", "Rheumatoid Arthritis"),
  "Other Acute" = c("Fracture", "Gastroenteritis", "UTI", "Retinal Detachment")
)

# Define color palettes
gender_colors <- c("Male" = "#1f77b4", "Female" = "#ff7f0e")
age_colors <- viridis::turbo(8)
names(age_colors) <- c("<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+")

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

# Function to create group summary plot (all conditions in a group)
create_group_summary_plot <- function(group_name, metric) {
  group_conditions <- condition_groups[[group_name]]
  
  # Get data for all conditions in this group
  group_data_list <- list()
  
  for (condition_name in group_conditions) {
    condition_col <- conditions[[condition_name]]
    
    sex_filtered_data <- monthly_data
    
    if (condition_col == "prostate_cancer") {
      sex_filtered_data <- sex_filtered_data %>% filter(gender == "Male")
    } else if (condition_col == "breast_cancer") {
      sex_filtered_data <- sex_filtered_data %>% filter(gender == "Female")
    } else {
      sex_filtered_data <- sex_filtered_data %>% filter(gender == "Overall")
    }
    
    # Check if this condition column exists in the data
    if (!paste0(metric, condition_col) %in% names(sex_filtered_data)) {
      next
    }
    
    # Get overall data (overall gender and overall age)
    condition_data <- sex_filtered_data %>%
      filter(age_band == "Overall") %>%
      dplyr::select(month, all_of(paste0(metric, condition_col))) %>%
      rename(patient_count = 2) %>%
      filter(!is.na(patient_count)) %>%
      mutate(
        patient_count = if (grepl("prop_", metric)) patient_count else patient_count,
        condition = condition_name
      )
    
    group_data_list[[condition_name]] <- condition_data
  }
  
  # Skip if no data for this group
  if (length(group_data_list) == 0) {
    return(NULL)
  }
  
  # Combine all conditions in this group
  group_data <- bind_rows(group_data_list)
  
  # Create distinct colors using viridis palette
  n_conditions <- length(group_data_list)
  group_colors <- viridis::viridis(n_conditions)
  names(group_colors) <- names(group_data_list)
  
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
      legend.text = element_text(size = 10),
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(ncol = 2, override.aes = list(linewidth = 1.5)))
  
  p <- add_vertical_lines(p)
  return(p)
}

# Function to create combined plot with all group summaries
create_all_groups_summary_plot <- function(metric) {
  # Create individual plots for each group
  plot_list <- list()
  for (group_name in names(condition_groups)) {
    group_plot <- create_group_summary_plot(group_name, metric)
    if (!is.null(group_plot)) {
      plot_list[[group_name]] <- group_plot
    }
  }
  
  # Skip if no plots
  if (length(plot_list) == 0) {
    return(NULL)
  }
  
  # Arrange plots in a grid
  combined_plot <- wrap_plots(plot_list, ncol = 3)
  
  # Add overall title and caption
  final_plot <- combined_plot + 
    plot_annotation(
      title = paste("Combined CPRD+HES+ONS - Monthly", metric_labels[[metric]], "by Condition Group"),
      caption = "Combined deduplicated data across all sources | Dashed red: Christmas | Dashed blue: UK Lockdown (16 Mar 2020)",
      theme = theme(plot.title = element_text(size = 16, face = "bold"))
    )
  
  return(final_plot)
}

# Function to create combined gender and age plot for a specific condition
create_individual_condition_plot <- function(condition_name, condition_col, metric) {
  
  # Gender data (Overall age band, Male/Female only)
  gender_data <- monthly_data %>%
    filter(gender %in% c("Male", "Female") & age_band == "Overall")
  
  if (condition_col == "prostate_cancer") {
    gender_data <- gender_data %>% filter(gender == "Male")
  }
  
  if (condition_col == "breast_cancer") {
    gender_data <- gender_data %>% filter(gender == "Female")
  }
  
  gender_data <- gender_data %>%
    dplyr::select(month, gender, all_of(paste0(metric, condition_col))) %>%
    rename(patient_count = 3) %>%
    filter(!is.na(patient_count)) %>%
    mutate(
      patient_count = if (grepl("prop_", metric)) patient_count else patient_count,
      plot_type = "By Gender",
      group_var = gender
    )

  age_data <- monthly_data %>%
    filter(age_band %in% c("<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+"))
  
  # ---- apply same sex restriction as gender plot ----
  if (condition_col == "prostate_cancer") {
    age_data <- age_data %>% filter(gender == "Male")
  }
  
  if (condition_col == "breast_cancer") {
    age_data <- age_data %>% filter(gender == "Female")
  }
  
  # Age data (Overall gender, specific age bands)
  age_data <- age_data %>%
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
  combined_data$group_var <- factor(combined_data$group_var, 
                                    levels = c("Male", "Female", "<30", "30-39", "40-49", "50-59", "60-69", "70-79", "80-89", "90+"))
  
  # Create color mapping for all groups
  all_colors <- c(gender_colors, age_colors)
  
  # Create the combined plot
  p <- ggplot(combined_data, aes(x = month, y = patient_count, color = group_var)) +
    geom_line(linewidth = 1.2) +
    facet_wrap(~ plot_type, scales = "free_y", ncol = 2) +
    scale_color_manual(values = all_colors) +
    labs(
      title = paste("Combined CPRD+HES+ONS -", metric_labels[[metric]], ":", condition_name),
      x = "Month",
      y = if (grepl("prop_", metric)) "Rate per 100 patients" else "Number of Patients",
      caption = "Combined deduplicated data across all sources | Dashed red: Christmas | Dashed blue: UK Lockdown (16 Mar 2020)"
    ) +
    common_x_scale +
    scale_y_continuous(labels = scales::comma) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      strip.text = element_text(face = "bold", size = 12),
      plot.title = element_text(size = 14, face = "bold"),
      plot.caption = element_text(size = 9, color = "gray50"),
      legend.position = "bottom",
      legend.title = element_blank()
    )
  
  p <- add_vertical_lines(p)
  return(p)
}

# Generate plots for all conditions and metrics
output_dir <- file.path(Project_dir, "plots", "monthly_combined")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

for (metric in metrics) {
  cat("\nGenerating plots for metric:", metric, "\n")
  
  # Generate group summary plot first
  cat("  Creating group summary plot...\n")
  tryCatch({
    group_plot <- create_all_groups_summary_plot(metric)
    if (!is.null(group_plot)) {
      filename <- file.path(output_dir, paste0("monthly_combined_", metric, "group_summary.png"))
      ggsave(filename, plot = group_plot, width = 18, height = 12, dpi = 300)
    }
  }, error = function(e) {
    cat("    Error creating group summary:", e$message, "\n")
  })
  
  # Generate individual condition plots
  for (i in seq_along(conditions)) {
    condition_name <- names(conditions)[i]
    condition_col <- conditions[[i]]
    
    cat("  Processing:", condition_name, "\n")
    
    tryCatch({
      p <- create_individual_condition_plot(condition_name, condition_col, metric)
      
      filename <- file.path(output_dir, paste0("monthly_combined_", metric, condition_col, ".png"))
      ggsave(filename, plot = p, width = 12, height = 6, dpi = 300)
    }, error = function(e) {
      cat("    Error:", e$message, "\n")
    })
  }
}

# Generate standalone cancer plot
cat("\n=== GENERATING STANDALONE CANCER PLOT ===\n")
for (metric in metrics) {
  cat("Processing standalone cancer plot for metric:", metric, "...\n")
  
  cancer_plot <- create_group_summary_plot("Cancer", metric)
  
  if (!is.null(cancer_plot)) {
    cancer_plot <- cancer_plot +
      labs(
        title = paste("Combined CPRD+HES+ONS - Cancer Diagnoses:", metric_labels[[metric]]),
        caption = "Combined deduplicated data across all sources | Dashed red: Christmas | Dashed blue: UK Lockdown (16 Mar 2020)"
      ) +
      theme(plot.title = element_text(size = 14, face = "bold"))
    
    filename <- file.path(output_dir, paste0("monthly_combined_", metric, "cancer_only.png"))
    ggsave(filename, plot = cancer_plot, width = 12, height = 8, dpi = 300)
    cat("  - Completed standalone cancer plot\n")
  }
}

cat("\nPlots saved to:", output_dir, "\n")
