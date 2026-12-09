#---------------------------------------------------------------------------------------
# Project: Covid-Collateral
# Program Name: ITS Analysis - Combined CPRD+HES+ONS Data
# Author: Marleen Bokern, based on code from John Tazare and Alasdair Henderson
# Date Created: Jan 2026
# Notes: ITS analysis of lockdown on multiple conditions using combined deduplicated data
# Ref: Adapted from 04a_its_lockdown.R

#---------------------------------------------------------------------------------------

packages <- c("tidyverse", "foreign", "data.table", "arrow", "tsModel", "lmtest", "Epi", "multcomp", "splines", "vcd", "here", "lubridate", "patchwork")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)
#######################################################

bkg_colour <- "gray99"

conditions <- c("prostate_cancer", "bowel_cancer", "breast_cancer", "lung_cancer", "melanoma", "gastroenteritis", "fracture", "asthma", "copd", "chd", "ckd", "heart_failure", "hypertension", "pad", "retinal_detachment", "uti", "diabetes", "depression", "stroke", "afib", "dementia", "epilepsy", "smi", "ra") 

condition_of_interest_namematch <- bind_cols("condition" = conditions, 
                                             "condition_name" = (c("Prostate Cancer", "Bowel Cancer", "Breast Cancer", "Lung Cancer", "Melanoma", "Gastroenteritis", "Fracture", "Asthma", "COPD", "Coronary Heart Disease", "Chronic Kidney Disease", "Heart Failure", "Hypertension", "Peripheral Arterial Disease", "Retinal Detachment", "UTI", "Diabetes", "Depression", "Stroke/TIA", "Atrial Fibrillation", "Dementia", "Epilepsy", "Severe Mental Illness", "Rheumatoid Arthritis"))
)

# Load COMBINED weekly results (deduplicated CPRD+HES+ONS data)
weekly_results <- read_parquet(file.path(Project_dir, "weekly_results_combined.parquet"))

# load data ---------------------------------------------------------------
for(ii in 1:length(conditions)){
  condition_name <- conditions[[ii]]
  # Get relevant columns from weekly results: week, gender, age_band, denom_count, and all columns matching the condition name
  load_file <- weekly_results %>%
    dplyr::select(week, gender, age_band, denom_count, contains(condition_name))
  
  assign(condition_name, load_file)
}

its_function <- function(conditions_vec = conditions,
                         cutData = as.Date("2017-01-01"),
                         start_lockdown = as.Date("2020-03-16"),
                         lockdown_adjustment_period_wks = 6,
                         end_post_lockdown_period = as.Date("2023-03-31"),
                         display_from = as.Date("2017-01-01")){
  
  xmas_dates <- c( ## 1 week with 25th December as a midpoint, for each of 2017, 18, & 19 
    seq.Date(as.Date("2017-12-22"), as.Date("2017-12-29"), by = "1 day"),
    seq.Date(as.Date("2018-12-22"), as.Date("2018-12-29"), by = "1 day"),
    seq.Date(as.Date("2019-12-22"), as.Date("2019-12-29"), by = "1 day"),
    seq.Date(as.Date("2020-12-22"), as.Date("2020-12-29"), by = "1 day"),
    seq.Date(as.Date("2021-12-22"), as.Date("2021-12-29"), by = "1 day"),
    seq.Date(as.Date("2022-12-22"), as.Date("2022-12-29"), by = "1 day"))
  
  plot_its <- function(condition){
    df_condition <- get(condition)
    df_condition <- df_condition %>%
      filter(age_band == "Overall", 
             (condition == "prostate_cancer" & gender == "Male") |
               (condition == "breast_cancer" & gender == "Female") |
               (!(condition %in% c("prostate_cancer", "breast_cancer")) & gender == "Overall")
      ) %>% 
      mutate(
        month = month(week),
        pre_lockdown = ifelse(week < start_lockdown, 1, 0),
        post_lockdown = ifelse(week >= (start_lockdown + (7 * lockdown_adjustment_period_wks)) & 
                                 week < end_post_lockdown_period, 1, 0),
        lockdown = case_when(
          pre_lockdown == 1 ~ 0,
          post_lockdown == 1 ~ 1,
          TRUE ~ NA_real_
        ),
        xmas = ifelse(week %in% xmas_dates, 1, 0)
      ) %>%
      filter(week >= cutData)
    
    prop_col <- paste0("prop_first_pat_", condition)
    
    # Check if column exists
    if (!prop_col %in% colnames(df_condition)) {
      stop(paste("Column", prop_col, "not found in data for condition:", condition))
    }
    
    df_condition[[prop_col]] <- as.numeric(df_condition[[prop_col]])
    df_condition[[prop_col]] <- df_condition[[prop_col]] / 100
    
    # Remove rows where prop_col is NA
    df_condition <- df_condition %>%
      filter(!is.na(!!sym(prop_col)))
    
    if (nrow(df_condition) == 0) {
      stop(paste("No data remaining after filtering for condition:", condition))
    }
    
    # Create model data by filtering out NAs in lockdown (for modeling only)
    model_data <- df_condition %>%
      filter(!is.na(lockdown))
    
    if (nrow(model_data) == 0) {
      stop(paste("No data remaining for modeling (all lockdown values are NA) for condition:", condition))
    }
    
    ldn_centre <- model_data$week[min(which(model_data$lockdown == 1))]
    
    ## fit model, calculate lagged residuals to fit in final model
    binom_model1 <- glm(
      formula = as.formula(paste0(prop_col, " ~ lockdown + I(week - ldn_centre) + I(week - ldn_centre):lockdown + as.factor(month)")),
      family = binomial,
      weights = denom_count,
      data = model_data
    )
    
    ci.exp(binom_model1)
    binom_lagres <- lag(residuals(binom_model1)) %>% as.numeric()
    res1 <- residuals(binom_model1, type="deviance")
    
    model_data <- model_data %>% 
      mutate(timeC = week - ldn_centre) %>%
      mutate(month = as.factor(month))
    
    ## manipulate data so output looks cleaner
    model_data$binom_lagres <- c(binom_lagres)
    
    ## fit model with lagged residuals 
    binom_model2 <- glm(
      formula = as.formula(paste0(prop_col, " ~ lockdown + timeC + timeC:lockdown + as.factor(month) + binom_lagres")),
      family = binomial,
      weights = denom_count,
      data = model_data
    )
    
    ci.exp(binom_model2)
    summary.glm(binom_model2)
    
    ## calculate dispersion adjustment parameter
    pearson_gof <- sum(residuals(binom_model2, type = "pearson")^2)
    df <- binom_model2$df.residual
    deviance_adjustment <- pearson_gof/df
    
    ## Set up data frame to calculate linear predictions for ALL time points (including NAs)
    ## This uses the full df_condition (with NAs) for predictions
    condition_pred <- df_condition %>%
      mutate(
        binom_lagres = 0,
        timeC = week - ldn_centre,
        month = as.factor(month)
      )
    
    ## set up data frame to calculate linear predictions with month averaged at Sep
    condition_pred_zeroed <- condition_pred %>%
      mutate(
        binom_lagres = 0,
        xmas = 0,
        month = factor(9, levels = levels(condition_pred$month))
      )
    
    ## predict values adjusted for overdispersion - for all time points
    pred1 <- predict(binom_model2, newdata = condition_pred, se.fit = TRUE, interval="confidence", dispersion = deviance_adjustment)
    predicted_vals <- pred1$fit
    stbp <- pred1$se.fit
    
    ## predict values adjusted for overdispersion - zeroed
    pred0 <- predict(binom_model2, newdata = condition_pred_zeroed, se.fit = TRUE, interval="confidence", dispersion = deviance_adjustment)
    predicted_vals_0 <- pred0$fit
    stbp0 <- pred0$se.fit
    
    ## set up data frame to calculate linear predictions with no Lockdown and predict values
    condition_pred_nointervention <- condition_pred %>%
      mutate(lockdown = 0)
    
    pred_noLockdown <- predict(binom_model2, newdata = condition_pred_nointervention, se.fit = TRUE, interval="confidence", dispersion = deviance_adjustment) 
    
    pred_noLdn <- pred_noLockdown$fit
    stbp_noLdn <- pred_noLockdown$se.fit
    
    ## combine all those predictions and convert from log odds to percentage reporting
    df_se <- bind_cols(stbp = stbp, stbp0 = stbp0, stbp_noLdn = stbp_noLdn, 
                       pred = predicted_vals, pred0 = predicted_vals_0, pred_noLdn = pred_noLdn) %>%
      mutate(
        #CIs
        upp = pred + (1.96*stbp),
        low = pred - (1.96*stbp),
        upp0 = pred0 + (1.96*stbp0),
        low0 = pred0 - (1.96*stbp0),
        upp_noLdn = pred_noLdn + (1.96*stbp_noLdn),
        low0_noLdn = pred_noLdn - (1.96*stbp_noLdn),
        # probline
        predicted_vals = exp(pred)/(1+exp(pred)),
        probline_0 = exp(pred0)/(1+exp(pred0)),
        probline_noLdn = exp(pred_noLdn)/(1+exp(pred_noLdn)),
        #
        uci = exp(upp)/(1+exp(upp)),
        lci = exp(low)/(1+exp(low)),
        #
        uci0 = exp(upp0)/(1+exp(upp0)),
        lci0 = exp(low0)/(1+exp(low0)),
        #
        uci_noLdn = exp(upp_noLdn)/(1+exp(upp_noLdn)),
        lci_noLdn = exp(low0_noLdn)/(1+exp(low0_noLdn)) 
      )
    
    ## combine data set and predictions - using df_condition which has NAs preserved
    condition_plot <- bind_cols(condition_pred, df_se) %>%
      mutate(var = condition,
             observed_prop = !!sym(prop_col))
    
    ## blank out predictions during lockdown adjustment period (but keep the data structure)
    condition_plot <- condition_plot %>%
      mutate(across(c(predicted_vals, lci, uci),
                    ~ ifelse(is.na(lockdown), NA, .)))
    
    ## Get ORs for effect of lockdown
    paramter_estimates <- as.data.frame(ci.exp(binom_model2))
    vals_to_print <- paramter_estimates %>%
      mutate(var = rownames(paramter_estimates)) %>%
      filter(var == "lockdown") %>%
      mutate(var = condition)
    
    ## Get ORs for effect of time on condition after lockdown (time + interaction of time:lockdown)
    interaction_lincom <- glht(binom_model2, linfct = c("timeC + lockdown:timeC = 0"))
    summary(interaction_lincom)
    
    out <- confint(interaction_lincom)
    time_grad_postLdn <- out$confint[1,] %>% exp() %>% t() %>% as.data.frame() 
    interaction_to_print <- time_grad_postLdn %>%
      mutate(var = condition)
    
    ## output
    return(list(df_1 = condition_plot, vals_to_print = vals_to_print, interaction_to_print = interaction_to_print))
  }
  
  # the plot ----------------------------------------------------------------
  main_plot_data <- NULL
  forest_plot_data <- NULL
  interaction_tbl_data <- NULL
  plot_order <- 1:24
  # Process each condition with error handling
  for(ii in 1:length(conditions_vec)){
    cat("Processing condition:", conditions_vec[ii], "\n")
    
    tryCatch({
      result <- plot_its(conditions_vec[ii])
      main_plot_data <- main_plot_data %>%
        bind_rows(result$df_1)
      forest_plot_data <- forest_plot_data %>%
        bind_rows(result$vals_to_print)
      interaction_tbl_data <- interaction_tbl_data %>%
        bind_rows(result$interaction_to_print)
      cat("Successfully processed:", conditions_vec[ii], "\n")
    }, error = function(e) {
      cat("ERROR processing condition:", conditions_vec[ii], "\n")
      cat("Error message:", e$message, "\n")
      stop(paste("Failed at condition:", conditions_vec[ii]))
    })
  }
  
  # After the main loop, check:
  unique(main_plot_data$var)  # Should show all 24 conditions
  length(unique(main_plot_data$condition_name))  # Should be 24
  
  # Convert proportions into percentages and join with condition names
  main_plot_data <- main_plot_data %>%
    mutate(across(
      c(predicted_vals, lci, uci, probline_noLdn, uci_noLdn, lci_noLdn, probline_0, lci0, uci0),
      ~ . * 100
    )) %>%
    left_join(condition_of_interest_namematch, by = c("var" = "condition"))
  
  main_plot_data$condition_name <- factor(main_plot_data$condition_name, levels = condition_of_interest_namematch$condition_name[plot_order])
  
  # Calculate lockdown period boundaries safely
  lockdown_na_indices <- which(is.na(main_plot_data$lockdown))
  
  if(length(lockdown_na_indices) > 0) {
    abline_min_idx <- min(lockdown_na_indices) - 1
    abline_max_idx <- max(lockdown_na_indices) + 1
    
    # Handle edge cases
    if(abline_min_idx < 1) abline_min_idx <- 1
    if(abline_max_idx > nrow(main_plot_data)) abline_max_idx <- nrow(main_plot_data)
    
    abline_min <- main_plot_data$week[abline_min_idx]
    abline_max <- main_plot_data$week[abline_max_idx]
  } else {
    # If no NA values, use the lockdown dates directly
    abline_min <- start_lockdown
    abline_max <- start_lockdown + (7 * lockdown_adjustment_period_wks)
  }
  
  # Main time series plot
  plot1 <- ggplot(filter(main_plot_data, week >= display_from), aes(x = week, group = condition_name)) +
    geom_point(aes(y = observed_prop * 100), col = "gray60", size = 0.3, alpha = 0.6) +
    geom_line(data = filter(main_plot_data, week >= abline_min), aes(y = probline_noLdn), col = 2, lty = 2) +
    geom_ribbon(data = filter(main_plot_data, week >= abline_min), aes(ymin = lci_noLdn, ymax = uci_noLdn), fill = alpha(2, 0.4), lty = 0) +
    geom_line(aes(y = predicted_vals), col = 4, lty = 2) +
    geom_ribbon(aes(ymin = lci, ymax = uci), fill = alpha(4, 0.4), lty = 0) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
    facet_wrap(~condition_name, scales = "free", ncol = 4) +
    geom_vline(xintercept = c(abline_min, abline_max), col = 1, lwd = 0.7) +
    labs(y = "% of people consulting for condition", x = "Date", 
         title = "A - Combined CPRD+HES+ONS Data (Deduplicated)") +
    theme_classic() +
    theme(
      strip.text = element_text(size = 18),           
      axis.text.x = element_text(angle = 45, hjust = 1, size = 14),  
      axis.text.y = element_text(size = 14),          
      axis.title.x = element_text(size = 14),         
      axis.title.y = element_text(size = 14),         
      plot.title = element_text(size = 16)            
    )
  
  # Prepare forest plot data for ORs
  forest_plot_df <- forest_plot_data %>%
    rename("Est" = `exp(Est.)`, "lci" = `2.5%`, "uci" = `97.5%`) %>%
    left_join(condition_of_interest_namematch, by = c("var" = "condition")) %>%
    mutate(condition_name = factor(condition_name, levels = condition_of_interest_namematch$condition_name[plot_order]),
           row_num = as.numeric(condition_name))
  
  # Forest plot for ORs with alternating shading
  fp <- ggplot(data = forest_plot_df, aes(y = condition_name, x = Est, xmin = lci, xmax = uci)) +
    geom_rect(
      aes(xmin = -Inf, xmax = Inf, 
          ymin = row_num - 0.5, ymax = row_num + 0.5,
          fill = row_num %% 2 == 0),
      alpha = 0.15,
      inherit.aes = FALSE
    ) +
    scale_fill_manual(values = c("TRUE" = "gray75", "FALSE" = "white"), guide = "none") +
    geom_point(size = 1.5, pch = 16, colour = "darkred") +
    geom_errorbarh(height = 0.2, lwd = 1, colour = "darkred") +
    geom_vline(xintercept = 1, lty = 2) +
    labs(x = "Odds Ratio (95% CI)", y = "", title = "B: Level change") +
    theme_classic() +
    theme(
      axis.text.y = element_text(size = 10),
      plot.title = element_text(hjust = 0.5)
    )
  
  # Prepare interaction data
  interaction_tbl_data <- interaction_tbl_data %>%
    rename("Est" = "Estimate", lci = lwr, uci = upr) %>%
    left_join(condition_of_interest_namematch, by = c("var" = "condition")) %>%
    mutate(condition_name = factor(condition_name, levels = condition_of_interest_namematch$condition_name[plot_order]),
           row_num = as.numeric(condition_name))
  
  # Save ITS odds ratios
  fwrite(
    forest_plot_df,
    file.path(Project_dir, paste0("ITS_lockdown_ORs_", lockdown_adjustment_period_wks, "wks.csv"))
  )
  
  fwrite(
    interaction_tbl_data,
    file.path(Project_dir, paste0("ITS_recovery_ORs_", lockdown_adjustment_period_wks, "wks.csv"))
  )
  
  # Forest plot for interactions with matching stripes
  fp2 <- ggplot(data = interaction_tbl_data, aes(y = condition_name, x = Est, xmin = lci, xmax = uci)) +
    geom_rect(
      aes(xmin = -Inf, xmax = Inf, 
          ymin = row_num - 0.5, ymax = row_num + 0.5,
          fill = row_num %% 2 == 0),
      alpha = 0.15,
      inherit.aes = FALSE
    ) +
    scale_fill_manual(values = c("TRUE" = "gray75", "FALSE" = "white"), guide = "none") +
    geom_point(size = 1.5, pch = 16, colour = "orange") +
    geom_errorbarh(height = 0.2, lwd = 1, colour = "orange") +
    geom_vline(xintercept = 1, lty = 2) +
    labs(x = "Odds Ratio (95% CI)", y = "", title = "C: the slope") +
    theme_classic() +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      plot.title = element_text(hjust = 0.5)
    )
  
  # Improved layout using patchwork
  final_plot <- plot1 / (fp | fp2) + 
    plot_layout(heights = c(3, 1)) +
    plot_annotation(
      title = paste0("ITS Analysis: COVID-19 Lockdown Impact - Combined CPRD+HES+ONS Data (", lockdown_adjustment_period_wks, " week lockdown period)"),
      theme = theme(plot.title = element_text(size = 16, hjust = 0.5))
    )
  
  print(final_plot)
  
  # Save the plot
  ggsave(final_plot, filename = file.path(Project_dir, paste0("ITS_lockdown_combined_all_conditions_", lockdown_adjustment_period_wks, "wks.png")), width = 28, height = 32)
  
  final_plot2 <- plot1 +  
    labs(
      title = paste0(
        "ITS Analysis: COVID-19 Lockdown Impact - Combined CPRD+HES+ONS Data (",
        lockdown_adjustment_period_wks,
        " week lockdown period)"
      )
    ) +
    theme(plot.title = element_text(size = 16, hjust = 0.5))
  
  ggsave(final_plot2, filename = file.path(Project_dir, paste0("ITS_lockdown_combined_timeseries_", lockdown_adjustment_period_wks, "wks.png")), width = 25, height = 20)
  
  final_plot3 <- (fp | fp2) +  
    plot_annotation(
      title = paste0(
        "ITS Analysis: COVID-19 Lockdown Impact - Combined CPRD+HES+ONS Data (",
        lockdown_adjustment_period_wks,
        " week lockdown period)"
      ),
      theme = theme(plot.title = element_text(size = 16, hjust = 0.5))
    )
  
  ggsave(final_plot3, filename = file.path(Project_dir, paste0("ITS_lockdown_combined_forestplots_", lockdown_adjustment_period_wks, "wks.png")), width = 16, height = 8)
  
  # Return as a list
  return(list(combined_plot = final_plot, timeseries_plot = final_plot2, forest_plots = final_plot3))
}

# Run the analysis: lockdown to 22 June 2020
cat("\n=== Running ITS analysis with 14-week period ===\n")
its_function(conditions_vec = conditions,
             cutData = as.Date("2017-01-01"),
             start_lockdown = as.Date("2020-03-16"),
             lockdown_adjustment_period_wks = 14,
             end_post_lockdown_period = as.Date("2023-03-31"),
             display_from = as.Date("2017-01-01"))

# Winter lockdown lifted 8 March 2021 (51 weeks after beginning)
cat("\n=== Running ITS analysis with 51-week period ===\n")
its_function(conditions_vec = conditions,
             cutData = as.Date("2017-01-01"),
             start_lockdown = as.Date("2020-03-16"),
             lockdown_adjustment_period_wks = 51,
             end_post_lockdown_period = as.Date("2023-03-31"),
             display_from = as.Date("2017-01-01"))

# All lockdowns lifted: 24 Feb 2022 (100 weeks after beginning)
cat("\n=== Running ITS analysis with 101.5-week period ===\n")
its_function(conditions_vec = conditions,
             cutData = as.Date("2017-01-01"),
             start_lockdown = as.Date("2020-03-16"),
             lockdown_adjustment_period_wks = 101.5,
             end_post_lockdown_period = as.Date("2023-03-31"),
             display_from = as.Date("2017-01-01"))

cat("\n=== All ITS analyses complete ===\n")
