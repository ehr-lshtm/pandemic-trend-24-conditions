###################################################################################################
# Name: 
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date Jul 2025
# Description: 
###################################################################################################

packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)
#######################################################


# Denominator -------------------------------------------------------------
# 
# 
# denom_df_full <- read.delim(
#   file = file.path(denominator_dir, "202412_CPRDAurum_AcceptablePats.txt"),
#   header = TRUE,
#   colClasses = "character",
#   stringsAsFactors = FALSE
# )
# setDT(denom_df_full)
# 
# #save denominator file as parquet file
# write_parquet(denom_df_full, file.path(Project_dir, "202412_CPRDAurum_AcceptablePats.parquet"))
# 
# #check whether project directory exists
# import linked eligibility dataset
linked_eligibility <- read.delim(
  file = file.path(linked_dir, "Aurum_enhanced_eligibility_November_2024.txt"),
  header = TRUE,
  colClasses = "character",
  stringsAsFactors = FALSE
)
setDT(linked_eligibility)

denom_df_full <- read_parquet(file.path(Project_dir, "202412_CPRDAurum_AcceptablePats.parquet"))
# 
 denom_df_full[, regenddate := as.Date(regenddate, format = "%d/%m/%Y")]
 nrow(denom_df_full)
 #remove if enddate < 2017
 denom_df_full <- denom_df_full[regenddate >= "2017-01-01"| is.na(regenddate)]
 nrow(denom_df_full)
# 
# #convert regstartdate to Date type
 denom_df_full[, cprd_ddate := as.Date(cprd_ddate, format = "%d/%m/%Y")]
 nrow(denom_df_full)
 #remove if cprd_ddate < 2017
 denom_df_full <- denom_df_full[cprd_ddate >= "2017-01-01"| is.na(cprd_ddate)]
 nrow(denom_df_full)
# 
 denom_df_full[, regstartdate := as.Date(regstartdate, format = "%d/%m/%Y")]
 denom_df_full[, lcd := as.Date(lcd, format = "%d/%m/%Y")]
# 
 #remove if regstartdate > 2023
 denom_df_full <- denom_df_full[regstartdate <= "2023-03-31"| is.na(regstartdate)]
 nrow(denom_df_full)
# 
 #remove if lcd < 2017
 denom_df_full <- denom_df_full[lcd >= "2017-01-01"| is.na(lcd)]
 nrow(denom_df_full)
 
 #add start date and end date and remove those with enddate before startdate
 denom_df_full[, st_st := as.Date("2017-01-01")]
 denom_df_full[, st_en := as.Date("2023-03-31")]
 denom_df_full[, startdate := pmax(regstartdate, st_st, na.rm = TRUE)]
 denom_df_full[, enddate := pmin(regenddate, cprd_ddate, lcd, st_en, na.rm = TRUE)]
 
 denom_df_full <- denom_df_full[startdate <= enddate, ]
 nrow(denom_df_full)
 
# drop variables that not needed
 denom_df_full[, c("st_st", "startdate", "enddate", "st_en") := NULL]
 nrow(denom_df_full)
 
 setDT(denom_df_full)
 
 # Merge into denominator
 denom_df_full <- merge(
   denom_df_full, 
   linked_eligibility[, .(patid, hes_apc_e)], 
   by = "patid", 
   all.x = TRUE
 )
 
 # only keep those with linked HES/ONS in the denominator file 
 denom_df_full <- denom_df_full[hes_apc_e == "1"]
 
# #extract start month as date
 denom_df_full[, start_month := lubridate::floor_date(regstartdate, "month")]
# 
# #gen end month as first of cprd_ddate, regenddate or 03-2024, whichever is earliest
 denom_df_full[, end_month := lubridate::floor_date(
   pmin(
     as.Date(cprd_ddate, format = "%Y-%m-%d"),
     as.Date(regenddate, format = "%Y-%m-%d"),
     as.Date(lcd, format = "%Y-%m-%d"),
     as.Date("2024-03-01"),
     na.rm = TRUE
   ),
  "month"
 )]
# 
# # Convert mob and yob to numeric first
 denom_df_full[, mob := as.numeric(mob)]
 denom_df_full[, yob := as.numeric(yob)]
# 
 denom_df_full[, dob := fifelse(is.na(mob),
                                as.Date(paste0("01/07/", yob), format = "%d/%m/%Y"),
                                as.Date(paste0("15/", sprintf("%02d", mob), "/", yob), format = "%d/%m/%Y"))]
 
# #gen denom_df as data.table with patid, start_month, end_month
 denom_df <- denom_df_full[, c("pracid", "emis_ddate", "acceptable", "uts", "lcd", "patienttypeid", "mob", "yob") := NULL]
 nrow(denom_df_full)
 
# #save this denominator file as parquet
 write_parquet(denom_df, file.path(Project_dir, "202412_Pat_Denominator.parquet"))

denom_df <- read_parquet(file.path(Project_dir, "202412_Pat_Denominator.parquet"))
# Defines -----------------------------------------------------------------

#take define file for each condition
# Map input folder/codelist names to output file names
condition_folders <- c("afib", "chd", "heart_failure", "hypertension", "pad", "stroke_tia", "diabetes", "dementia", "rheum_arth", "epilepsy", "SMI", "depression", "asthma", "copd", "breast_cancer", "prostate_cancer", "bowel_cancer", "lung_cancer", "melanoma", "ckd", "fracture", "gastroenteritis", "uti", "retinal_detachment", "obesity", "cld", "crd", "mnd", "ms", "parkinson", "highcovidrisk", "all_cancer")

condition_outputs <- c("afib", "chd", "heart_failure", "hypertension", "pad", "stroke", "diabetes", "dementia", "ra", "epilepsy", "smi", "depression", "asthma", "copd", "breast_cancer", "prostate_cancer", "bowel_cancer", "lung_cancer", "melanoma", "ckd", "fracture", "gastroenteritis", "uti", "retinal_detachment", "obesity", "cld", "crd", "mnd", "ms", "parkinson", "highcovidrisk", "all_cancer")


#condition_folders <- c("stroke_tia", "rheum_arth", "SMI")
#condition_outputs <- c("stroke", "ra", "smi")

# Initialize list to store results for each condition
condition_data_list <- list()

# Process all define files for each condition
for (i in seq_along(condition_folders)) {
  condition_folder <- condition_folders[i]
  condition_output <- condition_outputs[i]
  
  #go into folder with the same name as condition
  setwd(file.path(Datadir_define, condition_folder))
  
  # Find all files matching the pattern for this condition
  file_pattern <- paste0(condition_folder, "_Define_Inc1_Observation_*.txt")
  define_files <- list.files(pattern = glob2rx(file_pattern), full.names = TRUE)
  
  
  if (length(define_files) == 0) {
    cat("Warning: No files found for condition:", condition_folder, "\n")
    next
  }
  
  cat("Found", length(define_files), "files for condition:", condition_folder, "-> output as:", condition_output, "\n")
  
  # Initialize list to store data from all files for this condition
  condition_files_data <- list()
  
  # Process each file for the current 
  for (i in seq_along(define_files)) {
    current_file <- define_files[i]
    cat("Processing file:", basename(current_file), "\n")
    
    # Read the define file
    df_condition <- read.delim(current_file, header = T, colClasses = "character", stringsAsFactors = FALSE)
    
    setDT(df_condition)
    
    # Convert date columns to Date type
    df_condition[, obsdate := as.Date(obsdate, format = "%d/%m/%Y")]
    
    #remove rows with obsdate missing
    df_condition <- df_condition[!is.na(obsdate)]
    
    #remove probobsid, parentobsid, obsid, enterdate
    df_condition[, c("probobsid", "parentobsid", "obsid", "enterdate", "value", "numunitid", "numrangelow", "numrangehigh") := NULL]
    
        # merge with the original codelist  
    codelist_file <- file.path(codelist_dir, paste0("cl_", condition_folder, ".xlsx"))
    #load in codelist from codelist
    codelist <- read.xlsx(codelist_file, sheet = 1, colNames = TRUE, detectDates = TRUE)
    
    #if column is MedCodeID rename to medcodeid
    if ("MedCodeId" %in% colnames(codelist)) {
      setnames(codelist, "MedCodeId", "medcodeid")
    }
    df_condition <- inner_join(df_condition, codelist, by = "medcodeid")
    
    # Convert date columns to Date type
    df_condition[, obsdate := as.Date(obsdate, format = "%d/%m/%Y")]
    
    # Merge with denominator file on patid
    df_condition <- inner_join(df_condition, denom_df, by = "patid") 
    df_condition <- df_condition[order(df_condition$patid, df_condition$obsdate), ]
    
    #if the condition is bowel cancer remove this code: 517661000000114
    if (condition_output == "bowel_cancer") {
      df_condition <- df_condition[medcodeid != "517661000000114"]
    }
    
    if (condition_output == "copd") {
      #remove code for egistration for online access to mycopd application offered
      df_condition <- df_condition[medcodeid != "12116581000006116"]
      #remove code for chronic obstructive pulmonary disease enhanced services administration
      df_condition <- df_condition[medcodeid != "1704521000006118"]
    }
    # Store this file's data
    condition_files_data[[i]] <- df_condition
  }
  
  setwd(Datadir_define)  # Reset working directory to the original path
  
  # After processing all files for this condition, combine and save
  if (length(condition_files_data) > 0) {
    # Combine all files for this condition
    combined_condition_data <- rbindlist(condition_files_data)
    
    # Remove duplicates if any
    combined_condition_data <- unique(combined_condition_data)
    
    # Sort the combined data
    combined_condition_data <- combined_condition_data[order(combined_condition_data$patid, combined_condition_data$obsdate), ]
    
    cat("Completed processing", condition_folder, "-> output as:", condition_output, "- Combined", length(condition_files_data), "files with total rows:", nrow(combined_condition_data), "\n")
    
    # Save the combined data for this condition to a parquet file (use output name)
    write_parquet(combined_condition_data, 
                  file.path(Datadir_define, paste0(condition_output, "_Observation.parquet")))
    
    cat("Exported", condition_output, "data to parquet file\n\n")
    
    # Clear the data from memory to free up space
    rm(combined_condition_data, condition_files_data)
    gc()  # Force garbage collection
    
  } else {
    cat("No data processed for condition:", condition_folder, "\n\n")
  }
  gc()
}

monitoring_summary <- data.table(
  condition = character(),
  n_marked = integer(),
  n_total = integer(),
  pct_marked = numeric()
)


# After the main loop completes, process all saved observation files
cat("\n=== Processing saved observation files to mark monitoring/invite/letter codes ===\n\n")

for (i in seq_along(condition_outputs)) {
  condition_output <- condition_outputs[i]
  
  # Check if the parquet file exists for this condition
  parquet_file <- file.path(Datadir_define, paste0(condition_output, "_Observation.parquet"))
  
  if (!file.exists(parquet_file)) {
    cat("Warning: Parquet file not found for condition:", condition_output, "\n")
    next
  }
  
  cat("Processing", condition_output, "observation file...\n")
  
  # Load the parquet file
  df_condition <- read_parquet(parquet_file)
  setDT(df_condition)
  
  # Mark rows with monitoring/invite/letter codes in the term variable
  if ("term" %in% colnames(df_condition)) {
    df_condition[, is_monitoring_invite := grepl("monitoring admin|invite|invitation|letter", term, ignore.case = TRUE)]
    
    # Report how many rows were marked
    n_marked <- sum(df_condition$is_monitoring_invite, na.rm = TRUE)
    n_total <- nrow(df_condition)
    pct_marked <- round(100 * n_marked / n_total, 2)
    
    cat("  Marked", n_marked, "out of", n_total, "rows (", pct_marked, "%) as monitoring admin/invite/letter codes\n")
    
    # Save the updated data back to parquet file
    write_parquet(df_condition, parquet_file)
    cat("  Updated parquet file saved\n")
    
  } else {
    cat("  Warning: 'term' column not found in", condition_output, "data\n")
  }
  
  # Append to summary table
  monitoring_summary <- rbind(monitoring_summary, data.table(
    condition = condition_output,
    n_marked = n_marked,
    n_total = n_total,
    pct_marked = pct_marked
  ))
  
  # Clear from memory
  rm(df_condition)
  gc()
  
  cat("\n")
}

cat("=== Completed marking monitoring/invite/letter codes in all condition files ===\n")

