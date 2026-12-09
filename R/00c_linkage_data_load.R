###################################################################################################
# Name: 
# Project: COVID-19 diagnostic trends
# Author: Marleen Bokern
# Date Jul 2025
# Description: 
###################################################################################################
packages <- c("tidyverse", "openxlsx", "data.table", "arrow", "lubridate", "MetBrewer")
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

lapply(packages, library, character.only = TRUE)
#######################################################


#load HES data
setwd(paste0(Datadir_define, "/linkage"))
# #import all vars as string
 df_hes <- read.delim("25_004971_icd10_v2_aurum_hesapc.txt", header = TRUE, sep = "\t", stringsAsFactors = FALSE)
 setDT(df_hes)
# #make patid a character
 df_hes[, patid := as.character(patid)]
# #make eventdate a date
 df_hes[, eventdate := as.Date(eventdate, format = "%Y/%m/%d")]
# #make ICD lowercase
 df_hes[, icd_code := tolower(ICD)]
# #remove ICD
 df_hes[, ICD := NULL]
# 
# # write_parquet(df_hes, sink = "hes_data_v2.parquet", compression = "snappy")
 df_hes <- read_parquet("hes_data_v2.parquet")
 # df_hes <- df_hes[1:200000,]


 df_ons <- read.delim("25_004971_icd10_v2_aurum_ons.txt", header = TRUE, sep = "\t", stringsAsFactors = FALSE)
 setDT(df_ons)
 df_ons[, patid := as.character(patid)]
 df_ons[, eventdate := as.Date(as.character(eventdate), format = "%Y%m%d")]
 df_ons[, icd_code := tolower(cause)]
 df_ons[, cause := NULL]

 write_parquet(df_ons, sink = "ons_data_v2.parquet", compression = "snappy")

df_ons <- read_parquet("ons_data_v2.parquet") 
# df_ons <- df_ons[1:100000,]
 # gc()

#load codelist 
icd_codelist <- read.xlsx(paste0(codelist_dir_local, "/hes_codelists_all_variations.xlsx"), sheet = 1)

#rename code to icd_code
setDT(icd_codelist)
icd_codelist[, icd_code := tolower(code)]
icd_codelist[, code := NULL]

# --- PART 1: Processing Raw Data Files into Parquet Format ---

# Define the list of conditions to process
conditions <- c("afib", "chd", "heart_failure", "hypertension", "pad", "stroke", "diabetes", "dementia", "ra", "epilepsy", "smi", "depression", "asthma", "copd", "breast_cancer", "prostate_cancer", "bowel_cancer", "lung_cancer", "melanoma", "ckd", "fracture", "gastroenteritis", "uti", "retinal_detachment")

# This list is not used in the provided code but is  initialized as requested
condition_data_list <- list()

# # --- Process HES Data First ---
 cat("=== Starting to process HES data for all conditions ===\n\n")
# 
 for (condition in conditions) {
   cat("Processing HES for", condition, "...\n")
#   
#   # 1. Define the codelist identifier for the current condition
   current_codelist_name <- paste0(condition, "_HES")
#   
#   # 2. Get the list of relevant ICD-10 codes from the combined codelist
   codes_for_condition <- unique(icd_codelist[codelist == current_codelist_name, icd_code])
#   
#   # 3. Check if any codes were found
   if (length(codes_for_condition) > 0) {
#     
#     # 4. Filter the main df_hes to get the chunk for the current condition
     hes_chunk <- df_hes[icd_code %in% codes_for_condition]
#     
     if (nrow(hes_chunk) > 0) {
#       # Add condition name for clarity
       hes_chunk[, condition_name := condition]
       setorder(hes_chunk, patid, eventdate)
#       
#       # 5. Define output path and save the file
       hes_output_path <- file.path(Datadir_define, "linkage/HES", paste0(condition, "_HES.parquet"))
       write_parquet(hes_chunk, sink = hes_output_path)
       cat("  Saved", nrow(hes_chunk), "HES records to", basename(hes_output_path), "\n")
     } else {
       cat("  No HES records found for this condition.\n")
     }
     
   } else {
     cat("  Warning: No codes found in the codelist for '", current_codelist_name, "'. Skipping.\n", sep = "")
   }
   
   cat("\n")
 }
 
 cat("=== All HES conditions processed. ===\n\n")

# --- Now Process ONS Data ---
cat("=== Starting to process ONS data for all conditions ===\n\n")

for (condition in conditions) {
  cat("Processing ONS for", condition, "...\n")
  
  # 1. Define the codelist identifier for the current condition
  current_codelist_name <- paste0(condition, "_HES")
  
  # 2. Get the list of relevant ICD-10 codes from the combined codelist
  codes_for_condition <- unique(icd_codelist[codelist == current_codelist_name, icd_code])
  
  # 3. Check if any codes were found
  if (length(codes_for_condition) > 0) {
    
    # 4. Filter the main df_ons to get the chunk for the current condition
    ons_chunk <- df_ons[icd_code %in% codes_for_condition]
    
    if (nrow(ons_chunk) > 0) {
      # Add condition name for clarity
      ons_chunk[, condition_name := condition]
      setorder(ons_chunk, patid, eventdate)
      
      # 5. Define output path and save the file
      ons_output_path <- file.path(Datadir_define, "linkage/ONS", paste0(condition, "_ONS.parquet"))
      write_parquet(ons_chunk, sink = ons_output_path)
      cat("  Saved", nrow(ons_chunk), "ONS records to", basename(ons_output_path), "\n")
    } else {
      cat("  No ONS records found for this condition.\n")
    }
    
  } else {
    cat("  Warning: No codes found in the codelist for '", current_codelist_name, "'. Skipping.\n", sep = "")
  }
  
  cat("\n")
}

cat("=== All ONS conditions processed. ===\n")