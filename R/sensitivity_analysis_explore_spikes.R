library(data.table)
library(arrow)
library(lubridate)

get_monthly_code_frequencies <- function(condition,
                                         use_combined = FALSE,
                                         start_date = as.Date("2017-01-01"),  
                                         end_date = as.Date("2023-03-01"),    
                                         target_year = NULL,
                                         target_month = NULL,
                                         top_n = 10) {
  # 1. Load denominator and condition file
  denom_df <- read_parquet(file.path(Project_dir, "202412_Pat_Denominator.parquet"))
  setDT(denom_df)
  
  file_path <- if (use_combined) {
    file.path(Datadir_define, "linkage/combined", paste0(condition, "_combined.parquet"))
  } else {
    file.path(Datadir_define, paste0(condition, "_Observation.parquet"))
  }
  
  df <- read_parquet(file_path)
  setDT(df)
  
  # Standardize date & code column names across combined vs CPRD-only files
  date_col <- if ("eventdate" %in% names(df)) "eventdate" else "obsdate"
  code_col <- if ("medcodeid" %in% names(df)) "medcodeid" else "code"
  
  # 2. Match your main script's cohort, date, and age >= 18 filters
  df <- df[patid %in% denom_df$patid]
  df <- df[!is.na(get(date_col)) & get(date_col) >= start_date & get(date_col) < end_date]
  
  if (!"dob" %in% names(df)) {
    df <- merge(df, denom_df[, .(patid, dob)], by = "patid", all.x = TRUE)
  }
  df[, age_at_event := as.numeric(floor((get(date_col) - dob) / 365.25))]
  df <- df[age_at_event >= 18]
  
  # 3. Create year, month, and floor_date columns
  df[, `:=`(
    year  = year(get(date_col)),
    month = month(get(date_col)),
    ym    = floor_date(get(date_col), "month")
  )]
  
  # Optional filter for a specific year or month (e.g., Feb 2020)
  if (!is.null(target_year))  df <- df[year == target_year]
  if (!is.null(target_month)) df <- df[month == target_month]
  
  # 4. Aggregate event counts and unique patient counts per code per month
  freq_dt <- df[, .(
    event_count   = .N,
    patient_count = uniqueN(patid)
  ), by = .(ym, year, month, code = as.character(get(code_col)))]
  
  # Calculate monthly share (%) and rank within each month
  freq_dt[, pct_of_month_events := round((event_count / sum(event_count)) * 1000, 2), by = ym]
  setorder(freq_dt, ym, -event_count)
  freq_dt[, rank := seq_len(.N), by = ym]
  
  # Keep top N codes per month (set top_n = Inf to keep all)
  return(freq_dt[rank <= top_n])
}

# Check the top 10 depression codes specifically in Feb 2020
feb_2020_depresscodes <- get_monthly_code_frequencies(
  condition = "depression",
  target_year = 2020,
  target_month = 2,
  top_n = 10
)
print(feb_2020_depresscodes)

# A. Check the top 10 hypertension codes specifically in Feb 2023
feb_2023_htcodes <- get_monthly_code_frequencies(
  condition = "hypertension",
  target_year = 2023,
  target_month = 2,
  top_n = 10
)
print(feb_2023_htcodes)


# B. Check the top 10 RA codes specifically in Dec 2022
dec_2022_racodes <- get_monthly_code_frequencies(
  condition = "ra",
  target_year = 2022,
  target_month = 12,
  top_n = 10
)
print(dec_2022_racodes)

# C. Check the top 10 COPD codes specifically 
Jan_2023_copdcodes <- get_monthly_code_frequencies(
  condition = "copd",
  target_year = 2023,
  target_month = 1,
  top_n = 10
)
print(Jan_2023_copdcodes)

Feb_2019_copdcodes <- get_monthly_code_frequencies(
  condition = "copd",
  target_year = 2019,
  target_month = 2,
  top_n = 10
)
print(Feb_2019_copdcodes)

# D. Check the top 10 afib codes specifically 
nov_2020_afibcodes <- get_monthly_code_frequencies(
  condition = "afib",
  target_year = 2020,
  target_month = 11,
  top_n = 10
)
print(nov_2020_afibcodes)

oct_2021_afibcodes <- get_monthly_code_frequencies(
  condition = "afib",
  target_year = 2021,
  target_month = 10,
  top_n = 10
)
print(oct_2021_afibcodes)

oct_2022_afibcodes <- get_monthly_code_frequencies(
  condition = "afib",
  target_year = 2022,
  target_month = 10,
  top_n = 10
)
print(oct_2022_afibcodes)

# D. Check the top 10 asthma codes specifically 
sep_2021_asthmacodes <- get_monthly_code_frequencies(
  condition = "asthma",
  target_year = 2021,
  target_month = 9,
  top_n = 10
)
print(sep_2021_asthmacodes)