"""
Title: 00_Clean_data_colony-level.R
Purpose: Clean and combine colony-level coral survey data (NCRMP + ICRA 2025)
Improvements: parameterized paths, small helper functions, input validation,
              consistent use of readr/dplyr, safer saving (RDS), and clearer outputs.
"""

# Load libraries
library(tidyverse)

# ---- Parameters -------------------------------------------------------------
data_dir <- "data"
out_dir  <- "data"

file_ncrmp <- file.path(data_dir, "CoralBelt_Adults_raw_CLEANED_2023.csv")
file_icra2025 <- file.path(data_dir, "2025_ICRA_colony_level_TUT.csv")

# ---- Helpers ---------------------------------------------------------------
safe_read_csv <- function(path, ...) {
  if (!file.exists(path)) stop("Input file not found: ", path)
  message("Reading: ", path)
  readr::read_csv(path, show_col_types = FALSE, ...)
}

require_columns <- function(df, cols, df_name = "data") {
  missing <- setdiff(cols, names(df))
  if (length(missing)) stop("Missing required columns in ", df_name, ": ", paste(missing, collapse = ", "))
  invisible(TRUE)
}

# ---- Processing functions --------------------------------------------------
process_ncrmp <- function(path) {
  df <- safe_read_csv(path)

  # required columns for filtering and calculations
  req <- c("ISLANDCODE","REEF_ZONE","OBS_YEAR","DEPTH_BIN","SPCODE",
           "MORPHOLOGY","OLDDEAD","RDEXTENT1","RDEXTENT2","COLONYLENGTH","DATE_",
           "MAX_DEPTH_M","SITE","LATITUDE","LONGITUDE")
  require_columns(df, req, "ncrmp")

  df <- df %>%
    mutate(across(where(is.character), ~ as.factor(.x)),
           PER_DEAD = OLDDEAD + RDEXTENT1 + RDEXTENT2,
           Area_surveyed_m2 = 10) %>%
    filter(ISLANDCODE == "TUT",
           REEF_ZONE == "Forereef",
           OBS_YEAR != "2020",
           DEPTH_BIN == "Mid",
           SPCODE %in% c("ISSP","ICRA"),
           !MORPHOLOGY %in% c("Branching","Columnar")) %>%
    filter(!is.na(COLONYLENGTH) & COLONYLENGTH > 4.9) %>%
    rename(YEAR = OBS_YEAR) %>%
    mutate(YEAR = as.factor(YEAR),
           COLONYLENGTH = as.numeric(COLONYLENGTH),
           PER_DEAD = as.numeric(PER_DEAD),
           DATE_ = as.Date(DATE_)) %>%
    select(DATE_, COLONYLENGTH, Area_surveyed_m2, MAX_DEPTH_M, SITE, PER_DEAD, LATITUDE, LONGITUDE, YEAR)

  # compute 20/80 quantiles used for tail bins (from this dataset)
  q <- quantile(df$COLONYLENGTH, probs = c(0.2, 0.8), na.rm = TRUE, type = 7)
  df <- df %>% mutate(TAIL_BINS = cut(COLONYLENGTH, breaks = c(-Inf, q[1], q[2], Inf), labels = c("Q20","QMED","Q80")))

  df
}

process_icra2025 <- function(path, tail_breaks = NULL) {
  df <- safe_read_csv(path)

  req <- c("ICRA_size_cm","ICRA_partial_mortality","Year","Date","MAX_depth_ft","Lat","Long","Site","First10m_YN")
  require_columns(df, req, "ICRA_2025")

  df <- df %>%
    mutate(ICRA_size_cm = as.numeric(ICRA_size_cm),
           ICRA_partial_mortality = as.numeric(ICRA_partial_mortality),
           Year = as.factor(Year),
           Date = as.Date(Date),
           MAX_DEPTH_M = as.numeric(MAX_depth_ft) * 0.3048) %>%
    rename(PER_DEAD = ICRA_partial_mortality,
           COLONYLENGTH = ICRA_size_cm,
           YEAR = Year,
           LATITUDE = Lat,
           LONGITUDE = Long,
           SITE = Site,
           DATE_ = Date) %>%
    mutate(Area_surveyed_m2 = if_else(is.na(Area_surveyed_m2), 20, Area_surveyed_m2))

  # keep colonies > 4.9 cm or missing length
  df <- df %>% filter(is.na(COLONYLENGTH) | COLONYLENGTH > 4.9)

  # apply tail breaks if provided, otherwise use a default set (12 and 40 as before)
  if (!is.null(tail_breaks) && length(tail_breaks) == 2) {
    breaks <- c(-Inf, tail_breaks[1], tail_breaks[2], Inf)
  } else {
    breaks <- c(-Inf, 12, 40, Inf)
  }
  df <- df %>% mutate(TAIL_BINS = cut(COLONYLENGTH, breaks = breaks, labels = c("Q20","QMED","Q80")))

  df
}

# ---- Main ------------------------------------------------------------------
main <- function() {
  ncrmp <- process_ncrmp(file_ncrmp)
  # extract quantiles to apply consistently to ICRA data if desired
  q <- quantile(ncrmp$COLONYLENGTH, probs = c(0.2, 0.8), na.rm = TRUE, type = 7)

  icra2025 <- process_icra2025(file_icra2025, tail_breaks = q)

  # create compact datasets used downstream
  ncrmp2 <- ncrmp
  esa <- icra2025 %>% select(DATE_, COLONYLENGTH, MAX_DEPTH_M, Area_surveyed_m2, SITE, PER_DEAD, LATITUDE, LONGITUDE, YEAR, TAIL_BINS)

  # 20m subset (First10m_YN was used to select first 10m; treat First10m_YN==1 as 20m here)
  icra20m <- icra2025 %>% filter(as.numeric(First10m_YN) == 1)
  icra20m <- icra20m %>% mutate(Area_surveyed_m2 = 20)
  icra_sub <- icra20m %>% select(DATE_, COLONYLENGTH, Area_surveyed_m2, MAX_DEPTH_M, SITE, PER_DEAD, LATITUDE, LONGITUDE, YEAR, TAIL_BINS)
  icra_sub$YEAR <- ordered(icra_sub$YEAR, levels = c("2015","2018","2023","2025"))

  # combine datasets and annotate
  colony_size_pm <- bind_rows(mutate(esa, Data_Source = "esa"), mutate(ncrmp2, Data_Source = "ncrmp2")) %>%
    mutate(Bleaching_Period = if_else(YEAR %in% c("2015","2018","2023"), "Pre-Bleaching", "Post-Bleaching"))
  colony_size_pm$YEAR <- ordered(colony_size_pm$YEAR, levels = c("2015","2018","2023","2025"))

  readr::write_csv(colony_size_pm, file.path(out_dir, "all_ICRA_Colony_level_data.csv"))
  readr::write_rds(colony_size_pm, file.path(out_dir, "COLONY_SIZE_PM.rds"))

  combined_colony_data_by_method <- bind_rows(colony_size_pm, mutate(icra_sub, Bleaching_Period = "Post-Bleaching"))
  combined_colony_data_by_method <- combined_colony_data_by_method %>%
    mutate(Survey_Type = case_when(
      Area_surveyed_m2 == 20 ~ "20m",
      Area_surveyed_m2 == 60 ~ "60m",
      Area_surveyed_m2 == 10 ~ "10m",
      TRUE ~ "Other"
    ))

  readr::write_csv(combined_colony_data_by_method, file.path(out_dir, "ICRA_combined_size_data_by_method.csv"))
  readr::write_rds(combined_colony_data_by_method, file.path(out_dir, "BY_METHOD_COLONY_SIZE_PM.rds"))

  message("Processing complete. Outputs written to: ", normalizePath(out_dir))
  invisible(list(colony_size_pm = colony_size_pm, combined = combined_colony_data_by_method))
}

# Run main when script is executed interactively
if (identical(environment(), globalenv())) {
  tryCatch(main(), error = function(e) { stop(e) })
}




