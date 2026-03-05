library(dplyr)
library(gtsummary)
library(ggplot2)

# Identifying folder with files
fileplace <- dirname(rstudioapi::selectFile(caption = "Select any file in your data folder"))

# PREPARE: Creating data frames from CSV-files ---------------------------------
make_frame <- function(filename) {
  frame <- data.table::fread(filename) |> as.data.frame() # Reads from CSV to data frame
  return(frame) 
}

# PREPARE: Make all columns lowercase ------------------------------------------
lowercase <- function(frame) {
  names(frame) <- tolower(names(frame))
  return(frame) 
}

# PREPARE: Converting dates to format YYYY-MM-DD -------------------------------
convert_dates <- function(frame,
                          datecols = c("datebirth", "bp_date", "egfrdat", "acr_date")) {
  for (col in datecols) {
    frame[[col]] <- frame[[col]] |>
      lubridate::parse_date_time(orders = c("dmy", "ymd")) |>
      as.Date()
  }
  return(frame)
}

# PREPARE: CHANGE COLUMN NAME --------------------------------------------------
rename_column <- function(frame, currentname, newname) {
  if (currentname %in% names(frame)) {
    names(frame)[names(frame) == currentname] <- newname
  }
  return(frame)
}

# ---------------------------DATA CLEANING -------------------------------------

# CLEAN: HELP FUNCTION TO COMPUTE AGE: Extract dates from filenames. 
extract_date <- function(filename) {
  date_list <- list() # Create empty list to store extracted dates
  name <- basename(filename) # Get only the file name
  
  # Use regex to extract the date part of the filename
  date_string <- sub(".*_(\\d{4}-\\d{2}-\\d{2})\\.csv", "\\1", name) 
  
  date <- as.Date(date_string) # Convert the string to a Date object
  return(date) # Returns a Date object
}

# CLEAN: Compute age at extract date -------------------------------------------
compute_age <- function(frame, extracted_date, birth_col = "datebirth") {
  birth_date <- frame[[birth_col]]
  difference <- extracted_date - birth_date
  age_years <- difference / 365.25
  years_round <- floor(age_years)
  age <- as.numeric(years_round)
  frame$age <- age
  return(frame)
}

# CLEAN: REMOVE DOTS, SPACES, CONVERT TO LOWERCASE ----------------------------
clean_text <- function(vector) {
  
  vector |> # Apply all functions to the vector given as an argument 
      trimws() |> # Remove blank space in the beginning and end
      gsub(" ", "", x = _) |> # Remove blank space 
      gsub("\\.", "", x = _) |> # Remove dots
      tolower() # Convert to lowercase
}

# CLEAN: UNIFORM VALUES IN DIABETES COLUMN -------------------------------------

clean_diabetes <- function(frame, col = "diabetes") {
  
  # Apply text cleaning to the entire column
  cleaned_values <- clean_text(frame[[col]]) # Uses help function 
  
  # Replace specific values with numeric codes
  cleaned_values <- cleaned_values |>
    dplyr::recode(
      neg = "no", n = "no",
      t1 = "Type 1", type1 = "Type 1", typ1 = "Type 1", typei = "Type 1", t1dm = "Type 1",
      type2 = "Type 2", typeii = "Type 2", typ2 = "Type 2", dt2 = "Type 2", t2 = "Type 2",
      .default = cleaned_values
    )
  
  frame[[col]] <- cleaned_values
  return(frame)
}

# -------CLEAN: FUNCTIONS FOR MAKING BLOOD PRESSURE (BP) NUMERICAL -------------

# CLEAN: BLOOD PRESSURE: CLEAN TEXT --------------------------------------------
clean_bp_text <- function(bp_vector) {
  
  bp_vector |>
    gsub("mmHg", "", x = _) |>
    gsub("NA/NA", "NA", x = _) |>
    trimws()
}

# CLEAN: BLOOD PRESSURE: SEPARATE SYSTOLIC AND DIASTOLIC -----------------------
split_bp <- function(bp_vector) {
  systolic <- bp_vector |> 
    lapply(function(x) {
      if (is.na(x)) return(NA_real_)
      parts <- strsplit(x, "/")[[1]]
      if (length(parts) == 2) suppressWarnings(as.numeric(parts[1])) else NA_real_
    }) |>
    unlist()
  
  diastolic <- bp_vector |> 
    lapply(function(x) {
      if (is.na(x)) return(NA_real_)
      parts <- strsplit(x, "/")[[1]]
      if (length(parts) == 2) suppressWarnings(as.numeric(parts[2])) else NA_real_
    }) |>
    unlist()
  
  return(list(systolic = systolic, diastolic = diastolic))
}

# CLEAN: BLOOD PRESSURE: PRIMARY FUNCTION THAT CALLS HELP FUNCTIONS ------------
numerical_bp <- function(frame, col = "bp") {
  cleaned_bp <- clean_bp_text(frame[[col]])
  split <- split_bp(cleaned_bp)
  
  frame$bp_systolic <- split$systolic
  frame$bp_diastolic <- split$diastolic
  
  frame[[col]] <- NULL 
  return(frame)
}

# F------------------ FRAME: FUNCTION THAT CALLS ABOVE FUNCTIONS ---------------

prepare_frame <- function(filename) {
  filedate <- extract_date(filename) # <-- extract date first
  
  frame <- filename |>
    make_frame() |> # Read CSV file into data frame
    lowercase() |> # Make all columns lowercase
    convert_dates() |> # Convert to YYYY-MM-DD and date format
    rename_column("diabetes type", "diabetes") |> # Changes name on column
    compute_age(filedate) |> # Compute age and ad new column 
    clean_diabetes() |>
    numerical_bp() 
  
  frame$filedate <- filedate # Add column with file date
  frame$filename <- basename(filename) # Add column with filename
  
  frame
}

# ---------------------------CATEGORIZATION-------------------------------------

categorize <- function(frame) {
  a_baseyear <- "extract_groupA_2023-02-03.csv" # Group A 2023 
  b_baseyear <- "extract_groupB_2023-02-09.csv" # Group A 2023 
  
  a_later <- "extract_groupA_2024-03-01.csv" # Group A 2024 
  b_later <- "extract_groupB_2024-02-15.csv" # Group B 2024 
  
  frame$control <- NA_real_ # Group B 2023 and 2024 (control group)
  frame$intervention <- NA_real_ # Group A 2023 and 2024 (intervention group)
  frame$baseyear <- NA_real_ # Group A and B 2023 (A and B before treatment and not treatment)

  # Only Group B, that is the control group (2023 and 204)
  frame$control[frame$filename == b_baseyear] <- 0 # Group A 2023
  frame$control[frame$filename == b_later] <- 1 # Group A 2024
  
  # Only Group A, that is the intervention group 
  frame$intervention[frame$filename == a_baseyear] <- 0 # Group A 2023
  frame$intervention[frame$filename == a_later] <- 1 # A Group 2024

  # Both Group A and B, on base year (overall)
  frame$baseyear[frame$filename == a_baseyear] <- 1 # Group A 2023 
  frame$baseyear[frame$filename == b_baseyear] <- 0 # Group B 2023 
  
  frame
}

# --------------------------- COMPUTATIONS -------------------------------------

# COMPUTE: AT RISK, SEPARATELY FOR HYPERTENSION --------------------------------

hypertension_condition <- function(frame) {
  
  # Logical vector: TRUE if any of the conditions are met
  hypertension_flag <- frame$hypertension | 
    (frame$bp_systolic > 140) | 
    (frame$bp_diastolic > 90)
  
  # Handle NA: set to FALSE if no information is available
  hypertension_flag[is.na(hypertension_flag)] <- FALSE
  
  # Add as a new column in the data frame
  frame$hypertension_flag <- hypertension_flag
  
  return(frame)
}

# COMPUTE RISK OF CHRONIC KIDNEY DISEASE ---------------------------------------

compute_at_risk_ckd <- function(frame) {
  
  # Compute hypertension flag using the helper function
  frame <- hypertension_condition(frame)
  
  # Logical vector for other risk factors
  obesity <- frame$bmi >= 30
  cvd_flag <- frame$cvd == 1
  smoker_flag <- frame$smoking
  diabetes_t1 <- frame$diabetes == "1"
  diabetes_t2 <- frame$diabetes == "2"
  
  # Combine all risk factors with OR (any risk factor is enough)
  frame$at_risk_ckd <- obesity | frame$hypertension_flag | cvd_flag | smoker_flag | diabetes_t1 | diabetes_t2
  
  return(frame)
}

# COMPUTE: RECENT CKD ----------------------------------------------------------

compute_recent_ckd <- function(frame, reference_date_col = "filedate",
                               acr_col = "acr_date", egfr_col = "egfrdat", bp_col = "bp_date") {
  
  missing_cols <- setdiff(c(reference_date_col, acr_col, egfr_col, bp_col), names(frame))
  if (length(missing_cols) > 0) {
    stop("Columns not found: ", paste(missing_cols, collapse = ", "))
  }
  
  frame <- frame %>%
    dplyr::mutate(
      recent_ckd = as.numeric(
        !is.na(.data[[acr_col]]) & (.data[[reference_date_col]] - .data[[acr_col]] <= 365) &
          !is.na(.data[[egfr_col]]) & (.data[[reference_date_col]] - .data[[egfr_col]] <= 365) &
          !is.na(.data[[bp_col]])   & (.data[[reference_date_col]] - .data[[bp_col]] <= 365)
      )
    )
  
  return(frame)
}

# -------------------- CREATE BASEYEAR FRAME -----------------------------------

create_baseyear_frame <- function(frame) {
  
  baseyear_frame <- frame |>
    dplyr::filter(baseyear %in% c(0, 1)) |>
    dplyr::mutate(
      summary_group = dplyr::case_when(
        baseyear == 0 ~ "Control",
        baseyear == 1 ~ "Intervention"
      )
    )
  return(baseyear_frame)
}

# ------------------------TABLE: GENERATING TABLE ------------------------------

summary_table <- function(frame) {
  
  # Variables to include in the table
  vars <- c(
    "age", "sex", "bmi", "smoking", "hypertension", "cvd",
    "diabetes", "bp_systolic", "bp_diastolic", "at_risk_ckd", "recent_ckd"
  )
  
  # Create the gtsummary table
  tab <- gtsummary::tbl_summary(
    data = frame,
    by = "summary_group",
    include = vars,
    label = list(
      age = "Age",
      sex = "Sex",
      bmi = "Body Mass Index (kg/m2)",
      smoking = "Current smoker",
      hypertension = "Hypertension",
      cvd = "Cardiovascular Disease",
      diabetes = "Diabetes",
      bp_systolic = "Systolic Blood Pressure (mmHg)",
      bp_diastolic = "Diastolic Blood Pressure (mmHg)",
      at_risk_ckd = "At risk of chronic disease",
      recent_ckd = "Recent kidney health check"
    ),
    type = list(
      age = "continuous2",
      bmi = "continuous2",
      bp_systolic = "continuous2",
      bp_diastolic = "continuous2"
    ),
    statistic = list(
      age ~ c("{median}", "{p25}; {p75}", "{min}; {max}"),
      bmi ~ c("{median}", "{p25}; {p75}"),
      bp_systolic ~ c("{median}", "{p25}; {p75}"),
      bp_diastolic ~ c("{median}", "{p25}; {p75}"),
      gtsummary::all_categorical() ~ "{n} ({p}%)"
    ),
    missing = "ifany"
  ) %>% 
    gtsummary::add_overall(last = TRUE) %>%   # Add overall to the right 
    gtsummary::bold_labels()
  
  # Convert to gt object for rendering in R or HTML
  gt_tab <- gtsummary::as_gt(tab)
  return(gt_tab)
}

# ----------------------------- RUN functions ----------------------------------

# Create list of all CSV files in the folder
filelist <- list.files(fileplace, pattern = "\\.csv$", full.names = TRUE)

# RUNS FUNCTIONS TO PREPARE FRAME AND COMBINE
frames <- lapply(filelist, prepare_frame)
totframe <- dplyr::bind_rows(frames) |> categorize()

# READ GROUPS 
groups <- read.csv(file.path(fileplace, "groups.csv"), stringsAsFactors = FALSE)
groups$treatment <- ifelse(groups$treatment, 1, 0) # Make treatment numerical

# RUNS FUNCTIONS FOR COMPUTATIONS ----------------------------------------------

# CREATE BASEYEAR FRAME FOR SUBSETTING 2023 
baseyear_frame <- create_baseyear_frame(totframe)

# Compute recent ckd 
baseyear_frame <- compute_recent_ckd(baseyear_frame)

# Compute at-risk CKD
baseyear_frame <- compute_at_risk_ckd(baseyear_frame)

table <- summary_table(baseyear_frame)
table 

# -----------------------------GRAPH -------------------------------------------

# Ensure recent_ckd exists
totframe <- compute_recent_ckd(totframe)

# Summarize for plotting along actual extraction dates
plot_data <- totframe %>%
  mutate(
    # Use the actual file extraction date
    extraction_date = filedate
  ) %>%
  mutate(
    group = case_when(
      intervention %in% c(0,1) ~ "Intervention",
      control %in% c(0,1) ~ "Control",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(group)) %>%
  group_by(group, extraction_date) %>%
  summarise(
    prop_recent_ckd = mean(recent_ckd == 1, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

# Plot
ggplot(plot_data, aes(x = extraction_date, y = prop_recent_ckd, color = group, group = group)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "3 months") + # format x-axis accordingly
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    x = "Date of data extraction",
    y = "Proportion of patients with completed health checks",
    color = "Group",
    title = "Proportion of patients with completed health checks over time"
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    plot.title = element_text(hjust = 0.5)
  )


