library(dplyr)
library(gtsummary)
library(ggplot2)

# Identifying folder with files
setwd(tcltk::tk_choose.dir(caption = "Select your project folder"))
fileplace <- "data"

# PREPARE: Creating data frames from CSV-files ---------------------------------
make_frame <- function(filename) {
  frame <- data.table::fread(filename) |> 
    as.data.frame() # Reads from CSV to data frame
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

# CLEAN: HELP FUNCTION TO COMPUTE AGE: Extract dates from filenames 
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

# ------------------ FRAME: FUNCTION THAT CALLS ABOVE FUNCTIONS ---------------

prepare_frame <- function(filename) {
  filedate <- extract_date(filename) # Extract date first
  
  frame <- filename |>
    make_frame() |> # Read CSV file into data frame
    lowercase() |> # Make all columns lowercase
    convert_dates() |> # Convert to YYYY-MM-DD and date format
    rename_column("diabetes type", "diabetes") |> # Changes name on column
    compute_age(filedate) |> # Compute age and ad new column 
    clean_diabetes() |> # Make types specification for diabetes uniform 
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
  
  frame$category <- NA_real_ 
  frame$baseyear <- NA_real_ # Group A and B 2023 (A and B before treatment and not treatment)

  # Only Group B, that is the control group (2023 and 204)
  frame$category[frame$filename == b_baseyear] <- "Control" # Group A 2023
  frame$category[frame$filename == b_later] <- "Control" # Group A 2024
  
  # Only Group A, that is the intervention group 
  frame$category[frame$filename == a_baseyear] <- "Intervention" # Group A 2023
  frame$category[frame$filename == a_later] <- "Intervention" # A Group 2024

  # Both Group A and B, on base year (overall)
  frame$baseyear[frame$filename == a_baseyear] <- 1 # Group A 2023 
  frame$baseyear[frame$filename == b_baseyear] <- 0 # Group B 2023 
  
  frame
}

# --------------------------- COMPUTATIONS -------------------------------------

# COMPUTE: AT RISK, SEPARATELY FOR HYPERTENSION --------------------------------

hypertension_condition <- function(frame) {
  
  # Logical vector: TRUE if any of the conditions are met
  hypertension_criteria <- frame$hypertension | # If value equal to TRUE, otherwise FALSE
    (frame$bp_systolic > 140) | # or if systolic blood pressure over 140 then TRUE, otherwise FALSE
    (frame$bp_diastolic > 90) #  or if diastolic blood pressure over 90 then TRUE, otherwise FALSE
  
  # Handle NA: set to FALSE if no information is available
  hypertension_criteria[is.na(hypertension_criteria)] <- FALSE
  
  # Add as a new column in the data frame
  frame$hypertension_criteria <- hypertension_criteria
  
  return(frame)
}

# COMPUTE RISK OF CHRONIC KIDNEY DISEASE ---------------------------------------

compute_at_risk <- function(frame) {
  
  # Compute hypertension flag using the helper function
  frame <- hypertension_condition(frame)
  
  # Logical vector for other risk factors
  obesity <- frame$bmi >= 30
  cvd_flag <- frame$cvd == 1
  smoker_flag <- frame$smoking
  diabetes_t1 <- frame$diabetes == "1"
  diabetes_t2 <- frame$diabetes == "2"
  
  # Combine all risk factors with OR (any risk factor is enough)
  frame$at_risk <- obesity | frame$hypertension_criteria | cvd_flag | smoker_flag | diabetes_t1 | diabetes_t2
  
  return(frame)
}

# COMPUTE: RECENT CKD ----------------------------------------------------------

compute_recent_healthcheck <- function(frame, reference_date_col = "filedate",
                               acr_col = "acr_date", egfr_col = "egfrdat", bp_col = "bp_date") {
  
  missing_cols <- setdiff(c(reference_date_col, acr_col, egfr_col, bp_col), names(frame))
  if (length(missing_cols) > 0) {
    stop("Columns not found: ", paste(missing_cols, collapse = ", "))
  }
  
  frame <- frame %>%
    dplyr::mutate(
      recent_healthcheck = as.numeric(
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
    dplyr::filter(baseyear %in% c(0, 1))
  return(baseyear_frame)
}

# ------------------------TABLE: GENERATING TABLE ------------------------------

summary_table <- function(frame) {
  
  # Variables to include in the table
  vars <- c(
    "age", "sex", "bmi", "smoking", "hypertension_criteria", "cvd",
    "diabetes", "bp_systolic", "bp_diastolic", "at_risk", "recent_healthcheck"
  )
  
  # Create the gtsummary table
  tab <- gtsummary::tbl_summary(
    data = frame,
    by = "category",
    include = vars,
    label = list(
      age = "Age",
      sex = "Sex",
      bmi = "Body Mass Index (kg/m2)",
      smoking = "Current smoker",
      hypertension_criteria = "Hypertension", # Combination of diagnosis, high systolic and high diastolic
      cvd = "Cardiovascular Disease",
      diabetes = "Diabetes",
      bp_systolic = "Systolic Blood Pressure (mmHg)",
      bp_diastolic = "Diastolic Blood Pressure (mmHg)",
      at_risk = "At risk of chronic disease",
      recent_healthcheck = "Recent kidney health check"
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
  ) |> 
    gtsummary::add_overall(last = TRUE) |>   # Add overall to the right 
    gtsummary::bold_labels()
  
  # Convert to gt object for rendering in R or HTML
  gt_tab <- gtsummary::as_gt(tab)
  return(gt_tab)
}

# FUNCTION FOR NEW FRAME WITH ONLY RISK PATIENTS  
compute_proportion <- function(frame) {
  
  # Only risk patients
  riskpatients <- frame |>
    dplyr::filter(at_risk == TRUE) # The column "at_risk" contains TRUE/FALSE-values
  
  # Group by filedate and intervention/control
  resultframe <- riskpatients |>
    dplyr::group_by(filedate, category) |>
    
    dplyr::summarise(
      prop_recent_healthcheck = mean(recent_healthcheck == 1, na.rm = TRUE), # proportion with recent health check
      n = n(),                                                               # number of risk patients
      se = sqrt(prop_recent_healthcheck * (1 - prop_recent_healthcheck) / n), # standard error
      .groups = "drop"
    )
  
  return(resultframe)
}

# FUNCTION TO PLOT GRAPH 
plot_graph <- function(frame) { 
  library(ggplot2)
  graphplot <- ggplot(frame, aes(x = filedate, y = prop_recent_healthcheck, group = category, color = category)) +
    geom_line(size = 1) +
    geom_point(size = 3) +
    geom_errorbar(aes(ymin = prop_recent_healthcheck - se, 
                      ymax = prop_recent_healthcheck + se),
                  width = 5) + # Based on days 
    scale_x_date(date_labels = "%b %Y", date_breaks = "3 months") + # format x-axis accordingly
    labs(
      x = "Date of data extraction",
      y = "Proportion of patients at risk with completed health checks",
      color = "Group"
    ) +
    theme_minimal() +
    theme(
      text = element_text(size = 12),
      plot.title = element_text(hjust = 0.5)
    )
  return(graphplot)
}

# ----------------------------- RUN functions ----------------------------------

# Finds extract-files in folder 
filelist <- list.files(path = fileplace, pattern = "extract.+", full.names = TRUE)

# RUNS FUNCTIONS TO PREPARE FRAME AND COMBINE 
frames <- lapply(filelist, prepare_frame)
totframe <- dplyr::bind_rows(frames) |> categorize()

# Read group categories 
groups <- read.csv(file.path(fileplace, "groups.csv"), stringsAsFactors = FALSE)

# RUNS FUNCTIONS FOR COMPUTATIONS ----------------------------------------------

# CREATE BASEYEAR FRAME FOR SUBSETTING 2023 
baseyear_frame <- create_baseyear_frame(totframe)

# Compute recent ckd 
baseyear_frame <- compute_recent_healthcheck(baseyear_frame)

# Compute at-risk CKD
baseyear_frame <- compute_at_risk(baseyear_frame)

# Create summary table 
table <- summary_table(baseyear_frame)

# View summary table 
table 

# -----------------------------GRAPH -------------------------------------------

# Compute recent health check, save in totframe
totframe <- compute_recent_healthcheck(totframe)

# Compute at risk, save in totframe
totframe <- compute_at_risk(totframe)

# Compute proportion of risk patients that have a recent health check, save in frame
riskframe <- compute_proportion(totframe)

# Plot graph
dir.create("output", showWarnings = FALSE)
p <- plot_graph(riskframe)
ggsave("output/graph.png", plot = p, width = 8, height = 5)

