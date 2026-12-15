#####This R script analyses initial survey data collected#####
#####from Introduction to the Blue Economy and Communicating#####
#####Ocean Science Microcredential participants in Summer 2026.#####
#####There was a pre-course, post-course (week 11 of 12), and 6-month post-#####
#####course survey, and a pre- and post-assessment.#####

# load libraries
library(tidyverse)

# Identify the eight numeric data files
files <- list.files(
  path = "01. Raw Data",
  pattern = "\\.csv$",
  full.names = TRUE
)

files

raw_data <- files |>
  set_names(tools::file_path_sans_ext(basename(files))) |>
  map(~ read_csv(
    .x,
    col_names = FALSE,
    col_types = cols(.default = col_character()),
    skip_empty_rows = FALSE,
    show_col_types = FALSE
  ))

headers <- raw_data[str_ends(names(raw_data), "_Values")] |>
  imap_dfr(function(df, name) {
    
    stopifnot(
      nrow(df) >= 3,
      any(grepl("ImportId", unlist(df[3, ])))
    )
    
    tibble(
      dataset = name,
      column_number = seq_len(ncol(df)),
      column_name = as.character(unlist(df[1, ])),
      question_text = as.character(unlist(df[2, ])),
      import_id = as.character(unlist(df[3, ]))
    )
  })

write_csv(headers, "05. Metadata/survey_headers.csv")

# Import master question dictionary

question_key <- read_csv(
  "05. Metadata/question_key.csv",
  show_col_types = FALSE
)

View(question_key)

# Standardize datasets using the master question dictionary

clean_data <- imap(raw_data, function(df, name) {
  
  # Identify the corresponding dictionary entries
  key_name <- str_replace(name, "_Labels$", "_Values")
  
  key <- question_key |>
    filter(dataset == key_name)
  
  stopifnot(nrow(key) > 0)
  
  # Extract original column names
  original_names <- as.character(unlist(df[1, ]))
  
  # Retain useful administrative fields
  admin <- c(
    ResponseId = "response_id",
    Finished = "finished",
    Progress = "progress",
    Status = "response_status"
  )
  
  # Identify columns to retain
  old_names <- c(names(admin), key$column_name)
  new_names <- c(unname(admin), key$standard_name)
  
  positions <- match(old_names, original_names)
  
  # Check that all required columns exist
  stopifnot(!anyNA(positions))
  stopifnot(!anyDuplicated(new_names))
  
  # Remove header rows, select columns and rename
  df[-(1:3), positions] |>
    set_names(new_names)
})

# Check that all 16 datasets are present
names(clean_data)

# Check standardized column names
names(clean_data$COS_Pre_Values)
names(clean_data$Intro_Pre_Values)

# Numeric value exports
values_data <- clean_data[
  str_ends(names(clean_data), "_Values")
]

# Label exports
labels_data <- clean_data[
  str_ends(names(clean_data), "_Labels")
]

walk(names(values_data), function(name) {
  
  labels_name <- str_replace(name, "_Values$", "_Labels")
  
  v <- values_data[[name]]$response_id
  l <- labels_data[[labels_name]]$response_id
  
  stopifnot(
    !anyNA(v),
    !anyNA(l),
    !anyDuplicated(v),
    !anyDuplicated(l),
    setequal(v, l)
  )
})

message("All paired exports match by ResponseId.")

# Check consent labels across datasets

map(labels_data, ~ unique(.x$consent))

# Check numeric consent codes across datasets

map(values_data, ~ unique(.x$consent))
