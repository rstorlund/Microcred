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

submission_review <- imap_dfr(labels_data, function(df, name) {
  
  raw <- raw_data[[name]]
  original_names <- as.character(unlist(raw[1, ]))
  
  date_col <- match("RecordedDate", original_names)
  
  df |>
    mutate(
      dataset = name,
      recorded_date = raw[[date_col]][-(1:3)]
    ) |>
    select(
      dataset,
      recorded_date,
      response_id,
      participant_id,
      response_status,
      progress,
      finished,
      consent
    )
})

View(submission_review)

submission_review |>
  arrange(dataset, recorded_date) |>
  View()


# Remove survey preview submissions

labels_no_preview <- map(labels_data, ~
                           filter(.x, response_status != "Survey Preview" |
                                    is.na(response_status))
)

values_no_preview <- imap(values_data, function(df, name) {
  
  labels_name <- str_replace(name, "_Values$", "_Labels")
  
  df |>
    semi_join(
      labels_no_preview[[labels_name]] |>
        select(response_id),
      by = "response_id"
    )
})

# Check number of preview submissions removed
map_int(labels_data, nrow) - map_int(labels_no_preview, nrow)

# Retain consenting participants only

labels_consented <- map(labels_no_preview, ~
                          filter(.x, consent == "Yes")
)

values_consented <- imap(values_no_preview, function(df, name) {
  
  labels_name <- str_replace(name, "_Values$", "_Labels")
  
  df |>
    semi_join(
      labels_consented[[labels_name]] |>
        select(response_id),
      by = "response_id"
    )
})

# Check number of submissions excluded
map_int(labels_no_preview, nrow) -
  map_int(labels_consented, nrow)

# Check completion status

map(labels_consented, ~ count(.x, finished, progress))

View(
  labels_consented$Intro_Pre_Labels |>
    filter(finished == "FALSE")
)

View(
  labels_consented$Intro_Post_Labels |>
    filter(finished == "FALSE")
)

# Remove incomplete submissions

labels_complete <- map(labels_consented, ~
                         filter(.x, finished == "TRUE", progress == "100")
)

values_complete <- imap(values_consented, function(df, name) {
  
  labels_name <- str_replace(name, "_Values$", "_Labels")
  
  df |>
    semi_join(
      labels_complete[[labels_name]] |>
        select(response_id),
      by = "response_id"
    )
})

# Verify number of submissions excluded
map_int(labels_consented, nrow) -
  map_int(labels_complete, nrow)

# Check remaining sample sizes
map_int(labels_complete, nrow)

id_check <- imap_dfr(labels_complete, function(df, name) {
  
  id <- str_trim(df$participant_id)
  valid <- !is.na(id) & !id %in% c("", "-99")
  
  tibble(
    dataset = name,
    submissions = nrow(df),
    missing_ids = sum(!valid),
    unique_ids = n_distinct(id[valid]),
    duplicate_ids = sum(duplicated(id[valid]))
  )
})

id_check

match_check <- tibble(
  course = c("COS", "COS", "Intro", "Intro"),
  type = c("Survey", "Assessment", "Survey", "Assessment"),
  
  pre = list(
    labels_complete$COS_Pre_Labels$participant_id,
    labels_complete$COS_Pre_Assign_Labels$participant_id,
    labels_complete$Intro_Pre_Labels$participant_id,
    labels_complete$Intro_Pre_Assign_Labels$participant_id
  ),
  
  post = list(
    labels_complete$COS_Post_Labels$participant_id,
    labels_complete$COS_Post_Assign_Labels$participant_id,
    labels_complete$Intro_Post_Labels$participant_id,
    labels_complete$Intro_Post_Assign_Labels$participant_id
  )
) |>
  mutate(
    n_pre = map_int(pre, length),
    n_post = map_int(post, length),
    n_matched = map2_int(pre, post, ~
                           length(intersect(str_trim(.x), str_trim(.y)))
    ),
    pre_only = n_pre - n_matched,
    post_only = n_post - n_matched
  ) |>
  select(-pre, -post)

match_check

potential_matches <- pmap_dfr(
  expand_grid(
    course = c("COS", "Intro"),
    type = c("Survey", "Assessment")
  ),
  function(course, type) {
    
    suffix <- if (type == "Assessment") "_Assign_Labels" else "_Labels"
    
    pre <- str_trim(labels_complete[[
      paste0(course, "_Pre", suffix)
    ]]$participant_id)
    
    post <- str_trim(labels_complete[[
      paste0(course, "_Post", suffix)
    ]]$participant_id)
    
    crossing(
      pre_id = setdiff(pre, post),
      post_id = setdiff(post, pre)
    ) |>
      mutate(
        course = course,
        type = type,
        edit_distance = map2_int(
          pre_id, post_id,
          ~ as.integer(adist(.x, .y))
        )
      ) |>
      filter(edit_distance == 1)
  }
)

View(potential_matches)

# Document accepted identifier corrections

id_corrections <- potential_matches |>
  mutate(
    dataset = paste0(
      course, "_Post",
      if_else(type == "Assessment", "_Assign", "")
    ),
    reason = "Probable identifier entry error"
  )

# Confirm the four proposed corrections
# One COS participant appears in two datasets
stopifnot(nrow(id_corrections) == 4)

apply_id_corrections <- function(data) {
  
  imap(data, function(df, name) {
    
    dataset_name <- str_remove(name, "_(Labels|Values)$")
    
    key <- id_corrections |>
      filter(dataset == dataset_name)
    
    id <- str_trim(df$participant_id)
    
    stopifnot(all(key$post_id %in% id))
    
    corrected_id <- coalesce(
      key$pre_id[match(id, key$post_id)],
      id
    )
    
    stopifnot(!anyDuplicated(corrected_id))
    
    df |>
      mutate(
        participant_id_original = participant_id,
        participant_id = corrected_id
      )
  })
}

labels_final <- apply_id_corrections(labels_complete)
values_final <- apply_id_corrections(values_complete)

match_check_final <- match_check |>
  mutate(
    n_matched = map2_int(course, type, function(course, type) {
      
      suffix <- if (type == "Assessment") "_Assign_Labels" else "_Labels"
      
      pre <- labels_final[[
        paste0(course, "_Pre", suffix)
      ]]$participant_id
      
      post <- labels_final[[
        paste0(course, "_Post", suffix)
      ]]$participant_id
      
      length(intersect(pre, post))
    }),
    pre_only = n_pre - n_matched,
    post_only = n_post - n_matched
  )

match_check_final

# Convert confidence responses to numeric values

clean_confidence <- function(x) {
  
  x <- str_trim(x)
  x[x %in% c("", "-99")] <- NA_character_
  
  y <- suppressWarnings(as.numeric(x))
  
  stopifnot(all(is.na(x) | !is.na(y)))
  stopifnot(all(is.na(y) | between(y, 0, 100)))
  
  y
}

# Match pre- and post-course confidence responses

paired_confidence <- map_dfr(c("COS", "Intro"), function(course) {
  
  pre <- values_final[[paste0(course, "_Pre_Values")]] |>
    select(participant_id, starts_with("confidence_")) |>
    pivot_longer(
      -participant_id,
      names_to = "skill",
      values_to = "pre"
    ) |>
    mutate(pre = clean_confidence(pre))
  
  post <- values_final[[paste0(course, "_Post_Values")]] |>
    select(participant_id, starts_with("confidence_")) |>
    pivot_longer(
      -participant_id,
      names_to = "skill",
      values_to = "post"
    ) |>
    mutate(post = clean_confidence(post))
  
  inner_join(pre, post, by = c("participant_id", "skill")) |>
    mutate(
      course = course,
      change = post - pre
    )
})

confidence_summary <- paired_confidence |>
  filter(!is.na(pre), !is.na(post)) |>
  group_by(course, skill) |>
  summarise(
    n_pairs = n(),
    median_pre = median(pre),
    median_post = median(post),
    median_change = median(change),
    min_change = min(change),
    max_change = max(change),
    n_improved = sum(change > 0),
    n_unchanged = sum(change == 0),
    n_decreased = sum(change < 0),
    .groups = "drop"
  )

View(confidence_summary)

improvement_summary <- values_final[
  str_ends(names(values_final), "_Post_Values")
] |>
  imap_dfr(function(df, name) {
    
    df |>
      select(starts_with("perceived_improvement_")) |>
      pivot_longer(
        everything(),
        names_to = "skill",
        values_to = "improvement"
      ) |>
      mutate(
        course = str_extract(name, "^[^_]+"),
        improvement = clean_confidence(improvement)
      )
  }) |>
  filter(!is.na(improvement)) |>
  group_by(course, skill) |>
  summarise(
    n = n(),
    median_improvement = median(improvement),
    min_improvement = min(improvement),
    max_improvement = max(improvement),
    .groups = "drop"
  )

View(improvement_summary)

clean_checkbox <- function(x) {
  
  x <- str_trim(x)
  x[x %in% c("", "-99")] <- NA_character_
  
  y <- suppressWarnings(as.numeric(x))
  
  stopifnot(all(is.na(x) | !is.na(y)))
  stopifnot(all(is.na(y) | (y >= 0 & y == floor(y))))
  
  case_when(
    y > 0 ~ 1L,
    y == 0 ~ 0L,
    TRUE ~ NA_integer_
  )
}

checkbox_data <- imap_dfr(values_final, function(df, name) {
  
  cols <- names(df)[
    str_detect(
      names(df),
      "^(desired_skill_|learned_skill_|strategy_)"
    )
  ]
  
  if (length(cols) == 0) return(NULL)
  
  df |>
    select(participant_id, all_of(cols)) |>
    pivot_longer(
      -participant_id,
      names_to = "variable",
      values_to = "selected"
    ) |>
    mutate(
      course = str_extract(name, "^[^_]+"),
      timepoint = str_extract(name, "Pre|Post"),
      measure = str_extract(
        variable,
        "^(desired_skill|learned_skill|strategy)"
      ),
      item = str_remove(
        variable,
        "^(desired_skill|learned_skill|strategy)_"
      ),
      selected = clean_checkbox(selected)
    )
})

checkbox_data <- checkbox_data |>
  group_by(course, timepoint, measure, participant_id) |>
  mutate(
    selected = if (any(selected == 1, na.rm = TRUE)) {
      selected
    } else {
      NA_integer_
    }
  ) |>
  ungroup()

checkbox_summary <- checkbox_data |>
  group_by(course, timepoint, measure, item) |>
  summarise(
    n_answered = sum(!is.na(selected)),
    n_selected = sum(selected == 1, na.rm = TRUE),
    percent_selected = if_else(
      n_answered > 0,
      100 * n_selected / n_answered,
      NA_real_
    ),
    .groups = "drop"
  )

View(checkbox_summary)

strategy_summary <- checkbox_data |>
  filter(measure == "strategy") |>
  select(course, participant_id, timepoint, item, selected) |>
  pivot_wider(
    names_from = timepoint,
    values_from = selected
  ) |>
  filter(!is.na(Pre), !is.na(Post)) |>
  group_by(course, item) |>
  summarise(
    n_pairs = n(),
    n_pre = sum(Pre == 1),
    n_post = sum(Post == 1),
    n_started = sum(Pre == 0 & Post == 1),
    n_stopped = sum(Pre == 1 & Post == 0),
    n_both = sum(Pre == 1 & Post == 1),
    n_neither = sum(Pre == 0 & Post == 0),
    .groups = "drop"
  )

View(strategy_summary)

background_summary <- labels_final[
  str_ends(names(labels_final), "_Pre_Labels")
] |>
  imap_dfr(function(df, name) {
    
    df |>
      select(enrolment_reason, employment_status) |>
      pivot_longer(
        everything(),
        names_to = "question",
        values_to = "response"
      ) |>
      mutate(course = str_extract(name, "^[^_]+"))
  }) |>
  filter(!is.na(response), !response %in% c("", "-99")) |>
  count(course, question, response) |>
  group_by(course, question) |>
  mutate(
    percent = 100 * n / sum(n)
  ) |>
  ungroup()

View(background_summary)


#####DRAFTING INITIAL RESULTS TEXT#####

# Participant background and motivations
View(background_summary)

motivation_summary <- background_summary |>
  filter(question == "enrolment_reason") |>
  arrange(course, desc(n))

View(motivation_summary)

# Most desired and most frequently reported learned skills
top_skills <- checkbox_summary |>
  filter(measure %in% c("desired_skill", "learned_skill"),
         n_selected > 0) |>
  group_by(course, measure) |>
  slice_max(percent_selected, n = 3, with_ties = TRUE) |>
  ungroup()

View(top_skills)

# Top three increases in confidence for each course
top_confidence <- confidence_summary |>
  group_by(course) |>
  slice_max(median_change, n = 3, with_ties = TRUE) |>
  ungroup()

View(top_confidence)

# Top three self-reported improvements for each course
top_improvement <- improvement_summary |>
  group_by(course) |>
  slice_max(median_improvement, n = 3, with_ties = TRUE) |>
  ungroup()

View(top_improvement)

confidence_summary |>
  group_by(course) |>
  summarise(
    skills_increased = sum(median_change > 0),
    skills_unchanged = sum(median_change == 0),
    skills_decreased = sum(median_change < 0)
  )

confidence_summary |>
  filter(course == "Intro", median_change == 0) |>
  select(skill, median_pre, median_post)
