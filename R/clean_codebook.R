# Load necessary libraries
library(tidyverse)

# TODO separate into elementary and secondary files

# Set the path to the uploaded file
elem_file_path <- "data/Codebook_CHKS_2425_ElementaryData_SolanoCOE_060925.log"
sec_file_path <- "data/Codebook_CHKS_2425_SecondaryData_SolanoCOE_060725.log"

# Read the file into a tibble
elem_log_lines <- readLines(elem_file_path) %>%
  tibble(line = .) %>%
  mutate(student = "Elementary")
sec_log_lines <- readLines(sec_file_path) %>%
  tibble(line = .) %>%
  mutate(student = "Secondary")

log_lines <-
  bind_rows(elem_log_lines, sec_log_lines)

# Detect lines with only dashes
dash_lines <- which(str_detect(log_lines$line, "^\\-+$"))

# Function to parse a single question block
parse_question_block <- function(start, end) {
  block <- log_lines$line[start:end]
  student <- log_lines$student[start]
  variable_name <- str_extract(block[2], "^[a-zA-Z_]+\\d*[a-zA-Z_]*")
  question_text <- str_trim(str_replace(block[2], "^[a-zA-Z]+\\d+\\s+", ""))
  question_text <- str_remove(question_text, "^[^.]*\\.")
  question_text <- str_trim(question_text)

  tibble(
    student = student,
    variable_name = variable_name,
    question_text = question_text
  )
}

# Apply the function to all question blocks and combine into a tibble
questions_df <- map2_dfr(
  dash_lines[-length(dash_lines)],
  dash_lines[-1],
  parse_question_block
)

chks_questions <-
  questions_df %>%
  drop_na() %>%
  mutate(
    prefix = str_extract(variable_name, "[A-z]+"),
    module = case_match(
      prefix,
      c("ele", "a") ~ "Core",
      "ecw" ~ "Mental Health Supports",
      c("edasm", "dasm") ~ "District Afterschool Module",
      c("egs", "gs") ~ "Gang Risk Awareness",
      "ehe" ~ "Supplemental Health",
      "ese" ~ "Social Emotional Health Module",
      c("esm", "sm") ~ "Military-Connected School",
      "etup" ~ "TUPE",
      "ma" ~ "Core - Middle School Questionnaire",
      "bh" ~ "Behavioral Health (Social Emotional Health) Module",
      "c" ~ "Alcohol & Other Drugs Module",
      "cs" ~ "Community Schools Module",
      "ctag" ~ "Closing the Achievement Gap Module",
      "d" ~ "Tobacco Module",
      "dfc" ~ "Drug-Free Communities Module",
      "e" ~ "Physical Health & Nutrition Module",
      "gh" ~ "Gender Identity & Sexual Orientation-Based Harassment Module",
      "r" ~ "Resilience & Youth Development Module",
      "sb" ~ "Sexual Behavior",
      "sc" ~ "School Climate Module",
      "sel" ~ "Social-Emotional Learning and Health",
      "v" ~ "Safety & Violence",
      "bhc" ~ "Community Health Module",
      "sola" ~ "Solano County Custom Module",
      .default = NA
    )
  )

# Save the tibble to a CSV file
write_csv(chks_questions, "data/chks_codes.csv")
