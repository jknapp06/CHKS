library(tidyverse)

# "All students",
# "American Indian or Alaska Native",
# "Asian",
# "Black/African American",
# "Filipino",
# "Hispanic",
# "Pacific Islander",
# "White",
# "Multiple Races/Two or more",
# "Socioeconomically Disadvantaged",
# "Homeless Youth",
# "Students with Disabilities",
# "Foster Youth",
# "English Learner",
# "Long-Term English Learner",
# "English Learners Only",
# "RFEPs Only",
# "English Only"

chks_codes <- read_csv("data/chks_codes.csv")
elem_chks <- read_csv("data/CHKS_2324_ElementaryData_SolanoCounty_062424.csv") %>% 
  mutate(student = "Elementary") %>% 
  filter(county == "Solano")
sec_chks <- read_csv("data/CHKS_2324_SecondaryData_SolanoCounty_062224.csv") %>% 
  mutate(student = "Secondary") %>% 
  filter(county == "Solano")
chks <- bind_rows(elem_chks, sec_chks)
info <- read_csv("data/solano_info.csv")

cds <- 
  info %>% 
  filter((District == params$lea & School == "No Data")|
           School == params$lea) %>% 
  pull(cdscode) %>% 
  nth(1)

filtered_chks <- 
  chks %>% 
  filter(district == params$lea |
           cdscode == cds) %>% 
  mutate(grade = fct_relevel(as_factor(grade), "4", "5", "6", "7", 
                             "9", "10", "11", "12", "13"))

grade_colors <- list(
  "4" = "cornflowerblue",
  "5" = "darkslateblue",
  "6" = "darkorchid",
  "7" = "palevioletred",
  "9" = "lightcoral",
  "10" = "indianred",
  "11" = "tomato",
  "12" = "firebrick",
  "13" = "darkred"
)

chks_groups <- 
  filtered_chks %>% 
  mutate(gender = case_when(
    ele2 == 1 | a3 == 2 ~ "female",
    ele2 == 2 | a3 == 1 ~ "male",
    a3 == 3 ~ "nonbinary",
    a3 == 4 ~ "something else",
    .default = "Gender not disclosed"),
    native = ele4a == 1,
    asian = ele4b == 1 | a6b == 1,
    black = ele4c == 1 | a6c == 1,
    filipino = ele4c == 1 | a7e == 1,
    hispanic = ele4d == 1 | a6d == 1,
    pacific_islander = ele4e == 1 | a7k == 1,
    white = ele4f == 1 | a6f == 1,
    multiple_races = sum(native, asian, black,
                         filipino, hispanic,
                         pacific_islander, white, na.rm = T) > 1,
    eng_learner = a13 != 1,
    foster = a9 == 5,
    homeless = a9 != 1 & a9 != 5,
    disabilities = if_else(a15 == 2, "Students with Disabilities", "Not identified with disabilities"),
    ethnicity = case_when(
      native ~ "American Indian or Alaska Native",
      asian ~ "Asian",
      black ~ "Black/African American",
      filipino ~ "Filipino",
      hispanic ~ "Hispanic",
      pacific_islander ~ "Pacific Islander",
      white ~ "White",
      .default = "Race/Ethnicity Not disclosed"))

calculate_group_avg_percentages <- function(data, variable) {
  variable <- enquo(variable)
  
  # Ensure data has no missing values for the variable
  filtered_data <- data %>%
    drop_na(!!variable)
  
  # All students
  avg_response <- filtered_data %>%
    summarise(response = mean(!!variable, na.rm = TRUE)) %>%
    mutate(group = "All students")
  
  # Ethnicity groups
  eth_response <- filtered_data %>%
    group_by(ethnicity) %>%
    summarise(response = mean(!!variable, na.rm = TRUE)) %>%
    mutate(group = ethnicity)
  
  # Foster Youth
  foster_response <- filtered_data %>%
    group_by(foster) %>%
    summarise(response = mean(!!variable, na.rm = TRUE)) %>%
    mutate(group = if_else(foster == TRUE, "Foster Youth", "Not foster")) %>%
    select(-foster) %>%
    drop_na(group)
  
  # Homeless Youth
  homeless_response <- filtered_data %>%
    group_by(homeless) %>%
    summarise(response = mean(!!variable, na.rm = TRUE)) %>%
    mutate(group = if_else(homeless == TRUE, "Homeless Youth", "Not homeless")) %>%
    select(-homeless) %>%
    drop_na(group)
  
  # English Learners
  eng_learner_response <- filtered_data %>%
    group_by(eng_learner) %>%
    summarise(response = mean(!!variable, na.rm = TRUE)) %>%
    mutate(group = if_else(eng_learner == TRUE, "English Learner", "Not English learner")) %>%
    select(-eng_learner) %>%
    drop_na(group)
  
  # Students with Disabilities
  disability_response <- filtered_data %>%
    group_by(disabilities) %>%
    summarise(response = mean(!!variable, na.rm = TRUE)) %>%
    rename(group = disabilities) %>%
    drop_na(group)
  
  # Combine all groups
  combined_groups <- bind_rows(avg_response, eth_response, foster_response, homeless_response, eng_learner_response, disability_response)
  
  # Filter to keep relevant groups
  combined_groups %>%
    mutate(student_group_long = coalesce(group, ethnicity)) %>%
    select(student_group_long, response) %>%
    pivot_longer(cols = "response", names_to = "indicator", values_to = "currstatus") %>%
    filter(student_group_long %in% c("All students",
                                     "American Indian or Alaska Native",
                                     "Asian",
                                     "Black/African American",
                                     "Filipino",
                                     "Hispanic",
                                     "Pacific Islander",
                                     "White",
                                     "Multiple Races/Two or more",
                                     "Socioeconomically Disadvantaged",
                                     "Homeless Youth",
                                     "Students with Disabilities",
                                     "Foster Youth",
                                     "English Learner",
                                     "Long-Term English Learner")) %>%
    mutate(student_group_wrapped = str_wrap(student_group_long, width = 17),
           color = as_factor(0),
           currstatus = currstatus)
}

calculate_high_response_percentages <- function(data, variable) {
  variable <- enquo(variable)
  
  # Ensure data has no missing values for the variable
  filtered_data <- data %>%
    drop_na(!!variable)
  
  # Function to calculate % of 4s and 5s
  calc_percent_high <- function(df, group_var) {
    df %>%
      group_by(across(all_of(group_var))) %>%
      summarise(
        response = sum(!!variable %in% c(4, 5)) / n(),
        .groups = "drop"
      ) %>%
      mutate(group = as.character(!!sym(group_var))) %>%
      drop_na(group)
  }
  
  # Compute for all students
  avg_response <- filtered_data %>%
    summarise(response = sum(!!variable %in% c(4, 5)) / n()) %>%
    mutate(group = "All students")
  
  # Compute for defined student groups
  groups_to_check <- c("ethnicity", "foster", "homeless", "eng_learner", "disabilities")
  group_responses <- map_dfr(groups_to_check, ~ calc_percent_high(filtered_data, .x))
  
  # Relabel certain groups
  group_labels <- c(
    "foster" = "Foster Youth",
    "homeless" = "Homeless Youth",
    "eng_learner" = "English Learner",
    "disabilities" = "Students with Disabilities"
  )
  
  group_responses <- group_responses %>%
    mutate(group = recode(group, !!!group_labels))
  
  # Combine and format
  bind_rows(avg_response, group_responses) %>%
    mutate(student_group_long = coalesce(group, ethnicity)) %>%
    select(student_group_long, response) %>%
    pivot_longer(cols = "response", names_to = "indicator", values_to = "currstatus") %>%
    filter(student_group_long %in% c("All students",
                                     "American Indian or Alaska Native",
                                     "Asian",
                                     "Black/African American",
                                     "Filipino",
                                     "Hispanic",
                                     "Pacific Islander",
                                     "White",
                                     "Multiple Races/Two or more",
                                     "Socioeconomically Disadvantaged",
                                     "Homeless Youth",
                                     "Students with Disabilities",
                                     "Foster Youth",
                                     "English Learner",
                                     "Long-Term English Learner")) %>%
    mutate(student_group_wrapped = str_wrap(student_group_long, width = 17),
           color = as_factor(0),
           currstatus = currstatus)
}

connect_percentages <- calculate_group_avg_percentages(chks_groups, connect_agree)
caring_percentages <- calculate_high_response_percentages(chks_groups, a47)