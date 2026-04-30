# ==============================================================================
# Script: 00_process_chks_data.R
# Purpose: Ingest raw CHKS files, rename variables to readable snake_case, 
#          apply standard CDE pipeline rules, and save as parquet pins.
# ==============================================================================

library(tidyverse)
library(janitor)
library(pins)
library(arrow)
library(stringr)
library(here)

# 1. Initialize Pins Board
# Assuming your pins are stored in "data/pins". Adjust this path as necessary!
board <- board_folder(here("data/pins"), versioned = TRUE) 

# 2. Define the exact Renaming Dictionary based on the GenAI translation
chks_rename_dict <- c(
  # --- Core Metadata & Demographics ---
  survey_year = "schlyear",
  cds = "cdscode",
  county_district_id = "cntydistid",
  district_name = "district",
  county_code = "cntyid",
  county_name = "county",
  school_type = "soctype",
  non_traditional_school = "nt",
  grade_level = "grade",
  school_code = "schlid",
  survey_admin_year = "surveyyear",
  survey_admin_month = "surveymonth",
  
  # --- Elementary Questions (ele prefix) ---
  q_school_schedule = "ele1",
  q_gender = "ele2",
  q_grade = "ele3",
  q_race_ethnicity = "ele4",
  q_race_ai_an = "ele4a",
  q_race_asian = "ele4b",
  q_race_black = "ele4c",
  q_race_hispanic = "ele4d",
  q_race_nh_pi = "ele4e",
  q_race_white = "ele4f",
  q_race_other = "ele4g",
  q_eat_breakfast = "ele5",
  q_afterschool_days = "ele6",
  q_bedtime = "ele7",
  q_miss_school_days = "ele8",
  q_online_class_days = "ele9",
  q_learning_hours = "ele10",
  q_online_participation_days = "ele11",
  q_miss_remote_learning = "ele12",
  q_bored_remote = "ele13",
  q_adults_provide_interesting_activities = "ele14",
  q_feel_close_people_school = "ele15",
  q_feel_close_people_from_school = "ele16",
  q_happy_at_school = "ele17",
  q_happy_with_school = "ele18",
  q_part_of_school = "ele19",
  q_students_motivated = "ele20",
  q_students_from_school_motivated = "ele21",
  q_teachers_treat_fairly_school = "ele22",
  q_teachers_treat_fairly = "ele23",
  q_school_clean = "ele24",
  q_adults_check_on_you = "ele25",
  q_help_decide_activities = "ele26",
  q_help_decide_activities_remote = "ele27",
  q_adults_care_about_you = "ele28",
  q_adults_praise_you = "ele29",
  q_adults_ask_ideas = "ele30",
  q_adults_solve_problems = "ele31",
  q_interesting_activities_school = "ele32",
  q_interesting_activities_remote = "ele33",
  q_help_decide_class_rules = "ele34",
  q_help_decide_class_rules_remote = "ele35",
  q_teachers_ask_what_to_learn = "ele36",
  q_schoolwork_performance = "ele37",
  q_adults_listen = "ele38",
  q_adults_believe_success = "ele39",
  q_helpful_at_school = "ele40",
  q_helpful_remote = "ele41",
  q_adults_get_to_know_you = "ele42",
  q_adults_want_best = "ele43",
  q_rules_fair = "ele44",
  q_adults_respect_students = "ele45",
  q_students_treated_fairly_break_rules = "ele46",
  q_students_well_behaved = "ele47",
  q_students_from_school_well_behaved = "ele48",
  q_students_know_rules = "ele49",
  q_school_helps_resolve_conflicts = "ele50",
  q_school_teaches_empathy = "ele51",
  q_school_teaches_responsibility = "ele52",
  q_school_teaches_caring = "ele53",
  q_adults_stop_bullying = "ele54",
  q_teacher_helps_bullied = "ele55",
  q_students_stop_bullying = "ele56",
  q_students_from_school_stop_bullying = "ele57",
  q_bored_at_school = "ele58",
  q_finish_assignments = "ele59",
  q_try_harder_bad_grade = "ele60",
  q_keep_working_until_right = "ele61",
  q_keep_working_when_hard = "ele62",
  q_follow_class_rules = "ele63",
  q_follow_playground_rules = "ele64",
  q_listen_to_teacher = "ele65",
  q_nice_to_students = "ele66",
  q_spread_rumors = "ele67",
  q_hit_or_push = "ele68",
  q_rumors_about_you = "ele69",
  q_rumors_about_you_remote = "ele70",
  q_bring_weapon = "ele71",
  q_call_bad_names = "ele72",
  q_call_bad_names_remote = "ele73",
  q_see_weapon = "ele74",
  q_feel_safe_school = "ele75",
  q_feel_safe_commute = "ele76",
  q_teased_body = "ele77",
  q_teased_body_remote = "ele78",
  q_feel_happy = "ele79",
  q_feel_sad = "ele80",
  q_smoke_cigarette = "ele81",
  q_vape = "ele82",
  q_drink_alcohol = "ele83",
  q_sniff_high = "ele84",
  q_marijuana = "ele85",
  q_think_smoking_bad = "ele86",
  q_think_vaping_bad = "ele87",
  q_think_alcohol_bad = "ele88",
  q_think_marijuana_bad = "ele89",
  q_home_adults_care_schoolwork = "ele90",
  q_home_adults_believe_success = "ele91",
  q_home_adults_want_best = "ele92",
  q_home_adults_ask_homework = "ele93",
  q_home_adults_check_homework = "ele94",
  q_home_adults_ask_schoolwork = "ele95",
  q_home_adults_check_schoolwork = "ele96",
  q_home_adults_ask_about_school = "ele97",
  q_home_adults_ask_about_grades = "ele98",
  
  # --- Secondary Questions (a prefix) ---
  q_school_schedule_sec = "a1",
  q_grade_sec = "a2",
  q_gender_sec = "a3",
  q_transgender_sec = "a4",
  q_describe_you = "a5",
  q_race_ethnicity_sec = "a6",
  q_race_ai_an_sec = "a6a",
  q_race_asian_sec = "a6b",
  q_race_black_sec = "a6c",
  q_race_hispanic_sec = "a6d",
  q_race_nh_pi_sec = "a6e",
  q_race_white_sec = "a6f",
  q_race_other_sec = "a6g",
  q_asian_group = "a7",
  q_asian_indian = "a7b",
  q_asian_chinese = "a7d",
  q_asian_filipino = "a7e",
  q_hispanic_group = "a8",
  q_hispanic_mexican = "a8g",
  q_living_situation = "a9",
  q_parent_education = "a10",
  q_parent_military = "a11",
  q_home_language = "a12",
  q_english_learner = "a13",
  q_iep_special_ed = "a15",
  q_bedtime_sec = "a16",
  q_eat_breakfast_sec = "a17",
  q_miss_school_days_sec = "a18",
  q_afterschool_days_sec = "a19",
  q_grades_received = "a24",
  q_miss_school_reason = "a25",
  q_feel_close_people_school_sec = "a27",
  q_happy_at_school_sec = "a29",
  q_part_of_school_sec = "a31",
  q_feel_safe_school_sec = "a34",
  q_school_clean_sec = "a35",
  q_caring_adult_school_sec = "a47",
  
  # --- Mental Health Module (ecw) ---
  q_stressed_past_month = "ecw1",
  q_lonely_past_month = "ecw2",
  q_know_who_to_ask_for_help = "ecw3",
  q_can_talk_to_adult_at_school = "ecw4",
  q_students_would_help = "ecw5",
  q_talk_to_teacher = "ecw8a",
  q_talk_to_parent = "ecw8b",
  q_get_help_counselor = "ecw8c",
  q_talk_to_friends = "ecw8d",
  q_want_counselor = "ecw9",
  q_get_counselor = "ecw10",
  q_adult_referral = "ecw12",
  
  # --- After-School Module (edasm & egs) ---
  q_afterschool_where_go = "edasm1",
  q_afterschool_homework = "edasm2a",
  q_afterschool_sports = "edasm2c",
  q_afterschool_safe = "edasm3d",
  q_gangs_in_school_neighborhood = "egs13",
  q_friends_in_gang = "egs14",
  
  # --- Physical Health & Nutrition (ehe) ---
  q_weight_perception = "ehe1",
  q_exercise_days = "ehe3",
  q_tv_games_time = "ehe6",
  
  # --- Social Emotional (ese) ---
  q_work_well_with_different_students = "ese1",
  q_understand_feelings = "ese3",
  q_feel_bad_for_others = "ese4",
  q_thankful_for_school = "ese6",
  q_excited_to_learn = "ese15",
  q_feel_lonely = "ese33",
  q_feel_unhappy = "ese34",
  q_worry_a_lot = "ese36",
  
  # --- TUPE/Drugs (etup) ---
  q_smoked_30_days = "etup1",
  q_vaped_30_days = "etup2",
  q_friends_smoke = "etup5",
  q_friends_vape = "etup6",
  q_seen_vaping_school = "etup8",
  q_easy_to_get_vape = "etup14",
  
  # --- Meta Aggregations ---
  term = "term",
  pre_post_survey = "prepost",
  private_school = "privateschl",
  academic_motivation_most_time = "acadmotiv_malltime",
  fairness_most_time = "fairness_malltime",
  sel_supports_most_time = "selsprt_malltime",
  antibully_climate_most_time = "antibully_malltime",
  positive_behavior_most_time = "postibeh_malltime",
  parent_involvement_most_time = "prntinvolv_malltime",
  violence_victimization_any = "victimiz_anytime",
  violence_victimization_none = "lowvictimiz_none",
  sehm_life_satisfaction = "eselsatisfact_sat",
  core_in_school = "core_inschool",
  module_core = "core",
  module_emotional_strengths = "module_emot",
  module_health = "module_health",
  module_after_school = "module_dasm",
  module_mental_health_supports = "module_mhsup"
)

# 3. Main Data Processing Function
process_chks_files <- function(file_paths) {
  
  map_dfr(file_paths, function(path) {
    
    # Let the user know which file is currently being processed
    message(paste("Processing:", basename(path)))
    
    # Read raw data (guess_max increased to handle large datasets properly)
    raw_df <- read_csv(path, guess_max = 50000, show_col_types = FALSE)
    
    clean_df <- raw_df |>
      # 3a. Use any_of() so the script doesn't break if an elementary file 
      # is missing secondary questions, and vice-versa
      rename(any_of(chks_rename_dict)) |>
      
      # 3b. Catch-all: Anything not in the dictionary is still forced into snake_case
      clean_names() |> 
      
      # 3c. Apply your specific CDE Pipeline Data Typing rules
      mutate(
        across(any_of(c("cds", "county_code", "district_code", "school_code")), as.character),
        across(any_of(c("county_name", "district_name", "school_name")), str_to_title)
      )
      
    # 3d. CDE Pipeline Rule: Bi-directional CDS Construction
    # If standard CDE breakdown exists but 'cds' is missing:
    if(all(c("county_code", "district_code", "school_code") %in% names(clean_df)) && 
       !"cds" %in% names(clean_df)) {
       
       clean_df <- clean_df |>
         mutate(cds = paste0(
           str_pad(county_code, 2, pad="0"), 
           str_pad(district_code, 5, pad="0"), 
           str_pad(school_code, 7, pad="0")
         ))
    }
    
    # If 'cds' exists but sub-codes are missing:
    if("cds" %in% names(clean_df)) {
       clean_df <- clean_df |>
         mutate(
           county_code = str_sub(cds, 1, 2),
           district_code = str_sub(cds, 3, 7),
           school_code = str_sub(cds, 8, 14)
         )
    }

    clean_df <- clean_df |> 
      mutate(survey_year = str_replace(survey_year, "\\.20", "-"))
    
    return(clean_df)
  })
}

# 4. Find all CHKS raw data CSV files in the data directory
chks_csv_files <- list.files("data/", pattern = "CHKS_.*\\.csv$", full.names = TRUE)

# Ensure files were found
if(length(chks_csv_files) == 0) {
  stop("No CHKS data files found. Check your 'data/' folder path.")
}

# 5. Process and bind all the files together
chks_clean_data <- process_chks_files(chks_csv_files)

# 6. Save the final standardized dataset as a Parquet Pin
# This drops it into the local data lake for your downstream Quarto reports
pin_write(
  board, 
  chks_clean_data, 
  name = "solano_chks_clean", 
  type = "parquet", 
  description = "Combined and standardized Solano County CHKS responses with readable column names."
)

message("Success! Clean CHKS data has been pinned as solano_chks_clean.parquet")