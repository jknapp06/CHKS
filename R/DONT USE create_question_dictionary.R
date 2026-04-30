library(readr)
library(dplyr)
library(stringr)
library(purrr)

# 1. Find all codebook logs
codebook_files <- list.files(path = "data/", pattern = "Codebook_CHKS_.*\\.log$", full.names = TRUE)

# 2. Extract variables, descriptions, year, and level from all files
raw_dict <- map_df(codebook_files, function(file_path) {
  
  # Extract metadata from filename (e.g., "2324" and "Secondary")
  file_name <- basename(file_path)
  year_tag <- str_extract(file_name, "\\d{4}")
  level_tag <- if_else(str_detect(file_name, "Elementary"), "Elementary", "Secondary")
  
  codebook_lines <- read_lines(file_path)
  dash_indices <- which(str_detect(codebook_lines, "^\\-+$"))
  var_line_indices <- dash_indices[which(diff(dash_indices) == 2)] + 1
  var_lines <- codebook_lines[var_line_indices]
  
  tibble(raw_text = var_lines) |> 
    mutate(
      old_var = str_extract(raw_text, "^[A-Za-z0-9_]+"),
      description = str_remove(raw_text, "^[A-Za-z0-9_]+\\s+"),
      description = str_remove(description, "^[A-Za-z0-9_]+\\.\\s*"),
      description = str_trim(description),
      survey_year = year_tag,
      school_level = level_tag
    ) |> 
    filter(!is.na(old_var), old_var != "")
})

# 3. Clean up to a unique list of year-var-description mappings
# We add an empty column for GenAI to fill in
chks_raw_dict <- raw_dict |> 
  distinct(survey_year, school_level, old_var, description) |> 
  mutate(clean_name = "") |> 
  arrange(survey_year, school_level, old_var)

# 4. Save to CSV
write_csv(chks_raw_dict, "data/chks_raw_dictionary.csv")
message("Saved chks_raw_dictionary.csv. Upload this to GenAI!")