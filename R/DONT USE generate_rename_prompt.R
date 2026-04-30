library(readr)
library(dplyr)
library(stringr)
library(purrr) 

# 1. Find ALL .log files in your data folder
codebook_files <- list.files(path = "data/", pattern = "\\.log$", full.names = TRUE)

# 2 & 3. Read and extract from ALL files at once
dictionary <- map_df(codebook_files, function(file_path) {
  
  codebook_lines <- read_lines(file_path)
  
  # Find all lines that consist entirely of dashes
  dash_indices <- which(str_detect(codebook_lines, "^\\-+$"))
  
  # Extract the target lines between dashes
  var_line_indices <- dash_indices[which(diff(dash_indices) == 2)] + 1
  var_lines <- codebook_lines[var_line_indices]
  
  # Build a temporary tibble for this specific file
  tibble(raw_text = var_lines)
}) |> 
  
  # 4. Clean up the variable names and descriptions
  mutate(
    old_var = str_extract(raw_text, "^[A-Za-z0-9_]+"),
    description = str_remove(raw_text, "^[A-Za-z0-9_]+\\s+"),
    description = str_remove(description, "^[A-Za-z0-9_]+\\.\\s*"),
    description = str_trim(description)
  ) |> 
  filter(!is.na(old_var), old_var != "") |> 
  distinct(old_var, .keep_all = TRUE) 

# 5. WRITE THE GENAI PROMPT TO A FILE
output_file <- "chks_renaming_prompt.txt"

prompt_header <- "
I am cleaning a California Healthy Kids Survey (CHKS) dataset. I have a list of old variable names and their survey question descriptions below. 

Generate a concise, human-readable, `snake_case` variable name for each one. 
If the question is demographic/metadata, name it simply (e.g., `grade_level`). 
If the question asks a specific survey item, use a `q_` prefix (e.g., `q_miss_school_sick`).

Output ONLY valid R code formatted for a `dplyr::rename()` function, like this:
  new_readable_name = old_var,

Here is the complete list of variables:
--------------------------------------------------
"

# Stitch all the variables and descriptions together
variables_text <- paste0(dictionary$old_var, " : ", dictionary$description, collapse = "\n")

# Write the header and the variables list to a text file
write_lines(c(prompt_header, variables_text), file = output_file)

# Let you know it's done!
cat("Success! Your prompt has been saved to:", output_file, "\n")