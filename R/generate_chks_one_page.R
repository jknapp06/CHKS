# Generate CHKS reports

library(tidyverse)

dashboard <- dashboard <- read_csv("data/solano_dashboard.csv") %>% 
  filter(countyname == "Solano")

# list all districts and DA eligible charters

districts <-  
  dashboard %>% 
  pull(districtname) %>% 
  unique()

charters <- 
  dashboard %>% 
  filter(charter_flag == "Y") %>% 
  pull(schoolname) %>% 
  unique()

leas_to_report <- c(districts, charters)

for (lea in leas_to_report) {
  print(lea)
  safe_lea <- str_replace_all(lea, "[:]", "-") # Replace colons with dashes
  quarto::quarto_render("chks_one_page.qmd",
                        output_file = paste0(safe_lea, " CHKS One Pager.pdf"), 
                        execute_params = list("lea" = lea))
}
