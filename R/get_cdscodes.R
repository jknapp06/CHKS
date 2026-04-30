# Get charter CDS codes

public_info <- read_tsv("https://www.cde.ca.gov/schooldirectory/report?rid=dl1&tp=txt")

solano_charters <- 
  public_info %>% 
  filter(County == "Solano",
         StatusType == "Active") %>% 
  select(cdscode = CDSCode, District, School, Charter) %>% 
  write_csv(file = "data/solano_info.csv")