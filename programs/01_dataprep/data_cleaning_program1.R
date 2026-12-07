library(tidyverse)
library(lubridate)

# Data Cleaning Block 1: Loading Supporting files

DATA_ROOT = "C:/University/Fall26/ECON899/Github/econ899/data"


RAW_DIR = file.path(DATA_ROOT, "raw_data")
CLEAN_DIR = file.path(DATA_ROOT, "Clean Data")  # Program 1 writes here

DATA_DIR = file.path(RAW_DIR, "Indian Judicial eCourts Data")
MI_DIR = file.path(RAW_DIR, "Mumbai Indians Match Data")

CSV_DIR = file.path(DATA_DIR, "csv")
Cases_DIR = file.path(CSV_DIR, "cases")
ACTS_DIR = file.path(CSV_DIR, "acts_sections")
KEYS_DIR = file.path(CSV_DIR,"keys")

EXTRACT_DIR = CLEAN_DIR
dir.create(CLEAN_DIR, showWarnings = FALSE, recursive = TRUE)

# Load Required files
# Annual case files
Cases_2018 = read_csv(file.path(Cases_DIR,"cases_2018.csv"))
Cases_2017 = read_csv(file.path(Cases_DIR,"cases_2017.csv"))
Cases_2016 = read_csv(file.path(Cases_DIR,"cases_2016.csv"))
Cases_2015 = read_csv(file.path(Cases_DIR,"cases_2015.csv"))
Cases_2014 = read_csv(file.path(Cases_DIR,"cases_2014.csv"))
Cases_2013 = read_csv(file.path(Cases_DIR,"cases_2013.csv"))
Cases_2012 = read_csv(file.path(Cases_DIR,"cases_2012.csv"))
Cases_2011 = read_csv(file.path(Cases_DIR,"cases_2011.csv"))
Cases_2010 = read_csv(file.path(Cases_DIR,"cases_2010.csv"))

# Acts Section file                                            
acts = read_csv(file.path(ACTS_DIR,"acts_sections.csv"))
                
# Merge Key files                
judge_case_merge_key = read_csv(file.path(KEYS_DIR,"judge_case_merge_key.csv"))
disp_name_key = read_csv(file.path(KEYS_DIR, "disp_name_key.csv"))
type_name_key = read_csv(file.path(KEYS_DIR, "type_name_key.csv"))
purpose_name_key = read_csv(file.path(KEYS_DIR, "purpose_name_key.csv"))
acts_key = read_csv(file.path(KEYS_DIR,"act_key.csv"))


# Data Filtering Block to Maharashtra 
# State code = 1 for Maharashtra, and Criminal cases are = 1 

cases_state_key = read_csv(file.path(KEYS_DIR, "cases_state_key.csv"))
cases_district_key = read_csv(file.path(KEYS_DIR, "cases_district_key.csv"))

cases_state_key |> filter(as.integer(state_code) == 1L)
cases_state_key |> filter(str_detect(str_to_lower(state_name), "maharashtra"))

# Looking at districts in Maharashtra
# There is 40 unique districts under Maharashtra

cases_district_key |>
  filter(as.integer(state_code) == 1) |>
  distinct(district_name) |>
  arrange(district_name) |>
  print(n = 50)


# Filtering to criminal cases only

acts |>
  count(criminal)

acts |>
  filter(criminal == 1) |>
  count(act, sort = TRUE) |>
  head(15)

acts |>
  filter(criminal == 0) |>
  count(act, sort = TRUE) |>
  head(15)

# Data Extraction Block

# Filtering Criminal Cases only



criminal_ids = acts$ddl_case_id[which(acts$criminal == 1)]

case_objects = paste0("Cases_", 2010:2018)

for (i in seq_along(case_objects)) {
  cohort = 2009 + i
  
  mh_criminal = get(case_objects[i]) |>
    filter(as.integer(state_code) == 1L) |>
    filter(ddl_case_id %in% criminal_ids) |>
    mutate(filing_cohort = cohort)


saveRDS(mh_criminal, file.path(EXTRACT_DIR, paste0("mh_criminal_", cohort, ".rds")),
        compress = TRUE)

message(cohort, ": saved ", format(nrow(mh_criminal), big.mark = ","), "cases")
}

# Combining them in one file
mh_criminal_all = bind_rows(lapply(2010:2018, function(y) {
  readRDS(file.path(EXTRACT_DIR, paste0("mh_criminal_", y, ".rds")))
}))

saveRDS(mh_criminal_all,
        file.path(EXTRACT_DIR, "mh_criminal_2010_2018.rds"),
        compress= TRUE)

# Extracting criminal cases from Acts and Judge key file
mh_ids = mh_criminal_all$ddl_case_id

acts_mh = acts |>
  filter(ddl_case_id %in% mh_ids)
saveRDS(acts_mh, file.path(EXTRACT_DIR, "acts_mh_criminal.rds"), compress = TRUE)

judge_key_mh = judge_case_merge_key|>
  filter(ddl_case_id %in% mh_ids)

saveRDS(judge_key_mh, file.path(EXTRACT_DIR, "judge_key_mh_criminal.rds"), compress = TRUE)
                                