# Data Cleaning Program 2
# Input: Extracts From Data Cleaning Program 1

library(tidyverse)
library(lubridate)

# Data Cleaning Block 1: Loading Supporting files

DATA_ROOT = "C:/University/Fall26/ECON899/Github/econ899/data"

RAW_DIR = file.path(DATA_ROOT, "raw_data")
CLEAN_DIR = file.path(DATA_ROOT, "Clean Data")  # Program 1 writes here
ANALYSIS_DIR = file.path(DATA_ROOT,"data_for_analysis") # Program 2 Writes here

DATA_DIR = file.path(RAW_DIR, "Indian Judicial eCourts Data")
MI_DIR = file.path(RAW_DIR, "Mumbai Indians Match Data")

CSV_DIR = file.path(DATA_DIR, "csv")
Cases_DIR = file.path(CSV_DIR, "cases")
ACTS_DIR = file.path(CSV_DIR, "acts_sections")
KEYS_DIR = file.path(CSV_DIR,"keys")

dir.create(ANALYSIS_DIR, showWarnings = FALSE, recursive = TRUE)


for (d in c(KEYS_DIR, MI_DIR, CLEAN_DIR)) {
  if (!dir.exists(d)) stop("Folder not found:",call. = FALSE)
  
}

# 1.1: Program 1 Extracts
mh_criminal_all = readRDS(file.path(CLEAN_DIR, "mh_criminal_2010_2018.rds"))
acts_mh = readRDS(file.path(CLEAN_DIR, "acts_mh_criminal.rds"))
judge_key_mh = readRDS(file.path(CLEAN_DIR, "judge_key_mh_criminal.rds"))

# 1.2: Year specific code keys
disp_name_key = read_csv(file.path(KEYS_DIR, "disp_name_key.csv"))
type_name_key = read_csv(file.path(KEYS_DIR, "type_name_key.csv"))
purpose_name_key = read_csv(file.path(KEYS_DIR, "purpose_name_key.csv"))
section_key = read_csv(file.path(KEYS_DIR, "section_key.csv")) |>
  select(section, section_s)
stopifnot(!anyDuplicated(section_key$section))

judges_clean = read_csv(file.path(CSV_DIR, "judges_clean", "judges_clean.csv")) |>
  select(ddl_judge_id, female_judge)
  stopifnot(!anyDuplicated((judges_clean$ddl_judge_id)))

# Mumbai Indian Match file

MI_raw = read_csv(file.path(MI_DIR, "MI_IPL_Odds_2010_2018_Calculated.csv"))

# Renaming columns with space ones, so the code never needs backticks
names(MI_raw)[names(MI_raw) == "Actual Result"] <- "actual_result"
names(MI_raw)[names(MI_raw) == "MI Odds"] <- "mi_odds"
names(MI_raw)[names(MI_raw) == "Opponent Odds"] <- "opp_odds"
              
# Block 2: Master File: Decided cases with Decision Judge
# The decision judge (not the filing judge) is used because of the sports shock

judge_lookup = judge_key_mh |>
  filter(!is.na(ddl_decision_judge_id)) |>
  select(ddl_case_id, ddl_filing_judge_id, ddl_decision_judge_id)

master_cases = mh_criminal_all |>
  mutate(
    decision_date = as.Date(date_of_decision),
    filing_date = as.Date(date_of_filing),
    decision_year = year(decision_date)
  ) |>
  filter(!is.na(decision_date)) |>
  inner_join(judge_lookup, by = "ddl_case_id")

saveRDS(master_cases,
        file.path(ANALYSIS_DIR, "master_maharashtra_criminal_cases.rds"),
        compress = TRUE)

# Block 3: MI Match Data
# Market-implied MI win probability from decimal odds, with the bookmaker
# overound removed by proportional normalization:
#
# p_MI = (1 / mi_odds) / (1 / mi_odds + 1 / opp_odds)
#
# Expectation Categories
# Predicted Win       p_MI > 0.55
# Predicted close     0.45 <= p_MI <= 0.55
# Predicted loss      p_MI < 0.45

mi_matches = MI_raw |>
  mutate(
    match_date = as.Date(Date, format = "%m/%d/%Y"),
    p_mi = (1 / mi_odds) / ((1 / mi_odds) + (1/ opp_odds)),
    prediction_r = case_when(
      is.na(p_mi) ~ NA_character_,
      p_mi > 0.55 ~ "Predicted Win",
      p_mi < 0.45 ~ "Predicted Loss",
      TRUE        ~ "Predicted Close"
    ),
    upset_loss_r = as.integer(prediction_r == "Predicted Win" & actual_result == "L"),
    upset_win_r = as.integer(prediction_r == "Predicted Loss" & actual_result == "W")
  )

stopifnot(!anyNA(mi_matches$match_date))
stopifnot(!anyNA(mi_matches$p_mi))
stopifnot(all(mi_matches$actual_result %in% c("W", "L")))
stopifnot(all(year(mi_matches$match_date) == mi_matches$Season ))
      
saveRDS(mi_matches, file.path(ANALYSIS_DIR, "mi_matches_2010_2018.rds"), compress = TRUE)

# Block 4: Exposure Dates - Next observed Court day after each match

court_dates = master_cases |>
  filter(decision_year >= 2010, decision_year <= 2018) |>
  distinct(decision_date) |>
  arrange(decision_date) |>
  pull(decision_date)

# First court date > match date

idx = findInterval(as.numeric(mi_matches$match_date), as.numeric(court_dates)) + 1L
idx[idx > length(court_dates)] <- NA_integer_

mi_next = mi_matches |>
  mutate(next_court_date = court_dates[idx])

# Collisions: Matches sharing a next court date (documented, then resolved)
collisions = mi_next |>
  group_by(next_court_date) |>
  filter(n() > 1) |>
  select(Season, match_date, Opponent, actual_result, prediction_r, next_court_date)


mi_next_clean = mi_next |>
  group_by(next_court_date) |>
  slice_max(order_by = match_date, n = 1, with_ties =  FALSE) |>
  ungroup()

saveRDS(mi_next_clean, file.path(ANALYSIS_DIR, "mi_next_court_date.rds"), compress = TRUE)
  
# Block 5: Post Match Cases and Disposition
post_match_cases = master_cases |>
  filter(decision_date %in% mi_next_clean$next_court_date) |>
  left_join(
    mi_next_clean |>
      select(Season, match_date, next_court_date, Opponent, actual_result, p_mi,
             prediction_r, upset_loss_r, upset_win_r),
    by = c("decision_date" = "next_court_date")
  ) |>
  left_join(
    disp_name_key |> select(year, disp_name, disp_name_s),
    by = c("filing_cohort" = "year", "disp_name" = "disp_name")
    
  )

stopifnot(!anyNA(post_match_cases$disp_name_s))

saveRDS(post_match_cases, file.path(ANALYSIS_DIR, "post_match_cases.rds"), compress = TRUE)

  

# Block 6: Following Ash ET AL. Sample Restriction

attach_labels = function(df) {
  df |>
    select(-any_of(c('disp_name_s', "type_name_s", "purpose_name_s"))) |>
    left_join(type_name_key |> select(year,type_name, type_name_s),
              by = c("filing_cohort" = "year", "type_name" = "type_name")) |>
    left_join(purpose_name_key |> select(year, purpose_name, purpose_name_s),
              by = c("filing_cohort" = "year", "purpose_name" = "purpose_name")) |>
    left_join(disp_name_key |> select(year, disp_name, disp_name_s),
              by = c("filing_cohort" = "year", "disp_name" = "disp_name")) |>
    mutate(across(c(type_name_s, purpose_name_s, disp_name_s), str_to_lower))
    
}

apply_ash_rules = function(df) {
  df |>
    mutate(
      tn = coalesce(type_name_s, ""),
      bail = as.integer(
        coalesce(purpose_name_s, "") == "bail" |
          str_detect(coalesce(disp_name_s, ""), fixed("bail")) |
          str_detect(tn, fixed("bail")) | str_detect(tn, fixed("b.app.")) |
          str_detect(tn, fixed("blapl")) | str_detect(tn, fixed("b a")) |
          str_detect(tn, fixed("a.b.a"))
      ),
      exclusion_reason = case_when(
        bail == 1                     ~ "Bail",
        disp_name_s == "procedural"   ~ "Procedural",
        disp_name_s == "committed"    ~ "Committed",
        disp_name_s == "accepted" & bail != 1 ~ "Accepted non-bail",
        disp_name_s == "uncontested"   ~ "Uncontested",
        disp_name_s == "disposed-otherwise" ~ "Disposed-otherwise",
        disp_name_s == "absconded"     ~ "Absconded",
        disp_name_s == "died"          ~ "Died",
        disp_name_s == "plea bargaining" ~ "Plea bargaining",
        TRUE                           ~ "Retained"
      ),
      acquitted = as.integer(disp_name_s %in% c("acquitted", "dismissed", "258 crpc"))
    ) |>
    select(-tn)
  
 }
 
  add_analysis_vars = function(df) {
    dow = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
    
    df |>
      left_join(acts_mh |> select(ddl_case_id, act, section), by = "ddl_case_id") |>
      mutate(
        upset_loss = as.integer(prediction_r == "Predicted Win" & actual_result  == "L"),
        close_loss = as.integer(prediction_r == "Predicted Close" & actual_result == "L"),
        upset_win = as.integer(prediction_r == "Predicted Loss" & actual_result == "W"),
        predicted_close = as.integer(prediction_r == "Predicted Close"),
        predicted_loss = as.integer(prediction_r == "Predicted Loss"),
        
        # Charge Fixed effects: act x section
        # Cases with missing Act/Section are retained as a separate FE category
        charge_fe = case_when(
          is.na(section) | is.na(act) ~ "Missing charge",
          TRUE ~ paste(act, section, sep = "_")
        ),
        
        
        # Decision Calendar (English Labels)
        decision_dow = dow[wday(decision_date, week_start = 1)],
        decision_month = month(decision_date),
        decision_year_cal = year(decision_date),
        
        # Court x Filing-time FE
        filing_year_cal = year(filing_date),
        filing_month_cal = month(filing_date),
        court_id = paste(as.integer(state_code), dist_code, court_no, sep = "_"),
        court_year_fe = paste(court_id, filing_year_cal, sep = "_"),
        court_month_fe = paste(court_id, filing_year_cal, filing_month_cal, sep = "_")
      )
  }
  
# Block 7: Baseline Sample - Next Court Day After Each Match
  
  baseline_pool = post_match_cases |>
    attach_labels() |>
    apply_ash_rules()
  
  stopifnot(nrow(baseline_pool) == nrow(post_match_cases))
  
  baseline_waterfall = baseline_pool |> count(exclusion_reason, sort = TRUE)
  baseline_waterfall
  
  baseline_sample = baseline_pool |>
    filter(exclusion_reason == "Retained") |>
    add_analysis_vars()
  
  
saveRDS(baseline_sample, file.path(ANALYSIS_DIR, "baseline_sample.rds"), compress = TRUE)

# Block 8: Crime Types (Following Ash et al.,)

acts_mh |>
  count(section, sort = TRUE) |>
  head(10) |>
  left_join(section_key, by = "section")

add_crime_types = function(df) {
  
  if(!"section_s" %in% names(df)) {
    df = df |> left_join(section_key, by = "section")
  }
  s = as.character(df$section_s)
  has = function(x) !is.na(s) & str_detect(s, fixed(x))
  offenses = rep(NA_real_, nrow(df))
  set_range = function(off, from, to, code) {
    for (i in from:to) off[has(as.character(i))] = code
    off
  }
  
  # Part 1: Sections to Offense Groups
  offenses = set_range(offenses, 109,117,1)     # abetment
  offenses[has("120")] = 2                      # criminal conspiracy
  offenses = set_range(offenses, 121,128,3)     # against the state
  offenses[has("130")] = 3                         
  offenses = set_range(offenses, 131,140,4)     # army, navy, air force
  offenses = set_range(offenses, 141,160,5)     # public tranquility    
  offenses = set_range(offenses, 161,171,6)     # public servants / elections  
  offenses = set_range(offenses, 172,190,7)     # contempt of public servants 
  offenses = set_range(offenses, 191,229,8)     # false evidence / justice
  offenses = set_range(offenses, 230,263,9)     # coins and stamps
  offenses = set_range(offenses, 264,267,10)    # weights and measure
  offenses = set_range(offenses, 268,289,11)    # public health and safety
  offenses = set_range(offenses, 290,294,12)    # obscenity, nuisance, lotteries
  offenses = set_range(offenses, 295,298,13)    # religion
  offenses = set_range(offenses, 299,311,14)    # homicide, suicide, dowry death
  offenses = set_range(offenses, 312,318,15)    # miscarriage, infanticide
  offenses = set_range(offenses, 319,338,16)    # hurt
  offenses = set_range(offenses, 339,348,17)    # wrongful confinement
  offenses = set_range(offenses, 349,358,18)    # assault
  offenses = set_range(offenses, 359,366,19)    # kidnapping
  offenses = set_range(offenses, 368,369,19)    
  offenses[has("366") & has("B")] = 20          # trafficking and slavery
  offenses[has("366") & has("A")] = 20
  offenses = set_range(offenses, 370,374,20)
  offenses = set_range(offenses, 375,377,21)    # sexual assault
  offenses[has("354")] = 21
  offenses = set_range(offenses, 378,382,22)    # theft
  offenses = set_range(offenses, 390,402,23)    # robbery / dacoity
  offenses = set_range(offenses, 383,389,24)    # extortion
  offenses = set_range(offenses, 403,404,25)    # property
  offenses = set_range(offenses, 410,414,25)    
  offenses = set_range(offenses, 405,409,26)    # criminal breach of trust
  offenses = set_range(offenses, 415,420,27)    # cheating
  offenses = set_range(offenses, 421,424,28)    # fradulent deeds
  offenses = set_range(offenses, 425,440,29)    # mischief
  offenses = set_range(offenses, 441,462,30)    # tresspass
  offenses = set_range(offenses, 463,477,31)    # forgery
  offenses = set_range(offenses, 478,489,32)    # counterfeiting marks
  offenses = set_range(offenses, 490,492,33)    # brach of service contract
  offenses = set_range(offenses, 493,498,34)    # marriage offenses
  offenses[has("498") & has("A")] = 35          # cruelty by husband/relatives
  offenses = set_range(offenses, 499,502,36)    # defamation
  offenses = set_range(offenses, 503,510,37)    # intimidation
  offenses[has("511")] = 38                     # attempt to commit offences
  offenses[!is.na(df$act) & df$act == 4759] = 999 # Code of Criminal Procedure
  
  df$offenses = offenses
  ipc = !is.na(df$act) & df$act == 17353
  
  # Part 2: Crime Dummies
  df = df |>
    mutate(
      sexual_assault = as.integer(offenses == 21),
      violent_crime =  as.integer(offenses %in% c(16, 18)),
      theft_dacoity =  as.integer(offenses %in% c(23, 24)),
      peace         =  as.integer(offenses %in% c(5, 11, 12)),
      marriage_offenses = as.integer(offenses == 34),
      petty_theft = as.integer(offenses == 22),
      murder = as.integer(offenses == 14),
      religion = as.integer(offenses ==13),
      person_crime = as.integer(offenses %in% 14:21),
      property_crime = as.integer(offenses %in% c(25, 28, 29, 30, 32)),
      women_crime = as.integer(ipc & section_s %in% c("312", "313", "314", "315", "366")),
      across(c(sexual_assault, violent_crime, theft_dacoity, peace, marriage_offenses,
               petty_theft, murder, religion, person_crime, property_crime, women_crime),
             ~ if_else(is.na(offenses), NA_integer_, .x))
    ) |>
    mutate(
      other_crime = case_when(
        is.na(offenses) ~ NA_integer_,
        sexual_assault == 1 | violent_crime == 1 | theft_dacoity == 1 | peace == 1|
          marriage_offenses == 1 | petty_theft == 1 | person_crime == 1 |
          property_crime == 1 | murder == 1 | women_crime == 1| religion == 1 ~ 0L,
        TRUE ~ 1L
      )
    )
  
  # Single Crime Category
  
  cc = rep(NA_integer_, nrow(df))
  cc[df$sexual_assault  %in% 1] = 1L
  cc[df$violent_crime  %in% 1]  = 2L
  cc[df$theft_dacoity  %in% 1]  = 3L
  cc[df$peace  %in% 1]          = 4L
  cc[df$marriage_offenses  %in% 1] = 5L
  cc[df$petty_theft  %in% 1]    = 6L
  cc[df$person_crime  %in% 1]   = 7L
  cc[df$property_crime  %in% 1] = 8L
  cc[df$murder  %in% 1]         = 9L
  cc[df$women_crime  %in% 1]    = 10L
  cc[df$other_crime  %in% 1]    = 11L
  cc[is.na(df$section_s) | df$section_s == ""] = 12L
  
  df$crime_category = factor(cc, levels = 1:12, labels = c(
    "sexual assault", "violent crime", "theft/dacoity", "disturbing public safety",
    "marriage offenses", "petty theft", "person crime", "property crime", "murder",
    "other crimes against women", "other crime", "missing section"
  ))
  
  df
}

baseline_sample = baseline_sample |> add_crime_types()

# Checks for the Data Section
baseline_sample |> count(offenses, sort = TRUE)
baseline_sample |> count(crime_category, sort = TRUE)

saveRDS(baseline_sample, file.path(ANALYSIS_DIR, "baseline_sample.rds"), compress = TRUE)

# Block 9: Gender Analysis
# Following Ash et al., unclear and missing names  are set to missing. 
# The leading code is read from each value, so the code works regardless if the
# column is stored as text or number

gender_code = function(x) {
  code = as.integer(str_extract(as.character(x), "^\\s*-?\\d+"))
  if_else(code %in% c(0L, 1L), code, NA_integer_)
  
}

add_gender = function(df) {
  df |>
    select(-any_of(c("female_judge", "defendant_female", "judge_female",
                     "defendant_gender", "judge_gender", "same_gender"))) |>
    left_join(judges_clean, by = c("ddl_decision_judge_id" = "ddl_judge_id")) |>
    mutate(
      defendant_female = gender_code(female_defendant),
      judge_female = gender_code(female_judge),
      defendant_gender = case_when(defendant_female == 1 ~ "Female",
                                   defendant_female == 0 ~ "Male"),
      judge_gender = case_when(judge_female == 1 ~ "Female",
                               judge_female == 0 ~ "Male"),
      
      # Judge and Defendant Same group
      same_gender = as.integer(defendant_female == judge_female)
    )
}


baseline_sample = baseline_sample |> add_gender()


stopifnot(!anyDuplicated(judges_clean$ddl_judge_id))
stopifnot(nrow(baseline_sample) == 13568) #judge join did not duplicate cases

# Checks

baseline_sample |> count(female_defendant, defendant_female)
baseline_sample |> count(female_judge, judge_female)
baseline_sample |> count(defendant_gender, judge_gender)

saveRDS(baseline_sample, file.path(ANALYSIS_DIR, "baseline_sample.rds"), compress = TRUE)