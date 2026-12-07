# Input: "data_for_analysis/baseline_sample.rds" (Data Cleaning Program 2)
# Output: "Output/tables/"

library(tidyverse)
library(lubridate)
library(fixest)
library(knitr)
library(kableExtra)

# Block 1: Directories 

PROJECT_ROOT = "C:/University/Fall26/ECON899/Github/econ899"
PROJECT_ROOT = Sys.getenv("ECON899_ROOT")

if (PROJECT_ROOT == "") {
  stop("Project root not defined. Please run main.R first.")
}

DATA_ROOT = file.path(PROJECT_ROOT, "data")
ANALYSIS_DIR = file.path(DATA_ROOT, "data_for_analysis")
ROB_DIR = file.path(PROJECT_ROOT, "results", "robustness")
rob = readRDS(file.path(ROB_DIR, "robustness_results.rds"))

pick = function(df, spec) filter(df, specification == spec)

RESULTS_DIR = file.path(PROJECT_ROOT, "results")

dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)

if (!dir.exists(ANALYSIS_DIR)) stop("folder not found: ", ANALYSIS_DIR, call. = FALSE)

baseline = readRDS(file.path(ANALYSIS_DIR, "baseline_sample.rds"))
master_cases = readRDS(file.path(ANALYSIS_DIR, "master_maharashtra_criminal_cases.rds"))
post_match_cases = readRDS(file.path(ANALYSIS_DIR, "post_match_cases.rds"))

# Variables built in Data Cleaning Program 2 that this program relies on
stopifnot(all(c("acquitted", "upset_loss", "prediction_r", "actual_result",
                "crime_category", "defendant_female", "judge_female",
                "decision_date", "filing_date", "ddl_decision_judge_id")
              %in% names(baseline)))

# Case Duration (Filing to Decision)
baseline = baseline |>
  mutate(duration_days = as.numeric(decision_date - filing_date))


#--------------------------------------------------------------------
#--------------------------------------------------------------------
  # Table 1 (Summary Statistic)
#--------------------------------------------------------------------
#--------------------------------------------------------------------

  fmt = function(x) format(x, big.mark = ",", trim = TRUE)

# Panel A: Sample Construction

panelA = tibble(
  Item = c("Maharashtra criminal cases, decided with a decision judge",
           "Decided on the next court day after an MI match",
           "After sample exclusions"),
  Value = c(nrow(master_cases), nrow(post_match_cases), nrow(baseline))
)
  
  # Panel B: Dimensions of the baseline Sample
  
panelB = tibble(
  Item = c("Decision Judges",
           "Courts",
           "IPL Seasons",
           "Exposure Dates (Post-Match Court Days)",
           "Upset-Loss Dates",
           "Cases on Upset-Loss Dates"),
  Value = c(n_distinct(baseline$ddl_decision_judge_id),
            n_distinct(baseline$court_id),
            n_distinct(baseline$Season),
            n_distinct(baseline$decision_date),
            n_distinct(baseline$decision_date[baseline$upset_loss == 1]),
            sum(baseline$upset_loss == 1))
)
 
table1 = bind_rows(
  panelA |> mutate(Panel = "A. Sample Construction"),
  panelB |> mutate(Panel = "B. Baseline Sample")
) |>
  mutate(Value = fmt(Value))

table1

write_csv(table1, file.path(RESULTS_DIR, "table1_sample.csv"))

idx = table(factor(table1$Panel, levels = unique(table1$Panel)))

table1 |>
  select(-Panel) |>
  kable(format = "latex", booktabs = TRUE, align = c("l", "r"),
        col.names = c("", "Count"),
        caption = "Sample Construction and Baseline Sample",
        label = "tab:sample") |>
  pack_rows(index = idx) |>
  footnote(general = paste(
    "Maharashtra cases filed under Indian Penal Code or the Code of Criminal",
    "Procedure, filing cohorts 2010-2018. The next court day is the first date after",
    "an MI match on which a Maharashtra criminal decision is made; where two",
    "matches lead to the same court day, the later match is kept."),
    threeparttable = TRUE, escape = FALSE) |>
  save_kable(file.path(RESULTS_DIR, "table1_sample.tex"))

#  Table 3 (Treatment BY Match Outcome)
#--------------------------------------------------------------------
#--------------------------------------------------------------------

table3 = baseline |>
  mutate(
    outcome = case_when(
      prediction_r == "Predicted Win" & actual_result == "W" ~ "Predicted Win",
      prediction_r == "Predicted Win" & actual_result == "L" ~ "Upset Loss",
      prediction_r == "Predicted Close" & actual_result == "W" ~ "Close Win",
      prediction_r == "Predicted Close" & actual_result == "L" ~ "Close Loss",
      prediction_r == "Predicted Loss" & actual_result == "L" ~ "Predicted Loss",
      prediction_r == "Predicted Loss" & actual_result == "W" ~ "Upset Win"
    ),
    outcome = factor(outcome, levels = c("Predicted Win", "Upset Loss", "Close Win",
                                         "Close Loss", "Predicted Loss", "Upset Win"))
  ) |>
  group_by(outcome) |>
  summarise(
    `Market expectation` = first(prediction_r),
    Result = if_else(first(actual_result) == "W", "Won", "Lost"),
    `Exposure Dates` = n_distinct(decision_date),
    Cases = n(),
    `Mean Acquitted` = mean(acquitted),
    SD = sd(acquitted),
    .groups = "drop"
  ) |>
  rename(`Match outcome` = outcome) |>
  mutate(`Match outcome` = as.character(`Match outcome`))

# Total Row
table3_total = baseline |>
  summarise(`Match outcome` = "All", `Market expectation` = "", Result = "",
            `Exposure Dates` = n_distinct(decision_date),
            Cases = n(),
            `Mean Acquitted` = mean(acquitted),
            SD = sd(acquitted))

table3 = bind_rows(table3, table3_total)
table3
      
write_csv(table3, file.path(RESULTS_DIR, "table3_match_outcomes.csv"))   

table3 |>
  mutate(`Market expectation` = str_remove(`Market expectation`,"Predicted"),
         Cases = format(Cases, big.mark = ","),
         `Mean Acquitted` = sprintf("%.3f", `Mean Acquitted`),
         SD = sprintf("%.3f", SD)) |>
  kable(format = "latex", booktabs = TRUE,
        align = c("l", "l", "l", "r", "r", "r", "r"),
        caption = "Acquittal rates by MI Match Outcome",
        label = "tab:match_outcomes") |>
  row_spec(nrow(table3) - 1, hline_after = TRUE) |>
  footnote(general = paste(
    "Each case is linked to the Mumbai Indians match preceding its",
    "decision date. Exposure dates are post-match court days. Raw means, without controls"),
    threeparttable = TRUE, escape = FALSE ) |>
      save_kable(file.path(RESULTS_DIR, 'table3_match_outcomes.tex'))


#  Table 2 (Crime Type and Gender Characteristics)
#--------------------------------------------------------------------
#--------------------------------------------------------------------
  
gender_label = function(x) {
  case_when(
    x == 1 ~ "Female",
    x == 0 ~ "Male",
    TRUE ~ "Unclassified"
  )
}      
      
summarise_group = function(df, group_var, panel) {
  df |>
    group_by(Group = .data[[group_var]]) |>
    summarise(
      Cases = n(),
      `Mean Acquitted` = mean(acquitted, na.rm = TRUE),
      SD = sd(acquitted, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      Share = Cases/nrow(df),
      Panel = panel
    ) |>
    arrange(desc(Cases))
}
  
table2_data = baseline |>
  mutate(
    crime_cat = str_to_sentence(
      if_else(
        is.na(crime_category),
        "Unclassified crime category",
        as.character(crime_category)
      )
    ),
    def_gender = gender_label(defendant_female),
    judge_gender = gender_label(judge_female)
  )

table2 = bind_rows(
  summarise_group(

  table2_data,
  "crime_cat",
  "A. Crime Category"
),

summarise_group(
 table2_data,
 "def_gender",
 "B. Defendant Gender"
 ),

summarise_group(
  table2_data,
  "judge_gender",
  "C. Judge Gender"
),

table2_data |>
  summarise(
    Group = "All cases",
    Cases = n(),
    `Mean Acquitted` = mean(acquitted, na.rm = TRUE),
    SD = sd(acquitted, na.rm = TRUE)
  ) |>
  mutate(
    Share = 1,
    Panel = "All"
  )

) |>
  select(
    Panel,
    Group,
    Cases,
    Share,
    `Mean Acquitted`,
    SD
  )

table2 |>
  print(n = Inf)

# Checking if each description covers all 13,568 cases

table2 |>
  filter(Panel != "All") |>
  group_by(Panel) |>
  summarise(
    total = sum(Cases),
    .groups = "drop"
  )

write_csv(table2, file.path(RESULTS_DIR, "table2_crime_gender.csv"))

table2_tex = table2 |>
  mutate(
    Cases = format(
      Cases,
      big.mark = ",",
      trim = TRUE
    ),
    across(
      c(Share, `Mean Acquitted`, SD),
      ~ sprintf("%.3f", .x)
    )
  )

idx = table(
  factor(
    table2_tex$Panel,
    levels = unique(table2_tex$Panel)
  )
)

names(idx)[names(idx) == "All"] = " "

table2_tex |>
  select(-Panel) |>
  rename(` ` = Group) |>
  kable(
    format = "latex",
    align = c("l", "r", "r", "r", "r"),
    col.names = c(
      "",
      "Cases",
      "Share",
      "Mean Acquitted",
      "SD"
    ),
    caption = "Acquittal Rates by Crime Type and Gender",
    label = "tab:crime_gender"
  ) |>
  pack_rows(index = idx) |>
  footnote(
    general = paste(
      "Crime categories follow the classification based on Ash et al. (2025)",
      "and are mutually exclusive in this table.",
      "Unclassified crime category refers to cases with a recorded section that does not",
      "map to one of the reported categories.",
      "Gender unclassified includes unclear or missing gender classifications."
    ),
    threeparttable = TRUE, escape = FALSE ) |>
  save_kable(file.path(RESULTS_DIR, "table2_crime_gender.tex"))
  



#--------------------------------------------------------------------
#  Regression Analysis
#--------------------------------------------------------------------


library(fixest)

# Variables required for main regressions
reg_vars = c(
  "acquitted", "upset_loss", "close_loss", "upset_win", "predicted_close",
  "predicted_loss", "decision_dow", "decision_month", "decision_year_cal",
  "ddl_decision_judge_id", "charge_fe", "court_id"
  )

stopifnot(
  all(reg_vars %in% names(baseline))
)

#--------------------------------------------------------------------
# Main Equation (Equation 1)
#--------------------------------------------------------------------

m_main = feols(
  acquitted ~ 
    upset_loss +
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_main)


#--------------------------------------------------------------------
# High-Stakes Match Heterogeneity
#--------------------------------------------------------------------

playoffs_dates = tibble(
  Season = 2010:2018,
  playoff_start = as.Date(c(
    "2010-04-21",
    "2011-05-24",
    "2012-05-22",
    "2013-05-21",
    "2014-05-28",
    "2015-05-19",
    "2016-05-24",
    "2017-05-16",
    "2018-05-22"
    
  )),
  mi_qualified = c(1, 1, 1, 1, 1, 1, 0, 1, 0)
)

baseline_high_stakes = baseline |>
  left_join(playoffs_dates, by = "Season") |>
  mutate(
    high_stakes = as.integer(
      mi_qualified == 1 & 
        match_date >= playoff_start
    )
  )

stopifnot(
  nrow(baseline_high_stakes) == nrow(baseline),
  !anyNA(baseline_high_stakes$high_stakes)
)

high_stakes_summary = baseline_high_stakes |>
  group_by(high_stakes, upset_loss) |>
  summarise(
    Matches = n_distinct(match_date),
    Exposure_Dates = n_distinct(decision_date),
    Cases = n(),
    Mean_Acquitted = mean(acquitted),
    .groups = "drop"
  )
high_stakes_summary

m_high_stakes = feols(
  acquitted ~ upset_loss * high_stakes +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline_high_stakes,
  cluster = ~ddl_decision_judge_id
)

summary(m_high_stakes)
#--------------------------------------------------------------------
# Crime Type Heterogeneity (Equation 2)
# Person Crime
#--------------------------------------------------------------------

m_crime_person = feols(
  acquitted ~ 
    upset_loss +
    upset_loss:person_crime +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_crime_person)

# Property Crime
#--------------------------------------------------------------------

m_property_crime = feols(
  acquitted ~ 
    upset_loss +
    upset_loss:property_crime +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_property_crime)

# Violent Crime
#--------------------------------------------------------------------

m_violent_crime = feols(
  acquitted ~ 
    upset_loss +
    upset_loss:violent_crime +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_violent_crime)


# Petty Theft
#--------------------------------------------------------------------

m_petty_crime = feols(
  acquitted ~ 
    upset_loss +
    upset_loss:petty_theft +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_petty_crime)


# Murder
#--------------------------------------------------------------------

m_crime_murder = feols(
  acquitted ~ 
    upset_loss +
    upset_loss:murder +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_crime_murder)

#--------------------------------------------------------------------
# Judge and Defendant Gender Heterogeneity (Equation 3 & 4)
# Judge Gender
#--------------------------------------------------------------------

m_gender_judge = feols(
  acquitted ~ 
    upset_loss +
    upset_loss:judge_female +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_gender_judge)

# Defendant Gender
#--------------------------------------------------------------------

m_gender_defendant = feols(
  acquitted ~ 
    upset_loss *
    defendant_female +
    
    close_loss +
    upset_win +
    predicted_close +
    predicted_loss +
    
    i(decision_dow) +
    i(decision_month) +
    i(decision_year_cal)
  
  |
    ddl_decision_judge_id +
    charge_fe +
    court_id,
  
  data = baseline,
  cluster = ~ ddl_decision_judge_id
)

summary(m_gender_defendant)

#--------------------------------------------------------------------
# Judge Gender and Crime Type Heterogeneity (Equation 5)
#--------------------------------------------------------------------

crime_vars = c(
  "person_crime",
  "violent_crime",
  "murder",
  "property_crime",
  "petty_theft",
  "theft_dacoity",
  "sexual_assault",
  "peace",
  "marriage_offenses",
  "women_crime",
  "religion",
  "other_crime"
)

# Function
run_judge_crime_model = function(crime_var, data = baseline) {
  
  fml = as.formula(
    paste0(
      "acquitted ~ ",
      
      "upset_loss + ",
      "upset_loss:judge_female +",
      "upset_loss:", crime_var, " + ",
      "judge_female:", crime_var, " + ",
      "upset_loss:judge_female:", crime_var, " + ",
      
      "close_loss + ",
      "upset_win + ",
      "predicted_close + ",
      "predicted_loss +",
      
      "i(decision_dow) + ",
      "i(decision_month) + ",
      "i(decision_year_cal)",
      
      " | ",
      
      "ddl_decision_judge_id + ",
      "charge_fe + ",
      "court_id"
    )
  )
  
  feols(
    fml,
    data = data,
    cluster = ~ ddl_decision_judge_id
  )
}

# Run model for every crime type

judge_crime_models = setNames(
  lapply(
    crime_vars,
    run_judge_crime_model,
    data = baseline
  ),
  crime_vars
)

# Summary

summary(judge_crime_models$person_crime)
summary(judge_crime_models$violent_crime)
summary(judge_crime_models$property_crime)
summary(judge_crime_models$murder)
summary(judge_crime_models$petty_theft)

#--------------------------------------------------------------------
# Table 4: Main Results
#--------------------------------------------------------------------

t4_data = baseline_high_stakes

stopifnot(nrow(t4_data) == 13568, "high_stakes" %in% names(t4_data))

# Controls
setFixest_fml(
  ..ctrl = ~ close_loss + upset_win + predicted_close + predicted_loss +
    i(decision_dow) + i(decision_month) + i(decision_year_cal),
  ..fe = ~ ddl_decision_judge_id + charge_fe + court_id
)

t4_cluster =~ ddl_decision_judge_id

# Models
t4_models = list(
                 
# (1) Main
feols(acquitted ~ upset_loss + ..ctrl | ..fe,
      data = t4_data, cluster = t4_cluster),
# (2) Playoffs
feols(acquitted ~ upset_loss * high_stakes + ..ctrl | ..fe,
      data = t4_data, cluster = t4_cluster),
# (3) Petty theft 
feols(acquitted ~ upset_loss + upset_loss:petty_theft + ..ctrl | ..fe,
      data = t4_data, cluster = t4_cluster),
# (4) Person crime
feols(acquitted ~ upset_loss + upset_loss:person_crime + ..ctrl | ..fe,
      data = t4_data, cluster = t4_cluster),
# (5) Judge gender
feols(acquitted ~ upset_loss + upset_loss:judge_female + ..ctrl | ..fe,
      data = t4_data, cluster = t4_cluster),
# (6) Defendant gender 
feols(acquitted ~ upset_loss * defendant_female + ..ctrl | ..fe,
      data = t4_data, cluster = t4_cluster)
)

# Check: Column 1 produces the main estimate
stopifnot(abs(coef(t4_models[[1]])["upset_loss"] - 0.001421) < 1e-5)

# Within-group effects: upset_loss + interaction

combined = function(m, terms) {
  b = coef(m)
  V = vcov(m)
  est = sum(b[terms])
  se = sqrt(sum(V[terms, terms]))
  df = tryCatch(degrees_freedom(m, type = "t"), error = function(e) Inf)
  p = 2 * pt(-abs(est/se), df = df)
  stars = if (p < .01) "***" else if (p < .05) "**" else if (p < .10) "*" else ""
  c(sprintf("%.3f%s", est, stars), sprintf("(%.3f)", se))
}

within = list(
  c("", ""),
  combined(t4_models[[2]], c("upset_loss", "upset_loss:high_stakes")),
  combined(t4_models[[3]], c("upset_loss", "upset_loss:petty_theft")),
  combined(t4_models[[4]], c("upset_loss", "upset_loss:person_crime")),
  combined(t4_models[[5]], c("upset_loss", "upset_loss:judge_female")),
  combined(t4_models[[6]], c("upset_loss", "upset_loss:defendant_female")))
  
# Table Settings
t4_dict = c(
  acquitted  = "Acquitted",
  upset_loss = "Upset Loss",
  petty_theft = "Petty theft",
  person_crime = "Person crime",
  judge_female = "Female judge",
  defendant_female = "Female defendant",
  high_stakes = "Playoff match",
  close_loss = "Close Loss",
  upset_win = "Upset Win",
  predicted_close = "Predicted Close",
  predicted_loss = "Predicted Loss",
  ddl_decision_judge_id = "Judge",
  charge_fe = "Charge",
  court_id = "Court"
)

t4_keep = c("%^upset_loss", "%^defendant_female$", "%^high_stakes$",
            "%^close_loss$", "%^upset_win$", "%^predicted_close$", "%^predicted_loss$")

t4_order = c("^Upset Loss$", "Playoff", "Petty theft", "Person crime", "Female judge",
             "Female defendant", "^Close Loss$", "^Upset Win$", "^Predicted Close$", "^Predicted Loss$")

t4_heads = list(c("Main", "Playoffs", "Petty theft", "Person crime",
                  "Judge gender", "Defendant gender"))

t4_extra = list(
  "Within-group effect" = sapply(within, `[`, 1),
  " "                   = sapply(within, `[`, 2),
  "Calendar controls"   = rep("Yes", 6)
  
)

t4_stars = c("***" = 0.01, "**" = 0.05, "*" = 0.10)

t4_notes = paste(
  "Upset loss is an MI loss in a match MI was expected to win. The omitted category is predicted MI wins that MI won.",
  "Within-group effect is the sum of upset loss and interaction: the effect for playoff matches,",
  "petty theft, person crime, female judges and female defendants in columns (2) - (6). Calendar controls",
  "are day of week, month and year of decision. Female-judge and crime-type main effects are absorbed by judge",
  "and charge fixed effects. Columns (3) - (4) use cases with a classified section; columns (5) - (6) exclude unclassified gender.",
  "Standard errors clustered by judge in parentheses. *** p<0.01, ** p<0.05, * p<0.10."
)



# Output

etable(t4_models,
       dict = t4_dict, keep = t4_keep, order = t4_order,
       headers = t4_heads, extralines = t4_extra,
       fitstat = ~ n + my, digits = 3, signif.code = t4_stars)
# Latex
etable(t4_models,
       dict = t4_dict, keep = t4_keep, order = t4_order,
       headers = t4_heads, extralines = t4_extra,
       fitstat = ~ n + my, digits = 3, signif.code = t4_stars,
       style.tex = style.tex("aer"),
       title = " Effect of Unexpected Mumbai Indians losses on Acquittals",
       label = "tab:main_results",
       notes = t4_notes,
       tex = TRUE,
       file = file.path(RESULTS_DIR, "table4_main_results.tex"),
       replace = TRUE)

saveRDS(t4_models, file.path(RESULTS_DIR, "table4_models.rds"))

t4_models

#--------------------------------------------------------------------
# Table 5: Robustness Results
#--------------------------------------------------------------------  

t5_cols = list(
  pick(rob$r2_clustering, "judge"),
  pick(rob$r1_missing, "missing_excluded"),
  pick(rob$r2_clustering, "date"),
  pick(rob$r2_clustering, "two_way"),
  pick(rob$r3_fixed_effects, "filing_year"),
  pick(rob$r3_fixed_effects, "court_year"),
  pick(rob$r4_thresholds, "narrow_0525"),
  pick(rob$r4_thresholds, "wide_060")
)

t5_rows = tribble(
  ~label,           ~ model,                                 ~term,
  "Upset loss",      "main",                               "upset_loss",
  "Upset loss $\\times$ Petty theft", "crime_petty_theft",   "upset_loss:petty_theft",
  "\\quad Petty theft: within-group", "crime_petty_theft",  "total_crime_effect",
  "Upset loss $\\times$ Person crime", "crime_person_crime", "upset_loss:person_crime",
  "\\quad Person crime: within-group", "crime_person_crime", "total_crime_effect"
)

fmt_cell = function(df, m, t) {
  r = filter(df, model == m, term == t)
  if(nrow(r) != 1 || is.na(r$estimate)) return(c("", ""))
  stars = if (r$significance %in% c("", "NA")) "" else paste0("$^{", r$significance, "}$")
  c(sprintf("%.3f%s", r$estimate, stars), sprintf("(%.3f)", r$std_error))

}

t5_body = map_dfr(seq_len(nrow(t5_rows)), function(i) {
  cells = map(t5_cols, fmt_cell, m = t5_rows$model[i], t = t5_rows$term[i])
  tibble(Row = c(t5_rows$label[i], ""),
         !!! set_names(map(cells, identity), paste0("c", 1:8))) |>
    mutate(across(starts_with("c"), ~unlist(.x)))
    })

n_of = function(df, m) format(unique(filter(df, model == m) $N), big.mark = ",")
t5_n = tibble(
  Row = c("Cases (main)", "Cases (crime models)"),
  !!!set_names(map(t5_cols, ~c(n_of(.x, "main"), n_of(.x, "crime_petty_theft"))),
               paste0("c",1:8))
)

t5 = bind_rows(t5_body, t5_n)

# Check: Column 1 reproduced Table 4

stopifnot(t5$c1[1] == "0.001", grepl("^-0.072", t5$c1[3]), grepl("^0.094", t5$c1[7]))

print(t5, n = Inf, width = Inf)
write_csv(t5, file.path(RESULTS_DIR, "table5_robustness.csv"))

# Latex
t5 |>
  kable(format = "latex", booktabs = TRUE, escape = FALSE,
        align = c("l", rep("c", 8)),
        col.names = c("", paste0("(", 1:8, ")")),
        caption = "Robustness of Main Results",
        label = "robustness") |>
  add_header_above(c(" " = 1, "Baseline" = 1, "Excluded" = 1,
                     "Date" = 1, "Two-way" = 1,
                     "+ Filing year" = 1, "Court $\\\\times$ year" = 1,
                     "0.525" = 1, "0.60" = 1), escape = FALSE) |>
  add_header_above(c(" " = 2, "Missing charges" = 1, "Clustering" = 2,
                     "Fixed effects" = 2, "Threshold" = 2)) |>
  row_spec(10, hline_after = TRUE) |>
  footnote(general = paste(
    "Each cell reports the coefficient with its standard errors in parentheses from the",
    "Table 4 specification with one change per column. (1) Baseline (Table 4).",
    "(2) Excludes the 3,282 cases with missing charge. (3)-(4) Standard errors clustered",
    "by decision date, and two-way by judge and decision date. (5) Adds filing-year fixed effects.",
    "(6) Replaces court with court $\\\\times$ filing-year fixed effects. (7)-(8) define an expected win",
    "as a market-implied probability above 0.525 or 0.60 (baseline 0.55). Within-group effect is upset loss plus its interaction.",
    "Standard errors clustered by judge except in (3) and (4).",
    "*** p<0.01, ** p<0.05, * p<0.10."),
    threeparttable = TRUE, escape = FALSE) |>
  save_kable(file.path(RESULTS_DIR, "table5_robustness.tex"))




#--------------------------------------------------------------------
# RCT Design: Probability-Based Identification
#--------------------------------------------------------------------

# Sample Construction

rct_sample = baseline |>
  filter(p_mi > 0.55) |>
  mutate(
    p_mi_sq = p_mi^2
  )

# Verify sample size and treatment definition

stopifnot(
  nrow(rct_sample) == 6104,
  n_distinct(rct_sample$decision_date) == 57,
  all(rct_sample$upset_loss ==
        as.integer(rct_sample$actual_result == "L"))
)

# Sample characteristics

rct_sample |>
  group_by(upset_loss) |>
  summarise(
    cases = n(),
    dates = n_distinct(decision_date),
    mean_p = mean(p_mi),
    mean_acquitted = mean(acquitted),
    .groups = "drop"
  )



#  Sequential Fixed Effects


rct_fe_specs = list(
  
  no_fe = character(0),
  
  judge = "ddl_decision_judge_id",
  
  charge = c(
    "ddl_decision_judge_id",
    "charge_fe"
  ),
  
  court = c(
    "ddl_decision_judge_id",
    "charge_fe",
    "court_id"
  ),
  
  calendar_partial = c(
    "ddl_decision_judge_id",
    "charge_fe",
    "court_id",
    "decision_month",
    "decision_dow"
  ),
  
  full = c(
    "ddl_decision_judge_id",
    "charge_fe",
    "court_id",
    "decision_month",
    "decision_dow",
    "decision_year_cal"
  )
)



# Model Estimation Function


fit_rct = function(data, quadratic = FALSE) {
  
  rhs = if (quadratic) {
    
    "upset_loss + p_mi + p_mi_sq"
    
  } else {
    
    "upset_loss + p_mi"
    
  }
  
  map(rct_fe_specs, function(fe) {
    
    fml = as.formula(
      paste0(
        "acquitted ~ ", rhs,
        
        if (length(fe) > 0) {
          
          paste0(
            " | ",
            paste(fe, collapse = " + ")
          )
          
        } else {
          
          ""
          
        }
      )
    )
    
    feols(
      fml,
      data = data,
      vcov = ~decision_date,
      fixef.rm = "singleton",
      data.save = TRUE
    )
    
  })
}



#  Estimate Linear and Quadratic Models


# Panel A: Linear probability adjustment

rct_linear = fit_rct(
  rct_sample,
  quadratic = FALSE
)

# Panel B: Quadratic probability adjustment

rct_quadratic = fit_rct(
  rct_sample,
  quadratic = TRUE
)



# Display Regression Results


# Linear models

etable(
  rct_linear,
  
  dict = c(
    upset_loss = "Upset Loss",
    p_mi = "Win probability",
    ddl_decision_judge_id = "Judge FE",
    charge_fe = "Charge FE",
    court_id = "Court FE",
    decision_month = "Decision-month FE",
    decision_dow = "Day-of-week FE",
    decision_year_cal = "Decision-year FE"
  ),
  
  signif.code = c(
    "***" = 0.01,
    "**" = 0.05,
    "*" = 0.10
  )
)

# Quadratic models

etable(
  rct_quadratic,
  
  dict = c(
    upset_loss = "Upset Loss",
    p_mi = "Win probability",
    p_mi_sq = "Win probability squared",
    ddl_decision_judge_id = "Judge FE",
    charge_fe = "Charge FE",
    court_id = "Court FE",
    decision_month = "Decision-month FE",
    decision_dow = "Day-of-week FE",
    decision_year_cal = "Decision-year FE"
  ),
  
  signif.code = c(
    "***" = 0.01,
    "**" = 0.05,
    "*" = 0.10
  )
)



# Extract and Compare Upset-Loss Estimates


rct_results = imap_dfr(
  
  list(
    Linear = rct_linear,
    Quadratic = rct_quadratic
  ),
  
  function(models, model_type) {
    
    imap_dfr(models, function(m, specification) {
      
      ct = coeftable(m)
      
      estimation_sample = rct_sample[
        fixest::obs(m), 
      ]
      
      tibble(
        model = model_type,
        specification = specification,
        estimate = ct["upset_loss", 1],
        std_error = ct["upset_loss", 2],
        p_value = ct["upset_loss", 4],
        effect_pp = 100 * estimate,
        cases = nobs(m),
        
        exposure_dates = n_distinct(
          estimation_sample$decision_date
        ),
        
        upset_loss_dates = n_distinct(
          estimation_sample$decision_date[
            estimation_sample$upset_loss == 1
          ]
        )
      )
      
    })
  }
)

print(rct_results, n = Inf, width = Inf)



# Table 6: Formatting

# Significance stars

rct_stars = function(p) {
  
  if (is.na(p)) {
    ""
    
  } else if (p < 0.01) {
    "$^{***}$"
    
  } else if (p < 0.05) {
    "$^{**}$"
    
  } else if (p < 0.10) {
    "$^{*}$"
    
  } else {
    ""
  }
}


# Format regression coefficients

rct_fmt_coef = function(model, term) {
  
  ct = coeftable(model)
  
  if (!term %in% rownames(ct)) return("--")
  
  paste0(
    sprintf("%.3f", ct[term, 1]),
    rct_stars(ct[term, 4])
  )
}


# Format standard errors

rct_fmt_se = function(model, term) {
  
  ct = coeftable(model)
  
  if (!term %in% rownames(ct)) return("")
  
  paste0(
    "(",
    sprintf("%.3f", ct[term, 2]),
    ")"
  )
}


# Construct a LaTeX row

rct_tex_row = function(label, values) {
  
  paste0(
    paste(c(label, values), collapse = " & "),
    " \\\\"
  )
}


# Construct coefficient and standard-error rows

rct_coef_rows = function(models, term, label) {
  
  c(
    
    rct_tex_row(
      label,
      map_chr(models, ~rct_fmt_coef(.x, term))
    ),
    
    rct_tex_row(
      "",
      map_chr(models, ~rct_fmt_se(.x, term))
    )
    
  )
}


# Format number of cases

rct_n = function(models) {
  
  map_chr(
    models,
    
    ~format(
      nobs(.x),
      big.mark = ",",
      trim = TRUE
    )
  )
}


# Number of exposure dates

rct_dates = function(models) {
  
  map_chr(models, function(m) {
    
    df = rct_sample[fixest::obs(m), ]
    
    as.character(
      n_distinct(df$decision_date)
    )
  })
}


# Number of upset-loss dates

rct_upset_dates = function(models) {
  
  map_chr(models, function(m) {
    
    df = rct_sample[fixest::obs(m), ]
    
    as.character(
      n_distinct(
        df$decision_date[df$upset_loss == 1]
      )
    )
  })
}


# Dependent variable mean

rct_dv_mean = function(models) {
  
  map_chr(models, function(m) {
    
    df = rct_sample[fixest::obs(m), ]
    
    sprintf(
      "%.3f",
      mean(df$acquitted)
    )
  })
}


# Fixed-effects indicator rows

rct_fe_row = function(variable, label) {
  
  rct_tex_row(
    
    label,
    
    map_chr(
      rct_fe_specs,
      
      ~ifelse(
        variable %in% .x,
        "Yes",
        "No"
      )
    )
  )
}



# Construct LaTeX Regression Table


rct_latex = c(
  
  "\\begin{table}[H]",
  "\\centering",
  "\\small",
  "\\setstretch{1}",
  "\\renewcommand{\\arraystretch}{1.1}",
  "\\setlength{\\tabcolsep}{4pt}",
  
  "\\begin{threeparttable}",
  "\\begin{tabular}{lcccccc}",
  
  "\\toprule",
  
  " & \\multicolumn{6}{c}{Dependent variable: Acquitted} \\\\",
  
  "\\cmidrule(lr){2-7}",
  
  " & (1) & (2) & (3) & (4) & (5) & (6) \\\\",
  
  "\\midrule",
  
  
  #------------------------------------------------------------------
  # Panel A: Linear Probability Adjustment
  #------------------------------------------------------------------
  
  "\\multicolumn{7}{l}{\\textit{Panel A: Linear probability adjustment}} \\\\",
  
  "\\addlinespace[0.3em]",
  
  rct_coef_rows(
    rct_linear,
    "upset_loss",
    "Upset Loss"
  ),
  
  rct_coef_rows(
    rct_linear,
    "p_mi",
    "Win probability"
  ),
  
  "\\addlinespace[0.3em]",
  
  rct_tex_row(
    "Cases",
    rct_n(rct_linear)
  ),
  
  rct_tex_row(
    "Exposure dates",
    rct_dates(rct_linear)
  ),
  
  rct_tex_row(
    "Upset-loss dates",
    rct_upset_dates(rct_linear)
  ),
  
  rct_tex_row(
    "Dependent variable mean",
    rct_dv_mean(rct_linear)
  ),
  
  "\\midrule",
  
  
  #------------------------------------------------------------------
  # Panel B: Quadratic Probability Adjustment
  #------------------------------------------------------------------
  
  "\\multicolumn{7}{l}{\\textit{Panel B: Quadratic probability adjustment}} \\\\",
  
  "\\addlinespace[0.3em]",
  
  rct_coef_rows(
    rct_quadratic,
    "upset_loss",
    "Upset Loss"
  ),
  
  rct_coef_rows(
    rct_quadratic,
    "p_mi",
    "Win probability"
  ),
  
  rct_coef_rows(
    rct_quadratic,
    "p_mi_sq",
    "Win probability squared"
  ),
  
  "\\addlinespace[0.3em]",
  
  rct_tex_row(
    "Cases",
    rct_n(rct_quadratic)
  ),
  
  rct_tex_row(
    "Exposure dates",
    rct_dates(rct_quadratic)
  ),
  
  rct_tex_row(
    "Upset-loss dates",
    rct_upset_dates(rct_quadratic)
  ),
  
  rct_tex_row(
    "Dependent variable mean",
    rct_dv_mean(rct_quadratic)
  ),
  
  "\\midrule",
  
  
  #------------------------------------------------------------------
  # Fixed Effects Common to Both Panels
  #------------------------------------------------------------------
  
  rct_fe_row(
    "ddl_decision_judge_id",
    "Judge fixed effects"
  ),
  
  rct_fe_row(
    "charge_fe",
    "Charge fixed effects"
  ),
  
  rct_fe_row(
    "court_id",
    "Court fixed effects"
  ),
  
  rct_fe_row(
    "decision_month",
    "Decision-month fixed effects"
  ),
  
  rct_fe_row(
    "decision_dow",
    "Day-of-week fixed effects"
  ),
  
  rct_fe_row(
    "decision_year_cal",
    "Decision-year fixed effects"
  ),
  
  "\\bottomrule",
  "\\end{tabular}",
  
  
  #------------------------------------------------------------------
  # Table Notes
  #------------------------------------------------------------------
  
  "\\begin{tablenotes}[flushleft]",
  "\\footnotesize",
  "\\setstretch{1}",
  
  paste0(
    "\\item \\textit{Notes:} ",
    "The sample is restricted to cases following matches ",
    "in which Mumbai Indians had a market-implied win ",
    "probability above 0.55. ",
    "Panel A controls linearly for the implied win probability, ",
    "while Panel B also includes its square. ",
    "Fixed effects apply to both panels. ",
    "Cases exclude singleton observations removed by fixed effects. ",
    "Standard errors clustered by decision date are reported ",
    "in parentheses. ",
    "$^{***}p<0.01$, $^{**}p<0.05$, $^{*}p<0.10$."
  ),
  
  "\\end{tablenotes}",
  "\\end{threeparttable}",
  
  "\\caption{Probability-Based Estimates of Unexpected Mumbai Indians Losses}",
  "\\label{tab:rct_results}",
  
  "\\end{table}"
)


# Export LaTeX Table
writeLines(rct_latex, file.path(RESULTS_DIR, "table6_rct_results.tex"))
