# Input: Final baseline_sample.rds from Data Cleaning Program 2
# Output: results/robustness/ .csv and robustness_models.rds
# This does not modify the original data or analysis scripts

library(tidyverse)
library(lubridate)
library(fixest)

#--------------------------------------------------------------------
#  Block 1: Setup and common model directories
#--------------------------------------------------------------------


PROJECT_ROOT = "C:/University/Fall26/ECON899/Github/econ899"
DATA_ROOT = file.path(PROJECT_ROOT, "data")
ANALYSIS_DIR = file.path(DATA_ROOT, "data_for_analysis")
RESULTS_DIR = file.path(PROJECT_ROOT, "results", "robustness")
dir.create(RESULTS_DIR, recursive = TRUE, showWarnings =  FALSE)

baseline = readRDS(file.path(ANALYSIS_DIR, "baseline_sample.rds"))

crime_vars = c("person_crime", "violent_crime", "murder",
               "property_crime", "petty_theft")

match_controls = c("close_loss", "upset_win", "predicted_close", "predicted_loss")
calendar_controls = c("i(decision_dow)", "i(decision_month)", "i(decision_year_cal)")
full_fe = c("ddl_decision_judge_id", "charge_fe", "court_id")
judge_vcov =~ ddl_decision_judge_id
joint_vars = crime_vars

required = c("ddl_case_id", "acquitted", "act", "section", "p_mi",
             "prediction_r", "actual_result", "upset_loss", match_controls,
             "Season", "match_date", "decision_date", "filing_date",
             "decision_dow", "decision_month", "decision_year_cal", full_fe,
             "judge_female", "defendant_female", crime_vars, joint_vars)

stopifnot(all(required %in% names(baseline)),
          !anyNA(baseline$ddl_case_id), !anyDuplicated(baseline$ddl_case_id),
          !anyNA(baseline$p_mi), all(between(baseline$p_mi, 0, 1)),
          all(baseline$actual_result %in% c("W", "L")),
          !anyNA(baseline$decision_date), !anyNA(baseline$match_date),
          all(baseline$decision_date > baseline$match_date),
          all(baseline$acquitted %in% c(0,1)))
if(nrow(baseline) != 13568L) warning("Baseline differs from the reported 13,568 cases.")

# Reconstruct both charge definitions from the save input; never overwrite RDS.

baseline = baseline |>
  mutate(charge_fe = if_else(is.na(act) | is.na(section),
         "Missing charge", paste(act, section, sep = "_")),
         court_year_fe = paste(court_id, year(filing_date), sep = "_"),
         court_month_fe = paste(court_id, year(filing_date), month(filing_date), sep = "_"),
         filing_year_fe = as.character(year(filing_date)))

# As in the original cleaning program: court x filing month-of-year

playoffs_dates = tibble(
  Season = 2010:2018,
  playoff_start = as.Date(c("2010-04-21", "2011-05-24", "2012-05-22",
                            "2013-05-21", "2014-05-28", "2015-05-19",
                            "2016-05-24", "2017-05-16", "2018-05-22")),
  mi_qualified = c(1L, 1L, 1L, 1L, 1L, 1L, 0L, 1L, 0L)
)

baseline = baseline |>
  select(-any_of(c("playoff_start", "mi_qualified", "high_stakes"))) |>
  left_join(playoffs_dates, by = "Season") |>
  mutate(high_stakes = as.integer(mi_qualified == 1L & match_date >= playoff_start))
stopifnot(!anyNA(baseline$high_stakes), !anyNA(baseline$playoff_start))

# Using the same formulas as Analysis Program 01

build_specs = function(fe = full_fe) {
  
  has_judge = "ddl_decision_judge_id" %in% fe
  has_charge = "charge_fe" %in% fe
  
  u = "upset_loss"
  f = "judge_female"
  
  specs = list(main = u)
  
  # Equation 2: Crime heterogeneity
  for (v in crime_vars) {
    specs[[paste0("crime_", v)]] = c(
      u,
      if (!has_charge) v,
      paste(u, v, sep = ":")
    )
  }
  
  # Equation 3: Judge gender
  specs$judge_gender = c(
    u,
    if (!has_judge) f,
    paste(u, f, sep = ":")
  )
  
  # Equation 4: Defendant gender
  specs$defendant_gender = c(
    u,
    "defendant_female",
    "upset_loss:defendant_female"
  )
  
  # Equation 5: Joint heterogeneity
  for (v in joint_vars) {
    specs[[paste0("joint_", v)]] = c(
      u,
      if (!has_judge) f,
      if (!has_charge) v,
      paste(u, f, sep = ":"),
      paste(u, v, sep = ":"),
      paste(f, v, sep = ":"),
      paste(u, f, v, sep = ":")
    )
  }
  
  # Equation 6: High stakes
  specs$high_stakes = c(
    u,
    "high_stakes",
    "upset_loss:high_stakes"
  )
  
  specs
}

fit_models = function(data, fe = full_fe) {
  
  specs = build_specs(fe)
  
  map(specs, function(terms) {
    
    rhs = paste(
      c(terms, match_controls, calendar_controls),
      collapse = " + "
    )
    
    fml = as.formula(
      paste0(
        "acquitted ~ ", rhs,
        if (length(fe) > 0) {
          paste0(" | ", paste(fe, collapse = " + "))
        } else {
          ""
        }
      )
    )
    
    feols(
      fml,
      data = data,
      vcov = judge_vcov,
      data.save = TRUE
    )
    
  })
}
  

get_contrasts = function(model_name) {
  u = "upset_loss"
  if(startsWith(model_name, "crime_")) {
    v = sub("^crime_", "", model_name)
    return(list(total_crime_effect = c(u, paste(u, v, sep = ":"))))
    
  }
  if(model_name == "judge_gender") return(list(female_judge_effect = c(u, "upset_loss:judge_female")))
  if(model_name == "defendant_gender") return(list(female_defendant_effect = c(u, "upset_loss:defendant_female")))
  if(model_name == "high_stakes") return(list(playoff_upset_effect = c(u, "upset_loss:high_stakes")))
  if(startsWith(model_name, "joint_")) {
    v = sub("^joint_", "", model_name)
    uf = "upset_loss:judge_female"
    uc = paste(u, v, sep = ":")
    ufc = paste(u, "judge_female", v, sep = ":")
    return(list(male_crime_effect = c(u, uc), female_crime_effect = c(u, uf, uc, ufc),
                male_noncrime_effect = u, female_noncrime_effect = c(u, uf),
                gender_gap_within_crime = c(uf, ufc)))
  }
  list()
}
  
inference_warnings = list()

normalize_term = function(x) {
  vapply(
    strsplit(x, ":", fixed = TRUE),
    function(z) paste(sort(z), collapse = ":"),
    character(1)
  )
}

extract_models = function(models, specification, vc = judge_vcov, fe = full_fe) {
  imap_dfr(models, function(m, model_name) {
    # Inference must use the same covariance choice for coefficients and contrasts.
    inference = withCallingHandlers({
      s = summary(m, vcov = vc)
      list(ct = coeftable(s), V = vcov(s), b = coef(s),
           df_t = degrees_freedom(m, type = "t", vcov = vc))
    }, warning = function(w) {
      inference_warnings[[length(inference_warnings) + 1L]] <<- tibble(
        model = model_name, specification = specification,
        warning = conditionMessage(w))
      # Do not suppress the warning.
    })
    ct = inference$ct
    V = inference$V
    b = inference$b
    df_t = inference$df_t
    rownames(ct) = normalize_term(rownames(ct))
    rownames(V) = normalize_term(rownames(V))
    colnames(V) = normalize_term(colnames(V))
    names(b) = normalize_term(names(b))
    expected = c(build_specs(fe)[[model_name]], match_controls)
    single = map_dfr(expected, function(term) {
      
      key = normalize_term(term)
      
      if (!key %in% rownames(ct)) {
        return(tibble(
          term = term,
          estimate = NA_real_,
          std_error = NA_real_,
          p_value = NA_real_,
          status = "not estimated (collinear/absent)"
        ))
      }
      
      tibble(
        term = term,
        estimate = unname(ct[key, 1]),
        std_error = unname(ct[key, 2]),
        p_value = unname(ct[key, 4]),
        status = "estimated"
      )
    })
    contrasts = imap_dfr(get_contrasts(model_name), function(terms, label) {
      terms = normalize_term(terms)
      if (!all(terms %in% names(b)) || !all(terms %in% rownames(V))) {
        return(tibble(term = label, estimate = NA_real_, std_error = NA_real_,
                      p_value = NA_real_, status = "not estimated (required term absent)"))
      }
      est = sum(b[terms])
      variance = sum(V[terms, terms, drop = FALSE])
      se = if (is.finite(variance) && variance > 0) sqrt(variance) else NA_real_
      tibble(term = label, estimate = est, std_error = se,
             p_value = 2 * pt(-abs(est / se), df = df_t),
             status = if (is.na(se)) "invalid contrast variance" else "estimated")
    })
    bind_rows(single, contrasts) |>
      mutate(model = model_name, specification = specification,
             N = nobs(m), df_t = df_t,
             estimate_pp = 100 * estimate,
             significance = case_when(is.na(p_value) ~ "NA", p_value < .01 ~ "***",
                                      p_value < .05 ~ "**", p_value < .10 ~ "*", TRUE ~ ""),
             .before = 1)
  })
}

# Save long results (numeric precision) and a compact side-by-side CSV.
export_results = function(results, filename) {
  write_csv(results, file.path(RESULTS_DIR, paste0(filename, "_long.csv")))
  wide = results |>
    select(model, term, specification, estimate, std_error, p_value, N, significance, status) |>
    pivot_wider(names_from = specification,
                values_from = c(estimate, std_error, p_value, N, significance, status),
                names_glue = "{specification}_{.value}", names_vary = "slowest")
  write_csv(wide, file.path(RESULTS_DIR, paste0(filename, "_comparison.csv")))
  invisible(wide)
}

# Baseline: retained charges, original thresholds, judge-clustered inference.
models_baseline = fit_models(baseline)
baseline_results = extract_models(models_baseline, "baseline")
print(baseline_results |> filter(term == "upset_loss") |>
        select(model, N, estimate, std_error, p_value), n = Inf)
if (nobs(models_baseline$main) != 13042L) warning("Main model N differs from 13,042.")
if (abs(coef(models_baseline$main)["upset_loss"] - 0.001421) > 1e-5) {
  warning("Main upset-loss estimate differs from the reported 0.001421.")
  
}


#--------------------------------------------------------------------
#  Robustness Check 1: Treatment of Missing Charges
#--------------------------------------------------------------------

baseline_excluded = baseline |>
  mutate(
    charge_fe = if_else(
      is.na(act) | is.na(section),
      NA_character_,
      paste(act, section, sep = "_")
    )
  )
models_excluded = fit_models(baseline_excluded)

excluded_results = extract_models(
  models_excluded,
  "missing_excluded"
)

robustness1_results = bind_rows(
  baseline_results |>
    mutate(specification = "missing_retained"),
  excluded_results
)

robustness1_comparison = export_results(
  robustness1_results,
  "01_missing_charges"
)

# Displaying the key results

robustness1_results |>
  filter(
    str_detect(term, "^upset_loss") |
      str_detect(term, "_effect$") |
      term == "gender_gap_within_crime"
  ) |>
  select(
    model, term, specification,
    N, estimate, std_error, p_value, significance
  ) |>
  print(n = Inf)


#--------------------------------------------------------------------
#  Robustness Check 2: Alternative Clustering
#--------------------------------------------------------------------

cluster_specs = list(
  judge = ~ ddl_decision_judge_id,
  date = ~ decision_date,
  two_way = ~ ddl_decision_judge_id + decision_date
)

robustness2_results = imap_dfr(
  cluster_specs,
  function(vc, specification) {
    extract_models(
      models_baseline,
      specification = specification,
      vc = vc
    )
  }
)

robustness2_comparision = export_results(
  robustness2_results,
  "02_clustering"
)

# Displaying key results

robustness2_results |>
  filter(
    str_detect(term, "^upset_loss") |
      str_detect(term, "_effect$") |
      term == "gender_gap_within_crime"
  ) |>
  select(
    model, term, specification,
    N, estimate, std_error, p_value, significance
  ) |>
  arrange(model, term, specification) |>
  print(n = Inf, width = Inf)

bind_rows(inference_warnings) |>
  print(n = Inf, width = Inf)

# Making sure if point estimates remain unchanged
robustness2_results |>
  filter(status == "estimated") |>
  group_by(model, term) |>
  summarise(
    estimate_difference = max(estimate) - min(estimate),
    .groups = "drop"
  ) |>
  filter(estimate_difference > 1e-10)

#--------------------------------------------------------------------
#  Robustness Check 3: Alternative Fixed Effects
#--------------------------------------------------------------------
                                                       
fe_specs = list(
  
  calendar_only = character(0),
  
  judge = c("ddl_decision_judge_id"),
  
  charge = c("charge_fe"),
  
  judge_charge = c(
    'ddl_decision_judge_id',
    "charge_fe"
  ),
  
  baseline = full_fe,
  
  filing_year = c(full_fe, "filing_year_fe"),
  
  
  court_year = c(
    "ddl_decision_judge_id",
    "charge_fe",
    "court_year_fe"
  ),
  
  court_month = c(
    "ddl_decision_judge_id",
    "charge_fe",
    "court_month_fe"
  )
)

# Estimation under each FE specification

models_fe = imap(
  fe_specs,
  function(fe, specification) {
    if(specification == "baseline"){
      return(models_baseline)
    }
    fit_models(baseline, fe = fe)
  }
)

# Extracting Results

robustness3_results = imap_dfr(
  models_fe,
  function(models, specification){
    extract_models(
      models, 
      specification = specification,
      fe = fe_specs[[specification]]
    )
  }
)

# results

robustness3_comparison = export_results(
  robustness3_results,
  "03_fixed_effects"
)
  
  robustness3_results |>
    filter(
      model == "main",
      term == "upset_loss"
    ) |>
    select(
      specification, N, estimate,
      std_error, p_value, significance
    ) |>
    print(n = Inf, width = Inf)
  
  robustness3_results |>
    filter(
      str_detect(term, "^upset_loss") |
        str_detect(term, "_effect$") |
        term == "gender_gap_within_crime"
    ) |>
    select(
      model, term, specification,
      N, estimate, std_error,
      p_value, significance
    ) |>
    arrange(model, term, specification) |>
    print(n = Inf, width = Inf)
  
  
  #--------------------------------------------------------------------
  #  Robustness Check 4: Alternative Probabilities
  #--------------------------------------------------------------------
  
  recode_treatment = function(data, win_cut, loss_cut) {
    data |>
      mutate(
        prediction_r = case_when(
          p_mi > win_cut  ~ "Predicted Win",
          p_mi < loss_cut ~ "Predicted Loss",
          TRUE            ~ "Predicted Close"
        ),
        upset_loss      = as.integer(prediction_r == "Predicted Win"   & actual_result == "L"),
        close_loss      = as.integer(prediction_r == "Predicted Close" & actual_result == "L"),
        upset_win       = as.integer(prediction_r == "Predicted Loss"  & actual_result == "W"),
        predicted_close = as.integer(prediction_r == "Predicted Close"),
        predicted_loss  = as.integer(prediction_r == "Predicted Loss")
      )
  }
  
  threshold_specs = list(
    narrow_0525  = c(win = 0.525, loss = 0.475),
    baseline_055 = c(win = 0.55,  loss = 0.45),
    wide_060     = c(win = 0.60,  loss = 0.40),
    wide_065     = c(win = 0.65,  loss = 0.35)
  )
  
  # Check: baseline cut-offs reproduce the stored treatment exactly
  stopifnot(identical(recode_treatment(baseline, 0.55, 0.45)$upset_loss,
                      baseline$upset_loss))
  
  # How much variation is left under each threshold?
  threshold_counts = imap_dfr(threshold_specs, function(cut, label) {
    d = recode_treatment(baseline, cut[["win"]], cut[["loss"]])
    dates = d |> distinct(decision_date, prediction_r, actual_result)
    tibble(
      threshold          = label,
      predicted_win_dates = sum(dates$prediction_r == "Predicted Win"),
      upset_loss_dates    = sum(dates$prediction_r == "Predicted Win" & dates$actual_result == "L"),
      close_dates         = sum(dates$prediction_r == "Predicted Close"),
      upset_win_dates     = sum(dates$prediction_r == "Predicted Loss" & dates$actual_result == "W"),
      upset_loss_cases    = sum(d$upset_loss)
    )
  })
  print(threshold_counts, width = Inf)
  
  # Estimation
  models_threshold = imap(threshold_specs, function(cut, label) {
    if (label == "baseline_055") return(models_baseline)
    fit_models(recode_treatment(baseline, cut[["win"]], cut[["loss"]]))
  })
  
  robustness4_results = imap_dfr(models_threshold, function(models, label) {
    extract_models(models, specification = label)
  })
  
  robustness4_comparison = export_results(robustness4_results, "04_thresholds")
  
  # Key results
  robustness4_results |>
    filter(model %in% c("main", "crime_petty_theft", "crime_person_crime",
                        "judge_gender", "defendant_gender", "high_stakes"),
           str_detect(term, "^upset_loss|_effect$")) |>
    select(model, term, specification, N, estimate, std_error, p_value, significance) |>
    arrange(model, term, specification) |>
    print(n = Inf, width = Inf)
  
  saveRDS(list(r1 = robustness1_results, r2 = robustness2_results,
               r3 = robustness3_results, r4 = robustness4_results,
               r4_counts = threshold_counts),
          file.path(RESULTS_DIR, "robustness_results.rds"))
  
  #--------------------------------------------------------------------
  #  Save Robustness Results
  #--------------------------------------------------------------------
  
  # 1. All results in one file
  robustness_all = list(
    baseline          = baseline_results,
    r1_missing        = robustness1_results,
    r2_clustering     = robustness2_results,
    r3_fixed_effects  = robustness3_results,
    r4_thresholds     = robustness4_results,
    r4_counts         = threshold_counts,
    inference_warnings = bind_rows(inference_warnings)
  )
  
  saveRDS(robustness_all,
          file.path(RESULTS_DIR, "robustness_results.rds"),
          compress = TRUE)
  
  # 2. Each check separately (easier to load one at a time)
  saveRDS(robustness1_results, file.path(RESULTS_DIR, "01_missing_charges.rds"), compress = TRUE)
  saveRDS(robustness2_results, file.path(RESULTS_DIR, "02_clustering.rds"),      compress = TRUE)
  saveRDS(robustness3_results, file.path(RESULTS_DIR, "03_fixed_effects.rds"),   compress = TRUE)
  saveRDS(robustness4_results, file.path(RESULTS_DIR, "04_thresholds.rds"),      compress = TRUE)
  saveRDS(threshold_counts,    file.path(RESULTS_DIR, "04_threshold_counts.rds"), compress = TRUE)
  
