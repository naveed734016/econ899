# ---- 1. File paths and exact source-variable checks -------------------------
PROJECT_ROOT <- "C:/University/Fall26/ECON899/Github/econ899"
DATA_FILE <- file.path(PROJECT_ROOT, "data", "data_for_analysis",
                       "baseline_sample.rds")
OUTPUT_DIR <- file.path(PROJECT_ROOT, "results", "appendix")
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(DATA_FILE)) {
  stop("Missing: ", DATA_FILE, "\nRun Data Cleaning Program 2 in full (Blocks 1–9).")
}
baseline <- readRDS(DATA_FILE)
if (!is.data.frame(baseline)) stop("baseline_sample.rds is not a data frame")

# Every name below is created by Data Cleaning Program 2.
required <- c(
  "acquitted", "upset_loss", "close_loss", "upset_win",
  "predicted_close", "predicted_loss", "prediction_r", "p_mi",
  "actual_result", "decision_date", "match_date",
  "decision_dow", "decision_month", "decision_year_cal",
  "ddl_decision_judge_id", "charge_fe", "court_id",
  "filing_year_cal", "court_year_fe", "court_month_fe",
  "judge_female", "petty_theft", "person_crime", "violent_crime",
  "murder", "property_crime"
)
missing_vars <- setdiff(required, names(baseline))
if (length(missing_vars)) {
  stop("These variables are missing from baseline_sample.rds: ",
       paste(missing_vars, collapse = ", "),
       "\nFinish Data Cleaning Program 2 (all Blocks 1–9), then rerun.")
}
if (nrow(baseline) != 13568L) {
  stop("Baseline dataset has ", nrow(baseline),
       " rows, but the paper uses 13,568. Check the saved RDS.")
}
if (anyNA(baseline$p_mi) || !all(baseline$actual_result %in% c("W", "L"))) {
  stop("Missing implied probabilities or unexpected match-result values")
}
if (anyNA(baseline$charge_fe)) stop("charge_fe contains missing values")

# Only the crime groups interpreted in the paper.
CRIMES_A1 <- c(
  "Petty theft"    = "petty_theft",
  "Person crime"   = "person_crime",
  "Violent crime"  = "violent_crime",
  "Murder"         = "murder",
  "Property crime" = "property_crime"
)
CRIMES_A2 <- CRIMES_A1[names(CRIMES_A1) != "Property crime"]
CRIMES_ROBUST <- CRIMES_A2  # property crime is not discussed in robustness prose

# ---- 2. Regression specifications (as in data_analysis_program01.R) --------
MATCH_CONTROLS <- c("close_loss", "upset_win", "predicted_close",
                    "predicted_loss")
CALENDAR_CONTROLS <- c("i(decision_dow)", "i(decision_month)",
                       "i(decision_year_cal)")

# court_month_fe is Program 2's court x filing year x filing month.

FE_SPECS <- c(
  "Baseline" =
    "ddl_decision_judge_id + charge_fe + court_id",
  
  "+ Filing-year FE" =
    "ddl_decision_judge_id + charge_fe + court_id + filing_year_cal",
  
  "Court x filing-year FE" =
    "ddl_decision_judge_id + charge_fe + court_year_fe",
  
  "Court x filing-year x month FE" =
    "ddl_decision_judge_id + charge_fe + court_month_fe"
)


# Match classification in Data Cleaning Program 2 (strict inequalities at ends)
reclassify_matches <- function(df, win_cut) {
  # round() avoids floating-point error: 1 - 0.55 is 0.44999999999999996 in R
  loss_cut <- round(1 - win_cut, 10)
  prediction <- dplyr::case_when(
    df$p_mi > win_cut  ~ "Predicted Win",
    df$p_mi < loss_cut ~ "Predicted Loss",
    TRUE               ~ "Predicted Close"
  )
  df$prediction_r    <- prediction
  df$upset_loss      <- as.integer(prediction == "Predicted Win" &
                                     df$actual_result == "L")
  df$close_loss      <- as.integer(prediction == "Predicted Close" &
                                     df$actual_result == "L")
  df$upset_win       <- as.integer(prediction == "Predicted Loss" &
                                     df$actual_result == "W")
  df$predicted_close <- as.integer(prediction == "Predicted Close")
  df$predicted_loss  <- as.integer(prediction == "Predicted Loss")
  df
}

# Verify the five stored match indicators used in the regressions.
reproduced <- reclassify_matches(baseline, 0.55)

# Show any rows where the stored label and the recomputed label disagree
label_diff <- which(as.character(baseline$prediction_r) !=
                      as.character(reproduced$prediction_r))
if (length(label_diff)) {
  message("prediction_r differs on ", length(label_diff), " rows:")
  print(utils::head(data.frame(
    match_date = baseline$match_date[label_diff],
    p_mi       = sprintf("%.17f", baseline$p_mi[label_diff]),
    stored     = as.character(baseline$prediction_r[label_diff]),
    recomputed = reproduced$prediction_r[label_diff]
  )[!duplicated(baseline$match_date[label_diff]), ], 20), row.names = FALSE)
}

# The regressions use these indicators, so they must match exactly
for (nm in c("upset_loss", MATCH_CONTROLS)) {
  if (!identical(as.integer(baseline[[nm]]), as.integer(reproduced[[nm]]))) {
    stop("The stored '", nm,
         "' differs from the 0.55/0.45 definition; see the rows printed above")
  }
}

# Cache models so A1 baseline, A3 baseline and A4 55% can share fits.
fits <- new.env(parent = emptyenv())
fit_model <- function(df, data_id = "base", fe_name = "Baseline",
                      crime = NULL, joint = FALSE) {
  id <- paste(data_id, fe_name, if (is.null(crime)) "overall" else crime,
              if (joint) "joint" else "simple", sep = "||")
  if (exists(id, envir = fits, inherits = FALSE)) return(get(id, envir = fits))
  
  fe <- unname(FE_SPECS[[fe_name]])
  if (is.null(fe)) stop("Unknown fixed-effects specification: ", fe_name)
  
  rhs <- "upset_loss"
  if (!is.null(crime)) {
    # Main effects enter only when no fixed effect absorbs them
    if (!grepl("charge_fe", fe)) rhs <- c(rhs, crime)
    if (joint && !grepl("ddl_decision_judge_id", fe)) rhs <- c(rhs, "judge_female")
    
    if (joint) {
      rhs <- c(rhs, "upset_loss:judge_female",
               paste0("upset_loss:", crime),
               paste0("judge_female:", crime),
               paste0("upset_loss:judge_female:", crime))
    } else {
      rhs <- c(rhs, paste0("upset_loss:", crime))
    }
  }
  rhs <- c(rhs, MATCH_CONTROLS, CALENDAR_CONTROLS)
  
  fml <- stats::as.formula(paste0(
    "acquitted ~ ", paste(rhs, collapse = " + "),
    if (nzchar(fe)) paste0(" | ", fe) else ""
  ))
  
  fit <- fixest::feols(
    fml, data = df, cluster = ~ ddl_decision_judge_id,
    notes = FALSE
  )
  assign(id, fit, envir = fits)
  fit
}

# ---- 3. Term matching and linear combinations -------------------------------
# Model output can reorder the terms around the ':' symbol.
missing_coefficients <- character()
find_coef <- function(model, term) {
  nm <- names(stats::coef(model))
  key <- function(s) paste(sort(strsplit(s, ":", fixed = TRUE)[[1]]),
                           collapse = ":")
  hits <- nm[vapply(nm, function(s) key(s) == key(term), logical(1))]
  if (length(hits) > 1L) stop("Ambiguous coefficient: ", term)
  if (length(hits) == 0L) return(NA_character_)
  hits[[1L]]
}

# Linear combination with clustered SE and t-distribution p-value.
# A missing (collinear) term is shown as NA, never silently treated as zero.
lincom <- function(model, terms) {
  resolved <- vapply(terms, function(term) find_coef(model, term),
                     character(1))
  if (anyNA(resolved)) {
    missing_coefficients <<- unique(c(missing_coefficients,
                                      terms[is.na(resolved)]))
    return(c(est = NA_real_, se = NA_real_, p = NA_real_))
  }
  b <- stats::coef(model)
  V <- stats::vcov(model)
  V <- V[names(b), names(b), drop = FALSE]
  w <- stats::setNames(rep(0, length(b)), names(b))
  for (nm in resolved) w[[nm]] <- w[[nm]] + 1
  est <- sum(w * b)
  variance <- as.numeric(t(w) %*% V %*% w)
  if (variance < -1e-9) stop("Negative linear-combination variance")
  se <- sqrt(max(variance, 0))
  df_t <- fixest::degrees_freedom(model, "t")
  p <- if (is.finite(se) && se > 0 && !is.na(df_t) && df_t > 0) {
    2 * stats::pt(abs(est / se), df = df_t, lower.tail = FALSE)
  } else NA_real_
  c(est = unname(est), se = unname(se), p = unname(p))
}

within_crime <- function(model, crime) {
  lincom(model, c("upset_loss", paste0("upset_loss:", crime)))
}
male_within <- within_crime
female_within <- function(model, crime) {
  lincom(model, c("upset_loss", "upset_loss:judge_female",
                  paste0("upset_loss:", crime),
                  paste0("upset_loss:judge_female:", crime)))
}
female_minus_male <- function(model, crime) {
  # Gender difference WITHIN the crime group = beta_2 + beta_5.
  # The triple interaction beta_5 alone is a DIFFERENCE IN DIFFERENCES.
  lincom(model, c("upset_loss:judge_female",
                  paste0("upset_loss:judge_female:", crime)))
}

# ---- 4. LaTeX and CSV output helpers ---------------------------------------
# LaTeX needs only \usepackage{booktabs,longtable}.
fmt_n <- function(n) format(n, big.mark = ",", trim = TRUE)
star <- function(p) {
  if (is.na(p)) "" else if (p < 0.01) "***" else
    if (p < 0.05) "**" else if (p < 0.10) "*" else ""
}
fmt_result <- function(x) {
  if (anyNA(x)) return("--")
  s <- star(x[["p"]])
  e <- paste0(sprintf("%.3f", x[["est"]]),
              if (nzchar(s)) paste0("^{", s, "}") else "")
  paste0("\\shortstack[c]{$", e, "$\\\\$(",
         sprintf("%.3f", x[["se"]]), ")$}")
}
texrow <- function(values) paste0(paste(values, collapse = " & "), " \\\\")

write_matrix_tex <- function(filename, caption, label, header, rows, notes) {
  k <- length(header)
  lines <- c(
    "\\begingroup", "\\footnotesize", "\\setlength{\\tabcolsep}{3.5pt}",
    paste0("\\begin{longtable}{@{}l", paste(rep("c", k), collapse = ""), "@{}}"),
    paste0("\\caption{", caption, "}\\label{", label, "}\\\\"),
    "\\toprule", texrow(c("", header)), "\\midrule", "\\endfirsthead",
    "\\toprule", texrow(c("", header)), "\\midrule", "\\endhead",
    "\\bottomrule", "\\endfoot"
  )
  for (r in rows) lines <- c(lines, texrow(r))
  lines <- c(lines, "\\end{longtable}",
             paste0("\\noindent\\footnotesize\\textit{Notes:} ", notes),
             "\\par", "\\endgroup")
  writeLines(lines, file.path(OUTPUT_DIR, filename), useBytes = TRUE)
}

write_panel_tex <- function(filename, caption, label, rows, first_header,
                            notes) {
  # For A3/A4: specification, group, main effect, interaction, within, N.
  lines <- c(
    "\\begingroup", "\\scriptsize", "\\setlength{\\tabcolsep}{3pt}",
    "\\begin{longtable}{@{}p{3.3cm}p{2.0cm}cccr@{}}",
    paste0("\\caption{", caption, "}\\label{", label, "}\\\\"),
    "\\toprule", texrow(first_header), "\\midrule", "\\endfirsthead",
    "\\toprule", texrow(first_header), "\\midrule", "\\endhead",
    "\\bottomrule", "\\endfoot"
  )
  for (r in rows) lines <- c(lines, texrow(r))
  lines <- c(lines, "\\end{longtable}",
             paste0("\\noindent\\footnotesize\\textit{Notes:} ", notes),
             "\\par", "\\endgroup")
  writeLines(lines, file.path(OUTPUT_DIR, filename), useBytes = TRUE)
}

# Long-form coefficient results, including SE and p-value.
record <- function(table_id, specification, group, model,
                   display_term, terms) {
  x <- lincom(model, terms)
  data.frame(
    table = table_id, specification = specification, group = group,
    term = display_term, estimate = unname(x[["est"]]),
    std_error = unname(x[["se"]]), p_value = unname(x[["p"]]),
    N = stats::nobs(model), stringsAsFactors = FALSE
  )
}
records <- list()
add_record <- function(table_id, specification, group, model,
                       display_term, terms) {
  records[[length(records) + 1L]] <<- record(
    table_id, specification, group, model, display_term, terms
  )
}

# ---- 5. A1: five crime categories discussed in Results ----------------------
message("Generating A1: five crime categories")
a1_models <- setNames(lapply(unname(CRIMES_A1), function(g) {
  fit_model(baseline, crime = g)
}), names(CRIMES_A1))

A1_ROWS <- c("Upset loss", "Upset loss x crime", "Within-group effect",
             "Close loss", "Upset win", "Predicted close", "Predicted loss")
a1_body <- list()
for (r in A1_ROWS) {
  vals <- c(r)
  for (g in names(CRIMES_A1)) {
    m <- a1_models[[g]]
    v <- unname(CRIMES_A1[[g]])
    terms <- switch(r,
                    "Upset loss" = "upset_loss",
                    "Upset loss x crime" = paste0("upset_loss:", v),
                    "Within-group effect" = c("upset_loss", paste0("upset_loss:", v)),
                    "Close loss" = "close_loss", "Upset win" = "upset_win",
                    "Predicted close" = "predicted_close", "Predicted loss" = "predicted_loss"
    )
    x <- lincom(m, terms)
    vals <- c(vals, fmt_result(x))
    add_record("A1", "Baseline", g, m, r, terms)
  }
  a1_body[[length(a1_body) + 1L]] <- vals
}
a1_body[[length(a1_body) + 1L]] <- c("Cases", vapply(a1_models,
                                                     function(m) fmt_n(stats::nobs(m)),
                                                     character(1)))
write_matrix_tex("table_A1_crime_types.tex",
                 "Crime-Type Heterogeneity", "tab:A1-crime-types",
                 names(CRIMES_A1), a1_body,
                 paste("Separate regressions by crime category; categories follow Ash et al.",
                       "(2025) and overlap: violent crime and murder are subsets of person crime.",
                       "The upset-loss coefficient applies outside the named crime group.",
                       "Within-group effect is its sum with the interaction.",
                       "All models contain the four other match-outcome controls, decision",
                       "calendar effects, and judge, charge, and court fixed effects.",
                       "Judge-clustered standard errors in parentheses.",
                       "*** p$<$0.01, ** p$<$0.05, * p$<$0.10."))

# ---- 6. A2: four judge-by-crime groups discussed in Results -----------------
message("Generating A2: four crime-by-judge-gender categories")
a2_models <- setNames(lapply(unname(CRIMES_A2), function(g) {
  fit_model(baseline, crime = g, joint = TRUE)
}), names(CRIMES_A2))
A2_ROWS <- c("Upset loss", "Upset loss x female judge",
             "Upset loss x crime", "Female judge x crime",
             "Upset loss x female judge x crime",
             "Male judges: within crime", "Female judges: within crime",
             "Female minus male: within crime",
             "Close loss", "Upset win", "Predicted close", "Predicted loss")
a2_body <- list()
for (r in A2_ROWS) {
  vals <- c(r)
  for (g in names(CRIMES_A2)) {
    m <- a2_models[[g]]
    v <- unname(CRIMES_A2[[g]])
    terms <- switch(r,
                    "Upset loss" = "upset_loss",
                    "Upset loss x female judge" = "upset_loss:judge_female",
                    "Upset loss x crime" = paste0("upset_loss:", v),
                    "Female judge x crime" = paste0("judge_female:", v),
                    "Upset loss x female judge x crime" = paste0("upset_loss:judge_female:", v),
                    "Male judges: within crime" = c("upset_loss", paste0("upset_loss:", v)),
                    "Female judges: within crime" = c("upset_loss", "upset_loss:judge_female",
                                                      paste0("upset_loss:", v),
                                                      paste0("upset_loss:judge_female:", v)),
                    "Female minus male: within crime" = c("upset_loss:judge_female",
                                                          paste0("upset_loss:judge_female:", v)),
                    "Close loss" = "close_loss", "Upset win" = "upset_win",
                    "Predicted close" = "predicted_close", "Predicted loss" = "predicted_loss"
    )
    x <- lincom(m, terms)
    vals <- c(vals, fmt_result(x))
    add_record("A2", "Baseline", g, m, r, terms)
  }
  a2_body[[length(a2_body) + 1L]] <- vals
}
a2_body[[length(a2_body) + 1L]] <- c("Cases", vapply(a2_models,
                                                     function(m) fmt_n(stats::nobs(m)),
                                                     character(1)))
write_matrix_tex("table_A2_judge_gender_crime.tex",
                 "Crime-Type Heterogeneity by Judge Gender", "tab:A2-judge-crime",
                 names(CRIMES_A2), a2_body,
                 paste("Each column is a separate judge-by-crime regression.",
                       "Male and female within-crime estimates use the complete clustered",
                       "covariance matrix. The female-minus-male difference within crime",
                       "is the sum of the upset-loss x female-judge and triple-interaction",
                       "coefficients; the triple interaction alone tests whether the gender",
                       "gap differs between this crime and other crimes.",
                       "Judge, charge, court and calendar effects and other match controls included.",
                       "Judge-clustered SE in parentheses.",
                       "*** p$<$0.01, ** p$<$0.05, * p$<$0.10."))

# ---- 7. A3: eight fixed-effects specifications -------------------------------
message("Generating A3: four fixed-effects specifications")
a3_body <- list()
for (sp in names(FE_SPECS)) {
  for (g in c("Overall", names(CRIMES_ROBUST))) {
    v <- if (g == "Overall") NULL else unname(CRIMES_ROBUST[[g]])
    m <- fit_model(baseline, fe_name = sp, crime = v)
    main <- lincom(m, "upset_loss")
    interaction <- if (is.null(v)) NULL else lincom(m, paste0("upset_loss:", v))
    within <- if (is.null(v)) NULL else within_crime(m, v)
    a3_body[[length(a3_body) + 1L]] <- c(
      sp, g, fmt_result(main),
      if (is.null(interaction)) "--" else fmt_result(interaction),
      if (is.null(within)) "--" else fmt_result(within),
      fmt_n(stats::nobs(m))
    )
    add_record("A3", sp, g, m, "Upset loss", "upset_loss")
    if (!is.null(v)) {
      add_record("A3", sp, g, m, "Upset loss x crime", paste0("upset_loss:", v))
      add_record("A3", sp, g, m, "Within-group effect",
                 c("upset_loss", paste0("upset_loss:", v)))
    }
  }
}
write_panel_tex("table_A3_fixed_effects.tex",
                "Sensitivity to Alternative Fixed-Effects Specifications", "tab:A3-fe",
                a3_body,
                c("Specification", "Group", "Upset loss", "Interaction",
                  "Within crime", "Cases"),
                paste("Each row is a separate regression with the four other match-outcome",
                      "controls and decision day-of-week, month and year effects.",
                      "Crime interactions and within-group effects come from each group's",
                      "own model. Where a specification has no charge fixed effects, the",
                      "crime main effect is included. All models cluster SE by",
                      "decision judge. Stars: *** p$<$0.01, ** p$<$0.05, * p$<$0.10."))

# ---- 8. A4: four expectation thresholds ------------------------------------
message("Generating A4: 52.5%, 55%, 60%, 65% cutoffs")
THRESHOLDS <- c(0.525, 0.55, 0.60, 0.65)
a4_body <- list()
upset_dates <- integer(length(THRESHOLDS))
for (i in seq_along(THRESHOLDS)) {
  cut <- THRESHOLDS[[i]]
  d <- if (cut == 0.55) baseline else reclassify_matches(baseline, cut)
  name <- paste0(format(cut * 100, trim = TRUE, nsmall = 1), "%")
  name_tex <- paste0(format(cut * 100, trim = TRUE, nsmall = 1), "\\%")
  tag <- sprintf("cut%.3f", cut)
  upset_dates[[i]] <- dplyr::n_distinct(d$decision_date[d$upset_loss == 1])
  for (g in c("Overall", names(CRIMES_ROBUST))) {
    v <- if (g == "Overall") NULL else unname(CRIMES_ROBUST[[g]])
    m <- fit_model(d, data_id = tag, crime = v)
    main <- lincom(m, "upset_loss")
    interaction <- if (is.null(v)) NULL else lincom(m, paste0("upset_loss:", v))
    within <- if (is.null(v)) NULL else within_crime(m, v)
    a4_body[[length(a4_body) + 1L]] <- c(
      name_tex, g, fmt_result(main),
      if (is.null(interaction)) "--" else fmt_result(interaction),
      if (is.null(within)) "--" else fmt_result(within),
      fmt_n(stats::nobs(m))
    )
    add_record("A4", name, g, m, "Upset loss", "upset_loss")
    if (!is.null(v)) {
      add_record("A4", name, g, m, "Upset loss x crime", paste0("upset_loss:", v))
      add_record("A4", name, g, m, "Within-group effect",
                 c("upset_loss", paste0("upset_loss:", v)))
    }
  }
}
write_panel_tex("table_A4_thresholds.tex",
                "Sensitivity to Match-Expectation Probability Thresholds", "tab:A4-thresholds",
                a4_body,
                c("Win cutoff", "Group", "Upset loss", "Interaction",
                  "Within crime", "Cases"),
                paste("Predicted wins are matches with implied win probabilities above the",
                      "listed cutoff; predicted losses fall below its complement.",
                      "Upset-loss exposure dates: 31 (52.5\\%), 22 (55\\%), 12 (60\\%),",
                      "and 6 (65\\%). Same judge, charge, court and calendar effects as",
                      "Table 4, with judge-clustered SE. Models estimated separately",
                      "for each crime group. Stars: *** p$<$0.01, ** p$<$0.05, * p$<$0.10."))

# ---- 9. Export audit CSVs and report validation ----------------------------
result_df <- do.call(rbind, records)
for (tab in c("A1", "A2", "A3", "A4")) {
  readr::write_csv(result_df[result_df$table == tab, ],
                   file.path(OUTPUT_DIR, paste0("table_", tab, "_estimates.csv")))
}
readr::write_csv(result_df, file.path(OUTPUT_DIR, "all_appendix_estimates.csv"))
readr::write_csv(
  data.frame(threshold = THRESHOLDS, upset_loss_dates = upset_dates),
  file.path(OUTPUT_DIR, "threshold_date_counts.csv")
)

# Compare against reported numbers (tolerances allow for rounding in the paper).
a1_petty  <- a1_models[["Petty theft"]]
a1_person <- a1_models[["Person crime"]]
a2_person <- a2_models[["Person crime"]]
base_main <- fit_model(baseline)

check_names <- c("Baseline cases", "Baseline main N", "A1 petty N", "A1 person N",
                 "A2 person N", "Main upset-loss coefficient",
                 "Petty within-group", "Person within-group",
                 "Male person-group effect", "Female person-group effect",
                 "52.5% upset-loss dates", "55% upset-loss dates",
                 "60% upset-loss dates", "65% upset-loss dates")
actual <- c(nrow(baseline), stats::nobs(base_main), stats::nobs(a1_petty),
            stats::nobs(a1_person), stats::nobs(a2_person),
            unname(stats::coef(base_main)[["upset_loss"]]),
            unname(within_crime(a1_petty, "petty_theft")[["est"]]),
            unname(within_crime(a1_person, "person_crime")[["est"]]),
            unname(male_within(a2_person, "person_crime")[["est"]]),
            unname(female_within(a2_person, "person_crime")[["est"]]),
            upset_dates)
expected <- c(13568, 13042, 10001, 10001, 9819,
              0.00142, -0.0815, 0.0551, 0.0564, 0.0566,
              31, 22, 12, 6)
tolerance <- c(rep(0, 5), rep(0.002, 5), rep(0, 4))
checks <- data.frame(check = check_names, actual = actual,
                     expected = expected, tolerance = tolerance)
checks$passed <- abs(checks$actual - checks$expected) <= checks$tolerance
readr::write_csv(checks, file.path(OUTPUT_DIR, "validation_checks.csv"))
print(checks, row.names = FALSE)
if (!isTRUE(all(checks$passed))) {
  warning("Some results differ from the paper. See validation_checks.csv.")
}
if (length(missing_coefficients)) {
  writeLines(unique(missing_coefficients),
             file.path(OUTPUT_DIR, "unavailable_coefficients.txt"))
  warning("Some coefficients were dropped/collinear; see unavailable_coefficients.txt")
}
message("DONE: four LaTeX tables and audit CSVs saved to ", OUTPUT_DIR)
