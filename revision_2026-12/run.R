# Reproduce the revision from a local workbook. No downloads or package installation.
# Usage: Rscript --vanilla run.R /path/to/workbook.xlsx /path/to/new-output
args <- commandArgs(trailingOnly=TRUE)
if (length(args)!=2L || !file.exists(args[1])) stop("Supply workbook and new output directory")
output_folder <- args[2]
if (file.exists(output_folder)) stop("Choose a new output directory")
pkgs <- c("readxl","dplyr","VIM","leaps","pmsampsize","Hmisc")
for(pkg in pkgs) if(!requireNamespace(pkg,quietly=TRUE)) stop("Missing package: ",pkg)
suppressPackageStartupMessages(library(dplyr))
SEED <- 42L
N_BOOTSTRAP <- 2000L
set.seed(SEED)
# The documented complete-record split depends on the analysis fields,
# including both time points. T1_observed and T1_missing use outcomes only.
raw_input <- readxl::read_xlsx(args[1], na="NA", sheet=1)
df <- raw_input
# The order matters for sequential kNN imputation.
df <- df %>% dplyr::select(
  workinghours,
  occupation,
  paindetect1_t0,
  paindetect2_t0,
  paindetect3_t0,
  paindetect1_t1,
  paindetect2_t1,
  paindetect3_t1,
  paindetectnrs_mean_t0,
  paindetectnrs_mean_t1,
  paindetect_totalscore_t0,
  paindetect_totalscore_t1,
  ndiscore_percent_t0,
  ndiscore_percent_t1,
  disability_t0,
  disability_t1,
  age, sex, medication, care,
  cmsz_faults_l,
  cmsz_faults_r,
  cmsz_time_l,
  cmsz_time_r,
  headeye_number_pos,
  rom_flex1,
  rom_flex2,
  rom_ext1,
  rom_ext2,
  rom_rot_r1,
  rom_rot_r2,
  rom_rot_l1,
  rom_rot_l2,
  mc_s_plane,
  pin10_c2_l, pin10_c2_r,
  pin2_c2_r, pin2_c2_l,
  pin10_trap_l, pin10_trap_r,
  pin2_trap_r, pin2_trap_l,
  jpe_l1, jpe_l2, jpe_l3,
  jpe_r1, jpe_r2, jpe_r3,
  recurrentpain_t0,
  recurrentpain_t1
)

# JPE is the sum of the two mean absolute angular errors.
# Input deviations in cm, analysis reference distance 100 cm.
Degree <- function(x) atan(x/100)*180/pi
df$degree_r1 <- Degree(df$jpe_r1)
df$degree_r2 <- Degree(df$jpe_r2)
df$degree_r3 <- Degree(df$jpe_r3)
df$degree_l1 <- Degree(df$jpe_l1)
df$degree_l2 <- Degree(df$jpe_l2)
df$degree_l3 <- Degree(df$jpe_l3)
df$degree_r_AE <- rowMeans(abs(df[,c("degree_r1",
                                     "degree_r2",
                                     "degree_r3")]))
df$degree_l_AE <- rowMeans(abs(df[,c("degree_l1",
                                     "degree_l2",
                                     "degree_l3")]))
df$jpe <- df$degree_l_AE+ df$degree_r_AE
df$wur_c2_l <- ((df$pin10_c2_l + 1)/(df$pin2_c2_l + 1))
df$wur_c2_r <- ((df$pin10_c2_r + 1)/(df$pin2_c2_r + 1))
df$wur_c2 <- (df$wur_c2_l + df$wur_c2_r) / 2
df$wur_trap_l <- ((df$pin10_trap_l + 1)/(df$pin2_trap_l + 1))
df$wur_trap_r <- ((df$pin10_trap_r + 1)/(df$pin2_trap_r + 1))

df$wur_trap <- (df$wur_trap_l + df$wur_trap_r) / 2   # mean of both sides, as for C2
df$rom_flex_mean <- rowMeans(df[,c("rom_flex1",
                                   "rom_flex2")], na.rm = TRUE)
df$rom_ext_mean <- rowMeans(df[,c("rom_ext1",
                                  "rom_ext2")], na.rm = TRUE)
df$rom_rot_r_mean <- rowMeans(df[,c("rom_rot_r1",
                                    "rom_rot_r2")], na.rm = TRUE)
df$rom_rot_l_mean <- rowMeans(df[,c("rom_rot_l1",
                                    "rom_rot_l2")], na.rm = TRUE)
df$sum_rom <- df$rom_ext_mean + df$rom_flex_mean +
  df$rom_rot_l_mean + df$rom_rot_r_mean
df$cmsz_mean_faults <- rowMeans(df[,c("cmsz_faults_l",
                                      "cmsz_faults_r")], na.rm = TRUE)
df$cmsz_mean_time <- rowMeans(df[,c("cmsz_time_l",
                                    "cmsz_time_r")], na.rm = TRUE)
Hmisc::label(df$paindetect1_t0) <- "Current pain (0-10) at T0"
Hmisc::label(df$paindetect2_t0) <- "Strongest pain last 2 weeks (0-10) at T0"
Hmisc::label(df$paindetect3_t0) <- "Average pain severity last 2 weeks (0-10) at T0"
Hmisc::label(df$paindetect1_t1) <- "Current pain (0-10) at T1"
Hmisc::label(df$paindetect2_t1) <- "Strongest pain last 2 weeks (0-10) at T1"
Hmisc::label(df$paindetect3_t1) <- "Average pain severity last 2 weeks (0-10) at T1"
Hmisc::label(df$paindetectnrs_mean_t0) <- "Mean pain intensity at T0"
Hmisc::label(df$paindetectnrs_mean_t1) <- "Mean pain intensity at T1"
Hmisc::label(df$paindetect_totalscore_t0) <- "Total PainDetect score at T0"
Hmisc::label(df$paindetect_totalscore_t1) <- "Total PainDetect score at T1"
Hmisc::label(df$disability_t0) <- "Disability T0"
Hmisc::label(df$disability_t1) <- "Disability T1"
Hmisc::label(df$age) <- "Age (years)"
df$sex <- factor(df$sex,
                 levels = c(1, 2),
                 labels = c("male", "female")
)
Hmisc::label(df$sex) <- "Sex (male/female)"
Hmisc::label(df$medication) <- "Medication usage"
Hmisc::label(df$care) <- "Care"
Hmisc::label(df$rom_ext_mean) <- "Range of motion: Extension (mean of 2 measurements)"
Hmisc::label(df$rom_rot_r_mean) <- "Range of motion: Right rotation (mean of 2 measurements)"
Hmisc::label(df$rom_rot_l_mean) <- "Range of motion: Left rotation (mean of 2 measurements)"
Hmisc::label(df$rom_flex_mean) <- "Range of motion: Flexion (mean of 2 measurements)"
Hmisc::label(df$sum_rom)<- " Total sum of Range of motion"
Hmisc::label(df$wur_c2_r) <- "Wind-up ratio at C2 (right)"
Hmisc::label(df$wur_c2_l) <- "Wind-up ratio at C2 (left)"
Hmisc::label(df$wur_c2)<- "Wind-up ratio at C2"
Hmisc::label(df$wur_trap_r) <- "Wind-up ratio at M. trapezius (right)"
Hmisc::label(df$wur_trap_l) <- "Wind-up ratio at M. trapezius (left)"
Hmisc::label(df$wur_trap)<- "Wind-up ratio at M. trapezius"
Hmisc::label(df$recurrentpain_t0) <- "Recurrent pain episodes at T0 (0-3)"
Hmisc::label(df$recurrentpain_t1) <- "Recurrent pain episodes at T1 (0-3)"
Hmisc::label(df$mc_s_plane) <- "Movement Control tests (sagittal plane, 0-4)"
Hmisc::label(df$cmsz_mean_faults) <- "Movement accuracy"
Hmisc::label(df$cmsz_mean_time) <- "Time for movement accuracy test (seconds)"
Hmisc::label(df$headeye_number_pos) <- "Head-eye movement control: Number of positive tests (0-5)"
Hmisc::label(df$degree_r_AE) <- "Joint Position Error: Absolute error in right rotation (degrees)"
Hmisc::label(df$degree_l_AE) <- "Joint Position Error: Absolute error in left rotation (degrees)"
Hmisc::label(df$workinghours) <- "Working hours per week"
df$occupation <- factor(df$occupation,
                        levels = 1:7,
                        labels = c(
                          "part-time",
                          "full-time",
                          "looking for work",
                          "in training",
                          "housewife/househusband",
                          "disabled/partially disabled",
                          "retired"
                        )
)
df$any_missing <- ifelse(rowSums(is.na(df)) > 0, 1, 0)
df$any_missing <- factor(df$any_missing,
                         levels = c(0, 1),
                         labels = c("No missing values", "Any missing values")
)
df$missingness_percent <- rowSums(is.na(df))/ncol(df)*100

data_recruited <- df
df <- dplyr::filter(df, missingness_percent <= 30)
data_analysed <- df
set.seed(SEED)
df_imp <- VIM::kNN(df)
data_imputed <- df_imp
coef_to_vars <- function(coef_names, candidate_vars) {
  hits <- vapply(candidate_vars, function(v)
    any(coef_names == v | startsWith(coef_names, v)), logical(1))
  candidate_vars[hits]
}
select_bic <- function(data, outcome, cand) {
  d  <- data[, c(outcome, cand)]
  rf <- leaps::regsubsets(reformulate(cand, outcome), data = d,
                          nbest = 1, nvmax = length(cand))
  cf <- coef(rf, id = which.min(summary(rf)$bic))
  vars <- coef_to_vars(names(cf)[-1], cand)
  if (length(vars) == 0) vars <- "1"
  lm(reformulate(vars, outcome), data = d)
}

# robust predict: factor levels unseen during fitting -> reference level
safe_predict <- function(model, newdata) {
  xl <- model$xlevels
  for (v in names(xl)) if (v %in% names(newdata)) {
    x <- as.character(newdata[[v]]); x[!x %in% xl[[v]]] <- xl[[v]][1]
    newdata[[v]] <- factor(x, levels = xl[[v]])
  }
  predict(model, newdata = newdata)
}

r2_of <- function(model, newdata, outcome) {
  y <- newdata[[outcome]]; p <- safe_predict(model, newdata)
  1 - sum((y - p)^2) / sum((y - mean(y))^2)
}

validate_bic <- function(data, outcome, cand, B = 500, seed = 42) {
  set.seed(seed)
  dat <- data
  n   <- nrow(dat)
  m_app  <- select_bic(dat, outcome, cand)
  r2_app <- r2_of(m_app, dat, outcome)
  opt <- slopes <- rep(NA_real_, B)
  for (b in 1:B) {
    boot <- dat[sample(n, n, replace = TRUE), ]
    m_b  <- tryCatch(select_bic(boot, outcome, cand), error = function(e) NULL)
    if (is.null(m_b)) next
    opt[b]    <- r2_of(m_b, boot, outcome) - r2_of(m_b, dat, outcome)
    p_orig    <- safe_predict(m_b, dat)
    slopes[b] <- tryCatch(coef(lm(dat[[outcome]] ~ p_orig))[2],
                          error = function(e) NA_real_)
  }
  optimism <- mean(opt, na.rm = TRUE)
  data.frame(
    outcome           = outcome,
    final_model       = paste(deparse(formula(m_app)), collapse = ""),
    r2_apparent       = round(r2_app, 3),
    optimism          = round(optimism, 3),
    r2_corrected      = round(r2_app - optimism, 3),
    calibration_slope = round(mean(slopes, na.rm = TRUE), 3),
    B_ok              = sum(!is.na(opt)),
    stringsAsFactors  = FALSE
  )
}

# Candidate pools including the baseline outcome
cand1 <- c("disability_t0", "age", "sex", "wur_c2", "wur_trap",
           "cmsz_mean_faults", "cmsz_mean_time", "headeye_number_pos",
           "sum_rom", "jpe", "mc_s_plane", "recurrentpain_t0")
cand2 <- c("paindetect2_t0", "age", "sex", "wur_c2", "wur_trap",
           "cmsz_mean_faults", "cmsz_mean_time", "headeye_number_pos",
           "sum_rom", "jpe", "mc_s_plane", "recurrentpain_t0")
cand3 <- c("paindetect3_t0", "age", "sex", "wur_c2", "wur_trap",
           "cmsz_mean_faults", "cmsz_mean_time", "headeye_number_pos",
           "sum_rom", "jpe", "mc_s_plane", "recurrentpain_t0")

validation_results <- rbind(
  validate_bic(df_imp, "disability_t1",  cand1, B = 500),
  validate_bic(df_imp, "paindetect2_t1", cand2, B = 500),
  validate_bic(df_imp, "paindetect3_t1", cand3, B = 500)
)

stopifnot(nrow(data_recruited) == 156,
          nrow(data_analysed)  == 152,
          nrow(data_imputed)   == 152,
          exists("select_bic"), exists("validate_bic"), exists("cand1"))

dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)


# 3. The six models of the manuscript ------------------------------------------
#
# Tables 3 and 5: the baseline value of the outcome is a candidate predictor.
# Tables 4 and 6: the same selection without the baseline value of the outcome.

models <- list(
  list(id         = "T3_disability_with_baseline",
       label      = "Disability (%), with baseline",
       outcome    = "disability_t1",
       candidates = cand1),
  list(id         = "T4_disability_no_baseline",
       label      = "Disability (%), without baseline",
       outcome    = "disability_t1",
       candidates = setdiff(cand1, "disability_t0")),
  list(id         = "T5_average_pain_with_baseline",
       label      = "Average pain (NRS), with baseline",
       outcome    = "paindetect3_t1",
       candidates = cand3),
  list(id         = "T5_strongest_pain_with_baseline",
       label      = "Strongest pain (NRS), with baseline",
       outcome    = "paindetect2_t1",
       candidates = cand2),
  list(id         = "T6_average_pain_no_baseline",
       label      = "Average pain (NRS), without baseline",
       outcome    = "paindetect3_t1",
       candidates = setdiff(cand3, "paindetect3_t0")),
  list(id         = "T6_strongest_pain_no_baseline",
       label      = "Strongest pain (NRS), without baseline",
       outcome    = "paindetect2_t1",
       candidates = setdiff(cand2, "paindetect2_t0"))
)
names(models) <- sapply(models, function(model) model$id)

outcomes        <- c("disability_t1", "paindetect2_t1", "paindetect3_t1")
model_variables <- unique(c(outcomes, cand1, cand2, cand3))

# The model variables, grouped by the part of the assessment they come from
baseline_questionnaire <- c("disability_t0", "paindetect2_t0", "paindetect3_t0",
                            "recurrentpain_t0", "age", "sex")
physical_examination   <- c("wur_c2", "wur_trap", "cmsz_mean_faults", "cmsz_mean_time",
                            "headeye_number_pos", "sum_rom", "jpe", "mc_s_plane")


# 4. Small helper functions ----------------------------------------------------

save_table <- function(table, file_name) {
  write.csv(table, file.path(output_folder, file_name), row.names = FALSE)
}

# Names of the predictors in a fitted linear model
predictors_of <- function(fit) {
  attr(terms(fit), "term.labels")
}

# Number of missing values per participant in a set of variables
count_missing <- function(data, variables) {
  rowSums(is.na(data[, variables, drop = FALSE]))
}

# Number of regression parameters among the candidate predictors.
# A categorical predictor with k categories counts as k - 1 parameters.
count_candidate_parameters <- function(outcome, candidates) {
  data          <- data_imputed[, c(outcome, candidates)]
  design_matrix <- model.matrix(reformulate(candidates, outcome), data)
  ncol(design_matrix) - 1     # minus the intercept
}

# Stacks the tables of several models into one table
stack_tables <- function(list_of_tables) {
  do.call(rbind, list_of_tables)
}


# =============================================================================
# A. Missing data
# =============================================================================

# A1. The participants who were excluded --------------------------------------

excluded <- data_recruited[data_recruited$missingness_percent > 30, ]
excluded <- excluded[order(-excluded$missingness_percent), ]

all_variables      <- setdiff(names(data_recruited), "missingness_percent")
followup_variables <- grep("_t1$", all_variables, value = TRUE)
other_variables    <- setdiff(all_variables, followup_variables)

A_excluded <- data.frame(
  excluded_participant                  = seq_len(nrow(excluded)),  # running number, not the study ID
  missing_percent_all_variables         = round(excluded$missingness_percent, 1),
  n_missing_of_6_baseline_questionnaire = count_missing(excluded, baseline_questionnaire),
  n_missing_of_8_physical_tests_t0      = count_missing(excluded, physical_examination),
  n_missing_of_3_outcomes_t1            = count_missing(excluded, outcomes),
  n_missing_of_all_t1_variables         = count_missing(excluded, followup_variables),
  n_t1_variables                        = length(followup_variables),
  n_missing_of_all_other_variables      = count_missing(excluded, other_variables),
  n_other_variables                     = length(other_variables)
)
# No participant-level export.

# A2. How many values were imputed in each model variable ---------------------

A_imputed <- data.frame(
  variable   = model_variables,
  n_analysed = nrow(data_analysed),
  n_observed = sapply(model_variables, function(v) sum(!is.na(data_analysed[[v]]))),
  n_imputed  = sapply(model_variables, function(v) sum(is.na(data_analysed[[v]]))),
  row.names  = NULL
)
A_imputed$percent_imputed <- round(100 * A_imputed$n_imputed / A_imputed$n_analysed, 1)
save_table(A_imputed, "A_imputed_values_per_model_variable.csv")

# Occupation is not a candidate predictor. The number of participants per
# category shows how small some of the categories are.
A_occupation <- as.data.frame(table(occupation = data_analysed$occupation, useNA = "always"),
                              responseName = "n_analysed")
save_table(A_occupation, "A_occupation_categories.csv")

# A3. Participant flow --------------------------------------------------------

outcomes_observed          <- complete.cases(data_analysed[, outcomes])
all_model_values_observed  <- complete.cases(data_analysed[, model_variables])
no_baseline_questionnaire  <- count_missing(data_analysed, baseline_questionnaire) ==
                                length(baseline_questionnaire)

A_flow <- data.frame(
  quantity = c(
    "Recruited",
    "Excluded: more than 30% of all analysis variables missing",
    "Analysed (kNN-imputed)",
    "Analysed with all three T1 outcomes observed",
    "Analysed with at least one T1 outcome imputed",
    "Analysed with complete observed data on all model variables",
    "Analysed without any baseline questionnaire value (all 6 imputed)",
    "... of these, T1 outcomes also imputed",
    "Largest share of missing values in an analysed participant (%)",
    "Share of imputed cells among the model variables (%)",
    "k of the kNN imputation (VIM default)"),
  value = c(
    nrow(data_recruited),
    nrow(excluded),
    nrow(data_analysed),
    sum(outcomes_observed),
    sum(!outcomes_observed),
    sum(all_model_values_observed),
    sum(no_baseline_questionnaire),
    sum(no_baseline_questionnaire & !outcomes_observed),
    round(max(data_analysed$missingness_percent), 1),
    round(100 * mean(is.na(data_analysed[, model_variables])), 1),
    formals(VIM::kNN)$k)
)
save_table(A_flow, "A_participant_flow.csv")

# A4. Which parts of the assessment are available? ----------------------------
#
# The 30% rule counts columns of the data set. This table shows what the rule
# means in terms of the assessment: for each combination of available parts it
# gives the number of participants and how many of them were analysed.

# "complete", "partly missing" or "all missing" for a set of variables
describe_part <- function(data, variables) {
  n_missing <- count_missing(data, variables)
  ifelse(n_missing == 0, "complete",
         ifelse(n_missing == length(variables), "all missing", "partly missing"))
}

assessment_parts <- data.frame(
  baseline_questionnaire = describe_part(data_recruited, baseline_questionnaire),
  physical_examination   = describe_part(data_recruited, physical_examination),
  followup_outcomes      = describe_part(data_recruited, outcomes),
  missing_percent        = data_recruited$missingness_percent,
  analysed               = data_recruited$missingness_percent <= 30
)

A_patterns <- assessment_parts %>%
  dplyr::group_by(baseline_questionnaire, physical_examination, followup_outcomes) %>%
  dplyr::summarise(
    n_participants             = dplyr::n(),
    n_analysed_30_percent_rule = sum(analysed),
    lowest_missing_percent     = round(min(missing_percent), 1),
    highest_missing_percent    = round(max(missing_percent), 1),
    .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(n_participants)) %>%
  as.data.frame()
save_table(A_patterns, "A_missingness_pattern_by_assessment_part.csv")


# =============================================================================
# B. BIC of the best model of each size
# =============================================================================
#
# The selection was not limited to three predictors. This table shows the best
# model with 1, 2, 3, ... parameters and its BIC, so that the reader can see
# where the minimum lies and how flat the BIC is around it.

bic_by_model_size <- function(model) {
  data <- data_imputed[, c(model$outcome, model$candidates)]

  search <- leaps::regsubsets(
    reformulate(model$candidates, model$outcome),
    data  = data,
    nbest = 1,
    nvmax = count_candidate_parameters(model$outcome, model$candidates))
  result <- summary(search)

  # result$which has one row per model size and one column per parameter
  parameter_names <- colnames(result$which)[-1]
  terms_in_model  <- apply(result$which[, -1, drop = FALSE], 1,
                           function(is_in) paste(parameter_names[is_in], collapse = " + "))

  data.frame(
    model             = model$label,
    n_terms           = seq_along(result$bic),
    BIC_vs_null       = round(result$bic, 2),
    delta_BIC_vs_best = round(result$bic - min(result$bic), 2),
    adj_R2            = round(result$adjr2, 3),
    terms             = terms_in_model,
    row.names         = NULL)
}

B_bic <- stack_tables(lapply(models, bic_by_model_size))
save_table(B_bic, "B_BIC_by_model_size.csv")


# =============================================================================
# D. Bootstrap internal validation
# =============================================================================
#
# The predictors were chosen from the data, so the apparent R2 is too
# optimistic. Following Harrell, the COMPLETE selection is repeated in every
# bootstrap resample. This gives
#   - the optimism of the R2 and the optimism-corrected R2,
#   - the mean slope from regressing the original response on bootstrap predictions,
#   - how often each candidate predictor is selected,
#   - how often the final model as a whole is selected again,
#   - percentile intervals for the coefficients of the final model.
#
# For comparison the optimism is also computed WITHOUT repeating the selection,
# that is, as if the predictors of the final model had been fixed in advance.
# This comparison shows how much optimism is due to the selection. It is not a
# valid internal validation of a model whose predictors were selected.

# D1. The resampling itself ---------------------------------------------------

bootstrap_model <- function(model, n_resamples = N_BOOTSTRAP, seed = SEED) {

  set.seed(seed)   # same seed and resampling order as validate_bic() in the main script

  outcome    <- model$outcome
  candidates <- model$candidates
  data       <- data_imputed
  n          <- nrow(data)

  # The model selected in the original data
  final_fit        <- select_bic(data, outcome, candidates)
  final_predictors <- predictors_of(final_fit)

  # One entry (or row) per resample
  was_selected  <- matrix(FALSE, n_resamples, length(candidates),
                          dimnames = list(NULL, candidates))
  n_predictors  <- rep(NA_real_, n_resamples)
  selected_set  <- rep(NA_character_, n_resamples)   # selected predictors as one text
  same_as_final <- rep(NA, n_resamples)
  optimism      <- rep(NA_real_, n_resamples)
  slope         <- rep(NA_real_, n_resamples)
  optimism_fixed_predictors <- rep(NA_real_, n_resamples)
  refitted_coefficients <- matrix(NA_real_, n_resamples, length(coef(final_fit)),
                                  dimnames = list(NULL, names(coef(final_fit))))

  for (b in seq_len(n_resamples)) {

    resample <- data[sample(n, n, replace = TRUE), ]

    # (1) Repeat the whole selection in the resample
    fit_b <- tryCatch(select_bic(resample, outcome, candidates),
                      error = function(e) NULL)

    if (!is.null(fit_b)) {
      predictors_b      <- predictors_of(fit_b)
      was_selected[b, ] <- candidates %in% predictors_b
      n_predictors[b]   <- length(predictors_b)
      selected_set[b]   <- paste(sort(predictors_b), collapse = " + ")
      same_as_final[b]  <- setequal(predictors_b, final_predictors)

      # Optimism: R2 in the resample minus R2 of the same model in the original data
      optimism[b] <- r2_of(fit_b, resample, outcome) - r2_of(fit_b, data, outcome)

      # Calibration slope: observed outcome regressed on the predictions
      # of the resample model for the original data
      predicted <- safe_predict(fit_b, data)
      slope[b]  <- tryCatch(coef(lm(data[[outcome]] ~ predicted))[2],
                            error = function(e) NA_real_)
    }

    # (2) Refit the final model in the resample, without a new selection
    refit_b        <- lm(formula(final_fit), data = resample)
    coefficients_b <- coef(refit_b)
    refitted_coefficients[b, names(coefficients_b)] <- coefficients_b
    optimism_fixed_predictors[b] <- r2_of(refit_b, resample, outcome) -
                                    r2_of(refit_b, data, outcome)
  }

  list(model = model, data = data, final_fit = final_fit,
       was_selected = was_selected, n_predictors = n_predictors,
       selected_set = selected_set, same_as_final = same_as_final,
       optimism = optimism, slope = slope,
       optimism_fixed_predictors = optimism_fixed_predictors,
       refitted_coefficients = refitted_coefficients)
}

# D2. Performance of each model -----------------------------------------------

performance_table <- function(boot) {
  model     <- boot$model
  final_fit <- boot$final_fit
  used      <- !is.na(boot$optimism)       # resamples in which the selection worked

  r2_apparent   <- r2_of(final_fit, boot$data, model$outcome)
  mean_optimism <- mean(boot$optimism[used])

  # How often was each combination of predictors selected? (most frequent first)
  combinations      <- sort(table(boot$selected_set[used]), decreasing = TRUE)
  final_count       <- sum(boot$same_as_final[used])

  # Resamples in which all predictors of the final model were selected,
  # alone or together with others
  all_final_selected <- rowSums(
    boot$was_selected[used, predictors_of(final_fit), drop = FALSE]) ==
    length(predictors_of(final_fit))

  # F test of the final model against the model without predictors, as in the
  # notes of Tables 3 to 6: F statistic, its two degrees of freedom, exact p value
  f_test    <- summary(final_fit)$fstatistic
  f_p_value <- pf(f_test[1], f_test[2], f_test[3], lower.tail = FALSE)

  # R2 values and slopes are kept with four decimals, so that tables with two
  # decimals are rounded only once
  data.frame(
    model                        = model$label,
    n                            = nrow(boot$data),
    candidate_parameters         = count_candidate_parameters(model$outcome, model$candidates),
    selected_model               = paste(predictors_of(final_fit), collapse = " + "),
    SD_outcome                   = round(sd(boot$data[[model$outcome]]), 2),
    residual_SD_final_model      = round(summary(final_fit)$sigma, 2),
    R2_apparent                  = round(r2_apparent, 4),
    adj_R2_apparent              = round(summary(final_fit)$adj.r.squared, 4),
    F_statistic                  = round(unname(f_test[1]), 2),
    F_df_model                   = unname(f_test[2]),
    F_df_residual                = unname(f_test[3]),
    F_p_value                    = signif(unname(f_p_value), 3),
    optimism                     = round(mean_optimism, 4),
    R2_corrected                 = round(r2_apparent - mean_optimism, 4),
    calibration_slope            = round(mean(boot$slope, na.rm = TRUE), 4),
    resamples_used               = sum(used),
    R2_corrected_if_predictors_were_fixed =
      round(r2_apparent - mean(boot$optimism_fixed_predictors), 4),
    percent_resamples_same_model = round(100 * final_count / sum(used), 2),
    rank_of_final_model          = 1 + sum(combinations > final_count),
    n_different_models           = length(combinations),
    percent_most_frequent_model  = round(100 * max(combinations) / sum(used), 2),
    most_frequent_model          = names(combinations)[1],
    percent_all_final_predictors_selected = round(100 * mean(all_final_selected), 2),
    median_n_predictors          = median(boot$n_predictors[used]),
    n_predictors_q10             = unname(quantile(boot$n_predictors[used], 0.10)),
    n_predictors_q90             = unname(quantile(boot$n_predictors[used], 0.90)),
    # section F compares the first 500 resamples against validate_bic()
    optimism_first_500           = round(mean(boot$optimism[1:500], na.rm = TRUE), 3))
}

# D3. How often each candidate predictor was selected -------------------------

selection_table <- function(boot) {
  model <- boot$model
  used  <- !is.na(boot$optimism)

  table <- data.frame(
    model            = model$label,
    candidate        = model$candidates,
    in_final_model   = model$candidates %in% predictors_of(boot$final_fit),
    selected_percent = round(100 * colMeans(boot$was_selected[used, , drop = FALSE]), 2),
    row.names        = NULL)
  table[order(-table$selected_percent), ]
}

# D4. Coefficients of the final model with two kinds of intervals -------------
#
# The p value is the one of the t test in the final model, as in Tables 3 to 6
# of the submitted manuscript. It is kept exact (rounded to three leading
# digits) and is not compared with a threshold. It treats the final model as
# if it had been specified in advance. It therefore does not account for the
# selection of the predictors and tends to be too small.

coefficient_table <- function(boot) {
  final_fit        <- boot$final_fit
  model_based_ci   <- confint(final_fit)
  p_values         <- summary(final_fit)$coefficients[, "Pr(>|t|)"]
  percentile_low   <- apply(boot$refitted_coefficients, 2, quantile, 0.025, na.rm = TRUE)
  percentile_high  <- apply(boot$refitted_coefficients, 2, quantile, 0.975, na.rm = TRUE)

  table <- data.frame(
    model             = boot$model$label,
    term              = names(coef(final_fit)),
    estimate          = round(coef(final_fit), 4),
    ci_model_low      = round(model_based_ci[, 1], 4),
    ci_model_high     = round(model_based_ci[, 2], 4),
    p_value           = signif(p_values, 3),
    ci_boot_low       = round(percentile_low, 4),
    ci_boot_high      = round(percentile_high, 4),
    shrunken_estimate = NA_real_,
    row.names         = NULL)

  # Uniform shrinkage: all slopes multiplied by the calibration slope
  # (the intercept is left out)
  calibration_slope <- mean(boot$slope, na.rm = TRUE)
  table$shrunken_estimate[-1] <- round(calibration_slope * coef(final_fit)[-1], 4)
  table
}

# D5. Run it for the six models -----------------------------------------------

bootstrap_results <- lapply(models, bootstrap_model)

D_performance  <- stack_tables(lapply(bootstrap_results, performance_table))
D_selection    <- stack_tables(lapply(bootstrap_results, selection_table))
D_coefficients <- stack_tables(lapply(bootstrap_results, coefficient_table))

save_table(D_performance,  "D_bootstrap_performance.csv")
save_table(D_selection,    "D_bootstrap_selection_frequencies.csv")
save_table(D_coefficients, "D_final_model_coefficients_with_bootstrap_intervals.csv")


# =============================================================================
# C. Sample size criteria of Riley et al.
# =============================================================================
#
# Riley et al., Stat Med 2019;38:1262 and BMJ 2020;368:m441, implemented in the
# R package pmsampsize. The calculation needs the number of CANDIDATE
# parameters (the predictors were selected from the data) and an R2. Two R2
# values are used for each model:
#   - the adjusted R2 of the model with all candidates,
#   - the optimism-corrected R2 of the selected model (from section D).

# Expected shrinkage for a given sample size (expression used in pmsampsize)
expected_shrinkage <- function(n, n_parameters, r2) {
  1 + (n_parameters - 2) /
    (n * log(1 - ((r2 * (n - n_parameters - 1)) + n_parameters) / (n - 1)))
}

sample_size_criteria <- function(model, performance) {
  data         <- data_imputed[, c(model$outcome, model$candidates)]
  n            <- nrow(data)
  y            <- data[[model$outcome]]
  n_parameters <- count_candidate_parameters(model$outcome, model$candidates)

  full_fit    <- lm(reformulate(model$candidates, model$outcome), data = data)
  r2_full     <- summary(full_fit)$adj.r.squared
  r2_selected <- max(performance$R2_corrected, 0.01)   # pmsampsize needs R2 > 0

  criteria_for <- function(r2, description) {
    invisible(capture.output(
      result <- pmsampsize::pmsampsize(
        type = "c", rsquared = r2, parameters = n_parameters,
        intercept = mean(y), sd = sd(y), shrinkage = 0.9)))
    criteria <- result$results_table

    data.frame(
      model                             = model$label,
      n_available                       = n,
      candidate_parameters              = n_parameters,
      R2_used                           = description,
      R2_value                          = round(r2, 4),
      n_crit1_shrinkage_0.9             = criteria[1, "Samp_size"],
      n_crit2_R2_difference_0.05        = criteria[2, "Samp_size"],
      n_crit3_residual_SD               = criteria[3, "Samp_size"],
      n_crit4_mean_outcome              = criteria[4, "Samp_size"],
      n_required                        = result$sample_size,
      expected_shrinkage_at_n_available = round(expected_shrinkage(n, n_parameters, r2), 4),
      bootstrap_calibration_slope       = performance$calibration_slope)
  }

  rbind(criteria_for(r2_full,     "adjusted R2 of the model with all candidates"),
        criteria_for(r2_selected, "optimism-corrected R2 of the selected model"))
}

C_riley <- stack_tables(lapply(models, function(model) {
  sample_size_criteria(model, performance_table(bootstrap_results[[model$id]]))
}))
save_table(C_riley, "C_sample_size_criteria_Riley.csv")


# =============================================================================
# E. Sensitivity: the final models without imputed values
# =============================================================================
#
# The imputation is a single imputation, so imputed values are treated like
# observed ones. As a check, each final model is refitted
#   - in the participants whose outcome was observed (predictors still imputed),
#   - in the participants without any imputed value in the model (complete cases).
# The BIC selection is also repeated in each of these samples.

sensitivity_table <- function(model) {
  outcome    <- model$outcome
  candidates <- model$candidates
  final_fit  <- bootstrap_results[[model$id]]$final_fit

  # kNN() adds a column "<variable>_imp" that marks the imputed values
  outcome_was_imputed <- data_imputed[[paste0(outcome, "_imp")]]
  stopifnot(!is.null(outcome_was_imputed))

  data_outcome_observed <- data_imputed[!outcome_was_imputed, ]
  nothing_missing       <- complete.cases(data_analysed[, c(outcome, candidates)])
  data_complete_cases   <- data_analysed[nothing_missing, ]

  refit_in <- function(data, analysis) {
    fit <- lm(formula(final_fit), data = data)
    ci  <- confint(fit)
    selected_here <- tryCatch(
      paste(predictors_of(select_bic(data, outcome, candidates)), collapse = " + "),
      error = function(e) NA_character_)

    data.frame(
      model     = model$label,
      analysis  = analysis,
      n         = nobs(fit),
      term      = names(coef(fit)),
      estimate  = round(coef(fit), 4),
      ci_low    = round(ci[, 1], 4),
      ci_high   = round(ci[, 2], 4),
      adj_R2    = round(summary(fit)$adj.r.squared, 4),
      BIC_selection_in_this_sample = selected_here,
      row.names = NULL)
  }

  rbind(refit_in(data_imputed,          "main analysis (kNN-imputed, n = 152)"),
        refit_in(data_outcome_observed, "outcome observed (predictors kNN-imputed)"),
        refit_in(data_complete_cases,   "complete cases (no imputed values)"))
}

E_sensitivity <- stack_tables(lapply(models, sensitivity_table))
save_table(E_sensitivity, "E_sensitivity_imputation.csv")


# =============================================================================
# F. Check against the validation in the main script
# =============================================================================
#
# The main script validates the three models with baseline value using 500
# resamples and the same seed. The mean optimism over our first 500 resamples
# has to be exactly the same. If not, the script stops here.

main_models <- c("T3_disability_with_baseline",
                 "T5_average_pain_with_baseline",
                 "T5_strongest_pain_with_baseline")

optimism_here <- data.frame(
  outcome                 = sapply(models[main_models], function(model) model$outcome),
  optimism_first_500_here = D_performance[main_models, "optimism_first_500"])

optimism_main_script <- data.frame(
  outcome               = validation_results$outcome,
  optimism_validate_bic = validation_results$optimism)

F_check <- merge(optimism_main_script, optimism_here)
save_table(F_check, "F_check_against_validate_bic.csv")

stopifnot(nrow(F_check) == 3,
          all(abs(F_check$optimism_validate_bic - F_check$optimism_first_500_here) < 1e-9))


# =============================================================================
# G. Other possible definitions of the analysis sample
# =============================================================================
#
# Compare the column-based exclusion rule with two alternative definitions.
# Repeat imputation, model selection and validation for each definition.

has_baseline_questionnaire <- count_missing(data_recruited, baseline_questionnaire) <
                                length(baseline_questionnaire)
has_physical_examination   <- count_missing(data_recruited, physical_examination) <
                                length(physical_examination)
has_followup               <- count_missing(data_recruited, outcomes) < length(outcomes)
at_most_30_percent_missing <- data_recruited$missingness_percent <= 30

sample_definitions <- list(
  list(label = "1. At most 30% of all variables missing (main script)",
       keep  = at_most_30_percent_missing),
  list(label = "2. As 1, and at least one questionnaire completed",
       keep  = at_most_30_percent_missing & (has_baseline_questionnaire | has_followup)),
  list(label = "3. Baseline questionnaire and physical examination available",
       keep  = has_baseline_questionnaire & has_physical_examination)
)

analyse_sample <- function(definition) {

  sample_data <- data_recruited[definition$keep, ]

  set.seed(SEED)                         # kNN breaks ties between categories at random
  sample_imputed <- VIM::kNN(sample_data)   # same call as in the main script

  overview <- data.frame(
    sample                                 = definition$label,
    n_analysed                             = nrow(sample_data),
    n_not_analysed                         = nrow(data_recruited) - nrow(sample_data),
    n_followup_outcome_imputed             = sum(!complete.cases(sample_data[, outcomes])),
    n_baseline_questionnaire_fully_imputed =
      sum(count_missing(sample_data, baseline_questionnaire) == length(baseline_questionnaire)),
    n_without_imputed_model_value          = sum(complete.cases(sample_data[, model_variables])),
    percent_imputed_model_values           =
      round(100 * mean(is.na(sample_data[, model_variables])), 1),
    largest_n_imputed_in_one_predictor     =
      max(colSums(is.na(sample_data[, c(baseline_questionnaire, physical_examination)]))),
    highest_missing_percent                = round(max(sample_data$missingness_percent), 1))

  model_tables       <- list()
  coefficient_tables <- list()

  for (model in models) {
    fit        <- select_bic(sample_imputed, model$outcome, model$candidates)
    validation <- validate_bic(sample_imputed, model$outcome, model$candidates,
                               B = 500, seed = SEED)
    ci         <- confint(fit)

    model_tables[[model$id]] <- data.frame(
      sample              = definition$label,
      model               = model$label,
      n_in_model          = nobs(fit),
      selected_predictors = paste(predictors_of(fit), collapse = " + "),
      adj_R2              = round(summary(fit)$adj.r.squared, 3),
      R2_apparent         = validation$r2_apparent,
      R2_corrected_B500   = validation$r2_corrected,
      calibration_slope   = validation$calibration_slope)

    coefficient_tables[[model$id]] <- data.frame(
      sample    = definition$label,
      model     = model$label,
      term      = names(coef(fit)),
      estimate  = round(coef(fit), 3),
      ci_low    = round(ci[, 1], 3),
      ci_high   = round(ci[, 2], 3),
      p_value   = signif(summary(fit)$coefficients[, "Pr(>|t|)"], 3),   # see D4
      row.names = NULL)
  }

  list(imputed      = sample_imputed,
       overview     = overview,
       models       = stack_tables(model_tables),
       coefficients = stack_tables(coefficient_tables))
}

sample_results <- lapply(sample_definitions, analyse_sample)

# Definition 1 has to give the imputed data of the main script.
# The check is restricted to the model variables: kNN breaks ties between
# categories at random, so this version sets a seed before imputation.
stopifnot(isTRUE(all.equal(as.data.frame(sample_results[[1]]$imputed)[, model_variables],
                           as.data.frame(data_imputed)[, model_variables])))

G_overview     <- stack_tables(lapply(sample_results, function(result) result$overview))
G_models       <- stack_tables(lapply(sample_results, function(result) result$models))
G_coefficients <- stack_tables(lapply(sample_results, function(result) result$coefficients))

save_table(G_overview,     "G_alternative_samples_overview.csv")
save_table(G_models,       "G_alternative_samples_models.csv")
save_table(G_coefficients, "G_alternative_samples_coefficients.csv")


# =============================================================================
# H. Tables 3 to 6 of the manuscript
# =============================================================================
#
# Coefficient, 95% confidence interval and exact p value of the six final
# models (those of section D), in the order of the rows in the manuscript.

manuscript_table_of <- c(
  T3_disability_with_baseline     = "Table 3",
  T4_disability_no_baseline       = "Table 4",
  T5_average_pain_with_baseline   = "Table 5",
  T5_strongest_pain_with_baseline = "Table 5",
  T6_average_pain_no_baseline     = "Table 6",
  T6_strongest_pain_no_baseline   = "Table 6")

row_order <- c("(Intercept)", "disability_t0", "paindetect3_t0", "paindetect2_t0",
               "recurrentpain_t0", "cmsz_mean_faults", "wur_c2", "wur_trap")

# Number with two decimals. A value that rounds to zero gets no minus sign.
two_decimals <- function(x) {
  sub("^-(0\\.00)$", "\\1", formatC(x, format = "f", digits = 2))
}

manuscript_table <- function(model) {
  fit   <- bootstrap_results[[model$id]]$final_fit
  ci    <- confint(fit)
  terms <- names(coef(fit))

  table <- data.frame(
    table     = manuscript_table_of[[model$id]],
    model     = model$label,
    term      = terms,
    beta      = two_decimals(coef(fit)),
    ci_95     = paste(two_decimals(ci[, 1]), "to", two_decimals(ci[, 2])),
    p_value   = signif(summary(fit)$coefficients[, "Pr(>|t|)"], 3),
    row.names = NULL)
  table[order(match(terms, row_order)), ]
}

H_tables <- stack_tables(lapply(models, manuscript_table))
save_table(H_tables, "H_tables_3_to_6.csv")

# Observed data before imputation. Keep all denominators explicit.
d <- data_recruited
g <- list(all=rep(TRUE,nrow(d)),complete=d$any_missing=="No missing values",
          incomplete=d$any_missing=="Any missing values",
          T1_observed=complete.cases(d[,outcomes]),T1_missing=!complete.cases(d[,outcomes]))
d$whiplash <- raw_input$whiplash
d$jpe_bilateral_mean <- d$jpe/2
d$care_group <- ifelse(is.na(d$care),NA,ifelse(d$care=="none","none",
    ifelse(grepl("Physio",d$care),"physio",ifelse(grepl("GP",d$care),"gp","other"))))
d$med_group <- ifelse(is.na(d$medication),NA,ifelse(d$medication=="No","none",
    ifelse(d$medication=="Painkiller","painkiller",ifelse(d$medication=="Muscelrelax","muscle","other"))))
v1 <- c("age","workinghours","recurrentpain_t0","disability_t0","paindetect1_t0","paindetect3_t0",
 "paindetect2_t0","sum_rom","jpe","jpe_bilateral_mean","cmsz_mean_time","cmsz_mean_faults",
 "mc_s_plane","headeye_number_pos","wur_c2","wur_trap")
v2 <- c("disability_t1","paindetect1_t1","paindetect3_t1","paindetect2_t1")
summarise_numeric <- function(vars,sel,group) do.call(rbind,lapply(vars,function(v) {
  x <- as.numeric(d[[v]][sel])
  z <- x[!is.na(x)]
  data.frame(group=group,variable=v,N=length(x),n=length(z),missing=sum(is.na(x)),
    percent_missing=100*mean(is.na(x)),mean=mean(z),sd=sd(z),median=median(z),
    q1=unname(quantile(z,.25)),q3=unname(quantile(z,.75)),min=min(z),max=max(z))
}))
numeric_rows <- do.call(rbind,lapply(names(g),function(k) summarise_numeric(v1,g[[k]],k)))
save_table(numeric_rows,"T1_continuous.csv")
cats <- c("sex","occupation","whiplash","care_group","med_group")
freq <- do.call(rbind,lapply(names(g),function(k) do.call(rbind,lapply(cats,function(v) {
  x <- d[[v]][g[[k]]]
  counts <- table(x, useNA="always")
  data.frame(group=k,variable=v,level=names(counts),N=length(x),available=sum(!is.na(x)),
    n=as.integer(counts),percent_all=100*as.numeric(counts)/length(x),
    percent_observed=ifelse(is.na(names(counts)),NA,100*as.numeric(counts)/sum(!is.na(x))))
}))))
save_table(freq,"T1_categorical.csv")
save_table(rbind(summarise_numeric(v2,g$all,"all"),summarise_numeric(v2,d$missingness_percent<=30,"analysis")),"T2_observed.csv")
pairs_summary <- do.call(rbind,lapply(v2,function(v){
  x <- as.numeric(d[[sub("_t1$","_t0",v)]])
  y <- as.numeric(d[[v]])
  ok <- complete.cases(x,y)
  data.frame(variable=v,n=sum(ok),mean_t0=mean(x[ok]),mean_t1=mean(y[ok]),
             mean_change=mean(y[ok]-x[ok]),sd_change=sd(y[ok]-x[ok]))
}))
save_table(pairs_summary,"paired_changes.csv")

# Denominators and variable definition checks, reported only as counts.
h <- as.matrix(raw_input[c("eyemovement","gazestability","sequential_headeye",
                          "rotation_headeye_r","rotation_headeye_l")])
ok <- complete.cases(h,d$headeye_number_pos)
flow <- data.frame(
  complete_record=g$complete,
  three_observed=complete.cases(d[,outcomes]),
  included=d$missingness_percent<=30)
save_table(as.data.frame(table(flow)), "followup_counts.csv")
checks <- c(denominator_for_exclusion=ncol(data_recruited)-1,
   observed_H_EMC=sum(ok), matches_count_of_positive=sum(d$headeye_number_pos[ok]==rowSums(h[ok,]>0)),
   matches_sum_of_points=sum(d$headeye_number_pos[ok]==rowSums(h[ok,])),
   traumatic_onset=sum(d$whiplash=="yes",na.rm=TRUE),
   traumatic_in_complete=sum(d$whiplash=="yes" & g$complete,na.rm=TRUE),
   structural_check=sum(is.na(raw_input$ndiscore_percent_t0[d$whiplash %in% "yes"])),
   traumatic_observed_outcomes=sum(d$whiplash %in% "yes" & flow$three_observed))
save_table(data.frame(check=names(checks),value=unname(checks)), "definition_checks.csv")
# Unrounded coefficient statistics for the typesetter. Conventional t intervals
# condition on the chosen model and the single completed data set.
full_precision <- do.call(rbind,lapply(models,function(m) {
    fit <- bootstrap_results[[m$id]]$final_fit
    b <- coef(summary(fit))
    ci <- confint(fit)
    data.frame(model=m$label,term=rownames(b),estimate=b[,1],se=b[,2],
          lower=ci[,1],upper=ci[,2],p=b[,4],df=df.residual(fit),row.names=NULL)
}))
# Verify each two-sided t probability using the width of the unrounded interval.
se_from_ci <- with(full_precision,(upper-lower)/(2*qt(.975,df)))
p_from_ci <- with(full_precision, 2*pt(-abs(estimate/se_from_ci),df))
stopifnot(all(abs(p_from_ci/full_precision$p - 1)<1e-8))
save_table(full_precision,"H_full_precision.csv")
writeLines(capture.output(sessionInfo()), file.path(output_folder,"sessionInfo.txt"))
