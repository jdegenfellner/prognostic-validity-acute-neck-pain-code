# Optional formatted regression and supplementary tables.
# Rscript --vanilla tables.R /path/to/results /path/to/new-tables
library(officer)
library(flextable)
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==2,dir.exists(args[1]),!file.exists(args[2]))
results_folder <- args[1]
revision_folder <- args[2]
dir.create(revision_folder)
file_date <- "revision"

FONT       <- "Arial"    # font of the manuscript
TABLE_SIZE <- 9
GREY       <- "#595959"
LIGHT      <- "#F2F2F2"

read_result <- function(file_name, ...) {
  read.csv(file.path(results_folder, file_name), stringsAsFactors = FALSE, ...)
}

# beta is read as text, so that 1.00 stays 1.00
main_tables  <- read_result("H_tables_3_to_6.csv", colClasses = c(beta = "character"))
performance  <- read_result("D_bootstrap_performance.csv")
selection    <- read_result("D_bootstrap_selection_frequencies.csv")
coefficients <- read_result("D_final_model_coefficients_with_bootstrap_intervals.csv")
sensitivity  <- read_result("E_sensitivity_imputation.csv")
riley        <- read_result("C_sample_size_criteria_Riley.csv")
bic          <- read_result("B_BIC_by_model_size.csv")

# The six models in the order of the tables
with_baseline    <- c("Disability (%), with baseline",
                      "Average pain (NRS), with baseline",
                      "Strongest pain (NRS), with baseline")
without_baseline <- c("Disability (%), without baseline",
                      "Average pain (NRS), without baseline",
                      "Strongest pain (NRS), without baseline")
all_models       <- c(with_baseline, without_baseline)

# "Disability (%), with baseline" -> "Disability"
outcome_of <- function(model) sub(" \\(.*$", "", model)

# Names of the variables as in the manuscript
variable_name <- c(
  "(Intercept)"      = "Intercept",
  disability_t0      = "Baseline disability",
  paindetect3_t0     = "Average pain at baseline",
  paindetect2_t0     = "Strongest pain at baseline",
  recurrentpain_t0   = "Recurrent pain",
  cmsz_mean_faults   = "Movement accuracy, errors",
  cmsz_mean_time     = "Movement accuracy, time",
  wur_c2             = "WUR at C2",
  wur_trap           = "WUR trapezius",
  headeye_number_pos = "Head-eye movement control",
  mc_s_plane         = "Movement control",
  sum_rom            = "Total aCROM",
  jpe                = "Joint position error",
  age                = "Age",
  sex                = "Sex")


# 2. Numbers as text -----------------------------------------------------------

# Two decimals. A value that rounds to zero gets no minus sign.
two_decimals <- function(x) {
  true_minus(sub("^-(0\\.00)$", "\\1", formatC(x, format = "f", digits = 2)))
}

# Minus sign instead of the shorter hyphen
true_minus <- function(text) gsub("-(?=[0-9])", "−", text, perl = TRUE)

# Percentage without decimals, 18.5 is rounded up to 19
whole_percent <- function(x) {
  formatC(floor(x + 0.5), format = "d")
}

# "2.07 (1.01 to 3.13)"
estimate_with_interval <- function(estimate, low, high) {
  paste0(two_decimals(estimate), " (", two_decimals(low), " to ", two_decimals(high), ")")
}

# "246 to 342", or "246" if both numbers are the same
range_as_text <- function(values) {
  values <- unique(sort(values))
  if (length(values) == 1) as.character(values) else paste(values[1], "to", values[length(values)])
}

# An exact p value, without stars and without "<":
#   from 0.001 upwards three decimals, for example 0.014,
#   below 0.001 as a power of ten, for example 5.41 x 10^-14.
# The result is split into the normal text and the raised exponent.
split_p_value <- function(p) {
  if (p >= 0.9995) return(c(text = "> 0.999", exponent = ""))
  if (p >= 0.001)  return(c(text = formatC(p, format = "f", digits = 3), exponent = ""))
  parts <- strsplit(formatC(p, format = "e", digits = 2), "e")[[1]]      # "5.41" and "-14"
  c(text = paste0(parts[1], " × 10"), exponent = true_minus(as.integer(parts[2])))
}


# 3. Layout of the tables ------------------------------------------------------

thick_line <- fp_border(color = "black",   width = 1)
thin_line  <- fp_border(color = "black",   width = 0.5)
pale_line  <- fp_border(color = "#BFBFBF", width = 0.5)

# Gives every table the same look: three horizontal lines, no vertical lines,
# fixed column widths (in cm), first columns left, the others centred.
#   group_rows  rows that contain only a subheading (first column is used)
style_table <- function(table, widths_cm, n_left_columns = 1, group_rows = NULL) {
  columns      <- seq_along(widths_cm)
  left_columns <- seq_len(n_left_columns)

  table <- table |>
    border_remove() |>
    font(fontname = FONT, part = "all") |>
    fontsize(size = TABLE_SIZE, part = "all") |>
    color(color = "black", part = "all") |>
    bold(part = "header") |>
    align(align = "center", part = "all") |>
    align(j = left_columns, align = "left", part = "all") |>
    valign(valign = "bottom", part = "header") |>
    valign(valign = "center", part = "body") |>
    padding(padding.top = 3, padding.bottom = 3, padding.left = 3, padding.right = 3, part = "all") |>
    line_spacing(space = 1, part = "all") |>
    hline_top(border = thick_line, part = "header") |>
    hline_bottom(border = thin_line, part = "header") |>
    hline_bottom(border = thick_line, part = "body")

  for (i in group_rows) {
    table <- table |>
      merge_h_range(i = i, j1 = 1, j2 = length(columns)) |>
      align(i = i, align = "left") |>
      bold(i = i) |>
      bg(i = i, bg = LIGHT)
  }

  table |>
    set_table_properties(layout = "fixed", align = "left") |>
    width(j = columns, width = widths_cm / 2.54) |>
    paginate(init = TRUE, hdr_ftr = TRUE)      # keeps a table on one page
}


# 4. Layout of the documents ---------------------------------------------------

text_format <- function(size = 10, bold = FALSE, italic = FALSE, color = "black") {
  fp_text(font.size = size, bold = bold, italic = italic, color = color,
          font.family = FONT, hansi.family = FONT, cs.family = FONT, eastasia.family = FONT)
}

# An empty A4 document, margins in cm. "Titre1" and "Titre2" are the names that
# officer uses internally for the Word styles "heading 1" and "heading 2".
new_document <- function(margin_cm = 2) {
  margin <- margin_cm / 2.54
  read_docx() |>
    docx_set_paragraph_style(style_id = "Normal", style_name = "Normal",
                             fp_t = text_format(10)) |>
    docx_set_paragraph_style(style_id = "Titre1", style_name = "heading 1",
                             fp_p = fp_par(padding.bottom = 4, keep_with_next = TRUE),
                             fp_t = text_format(15, bold = TRUE)) |>
    docx_set_paragraph_style(style_id = "Titre2", style_name = "heading 2",
                             fp_p = fp_par(padding.top = 16, padding.bottom = 5, keep_with_next = TRUE),
                             fp_t = text_format(12, bold = TRUE)) |>
    body_set_default_section(prop_section(
      page_size    = page_size(width = 21 / 2.54, height = 29.7 / 2.54, orient = "portrait"),
      page_margins = page_mar(top = margin, bottom = margin, left = margin, right = margin,
                              header = margin / 2, footer = margin / 2, gutter = 0),
      type         = "continuous",
      footer_default = block_list(fpar(
        run_word_field("PAGE", prop = text_format(8, color = GREY)),
        fp_p = fp_par(text.align = "right")))))
}

# One paragraph of text. A label at the beginning that is written as
# "**Label:** text" is printed in bold.
add_paragraph <- function(document, text, format = text_format(10),
                          space_before = 0, space_after = 6, ...) {
  label <- if (startsWith(text, "**")) sub("^\\*\\*(.*?)\\*\\*.*$", "\\1", text, perl = TRUE) else ""
  rest  <- sub("^\\*\\*.*?\\*\\*", "", text, perl = TRUE)
  body_add_fpar(document, fpar(
    ftext(label, update(format, bold = TRUE)),
    ftext(rest, format),
    fp_p = fp_par(padding.top = space_before, padding.bottom = space_after,
                  line_spacing = 1.1, ...)))
}

# Table number and title, the table itself, and the note below it
add_table <- function(document, number, title, table, note) {
  document |>
    body_add_fpar(fpar(
      ftext(paste0(number, ". "), text_format(10, bold = TRUE)),
      ftext(title, text_format(10)),
      fp_p = fp_par(padding.top = 14, padding.bottom = 5, keep_with_next = TRUE))) |>
    body_add_flextable(table, align = "left", keepnext = TRUE) |>
    add_paragraph(note, text_format(8, color = GREY), space_before = 4, space_after = 8)
}


# 5. Tables 3 to 6 -------------------------------------------------------------

# One table with the columns of the manuscript. If a table contains two models
# (Tables 5 and 6), each model gets a subheading.
regression_table <- function(models_in_table) {
  rows       <- list()
  group_rows <- c()

  for (model in models_in_table) {
    if (length(models_in_table) > 1) {
      rows[[length(rows) + 1]] <- data.frame(
        variable = paste0(outcome_of(model), " intensity at T1"),
        beta = "", ci_95 = "", p_value = NA)
      group_rows <- c(group_rows, sum(sapply(rows, nrow)))
    }
    part <- main_tables[main_tables$model == model, ]
    rows[[length(rows) + 1]] <- data.frame(
      variable = unname(variable_name[part$term]),
      beta = true_minus(part$beta), ci_95 = true_minus(part$ci_95), p_value = part$p_value)
  }
  rows <- do.call(rbind, rows)

  table <- flextable(rows) |>
    set_header_labels(variable = "Variables (at T0)", beta = "β",
                      ci_95 = "95% CI", p_value = "P value")

  # p values with a raised exponent
  for (i in which(!is.na(rows$p_value))) {
    p     <- split_p_value(rows$p_value[i])
    table <- compose(table, i = i, j = "p_value",
                     value = as_paragraph(p[["text"]], as_sup(p[["exponent"]])))
  }
  for (i in group_rows) table <- compose(table, i = i, j = "p_value", value = as_paragraph(""))

  style_table(table, widths_cm = c(6, 2.5, 4, 3.5), group_rows = group_rows)
}

# "Adjusted R2 0.49, F(3, 148) = 48.78, p = 5.58 x 10^-22", as pieces of text
# with raised characters where needed
model_fit_text <- function(model, format, raised) {
  row <- performance[performance$model == model, ]
  p   <- split_p_value(row$F_p_value)
  list(ftext(sprintf("adjusted R²\u00a0%s, F(%d,\u00a0%d)\u00a0=\u00a0%s, p\u00a0=\u00a0%s",
                     two_decimals(row$adj_R2_apparent), row$F_df_model, row$F_df_residual,
                     two_decimals(row$F_statistic), p[["text"]]), format),
       ftext(p[["exponent"]], raised))
}

# Note below a regression table
add_regression_note <- function(document, models_in_table) {
  format <- text_format(8, color = GREY)
  raised <- update(format, vertical.align = "superscript")
  pieces <- list(ftext("β regression coefficient; CI confidence interval; WUR wind-up ratio (mean of the left and right side). ",
                       format))
  for (model in models_in_table) {
    label  <- if (length(models_in_table) > 1) paste0(outcome_of(model), ": ") else "Model: "
    pieces <- c(pieces, list(ftext(label, format)), model_fit_text(model, format, raised),
                list(ftext(". ", format)))
  }
  pieces <- c(pieces, list(ftext(
    "P values and confidence intervals are those of the final model and do not account for the selection of the predictors.",
    format)))
  body_add_fpar(document, do.call(fpar, c(pieces, list(
    fp_p = fp_par(padding.top = 4, padding.bottom = 10, line_spacing = 1.1)))))
}

add_regression_table <- function(document, number, title, models_in_table) {
  document |>
    body_add_fpar(fpar(
      ftext(paste0(number, ". "), text_format(10, bold = TRUE)),
      ftext(title, text_format(10)),
      fp_p = fp_par(padding.top = 14, padding.bottom = 5, keep_with_next = TRUE))) |>
    body_add_flextable(regression_table(models_in_table), align = "left", keepnext = TRUE) |>
    add_regression_note(models_in_table)
}

n_analysed <- unique(performance$n)
stopifnot(length(n_analysed) == 1)
selection_text <- sprintf("after best subset selection of baseline variables using the Bayesian Information Criterion (N\u00a0=\u00a0%d)",
                          n_analysed)   # \u00a0 is a space without line break

tables_document <- new_document(margin_cm = 2.5) |>
  add_regression_table("Table 3",
    paste("Linear regression results for disability (%) at T1", selection_text),
    "Disability (%), with baseline") |>
  add_regression_table("Table 4",
    paste("Linear regression results for disability (%) at T1 without baseline disability,", selection_text),
    "Disability (%), without baseline") |>
  add_regression_table("Table 5",
    paste("Linear regression results for average and strongest pain intensity at T1", selection_text),
    with_baseline[2:3]) |>
  add_regression_table("Table 6",
    paste("Linear regression results for average and strongest pain intensity at T1 without their baseline values,", selection_text),
    without_baseline[2:3])

print(tables_document, target = file.path(revision_folder, paste0("Tables_3_to_6_", file_date, ".docx")))


# 6. Supplementary tables ------------------------------------------------------

# S1: internal validation and sample size in one table -------------------------

s1_row <- function(model) {
  row          <- performance[performance$model == model, ]
  sample_size  <- riley[riley$model == model, ]       # two rows, one per R2 value
  predictors   <- main_tables$term[main_tables$model == model & main_tables$term != "(Intercept)"]
  short_name   <- sub("^(Baseline disability|Average pain at baseline|Strongest pain at baseline)$",
                      "baseline value", variable_name[predictors])
  short_name   <- sub("^Recurrent",            "recurrent", short_name)
  short_name   <- sub("^Movement accuracy, errors", "MA errors", short_name)
  shrinkage    <- two_decimals(sort(sample_size$expected_shrinkage_at_n_available))

  data.frame(
    outcome     = outcome_of(model),
    predictors  = paste(short_name, collapse = ", "),
    r2          = two_decimals(row$R2_apparent),
    r2_correct  = two_decimals(row$R2_corrected),
    slope       = two_decimals(row$calibration_slope),
    same_model  = whole_percent(row$percent_resamples_same_model),
    n_required  = range_as_text(sample_size$n_required),
    shrinkage   = if (shrinkage[1] == shrinkage[2]) shrinkage[1] else paste(shrinkage, collapse = " to "))
}

subheading <- function(text, columns) {
  row <- as.data.frame(as.list(rep("", length(columns))), col.names = columns)
  row[[1]] <- text
  row
}

s1_part1 <- do.call(rbind, lapply(with_baseline, s1_row))
s1_part2 <- do.call(rbind, lapply(without_baseline, s1_row))
s1 <- rbind(subheading("Baseline value of the outcome among the candidates (12 candidates)", names(s1_part1)), s1_part1,
            subheading("Baseline value of the outcome not among the candidates (11 candidates)", names(s1_part1)), s1_part2)

table_s1 <- flextable(s1) |>
  set_header_labels(outcome = "Outcome at T1", predictors = "Predictors in the final model",
                    r2 = "R² apparent", r2_correct = "R² corrected", slope = "Calibration slope",
                    same_model = "Selected again (%)", n_required = "Participants required",
                    shrinkage = "Expected shrinkage") |>
  style_table(widths_cm = c(2.4, 3.7, 1.6, 1.8, 2.0, 1.7, 2.2, 2.0),
              n_left_columns = 2, group_rows = c(1, 5))

# S2: how often each candidate was selected ------------------------------------

candidate_order <- names(variable_name)[-1]
# The three baseline values share one row
baseline_values <- c("disability_t0", "paindetect3_t0", "paindetect2_t0")
row_names_s2    <- c("Baseline value of the outcome", unname(variable_name[setdiff(candidate_order, baseline_values)]))

s2_column <- function(model) {
  part    <- selection[selection$model == model, ]
  percent <- function(candidates) {
    row <- part[part$candidate %in% candidates, ]
    if (nrow(row) == 0) return("–")
    paste0(whole_percent(row$selected_percent), if (row$in_final_model) " *" else "")
  }
  c(percent(baseline_values),
    sapply(setdiff(candidate_order, baseline_values), percent, USE.NAMES = FALSE))
}

s2 <- data.frame(candidate = row_names_s2, sapply(all_models, s2_column))
names(s2) <- c("candidate", paste0("m", 1:6))
mean_frequency <- rowMeans(sapply(s2[, -1], function(column) {
  suppressWarnings(as.numeric(sub(" \\*", "", column)))
}), na.rm = TRUE)
s2 <- s2[order(-mean_frequency), ]         # most frequently selected candidates first

model_header <- function(table) {
  table |>
    add_header_row(values = c("", "With baseline value", "Without baseline value"),
                   colwidths = c(1, 3, 3))
}

table_s2 <- flextable(s2) |>
  set_header_labels(candidate = "Candidate predictor",
                    m1 = "Disability", m2 = "Average pain", m3 = "Strongest pain",
                    m4 = "Disability", m5 = "Average pain", m6 = "Strongest pain") |>
  model_header() |>
  style_table(widths_cm = c(5.3, rep(2.0, 6))) |>
  hline(i = 1, j = 2:7, border = pale_line, part = "header")

in_final <- sapply(s2[, -1], function(column) grepl("*", column, fixed = TRUE))
for (j in 1:6) table_s2 <- bold(table_s2, i = which(in_final[, j]), j = j + 1)

# S3: coefficients, bootstrap intervals and analyses with fewer imputed values --

s3_rows <- function(model) {
  main   <- main_tables[main_tables$model == model & main_tables$term != "(Intercept)", ]
  boot   <- coefficients[coefficients$model == model, ]
  boot   <- boot[match(main$term, boot$term), ]
  refit  <- function(analysis_start) {
    part <- sensitivity[sensitivity$model == model & startsWith(sensitivity$analysis, analysis_start), ]
    part <- part[match(main$term, part$term), ]
    estimate_with_interval(part$estimate, part$ci_low, part$ci_high)
  }
  data.frame(
    term      = unname(variable_name[main$term]),
    main      = true_minus(paste0(main$beta, " (", main$ci_95, ")")),
    bootstrap = paste(two_decimals(boot$ci_boot_low), "to", two_decimals(boot$ci_boot_high)),
    observed  = refit("outcome observed"),
    complete  = refit("complete cases"))
}

s3         <- NULL
s3_groups  <- c()
for (model in all_models) {
  s3        <- rbind(s3, subheading(sub(" \\((%|NRS)\\), ", ", ", paste0(model, " value")),
                                    c("term", "main", "bootstrap", "observed", "complete")))
  s3_groups <- c(s3_groups, nrow(s3))
  s3        <- rbind(s3, s3_rows(model))
}

n_of <- function(analysis_start) {
  unique(sensitivity$n[startsWith(sensitivity$analysis, analysis_start)])
}
table_s3 <- flextable(s3) |>
  set_header_labels(
    term      = "Predictor",
    main      = sprintf("Final model\nβ (95%% CI)\nn = %d", n_of("main analysis")),
    bootstrap = sprintf("Bootstrap\n95%% interval\nn = %d", n_of("main analysis")),
    observed  = sprintf("Outcome observed\nβ (95%% CI)\nn = %d", n_of("outcome observed")),
    complete  = sprintf("No imputed value\nβ (95%% CI)\nn = %d", n_of("complete cases"))) |>
  style_table(widths_cm = c(4.4, 3.4, 2.7, 3.4, 3.4), group_rows = s3_groups) |>
  padding(padding.top = 2, padding.bottom = 2, part = "body")

# S4: BIC of the best model of each size ---------------------------------------

sizes <- 1:6
s4 <- data.frame(size = as.character(sizes), sapply(all_models, function(model) {
  part <- bic[bic$model == model, ]
  two_decimals(part$delta_BIC_vs_best[match(sizes, part$n_terms)])
}))
names(s4) <- c("size", paste0("m", 1:6))
selected_size <- sapply(all_models, function(model) {
  sum(main_tables$model == model & main_tables$term != "(Intercept)")
})

table_s4 <- flextable(s4) |>
  set_header_labels(size = "Number of predictors",
                    m1 = "Disability", m2 = "Average pain", m3 = "Strongest pain",
                    m4 = "Disability", m5 = "Average pain", m6 = "Strongest pain") |>
  model_header() |>
  style_table(widths_cm = c(5.3, rep(2.0, 6))) |>
  hline(i = 1, j = 2:7, border = pale_line, part = "header")
for (j in 1:6) table_s4 <- bold(table_s4, i = selected_size[j], j = j + 1)

# The document -----------------------------------------------------------------

n_resamples <- unique(performance$resamples_used)

supplement <- new_document(margin_cm = 1.8) |>
  body_add_par("Supplementary tables", style = "heading 1") |>
  add_table("Table S1", "Internal validation by bootstrapping and assessment of the sample size", table_s1,
    paste0("N = ", n_analysed, ". Imputation preceded resampling. Model selection was repeated in each of ", n_resamples, " bootstrap resamples. ",
           "R² corrected: apparent R² minus the mean optimism in the resamples (Harrell et al., 1996). ",
           "The slope is averaged over bootstrap fits evaluated on the original completed sample. A slope below one suggests overly dispersed predictions. ",
           "Selected again: percentage of resamples in which exactly the predictors of the final model were selected. ",
           "Participants required: largest of the four criteria of Riley et al. (2019, 2020) for all candidates and a target shrinkage of 0.90, ",
           "calculated once with the corrected R² of the final model and once with the adjusted R² of the model with all candidates. ",
           "Expected shrinkage: value expected with ", n_analysed, " participants for the same two R² values. ",
           "MA movement accuracy; WUR wind-up ratio.")) |>
  add_table("Table S2", "Percentage of bootstrap resamples in which each candidate predictor was selected", table_s2,
    paste0("* Predictor of the final model. – Not a candidate in this model. ", n_resamples, " resamples. ",
           "aCROM active cervical range of motion; WUR wind-up ratio.")) |>
  add_table("Table S3", "Robustness of the coefficients: bootstrap intervals and refits with fewer imputed values", table_s3,
    paste0("Bootstrap 95% interval: 2.5th and 97.5th percentile of the coefficients of the final model, refitted in ", n_resamples, " resamples. ",
           "Outcome observed: participants without imputed outcome. No imputed value: participants without any imputed value in the candidate predictors and the outcome. ",
           "WUR wind-up ratio (mean of the left and right side).")) |>
  add_table("Table S4", "Difference in BIC between the best model of each size and the model with the lowest BIC", table_s4,
    paste0("Bold: final model. The number of predictors was not limited; larger models had larger differences and are not shown. ",
           "For disability without the baseline value the models with two and three predictors have practically the same BIC. ",
           "BIC Bayesian Information Criterion."))

print(supplement, target = file.path(revision_folder, paste0("Supplement_", file_date, ".docx")))
