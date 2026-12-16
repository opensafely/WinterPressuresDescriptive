# Table 3: one MAD + IRR table and one MAD + AER table per selected model.
# Run from the project root after creating output/post_release/plot_model_output.csv.
library(dplyr)
library(readr)
library(stringr)
library(tidyr)

# Choose one model or any combination -------------------------------------------
models_to_run <- c("mdl_crude", "mdl_age_sex", "mdl_max_adj")
# For one model, replace the line above with e.g. models_to_run <- "mdl_age_sex"

# Run both datasets by default. Keep just one value to run a single dataset.
sensitivity_types <- c("main", "sensitivity_consultation")

regression <- "negbin" # or "poisson"
perpeople <- 10000 # weekly events per 10,000 registered patients

if (!length(models_to_run) || !all(models_to_run %in% c("mdl_crude", "mdl_age_sex", "mdl_max_adj"))) {
  stop("Choose mdl_crude, mdl_age_sex or mdl_max_adj.")
}

# Specify paths ----------------------------------------------------------------
output_folder <- "output/post_release"
input_file <- file.path(output_folder, "plot_model_output.csv")

# Add labels and retain the original Table 3 column headings -------------------
labels <- read_csv("lib/labels.csv", show_col_types = FALSE) %>%
  select(term, label, group, ref) %>%
  distinct()

cohort_labels <- c(
  precovid = "Pre-COVID19", postcovid1 = "2022/23",
  postcovid2 = "2023/24", postcovid3 = "2024/25"
)

group_order <- c(
  "Practice region", "Rurality", "List size", "Monthly consultation",
  "Age", "Sex", "Ethnicity", "Deprivation", "Smoking Status",
  "Obesity", "Care home residence"
)

# Load model output ------------------------------------------------------------
# Keep the supplied MAD text (e.g. 1.0 or 4870). Read Stata missing values as NA.
print("Load model output")
df <- read_csv(
  input_file,
  show_col_types = FALSE,
  col_types = cols(.default = col_character()),
  na = c("", "NA", ".", paste0(".", letters))
)

if (!"sensitivity_type" %in% names(df)) {
  df$sensitivity_type <- coalesce(str_extract(df$name, "(?<=-)sensitivity.*$"), "main")
}

# Select exposure rows only. Keep the categorical levels as separate rows.
df <- df %>%
  filter(
    model_type == .env$regression,
    model %in% .env$models_to_run,
    .data$sensitivity_type %in% .env$sensitivity_types,
    str_detect(term, "^exp_(num|cat|prop)(_|$)"),
    !str_detect(term, "[(]omitted[)]$")
  ) %>%
  mutate(
    outcome = str_remove(outcome, paste0("_", analysis, "$")),
    exposure = case_when(
      term == "exp_prop" ~ exposure,
      str_starts(term, "exp_prop_") & term %in% labels$term ~ term,
      TRUE ~ str_remove(term, "^exp_(num|cat|prop)_")
    ),
    is_ref = str_detect(term, "[(]ref[)]$"),
    across(c(
      irr, lci, uci, rate_reference, rate_comparison,
      rate_reference_se, rate_comparison_se, rate_pair_cov
    ), as.numeric)
  ) %>%
  filter(
    !(analysis == "main" & str_starts(exposure, "cms_")),
    !(cohort == "precovid" & str_detect(outcome, "^ec(_|$)"))
  )

# Join the same exposure, outcome and subgroup labels as in the original table.
df <- df %>%
  left_join(labels %>% select(exposure = term, Exposure = label, group, ref),
    by = "exposure"
  ) %>%
  left_join(
    labels %>% select(
      outcome = term, Outcome = label,
      outcome_group = group, outcome_ref = ref
    ),
    by = "outcome"
  ) %>%
  left_join(
    labels %>% select(
      analysis = term, Subgroup = label,
      analysis_group = group, analysis_ref = ref
    ),
    by = "analysis"
  ) %>%
  mutate(
    group = recode(group,
      "Practice region*" = "Practice region",
      "Practice rurality" = "Rurality"
    ),
    mad = if_else(group %in% c("Practice region", "Rurality"), NA_character_, mad),
    cohort = factor(cohort, levels = names(cohort_labels), labels = cohort_labels)
  ) %>%
  arrange(
    match(analysis_group, c("main", "subgroup")), analysis_ref,
    match(outcome_group, c(
      "admitted patient care", "acsc admitted patient care",
      "emergency care"
    )), outcome_ref,
    match(group, group_order), ref
  )

# Calculate absolute excess rates using paired predictions ---------------------
# The supplied predictions are already one MAD apart for continuous exposures.
# For categorical exposures, Stata used each category versus its reference.
# The two predicted rates come from the same model, so include their covariance.
invalid_pair <- with(df, !is_ref & (
  rate_reference_se < 0 | rate_comparison_se < 0 |
    abs(rate_pair_cov) > rate_reference_se * rate_comparison_se * (1 + 1e-7)
))
if (any(invalid_pair, na.rm = TRUE)) {
  stop("Check the predicted rate standard errors and covariance in the input.")
}

df <- df %>%
  mutate(
    aer = perpeople * (rate_comparison - rate_reference),
    variance = rate_comparison_se^2 + rate_reference_se^2 - 2 * rate_pair_cov,
    aer_se = perpeople * sqrt(pmax(variance, 0)),
    aer_lci = aer - qnorm(0.975) * aer_se,
    aer_uci = aer + qnorm(0.975) * aer_se
  )

# Keep the original estimate (lower-upper) format and two decimal places.
format_estimate <- function(value, lower, upper, is_ref, reference) {
  # Avoid printing a small negative number as -0.00.
  clean_zero <- function(x) ifelse(abs(x) < 0.005, 0, x)
  case_when(
    is_ref ~ reference,
    is.finite(value) & is.finite(lower) & is.finite(upper) ~
      sprintf("%.2f (%.2f-%.2f)", clean_zero(value), clean_zero(lower), clean_zero(upper)),
    TRUE ~ NA_character_
  )
}

# Use the same 11-column layout for both tables --------------------------------
make_table3 <- function(data, measure) {
  data %>%
    select(Subgroup, Outcome, Exposure, cohort, mad, estimate = all_of(measure)) %>%
    pivot_wider(
      names_from = cohort,
      values_from = c(mad, estimate),
      names_glue = "{cohort} {.value}",
      names_vary = "slowest",
      names_expand = TRUE
    ) %>%
    rename_with(~ str_replace(.x, " mad$", " MAD"), ends_with(" mad")) %>%
    rename_with(
      ~ str_replace(.x, " estimate$", paste0(" ", measure, " (95% CI)")),
      ends_with(" estimate")
    )
}

# Save main and sensitivity tables separately ----------------------------------
for (variant in sensitivity_types) {
  variant_data <- df %>% filter(.data$sensitivity_type == .env$variant)
  missing_models <- setdiff(models_to_run, variant_data$model)
  if (length(missing_models)) {
    stop("No matching results for ", variant, ": ", paste(missing_models, collapse = ", "))
  }

  save_folder <- if (variant == "main") {
    output_folder
  } else {
    file.path(output_folder, variant)
  }
  dir.create(save_folder, recursive = TRUE, showWarnings = FALSE)

  for (model_name in models_to_run) {
    message("Make Table 3: ", model_name, " (", variant, ")")
    dat <- variant_data %>% filter(model == .env$model_name)
    if (anyNA(dat[c("Subgroup", "Outcome", "Exposure", "cohort")])) {
      stop("Check the subgroup, outcome and exposure labels in lib/labels.csv and cohort names.")
    }
    if (anyDuplicated(dat[c("Subgroup", "Outcome", "Exposure", "cohort")])) {
      stop("More than one estimate per table cell for ", model_name, ".")
    }

    dat <- dat %>%
      mutate(
        IRR = format_estimate(irr, lci, uci, is_ref, "1.00"),
        AER = format_estimate(aer, aer_lci, aer_uci, is_ref, "0.00")
      )

    stem <- file.path(save_folder, paste0(
      "table3_all_outcomes_", regression, "_", str_remove(model_name, "^mdl_")
    ))
    write_csv(make_table3(dat, "IRR"), paste0(stem, "_irr.csv"), na = "-")
    write_csv(make_table3(dat, "AER"), paste0(stem, "_aer.csv"), na = "-")
  }
}
