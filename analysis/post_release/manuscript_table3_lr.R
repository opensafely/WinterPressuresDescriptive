# Create Table 3-style tables of Poisson versus negative binomial LR tests.
# Run from the repository root, as with the existing Table 3 script.

# Load libraries ---------------------------------------------------------------
print("Load libraries")
library(dplyr)
library(readr)
library(stringr)
library(tidyr)

# Choose the adjustment models ------------------------------------------------
models_to_run <- c("mdl_crude", "mdl_age_sex", "mdl_max_adj")
# For a single file, use e.g. models_to_run <- "mdl_age_sex"
# Run both datasets by default. Keep just one value to run a single dataset.
sensitivity_types <- c("main", "sensitivity_consultation")

if (!length(models_to_run) || !all(models_to_run %in% c("mdl_crude", "mdl_age_sex", "mdl_max_adj"))) {
    stop("Choose mdl_crude, mdl_age_sex or mdl_max_adj.")
}

# Specify paths ----------------------------------------------------------------
print("Specify paths")
output_folder <- "output/post_release"
input_file <- file.path(output_folder, "plot_model_output_lr.csv")

# Labels and ordering ----------------------------------------------------------
print("Add table labels")
labels <- read_csv("lib/labels.csv", show_col_types = FALSE)

# LR tests use the whole variable, not individual categories.
exposure_order <- c(
    "practice_region", "practice_rurality", "rurality_urban_comb", "list_size", "cons_mean",
    "age_0_4", "age_65_74", "age_75_79", "age_80",
    "sex_female",
    "ethnicity_white", "ethnicity_asian",
    "ethnicity_black", "ethnicity_mixed", "ethnicity_other",
    "imd_1_most", "imd_5_least",
    "smoking_never", "smoking_ever", "smoking_current",
    "obesity", "carehome"
)

cohort_order <- c("precovid", "postcovid1", "postcovid2", "postcovid3")

# Load LR-test output ----------------------------------------------------------
print("Load likelihood-ratio test output")
df <- read_csv(input_file,
    show_col_types = FALSE,
    na = c("", "NA", ".", paste0(".", letters))
)

required_columns <- c(
    "cohort", "analysis", "exposure", "outcome", "model", "term",
    "chi2_lr", "p_lr", "n_obs_midpoint6"
)
missing_columns <- setdiff(required_columns, names(df))
if (length(missing_columns)) {
    stop("Missing input column(s): ", paste(missing_columns, collapse = ", "))
}

# Some combined LR files identify sensitivity analyses only in the name.
if (!"sensitivity_type" %in% names(df)) {
    if ("name" %in% names(df)) {
        df$sensitivity_type <- coalesce(
            str_extract(df$name, "(?<=-)sensitivity.*$"), "main"
        )
    } else {
        df$sensitivity_type <- "main"
    }
}

# Keep the dataset and model identifiers until each table is exported.
df <- df %>%
    filter(
        model %in% .env$models_to_run,
        term == "poisson_vs_negbin",
        .data$sensitivity_type %in% .env$sensitivity_types
    ) %>%
    select(
        sensitivity_type, model, cohort, analysis, exposure, outcome,
        chi2_lr, p_lr, n_obs_midpoint6
    ) %>%
    mutate(outcome = str_remove(outcome, paste0("_", analysis, "$")))

if (anyNA(df[, c("cohort", "analysis", "exposure", "outcome")])) {
    stop("Missing cohort, analysis, exposure or outcome in the selected tests.")
}
if (any(!df$cohort %in% cohort_order)) {
    stop("Unexpected cohort code(s) in the LR-test output.")
}

# Keep the same scope as the main Table 3 for Paper 1.
df <- df %>%
    filter(
        !(analysis == "main" & str_starts(exposure, "cms_")),
        !(cohort == "precovid" & str_detect(outcome, "^ec(_|$)"))
    )

duplicate_tests <- df %>%
    count(sensitivity_type, model, analysis, outcome, exposure, cohort) %>%
    filter(n > 1L)
if (nrow(duplicate_tests)) {
    print(duplicate_tests)
    stop("More than one LR test per dataset/model/subgroup/outcome/exposure/cohort; check name.")
}

# Join outcome labels ----------------------------------------------------------
outcome_labels <- labels %>%
    filter(str_detect(term, "^(apc|ec)")) %>%
    select(
        term,
        outcome_label = label,
        outcome_group = group, outcome_ref = ref
    ) %>%
    distinct()

df <- df %>% left_join(outcome_labels, by = c("outcome" = "term"))

# Join subgroup labels ---------------------------------------------------------
analysis_labels <- labels %>%
    filter(term %in% unique(df$analysis)) %>%
    select(
        term,
        analysis_label = label,
        analysis_group = group, analysis_ref = ref
    ) %>%
    distinct()

df <- df %>% left_join(analysis_labels, by = c("analysis" = "term"))

# Use the original cohort display labels and ordering.
cohort_labels <- labels %>%
    filter(term %in% cohort_order) %>%
    transmute(cohort = term, cohort_label = label) %>%
    distinct()

if (anyDuplicated(cohort_labels$cohort)) {
    stop("Conflicting cohort labels in lib/labels.csv.")
}
cohort_display <- setNames(cohort_labels$cohort_label, cohort_labels$cohort)
cohort_display <- cohort_display[cohort_order]
if (anyNA(cohort_display)) {
    stop("A cohort display label is missing from lib/labels.csv.")
}

if (anyDuplicated(df[c("sensitivity_type", "model", "analysis", "outcome", "exposure", "cohort")])) {
    stop("Duplicate label entries multiplied test rows; check lib/labels.csv.")
}

# Factor setup and row ordering ------------------------------------------------
# Retain any additional exposure codes after the explicitly ordered ones.
exposure_levels <- c(exposure_order, setdiff(unique(df$exposure), exposure_order))

df <- df %>%
    mutate(
        outcome_label = coalesce(outcome_label, outcome),
        analysis_label = coalesce(analysis_label, analysis),
        cohort = factor(cohort, levels = cohort_order),
        exposure = factor(exposure, levels = exposure_levels),
        outcome_group = factor(
            outcome_group,
            levels = c(
                "admitted patient care",
                "acsc admitted patient care",
                "emergency care"
            )
        ),
        analysis_group = factor(analysis_group, levels = c("main", "subgroup")),
        analysis_ref_order = if_else(is.na(analysis_ref), Inf, analysis_ref)
    ) %>%
    arrange(outcome_group, outcome_ref, exposure)

outcome_levels <- df %>%
    distinct(outcome_group, outcome_label, outcome_ref) %>%
    arrange(outcome_group, outcome_ref) %>%
    pull(outcome_label) %>%
    unique()

# Format the reported statistics; do not recalculate LR p values or round N again.
df <- df %>%
    mutate(
        outcome_label = factor(outcome_label, levels = outcome_levels),
        chi2_lr = if_else(
            is.na(chi2_lr), NA_character_, sprintf("%.2f", chi2_lr)
        ),
        p_lr = case_when(
            is.na(p_lr) ~ NA_character_,
            p_lr < 0.001 ~ "<0.001",
            TRUE ~ sprintf("%.3f", p_lr)
        )
    ) %>%
    arrange(analysis_group, analysis_ref_order, outcome_label, exposure)

# Place the three statistics together under each cohort.
statistic_codes <- c("chi2_lr", "p_lr", "n_obs_midpoint6")
statistic_labels <- c("LR chi-square", "LR p value", "N observations")

column_names <- unlist(lapply(cohort_order, function(cohort_code) {
    setNames(
        paste(cohort_display[[cohort_code]], statistic_labels),
        paste(cohort_code, statistic_codes, sep = "_")
    )
}), use.names = TRUE)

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
        df_table3_lr <- variant_data %>%
            filter(model == .env$model_name) %>%
            select(
                analysis, analysis_label, analysis_group, analysis_ref_order,
                outcome, outcome_label, outcome_group, outcome_ref,
                exposure, cohort, chi2_lr, p_lr, n_obs_midpoint6
            ) %>%
            pivot_wider(
                names_from = cohort,
                values_from = c(chi2_lr, p_lr, n_obs_midpoint6),
                names_glue = "{cohort}_{.value}",
                names_expand = TRUE
            ) %>%
            select(
                Subgroup = analysis_label,
                Outcome = outcome_label,
                Exposure = exposure,
                all_of(names(column_names))
            ) %>%
            rename_with(
                ~ unname(column_names[.x]),
                all_of(names(column_names))
            )

        output_file <- file.path(
            save_folder,
            paste0("table3_all_outcomes_lr_", str_remove(model_name, "^mdl_"), ".csv")
        )
        write_csv(df_table3_lr, output_file, na = "-")
        message("Saved ", output_file)
    }
}
