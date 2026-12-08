# Load packages ----------------------------------------------------------------
print("Load packages")

library(magrittr)
library(dplyr)
library(readr)
library(plyr)
library(fs)
library(here)

# Source common functions ------------------------------------------------------
print("Source common functions")

source("analysis/utility.R")

# Specify arguments ------------------------------------------------------------
print("Specify arguments")

args <- commandArgs(trailingOnly = TRUE)

if (length(args) == 0) {
    cohort <- "postcovid1"
    subgroup <- "main"
    analysis_type <- "single_exposure"
    model_type <- "regression"
} else {
    cohort <- args[[1]]
    subgroup <- args[[2]]
    analysis_type <- args[[3]]
    model_type <- args[[4]]
}

# Optional fifth argument selects the dataset output folder.
sensitivity_type <- if (length(args) >= 5) args[[5]] else "main"

# Explicit command-line labels for pooled scopes (legacy "all" also works).
if (cohort == "all_cohorts") cohort <- "all"
if (analysis_type == "both_analysis_types") analysis_type <- "all"
if (sensitivity_type == "main_and_sensitivity") sensitivity_type <- "all"

if (!model_type %in% c("regression", "lrtest")) {
    stop("model_type must be 'regression' or 'lrtest'.")
}

# Define output folder and filenames -------------------------------------------
print("Creating output/make_output output folder")

makeout_dir <- if (model_type == "lrtest" || sensitivity_type == "main") {
    "output/make_output/"
} else {
    paste0("output/make_output/", sensitivity_type, "/")
}

model_dir <- "output/model/"
dir_create(here(makeout_dir))

cohort_label <- if (cohort == "all") "cohort_all" else cohort
analysis_label <- if (analysis_type == "mutually_adjusted") "mutually_adj" else analysis_type

output_stem <- if (model_type == "lrtest") {
    paste0(cohort_label, "-subgroup_", subgroup)
} else {
    paste0(cohort_label, "-subgroup_", subgroup, "-", analysis_label)
}

output_prefix <- if (model_type == "lrtest") "model_output_lrtest-" else "model_output-"

# Load active analyses ---------------------------------------------------------
print("Load active analyses")

active_analyses <- read_rds("lib/active_analyses.rds")

# List the files supplied by regression jobs in needs ----------------------------
print("List available model outputs")

file_pattern <- if (model_type == "lrtest") {
    "^model_output_lrtest-.*\\.csv$"
} else {
    "^model_output_(poisson|negbin)-.*\\.csv$"
}

files <- list.files(model_dir, pattern = file_pattern, full.names = FALSE)

# Combine model outputs --------------------------------------------------------
print("Combine model outputs")

df <- NULL

for (i in files) {
    tmp <- read_csv(
        paste0(model_dir, i)
    )

    name_pattern <- if (model_type == "lrtest") {
        "^model_output_lrtest-"
    } else {
        "^model_output_(poisson|negbin)-"
    }

    tmp$name <- gsub(name_pattern, "", gsub("\\.csv$", "", i))

    if (model_type == "regression") {
        # This result column identifies Poisson versus negative binomial models.
        tmp$model_type <- sub("^model_output_([^\\-]+)-.*", "\\1", i)
    }
    tmp$source <- "Stata"

    df <- rbind.fill(df, tmp)
}

# Add details from active analyses ---------------------------------------------
print("Add details from active analyses")

df <- merge(
    df,
    active_analyses[, c("name", "cohort", "exposure", "outcome", "analysis")],
    by = "name",
    all.x = TRUE
)

if (any(is.na(df$cohort))) {
    warning(
        "Some model outputs did not match active_analyses$name:\n",
        paste(unique(df$name[is.na(df$cohort)]), collapse = "\n")
    )
}

# Keep the columns for the requested result type --------------------------------
output_columns <- if (model_type == "lrtest") {
    c(
        "name", "cohort", "analysis", "exposure", "outcome",
        "model", "term", "chi2_lr", "p_lr", "n_obs"
    )
} else {
    c(
        "name", "cohort", "analysis", "exposure", "outcome", "model_type",
        "model", "term", "irr", "lci", "uci", "se_coef", "p_value",
        "ri_variance", "ri_se", "ri_lci", "ri_uci", "ri_lb", "ri_ub",
        "n_obs", "aic", "bic", "r2_marginal", "r2_conditional",
        "rate_reference", "rate_comparison", "rate_reference_se",
        "rate_comparison_se", "rate_pair_cov", "rate_reference_level",
        "rate_comparison_level", "source", "error"
    )
}

df <- df[, output_columns]

# Save unrounded output --------------------------------------------------------
print("Save model output")

write_csv(df, paste0(makeout_dir, output_prefix, output_stem, ".csv"))

# Round observation counts only ------------------------------------------------
print("Perform redaction")

df$n_obs_midpoint6 <- roundmid_num(df$n_obs, to = 6)
df[, c("n_obs")] <- NULL

# Save rounded output ----------------------------------------------------------
print("Save rounded model output")

write_csv(df, paste0(makeout_dir, output_prefix, output_stem, "-midpoint6.csv"))
