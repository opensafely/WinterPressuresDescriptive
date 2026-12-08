# Load libraries ---------------------------------------------------------------
library(tidyverse)
library(yaml)
library(here)
library(glue)
library(readr)
library(dplyr)

# Specify defaults -------------------------------------------------------------
defaults_list <- list(
  version = "5.0"
)

active_analyses <- read_rds("lib/active_analyses.rds")

# Define cohorts and cohort start dates
cohorts_all <- unique(active_analyses$cohort)
cohorts_postcovid <- unique(
  active_analyses$cohort[grepl("^post", active_analyses$cohort)]
)

# Define analysis types for model outputs
analysis_types <- unique(active_analyses$analysis_type)

cohort_dates <- active_analyses |>
  dplyr::select(cohort, outcome_start) |>
  dplyr::distinct() |>
  tibble::deframe()

# Define sensitivity analyses
if (!"sensitivity_type" %in% names(active_analyses)) {
  stop("Regenerate active_analyses.rds with the sensitivity_type column.")
}

sensitivity_types <- unique(active_analyses$sensitivity_type)

if (anyNA(sensitivity_types) || any(!nzchar(sensitivity_types))) {
  stop("Every active analysis must have a non-empty sensitivity_type.")
}

# Define subgroups (This is consistent with the study definition measure generation, see /analysis/dataset_definition/config_setup.py)
subgroups <- c(
  "sub_asthma",
  "sub_copd",
  "sub_hypertension",
  "sub_diabetes",
  "sub_sev_mental_ill"
)

subgroups_short <- unique(active_analyses$analysis)

model_output_subgroups <- c(
  intersect("main", subgroups_short),
  setdiff(subgroups_short, "main")
)

# Define arguments for measure generation actions
cs_args <- c(
  "Age",
  "Sex",
  "Ethnicity",
  "IMD",
  "Rurality",
  "Carehome",
  "Smoking",
  "Obesity",
  "Multimorbidity"
)

long_args_postcovid <- c("vax_covid")

long_args_outcomes <- c(
  "ec_all",
  "apc_all",
  "ec_ACSCs",
  "apc_ACSCs"
)

long_args_all <- c(
  long_args_postcovid,
  "vax_flu",
  "vax_pneum",
  "Consultation",
  long_args_outcomes
)

# Select eligible cohorts for each measure -------------------------------------
get_measure_cohorts <- function(flag) {
  if (flag %in% c(long_args_postcovid, "ec_all", "ec_ACSCs")) {
    cohorts_postcovid
  } else {
    cohorts_all
  }
}

# Define regression categories [only for the old codes when unadjsuted and adjusted models were run separately in different actions]
covariates_all <- c("unadjusted", "adjusted")

# Create generic action function -----------------------------------------------

action <- function(
  name,
  run,
  dummy_data_file = NULL,
  arguments = NULL,
  needs = NULL,
  highly_sensitive = NULL,
  moderately_sensitive = NULL
) {
  # Only append arguments to run if not NULL
  run_full <- if (!is.null(arguments)) {
    paste0(run, "\n  ", paste(arguments, collapse = "\n  "))
  } else {
    run
  }
  outputs <- list(
    moderately_sensitive = moderately_sensitive,
    highly_sensitive = highly_sensitive
  )
  outputs[sapply(outputs, is.null)] <- NULL

  actions <- list(
    run = run_full,
    dummy_data_file = dummy_data_file,
    needs = needs,
    outputs = outputs
  )
  actions[sapply(actions, is.null)] <- NULL

  action_list <- list(name = actions)
  names(action_list) <- name

  action_list
}

# Create generic comment function ----------------------------------------------

comment <- function(...) {
  list_comments <- list(...)
  comments <- map(list_comments, ~ paste0("## ", ., " ##"))
  comments
}


# Create function to convert comment "actions" in a yaml string into proper comments

convert_comment_actions <- function(yaml.txt) {
  yaml.txt %>%
    str_replace_all("\\\n(\\s*)\\'\\'\\:(\\s*)\\'", "\n\\1") %>%
    # str_replace_all("\\\n(\\s*)\\'", "\n\\1") %>%
    str_replace_all("([^\\'])\\\n(\\s*)\\#\\#", "\\1\n\n\\2\\#\\#") %>%
    str_replace_all("\\#\\#\\'\\\n", "\n")
}

# Add cohort-specific measure actions ------------------------------------------
generate_cohort <- function(cohort) {
  date <- cohort_dates[[cohort]] # extract date for the cohort
  splice(
    comment(glue("Generate cohort - {cohort}")),
    action(
      name = glue("generate_cohort_{cohort}"),
      run = glue(
        "ehrql:v1 generate-dataset analysis/dataset_definition/measures_cohorts.py --output output/dataset_definition/input_{cohort}.csv.gz"
      ),
      needs = list("study_dates"),
      arguments = c("--", "--patient_measures", glue("--start_cohort {date}")),
      highly_sensitive = list(
        dataset = glue("output/dataset_definition/input_{cohort}.csv.gz")
      )
    )
  )
}

# Generate cleaned input
generate_input_clean <- function(cohort) {
  splice(
    comment(glue("Generate cleaned input dataset - {cohort}")),
    action(
      name = glue("generate_input_{cohort}_clean"),
      run = glue("r:v2 analysis/dataset_clean/dataset_clean.R {cohort}"),
      needs = list(
        glue("generate_cohort_{cohort}"),
        glue("generate_merged_{cohort}")
      ),
      highly_sensitive = list(
        cohort_clean = glue(
          "output/dataset_clean/input_{cohort}_clean.rds"
        ),
        icc_input = glue(
          "output/dataset_clean/icc_input-{cohort}.dta"
        )
      ),
      moderately_sensitive = list(
        flow = glue(
          "output/dataset_clean/flow-cohort_{cohort}.csv"
        ),
        flow_midpoint6 = glue(
          "output/dataset_clean/flow-cohort_{cohort}-midpoint6.csv"
        )
      )
    )
  )
}

# Generate cleaned sensitivity input - sensitivity consultation
generate_input_sensitivity <- function(cohort, sensitivity_type = "sensitivity_consultation") {
  splice(
    comment(glue(
      "Generate cleaned input dataset - {sensitivity_type} - {cohort}"
    )),
    action(
      name = glue(
        "generate_input_{cohort}_clean_{sensitivity_type}"
      ),
      run = glue(
        "r:v2 analysis/dataset_clean_sensitivity/dataset_clean_sensitivity.R {cohort} {sensitivity_type}"
      ),
      needs = list(
        glue("generate_input_{cohort}_clean")
      ),
      highly_sensitive = list(
        cohort_clean_sensitivity = glue(
          "output/dataset_clean/{sensitivity_type}/",
          "input_{cohort}_clean.rds"
        ),
        icc_input_sensitivity = glue(
          "output/dataset_clean/{sensitivity_type}/",
          "icc_input-{cohort}.dta"
        )
      ),
      moderately_sensitive = list(
        flow_sensitivity = glue(
          "output/dataset_clean/{sensitivity_type}/",
          "flow-cohort_{cohort}.csv"
        ),
        flow_sensitivity_midpoint6 = glue(
          "output/dataset_clean/{sensitivity_type}/",
          "flow-cohort_{cohort}-midpoint6.csv"
        )
      )
    )
  )
}

# Generate icc_outcome output
generate_icc_outcome <- function(cohort) {
  splice(
    comment(glue("Generate icc_outcome - {cohort}")),
    action(
      name = glue("generate_icc_outcome_{cohort}"),
      run = glue("stata-mp:v1 analysis/icc/icc_outcome.do {cohort}"),
      needs = list(
        glue("generate_input_{cohort}_clean")
      ),
      moderately_sensitive = list(
        icc_outcome = glue("output/icc_outcome/icc_outcome-{cohort}.csv")
      )
    )
  )
}

# Generate input for trajectory outcome graphs
generate_input_trajectory_outcomes <- function(sensitivity_type = "main") {
  output_suffix <- if (sensitivity_type == "main") {
    ""
  } else {
    paste0("_", sensitivity_type)
  }

  input_actions <- if (sensitivity_type == "main") {
    as.list(glue("generate_input_{cohorts_all}_clean"))
  } else {
    as.list(glue(
      "generate_input_{cohorts_all}_clean_{sensitivity_type}"
    ))
  }

  action_name <- if (sensitivity_type == "main") {
    "generate_input_trajectory_outcomes"
  } else {
    glue("generate_input_trajectory_outcomes_{sensitivity_type}")
  }

  splice(
    comment(glue("Generate input for trajectory outcome graphs - {sensitivity_type}")),
    action(
      name = action_name,
      run = glue("r:v2 analysis/graphs/trajectory_outcomes.R {sensitivity_type}"),
      needs = input_actions,
      moderately_sensitive = list(
        input_trajectory_outcomes =
          glue("output/graphs/input_trajectory_outcomes{output_suffix}.csv")
      )
    )
  )
}

# Generate Table 1 -------------------------------------------------------------
generate_table1 <- function(cohort, sensitivity_type = "main") {
  output_suffix <- if (sensitivity_type == "main") {
    ""
  } else {
    paste0("_", sensitivity_type)
  }

  input_action <- if (sensitivity_type == "main") {
    glue("generate_input_{cohort}_clean")
  } else {
    glue("generate_input_{cohort}_clean_{sensitivity_type}")
  }

  splice(
    comment(glue(
      "Generate Table 1 summary statistics - {cohort} - {sensitivity_type}"
    )),
    action(
      name = glue("generate_table1_{cohort}_{sensitivity_type}"),
      run = glue(
        "r:v2 analysis/table1/table1.R {cohort} {sensitivity_type}"
      ),
      needs = list(
        input_action
      ),
      moderately_sensitive = list(
        table1 = glue(
          "output/table1/table1-cohort_{cohort}{output_suffix}.csv"
        ),
        table1_midpoint6 = glue(
          "output/table1/table1-cohort_{cohort}{output_suffix}-midpoint6.csv"
        )
      )
    )
  )
}


# Generate Table 2 -------------------------------------------------------------
generate_table2 <- function(cohort, sensitivity_type = "main") {
  output_suffix <- if (sensitivity_type == "main") {
    ""
  } else {
    paste0("_", sensitivity_type)
  }

  input_action <- if (sensitivity_type == "main") {
    glue("generate_input_{cohort}_clean")
  } else {
    glue("generate_input_{cohort}_clean_{sensitivity_type}")
  }

  splice(
    comment(glue(
      "Generate Table 2 summary statistics - {cohort} - {sensitivity_type}"
    )),
    action(
      name = glue("generate_table2_{cohort}_{sensitivity_type}"),
      run = glue(
        "r:v2 analysis/table2/table2.R {cohort} {sensitivity_type}"
      ),
      needs = list(
        input_action
      ),
      moderately_sensitive = list(
        table2 = glue(
          "output/table2/table2-cohort_{cohort}{output_suffix}.csv"
        ),
        table2_midpoint6 = glue(
          "output/table2/table2-cohort_{cohort}{output_suffix}-midpoint6.csv"
        )
      )
    )
  )
}

# Create function to run a model -----------------------------------------------
apply_model_function <- function(
  name,
  cohort,
  sensitivity_type = "main"
) {
  input_action <- if (sensitivity_type == "main") {
    glue("generate_input_{cohort}_clean")
  } else {
    glue("generate_input_{cohort}_clean_{sensitivity_type}")
  }

  splice(
    action(
      name = glue("make_model_input-{name}"),
      run = glue("r:v2 analysis/model/make_model_input.R {name}"),
      needs = as.list(input_action),
      highly_sensitive = list(
        model_input = glue("output/model/model_input-{name}.dta")
      )
    ),
    action(
      name = glue("run_regression_model-{name}"),
      run = glue("stata-mp:v1 analysis/model/regression_model.do {name}"),
      needs = c(as.list(glue("make_model_input-{name}"))),
      moderately_sensitive = list(
        model_output_poisson = glue(
          "output/model/model_output_poisson-{name}.csv"
        ),
        model_output_negbin = glue(
          "output/model/model_output_negbin-{name}.csv"
        ),
        model_output_lrtest = glue(
          "output/model/model_output_lrtest-{name}.csv"
        )
      )
    )
  )
}

# Create function for making model outputs --------------------------------------

make_model_output <- function(
  cohort,
  subgroup,
  analysis_type,
  model_type = "regression",
  sensitivity_type = "main"
) {
  cohort_arg <- if (cohort == "all") "all_cohorts" else cohort
  analysis_type_arg <- if (analysis_type == "all") "both_analysis_types" else analysis_type
  sensitivity_type_arg <- if (sensitivity_type == "all") "main_and_sensitivity" else sensitivity_type

  makeout_dir <- if (model_type == "lrtest" || sensitivity_type == "main") {
    "output/make_output/"
  } else {
    paste0("output/make_output/", sensitivity_type, "/")
  }

  cohort_label <- if (cohort == "all") "cohort_all" else cohort
  analysis_label <- if (analysis_type == "mutually_adjusted") "mutually_adj" else analysis_type

  if (model_type == "lrtest") {
    action_name <- glue("make_model_output_lrtest-{subgroup}")
    output_stem <- glue("{cohort_label}-subgroup_{subgroup}")
    output_files <- list(
      model_output_lrtest = glue(
        "{makeout_dir}model_output_lrtest-{output_stem}.csv"
      ),
      model_output_lrtest_midpoint6 = glue(
        "{makeout_dir}model_output_lrtest-{output_stem}-midpoint6.csv"
      )
    )
  } else {
    action_name <- glue("make_model_output-{cohort_label}-{subgroup}-{analysis_label}")
    if (sensitivity_type != "main") {
      action_name <- glue("{action_name}-{sensitivity_type}")
    }
    output_stem <- glue("{cohort_label}-subgroup_{subgroup}-{analysis_label}")
    output_files <- list(
      model_output_regression = glue(
        "{makeout_dir}model_output-{output_stem}.csv"
      ),
      model_output_regression_midpoint6 = glue(
        "{makeout_dir}model_output-{output_stem}-midpoint6.csv"
      )
    )
  }

  # "all" keeps the available cohorts, analysis types or datasets together.
  selected_analyses <- active_analyses
  if (analysis_type != "all") {
    selected_analyses <- selected_analyses %>%
      filter(.data$analysis_type == .env$analysis_type)
  }
  if (sensitivity_type != "all") {
    selected_analyses <- selected_analyses %>%
      filter(.data$sensitivity_type == .env$sensitivity_type)
  }
  if (cohort != "all") {
    selected_analyses <- selected_analyses %>%
      filter(.data$cohort == .env$cohort)
  }
  if (subgroup != "all") {
    selected_analyses <- selected_analyses %>%
      filter(.data$analysis == .env$subgroup)
  }

  if (nrow(selected_analyses) == 0) {
    stop(
      paste0(
        "No active analyses found for cohort = ", cohort,
        ", subgroup = ", subgroup,
        ", analysis_type = ", analysis_type,
        ", sensitivity_type = ", sensitivity_type
      )
    )
  }

  model_needs <- paste0("run_regression_model-", selected_analyses$name)
  if (analysis_type == "mutually_adjusted" || model_type == "lrtest") {
    # Pooled jobs are added after exclusions and use the regressions still enabled.
    model_needs <- intersect(model_needs, names(actions_list))
    if (length(model_needs) == 0L) {
      return(list())
    }
  }

  model_comments <- if (model_type == "lrtest") {
    comment(glue("Generate LR-test outputs {subgroup} - all cohorts, analysis types and datasets"))
  } else {
    comment(glue("Generate model_output {cohort_label} - {analysis_type} - {subgroup}"))
  }
  if (model_type != "lrtest" && sensitivity_type != "main") {
    model_comments <- c(
      model_comments,
      comment(glue("Sensitivity analysis: {sensitivity_type}"))
    )
  }

  splice(
    model_comments,
    action(
      name = action_name,
      run = glue(
        "r:v2 analysis/make_output/make_model_output.R {cohort_arg} {subgroup} {analysis_type_arg} {model_type} {sensitivity_type_arg}"
      ),
      needs = as.list(model_needs),
      moderately_sensitive = output_files
    )
  )
}

# Start building the actions list ----------------------------------------------
actions_list <- c(
  ## Post YAML disclaimer ------------------------------------------------------
  comment(
    "# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #",
    "DO NOT EDIT project.yaml DIRECTLY",
    "This file is created by create_project_actions.R",
    "Edit and run create_project_actions.R to update the project.yaml",
    "# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #"
  ),

  ## Define study dates --------------------------------------------------------
  comment("Define study dates"),
  action(
    name = "study_dates",
    run = "r:v2 analysis/dataset_definition/study_dates.R",
    highly_sensitive = list(
      study_dates_json = "output/dataset_definition/study_dates.json"
    )
  )
)

# Add cohort generation actions ------------------------------------------------
for (cohort in cohorts_all) {
  actions_list <- c(actions_list, generate_cohort(cohort))
}

# Add measure generation actions -----------------------------------------------
measure_actions <- list()

for (flag in cs_args) {
  for (cohort in cohorts_all) {
    date <- cohort_dates[[cohort]]
    comment_text <- glue(
      "Generate measures for {flag} (cross-sectional) - {cohort}"
    )
    name <- glue("generate_measures_{cohort}_{date}_{tolower(flag)}")
    file <- glue("output/measures/measures_{tolower(flag)}_{cohort}.csv")
    arguments <- c(
      "--",
      "--practice_measures",
      "--CS",
      glue("--{flag}"),
      glue("--start_cohort {date}")
    )

    act <- c(
      comment(comment_text),
      action(
        name = name,
        run = glue(
          "ehrql:v1 generate-measures analysis/dataset_definition/measures_cohorts.py --output {file}"
        ),
        arguments = arguments,
        moderately_sensitive = list(
          dataset = file
        )
      )
    )
    measure_actions <- append(measure_actions, act)
  }
}

for (flag in long_args_all) {
  cohorts <- get_measure_cohorts(flag)
  for (cohort in cohorts) {
    date <- cohort_dates[[cohort]]
    if (flag %in% long_args_outcomes) {
      comment_text <- glue(
        "Generate measures for {flag} - {cohort} - main"
      )
      name <- glue("generate_measures_{cohort}_{date}-main-{tolower(flag)}")
      file <- glue("output/measures/measures_{tolower(flag)}_{cohort}_main.csv")
    } else {
      comment_text <- glue(
        "Generate measures for {flag} (longitudinal) - {cohort}"
      )
      name <- glue("generate_measures_{cohort}_{date}-{tolower(flag)}")
      file <- glue("output/measures/measures_{tolower(flag)}_{cohort}.csv")
    }

    arguments <- c(
      "--",
      "--practice_measures",
      "--Long_all",
      glue("--{flag}"),
      glue("--start_cohort {date}")
    )

    act <- c(
      comment(comment_text),
      action(
        name = name,
        run = glue(
          "ehrql:v1 generate-measures analysis/dataset_definition/measures_cohorts.py --output {file}"
        ),
        arguments = arguments,
        moderately_sensitive = list(
          dataset = file
        )
      )
    )
    measure_actions <- append(measure_actions, act)
  }
}

for (subgroup in subgroups) {
  for (flag in c("Consultation", long_args_outcomes)) {
    for (cohort in get_measure_cohorts(flag)) {
      date <- cohort_dates[[cohort]]
      comment_text <- glue(
        "Generate measures for {flag} - {cohort} - {subgroup}"
      )
      name <- glue(
        "generate_measures_{cohort}_{date}-{subgroup}-{tolower(flag)}"
      )
      file <- glue(
        "output/measures/measures_{tolower(flag)}_{cohort}_{subgroup}.csv"
      )
      arguments <- c(
        "--",
        "--practice_measures",
        glue("--Long_{subgroup}"),
        glue("--{flag}"),
        glue("--start_cohort {date}")
      )

      act <- c(
        comment(comment_text),
        action(
          name = name,
          run = glue(
            "ehrql:v1 generate-measures analysis/dataset_definition/measures_cohorts.py --output {file}"
          ),
          arguments = arguments,
          moderately_sensitive = list(
            dataset = file
          )
        )
      )
      measure_actions <- append(measure_actions, act)
    }
  }
}

# Generate cross-sectional measures for subgroups -------------------------------

for (subgroup in subgroups) {
  for (flag in cs_args) {
    for (cohort in cohorts_all) {
      date <- cohort_dates[[cohort]]

      comment_text <- glue(
        "Generate measures for {flag} (cross-sectional) - {cohort} - {subgroup}"
      )

      name <- glue(
        "generate_measures_{cohort}_{date}-{subgroup}-{tolower(flag)}"
      )

      file <- glue(
        "output/measures/measures_{tolower(flag)}_{cohort}_{subgroup}.csv"
      )

      arguments <- c(
        "--",
        "--practice_measures",
        glue("--CS_{subgroup}"),
        glue("--{flag}"),
        glue("--start_cohort {date}")
      )

      act <- c(
        comment(comment_text),
        action(
          name = name,
          run = glue(
            "ehrql:v1 generate-measures analysis/dataset_definition/measures_cohorts.py --output {file}"
          ),
          arguments = arguments,
          moderately_sensitive = list(
            dataset = file
          )
        )
      )

      measure_actions <- append(measure_actions, act)
    }
  }
}

# Append measure actions to main action list -----------------------------------
actions_list <- c(actions_list, measure_actions)

# Add action to check + merge the .csvs generated by the measure actions
for (cohort in cohorts_all) {
  date <- cohort_dates[[cohort]] # Pull in the date for the cohort

  # Define a list of all "generate_measures" actions for the relevant cohort
  # This is what goes into the needs argument in the .yaml action
  measure_action_names <- names(measure_actions)[names(measure_actions) != ""] # Remove all list elements that are empty strings
  generate_measures_list <- measure_action_names[str_detect(
    measure_action_names,
    glue("^generate_measures_{cohort}_")
  )]

  # Actually defining the action to run the analysis/datset_clean/measures_merge.R script for each cohort
  check_and_merge_action <- c(
    comment(glue(
      "Check measures files & generate merged datasets for cohort: {cohort}"
    )),
    action(
      name = glue("generate_merged_{cohort}"),
      run = glue(
        "r:v2 analysis/dataset_clean/measures_merge.R {cohort} {date}"
      ),
      needs = generate_measures_list,
      highly_sensitive = list(
        dataset1 = glue("output/dataset_clean/merged_data_long_{cohort}.csv.gz")
      )
    )
  )
  # Append check_and_merge actions to main action list
  actions_list <- c(actions_list, check_and_merge_action)
}

# Append input_clean + Table 1 + Table 2 actions -------------------------------------------
for (cohort in cohorts_all) {
  actions_list <- c(actions_list, generate_input_clean(cohort))
  actions_list <- c(actions_list, generate_table1(cohort))
  actions_list <- c(actions_list, generate_table2(cohort))
  actions_list <- c(actions_list, generate_icc_outcome(cohort))
  for (sensitivity_type in setdiff(sensitivity_types, "main")) {
    actions_list <- c(actions_list, generate_input_sensitivity(cohort, sensitivity_type))
    actions_list <- c(actions_list, generate_table1(cohort, sensitivity_type))
    actions_list <- c(actions_list, generate_table2(cohort, sensitivity_type))
  }
}
for (sensitivity_type in sensitivity_types) {
  actions_list <- c(
    actions_list,
    generate_input_trajectory_outcomes(sensitivity_type)
  )
}

# Run models for all active analyses ----------------------------------------------
actions_list <- c(
  actions_list,
  comment("Run regression models for all active analyses")
)

run_models_action <- lapply(
  1:nrow(active_analyses),
  function(x) {
    apply_model_function(
      name = active_analyses$name[x],
      cohort = active_analyses$cohort[x],
      sensitivity_type = active_analyses$sensitivity_type[x]
    )
  }
)

# Append run models action to main action list -------------------------------
actions_list <- c(
  actions_list,
  unlist(run_models_action, recursive = FALSE)
)

# Generate single-exposure outputs for each cohort and patient population -----
if ("single_exposure" %in% analysis_types) {
  for (sensitivity_type in sensitivity_types) {
    for (subgroup in model_output_subgroups) {
      for (cohort in cohorts_all) {
        actions_list <- c(
          actions_list,
          make_model_output(cohort, subgroup, "single_exposure", "regression", sensitivity_type)
        )
      }
    }
  }
}

# Add action to generate correlation figures for exposures
# Add actions to generate exposure-correlation outputs ------------------------
for (cohort in cohorts_all) {
  actions_list <- c(
    actions_list,
    comment(
      glue("Generate exposure-correlation outputs - {cohort}")
    ),
    action(
      name = glue("generate_exposure_correlations_{cohort}"),
      run = glue(
        "r:v2 analysis/graphs/correlations_exposures.R {cohort}"
      ),
      needs = list(
        glue("generate_input_{cohort}_clean")
      ),
      moderately_sensitive = list(
        # Domain-specific heatmaps
        heatmap_practice = glue(
          "output/correlations/{cohort}/",
          "heatmap_practice_{cohort}.png"
        ),
        heatmap_age_and_sex = glue(
          "output/correlations/{cohort}/",
          "heatmap_age_and_sex_{cohort}.png"
        ),
        heatmap_ethnicity = glue(
          "output/correlations/{cohort}/",
          "heatmap_ethnicity_{cohort}.png"
        ),
        heatmap_deprivation = glue(
          "output/correlations/{cohort}/",
          "heatmap_deprivation_{cohort}.png"
        ),
        heatmap_other_health = glue(
          "output/correlations/{cohort}/",
          "heatmap_other_health_{cohort}.png"
        ),
        heatmap_smoking = glue(
          "output/correlations/{cohort}/",
          "heatmap_smoking_{cohort}.png"
        ),

        # Domain-specific correlation matrices
        correlations_practice = glue(
          "output/correlations/{cohort}/",
          "correlations_practice_{cohort}.csv"
        ),
        correlations_age_and_sex = glue(
          "output/correlations/{cohort}/",
          "correlations_age_and_sex_{cohort}.csv"
        ),
        correlations_ethnicity = glue(
          "output/correlations/{cohort}/",
          "correlations_ethnicity_{cohort}.csv"
        ),
        correlations_deprivation = glue(
          "output/correlations/{cohort}/",
          "correlations_deprivation_{cohort}.csv"
        ),
        correlations_other_health = glue(
          "output/correlations/{cohort}/",
          "correlations_other_health_{cohort}.csv"
        ),
        correlations_smoking = glue(
          "output/correlations/{cohort}/",
          "correlations_smoking_{cohort}.csv"
        ),

        # Overall correlation outputs
        heatmap_all_exposures = glue(
          "output/correlations/{cohort}/",
          "heatmap_all_exposures_{cohort}.png"
        ),
        correlations_all_exposures = glue(
          "output/correlations/{cohort}/",
          "correlations_all_exposures_{cohort}.csv"
        ),
        heatmap_mutually_adjusted_exposures = glue(
          "output/correlations/{cohort}/",
          "heatmap_mutually_adjusted_exposures_{cohort}.png"
        ),
        correlations_mutually_adjusted_exposures = glue(
          "output/correlations/{cohort}/",
          "correlations_mutually_adjusted_exposures_{cohort}.csv"
        ),
        vif_mutually_adjusted_exposures = glue(
          "output/correlations/{cohort}/",
          "vif_mutually_adjusted_exposures_{cohort}.csv"
        ),
        high_correlation_pairs = glue(
          "output/correlations/{cohort}/",
          "high_correlation_pairs_07_{cohort}.csv"
        ),
        pairwise_n_all_exposures = glue(
          "output/correlations/{cohort}/",
          "pairwise_n_all_exposures_{cohort}.csv"
        ),
        pairwise_n_all_exposures_midpoint6 = glue(
          "output/correlations/{cohort}/",
          "pairwise_n_all_exposures_{cohort}-midpoint6.csv"
        ),
        correlation_pairs_all_exposures = glue(
          "output/correlations/{cohort}/",
          "correlation_pairs_all_exposures_{cohort}.csv"
        )
      )
    )
  )
}

# Temporarily remove unwanted actions ------------------------------------------
# Remove model inputs, regressions and combined outputs together.
# Main analyses: skip postcovid1 and postcovid2.
# Sensitivity analyses: skip postcovid1, postcovid2 and postcovid3.
main_model_cohorts_to_skip <- c("postcovid1", "postcovid2")
sensitivity_model_cohorts_to_skip <- c("postcovid1", "postcovid2", "postcovid3")

model_names_to_skip <- active_analyses |>
  dplyr::filter(
    (.data$cohort %in% main_model_cohorts_to_skip &
      .data$sensitivity_type == "main") |
      (.data$cohort %in% sensitivity_model_cohorts_to_skip &
        .data$sensitivity_type != "main")
  ) |>
  dplyr::pull(name)

regression_actions_to_skip <- paste0("run_regression_model-", model_names_to_skip)

# Remove any combined model output that needs an excluded regression.
model_output_actions <- names(actions_list)[
  startsWith(names(actions_list), "make_model_output-")
]

model_outputs_to_skip <- model_output_actions[
  vapply(
    actions_list[model_output_actions],
    function(action) {
      any(unlist(action$needs, use.names = FALSE) %in% regression_actions_to_skip)
    },
    logical(1)
  )
]

# Set this to character(0) to restore all model actions.
# TRUE: skip the specified model actions.
# FALSE: restore all model actions.
skip_model_actions <- FALSE

temporarily_unwanted_actions <- if (skip_model_actions) {
  c(
    paste0("make_model_input-", model_names_to_skip),
    regression_actions_to_skip,
    model_outputs_to_skip
  )
} else {
  character(0)
}

actions_list <- actions_list[
  !names(actions_list) %in% temporarily_unwanted_actions
]

# Generate mutually adjusted outputs across cohorts for each patient population.
# Add these after exclusions so each pool uses the regressions still enabled.
if ("mutually_adjusted" %in% analysis_types) {
  for (sensitivity_type in sensitivity_types) {
    for (subgroup in model_output_subgroups) {
      actions_list <- c(
        actions_list,
        make_model_output("all", subgroup, "mutually_adjusted", "regression", sensitivity_type)
      )
    }
  }
}

# Generate one LR-test output job per population using all enabled regressions.
for (subgroup in model_output_subgroups) {
  actions_list <- c(
    actions_list,
    make_model_output(
      cohort = "all",
      subgroup = subgroup,
      analysis_type = "all",
      model_type = "lrtest",
      sensitivity_type = "all"
    )
  )
}

# Check dependencies before writing project.yaml -------------------------------
missing_needs <- lapply(actions_list, function(action) {
  if (!is.list(action) || is.null(action$needs)) {
    return(character(0))
  }

  setdiff(unlist(action$needs, use.names = FALSE), names(actions_list))
})
missing_needs <- missing_needs[lengths(missing_needs) > 0L]

if (length(missing_needs) > 0L) {
  missing_details <- vapply(
    missing_needs,
    function(needs) paste(needs, collapse = ", "),
    character(1)
  )

  stop(
    "Undefined action dependencies; project.yaml was not written:\n",
    paste(paste0(names(missing_needs), ": ", missing_details), collapse = "\n")
  )
}

# Combine actions into project list --------------------------------------------
project_list <- splice(
  defaults_list,
  list(actions = actions_list)
)

# Convert list to yaml, reformat, and output a .yaml file ----------------------

as.yaml(project_list, indent = 2) %>%
  # convert comment actions to comments
  convert_comment_actions() %>%
  # add one blank line before level 1 and level 2 keys
  str_replace_all("\\\n(\\w)", "\n\n\\1") %>%
  str_replace_all("\\\n\\s\\s(\\w)", "\n\n  \\1") %>%
  writeLines("project.yaml")

# Return number of actions -----------------------------------------------------

count_run_elements <- function(x) {
  if (!is.list(x)) {
    return(0)
  }

  # Check if any names of this list are "run"
  current_count <- sum(names(x) == "run", na.rm = TRUE)

  # Recursively check all elements in the list
  return(current_count + sum(sapply(x, count_run_elements)))
}

print(paste0(
  "YAML created with ",
  count_run_elements(actions_list),
  " actions."
))
