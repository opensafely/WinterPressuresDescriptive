# Load libraries ---------------------------------------------------------------
print("Load libraries")

library(magrittr)
library(tidyverse)
library(purrr)
library(data.table)
library(tidyverse)
library(svglite)
library(VennDiagram)
library(grid)
library(gridExtra)
library(ggtext)
library(patchwork)

# Specify paths ----------------------------------------------------------------
print("Specify paths")

# NOTE:
# This file is used to specify paths and is in the .gitignore to keep your information secret.
# A file called specify_paths_example.R is provided for you to fill in.
# Please remove "_example" from the file name and add your specific file paths before running this script.

source("analysis/specify_paths.R")

# Choose one model for all figures: "mdl_crude", "mdl_age_sex" or "mdl_max_adj".
selected_model <- "mdl_crude"
model_choices <- c("mdl_crude", "mdl_age_sex", "mdl_max_adj")

# These figures share axis limits across models and main/sensitivity analyses.
figure_sets <- list(
    list(outcomes = c("ec", "ec_acsc_any"), cohorts = "postcovid3"),
    list(outcomes = c("apc", "apc_unpl"), cohorts = c("precovid", "postcovid3")),
    list(outcomes = c("apc_acsc_any", "apc_unpl_acsc_any"), cohorts = c("precovid", "postcovid3"))
)

# Make post-release directory --------------------------------------------------
print("Make post-release directory")

dir.create("output/post_release/", recursive = TRUE, showWarnings = FALSE)
output_folder <- "output/post_release"

# Create output folder for plots
plot_dir <- file.path(output_folder, "/forest_plots")
dir.create(plot_dir, showWarnings = FALSE)

# Add plot labels ---------------------------------------------------------
print("Add plot labels")

labels <- readr::read_csv("lib/labels.csv", show_col_types = FALSE)

# Define group order for plotting
group_order <- c(
    # "Practice region*",
    "Practice rurality",
    "List size",
    "Monthly consultation",
    "Age",
    "Sex",
    "Ethnicity",
    "Deprivation",
    "Smoking Status",
    "Obesity",
    "Care home residence"
)

practice_groups <- c(
    # "Practice region*",
    "Practice rurality",
    "List size",
    "Monthly consultation"
)

case_mix_groups <- setdiff(
    group_order,
    practice_groups
)

# Calculate paired model-estimated weekly rate differences.
#
# Inputs are rates per patient-week and their JOINT uncertainty, as exported
# by the regression model. *_raw columns retain those units; the columns
# without _raw are multiplied by rate_multiplier (10,000 by default).
# Reference rows are display anchors only: their supplied rates and calculated
# differences remain unchanged/missing, while rate_difference_plot is zero.
add_absolute_rates <- function(df, rate_multiplier = 10000, conf_level = 0.95) {
    if (!is.data.frame(df)) {
        stop("df must be a data frame.")
    }
    if (!is.numeric(rate_multiplier) || length(rate_multiplier) != 1L ||
        !is.finite(rate_multiplier) || rate_multiplier <= 0) {
        stop("rate_multiplier must be one finite positive number.")
    }
    if (!is.numeric(conf_level) || length(conf_level) != 1L ||
        !is.finite(conf_level) || conf_level <= 0 || conf_level >= 1) {
        stop("conf_level must be one finite number between 0 and 1.")
    }

    rate_vars <- c(
        "rate_reference", "rate_comparison",
        "rate_reference_se", "rate_comparison_se", "rate_pair_cov"
    )
    missing_vars <- setdiff(rate_vars, names(df))
    if (length(missing_vars) > 0L) {
        stop("Missing predicted-rate columns: ", paste(missing_vars, collapse = ", "))
    }
    nonnumeric_vars <- rate_vars[
        !vapply(df[rate_vars], is.numeric, logical(1))
    ]
    if (length(nonnumeric_vars) > 0L) {
        stop("Predicted-rate columns must be numeric: ",
             paste(nonnumeric_vars, collapse = ", "))
    }

    if (".is_reference" %in% names(df)) {
        if (!is.logical(df$.is_reference) || anyNA(df$.is_reference)) {
            stop(".is_reference must be logical and contain no missing values.")
        }
        is_reference <- df$.is_reference
    } else if ("term" %in% names(df)) {
        is_reference <- !is.na(df$term) &
            grepl("\\(ref\\)\\s*$", as.character(df$term))
    } else {
        is_reference <- rep(FALSE, nrow(df))
    }

    n <- nrow(df)
    reference <- df$rate_reference
    comparison <- df$rate_comparison
    reference_se <- df$rate_reference_se
    comparison_se <- df$rate_comparison_se
    pair_cov <- df$rate_pair_cov

    has_missing <- Reduce(`|`, lapply(df[rate_vars], is.na))
    all_finite <- Reduce(`&`, lapply(df[rate_vars], is.finite))
    # Inf/-Inf are invalid even when another element in the pair is missing.
    has_infinite <- Reduce(`|`, lapply(df[rate_vars], is.infinite))

    var_reference <- reference_se^2
    var_comparison <- comparison_se^2
    se_product <- reference_se * comparison_se
    paired_variance <- var_reference + var_comparison - 2 * pair_cov

    # Allow only numerical / CSV-rounding error in a near-singular VCE.
    relative_tolerance <- 1e-7
    covariance_tolerance <- relative_tolerance * pmax(
        abs(pair_cov), abs(se_product), .Machine$double.xmin
    )
    variance_tolerance <- relative_tolerance * pmax(
        var_reference + var_comparison + 2 * abs(pair_cov),
        .Machine$double.xmin
    )

    pair_valid <- all_finite &
        reference > 0 & comparison > 0 &
        reference_se >= 0 & comparison_se >= 0 &
        is.finite(var_reference) & is.finite(var_comparison) &
        is.finite(se_product) & is.finite(paired_variance) &
        abs(pair_cov) <= se_product + covariance_tolerance &
        paired_variance >= -variance_tolerance
    pair_valid[is.na(pair_valid)] <- FALSE
    estimated <- !is_reference & pair_valid

    status <- rep("missing", n)
    status[!is_reference &
               ((!has_missing & !pair_valid) | has_infinite)] <- "invalid"
    status[estimated] <- "estimated"
    status[is_reference] <- "reference"

    raw_difference <- raw_se <- raw_lci <- raw_uci <- rep(NA_real_, n)
    critical_value <- stats::qnorm((1 + conf_level) / 2)
    raw_difference[estimated] <- comparison[estimated] - reference[estimated]
    raw_se[estimated] <- sqrt(pmax(paired_variance[estimated], 0))
    raw_lci[estimated] <- raw_difference[estimated] -
        critical_value * raw_se[estimated]
    raw_uci[estimated] <- raw_difference[estimated] +
        critical_value * raw_se[estimated]

    # Preserve supplied input columns, including levels, covariance and rates.
    df$rate_difference_raw <- raw_difference
    df$rate_difference_se_raw <- raw_se
    df$rate_difference_lci_raw <- raw_lci
    df$rate_difference_uci_raw <- raw_uci
    df$rate_difference <- rate_multiplier * raw_difference
    df$rate_difference_se <- rate_multiplier * raw_se
    df$rate_difference_lci <- rate_multiplier * raw_lci
    df$rate_difference_uci <- rate_multiplier * raw_uci
    df$rate_difference_plot <- df$rate_difference
    df$rate_difference_plot[is_reference] <- 0
    df$abs_status <- status

    n_invalid <- sum(status == "invalid")
    if (n_invalid > 0L) {
        warning(
            n_invalid,
            " invalid predicted-rate pair(s); absolute differences left missing.",
            call. = FALSE
        )
    }
    df
}

# Round the pooled point estimates outwards to set common plotting limits.
shared_limits <- function(values, step, reference) {
    extent <- range(c(reference - step, reference + step, values[is.finite(values)]))
    units <- round(extent / step, 10)
    limits <- round(c(floor(units[1]), ceiling(units[2])) * step, 10)
    # Never put zero on the logarithmic IRR axis.
    if (reference == 1 && limits[1] <= 0) limits[1] <- extent[1]
    limits
}

# Label a tick when the observed minimum or maximum reaches its midpoint.
# Ties go outwards: 1.25 shows 1.3, and -12.5 shows -15.
visible_breaks <- function(values, step, reference) {
    extent <- range(c(reference, values[is.finite(values)]))
    n <- floor(round(abs(extent - reference) / step, 10) + 0.5)
    ticks <- round(reference + seq.int(-n[1], n[2]) * step, 10)
    if (reference == 1) ticks <- ticks[ticks > 0]
    ticks
}

# regression <- "negbin"
# sub_group <- "main"
# outcome_names <- c("apc", "apc_unpl", "apc_acsc_any", "apc_unpl_acsc_any")
# cohorts <- c("precovid", "postcovid3")
# practice_char <- "practice"
# regression can be negbin or poisson
# Select all/unplanned admissions or A&E outcomes, with or without ACSC restrictions.
plot_irr <- function(
    regression,
    sub_group,
    outcome_names,
    cohorts,
    practice_char = "all",
    sensitivity_type = "main",
    model = selected_model
) {
    if (!is.character(model) || length(model) != 1L ||
        !model %in% model_choices) {
        stop("Choose one model: 'mdl_crude', 'mdl_age_sex' or 'mdl_max_adj'.")
    }

    # CMS characteristics are shown only in patient-group figures.
    if (sub_group != "main") {
        cms_groups <- labels %>%
            filter(
                term %in% c("cms_mean", "cms_2plus", "cms_3plus"),
                !is.na(group)
            ) %>%
            pull(group)
        group_order <- unique(c(group_order, cms_groups))
        case_mix_groups <- setdiff(group_order, practice_groups)
    }

    # Load data --------------------------------------------------------------------
    print("Load model output")

    df <- readr::read_csv(
        "output/post_release/plot_model_output.csv",
        show_col_types = FALSE
    )

    rate_columns <- c(
        "rate_reference", "rate_comparison",
        "rate_reference_se", "rate_comparison_se", "rate_pair_cov"
    )
    missing_rate_columns <- setdiff(rate_columns, names(df))
    if (length(missing_rate_columns)) {
        stop(
            "Missing released predicted-rate columns: ",
            paste(missing_rate_columns, collapse = ", ")
        )
    }
    # Determine shared limits before choosing one model or dataset variant.
    # Include any extra outcome/cohort combination requested in a custom call.
    axis_scope <- bind_rows(
        lapply(figure_sets, function(fig) {
            expand.grid(outcome = fig$outcomes, cohort = fig$cohorts, stringsAsFactors = FALSE)
        }),
        expand.grid(outcome = outcome_names, cohort = cohorts, stringsAsFactors = FALSE)
    )
    df <- df %>%
        filter(
            .data$model %in% model_choices,
            model_type == regression,
            analysis == sub_group,
            grepl("^exp_(num|cat)_", term)
        ) %>%
        mutate(
            sensitivity_type = coalesce(
                str_extract(name, "(?<=-)sensitivity.*$"),
                "main"
            ),
            outcome = str_remove(outcome, paste0("_", analysis, "$")),
            exposure = str_remove(term, "^exp_(num|cat)_"),
            across(all_of(rate_columns), as.numeric)
        ) %>%
        semi_join(axis_scope, by = c("outcome", "cohort")) %>%
        filter(
            exposure %in% labels$term[labels$group %in% group_order],
            sub_group != "main" | !str_detect(exposure, "^cms_")
        ) %>%
        add_absolute_rates(rate_multiplier = 10000)
    irr_break_step <- 0.1
    aer_break_step <- 5
    x_limits <- shared_limits(df$irr[df$irr > 0], irr_break_step, 1)
    abs_limits <- shared_limits(df$rate_difference, aer_break_step, 0)

    # Filter data ------------------------------------------------------------------
    print("Filter data")

    df <- df %>%
        filter(
            .data$model == .env$model,
            .data$sensitivity_type == .env$sensitivity_type,
            cohort %in% cohorts,
            outcome %in% outcome_names
        ) %>%
        select(
            name,
            sensitivity_type,
            cohort,
            analysis,
            exposure,
            outcome,
            model,
            term,
            irr,
            lci,
            uci,
            n_obs_midpoint6,
            all_of(rate_columns),
            starts_with("rate_difference"),
            abs_status
        ) %>%
        mutate(
            cohort = factor(
                cohort,
                levels = c(
                    "precovid",
                    "postcovid1",
                    "postcovid2",
                    "postcovid3"
                )
            ),
            exposure = factor(exposure) # will control y-axis order later
        )

    df <- df %>%
        rename(
            difference = rate_difference_plot,
            difference_lci = rate_difference_lci,
            difference_uci = rate_difference_uci,
            absolute_status = abs_status
        )

    # --- Join EXPOSURE labels ---
    exposure_labels <- labels %>%
        filter(!str_detect(term, "apc|ec")) %>%
        select(term, exposure_label = label, group, ref)

    df <- df %>%
        left_join(
            exposure_labels,
            by = c("exposure" = "term")
        ) %>%
        filter(!is.na(exposure_label))

    # --- Join OUTCOME label ---
    outcome_labels <- labels %>%
        select(term, outcome_label = label, outcome_group = group, outcome_ref = ref)

    df <- df %>%
        left_join(
            outcome_labels,
            by = c("outcome" = "term")
        )
    outcome_levels <- df %>%
        distinct(
            outcome_group,
            outcome_label,
            outcome_ref
        ) %>%
        mutate(
            outcome_group = factor(
                outcome_group,
                levels = c(
                    "admitted patient care",
                    "acsc admitted patient care",
                    "emergency care"
                )
            )
        ) %>%
        arrange(
            outcome_group,
            outcome_ref
        ) %>%
        pull(outcome_label)

    df <- df %>%
        mutate(
            outcome_label = factor(
                outcome_label,
                levels = outcome_levels
            )
        )
    outcome_group <- unique(df$outcome_group)[1]

    # --- Join COHORT labels ---
    cohort_labels <- labels %>%
        filter(term %in% cohorts) %>%
        select(term, label)

    df <- df %>%
        left_join(
            cohort_labels,
            by = c("cohort" = "term")
        ) %>%
        rename(cohort_label = label)

    cohort_suffix <- if (identical(
        cohorts,
        c("precovid", "postcovid1", "postcovid2", "postcovid3")
    )) {
        "all"
    } else if (identical(
        cohorts,
        c("precovid", "postcovid3")
    )) {
        "prepost3"
    } else {
        paste(gsub("postcovid", "post", cohorts), collapse = "_")
    }

    # --- Join analysis labels ---
    analysis_label <- labels %>%
        filter(
            term %in% c(sub_group)
        ) %>%
        pull(label)

    # --- Factor setup ---
    df <- df %>%
        mutate(
            cohort_label = factor(
                cohort_label,
                levels = cohort_labels$label
            )
        ) %>%
        mutate(
            group = factor(
                group,
                levels = group_order
            ),
            ref_order = if_else(is.na(ref), Inf, ref)
        ) %>%
        filter(!is.na(group)) %>%
        arrange(group, ref_order, outcome_ref)

    if (!nrow(df)) {
        stop("No labelled exposure estimates remain. Check the selected model, outcomes and labels.")
    }

    practice_char <- match.arg(
        practice_char,
        c("all", "practice", "case_mix")
    )

    # filter the df according to the practice_char argument
    is_ec <- all(str_detect(outcome_names, "^ec"))
    combined_all <- practice_char == "all"

    if (practice_char == "practice") {
        df <- df %>%
            filter(group %in% practice_groups)
    } else if (practice_char == "case_mix") {
        df <- df %>%
            filter(group %in% case_mix_groups)
    }

    # Use the characteristic names directly; MAD values are not shown in labels.
    table_side <- df %>%
        distinct(exposure_label) %>%
        mutate(
            exposure_label = as.character(exposure_label),
            exposure_label_full = exposure_label
        )

    # Regions where TPP practices cover <50% of the regional population
    # low_coverage_regions <- c(
    #     "South East",
    #     "London",
    #     "West Midlands",
    #     "North West",
    #     "North East"
    # )

    # table_side <- table_side %>%
    #     mutate(
    #         exposure_label_full = if_else(
    #             exposure_label %in% low_coverage_regions,
    #             paste0(exposure_label_full, "<sup><span style='font-size:10pt;'><b>*</b></span></sup>"),
    #             exposure_label_full
    #         )
    #     )

    # Groups that require a separate subtitle.
    # Single characteristics such as list size and obesity do not need
    # a subtitle because this would repeat the characteristic name.
    groups_with_subtitle <- c(
        # "Practice region*",
        "Practice rurality",
        "Age",
        "Sex",
        "Ethnicity",
        "Deprivation",
        "Smoking Status"
    )
    # Bold characteristic labels without adding scaling information.
    format_single_label <- function(x) {
        paste0("<b>", x, "</b>")
    }

    if (combined_all) {
        # Main sections
        practice_section <- "Practice characteristics"

        case_mix_section <- if ("cms_mean" %in% as.character(df$exposure)) {
            "Patient case-mix"
        } else {
            "Patient case-mix (% of patients in the practice)"
        }

        section_order <- c(
            practice_section,
            case_mix_section
        )

        # Create an identifier for each plotted characteristic
        df <- df %>%
            mutate(
                section = if_else(
                    group %in% practice_groups,
                    practice_section,
                    case_mix_section
                ),
                group_character = as.character(group),
                exposure_character = as.character(exposure_label),
                plot_row = paste(
                    "item",
                    group_character,
                    exposure_character,
                    sep = "|||"
                )
            )

        # One row per characteristic, in the required order
        item_rows <- df %>%
            distinct(
                section,
                group_character,
                exposure_character,
                plot_row,
                ref_order
            ) %>%
            left_join(
                table_side %>%
                    select(
                        exposure_character = exposure_label,
                        exposure_label_full
                    ),
                by = "exposure_character"
            ) %>%
            arrange(
                factor(section, levels = section_order),
                match(group_character, group_order),
                ref_order
            )

        # Construct subgroup headings and characteristics within each section.
        # Each section gets its own horizontal row of outcome facets below.
        row_structure <- purrr::map_dfr(
            section_order,
            function(section_name) {
                groups_in_section <- group_order[
                    group_order %in%
                        item_rows$group_character[
                            item_rows$section == section_name
                        ]
                ]

                group_rows <- purrr::map_dfr(
                    groups_in_section,
                    function(group_name) {
                        rows_in_group <- item_rows %>%
                            filter(
                                section == section_name,
                                group_character == group_name
                            ) %>%
                            arrange(ref_order)

                        has_subtitle <- group_name %in%
                            groups_with_subtitle

                        characteristic_rows <- rows_in_group %>%
                            transmute(
                                plot_row,
                                y_label = if (has_subtitle) {
                                    paste0(
                                        "&nbsp;&nbsp;&nbsp;",
                                        exposure_label_full
                                    )
                                } else {
                                    format_single_label(exposure_label_full)
                                },
                                row_type = "characteristic"
                            )

                        if (has_subtitle) {
                            bind_rows(
                                tibble(
                                    plot_row = paste(
                                        "group",
                                        group_name,
                                        sep = "|||"
                                    ),
                                    y_label = paste0(
                                        "<b>",
                                        group_name,
                                        "</b>"
                                    ),
                                    row_type = "subgroup"
                                ),
                                characteristic_rows
                            )
                        } else {
                            characteristic_rows
                        }
                    }
                )

                group_rows %>%
                    mutate(section = section_name)
            }
        )

        # ggplot displays the first factor level at the bottom
        row_levels <- rev(row_structure$plot_row)

        y_labels <- row_structure$y_label
        names(y_labels) <- row_structure$plot_row

        df <- df %>%
            mutate(
                plot_row = factor(
                    plot_row,
                    levels = row_levels
                )
            )
    } else {
        # Add subgroup headings to the separate practice and case-mix plots
        df <- df %>%
            mutate(
                group_character = as.character(group),
                exposure_character = as.character(exposure_label),
                plot_row = paste(
                    "item",
                    group_character,
                    exposure_character,
                    sep = "|||"
                )
            )

        # Obtain one row for each characteristic
        item_rows <- df %>%
            distinct(
                group_character,
                exposure_character,
                plot_row,
                ref_order
            ) %>%
            left_join(
                table_side %>%
                    select(
                        exposure_character = exposure_label,
                        exposure_label_full
                    ),
                by = "exposure_character"
            ) %>%
            arrange(
                match(group_character, group_order),
                ref_order
            )

        # Retain only groups present in the current figure
        groups_in_plot <- group_order[
            group_order %in% item_rows$group_character
        ]

        # Construct:
        # subgroup heading -> indented characteristics
        row_structure <- purrr::map_dfr(
            groups_in_plot,
            function(group_name) {
                has_subtitle <- group_name %in% groups_with_subtitle

                characteristic_rows <- item_rows %>%
                    filter(
                        group_character == group_name
                    ) %>%
                    arrange(ref_order) %>%
                    transmute(
                        plot_row,
                        y_label = if (has_subtitle) {
                            paste0(
                                "&nbsp;&nbsp;&nbsp;",
                                exposure_label_full
                            )
                        } else {
                            format_single_label(exposure_label_full)
                        },
                        row_type = "characteristic"
                    )

                group_display <- if_else(
                    group_name == "Smoking Status",
                    "Smoking status",
                    group_name
                )

                if (has_subtitle) {
                    bind_rows(
                        tibble(
                            plot_row = paste(
                                "group",
                                group_name,
                                sep = "|||"
                            ),
                            y_label = paste0(
                                "<span style='font-size:14pt;'>",
                                "<b>",
                                group_display,
                                "</b>",
                                "</span>"
                            ),
                            row_type = "subgroup"
                        ),
                        characteristic_rows
                    )
                } else {
                    characteristic_rows
                }
            }
        )

        # The first factor level appears at the bottom of a ggplot
        row_levels <- rev(row_structure$plot_row)

        y_labels <- row_structure$y_label
        names(y_labels) <- row_structure$plot_row

        df <- df %>%
            mutate(
                plot_row = factor(
                    plot_row,
                    levels = row_levels
                )
            )
    }

    # Give both panels exactly the same vertical positions for each cohort.
    bar_height <- 0.58 / length(cohorts)
    cohort_offsets <- if (length(cohorts) == 1L) {
        0
    } else if (length(cohorts) == 2L) {
        # The two bars meet at the centre of the characteristic row.
        c(bar_height / 2, -bar_height / 2)
    } else {
        seq(0.22, -0.22, length.out = length(cohorts))
    }
    df <- df %>%
        mutate(
            .row_position = as.numeric(plot_row),
            .plot_y = .row_position + cohort_offsets[match(as.character(cohort), cohorts)]
        )

    # Make paired relative and absolute plots ------------------------------------
    # .row_position is as.numeric(plot_row); .plot_y adds the cohort dodge.

    cohort_colours <- c(
        precovid = "#F8766D",
        postcovid1 = "#7CAE00",
        postcovid2 = "#00BFC4",
        postcovid3 = "#C77CFF"
    )
    cohort_breaks <- cohort_labels$label[match(cohorts, cohort_labels$term)]
    cohort_colours <- setNames(unname(cohort_colours[cohorts]), cohort_breaks)

    visible_outcomes <- outcome_names[outcome_names %in% df$outcome]
    outcome_titles <- df %>%
        distinct(outcome, outcome_label) %>%
        mutate(outcome_label = as.character(outcome_label))

    # Use the same tick labels and gridlines for all outcomes in this figure.
    # Round the extremes across both sections and all displayed cohorts.
    x_breaks <- visible_breaks(df$irr[df$irr > 0], irr_break_step, 1)
    aer_breaks <- visible_breaks(df$difference, aer_break_step, 0)
    guide_breaks <- unique(c(-aer_break_step, aer_breaks, aer_break_step))

    section_names <- if (combined_all) {
        c(practice_section, case_mix_section)
    } else {
        if (practice_char == "practice") {
            "Practice characteristics"
        } else {
            if ("cms_mean" %in% as.character(df$exposure)) {
                "Patient case-mix"
            } else {
                "Patient case-mix (% of patients in the practice)"
            }
        }
    }

    # Each section keeps its own rows, while sharing column positions and scales.
    section_rows_list <- lapply(section_names, function(section_name) {
        rows <- if (combined_all) {
            row_structure %>% filter(section == section_name)
        } else {
            row_structure
        }
        rows %>%
            mutate(
                plot_row = as.character(plot_row),
                .local_y = rev(seq_len(n())),
                .label = unname(y_labels[plot_row])
            )
    })
    names(section_rows_list) <- section_names
    section_names <- section_names[vapply(section_rows_list, nrow, integer(1)) > 0L]

    common_theme <- theme_bw(base_size = 14) +
        theme(
            panel.border = element_blank(),
            panel.grid.major.x = element_line(colour = "grey93", linewidth = 0.25),
            panel.grid.minor = element_blank(),
            panel.grid.major.y = element_blank(),
            axis.ticks = element_blank(),
            axis.text.y = element_blank(),
            axis.title.y = element_blank(),
            axis.text.x = element_text(size = 14),
            axis.title.x = element_text(size = 14, margin = margin(t = 12)),
            plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
            plot.margin = margin(t = 5, r = 5, b = 8, l = 5),
            legend.position = "bottom",
            legend.title = element_blank(),
            legend.text = element_text(size = 14)
        )

    colour_scale <- function() {
        scale_colour_manual(
            name = NULL,
            values = cohort_colours,
            breaks = cohort_breaks,
            drop = FALSE
        )
    }

    # Arrowheads indicate estimates or confidence intervals beyond a fixed axis.
    range_arrows <- function(data, estimate, lower, upper, limits) {
        left <- data[
            (!is.na(data[[lower]]) & data[[lower]] < limits[1]) |
                (!is.na(data[[estimate]]) & data[[estimate]] < limits[1]),
            , drop = FALSE
        ]
        right <- data[
            (!is.na(data[[upper]]) & data[[upper]] > limits[2]) |
                (!is.na(data[[estimate]]) & data[[estimate]] > limits[2]),
            , drop = FALSE
        ]
        left <- left %>% mutate(
            .edge_start = limits[1] + diff(limits) * 0.02,
            .edge_end = limits[1]
        )
        right <- right %>% mutate(
            .edge_start = limits[2] - diff(limits) * 0.02,
            .edge_end = limits[2]
        )
        list(
            geom_segment(
                data = left,
                aes(x = .edge_start, xend = .edge_end,
                    y = .local_y, yend = .local_y, colour = cohort_label),
                arrow = grid::arrow(length = grid::unit(1.7, "mm"), type = "closed"),
                linewidth = 0.3,
                inherit.aes = FALSE, show.legend = FALSE
            ),
            geom_segment(
                data = right,
                aes(x = .edge_start, xend = .edge_end,
                    y = .local_y, yend = .local_y, colour = cohort_label),
                arrow = grid::arrow(length = grid::unit(1.7, "mm"), type = "closed"),
                linewidth = 0.3,
                inherit.aes = FALSE, show.legend = FALSE
            )
        )
    }

    text_header <- function(text, left = FALSE, size = 16) {
        patchwork::wrap_elements(
            full = grid::textGrob(
                text,
                x = if (left) 0 else 0.5,
                hjust = if (left) 0 else 0.5,
                gp = grid::gpar(fontsize = size, fontface = "bold")
            )
        )
    }

    # One characteristic column followed by an IRR/excess-rate pair per outcome.
    plots <- list(text_header("", left = TRUE))
    for (outcome_value in visible_outcomes) {
        label <- outcome_titles$outcome_label[
            match(outcome_value, outcome_titles$outcome)
        ]
        plots[[length(plots) + 1L]] <- text_header(
            stringr::str_wrap(label, width = 35)
        )
    }
    header_ids <- c(1L, rep(seq_along(visible_outcomes) + 1L, each = 2L))
    design <- matrix(header_ids, nrow = 1L)

    # Shared column headings apply to both characteristic sections.
    column_headings <- c(
        "",
        rep(c("IRR (95% CI)", "AER (95% CI)"),
            length(visible_outcomes))
    )
    column_header_ids <- length(plots) + seq_along(column_headings)
    plots <- c(plots, lapply(column_headings, text_header, size = 14))
    design <- rbind(design, column_header_ids)
    layout_heights <- c(0.6, 0.6)

    for (section_name in section_names) {
        rows <- section_rows_list[[section_name]]
        y_limits <- c(0.5, nrow(rows) + 0.5)
        section_df <- if (combined_all) {
            df %>% filter(section == section_name)
        } else {
            df
        }
        section_df <- section_df %>%
            mutate(
                .local_y = rows$.local_y[
                    match(as.character(plot_row), rows$plot_row)
                ] + .plot_y - .row_position
            )
        bottom_section <- identical(section_name, tail(section_names, 1L))

        plots[[length(plots) + 1L]] <- text_header(
            section_name, left = TRUE, size = 17
        )
        design <- rbind(design, rep(length(plots), length(header_ids)))
        layout_heights <- c(layout_heights, 0.5)

        label_plot <- ggplot(rows, aes(x = 0, y = .local_y)) +
            ggtext::geom_richtext(
                aes(label = .label),
                hjust = 0,
                size = 14 / ggplot2::.pt,
                fill = NA,
                label.color = NA,
                label.padding = grid::unit(0, "pt")
            ) +
            scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
            scale_y_continuous(limits = y_limits, breaks = NULL, expand = c(0, 0)) +
            labs(x = if (bottom_section) "\n" else NULL) +
            common_theme +
            theme(
                panel.grid = element_blank(),
                panel.grid.major.x = element_blank(),
                axis.text.x = element_blank(),
                legend.position = "none"
            )
        plots[[length(plots) + 1L]] <- label_plot
        body_ids <- length(plots)

        for (outcome_value in visible_outcomes) {
            dd <- section_df %>% filter(outcome == outcome_value)
            rr <- ggplot(dd, aes(y = .local_y, colour = cohort_label)) +
                geom_vline(
                    xintercept = 1, colour = "grey60",
                    linetype = "dashed", linewidth = 0.5
                ) +
                geom_errorbar(
                    data = dd %>% filter(is.finite(lci), is.finite(uci)),
                    aes(xmin = lci, xmax = uci),
                    orientation = "y", width = 0.18,
                    linewidth = 0.5, show.legend = FALSE
                ) +
                geom_point(
                    data = dd %>% filter(is.finite(irr), irr >= x_limits[1], irr <= x_limits[2]),
                    aes(x = irr), size = 1.9
                ) +
                range_arrows(dd, "irr", "lci", "uci", x_limits) +
                scale_x_log10(
                    breaks = x_breaks,
                    labels = scales::number_format(accuracy = 0.1)
                ) +
                scale_y_continuous(limits = y_limits, breaks = NULL, expand = c(0, 0)) +
                coord_cartesian(xlim = x_limits, expand = FALSE) +
                colour_scale() +
                labs(x = NULL) +
                common_theme +
                theme(
                    plot.margin = margin(t = 5, r = 20, b = 8, l = 5),
                    axis.text.x = if (bottom_section) {
                        element_text(size = 14)
                    } else {
                        element_blank()
                    }
                ) +
                guides(colour = guide_legend(
                    nrow = 1, override.aes = list(size = 2, alpha = 1)
                ))

            estimated <- dd %>% filter(absolute_status == "estimated")
            unavailable <- dd %>% filter(absolute_status %in% c("missing", "invalid"))

            rd <- ggplot() +
                geom_vline(
                    xintercept = guide_breaks[guide_breaks != 0],
                    colour = "grey92", linewidth = 0.25
                ) +
                geom_vline(
                    xintercept = 0, colour = "grey60",
                    linetype = "dashed", linewidth = 0.5
                ) +
                geom_rect(
                    data = estimated,
                    aes(
                        xmin = pmin(0, difference), xmax = pmax(0, difference),
                        ymin = .local_y - bar_height / 2,
                        ymax = .local_y + bar_height / 2,
                        fill = cohort_label
                    ),
                    alpha = 0.35, colour = NA, show.legend = FALSE
                ) +
                geom_errorbar(
                    data = estimated,
                    aes(
                        y = .local_y, xmin = difference_lci,
                        xmax = difference_uci, colour = cohort_label
                    ),
                    orientation = "y", width = 0.18,
                    linewidth = 0.5, show.legend = FALSE
                ) +
                geom_point(
                    data = dd %>% filter(
                        absolute_status %in% c("estimated", "reference"),
                        difference >= abs_limits[1], difference <= abs_limits[2]
                    ),
                    aes(x = difference, y = .local_y, colour = cohort_label),
                    size = 1.8, show.legend = FALSE
                ) +
                range_arrows(
                    estimated, "difference", "difference_lci", "difference_uci", abs_limits
                ) +
                geom_text(
                    data = unavailable,
                    aes(x = 0, y = .local_y), label = "NA",
                    hjust = -0.15, colour = "grey55", size = 3.8,
                    show.legend = FALSE
                ) +
                scale_x_continuous(
                    breaks = aer_breaks,
                    labels = function(x) as.character(x),
                    expand = c(0, 0)
                ) +
                scale_y_continuous(limits = y_limits, breaks = NULL, expand = c(0, 0)) +
                coord_cartesian(xlim = abs_limits, expand = FALSE) +
                colour_scale() +
                scale_fill_manual(values = cohort_colours, guide = "none") +
                labs(
                    x = if (bottom_section) {
                        "Weekly event rate difference\nper 10,000 registered patients"
                    } else {
                        NULL
                    }
                ) +
                common_theme +
                theme(
                    plot.margin = margin(t = 5, r = 20, b = 8, l = 5),
                    panel.grid.major.x = element_blank(),
                    axis.text.x = if (bottom_section) {
                        element_text(size = 14)
                    } else {
                        element_blank()
                    },
                    legend.position = "none"
                )

            if (!nrow(estimated)) {
                # Reserve the panel without implying a zero effect.
                rd <- ggplot() +
                    annotate(
                        "text", x = mean(abs_limits), y = mean(y_limits),
                        label = "Absolute-rate estimates\nnot available",
                        size = 4.8, colour = "grey50", lineheight = 1.2
                    ) +
                    scale_x_continuous(
                        limits = abs_limits, breaks = aer_breaks,
                        labels = function(x) as.character(x),
                        expand = c(0, 0)
                    ) +
                    scale_y_continuous(
                        limits = y_limits, breaks = NULL,
                        expand = c(0, 0)
                    ) +
                    labs(
                        x = if (bottom_section) {
                            "Weekly event rate difference\nper 10,000 registered patients"
                        } else {
                            NULL
                        }
                    ) +
                    common_theme +
                    theme(
                        panel.grid = element_blank(), legend.position = "none",
                        axis.text.x = if (bottom_section) element_text(size = 14) else element_blank()
                    )
            }

            # A light frame distinguishes AER panels on a white background.
            rd <- rd + theme(
                panel.background = element_rect(fill = "white", colour = NA),
                panel.border = element_rect(fill = NA, colour = "grey78", linewidth = 0.35)
            )

            plots <- c(plots, list(rr, rd))
            body_ids <- c(body_ids, length(plots) - 1L, length(plots))
        }
        design <- rbind(design, body_ids)
        layout_heights <- c(layout_heights, nrow(rows) * 0.37)
    }

    # Add a fixed spacer between each IRR panel and its AER panel.
    irr_aer_gap_pt <- 20
    spaced_design <- design[, 1L, drop = FALSE]
    for (i in seq_along(visible_outcomes)) {
        spaced_design <- cbind(
            spaced_design,
            design[, 2L * i, drop = FALSE],
            NA_integer_,
            design[, 2L * i + 1L, drop = FALSE]
        )
    }
    design <- spaced_design

    areas <- lapply(seq_along(plots), function(id) {
        positions <- which(design == id, arr.ind = TRUE)
        patchwork::area(
            t = min(positions[, 1]), l = min(positions[, 2]),
            b = max(positions[, 1]), r = max(positions[, 2])
        )
    })

    # Retain the metric-panel widths and add the spacer separately.
    label_width <- 2.7
    metric_widths <- c(3.05, 2.6)
    plot_widths <- grid::unit(
        c(label_width, rep(c(metric_widths[1], irr_aer_gap_pt, metric_widths[2]),
            length(visible_outcomes))),
        c("null", rep(c("null", "pt", "null"), length(visible_outcomes)))
    )
    p <- patchwork::wrap_plots(
        plots,
        design = do.call(base::c, areas),
        widths = plot_widths,
        heights = layout_heights,
        guides = "collect"
    ) +
        patchwork::plot_annotation(
            theme = theme(
                plot.margin = margin(t = 10, r = 12, b = 10, l = 12)
            )
        )
    p <- p & theme(legend.position = "bottom")

    plot_width <- label_width + length(visible_outcomes) * (
        sum(metric_widths) + grid::convertWidth(
            grid::unit(irr_aer_gap_pt, "pt"), "inches", valueOnly = TRUE
        )
    )
    plot_height <- max(6.5, 1.6 + sum(layout_heights))
    filename_stem <- file.path(
        plot_dir,
        paste0(
            "forest-", sub_group, "-", regression, "-", model, "-",
            paste(visible_outcomes, collapse = "_"), "-",
            practice_char, "-", cohort_suffix,
            if (sensitivity_type == "main") "" else paste0("-", sensitivity_type)
        )
    )
    ggsave(
        filename = paste0(filename_stem, ".png"),
        plot = p, width = plot_width, height = plot_height, dpi = 300
    )
    invisible(list(plot = p, data = df))
}

# Run main analyses ------------------------------------------------------------
# Planned admissions are excluded; each outcome has an IRR and absolute-rate panel.
# To override selected_model for one call, add e.g. model = "mdl_age_sex".
for (fig in figure_sets) {
    plot_irr("negbin", "main", fig$outcomes, fig$cohorts, "all")
}

for (fig in figure_sets) {
    plot_irr("negbin", "main", fig$outcomes, fig$cohorts, "all", sensitivity_type = "sensitivity_consultation")
}

# Run subgroup analyses --------------------------------------------------------
# Use the same calls for sub_asth, sub_copd, sub_diab, sub_htn or sub_sevmh.
# plot_irr("negbin", "sub_asth", c("ec", "ec_acsc_any"), c("postcovid3"), "all")
# plot_irr("negbin", "sub_asth", c("apc", "apc_unpl"), c("precovid", "postcovid3"), "all")
# plot_irr("negbin", "sub_asth", c("apc_acsc_any", "apc_unpl_acsc_any"), c("precovid", "postcovid3"), "all")

# Sensitivity figures use the same calls with this additional argument:
# plot_irr(
#     "negbin", "main", c("ec", "ec_acsc_any"), "postcovid3", "all",
#     sensitivity_type = "sensitivity_consultation"
# )
