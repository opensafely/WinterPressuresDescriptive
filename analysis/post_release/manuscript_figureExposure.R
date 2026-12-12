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

# Specify paths ----------------------------------------------------------------
print("Specify paths")

# NOTE:
# This file is used to specify paths and is in the .gitignore to keep your information secret.
# A file called specify_paths_example.R is provided for you to fill in.
# Please remove "_example" from the file name and add your specific file paths before running this script.

source("analysis/specify_paths.R")

# Make post-release directory --------------------------------------------------
print("Make post-release directory")

dir.create("output/post_release/", recursive = TRUE, showWarnings = FALSE)
output_folder <- "output/post_release"

# Load data --------------------------------------------------------------------
print("Load model output")

# Load raw Table 1 files, excluding midpoint-six companions ---------------------
file_pattern <- paste0(
  "^table1-cohort_(precovid|postcovid[0-9]+)",
  "(_sensitivity[^-]*)?\\.csv$"
)

file_list <- list.files(
  path = table1,
  pattern = file_pattern,
  full.names = TRUE
)

df <- file_list %>%
  lapply(function(f) {
    file_info <- str_match(basename(f), file_pattern)

    read_csv(f, show_col_types = FALSE) %>%
      mutate(
        cohort = file_info[, 2],
        sensitivity_type = coalesce(
          str_remove(file_info[, 3], "^_"),
          "main"
        )
      )
  }) %>%
  bind_rows()

write_csv(
  df,
  paste0(output_folder, "/table1_raw.csv")
)

# Load data --------------------------------------------------------------------
print("Load data")

for (dataset_type in c("main", "sensitivity_consultation")) {
  output_suffix <- if (dataset_type == "main") {
    ""
  } else {
    paste0("_", dataset_type)
  }

  df <- read_csv(
    "output/post_release/table1_raw.csv",
    show_col_types = FALSE
  ) %>%
    filter(sensitivity_type == dataset_type)

  df <- df %>%
    mutate(category = paste(characteristic, subcharacteristic, sep = "_")) %>%
    mutate(
      category = if_else(
        str_detect(category, "^cons_") & !str_detect(category, "mean"),
        paste(category, cohort, sep = "_"),
        category
      )
    ) %>%
    select(-characteristic, -subcharacteristic)

  # # --- Calculate population-level proportions with shared or specific denoms -------

  # # Numerator rows
  # df_num <- df %>%
  #   filter(type == "num") %>%
  #   mutate(n_patients_midpoint6 = as.numeric(n_patients_midpoint6)) %>%
  #   select(category, cohort, strata, num_patients = n_patients_midpoint6)

  # # All denominators (category-specific + total)
  # df_denom_all <- df %>%
  #   filter(type == "denom") %>%
  #   mutate(n_patients_midpoint6 = as.numeric(n_patients_midpoint6)) %>%
  #   select(category, cohort, strata, denom_patients = n_patients_midpoint6)

  # # Total denominators for each cohort × strata
  # df_denom_total <- df_denom_all %>%
  #   filter(category == "total") %>%
  #   select(-category) %>%
  #   rename(denom_total = denom_patients)

  # # Join numerator with available denominator
  # df_prop_overall <- df_num %>%
  #   left_join(df_denom_all, by = c("category", "cohort", "strata")) %>%
  #   left_join(df_denom_total, by = c("cohort", "strata")) %>%
  #   mutate(
  #     denom_final = if_else(!is.na(denom_patients), denom_patients, denom_total),
  #     prop_overall_midpoint6 = num_patients / denom_final
  #   ) %>%
  #   select(category, cohort, strata, prop_overall_midpoint6)

  # # Merge back into main dataset
  # df <- df %>%
  #   left_join(df_prop_overall, by = c("category", "cohort", "strata"))

  # df <- df %>%
  #   mutate(across(ends_with("_midpoint6"), as.numeric))

  # Add plot labels ---------------------------------------------------------
  print("Add plot labels")

  labels <- readr::read_csv("lib/labels.csv", show_col_types = FALSE)

  df <- merge(
    df,
    labels,
    by.x = "category",
    by.y = "term",
    all.x = TRUE
  )
  df <- dplyr::rename(df, "category_label" = "label")

  # Make category_label respect order in ref
  df <- df %>%
    mutate(
      category_label = forcats::fct_relevel(
        category_label,
        unique(labels$label[order(labels$ref)])
      )
    )

  # --- Cohort labels (add this new section) ---

  df <- df %>%
    mutate(
      cohort_label = factor(
        cohort,
        levels = c(
          "precovid", "postcovid1",
          "postcovid2", "postcovid3"
        ),
        labels = c(
          "Pre-COVID19 (2018/19)",
          "2022/23", "2023/24", "2024/25"
        )
      )
    )

  # Plot Proportion Deciles OVERALL ------------------------------------------------
  print("Plot Proportion Deciles OVERALL")
  df_prop <- df %>%
    filter(strata == "Overall", group != "Consultations")

  percentile_order <- c(
    "p0_5", "p1", "p5",
    paste0("p", seq(10, 90, 10)),
    "p95", "p99", "p99_5"
  )

  df_long <- df_prop %>%
    pivot_longer(
      cols = all_of(percentile_order),
      names_to = "decile",
      values_to = "value"
    ) %>%
    filter(
      group == "Monthly consultation" |
        decile %in% paste0("p", seq(10, 90, 10))
    ) %>%
    mutate(
      value = case_when(
        group == "List size" ~ value,
        group == "Monthly consultation" ~ value * 1000,
        TRUE ~ value * 100
      ),
      decile = factor(
        decile,
        levels = percentile_order,
        labels = c(
          "P0.5", "P1", "P5",
          paste0("P", seq(10, 90, 10)),
          "P95", "P99", "P99.5"
        )
      )
    )

  # Get list of unique groups
  groups <- df_long %>%
    filter(!is.na(group)) %>%
    pull(group) %>%
    unique()

  # Create output folder for plots
  plot_dir <- file.path(output_folder, "/decile_plots")
  dir.create(plot_dir, showWarnings = FALSE)

  # Loop over groups and save plots
  walk(groups, function(g) {
    # Data for this group
    plot_data <- df_long %>% filter(group == g)

    # Data for horizontal overall lines (one per category × cohort)
    #   lines_df <- df_prop %>%
    #     filter(group == g) %>%
    #     distinct(category_label, cohort_label, prop_overall_midpoint6) %>%
    #     mutate(prop_overall = prop_overall_midpoint6 * 100) # convert to %

    #   # Compute intersection points (P50 vertical line vs horizontal line)
    #   intersection_df <- lines_df %>%
    #     mutate(decile = "P50") # same x-position as the vertical line

    # Y-axis label
    y_label <- case_when(
      g == "List size" ~ "Number of registered patients",
      g == "Monthly consultation" ~ "Consultations per 1,000 patients",
      TRUE ~ "Proportion (%)"
    )

    # Plot title
    title_text <- case_when(
      g == "List size" ~
        paste(
          "Deciles of",
          paste0("**", tolower(g), "**"),
          "across practices by cohort"
        ),
      g == "Monthly consultation" ~
        paste(
          "Percentilees of",
          paste0("**", tolower(g), "**"),
          "rate per 1,000 registered patients across practices by cohort"
        ),
      TRUE ~
        paste(
          "Deciles of the proportion of",
          paste0("**", tolower(g), "**"),
          "groups across practices by cohort"
        )
    )

    # Create plot
    p <- ggplot(
      plot_data,
      aes(x = decile, y = value, color = cohort_label, group = cohort_label)
    ) +
      # Solid lines = decile trends (practice-level)
      geom_line(linewidth = 0.8, alpha = 0.6) +
      geom_point(size = 1, alpha = 0.6) +
      geom_vline(xintercept = "P50", colour = "grey80", linewidth = 0.6) +

      # Dashed lines = overall proportions
      # geom_hline(
      #   data = lines_df,
      #   aes(
      #     yintercept = prop_overall,
      #     color = cohort_label,
      #     linetype = "Population average"
      #   ),
      #   linewidth = 0.8,
      #   alpha = 0.8,
      #   show.legend = TRUE
      # ) +

      # Triangles = intersection points
      # geom_point(
      #   data = intersection_df,
      #   aes(x = decile, y = prop_overall, color = cohort_label),
      #   shape = 17, # triangle
      #   size = 2, # smaller marker
      #   alpha = 0.9,
      #   show.legend = FALSE
      # ) +
      facet_wrap(~category_label) +
      scale_x_discrete(
        labels = function(x) {
          ifelse(x %in% c("P20", "P40", "P60", "P80"), "", x)
        }
      ) +
      labs(
        title = title_text,
        y = y_label,
        x = "Percentile",
        colour = "Cohorts", # legend title for color
        linetype = "" # legend title for linetype
      ) +
      # scale_linetype_manual(
      #   name = "",
      #   values = c("Population average" = "33")
      # ) +
      theme_bw() +
      theme(
        plot.title = element_markdown(),
        axis.text.x = element_text(size = 9),
        legend.position = "bottom",
        legend.box = "vertical"
      )

    # Save each plot
    ggsave(
      filename = file.path(
        plot_dir,
        paste0("deciles_", g, output_suffix, ".png")
      ),
      plot = p,
      width = 10,
      height = 6
    )
  })
}
# --- Extract population-level averages for Consultations ---
# df_popavg_cons <- df %>%
#     filter(
#         group == "Consultations",
#         strata == "Overall"
#     ) %>%
#     distinct(category_label, cohort_label, prop_overall_midpoint6) %>%
#     mutate(prop_overall_midpoint6 = as.numeric(prop_overall_midpoint6) * 1000)
#
# # Consultations – Deciles, Median, Q1, Q3 -------------------------------------
#
# df_cons <- df %>%
#     filter(type == "prop", strata == "Overall", group == "Consultations") %>%
#     select(
#         category,
#         category_label,
#         cohort_label,
#         p10_midpoint6,
#         p20_midpoint6,
#         p30_midpoint6,
#         p40_midpoint6,
#         p50_midpoint6,
#         p60_midpoint6,
#         p70_midpoint6,
#         p80_midpoint6,
#         p90_midpoint6,
#         q1_midpoint6,
#         median_midpoint6,
#         q3_midpoint6
#     ) %>%
#     # scale to per 1000 patients
#     mutate(across(where(is.numeric), ~ .x * 1000))
#
# # Reshape all deciles
# df_deciles <- df_cons %>%
#     pivot_longer(
#         cols = starts_with("p") & !contains("overall"),
#         names_to = "percentile",
#         values_to = "value"
#     ) %>%
#     mutate(
#         percentile = factor(
#             percentile,
#             levels = c(
#                 "p10_midpoint6",
#                 "p20_midpoint6",
#                 "p30_midpoint6",
#                 "p40_midpoint6",
#                 "p50_midpoint6",
#                 "p60_midpoint6",
#                 "p70_midpoint6",
#                 "p80_midpoint6",
#                 "p90_midpoint6"
#             ),
#             labels = c(
#                 "P10",
#                 "P20",
#                 "P30",
#                 "P40",
#                 "P50",
#                 "P60",
#                 "P70",
#                 "P80",
#                 "P90"
#             )
#         )
#     )
#
# # Reshape median, q1, q3
# df_summary <- df_cons %>%
#     pivot_longer(
#         cols = c(q1_midpoint6, median_midpoint6, q3_midpoint6),
#         names_to = "stat",
#         values_to = "value"
#     ) %>%
#     mutate(
#         stat = recode(
#             stat,
#             q1_midpoint6 = "Q1",
#             median_midpoint6 = "Median",
#             q3_midpoint6 = "Q3"
#         )
#     )
#
# # Plot
# p_cons <- ggplot() +
#     # all deciles (thin dashed)
#     geom_line(
#         data = df_deciles,
#         aes(
#             x = category_label,
#             y = value,
#             group = interaction(cohort_label, percentile),
#             color = cohort_label
#         ),
#         linetype = "dashed",
#         size = 0.4,
#         alpha = 0.5
#     ) +
#     # Q1 and Q3 (thinner solid)
#     geom_line(
#         data = df_summary %>% filter(stat %in% c("Q1", "Q3")),
#         aes(
#             x = category_label,
#             y = value,
#             group = interaction(cohort_label, stat),
#             color = cohort_label
#         ),
#         size = 0.6,
#         alpha = 0.8
#     ) +
#     # Median (thicker solid, highlighted with points)
#     geom_line(
#         data = df_summary %>% filter(stat == "Median"),
#         aes(
#             x = category_label,
#             y = value,
#             group = interaction(cohort_label, stat),
#             color = cohort_label
#         ),
#         size = 1.2
#     ) +
#     geom_point(
#         data = df_summary %>% filter(stat == "Median"),
#         aes(
#             x = category_label,
#             y = value,
#             group = interaction(cohort_label, stat),
#             color = cohort_label
#         ),
#         size = 1
#     ) +
#     # Population average line (grey long-dashed)
#     geom_line(
#         data = df_popavg_cons,
#         aes(
#             x = category_label,
#             y = prop_overall_midpoint6,
#             group = cohort_label,
#             color = cohort_label,
#             linetype = "Population average"
#         ),
#         color = "grey40",
#         linewidth = 0.8,
#         alpha = 0.9,
#         show.legend = TRUE
#     ) +
#     labs(
#         title = "Consultations: Deciles with highlighted Median & IQR over time",
#         x = "Month",
#         y = "Consultations per 1,000 patients",
#         colour = "Cohort",
#         fill = "Cohort",
#         linetype = ""
#     ) +
#     scale_linetype_manual(
#         name = "",
#         values = c("Population average" = "longdash")
#     ) +
#     theme_bw() +
#     theme(
#         axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
#         legend.position = "bottom"
#     )
#
# ggsave(
#     filename = file.path(plot_dir, "consultations_deciles_median_iqr.png"),
#     plot = p_cons,
#     width = 12,
#     height = 6
# )
#
#
# p_cons <- ggplot(
#     df_cons,
#     aes(x = category_label, color = cohort_label, fill = cohort_label)
# ) +
#     # P10–P90 ribbon
#     geom_ribbon(
#         aes(ymin = p10_midpoint6, ymax = p90_midpoint6, group = cohort_label),
#         alpha = 0.15,
#         linetype = 0
#     ) +
#     # Q1–Q3 ribbon
#     geom_ribbon(
#         aes(ymin = q1_midpoint6, ymax = q3_midpoint6, group = cohort_label),
#         alpha = 0.3,
#         linetype = 0
#     ) +
#     # Median line
#     geom_line(aes(y = median_midpoint6, group = cohort_label), size = 1) +
#     geom_point(aes(y = median_midpoint6, group = cohort_label), size = 1) +
#     geom_line(
#         data = df_popavg_cons,
#         aes(
#             x = category_label,
#             y = prop_overall_midpoint6,
#             group = cohort_label,
#             linetype = "Population average"
#         ),
#         color = "grey40",
#         linewidth = 0.8,
#         alpha = 0.9,
#         show.legend = TRUE
#     ) +
#     labs(
#         title = "Consultations per 1,000 patients: Median, IQR and P10–P90 over time",
#         x = "Month",
#         y = "Consultations per 1,000 patients",
#         colour = "Cohort",
#         fill = "Cohort",
#         linetype = ""
#     ) +
#     scale_linetype_manual(
#         name = "",
#         values = c("Population average" = "33")
#     ) +
#     theme_bw() +
#     theme(
#         axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
#         legend.position = "bottom"
#     )
#
# ggsave(
#     filename = file.path(plot_dir, "consultations_band.png"),
#     plot = p_cons,
#     width = 12,
#     height = 6
# )
