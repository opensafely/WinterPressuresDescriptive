create_table1 <- function(
  input,
  rounded_vars,
  unrounded_vars,
  Strata = TRUE,
  rounded = FALSE,
  threshold,
  threshold_practice
) {
    name_pattern <- if (rounded) {
        "^([^_]+)(?:_(.*))?_mp6$"
    } else {
        "^([^_]+)(?:_(.*))?$"
    }

    # CMS values are unchanged.
    # Include CMS mean and proportions (multimorbidity >=2 or >=3) unchanged in both outputs.
    if (rounded) {
        cms_vars <- intersect(
            c("cms_mean", "cms_2plus", "cms_3plus"),
            names(input)
        )

        for (var in cms_vars) {
            rounded_var <- paste0(var, "_mp6")
            input[[rounded_var]] <- input[[var]]
            rounded_vars <- unique(c(rounded_vars, rounded_var))
        }
    }

    rate_vars <- if (rounded) {
        rounded_vars
    } else {
        unrounded_vars
    }

    strata_cols <- if (Strata) {
        grep("^strata_", names(input), value = TRUE)
    } else {
        character(0)
    }

    input_table1 <- input %>%
        select(
            practice_id,
            practice_region,
            practice_rurality,
            list_size_mp6,
            all_of(rate_vars),
            all_of(strata_cols)
        )

    # ---------------------------
    # Create long data
    # ---------------------------
    table1_long <- input_table1 %>%
        pivot_longer(
            cols = c(list_size_mp6, all_of(rate_vars)),
            names_to = c("characteristic", "subcharacteristic"),
            names_pattern = name_pattern,
            values_to = "value"
        ) %>%
        mutate(
            subcharacteristic = ifelse(
                is.na(subcharacteristic) | subcharacteristic == "",
                "True",
                subcharacteristic
            )
        )
    # ---------------------------
    # Overall summary
    # ---------------------------
    # Overall
    table1_summary_overall <- table1_long %>%
        group_by(characteristic, subcharacteristic) %>%
        summarise(summarise_dist(value, is_outcome = FALSE, include_tail_percentiles = TRUE), .groups = "drop") %>%
        mutate(strata = "Overall")

    # Practice region
    table1_summary_region <- table1_long %>%
        mutate(strata = coalesce(practice_region, "Unknown region")) %>%
        group_by(strata, characteristic, subcharacteristic) %>%
        summarise(summarise_dist(value, is_outcome = FALSE), .groups = "drop")

    # Practice rurality
    table1_summary_rurality <- table1_long %>%
        mutate(strata = coalesce(practice_rurality, "Unknown rurality")) %>%
        group_by(strata, characteristic, subcharacteristic) %>%
        summarise(summarise_dist(value, is_outcome = FALSE), .groups = "drop")

    # Bind together overall, region, and rurality summaries
    table1_summary <- bind_rows(
        table1_summary_overall,
        table1_summary_region,
        table1_summary_rurality
    ) %>%
        mutate(
            n_practices_midpoint6 = roundmid_num(
                n_practices,
                to = threshold
            )
        )

    # ---------------------------
    # Strata-specific summary
    # ---------------------------
    if (Strata) {
        practice_strata_long <- input_table1 %>%
            pivot_longer(
                cols = all_of(strata_cols),
                names_to = "strata",
                values_to = "in_stratum"
            ) %>%
            filter(in_stratum == 1) %>%
            select(-in_stratum)

        table1_long_strata <- practice_strata_long %>%
            pivot_longer(
                cols = c(list_size_mp6, all_of(rate_vars)),
                names_to = c("characteristic", "subcharacteristic"),
                names_pattern = name_pattern,
                values_to = "value"
            ) %>%
            mutate(
                subcharacteristic = ifelse(
                    is.na(subcharacteristic) | subcharacteristic == "",
                    "True",
                    subcharacteristic
                )
            )

        table1_summary_strata <- table1_long_strata %>%
            group_by(strata, characteristic, subcharacteristic) %>%
            summarise(summarise_dist(value, is_outcome = FALSE), .groups = "drop") %>%
            mutate(
                n_practices_midpoint6 = roundmid_num(n_practices, to = threshold)
            )

        table1_summary_all <- bind_rows(table1_summary, table1_summary_strata)
    } else {
        table1_summary_all <- table1_summary
    }

    # Remove rows with insufficient practices if unrounded, and rename variables if rounded ---------------------------
    if (!rounded) {
        table1_summary_all <- table1_summary_all %>%
            filter(n_practices > threshold_practice) %>%
            select(-n_practices)
    } else {
        table1_summary_all <- table1_summary_all %>%
            select(-n_practices) %>%
            rename_with(
                ~ ifelse(
                    grepl("_midpoint6$", .x),
                    .x,
                    paste0(.x, "_midpoint6")
                ),
                where(is.numeric)
            )
    }

    return(table1_summary_all)
}
