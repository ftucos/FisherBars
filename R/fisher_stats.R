# Summaries, Fisher's exact tests and Excel export

adjust_methods <- c(
    "Holm" = "holm",
    "Benjamini-Hochberg (BH)" = "BH",
    "None" = "none"
)

# Counts, totals and percentages for each group
summarise_percentages <- function(data) {
    data |>
        mutate(
            total = count1 + count2,
            percent1 = 100 * count1 / total,
            percent2 = 100 * count2 / total
        )
}

# Highest p-value for each label. Same thresholds as GraphPad Prism
signif_cutoffs <- c("****" = 0.0001, "***" = 0.001, "**" = 0.01, "*" = 0.05)

significance_stars <- function(p) {
    as.character(cut(
        p,
        breaks = c(-Inf, signif_cutoffs, Inf),
        labels = c(names(signif_cutoffs), "ns")
    ))
}

# Two-sided Fisher's exact test for every pair of groups.
# The output has the columns expected by prepare_signif_data(). The adjusted
# p-value is always present: it equals the p-value when there is only one
# comparison or when the method is "none".
run_fisher_tests <- function(data, p_adjust = "holm") {
    if (nrow(data) < 2) return(NULL)

    pairs <- utils::combn(nrow(data), 2)

    res <- lapply(seq_len(ncol(pairs)), function(k) {
        rows <- pairs[, k]
        counts <- as.matrix(data[rows, c("count1", "count2")])
        test <- stats::fisher.test(counts)

        # With a single condition in both groups the odds ratio is undefined
        # (fisher.test() would report 0, with a 0 to Inf interval)
        estimable <- all(colSums(counts) > 0)

        data.frame(
            Term = "Sample",
            group1 = as.character(data$group[rows[1]]),
            group2 = as.character(data$group[rows[2]]),
            n1 = sum(counts[1, ]),
            n2 = sum(counts[2, ]),
            `Odds ratio` = if (estimable) unname(test$estimate) else NA_real_,
            `95% CI low` = if (estimable) test$conf.int[1] else NA_real_,
            `95% CI high` = if (estimable) test$conf.int[2] else NA_real_,
            `p-value` = min(test$p.value, 1),
            check.names = FALSE
        )
    }) |>
        bind_rows()

    res$`Adj. p-value` <- stats::p.adjust(res$`p-value`, method = p_adjust)
    res$Significance <- significance_stars(res$`Adj. p-value`)

    list(
        test_res = res,
        p_adjust = p_adjust,
        # NULL with a single comparison: there is nothing to adjust
        adjust_label = if (nrow(res) > 1) {
            names(adjust_methods)[adjust_methods == p_adjust]
        }
    )
}

# Tables shown in the app and written to Excel --------------------------------

raw_table <- function(data, conditions) {
    setNames(data, c("Group", conditions))
}

percent_table <- function(data, conditions) {
    summarise_percentages(data) |>
        select(group, total, percent1, percent2) |>
        setNames(c("Group", "Total nuclei", paste(conditions, "(%)")))
}

# The adjusted p-value is only included when there is something to adjust
stats_table <- function(stats_result) {
    hidden_cols <- c("Term", if (nrow(stats_result$test_res) == 1) "Adj. p-value")

    stats_result$test_res |>
        select(-all_of(hidden_cols)) |>
        rename(
            `Group 1` = group1, `Group 2` = group2,
            `n group 1` = n1, `n group 2` = n2
        )
}

# methods_text is the output of make_methods_text()
write_results_xlsx <- function(file, data, stats_result, conditions, methods_text) {
    wb <- openxlsx::createWorkbook()
    header <- openxlsx::createStyle(
        textDecoration = "bold", border = "bottom", wrapText = TRUE, valign = "center"
    )

    add_sheet <- function(name, table) {
        openxlsx::addWorksheet(wb, name)
        openxlsx::freezePane(wb, name, firstRow = TRUE)
        openxlsx::writeData(wb, name, table, headerStyle = header)
        openxlsx::setColWidths(wb, name, cols = seq_along(table), widths = 16)
    }
    format_cols <- function(name, table, cols, fmt) {
        openxlsx::addStyle(
            wb, name, openxlsx::createStyle(numFmt = fmt),
            rows = seq_len(nrow(table)) + 1, cols = match(cols, names(table)),
            gridExpand = TRUE
        )
    }

    add_sheet("Raw data", raw_table(data, conditions))

    percentages <- percent_table(data, conditions)
    add_sheet("Percentages", percentages)
    format_cols("Percentages", percentages, names(percentages)[3:4], "0.00")

    if (is.null(stats_result)) {
        add_sheet("Statistics", data.frame(Note = "At least two groups are needed."))
    } else {
        ratio_cols <- c("Odds ratio", "95% CI low", "95% CI high")
        res <- stats_table(stats_result) |>
            mutate(
                Test = "Fisher's exact test (two-sided)",
                # Not added with a single comparison, when it is NULL
                `P-value adjustment` = stats_result$adjust_label,
                `Odds ratio of` = paste0(conditions[1], ", group 1 vs group 2")
            )

        # Excel has no infinity: write it as text instead of an error value
        finite <- res |>
            mutate(across(all_of(ratio_cols), \(x) ifelse(is.infinite(x), NA, x)))
        add_sheet("Statistics", finite)
        for (col in ratio_cols) {
            for (row in which(is.infinite(res[[col]]))) {
                openxlsx::writeData(
                    wb, "Statistics", "Inf",
                    startCol = match(col, names(res)), startRow = row + 1
                )
            }
        }
        format_cols("Statistics", res, ratio_cols, "0.000")
        # Full precision is stored, only the display is rounded
        p_cols <- intersect(c("p-value", "Adj. p-value"), names(res))
        format_cols("Statistics", res, p_cols, "0.0000E+00")
        openxlsx::setColWidths(
            wb, "Statistics",
            cols = which(names(res) %in% c("Test", "P-value adjustment", "Odds ratio of")),
            widths = 30
        )
    }

    methods <- data.frame(
        Section = c("Methods", "Figure legend"),
        Text = unname(methods_text[c("methods", "figure")])
    )
    add_sheet("Methods", methods)
    openxlsx::setColWidths(wb, "Methods", cols = 2, widths = 100)
    openxlsx::addStyle(
        wb, "Methods", openxlsx::createStyle(wrapText = TRUE, valign = "top"),
        rows = seq_len(nrow(methods)) + 1, cols = 1:2, gridExpand = TRUE
    )
    # Excel does not always adapt the height of rows with wrapped text
    openxlsx::setRowHeights(
        wb, "Methods",
        rows = seq_len(nrow(methods)) + 1,
        heights = 16 * (ceiling(nchar(methods$Text) / 90) + 1)
    )

    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
}
