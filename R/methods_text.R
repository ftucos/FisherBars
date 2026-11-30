# Text for the methods section and the figure legend of a paper. It describes
# the analysis that was actually run, so it depends on the data and settings.

# How each adjustment is described in the text
adjust_descriptions <- c(
    holm = "the Holm method",
    BH = "the Benjamini-Hochberg method, which controls the false discovery rate"
)

# Returns two paragraphs:
# - methods: the analysis
# - figure: what the plot shows, for the figure legend
# stats_result is the output of run_fisher_tests() (NULL with a single group).
# signif_label ("stars", "p" or "none") and hide_ns are the plot settings.
make_methods_text <- function(stats_result, conditions, signif_label = "stars",
                              hide_ns = FALSE) {
    categories <- paste0("(", conditions[1], " and ", conditions[2], ")")
    software <- paste0("R (version ", getRversion(), ") with the FisherBars Shiny app")
    figure <- paste0(
        "Stacked bars show the percentage of nuclei in each category ", categories,
        "; n is the number of nuclei in each group. The plot was made with the R package ",
        "ggplot2 (version ", utils::packageVersion("ggplot2"), ")."
    )

    if (is.null(stats_result)) {
        return(c(
            methods = paste0(
                "Percentages were calculated in ", software,
                ". No statistical test was performed, because there is only one group."
            ),
            figure = figure
        ))
    }

    n_tests <- nrow(stats_result$test_res)
    adjusted <- n_tests > 1 && stats_result$p_adjust != "none"
    p_value <- if (adjusted) "adjusted p-value" else "p-value"

    test <- if (n_tests == 1) {
        paste(
            "The proportions of nuclei in the two categories", categories,
            "were compared between the two groups with a two-sided Fisher's exact test."
        )
    } else {
        paste0(
            "The proportions of nuclei in the two categories ", categories,
            " were compared between all pairs of groups with pairwise two-sided ",
            "Fisher's exact tests (", n_tests, " comparisons)."
        )
    }
    adjustment <- if (n_tests == 1) {
        "No adjustment for multiple comparisons was needed, because there was only one comparison."
    } else if (adjusted) {
        paste0(
            "P-values were adjusted for multiple comparisons with ",
            adjust_descriptions[[stats_result$p_adjust]], "."
        )
    } else {
        "P-values were not adjusted for multiple comparisons."
    }

    methods <- paste(
        paste0("Statistical analysis was performed in ", software, "."),
        test,
        "Each nucleus was treated as an independent observation.",
        adjustment,
        paste0(
            if (adjusted) "An adjusted p-value" else "A p-value", " ≤ ",
            signif_cutoffs[["*"]], " was considered statistically significant."
        )
    )

    # Only describe the significance labels that are in the plot
    is_ns <- stats_result$test_res$Significance == "ns"
    ns_shown <- any(is_ns) && !hide_ns
    ns_label <- paste0("ns: not significant (", p_value, " > ", signif_cutoffs[["*"]], ")")
    labels <- if (signif_label == "stars" && any(!is_ns)) {
        cutoffs <- rev(signif_cutoffs)
        values <- format(cutoffs, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
        paste0(
            "Asterisks show the ", p_value, ": ",
            paste0(names(cutoffs), " \u2264 ", values, collapse = ", "),
            if (ns_shown) paste0("; ", ns_label),
            "."
        )
    } else if (signif_label == "stars" && ns_shown) {
        paste0(ns_label, ".")
    } else if (signif_label == "p" && (any(!is_ns) || ns_shown)) {
        paste0("The ", p_value, if (n_tests > 1) "s are" else " is", " shown above the bars.")
    }
    hidden <- if (signif_label != "none" && hide_ns && any(is_ns)) {
        "Non-significant comparisons are not shown."
    }

    c(methods = methods, figure = paste(c(figure, labels, hidden), collapse = " "))
}
