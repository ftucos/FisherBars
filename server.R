function(input, output, session) {

    # Input table -------------------------------------------------------------

    counts_input <- reactiveVal(empty_input())
    table_version <- reactiveVal(0)  # increased to redraw the table

    set_table <- function(value) {
        counts_input(value)
        table_version(table_version() + 1)
    }

    observeEvent(input$counts, {
        counts_input(hot_to_input(input$counts))
    }, priority = 10)
    observeEvent(input$clear, set_table(empty_input()))
    observeEvent(input$example, set_table(example_input()))

    # Names found in the header row of the pasted data
    observeEvent(input$pasted_conditions, {
        updateTextInput(session, "condition1", value = input$pasted_conditions[[1]])
        updateTextInput(session, "condition2", value = input$pasted_conditions[[2]])
    })

    conditions <- reactive({
        trimws(c(input$condition1, input$condition2))
    }) |> debounce(400)

    output$counts <- renderRHandsontable({
        table_version()
        # The names can be temporarily empty or equal while typing, but the
        # column names must be unique
        headers <- c("Group", conditions())
        headers[headers == ""] <- " "
        headers <- make.unique(headers)

        table <- isolate(counts_input())
        # Only numbers can be sent to the numeric columns: when the table is
        # redrawn, invalid entries become empty cells (still reported as errors)
        for (col in c("count1", "count2")) {
            table[[col]] <- suppressWarnings(as.numeric(table[[col]]))
        }
        table$group[is.na(table$group)] <- ""

        rhandsontable(
            table,
            colHeaders = headers,
            rowHeaders = as.character(seq_len(nrow(table))),
            colWidths = c(160, 90, 90),
            beforePaste = header_paste_js
        ) |>
            hot_table(allowInsertColumn = FALSE, allowRemoveColumn = FALSE) |>
            # Show decimals, if any: rounding would hide an invalid count
            hot_col(2:3, format = "0[.]0000") |>
            hot_context_menu(allowColEdit = FALSE)
    })

    # Colour settings are labelled with the names of the conditions
    output$color1_label <- renderText(conditions()[1])
    output$color2_label <- renderText(conditions()[2])
    # Ready before their section is opened
    outputOptions(output, "color1_label", suspendWhenHidden = FALSE)
    outputOptions(output, "color2_label", suspendWhenHidden = FALSE)

    checked <- reactive(check_input(counts_input(), conditions()))

    # With fewer than three groups there is nothing to adjust, so the analysis
    # step is hidden. Rows with errors count: a typo must not hide it
    output$needs_adjustment <- reactive(checked()$n_rows > 2)
    outputOptions(output, "needs_adjustment", suspendWhenHidden = FALSE)

    output$input_errors <- renderUI({
        errors <- checked()$errors
        if (length(errors) > 0) {
            div(
                class = "alert alert-danger mt-3 mb-0 py-2", role = "alert",
                lapply(errors, div)
            )
        }
    })

    counts <- reactive({
        res <- checked()
        validate(need(length(res$errors) == 0, "Fix the errors in the table first."))
        validate(need(!is.null(res$data), "Enter the counts in the table to see the results."))
        res$data
    })

    # Statistics --------------------------------------------------------------

    stats_result <- reactive(run_fisher_tests(counts(), input$p_adjust))

    output$percentages <- renderTable(
        percent_table(counts(), conditions()) |>
            mutate(across(2, \(x) format(x, big.mark = ",", trim = TRUE))),
        digits = 1
    )

    output$stats_info <- renderText({
        validate(need(stats_result(), "At least two groups are needed for the test."))
        n_tests <- nrow(stats_result()$test_res)
        paste0(
            "Two-sided test. ",
            if (n_tests > 1) {
                paste0(
                    n_tests, " pairwise comparisons, p-value adjustment: ",
                    stats_result()$adjust_label, ". "
                )
            },
            "The odds ratio is the odds of “", conditions()[1],
            "” in group 1 relative to group 2",
            if (n_tests > 1) "; its confidence interval is not adjusted",
            "."
        )
    })

    output$stats <- renderTable({
        req(checked()$data, stats_result())
        stats_table(stats_result()) |>
            mutate(
                across(c(`n group 1`, `n group 2`), \(x) format(x, big.mark = ",", trim = TRUE)),
                across(
                    any_of(c(
                        "Odds ratio", "95% CI low", "95% CI high", "p-value", "Adj. p-value"
                    )),
                    \(x) vapply(x, \(v) if (is.na(v)) "–" else format(v, digits = 3), "")
                )
            )
    })

    # Methods -----------------------------------------------------------------

    methods_text <- reactive({
        make_methods_text(stats_result(), conditions(), input$signif_label, input$hide_ns)
    })

    output$methods <- renderUI({
        text <- methods_text()
        tagList(
            h4(class = "methods-title", "Statistical analysis"),
            p(class = "methods-text", text[["methods"]]),
            h4(class = "methods-title", "Figure legend"),
            p(class = "methods-text mb-0", text[["figure"]])
        )
    })

    # Plot --------------------------------------------------------------------

    number_input <- function(id, label, min, max) {
        value <- input[[id]]
        validate(need(
            is.numeric(value) && is.finite(value) && value >= min && value <= max,
            paste0(label, " must be between ", min, " and ", max, ".")
        ))
        value
    }

    plot_opts <- reactive({
        list(
            height = 10 * number_input("height", "The height (cm)", 0.5, 50),
            col_width = 10 * number_input("col_width", "The width per column (cm)", 0.2, 20),
            colors = c(input$color1, input$color2),
            line_pt = number_input("line_pt", "The line thickness (pt)", 0.1, 5),
            axis_text = number_input("axis_text", "The size of the axis labels (pt)", 2, 40),
            axis_title = number_input("axis_title", "The size of the axis titles (pt)", 2, 40),
            signif_text = number_input("signif_text", "The size of the significance labels (pt)", 2, 40),
            bar_width = input$bar_width,
            x_angle = as.numeric(input$x_angle),
            legend = input$legend,
            x_title = trimws(input$x_title),
            y_title = trimws(input$y_title),
            font = input$font,
            hide_ns = input$hide_ns,
            show_p_value = input$signif_label == "p"
        )
    }) |> debounce(300)

    fisher_plot <- reactive({
        shown_stats <- if (input$signif_label != "none") stats_result()
        make_fisher_plot(counts(), shown_stats, conditions(), plot_opts())
    })

    output$size_info <- renderText({
        req(checked()$data)  # the message is already shown in place of the plot
        panel <- c(plot_opts()$col_width * nrow(counts()), plot_opts()$height) / 10
        figure <- plot_size_mm(fisher_plot()) / 10
        paste0(
            "Plot area: ", paste(format(panel, trim = TRUE, digits = 3), collapse = " × "),
            " cm. Whole figure: ", paste(sprintf("%.1f", figure), collapse = " × "), " cm."
        )
    })

    # The preview is the same image as the exported PNG, shown at its real size
    # (100% zoom = 96 pixels per inch)
    output$plot <- renderImage({
        zoom <- as.numeric(input$zoom)
        file <- tempfile(fileext = ".png")
        size <- save_fisher_plot(fisher_plot(), file, "png", dpi = 96 * zoom * 2)
        list(
            src = file, contentType = "image/png",
            width = round(size[["width"]] / 25.4 * 96 * zoom),
            height = round(size[["height"]] / 25.4 * 96 * zoom),
            alt = paste(
                "Stacked bar plot of the percentage of", conditions()[1], "and",
                conditions()[2], "nuclei in each group"
            )
        )
    }, deleteFile = TRUE)

    # Export ------------------------------------------------------------------

    file_name <- function(ext) {
        function() paste0("fisher_test_", format(Sys.Date(), "%Y-%m-%d"), ".", ext)
    }

    output$save_png <- downloadHandler(
        filename = file_name("png"),
        content = function(file) {
            save_fisher_plot(fisher_plot(), file, "png", dpi = as.numeric(input$dpi))
        }
    )
    output$save_pdf <- downloadHandler(
        filename = file_name("pdf"),
        content = function(file) save_fisher_plot(fisher_plot(), file, "pdf")
    )
    output$save_xlsx <- downloadHandler(
        filename = file_name("xlsx"),
        content = function(file) {
            write_results_xlsx(
                file, counts(), stats_result(), conditions(), methods_text()
            )
        }
    )
}
