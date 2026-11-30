size_input <- function(id, label, value, min, max, step) {
    numericInput(id, label, value = value, min = min, max = max, step = step)
}

page_sidebar(
    title = "Fisher's exact test: stacked bar plot",
    window_title = "Fisher's exact test",
    theme = bs_theme(version = 5, preset = "shiny"),
    fillable = FALSE,

    sidebar = sidebar(
        width = 330,
        accordion(
            multiple = TRUE,
            open = c("Conditions", "Statistics", "Plot size"),
            accordion_panel(
                "Conditions",
                layout_columns(
                    col_widths = c(7, 5),
                    textInput("condition1", "First (bottom)", "Positive"),
                    colourInput("color1", "Colour", default_colors[1]),
                    textInput("condition2", "Second (top)", "Negative"),
                    colourInput("color2", "Colour", default_colors[2])
                )
            ),
            accordion_panel(
                "Statistics",
                selectInput("p_adjust", "P-value adjustment", adjust_methods, "holm"),
                div(class = "mb-3", helpText("Used when there are more than two groups.")),
                radioButtons(
                    "signif_label", "Label on the plot",
                    c("Asterisks" = "stars", "P-value" = "p", "None" = "none"),
                    inline = TRUE
                ),
                checkboxInput("hide_ns", "Hide non-significant comparisons", FALSE)
            ),
            accordion_panel(
                "Plot size",
                layout_columns(
                    col_widths = c(6, 6),
                    size_input("height", "Height (cm)", 3, 0.5, 50, 0.5),
                    size_input("col_width", "Width per column (cm)", 1.5, 0.2, 20, 0.1)
                ),
                div(
                    class = "mb-3",
                    helpText(
                        "Size of the plot area only (inside the axes).",
                        textOutput("size_info")
                    )
                ),
                sliderInput("bar_width", "Bar width (fraction of the column)", 0.2, 1, 0.7, 0.05)
            ),
            accordion_panel(
                "Lines and text",
                layout_columns(
                    col_widths = c(6, 6),
                    size_input("line_pt", "Lines (pt)", 0.75, 0.1, 5, 0.25),
                    size_input("axis_text", "Axis labels (pt)", 8, 2, 40, 1),
                    size_input("axis_title", "Axis titles (pt)", 10, 2, 40, 1),
                    size_input("signif_text", "Significance (pt)", 8, 2, 40, 1)
                ),
                textInput("y_title", "Y axis title", "Nuclei (%)"),
                textInput("x_title", "X axis title", ""),
                selectInput("font", "Font", c("Arial", "Helvetica", "Times New Roman")),
                selectInput(
                    "x_angle", "X axis label angle",
                    c("Horizontal" = 0, "45°" = 45, "Vertical" = 90)
                ),
                selectInput(
                    "legend", "Legend",
                    c("Right" = "right", "Bottom" = "bottom", "None" = "none")
                )
            )
        )
    ),

    layout_columns(
        col_widths = breakpoints(sm = 12, xl = c(6, 6)),
        class = "mb-3",
        card(
            card_header("Nuclei counts"),
            card_body(
                fillable = FALSE,
                p(
                    class = "text-body-secondary small",
                    "One group per row. Type or paste from Excel or GraphPad, starting",
                    "from the Group column. If you include the header row, it sets the",
                    "names of the two conditions."
                ),
                rHandsontableOutput("counts", height = "auto"),
                uiOutput("input_errors"),
                div(
                    class = "d-flex gap-2 mt-3",
                    actionButton("clear", "Clear table", class = "btn-sm"),
                    actionButton("example", "Load example", class = "btn-sm")
                )
            )
        ),
        card(
            card_header(
                class = "d-flex justify-content-between align-items-center",
                "Plot",
                div(
                    class = "d-flex align-items-center gap-2 small",
                    "Preview zoom",
                    tags$select(
                        id = "zoom", class = "form-select form-select-sm w-auto",
                        `aria-label` = "Preview zoom",
                        tags$option(value = "1", "100%"),
                        tags$option(value = "1.5", selected = NA, "150%"),
                        tags$option(value = "2", "200%"),
                        tags$option(value = "3", "300%")
                    )
                )
            ),
            card_body(
                fillable = FALSE,
                div(
                    style = "overflow: auto;",
                    imageOutput("plot", width = "auto", height = "auto")
                )
            ),
            card_footer(
                class = "d-flex flex-wrap align-items-center gap-2",
                downloadButton("save_png", "PNG", class = "btn-sm"),
                downloadButton("save_pdf", "PDF", class = "btn-sm"),
                downloadButton("save_xlsx", "Excel", class = "btn-sm"),
                div(
                    class = "d-flex align-items-center gap-2 small ms-auto",
                    "PNG resolution (dpi)",
                    tags$select(
                        id = "dpi", class = "form-select form-select-sm w-auto",
                        `aria-label` = "PNG resolution",
                        tags$option(value = "300", "300"),
                        tags$option(value = "600", "600"),
                        tags$option(value = "1200", "1200")
                    )
                )
            )
        )
    ),

    card(
        class = "mb-3",
        card_header("Percentages"),
        card_body(fillable = FALSE, div(class = "table-responsive", tableOutput("percentages")))
    ),
    card(
        card_header("Fisher's exact test"),
        card_body(
            fillable = FALSE,
            textOutput("stats_info"),
            div(class = "table-responsive", tableOutput("stats"))
        )
    )
)
