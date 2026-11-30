# Layout: the main area has the steps needed for every analysis (data, analysis)
# and their results. Everything that only changes the look of the plot is in the
# sidebar, which is smaller, grey, mostly closed, and can be hidden.

size_input <- function(id, label, value, min, max, step) {
    numericInput(id, label, value = value, min = min, max = max, step = step)
}

small_select <- function(id, label, choices, selected = choices[[1]]) {
    div(
        class = "d-flex align-items-center gap-2 small text-body-secondary",
        tags$label(`for` = id, class = "mb-0 text-nowrap", label),
        tags$select(
            id = id, class = "form-select form-select-sm w-auto",
            lapply(seq_along(choices), function(i) {
                tags$option(
                    value = choices[[i]],
                    selected = if (choices[[i]] == selected) NA,
                    names(choices)[i]
                )
            })
        )
    )
}

# The analysis step is only shown when there are p-values to adjust (server.R)
needs_adjustment <- "output.needs_adjustment"

# Card for one of the main steps, with a large title. The numbers are only shown
# when there is more than one step
step_card <- function(number, title, ...) {
    step_number <- conditionalPanel(needs_adjustment, class = "step-number", number)
    step_number$name <- "span"  # a div is not allowed in a title

    card(
        class = "step-card",
        card_body(
            fillable = FALSE,
            h2(class = "step-title", step_number, title),
            ...
        )
    )
}

styles <- "
.step-title {
    display: flex; align-items: center; gap: 0.6rem;
    margin-bottom: 0.75rem; font-size: 1.25rem; font-weight: 600;
}
.step-number {
    display: inline-flex; align-items: center; justify-content: center;
    width: 1.75rem; height: 1.75rem; border-radius: 50%;
    background: var(--bs-primary); color: white; font-size: 1rem;
}
.step-card .control-label { font-weight: 600; }
.section-title { margin: 0; font-size: 1.25rem; font-weight: 600; }
.results-title { margin: 0; font-size: 1rem; font-weight: 600; }

.methods-title { margin-bottom: 0.25rem; font-size: 0.875rem; font-weight: 600; }
.methods-text { max-width: 80ch; }

/* The columns go one below the other when there is not enough space */
.main-grid {
    display: grid; gap: 1rem; align-items: start; margin-bottom: 1rem;
    grid-template-columns: repeat(auto-fit, minmax(min(100%, 430px), 1fr));
}
.main-grid > * { min-width: 0; }
.main-steps { display: flex; flex-direction: column; gap: 1rem; }
.main-grid .card, .main-steps .card { margin-bottom: 0; }

/* Secondary settings: smaller and quieter than the main steps */
.plot-settings { font-size: 0.8125rem; }
.plot-settings .settings-title {
    margin: 0; font-size: 0.9375rem; font-weight: 600;
    color: var(--bs-secondary-color);
}
.plot-settings .accordion {
    --bs-accordion-bg: transparent;
    --bs-accordion-active-bg: transparent;
    --bs-accordion-btn-bg: transparent;
}
.plot-settings .accordion-button { font-size: 0.8125rem; font-weight: 500; }
.plot-settings .form-control,
.plot-settings .form-select,
.plot-settings .selectize-input,
.plot-settings .selectize-dropdown {
    min-height: 0; padding: 0.25rem 0.5rem; font-size: 0.8125rem;
}
.plot-settings .selectize-dropdown { padding: 0; }
.plot-settings .help-block { font-size: 0.75rem; }
.plot-settings .shiny-input-container { width: 100%; min-width: 0; margin-bottom: 0.75rem; }
.plot-settings .bslib-grid { gap: 0.75rem; }
.plot-settings .bslib-grid > * { min-width: 0; }
"

# Copies the two paragraphs of the methods. The fallback is for browsers that
# do not give access to the clipboard (e.g. the app is not served with https)
copy_methods_js <- "
function copyMethods(button) {
    var paragraphs = document.querySelectorAll('#methods .methods-text');
    if (paragraphs.length === 0) return;
    var text = Array.from(paragraphs).map(function(p) { return p.textContent; }).join('\\n\\n');
    var show = function(label) {
        button.textContent = label;
        setTimeout(function() { button.textContent = 'Copy text'; }, 2000);
    };
    var fallback = function() {
        var area = document.createElement('textarea');
        area.value = text;
        area.style.position = 'fixed';
        area.style.opacity = 0;
        document.body.appendChild(area);
        area.select();
        var copied = false;
        try { copied = document.execCommand('copy'); } catch (e) {}
        area.remove();
        button.focus();
        show(copied ? 'Copied' : 'Select and copy the text');
    };
    if (navigator.clipboard && window.isSecureContext) {
        navigator.clipboard.writeText(text).then(function() { show('Copied'); }, fallback);
    } else {
        fallback();
    }
}
"

plot_settings <- sidebar(
    position = "right",
    width = 290,
    class = "plot-settings",
    bg = "#F5F6F7",
    fg = "#1D1F21",
    h2(class = "settings-title", "Plot appearance"),
    accordion(
        multiple = TRUE,
        open = "Size",
        accordion_panel(
            "Size",
            layout_columns(
                col_widths = c(6, 6),
                size_input("height", "Height (cm)", 3, 0.5, 50, 0.5),
                size_input("col_width", "Column (cm)", 1.5, 0.2, 20, 0.1)
            ),
            div(
                class = "mb-3",
                helpText(
                    "Plot area only (inside the axes). Column: width for each group.",
                    textOutput("size_info")
                )
            ),
            sliderInput(
                "bar_width", "Bar width (fraction of the column)",
                0.2, 1, 0.7, 0.05, ticks = FALSE
            )
        ),
        accordion_panel(
            "Colours",
            # Labelled with the names of the conditions
            colourInput("color1", textOutput("color1_label", inline = TRUE), default_colors[1]),
            colourInput("color2", textOutput("color2_label", inline = TRUE), default_colors[2])
        ),
        accordion_panel(
            "Significance labels",
            radioButtons(
                "signif_label", "Show",
                c("Asterisks" = "stars", "P-value" = "p", "None" = "none"),
                inline = TRUE
            ),
            checkboxInput("hide_ns", "Hide non-significant comparisons", FALSE),
            size_input("signif_text", "Text size (pt)", 8, 2, 40, 1)
        ),
        accordion_panel(
            "Lines and text",
            layout_columns(
                col_widths = c(6, 6),
                size_input("axis_text", "Axis labels (pt)", 8, 2, 40, 1),
                size_input("axis_title", "Axis titles (pt)", 10, 2, 40, 1),
                size_input("line_pt", "Lines (pt)", 0.75, 0.1, 5, 0.25),
                selectInput("font", "Font", c("Arial", "Helvetica", "Times New Roman"))
            )
        ),
        accordion_panel(
            "Axes and legend",
            textInput("y_title", "Y axis title", "Nuclei (%)"),
            textInput("x_title", "X axis title", ""),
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
)

page_sidebar(
    title = "FisherBars",
    window_title = "FisherBars",
    theme = bs_theme(version = 5, preset = "shiny"),
    fillable = FALSE,
    sidebar = plot_settings,

    tags$head(tags$style(HTML(styles)), tags$script(HTML(copy_methods_js))),

    div(
        class = "main-grid",
        div(
            class = "main-steps",
            step_card(
                1, "Data",
                layout_columns(
                    col_widths = c(6, 6),
                    textInput("condition1", "First condition (bottom)", "Positive"),
                    textInput("condition2", "Second condition (top)", "Negative")
                ),
                p(
                    class = "text-body-secondary small",
                    "One group per row, with the nuclei counts. Type or paste from Excel or",
                    "GraphPad, starting from the Group column. If you include the header",
                    "row, it sets the names of the two conditions."
                ),
                rHandsontableOutput("counts", height = "auto"),
                uiOutput("input_errors"),
                div(
                    class = "d-flex gap-2 mt-3",
                    actionButton("clear", "Clear table", class = "btn-sm"),
                    actionButton("example", "Load example", class = "btn-sm")
                )
            ),
            conditionalPanel(
                needs_adjustment,
                step_card(
                    2, "Analysis",
                    p(
                        class = "text-body-secondary small",
                        "Every pair of groups is compared with a two-sided Fisher's exact test."
                    ),
                    radioButtons(
                        "p_adjust", "P-value adjustment",
                        adjust_methods, "holm", inline = TRUE
                    )
                )
            )
        ),
        card(
            card_header(
                class = "d-flex justify-content-between align-items-center",
                h2(class = "section-title", "Plot"),
                small_select(
                    "zoom", "Preview zoom",
                    c("100%" = "1", "150%" = "1.5", "200%" = "2", "300%" = "3"), "1.5"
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
                    class = "ms-auto",
                    small_select(
                        "dpi", "PNG resolution (dpi)",
                        c("300" = "300", "600" = "600", "1200" = "1200")
                    )
                )
            )
        )
    ),

    card(
        class = "mb-3",
        card_header(h3(class = "results-title", "Percentages")),
        card_body(fillable = FALSE, div(class = "table-responsive", tableOutput("percentages")))
    ),
    card(
        class = "mb-3",
        card_header(h3(class = "results-title", "Fisher's exact test")),
        card_body(
            fillable = FALSE,
            textOutput("stats_info"),
            div(class = "table-responsive", tableOutput("stats"))
        )
    ),
    card(
        card_header(
            class = "d-flex justify-content-between align-items-center",
            h3(class = "results-title", "Methods"),
            tags$button(
                type = "button", class = "btn btn-default btn-sm",
                onclick = "copyMethods(this)", `aria-live` = "polite", "Copy text"
            )
        ),
        card_body(fillable = FALSE, uiOutput("methods"))
    )
)
