# Stacked bar plot, with the significance bars drawn above the 100% line

mm_per_pt <- 25.4 / 72

# ggplot2 linewidths are not in points: lwd = 1 is 1/96 inch, i.e. 0.75 pt
pt_to_linewidth <- function(pt) pt / 0.75 / ggplot2::.pt

# Width of the text in mm (of the longest line, if there are more)
text_width_mm <- function(text, size, font) {
    vapply(strsplit(as.character(text), "\n", fixed = TRUE), function(lines) {
        if (length(lines) == 0) return(0)
        max(systemfonts::string_width(lines, family = font, size = size, res = 72))
    }, numeric(1)) * mm_per_pt
}

# Margins (top, right, bottom, left, in mm) that keep all the text inside the
# figure. Panels can be smaller than the text around them, and ggplot2 does not
# reserve space for text that is wider than the panel (or longer, for the y
# axis title): it would be cut in the exported files.
text_margins_mm <- function(x_labels, signif, opts, top_mm) {
    width <- opts$col_width * length(x_labels)
    line_mm <- 1.2 * mm_per_pt  # height of a line of text, for each pt
    label_mm <- text_width_mm(x_labels, opts$axis_text, opts$font)
    two_lines <- 2 * opts$axis_text * line_mm

    # How much each label extends to the left and right of its tick
    extent <- switch(
        as.character(opts$x_angle),
        "0" = list(left = label_mm / 2, right = label_mm / 2),
        "45" = list(left = label_mm * sqrt(0.5), right = two_lines * sqrt(0.5)),
        "90" = list(left = two_lines / 2, right = two_lines / 2)
    )
    ticks <- (seq_along(x_labels) - 0.5) * opts$col_width
    title_mm <- text_width_mm(opts$x_title, opts$axis_title, opts$font)
    start <- c(ticks - extent$left, (width - title_mm) / 2)
    end <- c(ticks + extent$right, (width + title_mm) / 2)

    if (!is.null(signif)) {
        center <- ((signif$xmin + signif$xmax) / 2 - 0.5) * opts$col_width
        half <- text_width_mm(signif$label, opts$signif_text, opts$font) / 2
        start <- c(start, center - half)
        end <- c(end, center + half)
    }

    # Part of the space is already taken by the axes and by the legend
    y_title_space <- if (nzchar(opts$y_title)) opts$axis_title * line_mm else 0
    left_space <- text_width_mm("100%", opts$axis_text, opts$font) + y_title_space
    right_space <- if (opts$legend == "right") 15 else 0
    bottom_space <- switch(
        as.character(opts$x_angle),
        "0" = two_lines,
        "45" = max(label_mm) * sqrt(0.5),
        "90" = max(label_mm)
    )
    y_title_mm <- text_width_mm(opts$y_title, opts$axis_title, opts$font)
    y_title_excess <- (y_title_mm - opts$height) / 2

    2 + pmax(0, c(
        max(top_mm, y_title_excess),
        max(end) - width - right_space,
        y_title_excess - bottom_space,
        -min(start) - left_space
    ))
}

# opts is a list with:
#   height                  panel height in mm (the 0-100% axis)
#   col_width               panel width for each group, in mm
#   colors                  colours of the two conditions
#   line_pt                 thickness of all the lines, in pt
#   axis_text, axis_title, signif_text   font sizes, in pt
#   bar_width, x_angle, legend, x_title, y_title, font
#   hide_ns, show_p_value   significance labels
make_fisher_plot <- function(data, stats_result, conditions, opts) {
    linewidth <- pt_to_linewidth(opts$line_pt)
    groups <- levels(data$group)

    plot_data <- data.frame(
        group = rep(data$group, 2),
        condition = factor(rep(conditions, each = nrow(data)), levels = conditions),
        count = c(data$count1, data$count2)
    )
    totals <- format(data$count1 + data$count2, big.mark = ",", trim = TRUE)
    x_labels <- setNames(paste0(groups, "\n(n = ", totals, ")"), groups)

    # Significance bars. The panel height is known, so distances in mm can be
    # converted to y axis units: the spacing follows the font size and is the
    # same whatever the size of the panel.
    text_mm <- opts$signif_text * mm_per_pt
    step_mm <- 1.7 * text_mm + opts$line_pt * mm_per_pt
    signif <- NULL
    top_mm <- 0
    if (!is.null(stats_result)) {
        signif <- prepare_signif_data(
            stats_result, data$group,
            y_max = 1,
            hide_ns = opts$hide_ns,
            show_p_value = opts$show_p_value,
            step = step_mm / opts$height
        )
    }
    if (!is.null(signif)) {
        # First bar close to the plot, also when the step is large
        signif$y.position <- signif$y.position - (step_mm - 2) / opts$height
        top_mm <- (max(signif$y.position) - 1) * opts$height + 1.2 * text_mm
    }

    margins <- text_margins_mm(x_labels, signif, opts, top_mm)
    angled <- opts$x_angle > 0
    p <- ggplot(plot_data, aes(group, count, fill = condition)) +
        geom_col(
            # First condition at the bottom, starting from 0%
            position = position_fill(reverse = TRUE),
            width = opts$bar_width, colour = "black", linewidth = linewidth
        ) +
        scale_fill_manual(values = setNames(opts$colors, conditions)) +
        # Half a column on each side: every group takes exactly col_width
        scale_x_discrete(labels = x_labels, expand = expansion(add = 0.5)) +
        scale_y_continuous(
            breaks = seq(0, 1, 0.25),
            labels = scales::label_percent(),
            expand = c(0, 0)
        ) +
        # The panel is exactly 0-100%: the significance bars are drawn outside of
        # it, in the top margin, so adding comparisons does not squeeze the plot
        coord_cartesian(ylim = c(0, 1), clip = "off") +
        # Legend in the same order as the stack
        guides(fill = guide_legend(reverse = opts$legend == "right")) +
        labs(
            x = if (nzchar(opts$x_title)) opts$x_title,
            y = if (nzchar(opts$y_title)) opts$y_title,
            fill = NULL
        ) +
        theme_classic(base_size = opts$axis_text, base_family = opts$font) +
        theme(
            text = element_text(colour = "black"),
            axis.text = element_text(size = opts$axis_text, colour = "black"),
            axis.text.x = element_text(
                angle = opts$x_angle,
                hjust = if (angled) 1 else 0.5,
                vjust = if (opts$x_angle == 90) 0.5 else 1
            ),
            axis.title = element_text(size = opts$axis_title),
            axis.line = element_line(linewidth = linewidth, colour = "black", lineend = "square"),
            axis.ticks = element_line(linewidth = linewidth, colour = "black"),
            legend.text = element_text(size = opts$axis_text),
            legend.key.size = unit(opts$axis_text * 1.2, "pt"),
            legend.position = opts$legend,
            panel.background = element_blank(),
            plot.background = element_blank(),
            legend.location = "plot",
            legend.box.spacing = unit(2, "mm"),
            plot.margin = unit(margins, "mm")
        ) +
        ggh4x::force_panelsizes(
            rows = unit(opts$height, "mm"),
            cols = unit(opts$col_width * length(groups), "mm")
        )

    if (!is.null(signif)) {
        # Bars on the same level can share a group: shorten them a little so
        # that they do not look like a single line
        inset <- 0.06
        # Asterisks are drawn high in the line of text, so they are moved down
        stars <- grepl("^\\*+$", signif$label)
        nudge_mm <- ifelse(stars, -0.1 * text_mm, 0.35 * text_mm)
        signif$label_y <- signif$y.position + nudge_mm / opts$height

        p <- p +
            geom_segment(
                data = signif,
                aes(x = xmin + inset, xend = xmax - inset, y = y.position, yend = y.position),
                inherit.aes = FALSE, linewidth = linewidth, colour = "black"
            ) +
            geom_text(
                data = signif,
                aes(x = (xmin + xmax) / 2, y = label_y, label = label),
                inherit.aes = FALSE, vjust = 0, colour = "black",
                size = opts$signif_text / ggplot2::.pt, family = opts$font
            )
    }

    p
}

# Total size of the figure in mm (panel + axes + legend + margins). Every part
# has an absolute size, because the panel size is fixed by force_panelsizes().
plot_size_mm <- function(p) {
    previous <- grDevices::dev.cur()
    file <- tempfile(fileext = ".png")
    ragg::agg_png(file, width = 200, height = 200, units = "mm", res = 300)
    device <- grDevices::dev.cur()
    on.exit({
        grDevices::dev.off(device)
        if (previous > 1) grDevices::dev.set(previous)
        unlink(file)
    })

    grob <- ggplotGrob(p)
    size <- c(
        width = grid::convertWidth(sum(grob$widths), "mm", valueOnly = TRUE),
        height = grid::convertHeight(sum(grob$heights), "mm", valueOnly = TRUE)
    )

    # A legend below (or beside) the plot can be wider (or taller) than the plot
    legend <- grob$grobs[grob$layout$name %in% c("guide-box-right", "guide-box-bottom")]
    for (box in legend[vapply(legend, inherits, logical(1), "gtable")]) {
        size <- pmax(size, 4 + c(
            width = grid::convertWidth(sum(box$widths), "mm", valueOnly = TRUE),
            height = grid::convertHeight(sum(box$heights), "mm", valueOnly = TRUE)
        ))
    }
    size
}

# Save at the exact size of the figure, so that the panel has the size requested
save_fisher_plot <- function(p, file, format = c("png", "pdf"), dpi = 300) {
    format <- match.arg(format)
    size <- plot_size_mm(p)

    ggsave(
        file, p,
        width = size[["width"]], height = size[["height"]], units = "mm",
        dpi = dpi, bg = "white", limitsize = FALSE,
        # cairo_pdf embeds the fonts and supports symbols such as β or µ
        device = if (format == "png") ragg::agg_png else grDevices::cairo_pdf
    )
    invisible(size)
}
