# Reading and checking the contingency table typed/pasted by the user

# Internal column names. The names shown to the user are the condition names.
input_cols <- c("group", "count1", "count2")

empty_input <- function(n = 8) {
    data.frame(
        group = rep(NA_character_, n),
        count1 = rep(NA_real_, n),
        count2 = rep(NA_real_, n)
    )
}

example_input <- function() {
    out <- empty_input()
    out$group[1:3] <- c("Control", "Drug A", "Drug B")
    out$count1[1:3] <- c(24, 51, 78)
    out$count2[1:3] <- c(96, 69, 47)
    out
}

# Convert the value sent by rhandsontable to a data frame.
# The cells are read directly instead of with hot_to_r(), which mislabels the
# rows when a paste adds new rows to the table. Cells are kept as text, so that
# invalid entries can be reported by check_input() rather than silently dropped.
hot_to_input <- function(hot) {
    cells <- vapply(hot$data, function(row) {
        vapply(seq_along(input_cols), function(j) {
            cell <- if (j <= length(row)) row[[j]] else NULL
            if (is.null(cell) || is.na(cell)) "" else format_cell(cell)
        }, character(1))
    }, character(length(input_cols)))

    out <- as.data.frame(t(cells), stringsAsFactors = FALSE)
    names(out) <- input_cols
    out
}

format_cell <- function(x) {
    if (is.numeric(x)) {
        format(x, scientific = FALSE, trim = TRUE, digits = 15)
    } else {
        trimws(as.character(x))
    }
}

# Check the table. Returns list(data, errors, n_rows):
# - data: tidy counts (group as a factor in table order), NULL if not usable
# - errors: messages to show to the user (none if the table is simply empty)
# - n_rows: number of rows that are not empty, including those with errors
check_input <- function(input, conditions) {
    text <- lapply(input[input_cols], function(x) {
        x <- trimws(as.character(x))
        x[is.na(x)] <- ""
        x
    })
    used <- which(text$group != "" | text$count1 != "" | text$count2 != "")
    errors <- character()

    conditions <- trimws(conditions)
    if (any(conditions == "") || conditions[1] == conditions[2]) {
        errors <- c(errors, "The two conditions need two different, non-empty names.")
    }
    if (length(used) == 0) {
        return(list(data = NULL, errors = errors, n_rows = 0L))
    }

    group <- text$group[used]
    counts <- lapply(text[c("count1", "count2")], function(x) {
        suppressWarnings(as.numeric(x[used]))
    })

    add_row_errors <- function(bad, msg) {
        if (any(bad)) {
            rows <- paste(used[bad], collapse = ", ")
            label <- if (sum(bad) == 1) "Row " else "Rows "
            errors <<- c(errors, paste0(label, rows, ": ", msg))
        }
    }

    add_row_errors(group == "", "the group name is missing.")
    add_row_errors(
        group != "" & (duplicated(group) | duplicated(group, fromLast = TRUE)),
        "group names must be unique."
    )
    is_count <- function(x) is.finite(x) & x >= 0 & x == round(x)
    valid <- is_count(counts$count1) & is_count(counts$count2)
    add_row_errors(
        !valid,
        "both counts must be whole numbers, 0 or more (raw nuclei counts, not percentages)."
    )
    add_row_errors(valid & counts$count1 + counts$count2 == 0, "the row has no nuclei.")

    if (length(errors) > 0) {
        return(list(data = NULL, errors = errors, n_rows = length(used)))
    }

    data <- data.frame(
        group = factor(group, levels = group),
        count1 = counts$count1,
        count2 = counts$count2
    )
    list(data = data, errors = character(), n_rows = length(used))
}

# Paste of a block that includes the header row (as copied from Excel or
# GraphPad): the header is removed from the data and used for the names of the
# two conditions.
header_paste_js <- htmlwidgets::JS("
function(data, coords) {
  var start = coords[0].startCol;
  if (start > 1 || data.length === 0) return;
  var first = 1 - start;                       // position of the first count
  var names = data[0].slice(first, first + 2).map(function(s) {
    return String(s === null ? '' : s).trim();
  });
  var isName = function(s) { return s !== '' && !/^[-+]?[0-9.,\\s]+%?$/.test(s); };
  if (names.length === 2 && names.every(isName)) {
    data.shift();
    Shiny.setInputValue('pasted_conditions', names, {priority: 'event'});
    if (data.length === 0) return false;
  }
}")
