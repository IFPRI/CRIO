# Fixed (`threshold`) or dynamic (`threshold_col`) targets: exactly one is needed.
# Use as: mutate(thr = if (is.null(threshold_col)) threshold else .data[[threshold_col]])
# A `"band"` target also needs `upper`, the fixed ceiling; `threshold` /
# `threshold_col` is then the floor.
.check_threshold <- function(threshold = NULL, threshold_col = NULL,
                             direction = NULL, upper = NULL) {
    if (is.null(threshold) && is.null(threshold_col)) {
        stop("Supply either `threshold` or `threshold_col`")
    }
    if (identical(direction, "band") && is.null(upper)) {
        stop("A \"band\" target needs `upper` (the ceiling)")
    }
    invisible(TRUE)
}

# Target directions: good is "below" the target, "above" it, or inside a
# "band" from the target (floor) to `upper` (ceiling), both ends included.
.directions <- c("below", "above", "band")

# Distance from target in the indicator's units, 0 if the target is met.
# For a band: the shortfall below the floor or the excess above the ceiling.
.target_gap <- function(val, thr, direction, upper = NULL) {
    switch(direction,
           below = pmax(val - thr, 0),
           above = pmax(thr - val, 0),
           band  = pmax(thr - val, 0) + pmax(val - upper, 0))
}

# Target met? "below" and "above" are strict, a band includes both ends.
.target_hit <- function(val, thr, direction, upper = NULL) {
    switch(direction,
           below = val < thr,
           above = val > thr,
           band  = val >= thr & val <= upper)
}

# Signed distance relative to the target: positive = short of target, zero or
# negative = met. For a band: positive below the floor (share of the floor)
# or above the ceiling (share of the ceiling); inside the band, minus the
# distance to the nearer end.
.target_rel_gap <- function(val, thr, direction, upper = NULL) {
    switch(direction,
           below = (val - thr) / thr,
           above = (thr - val) / thr,
           band  = pmax((thr - val) / thr, (val - upper) / upper))
}

# Colours for the low and high end of a change or value scale. A band uses
# the same pair as an "above" target (low = brown, high = green), so calorie
# figures keep one colour scheme; on a band's value scale white is the band.
.dir_cols <- function(direction) {
    switch(direction,
           below = list(lo = .col_good, hi = .col_bad),
           above = list(lo = .col_bad,  hi = .col_good),
           band  = list(lo = .col_bad,  hi = .col_good))
}

# Default target text when no `target_label` is given
.target_words <- function(direction, thr_text, upper_text = NULL) {
    if (direction == "band") {
        paste("between", thr_text, "and", upper_text)
    } else {
        paste(direction, thr_text)
    }
}

# Save a ggplot if requested, then return it. Adds ".png" when `outfile` has
# no extension.
.save_plot <- function(p, save, outfile, plotdir, width, height) {
    if (save) {
        if (is.null(outfile)) stop("outfile must be specified when save = TRUE")
        if (!grepl("\\.[A-Za-z0-9]+$", outfile)) outfile <- paste0(outfile, ".png")
        ggsave(filename = file.path(plotdir, outfile), plot = p,
               width = width, height = height, bg = "white")
    }
    p
}
