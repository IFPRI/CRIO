#' Load the IMPACT region shapefile
#'
#' @param shp Path to the IMPACT regions shapefile (with a `NEW_REGION` column).
#'
#' @return A SpatVector.
#' @export
load_region_map <- function(shp) {
    terra::vect(shp)
}

#' World country outline for map borders
#'
#' Built from the `maps` package, without Antarctica, dissolved into one
#' outline. Cached after the first call.
#'
#' @return A SpatVector.
#' @export
world_outline <- function() {
    if (is.null(.crio_env$world)) {
        world_sf <- sf::st_as_sf(maps::map("world", plot = FALSE, fill = TRUE))
        world <- terra::vect(world_sf)
        world <- world[world$ID != "Antarctica", ]
        .crio_env$world <- terra::aggregate(world)
    }
    .crio_env$world
}

.map_theme <- function() {
    theme_void() +
        theme(
            legend.position = "bottom",
            legend.title = element_text(size = 8),
            legend.text = element_text(size = 7),
            legend.key.width = unit(1, "cm"),
            legend.key.height = unit(0.3, "cm"),
            plot.title = element_text(size = 9, face = "bold", hjust = 0.5),
            plot.subtitle = element_text(size = 7.5, hjust = 0.5, color = "grey30"),
            plot.margin = margin(2, 2, 2, 2)
        )
}

# Panel subtitle with the target in words (for the panels that refer to it)
.target_subtitle <- function(target_label) {
    paste(strwrap(paste0("Target: ", target_label), width = 75), collapse = "\n")
}

# Legend breaks with the target added, and labels that mark it. Regular breaks
# close to the target are dropped so the labels do not overlap.
.target_breaks <- function(target) {
    function(lims) {
        b <- scales::extended_breaks(n = 5)(lims)
        b <- b[b >= lims[1] & b <= lims[2]]
        b <- b[abs(b - target) > 0.12 * diff(lims)]
        if (target >= lims[1] && target <= lims[2]) b <- c(b, target)
        sort(b)
    }
}
.target_labels <- function(target, labeller, word = "target") {
    function(b) {
        lab <- labeller(b)
        is_t <- !is.na(b) & abs(b - target) < 1e-9
        lab[is_t] <- paste0(lab[is_t], "\n(", word, ")")
        lab
    }
}

# Colour bar with dark ticks (the default white ticks vanish on the white
# part of a diverging scale, which is where the target is)
.target_guide <- function() {
    guide_colourbar(ticks.colour = "grey20", ticks.linewidth = 0.4,
                    title.position = "top", title.hjust = 0.5)
}

# Footnote for a map figure: ROW countries are masked
.map_note <- function(p) {
    ggpubr::annotate_figure(
        p, bottom = ggpubr::text_grob("Data for ROW is not shown.", size = 8, hjust = 0, x = 0.01,
                                      color = "grey30"))
}

#' Four-panel indicator maps
#'
#' (A) baseline value in `baseline_year`; (B) mean across scenarios in
#' `target_year`; (C) baseline distance from target in `target_year`;
#' (D) percent of scenarios hitting the target. Rest-of-world countries
#' ([row_countries()]: outside the six CG regions) are greyed out.
#'
#' With a fixed `threshold` the value scales (A, B) diverge at the target:
#' white is the target, which is marked on the legend. With a dynamic
#' `threshold_col` they use a simple gradient. For a `"band"` target panels A
#' and B show the signed distance from the band instead of the value
#' (negative = below the floor, positive = above the ceiling), so that white
#' is exactly "inside the band" for every country, whatever its floor.
#'
#' @param df Indicator data (normally the climate ensemble, [filter_climate()]).
#' @param summary_tbl `summary_tbl` from [build_pathway_analysis()].
#' @param ctymap Region map from [load_region_map()].
#' @param value_col Column with the indicator value.
#' @param baseline_id Baseline scenario id.
#' @param threshold,threshold_col Fixed or dynamic target (see [build_pathway_analysis()]).
#' @param direction `"below"` or `"above"` the target is good, or `"band"`:
#'   from the target up to `upper`. For a band the scales of A and B run from
#'   brown (below the floor) through white (in the band) to green (above the
#'   ceiling), as for an `"above"` target.
#' @param upper Fixed ceiling of a `"band"` target.
#' @param indicator_label Label for titles and legends.
#' @param value_labeller Label function for values.
#' @param target_year,baseline_year Years for panels.
#' @param target_label Target text for the subtitle of panels C and D
#'   ("Target: ..."), e.g. the `target_label` of [indicator_specs()]. Default:
#'   `direction` and the labelled `threshold`, e.g. `"below 5%"`, or "the
#'   country-specific requirement" for `threshold_col`.
#' @param mapping GFSir mapping file name; countries outside its CG regions
#'   are greyed out (see [row_countries()]).
#' @param save,outfile,plotdir,width,height Saving options.
#'
#' @return A ggarrange object.
#' @export
plot_indicator_maps <- function(df,
                                summary_tbl,
                                ctymap,
                                value_col,
                                baseline_id = crio_baseline_id,
                                threshold = NULL,
                                threshold_col = NULL,
                                direction = c("below", "above", "band"),
                                upper = NULL,
                                indicator_label,
                                value_labeller = scales::percent_format(accuracy = 1),
                                target_year = 2050,
                                baseline_year = 2025,
                                target_label = NULL,
                                mapping = "mappingCG6.xlsx",
                                save = FALSE,
                                outfile = NULL,
                                plotdir = ".",
                                width = 10,
                                height = 6) {
    direction <- match.arg(direction)
    .check_threshold(threshold, threshold_col, direction, upper)

    lo <- .dir_cols(direction)$lo
    hi <- .dir_cols(direction)$hi

    is_band <- direction == "band"

    # Signed distance from a band: negative below the floor, positive above
    # the ceiling, 0 inside
    signed <- function(val, thr) {
        case_when(val < thr ~ val - thr, val > upper ~ val - upper, .default = 0)
    }
    band_labeller <- function(b) {
        lab <- paste0(if_else(b > 0, "+", if_else(b < 0, "-", "")), value_labeller(abs(b)))
        lab[!is.na(b) & b == 0] <- "in band\n(target)"
        lab
    }
    scale_band <- function(name) {
        scale_fill_gradient2(low = lo, mid = "white", high = hi, midpoint = 0,
                             name = name, breaks = .target_breaks(0), labels = band_labeller,
                             guide = .target_guide(), na.value = "grey95")
    }

    scale_ac <- function(name, labeller) {
        if (is_band) {
            scale_band(name)
        } else if (is.null(threshold_col)) {
            # White = the target; mark it on the legend
            scale_fill_gradient2(low = lo, mid = "white", high = hi, midpoint = threshold,
                                 name = name, breaks = .target_breaks(threshold),
                                 labels = .target_labels(threshold, labeller),
                                 guide = .target_guide(), na.value = "grey95")
        } else {
            # No single midpoint for a dynamic target
            scale_fill_gradient(low = lo, high = hi,
                                name = name, labels = labeller, na.value = "grey95")
        }
    }

    with_thr <- function(d) {
        d |> mutate(val = .data[[value_col]],
                    thr = if (is.null(threshold_col)) threshold else .data[[threshold_col]])
    }

    panel_a_data <- df |>
        filter(id == baseline_id, yrs == baseline_year) |>
        with_thr()
    if (is_band) panel_a_data <- panel_a_data |> mutate(val = signed(val, thr))
    panel_a_data <- panel_a_data |> select(region, val)

    panel_b_data <- df |>
        filter(yrs == target_year) |>
        with_thr()
    if (is_band) panel_b_data <- panel_b_data |> mutate(val = signed(val, thr))
    panel_b_data <- panel_b_data |>
        group_by(region) |>
        summarise(mean_val = mean(val, na.rm = TRUE), .groups = "drop")

    panel_c_data <- df |>
        filter(id == baseline_id, yrs == target_year) |>
        with_thr() |>
        mutate(
            gap = .target_gap(val, thr, direction, upper),
            delta = if_else(gap > 0, gap, NA_real_)
        ) |>
        select(region, delta)

    panel_d_data <- summary_tbl |>
        filter(pct_hits < 100) |>
        select(region, pct_hits)

    # Target in words, as subtitle of the panels that refer to it (C and D)
    if (is.null(target_label)) {
        upper_text <- if (is.null(upper)) NULL else value_labeller(upper)
        target_label <- if (is.null(threshold_col)) {
            .target_words(direction, value_labeller(threshold), upper_text)
        } else {
            .target_words(direction, "the country-specific requirement", upper_text)
        }
    }
    target_sub <- .target_subtitle(target_label)

    world <- world_outline()
    row <- row_countries(ctymap$NEW_REGION, mapping)
    ctymap_row <- ctymap |> filter(NEW_REGION %in% row)
    ctymap_sub <- ctymap |> filter(!NEW_REGION %in% row)

    ctymap_a <- ctymap_sub |> left_join(panel_a_data, by = c("NEW_REGION" = "region"))
    ctymap_b <- ctymap_sub |> left_join(panel_b_data, by = c("NEW_REGION" = "region"))
    ctymap_c <- ctymap_sub |> left_join(panel_c_data, by = c("NEW_REGION" = "region"))
    ctymap_d <- ctymap_sub |> left_join(panel_d_data, by = c("NEW_REGION" = "region"))

    base_layers <- function(data, fill_var) {
        list(
            geom_spatvector(data = ctymap_row, fill = "grey95", color = NA, linewidth = 0.05),
            geom_spatvector(data = data, aes(fill = .data[[fill_var]]), color = NA, linewidth = 0.05),
            geom_spatvector(data = world, fill = NA, color = "gray40", linewidth = 0.05)
        )
    }

    # What white means on the value scales (A, B), under the title
    band_sub <- "White = inside the target band; brown = below the floor, green = above the ceiling"
    ab_sub <- if (is_band) {
        band_sub
    } else if (is.null(threshold_col)) {
        paste0("White = target (", value_labeller(threshold), ")")
    } else {
        NULL
    }
    ab_what <- if (is_band) "Distance from target band" else indicator_label

    p_a <- ggplot() +
        base_layers(ctymap_a, "val") +
        scale_ac(if (is_band) paste(indicator_label, "- distance from band") else indicator_label,
                 value_labeller) +
        labs(title = paste0("(A) ", ab_what, " (", baseline_year, ", baseline)"), subtitle = ab_sub) +
        .map_theme()

    p_b <- ggplot() +
        base_layers(ctymap_b, "mean_val") +
        scale_ac(if (is_band) paste(indicator_label, "- mean distance from band")
                 else paste("mean", indicator_label),
                 value_labeller) +
        labs(title = paste0("(B) Mean ", if (is_band) "distance from target band" else indicator_label,
                            " across scenarios (", target_year, ")"), subtitle = ab_sub) +
        .map_theme()

    p_c <- ggplot() +
        base_layers(ctymap_c, "delta") +
        scale_fill_gradient(low = .col_good, high = .col_bad,
                            name = "distance from target",
                            labels = value_labeller, na.value = "grey95") +
        labs(title = paste0("(C) Distance from target (", target_year, ", baseline)"),
             subtitle = target_sub) +
        .map_theme()

    p_d <- ggplot() +
        base_layers(ctymap_d, "pct_hits") +
        scale_fill_gradient(low = .col_bad, high = .col_good,
                            name = "% of scenarios", na.value = "grey95") +
        labs(title = paste0("(D) Scenarios hitting target (", target_year, ")"),
             subtitle = target_sub) +
        .map_theme()

    p <- ggpubr::ggarrange(p_a, p_b, p_c, p_d, ncol = 2, nrow = 2)
    p <- .map_note(p)

    .save_plot(p, save, outfile, plotdir, width, height)
}
