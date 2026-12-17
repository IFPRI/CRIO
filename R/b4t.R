#' Compare B4T scenarios with their climate counterfactual
#'
#' Each B4T run against the climate run with the same SSP, GCM and RCP
#' ([climate_counterpart()], e.g. `SSP3-MRI-370-WCA` vs `SSP3-MRI-370-379`)
#' in `target_year`, so B4T runs under any scenario are handled.
#' `gap` = distance from target (0 if met; for a `"band"` target the shortfall
#' below the floor or the excess above `upper`); `gap_closed` = share of the
#' counterfactual's gap closed by B4T (NA if it already meets the target).
#'
#' @param df Indicator data with scenario columns (climate + B4T runs).
#' @param value_col Column with the indicator value.
#' @param threshold,threshold_col Fixed or dynamic target (the floor of a band).
#' @param direction `"below"` or `"above"` the target is good, or `"band"`:
#'   from the target up to `upper`.
#' @param upper Fixed ceiling of a `"band"` target.
#' @param target_year Year compared.
#'
#' @return One row per region x B4T run with counterfactual (`base_id`,
#'   `base_*`) and B4T values, absolute and percent change, gaps, gap closed
#'   and target status change.
#' @export
build_b4t_comparison <- function(df,
                                 value_col,
                                 threshold = NULL,
                                 threshold_col = NULL,
                                 direction = c("below", "above", "band"),
                                 upper = NULL,
                                 target_year = 2050) {
    direction <- match.arg(direction)
    .check_threshold(threshold, threshold_col, direction, upper)

    df_year <- df |>
        filter(yrs == target_year) |>
        mutate(
            val = .data[[value_col]],
            thr = if (is.null(threshold_col)) threshold else .data[[threshold_col]],
            gap = .target_gap(val, thr, direction, upper),
            hits_target = as.integer(gap == 0)
        )

    b4t_rows <- df_year |>
        filter(ensemble == "B4T") |>
        mutate(base_id = climate_counterpart(id))

    base <- df_year |>
        filter(id %in% unique(b4t_rows$base_id)) |>
        select(region, base_id = id, base_val = val, base_gap = gap, base_hits = hits_target)

    b4t_rows |>
        left_join(base, by = c("region", "base_id")) |>
        mutate(
            b4t = factor(b4t, levels = b4t_levels),
            delta = val - base_val,
            pct_change = if_else(base_val != 0, delta / base_val, NA_real_),
            gap_closed = if_else(base_gap > 0, 1 - gap / base_gap, NA_real_),
            status_change = case_when(
                base_hits == 0 & hits_target == 1 ~ "Reaches target",
                base_hits == 1 & hits_target == 0 ~ "Loses target",
                .default = "No change"
            )
        ) |>
        select(region, id, base_id, b4t, thr, base_val, val, delta, pct_change,
               base_gap, gap, gap_closed, base_hits, hits_target, status_change)
}

#' B4T comparisons for a list of indicator specs
#'
#' @param specs Indicator specs (see [indicator_specs()]).
#' @param ... Further arguments to [build_b4t_comparison()].
#'
#' @return All comparisons stacked, with an `indicator` column.
#' @export
build_b4t_comparisons <- function(specs, ...) {
    lapply(specs, function(s) {
        build_b4t_comparison(df = s$df, value_col = s$value_col,
                             threshold = s$threshold, threshold_col = s$threshold_col,
                             direction = s$direction, upper = s$upper, ...)
    }) |>
        bind_rows(.id = "indicator")
}

#' Heatmap of B4T effects: region x where B4T is implemented
#'
#' Fill = percent change vs baseline; tile text = absolute change (top) and
#' percent change (bottom). Own-region effects sit on the diagonal.
#'
#' @param cmp Output of [build_b4t_comparison()].
#' @param regions Region codes (rows).
#' @param direction `"below"` or `"above"` the target is good (sets colours);
#'   `"band"` is coloured like `"above"`.
#' @param delta_labeller,pct_labeller Label functions for absolute and percent change.
#' @param baseline_id Climate run whose B4T runs are shown (B4T runs are
#'   compared with this run).
#' @param b4t_runs B4T runs to show (columns), from [b4t_levels]; `NULL` = all.
#'   `"All CG regions"` alone gives one column, labelled "B4T in only CG6".
#' @param title Plot title.
#' @param save,outfile,plotdir,width,height Saving options.
#'
#' @return A ggplot.
#' @export
plot_b4t_heatmap <- function(cmp,
                             regions = c(b4t_regions, "WLD"),
                             direction = c("below", "above", "band"),
                             delta_labeller = scales::label_number(accuracy = 0.01, style_positive = "plus"),
                             pct_labeller = scales::percent_format(accuracy = 0.01, style_positive = "plus"),
                             baseline_id = crio_baseline_id,
                             b4t_runs = NULL,
                             title = NULL,
                             save = FALSE,
                             outfile = NULL,
                             plotdir = ".",
                             width = 8,
                             height = 5.5) {
    direction <- match.arg(direction)
    b4t_runs <- b4t_runs %||% b4t_levels
    only_cg6 <- identical(as.character(b4t_runs), "All CG regions")

    # For "below" targets a decrease is an improvement
    lo <- .dir_cols(direction)$lo
    hi <- .dir_cols(direction)$hi

    p <- cmp |>
        filter(region %in% regions, base_id == baseline_id, b4t %in% b4t_runs) |>
        mutate(region = factor(region, levels = rev(regions)),
               b4t = droplevels(b4t),
               tile_label = paste0(delta_labeller(delta), "\n(", pct_labeller(pct_change), ")")) |>
        ggplot(aes(x = b4t, y = region, fill = pct_change)) +
        geom_tile(color = "white") +
        geom_text(aes(label = tile_label), size = 2.3, lineheight = 0.9) +
        scale_fill_gradient2(low = lo, mid = "white", high = hi, midpoint = 0,
                             name = "% change vs baseline", labels = pct_labeller,
                             na.value = "grey95") +
        labs(x = if (only_cg6) NULL else "B4T implemented in", y = NULL, title = title,
             subtitle = paste0("Change vs baseline (", baseline_id, "): absolute (% change)")) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position = "bottom",
              legend.key.width = unit(2, "cm"))

    if (only_cg6) {
        p <- p + scale_x_discrete(labels = c("All CG regions" = .cg6_label)) +
            theme(axis.text.x = element_text(angle = 0, hjust = 0.5),
                  legend.key.width = unit(1, "cm"), plot.title.position = "plot")
    }

    .save_plot(p, save, outfile, plotdir, width, height)
}

#' Share of the baseline gap closed by each B4T run
#'
#' Bar chart, one panel per region. With a single run in `b4t_runs` there is
#' one bar per region in one panel instead, with the value on each bar; a
#' region without a bar already meets the target in the baseline.
#'
#' @param cmp Output of [build_b4t_comparison()].
#' @param regions Region codes (panels).
#' @param indicator_label Indicator name for the y axis and title.
#' @param baseline_id Climate run whose B4T runs are shown.
#' @param b4t_runs B4T runs to show, from [b4t_levels]; `NULL` = all.
#'   `"All CG regions"` alone is titled "B4T in only CG6".
#' @param title Plot title.
#' @param save,outfile,plotdir,width,height Saving options.
#'
#' @return A ggplot.
#' @export
plot_b4t_gap_closed <- function(cmp,
                                regions = c(b4t_regions, "WLD"),
                                indicator_label = "target",
                                baseline_id = crio_baseline_id,
                                b4t_runs = NULL,
                                title = NULL,
                                save = FALSE,
                                outfile = NULL,
                                plotdir = ".",
                                width = 10,
                                height = 6) {
    b4t_runs <- b4t_runs %||% b4t_levels

    d <- cmp |>
        filter(region %in% regions, base_id == baseline_id, b4t %in% b4t_runs) |>
        mutate(region = factor(region, levels = regions))

    # One run: one bar per region
    if (length(b4t_runs) == 1) {
        run_name <- if (b4t_runs == "All CG regions") .cg6_label else paste("B4T in only", b4t_runs)
        title <- title %||% paste0(indicator_label, " - gap closed by ", run_name, " (vs ", baseline_id, ")")
        p <- ggplot(d, aes(x = region, y = gap_closed)) +
            geom_col(fill = .col_good, width = 0.7, na.rm = TRUE) +
            geom_hline(yintercept = 0, colour = "grey30") +
            geom_text(aes(label = scales::percent(gap_closed, accuracy = 0.1),
                          vjust = if_else(gap_closed >= 0, -0.4, 1.3)), size = 3.2, na.rm = TRUE) +
            scale_x_discrete(drop = FALSE) +
            scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                               expand = expansion(mult = 0.12)) +
            labs(x = NULL, y = paste("% of baseline gap to", indicator_label, "closed"),
                 title = title, subtitle = "No bar: the region already meets the target in the baseline.") +
            theme_minimal() +
            theme(plot.title.position = "plot")
        return(.save_plot(p, save, outfile, plotdir, width, height))
    }

    title <- title %||% paste0(indicator_label, " - gap closed by B4T (vs ", baseline_id, ")")

    p <- d |>
        ggplot(aes(x = b4t, y = gap_closed, fill = b4t == "All CG regions")) +
        geom_col() +
        scale_fill_manual(values = c("FALSE" = "steelblue", "TRUE" = .col_good), guide = "none") +
        scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
        facet_wrap(~ region) +
        labs(x = "B4T implemented in", y = paste("% of baseline gap to", indicator_label, "closed"),
             title = title) +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))

    .save_plot(p, save, outfile, plotdir, width, height)
}

#' Maps of the target gap: baseline vs one B4T run
#'
#' (A) baseline gap; (B) gap under the B4T run; (C) change in value vs
#' baseline; (D) share of the baseline gap closed. Rest-of-world countries
#' ([row_countries()]) are greyed out, as in [plot_indicator_maps()].
#'
#' @param cmp Output of [build_b4t_comparison()].
#' @param ctymap Region map from [load_region_map()].
#' @param b4t_scenario B4T run to map (a CG region or `"All CG regions"`).
#' @param direction `"below"` or `"above"` the target is good (sets colours of C);
#'   `"band"` is coloured like `"above"`.
#' @param upper Fixed ceiling of a `"band"` target (default target text only).
#' @param gap_labeller Label function for gaps.
#' @param delta_labeller Label function for the change in value.
#' @param indicator_label Indicator name for titles.
#' @param baseline_id Climate run whose B4T runs are shown.
#' @param target_year Year (titles).
#' @param target_label Target text for the subtitle of panels A and B
#'   ("Target: ..."). Default: `direction` and
#'   the labelled target from `cmp$thr`, or "the country-specific requirement".
#' @param mapping GFSir mapping file name; countries outside its CG regions
#'   are greyed out (see [row_countries()]).
#' @param save,outfile,plotdir,width,height Saving options.
#'
#' @return A ggarrange object.
#' @export
plot_b4t_gap_maps <- function(cmp,
                              ctymap,
                              b4t_scenario = "All CG regions",
                              baseline_id = crio_baseline_id,
                              direction = c("below", "above", "band"),
                              upper = NULL,
                              gap_labeller = scales::label_number(),
                              delta_labeller = scales::label_number(),
                              indicator_label = "indicator",
                              target_year = 2050,
                              target_label = NULL,
                              mapping = "mappingCG6.xlsx",
                              save = FALSE,
                              outfile = NULL,
                              plotdir = ".",
                              width = 10,
                              height = 6) {
    direction <- match.arg(direction)
    lo <- .dir_cols(direction)$lo
    hi <- .dir_cols(direction)$hi

    row <- row_countries(ctymap$NEW_REGION, mapping)

    sel <- cmp |>
        filter(b4t == b4t_scenario, base_id == baseline_id, !region %in% row) |>
        mutate(base_gap_pos = if_else(base_gap > 0, base_gap, NA_real_),
               gap_pos = if_else(gap > 0, gap, NA_real_))

    gap_lim <- range(c(sel$base_gap_pos, sel$gap_pos), na.rm = TRUE)

    if (is.null(target_label)) {
        thr <- unique(sel$thr[!is.na(sel$thr)])
        upper_text <- if (is.null(upper)) NULL else gap_labeller(upper)
        target_label <- if (length(thr) == 1) {
            .target_words(direction, gap_labeller(thr), upper_text)
        } else {
            .target_words(direction, "the country-specific requirement", upper_text)
        }
    }

    world <- world_outline()
    ctymap_row <- ctymap |> filter(NEW_REGION %in% row)
    m <- ctymap |>
        filter(!NEW_REGION %in% row) |>
        left_join(sel, by = c("NEW_REGION" = "region"))

    layers <- function(fill_var) {
        list(
            geom_spatvector(data = ctymap_row, fill = "grey95", color = NA, linewidth = 0.05),
            geom_spatvector(data = m, aes(fill = .data[[fill_var]]), color = "white", linewidth = 0.1),
            geom_spatvector(data = world, fill = NA, color = "gray40", linewidth = 0.05)
        )
    }

    p_a <- ggplot() + layers("base_gap_pos") +
        scale_fill_distiller(palette = "YlOrRd", direction = 1, limits = gap_lim,
                             name = "distance from target", labels = gap_labeller, na.value = "white") +
        labs(title = paste0("(A) Distance from target (", target_year, ", baseline)"),
             subtitle = .target_subtitle(target_label)) +
        .map_theme()

    p_b <- ggplot() + layers("gap_pos") +
        scale_fill_distiller(palette = "YlOrRd", direction = 1, limits = gap_lim,
                             name = "distance from target", labels = gap_labeller, na.value = "white") +
        labs(title = paste0("(B) Distance from target (", target_year, ", B4T in ", b4t_scenario, ")"),
             subtitle = .target_subtitle(target_label)) +
        .map_theme()

    p_c <- ggplot() + layers("delta") +
        scale_fill_gradient2(low = lo, mid = "white", high = hi, midpoint = 0,
                             name = paste("change in", indicator_label), labels = delta_labeller,
                             na.value = "grey85") +
        labs(title = paste0("(C) Change in ", indicator_label, " vs baseline (", target_year, ")")) +
        .map_theme()

    # A gap can also widen (e.g. calories moving further above a band's
    # ceiling): then diverge at 0, capped at +/-100%
    widens <- any(sel$gap_closed < 0, na.rm = TRUE)
    scale_d <- if (widens) {
        scale_fill_gradient2(low = .col_bad, mid = "white", high = .col_good, midpoint = 0,
                             limits = c(-1, 1), oob = scales::squish,
                             breaks = c(-1, -0.5, 0, 0.5, 1),
                             labels = c("-100%\nor more", "-50%", "0%", "50%", "100%"),
                             name = "% of gap closed (negative = gap widens)",
                             guide = .target_guide(), na.value = "grey85")
    } else {
        scale_fill_distiller(palette = "Greens", direction = 1,
                             name = "% of gap closed", labels = scales::percent_format(accuracy = 1),
                             na.value = "grey85")
    }

    p_d <- ggplot() + layers("gap_closed") +
        scale_d +
        labs(title = paste0("(D) Share of baseline gap closed by B4T (", target_year, ")")) +
        .map_theme()

    p <- ggpubr::ggarrange(p_a, p_b, p_c, p_d, ncol = 2, nrow = 2)
    p <- .map_note(p)

    .save_plot(p, save, outfile, plotdir, width, height)
}
