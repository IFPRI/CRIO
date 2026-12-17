#' Indicator specifications
#'
#' One entry per indicator with its data, target and labels. Used to drive
#' trajectory figures, distance-to-target overviews and B4T comparisons in a
#' loop.
#'
#' Each entry has: `df`, `value_col`, `threshold` or `threshold_col`,
#' `direction` (`"below"` or `"above"` the target is good, or `"band"`: good is
#' from the target, as the floor, up to `upper`, the ceiling), `label`,
#' `target_label` (the target in words, shown on maps), optional `short_label`, `labeller` (axis labels) and `delta_labeller`
#' (absolute change vs baseline; shares in percentage points).
#'
#' @param fulldata Output of [load_crio_data()].
#' @param nut_threshold Nutrient adequacy target as a multiple of the RNI.
#' @param water_threshold Target for blue water use relative to 2025.
#' @param calorie_ceiling Ceiling of the calorie band (`CALORIES-BAND`), in
#'   kcal per person per day.
#' @param calorie_floor Floor of the calorie band: each country's average
#'   (`"ADER"`, default) or minimum (`"MDER"`) dietary energy requirement.
#'   The floor is capped at `calorie_ceiling`, because ADER (observed or
#'   extended by trend, see [get_ader()]) is above 2,500 kcal for a few
#'   countries; `CALORIES-ADER` keeps the uncapped values. Regional aggregates
#'   have a population-weighted ADER (see [add_regional_ader()]) but no MDER.
#'
#' @return A named list of specs. The names of the non-nutrient indicators are
#'   stored in `attr(, "main")`.
#' @export
indicator_specs <- function(fulldata, nut_threshold = 1.5, water_threshold = 1,
                            calorie_ceiling = 2500,
                            calorie_floor = c("ADER", "MDER")) {
    calorie_floor <- match.arg(calorie_floor)
    floor_col <- if (calorie_floor == "MDER") "minKCAL" else "ader"
    # Band data: the floor cannot be above the ceiling
    band_df <- fulldata[[calorie_floor]]
    band_df[[floor_col]] <- pmin(band_df[[floor_col]], calorie_ceiling)
    pp_labeller <- scales::label_number(scale = 100, accuracy = 0.01, suffix = " pp",
                                        style_positive = "plus")

    specs <- list(
        HNGR = list(df = fulldata$hunger, value_col = "share",
                    threshold = 0.05, direction = "below", label = "Hunger share",
                    target_label = "less than 5% of the population at risk of hunger",
                    labeller = scales::percent_format(accuracy = 1),
                    delta_labeller = pp_labeller),
        FRTVEG = list(df = fulldata$fruits_and_vegetables, value_col = "value",
                      threshold = 400, direction = "above", label = "F&V availability",
                      target_label = "at least 400 g of fruits and vegetables per person per day",
                      labeller = scales::label_number(suffix = "g", big.mark = ","),
                      delta_labeller = scales::label_number(accuracy = 0.1, suffix = "g",
                                                            style_positive = "plus")),
        FATS = list(df = fulldata$fats, value_col = "fat_energy_share",
                    threshold = 0.29, direction = "below", label = "Fat share in calories",
                    target_label = "less than 29% of calories from fats",
                    labeller = scales::percent_format(accuracy = 1),
                    delta_labeller = pp_labeller),
        SUGARS = list(df = fulldata$sugar, value_col = "sugar_energy_share",
                      threshold = 0.05, direction = "below", label = "Sugar share in calories",
                      target_label = "less than 5% of calories from sugar",
                      labeller = scales::percent_format(accuracy = 1),
                      delta_labeller = pp_labeller),
        `CALORIES-MDER` = list(df = fulldata$MDER, value_col = "value",
                               threshold_col = "minKCAL", direction = "above",
                               label = "Total calories (MDER)",
                               target_label = paste("calories at or above each country's minimum",
                                                    "dietary energy requirement (MDER)"),
                               labeller = scales::label_number(big.mark = ","),
                               delta_labeller = scales::label_number(accuracy = 0.1, suffix = " kcal",
                                                                     style_positive = "plus")),
        `CALORIES-2400` = list(df = fulldata$MDER, value_col = "value",
                               threshold = 2400, direction = "above", label = "Total calories",
                               target_label = "at least 2,400 kcal per person per day",
                               labeller = scales::label_number(big.mark = ","),
                               delta_labeller = scales::label_number(accuracy = 0.1, suffix = " kcal",
                                                                     style_positive = "plus")),
        `CALORIES-ADER` = list(df = fulldata$ADER, value_col = "value",
                               threshold_col = "ader", direction = "above",
                               label = "Total calories (ADER)",
                               target_label = paste("calories at or above each country's average",
                                                    "dietary energy requirement (ADER)"),
                               labeller = scales::label_number(big.mark = ","),
                               delta_labeller = scales::label_number(accuracy = 0.1, suffix = " kcal",
                                                                     style_positive = "plus")),
        `CALORIES-BAND` = list(df = band_df, value_col = "value",
                               threshold_col = floor_col,
                               direction = "band", upper = calorie_ceiling,
                               label = paste0("Total calories (", calorie_floor, " to ceiling)"),
                               target_label = paste0(
                                   "calories at or above each country's ",
                                   if (calorie_floor == "MDER") "minimum" else "average",
                                   " dietary energy requirement (", calorie_floor,
                                   ") and at or below ",
                                   scales::label_number(big.mark = ",")(calorie_ceiling),
                                   " kcal per person per day"),
                               labeller = scales::label_number(big.mark = ","),
                               delta_labeller = scales::label_number(accuracy = 0.1, suffix = " kcal",
                                                                     style_positive = "plus")),
        BLUWATER = list(df = fulldata$WATER |> filter(name == "Total"), value_col = "ratio2025",
                        threshold = water_threshold, direction = "below",
                        label = "Blue water ratio over current",
                        target_label = if (water_threshold == 1) {
                            "blue water use below its 2025 level"
                        } else {
                            paste0("blue water use below ", water_threshold, " x its 2025 level")
                        },
                        labeller = scales::label_number(accuracy = 0.01),
                        delta_labeller = scales::label_number(accuracy = 0.001, style_positive = "plus"))
    )

    main <- names(specs)

    for (nut in unique(fulldata$RNI$Nutrients)) {
        specs[[paste0(nut, "_adequacy")]] <- list(
            df = fulldata$RNI |> filter(Nutrients == nut), value_col = "adequacy_ratio",
            threshold = nut_threshold, direction = "above",
            label = paste(nutrient_labels[[nut]], "availability ratio"),
            short_label = nutrient_labels[[nut]],
            # e.g. "at least 630 mg/person/day of Magnesium (1.5 x RNI of 420 mg)"
            target_label = local({
                unit <- sub("^.*_", "", nut)
                rni  <- rni_lookup$RNI[rni_lookup$Nutrients == nut]
                paste0("at least ", nut_threshold * rni, " ", unit, "/person/day of ",
                       nutrient_labels[[nut]], " (", nut_threshold, " x RNI of ", rni, " ", unit, ")")
            }),
            labeller = scales::percent_format(accuracy = 1),
            delta_labeller = pp_labeller)
    }

    attr(specs, "main") <- main
    specs
}

#' Nutrient quantity specifications
#'
#' Nutrient availability in physical units (per capita per day) instead of
#' adequacy ratios. The target is `nut_threshold` x RNI; the RNI itself is
#' added as a reference line (`ref_value`).
#'
#' @inheritParams indicator_specs
#'
#' @return A named list of specs (names are nutrient codes), with `title`,
#'   `ref_value` and `ref_label` set.
#' @export
nutrient_quantity_specs <- function(fulldata, nut_threshold = 1.5) {
    specs <- list()
    for (nut in unique(fulldata$RNI$Nutrients)) {
        unit <- sub("^.*_", "", nut) # g / mg / mcg from the nutrient code
        rni  <- rni_lookup$RNI[rni_lookup$Nutrients == nut]

        specs[[nut]] <- list(
            df = fulldata$RNI |> filter(Nutrients == nut), value_col = "total_nutrient",
            threshold = nut_threshold * rni, direction = "above",
            label = paste0(nutrient_labels[[nut]], " availability (", unit, "/capita/day)"),
            short_label = nutrient_labels[[nut]],
            labeller = scales::label_number(big.mark = ",", suffix = paste0(" ", unit)),
            delta_labeller = scales::label_number(accuracy = 0.01, suffix = paste0(" ", unit),
                                                  style_positive = "plus"),
            ref_value = rni,
            ref_label = paste0("RNI (", rni, " ", unit, ")"),
            title = paste0(nutrient_labels[[nut]], " availability - RNI = ", rni, " ", unit,
                           "; target = ", nut_threshold, " x RNI = ", nut_threshold * rni, " ", unit))
    }
    specs
}
