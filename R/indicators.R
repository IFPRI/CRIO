# Indicator readers. Each returns one row per region x year x scenario with the
# scenario descriptor columns from add_scenario_cols().

#' Population at risk of hunger
#'
#' Hunger is only solved in 5-year steps; GFSir's `group5` merges it onto
#' annual population, so the in-between years come back as 0. Only years with
#' hunger results are kept.
#'
#' Note: the hunger module floors the share at risk at 1 percent, scaled to each
#' country's FAO 2020 numbers, so countries can flatten at a country-specific
#' minimum (e.g. ~3.3 percent for CIV).
#'
#' Countries without hunger results (0 in every year and scenario, e.g. CHM,
#' USA) are dropped, see [drop_no_hunger()].
#'
#' @param files Scenario GDX files (see [list_scenarios()]).
#' @param mapping GFSir mapping file name.
#'
#' @return Hunger data with `value` (million people) and `share`.
#' @export
get_hunger <- function(files, mapping = "mappingCG6.xlsx") {
    hngr <- read_scenarios(files, GFSir::group5, mapping = mapping)
    yrs_with_hunger <- unique(hngr$yrs[hngr$value > 0])
    hngr |>
        filter(yrs %in% yrs_with_hunger) |>
        add_scenario_cols() |>
        drop_no_hunger()
}

#' Drop regions without hunger results
#'
#' The hunger module has no estimate for some countries (mostly high income,
#' plus e.g. CHM); GFSir returns them as 0. Regions that are 0 in every year
#' and scenario are removed, so they show as no data instead of as meeting
#' the target. Regional aggregates are not recalculated.
#'
#' @param hngr Hunger data with `region` and `value`.
#'
#' @return `hngr` without the all-zero regions.
#' @export
drop_no_hunger <- function(hngr) {
    has_data <- unique(hngr$region[!is.na(hngr$value) & hngr$value > 0])
    dropped <- setdiff(unique(as.character(hngr$region)), as.character(has_data))
    if (length(dropped) > 0) {
        message("No hunger results, dropped: ", paste(sort(dropped), collapse = ", "))
    }
    hngr |> filter(region %in% has_data)
}

#' Food availability (all commodities and food groups)
#'
#' @inheritParams get_hunger
#'
#' @return GFSir `foodavail` output for all scenarios (no scenario columns).
#' @export
get_foodavail <- function(files, mapping = "mappingCG6.xlsx") {
    read_scenarios(files, GFSir::group3, indicator = "foodavail", mapping = mapping)
}

#' Fruit and vegetable availability (g/person/day)
#'
#' @param foodavail Output of [get_foodavail()].
#'
#' @return F&V availability.
#' @export
get_frtveg <- function(foodavail) {
    foodavail |>
        filter(name %in% "F&V", description %in% "Food availability (g/person/day)") |>
        add_scenario_cols()
}

#' Per capita calories by commodity, with totals and shares
#'
#' Adds a `Total` row over [food_groups] and each row's `share` of the total.
#' GRL is dropped (no demand except fish).
#'
#' @inheritParams get_hunger
#'
#' @return Calories (kcal/person/day).
#' @export
get_calories <- function(files, mapping = "mappingCG6.xlsx") {
    calories <- read_scenarios(files, GFSir::group4, mapping = mapping) |>
        filter(region != "GRL")

    total_rows <- calories |>
        filter(name %in% food_groups) |>
        group_by(region, yrs, ssp, gcm, rcp, co2, id) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        mutate(description = "per capita calorie by commodity (KCal per person per day)",
               name = "Total")

    bind_rows(calories, total_rows) |>
        group_by(region, yrs, ssp, gcm, rcp, co2, id) |>
        mutate(share = value / value[name == "Total"]) |>
        ungroup() |>
        add_scenario_cols()
}

#' Approximate share of calories from fat
#'
#' @param calories Output of [get_calories()].
#' @param fat_shares Fat share of calories by commodity (default [fat_kcal_share]).
#'
#' @return One row per region x year x scenario with `fat_energy_share`.
#' @export
get_fat_share <- function(calories, fat_shares = fat_kcal_share) {
    calories |>
        left_join(fat_shares, by = "name") |>
        filter(!is.na(fat_kcal_share)) |>
        mutate(fat_kcal = value * fat_kcal_share) |>
        group_by(region, yrs, ssp, gcm, rcp, co2, id) |>
        summarise(fat_kcal_total = sum(fat_kcal, na.rm = TRUE), .groups = "drop") |>
        left_join(
            calories |> filter(name == "Total") |> select(region, yrs, ssp, gcm, rcp, co2, id, total_kcal = value),
            by = c("region", "yrs", "ssp", "gcm", "rcp", "co2", "id")
        ) |>
        mutate(fat_energy_share = fat_kcal_total / total_kcal) |>
        add_scenario_cols()
}

#' Share of calories from sugar
#'
#' @param calories Output of [get_calories()].
#' @param sugar_name Commodity name for refined sugar.
#'
#' @return One row per region x year x scenario with `sugar_energy_share`.
#' @export
get_sugar_share <- function(calories, sugar_name = "O&S-Sugar  (p)") {
    calories |>
        filter(name == sugar_name) |>
        group_by(region, yrs, ssp, gcm, rcp, co2, id) |>
        summarise(sugar_kcal = sum(value, na.rm = TRUE), .groups = "drop") |>
        left_join(
            calories |> filter(name == "Total") |> select(region, yrs, ssp, gcm, rcp, co2, id, total_kcal = value),
            by = c("region", "yrs", "ssp", "gcm", "rcp", "co2", "id")
        ) |>
        mutate(sugar_energy_share = sugar_kcal / total_kcal) |>
        add_scenario_cols()
}

#' Minimum calorie requirement by country
#'
#' @param gdx A scenario GDX file containing `MinKCAL` (e.g. the baseline).
#'
#' @return A data frame with `region` and `minKCAL`.
#' @export
get_minkcal <- function(gdx) {
    m <- gamstransfer::Container$new(gdx)
    m$getSymbols("MinKCAL")[[1]]$records |>
        rename(region = CTY, minKCAL = value)
}

#' Total calories against the minimum dietary energy requirement (MDER)
#'
#' @param calories Output of [get_calories()].
#' @param minkcal Output of [get_minkcal()].
#'
#' @return Total calories with `minKCAL` and `hits_target`.
#' @export
get_mder <- function(calories, minkcal) {
    calories |>
        filter(name == "Total") |>
        left_join(minkcal, by = "region") |>
        mutate(hits_target = as.factor(if_else(value >= minKCAL, 1, 0)))
}

#' Total calories against the average dietary energy requirement (ADER)
#'
#' ADER comes from FAOSTAT Food Security and is extended to future years with
#' a linear trend per country. It is by country only; [add_regional_ader()]
#' adds population-weighted values for regional aggregates.
#'
#' @param calories Output of [get_calories()].
#' @param faostat_csv Path to FAOSTAT `Food_Security_Data_E_All_Data_(Normalized).csv`.
#' @param sets_xlsx Path to the IMPACT `Sets.xlsx` (FAO to IMPACT country codes).
#' @param years Years to extrapolate ADER to.
#'
#' @return Total calories with `ader` and `hits_target`.
#' @export
get_ader <- function(calories, faostat_csv, sets_xlsx, years = 2025:2050) {
    ader <- tibble::as_tibble(data.table::fread(faostat_csv)) |>
        filter(Item %in% "Average dietary energy requirement (kcal/cap/day)")

    regcodes <- openxlsx2::read_xlsx(sets_xlsx, sheet = "Regions", rows = 4:500,
                                     skip_empty_rows = TRUE, cols = 5:6)
    names(ader) <- tolower(names(ader))
    ader <- collapse::join(ader, regcodes, on = c("area code" = "FCTY"), multiple = TRUE)

    ader <- ader |>
        select(CTY, year, value) |>
        mutate(year = as.numeric(as.character(year)),
               value = as.numeric(trimws(as.character(value)))) |>
        filter(!is.na(CTY)) |>
        group_by(CTY, year) |>
        summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

    ader_extended <- ader |>
        group_by(CTY) |>
        group_modify(function(sd, key) {
            sd_clean <- filter(sd, !is.na(value))
            if (nrow(sd_clean) < 2) return(sd_clean)
            fit <- lm(value ~ year, data = sd_clean)
            new_years <- tibble::tibble(year = years)
            new_years$value <- predict(fit, newdata = new_years)
            bind_rows(sd_clean, filter(new_years, !year %in% sd_clean$year))
        }) |>
        ungroup() |>
        rename(region = CTY, yrs = year, ader = value) |>
        mutate(yrs = as.factor(as.character(yrs)))

    calories |>
        filter(name == "Total") |>
        left_join(ader_extended, by = c("region", "yrs")) |>
        mutate(hits_target = as.factor(if_else(value >= ader, 1, 0)))
}

#' Population by country, year and scenario
#'
#' Reads `PopX0` from each scenario GDX (that symbol only, so it is quick).
#' Used to weight country values into regional ones, see [add_regional_ader()].
#'
#' @param files Scenario GDX files (see [list_scenarios()]).
#'
#' @return One row per country x year x scenario with `cty`, `yrs`, `pop`, `id`.
#' @export
get_population <- function(files) {
    one <- function(gdx) {
        m <- gamstransfer::Container$new()
        m$read(gdx, symbols = "PopX0")
        r <- m$getSymbols("PopX0")[[1]]$records
        names(r) <- tolower(names(r))
        r |>
            mutate(across(-value, as.character)) |>
            rename(pop = value) |>
            mutate(id = scenario_id(gdx))
    }
    bind_rows(lapply(files, one))
}

#' Regional ADER as a population-weighted average of country ADERs
#'
#' FAOSTAT gives the ADER by country only, so regional aggregates (CG regions,
#' `WLD`, ...) come out of [get_ader()] without one. This fills them in: for
#' each region, year and scenario, the average of its countries' ADERs
#' weighted by population. Countries without an ADER are left out of the
#' average. Country values are not changed. `hits_target` is recalculated.
#'
#' Can also be applied to an already loaded dataset:
#' `fulldata$ADER <- add_regional_ader(fulldata$ADER, get_population(files))`.
#'
#' @param ader Output of [get_ader()] (the `ADER` element of [load_crio_data()]).
#' @param population Output of [get_population()].
#' @param mapping GFSir mapping file name (country to region membership).
#'
#' @return `ader` with the `ader` column filled for regional aggregates.
#' @export
add_regional_ader <- function(ader, population, mapping = "mappingCG6.xlsx") {
    cty_ader <- ader |>
        filter(!is.na(.data$ader)) |>
        transmute(cty = as.character(region), yrs = as.character(yrs),
                  id = as.character(id), ader_cty = .data$ader) |>
        distinct() |>
        inner_join(population |> mutate(yrs = as.character(yrs)), by = c("cty", "yrs", "id"))

    reg_ader <- cty_ader |>
        GFSir::add_regions(mapping = mapping) |>
        mutate(region = as.character(region)) |>
        filter(region != cty) |>
        group_by(region, yrs, id) |>
        summarise(ader_reg = sum(ader_cty * pop) / sum(pop), .groups = "drop")

    ader |>
        mutate(.reg = as.character(region), .yrs = as.character(yrs), .id = as.character(id)) |>
        left_join(reg_ader, by = c(".reg" = "region", ".yrs" = "yrs", ".id" = "id")) |>
        mutate(ader = dplyr::coalesce(.data$ader, ader_reg),
               hits_target = as.factor(if_else(value >= .data$ader, 1, 0))) |>
        select(-".reg", -".yrs", -".id", -"ader_reg")
}

#' Species shares of aquatic food availability
#'
#' IMPACT reports food availability for each aquatic species, but
#' [get_foodavail()] aggregates them into one `"ASF-Aquatic Food"` row. This
#' returns each species' share of that row, per region, year and scenario, so
#' that [get_nutrient_adequacy()] can apply each species' own nutrient content.
#'
#' Shares are population-weighted in the same way as GFSir aggregates food
#' availability to regions (kg/person x population, summed over countries).
#'
#' @param files Scenario GDX files (see [list_scenarios()]).
#' @param mapping GFSir mapping file name.
#' @param species Aquatic commodity codes (default: the `c-` codes of
#'   [aquatic_nutrient_per_kg]).
#'
#' @return One row per region x year x scenario x species with `cmdty` and
#'   `share` (shares sum to 1 within region, year and scenario).
#' @export
get_aquatic_shares <- function(files,
                               mapping = "mappingCG6.xlsx",
                               species = unique(aquatic_nutrient_per_kg$cmdty)) {
    one <- function(gdx) {
        message("Reading aquatic species from ", basename(gdx))
        m <- gamstransfer::Container$new(gdx)
        records <- function(symbol) {
            r <- m$getSymbols(symbol)[[1]]$records
            names(r) <- tolower(names(r))
            mutate(r, across(-value, as.character))
        }
        avail <- records("FoodAvailability") |> filter(c %in% species)
        pop   <- records("PopX0") |> rename(pop = value)

        avail |>
            inner_join(pop, by = c("cty", "yrs")) |>
            mutate(total = value * pop) |>
            GFSir::add_regions(mapping = mapping) |>
            group_by(region, yrs, cmdty = c) |>
            summarise(total = sum(total, na.rm = TRUE), .groups = "drop") |>
            group_by(region, yrs) |>
            mutate(share = total / sum(total)) |>
            ungroup() |>
            filter(is.finite(share)) |>
            select(region, yrs, cmdty, share) |>
            mutate(id = scenario_id(gdx))
    }
    bind_rows(lapply(files, one))
}

#' Nutrient availability and adequacy ratios
#'
#' Food availability (kg/person/day) x nutrient content per kg, summed over
#' commodities, divided by the RNI. Nutrient contents come from the Hunger
#' model's `Nutrients_per_kg.gdx` (country-specific); a copy ships with CRIO,
#' see [crio_nutrients_gdx()].
#'
#' Aquatic foods are handled by species. [get_foodavail()] returns a single
#' `"ASF-Aquatic Food"` row; it is split into species with `aquatic_shares`
#' and each species is multiplied by its own nutrient content. Species
#' contents are taken from `Nutrients_per_kg.gdx`, where they are stored under
#' older codes (see [aquatic_gdx_codes]); [aquatic_nutrient_per_kg]
#' placeholders are used only for species the GDX does not cover, or for all
#' species with `aquatic_source = "placeholder"`.
#'
#' This is nutrient supply, not intake.
#'
#' @param foodavail Output of [get_foodavail()].
#' @param nutrients_gdx Path to `Nutrients_per_kg.gdx`. Defaults to the copy shipped
#'   with CRIO (see [crio_nutrients_gdx()]).
#' @param mapping GFSir mapping file name (commodity mapping from its `crops` sheet).
#' @param rni RNI table (default [rni_lookup]).
#' @param aquatic Placeholder aquatic nutrient values (default [aquatic_nutrient_per_kg]).
#' @param exclude Commodities to exclude (default [exclude_cmdty]).
#' @param aquatic_shares Output of [get_aquatic_shares()]. If `NULL`, the
#'   aquatic row is split equally over the species in `aquatic` (with a
#'   warning), i.e. a simple average of their nutrient contents.
#' @param aquatic_source `"gdx"` (default) to use the aquatic values in
#'   `Nutrients_per_kg.gdx` where available, or `"placeholder"` to use
#'   `aquatic` for every species.
#' @param aquatic_name Name of the aggregated aquatic row in `foodavail`.
#'
#' @return One row per region x year x scenario x nutrient with
#'   `total_nutrient` (per capita per day), `RNI` and `adequacy_ratio`.
#' @export
get_nutrient_adequacy <- function(foodavail,
                                  nutrients_gdx = crio_nutrients_gdx(),
                                  mapping = "mappingCG6.xlsx",
                                  rni = rni_lookup,
                                  aquatic = aquatic_nutrient_per_kg,
                                  exclude = exclude_cmdty,
                                  aquatic_shares = NULL,
                                  aquatic_source = c("gdx", "placeholder"),
                                  aquatic_name = "ASF-Aquatic Food") {
    aquatic_source <- match.arg(aquatic_source)
    m_nut <- gamstransfer::Container$new(nutrients_gdx)
    get_records <- function(symbol) m_nut$getSymbols(symbol)[[1]]$records

    nutrient_per_kg_all <- bind_rows(
        get_records("Nutrients_per_kg_cty")    |> rename(region = CTY),
        get_records("Nutrients_per_kg_CG6")    |> rename(region = CG6),
        get_records("Nutrients_per_kg_DVDDVG") |> rename(region = DVDDVG),
        get_records("Nutrients_per_kg_WLD")    |> rename(region = WLD) |> mutate(region = "WLD")) |>
        mutate(across(c(region, Nutrients, cmdty), as.character))

    # Aquatic nutrient contents by species: GDX values (stored under older
    # codes) where available, placeholders for the rest.
    species <- unique(aquatic$cmdty)
    aquatic_gdx <- nutrient_per_kg_all |>
        filter(cmdty %in% aquatic_gdx_codes) |>
        mutate(cmdty = names(aquatic_gdx_codes)[match(cmdty, aquatic_gdx_codes)])
    if (aquatic_source == "placeholder") aquatic_gdx <- aquatic_gdx[0, ]
    aquatic_placeholder <- tidyr::crossing(aquatic, region = unique(nutrient_per_kg_all$region)) |>
        anti_join(aquatic_gdx, by = c("region", "cmdty", "Nutrients"))
    nutrient_per_kg_aquatic <- bind_rows(aquatic_gdx, aquatic_placeholder)

    nutrient_per_kg_full <- nutrient_per_kg_all |>
        filter(!cmdty %in% c(aquatic_gdx_codes, species))

    com_map_join <- GFSir::getMapping(type = "crops", file = mapping) |>
        filter(grepl("^c", j_c), grepl("-", name)) |>
        distinct(j_c, name) |>
        rename(cmdty = j_c) |>
        filter(name != aquatic_name)

    food_avail_kg <- foodavail |>
        filter(description %in% "Food availability (kg/person/yr)") |>
        mutate(description = "Food availability (kg/person/day)",
               value = value / 365) |>
        filter(grepl("-", name)) |>
        rename(kg_per_day = value)

    keys <- c("region", "yrs", "ssp", "gcm", "rcp", "co2", "id")

    # Non-aquatic commodities: one commodity code per name (after exclusions)
    nutrients_other <- food_avail_kg |>
        filter(name != aquatic_name) |>
        left_join(com_map_join, by = "name", relationship = "many-to-many") |>
        filter(!cmdty %in% exclude) |>
        left_join(nutrient_per_kg_full |> rename(nutrient_value_per_kg = value),
                  by = c("region", "cmdty"), relationship = "many-to-many") |>
        mutate(nutrient_value = kg_per_day * nutrient_value_per_kg)

    # Aquatic foods: split the aggregated row into species, then apply each
    # species' own nutrient content
    aquatic_avail <- food_avail_kg |>
        filter(name == aquatic_name) |>
        mutate(across(c(region, yrs, id), as.character))
    if (is.null(aquatic_shares)) {
        warning("`aquatic_shares` not supplied: aquatic food split equally over species. ",
                "Use get_aquatic_shares() for the species composition.", call. = FALSE)
        aquatic_avail <- tidyr::crossing(aquatic_avail,
                                         tibble::tibble(cmdty = species, share = 1 / length(species)))
    } else {
        aquatic_avail <- aquatic_avail |>
            inner_join(aquatic_shares |> mutate(across(c(region, yrs, id, cmdty), as.character)),
                       by = c("region", "yrs", "id"), relationship = "many-to-many")
    }
    nutrients_aquatic <- aquatic_avail |>
        mutate(kg_per_day = kg_per_day * share) |>
        left_join(nutrient_per_kg_aquatic |> rename(nutrient_value_per_kg = value),
                  by = c("region", "cmdty"), relationship = "many-to-many") |>
        mutate(nutrient_value = kg_per_day * nutrient_value_per_kg) |>
        select(-share)

    bind_rows(nutrients_other |> mutate(across(c(region, yrs, id), as.character)),
              nutrients_aquatic) |>
        filter(!is.na(Nutrients)) |>
        group_by(across(all_of(c(keys, "Nutrients")))) |>
        summarise(total_nutrient = sum(nutrient_value, na.rm = TRUE), .groups = "drop") |>
        left_join(rni, by = "Nutrients") |>
        mutate(adequacy_ratio = total_nutrient / RNI) |>
        add_scenario_cols()
}

#' Blue water use, with totals, shares and ratio to 2025
#'
#' Countries with total blue water below `min_volume` in the baseline in 2025
#' are dropped. `ratio2025` is each value over its own 2025 value.
#'
#' @inheritParams get_hunger
#' @param baseline_id Baseline scenario id.
#' @param min_volume Minimum 2025 baseline total (cubic km) to keep a country.
#'
#' @return Blue water data (cubic km).
#' @export
get_water <- function(files,
                      mapping = "mappingCG6.xlsx",
                      baseline_id = crio_baseline_id,
                      min_volume = 1e-2) {
    water <- read_scenarios(files, GFSir::group3, indicator = "bluewater", mapping = mapping) |>
        filter(region != "GRL")

    total_rows <- water |>
        filter(name %in% food_groups) |>
        group_by(region, yrs, ssp, gcm, rcp, co2, id) |>
        summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
        mutate(description = "Blue water or water from irrigation (cubic km)",
               name = "Total")

    small_cty <- total_rows |>
        filter(id == baseline_id, yrs == 2025, value < min_volume) |>
        pull(region)

    bind_rows(water, total_rows) |>
        filter(!region %in% small_cty) |>
        group_by(region, yrs, ssp, gcm, rcp, co2, id) |>
        mutate(share = value / value[name == "Total"]) |>
        ungroup() |>
        group_by(region, ssp, gcm, name, rcp, co2, id) |>
        mutate(ratio2025 = {
            base_val <- value[yrs == 2025]
            if (length(base_val) == 0) NA_real_ else value / base_val[1]
        }) |>
        ungroup() |>
        add_scenario_cols()
}

#' Build all RIO indicator datasets
#'
#' @param files Scenario GDX files (see [list_scenarios()]).
#' @param nutrients_gdx Path to `Nutrients_per_kg.gdx`. Defaults to the copy shipped
#'   with CRIO (see [crio_nutrients_gdx()]).
#' @param faostat_csv Path to the FAOSTAT Food Security csv (for ADER).
#' @param sets_xlsx Path to IMPACT `Sets.xlsx` (for ADER).
#' @param mapping GFSir mapping file name.
#' @param baseline_id Baseline scenario id; its GDX supplies `MinKCAL`.
#' @param drop Regions removed from every dataset (see [drop_regions()]).
#'   Default `"GRL"`; `NULL` keeps everything.
#'
#' @return A named list: `hunger`, `fruits_and_vegetables`, `calories`,
#'   `fats`, `sugar`, `MDER`, `ADER`, `RNI`, `WATER`, `minkcal`.
#' @export
load_crio_data <- function(files,
                           nutrients_gdx = crio_nutrients_gdx(),
                           faostat_csv,
                           sets_xlsx,
                           mapping = "mappingCG6.xlsx",
                           baseline_id = crio_baseline_id,
                           drop = "GRL") {
    baseline_gdx <- files[scenario_id(files) == baseline_id]
    if (length(baseline_gdx) != 1) stop("Baseline '", baseline_id, "' not found in files")

    foodavail <- get_foodavail(files, mapping)
    calories  <- get_calories(files, mapping)
    minkcal   <- get_minkcal(baseline_gdx)

    fulldata <- list(
        hunger                = get_hunger(files, mapping),
        fruits_and_vegetables = get_frtveg(foodavail),
        calories              = calories,
        fats                  = get_fat_share(calories),
        sugar                 = get_sugar_share(calories),
        MDER                  = get_mder(calories, minkcal),
        ADER                  = get_ader(calories, faostat_csv, sets_xlsx) |>
            add_regional_ader(get_population(files), mapping),
        RNI                   = get_nutrient_adequacy(foodavail, nutrients_gdx, mapping,
                                                      aquatic_shares = get_aquatic_shares(files, mapping)),
        WATER                 = get_water(files, mapping, baseline_id),
        minkcal               = minkcal
    )

    drop_regions(fulldata, drop)
}
