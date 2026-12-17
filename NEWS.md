# CRIO 2.0.0

* First tagged release. It bundles the changes listed under 1.1.1, 1.1.2 and 1.1.3 below,
  which were not released separately.
* The major version marks changes that affect existing results or code:
  * nutrient adequacy ratios are lower, because aquatic foods are no longer counted about
    nine times (1.1.1); RNI data and nutrient plots need to be regenerated;
  * `row_countries` is now a function, `row_countries()` (1.1.1);
  * `get_hunger()` drops countries without hunger results and `load_crio_data()` drops
    `GRL` by default (1.1.1);
  * regional aggregates are now scored on `CALORIES-ADER` (1.1.2).

# CRIO 1.1.3

* Alternative figures that show, of the B4T runs, only the one with B4T in all six CG
  regions, labelled "B4T in only CG6" (in case the runs with B4T in one region are not
  used). `crio_plot_all(b4t_only_cg6 = TRUE)` makes them for the figure types that carry
  B4T runs (`trajectories`, `trajectories_countries`, `quantities`, `overview`,
  `b4t_heatmap`, and the gap-closed bars of `b4t_gap`) and writes them to folders with
  the suffix `_cg6` (`trajectories_cg6`, ...), next to the standard figures, which are
  unchanged. `maps`, `pct_hits`, `rules` and the B4T gap maps are not repeated: they have
  no B4T run or already show one run.
* New options behind it: `plot_target_trajectories(b4t_show = "cg6")`,
  `plot_gap_overview(b4t_show = "cg6")`, and `b4t_runs` in `plot_b4t_heatmap()` and
  `plot_b4t_gap_closed()`. With one run, `plot_b4t_gap_closed()` draws one bar per region
  in a single panel with the value on each bar. Defaults reproduce the earlier figures.
* Trajectories with `b4t_show = "cg6"`: the single B4T line is magenta, its legend key has
  no title and sits on the same row as the pathway bands, before them.

# CRIO 1.1.2

* Band targets: a spec can now have `direction = "band"`, where `threshold` /
  `threshold_col` is the floor and the new `upper` is a fixed ceiling; the target is met
  from the floor to the ceiling, both ends included. `gap` is the shortfall below the
  floor or the excess above the ceiling. Supported in `build_pathway_analysis()`,
  `build_b4t_comparison()`, `plot_indicator_maps()`, `plot_b4t_gap_maps()`,
  `plot_b4t_heatmap()`, `plot_target_trajectories()` (two dashed lines),
  `plot_gap_overview()` and `crio_plot_all()` (new `upper` argument where a target is
  passed). A band is coloured like an "above" target (brown low, green high). "below" and "above" targets are unchanged.
* Indicator maps: on the value panels (A, B) of a fixed target the target is now marked on
  the legend ("5% (target)"), the legend ticks are dark so they show on the white part of
  the scale, and a subtitle says that white is the target. For a band target A and B show
  the signed distance from the band (white = inside the band, brown = below the floor,
  green = above the ceiling), because the floor differs by country.
* B4T gap maps: panel D (share of gap closed) diverges at 0 when a gap widens in some
  region (capped at +/-100%), instead of running a single green scale through negatives.
* New indicator `CALORIES-BAND`: calories at or above each country's energy requirement
  and at or below a ceiling. `indicator_specs()` has two new arguments:
  `calorie_ceiling` (default 2500 kcal per person per day) and `calorie_floor`
  (`"ADER"`, default, or `"MDER"`). `CALORIES-MDER`, `CALORIES-2400` and `CALORIES-ADER` are kept.
* Regional ADER: new `add_regional_ader()` fills the ADER of regional aggregates (CG
  regions, `WLD`, ...) with the population-weighted average of their countries' ADERs;
  new `get_population()` reads `PopX0` (that symbol only) from the scenario GDXs.
  `load_crio_data()` applies it. For data loaded with an earlier version:
  `fulldata$ADER <- add_regional_ader(fulldata$ADER, get_population(files))`. Regions
  are now scored on `CALORIES-ADER` and `CALORIES-BAND` (with the ADER floor); with
  `calorie_floor = "MDER"` they still have no floor.
* The band floor is capped at the ceiling: ADER is above 2,500 kcal for a few countries,
  observed (e.g. CYP) or after `get_ader()` extends it by trend to 2050 (e.g. SAU, TUR).
  `CALORIES-ADER` keeps the uncapped values.

# CRIO 1.1.1

* Nutrient contents ship with the package: `Nutrients_per_kg.gdx` is in `inst/extdata`
  (a copy of the Hunger model / HuNuIMPACT file) and `nutrients_gdx` defaults to it via the
  new `crio_nutrients_gdx()`. `load_crio_data()` and `get_nutrient_adequacy()` no longer
  need a path to an outside folder; passing `nutrients_gdx` still overrides it.
* Nutrient adequacy: aquatic foods were counted about nine times. `get_foodavail()` returns
  one aggregated `"ASF-Aquatic Food"` row, which `get_nutrient_adequacy()` joined back to nine
  aquatic commodity codes by name, multiplying the species total by each species' nutrient
  content and summing. Aquatic foods are now kept by species: the new `get_aquatic_shares()`
  reads the species composition from the scenario GDX and `get_nutrient_adequacy()` (new
  `aquatic_shares` argument, supplied by `load_crio_data()`) applies each species' own
  nutrient content. All nutrient adequacy ratios fall; RNI data and nutrient plots need to
  be regenerated.
* Known gap: `c-shrimp`, `c-Salmon` and `c-Tuna` have prices but no demand or food
  availability in IMPACT results, so only six aquatic commodities enter nutrient
  calculations.
* Aquatic nutrient contents now come from `Nutrients_per_kg.gdx`, which holds
  country-specific values for the six aquatic groups with food availability under older
  codes (`aquatic_gdx_codes`). `aquatic_nutrient_per_kg` placeholders remain only as a
  fallback (`aquatic_source = "placeholder"` restores them for all species).
* Scenario files with a model-linkage prefix (e.g. `GLB_SSP3-MRI-370-379.gdx` for
  GLOBE-linked runs) are read. The prefix is dropped from `id` and `ssp`, so pathways,
  the baseline and B4T comparisons work as for unprefixed runs.
* New `drop_regions()` removes countries from all loaded datasets. `load_crio_data()`
  drops `GRL` from every dataset by default (`drop = "GRL"`).
* Hunger: countries without hunger results (0 in every year and scenario, e.g. CHM, USA)
  are dropped by `get_hunger()` (new `drop_no_hunger()`), so they show as no data
  instead of as meeting the target.
* Indicator maps (panels C and D) and B4T gap maps (panels A and B) have the target in
  words as subtitle (e.g. "Target: less than 5% of the population at risk of hunger",
  from the new `target_label` of `indicator_specs()`), and both have a footnote "Data for
  ROW is not shown.".
* B4T gap maps grey out rest-of-world countries, like the indicator maps.
* The rest-of-world mask on maps is derived from the mapping file: `row_countries()` is now
  a function returning the countries outside the six CG regions, replacing the hard-coded
  `row_countries` vector.

# CRIO 1.1.0

* Scenarios are no longer tied to the RIO RCP 7.0 set:
  * `pathway` is named from SSP x RCP via `default_pathways` (SSP1-2.6 = "Green world");
    unlisted combinations get `"SSPx-RCPy"`. Band colours are assigned automatically.
  * `warming` is `"Lower emission"` for RCP 2.6 runs (`lower_emission_rcps`).
  * `list_scenarios()` picks up SSP1-5.
  * New `select_scenarios()` and `relabel_scenarios()` work on loaded data.
* B4T runs are compared with their own climate counterpart (`climate_counterpart()`:
  same SSP, GCM, RCP) instead of a single baseline; `build_b4t_comparison()` drops its
  `baseline_id` argument and returns `base_id`. B4T plots show the B4T runs of
  `baseline_id`.

# CRIO 1.0.0

# CRIO 0.1.0

* First version, converted from the RIO report scripts `v3_risk_analysis_RIO.R` and `v3_gap-RIO.R`.
* Single and dynamic threshold versions of the pathway analysis and maps merged into
  `build_pathway_analysis()` and `plot_indicator_maps()` (use `threshold` or `threshold_col`).
* Hard-coded input paths are now function arguments.
* RDS exports are named after the `load_crio_data()` list elements (e.g. `hunger.rds`
  instead of `hngr.rds`).
* New `crio_plot_all()`: makes every figure type for chosen indicators, regions and countries
  in one call, with per-figure-type switches, subfolders and error-tolerant looping.
* New `CALORIES-MDER` indicator spec (total calories vs each country's minimum requirement).
* Plot functions add `.png` to `outfile` when it has no extension.
