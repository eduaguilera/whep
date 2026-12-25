#' Create GRAFS plot dataset.
#'
#' @description
#' Combines land input data and N flows from crops, livestock, imports, and
#' exports to generate a dataset of nitrogen (MgN) by province and year, ready
#' to feed the GRAFS plot package offered by Alfredo Rodriguez.
#'
#' @param method_crop_allocation Allocation of processed crop flows.
#'   `processing_origin` uses the same province-year parent crop and irrigation
#'   support as the flow builder, preserving field-residue crop origins and
#'   any known irrigation regime. Positive flows without support abort.
#'   `pooled_equal` explicitly selects legacy pooled national parent shares and
#'   assumed equal irrigation shares where local support is missing. Neither
#'   method estimates observed industrial plant locations.
#' @param example If `TRUE`, return a small example output without downloading
#'   remote data. Default is `FALSE`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, `align`, and
#' `arrowColor`, and `method_crop_allocation`. Each `label` is a GRAFS template token (e.g. `{ARAiN}`) and
#' `data` holds its value as a character string.
#'
#' @export
#'
#' @examples
#' create_grafs_plot_df(example = TRUE)
create_grafs_plot_df <- function(
  example = FALSE,
  method_crop_allocation = c("processing_origin", "pooled_equal")
) {
  method_crop_allocation <- rlang::arg_match(method_crop_allocation)
  if (example) {
    return(
      .example_create_grafs_plot_df() |>
        dplyr::mutate(method_crop_allocation = method_crop_allocation)
    )
  }

  bundle <- .combine_prov_nat_destiny(return_support = TRUE)
  prov_destiny_df <- bundle$flows
  n_balance <- whep_read_file("n_balance_ygpit_all")

  df_land <- .create_land_df(
    prov_destiny_df,
    bundle$processing_support,
    method_crop_allocation
  )
  df_flow <- .create_n_flow_df(prov_destiny_df)
  df_import <- .create_n_import_df(prov_destiny_df)
  df_lu <- .create_livestock_lu_df()
  df_population <- .create_population_df()
  df_n_input <- .create_n_input_df(n_balance, prov_destiny_df)
  df_land_surplus <- .create_land_surplus_df(prov_destiny_df)
  df_livestock <- .create_livestock_df(prov_destiny_df)
  df_lv_r_m <- .create_feed_df(prov_destiny_df)
  df_crop_losses <- .create_crop_losses_df(prov_destiny_df)
  df_processing_losses <- .create_processing_losses_df(prov_destiny_df)
  df_animal_losses <- .create_animal_losses_df(prov_destiny_df)
  df_livestock_export <- .create_livestock_export_df(prov_destiny_df)
  df_milk <- .create_milk_df(prov_destiny_df)
  df_livestock_total <- .create_livestock_total_df(prov_destiny_df)
  df_livestock_inedible <- .create_livestock_inedible_df(prov_destiny_df)

  df_crplndtot <- .create_cropland_total_df(
    df_flow,
    df_processing_losses
  )

  df_all_flows <- dplyr::bind_rows(
    df_flow,
    df_import,
    df_livestock,
    df_milk,
    df_livestock_export,
    df_lv_r_m,
    df_crop_losses,
    df_processing_losses,
    df_animal_losses,
    df_livestock_inedible
  )
  df_livestock_surplus <- .create_livestock_surplus_df(df_all_flows)
  df_wastewater_surplus <- .create_wastewater_surplus_df(
    df_all_flows,
    prov_destiny_df
  )

  df_combined <- .combine_and_finalize_df(
    crop_livestock_flows = df_flow,
    df_livestock = dplyr::bind_rows(df_livestock, df_milk, df_livestock_export),
    df_lv_r_m = df_lv_r_m,
    df_crop_losses = df_crop_losses,
    df_processing_losses = df_processing_losses,
    df_animal_losses = df_animal_losses,
    df_livestock_total = df_livestock_total,
    df_livestock_surplus = df_livestock_surplus,
    df_land_surplus = df_land_surplus,
    df_livestock_inedible = df_livestock_inedible
  )

  .assemble_grafs_df(list(
    df_land = df_land,
    df_combined = df_combined,
    df_import = df_import,
    df_lu = df_lu,
    df_n_input = df_n_input,
    df_population = df_population,
    df_crplndtot = df_crplndtot,
    df_wastewater_surplus = df_wastewater_surplus
  )) |>
    dplyr::mutate(method_crop_allocation = method_crop_allocation)
}

# Private helpers --------------------------------------------------------------

.select_flow_cols <- function(flow_df) {
  dplyr::select(flow_df, province, year, label, data, align)
}


# The provincial/national N flow builders on main return snake_case output
# columns, while the GRAFS helpers and the raw pins they read (n_balance,
# livestock_prod_ygps, ...) work in the pins' native PascalCase. Rename the
# flow output back to PascalCase so every helper sees one consistent schema.
.rename_destiny_pascal <- function(destiny_df) {
  destiny_df |>
    dplyr::rename(
      Province_name = province_name,
      Year = year,
      Item = item,
      Irrig_cat = irrig_cat,
      Box = box,
      Origin = origin,
      Destiny = destiny,
      MgN = mg_n
    )
}

.combine_prov_nat_destiny <- function(return_support = FALSE) {
  if (return_support) {
    return(.grafs_destiny_bundle())
  }
  prov_destiny_df <- create_n_prov_destiny() |>
    .rename_destiny_pascal()

  nat_destiny_df <- create_n_nat_destiny() |>
    .rename_destiny_pascal() |>
    dplyr::mutate(Province_name = "Spain")

  prov_destiny_df |>
    dplyr::filter(Province_name != "Spain") |>
    dplyr::bind_rows(nat_destiny_df)
}

.create_cropland_total_df <- function(
  df_flow,
  df_processing_losses
) {
  cropland_labels <- c(
    "{CROP_EXPORT}",
    "{CROPS_TO_POP}",
    "{CROPS_TO_LIVESTOCK}",
    "{CROPS_TO_AQUACULTURE}",
    "{CRP_PROCLOSS}"
  )

  # Processing losses leave the cropland system just like exports, food and
  # feed do, so the cropland throughput total must count them too -- df_flow
  # alone does not carry {CRP_PROCLOSS}. {CRP_PROCLOSS} itself already
  # includes the population_food_inedible remainder
  # (.create_processing_losses_df()), so {CROPS_TO_POP}'s edible-only basis
  # does not understate this total.
  df_totals <- dplyr::bind_rows(df_flow, df_processing_losses) |>
    dplyr::filter(label %in% cropland_labels) |>
    dplyr::mutate(data = suppressWarnings(as.numeric(data))) |>
    dplyr::select(province, year, data)

  df_prov <- df_totals |>
    dplyr::filter(province != "Spain") |>
    dplyr::group_by(province, year) |>
    dplyr::summarise(data = sum(data, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(label = "{CRPLNDTOTN}", align = "R")

  df_spain <- df_totals |>
    dplyr::filter(province == "Spain") |>
    dplyr::group_by(year) |>
    dplyr::summarise(data = sum(data, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(province = "Spain", label = "{CRPLNDTOTN}", align = "R")

  dplyr::bind_rows(df_prov, df_spain)
}

.assemble_grafs_df <- function(components) {
  df_final <- components |>
    purrr::map(\(df) dplyr::mutate(df, data = as.character(data))) |>
    dplyr::bind_rows() |>
    dplyr::arrange(province, year, label) |>
    dplyr::filter(!is.na(province) & !is.na(year)) |>
    dplyr::mutate(arrowColor = "") |>
    dplyr::select(province, year, label, data, align, arrowColor)

  df_final |>
    .rescale_grafs_labels() |>
    .add_spain_totals() |>
    .collapse_grafs_labels()
}

.rescale_grafs_labels <- function(df_final) {
  n_labels <- c(
    "{IMANOT}",
    "{IMANOTR}",
    "{IMANOTM}",
    "{IMPHUMANMEAT}",
    "{IMPHUMANEGGS}",
    "{IMPHUMFISH}",
    "{IMPHUMMILK}",
    "{IMPORT_ANIMALCR}",
    "{IMPORT_ANIMALCR_RUM}",
    "{IMPORT_ANIMALCR_MONOG}",
    "{CROP_POPIMPORT}",
    "{IMPHMANA}",
    "{CROP_EXPORT}",
    "{CROPS_TO_POP}",
    "{CROPS_TO_LIVESTOCK}",
    "{CROPS_TO_AQUACULTURE}",
    "{LIVESTOCK_TO_HUMAN}",
    "{GRASS_TO_LIVESTOCK}",
    "{GRASS_TO_AQUACULTURE}",
    "{RCRTOLVSTCK_R}",
    "{MCRTOLVSTCK_M}",
    "{CRP_OTHUSES}",
    "{AN_LS}",
    "{AN_OTH}",
    "{AN_LS_OTH}",
    "{LV_EDBL}",
    "{LVSTCK_NOEDIBLE}",
    "{LVSTCK_INEDIBLE}",
    "{LVST_MILK}",
    "{LIVESTOCK_EXPORTED}",
    "{LVSTCKTOTN}",
    "{OXDEPCROPS}",
    "{FIXCR}",
    "{LIVESTOCK_TO_CROPS}",
    "{LIVESTOCK_TO_GRASS}",
    "{OXDEPGRASS}",
    "{SYF_GRASS}",
    "{SYNTHF_TOTAL}",
    "{SYNTHF}",
    "{FIXGR}",
    "{FIX_DEP_GRASS}",
    "{FIX_DEP_CR}",
    "{CROP_SURPLUS}",
    "{GRASS_SURPLUS}",
    "{LIVGASLOSS}",
    "{WASTEWATER}",
    "{ORGOT}",
    "{CRP_PROCLOSS}",
    "{CRPLNDTOTN}",
    "{GREHN}",
    "{FORN}",
    "{PERiN}",
    "{PERrN}",
    "{HORiN}",
    "{HORrN}",
    "{NPEiN}",
    "{NPErN}",
    "{ARAiN}",
    "{ARArN}"
  )

  # Coerce only the N-value labels; text tokens such as {PROVINCE_NAME} must
  # keep their original string (as.numeric() would turn them into NA).
  df_final |>
    dplyr::mutate(
      data = dplyr::if_else(
        label %in% n_labels,
        as.character(suppressWarnings(as.numeric(data)) / 1000),
        data
      )
    )
}

.add_spain_totals <- function(df_final) {
  missing_labels <- c(
    "{FORha}",
    "{FORMha}",
    "{FORN}",
    "{HAGRASS}",
    "{HACULT}",
    "{GREHMha}",
    "{POPULATIONM}",
    "{PERiMha}",
    "{PERrMha}",
    "{NPEiMha}",
    "{NPErMha}",
    "{RUMIANTSMLU}",
    "{MONOGMLU}",
    "{GRASSMha}",
    "{HORiN}",
    "{HORrN}",
    "{ARAiN}",
    "{ARArN}",
    "{KM2_PROVINCE}",
    "{AN_LS}",
    "{AN_OTH}",
    "{AN_LS_OTH}"
  )

  df_missing_spain <- df_final |>
    dplyr::filter(province != "Spain") |>
    dplyr::filter(label %in% missing_labels) |>
    dplyr::mutate(data = as.numeric(data)) |>
    dplyr::group_by(year, label) |>
    dplyr::summarise(data = sum(data, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      province = "Spain",
      align = "R",
      data = as.character(data)
    )

  dplyr::bind_rows(df_final, df_missing_spain)
}

.collapse_grafs_labels <- function(df_final) {
  non_additive_labels <- c(
    "{YEAR}",
    "{PROVINCE_NAME}",
    "{WIDTH_MAX}",
    "{FORha}",
    "{FORMha}",
    "{HAGRASS}",
    "{HACULT}",
    "{GREHha}",
    "{GREHMha}",
    "{PERiha}",
    "{PERrha}",
    "{HORiha}",
    "{HORrha}",
    "{NPEiha}",
    "{NPErha}",
    "{ARAiha}",
    "{ARArha}",
    "{PERiMha}",
    "{PERrMha}",
    "{HORiMha}",
    "{HORrMha}",
    "{NPEiMha}",
    "{NPErMha}",
    "{ARAiMha}",
    "{ARArMha}",
    "{RUMIANTSLU}",
    "{RUMIANTSMLU}",
    "{MONOGLU}",
    "{MONOGMLU}",
    "{POPULATIONM}",
    "{KM2_PROVINCE}"
  )

  # `label` is a grouping key, so reduce it to a scalar with dplyr::first()
  # before testing membership; using the bare (group-length) vector inside
  # summarise() makes case_when() return >1 value for any multi-row group.
  df_final |>
    dplyr::mutate(data_num = suppressWarnings(as.numeric(data))) |>
    dplyr::group_by(province, year, label) |>
    dplyr::summarise(
      data = dplyr::case_when(
        dplyr::first(label) %in% non_additive_labels & any(!is.na(data_num)) ~
          as.character(dplyr::first(data_num[!is.na(data_num)])),
        dplyr::first(label) %in% non_additive_labels ~ dplyr::first(data),
        all(is.na(data_num)) ~ dplyr::first(data),
        TRUE ~ as.character(sum(data_num, na.rm = TRUE))
      ),
      align = dplyr::first(align),
      arrowColor = "",
      .groups = "drop"
    )
}

#' Create nitrogen import dataset by province.
#'
#' @description
#' Generates a dataset of nitrogen flows (MgN) by province and year, including
#' N soil inputs, production data, and imports.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_n_import_df <- function(prov_destiny_df = NULL) {
  if (is.null(prov_destiny_df)) {
    prov_destiny_df <- .combine_prov_nat_destiny()
  }

  item_box_lookup <- whep_read_file("codes_coefs_items_full") |>
    dplyr::select(item, group) |>
    dplyr::filter(!is.na(item), !is.na(group)) |>
    dplyr::distinct() |>
    dplyr::group_by(item) |>
    dplyr::summarise(group = dplyr::first(group), .groups = "drop")

  df_n_flows <- prov_destiny_df |>
    .classify_import_flows(item_box_lookup) |>
    .append_import_aggregates() |>
    dplyr::mutate(
      province = Province_name,
      year = Year,
      align = "L"
    ) |>
    dplyr::select(province, year, label, data, align)

  right_labels <- c(
    "{CROP_POPIMPORT}",
    "{IMPORT_ANIMALCR_RUM}",
    "{IMPORT_ANIMALCR_MONOG}",
    "{IMPORT_ANIMALCR}",
    "{IMANOTR}",
    "{IMANOTM}",
    "{IMANOT}",
    "{ORGOT}"
  )

  dplyr::bind_rows(
    df_n_flows,
    .import_animal_products(prov_destiny_df),
    .import_crop_popimport(prov_destiny_df)
  ) |>
    tidyr::complete(
      province,
      year,
      label,
      fill = list(data = 0, align = "L")
    ) |>
    dplyr::mutate(
      align = dplyr::case_when(
        label %in% right_labels ~ "R",
        TRUE ~ "L"
      )
    )
}

# Classify each raw import/soil-input flow into its GRAFS label, then aggregate
# to one N value per province, year and label.
.classify_import_flows <- function(prov_destiny_df, item_box_lookup) {
  prov_destiny_df |>
    dplyr::left_join(item_box_lookup, by = c("Item" = "item")) |>
    dplyr::mutate(
      Box_filled = dplyr::case_when(
        Item %in% c("Holm oak", "Average wood") ~ "semi_natural_agroecosystems",
        Item == "Fallow" ~ "Cropland",
        group %in% c("Crop products", "Primary crops", "crop residue") ~
          "Cropland",
        group %in% c("Livestock products", "Livestock") ~ "Livestock",
        group %in% c("Agro-industry", "Fish") ~ group,
        !is.na(Box) ~ Box,
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::mutate(
      label = dplyr::case_when(
        Box_filled == "Agro-industry" &
          Origin == "Outside" &
          Destiny == "livestock_rum" ~
          "{IMANOTR}",
        Box_filled == "Agro-industry" &
          Origin == "Outside" &
          Destiny == "livestock_mono" ~
          "{IMANOTM}",
        Item %in%
          c(
            "Milk - Excluding Butter",
            "Milk, lactation",
            "Whey",
            "Butter, Ghee"
          ) &
          Origin == "Outside" &
          Destiny %in% c("population_food", "population_other_uses") ~
          "{IMPHUMMILK}",
        Item %in%
          c(
            "Bovine Meat",
            "Mutton & Goat Meat",
            "Pigmeat",
            "Poultry Meat",
            "Meat, Other",
            "Offals, Edible"
          ) &
          Origin == "Outside" &
          Destiny %in% c("population_food", "population_other_uses") ~
          "{IMPHUMANMEAT}",
        Item == "Eggs" &
          Origin == "Outside" &
          Destiny %in% c("population_food", "population_other_uses") ~
          "{IMPHUMANEGGS}",
        Box_filled == "Fish" &
          Origin == "Outside" &
          Destiny %in% c("population_food", "population_other_uses") ~
          "{IMPHUMFISH}",
        Box_filled != "Agro-industry" &
          Origin == "Outside" &
          Destiny == "livestock_rum" ~
          "{IMPORT_ANIMALCR_RUM}",
        Box_filled != "Agro-industry" &
          Origin == "Outside" &
          Destiny == "livestock_mono" ~
          "{IMPORT_ANIMALCR_MONOG}",
        Origin == "Livestock" &
          Destiny == "Cropland" ~
          "{LIVESTOCK_TO_CROPS}",
        Origin == "Livestock" &
          Destiny == "semi_natural_agroecosystems" ~
          "{LIVESTOCK_TO_GRASS}",
        Origin == "Deposition" &
          Destiny == "Cropland" ~
          "{OXDEPCROPS}",
        Origin == "Fixation" &
          Destiny == "Cropland" ~
          "{FIXCR}",
        Origin == "Synthetic" &
          Destiny == "Cropland" ~
          "{SYNTHF}",
        Origin == "Deposition" &
          Destiny == "semi_natural_agroecosystems" ~
          "{OXDEPGRASS}",
        Origin == "Fixation" &
          Destiny == "semi_natural_agroecosystems" ~
          "{FIXGR}",
        Origin == "Synthetic" &
          Destiny == "semi_natural_agroecosystems" ~
          "{SYF_GRASS}",
        Origin == "People" & Destiny == "Cropland" ~ "{ORGOT}",
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::filter(!is.na(label)) |>
    dplyr::group_by(Province_name, Year, label) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop")
}

# Bind the classified flows with the derived roll-up labels (combined
# fixation+deposition, total animal-crop imports, total synthetic, total
# non-food agro-industry imports).
.append_import_aggregates <- function(df_n_flows) {
  df_synth_total <- df_n_flows |>
    dplyr::filter(label == "{SYNTHF}") |>
    dplyr::mutate(label = "{SYNTHF_TOTAL}")

  dplyr::bind_rows(
    df_n_flows,
    .sum_import_labels(
      df_n_flows,
      c("{OXDEPCROPS}", "{FIXCR}"),
      "{FIX_DEP_CR}"
    ),
    .sum_import_labels(
      df_n_flows,
      c("{OXDEPGRASS}", "{FIXGR}"),
      "{FIX_DEP_GRASS}"
    ),
    .sum_import_labels(
      df_n_flows,
      c("{IMPORT_ANIMALCR_RUM}", "{IMPORT_ANIMALCR_MONOG}"),
      "{IMPORT_ANIMALCR}"
    ),
    df_synth_total,
    .sum_import_labels(df_n_flows, c("{IMANOTR}", "{IMANOTM}"), "{IMANOT}")
  )
}

.sum_import_labels <- function(df_n_flows, from, to) {
  df_n_flows |>
    dplyr::filter(label %in% from) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(data = sum(data), .groups = "drop") |>
    dplyr::mutate(label = to)
}

# Imported animal and fish products consumed by the population ({IMPHMANA}).
.import_animal_products <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Origin == "Outside",
      Destiny %in% c("population_food", "population_other_uses"),
      Box %in% c("Livestock", "Fish")
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      label = "{IMPHMANA}",
      province = Province_name,
      year = Year,
      align = "L"
    ) |>
    dplyr::select(province, year, label, data, align)
}

# Imported cropland products consumed by the population ({CROP_POPIMPORT}).
.import_crop_popimport <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Box == "Cropland",
      Origin == "Outside",
      Destiny %in% c("population_food", "population_other_uses")
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      label = "{CROP_POPIMPORT}",
      province = Province_name,
      year = Year,
      align = "R"
    ) |>
    dplyr::select(province, year, label, data, align)
}

#' Create livestock units (LU) dataset.
#'
#' @description
#' Calculates livestock units (LU) by province and year for ruminants and
#' monogastric animals, converting stock numbers into standardised LU values.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_lu_df <- function() {
  livestock_lu <- whep_read_file("livestock_prod_ygps")
  lu_lookup <- whep_read_file("livestock_units")

  livestock_lu |>
    dplyr::select(
      Province_name,
      Year,
      Livestock_cat,
      Stock_Number
    ) |>
    dplyr::distinct() |>
    dplyr::left_join(
      lu_lookup,
      by = "Livestock_cat"
    ) |>
    dplyr::filter(!is.na(LU_head), system %in% c("ruminant", "monogastric")) |>
    dplyr::mutate(
      LU = Stock_Number * LU_head
    ) |>
    dplyr::group_by(Province_name, Year, system) |>
    dplyr::summarise(LU = sum(LU, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      system = factor(system, levels = c("ruminant", "monogastric"))
    ) |>
    tidyr::pivot_wider(
      names_from = system,
      values_from = LU,
      values_fill = 0,
      names_expand = TRUE
    ) |>
    dplyr::mutate(
      `{RUMIANTSLU}` = ruminant,
      `{RUMIANTSMLU}` = ruminant / 1e6,
      `{MONOGLU}` = monogastric,
      `{MONOGMLU}` = monogastric / 1e6
    ) |>
    dplyr::select(
      province = Province_name,
      year = Year,
      `{RUMIANTSLU}`,
      `{RUMIANTSMLU}`,
      `{MONOGLU}`,
      `{MONOGMLU}`
    ) |>
    tidyr::pivot_longer(
      cols = -c(province, year),
      names_to = "label",
      values_to = "data"
    ) |>
    dplyr::mutate(align = "R")
}

#' Create land dataset by province.
#'
#' @description
#' Generates a dataset of land use by province and year for cropland (permanent
#' and non-permanent), horticulture, and forest area, both as N and area (ha),
#' separated into irrigated and rainfed.
#'
#' @param prov_destiny_df A tibble of N flows with columns `Origin`, `Item`,
#'   `Irrig_cat`, `Province_name`, `Year`, and `MgN`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_land_df <- function(
  prov_destiny_df,
  processing_support = NULL,
  method_crop_allocation = "pooled_equal"
) {
  n_balance <- whep_read_file("n_balance_ygpit_all")
  # From version 20261104T143510Z-c3862 the pin types chicory roots (FADN
  # 10690) and "Oilcrops, other" (castor, jojoba, melonseed, other oil seeds
  # n.e.c.; FADN 10608) as non_permanent: FADN RI/CC 1680 v1.3, March 2015,
  # Table I p.53 lists both under industrial crops, and p.57 excludes
  # industrial plants from permanent crops even if botanically perennial.
  # This is a reporting category, not a botanical life-cycle claim. Without a
  # type, "Oilcrops, other" reads as a processed item and aborts the
  # processing-origin allocation (#1619, #1620).
  # https://fadn.pl/wp-content/uploads/2012/12/
  # RICC-1680-v1.3-accounting-year-2014.pdf
  crop_lookup <- whep_read_file("grafs_crop_categories")

  permanent_biomass <- .biomass_of_type(crop_lookup, "permanent")
  horticulture_biomass <- .biomass_of_type(crop_lookup, "horticulture")
  non_permanent_biomass <- .biomass_of_type(crop_lookup, "non_permanent")

  forest_land <- c("Forest_low", "Forest_high", "Dehesa")

  df_area <- n_balance |>
    dplyr::filter(LandUse %in% c("Cropland", forest_land)) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      FORha = .sum_land_area(
        Area_ygpit_ha,
        LandUse %in% forest_land
      ),
      FORMha = FORha / 1e6,
      FORN = .sum_land_n(
        Prod_MgN,
        UsedResidue_MgN,
        GrazedWeeds_MgN,
        LandUse %in% forest_land
      ),
      PERiha = .sum_land_area(
        Area_ygpit_ha,
        .is_crop(
          LandUse,
          Name_biomass,
          permanent_biomass,
          Irrig_cat,
          "Irrigated"
        )
      ),
      PERrha = .sum_land_area(
        Area_ygpit_ha,
        .is_crop(LandUse, Name_biomass, permanent_biomass, Irrig_cat, "Rainfed")
      ),
      PERiMha = PERiha / 1e6,
      PERrMha = PERrha / 1e6,
      HORiha = .sum_land_area(
        Area_ygpit_ha,
        .is_crop(
          LandUse,
          Name_biomass,
          horticulture_biomass,
          Irrig_cat,
          "Irrigated"
        )
      ),
      HORrha = .sum_land_area(
        Area_ygpit_ha,
        .is_crop(
          LandUse,
          Name_biomass,
          horticulture_biomass,
          Irrig_cat,
          "Rainfed"
        )
      ),
      HORiMha = HORiha / 1e6,
      HORrMha = HORrha / 1e6,
      HORiN = .sum_land_n(
        Prod_MgN,
        UsedResidue_MgN,
        GrazedWeeds_MgN,
        .is_crop(
          LandUse,
          Name_biomass,
          horticulture_biomass,
          Irrig_cat,
          "Irrigated"
        )
      ),
      HORrN = .sum_land_n(
        Prod_MgN,
        UsedResidue_MgN,
        GrazedWeeds_MgN,
        .is_crop(
          LandUse,
          Name_biomass,
          horticulture_biomass,
          Irrig_cat,
          "Rainfed"
        )
      ),
      NPEiha = .sum_land_area(
        Area_ygpit_ha,
        .is_crop(
          LandUse,
          Name_biomass,
          non_permanent_biomass,
          Irrig_cat,
          "Irrigated"
        )
      ),
      NPErha = .sum_land_area(
        Area_ygpit_ha,
        .is_crop(
          LandUse,
          Name_biomass,
          non_permanent_biomass,
          Irrig_cat,
          "Rainfed"
        )
      ),
      NPEiMha = NPEiha / 1e6,
      NPErMha = NPErha / 1e6,
      .groups = "drop"
    ) |>
    tidyr::pivot_longer(
      -c(Province_name, Year),
      names_to = "var",
      values_to = "data"
    ) |>
    dplyr::mutate(
      label = paste0("{", var, "}"),
      province = Province_name,
      year = Year,
      align = "R"
    ) |>
    dplyr::select(province, year, label, data, align)

  df_crop_type_n <- .create_crop_type_n_df(
    prov_destiny_df,
    crop_lookup,
    n_balance,
    processing_support,
    method_crop_allocation
  )

  dplyr::bind_rows(df_area, df_crop_type_n)
}

# Retained legacy consumer adapter: a no-op once the curated
# grafs_crop_categories pin carries Chicory roots (which it now does), kept so
# an older pin lacking that row still completes. Production code no longer
# calls it; test_grafs_crop_categories.R pins it as a no-op on the built pin.
.complete_grafs_crop_types <- function(crop_lookup) {
  if ("Chicory roots" %in% crop_lookup$Name_biomass) {
    return(crop_lookup)
  }
  dplyr::bind_rows(
    crop_lookup,
    tibble::tibble(Name_biomass = "Chicory roots", crop_type = "non_permanent")
  )
}

.biomass_of_type <- function(crop_lookup, type) {
  crop_lookup |>
    dplyr::filter(crop_type == type) |>
    dplyr::pull(Name_biomass)
}

#' Create permanent/non-permanent crop N production dataset, from destiny data.
#'
#' @description
#' Computes `{PERiN}`, `{PERrN}`, `{NPEiN}`, and `{NPErN}` directly from
#' `prov_destiny_df` (the same destiny-tracking dataset used for
#' `{CRPLNDTOTN}` and the surplus calculations), rather than from the
#' separate `n_balance_ygpit_all` production dataset, for consistency between
#' the crop-type breakdown and the rest of the cropland figures.
#'
#' @param prov_destiny_df A tibble of N flows with columns `Origin`, `Item`,
#'   `Irrig_cat`, `Province_name`, `Year`, and `MgN`.
#' @param crop_lookup A tibble mapping `Name_biomass` to `crop_type`
#'   (`grafs_crop_categories`).
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_crop_type_n_df <- function(
  prov_destiny_df,
  crop_lookup,
  n_balance,
  processing_support = NULL,
  method_crop_allocation = c("pooled_equal", "processing_origin")
) {
  method_crop_allocation <- rlang::arg_match(method_crop_allocation)
  item_lookup <- whep_read_file("codes_coefs_items_full") |>
    dplyr::select(Item = item, Name_biomass)

  permanent_biomass <- .biomass_of_type(crop_lookup, "permanent")
  # Horticulture has no line of its own in the diagram (only 5 crop-type
  # categories are shown); its N is folded into non-permanent here since
  # horticulture crops are themselves annual/seasonal, so {CRPLNDTOTN} (which
  # is destiny-based and doesn't distinguish horticulture at all) still
  # reconciles exactly with the sum of the 5 displayed categories.
  non_permanent_biomass <- c(
    .biomass_of_type(crop_lookup, "non_permanent"),
    .biomass_of_type(crop_lookup, "horticulture")
  )

  # n_balance_ygpit_all only has provincial rows (confirmed: no "Spain" row
  # at all), so any share computed straight from it silently produces
  # nothing for the national totals. Synthesize a national row by summing
  # the provinces, so shares are available at both levels.
  n_balance_full <- .add_national_n_balance(n_balance)

  # The explicit legacy method pools these residue items and allocates them
  # below via .compute_residue_shares() (borrowing n_balance's per-crop
  # residue shape). The default retains their individual source origins;
  # bran uses its processing parents, not field-residue shares.
  residue_items <- if (method_crop_allocation == "pooled_equal") {
    c("Straw", "Other crop residues", "Brans", "Firewood")
  } else {
    character()
  }

  # Legacy explicitly requested pooled parent-crop breakdown, from
  # get_processing_coefs()'s actual processed volumes -- this is the
  # historical alternative to a hand-maintained processed-item -> parent-
  # crop table. An item with one contributing crop gets share = 1, the same
  # result a static 1:1 mapping would give; a genuine multi-source item
  # (Beverages, Fermented: sugar beet 75%, grapes 18%, sugar cane, apples and
  # eight more) is split proportionally instead of guessed at or dropped. An
  # item get_processing_coefs() has no rows for at all (e.g. "Oilcrops,
  # Other") stays unclassified below -- there is no data to resolve it with
  # either way.
  processing_shares <- if (method_crop_allocation == "pooled_equal") {
    .processing_item_shares(item_lookup, residue_items)
  }

  # Destiny == "aquaculture" is left out of the crop-type split: its feed
  # includes processed items with no local crop-origin support. It still has
  # its own {CROPS_TO_AQUACULTURE} arrow (#1619) and counts in {CRPLNDTOTN},
  # so for Spain the five categories sum to {CRPLNDTOTN} minus that arrow
  # (~1.5 Gg N, ~0.2%, in 2015-2020); provinces carry no aquaculture.
  cropland_raw <- prov_destiny_df |>
    dplyr::filter(Origin == "Cropland", Destiny != "aquaculture") |>
    dplyr::left_join(item_lookup, by = "Item") |>
    dplyr::mutate(
      is_primary_crop = Name_biomass %in%
        c(permanent_biomass, non_permanent_biomass)
    )

  # A primary crop's own Name_biomass already resolves to a tracked crop
  # type, so it passes through unchanged.
  primary_rows <- cropland_raw |>
    dplyr::filter(is_primary_crop) |>
    dplyr::mutate(is_byproduct = FALSE) |>
    dplyr::select(-is_primary_crop)

  # Processed items fan out: one row per contributing parent crop, N
  # pre-multiplied by that crop's processing share, then routed through the
  # same byproduct/irrigation-split path below as a single-parent byproduct
  # would take. An item processing_shares has no data for (not a
  # ProcessedItem in get_processing_coefs(), or none of its parents resolve
  # to a Name_biomass) is dropped by the inner_join here exactly as it would
  # have been by never matching a crop-type category later -- same numeric
  # result either way, just earlier.
  targets <- cropland_raw |>
    dplyr::filter(
      !is_primary_crop,
      !Item %in% residue_items,
      !Irrig_cat %in% "Greenhouse"
    ) |>
    dplyr::select(-Name_biomass, -is_primary_crop)
  if (method_crop_allocation == "processing_origin") {
    processed_rows <- .allocate_processing_origin(
      targets,
      processing_support
    ) |>
      dplyr::mutate(is_byproduct = FALSE)
  } else {
    processed_rows <- targets |>
      dplyr::inner_join(processing_shares, by = "Item") |>
      dplyr::mutate(MgN = MgN * share, is_byproduct = TRUE) |>
      dplyr::select(-share)
  }

  if (method_crop_allocation == "processing_origin") {
    unclassified <- processed_rows |>
      dplyr::filter(
        MgN > 0,
        !Name_biomass %in% c(permanent_biomass, non_permanent_biomass) |
          !Irrig_cat %in% c("Rainfed", "Irrigated", "Greenhouse")
      )
    if (nrow(unclassified) > 0) {
      cli::cli_abort(
        "Processed crop origins lack a diagram category.",
        class = "whep_grafs_missing_support",
        unresolved = unclassified
      )
    }
  }
  cropland_flows_raw <- dplyr::bind_rows(primary_rows, processed_rows)

  # Byproduct rows carry Irrig_cat = NA (confirmed empirically -- they don't
  # inherit the parent crop's irrigation status), so they'd never match
  # Irrig_cat == "Irrigated"/"Rainfed" below even after the Name_biomass
  # remap above. Split each byproduct's N between Irrigated/Rainfed using
  # that specific parent crop's own production split from n_balance,
  # falling back to a 50/50 split where no matching n_balance data exists.
  irrigation_shares <- .compute_irrigation_shares(n_balance_full)

  byproduct_rows <- cropland_flows_raw |>
    dplyr::filter(is_byproduct) |>
    dplyr::select(-Irrig_cat) |>
    dplyr::cross_join(tibble::tibble(Irrig_cat = c("Irrigated", "Rainfed"))) |>
    .grafs_join_support(
      irrigation_shares,
      extra = c("Name_biomass", "Irrig_cat")
    ) |>
    dplyr::mutate(
      share = dplyr::coalesce(share, 0.5),
      MgN = MgN * share
    ) |>
    dplyr::select(-share)

  cropland_flows <- dplyr::bind_rows(
    cropland_flows_raw |> dplyr::filter(!is_byproduct),
    byproduct_rows
  )

  # Straw, other crop residues, and brans have no single parent crop (their
  # `proc`/`comm_code` are NA in codes_coefs_items_full), so their N can't be
  # remapped directly (residue_items, defined above, is also excluded from
  # the processing-share remap for the same reason). n_balance_ygpit_all
  # already attributes residue N to its parent crop's own row (via
  # UsedResidue_MgN), so borrow its per province/year *shares* across crop
  # types to split this otherwise unresolvable total, while keeping the
  # total magnitude anchored to prov_destiny_df for consistency with
  # {CRPLNDTOTN}.

  # Exclude greenhouse-tagged residue rows: those are already captured by
  # .create_n_input_df()'s broader {GREHN} sum (any Item with
  # Irrig_cat == "Greenhouse"), so including them here would double-count
  # them once reallocated across PERiN/PERrN/NPEiN/NPErN below.
  residue_total <- prov_destiny_df |>
    dplyr::filter(
      Origin == "Cropland",
      Destiny != "aquaculture",
      Item %in% residue_items,
      !(Irrig_cat %in% "Greenhouse")
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(residue_mgn = sum(MgN, na.rm = TRUE), .groups = "drop")

  # {GREHN} itself is computed separately in .create_n_input_df(); the
  # shares from .compute_residue_shares() already exclude greenhouse
  # entirely (not just from the output), so no further filtering is needed
  # here to avoid double-counting it.
  residue_shares <- .compute_residue_shares(n_balance_full, crop_lookup)
  .check_grafs_residue_support(residue_total, residue_shares)
  residue_alloc <- residue_total |>
    .grafs_join_support(residue_shares, relationship = "one-to-many") |>
    dplyr::mutate(data = dplyr::coalesce(residue_mgn, 0) * share) |>
    dplyr::select(Province_name, Year, var = crop_group, data)

  result <- dplyr::bind_rows(
    .sum_crop_type_n(cropland_flows, permanent_biomass, "Irrigated") |>
      dplyr::mutate(var = "PERiN"),
    .sum_crop_type_n(cropland_flows, permanent_biomass, "Rainfed") |>
      dplyr::mutate(var = "PERrN"),
    .sum_crop_type_n(cropland_flows, non_permanent_biomass, "Irrigated") |>
      dplyr::mutate(var = "NPEiN"),
    .sum_crop_type_n(cropland_flows, non_permanent_biomass, "Rainfed") |>
      dplyr::mutate(var = "NPErN"),
    # Only processed greenhouse outputs are added here; primary greenhouse
    # flows already enter GREHN in .create_n_input_df().
    processed_rows |>
      dplyr::filter(Irrig_cat == "Greenhouse") |>
      dplyr::summarise(data = sum(MgN), .by = c(Province_name, Year)) |>
      dplyr::mutate(var = "GREHN"),
    residue_alloc
  ) |>
    dplyr::group_by(Province_name, Year, var) |>
    dplyr::summarise(data = sum(data, na.rm = TRUE), .groups = "drop")
  if (method_crop_allocation == "processing_origin") {
    .check_crop_type_coverage(
      cropland_raw |> dplyr::filter(!Irrig_cat %in% "Greenhouse"),
      result
    )
  }
  result |>
    dplyr::mutate(
      label = paste0("{", var, "}"),
      province = Province_name,
      year = Year,
      align = "R"
    ) |>
    dplyr::select(province, year, label, data, align)
}

#' Add a synthesized national ("Spain") row to n_balance_ygpit_all.
#'
#' @description
#' n_balance_ygpit_all only has provincial rows (no national aggregate), so
#' any per-province/year share computed directly from it silently produces
#' nothing at the "Spain" level. This sums the provinces per
#' (Year, LandUse, Name_biomass, Irrig_cat) to synthesize a matching
#' national row.
#'
#' @param n_balance A tibble of the provincial N balance.
#'
#' @return
#' `n_balance` with an added set of `Province_name == "Spain"` rows.
#'
#' @noRd
.add_national_n_balance <- function(n_balance) {
  national <- n_balance |>
    dplyr::group_by(Year, LandUse, Name_biomass, Irrig_cat) |>
    dplyr::summarise(
      Prod_MgN = sum(Prod_MgN, na.rm = TRUE),
      UsedResidue_MgN = sum(UsedResidue_MgN, na.rm = TRUE),
      GrazedWeeds_MgN = sum(GrazedWeeds_MgN, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(Province_name = "Spain")

  dplyr::bind_rows(n_balance, national)
}

#' Compute each processed item's real parent-crop shares, from processing
#' coefficients.
#'
#' @description
#' Data-driven replacement for a hand-maintained processed-item -> parent-
#' crop table: `get_processing_coefs()` already records, per year, how much
#' of each primary item Spain actually processed into each output item
#' (`value_to_process`). Summed across the full span and normalized per
#' output item, this gives every processed item's real long-run mix of
#' contributing crops -- an item with one contributing crop gets `share = 1`
#' (the same result a static 1:1 mapping would give); a genuine multi-source
#' item (`"Beverages, Fermented"`: sugar beet, grapes, sugar cane, apples and
#' eight more) is split proportionally across all of them instead of being
#' guessed at or dropped.
#'
#' @param item_lookup A tibble with columns `Item` and `Name_biomass`
#'   (`codes_coefs_items_full`).
#' @param exclude_items Character vector of output item names to drop before
#'   computing shares (the residue items `.create_crop_type_n_df()` allocates
#'   separately via `.compute_residue_shares()` instead, to avoid
#'   double-counting them).
#'
#' @return
#' A tibble with columns `Item` (the processed/output item), `Name_biomass`
#' (the contributing parent crop's biomass name) and `share` (that parent's
#' fraction of the item's total processed volume, summing to 1 per `Item`).
#'
#' @noRd
.processing_item_shares <- function(item_lookup, exclude_items) {
  get_processing_coefs(years = 1961:2023) |>
    .ensure_polity_key() |>
    dplyr::filter(.data$polity_code == .spain_polity_code) |>
    add_item_cbs_name(
      code_column = "item_cbs_code_to_process",
      name_column = "Item"
    ) |>
    add_item_cbs_name(
      code_column = "item_cbs_code_processed",
      name_column = "ProcessedItem"
    ) |>
    dplyr::filter(!(ProcessedItem %in% exclude_items)) |>
    dplyr::summarise(
      total_value = sum(value_to_process, na.rm = TRUE),
      .by = c(ProcessedItem, Item)
    ) |>
    dplyr::left_join(item_lookup, by = "Item") |>
    # A parent item with no Name_biomass of its own can't contribute to any
    # crop-type category; drop it before renormalizing so the remaining
    # parents' shares still sum to 1 rather than falling short.
    dplyr::filter(!is.na(Name_biomass)) |>
    dplyr::mutate(
      share = total_value / sum(total_value),
      .by = ProcessedItem
    ) |>
    dplyr::select(Item = ProcessedItem, Name_biomass, share)
}

#' Compute per province/year/crop production shares between irrigation
#' statuses, from n_balance.
#'
#' @description
#' Used to split a byproduct's N (which carries `Irrig_cat = NA` -- it
#' doesn't inherit the parent crop's irrigation status) between Irrigated
#' and Rainfed, using that specific parent crop's own production split.
#'
#' @param n_balance_full A tibble of the provincial N balance, including the
#'   synthesized national row from `.add_national_n_balance()`.
#'
#' @return
#' A tibble with columns `Province_name`, `Year`, `Name_biomass`,
#' `Irrig_cat`, and `share`.
#'
#' @noRd
.compute_irrigation_shares <- function(n_balance_full) {
  n_balance_full |>
    dplyr::filter(
      LandUse == "Cropland",
      Irrig_cat %in% c("Irrigated", "Rainfed")
    ) |>
    dplyr::group_by(Province_name, Year, Name_biomass, Irrig_cat) |>
    dplyr::summarise(prod = sum(Prod_MgN, na.rm = TRUE), .groups = "drop") |>
    tidyr::complete(
      tidyr::nesting(Province_name, Year, Name_biomass),
      Irrig_cat = c("Irrigated", "Rainfed"),
      fill = list(prod = 0)
    ) |>
    dplyr::group_by(Province_name, Year, Name_biomass) |>
    dplyr::mutate(
      total = sum(prod),
      share = dplyr::if_else(total > 0, prod / total, 0.5)
    ) |>
    dplyr::ungroup() |>
    dplyr::select(Province_name, Year, Name_biomass, Irrig_cat, share)
}

#' Compute per province/year crop-type shares of residue N from n_balance.
#'
#' @description
#' Used to split destiny-dataset residue items with no single parent crop
#' (Straw, Other crop residues, Brans, Firewood) proportionally across the
#' four tracked crop-type/irrigation categories (permanent/non_permanent x
#' irrigated/rainfed), borrowing n_balance's per-crop `UsedResidue_MgN`
#' shape without importing its absolute values. Greenhouse rows are
#' excluded entirely (not just from the output, but from the denominator
#' used to normalize shares) since the destiny-side total this gets applied
#' to is itself already greenhouse-free (see `.create_crop_type_n_df()`) --
#' including greenhouse in the denominator here would make these four
#' shares sum to less than 1, silently discarding whatever fraction would
#' have gone to greenhouse.
#'
#' @param n_balance A tibble of the provincial N balance.
#' @param crop_lookup A tibble mapping `Name_biomass` to `crop_type`
#'   (`grafs_crop_categories`).
#'
#' @return
#' A tibble with columns `Province_name`, `Year`, `crop_group`, and `share`.
#'
#' @noRd
.compute_residue_shares <- function(n_balance, crop_lookup) {
  permanent_biomass <- .biomass_of_type(crop_lookup, "permanent")
  # Horticulture folded into non-permanent -- see .create_crop_type_n_df().
  non_permanent_biomass <- c(
    .biomass_of_type(crop_lookup, "non_permanent"),
    .biomass_of_type(crop_lookup, "horticulture")
  )

  n_balance |>
    dplyr::filter(
      LandUse == "Cropland",
      Irrig_cat %in% c("Irrigated", "Rainfed")
    ) |>
    dplyr::mutate(
      crop_group = dplyr::case_when(
        Name_biomass %in% permanent_biomass & Irrig_cat == "Irrigated" ~
          "PERiN",
        Name_biomass %in% permanent_biomass & Irrig_cat == "Rainfed" ~
          "PERrN",
        Name_biomass %in% non_permanent_biomass & Irrig_cat == "Irrigated" ~
          "NPEiN",
        Name_biomass %in% non_permanent_biomass & Irrig_cat == "Rainfed" ~
          "NPErN",
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::filter(!is.na(crop_group)) |>
    dplyr::group_by(Province_name, Year, crop_group) |>
    dplyr::summarise(
      residue = sum(UsedResidue_MgN, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::mutate(
      total = sum(residue),
      share = dplyr::if_else(total > 0, residue / total, 0)
    ) |>
    dplyr::ungroup() |>
    dplyr::select(Province_name, Year, crop_group, share)
}

.is_crop <- function(land_use, biomass, biomass_set, irrig_cat, irrig) {
  land_use == "Cropland" & biomass %in% biomass_set & irrig_cat == irrig
}

.sum_land_area <- function(area, mask) {
  sum(area[mask], na.rm = TRUE)
}

.sum_land_n <- function(prod_n, residue_n, grazed_n, mask) {
  sum((prod_n + residue_n + grazed_n)[mask], na.rm = TRUE)
}

#' Create greenhouse, grassland, and N soil input dataset.
#'
#' @description
#' Generates a dataset for greenhouse, grassland, total km2, and cultivated
#' area, combined with the crops/forest dataset.
#'
#' @param n_balance A tibble of the provincial N balance.
#' @param prov_destiny_df A tibble of N flows with columns `Origin`,
#'   `Irrig_cat`, `Province_name`, `Year`, and `MgN`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_n_input_df <- function(n_balance, prov_destiny_df) {
  grass_land <- c(
    "Dehesa",
    "Forest_high",
    "Forest_low",
    "Other",
    "Pasture_Shrubland"
  )

  df_area <- n_balance |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      `{GREHha}` = sum(Area_ygpit_ha[Irrig_cat == "Greenhouse"], na.rm = TRUE),
      `{GREHMha}` = `{GREHha}` / 1e6,
      `{HAGRASS}` = sum(Area_ygpit_ha[LandUse %in% grass_land], na.rm = TRUE),
      `{GRASSMha}` = `{HAGRASS}` / 1e6,
      `{HACULT}` = sum(Area_ygpit_ha[LandUse == "Cropland"], na.rm = TRUE),
      `{KM2_PROVINCE}` = sum(Area_ygpit_ha, na.rm = TRUE) / 100,
      .groups = "drop"
    ) |>
    tidyr::pivot_longer(
      -c(Province_name, Year),
      names_to = "label",
      values_to = "data"
    ) |>
    dplyr::select(province = Province_name, year = Year, label, data) |>
    dplyr::mutate(align = "L")

  df_grehn <- prov_destiny_df |>
    dplyr::filter(
      Origin == "Cropland",
      Irrig_cat == "Greenhouse",
      Destiny != "aquaculture"
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(label = "{GREHN}") |>
    dplyr::select(province = Province_name, year = Year, label, data) |>
    dplyr::mutate(align = "L")

  dplyr::bind_rows(df_area, df_grehn)
}

#' Create land nitrogen surplus dataset (cropland and semi-natural systems).
#'
#' @description
#' Calculates the nitrogen surplus for cropland and semi-natural agroecosystems
#' (grassland) by province and year, as the difference between total N inputs
#' (synthetic fertilizers, biological fixation, atmospheric deposition, and
#' livestock manure) and outputs (flows to population, livestock, exports, and
#' other uses).
#'
#' @param prov_destiny_df A tibble of N flows with columns `Origin`, `Destiny`,
#'   `Province_name`, `Year`, and `MgN`.
#'
#' @return
#' A tibble with columns `province`, `year`, `label` (`{CROP_SURPLUS}` or
#' `{GRASS_SURPLUS}`), `data` (surplus in MgN), and `align`.
#'
#' @noRd
.create_land_surplus_df <- function(prov_destiny_df) {
  # People -> Cropland (urban organic N, drawn as {ORGOT}) is an input like
  # manure; without it the Cropland box does not balance.
  inputs <- prov_destiny_df |>
    dplyr::filter(
      Origin %in%
        c("Synthetic", "Fixation", "Deposition", "Livestock", "People") &
        Destiny %in% c("Cropland", "semi_natural_agroecosystems")
    ) |>
    dplyr::mutate(
      system = dplyr::case_when(
        Destiny == "Cropland" ~ "crop",
        Destiny == "semi_natural_agroecosystems" ~ "grass"
      )
    ) |>
    dplyr::group_by(Province_name, Year, system) |>
    dplyr::summarise(input = sum(MgN, na.rm = TRUE), .groups = "drop")

  # population_food_inedible is the remainder .split_food_inedible_loss()
  # (n_prov_destiny.R) split out of population_food -- it left the field
  # exactly like the edible fraction did, so it belongs in the same output
  # total or the surplus would overstate what is still in the system.
  #
  # aquaculture is a known, tracked destiny too (#379), drawn as its own
  # outgoing arrow (#1619).
  #
  # processing_losses is drawn as its own arrow ({CRP_PROCLOSS}) and counted
  # in {CRPLNDTOTN}, so it is an output here as well: left inside the
  # surplus it was shown twice and the Cropland box did not balance (#1619).
  output_destinies <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "processing_losses",
    "export"
  )

  outputs <- prov_destiny_df |>
    dplyr::filter(
      Origin %in%
        c("Cropland", "semi_natural_agroecosystems") &
        Destiny %in% output_destinies
    ) |>
    dplyr::mutate(
      system = dplyr::case_when(
        Origin == "Cropland" ~ "crop",
        Origin == "semi_natural_agroecosystems" ~ "grass"
      )
    ) |>
    dplyr::group_by(Province_name, Year, system) |>
    dplyr::summarise(output = sum(MgN, na.rm = TRUE), .groups = "drop")

  dplyr::full_join(
    inputs,
    outputs,
    by = c("Province_name", "Year", "system")
  ) |>
    dplyr::mutate(
      input = dplyr::coalesce(input, 0),
      output = dplyr::coalesce(output, 0),
      surplus = input - output,
      label = dplyr::case_when(
        system == "crop" ~ "{CROP_SURPLUS}",
        system == "grass" ~ "{GRASS_SURPLUS}"
      ),
      province = Province_name,
      year = Year,
      align = "R"
    ) |>
    dplyr::select(province, year, label, data = surplus, align)
}

#' Create nitrogen flow dataset by province.
#'
#' @description
#' Generates nitrogen flow data (MgN) by province and year, representing
#' exchanges between cropland, livestock, grassland, population, and exports.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_n_flow_df <- function(prov_destiny_df = NULL) {
  if (is.null(prov_destiny_df)) {
    prov_destiny_df <- .combine_prov_nat_destiny()
  }

  flow_labels <- c(
    "{CROP_EXPORT}",
    "{CROPS_TO_POP}",
    "{CROPS_TO_LIVESTOCK}",
    "{LIVESTOCK_TO_HUMAN}",
    "{GRASS_TO_LIVESTOCK}"
  )

  prov_destiny_df |>
    dplyr::mutate(
      label = dplyr::case_when(
        Origin == "Cropland" & Destiny == "export" ~ "{CROP_EXPORT}",
        Origin == "Cropland" &
          Destiny %in% c("population_food", "population_other_uses") ~
          "{CROPS_TO_POP}",
        Origin == "Cropland" &
          Destiny %in% c("livestock_rum", "livestock_mono") ~
          "{CROPS_TO_LIVESTOCK}",
        # Marine aquaculture lies outside the land-based system, like capture
        # fisheries, so it gets no box (#379): its feed leaves Cropland as an
        # outgoing arrow (#1619) and the fish returns as an import
        # ({IMPHUMFISH}). Like every drawn arrow it counts in {CRPLNDTOTN}
        # (.create_cropland_total_df()) and as output in {CROP_SURPLUS}
        # (.create_land_surplus_df()).
        Origin == "Cropland" & Destiny == "aquaculture" ~
          "{CROPS_TO_AQUACULTURE}",
        Origin == "Livestock" &
          Destiny %in% c("population_food", "population_other_uses") ~
          "{LIVESTOCK_TO_HUMAN}",
        Origin == "semi_natural_agroecosystems" &
          Destiny %in% c("livestock_rum", "livestock_mono") ~
          "{GRASS_TO_LIVESTOCK}",
        Origin == "semi_natural_agroecosystems" & Destiny == "aquaculture" ~
          "{GRASS_TO_AQUACULTURE}",
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::filter(!is.na(label)) |>
    dplyr::group_by(Province_name, Year, label) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(align = "L") |>
    dplyr::rename(province = Province_name, year = Year) |>
    tidyr::complete(
      province = unique(prov_destiny_df$Province_name),
      year = unique(prov_destiny_df$Year),
      label = flow_labels,
      fill = list(data = 0, align = "L")
    )
}

#' Create livestock production dataset.
#'
#' @description
#' Generates nitrogen production from livestock destined for population (food or
#' other uses) by province and year, distinguishing edible and non-edible
#' products.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Destiny %in% c("population_food", "population_other_uses"),
      Origin == "Livestock"
    ) |>
    dplyr::mutate(
      group_item = ifelse(
        Item %in% c("Hides and skins", "Wool (Clean Eq.)", "Silk"),
        "non_edible",
        "edible"
      )
    ) |>
    dplyr::group_by(Province_name, Year, group_item) |>
    dplyr::summarise(MgN = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      label = dplyr::case_when(
        group_item == "non_edible" ~ "{LVSTCK_NOEDIBLE}",
        group_item == "edible" ~ "{LV_EDBL}"
      ),
      align = "L"
    ) |>
    dplyr::select(
      province = Province_name,
      year = Year,
      label,
      data = MgN,
      align
    )
}

#' Create milk production dataset.
#'
#' @description
#' Generates nitrogen data for milk and dairy products consumed by population.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_milk_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Origin == "Livestock",
      Destiny == "population_food",
      Item %in%
        c("Milk - Excluding Butter", "Milk, lactation", "Whey", "Butter, Ghee")
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(MgN = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      label = "{LVST_MILK}",
      align = "L"
    ) |>
    dplyr::select(
      province = Province_name,
      year = Year,
      label,
      data = MgN,
      align
    )
}

#' Create livestock export dataset.
#'
#' @description
#' Generates nitrogen flows associated with exported livestock products.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_export_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Destiny == "export",
      Origin == "Livestock"
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      label = "{LIVESTOCK_EXPORTED}",
      align = "L",
      province = Province_name,
      year = Year
    ) |>
    dplyr::select(province, year, label, data, align)
}

#' Create livestock non-edible fraction dataset.
#'
#' @description
#' Nitrogen in the inedible remainder `.split_food_inedible_loss()`
#' (n_prov_destiny.R) split out of `population_food` for livestock-origin
#' items (bones, offal and similar -- not [.create_livestock_df()]'s
#' `{LVSTCK_NOEDIBLE}`, which is non-edible animal *products* like hides and
#' wool). Drawn as its own arrow leaving Livestock directly, mirroring
#' Alfredo Rodriguez et al.'s "Non-edible" arrow, rather than routed through
#' `{LIVESTOCK_TO_HUMAN}` or hidden in a residual: the whole point of the
#' edible/inedible split is that this fraction never reaches the population,
#' so it should not appear to arrive there before leaving again.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_inedible_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Origin == "Livestock",
      Destiny == "population_food_inedible"
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      label = "{LVSTCK_INEDIBLE}",
      align = "L"
    ) |>
    dplyr::select(
      province = Province_name,
      year = Year,
      label,
      data,
      align
    )
}

#' Create feed-from-cropland dataset.
#'
#' @description
#' Creates nitrogen data representing feed transfers from cropland to ruminant
#' and monogastric livestock.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_feed_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Origin == "Cropland",
      Destiny %in% c("livestock_rum", "livestock_mono")
    ) |>
    dplyr::group_by(Province_name, Year, Destiny) |>
    dplyr::summarise(
      data = sum(MgN, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      label = dplyr::case_when(
        Destiny == "livestock_rum" ~ "{RCRTOLVSTCK_R}",
        Destiny == "livestock_mono" ~ "{MCRTOLVSTCK_M}"
      ),
      align = "L"
    ) |>
    dplyr::rename(province = Province_name, year = Year) |>
    dplyr::select(province, year, label, data, align)
}

#' Create crop losses dataset.
#'
#' @description
#' Generates N data from other uses in cropland.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_crop_losses_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Origin == "Cropland",
      Destiny == "population_other_uses"
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      data = sum(MgN, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      label = "{CRP_OTHUSES}",
      align = "L"
    ) |>
    dplyr::rename(
      province = Province_name,
      year = Year
    )
}

#' Create crop processing losses dataset.
#'
#' @description
#' Nitrogen from cropland production that never reaches the population as
#' food: processing substitution that could not credit a named processed
#' output ([create_n_prov_destiny()]'s `"processing_losses"` destiny -- grape
#' pomace, olive cake, beet pulp and similar agro-industry residues), plus the
#' inedible remainder `.split_food_inedible_loss()` (n_prov_destiny.R) split
#' out of `population_food` (peel, core, rind and similar trimmings). Alfredo
#' Rodriguez et al.'s diagram has no separate arrow for the latter on the
#' crop side (unlike livestock's `{LVSTCK_INEDIBLE}`), so it is folded into
#' this existing one rather than left to inflate `{LIVESTOCK_TO_HUMAN}`'s
#' crop-side counterpart or hide in `{WASTEWATER}`.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_processing_losses_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Origin == "Cropland",
      Destiny %in% c("processing_losses", "population_food_inedible")
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      data = sum(MgN, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      label = "{CRP_PROCLOSS}",
      align = "L"
    ) |>
    dplyr::rename(
      province = Province_name,
      year = Year
    )
}

#' Create animal losses dataset.
#'
#' @description
#' Generates nitrogen loss data from livestock, including metabolic losses and
#' livestock products used for other uses.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_animal_losses_df <- function(prov_destiny_df) {
  # The n_excretion_ygs pin reports excreted N directly as N_excr_MgN;
  # it no longer carries the Gross_Prod_GgN / Net_Prod_GgN pair whose
  # difference this used to take (that also needed a GgN -> MgN factor,
  # which N_excr_MgN already is). Aquaculture is reported as a
  # Province_name == "National" row with zero excretion (1955-2022); kept, it
  # became a phantom all-zero "National" province in the GRAFS data.
  n_excretion <- whep_read_file("n_excretion_ygs") |>
    dplyr::filter(Province_name != "National") |>
    dplyr::select(
      Year,
      Province_name,
      Livestock_cat,
      N_excr_MgN
    ) |>
    dplyr::distinct() |>
    dplyr::mutate(
      `{AN_LS}` = N_excr_MgN
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      `{AN_LS}` = sum(`{AN_LS}`, na.rm = TRUE),
      .groups = "drop"
    )

  an_oth <- prov_destiny_df |>
    dplyr::filter(
      Origin == "Livestock",
      Destiny == "population_other_uses"
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(
      `{AN_OTH}` = sum(MgN, na.rm = TRUE),
      .groups = "drop"
    )

  n_excretion |>
    dplyr::left_join(an_oth, by = c("Province_name", "Year")) |>
    dplyr::mutate(
      `{AN_OTH}` = ifelse(is.na(`{AN_OTH}`), 0, `{AN_OTH}`),
      `{AN_LS_OTH}` = `{AN_LS}` + `{AN_OTH}`
    ) |>
    tidyr::pivot_longer(
      cols = c(`{AN_LS}`, `{AN_OTH}`, `{AN_LS_OTH}`),
      names_to = "label",
      values_to = "data"
    ) |>
    dplyr::mutate(
      align = "R"
    ) |>
    dplyr::rename(
      province = Province_name,
      year = Year
    )
}

#' Create combined total livestock nitrogen dataset.
#'
#' @description
#' Combines nitrogen data from livestock destined for humans, exports, and
#' other uses to generate the total nitrogen output from livestock.
#'
#' @param prov_destiny_df A tibble of production and destiny N flows.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_total_df <- function(prov_destiny_df) {
  prov_destiny_df |>
    dplyr::filter(
      Origin == "Livestock",
      Destiny %in%
        c(
          "population_food",
          # The inedible remainder .split_food_inedible_loss() split out of
          # population_food (n_prov_destiny.R) left the livestock system too,
          # so it counts toward total livestock output the same way.
          "population_food_inedible",
          "population_other_uses",
          "export"
        )
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(data = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      label = "{LVSTCKTOTN}",
      align = "L"
    ) |>
    dplyr::select(
      province = Province_name,
      year = Year,
      label,
      data,
      align
    )
}

#' Create livestock gaseous loss dataset.
#'
#' @description
#' Calculates nitrogen gaseous losses from livestock as the difference between
#' livestock N inputs and outputs across all flow datasets.
#'
#' @param df_all_flows A tibble binding all crop and livestock N flow datasets.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_livestock_surplus_df <- function(df_all_flows) {
  input_labels <- c(
    "{CROPS_TO_LIVESTOCK}",
    "{GRASS_TO_LIVESTOCK}",
    "{IMANOTR}",
    "{IMANOTM}",
    "{IMPORT_ANIMALCR_RUM}",
    "{IMPORT_ANIMALCR_MONOG}"
  )

  # {LIVESTOCK_TO_HUMAN} is built from the edible-basis population_food
  # destiny, split in n_prov_destiny.R; its population_food_inedible
  # remainder now has its own arrow, {LVSTCK_INEDIBLE}
  # (.create_livestock_inedible_df()), which must count toward output here
  # too or it would inflate this gaseous-loss residual instead of being
  # recognised as the non-edible fraction.
  output_labels <- c(
    "{LIVESTOCK_TO_HUMAN}",
    "{LIVESTOCK_EXPORTED}",
    "{LIVESTOCK_TO_CROPS}",
    "{LIVESTOCK_TO_GRASS}",
    "{AN_OTH}",
    "{LVSTCK_INEDIBLE}"
  )

  df_inputs <- df_all_flows |>
    dplyr::filter(label %in% input_labels) |>
    dplyr::group_by(province, year) |>
    dplyr::summarise(
      input = sum(as.numeric(data), na.rm = TRUE),
      .groups = "drop"
    )

  df_outputs <- df_all_flows |>
    dplyr::filter(label %in% output_labels) |>
    dplyr::group_by(province, year) |>
    dplyr::summarise(
      output = sum(as.numeric(data), na.rm = TRUE),
      .groups = "drop"
    )

  dplyr::full_join(df_inputs, df_outputs, by = c("province", "year")) |>
    dplyr::mutate(
      input = dplyr::coalesce(input, 0),
      output = dplyr::coalesce(output, 0),
      data = input - output,
      label = "{LIVGASLOSS}",
      align = "R"
    ) |>
    dplyr::select(province, year, label, data, align)
}

# {WASTEWATER} is a residual, not a destiny lookup: what the population
# consumes ({CROPS_TO_POP} + {CROP_POPIMPORT} + {LIVESTOCK_TO_HUMAN} +
# {IMPHMANA}) minus the People-origin N that actually returns to land as soil
# input ({ORGOT}'s Cropland flow, plus the semi_natural_agroecosystems one,
# which carries no label of its own). Almost all People-origin N in the real
# data targets Cropland, so `returned` is ~{ORGOT}; the grass share is
# included for the (currently negligible) rows that target grassland instead.
#
# The four input labels are built from the edible-basis population_food
# destiny that n_prov_destiny.R's food-inedible split emits. Its
# population_food_inedible remainder is not part of what the population
# consumes, so it is deliberately excluded here too -- it now has its own
# arrows ({CRP_PROCLOSS}, {LVSTCK_INEDIBLE}) leaving Cropland/Livestock
# directly, rather than appearing to arrive at the population before leaving
# as wastewater.
.create_wastewater_surplus_df <- function(df_all_flows, prov_destiny_df) {
  input_labels <- c(
    "{CROPS_TO_POP}",
    "{CROP_POPIMPORT}",
    "{LIVESTOCK_TO_HUMAN}",
    "{IMPHMANA}"
  )

  df_inputs <- df_all_flows |>
    dplyr::filter(label %in% input_labels) |>
    dplyr::group_by(province, year) |>
    dplyr::summarise(
      input = sum(as.numeric(data), na.rm = TRUE),
      .groups = "drop"
    )

  df_returned <- prov_destiny_df |>
    dplyr::filter(
      Origin == "People",
      Destiny %in% c("Cropland", "semi_natural_agroecosystems")
    ) |>
    dplyr::group_by(Province_name, Year) |>
    dplyr::summarise(returned = sum(MgN, na.rm = TRUE), .groups = "drop") |>
    dplyr::rename(province = Province_name, year = Year)

  df_inputs |>
    dplyr::full_join(df_returned, by = c("province", "year")) |>
    dplyr::mutate(
      input = dplyr::coalesce(input, 0),
      returned = dplyr::coalesce(returned, 0),
      data = input - returned,
      label = "{WASTEWATER}",
      align = "R"
    ) |>
    dplyr::select(province, year, label, data, align)
}

#' Create population dataset.
#'
#' @description
#' Loads population data (in million inhabitants) and converts it into the
#' GRAFS plot structure.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.create_population_df <- function() {
  whep_read_file("population_yg") |>
    dplyr::select(
      province = Province_name,
      year = Year,
      Pop_Mpeop_yg
    ) |>
    dplyr::mutate(
      label = "{POPULATIONM}",
      data = Pop_Mpeop_yg,
      align = "L"
    ) |>
    dplyr::select(province, year, label, data, align)
}

#' Combine and finalize the nitrogen flow dataset.
#'
#' @description
#' Merges all created nitrogen datasets into a unified structure, adds the
#' missing labels required for plotting, and sets `{WIDTH_MAX}` to 1500. The
#' labels `{CRPNOLV}` and `{NCONTCROP}` are set to 0 as they are not yet
#' derived.
#'
#' @param crop_livestock_flows A tibble of crop-livestock N flows.
#' @param df_livestock A tibble of livestock N data.
#' @param df_lv_r_m A tibble of livestock feed data.
#' @param df_crop_losses A tibble of crop N losses.
#' @param df_processing_losses A tibble of crop processing N losses.
#' @param df_animal_losses A tibble of animal N losses.
#' @param df_livestock_total A tibble of total livestock N.
#' @param df_livestock_surplus A tibble of livestock surplus N.
#' @param df_land_surplus A tibble of land surplus N.
#' @param df_livestock_inedible A tibble of the livestock non-edible
#'   fraction N.
#'
#' @return
#' A tibble with columns `province`, `year`, `label`, `data`, and `align`.
#'
#' @noRd
.combine_and_finalize_df <- function(
  crop_livestock_flows,
  df_livestock,
  df_lv_r_m,
  df_crop_losses,
  df_processing_losses,
  df_animal_losses,
  df_livestock_total,
  df_livestock_surplus,
  df_land_surplus,
  df_livestock_inedible
) {
  df_combi <- dplyr::bind_rows(
    .select_flow_cols(crop_livestock_flows),
    .select_flow_cols(df_livestock),
    .select_flow_cols(df_lv_r_m),
    .select_flow_cols(df_crop_losses),
    .select_flow_cols(df_processing_losses),
    .select_flow_cols(df_animal_losses),
    .select_flow_cols(df_livestock_total),
    .select_flow_cols(df_livestock_surplus),
    .select_flow_cols(df_land_surplus),
    .select_flow_cols(df_livestock_inedible)
  ) |>
    dplyr::arrange(province, year, label) |>
    dplyr::mutate(
      data = as.character(data),
      align = as.character(align)
    )

  .fill_finalize_labels(df_combi)
}

.fill_finalize_labels <- function(df_combi) {
  missing_labels <- c(
    "{IMPHUMHONEY}",
    "{CRP_LS_OTHUSES}",
    "{CRP_LS}",
    "{CRPNOLV}",
    "{NCONTCROP}",
    "{WIDTH_MAX}"
  )

  df_meta <- dplyr::bind_rows(
    dplyr::distinct(df_combi, province, year) |>
      dplyr::mutate(
        label = "{YEAR}",
        data = as.character(year),
        align = "L"
      ),
    dplyr::distinct(df_combi, province, year) |>
      dplyr::mutate(
        label = "{PROVINCE_NAME}",
        data = as.character(province),
        align = "L"
      )
  ) |>
    dplyr::select(province, year, label, data, align)

  completed_labels <- c(unique(df_combi$label), missing_labels) |>
    setdiff(.national_only_labels())

  df_combi |>
    tidyr::complete(
      province,
      year,
      label = completed_labels,
      fill = list(data = "0", align = "L")
    ) |>
    dplyr::bind_rows(df_meta) |>
    dplyr::mutate(
      data = dplyr::case_when(
        label == "{WIDTH_MAX}" ~ "1500",
        TRUE ~ data
      ),
      align = dplyr::case_when(
        label == "{WIDTH_MAX}" ~ "L",
        label %in% c("{NCONTCROP}", "{ORGOT}") ~ "R",
        TRUE ~ align
      )
    ) |>
    dplyr::arrange(province, year, label)
}

# Aquaculture feed is reported nationally only (#379), so a province without
# a row has no allocation, not a zero flow (#1619). These labels are never
# completed with zeros; the GRAFS template drops the arrow when its label is
# absent.
.national_only_labels <- function() {
  c("{CROPS_TO_AQUACULTURE}", "{GRASS_TO_AQUACULTURE}")
}

# Source labels remain a scoped compatibility adapter until the nitrogen-Spain
# pin's historical territories are mapped upstream (whep#458). Check support
# coverage before the name/year join: a balanced sum of supplied shares cannot
# reveal a target omitted because its province-year was absent.
.check_grafs_residue_support <- function(targets, shares) {
  support <- shares |>
    dplyr::summarise(total_share = sum(share), .by = c(Province_name, Year))
  unresolved <- targets |>
    dplyr::filter(residue_mgn > 0) |>
    .grafs_join_support(support) |>
    dplyr::filter(is.na(total_share) | total_share <= 0)
  if (nrow(unresolved) > 0L) {
    cli::cli_abort(
      "Positive residue N has no crop-type support for {nrow(unresolved)}
       province-year{?s}.",
      class = "whep_grafs_missing_support",
      unresolved = unresolved
    )
  }
  invisible(targets)
}

# Nitrogen-Spain labels are provincial names, not the similarly named cities
# or Canary islands. These spelling expansions name existing upstream records;
# resolve_polity_label applies their validity years and source-scoped back_cast
# aliases (Tenerife resolves to ESP-38-1927-2025 from 1860 via whep-polities
# #757, while earlier years remain unresolved).
# Canonical records: whep-polities d45990a3, wiki/polities/esp-{01,03,12,26,
# 38,46}-*.md. The shorter Araba/Rioja/Castello spellings also have explicit
# mappings in this package's existing typology-map adapters.
.grafs_province_keys <- function(rows) {
  if (
    anyNA(rows$Province_name) ||
      any(!nzchar(rows$Province_name)) ||
      !is.numeric(rows$Year) ||
      any(!is.finite(rows$Year)) ||
      any(rows$Year != floor(rows$Year))
  ) {
    cli::cli_abort(
      "GRAFS province labels and integer years must be supplied.",
      class = "whep_grafs_geography"
    )
  }
  labels <- dplyr::recode(
    rows$Province_name,
    Alicante = "Alicante/Alacant (province of Spain)",
    Araba = "Araba/\u00c1lava (province of Spain)",
    Castello = "Castell\u00f3n/Castell\u00f3 (province of Spain)",
    Rioja = "La Rioja (province of Spain)",
    Tenerife = "Santa Cruz de Tenerife (province of Spain)",
    Valencia = "Valencia/Val\u00e8ncia (province of Spain)"
  )
  rows$reporting_polity_code <- resolve_polity_label(
    labels,
    source = "whep-nitrogen-spain",
    year = rows$Year,
    country = "ESP"
  )
  rows$grafs_geography_key <- dplyr::coalesce(
    rows$reporting_polity_code,
    paste0("unresolved:nitrogen-spain:", rows$Province_name)
  )
  rows
}

# Resolve at the boundary, join on territorial codes plus year, and retain the
# caller's original label for display. Explicit unresolved source keys preserve
# legacy historical observations pending source-specific upstream aliases; they
# never masquerade as polity codes. See whep#458/#1000.
.grafs_join_support <- function(
  x,
  y,
  extra = character(),
  relationship = "many-to-one"
) {
  x <- .grafs_province_keys(x)
  y <- .grafs_province_keys(y) |>
    dplyr::select(-Province_name, -reporting_polity_code)
  x |>
    dplyr::left_join(
      y,
      by = c("grafs_geography_key", "Year", extra),
      relationship = relationship
    ) |>
    dplyr::select(-reporting_polity_code, -grafs_geography_key)
}


.grafs_destiny_bundle <- function() {
  raw <- .build_n_prov_destiny_raw(return_support = TRUE)
  provincial <- raw$flows |>
    dplyr::filter(province_name != "National") |>
    .split_food_inedible_loss() |>
    .rename_destiny_pascal()
  national <- raw$flows |>
    .assemble_n_nat_destiny() |>
    .split_food_inedible_loss() |>
    .rename_destiny_pascal() |>
    dplyr::mutate(Province_name = "Spain")
  support <- raw$processing_support
  national_support <- support |>
    dplyr::summarise(
      support_n = sum(support_n),
      .by = c(Year, Item, Name_biomass, Irrig_cat)
    ) |>
    dplyr::mutate(Province_name = "Spain")
  list(
    flows = dplyr::bind_rows(provincial, national),
    processing_support = dplyr::bind_rows(support, national_support)
  )
}

.allocate_processing_origin <- function(targets, support) {
  if (is.null(support)) {
    cli::cli_abort(
      "Crop-origin support was not supplied.",
      class = "whep_grafs_missing_support",
      unresolved = targets
    )
  }
  # Existing target regimes are observed/modelled input detail, not missing
  # values to redistribute. Missing-regime processed outputs use all regimes.
  unknown <- targets |>
    dplyr::filter(is.na(Irrig_cat)) |>
    dplyr::select(-Irrig_cat)
  known <- targets |> dplyr::filter(!is.na(Irrig_cat))
  allocated <- dplyr::bind_rows(
    .grafs_join_support(
      unknown,
      .crop_origin_shares(support, FALSE),
      extra = "Item",
      relationship = "many-to-many"
    ),
    .grafs_join_support(
      known,
      .crop_origin_shares(support, TRUE),
      extra = c("Item", "Irrig_cat"),
      relationship = "many-to-many"
    )
  )
  missing <- allocated |>
    dplyr::filter(
      MgN > 0,
      is.na(share) | !is.finite(share) | is.na(Name_biomass) | is.na(Irrig_cat)
    )
  if (nrow(missing) > 0) {
    cli::cli_abort(
      "Positive crop flows lack local crop-origin support.",
      class = "whep_grafs_missing_support",
      unresolved = missing
    )
  }
  allocated |>
    dplyr::mutate(MgN = MgN * dplyr::coalesce(share, 0)) |>
    dplyr::select(-share)
}

.crop_origin_shares <- function(support, by_regime) {
  key <- c("grafs_geography_key", "Year", "Item", if (by_regime) "Irrig_cat")
  support |>
    .grafs_province_keys() |>
    dplyr::mutate(
      share = support_n / sum(support_n),
      .by = dplyr::all_of(key)
    ) |>
    dplyr::select(-support_n, -reporting_polity_code, -grafs_geography_key)
}


.check_crop_type_coverage <- function(targets, booked) {
  target <- targets |>
    dplyr::summarise(target_n = sum(MgN), .by = c(Province_name, Year))
  total <- booked |>
    dplyr::summarise(booked_n = sum(data), .by = c(Province_name, Year))
  unresolved <- target |>
    dplyr::full_join(total, by = c("Province_name", "Year")) |>
    dplyr::mutate(
      booked_n = dplyr::coalesce(booked_n, 0),
      target_n = dplyr::coalesce(target_n, 0)
    ) |>
    dplyr::filter(
      !is.finite(target_n) |
        !is.finite(booked_n) |
        !dplyr::near(target_n, booked_n)
    )
  if (nrow(unresolved) > 0) {
    cli::cli_abort(
      "Crop categories do not cover the supplied flow targets.",
      class = "whep_grafs_missing_support",
      unresolved = unresolved
    )
  }
  invisible(booked)
}


.sum_crop_type_n <- function(cropland_flows, biomass_set, irrig) {
  cropland_flows |>
    dplyr::filter(Name_biomass %in% biomass_set, Irrig_cat == irrig) |>
    dplyr::summarise(
      data = sum(MgN, na.rm = TRUE),
      .by = c(Province_name, Year)
    )
}
