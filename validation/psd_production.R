# USDA FAS PSD -> independent global production ground truth (per country, crop,
# year). PSD is compiled independently of FAOSTAT (which WHEP ingests), so it is
# a genuine external cross-check. PSD rice is reported on a MILLED basis and
# corn/wheat as grain - both match WHEP's bases. Writes the per-country PSD
# production ground truth into cache/ground_truth as JSON.
#
# Usage: Rscript validation/psd_production.R   (reads the bulk CSV in cache/data)

if (sys.nframe() == 0L) {
  suppressPackageStartupMessages({
    library(data.table)
  })
}

.psd_crop_map <- function() {
  data.table::data.table(
    Commodity_Description = c("Wheat", "Corn", "Rice"),
    item_cbs_code = c(2511L, 2514L, 2807L),
    crop = c("Wheat", "Maize (corn)", "Rice")
  )
}

# PSD country name -> ISO3 for the major producers (explicit = reliable).
.psd_iso_map <- function() {
  data.table::data.table(
    Country_Name = c(
      "United States",
      "China",
      "India",
      "Brazil",
      "Russia",
      "France",
      "Indonesia",
      "Argentina",
      "Vietnam",
      "Bangladesh",
      "Ukraine",
      "Canada",
      "Australia",
      "Pakistan",
      "Germany",
      "Thailand",
      "Mexico",
      "Egypt",
      "Turkey",
      "Nigeria",
      "Myanmar",
      "Philippines"
    ),
    area_iso3 = c(
      "USA",
      "CHN",
      "IND",
      "BRA",
      "RUS",
      "FRA",
      "IDN",
      "ARG",
      "VNM",
      "BGD",
      "UKR",
      "CAN",
      "AUS",
      "PAK",
      "DEU",
      "THA",
      "MEX",
      "EGY",
      "TUR",
      "NGA",
      "MMR",
      "PHL"
    )
  )
}

.psd_extract_gt <- function(dt, years = c(1990L, 2000L, 2010L)) {
  needed <- c(
    "Attribute_Description",
    "Market_Year",
    "Commodity_Description",
    "Country_Name",
    "Value"
  )
  missing <- setdiff(needed, names(dt))
  if (length(missing) > 0L) {
    stop(
      "PSD table missing required columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  crop_map <- .psd_crop_map()
  iso_map <- .psd_iso_map()
  prod <- dt[
    Attribute_Description == "Production" & as.integer(Market_Year) %in% years
  ]
  prod <- crop_map[prod, on = "Commodity_Description", nomatch = 0]
  prod <- iso_map[prod, on = "Country_Name", nomatch = 0]
  # PSD Production is in 1000 MT.
  prod[,
    value := suppressWarnings(
      as.numeric(gsub(",", "", trimws(as.character(Value))))
    ) *
      1000
  ]
  prod <- prod[is.finite(value) & value > 0]

  if (nrow(prod) == 0L) {
    stop(
      "No valid PSD production rows extracted for requested years.",
      call. = FALSE
    )
  }

  gt <- prod[, .(
    area_iso3 = area_iso3,
    crop = crop,
    year = as.integer(Market_Year),
    gt_value = round(value),
    gt_unit = "tonnes",
    source = "USDA FAS PSD (grains_pulses)",
    url = "https://apps.fas.usda.gov/psdonline/",
    basis = "Production; rice=milled, corn/wheat=grain (matches WHEP bases)"
  )]
  data.table::setorder(gt, crop, area_iso3, year)
  gt
}

.psd_main <- function() {
  csv <- "validation/cache/data/USDA_PSD/psd_grains_pulses.csv"
  if (!file.exists(csv)) {
    stop("PSD bulk CSV not found at ", csv, call. = FALSE)
  }
  dt <- data.table::fread(csv, showProgress = FALSE)
  gt <- .psd_extract_gt(dt)

  dir.create(
    "validation/cache/ground_truth",
    showWarnings = FALSE,
    recursive = TRUE
  )
  writeLines(
    jsonlite::toJSON(gt, dataframe = "rows", auto_unbox = TRUE, pretty = TRUE),
    "validation/cache/ground_truth/production_psd.json"
  )
  cat(sprintf("Wrote %d PSD production GT rows.\n", nrow(gt)))
  print(gt[area_iso3 %in% c("USA", "CHN", "IND") & year == 2000L])
  invisible(gt)
}

if (sys.nframe() == 0L) {
  .psd_main()
}
