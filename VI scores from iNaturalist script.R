# Doorstep Ecology VI scores from iNaturalist ----
#
# Run this whole script once per session (Source button), this loads the packages and reference data and defines calculate_vi(). Then, type calculate_vi() in the console.

# You will be asked what obs field on iNaturalist your site is saved in, then whether the VI is for restoration, impact assessment or simple curiosity, then asked for the site ID. The script then calculates the VI score and creates an output designed for sharing.

library(tidyverse)
library(APCalign)
library(httr2)

# creative commons 4.0 data, originally from the NSW DCCEEW Bionet (https://www.environment.nsw.gov.au/topics/animals-and-plants/biodiversity/nsw-bionet)
benchmarks <- read_csv("https://raw.githubusercontent.com/doorstepecology/VI-s-from-iNat/main/CSVExport_PCT_Benchmarks_Export_20260808080340.csv")
growth_form <- read_csv("https://raw.githubusercontent.com/doorstepecology/VI-s-from-iNat/main/bionet-native-species-by-growth-form-data.csv")

# File holding the most recently used site observation field
site_field_default_file <- "site_field_default.txt"

# File path for aligning taxonomy step (tier 3 of the growth form assignment section).
# If there's no copy in the working directory, fetch the shared one from GitHub.
bespoke_file <- "bespoke_growth_forms.csv"
if (!file.exists(bespoke_file)) {
  tryCatch(
    download.file(
      "https://raw.githubusercontent.com/doorstepecology/VI-s-from-iNat/main/bespoke_growth_forms.csv",
      destfile = bespoke_file, mode = "wb", quiet = TRUE
    ),
    error = function(e) {
      if (file.exists(bespoke_file)) file.remove(bespoke_file)
      message("Couldn't download bespoke_growth_forms.csv from GitHub; starting without one.")
    }
  )
}

# The six growth form groups scored:
richness_cols <- c(
  "Tree richness", "Shrub richness", "Grass & grass - like richness",
  "Forb richness", "Fern richness", "Other richness"
)
cover_cols <- c(
  "Tree cover", "Shrub cover", "Grass & grass - like cover",
  "Forb cover", "Fern cover", "Other cover"
)
growth_form_order <- c("Tree", "Shrub", "Grass & grass - like", "Forb", "Fern", "Other")

# Benchmark values per PCT (average rainfall)
benchmark_avg <- benchmarks %>%
  filter(str_detect(`PCT Benchmark Variation`, regex("AVERAGE RAINFALL", ignore_case = TRUE))) %>%
  select(
    pct_id = `Plant Community Type ID(PCT ID)`,
    all_of(richness_cols), all_of(cover_cols),
    `Total length of fallen logs`, `Litter cover`,
    `No.of large trees(per 0.1ha)`, `Large Tree Threshold Size`
  ) %>%
  mutate(pct_id = as.numeric(pct_id))

benchmark_richness <- benchmark_avg %>%
  select(pct_id, all_of(richness_cols)) %>%
  pivot_longer(all_of(richness_cols), names_to = "growth_form", values_to = "benchmark")

benchmark_cover <- benchmark_avg %>%
  select(pct_id, all_of(cover_cols)) %>%
  pivot_longer(all_of(cover_cols), names_to = "growth_form", values_to = "benchmark")

# Ordered dbh_class categories and their lower bound (cm), used both to test
# against the large tree threshold and to count stem size classes present.
dbh_class_lookup <- tibble(
  dbh_class   = c("under 5cm", "5-9cm", "10-19cm", "20-29cm", "30-49cm", "50-79cm", "80cm plus"),
  class_lower = c(0, 5, 10, 20, 30, 50, 80)
)

# Table 18: tree stem size class scores, by large tree benchmark threshold
# and number of stem size classes present (excluding large trees and
# regenerating trees).
stem_class_score_table <- tribble(
  ~large_tree_threshold, ~num_stem_classes, ~ufs_stem_classes,
  80, 0, 0,   80, 1, 9,    80, 2, 40,  80, 3, 76,  80, 4, 95, 80, 5, 100,
  50, 0, 0,   50, 1, 15,   50, 2, 59,  50, 3, 92,  50, 4, 100,
  30, 0, 0,   30, 1, 28,   30, 2, 85,  30, 3, 100,
  20, 0, 0,   20, 1, 59,   20, 2, 100
)

# Sync BioNet growth form groups to Benchmark column names.
growth_form_to_benchmark_col <- function(growth_form_group) {
  cleaned <- str_remove(growth_form_group, "\\s*\\(.*\\)") %>% str_trim()
  case_when(
    cleaned == "Grass & grasslike"  ~ "Grass & grass - like richness",
    TRUE                               ~ paste(cleaned, "richness")
  )
}

bionet_lookup <- growth_form %>%
  select(scientificName, primaryGrowthFormGroup) %>%
  mutate(benchmark_col = growth_form_to_benchmark_col(primaryGrowthFormGroup)) %>%
  select(scientificName, benchmark_col) %>%
  distinct(scientificName, .keep_all = TRUE)

# Eq. 16: unweighted condition score for a growth form group or a continuous
# function attribute, capped at 100.
unweighted_condition_score <- function(observed, benchmark) {
  if_else(
    benchmark > 0,
    pmin(100, 100.68 * (1 - exp(-5 * (observed / benchmark)^2.5))),
    0
  )
}

# Eq. 16 (via unweighted_condition_score), Eq. 17 (dynamic weight), applied
# to any observed-vs-benchmark growth form table, keeping one row per growth
# form group. Expects columns: site, growth_form, observed, benchmark.
growth_form_condition_detail <- function(observed_benchmark_long) {
  observed_benchmark_long %>%
    mutate(ucs_i = unweighted_condition_score(observed, benchmark)) %>%
    group_by(site) %>%
    mutate(weight_i = benchmark / sum(benchmark, na.rm = TRUE),
           wcs_i = ucs_i * weight_i) %>%
    ungroup()
}

# Eq. 18: sums a detail table (from growth_form_condition_detail) to one
# condition score per site.
growth_form_condition_score <- function(detail) {
  detail %>%
    group_by(site) %>%
    summarise(score = sum(wcs_i, na.rm = TRUE), .groups = "drop")
}

# Lays out one site's detail table like the BAM-C "Calculation results" tab:
# growth form groups as columns, Benchmark/Observed mean/Unweighted/Weighted/
# Dynamic weight as rows.
format_condition_table <- function(detail, target_site) {
  detail %>%
    filter(site == target_site) %>%
    mutate(growth_form = factor(str_remove(growth_form, " richness| cover"), levels = growth_form_order)) %>%
    transmute(
      growth_form,
      Benchmark          = round(benchmark, 1),
      `Observed mean`    = round(observed, 1),
      `Unweighted score` = round(ucs_i, 1),
      `Weighted score`   = round(wcs_i, 1),
      `Dynamic weight`   = round(weight_i, 2)
    ) %>%
    pivot_longer(-growth_form, names_to = "Item", values_to = "value") %>%
    pivot_wider(names_from = growth_form, values_from = value) %>%
    arrange(match(Item, c("Benchmark", "Observed mean", "Unweighted score", "Weighted score", "Dynamic weight")))
}

# Returns the iNat ID of the observation field with this exact name.
lookup_observation_field_id <- function(field_name) {
  api_response <- request("https://www.inaturalist.org/observation_fields.json") %>%
    req_url_query(q = field_name, per_page = 200) %>%
    req_perform() %>%
    resp_body_json()
  
  exact_matches <- keep(api_response, ~ tolower(.x$name) == tolower(field_name))
  if (length(exact_matches) == 0) stop("No iNat observation field named '", field_name, "' was found")
  exact_matches[[1]]$id
}

# Pulls every observation with the given site code from the iNat API (public data,
# no login needed), 200 at a time, and returns one row per observation with one
# column per observation field, named like the iNat CSV export.
fetch_site_observations <- function(site_field_value, site_field_name) {
  api_pages <- list()
  last_id_seen <- 0
  repeat {
    api_response <- request("https://api.inaturalist.org/v1/observations") %>%
      req_url_query(
        !!paste0("field:", site_field_name) := site_field_value,
        per_page = 200, order_by = "id", order = "asc", id_above = last_id_seen
      ) %>%
      req_perform() %>%
      resp_body_json()
    
    if (length(api_response$results) == 0) break
    api_pages <- c(api_pages, api_response$results)
    last_id_seen <- max(map_dbl(api_response$results, "id"))
    if (length(api_response$results) < 200) break
    Sys.sleep(1)  # stay under the API rate limit
  }
  if (length(api_pages) == 0) stop("No observations returned for '", site_field_value, "'")
  
  map_dfr(api_pages, function(observation) {
    field_values <- map_dfr(observation$ofvs, ~ tibble(
      field_name  = paste0("field:", tolower(.x$name)),
      field_value = as.character(.x$value)
    ))
    location_parts <- strsplit(observation$location %||% "", ",")[[1]]  # iNat gives "lat,lng"
    tibble(
      id               = observation$id,
      user_login       = observation$user$login %||% NA_character_,
      time_observed_at = observation$time_observed_at %||% NA_character_,
      observed_on      = observation$observed_on %||% NA_character_,
      scientific_name  = observation$taxon$name %||% NA_character_,
      captive          = observation$captive %||% NA,
      introduced       = observation$taxon$introduced %||% NA,  # iNat checklist status of the taxon at the observation's location
      taxon_id         = observation$taxon$id %||% NA,
      latitude         = suppressWarnings(as.numeric(location_parts[1])),
      longitude        = suppressWarnings(as.numeric(location_parts[2])),
      coordinates_obscured = observation$obscured %||% NA
    ) %>%
      bind_cols(
        field_values %>%
          distinct(field_name, .keep_all = TRUE) %>%
          pivot_wider(names_from = field_name, values_from = field_value)
      )
  }) %>%
    mutate(time_observed_at = ymd_hms(time_observed_at, tz = "UTC")) %>%
    type_convert(col_types = cols(
      user_login = col_character(),
      scientific_name = col_character(),
      .default = col_guess()
    )) %>%
    mutate(observed_date = coalesce(as.Date(observed_on), as.Date(time_observed_at)))
}

# HTML helpers for the survey sheet ----

html_escape <- function(text) {
  text %>%
    str_replace_all("&", "&amp;") %>%
    str_replace_all("<", "&lt;") %>%
    str_replace_all(">", "&gt;") %>%
    str_replace_all("\"", "&quot;")
}

# A link that opens every listed iNat observation, each in its own new tab. (The first
# observation is also the plain href, so a single observation behaves like a normal link.)
observation_link <- function(label, observation_ids) {
  observation_ids <- as.character(observation_ids[!is.na(observation_ids)])
  label <- html_escape(as.character(label))
  if (length(observation_ids) == 0) return(label)
  paste0(
    "<a href=\"https://www.inaturalist.org/observations/", observation_ids[1],
    "\" target=\"_blank\" rel=\"noopener\" data-obs=\"", paste(observation_ids, collapse = ","),
    "\" onclick=\"return openAllObservations(this)\">", label, "</a>"
  )
}

user_link <- function(user_logins) {
  paste0(
    "<a href=\"https://www.inaturalist.org/people/", html_escape(user_logins),
    "\" target=\"_blank\" rel=\"noopener\">", html_escape(user_logins), "</a>"
  )
}

format_sheet_number <- function(value, digits = 1) {
  if_else(is.na(value), "-", as.character(round(value, digits)))
}

sheet_style <- r"(
  @page { size: A4; margin: 12mm; }
  body { font-family: Arial, Helvetica, sans-serif; font-size: 10pt; color: #000; margin: 0 auto; max-width: 190mm; }
  h1 { font-size: 15pt; margin: 0 0 6px 0; }
  h2 { font-size: 12pt; margin: 14px 0 4px 0; }
  table { border-collapse: collapse; width: 100%; margin-bottom: 8px; }
  th, td { border: 1px solid #000; padding: 3px 6px; text-align: left; vertical-align: middle; }
  th { background: #eee; }
  table.header th { width: 18%; }
  td.num { text-align: right; }
  td.center { text-align: center; }
  tr { page-break-inside: avoid; }
  thead { display: table-header-group; }
  a { color: #0b4a8f; -webkit-print-color-adjust: exact; print-color-adjust: exact; }

  /* species list: two side-by-side tables, tight rows */
  .species-columns { display: flex; gap: 4mm; }
  .species-columns > div { flex: 1; min-width: 0; }
  table.species { table-layout: fixed; margin-bottom: 0; }
  table.species th, table.species td { font-size: 8pt; padding: 0 3px; height: 4.8mm; line-height: 1.15; }
  table.species th { font-size: 7pt; text-align: center; }
  table.species td.gf { font-weight: bold; text-align: center; padding: 0; }
  table.species td.species-name { font-style: italic; overflow: hidden; white-space: nowrap; }
  table.species td.num { text-align: center; }

  /* last page */
  .last-page { page-break-before: always; }
  .summary-block { page-break-inside: avoid; break-inside: avoid; }
  .bam-columns { display: flex; gap: 6mm; align-items: flex-start; }
  .bam-columns > div:first-child { flex: 0 0 48%; }
  .bam-columns > div:last-child { flex: 1; }
  table.bam th, table.bam td { height: 6.5mm; }
  table.bam th.rowgroup { width: 28%; }
  table.bam td.na { color: #888; text-align: center; }
  table.bam tr.section-start > * { border-top: 2px solid #000; }
  table.vi-box { margin-top: 12mm; }
  table.vi-box td { border: 3px solid #000; font-size: 24pt; font-weight: bold; padding: 8px 14px; }
  table.vi-box td.score { text-align: center; }
  table.vi-box td.note { font-size: 9pt; font-weight: normal; width: 28%; }

  /* option 3: restoration and impact assessment scores side by side */
  h3 { font-size: 11pt; margin: 4px 0; }
  .method-columns { display: flex; gap: 6mm; align-items: flex-start; }
  .method-columns > div { flex: 1; min-width: 0; }
  .method-columns table.vi-box { margin-top: 6mm; }
  .method-columns table.vi-box td { font-size: 18pt; padding: 6px 8px; }
  .method-columns table.vi-box td.note { font-size: 8pt; }

  /* exotics page(s): each starts on a new page after the VI score page */
  .exotics-page { page-break-before: always; }
)"

sheet_script <- r"(
  function openAllObservations(link) {
    var observationIds = link.dataset.obs.split(",");
    if (observationIds.length < 2) return true;
    observationIds.forEach(function (id) {
      window.open("https://www.inaturalist.org/observations/" + id, "_blank");
    });
    return false;
  }
)"

# Plain (single URL) link
external_link <- function(label, url) {
  paste0("<a href=\"", html_escape(url), "\" target=\"_blank\" rel=\"noopener\">", html_escape(label), "</a>")
}

# Page-fill estimates for the species list, in table rows per column (measured from a Safari
# print of the TG sheet; adjust here if the layout drifts). The list is padded with blank rows
# so it runs to the bottom of the page, and the last-page tables follow it directly if they fit.
rows_per_column_page_1    <- 42  # rows that fit under the header block on page 1
rows_per_column_full_page <- 51  # rows that fit on a later page
rows_per_column_summary   <- 38  # height of the last-page tables, in row equivalents
rows_per_column_exotics   <- 48  # rows per column on each exotics page (full page less the heading); not yet measured, adjust after a test print

# Growth form codes (TG, SG...) taken from the brackets in BioNet's primaryGrowthFormGroup,
# named by growth form group as used in growth_form_order.
growth_form_codes <- growth_form %>%
  distinct(primaryGrowthFormGroup) %>%
  transmute(
    growth_form = str_remove(growth_form_to_benchmark_col(primaryGrowthFormGroup), " richness"),
    code = str_match(primaryGrowthFormGroup, "\\(([^)]+)\\)")[, 2]
  ) %>%
  filter(growth_form %in% growth_form_order, !is.na(code)) %>%
  distinct(growth_form, .keep_all = TRUE) %>%
  { set_names(.$code, .$growth_form) }

if (length(growth_form_codes) < length(growth_form_order)) {
  warning("Growth form codes not found in growth_form for every group; missing ones show as '?'")
}

# PCT lookup from the NSW State Vegetation Type Map (SVTM), via SEED's ArcGIS REST services.
# Layer 3 ("Plant Community Type with labels") is the polygon layer of each service; the
# query is a point-in-polygon lookup. Names are checked at run time (see query_svtm_pct).
svtm_services <- c(
  "modelled extant" = "https://mapprod3.environment.nsw.gov.au/arcgis/rest/services/VIS/SVTM_NSW_Extant_PCT/MapServer",
  "modelled pre-1750" = "https://mapprod3.environment.nsw.gov.au/arcgis/rest/services/VIS/SVTM_NSW_1750_PCT/MapServer"
)
svtm_pct_layer <- 3

# Returns the PCT ID mapped at the point, or NA if no PCT is mapped there.
query_svtm_pct <- function(service_url, latitude, longitude) {
  response <- request(paste0(service_url, "/", svtm_pct_layer, "/query")) %>%
    req_url_query(
      geometry = paste0(longitude, ",", latitude), geometryType = "esriGeometryPoint",
      inSR = 4326, spatialRel = "esriSpatialRelIntersects",
      outFields = "*", returnGeometry = "false", f = "json"
    ) %>%
    req_perform() %>%
    resp_body_json()
  
  if (!is.null(response$error)) stop("SVTM query failed: ", response$error$message)
  if (length(response$features) == 0) return(NA_real_)
  
  returned_attributes <- response$features[[1]]$attributes
  pct_id_field <- names(returned_attributes)[str_detect(tolower(names(returned_attributes)), "^pct_?id$")]
  if (length(pct_id_field) == 0) {
    stop("No PCT ID field in the SVTM response. Fields returned: ", paste(names(returned_attributes), collapse = ", "))
  }
  suppressWarnings(as.numeric(returned_attributes[[pct_id_field[1]]]))
}

lookup_pct_from_svtm <- function(latitude, longitude) {
  if (is.na(latitude) || is.na(longitude)) {
    stop("The anchor observation has no coordinates, so the PCT can't be looked up. Fill in its chosen PCT field instead.")
  }
  for (source_name in names(svtm_services)) {
    pct_found <- query_svtm_pct(svtm_services[[source_name]], latitude, longitude)
    if (!is.na(pct_found) && pct_found > 0) return(list(pct_id = pct_found, source = source_name))
  }
  stop("No PCT is mapped at the anchor observation's location (extant or pre-1750). Fill in its chosen PCT field instead.")
}

# Calculate VI for one site ----

calculate_vi <- function(site_name = NULL) {
  
  # Ask which observation field holds the site codes (default = last one used).
  saved_field_name <- if (file.exists(site_field_default_file)) str_trim(read_lines(site_field_default_file, n_max = 1)) else ""
  if (length(saved_field_name) == 0 || saved_field_name == "") {
    site_field_name <- str_trim(readline("iNat observation field that holds your site codes: "))
  } else {
    entered_field_name <- str_trim(readline(paste0("Observation field [", saved_field_name, "] (Enter to keep, or type a different one): ")))
    site_field_name <- if (entered_field_name == "") saved_field_name else entered_field_name
  }
  if (site_field_name == "") stop("No observation field entered")
  
  # Look the field up first, so a mistyped name is never saved as the default
  site_field_id <- lookup_observation_field_id(site_field_name)
  write_lines(site_field_name, site_field_default_file)
  
  # Ask what the VI is for. Restoration leaves cultivated and locally introduced plants out of species richness (composition)
  # and out of the tree regeneration check; impact assessment counts them; curiosity gives both.
  cat(
    "\n For handling native plantings and NSW-native-but-locally-introduced taxa - the VI can be calculated",
    "\n differently to include or exclude these from the species richness and tree-regen scoring.",
    "\n For restoration projects, the program author believes that vegetation integrity should", 
     "\n relate to native plants completing their lifecycles on a site. So when restoration is the goal",
    "\n I encourage a metric which scores spontaneous natives as more valuable than plantings", 
    "\n However, when the VI score calculation needs to follow the BAM, we must include these species",
    "\nSo, what are you calculating VI for?", 
    "\n  1. Restoration",
    "\n  2. Impact assessment or BOS work",
    "\n  3. Curiosity, please give me both numbers side by side\n"
  )
  purpose_choice <- str_trim(readline("Choose 1, 2 or 3: "))
  if (!purpose_choice %in% c("1", "2", "3")) stop("Enter 1, 2 or 3")
  methods_to_run <- switch(purpose_choice, "1" = "restoration", "2" = "impact assessment", "3" = c("restoration", "impact assessment"))
  show_ranges <- purpose_choice == "3"
  
  # Ask which site (value of that field) to score.
  if (is.null(site_name)) site_name <- readline("Site to calculate VI for (obs field value): ")
  if (site_name == "") stop("No site entered")
  
  inat_raw <- fetch_site_observations(site_name, site_field_name)
  
  #Wrangle and tidy ----
  
  # The chosen PCT field is optional (the PCT can be looked up instead), so make sure the column exists
  if (!"field:doorstep ecology vi data; chosen pct" %in% names(inat_raw)) {
    inat_raw[["field:doorstep ecology vi data; chosen pct"]] <- NA_real_
  }
  
  # Rename long iNat Observation Field names to short ones for readability
  inat_raw <- inat_raw %>%
    rename(
      site          = all_of(paste0("field:", tolower(site_field_name))),
      pct_id        = `field:doorstep ecology vi data; chosen pct`,
      foliage_cover = `field:doorstep ecology vi data; foliage cover`,
      litter_cover  = `field:doorstep ecology vi data; litter cover`,
      log_length    = `field:doorstep ecology vi data; log length (m)`,
      dbh_class     = `field:doorstep ecology vi data; tree stem size class (dbh)`
    )
  
  ## Anchor observation and PCT (resolved before dedup, as the dedup needs the large tree threshold) ----
  
  plotwide_data <- inat_raw %>% #"plotwide_data" refers largely to components of the function score which are not necessarily related to an individual plant, but which for the purposes of our pipeline get tied by convention to the largest tree on-site.
    filter(!is.na(site), !is.na(litter_cover), !is.na(log_length), !is.na(foliage_cover) | !is.na(dbh_class)) %>%
    arrange(desc(time_observed_at)) %>% # the anchor is the most recent obs with litter cover and log length filled in; its chosen PCT may be blank (then it's looked up)
    group_by(site) %>%
    slice(1) %>%
    ungroup() %>%
    select(site, pct_id, litter_cover, log_length, latitude, longitude, coordinates_obscured, id, user_login, observed_date)
  
  # The PCT on the anchor observation (manual) wins. If it's blank, look it up from the NSW State
  # Vegetation Type Map at the anchor's coordinates: extant map first, then the modelled pre-1750 map.
  if (is.na(plotwide_data$pct_id[1])) {
    if (isTRUE(plotwide_data$coordinates_obscured[1])) {
      warning("The anchor observation's coordinates are obscured, so the PCT lookup may land in the wrong polygon")
    }
    svtm_result <- lookup_pct_from_svtm(plotwide_data$latitude[1], plotwide_data$longitude[1])
    plotwide_data$pct_id[1] <- svtm_result$pct_id
    pct_source <- svtm_result$source
  } else {
    pct_source <- "assigned manually"
  }
  if (!as.numeric(plotwide_data$pct_id[1]) %in% benchmark_avg$pct_id) {
    stop("PCT ", plotwide_data$pct_id[1], " (", pct_source, ") has no benchmarks in the benchmarks table")
  }
  
  site_pct <- plotwide_data %>%
    select(site, pct_id) %>%
    mutate(pct_id = as.numeric(pct_id))
  
  # DBH classes at or above the PCT's large tree threshold; these skip the dedup below
  large_tree_threshold_cm <- benchmark_avg %>%
    filter(pct_id == site_pct$pct_id[1]) %>%
    pull(`Large Tree Threshold Size`) %>%
    first()
  large_tree_classes <- dbh_class_lookup %>%
    filter(class_lower >= large_tree_threshold_cm) %>%
    pull(dbh_class)
  
  ## Create inat_cleaned ----
  # Repeat observations of the same species (and DBH class) collapse to one row, except
  # large trees, where every observation is kept so each is counted as its own tree.
  inat_cleaned <- inat_raw %>%
    filter(!is.na(foliage_cover) | !is.na(dbh_class)) %>%
    mutate(
      cultivated = captive %in% TRUE,  # iNat's captive/cultivated flag; missing is treated as not cultivated
      introduced_locally = introduced %in% TRUE,  # listed as introduced at the site's location; missing is treated as not introduced
      excluded_in_restoration = cultivated | introduced_locally,
      large_tree_id = if_else(dbh_class %in% large_tree_classes, as.numeric(id), NA_real_)
    ) %>%
    arrange(desc(time_observed_at)) %>%
    distinct(site, scientific_name, dbh_class, large_tree_id, cultivated, .keep_all = TRUE) %>%  # a cultivated and a spontaneous record of the same species are both kept
    group_by(site, scientific_name) %>%
    mutate(foliage_cover = if_else(time_observed_at == max(time_observed_at), foliage_cover, NA_real_)) %>%
    ungroup() %>%
    select(
      id,
      user_login,
      observed_date,
      site,
      time_observed_at,
      scientific_name,
      pct_id,
      foliage_cover,
      litter_cover,
      log_length,
      dbh_class,
      captive,
      cultivated,
      introduced_locally,
      excluded_in_restoration,
      taxon_id,
      latitude,
      longitude,
      coordinates_obscured
    )
  
  ## Join iNat Observations with BioNet Growth Forms (3-Tier) ----
  
  # TIER 1: Join direct matches between iNat_cleaned and growth_form
  taxa_matched_direct <- inat_cleaned %>%
    mutate(
      lookup_name = if_else(
        !str_detect(scientific_name, "\\s"),
        paste0(scientific_name, " spp."),
        scientific_name
      )
    ) %>%
    left_join(bionet_lookup, by = c("lookup_name" = "scientificName")) %>%
    select(-lookup_name)
  
  # TIER 2: Resolve misaligned taxa using APCalign 
  unmatched_taxa <- taxa_matched_direct %>%
    filter(is.na(benchmark_col)) %>%
    pull(scientific_name)
  
  if (length(unmatched_taxa) > 0) {
    apc_lookup <- create_taxonomic_update_lookup(taxa = unmatched_taxa) %>%
      select(original_name, accepted_name)
    
    taxa_matched_apc <- taxa_matched_direct %>%
      left_join(apc_lookup, by = c("scientific_name" = "original_name")) %>%
      left_join(bionet_lookup, by = c("accepted_name" = "scientificName"), suffix = c("", "_apc")) %>%
      mutate(benchmark_col = coalesce(benchmark_col, benchmark_col_apc)) %>%
      select(-accepted_name, -any_of("benchmark_col_apc"))
  } else {
    taxa_matched_apc <- taxa_matched_direct
  }
  
  # TIER 3: Manually assign growth-form groups to taxa not captured by the above
  if (file.exists(bespoke_file) && file.info(bespoke_file)$size > 0) {
    bespoke_gf <- read_csv(bespoke_file, col_types = cols(.default = "c")) %>%
      select(1:2) %>%
      setNames(c("scientific_name", "benchmark_col"))
  } else {
    bespoke_gf <- tibble(scientific_name = character(), benchmark_col = character())
  }
  
  inat_joined <- taxa_matched_apc %>%
    left_join(bespoke_gf, by = "scientific_name", suffix = c("", "_bespoke")) %>%
    mutate(benchmark_col = coalesce(benchmark_col, benchmark_col_bespoke)) %>%
    select(-any_of("benchmark_col_bespoke"))
  
  unmatched_species <- inat_joined %>%
    filter(is.na(benchmark_col)) %>%
    distinct(scientific_name) %>%
    pull(scientific_name)
  
  if (length(unmatched_species) > 0 && interactive()) {
    growth_form_options <- growth_form %>%
      pull(primaryGrowthFormGroup) %>%
      na.omit() %>%
      unique() %>%
      sort()
    
    new_entries <- tibble(scientific_name = character(), benchmark_col = character())
    
    cat("\n=======================================================\n")
    cat("Unmatched taxa detected. Please assign a Growth Form:\n")
    cat("=======================================================\n")
    
    for (taxon in unmatched_species) {
      choice <- menu(growth_form_options, title = paste0("\nSelect Growth Form Group for: ", taxon))
      if (choice > 0) {
        bench_choice <- growth_form_to_benchmark_col(growth_form_options[choice])
        new_entries <- bind_rows(
          new_entries,
          tibble(scientific_name = taxon, benchmark_col = bench_choice)
        )
      }
    }
    
    if (nrow(new_entries) > 0) {
      file_exists <- file.exists(bespoke_file) && file.info(bespoke_file)$size > 0
      write_csv(new_entries, bespoke_file, append = file_exists)
      
      inat_joined <- inat_joined %>%
        left_join(new_entries, by = "scientific_name", suffix = c("", "_new")) %>%
        mutate(benchmark_col = coalesce(benchmark_col, benchmark_col_new)) %>%
        select(-any_of("benchmark_col_new"))
    }
  }
  
  # Extract some VI score components ----
  
  # Individual tree structure data (one row per individual tree per site, identified by its own dbh_class), for the tree stem size class counts.
  tree_stem_data <- inat_joined %>%
    filter(!is.na(site), !is.na(dbh_class)) %>%
    select(site, scientific_name, dbh_class, cultivated, introduced_locally, excluded_in_restoration, id, user_login, observed_date)
  
  # Composition Condition Score (BAM Equations 16-18, average rainfall year) ----
  
  # --- Composition: cumulative species richness per growth form group ---
  # A species whose current foliage cover is 0 (no above-ground parts) doesn't count
  # towards richness. Only one row per site x species keeps a non-NA foliage_cover
  # (see inat_cleaned), so a 0 here is that species' current cover.
  # With exclude_flagged = TRUE (restoration), a species also doesn't count if every
  # one of its records is cultivated or listed as introduced at the site's location. complete() fills in any growth form group with zero
  # observed richness, and keeps the site even if nothing is left to count.
  calculate_composition_detail <- function(exclude_flagged) {
    inat_joined %>%
      filter(!is.na(site), !is.na(benchmark_col)) %>%
      group_by(site, scientific_name) %>%
      filter(!any(foliage_cover == 0, na.rm = TRUE), !(exclude_flagged && all(excluded_in_restoration))) %>%
      ungroup() %>%
      distinct(site, benchmark_col, scientific_name) %>%
      count(site, benchmark_col) %>%
      rename(growth_form = benchmark_col, observed = n) %>%
      complete(site = site_pct$site, growth_form = richness_cols, fill = list(observed = 0)) %>%
      left_join(site_pct, by = "site") %>%
      left_join(benchmark_richness, by = c("pct_id", "growth_form")) %>%
      growth_form_condition_detail()
  }
  
  # One set of composition results per method being run, named by method, e.g. composition_detail_by_method[["restoration"]]
  composition_detail_by_method <- map(set_names(methods_to_run), ~ calculate_composition_detail(exclude_flagged = (.x == "restoration")))
  
  composition_scores_by_method <- map(composition_detail_by_method, function(detail) {
    detail %>%
      growth_form_condition_score() %>%
      rename(composition_score = score)
  })
  
  # One formatted table per site per method, e.g. composition_tables_by_method[["restoration"]][["TG"]]
  composition_tables_by_method <- map(composition_detail_by_method, function(detail) {
    unique(detail$site) %>%
      set_names() %>%
      map(~ format_condition_table(detail, .x))
  })
  
  # --- Structure: cumulative foliage cover per growth form group ---
  # Only one row per site x species keeps a non-NA foliage_cover value (see
  # inat_cleaned), so summing across all rows per growth form still counts each
  # species' current cover exactly once, even for tree species with several
  # individual-tree rows.
  cover_raw <- inat_joined %>%
    filter(!is.na(site), !is.na(benchmark_col), !is.na(foliage_cover)) %>%
    mutate(cover_col = str_replace(benchmark_col, "richness$", "cover")) %>%
    group_by(site, cover_col) %>%
    summarise(cover = sum(foliage_cover), .groups = "drop") %>%
    pivot_wider(names_from = cover_col, values_from = cover, values_fill = 0)
  
  structure_detail <- cover_raw %>%
    pivot_longer(-site, names_to = "growth_form", values_to = "observed") %>%
    complete(site, growth_form = cover_cols, fill = list(observed = 0)) %>%
    left_join(site_pct, by = "site") %>%
    left_join(benchmark_cover, by = c("pct_id", "growth_form")) %>%
    growth_form_condition_detail()
  
  structure_scores <- structure_detail %>%
    growth_form_condition_score() %>%
    rename(structure_score = score)
  
  # One formatted table per site, e.g. structure_tables[["TG"]]
  structure_tables <- unique(structure_detail$site) %>%
    set_names() %>%
    map(~ format_condition_table(structure_detail, .x))
  
  # Function Condition Score (BAM Equations 19-22, static weights, Table 17) ----
  
  # Large trees, tree regeneration, and stem size classes are all derived from
  # individual tree observations (tree_stem_data). Under restoration rules, stems
  # under 5 cm only count as tree regeneration if at least one is neither cultivated nor introduced locally.
  calculate_function_tree_attributes <- function(exclude_flagged_regen) {
    tree_stem_data %>%
      left_join(dbh_class_lookup, by = "dbh_class") %>%
      left_join(site_pct, by = "site") %>%
      left_join(
        benchmark_avg %>%
          select(pct_id,
                 large_tree_threshold = `Large Tree Threshold Size`,
                 large_tree_benchmark = `No.of large trees(per 0.1ha)`),
        by = "pct_id"
      ) %>%
      group_by(site, large_tree_threshold, large_tree_benchmark) %>%
      summarise(
        observed_large_trees = sum(class_lower >= large_tree_threshold),
        tree_regen_present   = any(dbh_class == "under 5cm" & !(exclude_flagged_regen & excluded_in_restoration)),
        # stem size classes present, excluding regen (class_lower == 0) and
        # large trees (class_lower >= large_tree_threshold)
        num_stem_classes     = n_distinct(class_lower[class_lower > 0 & class_lower < large_tree_threshold]),
        .groups = "drop"
      ) %>%
      left_join(stem_class_score_table, by = c("large_tree_threshold", "num_stem_classes")) %>%
      transmute(
        site,
        ufs_large_trees  = unweighted_condition_score(observed_large_trees, large_tree_benchmark),
        ufs_tree_regen   = if_else(tree_regen_present, 100, 0),
        ufs_stem_classes
      )
  }
  
  # Length of logs and litter cover are plot-wide measurements, compared
  # directly against their benchmarks.
  function_plot_attributes <- plotwide_data %>%
    select(site, litter_cover, log_length) %>%
    left_join(site_pct, by = "site") %>%
    left_join(
      benchmark_avg %>%
        select(pct_id,
               log_benchmark = `Total length of fallen logs`,
               litter_benchmark = `Litter cover`),
      by = "pct_id"
    ) %>%
    transmute(
      site,
      ufs_logs   = unweighted_condition_score(log_length, log_benchmark),
      ufs_litter = unweighted_condition_score(litter_cover, litter_benchmark)
    )
  
  # Eq. 22: FCS = sum of each attribute's UFS x its static weight (Table 17).
  function_scores_by_method <- map(set_names(methods_to_run), function(method) {
    function_plot_attributes %>%
      left_join(calculate_function_tree_attributes(exclude_flagged_regen = (method == "restoration")), by = "site") %>%
      mutate(
        function_score =
          ufs_large_trees  * 0.35 +
          ufs_logs         * 0.20 +
          ufs_litter       * 0.15 +
          ufs_tree_regen   * 0.15 +
          ufs_stem_classes * 0.15
      )
  })
  
  # Vegetation Integrity Score (geometric mean of the three condition scores), one row per site per method ----
  
  vi_scores <- map_dfr(methods_to_run, function(method) {
    composition_scores_by_method[[method]] %>%
      left_join(structure_scores, by = "site") %>%
      left_join(function_scores_by_method[[method]] %>% select(site, function_score), by = "site") %>%
      mutate(
        vi_method = method,
        vi_score = (composition_score * structure_score * function_score)^(1/3)
      ) %>%
      relocate(vi_method)
  })
  
  # Survey sheet data ----
  
  # One row per species at the site, taken from its current observation: the most
  # recent one with foliage cover filled in (or the most recent one if none has it).
  species_current <- inat_joined %>%
    filter(!is.na(site)) %>%
    arrange(desc(!is.na(foliage_cover)), desc(time_observed_at)) %>%
    group_by(scientific_name) %>%
    slice(1) %>%
    ungroup() %>%
    mutate(growth_form_label = if_else(
      is.na(benchmark_col), "Unassigned growth form", str_remove(benchmark_col, " richness")
    )) %>%
    select(scientific_name, growth_form_label, benchmark_col, foliage_cover, captive, taxon_id, id, user_login, observed_date)
  
  # Observations whose data went into the score: current species observations, the
  # plot-wide (anchor) observation, and the individual tree observations.
  scoring_obs <- bind_rows(
    species_current %>% filter(!is.na(benchmark_col)) %>% select(id, user_login, observed_date),
    plotwide_data %>% select(id, user_login, observed_date),
    tree_stem_data %>% select(id, user_login, observed_date)
  ) %>%
    distinct(id, .keep_all = TRUE)
  
  date_range <- range(scoring_obs$observed_date, na.rm = TRUE)
  date_range_text <- if (date_range[1] == date_range[2]) {
    format(date_range[1], "%d %b %Y")
  } else {
    paste(format(date_range[1], "%d %b %Y"), "to", format(date_range[2], "%d %b %Y"))
  }
  
  recorder_logins <- sort(unique(na.omit(scoring_obs$user_login)))
  
  chosen_pct <- site_pct$pct_id[1]
  chosen_pct_name <- benchmarks %>%
    filter(`Plant Community Type ID(PCT ID)` == chosen_pct) %>%
    pull(`PCT Name`) %>%
    first()
  
  anchor_obs_id <- plotwide_data$id[1]
  anchor_species <- inat_raw %>% filter(id == anchor_obs_id) %>% pull(scientific_name) %>% first()
  anchor_species_label <- if_else(str_detect(anchor_species, "\\s"), anchor_species, paste0(anchor_species, " sp."))
  pct_benchmarks <- benchmark_avg %>% filter(pct_id == chosen_pct)
  
  # Header links
  field_url <- paste0("https://www.inaturalist.org/observation_fields/", site_field_id)
  survey_id_url <- paste0(
    "https://www.inaturalist.org/observations?verifiable=any&field:",
    URLencode(tolower(site_field_name)), "=", URLencode(site_name, reserved = TRUE)
  )
  
  # Species list ----
  
  growth_form_groups <- c(growth_form_order, if ("Unassigned growth form" %in% species_current$growth_form_label) "Unassigned growth form")
  
  blank_row_cells <- "<td class=\"species-name\"></td><td class=\"num\"></td><td class=\"check\"></td>"
  
  # Explore search (grid view) of every observation of one taxon within this survey ID.
  species_search_url <- function(taxon_id) {
    paste0(
      "https://www.inaturalist.org/observations?taxon_id=", taxon_id, "&verifiable=any&field:",
      URLencode(site_field_name), "=", URLencode(site_name, reserved = TRUE)
    )
  }
  
  # One row per table row: each group's species (with the group's GF code on every species row),
  # then 5 blank rows (no GF code) for newly found species.
  sheet_rows <- map_dfr(growth_form_groups, function(group_name) {
    group_species <- species_current %>%
      filter(growth_form_label == group_name) %>%
      arrange(scientific_name)
    
    group_code <- replace_na(unname(growth_form_codes[group_name]), "?")
    
    species_cells <- pmap_chr(
      group_species %>% select(scientific_name, id, foliage_cover, captive, taxon_id),
      function(scientific_name, id, foliage_cover, captive, taxon_id) {
        display_name <- if_else(str_detect(scientific_name, "\\s"), scientific_name, paste0(scientific_name, " sp."))
        if (isTRUE(captive)) display_name <- paste0(display_name, " (cultivated)")
        paste0(
          "<td class=\"species-name\">",
          if (is.na(taxon_id)) html_escape(display_name) else external_link(display_name, species_search_url(taxon_id)),
          "</td>",
          "<td class=\"num\">", observation_link(if_else(is.na(foliage_cover), "-", as.character(foliage_cover)), id), "</td>",
          "<td class=\"check\"></td>"
        )
      }
    )
    
    # Blank rows after the group: 3 if it has 3 or fewer species, as many as it has species for 4-5, otherwise 5
    blank_row_count <- min(5, max(3, length(species_cells)))
    
    tibble(
      gf_code = c(rep(group_code, length(species_cells)), rep("", blank_row_count)),
      cells   = c(species_cells, rep(blank_row_cells, blank_row_count))
    )
  })
  
  # Work out how many rows each column needs so the list runs to the bottom of the page. If the
  # last-page tables still fit on the page the list ends on, they follow it directly (with the
  # blank rows above them); otherwise the list is padded to the page bottom and they start a new page.
  summary_rows <- rows_per_column_summary + if (show_ranges) 3 else 0  # option 3 adds a label line to the score tables
  rows_per_column_needed <- ceiling(nrow(sheet_rows) / 2)
  rows_on_earlier_pages <- 0
  page_capacity <- rows_per_column_page_1
  repeat {
    if (rows_per_column_needed <= rows_on_earlier_pages + page_capacity - summary_rows) {
      rows_per_column <- rows_on_earlier_pages + page_capacity - summary_rows
      summary_starts_new_page <- FALSE
      break
    }
    if (rows_per_column_needed <= rows_on_earlier_pages + page_capacity) {
      rows_per_column <- rows_on_earlier_pages + page_capacity
      summary_starts_new_page <- TRUE
      break
    }
    rows_on_earlier_pages <- rows_on_earlier_pages + page_capacity
    page_capacity <- rows_per_column_full_page
  }
  
  # Give it nice padding for filling in later
  left_rows  <- sheet_rows[seq_len(min(rows_per_column, nrow(sheet_rows))), ]
  right_rows <- sheet_rows[-seq_len(min(rows_per_column, nrow(sheet_rows))), ]
  right_rows <- right_rows[cumsum(right_rows$cells != blank_row_cells) > 0, ]
  pad_to_column_height <- function(column_rows) {
    bind_rows(column_rows, tibble(gf_code = "", cells = rep(blank_row_cells, rows_per_column - nrow(column_rows))))
  }
  sheet_rows <- bind_rows(pad_to_column_height(left_rows), pad_to_column_height(right_rows))
  
  species_half_html <- function(half_rows) {
    c(
      "<div><table class=\"species\">",
      "<colgroup><col style=\"width:8mm\"><col><col style=\"width:10mm\"><col style=\"width:11mm\"></colgroup>",
      "<thead><tr><th>GF</th><th>Species</th><th>Cover (%)</th><th>Manual cover (%)</th></tr></thead>",
      "<tbody>",
      paste0("<tr><td class=\"gf\">", html_escape(half_rows$gf_code), "</td>", half_rows$cells, "</tr>"),
      "</tbody></table></div>"
    )
  }
  
  species_table_html <- c(
    "<div class=\"species-columns\">",
    species_half_html(sheet_rows[seq_len(rows_per_column), ]),
    species_half_html(sheet_rows[-seq_len(rows_per_column), ]),
    "</div>"
  )
  
  # Species that are not a part of the VI score: species at the site with no foliage cover or DBH class logged on any of their observations ----
  
  # One row per species, from its most recent observation (for the link and cultivated flag).
  # A species with a cover value on any observation (including 0), or a DBH class on any
  # observation, is left out, as it's already on the VI species list.
  exotic_species <- inat_raw %>%
    filter(!is.na(site), !is.na(scientific_name)) %>%
    arrange(desc(time_observed_at)) %>%
    group_by(scientific_name) %>%
    filter(all(is.na(foliage_cover)), all(is.na(dbh_class))) |> 
    slice(1) %>%
    ungroup() %>%
    arrange(scientific_name) %>%
    select(scientific_name, taxon_id, captive)
  
  exotic_blank_cells <- "<td class=\"species-name\"></td>"
  
  exotic_species_cells <- pmap_chr(
    exotic_species,
    function(scientific_name, taxon_id, captive) {
      display_name <- if_else(str_detect(scientific_name, "\\s"), scientific_name, paste0(scientific_name, " sp."))
      if (isTRUE(captive)) display_name <- paste0(display_name, " (cultivated)")
      paste0(
        "<td class=\"species-name\">",
        if (is.na(taxon_id)) html_escape(display_name) else external_link(display_name, species_search_url(taxon_id)),
        "</td>"
      )
    }
  )
  
  # Layout: columns needed = species / rows per column.
  # Up to 2 columns: 2 columns on one page. 3 columns: 3 columns on one page.
  # 4 columns: 2 columns over two pages. Beyond that, as few pages as possible,
  # using 3 columns per page only where 2 per page wouldn't be enough.
  exotic_columns_needed <- max(1, ceiling(length(exotic_species_cells) / rows_per_column_exotics))
  exotic_page_count <- ceiling(exotic_columns_needed / 3)
  exotic_columns_per_page <- if (2 * exotic_page_count >= exotic_columns_needed) 2 else 3
  
  # Pad with blank rows so every column runs to the bottom of its page
  exotic_slots_per_page <- exotic_columns_per_page * rows_per_column_exotics
  exotic_rows <- c(
    exotic_species_cells,
    rep(exotic_blank_cells, exotic_page_count * exotic_slots_per_page - length(exotic_species_cells))
  )
  
  exotic_column_html <- function(column_rows) {
    c(
      "<div><table class=\"species\">",
      "<tbody>",
      paste0("<tr>", column_rows, "</tr>"),
      "</tbody></table></div>"
    )
  }
  
  exotics_html <- map(seq_len(exotic_page_count), function(page_number) {
    first_slot_on_page <- (page_number - 1) * exotic_slots_per_page
    column_html <- map(seq_len(exotic_columns_per_page), function(column_number) {
      first_row_in_column <- first_slot_on_page + (column_number - 1) * rows_per_column_exotics
      exotic_column_html(exotic_rows[first_row_in_column + seq_len(rows_per_column_exotics)])
    })
    c(
      "<div class=\"exotics-page\">",
      paste0("<h2>Taxa which were not included in VI calculation", if (page_number > 1) " (continued)", "</h2>"),
      "<div class=\"species-columns\">",
      unlist(column_html),
      "</div>",
      "</div>"
    )
  }) %>%
    unlist()
  
  # Last page: left table (400 m2 plot), richness and cover sums with percent of benchmark ----
  
  bam_group_labels <- c("Trees", "Shrubs", "Grasses etc.", "Forbs", "Ferns", "Other")
  
  # Two cells per row: "observed (benchmark)", then observed as a percentage of the benchmark.
  summed_value_cells <- function(observed, benchmark) {
    percent_of_benchmark <- if_else(!is.na(benchmark) & benchmark > 0, paste0(format_sheet_number(100 * observed / benchmark), "%"), "-")
    paste0(
      "<td class=\"num\">", format_sheet_number(observed), " (", format_sheet_number(benchmark), ")</td>",
      "<td class=\"num\">", percent_of_benchmark, "</td>"
    )
  }
  
  # Option 3: richness as a range, from restoration (cultivated and locally introduced plants excluded) up to impact assessment (all plants).
  # If the two counts are the same, the plain single value is shown.
  summed_value_range_cells <- function(observed_low, observed_high, benchmark) {
    if (observed_low == observed_high) return(summed_value_cells(observed_high, benchmark))
    percent_range <- if_else(
      !is.na(benchmark) & benchmark > 0,
      paste0(format_sheet_number(100 * observed_low / benchmark), "%-", format_sheet_number(100 * observed_high / benchmark), "%"),
      "-"
    )
    paste0(
      "<td class=\"num\">", format_sheet_number(observed_low), "-", format_sheet_number(observed_high), " (", format_sheet_number(benchmark), ")</td>",
      "<td class=\"num\">", percent_range, "</td>"
    )
  }
  
  group_summary <- map(growth_form_order, function(group_name) {
    richness_label <- paste(group_name, "richness")
    cover_row      <- structure_detail %>% filter(growth_form == paste(group_name, "cover"))
    richness_cells_for_group <- if (show_ranges) {
      low_row  <- composition_detail_by_method[["restoration"]] %>% filter(growth_form == richness_label)
      high_row <- composition_detail_by_method[["impact assessment"]] %>% filter(growth_form == richness_label)
      summed_value_range_cells(low_row$observed, high_row$observed, high_row$benchmark)
    } else {
      richness_row <- composition_detail_by_method[[1]] %>% filter(growth_form == richness_label)
      summed_value_cells(richness_row$observed, richness_row$benchmark)
    }
    list(
      richness = richness_cells_for_group,
      cover    = summed_value_cells(cover_row$observed, cover_row$benchmark)
    )
  })
  richness_cells <- map_chr(group_summary, "richness")
  cover_cells    <- map_chr(group_summary, "cover")
  
  left_table_html <- c(
    "<table class=\"bam\">",
    "<thead><tr><th colspan=\"2\">BAM Attribute (400 m&sup2; plot)</th><th>Sum values (benchmark)</th><th>Plot value as a percentage of the benchmark</th></tr></thead><tbody>",
    paste0("<tr><th class=\"rowgroup\" rowspan=\"6\">Count of Native Richness</th><th>", bam_group_labels[1], "</th>", richness_cells[1], "</tr>"),
    paste0("<tr><th>", bam_group_labels[-1], "</th>", richness_cells[-1], "</tr>"),
    paste0("<tr class=\"section-start\"><th class=\"rowgroup\" rowspan=\"6\">Sum of Cover of native vascular plants by growth form group</th><th>", bam_group_labels[1], "</th>", cover_cells[1], "</tr>"),
    paste0("<tr><th>", bam_group_labels[-1], "</th>", cover_cells[-1], "</tr>"),
    "</tbody></table>"
  )
  
  # Last page: right table (1000 m2 plot), stem size classes present, then plot-wide logs and litter ----
  
  large_tree_threshold <- pct_benchmarks$`Large Tree Threshold Size`
  tree_rows <- tree_stem_data %>% left_join(dbh_class_lookup, by = "dbh_class")
  
  # Stems under 5 cm are present but all cultivated or introduced locally: flagged where the restoration rule is in play (options 1 and 3)
  regen_rows <- tree_rows %>% filter(dbh_class == "under 5cm")
  flag_cultivated_only_regen <- purpose_choice != "2" && nrow(regen_rows) > 0 && all(regen_rows$excluded_in_restoration)
  regen_flag_label <- if (any(regen_rows$introduced_locally)) "Yes (cultivated or introduced only)" else "Yes (cultivated only)"
  
  dbh_labels <- c(
    "under 5cm" = "< 5 cm", "5-9cm" = "5 – 9 cm", "10-19cm" = "10 – 19 cm", "20-29cm" = "20 – 29 cm",
    "30-49cm" = "30 – 49 cm", "50-79cm" = "50 – 79 cm", "80cm plus" = "80 + cm"
  )
  
  dbh_rows <- map_chr(rev(dbh_class_lookup$dbh_class), function(this_dbh_class) {
    class_ids   <- tree_rows %>% filter(dbh_class == this_dbh_class) %>% pull(id)
    class_lower <- dbh_class_lookup$class_lower[dbh_class_lookup$dbh_class == this_dbh_class]
    row_label   <- paste0(dbh_labels[[this_dbh_class]], if (isTRUE(class_lower == large_tree_threshold)) " (large tree threshold)" else "")
    paste0(
      "<tr><th>", html_escape(row_label), "</th>",
      "<td class=\"center\">", if (length(class_ids) > 0) observation_link(if (this_dbh_class == "under 5cm" && flag_cultivated_only_regen) regen_flag_label else "Yes", class_ids) else "No", "</td>",
      if (this_dbh_class == "under 5cm") "<td class=\"na\">n/a</td>" else "<td></td>",
      "</tr>"
    )
  })
  
  plot_attribute_rows <- c(
    paste0("<tr><th>Number of large trees</th><td class=\"center\" colspan=\"2\">",
           observation_link(paste0(sum(tree_rows$class_lower >= large_tree_threshold), " (", format_sheet_number(pct_benchmarks$`No.of large trees(per 0.1ha)`), ")"), tree_rows$id[tree_rows$class_lower >= large_tree_threshold]),
           "</td></tr>"),
    paste0("<tr><th>Length of logs (m)</th><td class=\"center\" colspan=\"2\">",
           observation_link(paste0(format_sheet_number(plotwide_data$log_length[1]), " (", format_sheet_number(pct_benchmarks$`Total length of fallen logs`), ")"), anchor_obs_id),
           "</td></tr>"),
    paste0("<tr><th>Litter cover average (20m x 50m area)</th><td class=\"center\" colspan=\"2\">",
           observation_link(paste0(format_sheet_number(plotwide_data$litter_cover[1]), " (", format_sheet_number(pct_benchmarks$`Litter cover`), ")"), anchor_obs_id),
           "</td></tr>")
  )
  
  right_table_html <- c(
    "<table class=\"bam\">",
    "<thead><tr><th colspan=\"3\">BAM Attribute (1000 m&sup2; plot)</th></tr><tr><th>DBH</th><th>Size class present?</th><th># Stems with hollows</th></tr></thead><tbody>",
    dbh_rows,
    plot_attribute_rows,
    "</tbody></table>"
  )
  
  # Component scores table and big VI score box for one method
  method_scores_html <- function(method) {
    site_scores <- vi_scores %>% filter(site == site_name, vi_method == method)
    c(
      "<table><thead><tr><th>Composition</th><th>Structure</th><th>Function</th></tr></thead><tbody>",
      paste0("<tr><td class=\"num\">", format_sheet_number(site_scores$composition_score),
             "</td><td class=\"num\">", format_sheet_number(site_scores$structure_score),
             "</td><td class=\"num\">", format_sheet_number(site_scores$function_score), "</td></tr>"),
      "</tbody></table>",
      "<table class=\"vi-box\"><tr><td>VI score</td>",
      paste0("<td class=\"score\">", format_sheet_number(site_scores$vi_score), "</td>"),
      paste0("<td class=\"note\">(calculated ", calculated_on, " using benchmarks from PCT ", chosen_pct, ")</td></tr></table>")
    )
  }
  calculated_on <- paste0(as.integer(format(Sys.Date(), "%d")), format(Sys.Date(), "/%m/%y"))
  
  # Option 3 gives both methods side by side, each labelled; options 1 and 2 give a single set
  score_sections_html <- if (show_ranges) {
    c(
      "<div class=\"method-columns\">",
      map(methods_to_run, ~ c("<div>", paste0("<h3>", str_to_sentence(.x), "</h3>"), method_scores_html(.x), "</div>")) %>% unlist(),
      "</div>"
    )
  } else {
    method_scores_html(methods_to_run)
  }
  
  # Assemble the HTML sheet ----
  sheet_html <- c(
    "<!DOCTYPE html>",
    "<html lang=\"en\"><head><meta charset=\"utf-8\">",
    "<title>Doorstep Ecology VI scores from iNaturalist - survey sheet</title>",
    paste0("<style>", sheet_style, "</style>"),
    paste0("<script>", sheet_script, "</script>"),
    "</head><body>",
    "<h1>Doorstep Ecology VI scores from iNaturalist - survey sheet</h1>",
    "<table class=\"header\">",
    paste0("<tr><th>Observation field</th><td colspan=\"3\">", external_link(site_field_name, field_url), "</td></tr>"),
    paste0("<tr><th>Survey ID</th><td>", external_link(site_name, survey_id_url), "</td><th>Date range of observations</th><td>", date_range_text, "</td></tr>"),
    paste0("<tr><th>PCT</th><td colspan=\"3\">", html_escape(paste0(chosen_pct, " - ", chosen_pct_name, " (", pct_source, ")")), "</td></tr>"),
    paste0("<tr><th>Recorders</th><td colspan=\"3\">", paste(user_link(recorder_logins), collapse = ", "), "</td></tr>"),
    paste0("<tr><th>Anchor observation</th><td><em>", observation_link(anchor_species_label, anchor_obs_id), "</em></td><th>Date of anchor observation</th><td>", format(plotwide_data$observed_date[1], "%d %b %Y"), "</td></tr>"),
    "</table>",
    species_table_html,
    paste0("<div class=\"summary-block", if (summary_starts_new_page) " last-page" else "", "\">"),
    "<h2>Vegetation Integrity components throughout the plot</h2>",
    "<div class=\"bam-columns\">",
    "<div>", left_table_html, "</div>",
    "<div>", right_table_html, "</div>",
    "</div>",
    "<h2>Vegetation integrity component scores</h2>",
    score_sections_html,
    "</div>",
    exotics_html,
    "</body></html>"
  )
  
  sheet_path <- paste0(str_replace_all(site_name, "[^A-Za-z0-9 _-]", ""), " - VI survey sheet ", format(Sys.Date(), "%Y-%m-%d"), ".html")
  write_lines(sheet_html, sheet_path)
  message("Survey sheet written to: ", normalizePath(sheet_path))
  if (interactive()) browseURL(sheet_path)
  
  print(vi_scores)
  invisible(list(
    vi_scores = vi_scores,
    composition_detail_by_method = composition_detail_by_method,
    structure_detail = structure_detail,
    function_scores_by_method = function_scores_by_method,
    composition_tables_by_method = composition_tables_by_method,
    structure_tables = structure_tables,
    sheet_path = sheet_path
  ))
}
