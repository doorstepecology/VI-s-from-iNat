# Doorstep Ecology VI scores from iNaturalist ----


# Run this whole script once per session (Source button), this loads the packages and reference data and defines calculate_vi(). 

#Then, type calculate_vi() in the console whenever you want to calculate a VI score. 

#See readme on gitHub for details on how to enter site data on iNaturalist.

# The first time using this tool you will be asked what obs field on iNaturalist your site is saved in, then whether the VI is for restoration, impact assessment or simple curiosity, then asked for the site ID. After that you'll have default options automatically saved. 

#After typing calculate_vi() and hitting enter, and follow the prompts. The script creates a html output designed for sharing which should open in your browser and save in your R workspace. (The easiest way to generate a printable pdf is through your browser.)






#packages
library(tidyverse)
library(APCalign)
library(httr2)

# Load data ----
# creative commons 4.0 data, originally from the NSW DCCEEW Bionet (https://www.environment.nsw.gov.au/topics/animals-and-plants/biodiversity/nsw-bionet)
benchmarks <- read_csv("https://raw.githubusercontent.com/doorstepecology/VI-s-from-iNat/main/CSVExport_PCT_Benchmarks_Export_20260808080340.csv")
growth_form <- read_csv("https://raw.githubusercontent.com/doorstepecology/VI-s-from-iNat/main/bionet-native-species-by-growth-form-data.csv")
# Manual GF groups If there's no copy in the working directory, fetch the shared one from GitHub.
bespoke_file <- "bespoke_growth_forms.csv"
if (!file.exists(bespoke_file)) {
  tryCatch(
    download.file(
      "https://raw.githubusercontent.com/doorstepecology/VI-s-from-iNat/main/bespoke_growth_forms.csv",
      destfile = bespoke_file, mode = "wb", quiet = TRUE )
  )
}
# Saved settings (in the working directory): last used field and purpose, sites scored before, and a PCT found for each anchor location (so SVTM only needs to be asked once per location).
vi_cache_file <- "vi_cache.rds"

# Reference values ----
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
# Ordered dbh_class categories and their lower bound (cm), used both to test against the large tree threshold and to count stem size classes present.
dbh_class_lookup <- tibble(
  dbh_class   = c("under 5cm", "5-9cm", "10-19cm", "20-29cm", "30-49cm", "50-79cm", "80cm plus"),
  class_lower = c(0, 5, 10, 20, 30, 50, 80)
)

# Table 18: tree stem size class scores, by large tree benchmark threshold and number of stem size classes present (excluding large trees and regenerating trees).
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
# to an observed-vs-benchmark growth form table, keeping one row per growth
# form group. Expects columns: growth_form, observed, benchmark.
growth_form_condition_detail <- function(observed_benchmark_long) {
  observed_benchmark_long %>%
    mutate(
      ucs_i    = unweighted_condition_score(observed, benchmark),
      weight_i = benchmark / sum(benchmark, na.rm = TRUE),
      wcs_i    = ucs_i * weight_i
    )
}

# Eq. 18: sums a detail table (from growth_form_condition_detail) to one
# condition score.
growth_form_condition_score <- function(detail) {
  sum(detail$wcs_i, na.rm = TRUE)
}

# Data from the iNaturalist API ----
# Returns the iNat ID of the observation field with this exact name.
lookup_observation_field_id <- function(field_name) {
  api_response <- request("https://www.inaturalist.org/observation_fields.json") %>%
    req_url_query(q = field_name, per_page = 200) %>%
    req_perform() %>%
    resp_body_json()
  
  exact_matches <- keep(api_response, ~ tolower(.x$name) == tolower(field_name))
  if (length(exact_matches) == 0) stop("No iNat observation field named '", field_name, "' was found, check spelling")
  exact_matches[[1]]$id
}

## this is essential - the iNat API ping ----
# Pulls every observation with the given site code from the iNat API (public data,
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

# most of this is essential, but only needs to run if no PCT is given for the anchor obs ----

# PCT lookup from the NSW State Vegetation Type Map (SVTM), via SEED's ArcGIS REST services. Layer 3 ("Plant Community Type with labels") is the polygon laye; the query is a point-in-polygon lookup. Names are checked at run time (see query_svtm_pct).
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
  suppressWarnings(as.numeric(returned_attributes[[pct_id_field[1]]]))
}

# HTML helpers for the survey sheet ----
html_escape <- function(text) {
  text %>%
    str_replace_all("&", "&amp;") %>%
    str_replace_all("<", "&lt;") %>%
    str_replace_all(">", "&gt;") %>%
    str_replace_all("\"", "&quot;")
}

# A link that opens every listed iNat observation, each in its own new tab. (The first observation is also the plain href, so a single observation behaves like a normal link.)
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

# Page-fill estimates for the species list, in table rows per column (measured from a Safari print of the TG sheet; adjust here if the layout drifts). The list is padded with blank rows so it runs to the bottom of the page, and the last-page tables follow it directly if they fit.
rows_per_column_page_1    <- 42  # rows that fit under the header block on page 1
rows_per_column_full_page <- 51  # rows that fit on a later page
rows_per_column_summary   <- 38  # height of the last-page tables, in row equivalents
rows_per_column_exotics   <- 48  # rows per column on each exotics page (full page less the heading); not yet measured, adjust after a test print

# Growth form codes (TG, SG...) taken from the brackets in BioNet's primaryGrowthFormGroup,named by growth form group as used in growth_form_order.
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

# Calculate VI for one site ----
#translate purpose labels
purpose_labels <- c("1" = "Restoration", "2" = "Impact assessment or BOS work", "3" = "Both side by side")

calculate_vi <- function(site_name = NULL) {
  
  # User inputs ----
  cache <- if (file.exists(vi_cache_file)) readRDS(vi_cache_file) else list(default_field = NA_character_, default_purpose = NA_character_, sites = tibble(field = character(), site = character(), last_used = as.Date(character())), pct_lookups = tibble(latitude = numeric(), longitude = numeric(), pct_id = numeric(), source = character(), looked_up = as.Date(character())))
  
  # Saved field and purpose are offered as defaults; they only change if the user opts in.
  has_saved_settings <- !is.na(cache$default_field) && cache$default_field != "" &&
    isTRUE(cache$default_purpose %in% names(purpose_labels))
  change_settings <- TRUE
  if (has_saved_settings) {
    cat(
      "\nSaved settings:",
      "\n  Observation field: ", cache$default_field,
      "\n  Purpose: ", purpose_labels[[cache$default_purpose]], "\n",
      sep = ""
    )
    change_settings <- str_to_lower(str_trim(readline("Press Enter to keep these, or type c to change them: "))) == "c"
  }
  
  # Which observation field holds the site codes (default = last one used).
  if (change_settings) {
    saved_field_name <- if (!is.na(cache$default_field)) cache$default_field else ""
    if (saved_field_name == "") {
      site_field_name <- str_trim(readline("iNat observation field that holds your site codes: "))
    } else {
      entered_field_name <- str_trim(readline(paste0("Observation field [", saved_field_name, "] (Enter to keep, or type a different one): ")))
      site_field_name <- if (entered_field_name == "") saved_field_name else entered_field_name
    }
  } else {
    site_field_name <- cache$default_field
  }
  if (site_field_name == "") stop("No observation field entered")
  
  # Look the field up first, so a mistyped name is never saved as the default
  site_field_id <- lookup_observation_field_id(site_field_name)
  cache$default_field <- site_field_name
  
  # What the VI is for. Restoration leaves cultivated and locally introduced plants out of species richness (composition)
  # and out of the tree regeneration check; impact assessment counts them; curiosity gives both at once.
  if (change_settings) {
    cat(
      
      "\n The VI could be calculated differently for different purposes, so this program gives you the",
      "\n option of excluding plantings and locally introduced native species from the species",
      "\n richness and tree-regen components of the VI score. (This is recommended for",
      "\n restoration projects, in which VI is most meaningful when it refers to native plants completing", 
      "\n their lifecycles on a site.)",
      "\n",
      "\n However, when the VI score calculation needs to adhere strictly to the BAM, we must include these plants",
      "\n",
      "\nSo, what are you calculating VI for?", 
      "\n",
      "\n  1. Restoration",
      "\n  2. Impact assessment or BOS work",
      "\n  3. Curiosity, so please give me both numbers on the same sheet\n"
    )
    saved_purpose <- if (isTRUE(cache$default_purpose %in% names(purpose_labels))) cache$default_purpose else ""
    purpose_prompt <- if (saved_purpose == "") "Choose 1, 2 or 3: " else paste0("Choose 1, 2 or 3 [", saved_purpose, "] (Enter to keep): ")
    purpose_choice <- str_trim(readline(purpose_prompt))
    if (purpose_choice == "" && saved_purpose != "") purpose_choice <- saved_purpose
  } else {
    purpose_choice <- cache$default_purpose
  }
  if (!purpose_choice %in% c("1", "2", "3")) stop("Enter 1, 2 or 3")
  cache$default_purpose <- purpose_choice
  saveRDS(cache, vi_cache_file)
  
  methods_to_run <- switch(purpose_choice, "1" = "restoration", "2" = "impact assessment", "3" = c("restoration", "impact assessment"))
  show_ranges <- purpose_choice == "3"
  
  # Which site (value of that field) to score: pick from sites scored before with this field, or type a new one.
  if (is.null(site_name)) {
    known_sites <- cache$sites %>%
      filter(str_to_lower(field) == str_to_lower(site_field_name)) %>%
      arrange(desc(last_used)) %>%
      pull(site)
    if (length(known_sites) > 0 && interactive()) {
      site_choice <- menu(c(known_sites, "A different site (type it in)"), title = "\nSite to calculate VI for:")
      if (site_choice == 0) stop("No site chosen")
      site_name <- if (site_choice <= length(known_sites)) known_sites[site_choice] else readline("Site to calculate VI for (obs field value): ")
    } else {
      site_name <- readline("Site to calculate VI for (obs field value): ")
    }
  }
  if (site_name == "") stop("No site entered")
  
  # Observations from iNaturalist ----
  
  inat_raw <- fetch_site_observations(site_name, site_field_name)
  
  # The site returned observations, so it's a real site: remember it (most recently used first in the pick-list)
  cache$sites <- cache$sites %>%
    filter(!(str_to_lower(field) == str_to_lower(site_field_name) & site == site_name)) %>%
    bind_rows(tibble(field = site_field_name, site = site_name, last_used = Sys.Date()))
  saveRDS(cache, vi_cache_file)
  
  # The anchor observation needs these four fields, so stop with a plain message if a whole column is missing
  # (none of the site's observations has that field filled in)
  required_field_columns <- c(
    "field:doorstep ecology vi data; foliage cover",
    "field:doorstep ecology vi data; litter cover",
    "field:doorstep ecology vi data; log length (m)",
    "field:doorstep ecology vi data; tree stem size class (dbh)"
  )
  missing_field_columns <- setdiff(required_field_columns, names(inat_raw))
  if (length(missing_field_columns) > 0) {
    stop(
      "No observation at '", site_name, "' has a value for: ",
      paste(str_remove(missing_field_columns, "^field:doorstep ecology vi data; "), collapse = ", "),
      ". The anchor observation needs litter cover and log length filled in, plus foliage cover or a tree stem size class (dbh)."
    )
  }
  
  # The chosen PCT field is optional (the PCT can be looked up instead), so make sure the column exists
  if (!"field:doorstep ecology vi data; chosen pct" %in% names(inat_raw)) {
    inat_raw[["field:doorstep ecology vi data; chosen pct"]] <- NA_real_
  }
  
  # Rename long iNat Observation Field names to short ones for readability, and flag cultivated and
  # locally introduced observations (missing is treated as not cultivated / not introduced)
  inat_raw <- inat_raw %>%
    rename(
      pct_id        = `field:doorstep ecology vi data; chosen pct`,
      foliage_cover = `field:doorstep ecology vi data; foliage cover`,
      litter_cover  = `field:doorstep ecology vi data; litter cover`,
      log_length    = `field:doorstep ecology vi data; log length (m)`,
      dbh_class     = `field:doorstep ecology vi data; tree stem size class (dbh)`
    ) %>%
    mutate(
      cultivated = captive %in% TRUE,  # iNat's captive/cultivated flag
      introduced_locally = introduced %in% TRUE,  # listed as introduced at the site's location
      excluded_in_restoration = cultivated | introduced_locally
    )
  
  # Anchor observation ----
  
  plotwide_data <- inat_raw %>% #"plotwide_data" refers largely to components of the function score which are not necessarily related to an individual plant, but which for the purposes of our pipeline get tied by convention to the largest tree on-site.
    filter(!is.na(litter_cover), !is.na(log_length), !is.na(foliage_cover) | !is.na(dbh_class)) %>%
    arrange(desc(time_observed_at)) %>% # the anchor is the most recent obs with litter cover and log length filled in; its chosen PCT may be blank (then it's looked up)
    slice(1) %>%
    select(pct_id, litter_cover, log_length, latitude, longitude, coordinates_obscured, id, user_login, observed_date)
  
  if (nrow(plotwide_data) == 0) {
    stop(
      "No anchor observation found at '", site_name, "'. The anchor is a single observation with litter cover and log length filled in, ",
      "plus foliage cover or a tree stem size class (dbh)."
    )
  }
  
  # PCT and its benchmarks ----
  
  # The PCT on the anchor observation (manual) wins. If it's blank, use the saved lookup for the anchor's location if there is one;
  # otherwise look it up from the NSW State Vegetation Type Map at the anchor's coordinates (extant map first, then the modelled
  # pre-1750 map) and save it, so SVTM is only asked once per location.
  pct_from_cache <- FALSE
  if (is.na(plotwide_data$pct_id[1])) {
    anchor_latitude  <- round(plotwide_data$latitude[1], 4)   # 4 decimal places is roughly 10 m
    anchor_longitude <- round(plotwide_data$longitude[1], 4)
    saved_lookup <- cache$pct_lookups %>%
      filter(abs(latitude - anchor_latitude) < 1e-6, abs(longitude - anchor_longitude) < 1e-6) %>%
      slice(1)
    
    if (nrow(saved_lookup) == 1) {
      plotwide_data$pct_id[1] <- saved_lookup$pct_id
      pct_source <- saved_lookup$source
      pct_from_cache <- TRUE
    } else {
      if (isTRUE(plotwide_data$coordinates_obscured[1])) {
        warning("The anchor observation's coordinates are obscured, so the PCT lookup may land in the wrong polygon")
      }
      svtm_result <- lookup_pct_from_svtm(plotwide_data$latitude[1], plotwide_data$longitude[1])
      plotwide_data$pct_id[1] <- svtm_result$pct_id
      pct_source <- svtm_result$source
      cache$pct_lookups <- bind_rows(
        cache$pct_lookups,
        tibble(
          latitude = anchor_latitude, longitude = anchor_longitude,
          pct_id = as.numeric(svtm_result$pct_id), source = svtm_result$source, looked_up = Sys.Date()
        )
      )
      saveRDS(cache, vi_cache_file)
    }
  } else {
    pct_source <- "assigned manually"
  }
  
  chosen_pct <- as.numeric(plotwide_data$pct_id[1])
  
  # Benchmarks for this PCT only (average rainfall)
  pct_benchmarks <- benchmarks %>%
    filter(
      as.numeric(`Plant Community Type ID(PCT ID)`) == chosen_pct,
      str_detect(`PCT Benchmark Variation`, regex("AVERAGE RAINFALL", ignore_case = TRUE))
    ) %>%
    select(
      `PCT Name`,
      all_of(richness_cols), all_of(cover_cols),
      `Total length of fallen logs`, `Litter cover`,
      `No.of large trees(per 0.1ha)`, `Large Tree Threshold Size`
    )
  if (nrow(pct_benchmarks) == 0) {
    stop("PCT ", chosen_pct, " (", pct_source, ") has no benchmarks in the benchmarks table")
  }
  
  chosen_pct_name <- pct_benchmarks$`PCT Name`[1]
  large_tree_threshold_cm <- pct_benchmarks$`Large Tree Threshold Size`
  large_tree_benchmark    <- pct_benchmarks$`No.of large trees(per 0.1ha)`
  
  pct_richness_benchmarks <- pct_benchmarks %>%
    select(all_of(richness_cols)) %>%
    pivot_longer(everything(), names_to = "growth_form", values_to = "benchmark")
  
  pct_cover_benchmarks <- pct_benchmarks %>%
    select(all_of(cover_cols)) %>%
    pivot_longer(everything(), names_to = "growth_form", values_to = "benchmark")
  # Growth forms (3-tier) ----
  
  # TIER 1: Direct matches with BioNet's growth form list ----
  
  # One row per species with a foliage cover or a DBH class logged on any of its observations (the species that can feed the VI score or appear on the survey sheet species list).
  
  species_growth_forms <- inat_raw %>%
    filter(!is.na(foliage_cover) | !is.na(dbh_class)) %>%
    distinct(scientific_name) %>%
    mutate(
      lookup_name = if_else(
        !str_detect(scientific_name, "\\s"),
        paste0(scientific_name, " spp."),
        scientific_name
      )
    ) %>%
    left_join(bionet_lookup, by = c("lookup_name" = "scientificName")) %>%
    select(-lookup_name)
  
  # TIER 2: Resolve misaligned taxa using APCalign ----
  unmatched_taxa <- species_growth_forms %>%
    filter(is.na(benchmark_col)) %>%
    pull(scientific_name)
  
  if (length(unmatched_taxa) > 0) {
    apc_lookup <- create_taxonomic_update_lookup(taxa = unmatched_taxa) %>%
      select(original_name, accepted_name)
    
    species_growth_forms <- species_growth_forms %>%
      left_join(apc_lookup, by = c("scientific_name" = "original_name")) %>%
      left_join(bionet_lookup, by = c("accepted_name" = "scientificName"), suffix = c("", "_apc")) %>%
      mutate(benchmark_col = coalesce(benchmark_col, benchmark_col_apc)) %>%
      select(-accepted_name, -any_of("benchmark_col_apc"))
  }
  
  # TIER 3: Growth form groups you have assigned by hand ----
  bespoke_growth_forms <- if (file.exists(bespoke_file)) read_csv(bespoke_file, col_types = cols(.default = "c")) else tibble(scientific_name = character(), benchmark_col = character())
  
  species_growth_forms <- rows_patch(species_growth_forms, bespoke_growth_forms, by = "scientific_name", unmatched = "ignore")
  
  unmatched_species <- species_growth_forms %>%
    filter(is.na(benchmark_col)) %>%
    pull(scientific_name)
  
  if (length(unmatched_species) > 0 && interactive()) {
    growth_form_options <- growth_form %>%
      pull(primaryGrowthFormGroup) %>%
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
      write_csv(new_entries, bespoke_file, append = file.exists(bespoke_file))
    }
  }
  
  
  
  
  # Composition Condition Score (BAM Equations 16-18, average rainfall year) ----
  
  # --- Composition: cumulative species richness per growth form group ---
  # Counts each species with a foliage cover recorded once. A species whose latest cover is 0
  # (no above-ground parts) doesn't count towards richness. With exclude_flagged = TRUE (restoration),
  # a species also doesn't count if every one of its records with a cover is cultivated or listed as introduced
  # at the site's location. complete() fills in any growth form group with zero observed richness,
  # and keeps all six groups even if nothing is left to count.
  calculate_composition_detail <- function(exclude_flagged) {
    inat_raw %>%
      filter(!is.na(foliage_cover)) %>%
      arrange(desc(time_observed_at)) %>%
      group_by(scientific_name) %>%
      filter(first(foliage_cover) > 0, !(exclude_flagged && all(excluded_in_restoration))) %>%
      ungroup() %>%
      distinct(scientific_name) %>%
      left_join(species_growth_forms, by = "scientific_name") %>%
      filter(!is.na(benchmark_col)) %>%
      count(benchmark_col, name = "observed") %>%
      rename(growth_form = benchmark_col) %>%
      complete(growth_form = richness_cols, fill = list(observed = 0)) %>%
      left_join(pct_richness_benchmarks, by = "growth_form") %>%
      growth_form_condition_detail()
  }
  
  # One set of composition results per method being run, named by method, e.g. composition_detail_by_method[["restoration"]]
  composition_detail_by_method <- map(set_names(methods_to_run), ~ calculate_composition_detail(exclude_flagged = (.x == "restoration")))
  
  composition_scores_by_method <- map(composition_detail_by_method, growth_form_condition_score)
  
  # Structure Condition Score ----
  
  # --- Structure: cumulative foliage cover per growth form group ---
  # Each species contributes its most recent observation that has a foliage cover.
  structure_detail <- inat_raw %>%
    filter(!is.na(foliage_cover)) %>%
    arrange(desc(time_observed_at)) %>%
    distinct(scientific_name, .keep_all = TRUE) %>%
    left_join(species_growth_forms, by = "scientific_name") %>%
    filter(!is.na(benchmark_col)) %>%
    mutate(growth_form = str_replace(benchmark_col, "richness$", "cover")) %>%
    group_by(growth_form) %>%
    summarise(observed = sum(foliage_cover), .groups = "drop") %>%
    complete(growth_form = cover_cols, fill = list(observed = 0)) %>%
    left_join(pct_cover_benchmarks, by = "growth_form") %>%
    growth_form_condition_detail()
  
  structure_condition_score <- growth_form_condition_score(structure_detail)
  
  # Function Condition Score (BAM Equations 19-22, static weights, Table 17) ----
  
  # Every observation with a DBH class logged (one row per observation, no collapsing: large trees are
  # counted per observation, and the other attributes only ask whether a class is present).
  tree_stem_data <- inat_raw %>%
    filter(!is.na(dbh_class)) %>%
    left_join(dbh_class_lookup, by = "dbh_class") %>%
    select(scientific_name, dbh_class, class_lower, captive, introduced_locally, excluded_in_restoration, id, user_login, observed_date)
  
  # Large trees, tree regeneration, and stem size classes are all derived from
  # the tree observations (tree_stem_data). Under restoration rules, stems
  # under 5 cm only count as tree regeneration if at least one is neither cultivated nor introduced locally.
  calculate_function_tree_attributes <- function(exclude_flagged_regen) {
    tree_stem_data %>%
      summarise(
        observed_large_trees = sum(class_lower >= large_tree_threshold_cm),
        tree_regen_present   = any(dbh_class == "under 5cm" & !(exclude_flagged_regen & excluded_in_restoration)),
        # stem size classes present, excluding regen (class_lower == 0) and
        # large trees (class_lower >= large_tree_threshold_cm)
        num_stem_classes     = n_distinct(class_lower[class_lower > 0 & class_lower < large_tree_threshold_cm])
      ) %>%
      left_join(
        stem_class_score_table %>% filter(large_tree_threshold == large_tree_threshold_cm),
        by = "num_stem_classes"
      ) %>%
      transmute(
        ufs_large_trees = unweighted_condition_score(observed_large_trees, large_tree_benchmark),
        ufs_tree_regen  = if_else(tree_regen_present, 100, 0),
        ufs_stem_classes
      )
  }
  
  # Length of logs and litter cover are plot-wide measurements, compared
  # directly against their benchmarks.
  function_plot_attributes <- tibble(
    ufs_logs   = unweighted_condition_score(plotwide_data$log_length[1], pct_benchmarks$`Total length of fallen logs`),
    ufs_litter = unweighted_condition_score(plotwide_data$litter_cover[1], pct_benchmarks$`Litter cover`)
  )
  
  # Eq. 22: FCS = sum of each attribute's UFS x its static weight (Table 17).
  function_scores_by_method <- map(set_names(methods_to_run), function(method) {
    function_plot_attributes %>%
      bind_cols(calculate_function_tree_attributes(exclude_flagged_regen = (method == "restoration"))) %>%
      mutate(
        function_score =
          ufs_large_trees  * 0.35 +
          ufs_logs         * 0.20 +
          ufs_litter       * 0.15 +
          ufs_tree_regen   * 0.15 +
          ufs_stem_classes * 0.15
      )
  })
  
  # Vegetation Integrity Score (geometric mean of the three condition scores), one row per method ----
  
  vi_scores <- map_dfr(methods_to_run, function(method) {
    tibble(
      vi_method         = method,
      composition_score = composition_scores_by_method[[method]],
      structure_score   = structure_condition_score,
      function_score    = function_scores_by_method[[method]]$function_score
    ) %>%
      mutate(vi_score = (composition_score * structure_score * function_score)^(1/3))
  })
  
  # Survey sheet data ----
  
  # One row per species with a foliage cover or DBH class logged, taken from its current observation: the most
  # recent one with foliage cover filled in (or the most recent one if none has it). A species with a DBH but
  # no cover on any observation is outside the plot area, so it is listed but not tallied.
  species_current <- inat_raw %>%
    filter(!is.na(foliage_cover) | !is.na(dbh_class)) %>%
    arrange(desc(!is.na(foliage_cover)), desc(time_observed_at)) %>%
    distinct(scientific_name, .keep_all = TRUE) %>%
    left_join(species_growth_forms, by = "scientific_name") %>%
    mutate(
      growth_form_label = if_else(
        is.na(benchmark_col), "Unassigned growth form", str_remove(benchmark_col, " richness")
      ),
      outside_plot = is.na(foliage_cover)
    ) %>%
    select(scientific_name, growth_form_label, benchmark_col, foliage_cover, outside_plot, captive, taxon_id, id, user_login, observed_date)
  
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
  
  anchor_obs_id <- plotwide_data$id[1]
  anchor_species <- inat_raw %>% filter(id == anchor_obs_id) %>% pull(scientific_name) %>% first()
  anchor_species_label <- if_else(str_detect(anchor_species, "\\s"), anchor_species, paste0(anchor_species, " sp."))
  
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
  
  # One row per table row: each group's species (with the group's GF code on every tallied species row),
  # then blank rows (no GF code) for newly found species. Species outside the plot area (a DBH but no cover)
  # come last in their group, with no GF code and no cover.
  sheet_rows <- map_dfr(growth_form_groups, function(group_name) {
    group_species <- species_current %>%
      filter(growth_form_label == group_name) %>%
      arrange(outside_plot, scientific_name)
    
    group_code <- replace_na(unname(growth_form_codes[group_name]), "?")
    
    species_cells <- pmap_chr(
      group_species %>% select(scientific_name, id, foliage_cover, outside_plot, captive, taxon_id),
      function(scientific_name, id, foliage_cover, outside_plot, captive, taxon_id) {
        display_name <- if_else(str_detect(scientific_name, "\\s"), scientific_name, paste0(scientific_name, " sp."))
        if (isTRUE(captive)) display_name <- paste0(display_name, " (cultivated)")
        if (outside_plot) display_name <- paste0(display_name, " (outside 20mx20m plot)")
        paste0(
          "<td class=\"species-name\">",
          if (is.na(taxon_id)) html_escape(display_name) else external_link(display_name, species_search_url(taxon_id)),
          "</td>",
          "<td class=\"num\">", if (outside_plot) "" else observation_link(if_else(is.na(foliage_cover), "-", as.character(foliage_cover)), id), "</td>",
          "<td class=\"check\"></td>"
        )
      }
    )
    
    # Blank rows after the group: 3 if it has 3 or fewer species, as many as it has species for 4-5, otherwise 5
    blank_row_count <- min(5, max(3, length(species_cells)))
    
    tibble(
      gf_code = c(if_else(group_species$outside_plot, "", group_code), rep("", blank_row_count)),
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
  
  exotic_species <- inat_raw %>%
    filter(!is.na(scientific_name)) %>%
    arrange(desc(time_observed_at)) %>%
    group_by(scientific_name) %>%
    filter(all(is.na(foliage_cover)), all(is.na(dbh_class))) %>%
    mutate(observation_ids = paste(id, collapse = ",")) %>%  # every obs of this taxon, kept before slice()
    slice(1) %>%
    ungroup() %>%
    arrange(scientific_name) %>%
    select(scientific_name, observation_ids, captive)
  
  exotic_blank_cells <- "<td class=\"species-name\"></td>"
  
  exotic_species_cells <- pmap_chr(
    exotic_species,
    function(scientific_name, observation_ids, captive) {
      display_name <- if_else(str_detect(scientific_name, "\\s"), scientific_name, paste0(scientific_name, " sp."))
      if (isTRUE(captive)) display_name <- paste0(display_name, " (cultivated)")
      # one obs: its own page; several: an explore view of just those obs
      observations_url <- if (str_detect(observation_ids, ",")) {
        paste0("https://www.inaturalist.org/observations?id=", observation_ids, "&verifiable=any")
      } else {
        paste0("https://www.inaturalist.org/observations/", observation_ids)
      }
      paste0("<td class=\"species-name\">", external_link(display_name, observations_url), "</td>")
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
  
  # Stems under 5 cm are present but all cultivated or introduced locally: flagged where the restoration rule is in play (options 1 and 3)
  regen_rows <- tree_stem_data %>% filter(dbh_class == "under 5cm")
  flag_cultivated_only_regen <- purpose_choice != "2" && nrow(regen_rows) > 0 && all(regen_rows$excluded_in_restoration)
  regen_flag_label <- if (any(regen_rows$introduced_locally)) "Yes (cultivated or introduced only)" else "Yes (cultivated only)"
  
  dbh_labels <- c(
    "under 5cm" = "< 5 cm", "5-9cm" = "5 – 9 cm", "10-19cm" = "10 – 19 cm", "20-29cm" = "20 – 29 cm",
    "30-49cm" = "30 – 49 cm", "50-79cm" = "50 – 79 cm", "80cm plus" = "80 + cm"
  )
  
  dbh_rows <- map_chr(rev(dbh_class_lookup$dbh_class), function(this_dbh_class) {
    class_ids   <- tree_stem_data %>% filter(dbh_class == this_dbh_class) %>% pull(id)
    class_lower <- dbh_class_lookup$class_lower[dbh_class_lookup$dbh_class == this_dbh_class]
    row_label   <- paste0(dbh_labels[[this_dbh_class]], if (isTRUE(class_lower == large_tree_threshold_cm)) " (large tree threshold)" else "")
    paste0(
      "<tr><th>", html_escape(row_label), "</th>",
      "<td class=\"center\">", if (length(class_ids) > 0) observation_link(if (this_dbh_class == "under 5cm" && flag_cultivated_only_regen) regen_flag_label else "Yes", class_ids) else "No", "</td>",
      if (this_dbh_class == "under 5cm") "<td class=\"na\">n/a</td>" else "<td></td>",
      "</tr>"
    )
  })
  
  plot_attribute_rows <- c(
    paste0("<tr><th>Number of large trees</th><td class=\"center\" colspan=\"2\">",
           observation_link(paste0(sum(tree_stem_data$class_lower >= large_tree_threshold_cm), " (", format_sheet_number(large_tree_benchmark), ")"), tree_stem_data$id[tree_stem_data$class_lower >= large_tree_threshold_cm]),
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
    method_scores <- vi_scores %>% filter(vi_method == method)
    c(
      "<table><thead><tr><th>Composition</th><th>Structure</th><th>Function</th></tr></thead><tbody>",
      paste0("<tr><td class=\"num\">", format_sheet_number(method_scores$composition_score),
             "</td><td class=\"num\">", format_sheet_number(method_scores$structure_score),
             "</td><td class=\"num\">", format_sheet_number(method_scores$function_score), "</td></tr>"),
      "</tbody></table>",
      "<table class=\"vi-box\"><tr><td>VI score</td>",
      paste0("<td class=\"score\">", format_sheet_number(method_scores$vi_score), "</td>"),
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
  
  # Console summary ----
  
  unassigned_taxa <- species_current %>%
    filter(growth_form_label == "Unassigned growth form") %>%
    pull(scientific_name)
  
  summary_warnings <- c(
    if (isTRUE(plotwide_data$coordinates_obscured[1]) && pct_source != "assigned manually") {
      "The anchor observation's coordinates are obscured, so the PCT may belong to the wrong polygon."
    },
    if (length(unassigned_taxa) > 0) {
      paste0(length(unassigned_taxa), " taxa have no growth form and are left out of richness and cover: ", paste(unassigned_taxa, collapse = ", "))
    }
  )
  
  cat(
    "\n===== VI summary: ", site_name, " =====",
    "\nObservation field: ", site_field_name,
    "\nPurpose: ", purpose_labels[[purpose_choice]],
    "\nObservations fetched: ", nrow(inat_raw), " (", nrow(scoring_obs), " feed the score)",
    "\nPCT: ", chosen_pct, " - ", chosen_pct_name, " (", pct_source, if (pct_from_cache) ", saved lookup", ")",
    "\nAnchor observation: ", anchor_species_label, ", ", format(plotwide_data$observed_date[1], "%d %b %Y"),
    " (https://www.inaturalist.org/observations/", anchor_obs_id, ")",
    "\n",
    sep = ""
  )
  if (length(summary_warnings) > 0) cat("Warnings:\n", paste0("  - ", summary_warnings, "\n"), sep = "")
  cat("\n")
  
  print(vi_scores)
  invisible(list(
    vi_scores = vi_scores,
    composition_detail_by_method = composition_detail_by_method,
    structure_detail = structure_detail,
    function_scores_by_method = function_scores_by_method,
    sheet_path = sheet_path
  ))
}
