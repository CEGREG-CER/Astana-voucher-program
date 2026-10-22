#!/usr/bin/env Rscript
# =============================================================================
# build_astana_map.R
# =============================================================================
#
# Builds the interactive Leaflet map of voucher-financed extracurricular
# providers in Astana ("Astana_providers_interactive_map.html").
# R version of build_astana_map.py - same inputs, same HTML output.
#
# Research project: Assessment of Astana's unified voucher program for children's
# extracurricular education. CEGREG / CER, International School of Economics,
# Maqsut Narikbayev University. Enrollment snapshot: 19 January 2026.
#
# Requirements: R 4.0+ and the 'jsonlite' package
#   install.packages("jsonlite")
# The resulting HTML loads Leaflet and the OpenStreetMap basemap from the
# internet, so it must be opened in a browser with an internet connection.
#
# INPUT FILES (in the same folder as this script, UTF-8 CSV)
# -----------------------------------------------------------
# providers_street.csv    One row per provider geocoded to a street.
#                         Columns: provider, n_records, n_services, top_service,
#                         top_category, street, street_display,
#                         lat0, lon0   -> coordinates of the street (from Yandex Maps / 2GIS)
#                         lat, lon     -> jittered marker position (optional; if blank,
#                                         the script jitters lat0/lon0 itself)
# providers_district.csv  One row per provider whose district is known but no
#                         street could be geocoded.
#                         Columns: provider, n_records, n_services, top_service,
#                         top_category, district, lat, lon (lat/lon optional; if
#                         blank, a random point near the district centroid
#                         in districts.csv is used)
# streets.csv             Street-level totals.
#                         Columns: street_canon, street, n_records, n_providers,
#                         top_services, lat, lon
# districts.csv           District-level totals (from address-text matching).
#                         Columns: district, lat, lon, n_records, n_providers,
#                         top_services
#
# USAGE
# -----
# From a terminal / command prompt:
#     Rscript build_astana_map.R
#     Rscript build_astana_map.R --out my_map.html --total-providers 619 --total-records 46436
#
# From RStudio: open this file, set the working directory to its folder
# (Session > Set Working Directory > To Source File Location) and click "Source".
#
# To add or correct a provider, edit the CSV files and re-run the script.
#
# NOTE: R and Python use different random-number generators. All rows in the
# current CSVs already have lat/lon filled in, so the map is identical to the
# Python output. Only rows you add with blank lat/lon will get a (different,
# but still reproducible) random position.
# =============================================================================

suppressPackageStartupMessages(library(jsonlite))

# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

# Totals in the full administrative extract (used for the coverage note in
# the legend). Change these if a new extract is used.
TOTAL_PROVIDERS <- 619
TOTAL_RECORDS   <- 46436

# Colour for each activity domain (the same palette as the report charts).
COLORS <- list(
  "Sport"                          = "#2a78d6",
  "Dance"                          = "#eb6834",
  "Intellectual, STEM & Languages" = "#1baf7a",
  "Visual & Applied Arts"          = "#eda100",
  "Music"                          = "#e87ba4",
  "Performing Arts & Speech"       = "#008300",
  "Other"                          = "#4a3aa7"
)

STREET_JITTER_M    <- 120   # +/- metres around the street point (new rows only)
DISTRICT_SCATTER_M <- 1500  # radius around the district centroid (new rows only)
RANDOM_SEED        <- 42    # fixed seed -> the same map every run

MAP_CENTER <- c(51.13, 71.43)
MAP_ZOOM   <- 12
TITLE      <- "Astana Voucher-Financed Extracurricular Providers"
SUBTITLE   <- paste0("Geocoded from provider street/district addresses &middot; ",
                     "enrollment snapshot 19 Jan 2026")


# -----------------------------------------------------------------------------
# Helpers
# -----------------------------------------------------------------------------

read_csv_utf8 <- function(path) {
  # All columns kept as text; empty cells stay "" (converted later).
  # Read as UTF-8 independent of the system locale, then drop the BOM
  # (Excel adds one) from the first column name.
  df <- read.csv(path, encoding = "UTF-8", colClasses = "character",
                 check.names = FALSE, na.strings = character(0),
                 stringsAsFactors = FALSE)
  names(df) <- sub("^\ufeff", "", names(df))
  df
}

# Value of a column for row i, or `default` if the column does not exist.
col <- function(df, name, i, default = "") {
  if (name %in% names(df)) df[[name]][i] else default
}

to_num <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 0 || is.na(v)) NA_real_ else v
}

# Integer with fallback (mirrors Python's `int(x) or default`).
to_int_or <- function(x, default) {
  v <- suppressWarnings(as.integer(x))
  if (length(v) == 0 || is.na(v) || v == 0L) as.integer(default) else v
}

# Text with fallback when empty (mirrors Python's `x or default`).
or_else <- function(x, default) {
  if (is.null(x) || length(x) == 0 || is.na(x) || x == "") default else x
}

# Random point within max_m metres of (lat, lon).
offset <- function(lat, lon, max_m) {
  r     <- max_m * sqrt(runif(1))
  theta <- runif(1) * 2 * pi
  dlat  <- (r * cos(theta)) / 111320
  dlon  <- (r * sin(theta)) / (111320 * cos(lat * pi / 180))
  c(round(lat + dlat, 10), round(lon + dlon, 10))
}

# Literal (non-regex) replace-all that is safe for backslashes and quotes.
replace_literal <- function(x, pattern, replacement) {
  m <- gregexpr(pattern, x, fixed = TRUE)
  regmatches(x, m) <- list(rep(replacement, length(m[[1]])))
  x
}

fmt <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)


# -----------------------------------------------------------------------------
# Load data
# -----------------------------------------------------------------------------

load_data <- function(folder) {
  # --- Providers located to a street ---
  ps <- read_csv_utf8(file.path(folder, "providers_street.csv"))
  providers <- list()
  for (i in seq_len(nrow(ps))) {
    lat <- to_num(col(ps, "lat", i)); lon <- to_num(col(ps, "lon", i))
    if (is.na(lat) || is.na(lon)) {
      lat0 <- to_num(col(ps, "lat0", i)); lon0 <- to_num(col(ps, "lon0", i))
      if (is.na(lat0) || is.na(lon0)) {
        cat(sprintf("  skipped (no coordinates): %s\n", ps$provider[i]))
        next
      }
      p <- offset(lat0, lon0, STREET_JITTER_M); lat <- p[1]; lon <- p[2]
    }
    providers[[length(providers) + 1]] <- list(
      provider       = ps$provider[i],
      n_records      = to_int_or(ps$n_records[i], 0),
      n_services     = to_int_or(col(ps, "n_services", i), 1),
      top_service    = col(ps, "top_service", i, ""),
      top_category   = col(ps, "top_category", i, "Other"),
      street_display = or_else(col(ps, "street_display", i), col(ps, "street", i, "")),
      lat = lat, lon = lon
    )
  }

  # --- District centroids are taken from districts.csv ---
  dd <- read_csv_utf8(file.path(folder, "districts.csv"))
  centroids <- list()
  for (i in seq_len(nrow(dd))) {
    centroids[[dd$district[i]]] <- c(to_num(dd$lat[i]), to_num(dd$lon[i]))
  }

  # --- Providers known only to district level ---
  pd <- read_csv_utf8(file.path(folder, "providers_district.csv"))
  providers_district <- list()
  for (i in seq_len(nrow(pd))) {
    lat <- to_num(col(pd, "lat", i)); lon <- to_num(col(pd, "lon", i))
    if (is.na(lat) || is.na(lon)) {
      cc <- centroids[[pd$district[i]]]
      if (is.null(cc)) {
        cat(sprintf("  skipped (unknown district '%s'): %s\n",
                    pd$district[i], pd$provider[i]))
        next
      }
      p <- offset(cc[1], cc[2], DISTRICT_SCATTER_M); lat <- p[1]; lon <- p[2]
    }
    providers_district[[length(providers_district) + 1]] <- list(
      provider     = pd$provider[i],
      n_records    = to_int_or(pd$n_records[i], 0),
      n_services   = to_int_or(col(pd, "n_services", i), 1),
      top_service  = col(pd, "top_service", i, ""),
      top_category = col(pd, "top_category", i, "Other"),
      district     = pd$district[i],
      lat = lat, lon = lon
    )
  }

  # --- Street totals ---
  st <- read_csv_utf8(file.path(folder, "streets.csv"))
  streets <- lapply(seq_len(nrow(st)), function(i) list(
    street       = st$street[i],
    n_records    = to_int_or(st$n_records[i], 0),
    n_providers  = to_int_or(st$n_providers[i], 0),
    top_services = col(st, "top_services", i, ""),
    lat = to_num(st$lat[i]), lon = to_num(st$lon[i])
  ))

  # --- District totals ---
  districts <- lapply(seq_len(nrow(dd)), function(i) list(
    district     = dd$district[i],
    n_records    = to_int_or(dd$n_records[i], 0),
    n_providers  = to_int_or(dd$n_providers[i], 0),
    top_services = col(dd, "top_services", i, ""),
    lat = to_num(dd$lat[i]), lon = to_num(dd$lon[i])
  ))

  list(providers = providers, providers_district = providers_district,
       streets = streets, districts = districts)
}


# -----------------------------------------------------------------------------
# HTML template (Leaflet 1.9.4 + MarkerCluster 1.5.3)
# -----------------------------------------------------------------------------

HTML_TEMPLATE <- r"---(<!doctype html>
<html>
<head>
<meta charset="utf-8">
<title>__TITLE__</title>
<meta name="viewport" content="width=device-width, initial-scale=1">
<link rel="stylesheet" href="https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.css" />
<link rel="stylesheet" href="https://cdnjs.cloudflare.com/ajax/libs/leaflet.markercluster/1.5.3/MarkerCluster.css" />
<link rel="stylesheet" href="https://cdnjs.cloudflare.com/ajax/libs/leaflet.markercluster/1.5.3/MarkerCluster.Default.css" />
<style>
  html, body { margin:0; padding:0; height:100%; font-family: system-ui, -apple-system, "Segoe UI", sans-serif; }
  #map { width:100%; height:100vh; background:#fcfcfb; }
  .panel { position:absolute; z-index:1000; background:#fcfcfb; border:1px solid #c3c2b7; border-radius:8px;
           box-shadow:0 1px 4px rgba(0,0,0,0.15); }
  #title { top:12px; left:60px; padding:8px 16px; max-width: 60vw;}
  #title .h { font-weight:700; font-size:15px; color:#0b0b0b; }
  #title .s { font-size:12px; color:#52514e; margin-top:2px; }
  #legend { bottom:24px; left:24px; padding:10px 14px; max-width:260px; font-size:12px; color:#0b0b0b;}
  #legend .lt { font-weight:700; font-size:13px; margin-bottom:6px; }
  #legend .row { display:flex; align-items:center; margin:2px 0; }
  #legend .dot { width:10px; height:10px; border-radius:50%; display:inline-block; margin-right:6px; }
  #legend .dot.ring { background:transparent; border:2px dashed #52514e; width:8px; height:8px; }
  #legend .note { font-size:11px; color:#52514e; margin-top:8px; border-top:1px solid #e1e0d9; padding-top:6px; }
  .popup-title { font-weight:700; margin-bottom:2px; }
  #loaderr { display:none; position:absolute; top:50%; left:50%; transform:translate(-50%,-50%);
             z-index:2000; background:#fff3f3; border:1px solid #e34948; color:#7a1414; padding:14px 20px;
             border-radius:8px; font-size:13px; max-width:420px; text-align:center; }
</style>
</head>
<body>
<div id="map"></div>
<div id="loaderr">Map library failed to load. Please open this file with an active internet connection
(the map needs to reach cdnjs.cloudflare.com and OpenStreetMap tile servers).</div>
<div class="panel" id="title">
  <div class="h">__TITLE__</div>
  <div class="s">__SUBTITLE__</div>
</div>
<div class="panel" id="legend"></div>

<script src="https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.js"></script>
<script src="https://cdnjs.cloudflare.com/ajax/libs/leaflet.markercluster/1.5.3/leaflet.markercluster.js"></script>
<script>
(function(){
  if (typeof L === 'undefined') { document.getElementById('loaderr').style.display = 'block'; return; }
  var DATA = __DATA__;
  var colors = DATA.colors;

  function esc(s){ return String(s).replace(/[&<>"]/g, function(c){
    return {'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;'}[c]; }); }

  var map = L.map('map', {zoomControl: true}).setView(__CENTER__, __ZOOM__);
  L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
    maxZoom: 19,
    attribution: '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors'
  }).addTo(map);

  // 1. District totals (large circles; hidden by default)
  var maxD = Math.max.apply(null, DATA.districts.map(function(d){return d.n_records;})) || 1;
  var districtLayer = L.layerGroup();
  DATA.districts.forEach(function(d){
    if (!d.n_records) return;
    var r = 12 + 28 * Math.sqrt(d.n_records / maxD);
    L.circleMarker([d.lat, d.lon], {
      radius: r, color:'#0b0b0b', weight:1, fill:true, fillColor:'#2a78d6', fillOpacity:0.25
    }).bindPopup('<div class="popup-title">' + esc(d.district) + ' district</div>' +
      'Enrollment records: ' + d.n_records.toLocaleString() + '<br>' +
      'Providers: ' + d.n_providers + '<br>' +
      'Top activities: ' + esc(d.top_services))
      .bindTooltip(esc(d.district) + ': ' + d.n_records.toLocaleString() + ' records')
      .addTo(districtLayer);
  });

  // 2. Street totals (circle size ~ sqrt of records)
  var maxS = Math.max.apply(null, DATA.streets.map(function(s){return s.n_records;})) || 1;
  var streetLayer = L.layerGroup();
  DATA.streets.forEach(function(s){
    var r = 6 + 22 * Math.sqrt(s.n_records / maxS);
    L.circleMarker([s.lat, s.lon], {
      radius: r, color:'#184f95', weight:1.5, fill:true, fillColor:'#3987e5', fillOpacity:0.35
    }).bindPopup('<div class="popup-title">' + esc(s.street) + ' street</div>' +
      'Enrollment records: ' + s.n_records.toLocaleString() + '<br>' +
      'Providers: ' + s.n_providers + '<br>' +
      'Top activities: ' + esc(s.top_services))
      .bindTooltip(esc(s.street) + ': ' + s.n_records.toLocaleString() + ' records')
      .addTo(streetLayer);
  });

  // 3. Providers located to a street (solid dot, jittered around the street point)
  var provLayer = L.markerClusterGroup({maxClusterRadius: 40});
  DATA.providers.forEach(function(p){
    var color = colors[p.top_category] || '#898781';
    var rad = 5 + Math.sqrt(Math.min(p.n_records, 40));
    L.circleMarker([p.lat, p.lon], {
      radius: rad, color:'#ffffff', weight:1, fill:true, fillColor: color, fillOpacity:0.85
    }).bindPopup('<div class="popup-title">' + esc(p.provider) + '</div>' +
      'Street (approx.): ' + esc(p.street_display) + '<br>' +
      'Main activity: ' + esc(p.top_service) + ' (' + p.n_services + ' activity type' + (p.n_services>1?'s':'') + ')<br>' +
      'Enrollment records: ' + p.n_records)
      .bindTooltip(esc(p.provider))
      .addTo(provLayer);
  });

  // 4. Providers known only to district level (dashed ring; random point in district)
  var provLayerDistrict = L.markerClusterGroup({maxClusterRadius: 40});
  DATA.providersDistrict.forEach(function(p){
    var color = colors[p.top_category] || '#898781';
    var rad = 5 + Math.sqrt(Math.min(p.n_records, 40));
    L.circleMarker([p.lat, p.lon], {
      radius: rad, color: color, weight:2, dashArray:'3,2', fill:true, fillColor:'#ffffff', fillOpacity:0.55
    }).bindPopup('<div class="popup-title">' + esc(p.provider) + '</div>' +
      '<b>District only (no street identified)</b> &mdash; ' + esc(p.district) + '<br>' +
      'Position on map is a random point within the district, not a real location.<br>' +
      'Main activity: ' + esc(p.top_service) + ' (' + p.n_services + ' activity type' + (p.n_services>1?'s':'') + ')<br>' +
      'Enrollment records: ' + p.n_records)
      .bindTooltip(esc(p.provider) + ' (district only)')
      .addTo(provLayerDistrict);
  });

  streetLayer.addTo(map);
  provLayer.addTo(map);
  provLayerDistrict.addTo(map);

  L.control.layers(null, {
    'District totals (address-text match)': districtLayer,
    'Street totals (geocoded streets)': streetLayer,
    'Providers - street located': provLayer,
    'Providers - district only (approximate)': provLayerDistrict
  }, {collapsed:false}).addTo(map);

  // Legend
  var cov = DATA.coverage;
  var html = '<div class="lt">Provider activity domain</div>';
  Object.keys(colors).forEach(function(cat){
    if (cat === 'Other') return;
    html += '<div class="row"><span class="dot" style="background:'+colors[cat]+'"></span><span>'+cat+'</span></div>';
  });
  html += '<div class="row"><span class="dot" style="background:#ffffff;border:1.5px solid #52514e;"></span><span>Solid ring = street located</span></div>';
  html += '<div class="row"><span class="dot ring"></span><span>Dashed ring = district only (approx.)</span></div>';
  html += '<div class="note">Solid-ring dots are jittered within their street; dashed-ring dots are placed randomly ' +
          'within their district only &mdash; neither is an exact building address. Covers ' +
          cov.n_prov_geo_total + ' of ' + cov.n_prov_total + ' providers (' +
          cov.n_rec_geo_total.toLocaleString() + ' of ' + cov.n_rec_total.toLocaleString() +
          ' enrollment records, ' + Math.round(cov.n_rec_geo_total/cov.n_rec_total*100) + '%): ' +
          cov.n_prov_geo_street + ' street-level, ' + cov.n_prov_geo_district + ' district-level.</div>';
  document.getElementById('legend').innerHTML = html;
})();
</script>
</body>
</html>
)---"


# -----------------------------------------------------------------------------
# Build HTML
# -----------------------------------------------------------------------------

build_html <- function(d, total_providers, total_records) {
  sum_rec <- function(lst) sum(vapply(lst, function(p) as.numeric(p$n_records), numeric(1)))

  coverage <- list(
    n_prov_total        = total_providers,
    n_rec_total         = total_records,
    n_prov_geo_street   = length(d$providers),
    n_rec_geo_street    = sum_rec(d$providers),
    n_prov_geo_district = length(d$providers_district),
    n_rec_geo_district  = sum_rec(d$providers_district)
  )
  coverage$n_prov_geo_total <- coverage$n_prov_geo_street + coverage$n_prov_geo_district
  coverage$n_rec_geo_total  <- coverage$n_rec_geo_street  + coverage$n_rec_geo_district

  data <- list(
    providers         = d$providers,
    providersDistrict = d$providers_district,
    streets           = d$streets,
    districts         = d$districts,
    coverage          = coverage,
    colors            = COLORS
  )
  # I() keeps empty lists as JSON arrays []
  data$providers         <- I(data$providers)
  data$providersDistrict <- I(data$providersDistrict)
  data$streets           <- I(data$streets)
  data$districts         <- I(data$districts)

  data_js <- as.character(toJSON(data, auto_unbox = TRUE, digits = NA,
                                  null = "null", na = "null"))
  # Escape "</" so provider names can never close the <script> tag early
  data_js <- replace_literal(data_js, "</", "<\\/")

  html <- HTML_TEMPLATE
  html <- replace_literal(html, "__TITLE__",    TITLE)
  html <- replace_literal(html, "__SUBTITLE__", SUBTITLE)
  html <- replace_literal(html, "__CENTER__",   as.character(toJSON(MAP_CENTER, digits = NA)))
  html <- replace_literal(html, "__ZOOM__",     as.character(MAP_ZOOM))
  html <- replace_literal(html, "__DATA__",     data_js)

  list(html = html, coverage = coverage)
}


# -----------------------------------------------------------------------------
# Command-line arguments
# -----------------------------------------------------------------------------

script_dir <- function() {
  # Folder of this script, whether run with Rscript or source() in RStudio.
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
  }
  for (i in rev(seq_len(sys.nframe()))) {
    ofile <- sys.frame(i)$ofile
    if (!is.null(ofile)) return(dirname(normalizePath(ofile)))
  }
  getwd()
}

parse_args <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  opts <- list(
    data_dir        = script_dir(),
    out             = "Astana_providers_interactive_map.html",
    total_providers = TOTAL_PROVIDERS,
    total_records   = TOTAL_RECORDS
  )
  i <- 1
  while (i <= length(args)) {
    a <- args[i]
    if (a %in% c("-h", "--help")) {
      cat("Build the Astana providers interactive map.\n\n",
          "Options:\n",
          "  --data-dir DIR          folder with the CSV inputs (default: script folder)\n",
          "  --out FILE              output HTML (default: Astana_providers_interactive_map.html)\n",
          "  --total-providers N     total providers in the full extract (default: 619)\n",
          "  --total-records N       total records in the full extract (default: 46436)\n",
          sep = "")
      quit(save = "no", status = 0)
    }
    if (i == length(args)) stop("Missing value for argument ", a)
    val <- args[i + 1]
    switch(a,
      "--data-dir"        = { opts$data_dir <- val },
      "--out"             = { opts$out <- val },
      "--total-providers" = { opts$total_providers <- as.integer(val) },
      "--total-records"   = { opts$total_records <- as.integer(val) },
      stop("Unknown argument: ", a)
    )
    i <- i + 2
  }
  opts
}


# -----------------------------------------------------------------------------
# Main
# -----------------------------------------------------------------------------

main <- function() {
  opts <- parse_args()

  set.seed(RANDOM_SEED)
  d   <- load_data(opts$data_dir)
  res <- build_html(d, opts$total_providers, opts$total_records)
  cov <- res$coverage

  # Write as UTF-8 regardless of the system locale (important on Windows)
  con <- file(opts$out, open = "wb")
  writeBin(charToRaw(enc2utf8(res$html)), con)
  close(con)

  cat(sprintf("Map written to %s\n", opts$out))
  cat(sprintf("  street-located providers : %d (%s records)\n",
              cov$n_prov_geo_street, fmt(cov$n_rec_geo_street)))
  cat(sprintf("  district-only providers  : %d (%s records)\n",
              cov$n_prov_geo_district, fmt(cov$n_rec_geo_district)))
  cat(sprintf("  coverage                 : %d/%s providers, %s/%s records (%.0f%%)\n",
              cov$n_prov_geo_total, fmt(cov$n_prov_total),
              fmt(cov$n_rec_geo_total), fmt(cov$n_rec_total),
              100 * cov$n_rec_geo_total / cov$n_rec_total))
}

main()
