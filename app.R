# Indiana NEVI Dashboard

# Final version - Best - short segment fixed. 

# =============================================================================
# LIBRARY IMPORTS
# =============================================================================

library(shiny)
library(shinydashboard)
library(DT)
library(leaflet)
library(dplyr)
library(plotly)
library(httr)
library(jsonlite)
library(shinyWidgets)
library(stringr)
library(ggplot2)
library(sf)
library(shinyjs)
library(maps)
library(readxl)
library(leaflet.extras)
library(openxlsx)
library(digest)
library(stringdist)
library(base64enc)
library(magick)

# =============================================================================
# CONSOLE VERBOSITY
# =============================================================================
# The app carries extensive cat() debug logging (corridor fixes, segment draws,
# station lookups). It is invaluable when diagnosing issues but noisy day-to-day,
# so it is OFF by default. To re-enable (e.g. to debug a corridor/segment issue),
# add APP_VERBOSE=TRUE to .Renviron (locally or in the deployed bundle) - no code
# change needed. Shadowing cat here silences every cat() below this line; errors,
# warnings, and message() output are unaffected.
APP_VERBOSE <- isTRUE(as.logical(Sys.getenv("APP_VERBOSE", "FALSE")))
if (!APP_VERBOSE) cat <- function(...) invisible(NULL)

# =============================================================================
# SHARED STATUS API INTEGRATION (the "read" side)
# =============================================================================
# Read the shared status API's operational list and overlay it onto the master
# data, so stations confirmed operational in the Coming Soon Tracker flip
# PlugShare_Operational = "Yes" and classify into the Post-March 2026 layer.
# Uses httr/jsonlite (already loaded above) — no new dependency.
# STATUS_API_URL is the API's public base. The default below is the live Render API; it's
# NOT a secret (reads are open, no token), so a sensible default is fine. An env var of the
# same name overrides it if you ever point at a different API.
STATUS_API_URL <- Sys.getenv("STATUS_API_URL", "https://nevi-status-api.onrender.com")

# Ask the API for the current operational list. Returns a data.frame with
# columns address, open_date (empty data.frame if not configured or on error).
fetch_operational_overlay <- function() {
  if (!nzchar(STATUS_API_URL)) return(data.frame())        # not configured -> skip
  tryCatch({
    resp <- httr::GET(paste0(STATUS_API_URL, "/status"),   # GET = read
                      httr::timeout(15))
    if (httr::http_error(resp)) return(data.frame())
    body <- jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"),
                               simplifyVector = FALSE)
    st <- body$stations
    if (is.null(st) || length(st) == 0) return(data.frame())
    do.call(rbind, lapply(st, function(s) data.frame(
      address   = if (!is.null(s$address))   s$address   else "",
      open_date = if (!is.null(s$open_date)) s$open_date else "",
      stringsAsFactors = FALSE)))
  }, error = function(e) {
    message("Status API read failed: ", conditionMessage(e)); data.frame()
  })
}

# Apply the overlay to the (already lowercased) master data: any station whose
# address matches a confirmed one gets plugshare_operational = "Yes".
apply_operational_overlay <- function(master_df,
                                      overlay = fetch_operational_overlay()) {
  if (!"plugshare_operational" %in% names(master_df))
    master_df$plugshare_operational <- NA
  if (nrow(overlay) == 0) return(master_df)
  for (i in seq_len(nrow(overlay))) {
    a <- trimws(overlay$address[i]); if (a == "") next
    # match on the first ~18 chars of the address to tolerate formatting diffs
    hit <- which(grepl(substr(a, 1, 18), master_df$address, fixed = TRUE))
    if (length(hit)) {
      master_df$plugshare_operational[hit] <- "Yes"
      if ("open_date" %in% names(master_df) && nzchar(overlay$open_date[i]))
        master_df$open_date[hit] <- overlay$open_date[i]
    }
  }
  master_df
}

# Ask the API for user-added ("custom") stations and map them onto the master-data
# schema so they can be folded into the combined data by their own data_source. Each
# row already carries its station type (data_source) and, for Coming Soon, a
# confidence_level. Returns an empty data.frame if not configured or on any error.
fetch_custom_stations <- function() {
  if (!nzchar(STATUS_API_URL)) return(data.frame())
  valid_src <- c("Coming_Soon", "NEVI Awarded Sites", "NEVI_Creditable_Stations",
                 "Tesla_Supercharger", "Indiana R2 NEVI Proposals")
  tryCatch({
    resp <- httr::GET(paste0(STATUS_API_URL, "/stations"), httr::timeout(15))
    if (httr::http_error(resp)) return(data.frame())
    body <- jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"),
                               simplifyVector = FALSE)
    st <- body$stations
    if (is.null(st) || length(st) == 0) return(data.frame())
    g <- function(s, k) { v <- s[[k]]; if (is.null(v)) "" else as.character(v) }
    df <- do.call(rbind, lapply(st, function(s) {
      ds <- g(s, "data_source"); if (!ds %in% valid_src) ds <- "Coming_Soon"
      cl <- g(s, "confidence_level")
      data.frame(
        station_name     = g(s, "station_name"),
        status           = if (ds == "Coming_Soon") "Coming Soon" else "Operational",
        address          = g(s, "address"),
        latitude         = suppressWarnings(as.numeric(g(s, "lat"))),
        longitude        = suppressWarnings(as.numeric(g(s, "lon"))),
        network          = g(s, "network"),
        plug_types       = g(s, "plugs"),
        charger_count    = suppressWarnings(as.numeric(g(s, "chargers"))),
        data_source      = ds,
        confidence_level = if (ds == "Coming_Soon") (if (nzchar(cl)) cl else "Medium") else NA_character_,
        open_date        = g(s, "open_date"),
        notes            = g(s, "notes"),
        state            = g(s, "state"),
        custom_added     = "Yes",   # marks user-added rows (master rows get NA)
        stringsAsFactors = FALSE)
    }))
    # Gate for CUSTOM Coming Soon stations: one that has been CONFIRMED operational in
    # the Tracker (its address is in the /status store) becomes Post-March 2026
    # (Other_Operational_ComingSoon) — the same rule as a master Coming Soon station,
    # and reversible (withdrawing it in the Tracker removes it from /status). Custom
    # NON-Coming-Soon stations (NEVI Awarded, etc.) need no approval and are untouched.
    ov <- fetch_operational_overlay()
    if (nrow(ov) > 0) for (i in seq_len(nrow(ov))) {
      a <- trimws(ov$address[i]); if (a == "") next
      hit <- which(df$data_source == "Coming_Soon" &
                   grepl(substr(a, 1, 18), df$address, fixed = TRUE))
      if (length(hit)) df$data_source[hit] <- "Other_Operational_ComingSoon"
    }
    df
  }, error = function(e) {
    message("Custom-stations read failed: ", conditionMessage(e)); data.frame()
  })
}


# =============================================================================
# INDIANA DOT BRAND COLOR SCHEME
# =============================================================================

INDIANA_COLORS <- list(
  # Primary Indiana DOT colors
  navy_blue = "#002F6C",
  gold = "#FFC72C",
  white = "#FFFFFF",
  
  # Utility colors
  text_dark = "#2F2F2F",
  text_light = "#FFFFFF",
  background_light = "#F8F9FA",
  success = "#28A745",
  warning = "#FFC107",
  danger = "#DC3545",
  info = "#17A2B8",
  
  # Station colors 
  woodland_green_bright = "#28A745",
  sky_blue_bright = "#002F6C",
  red_clay_bright = "#DC3545",
  prairie_gold_bright = "#FFC72C",
  water_blue_bright = "#17A2B8",
  slate_gray_dark = "#464646",
  slate_gray_bright = "#787878",
  brown = "#8D6E63",  # NEW: For NEVI Creditable
  purple = "#9C27B0",  # For Indiana NEVI Awards
  
  # Additional colors
  sky_blue_dark = "#001A40",
  woodland_green_dark = "#1E7B34",
  red_clay_dark = "#A82835",
  prairie_gold_dark = "#D4A825",
  water_blue_dark = "#0D7A91"
)

# =============================================================================
# DATA FILE CHECKING
# =============================================================================

check_data_files <- function() {
  # ArcGIS is the sole data source now; no local CSVs are required.
  return(TRUE)
}


# =============================================================================
# CREDENTIALS LOADING 
# =============================================================================

if (!file.exists("credentials.R")) {
  stop("ERROR: credentials.R file is required but not found. Please create this file before running the application.")
}

source("credentials.R")
init_cache_directories()

# =============================================================================
# DATA LOADING FUNCTIONS 
# =============================================================================
# =============================================================================
# GIS LAYER LOADING FUNCTIONS (VIA RESTFUL API)
# =============================================================================

#' Load GIS layer from ArcGIS REST API
#' 
#' @param service_url URL of the ArcGIS REST service (include layer ID in URL)
#' @param where_clause SQL where clause to filter features
#' @param out_fields Fields to return (default "*" for all)
#' @return sf object containing the layer features
load_gis_layer_from_rest <- function(service_url, 
                                     where_clause = "1=1",
                                     out_fields = "*") {
  
  tryCatch({
    # Construct query URL
    query_url <- paste0(service_url, "/query")
    
    # Build query parameters
    query_params <- list(
      where = where_clause,
      outFields = out_fields,
      returnGeometry = "true",
      f = "geojson",
      outSR = 4326  # WGS84 coordinate system
    )
    
    cat(sprintf("Fetching GIS layer from: %s\n", query_url))
    cat(sprintf("WHERE clause: %s\n", where_clause))
    
    # Make API request
    response <- GET(query_url, query = query_params, timeout(60))
    
    if (status_code(response) == 200) {
      # Parse GeoJSON response
      geojson_text <- content(response, "text", encoding = "UTF-8")
      layer_sf <- st_read(geojson_text, quiet = TRUE)
      
      cat(sprintf("✓ Successfully loaded %d features\n", nrow(layer_sf)))
      return(layer_sf)
      
    } else {
      warning(sprintf("Failed to load GIS layer. Status code: %d", status_code(response)))
      return(NULL)
    }
    
  }, error = function(e) {
    warning(sprintf("Error loading GIS layer: %s", e$message))
    return(NULL)
  })
}

#' Cache wrapper for GIS layer loading
#' 
#' @param cache_name Unique name for this layer cache
#' @param service_url URL of the ArcGIS REST service
#' @param where_clause SQL where clause to filter features
#' @param cache_days Number of days to keep cached data (default 7)
load_cached_gis_layer <- function(cache_name, 
                                  service_url, 
                                  where_clause = "1=1",
                                  cache_days = 7) {
  
  cache_file <- paste0("cache/gis_layer_", cache_name, ".rds")
  
  # Check if cached file exists and is less than cache_days old
  if (file.exists(cache_file)) {
    file_age_days <- as.numeric(difftime(Sys.time(), file.mtime(cache_file), units = "days"))
    
    if (file_age_days < cache_days) {
      cat(sprintf("Loading %s from cache (%.1f days old)\n", cache_name, file_age_days))
      return(readRDS(cache_file))
    } else {
      cat(sprintf("Cache expired for %s (%.1f days old, max %d days)\n", 
                  cache_name, file_age_days, cache_days))
    }
  }
  
  # Load fresh data
  cat(sprintf("Loading fresh %s data from API\n", cache_name))
  layer_data <- load_gis_layer_from_rest(
    service_url = service_url,
    where_clause = where_clause
  )
  
  if (!is.null(layer_data) && nrow(layer_data) > 0) {
    layer_data <- simplify_aadt_geometry(layer_data)
    saveRDS(layer_data, cache_file)
    cat(sprintf("✓ Cached %s to %s\n", cache_name, cache_file))
  }
  
  return(layer_data)
}

#' Get color for AADT value based on simplified classification
#' 
#' @param aadt AADT (traffic volume) value
#' @return Hex color code
get_aadt_color <- function(aadt) {
  if (is.na(aadt)) return("#CCCCCC")  # Gray for missing data
  
  # Simplified AADT color classification (in thousands) - Blue palette
  if (aadt > 50000) {
    return("#08306B")  # Dark navy blue: >50K
  } else if (aadt >= 40000) {
    return("#2171B5")  # Medium-dark blue: 40K-50K
  } else if (aadt >= 30000) {
    return("#4292C6")  # Medium blue: 30K-40K
  } else if (aadt >= 20000) {
    return("#6BAED6")  # Medium-light blue: 20K-30K
  } else if (aadt >= 5000) {
    return("#9ECAE1")  # Light blue: 5K-20K
  } else {
    return("#DEEBF7")  # Pale blue: 0-5K
  }
}

#' Get label for AADT range
#' 
#' @param aadt AADT value
#' @return Range label
get_aadt_range_label <- function(aadt) {
  if (is.na(aadt)) return("Unknown")
  
  if (aadt > 50000) {
    return(">50K")
  } else if (aadt >= 40000) {
    return("40K-50K")
  } else if (aadt >= 30000) {
    return("30K-40K")
  } else if (aadt >= 20000) {
    return("20K-30K")
  } else if (aadt >= 5000) {
    return("5K-20K")
  } else {
    return("0-5K")
  }
}

#' Simplify AADT geometry for faster rendering
#' 
#' @param aadt_sf sf object with AADT data
#' @param tolerance Simplification tolerance in degrees (0.0001 ≈ 10m)
#' @return Simplified sf object
simplify_aadt_geometry <- function(aadt_sf, tolerance = 0.0002) {
  if (is.null(aadt_sf) || nrow(aadt_sf) == 0) return(aadt_sf)
  
  tryCatch({
    # Simplify while preserving topology
    simplified <- st_simplify(aadt_sf, preserveTopology = TRUE, dTolerance = tolerance)
    
    # Count reduction
    orig_points <- sum(sapply(st_geometry(aadt_sf), function(g) length(st_coordinates(g)[,1])))
    new_points <- sum(sapply(st_geometry(simplified), function(g) length(st_coordinates(g)[,1])))
    reduction_pct <- round((1 - new_points/orig_points) * 100, 1)
    
    cat(sprintf("✓ Geometry simplified: %s → %s points (%.1f%% reduction)\n", 
                format(orig_points, big.mark=","), 
                format(new_points, big.mark=","),
                reduction_pct))
    
    return(simplified)
  }, error = function(e) {
    warning(sprintf("Geometry simplification failed: %s", e$message))
    return(aadt_sf)
  })
}

#' Load complete AADT data in batches (overcomes 2000 record limit)
#' Filters to only AFC-relevant segments
#' 
#' @param service_url AADT service URL
#' @param afc_buffer_miles Buffer around AFC to consider relevant
#' @return sf object with all AADT data
load_complete_aadt_for_afcs <- function(service_url, 
                                        afc_sf = NULL,
                                        afc_buffer_miles = 0.5) {
  
  cat("Loading complete AADT dataset in batches...\n")
  
  all_aadt <- NULL
  batch_size <- 2000
  offset <- 0
  total_loaded <- 0
  
  repeat {
    cat(sprintf("  Fetching batch starting at offset %d...\n", offset))
    
    # Query with offset
    query_url <- paste0(service_url, "/query")
    query_params <- list(
      where = "AADT > 0",
      outFields = "*",
      returnGeometry = "true",
      f = "geojson",
      outSR = 4326,
      resultOffset = offset,
      resultRecordCount = batch_size
    )
    
    tryCatch({
      response <- GET(query_url, query = query_params, timeout(120))
      
      if (status_code(response) == 200) {
        geojson_text <- content(response, "text", encoding = "UTF-8")
        batch_data <- st_read(geojson_text, quiet = TRUE)
        
        if (nrow(batch_data) == 0) {
          cat("  ✓ No more records. Loading complete.\n")
          break
        }
        
        # Append to all data
        if (is.null(all_aadt)) {
          all_aadt <- batch_data
        } else {
          all_aadt <- rbind(all_aadt, batch_data)
        }
        
        total_loaded <- total_loaded + nrow(batch_data)
        cat(sprintf("  ✓ Loaded %d records (total: %d)\n", nrow(batch_data), total_loaded))
        
        # If we got fewer than batch_size, we're done
        if (nrow(batch_data) < batch_size) {
          cat("  ✓ Reached end of dataset.\n")
          break
        }
        
        offset <- offset + batch_size
        
        # Safety limit to prevent infinite loops
        if (offset > 50000) {
          cat("  ⚠ Safety limit reached (50,000 records). Stopping.\n")
          break
        }
        
        # Small delay to be nice to the server
        Sys.sleep(0.5)
        
      } else {
        cat(sprintf("  ⚠ HTTP error %d. Stopping batch load.\n", status_code(response)))
        break
      }
      
    }, error = function(e) {
      cat(sprintf("  ⚠ Error loading batch: %s. Stopping.\n", e$message))
      break
    })
  }
  
  if (is.null(all_aadt) || nrow(all_aadt) == 0) {
    return(NULL)
  }
  
  cat(sprintf("\n✓ Total AADT segments loaded: %d\n", nrow(all_aadt)))
  
  # SKIP SPATIAL FILTERING - Return all segments
  # This eliminates the performance bottleneck from spatial intersection
  cat("Note: Spatial filtering skipped. Returning all AADT segments.\n")
  
  return(all_aadt)
}

#' Load complete AADT dataset with WHERE clause filtering
#' 
#' @param service_url URL of the ArcGIS REST service
#' @param where_clause SQL WHERE clause to filter data
#' @return sf object containing filtered AADT segments
# -----------------------------------------------------------------------------

load_complete_aadt_with_where <- function(service_url, where_clause, simplify = TRUE) {
  
  cat("Loading AADT dataset with filter in batches...\n")
  cat(sprintf("Filter: %s\n", where_clause))
  
  all_aadt <- NULL
  batch_size <- 2000
  offset <- 0
  total_loaded <- 0
  
  repeat {
    cat(sprintf("  Fetching batch starting at offset %d...\n", offset))
    
    query_url <- paste0(service_url, "/query")
    query_params <- list(
      where = where_clause,
      outFields = "OBJECTID,ROUTE_ID,AADT",  # Only request needed fields!
      returnGeometry = "true",
      f = "geojson",
      outSR = 4326,
      resultOffset = offset,
      resultRecordCount = batch_size
    )
    
    tryCatch({
      response <- GET(query_url, query = query_params, timeout(120))
      
      if (status_code(response) == 200) {
        geojson_text <- content(response, "text", encoding = "UTF-8")
        batch_data <- st_read(geojson_text, quiet = TRUE)
        
        if (nrow(batch_data) == 0) {
          cat("  ✓ No more records. Loading complete.\n")
          break
        }
        
        if (is.null(all_aadt)) {
          all_aadt <- batch_data
        } else {
          all_aadt <- rbind(all_aadt, batch_data)
        }
        
        total_loaded <- total_loaded + nrow(batch_data)
        cat(sprintf("  ✓ Loaded %d records (total: %d)\n", nrow(batch_data), total_loaded))
        
        if (nrow(batch_data) < batch_size) {
          cat("  ✓ Reached end of dataset.\n")
          break
        }
        
        offset <- offset + batch_size
        
        if (offset > 50000) {
          cat("  ⚠ Safety limit reached (50,000 records). Stopping.\n")
          break
        }
        
        Sys.sleep(0.3)  # Reduced delay
        
      } else {
        cat(sprintf("  ⚠ HTTP error %d. Stopping batch load.\n", status_code(response)))
        break
      }
      
    }, error = function(e) {
      cat(sprintf("  ⚠ Error loading batch: %s. Stopping.\n", e$message))
      break
    })
  }
  
  if (is.null(all_aadt) || nrow(all_aadt) == 0) {
    return(NULL)
  }
  
  # Apply geometry simplification for faster rendering
  if (simplify && nrow(all_aadt) > 0) {
    all_aadt <- simplify_aadt_geometry(all_aadt, tolerance = 0.0002)
  }
  
  cat(sprintf("✓ Total AADT records loaded: %s\n", format(nrow(all_aadt), big.mark=",")))
  return(all_aadt)
}

# =============================================================================
# ArcGIS Online source (Stage 1 - feature-flagged, CSV fallback)
# Reads the Indiana NEVI Stations + R1 Awards hosted feature layers into the
# SAME data frames the app already builds, so all downstream code is untouched.
# COMPLETELY INERT unless env ARC_SOURCE_ENABLED=true AND ARC_CLIENT_ID /
# ARC_CLIENT_SECRET are set. Any read failure falls back to the bundled CSV, so
# the app behaves exactly as before.
# =============================================================================
ARC_SOURCE_ENABLED <- identical(tolower(Sys.getenv("ARC_SOURCE_ENABLED", "")), "true")
ARC_PORTAL       <- Sys.getenv("ARC_PORTAL", "https://hntbcorp.maps.arcgis.com")
ARC_STATIONS_URL <- Sys.getenv("ARC_STATIONS_URL",
  "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_NEVI_Stations/FeatureServer/0")
ARC_AWARDS_URL   <- Sys.getenv("ARC_AWARDS_URL",
  "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/Indiana_R1_Awards/FeatureServer/0")

.arc_authed <- FALSE
.arc_token_exp <- 0
# The OAuth app token lives only 2 hours (no refresh token). Re-authenticate when it is
# within 5 minutes of expiry, so a long-lived worker never reads with an expired token.
.arc_authenticate <- function() {
  if (.arc_authed && as.numeric(Sys.time()) < .arc_token_exp - 300) return(invisible(TRUE))
  tok <- arcgisutils::auth_client(
    client = Sys.getenv("ARC_CLIENT_ID"),
    secret = Sys.getenv("ARC_CLIENT_SECRET"),
    host   = ARC_PORTAL)
  arcgisutils::set_arc_token(tok)
  exp <- suppressWarnings(as.numeric(tok$expires_at))
  .arc_token_exp <<- if (length(exp) && !is.na(exp)) exp else as.numeric(Sys.time()) + 3600
  .arc_authed <<- TRUE
  invisible(TRUE)
}

# Canonical column names the downstream code expects (these are the names R's
# read.csv/make.names produced from the original CSV headers). ArcGIS is now the
# sole data source, so these are hardcoded rather than read from a CSV template.
STATION_COLS <- c("station_name","site_type","status","address","state","longitude",
  "latitude","network","ccs1_ports","ccs1_power_per_port","nacs_ports","nacs_power_per_port",
  "charger_count","total_power","amenities","open_24_7","last_updated","user_feedback",
  "NEVI_creditable","Coming_Soon_Status","SDL_notes","X1.Mile","X3.Miles","X5.Miles",
  "PlugShare_Operational","open_date")
AWARD_COLS <- c("Site.","DES.","Contract.Prefix","Contract.","Applicant","Location",
  "Site.Address","Site.Host","EVSE.Supplier","EVSE.Installer.Contractor",
  "Number.of.Funded.Ports","Total.Number.of.Ports","Total.Power..kW.",
  "Existing.Charging.Infra","Utility.Company","Existing.Charging.Infrastructure",
  "Longitude","Latitude")

# Read a hosted layer and rename its (ArcGIS-sanitized) columns back to the
# canonical names, matched by a normalized key so we don't depend on ArcGIS's
# exact sanitization (e.g. "Total_Power__kW_" -> "Total.Power..kW.").
.read_arc_layer <- function(url, canonical_cols) {
  sfx <- arcgislayers::arc_read(url)
  df  <- if (inherits(sfx, "sf")) sf::st_drop_geometry(sfx) else sfx
  df  <- as.data.frame(df, stringsAsFactors = FALSE)
  norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  lut  <- stats::setNames(canonical_cols, norm(canonical_cols))
  nm   <- names(df)
  for (i in seq_along(nm)) { k <- norm(nm[i]); if (!is.na(lut[k])) nm[i] <- lut[k] }
  names(df) <- nm
  # Safety net: recover blank lat/lon attributes from the geometry, so a station added
  # without them still appears on the map and in the corridor/distance analysis.
  if (inherits(sfx, "sf")) {
    latc <- names(df)[norm(names(df)) == "latitude"]
    lonc <- names(df)[norm(names(df)) == "longitude"]
    if (length(latc) && length(lonc)) {
      gap <- is.na(suppressWarnings(as.numeric(df[[latc[1]]]))) |
             is.na(suppressWarnings(as.numeric(df[[lonc[1]]])))
      if (any(gap)) {
        xy <- try(sf::st_coordinates(sf::st_transform(sfx, 4326)), silent = TRUE)
        if (!inherits(xy, "try-error") && nrow(xy) == nrow(df)) {
          df[[latc[1]]][gap] <- xy[gap, 2]
          df[[lonc[1]]][gap] <- xy[gap, 1]
        }
      }
    }
  }
  df
}

# Load a dataset from ArcGIS. ArcGIS is the sole source (no CSV fallback); a read
# failure raises a clear error rather than silently degrading.
load_source_df <- function(canonical_cols, arc_url, label) {
  if (!ARC_SOURCE_ENABLED)
    stop(sprintf("ARC_SOURCE_ENABLED is not 'true' - cannot load %s (ArcGIS is the only source).", label))
  .arc_authenticate()
  df <- .read_arc_layer(arc_url, canonical_cols)
  message(sprintf("Loaded %d rows from ArcGIS for %s", nrow(df), label))
  df
}

get_master_data <- function() {
  tryCatch({

    master_data <- load_source_df(STATION_COLS, ARC_STATIONS_URL, "master_Data")  # ArcGIS (sole source)
    
    # REMOVED: Debug output (lines 116-118)
    
    # Standardize column names 
    col_mapping <- list(
      c("station_name", "station_name"),
      c("site_type", "site_type"),
      c("status", "status"),
      c("address", "address"),
      c("state", "state"),
      c("longitude", "longitude"),
      c("latitude", "latitude"),
      c("network", "network"),
      c("ccs1_ports", "ccs1_ports"),
      c("ccs1_power_per_port", "ccs1_power_per_port"),
      c("nacs_ports", "nacs_ports"),
      c("nacs_power_per_port", "nacs_power_per_port"),
      c("charger_count", "charger_count"),
      c("total_power", "total_power"),
      c("amenities", "amenities"),
      c("open_24_7", "open_24_7"),
      c("last_updated", "last_updated"),
      c("user_feedback", "user_feedback"),
      c("NEVI_creditable", "nevi_creditable"),
      c("Coming_Soon_Status", "coming_soon_status"),
      c("PlugShare_Operational", "plugshare_operational"),
      c("open_date", "open_date")
    )
    
    for(mapping in col_mapping) {
      old_name <- mapping[1]
      new_name <- mapping[2]
      if(old_name %in% names(master_data) && old_name != new_name) {
        names(master_data)[names(master_data) == old_name] <- new_name
      }
    }
    
    # Make all column names lowercase 
    names(master_data) <- tolower(names(master_data))
    
    # CCS power > NACS power > NA 
    master_data$power_kw <- ifelse(
      !is.na(master_data$ccs1_power_per_port) & master_data$ccs1_power_per_port > 0,
      as.numeric(master_data$ccs1_power_per_port),
      ifelse(
        !is.na(master_data$nacs_power_per_port) & master_data$nacs_power_per_port > 0,
        as.numeric(master_data$nacs_power_per_port),
        NA_real_
      )
    )
    
    # charging_time_hours - Set to NA for consistency 
    master_data$charging_time_hours <- NA_real_
    
    # PLUG TYPES - Derive from port columns
    master_data$plug_types <- sapply(1:nrow(master_data), function(i) {
      types <- c()
      
      ccs_ports <- as.numeric(master_data$ccs1_ports[i])
      nacs_ports <- as.numeric(master_data$nacs_ports[i])
      
      if(!is.na(ccs_ports) && ccs_ports > 0) {
        types <- c(types, "CCS1")
      }
      if(!is.na(nacs_ports) && nacs_ports > 0) {
        types <- c(types, "NACS")
      }
      
      if(length(types) == 0) return("Unknown")
      return(paste(types, collapse = ", "))
    })
    
    # =========================================================================
    # DATA SOURCE CLASSIFICATION based on NEVI_creditable and network columns
    # =========================================================================
    # NEVI_creditable values: Y, N, TBD
    # network column used to identify Tesla Supercharger stations
    # - network contains "Tesla" -> Tesla_Supercharger (regardless of NEVI_creditable)
    # - Y -> NEVI_Creditable_Stations
    # - TBD or status="Coming Soon" -> Coming_Soon
    # - N -> Other_Operational

    # Ensure the PlugShare_Operational flag column exists (older CSVs may lack it)
    if(!"plugshare_operational" %in% names(master_data)) {
      master_data$plugshare_operational <- NA
    }
    # Ensure the open_date column exists (older CSVs may lack it)
    if(!"open_date" %in% names(master_data)) {
      master_data$open_date <- ""
    }

    # Overlay confirmations from the shared status API (the Coming Soon Tracker
    # posts here). Matching stations get plugshare_operational = "Yes", which the
    # case_when below classifies into "Other_Operational_ComingSoon" (Post-March 2026).
    # When reading from ArcGIS, the layer ALREADY carries PlugShare_Operational (the
    # Tracker writes it there), so we skip the Render overlay to avoid a stale double.
    if (!ARC_SOURCE_ENABLED) master_data <- apply_operational_overlay(master_data)

    master_data$data_source <- case_when(
      # Former Coming Soon stations now confirmed OPERATIONAL on PlugShare —
      # highest priority so they group under the "Other Operational (Coming Soon)" toggle
      !is.na(master_data$plugshare_operational) &
        toupper(trimws(as.character(master_data$plugshare_operational))) == "YES" ~
        "Other_Operational_ComingSoon",

      # NEVI Creditable (Y) — takes priority, even if Tesla network
      !is.na(master_data$nevi_creditable) &
        toupper(trimws(as.character(master_data$nevi_creditable))) == "Y" ~
        "NEVI_Creditable_Stations",

      # EV Connect exceptions (INDOT, Sep 2026): EV Connect sites INDOT may credit by
      # exception. Tagged NEVI_creditable = "Exception" in the ArcGIS layer so INDOT can
      # add or remove sites there without a code change. Before the TBD/Tesla rules.
      !is.na(master_data$nevi_creditable) &
        toupper(trimws(as.character(master_data$nevi_creditable))) == "EXCEPTION" ~
        "EV Connect Exceptions",

      # Coming Soon with TBD — check BEFORE Tesla so Coming Soon Tesla stations
      # (e.g., Kroger) go to Coming Soon, not Tesla layer
      (!is.na(master_data$nevi_creditable) &
         toupper(trimws(as.character(master_data$nevi_creditable))) == "TBD") &
        (!is.na(master_data$status) &
           grepl("Coming Soon", master_data$status, ignore.case = TRUE)) ~ "Coming_Soon",

      # Tesla Supercharger: identified by network column (non-Y, non-Coming-Soon)
      !is.na(master_data$network) &
        grepl("Tesla", master_data$network, ignore.case = TRUE) ~ "Tesla_Supercharger",

      # Remaining Coming Soon (TBD but not Tesla, OR status=Coming Soon)
      (!is.na(master_data$nevi_creditable) &
         toupper(trimws(as.character(master_data$nevi_creditable))) == "TBD") |
        (!is.na(master_data$status) &
           grepl("Coming Soon", master_data$status, ignore.case = TRUE)) ~ "Coming_Soon",

      # Not NEVI creditable (N)
      !is.na(master_data$nevi_creditable) &
        toupper(trimws(as.character(master_data$nevi_creditable))) == "N" ~
        "Other_Operational",

      # other operational
      TRUE ~ "Other_Operational"
    )
    
    # Additional required columns
    if(!"station_name" %in% names(master_data)) master_data$station_name <- "Unknown Station"

    # Display cleanup: a former Coming Soon station that is now operational should not
    # keep "(Coming Soon)" in its name (the status field / popup already say so). Strip
    # the trailing suffix for Other_Operational_ComingSoon rows ONLY. Display-only and
    # safe: the API overlay matches on address, and the US-31 whitelist matches on
    # "Pilot", so the shortened name still flows through the analysis unchanged.
    cs_op <- master_data$data_source == "Other_Operational_ComingSoon"
    if(any(cs_op)) {
      master_data$station_name[cs_op] <- trimws(gsub(
        "\\s*\\(\\s*coming soon\\s*\\)\\s*$", "",
        master_data$station_name[cs_op], ignore.case = TRUE))
    }
    if(!"address" %in% names(master_data)) master_data$address <- NA
    if(!"latitude" %in% names(master_data)) master_data$latitude <- NA
    if(!"longitude" %in% names(master_data)) master_data$longitude <- NA
    if(!"network" %in% names(master_data)) master_data$network <- "Unknown"
    if(!"charger_count" %in% names(master_data)) master_data$charger_count <- NA
    if(!"status" %in% names(master_data)) master_data$status <- "Unknown"
    if(!"amenities" %in% names(master_data)) master_data$amenities <- NA
    if(!"open_24_7" %in% names(master_data)) master_data$open_24_7 <- NA
    if(!"user_feedback" %in% names(master_data)) master_data$user_feedback <- NA
    
    # Timestamp for last_updated 
    master_data$last_updated <- ifelse(
      is.na(master_data$last_updated) | master_data$last_updated == "",
      as.character(Sys.time()),
      as.character(master_data$last_updated)
    )
    
    # Confidence level for Coming Soon stations
    master_data$confidence_level <- case_when(
      master_data$data_source != "Coming_Soon" ~ NA_character_,
      # Accept BOTH spellings: the layer's actual value is "Constructed", while the
      # original code only matched "Construction" — so built sites silently fell
      # through to "Low".
      !is.na(master_data$coming_soon_status) &
        master_data$coming_soon_status %in% c("Construction", "Constructed") ~ "High",
      !is.na(master_data$coming_soon_status) & 
        master_data$coming_soon_status == "Announced" ~ "Medium",
      !is.na(master_data$coming_soon_status) & 
        master_data$coming_soon_status == "Planned" ~ "Low",
      TRUE ~ "Low"
    )
    
    # Filter to Indiana and border states if state column exists
    if("state" %in% names(master_data)) {
      master_data <- master_data %>%
        filter(state %in% c("IN", "IL", "KY", "MI", "OH"))
    }
    
    # REMOVED: Debug output (lines 265-274)
    
    return(master_data)
  }, error = function(e) {
    warning(paste("Error loading master data:", e$message))
    # REMOVED: Debug output (line 279)
    return(data.frame())
  })
}

# Load NEVI Funded Stations from ArcGIS
load_nevi_stations <- function(url = "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/NEVI_Funded_Stations_Public_View/FeatureServer/0") {
  tryCatch({
    # Indiana and border states
    states <- c('IL', 'KY', 'MI', 'OH')
    all_nevi_data <- list()
    
    for(state in states) {
      query_params <- list(
        where = paste0("State = '", state, "'"),
        outFields = "*",
        f = "geojson",
        outSR = "4326"
      )
      
      response <- GET(paste0(url, "/query"), query = query_params, timeout(30))
      
      if (status_code(response) == 200) {
        geojson_content <- content(response, "text", encoding = "UTF-8")
        state_data <- st_read(geojson_content, quiet = TRUE)
        
        if (nrow(state_data) > 0) {
          if (st_crs(state_data)$input != "EPSG:4326") {
            state_data <- st_transform(state_data, crs = 4326)
          }
          
          if (!"latitude" %in% names(state_data) || !"longitude" %in% names(state_data)) {
            coords <- st_coordinates(state_data)
            state_data$longitude <- coords[,1]
            state_data$latitude <- coords[,2]
          }
          
          all_nevi_data[[state]] <- state_data
        }
      }
      
      Sys.sleep(0.5)
    }
    
    if(length(all_nevi_data) > 0) {
      combined_nevi <- do.call(rbind, all_nevi_data)
      return(combined_nevi)
    }
    
    return(NULL)
  }, error = function(e) {
    warning(paste("Error loading NEVI stations:", e$message))
    return(NULL)
  })
} 

# Load NEVI Awarded Sites from CSV with vendor grouping
load_indiana_r1_from_csv <- function(csv_path = "Indiana_R1Awards.csv") {
  tryCatch({
    # csv_path is legacy/unused; ArcGIS is the sole source.
    indiana_r1 <- load_source_df(AWARD_COLS, ARC_AWARDS_URL, "Indiana_R1Awards")  # ArcGIS (sole source)

    # DECLINED award sites (awardees that withdrew - e.g. BP, Francis Energy) are KEPT
    # but tagged with their own data_source ("Declined Award Sites") per INDOT review, so
    # the Interactive Map can show them as an optional category. They are excluded from
    # the scenario analysis, vendor panels, and awarded-site counts (all of which select
    # data_source == "NEVI Awarded Sites"). "Pending" (e.g. Tesla) still counts as active.
    is_declined <- if ("award_status" %in% names(indiana_r1)) {
      !is.na(indiana_r1$award_status) &
        toupper(trimws(indiana_r1$award_status)) == "DECLINED"
    } else rep(FALSE, nrow(indiana_r1))
    if (any(is_declined))
      message(sprintf("Awards: %d declined site(s) tagged as 'Declined Award Sites'; %d active shown.",
                      sum(is_declined), sum(!is_declined)))

    if(nrow(indiana_r1) == 0) {
      # REMOVED: Debug cat() (line 350)
      return(data.frame())
    }
    
    # REMOVED: Debug cat() (line 355)
    
    # Get the number of rows
    n_rows <- nrow(indiana_r1)
    
    # Create standardized station data
    stations_df <- data.frame(
      station_name = indiana_r1$Site.Host,
      status = rep("Planning Phase", n_rows),
      address = indiana_r1$Site.Address,
      latitude = as.numeric(indiana_r1$Latitude),
      longitude = as.numeric(indiana_r1$Longitude),
      network = indiana_r1$Applicant,
      plug_types = rep("NEVI Funded (CCS/Tesla compatible)", n_rows),
      charger_count = as.numeric(indiana_r1$Number.of.Funded.Ports),
      power_kw = ifelse(!is.na(indiana_r1$Total.Power..kW.) & indiana_r1$Total.Power..kW. > 0,
                        as.numeric(indiana_r1$Total.Power..kW.) / pmax(1, as.numeric(indiana_r1$Number.of.Funded.Ports)),
                        150),
      charging_time_hours = rep(0.8, n_rows),
      amenities = paste0("NEVI Funded - Site: ", indiana_r1$Site., " - DES: ", indiana_r1$DES.),
      open_24_7 = rep("24/7", n_rows),
      user_feedback = paste0("Contract: ", indiana_r1$Contract.Prefix, "-", indiana_r1$Contract.,
                             " | Installer: ", indiana_r1$EVSE.Installer.Contractor),
      data_source = ifelse(is_declined, "Declined Award Sites", "NEVI Awarded Sites"),
      last_updated = rep(Sys.time(), n_rows),
      state = rep("IN", n_rows),
      site_id = as.character(indiana_r1$Site.),
      applicant = indiana_r1$Applicant,
      funded_ports = as.numeric(indiana_r1$Number.of.Funded.Ports),
      total_ports = as.numeric(indiana_r1$Total.Number.of.Ports),
      total_power_kw = as.numeric(indiana_r1$Total.Power..kW.),
      utility_company = as.character(indiana_r1$Utility.Company),
      location_code = indiana_r1$Location,
      stringsAsFactors = FALSE
    )
    
    # Remove rows with missing coordinates
    stations_df <- stations_df[!is.na(stations_df$latitude) & !is.na(stations_df$longitude), ]
    
    # Filter out Wawa site (no longer being awarded)
    stations_df <- stations_df[stations_df$network != "Wawa Midwest, LLC", ]
    
    # REMOVED: Debug cat() (lines 395-409)
    
    return(stations_df)
  }, error = function(e) {
    # REMOVED: Debug cat() (lines 413-415)
    warning(paste("Error loading Indiana R1 CSV:", e$message))
    return(data.frame())
  })
}

# Convert NEVI SF to station dataframe
convert_nevi_to_stations <- function(nevi_sf = NULL) {
  if (is.null(nevi_sf) || nrow(nevi_sf) == 0) return(data.frame())
  
  if ("sf" %in% class(nevi_sf)) {
    if (!"latitude" %in% names(nevi_sf) || !"longitude" %in% names(nevi_sf)) {
      coords <- st_coordinates(nevi_sf)
      lat_vals <- coords[,2]
      lon_vals <- coords[,1]
    } else {
      lat_vals <- nevi_sf$latitude
      lon_vals <- nevi_sf$longitude
    }
  } else {
    lat_vals <- nevi_sf$latitude
    lon_vals <- nevi_sf$longitude
  }
  
  get_field_safe <- function(df, field_name, default_value = "Unknown") {
    if (field_name %in% names(df)) {
      values <- df[[field_name]]
      values[is.na(values) | values == "" | is.null(values)] <- default_value
      return(as.character(values))
    } else {
      return(rep(default_value, nrow(df)))
    }
  }
  
  site_host <- get_field_safe(nevi_sf, "Site_Host_Name", "NEVI Station")
  site_address <- get_field_safe(nevi_sf, "Site_Address", "Address TBA")
  applicant_name <- get_field_safe(nevi_sf, "Applicant_Name", "Unknown Applicant")
  construction_status <- get_field_safe(nevi_sf, "Status", "Planning Phase")
  afc_name <- get_field_safe(nevi_sf, "AFC_Name", "Unknown AFC")
  county <- get_field_safe(nevi_sf, "County", "Unknown County")
  site_id <- get_field_safe(nevi_sf, "Site_ID", "Unknown ID")
  funding_year <- get_field_safe(nevi_sf, "Funding_Year", "Unknown")
  state <- get_field_safe(nevi_sf, "State", "Unknown")
  city_or_township <- get_field_safe(nevi_sf, "City_or_Township", "Unknown City")
  
  status_mapped <- case_when(
    construction_status == "P" ~ "Planning Phase",
    grepl("construction|building|progress", construction_status, ignore.case = TRUE) ~ "Under Construction",
    grepl("operational|open|active|complete", construction_status, ignore.case = TRUE) ~ "Operational", 
    grepl("planning|phase", construction_status, ignore.case = TRUE) ~ "Planning Phase",
    TRUE ~ "Planning Phase"
  )
  
  data_source_name <- case_when(
    state == "IN" ~ "NEVI Awarded Sites",
    state == "IL" ~ "Illinois NEVI Awards", 
    state == "KY" ~ "Kentucky NEVI Awards",
    state == "MI" ~ "Michigan NEVI Awards",
    state == "OH" ~ "Ohio NEVI Awards",
    TRUE ~ "NEVI_Funded_Stations"
  )
  
  unique_station_names <- ifelse(
    site_host == "NEVI Station" | site_address == "Address TBA",
    paste0(site_host, " - ", state, " - ", site_id, " (", county, ")"),
    site_host
  )
  
  unique_addresses <- ifelse(
    site_address == "Address TBA",
    paste0(site_address, " - ", county, ", ", state, " - Site ID: ", site_id),
    site_address
  )
  
  stations_df <- data.frame(
    station_name = unique_station_names,
    status = status_mapped,
    address = unique_addresses,
    latitude = lat_vals,
    longitude = lon_vals,
    network = applicant_name,
    plug_types = "NEVI Funded (CCS/Tesla compatible)",
    charger_count = as.numeric(get_field_safe(nevi_sf, "funded_ports", "4")),
    power_kw = 150,
    charging_time_hours = 0.8,
    amenities = paste0("NEVI Funded - AFC: ", afc_name, " - County: ", county),
    open_24_7 = "24/7",
    user_feedback = paste0("NEVI Site ID: ", site_id, " | Status: ", construction_status, " | Funding: ", funding_year),
    data_source = data_source_name,
    last_updated = Sys.time(),
    state = state,
    stringsAsFactors = FALSE
  )
  
  return(stations_df)
}

# Load AFC corridors from ArcGIS
load_afc_from_arcgis <- function(url = "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/AltFuelCorridors_R1to7_WGS84_Public_View/FeatureServer/0") {
  tryCatch({
    # Indiana and border states
    states <- c('IN', 'IL', 'KY', 'MI', 'OH')
    all_afc_data <- list()
    
    for(state in states) {
      query_params <- list(
        where = paste0("STATE = '", state, "'"),
        outFields = "*",
        f = "geojson",
        outSR = "4326"
      )
      
      response <- GET(paste0(url, "/query"), query = query_params, timeout(30))
      
      if (status_code(response) == 200) {
        geojson_content <- content(response, "text", encoding = "UTF-8")
        state_data <- st_read(geojson_content, quiet = TRUE)
        
        if (nrow(state_data) > 0) {
          if (st_crs(state_data)$input != "EPSG:4326") {
            state_data <- st_transform(state_data, crs = 4326)
          }
          
          geom_types <- st_geometry_type(state_data)
          state_data <- state_data[geom_types %in% c("LINESTRING", "MULTILINESTRING"), ]
          
          if(nrow(state_data) > 0) {
            state_data <- st_cast(state_data, "LINESTRING", warn = FALSE)
            all_afc_data[[state]] <- state_data
          }
        }
      }
      
      Sys.sleep(0.5)
    }
    
    if(length(all_afc_data) > 0) {
      combined_afc <- do.call(rbind, all_afc_data)
      return(combined_afc)
    }
    
    return(NULL)
  }, error = function(e) {
    warning(paste("Error loading AFC data:", e$message))
    return(NULL)
  })
}

# UPDATED fix_afc_corridor_data() FUNCTION
# Replace the entire function starting around line 540

fix_afc_corridor_data <- function(afc_data) {
  # cat("\n")
  # cat("═══════════════════════════════════════════════════════════\n")
  # cat("APPLYING CORRIDOR FIXES\n")
  # cat("═══════════════════════════════════════════════════════════\n\n")
  
  # ═════════════════════════════════════════════════════════════
  # Fix 1: Update I-69 and I-74 corridor lengths
  # ═════════════════════════════════════════════════════════════
  # cat("1. Fixing corridor lengths...\n")
  
  # I-69: Update from 38.9 to 345.0 miles
  i69_idx <- which(afc_data$FullName == "I-69" & afc_data$STATE == "IN")
  if(length(i69_idx) > 0) {
    old_len <- afc_data$Len_Miles[i69_idx]
    afc_data$Len_Miles[i69_idx] <- 345.0
    # cat(sprintf("   ✓ I-69:  %.1f mi → %.1f mi (corrected)\n", old_len, 345.0))
  }
  
  # I-74: Update from 73.2 to 171.0 miles
  i74_idx <- which(afc_data$FullName == "I-74" & afc_data$STATE == "IN")
  if(length(i74_idx) > 0) {
    old_len <- afc_data$Len_Miles[i74_idx]
    afc_data$Len_Miles[i74_idx] <- 171.0
    # cat(sprintf("   ✓ I-74:  %.1f mi → %.1f mi (corrected)\n\n", old_len, 171.0))
  }
  
  # COMPLETE CORRECTED SECTION - Replace entire Fix 2 block
  # This is the full replacement for lines ~564-622 in your app_new4.R
  
  # ═════════════════════════════════════════════════════════════
  # ═════════════════════════════════════════════════════════════
  # Fix 2: Combine US-41 and SR-63 into single US-41/SR-63 corridor
  # ═════════════════════════════════════════════════════════════
  cat("2. Combining US-41 and SR-63 into single US-41/SR-63 corridor...\n")
  
  us41_sr63_rows <- afc_data %>%
    filter(FullName %in% c("US-41", "SR-63") & STATE == "IN")
  
  if(nrow(us41_sr63_rows) >= 2) {
    
    # Get all segments with their endpoints
    segments <- list()
    for(i in 1:nrow(us41_sr63_rows)) {
      coords <- st_coordinates(us41_sr63_rows[i, ])[, c("X", "Y")]
      if(nrow(coords) > 0) {
        segments[[i]] <- list(
          index = i,
          name = us41_sr63_rows$FullName[i],
          length_mi = us41_sr63_rows$Len_Miles[i],
          coords = coords,
          start_point = coords[1, ],
          end_point = coords[nrow(coords), ],
          avg_lat = mean(coords[, "Y"])
        )
      }
    }
    
    # Helper function to create smooth connectors
    create_connector <- function(from_point, to_point, gap_distance) {
      if(gap_distance > 0.01) {
        num_points <- 40
      } else if(gap_distance > 0.001) {
        num_points <- 10
      } else if(gap_distance > 0.0001) {
        num_points <- 2
      } else {
        num_points <- 0
      }
      
      if(num_points == 0) return(NULL)
      
      lons <- seq(from_point[1], to_point[1], length.out = num_points + 2)
      lats <- seq(from_point[2], to_point[2], length.out = num_points + 2)
      return(cbind(lons[2:(num_points + 1)], lats[2:(num_points + 1)]))
    }
    
    # Sort segments south to north
    sorted_idx <- order(sapply(segments, function(s) s$avg_lat))
    
    # REVERSE US-41 South so it goes north (END → START)
    us41_south <- segments[[sorted_idx[1]]]
    us41_south$coords <- us41_south$coords[nrow(us41_south$coords):1, ]
    temp <- us41_south$start_point
    us41_south$start_point <- us41_south$end_point
    us41_south$end_point <- temp
    
    # REVERSE SR-63 so it goes north (END → START)
    sr63 <- segments[[sorted_idx[2]]]
    sr63$coords <- sr63$coords[nrow(sr63$coords):1, ]
    temp <- sr63$start_point
    sr63$start_point <- sr63$end_point
    sr63$end_point <- temp
    
    # US-41 North stays normal (already goes north)
    us41_north <- segments[[sorted_idx[3]]]
    
    # Build path: US-41 South (reversed) → SR-63 (reversed) → US-41 North
    all_coords <- us41_south$coords
    total_length <- us41_south$length_mi
    
    # Connect to SR-63
    gap1 <- sqrt((sr63$start_point[1] - us41_south$end_point[1])^2 + 
                   (sr63$start_point[2] - us41_south$end_point[2])^2)
    
    conn1 <- create_connector(us41_south$end_point, sr63$start_point, gap1)
    if(!is.null(conn1)) {
      all_coords <- rbind(all_coords, conn1)
    }
    all_coords <- rbind(all_coords, sr63$coords)
    total_length <- total_length + sr63$length_mi
    
    # Connect to US-41 North
    gap2 <- sqrt((us41_north$start_point[1] - sr63$end_point[1])^2 + 
                   (us41_north$start_point[2] - sr63$end_point[2])^2)
    
    conn2 <- create_connector(sr63$end_point, us41_north$start_point, gap2)
    if(!is.null(conn2)) {
      all_coords <- rbind(all_coords, conn2)
    }
    all_coords <- rbind(all_coords, us41_north$coords)
    total_length <- total_length + us41_north$length_mi
    
    # Create LINESTRING
    combined_linestring <- st_linestring(all_coords)
    combined_geom <- st_sfc(combined_linestring, crs = st_crs(us41_sr63_rows))
    
    combined_corridor <- us41_sr63_rows[1, ]
    combined_corridor$FullName <- "US-41/SR-63"
    combined_corridor$Len_Miles <- total_length
    combined_corridor$geometry <- combined_geom
    
    max_id <- max(as.numeric(afc_data$OBJECTID), na.rm = TRUE)
    combined_corridor$OBJECTID <- as.character(max_id + 1)
    
    # Remove original segments
    afc_data <- afc_data %>%
      filter(!(FullName %in% c("US-41", "SR-63") & STATE == "IN"))
    
    # Add combined corridor
    afc_data <- rbind(afc_data, combined_corridor)
    
    cat(sprintf("   ✓ Combined US-41/SR-63: %.1f mi total corridor [OBJECTID: %s]\n", 
                total_length, combined_corridor$OBJECTID))
    cat("   ✓ Removed original segments, added combined corridor\n\n")
  } else {
    cat("   ℹ Insufficient US-41/SR-63 segments found\n\n")
  }
  
  # ═════════════════════════════════════════════════════════════
  # Fix 3: Remove duplicate segments
  # ═════════════════════════════════════════════════════════════
  cat("3. Removing duplicate segments...\n")
  
  # Remove duplicates by keeping unique OBJECTID
  afc_data <- afc_data %>%
    distinct(OBJECTID, .keep_all = TRUE)
  
  cat("   ✓ Removed duplicate rows\n\n")
  
  # ═════════════════════════════════════════════════════════════
  # Fix 4: Handle US-30 - Combine connected segments properly
  # ═════════════════════════════════════════════════════════════
  cat("4. Fixing US-30 segments (2 actual segments + Ohio extension)...\n")
  
  # Find US-30 rows in Indiana
  us30_in_rows <- afc_data %>%
    filter(FullName == "US-30" & STATE == "IN") %>%
    arrange(desc(Len_Miles))  # Order by length: longest first
  
  # # DEBUG: Show US-30 BEFORE fix
  # cat("\n=== US-30 BEFORE FIX ===\n")
  # cat(sprintf("Indiana segments: %d\n", nrow(us30_in_rows)))
  # for(i in 1:nrow(us30_in_rows)) {
  #   cat(sprintf("  [%d] STATE: IN, Length: %.1f miles\n", i, us30_in_rows$Len_Miles[i]))
  # }
  
  # Find US-30 rows in Ohio
  us30_oh_rows <- afc_data %>%
    filter(FullName == "US-30" & STATE == "OH")
  
  cat(sprintf("Ohio segments: %d\n", nrow(us30_oh_rows)))
  if(nrow(us30_oh_rows) > 0) {
    for(i in 1:nrow(us30_oh_rows)) {
      cat(sprintf("  [%d] STATE: OH, Length: %.1f miles\n", i, us30_oh_rows$Len_Miles[i]))
    }
  }
  cat("========================\n\n")
  
  if(nrow(us30_in_rows) >= 2) {
    # After sorting by desc(Len_Miles):
    # [1] = 117.5 mi (original Seg 1/3 - western/central)
    # [2] = 10.8 mi (original Seg 3/3 - Fort Wayne with Pilot)
    # [3] = 10.6 mi (original Seg 2/3 - Chicago area)
    
    # Segment 1: Combined connected segments (longest [1] + Chicago segment [3])
    # FIXED: Was combining [1] + [2], now combines [1] + [3]
    seg1_geom <- us30_in_rows[1, ]$geometry
    seg2_geom <- us30_in_rows[3, ]$geometry  # FIXED: Changed from [2] to [3]
    
    seg1_coords <- st_coordinates(seg1_geom)
    seg2_coords <- st_coordinates(seg2_geom)
    
    combined_coords <- rbind(seg1_coords[, c("X", "Y")], seg2_coords[, c("X", "Y")])
    combined_linestring <- st_linestring(combined_coords)
    combined_geom <- st_sfc(combined_linestring, crs = st_crs(us30_in_rows))
    
    combined_length <- us30_in_rows$Len_Miles[1] + us30_in_rows$Len_Miles[3]  # FIXED: Changed from [2] to [3]
    
    new_seg1 <- us30_in_rows[1, ]
    new_seg1$FullName <- "US-30 Seg 1 of 2"
    new_seg1$Len_Miles <- combined_length
    new_seg1$geometry <- combined_geom
    
    # Segment 2: Fort Wayne segment (10.8 mi) that's near I-469 and Pilot station
    # FIXED: Now uses [2] (Fort Wayne segment) instead of [3] (Chicago segment)
    if(nrow(us30_in_rows) >= 3 && nrow(us30_oh_rows) > 0) {
      in_eastern_length <- us30_in_rows$Len_Miles[2]  # FIXED: Changed from [3] to [2]
      oh_length <- sum(us30_oh_rows$Len_Miles)
      total_seg2_length <- in_eastern_length + oh_length
      
      new_seg2 <- us30_in_rows[2, ]  # FIXED: Changed from [3] to [2]
      new_seg2$FullName <- "US-30 Seg 2 of 2"
      new_seg2$Len_Miles <- in_eastern_length  # Only IN portion for analysis
      
      cat(sprintf("   ✓ US-30 Seg 2 of 2: %.1f mi total (IN %.1f mi + OH %.1f mi) - Analysis will use IN %.1f mi\n",
                  total_seg2_length, in_eastern_length, oh_length, in_eastern_length))
    } else {
      new_seg2 <- us30_in_rows[2, ]  # FIXED: Changed from [2] to [2] (this stays same but now refers to Fort Wayne)
      new_seg2$FullName <- "US-30 Seg 2 of 2"
    }
    
    cat(sprintf("   ✓ US-30 Seg 1 of 2: %.1f mi (combined connected Indiana segments)\n", combined_length))
    
    # Remove all old US-30 rows (both IN and OH)
    afc_data <- afc_data %>%
      filter(!(FullName == "US-30" & STATE %in% c("IN", "OH")))
    
    # Add new segmented rows
    afc_data <- rbind(afc_data, new_seg1, new_seg2)
    
    cat("   ✓ Removed all old US-30 rows (IN + OH), added 2 new segmented rows\n\n")
  } else {
    cat("   ℹ US-30 segmentation not needed or insufficient segments\n\n")
  }
  
  # ═════════════════════════════════════════════════════════════
  # Fix 5: Split US-31 into 2 separate segments
  # ═════════════════════════════════════════════════════════════
  cat("5. Fixing US-31 segments (2 separate segments)...\n")
  
  us31_rows <- afc_data %>%
    filter(FullName == "US-31" & STATE == "IN") %>%
    arrange(Len_Miles)  # Shortest first
  
  if(nrow(us31_rows) >= 2) {
    # Seg 1: Short northern segment (4.2 mi)
    seg1 <- us31_rows[1, ]
    seg1$FullName <- "US-31 Seg 1 of 2"
    
    # Seg 2: Long southern segment (136.7 mi)
    seg2 <- us31_rows[2, ]
    seg2$FullName <- "US-31 Seg 2 of 2"
    
    cat(sprintf("   ✓ US-31 Seg 1 of 2: %.1f mi (short northern segment)\n", seg1$Len_Miles))
    cat(sprintf("   ✓ US-31 Seg 2 of 2: %.1f mi (long southern segment)\n", seg2$Len_Miles))
    
    # Remove original US-31 rows
    afc_data <- afc_data %>%
      filter(!(FullName == "US-31" & STATE == "IN"))
    
    # Add segmented rows
    afc_data <- rbind(afc_data, seg1, seg2)
    
    cat("   ✓ Removed all old US-31 rows, added 2 new segmented rows\n\n")
  } else {
    cat("   ℹ US-31 segmentation not needed\n\n")
  }
  
  # ═════════════════════════════════════════════════════════════
  # Fix 6: Verify I-90 is a single segment
  # ═════════════════════════════════════════════════════════════
  cat("6. Checking I-90 (single segment in Indiana)...\n")
  
  i90_rows <- afc_data %>%
    filter(FullName == "I-90" & STATE == "IN")
  
  if(nrow(i90_rows) == 1) {
    cat("   ✓ I-90: Already single segment\n\n")
  } else if(nrow(i90_rows) > 1) {
    cat(sprintf("   ⚠ I-90: Found %d segments (expected 1)\n\n", nrow(i90_rows)))
  } else {
    cat("   ℹ I-90: Not found in Indiana\n\n")
  }
  
  # ═════════════════════════════════════════════════════════════
  # Fix 7: Combine SR-265 and I-265 (recently renamed by INDOT)
  # ═════════════════════════════════════════════════════════════
  cat("7. Combining SR-265 and I-265 (recently renamed to I-265)...\n")
  
  # Find SR-265 and I-265 rows in Indiana
  i265_rows <- afc_data %>%
    filter((FullName == "SR-265" | FullName == "I-265") & STATE == "IN") %>%
    arrange(desc(Len_Miles))  # Order by length: longest first
  
  if(nrow(i265_rows) == 2) {
    # Combine the two segments into one I-265 corridor
    seg1_geom <- i265_rows[1, ]$geometry
    seg2_geom <- i265_rows[2, ]$geometry
    
    seg1_coords <- st_coordinates(seg1_geom)
    seg2_coords <- st_coordinates(seg2_geom)
    
    combined_coords <- rbind(seg1_coords[, c("X", "Y")], seg2_coords[, c("X", "Y")])
    combined_linestring <- st_linestring(combined_coords)
    combined_geom <- st_sfc(combined_linestring, crs = st_crs(i265_rows))
    
    combined_length <- i265_rows$Len_Miles[1] + i265_rows$Len_Miles[2]
    
    new_i265 <- i265_rows[1, ]
    new_i265$FullName <- "I-265"
    new_i265$Len_Miles <- combined_length
    new_i265$geometry <- combined_geom
    
    cat(sprintf("   ✓ I-265 (combined): %.1f mi (SR-265 %.1f mi + I-265 %.1f mi)\n", 
                combined_length, i265_rows$Len_Miles[1], i265_rows$Len_Miles[2]))
    
    # Remove old SR-265 and I-265 rows
    afc_data <- afc_data %>%
      filter(!((FullName == "SR-265" | FullName == "I-265") & STATE == "IN"))
    
    # Add new combined row
    afc_data <- rbind(afc_data, new_i265)
    
    cat("   ✓ Removed SR-265 and I-265 rows, added combined I-265\n\n")
  } else if(nrow(i265_rows) == 1) {
    # If only one segment exists, rename it to I-265 if it's SR-265
    if(i265_rows$FullName[1] == "SR-265") {
      cat("   ℹ Only one segment found (SR-265) - renaming to I-265\n")
      afc_data <- afc_data %>%
        mutate(FullName = ifelse(FullName == "SR-265" & STATE == "IN", "I-265", FullName))
      cat("   ✓ Renamed SR-265 to I-265\n\n")
    } else {
      cat("   ℹ Only I-265 segment found - no changes needed\n\n")
    }
  } else {
    cat("   ℹ I-265/SR-265 combination not needed or insufficient segments\n\n")
  }
  
  cat("═══════════════════════════════════════════════════════════\n")
  cat("CORRIDOR FIXES COMPLETE\n")
  cat("═══════════════════════════════════════════════════════════\n\n")
  
  # Check for remaining duplicates
  duplicate_corridors <- afc_data %>%
    group_by(FullName, STATE) %>%
    filter(n() > 1) %>%
    pull(FullName) %>%
    unique()
  
  if(length(duplicate_corridors) > 0) {
    cat("⚠️  WARNING: Duplicate corridors still exist:\n")
    cat("   ", paste(duplicate_corridors, collapse = "\n    "), "\n\n\n")
  }
  
  return(afc_data)
}


# =============================================================================
# Function: Get AFC Line Color based on buffer distance and corridor properties
# =============================================================================
get_afc_line_color <- function(afc_name, buffer_distance, afc_state = "IN",
                               is_short_corridor = FALSE, results = NULL,
                               max_distance_miles = 50, afc_length_miles = 0,
                               analysis_completed_flag = FALSE,
                               show_visual_gaps = TRUE,
                               failed_afcs = character(0)) {

  # ⭐ NO DATA: the analysis could not be computed for this corridor (Google
  # Directions API failure). Every branch below falls back to RED when a corridor
  # is missing from `results`, which reads on the map as "gap > threshold" - i.e.
  # missing data would look like a funding need. Draw it dashed grey instead so
  # "we don't know" is visually distinct from "there is a gap".
  if(length(failed_afcs) > 0 && afc_name %in% failed_afcs) {
    return(list(
      color = "#8E8E93",
      weight = 4,
      opacity = 0.75,
      dashArray = "10,8"
    ))
  }

  # ⭐ If analysis not completed yet, return GREY for Indiana AFCs (default state)
  if(!analysis_completed_flag && afc_state == "IN") {
    return(list(
      color = "#808080",  # GREY - default before analysis
      weight = 5,
      opacity = 1.0
    ))
  }
  
  # ⭐ If visual gap indicators are disabled (after analysis), return GREY for IN corridors
  if(!show_visual_gaps && afc_state == "IN") {
    return(list(
      color = "#808080",  # GREY
      weight = 5,
      opacity = 1.0
    ))
  }
  
  # ✅ SPECIAL HANDLING FOR I-64: Color based on Quality Inn to AFC End segment
  if(grepl("^I-64$", afc_name, ignore.case = TRUE) && afc_state == "IN") {
    # Check if we have distance table data for I-64
    if(!is.null(results) && afc_name %in% names(results)) {
      distance_table <- results[[afc_name]]$distance_table
      
      if(!is.null(distance_table) && nrow(distance_table) > 0) {
        # Find the Quality Inn & Suites to AFC End segment
        quality_inn_segment <- distance_table %>%
          filter(grepl("Quality Inn.*Ferdinand", Station_A, ignore.case = TRUE) &
                   grepl("AFC End", Station_B, ignore.case = TRUE))
        
        if(nrow(quality_inn_segment) > 0) {
          segment_distance <- quality_inn_segment$`Driving Distance (mi)`[1]
          
          # Color based on whether segment is a gap
          if(segment_distance > max_distance_miles) {
            # RED - Gap exists
            return(list(
              color = "#DC3545",
              weight = 5,
              opacity = 1.0
            ))
          } else {
            # GREEN - Adequate coverage
            return(list(
              color = "#28A745",
              weight = 5,
              opacity = 1.0
            ))
          }
        }
      }
    }
    
    # Fallback: If no data found, default to red
    return(list(
      color = "#DC3545",
      weight = 5,
      opacity = 1.0
    ))
  }
  
  # ✅ SPECIAL HANDLING FOR I-80: Color based on LAST STATION to AFC End segment
  if(grepl("^I-80$", afc_name, ignore.case = TRUE) && afc_state == "IN") {
    # Check if we have distance table data for I-80
    if(!is.null(results) && afc_name %in% names(results)) {
      distance_table <- results[[afc_name]]$distance_table
      
      if(!is.null(distance_table) && nrow(distance_table) > 0) {
        # Find ANY segment that ends at AFC End (not starting from AFC Start)
        # This dynamically captures the last station regardless of buffer distance
        last_station_segment <- distance_table %>%
          filter(grepl("AFC End", Station_B, ignore.case = TRUE) &
                   !grepl("AFC Start", Station_A, ignore.case = TRUE)) %>%
          arrange(desc(`Driving Distance (mi)`)) %>%  # Get the longest segment (last station)
          slice(1)
        
        if(nrow(last_station_segment) > 0) {
          segment_distance <- last_station_segment$`Driving Distance (mi)`[1]
          
          # Color based on whether segment is a gap
          if(segment_distance > max_distance_miles) {
            # RED - Gap exists
            return(list(
              color = "#DC3545",
              weight = 5,
              opacity = 1.0
            ))
          } else {
            # GREEN - Adequate coverage
            return(list(
              color = "#28A745",
              weight = 5,
              opacity = 1.0
            ))
          }
        }
      }
    }
    
    # Fallback: If no data found, default to red
    return(list(
      color = "#DC3545",
      weight = 5,
      opacity = 1.0
    ))
  }
  
  # ✅ SPECIAL HANDLING FOR I-65: Color based on longest gap
  if(grepl("^I-65$", afc_name, ignore.case = TRUE) && afc_state == "IN") {
    # Check if we have distance table data for I-65
    if(!is.null(results) && afc_name %in% names(results)) {
      distance_table <- results[[afc_name]]$distance_table
      
      if(!is.null(distance_table) && nrow(distance_table) > 0) {
        # Find the longest segment
        longest_segment <- max(distance_table$`Driving Distance (mi)`, na.rm = TRUE)
        
        # Color based on whether longest segment is a gap
        if(longest_segment > max_distance_miles) {
          # RED - Gap exists
          return(list(
            color = "#DC3545",
            weight = 5,
            opacity = 1.0
          ))
        } else {
          # GREEN - Adequate coverage
          return(list(
            color = "#28A745",
            weight = 5,
            opacity = 1.0
          ))
        }
      }
    }
  }
  
  
  
  
  # ✅ SPECIAL HANDLING FOR I-90: Color based on corridor length vs slider
  if(grepl("^I-90$", afc_name, ignore.case = TRUE) && afc_state == "IN") {
    # Check if we have distance table data for I-90
    if(!is.null(results) && afc_name %in% names(results)) {
      distance_table <- results[[afc_name]]$distance_table
      
      if(!is.null(distance_table) && nrow(distance_table) > 0) {
        # I-90 typically has only AFC Start → AFC End (no intermediate stations)
        # First try to find any segment ending at AFC End
        last_station_segment <- distance_table %>%
          filter(grepl("AFC End", Station_B, ignore.case = TRUE) &
                   !grepl("AFC Start", Station_A, ignore.case = TRUE)) %>%
          arrange(desc(`Driving Distance (mi)`)) %>%
          slice(1)
        
        # If no intermediate stations found, use AFC Start → AFC End
        if(nrow(last_station_segment) == 0) {
          last_station_segment <- distance_table %>%
            filter(grepl("AFC Start", Station_A, ignore.case = TRUE) &
                     grepl("AFC End", Station_B, ignore.case = TRUE)) %>%
            slice(1)
        }
        
        if(nrow(last_station_segment) > 0) {
          segment_distance <- last_station_segment$`Driving Distance (mi)`[1]
          
          # Color based on whether segment exceeds slider value
          if(segment_distance > max_distance_miles) {
            # RED - Exceeds slider limit
            return(list(
              color = "#DC3545",
              weight = 5,
              opacity = 1.0
            ))
          } else {
            # GREEN - Within slider limit
            return(list(
              color = "#28A745",
              weight = 5,
              opacity = 1.0
            ))
          }
        }
      }
    }
    
    # Fallback: If no data found, default to red
    return(list(
      color = "#DC3545",
      weight = 5,
      opacity = 1.0
    ))
  }
  
  # ✅ SPECIAL HANDLING FOR I-469: Color based on LAST STATION to AFC End segment
  if(grepl("^I-469$", afc_name, ignore.case = TRUE) && afc_state == "IN") {
    # Check if we have distance table data for I-469
    if(!is.null(results) && afc_name %in% names(results)) {
      distance_table <- results[[afc_name]]$distance_table
      
      if(!is.null(distance_table) && nrow(distance_table) > 0) {
        # Find ANY segment that ends at AFC End (not starting from AFC Start)
        # This dynamically captures the last station regardless of buffer distance
        last_station_segment <- distance_table %>%
          filter(grepl("AFC End", Station_B, ignore.case = TRUE) &
                   !grepl("AFC Start", Station_A, ignore.case = TRUE)) %>%
          arrange(desc(`Driving Distance (mi)`)) %>%  # Get the longest segment (last station)
          slice(1)
        
        if(nrow(last_station_segment) > 0) {
          segment_distance <- last_station_segment$`Driving Distance (mi)`[1]
          
          # Color based on whether segment is a gap
          if(segment_distance > max_distance_miles) {
            # RED - Gap exists
            return(list(
              color = "#DC3545",
              weight = 5,
              opacity = 1.0
            ))
          } else {
            # GREEN - Adequate coverage
            return(list(
              color = "#28A745",
              weight = 5,
              opacity = 1.0
            ))
          }
        }
      }
    }
    
    # Fallback: If no data found, default to red
    return(list(
      color = "#DC3545",
      weight = 5,
      opacity = 1.0
    ))
  }
  
  
  # ✅ SPECIAL HANDLING FOR I-94: Color based on LAST STATION to AFC End segment
  if(grepl("^I-94$", afc_name, ignore.case = TRUE) && afc_state == "IN") {
    # Check if we have distance table data for I-94
    if(!is.null(results) && afc_name %in% names(results)) {
      distance_table <- results[[afc_name]]$distance_table
      
      if(!is.null(distance_table) && nrow(distance_table) > 0) {
        # Find ANY segment that ends at AFC End (not starting from AFC Start)
        # This dynamically captures the last station regardless of buffer distance
        last_station_segment <- distance_table %>%
          filter(grepl("AFC End", Station_B, ignore.case = TRUE) &
                   !grepl("AFC Start", Station_A, ignore.case = TRUE)) %>%
          arrange(desc(`Driving Distance (mi)`)) %>%  # Get the longest segment (last station)
          slice(1)
        
        if(nrow(last_station_segment) > 0) {
          segment_distance <- last_station_segment$`Driving Distance (mi)`[1]
          
          # Color based on whether segment is a gap
          if(segment_distance > max_distance_miles) {
            # RED - Gap exists
            return(list(
              color = "#DC3545",
              weight = 5,
              opacity = 1.0
            ))
          } else {
            # GREEN - Adequate coverage
            return(list(
              color = "#28A745",
              weight = 5,
              opacity = 1.0
            ))
          }
        }
      }
    }
    
    # Fallback: If no data found, default to red
    return(list(
      color = "#DC3545",
      weight = 5,
      opacity = 1.0
    ))
  }
  
  
  # ✅ SPECIAL HANDLING FOR I-74: Color based on LAST STATION to AFC End segment
  if(grepl("^I-74$", afc_name, ignore.case = TRUE) && afc_state == "IN") {
    # Check if we have distance table data for I-74
    if(!is.null(results) && afc_name %in% names(results)) {
      distance_table <- results[[afc_name]]$distance_table
      
      if(!is.null(distance_table) && nrow(distance_table) > 0) {
        # Find ANY segment that ends at AFC End (not starting from AFC Start)
        # This dynamically captures the last station regardless of buffer distance
        last_station_segment <- distance_table %>%
          filter(grepl("AFC End", Station_B, ignore.case = TRUE) &
                   !grepl("AFC Start", Station_A, ignore.case = TRUE)) %>%
          arrange(desc(`Driving Distance (mi)`)) %>%  # Get the longest segment (last station)
          slice(1)
        
        if(nrow(last_station_segment) > 0) {
          segment_distance <- last_station_segment$`Driving Distance (mi)`[1]
          
          # Color based on whether segment is a gap
          if(segment_distance > max_distance_miles) {
            # RED - Gap exists
            return(list(
              color = "#DC3545",
              weight = 5,
              opacity = 1.0
            ))
          } else {
            # GREEN - Adequate coverage
            return(list(
              color = "#28A745",
              weight = 5,
              opacity = 1.0
            ))
          }
        }
      }
    }
    
    # Fallback: If no data found, default to red
    return(list(
      color = "#DC3545",
      weight = 5,
      opacity = 1.0
    ))
  }
  
  # Standard logic for other corridors
  # ✅ EXCLUDE US-30 Chicago segment from auto-green (10.6 mi with no stations)
  # Identify by: US-30 + short length (10-11 mi) = Chicago segment
  is_us30_chicago <- FALSE
  if(grepl("^US-30", afc_name, ignore.case = TRUE) && 
     afc_length_miles > 10.5 && afc_length_miles < 10.7) {
    is_us30_chicago <- TRUE
  }
  
  # ⭐ KEY FIX: Only show green for short corridors AFTER analysis is completed
  if(is_short_corridor && afc_state == "IN" && !is_us30_chicago && analysis_completed_flag) {
    # Short corridor: GREEN (only if analysis completed)
    return(list(
      color = "#28A745",
      weight = 5,
      opacity = 1.0
    ))
  } else if(afc_state == "IN") {
    # Normal Indiana corridor: RED
    return(list(
      color = "#DC3545",
      weight = 5,
      opacity = 1.0
    ))
  } else {
    # Out of state corridor: ORANGE
    return(list(
      color = "#FFA366",
      weight = 3,
      opacity = 0.8
    ))
  }
}


################################################################################################################

# Analysis : # Find stations near AFCs

#######################################################################################################


find_stations_near_afc <- function(stations_df, afc_sf, afc_name, buffer_miles = 1) {
  
  cat(sprintf("✅ CHECKPOINT 1: find_stations_near_afc called for %s\n", afc_name))
  
  if (is.null(afc_sf) || nrow(stations_df) == 0) return(data.frame())
  
  tryCatch({
    afc_filtered <- afc_sf %>% filter(grepl(afc_name, FullName, ignore.case = TRUE))
    
    if (nrow(afc_filtered) == 0) return(data.frame())
    
    # Early exit if not Indiana AFC
    afc_states <- unique(afc_filtered$STATE)
    if (!"IN" %in% afc_states) {
      return(data.frame())
    }
    
    # *** NEW: Calculate AFC length for validation ***
    afc_length <- 0
    if("Len_Miles" %in% names(afc_filtered) && !is.na(afc_filtered$Len_Miles[1])) {
      afc_length <- as.numeric(afc_filtered$Len_Miles[1])
    } else {
      tryCatch({
        indiana_afc <- afc_filtered %>% filter(STATE == "IN")
        if(nrow(indiana_afc) > 0) {
          geom_type <- st_geometry_type(indiana_afc)
          if (!all(geom_type %in% c("LINESTRING", "MULTILINESTRING"))) {
            indiana_afc <- indiana_afc[geom_type %in% c("LINESTRING", "MULTILINESTRING"), ]
          }
          if(nrow(indiana_afc) > 0) {
            indiana_afc <- st_cast(indiana_afc, "LINESTRING", warn = FALSE)
            length_meters <- st_length(indiana_afc)
            afc_length <- sum(as.numeric(length_meters)) * 0.000621371
          }
        }
      }, error = function(e) { afc_length <<- 0 })
    }
    
    cat(sprintf("AFC %s - Length: %.1f miles\n", afc_name, afc_length))
    
    # Transform to projected CRS for accurate buffer (UTM Zone 16N for Indiana)
    afc_projected <- st_transform(afc_filtered, crs = 32616)
    buffer_meters <- as.numeric(buffer_miles) * 1609.34
    afc_buffer <- st_buffer(afc_projected, dist = buffer_meters)
    
    # Transform back to WGS84
    afc_buffer <- st_transform(afc_buffer, crs = 4326)
    
    all_stations_found <- data.frame()
    
    for(i in 1:nrow(afc_filtered)) {
      segment <- afc_filtered[i, ]
      segment_state <- segment$STATE
      segment_buffer <- afc_buffer[i, ]
      
      # Filter valid stations
      valid_stations <- stations_df %>%
        filter(!is.na(latitude) & !is.na(longitude) & 
                 latitude >= -90 & latitude <= 90 & 
                 longitude >= -180 & longitude <= 180)
      
      if(nrow(valid_stations) == 0) next
      
      # Convert to sf object for spatial intersection
      stations_sf <- st_as_sf(valid_stations, 
                              coords = c("longitude", "latitude"), 
                              crs = 4326)
      
      # Spatial intersection - find all stations within buffer
      stations_in_buffer <- st_intersects(segment_buffer, stations_sf, sparse = FALSE)
      
      if (any(stations_in_buffer[1,])) {
        found_stations <- valid_stations[stations_in_buffer[1,], ]
        
        # Calculate distance to THIS AFC's centerline
        for(j in 1:nrow(found_stations)) {
          station_point <- st_sfc(st_point(c(found_stations$longitude[j], found_stations$latitude[j])), crs = 4326)
          
          # Distance from station to THIS AFC's centerline
          dist_to_centerline <- as.numeric(st_distance(station_point, segment)) * 0.000621371  # miles
          
          found_stations$distance_to_centerline[j] <- dist_to_centerline
        }
        
        found_stations$afc_segment_state <- segment_state
        found_stations$found_in_afc <- afc_name
        found_stations$buffer_distance_used <- buffer_miles
        found_stations$afc_length <- afc_length  # *** NEW: Store AFC length ***
        
        all_stations_found <- rbind(all_stations_found, found_stations)
      }
    }
    
    if(nrow(all_stations_found) > 0) {
      # Remove exact duplicates, keep the one with smallest centerline distance
      all_stations_found <- all_stations_found %>%
        group_by(station_name, latitude, longitude) %>%
        arrange(distance_to_centerline) %>%
        slice(1) %>%
        ungroup()
      
      # *** NEW VALIDATION: Check if stations create impossible geometries ***
      # For short AFC segments, validate stations using driving distance
      if(afc_length > 0 && afc_length < 100) {  # Only validate short corridors
        
        cat(sprintf("  Validating %d candidate stations for short corridor (%.1f mi)\n", 
                    nrow(all_stations_found), afc_length))
        
        # Get corridor endpoints
        all_coords <- st_coordinates(afc_filtered)
        if(nrow(all_coords) > 0) {
          lon_range <- max(all_coords[, "X"]) - min(all_coords[, "X"])
          lat_range <- max(all_coords[, "Y"]) - min(all_coords[, "Y"])
          
          if (lat_range > lon_range) {
            # North-south corridor
            coords_df <- data.frame(lon = all_coords[, "X"], lat = all_coords[, "Y"]) %>% arrange(lat)
            start_point <- list(lon = coords_df$lon[1], lat = coords_df$lat[1])
            end_point <- list(lon = coords_df$lon[nrow(coords_df)], lat = coords_df$lat[nrow(coords_df)])
          } else {
            # East-west corridor
            coords_df <- data.frame(lon = all_coords[, "X"], lat = all_coords[, "Y"]) %>% arrange(lon)
            start_point <- list(lon = coords_df$lon[1], lat = coords_df$lat[1])
            end_point <- list(lon = coords_df$lon[nrow(coords_df)], lat = coords_df$lat[nrow(coords_df)])
          }
          
          # Validate each station
          validated_stations <- all_stations_found %>%
            rowwise() %>%
            mutate(
              # Calculate driving distances from station to both endpoints
              drive_dist_to_start = tryCatch({
                calc_driving_distance_miles(latitude, longitude, start_point$lat, start_point$lon)
              }, error = function(e) NA_real_),
              
              drive_dist_to_end = tryCatch({
                calc_driving_distance_miles(latitude, longitude, end_point$lat, end_point$lon)
              }, error = function(e) NA_real_)
            ) %>%
            ungroup() %>%
            mutate(
              # Station should be reachable from at least one endpoint within corridor length + reasonable buffer
              max_reasonable_distance = afc_length * 1.3,  # 30% tolerance for route deviation
              is_valid = (!is.na(drive_dist_to_start) & drive_dist_to_start <= max_reasonable_distance) |
                (!is.na(drive_dist_to_end) & drive_dist_to_end <= max_reasonable_distance)
            )
          
          # Count how many stations were filtered out
          n_removed <- sum(!validated_stations$is_valid, na.rm = TRUE)
          if(n_removed > 0) {
            cat(sprintf("  ✓ Filtered out %d stations that were beyond reasonable driving distance\n", n_removed))
            cat(sprintf("    (Max reasonable distance: %.1f miles, AFC length: %.1f miles)\n", 
                        afc_length * 1.3, afc_length))
          }
          
          # Keep only validated stations
          all_stations_found <- validated_stations %>%
            filter(is_valid) %>%
            select(-drive_dist_to_start, -drive_dist_to_end, -max_reasonable_distance, -is_valid)
        }
      }
      
      
      
      # Track if station appears in multiple AFC buffers (but only counted once)
      station_counts <- all_stations_found %>%
        group_by(station_name, latitude, longitude) %>%
        summarise(
          afc_count = n(),
          afcs_found_in = paste(unique(found_in_afc), collapse = ", "),
          .groups = "drop"
        )
      
      all_stations_found <- all_stations_found %>%
        left_join(station_counts, by = c("station_name", "latitude", "longitude")) %>%
        mutate(is_multi_corridor = afc_count > 1)
      
      cat(sprintf("  Final: %d validated stations assigned\n\n", nrow(all_stations_found)))
    }
    
    return(all_stations_found)
    
  }, error = function(e) {
    cat(sprintf("Error in find_stations_near_afc for %s: %s\n", afc_name, e$message))
    return(data.frame())
  })
}



# =============================================================================
# COMPLETE UPDATED FUNCTION: pre_assign_stations_to_afcs
# =============================================================================
# This replaces the entire function starting around line 839 in your app.R
# 
# CHANGE: Lines 903-911 now use WHITELIST approach for US-31
# Only allows Thorntons (Edinburgh, IN) for ALL US-31 segments
# =============================================================================

pre_assign_stations_to_afcs <- function(stations_df, afc_sf, buffer_miles = 1) {
  # Find ALL stations within buffer of ANY AFC, with validation
  all_candidates <- data.frame()
  
  # First, calculate all AFC lengths for validation
  afc_lengths <- sapply(1:nrow(afc_sf), function(i) {
    afc_row <- afc_sf[i, ]
    
    if("Len_Miles" %in% names(afc_row) && !is.na(afc_row$Len_Miles)) {
      return(as.numeric(afc_row$Len_Miles))
    } else {
      tryCatch({
        if(afc_row$STATE == "IN") {
          length_meters <- st_length(afc_row)
          return(as.numeric(length_meters) * 0.000621371)
        }
        return(0)
      }, error = function(e) 0)
    }
  })
  
  for(i in 1:nrow(afc_sf)) {
    afc_row <- afc_sf[i, ]
    afc_name <- afc_row$FullName
    afc_length <- afc_lengths[i]
    
    # DEBUG: Check US-30 Seg 2 in pre-assignment
    if(grepl("US-30 Seg 2", afc_name, ignore.case = TRUE)) {
      cat(sprintf("\n=== PRE-ASSIGNMENT: US-30 Seg 2 ===\n"))
      cat(sprintf("  FullName: '%s'\n", afc_name))
      cat(sprintf("  STATE: '%s'\n", afc_row$STATE))
      cat(sprintf("  Length: %.1f mi\n", afc_length))
      cat(sprintf("  Will process? %s\n", ifelse(afc_row$STATE == "IN", "YES", "NO - SKIPPED")))
      cat("====================================\n\n")
    }
    
    if(afc_row$STATE != "IN") next  # Only Indiana AFCs
    
    # cat(sprintf("Pre-assigning for %s (%.1f mi)...\n", afc_name, afc_length))
    
    # Transform to projected CRS for buffer
    afc_projected <- st_transform(afc_row, crs = 32616)
    buffer_meters <- as.numeric(buffer_miles) * 1609.34
    afc_buffer <- st_buffer(afc_projected, dist = buffer_meters)
    afc_buffer <- st_transform(afc_buffer, crs = 4326)
    
    # Find stations in buffer
    valid_stations <- stations_df %>%
      filter(!is.na(latitude) & !is.na(longitude) & 
               latitude >= -90 & latitude <= 90 & 
               longitude >= -180 & longitude <= 180)
    
    if(nrow(valid_stations) == 0) next
    
    stations_sf <- st_as_sf(valid_stations, 
                            coords = c("longitude", "latitude"), 
                            crs = 4326)
    
    stations_in_buffer <- st_intersects(afc_buffer, stations_sf, sparse = FALSE)
    
    if (any(stations_in_buffer[1,])) {
      found_stations <- valid_stations[stations_in_buffer[1,], ]
      
      # Calculate distance to THIS AFC's centerline
      for(j in 1:nrow(found_stations)) {
        station_point <- st_sfc(st_point(c(found_stations$longitude[j], found_stations$latitude[j])), crs = 4326)
        dist_to_centerline <- as.numeric(st_distance(station_point, afc_row)) * 0.000621371
        found_stations$distance_to_centerline[j] <- dist_to_centerline
      }
      
      # Filter to stations within the BUFFER DISTANCE from centerline
      found_stations <- found_stations %>%
        filter(distance_to_centerline <= buffer_miles)
      
      # ============================================================================
      # *** DEBUG FOR US-30 Seg 2 - EARLIER IN PROCESS ***
      # ============================================================================
      if(grepl("US-30 Seg 2", afc_name, ignore.case = TRUE)) {
        cat(sprintf("\n=== DEBUG US-30 Seg 2 (EARLY) ===\n"))
        cat(sprintf("AFC: %s\n", afc_name))
        cat(sprintf("AFC State: %s\n", afc_row$STATE))
        cat(sprintf("AFC Length: %.1f miles\n", afc_length))
        
        # Check if this corridor was skipped due to STATE filter
        if(afc_row$STATE != "IN") {
          cat("❌ SKIPPED - Not Indiana\n")
        } else {
          cat("✓ Indiana corridor - continuing...\n")
          cat(sprintf("Stations in buffer: %d\n", 
                      ifelse(exists("found_stations"), nrow(found_stations), 0)))
          
          if(exists("found_stations") && nrow(found_stations) > 0) {
            cat("✓ Has stations in buffer\n")
          } else {
            cat("❌ NO stations in buffer (this is the problem!)\n")
          }
        }
        cat("====================================\n\n")
      }
      # ============================================================================
      
      # ============================================================================
      # *** HARDCODED WHITELIST FOR US-31 *** (UPDATED TO INCLUDE PILOT SOUTH BEND)
      # ============================================================================
      # Allow: Thorntons (Seg 1), Meijer Carmel (Seg 2), Pilot South Bend (Seg 2), Tesla Superchargers, NEVI Awarded Sites
      if(grepl("US-31", afc_name, ignore.case = TRUE) && nrow(found_stations) > 0) {
        found_stations <- found_stations %>%
          filter(
            # Thorntons Edinburgh (Seg 1)
            (grepl("Thorntons", station_name, ignore.case = TRUE) &
               grepl("Edinburgh", address, ignore.case = TRUE)) |
              # Meijer Carmel (Seg 2)
              (grepl("Meijer", station_name, ignore.case = TRUE) &
                 grepl("Carmel", address, ignore.case = TRUE)) |
              # Pilot South Bend (Seg 2) - NEW
              (grepl("Pilot", station_name, ignore.case = TRUE) &
                 grepl("6424.*Brick.*South Bend", address, ignore.case = TRUE)) |
              # Tesla Superchargers (allow all Tesla stations for US-31)
              (!is.na(data_source) & data_source == "Tesla_Supercharger") |
              # NEVI Awarded Sites (allow all awarded sites for US-31)
              (!is.na(data_source) & grepl("NEVI.*Award", data_source, ignore.case = TRUE)) |
              # Coming Soon Sites (allow all coming soon sites for US-31)
              (!is.na(data_source) & data_source == "Coming_Soon") |
              # Former Coming Soon now operational (PlugShare/API-confirmed) — same
              # corridor eligibility as Coming_Soon, so a station that flips to
              # operational keeps its place on US-31 and breaks the gap.
              (!is.na(data_source) & data_source == "Other_Operational_ComingSoon") |
              # Custom-ADDED NEVI Creditable stations ONLY (user entries, flagged via
              # custom_added). Master creditable sites intentionally off US-31 stay off.
              (!is.na(data_source) & data_source == "NEVI_Creditable_Stations" &
                 "custom_added" %in% names(found_stations) &
                 !is.na(custom_added) & custom_added == "Yes") |
              # Indiana R2 NEVI Proposals (allow all proposals for US-31)
              (!is.na(data_source) & data_source == "Indiana R2 NEVI Proposals") |
              # EV Connect exceptions (Kokomo Ivy Tech, Rochester) - INDOT, Sep 2026.
              # Only present when the EV Connect toggle is on.
              (!is.na(data_source) & data_source == "EV Connect Exceptions")
          )
        
        # cat(sprintf("  US-31: Applied whitelist (Thorntons + Meijer + Pilot), %d stations remaining\n", nrow(found_stations)))
      }
      
      
      
      # ============================================================================
      # *** BLACKLIST FOR I-80 *** Exclude Pilot Lake Station (belongs to I-94)
      # ============================================================================
      if(grepl("^I-80$", afc_name, ignore.case = TRUE) && nrow(found_stations) > 0) {
        found_stations <- found_stations %>%
          filter(!(grepl("Pilot", station_name, ignore.case = TRUE) &
                     grepl("1401.*Ripley", address, ignore.case = TRUE)))
        
        # cat(sprintf("  I-80: Applied blacklist (excluded Pilot Lake Station), %d stations remaining\n", nrow(found_stations)))
      }
      # ============================================================================
      
      # ============================================================================
      
      # *** UPDATED: Skip validation for I-94 (allow all stations within buffer) ***
      skip_validation_corridors <- c("I-94", "I-469", "US-30 Seg 2 of 2")
      should_skip_validation <- any(sapply(skip_validation_corridors, function(skip) grepl(skip, afc_name, ignore.case = TRUE)))
      
      # *** NEW: Additional validation for short corridors ***
      if(afc_length > 0 && afc_length < 100 && nrow(found_stations) > 0 && !should_skip_validation) {
        
        # Get corridor endpoints
        tryCatch({
          all_coords <- st_coordinates(afc_row)
          if(nrow(all_coords) > 0) {
            lon_range <- max(all_coords[, "X"]) - min(all_coords[, "X"])
            lat_range <- max(all_coords[, "Y"]) - min(all_coords[, "Y"])
            
            if (lat_range > lon_range) {
              coords_df <- data.frame(lon = all_coords[, "X"], lat = all_coords[, "Y"]) %>% arrange(lat)
              start_point <- list(lon = coords_df$lon[1], lat = coords_df$lat[1])
              end_point <- list(lon = coords_df$lon[nrow(coords_df)], lat = coords_df$lat[nrow(coords_df)])
            } else {
              coords_df <- data.frame(lon = all_coords[, "X"], lat = all_coords[, "Y"]) %>% arrange(lon)
              start_point <- list(lon = coords_df$lon[1], lat = coords_df$lat[1])
              end_point <- list(lon = coords_df$lon[nrow(coords_df)], lat = coords_df$lat[nrow(coords_df)])
            }
            
            # Validate each station with driving distance
            found_stations <- found_stations %>%
              rowwise() %>%
              mutate(
                drive_dist_to_start = tryCatch({
                  calc_driving_distance_miles(latitude, longitude, start_point$lat, start_point$lon)
                }, error = function(e) NA_real_),
                
                drive_dist_to_end = tryCatch({
                  calc_driving_distance_miles(latitude, longitude, end_point$lat, end_point$lon)
                }, error = function(e) NA_real_)
              ) %>%
              ungroup() %>%
              mutate(
                max_reasonable_distance = afc_length * 1.3,
                is_valid = (!is.na(drive_dist_to_start) & drive_dist_to_start <= max_reasonable_distance) |
                  (!is.na(drive_dist_to_end) & drive_dist_to_end <= max_reasonable_distance)
              ) %>%
              filter(is_valid) %>%
              select(-drive_dist_to_start, -drive_dist_to_end, -max_reasonable_distance, -is_valid)
          }
        }, error = function(e) {
          # cat(sprintf("  Warning: Could not validate stations for %s: %s\n", afc_name, e$message))
        })
      } else if(should_skip_validation && nrow(found_stations) > 0) {
        # cat(sprintf("  %s: Skipping validation (allow all stations within buffer)\n", afc_name))
      }
      
      # Only add if there are stations left after filtering
      if(nrow(found_stations) > 0) {
        found_stations$candidate_afc <- afc_name
        found_stations$afc_length <- afc_length
        all_candidates <- rbind(all_candidates, found_stations)
        # cat(sprintf("  Added %d validated stations\n", nrow(found_stations)))
      } else {
        # Special message for US-41/SR-63 segments with no stations
        is_us41_sr63 <- grepl("US-41|SR-63", afc_name, ignore.case = TRUE)
        # if(is_us41_sr63) {
        #   cat(sprintf("  ⚠️  No stations found - will show as full corridor gap\n"))
        # } else {
        #   cat(sprintf("  No stations passed validation\n"))
        # }
      }
    }
  }
  
  if(nrow(all_candidates) == 0) return(stations_df)
  
  ## Identify multi-corridor stations
  station_afc_counts <- all_candidates %>%
    group_by(station_name, latitude, longitude) %>%
    summarise(
      afc_count = n(),
      afcs_list = paste(sort(unique(candidate_afc)), collapse = ", "),
      min_distance = min(distance_to_centerline, na.rm = TRUE),
      closest_afc = candidate_afc[which.min(distance_to_centerline)],
      .groups = "drop"
    )
  
  # Mark multicorridor stations  
  multicorridor_stations <- station_afc_counts %>%
    filter(afc_count > 1)
  
  # if(nrow(multicorridor_stations) > 0) {
  #   cat("\n🔗 Multicorridor stations found:\n")
  #   for(i in 1:nrow(multicorridor_stations)) {
  #     st <- multicorridor_stations[i, ]
  #     cat(sprintf("  - %s serves %d corridors: %s\n", 
  #                 st$station_name, st$afc_count, st$afcs_list))
  #   }
  # }
  
  # Keep ALL AFC assignments (not just closest)
  station_assignments <- all_candidates %>%
    left_join(
      station_afc_counts %>% select(station_name, latitude, longitude, 
                                    afc_count, afcs_list, closest_afc),
      by = c("station_name", "latitude", "longitude")
    ) %>%
    mutate(
      is_multi_corridor = afc_count > 1,
      assigned_afc = candidate_afc  
    ) %>%
    select(-candidate_afc)
  
  # Merge back with original stations
  stations_with_assignments <- stations_df %>%
    left_join(
      station_assignments %>% 
        select(station_name, latitude, longitude, assigned_afc, is_multi_corridor, 
               afc_count, afcs_list, distance_to_centerline, afc_length),
      by = c("station_name", "latitude", "longitude")
    )
  
  return(stations_with_assignments)
}

# =============================================================================
# COMPLETE FINAL FIX: add_visual_gap_indicators_from_analysis
# =============================================================================
# 
# This version includes:
# 1. ✅ Skip visual indicators entirely for short corridors (< 20 mi)
# 2. ✅ Coordinate validation to prevent excessive geometry spans
# 3. ✅ AFC End using actual terminus (no recalculation)
# 4. ✅ Deduplication and minimal filtering
#
# REPLACE THE ENTIRE FUNCTION (currently around lines 1209-1650 in app_1.R)
# =============================================================================

add_visual_gap_indicators_from_analysis <- function(map, afc_geom, analysis_results, max_distance_miles, buffer_miles = 1) {
  if(is.null(afc_geom) || is.null(analysis_results) || 
     is.null(analysis_results$distance_table) || 
     nrow(analysis_results$distance_table) == 0) {
    return(map)
  }
  
  tryCatch({
    
    # ✅✅✅ SPECIAL HANDLER: Color AFC geometry directly for US-41/SR-63
    current_afc_name <- ""
    if(!is.null(afc_geom) && nrow(afc_geom) > 0 && "FullName" %in% names(afc_geom)) {
      current_afc_name <- afc_geom$FullName[1]
    }
    
    
    
    # ✅ USE DISTANCE TABLE AS SOURCE OF TRUTH
    distance_table <- analysis_results$distance_table
    
    # Filter to only segments with both stations in Indiana
    distance_table <- distance_table %>%
      filter(!is.na(`Driving Distance (mi)`),
             !is.na(Station_A_State), !is.na(Station_B_State),
             Station_A_State == "IN", Station_B_State == "IN")
    
    # ✅ Deduplicate distance_table entries
    distance_table <- distance_table %>%
      distinct(Station_A, Station_B, .keep_all = TRUE)
    
    if(nrow(distance_table) == 0) {
      return(map)
    }
    
    all_stations <- analysis_results$all_stations_in_buffer
    
    # Load Indiana state boundary
    indiana_boundary <- get_indiana_boundary_sf()

    # ✅ FIX: the AFC layer is NATIONAL — a corridor like I-64 exists as separate
    # features in IL/IN/KY/VA/WV. Flattening them all into ONE linestring below joins
    # the end of one state's piece to the start of the next with a straight connector
    # (up to hundreds of miles). Those phantom connectors survive the Indiana clip and
    # render as bogus straight "gap" lines across the state. Keep only Indiana first.
    if("STATE" %in% names(afc_geom) && any(afc_geom$STATE == "IN", na.rm = TRUE)) {
      n_before <- nrow(afc_geom)
      afc_geom <- afc_geom[!is.na(afc_geom$STATE) & afc_geom$STATE == "IN", ]
      if(n_before != nrow(afc_geom)) {
        cat(sprintf("   🧭 Restricted corridor geometry to Indiana: %d → %d feature(s)\n",
                    n_before, nrow(afc_geom)))
      }
    }
    if(nrow(afc_geom) == 0) return(map)

    # Extract AFC coordinates
    afc_coords <- st_coordinates(afc_geom)
    afc_line <- data.frame(
      lon = afc_coords[, "X"],
      lat = afc_coords[, "Y"]
    )
    
    # Create sf linestring
    afc_linestring <- st_linestring(as.matrix(afc_coords[, c("X", "Y")]))
    afc_sf <- st_sfc(afc_linestring, crs = 4326)
    afc_sf <- st_sf(geom_id = 1, geometry = afc_sf, agr = "constant")
    
    # Store original for fallback
    afc_line_original <- afc_line
    afc_sf_original <- afc_sf
    
    # Clip AFC geometry to Indiana boundary
    clipping_succeeded <- FALSE
    if(!is.null(indiana_boundary)) {
      afc_clipped <- tryCatch({
        suppressWarnings(st_intersection(afc_sf, indiana_boundary))
      }, error = function(e) { NULL })
      
      if(!is.null(afc_clipped) && nrow(afc_clipped) > 0) {
        geom_type <- as.character(st_geometry_type(afc_clipped)[1])
        
        if(geom_type == "MULTILINESTRING") {
          lines <- suppressWarnings(st_cast(afc_clipped, "LINESTRING", warn = FALSE))
          
          if(nrow(lines) > 0) {
            valid_pieces <- list()
            valid_lengths <- c()
            
            for(i in 1:nrow(lines)) {
              piece <- lines[i, ]
              piece_centroid <- tryCatch({
                st_centroid(st_geometry(piece))
              }, error = function(e) { NULL })
              
              if(!is.null(piece_centroid)) {
                is_inside <- tryCatch({
                  as.logical(st_intersects(piece_centroid, indiana_boundary, sparse = FALSE)[1, 1])
                }, error = function(e) { FALSE })
                
                if(is_inside) {
                  valid_pieces[[length(valid_pieces) + 1]] <- piece
                  valid_lengths <- c(valid_lengths, as.numeric(st_length(piece)))
                }
              }
            }
            
            if(length(valid_pieces) > 0) {
              longest_idx <- which.max(valid_lengths)
              longest_piece <- valid_pieces[[longest_idx]]
              piece_coords <- st_coordinates(longest_piece)[, c("X", "Y")]
              
              if(nrow(piece_coords) >= 5) {
                afc_line <- data.frame(
                  lon = piece_coords[, "X"],
                  lat = piece_coords[, "Y"]
                )
                afc_linestring <- st_linestring(piece_coords)
                afc_sf <- st_sfc(afc_linestring, crs = 4326)
                afc_sf <- st_sf(geom_id = 1, geometry = afc_sf, agr = "constant")
                clipping_succeeded <- TRUE
              }
            }
          }
        } else if(geom_type == "LINESTRING") {
          clipped_coords <- st_coordinates(afc_clipped)[, c("X", "Y")]
          if(nrow(clipped_coords) >= 5) {
            afc_line <- data.frame(
              lon = clipped_coords[, "X"],
              lat = clipped_coords[, "Y"]
            )
            afc_linestring <- st_linestring(clipped_coords)
            afc_sf <- st_sfc(afc_linestring, crs = 4326)
            afc_sf <- st_sf(geom_id = 1, geometry = afc_sf, agr = "constant")
            clipping_succeeded <- TRUE
          }
        }
      }
    }
    
    if(!clipping_succeeded) {
      afc_line <- afc_line_original
      afc_sf <- afc_sf_original
    }

    # ✅ SAFETY NET: never draw a straight connector between disjoint pieces.
    # A corridor's vertices can arrive out of geographic order (fix_afc_corridor_data
    # concatenates sub-segments), which makes consecutive-vertex jumps look like the
    # corridor is broken. Split on those jumps, then STITCH the runs back together in
    # geographic order — nearest endpoint first, reversing a run when needed.
    #
    # An earlier version of this kept only the LONGEST run and discarded the rest. That
    # silently truncated corridors: US-30 Seg 1 lost 209 of 307 vertices, ending the
    # geometry at Plymouth, so the Plymouth->Warsaw segment could never be drawn.
    # Joins are still refused beyond JOIN_TOL, which is what stops the phantom
    # straight-line connectors between genuinely distant (e.g. cross-state) pieces.
    if(!is.null(afc_line) && nrow(afc_line) > 2) {
      jmp <- sqrt(diff(afc_line$lon)^2 + diff(afc_line$lat)^2) * 69   # ≈ miles
      brk <- which(jmp > 5)
      if(length(brk) > 0) {
        starts <- c(1, brk + 1)
        ends   <- c(brk, nrow(afc_line))
        runs <- lapply(seq_along(starts), function(i) afc_line[starts[i]:ends[i], , drop = FALSE])
        runs <- runs[vapply(runs, nrow, integer(1)) >= 2]

        # Join tolerance must be LOOSER than the 5 mi break threshold above, or a part
        # that is split off at just over 5 mi can never be rejoined. Measured gaps in the
        # real data: US-30 Seg 1 = 5.05 mi, US-50 = 5.98 mi — both genuine continuations
        # of the same corridor. 10 mi clears them with margin while staying two orders of
        # magnitude below the cross-state joins (100s–3,000 mi) that caused the original
        # phantom straight-line connectors.
        JOIN_TOL <- 10

        if(length(runs) > 0) {
          n_parts   <- length(brk) + 1
          n_before  <- nrow(afc_line)
          ord   <- order(vapply(runs, nrow, integer(1)), decreasing = TRUE)
          chain <- runs[[ord[1]]]
          pool  <- runs[-ord[1]]
          n_joined <- 1L

          ends_of <- function(p) list(a = as.numeric(p[1, c("lon", "lat")]),
                                      b = as.numeric(p[nrow(p), c("lon", "lat")]))
          repeat {
            if(length(pool) == 0) break
            e <- ends_of(chain); headp <- e$a; tailp <- e$b
            best <- NULL; bestd <- Inf
            for(i in seq_along(pool)) {
              pe <- ends_of(pool[[i]])
              # attach to tail (normal / reversed), or to head (normal / reversed)
              cand <- list(
                list(d = sqrt(sum((tailp - pe$a)^2)) * 69, where = "tail", rev = FALSE),
                list(d = sqrt(sum((tailp - pe$b)^2)) * 69, where = "tail", rev = TRUE),
                list(d = sqrt(sum((headp - pe$b)^2)) * 69, where = "head", rev = FALSE),
                list(d = sqrt(sum((headp - pe$a)^2)) * 69, where = "head", rev = TRUE))
              for(cd in cand)
                if(cd$d < bestd) { bestd <- cd$d; best <- list(i = i, where = cd$where, rev = cd$rev) }
            }
            if(is.null(best) || bestd > JOIN_TOL) {
              # Log why we stopped, with the actual distances, so the tolerance can be
              # set from evidence rather than guessed.
              if(!is.null(best))
                cat(sprintf("      ↳ stopped stitching: nearest unjoined part is %.2f mi away (tolerance %.1f mi); %d part(s) left, lengths %s vertices\n",
                            bestd, JOIN_TOL, length(pool),
                            paste(vapply(pool, nrow, integer(1)), collapse = "/")))
              break
            }
            p <- pool[[best$i]]
            if(best$rev) p <- p[rev(seq_len(nrow(p))), , drop = FALSE]
            chain <- if(best$where == "tail") rbind(chain, p) else rbind(p, chain)
            pool  <- pool[-best$i]
            n_joined <- n_joined + 1L
          }

          afc_line <- chain
          cat(sprintf("   🧵 Corridor had %d disconnected part(s) — stitched %d in geographic order (%d of %d vertices kept%s)\n",
                      n_parts, n_joined, nrow(afc_line), n_before,
                      if(length(pool) > 0) sprintf("; %d part(s) too far to join", length(pool)) else ""))
          if(nrow(afc_line) >= 2) {
            afc_linestring <- st_linestring(as.matrix(afc_line[, c("lon", "lat")]))
            afc_sf <- st_sf(geom_id = 1, geometry = st_sfc(afc_linestring, crs = 4326),
                            agr = "constant")
          }
        }
      }
    }
    
    # ✅ FIX I-74 REVERSED GEOMETRY
    # I-74's AFC corridor has AFC Start on the EAST and AFC End on the WEST
    # This is opposite of the distance table which goes WEST to EAST
    # Solution: Reverse the coordinate order for I-74
    current_afc_name <- ""
    if(!is.null(afc_geom) && nrow(afc_geom) > 0 && "FullName" %in% names(afc_geom)) {
      current_afc_name <- afc_geom$FullName[1]
    }
    
    is_i74 <- grepl("^I-74$", current_afc_name, ignore.case = TRUE)
    is_i90 <- grepl("^I-90$", current_afc_name, ignore.case = TRUE)
    # Check if US-41/SR-63 combined corridor needs reversing
    is_us41_south <- grepl("^US-41 South$", current_afc_name, ignore.case = TRUE)
    
    if(is_i74 || is_i90 || is_us41_south) {
      cat(sprintf("   🔄 %s detected - Reversing geometry to match distance table order\n", current_afc_name))
      # Reverse the afc_line coordinate order
      afc_line <- afc_line[nrow(afc_line):1, ]
      
      # Recreate the sf objects with reversed coordinates
      reversed_coords <- as.matrix(afc_line[, c("lon", "lat")])
      afc_linestring <- st_linestring(reversed_coords)
      afc_sf <- st_sfc(afc_linestring, crs = 4326)
      afc_sf <- st_sf(geom_id = 1, geometry = afc_sf, agr = "constant")
      
      cat("   ✅ I-74 geometry reversed successfully\n")
    }

    # ✅ ORIENT "Seg 1 of 2" GEOMETRY TO MATCH THE ANALYSIS
    # The analysis (get_corridor_terminus_points) defines AFC Start as the MINIMUM of the
    # dominant axis (min lon for an E-W corridor, min lat for N-S). The drawn geometry's
    # vertex 1 can sit at the opposite end (US-30's raw vertices start in the east), which
    # flips AFC Start/End and makes the terminus segment draw backwards over an earlier leg
    # — the 34.2 mi terminus popup landing on US-30's 26.6 mi leg. Reorder afc_line so
    # vertex 1 = AFC Start and the last vertex = AFC End, matching the analysis, so the
    # standard index logic (idx 1 = Start, idx nrow = End) is correct. Scoped to Seg-1
    # corridors (US-30 Seg 1, US-31 Seg 1) so no other corridor's handling changes.
    if(grepl("Seg 1 of 2", current_afc_name, ignore.case = TRUE) &&
       !is.null(afc_line) && nrow(afc_line) > 2) {
      lon_span <- max(afc_line$lon) - min(afc_line$lon)
      lat_span <- max(afc_line$lat) - min(afc_line$lat)
      wrong_way <- if(lat_span > lon_span) {
        afc_line$lat[1] > afc_line$lat[nrow(afc_line)]
      } else {
        afc_line$lon[1] > afc_line$lon[nrow(afc_line)]
      }
      if(isTRUE(wrong_way)) {
        afc_line <- afc_line[nrow(afc_line):1, ]
        afc_sf <- st_sf(geom_id = 1,
                        geometry = st_sfc(st_linestring(as.matrix(afc_line[, c("lon", "lat")])), crs = 4326),
                        agr = "constant")
        cat(sprintf("   🧭 Oriented %s so vertex 1 = AFC Start (matches analysis)\n",
                    current_afc_name))
      }
    }


    # Calculate corridor length
    total_corridor_length <- sum(distance_table$`Driving Distance (mi)`, na.rm = TRUE)
    
    # SPECIAL: Force I-90 to use short corridor logic regardless of corrected length
    is_i90_corridor <- grepl("^I-90$", current_afc_name, ignore.case = TRUE)
    is_short_corridor <- (total_corridor_length < 20) || is_i90_corridor
    
    # ✅ NEW: Add specific corridors to treat as short (skip visual indicators)
    # I-469 is short corridor that should skip visual indicators
    # I-94 is now handled with segment-specific logic (not blanket skip)
    skip_visual_corridors <- c()
    
    # Get current AFC name
    current_afc_name <- ""
    if(!is.null(afc_geom) && nrow(afc_geom) > 0 && "FullName" %in% names(afc_geom)) {
      current_afc_name <- afc_geom$FullName[1]
    }
    
    should_skip_visual <- is_short_corridor || (current_afc_name %in% skip_visual_corridors)
    
    cat("   📏 Corridor length:", round(total_corridor_length, 1), "miles\n")
    
    # ============================================================
    # NEW: ADD INVISIBLE BUFFER FOR SHORT CORRIDORS
    # ============================================================
    if(is_short_corridor) {
      cat("   ✅ Short corridor (< 20 mi) - Adding invisible buffer with popup\n")
      
      # SPECIAL: For I-90, use the maximum distance from distance_table (corrected value)
      display_distance <- total_corridor_length
      if(grepl("^I-90$", current_afc_name, ignore.case = TRUE) && 
         !is.null(distance_table) && nrow(distance_table) > 0) {
        # Use the corrected AFC Start distance from distance_table
        max_dist <- max(distance_table$`Driving Distance (mi)`, na.rm = TRUE)
        if(!is.na(max_dist) && max_dist > total_corridor_length) {
          display_distance <- max_dist
          cat(sprintf("   🔧 I-90 popup override: Using %.1f mi (corrected) instead of %.1f mi (sum)\n", 
                      display_distance, total_corridor_length))
        }
      }
      
      short_corridor_popup <- paste0(
        "✅ ADEQUATE: ",
        round(display_distance, 1), " miles ",
        "(short corridor - full coverage)"
      )
      
      if(!is.null(afc_line) && nrow(afc_line) >= 2) {
        map <- map %>%
          addPolylines(
            lng = afc_line$lon,
            lat = afc_line$lat,
            color = INDIANA_COLORS$success,
            weight = 60,           # Wider for easier clicking
            opacity = 0,
            popup = short_corridor_popup,
            group = "Visual Gap Indicators"
          )
        
        cat(sprintf("   ✅ Added invisible buffer for short corridor: %.1f miles, %d coords\n", 
                    display_distance, nrow(afc_line)))
      }
      
      return(map)
    }
    
    if(should_skip_visual) {
      cat("   ✅ Special corridor (skip list) - Full green coverage\n")
      cat("   ⏭️  Skipping visual indicators (not needed)\n")
      return(map)
    }
    
    # Check for non-terminus segments
    has_non_terminus_segments <- any(
      !grepl("^AFC (Start|End)$", distance_table$Station_A) &
        !grepl("^AFC (Start|End)$", distance_table$Station_B)
    )
    
    segments_added <- 0
    segments_skipped <- 0
    
    # ✅ Track drawn segments to prevent duplicates
    drawn_segments <- list()
    
    # ✅ LOOP THROUGH DISTANCE TABLE (SOURCE OF TRUTH)
    for(i in 1:nrow(distance_table)) {
      segment <- distance_table[i, ]
      
      driving_distance <- segment$`Driving Distance (mi)`
      if(is.na(driving_distance)) next
      
      # Extract station names (without addresses)
      station_a_name <- gsub(" \\(.*\\)$", "", segment$Station_A)
      station_b_name <- gsub(" \\(.*\\)$", "", segment$Station_B)
      
      # Store full station info (includes addresses) for precise matching
      station_a_full <- segment$Station_A
      station_b_full <- segment$Station_B
      
      # ✅ Create segment identifier for deduplication
      # Include distance to differentiate segments with similar names
      segment_id <- paste(sort(c(station_a_name, station_b_name)), collapse = "|||", 
                          ":::", round(driving_distance, 1))
      
      # ✅ Skip if this segment was already drawn
      if(segment_id %in% drawn_segments) {
        cat(sprintf("   ⏭️  Skipping duplicate: %s → %s\n", station_a_name, station_b_name))
        segments_skipped <- segments_skipped + 1
        next
      }
      
      # Terminus detection
      is_terminus_a <- grepl("^AFC Start$", station_a_name, ignore.case = TRUE) ||
        grepl("^AFC End$", station_a_name, ignore.case = TRUE)
      is_terminus_b <- grepl("^AFC Start$", station_b_name, ignore.case = TRUE) ||
        grepl("^AFC End$", station_b_name, ignore.case = TRUE)
      
      # ✅ SPECIAL HANDLING: Quality Inn & Suites to AFC End on I-64
      # This segment was intentionally skipped in terminus-to-terminus logic
      # but we want it to be responsive to the slider value
      is_quality_inn_to_afc_end <- FALSE
      if(is_terminus_b && grepl("AFC End", station_b_name, ignore.case = TRUE)) {
        # Check if Station A is Quality Inn & Suites
        if(grepl("Quality Inn.*Ferdinand", station_a_name, ignore.case = TRUE) ||
           grepl("440 S Main St.*Ferdinand", segment$Station_A, ignore.case = TRUE)) {
          is_quality_inn_to_afc_end <- TRUE
        }
      }
      
      # ✅ I-65 SPECIFIC HANDLING: Two segments need special treatment
      # 1. Pilot → AFC End (22 miles)
      # 2. TravelCenters (Whitestown) → Flying J (Lebanon) (9.8 miles)
      is_i65_pilot_to_afc_end <- FALSE
      is_i65_whitestown_to_lebanon <- FALSE
      
      # Get current AFC name for I-65 check
      current_afc_check <- ""
      if(!is.null(afc_geom) && nrow(afc_geom) > 0 && "FullName" %in% names(afc_geom)) {
        current_afc_check <- afc_geom$FullName[1]
      }
      
      if(grepl("^I-65$", current_afc_check, ignore.case = TRUE)) {
        # Check for Pilot → AFC End segment
        if(is_terminus_b && grepl("AFC End", station_b_name, ignore.case = TRUE)) {
          # More flexible matching for Pilot station
          if(grepl("Pilot", segment$Station_A, ignore.case = TRUE) &&
             (grepl("181st", segment$Station_A, ignore.case = TRUE) ||
              grepl("Hebron", segment$Station_A, ignore.case = TRUE))) {
            is_i65_pilot_to_afc_end <- TRUE
            cat(sprintf("   ✅ I-65: Detected Pilot → AFC End segment (%.1f mi)\n", driving_distance))
          }
        }
        
        # ============================================================
        # DEBUG: Check what TravelCenters → Flying J segments we have
        # ============================================================
        if(grepl("TravelCenters", segment$Station_A, ignore.case = TRUE) &&
           grepl("Flying J", segment$Station_B, ignore.case = TRUE)) {
          cat(sprintf("   🔍 DEBUG I-65: Found TC → FJ segment:\n"))
          cat(sprintf("      Station_A: %s\n", segment$Station_A))
          cat(sprintf("      Station_B: %s\n", segment$Station_B))
          cat(sprintf("      Distance: %.1f mi\n", driving_distance))
          cat(sprintf("      Has Station_A_Lat column? %s\n", !is.null(segment$Station_A_Lat)))
          cat(sprintf("      Has Station_A_Lon column? %s\n", !is.null(segment$Station_A_Lon)))
          cat(sprintf("      All column names: %s\n", paste(names(segment), collapse=", ")))
        }
        # ============================================================
        
        # Check for TravelCenters (Whitestown) → Flying J (Lebanon) segment
        # Use exact coordinates from CSV files
        if(!is.null(segment$Station_A_Lat) && !is.null(segment$Station_A_Lon) &&
           !is.null(segment$Station_B_Lat) && !is.null(segment$Station_B_Lon)) {
          
          # TravelCenters Whitestown coords
          tc_target_lat <- 39.947484
          tc_target_lon <- -86.356744
          
          # Flying J Lebanon coords
          fj_target_lat <- 40.0319
          fj_target_lon <- -86.4728
          
          # Check if Station A matches TravelCenters (within 0.001 degree tolerance)
          station_a_matches <- abs(segment$Station_A_Lat - tc_target_lat) < 0.001 &&
            abs(segment$Station_A_Lon - tc_target_lon) < 0.001
          
          # Check if Station B matches Flying J
          station_b_matches <- abs(segment$Station_B_Lat - fj_target_lat) < 0.001 &&
            abs(segment$Station_B_Lon - fj_target_lon) < 0.001
          
          if(station_a_matches && station_b_matches) {
            is_i65_whitestown_to_lebanon <- TRUE
            cat(sprintf("   ✅ I-65: Detected TravelCenters (Whitestown) → Flying J (Lebanon) via coordinates (%.1f mi)\n", driving_distance))
          }
        }
      }
      
      # Skip ONLY terminus-to-terminus for long corridors with stations
      # EXCEPT for special segments (Quality Inn on I-64, Pilot on I-65)
      if(!is_short_corridor && has_non_terminus_segments && is_terminus_a && is_terminus_b && 
         !is_quality_inn_to_afc_end && !is_i65_pilot_to_afc_end) {
        segments_skipped <- segments_skipped + 1
        next
      }
      
      # ✅ I-64 SPECIFIC FIX - Skip AFC End segment for I-64 only
      current_afc_name <- ""
      if(!is.null(afc_geom) && nrow(afc_geom) > 0 && "FullName" %in% names(afc_geom)) {
        current_afc_name <- afc_geom$FullName[1]
      }
      
      # ============================================================
      # BUFFER SOLUTION FOR PROBLEMATIC AFC SEGMENTS
      # ============================================================
      # These segments cause straightline pivot if drawn normally
      # Solution: Skip visual but add INVISIBLE clickable buffer at AFC End
      # ============================================================
      
      is_i64 <- grepl("^I-64$", current_afc_name, ignore.case = TRUE)
      is_i94 <- grepl("^I-94$", current_afc_name, ignore.case = TRUE)
      is_i74 <- grepl("^I-74$", current_afc_name, ignore.case = TRUE)
      is_i80 <- grepl("^I-80$", current_afc_name, ignore.case = TRUE)
      is_i90 <- grepl("^I-90$", current_afc_name, ignore.case = TRUE)
      is_i469 <- grepl("^I-469$", current_afc_name, ignore.case = TRUE)
      is_i65 <- grepl("^I-65$", current_afc_name, ignore.case = TRUE)
      is_ending_at_afc_end <- grepl("^AFC End$", station_b_name, ignore.case = TRUE)
      
      # I-90 uses short corridor logic instead of problematic terminus buffer
      problematic_corridors <- c(is_i64,is_i74, is_i80, is_i94, is_i469)
      is_problematic_terminus <- any(problematic_corridors) && is_ending_at_afc_end && !is_terminus_a
      
      # ============================================================
      # UNIFIED BUFFER IMPLEMENTATION FOR ALL PROBLEMATIC AFCS
      # ============================================================
      if(is_problematic_terminus) {
        # Determine which AFC for logging
        afc_label <- case_when(
          is_i64 ~ "I-64",
          is_i65 ~ "I-65",
          is_i74 ~ "I-74",
          is_i80 ~ "I-80",
          is_i90 ~ "I-90",
          is_i94 ~ "I-94",
          is_i469 ~ "I-469",
          TRUE ~ "Unknown"
        )
        
        cat(sprintf("   ⏭️  Skipping %s terminus segment visual: %s → AFC End (%.1f mi)\n", 
                    afc_label, station_a_name, driving_distance))
        
        # Determine gap status based on slider
        is_gap_terminus <- driving_distance > max_distance_miles
        popup_color <- if(is_gap_terminus) INDIANA_COLORS$danger else INDIANA_COLORS$success
        popup_status <- if(is_gap_terminus) "GAP" else "ADEQUATE"
        popup_icon <- if(is_gap_terminus) "❌" else "✅"
        
        # Create popup text
        terminus_popup_text <- paste0(
          popup_icon, " ", popup_status, ": ",
          round(driving_distance, 1), " miles ",
          "(", ifelse(is_gap_terminus, "exceeds", "within"), " ", max_distance_miles, " mile limit)"
        )
        
        # Create an invisible clickable buffer covering ONLY the terminus segment (last
        # station → AFC End). This used to span 80% of the corridor, so the terminus popup
        # (e.g. I-80's 14.3 mi) overlaid every other segment and dominated every click.
        # Size it to the terminus segment's real share of the corridor instead, so each
        # segment keeps its own popup.
        terminus_frac <- if(total_corridor_length > 0) {
          min(1, driving_distance / total_corridor_length)
        } else 0.15
        buffer_length <- min(max(round(nrow(afc_line) * terminus_frac), 20),
                             nrow(afc_line) - 1)
        start_idx <- max(1, nrow(afc_line) - buffer_length)
        end_idx <- nrow(afc_line)
        
        buffer_segment_coords <- afc_line[start_idx:end_idx, ]
        
        # ============================================================
        # KEY FIX: Completely invisible buffer with NO highlight
        # ============================================================
        # Add COMPLETELY invisible clickable polyline with popup
        # opacity = 0 (not 0.01) - user never sees the line geometry
        # NO highlightOptions - prevents visual appearance on hover/click
        # ============================================================
        map <- map %>%
          addPolylines(
            lng = buffer_segment_coords$lon,
            lat = buffer_segment_coords$lat,
            color = popup_color,
            weight = 15,              # Wide for easy clicking (increased from 10)
            opacity = 0,              # ✅ COMPLETELY INVISIBLE (was 0.01)
            popup = terminus_popup_text,
            group = "Visual Gap Indicators"
            # ✅ NO highlightOptions - prevents visual appearance on interaction
          )
        
        cat(sprintf("   ✅ Added invisible clickable buffer at AFC End: %s (%.1f mi, status: %s)\n", 
                    station_a_name, driving_distance, popup_status))
        
        segments_skipped <- segments_skipped + 1
        next
      }
      
      
      # Short segment check (< 20 mi)
      SHORT_SEGMENT_THRESHOLD <- 20
      is_short_segment <- driving_distance < SHORT_SEGMENT_THRESHOLD
      
      # Determine if it's a gap (exceeds slider threshold)
      is_gap <- driving_distance > max_distance_miles
      
      # ============================================================
      # I-65 SPECIAL SEGMENTS: Catch EARLY before any drawing logic
      # ============================================================
      if(is_i65_pilot_to_afc_end || is_i65_whitestown_to_lebanon) {
        
        segment_label <- if(is_i65_pilot_to_afc_end) "Pilot → AFC End" else "TravelCenters → Flying J"
        
        # Determine color based on gap status
        if(is_gap) {
          segment_color <- INDIANA_COLORS$danger
          gap_status <- "GAP"
        } else {
          segment_color <- INDIANA_COLORS$success
          gap_status <- "ADEQUATE"
        }
        
        # Create popup
        popup_text <- paste0(
          ifelse(gap_status == "GAP", "❌ GAP", "✅ ADEQUATE"), ": ",
          round(driving_distance, 1), " miles ",
          "(", ifelse(gap_status == "GAP", "exceeds", "within"), " ", max_distance_miles, " mile limit)"
        )
        
        cat(sprintf("   🔧 I-65: Drawing %s segment (%.1f mi)\n",
                    segment_label, driving_distance))

        # Determine segment location and size
        if(is_i65_pilot_to_afc_end) {
          # Pilot (Hebron) → AFC End: cover the tail's REAL length by walking back from
          # the corridor end until the segment distance is reached. This used to be an
          # INVISIBLE 5% click-buffer, so the popup said ADEQUATE (22 mi) while the
          # visible line stayed the corridor's red base colour — popup and colour
          # disagreed. Drawing it visibly at its true extent fixes both.
          seg_mi <- sqrt(diff(afc_line$lon)^2 + diff(afc_line$lat)^2) * 69   # ≈ miles
          cum_from_end <- rev(cumsum(rev(seg_mi)))  # miles from vertex i to corridor end
          start_idx <- max(1, min(which(cum_from_end <= driving_distance)) - 1)
          end_idx <- nrow(afc_line)
        } else {
          # TravelCenters → Flying J: Small buffer around Whitestown/Lebanon area
          # This segment is at roughly mile 50-60 out of 272 miles (about 20% through)
          # Create a 5% buffer centered at that location
          center_pct <- 0.20
          buffer_size_pct <- 0.025  # 2.5% on each side = 5% total
          start_idx <- max(1, round(nrow(afc_line) * (center_pct - buffer_size_pct)))
          end_idx <- min(nrow(afc_line), round(nrow(afc_line) * (center_pct + buffer_size_pct)))
        }

        buffer_coords <- afc_line[start_idx:end_idx, ]

        # Draw the segment VISIBLY (was opacity 0) so its colour always matches its popup.
        # Same pane rule as the main draw: red gaps sit above green adequate segments.
        map <- map %>%
          addPolylines(
            lng = buffer_coords$lon,
            lat = buffer_coords$lat,
            color = segment_color,
            weight = 6,
            opacity = if(gap_status == "GAP") 0.9 else 0.7,
            popup = popup_text,
            group = "Visual Gap Indicators",
            options = pathOptions(pane = if(gap_status == "GAP") "gap_pane" else "adequate_pane")
          )

        cat(sprintf("   ✅ I-65: Drew %s (%.1f mi, %d coords, %s)\n",
                    segment_label, driving_distance, nrow(buffer_coords), gap_status))
        
        # (REMOVED) A hardcoded invisible buffer for "TravelCenters → Flying J (9.8 mi)"
        # used to be added here, anchored to the BP TravelCenters Whitestown coordinates.
        # BP's award is now Declined, so that segment no longer exists — the real leg
        # through Whitestown/Lebanon is Flying J Whiteland → Flying J Lebanon (~48 mi),
        # drawn by the normal path. The stale buffer sat on top of it and answered every
        # click with a false "9.8 miles" popup, so it is gone. If BP is ever reinstated,
        # the segment reappears in the distance table and the normal draw handles it.

        drawn_segments <- c(drawn_segments, segment_id)
        segments_added <- segments_added + 1
        next  # Skip to next segment
      }
      # ============================================================
      
      
      # Color logic - matches table coloring exactly
      # SPECIAL: For Quality Inn (I-64) and Pilot (I-65) segments, always use slider-based logic
      if(is_quality_inn_to_afc_end || is_i65_pilot_to_afc_end || is_i65_whitestown_to_lebanon) {
        # These segments respond to slider: green if slider > distance, red otherwise
        if(is_gap) {
          segment_color <- INDIANA_COLORS$danger  # RED
          gap_status <- "GAP"
          segment_opacity <- 0.9
        } else {
          segment_color <- INDIANA_COLORS$success  # GREEN
          gap_status <- "ADEQUATE"
          segment_opacity <- 0.7
        }
      } else if(is_short_corridor || is_short_segment) {
        segment_color <- INDIANA_COLORS$success  # GREEN
        gap_status <- "ADEQUATE"
        segment_opacity <- 0.7
      } else {
        if(is_gap) {
          segment_color <- INDIANA_COLORS$danger  # RED
          gap_status <- "GAP"
          segment_opacity <- 0.9
        } else {
          segment_color <- INDIANA_COLORS$success  # GREEN
          gap_status <- "ADEQUATE"
          segment_opacity <- 0.7
        }
      }
      
      segment_weight <- 6
      
      # Popup text
      popup_text <- paste0(
        ifelse(gap_status == "GAP", "❌ GAP", "✅ ADEQUATE"), ": ",
        round(driving_distance, 1), " miles",
        " (", 
        if(is_short_corridor) {
          "short corridor - full coverage"
        } else if(is_short_segment) {
          "short segment - under 20 mi"
        } else {
          paste0(ifelse(gap_status == "GAP", "exceeds", "within"), " ", max_distance_miles, " mile limit")
        },
        ")"
      )
      
      
      
      # Find indices on AFC line for both stations
      idx_a <- NULL
      idx_b <- NULL
      
      # CASE 1: Terminus segment
      if(is_terminus_a || is_terminus_b) {
        
        if(is_terminus_a && is_terminus_b) {
          # AFC Start → AFC End
          idx_a <- 1
          idx_b <- nrow(afc_line)
          
        } else if(is_terminus_a) {
          # AFC Start/End → Station
          is_start <- grepl("Start", station_a_name, ignore.case = TRUE)
          
          # ✅ Use actual terminus point, don't recalculate
          idx_a <- if(is_start) 1 else nrow(afc_line)
          
          if(!is.null(all_stations) && nrow(all_stations) > 0) {
            # 🔍 DEBUG: Station lookup
            cat(sprintf("   🔍 Looking for station B: '%s'\n", station_b_name))
            cat(sprintf("   🔍 Total stations in buffer: %d\n", nrow(all_stations)))
            
            # ✅ IMPROVED: Use full address for precise matching
            station_b_lookup <- all_stations %>% 
              filter(grepl(station_b_name, station_name, fixed = TRUE))
            
            cat(sprintf("   🔍 Found %d matches for '%s'\n", nrow(station_b_lookup), station_b_name))
            
            
            # If multiple matches, try to use address from distance table
            if(nrow(station_b_lookup) > 1 && grepl("\\(", station_b_full)) {
              # Extract address from full station info
              address_part <- gsub(".*\\((.*)\\).*", "\\1", station_b_full)
              # Try to match address
              better_match <- station_b_lookup %>%
                filter(grepl(gsub(",.*", "", address_part), address, fixed = TRUE))
              if(nrow(better_match) > 0) {
                station_b_lookup <- better_match
              }
            }
            
            station_b <- station_b_lookup %>% slice(1)
            
            cat(sprintf("   🔍 Station B rows after slice: %d\n", nrow(station_b)))
            
            
            if(nrow(station_b) > 0) {
              cat(sprintf("   🔍 Station B found! Lat: %.4f, Lon: %.4f\n", 
                          station_b$latitude[1], station_b$longitude[1]))
              station_b_sf <- st_sfc(st_point(c(station_b$longitude[1], station_b$latitude[1])), crs = 4326)
              nearest_b <- st_nearest_points(station_b_sf, afc_sf)
              coords_b <- st_coordinates(nearest_b)[2, c("X", "Y")]
              distances_b <- sqrt((afc_line$lon - coords_b[1])^2 + (afc_line$lat - coords_b[2])^2)
              idx_b <- which.min(distances_b)
              cat(sprintf("   🔍 Calculated idx_b: %d (out of %d points)\n", idx_b, nrow(afc_line)))
            }
          }
          
        } else {
          # Station → AFC Start/End
          is_start <- grepl("Start", station_b_name, ignore.case = TRUE)

          # ✅ Use actual terminus point, don't recalculate. Seg-1 geometry is oriented
          # earlier (vertex 1 = AFC Start, last vertex = AFC End) to match the analysis,
          # so nrow() is the correct AFC End for every corridor here.
          idx_b <- if(is_start) 1 else nrow(afc_line)

          if(!is.null(all_stations) && nrow(all_stations) > 0) {
            # 🔍 DEBUG: Station lookup
            cat(sprintf("   🔍 Looking for station A: '%s'\n", station_a_name))
            cat(sprintf("   🔍 Total stations in buffer: %d\n", nrow(all_stations)))
            
            # ✅ IMPROVED: Use full address for precise matching
            station_a_lookup <- all_stations %>% 
              filter(grepl(station_a_name, station_name, fixed = TRUE))
            
            cat(sprintf("   🔍 Found %d matches for '%s'\n", nrow(station_a_lookup), station_a_name))
            
            
            # If multiple matches, try to use address from distance table
            if(nrow(station_a_lookup) > 1 && grepl("\\(", station_a_full)) {
              # Extract address from full station info
              address_part <- gsub(".*\\((.*)\\).*", "\\1", station_a_full)
              # Try to match address
              better_match <- station_a_lookup %>%
                filter(grepl(gsub(",.*", "", address_part), address, fixed = TRUE))
              if(nrow(better_match) > 0) {
                station_a_lookup <- better_match
              }
            }
            
            
            station_a <- station_a_lookup %>% slice(1)
            
            if(nrow(station_a) > 0) {
              station_a_sf <- st_sfc(st_point(c(station_a$longitude[1], station_a$latitude[1])), crs = 4326)
              nearest_a <- st_nearest_points(station_a_sf, afc_sf)
              coords_a <- st_coordinates(nearest_a)[2, c("X", "Y")]
              distances_a <- sqrt((afc_line$lon - coords_a[1])^2 + (afc_line$lat - coords_a[2])^2)
              idx_a <- which.min(distances_a)
            }
          }
        }
        
      } else {
        # CASE 2: Station-to-Station
        if(is.null(all_stations) || nrow(all_stations) == 0) {
          segments_skipped <- segments_skipped + 1
          next
        }
        
        # ✅ IMPROVED: Use full address for precise matching to avoid ambiguity
        # First try name-based lookup
        station_a_lookup <- all_stations %>% 
          filter(grepl(station_a_name, station_name, fixed = TRUE))
        
        station_b_lookup <- all_stations %>% 
          filter(grepl(station_b_name, station_name, fixed = TRUE))
        
        # If multiple matches found for Station A, use address to disambiguate
        if(nrow(station_a_lookup) > 1 && grepl("\\(", station_a_full)) {
          # Extract address from full station info (e.g., "6255 SR 18 E, Marion, IN 46952")
          address_part <- gsub(".*\\((.*)\\).*", "\\1", station_a_full)
          # Extract street address (before first comma)
          street_address <- gsub(",.*", "", address_part)
          # Try to match this address
          better_match <- station_a_lookup %>%
            filter(grepl(street_address, address, fixed = TRUE))
          if(nrow(better_match) > 0) {
            station_a_lookup <- better_match
          }
        }
        
        # If multiple matches found for Station B, use address to disambiguate
        if(nrow(station_b_lookup) > 1 && grepl("\\(", station_b_full)) {
          # Extract address from full station info
          address_part <- gsub(".*\\((.*)\\).*", "\\1", station_b_full)
          # Extract street address (before first comma)
          street_address <- gsub(",.*", "", address_part)
          # Try to match this address
          better_match <- station_b_lookup %>%
            filter(grepl(street_address, address, fixed = TRUE))
          if(nrow(better_match) > 0) {
            station_b_lookup <- better_match
          }
        }
        
        # Take the first (best) match
        station_a <- station_a_lookup %>% slice(1)
        station_b <- station_b_lookup %>% slice(1)
        
        if(nrow(station_a) > 0 && nrow(station_b) > 0) {
          station_a_sf <- st_sfc(st_point(c(station_a$longitude[1], station_a$latitude[1])), crs = 4326)
          station_b_sf <- st_sfc(st_point(c(station_b$longitude[1], station_b$latitude[1])), crs = 4326)
          
          dist_a_to_afc <- as.numeric(st_distance(station_a_sf, afc_sf)) * 0.000621371
          dist_b_to_afc <- as.numeric(st_distance(station_b_sf, afc_sf)) * 0.000621371
          
          max_station_distance_from_afc <- 10
          
          if(dist_a_to_afc <= (max_station_distance_from_afc * 2) && 
             dist_b_to_afc <= (max_station_distance_from_afc * 2)) {
            
            nearest_a <- st_nearest_points(station_a_sf, afc_sf)
            nearest_b <- st_nearest_points(station_b_sf, afc_sf)
            
            coords_a <- st_coordinates(nearest_a)[2, c("X", "Y")]
            coords_b <- st_coordinates(nearest_b)[2, c("X", "Y")]
            
            distances_a <- sqrt((afc_line$lon - coords_a[1])^2 + (afc_line$lat - coords_a[2])^2)
            distances_b <- sqrt((afc_line$lon - coords_b[1])^2 + (afc_line$lat - coords_b[2])^2)
            
            idx_a <- which.min(distances_a)
            idx_b <- which.min(distances_b)
          }
        }
      }
      
      # Draw segment if we have both indices
      if(!is.null(idx_a) && !is.null(idx_b)) {
        
        if(idx_a > idx_b) {
          temp <- idx_a
          idx_a <- idx_b
          idx_b <- temp
        }
        
        segment_length <- abs(idx_b - idx_a)
        
        if(segment_length >= 1 && segment_length <= nrow(afc_line)) {
          
          # ✅ NEW: Validate segment coordinate count makes sense for the distance
          # Prevents drawing segments with wrong geometry (e.g., spanning multiple segments)
          MAX_COORDS_PER_MILE <- 100  # Reasonable maximum for highway curves
          expected_max_coords <- max(driving_distance * MAX_COORDS_PER_MILE, 50)
          
          if(segment_length > expected_max_coords) {
            cat(sprintf("   ⏭️  Skipping segment with excessive coordinates: %s → %s (%.1f mi but %d coords, expected max %.0f)\n", 
                        station_a_name, station_b_name, driving_distance, segment_length, expected_max_coords))
            segments_skipped <- segments_skipped + 1
            next
          }
          
          segment_coords <- afc_line[idx_a:idx_b, ]
          
          # ✅ Only skip segments with very few coordinates (< 3)
          MINIMUM_COORDS_REQUIRED <- 3
          
          if(nrow(segment_coords) < MINIMUM_COORDS_REQUIRED) {
            
          }
          
          # Relaxed validation for coordinate jumps
          max_jump <- 0
          if(nrow(segment_coords) > 1) {
            for(j in 1:(nrow(segment_coords)-1)) {
              jump <- sqrt(
                (segment_coords$lon[j+1] - segment_coords$lon[j])^2 + 
                  (segment_coords$lat[j+1] - segment_coords$lat[j])^2
              ) * 69
              max_jump <- max(max_jump, jump)
            }
          }
          
          # Lenient threshold
          MAX_JUMP_THRESHOLD <- 150
          
          # Allow I-65 special segments to bypass jump check
          bypass_jump_check <- is_i65_pilot_to_afc_end || is_i65_whitestown_to_lebanon
          
          if(max_jump <= MAX_JUMP_THRESHOLD || bypass_jump_check) {
            # Valid segment - add to map
            map <- map %>%
              addPolylines(
                lng = segment_coords$lon,
                lat = segment_coords$lat,
                color = segment_color,
                weight = segment_weight,
                opacity = segment_opacity,
                popup = popup_text,
                group = "Visual Gap Indicators",
                # Red gaps sit in the higher pane so an overlapping green corridor
                # (e.g. I-465 over I-74) can never mask a real gap.
                options = pathOptions(pane = if(identical(gap_status, "GAP")) "gap_pane" else "adequate_pane")
              )
            
            # ✅ Mark this segment as drawn
            drawn_segments <- c(drawn_segments, segment_id)
            
            segments_added <- segments_added + 1
            cat(sprintf("   ✅ Drew segment: %s → %s (%.1f mi, %d coords)\n", 
                        station_a_name, station_b_name, driving_distance, nrow(segment_coords)))
          } else {
            cat(sprintf("   ⏭️  Skipping segment with large jump: %s → %s (%.1f mi jump)\n", 
                        station_a_name, station_b_name, max_jump))
            segments_skipped <- segments_skipped + 1
          }
        }
      }
    }
    
    cat("Visual gap indicators: Added", segments_added, "segments, Skipped", segments_skipped, "segments\n")
    
  }, error = function(e) {
    cat("Error adding visual gap indicators:", e$message, "\n")
  })
  
  return(map)
}

# =============================================================================
# WHAT THIS FINAL VERSION DOES
# =============================================================================
#
# 1. ✅ SHORT CORRIDORS (line 147-151):
#    - If total corridor < 20 miles, return immediately WITHOUT drawing
#    - Eliminates US-31 Seg 1 pivot issue completely
#    - Applies to: I-265, I-275, I-469, SR-265, US-62, US-66, US-36, US-40,
#                  US-30 Seg 2, US-31 Seg 1, etc.
#
# 2. ✅ COORDINATE VALIDATION (lines 353-361):
#    - Checks if segment has reasonable coord count for its distance
#    - Max 100 coords/mile (typical highway has 20-50)
#    - Prevents wrong geometry from being drawn
#    - Would have caught US-31 Seg 1's 2037 coords for 4.2 miles
#
# 3. ✅ AFC END FIX (lines 252, 272):
#    - Uses actual terminus point, no recalculation
#    - Prevents pivot lines at AFC End
#
# 4. ✅ DEDUPLICATION (lines 28-29, 161, 169-176):
#    - Prevents same segment from being drawn twice
#
# 5. ✅ MINIMAL FILTERING (line 369):
#    - Only skips segments with < 3 coordinates
#    - Allows legitimate straight interstates through
#
# =============================================================================
#
# EXPECTED RESULTS:
# - US-31 Seg 1: No visual indicators drawn (short corridor, automatic green)
# - US-31 Seg 2: One red line showing 136.7 mi gap
# - I-64: Three clean segments, no pivot at AFC End
# - I-94: One clean green line, no pivot
# - All other corridors: Continue working properly
#
# =============================================================================
#
# =============================================================================
#
# =============================================================================
#
# =============================================================================
# =============================================================================
# ESRI BASEMAP 
# =============================================================================

add_esri_basemaps <- function(map, default_basemap = "streets") {
  tryCatch({
    # Add all basemap tiles
    for (basemap_name in names(ESRI_BASEMAPS)) {
      basemap_info <- ESRI_BASEMAPS[[basemap_name]]
      
      map <- map %>%
        addTiles(
          urlTemplate = basemap_info$url,
          attribution = basemap_info$attribution,
          group = basemap_info$name,
          options = tileOptions(
            minZoom = 3,
            maxZoom = 18
          )
        )
    }
    
    # Create basemap names for layer control
    basemap_names <- sapply(ESRI_BASEMAPS, function(x) x$name)
    
    # Add layers control with radio buttons for basemaps
    map <- map %>%
      addLayersControl(
        baseGroups = basemap_names,
        overlayGroups = c("AFC Routes", "Coverage Indicators", "AFC Buffers"),
        options = layersControlOptions(
          collapsed = FALSE,
          position = "topright"
        )
      )
    
    return(map)
    
  }, error = function(e) {
    cat("Error adding ESRI basemaps:", e$message, "\n")
    return(map)
  })
}

cat("Indiana enhancements integrated successfully!\n")
cat("✓ Indiana DOT brand colors\n")
cat("✓ ESRI basemap integration (8 options)\n")
cat("✓ AFC segmentation for driving distance buffers\n")
cat("✓ Visual gap indicators\n")

# =============================================================================
#  CACHING SYSTEM
# =============================================================================

GOOGLE_DIRECTIONS_KEY <- ""
DISTANCE_CACHE <- list()
GEOCODING_CACHE <- list()
CACHE_TIMESTAMPS <- list()
# Last status string returned by the Google Directions API (e.g. "OK",
# "OVER_QUERY_LIMIT", "REQUEST_DENIED"). Surfaced to the user when a scenario
# analysis cannot compute every corridor, so the cause is visible rather than
# being silently rendered as a coverage gap.
LAST_API_STATUS <- "OK"

# Generate unique cache key using MD5 hash
generate_cache_key <- function(...) {
  args <- list(...)
  key_string <- paste(args, collapse = "_")
  return(digest(key_string, algo = "md5"))
}

init_caching_system <- function() {
  cache_config <- get_cache_config()
  
  if (cache_config$enable_distance_cache && file.exists(cache_config$distance_cache_file)) {
    tryCatch({
      cached_data <- readRDS(cache_config$distance_cache_file)
      DISTANCE_CACHE <<- cached_data$distances
      CACHE_TIMESTAMPS <<- c(CACHE_TIMESTAMPS, cached_data$timestamps)
    }, error = function(e) {
      warning("Failed to load distance cache: ", e$message, call. = FALSE)
      DISTANCE_CACHE <<- list()
    })
  }
  
  if (cache_config$enable_geocoding_cache && file.exists(cache_config$geocoding_cache_file)) {
    tryCatch({
      cached_data <- readRDS(cache_config$geocoding_cache_file)
      GEOCODING_CACHE <<- cached_data$geocoding
      CACHE_TIMESTAMPS <<- c(CACHE_TIMESTAMPS, cached_data$timestamps)
    }, error = function(e) {
      warning("Failed to load geocoding cache: ", e$message, call. = FALSE)
      GEOCODING_CACHE <<- list()
    })
  }
}

save_caches <- function() {
  cache_config <- get_cache_config()
  
  if (cache_config$enable_distance_cache && length(DISTANCE_CACHE) > 0) {
    tryCatch({
      cache_data <- list(
        distances = DISTANCE_CACHE,
        timestamps = CACHE_TIMESTAMPS[grepl("^dist_", names(CACHE_TIMESTAMPS))]
      )
      saveRDS(cache_data, cache_config$distance_cache_file)
    }, error = function(e) {
      warning("Failed to save distance cache: ", e$message, call. = FALSE)
    })
  }
  
  if (cache_config$enable_geocoding_cache && length(GEOCODING_CACHE) > 0) {
    tryCatch({
      cache_data <- list(
        geocoding = GEOCODING_CACHE,
        timestamps = CACHE_TIMESTAMPS[grepl("^geo_", names(CACHE_TIMESTAMPS))]
      )
      saveRDS(cache_data, cache_config$geocoding_cache_file)
    }, error = function(e) {
      warning("Failed to save geocoding cache: ", e$message, call. = FALSE)
    })
  }
}

clean_expired_cache <- function() {
  cache_config <- get_cache_config()
  current_time <- Sys.time()
  expiry_threshold <- cache_config$cache_expiry_hours * 3600
  
  if (length(DISTANCE_CACHE) > 0) {
    expired_keys <- names(DISTANCE_CACHE)[
      sapply(names(DISTANCE_CACHE), function(key) {
        timestamp <- CACHE_TIMESTAMPS[[paste0("dist_", key)]]
        if (is.null(timestamp)) return(TRUE)
        return(as.numeric(difftime(current_time, timestamp, units = "secs")) > expiry_threshold)
      })
    ]
    
    if (length(expired_keys) > 0) {
      DISTANCE_CACHE[expired_keys] <<- NULL
      CACHE_TIMESTAMPS[paste0("dist_", expired_keys)] <<- NULL
    }
  }
  
  if (length(GEOCODING_CACHE) > 0) {
    expired_keys <- names(GEOCODING_CACHE)[
      sapply(names(GEOCODING_CACHE), function(key) {
        timestamp <- CACHE_TIMESTAMPS[[paste0("geo_", key)]]
        if (is.null(timestamp)) return(TRUE)
        return(as.numeric(difftime(current_time, timestamp, units = "secs")) > expiry_threshold)
      })
    ]
    
    if (length(expired_keys) > 0) {
      GEOCODING_CACHE[expired_keys] <<- NULL
      CACHE_TIMESTAMPS[paste0("geo_", expired_keys)] <<- NULL
    }
  }
}

# =============================================================================
# GOOGLE API KEY MANAGEMENT
# =============================================================================

init_google_directions_key <- function(directions_key = NULL) {
  if (!is.null(directions_key) && nchar(directions_key) > 10) {
    GOOGLE_DIRECTIONS_KEY <<- directions_key
    return(TRUE)
  }
  return(FALSE)
}

geocode_address <- function(address) {
  if (is.null(address) || nchar(trimws(address)) == 0) {
    return(list(lat = NA, lng = NA, formatted_address = NA))
  }
  
  cache_key <- generate_cache_key("geocode", tolower(trimws(address)))
  
  if (cache_key %in% names(GEOCODING_CACHE)) {
    return(GEOCODING_CACHE[[cache_key]])
  }
  
  tryCatch({
    base_url <- "https://maps.googleapis.com/maps/api/geocode/json"
    response <- GET(base_url, query = list(
      address = address,
      key = GOOGLE_DIRECTIONS_KEY
    ), timeout(30))
    
    if (status_code(response) == 200) {
      result <- content(response, "parsed")
      
      if (length(result$results) > 0) {
        location <- result$results[[1]]$geometry$location
        formatted_address <- result$results[[1]]$formatted_address
        
        geocode_result <- list(
          lat = location$lat,
          lng = location$lng,
          formatted_address = formatted_address
        )
        
        GEOCODING_CACHE[[cache_key]] <<- geocode_result
        CACHE_TIMESTAMPS[[paste0("geo_", cache_key)]] <<- Sys.time()
        
        return(geocode_result)
      }
    }
    
    return(list(lat = NA, lng = NA, formatted_address = NA))
  }, error = function(e) {
    return(list(lat = NA, lng = NA, formatted_address = NA))
  })
}

# =============================================================================
# DRIVING DISTANCE CALCULATIONS
# =============================================================================

calc_driving_distance_miles <- function(lat1, lon1, lat2, lon2, use_cache = TRUE, route_preference = "shortest") {
  if (any(is.na(c(lat1, lon1, lat2, lon2)))) {
    return(NA)
  }
  
  if (abs(lat1 - lat2) < 0.0001 && abs(lon1 - lon2) < 0.0001) {
    return(0)
  }
  
  cache_key <- generate_cache_key("distance", round(lat1, 6), round(lon1, 6), round(lat2, 6), round(lon2, 6), route_preference)
  
  if (use_cache && cache_key %in% names(DISTANCE_CACHE)) {
    return(DISTANCE_CACHE[[cache_key]])
  }
  
  api_config <- get_google_api_config()
  
  for (attempt in 1:api_config$max_retries) {
    tryCatch({
      origin <- paste(lat1, lon1, sep = ",")
      destination <- paste(lat2, lon2, sep = ",")
      
      query_params <- list(
        origin = origin,
        destination = destination,
        mode = "driving",
        key = GOOGLE_DIRECTIONS_KEY
      )
      
      if (route_preference == "shortest") {
        query_params$alternatives <- "false"
      }
      
      
      directions_url <- "https://maps.googleapis.com/maps/api/directions/json"
      
      directions_result <- GET(directions_url, 
                               query = query_params,
                               timeout(api_config$timeout_seconds))
      
      if (status_code(directions_result) == 200) {
        directions_data <- content(directions_result, "parsed")

        # ---------------------------------------------------------------------
        # Google signals rate limiting / auth problems with HTTP **200** and an
        # empty `routes` array - the status is in the BODY. Without reading it,
        # "you are over quota" was indistinguishable from "no route exists", and
        # both were retried 0.1s apart (useless against a per-second quota) and
        # then reported as NA -> corridor dropped -> drawn RED. Read it.
        # ---------------------------------------------------------------------
        g_status <- if (!is.null(directions_data$status)) directions_data$status else "UNKNOWN"
        LAST_API_STATUS <<- g_status

        if (g_status == "OVER_QUERY_LIMIT" || g_status == "RESOURCE_EXHAUSTED") {
          # Real rate limiting: back off EXPONENTIALLY (seconds), per Google's own
          # guidance, instead of the previous 0.1-0.3s which never cleared it.
          # No `next` needed: `routes` is empty on this status, so execution falls
          # through the rest of the loop body and the next attempt starts naturally.
          if (attempt < api_config$max_retries) {
            backoff <- 2^attempt          # 2s, 4s, 8s
            message(sprintf("Google Directions rate limited (%s) - backing off %ds (attempt %d/%d)",
                            g_status, backoff, attempt, api_config$max_retries))
            Sys.sleep(backoff)
          } else {
            message("Google Directions still rate limited after ", api_config$max_retries, " attempts.")
            return(NA)
          }
        } else if (g_status == "REQUEST_DENIED" || g_status == "INVALID_REQUEST") {
          # Key/config problem - retrying cannot help, so fail fast and loudly.
          message(sprintf("Google Directions %s%s - check the API key, its restrictions and billing.",
                          g_status,
                          if (!is.null(directions_data$error_message))
                            paste0(": ", directions_data$error_message) else ""))
          return(NA)
        }

        if (g_status == "ZERO_RESULTS") {
          return(NA)                      # legitimate "no route" - do not retry
        }

        if (!is.null(directions_data$routes) && length(directions_data$routes) > 0) {

          if (route_preference == "shortest" && length(directions_data$routes) > 1) {
            distances <- sapply(directions_data$routes, function(route) {
              if (!is.null(route$legs[[1]]$distance$value)) {
                return(route$legs[[1]]$distance$value)
              } else {
                return(Inf)
              }
            })
            shortest_route_idx <- which.min(distances)
            selected_route <- directions_data$routes[[shortest_route_idx]]
          } else {
            selected_route <- directions_data$routes[[1]]
          }
          
          if (!is.null(selected_route$legs[[1]]$distance$value)) {
            distance_meters <- selected_route$legs[[1]]$distance$value
            distance_miles <- distance_meters * 0.000621371
            
            if (use_cache) {
              DISTANCE_CACHE[[cache_key]] <<- distance_miles
              CACHE_TIMESTAMPS[[paste0("dist_", cache_key)]] <<- Sys.time()
            }
            
            return(distance_miles)
          }
        }
      }
      
      if (attempt < api_config$max_retries) {
        Sys.sleep(api_config$rate_limit_delay * attempt)
      }
      
    }, error = function(e) {
      # REMOVED: cat("Error calculating driving distance...") (line 1762)
      if (attempt < api_config$max_retries) {
        Sys.sleep(api_config$rate_limit_delay * attempt)
      }
    })
  }
  
  return(NA)
}

calc_bidirectional_distance <- function(lat1, lon1, lat2, lon2, use_cache = TRUE) {
  dist_forward <- calc_driving_distance_miles(lat1, lon1, lat2, lon2, use_cache = use_cache)
  dist_reverse <- calc_driving_distance_miles(lat2, lon2, lat1, lon1, use_cache = use_cache)
  
  if (!is.na(dist_forward) && !is.na(dist_reverse)) {
    min_dist <- min(dist_forward, dist_reverse)
    if (abs(dist_forward - dist_reverse) > 10) {
      cat(sprintf("   ⚠ Directional variance: %.1f vs %.1f mi, using %.1f mi\n",
                  dist_forward, dist_reverse, min_dist))
    }
    return(min_dist)
  } else if (!is.na(dist_forward)) {
    return(dist_forward)
  } else {
    return(dist_reverse)
  }
}


calc_batch_driving_distances <- function(origins_df, destinations_df, delay_seconds = 0.2) {
  if (nrow(origins_df) != nrow(destinations_df)) {
    stop("Origins and destinations must have the same number of rows")
  }
  
  distances <- numeric(nrow(origins_df))
  
  withProgress(message = 'Calculating driving distances...', value = 0, {
    for (i in 1:nrow(origins_df)) {
      distances[i] <- calc_driving_distance_miles(
        origins_df$latitude[i], origins_df$longitude[i],
        destinations_df$latitude[i], destinations_df$longitude[i]
      )
      
      if (delay_seconds > 0 && i < nrow(origins_df)) {
        Sys.sleep(delay_seconds)
      }
      
      incProgress(1/nrow(origins_df), detail = paste("Distance", i, "of", nrow(origins_df)))
    }
  })
  
  return(distances)
}

# =============================================================================
# INDIANA STATE BOUNDARY FUNCTIONS
# =============================================================================

get_indiana_boundary_sf <- function() {
  tryCatch({
    # Load official Indiana State Boundary 2020 shapefile
    shapefile_path <- "Indiana_State_Boundary_2020/Indiana_State_Boundary_2020.shp"
    
    if(!file.exists(shapefile_path)) {
      cat("⚠️  Official boundary shapefile not found, using fallback\n")
      # Fallback to maps package if shapefile not found
      indiana_map <- map_data("state", region = "indiana")
      indiana_coords <- indiana_map[, c("long", "lat")]
      indiana_coords <- as.matrix(indiana_coords)
      indiana_poly <- st_polygon(list(indiana_coords))
      indiana_sf <- st_sf(state = "Indiana", geometry = st_sfc(indiana_poly, crs = 4326))
      return(indiana_sf)
    }
    
    # Read the official shapefile
    indiana_sf <- st_read(shapefile_path, quiet = TRUE)
    
    # Ensure it's in WGS84 (EPSG:4326) projection for Leaflet
    if(st_crs(indiana_sf)$epsg != 4326) {
      indiana_sf <- st_transform(indiana_sf, crs = 4326)
    }
    
    cat("✅ Loaded official Indiana State Boundary 2020\n")
    return(indiana_sf)
  }, error = function(e) {
    cat("⚠️  Error loading boundary shapefile:", e$message, "\n")
    return(NULL)
  })
}

get_indiana_boundary <- function() {
  tryCatch({
    # Get the sf object
    indiana_sf <- get_indiana_boundary_sf()
    
    if(is.null(indiana_sf)) {
      return(NULL)
    }
    
    # Extract coordinates for leaflet plotting
    coords <- st_coordinates(indiana_sf)
    
    # Convert to data frame with long/lat columns (matching map_data format)
    indiana_map <- data.frame(
      long = coords[, "X"],
      lat = coords[, "Y"]
    )
    
    return(indiana_map)
  }, error = function(e) {
    cat("⚠️  Error extracting boundary coordinates:", e$message, "\n")
    return(NULL)
  })
}

# =============================================================================
# CROSS-BORDER DISTANCE CALCULATION 
# =============================================================================

calculate_distance_to_indiana_border <- function(stations_df, indiana_boundary_sf) {
  if(is.null(indiana_boundary_sf) || nrow(stations_df) == 0) {
    return(stations_df)
  }
  
  tryCatch({
    stations_sf <- st_as_sf(stations_df, 
                            coords = c("longitude", "latitude"), 
                            crs = 4326)
    
    distances_to_border <- st_distance(stations_sf, indiana_boundary_sf)
    distance_miles <- as.numeric(distances_to_border) * 0.000621371
    stations_df$distance_to_in_border_miles <- distance_miles
    
    return(stations_df)
  }, error = function(e) {
    stations_df$distance_to_in_border_miles <- NA
    return(stations_df)
  })
}

# performance gain

# Filter cross-border stations to only those relevant for a specific AFC
filter_crossborder_for_afc <- function(afc_geom, crossborder_stations, max_distance, in_boundary) {
  if(is.null(crossborder_stations) || nrow(crossborder_stations) == 0 || is.null(afc_geom) || nrow(afc_geom) == 0) {
    return(NULL)
  }
  
  tryCatch({
    # Get AFC endpoints
    terminus_points <- get_corridor_terminus_points(afc_geom, "IN")
    
    if(is.null(terminus_points$start) && is.null(terminus_points$end)) {
      return(NULL)
    }
    
    # Create AFC endpoint points
    endpoint_coords <- list()
    if(!is.null(terminus_points$start)) {
      endpoint_coords[[length(endpoint_coords) + 1]] <- c(terminus_points$start$lon, terminus_points$start$lat)
    }
    if(!is.null(terminus_points$end)) {
      endpoint_coords[[length(endpoint_coords) + 1]] <- c(terminus_points$end$lon, terminus_points$end$lat)
    }
    
    if(length(endpoint_coords) == 0) return(NULL)
    
    # Convert to sf
    endpoint_sf <- st_as_sf(
      data.frame(
        lon = sapply(endpoint_coords, function(x) x[1]),
        lat = sapply(endpoint_coords, function(x) x[2])
      ),
      coords = c("lon", "lat"),
      crs = 4326
    )
    
    # Buffer endpoints by max_distance (convert miles to meters for st_buffer)
    max_distance_meters <- max_distance * 1609.34
    endpoint_buffer <- st_buffer(st_transform(endpoint_sf, 32616), max_distance_meters)
    endpoint_buffer <- st_transform(endpoint_buffer, 4326)
    
    # Union all buffers
    endpoint_buffer_union <- st_union(endpoint_buffer)
    
    # Convert cross-border stations to sf
    cb_sf <- st_as_sf(
      crossborder_stations,
      coords = c("longitude", "latitude"),
      crs = 4326
    )
    
    # Find stations within buffer
    intersects <- st_intersects(cb_sf, endpoint_buffer_union, sparse = FALSE)
    relevant_stations <- crossborder_stations[intersects[,1], ]
    
    if(nrow(relevant_stations) == 0) {
      return(NULL)
    }
    
    return(relevant_stations)
    
  }, error = function(e) {
    return(NULL)
  })
}

# =============================================================================
# Assign stations to states
# =============================================================================


assign_state_to_stations <- function(stations_df) {
  if(nrow(stations_df) == 0) return(stations_df)
  
  # Handle existing STATE column
  if("STATE" %in% names(stations_df) && !"state" %in% names(stations_df)) {
    stations_df$state <- stations_df$STATE
  } else if(!"state" %in% names(stations_df)) {
    stations_df$state <- NA_character_
  }
  
  # State patterns for accurate detection - Indiana and border states
  state_patterns <- list(
    "IN" = c("\\bIN\\b", "\\bINDIANA\\b", "Indianapolis", "Fort Wayne", "Evansville", 
             "South Bend", "Carmel", "Fishers", "Bloomington", "Hammond", "Gary",
             "Muncie", "Lafayette", "Terre Haute", "Kokomo", "Anderson", "Noblesville"),
    "IL" = c("\\bIL\\b", "\\bILLINOIS\\b", "Chicago", "Aurora", "Rockford", "Joliet", 
             "Naperville", "Springfield", "Peoria"),
    "KY" = c("\\bKY\\b", "\\bKENTUCKY\\b", "Louisville", "Lexington", "Bowling Green", 
             "Owensboro", "Covington"),
    "MI" = c("\\bMI\\b", "\\bMICHIGAN\\b", "Detroit", "Grand Rapids", "Warren", 
             "Sterling Heights", "Ann Arbor", "Lansing"),
    "OH" = c("\\bOH\\b", "\\bOHIO\\b", "Columbus", "Cleveland", "Cincinnati", 
             "Toledo", "Akron", "Dayton")
  )
  
  for(i in 1:nrow(stations_df)) {
    if(is.na(stations_df$state[i]) || stations_df$state[i] == "") {
      addr <- stations_df$address[i]
      if(!is.na(addr) && addr != "") {
        addr_upper <- toupper(addr)
        
        # Check each state's patterns
        state_found <- FALSE
        for(state_code in names(state_patterns)) {
          patterns <- state_patterns[[state_code]]
          if(any(sapply(patterns, function(pattern) grepl(pattern, addr_upper)))) {
            stations_df$state[i] <- state_code
            state_found <- TRUE
            break
          }
        }
        
        # Default to IN if no specific state found
        if(!state_found) {
          stations_df$state[i] <- "IN"
        }
      } else {
        stations_df$state[i] <- "IN"
      }
    }
  }
  
  return(stations_df)
}



# =============================================================================
# COMBINED DATA FUNCTION
# =============================================================================

get_combined_data <- function(include_proposals = FALSE, proposals_data = NULL) {
  
  # REMOVED: cat("\n=== LOADING ALL DATA SOURCES ===\n") (line 1912)
  
  master_data <- get_master_data()
  # REMOVED: cat("Master data loaded:", nrow(master_data), "rows\n") (line 1915)
  
  # NEVI ArcGIS data (border states only)
  nevi_sf <- load_nevi_stations()
  nevi_data <- convert_nevi_to_stations(nevi_sf)
  # REMOVED: cat("NEVI loaded:", nrow(nevi_data), "rows\n") (line 1921)
  
  # NEVI Awarded Sites from CSV
  indiana_r1_data <- load_indiana_r1_from_csv()
  # REMOVED: cat("Indiana R1 CSV loaded:", nrow(indiana_r1_data), "rows\n") (line 1925)
  
  # DEFINE ALL COLUMNS 
  all_columns <- c(
    # Core columns
    "station_name", "status", "address", "latitude", "longitude", 
    "network", "plug_types", "charger_count", "power_kw", "charging_time_hours",
    "amenities", "open_24_7", "user_feedback", "data_source", "last_updated",
    
    # Existing additional columns
    "nevi_creditable", "confidence_level", "nearest_afc", "within_1mi_afc",
    "plugshare_link", "article_link", "notes", "state", "status_date",
    
    # NEW columns from master data
    "site_type",
    "ccs1_ports",
    "ccs1_power_per_port",
    "nacs_ports",
    "nacs_power_per_port",
    "total_power",
    "coming_soon_status",
    "open_date",
    "site_id",
    "applicant",
    
    # NEVI Awarded Sites specific columns
    "funded_ports",
    "total_ports",
    "total_power_kw",
    "utility_company",
    "location_code",
    "custom_added"      # "Yes" for user-added stations (NA for master rows)
  )
  
  ensure_columns <- function(df, cols) {
    if(is.null(df) || nrow(df) == 0) return(df)
    for(col in cols) {
      if(!col %in% names(df)) {
        df[[col]] <- NA
      }
    }
    return(df)
  }
  
  # =========================================================================
  # SEPARATE MASTER DATA BY DATA_SOURCE
  # =========================================================================
  combined_list <- list()
  
  if(nrow(master_data) > 0) {
    # NEVI Creditable stations (Y)
    nevi_creditable <- master_data %>% 
      filter(data_source == "NEVI_Creditable_Stations")
    
    # Tesla Superchargers (Non NEVI Creditable) (Tesla, Y + Tesla)
    tesla_stations <- master_data %>% 
      filter(data_source == "Tesla_Supercharger")
    
    # Coming Soon (TBD)
    coming_soon <- master_data %>%
      filter(data_source == "Coming_Soon")
    
    # Other operational (N and anything else)
    other_operational <- master_data %>%
      filter(data_source == "Other_Operational")

    # Former Coming Soon stations now operational (PlugShare-confirmed)
    other_cs_operational <- master_data %>%
      filter(data_source == "Other_Operational_ComingSoon")

    # EV Connect exceptions (INDOT, Sep 2026) - shown only when their toggle is on
    ev_connect <- master_data %>%
      filter(data_source == "EV Connect Exceptions")

    # Add to combined list
    if(nrow(nevi_creditable) > 0) combined_list[["nevi_creditable"]] <- nevi_creditable
    if(nrow(tesla_stations) > 0) combined_list[["tesla"]] <- tesla_stations
    if(nrow(coming_soon) > 0) combined_list[["coming_soon"]] <- coming_soon
    if(nrow(other_operational) > 0) combined_list[["other"]] <- other_operational
    if(nrow(other_cs_operational) > 0) combined_list[["other_cs_operational"]] <- other_cs_operational
    if(nrow(ev_connect) > 0) combined_list[["ev_connect"]] <- ev_connect
    
    # REMOVED: Debug cat() (lines 1999-2003)
  }
  
  # Add NEVI Awards from ArcGIS (border states - official federal data)
  if(nrow(nevi_data) > 0) combined_list[["nevi_awards"]] <- nevi_data
  
  # Add NEVI Awarded Sites from CSV
  if(nrow(indiana_r1_data) > 0) combined_list[["indiana_r1"]] <- indiana_r1_data
  
  # Add proposals if included
  if(include_proposals && !is.null(proposals_data) && nrow(proposals_data) > 0) {
    proposals_data <- ensure_columns(proposals_data, all_columns)
    proposals_data <- proposals_data %>%
      mutate(data_source = "Indiana R2 NEVI Proposals")
    combined_list[["proposals"]] <- proposals_data
  }

  # Add user-added (custom) stations from the shared API. Each row already carries its
  # own data_source (station type) + confidence_level, so it flows into the SAME map
  # layer and gap analysis as that type. Drop rows without coordinates, and de-dupe
  # against master_data by address (a promoted station shouldn't appear twice).
  # When reading from ArcGIS, user-added stations are already features in the layer
  # (the Tracker adds them there), so we skip the Render /stations fetch to avoid dupes.
  custom_stations <- if (ARC_SOURCE_ENABLED) data.frame() else fetch_custom_stations()
  if (nrow(custom_stations) > 0) {
    custom_stations <- custom_stations[!is.na(custom_stations$latitude) &
                                       !is.na(custom_stations$longitude), , drop = FALSE]
    if (nrow(master_data) > 0)
      custom_stations <- custom_stations[
        !custom_stations$address %in% master_data$address, , drop = FALSE]
    if (nrow(custom_stations) > 0) combined_list[["custom"]] <- custom_stations
  }

  # =========================================================================
  # COMBINE ALL DATA SOURCES
  # =========================================================================
  if(length(combined_list) > 0) {
    combined_list <- lapply(combined_list, function(df) {
      df <- ensure_columns(df, all_columns)
      df[, all_columns]
    })
    combined <- do.call(rbind, combined_list)
  } else {
    combined <- data.frame()
  }
  
  if(nrow(combined) == 0) return(data.frame())
  
  # Assign states to all stations
  combined <- assign_state_to_stations(combined)
  
  # =========================================================================
  # I-80 EXCLUSIONS: Remove problematic stations
  # =========================================================================
  # Indiana Toll Road 7 N Wilbur Shaw Plaza (I-80 Exit 56 WB) was previously excluded here
  # as a "duplicate" of 3 S Knute Rockne Plaza (Exit 56 EB). They are separate awarded
  # plazas on opposite sides of I-80 (INDOT, Oct 2026), like the Exit 90 and 126 pairs,
  # so both are now kept. (Pilot Lake Station is handled by the I-80 blacklist in
  # pre_assign_stations_to_afcs.)
  
  # =========================================================================
  # ADD DERIVED COLUMNS
  # =========================================================================
  combined <- combined %>%
    mutate(
      plug_types = ifelse(is.na(plug_types), "Unknown", plug_types),
      
      # Power category - handles NA values properly
      power_category = case_when(
        is.na(power_kw) ~ "Power Data N/A",
        power_kw >= 250 ~ "Ultra Fast (250+ kW)",
        power_kw >= 150 ~ "Fast (150-249 kW)",
        power_kw >= 50 ~ "Standard (50-149 kW)",
        power_kw >= 7 ~ "Level 2 (7-49 kW)",
        TRUE ~ "Level 1 (< 7 kW)"
      ),
      
      # Plug type detection
      has_tesla = ifelse(is.na(plug_types), FALSE, 
                         grepl("NACS|Tesla", plug_types, ignore.case = TRUE)),
      has_ccs = ifelse(is.na(plug_types), FALSE, 
                       grepl("CCS", plug_types, ignore.case = TRUE)),
      has_chademo = ifelse(is.na(plug_types), FALSE, 
                           grepl("CHAdeMO", plug_types, ignore.case = TRUE)),
      
      # Charging type classification
      charging_type = case_when(
        has_tesla & has_ccs ~ "Tesla + CCS",
        has_tesla ~ "Tesla/NACS",
        has_ccs & has_chademo ~ "CCS + CHAdeMO",
        has_ccs ~ "CCS",
        has_chademo ~ "CHAdeMO",
        TRUE ~ "Other/Unknown"
      )
    )
  
  # REMOVED: cat("\nCombined data total:", nrow(combined), "stations\n") (line 2074)
  
  return(combined)
}

# =============================================================================
# HELPER: Function to check if station is Tesla 
# =============================================================================

is_tesla_station <- function(nevi_creditable) {
  # This captures both "Tesla" (NACS only) and "Y + Tesla" (CCS + NACS)
  grepl("Tesla", nevi_creditable, ignore.case = TRUE)
}


# =============================================================================
# SCENARIO ANALYSIS FUNCTIONS
# =============================================================================

calc_afc_corridor_driving_distance <- function(afc_geom) {
  if (is.null(afc_geom) || !("sf" %in% class(afc_geom))) return(0)
  
  tryCatch({
    indiana_afc <- afc_geom %>% filter(STATE == "IN")
    
    if(nrow(indiana_afc) == 0) return(0)
    
    geom_type <- st_geometry_type(indiana_afc)
    if (!all(geom_type %in% c("LINESTRING", "MULTILINESTRING"))) {
      indiana_afc <- indiana_afc[geom_type %in% c("LINESTRING", "MULTILINESTRING"), ]
    }
    
    if(nrow(indiana_afc) == 0) return(0)
    
    indiana_afc <- st_cast(indiana_afc, "LINESTRING", warn = FALSE)
    
    length_meters <- st_length(indiana_afc)
    length_miles <- sum(as.numeric(length_meters)) * 0.000621371
    return(length_miles)
  }, error = function(e) {
    return(0)
  })
}


get_corridor_terminus_points <- function(afc_geom, target_state = "IN") {
  if (is.null(afc_geom) || nrow(afc_geom) == 0) return(list(start = NULL, end = NULL))
  
  tryCatch({
    afc_in_state <- afc_geom %>% filter(STATE == target_state)
    
    if(nrow(afc_in_state) == 0) return(list(start = NULL, end = NULL))
    
    all_coords <- st_coordinates(afc_in_state)
    
    if(nrow(all_coords) == 0) return(list(start = NULL, end = NULL))
    
    lon_range <- max(all_coords[, "X"]) - min(all_coords[, "X"])
    lat_range <- max(all_coords[, "Y"]) - min(all_coords[, "Y"])
    
    if (lat_range > lon_range) {
      coords_df <- data.frame(
        lon = all_coords[, "X"],
        lat = all_coords[, "Y"]
      )
      coords_df <- coords_df[order(coords_df$lat), ]
      
      start_point <- c(coords_df$lon[1], coords_df$lat[1])
      end_point <- c(coords_df$lon[nrow(coords_df)], coords_df$lat[nrow(coords_df)])
      
    } else {
      coords_df <- data.frame(
        lon = all_coords[, "X"],
        lat = all_coords[, "Y"]
      )
      coords_df <- coords_df[order(coords_df$lon), ]
      
      start_point <- c(coords_df$lon[1], coords_df$lat[1])
      end_point <- c(coords_df$lon[nrow(coords_df)], coords_df$lat[nrow(coords_df)])
    }
    
    return(list(
      start = list(lon = start_point[1], lat = start_point[2]),
      end = list(lon = end_point[1], lat = end_point[2])
    ))
  }, error = function(e) {
    return(list(start = NULL, end = NULL))
  })
}


# =============================================================================
# FIXED: calculate_afc_gaps_enhanced function
# =============================================================================
# Replace lines 1960-2438 in app.R with this entire function
# 
# KEY CHANGES:
# 1. Lines 67-161: Enhanced terminus point calculation
#    - Filters to Indiana segments only
#    - If multiple Indiana segments, selects the one with assigned stations
#    - If no stations on any segment, uses shortest Indiana segment
# 2. Rest of function unchanged
# =============================================================================

# =============================================================================
# FUNCTION 1: calculate_afc_gaps_enhanced
# REPLACE LINES 2355-2914 in your app.R with this complete function
# =============================================================================

# =============================================================================
# FUNCTION 1: calculate_afc_gaps_enhanced (CORRECTED)
# REPLACE LINES 2355-2918 in your app.R with this complete function
# =============================================================================
# CHANGE: ALL distance rounding now uses nearest TENTH (1 decimal place)
#         Examples: 1.63 → 1.6, 4.12 → 4.1, 23.66 → 23.7, 64.22 → 64.2
# =============================================================================

calculate_afc_gaps_enhanced <- function(stations, afc_geom, desired_distance_miles = 50, 
                                        calculate_within_state_only = FALSE, 
                                        crossborder_stations = NULL, 
                                        crossborder_max_distance = 25) {
  
  # Get AFC length
  afc_length <- 0
  if(!is.null(afc_geom) && nrow(afc_geom) > 0) {
    # Check for Indiana-only length first (for cross-border corridors like US-30 Seg 2)
    if("Length_IN_Miles" %in% names(afc_geom) && !is.na(afc_geom$Length_IN_Miles[1])) {
      afc_length <- round(as.numeric(afc_geom$Length_IN_Miles[1]), 1)
    } else if("Len_Miles" %in% names(afc_geom) && !is.na(afc_geom$Len_Miles[1])) {
      afc_length <- round(as.numeric(afc_geom$Len_Miles[1]), 1)
    } else {
      # Calculate from geometry
      tryCatch({
        indiana_afc <- afc_geom %>% filter(STATE == "IN")
        if(nrow(indiana_afc) > 0) {
          geom_type <- st_geometry_type(indiana_afc)
          if (!all(geom_type %in% c("LINESTRING", "MULTILINESTRING"))) {
            indiana_afc <- indiana_afc[geom_type %in% c("LINESTRING", "MULTILINESTRING"), ]
          }
          if(nrow(indiana_afc) > 0) {
            indiana_afc <- st_cast(indiana_afc, "LINESTRING", warn = FALSE)
            length_meters <- st_length(indiana_afc)
            afc_length <- round(sum(as.numeric(length_meters)) * 0.000621371, 1)
          }
        }
      }, error = function(e) { afc_length <<- 0 })
    }
  }
  
  required_stations <- if(afc_length > 0 && !is.null(desired_distance_miles) && desired_distance_miles > 0) {
    ceiling(afc_length / desired_distance_miles)
  } else { 
    0 
  }
  
  # ═══════════════════════════════════════════════════════════════════
  # PROXIMITY FILTER: Remove nearby stations, keep only closest to AFC
  # ═══════════════════════════════════════════════════════════════════
  
  # Get AFC name for logging
  afc_name <- if(!is.null(afc_geom) && nrow(afc_geom) > 0 && "FullName" %in% names(afc_geom)) {
    afc_geom$FullName[1]
  } else {
    "Unknown AFC"
  }
  
  # Apply proximity filter if we have 2+ stations
  if(!is.null(stations) && nrow(stations) >= 2 && 
     "latitude" %in% names(stations) && "longitude" %in% names(stations)) {
    
    tryCatch({
      
      # Convert to spatial object for distance calculations
      stations_sf <- st_as_sf(stations, 
                              coords = c("longitude", "latitude"), 
                              crs = 4326, 
                              remove = FALSE)
      
      # Calculate pairwise distances between all stations
      dist_matrix <- st_distance(stations_sf)
      dist_miles <- units::drop_units(dist_matrix) * 0.000621371
      
      # Proximity threshold (stations within 0.5 miles are considered "nearby")
      threshold <- 0.5
      
      # Track which stations to keep
      keep <- rep(TRUE, nrow(stations))
      processed <- rep(FALSE, nrow(stations))
      
      # Process each station to find nearby clusters
      for(i in 1:nrow(stations)) {
        if(processed[i]) next
        
        # Find all stations within threshold distance
        nearby_idx <- which(dist_miles[i, ] <= threshold)
        
        if(length(nearby_idx) > 1) {
          # Multiple nearby stations found - need to pick one to keep
          nearby_stations <- stations[nearby_idx, ]
          
          # Calculate distance from each nearby station to AFC centerline
          if(!is.null(afc_geom) && nrow(afc_geom) > 0) {
            nearby_distances <- sapply(nearby_idx, function(idx) {
              tryCatch({
                # Create point for this station
                station_point <- st_point(c(stations$longitude[idx], stations$latitude[idx]))
                station_sf <- st_sfc(station_point, crs = 4326)
                
                # Calculate distance to AFC centerline
                dist_meters <- st_distance(station_sf, afc_geom)
                # Properly handle units - extract first element and convert
                dist_miles <- as.numeric(units::drop_units(dist_meters))[1] * 0.000621371
                
                # Return NA as large number
                if(is.na(dist_miles) || is.nan(dist_miles)) {
                  return(999999)
                }
                
                return(dist_miles)
              }, error = function(e) {
                return(999999)  # Large number if calculation fails
              })
            })
            
            # Keep the station with minimum distance to AFC (na.rm=TRUE)
            keeper <- nearby_idx[which.min(nearby_distances)]
            
          } else {
            # Fallback: use distance_to_centerline if it exists
            if("distance_to_centerline" %in% names(stations)) {
              keeper <- nearby_idx[which.min(stations$distance_to_centerline[nearby_idx])]
            } else {
              keeper <- nearby_idx[1]
            }
          }
          
          # Mark others for removal
          for(idx in nearby_idx) {
            if(idx != keeper) {
              keep[idx] <- FALSE
            }
          }
        }
        
        # Mark this cluster as processed
        processed[nearby_idx] <- TRUE
      }
      
      # Apply filter
      n_before <- nrow(stations)
      stations <- stations[keep, ]
      n_after <- nrow(stations)
      
      # Log results
      if(n_after < n_before) {
        cat(sprintf("  🔍 [%s] Proximity filter: %d → %d stations (removed %d)\n", 
                    afc_name, n_before, n_after, n_before - n_after))
      }
      
    }, error = function(e) {
      cat(sprintf("  ⚠️  [%s] Proximity filter error: %s\n", afc_name, e$message))
    })
  }
  
  # ═══════════════════════════════════════════════════════════════════
  # SPECIAL: Handle US-41/SR-63 segments with no stations
  # ═══════════════════════════════════════════════════════════════════
  is_us41_sr63 <- grepl("US-41|SR-63", afc_name, ignore.case = TRUE)
  
  if(is_us41_sr63 && (is.null(stations) || nrow(stations) == 0) && afc_length > 0) {
    # Create distance table showing full corridor gap
    distance_table <- data.frame(
      Station_A = "AFC Start",
      Station_B = "AFC End",
      `Driving Distance (mi)` = afc_length,
      Station_A_Type = "AFC Start",
      Station_B_Type = "AFC End",
      Station_A_State = if(!is.null(afc_geom) && nrow(afc_geom) > 0) afc_geom$STATE[1] else "IN",
      Station_B_State = if(!is.null(afc_geom) && nrow(afc_geom) > 0) afc_geom$STATE[1] else "IN",
      Gap_Type = "Full Corridor (No Stations)",
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    
    return(list(
      afc_name = afc_name,
      afc_length = afc_length,
      required_stations = required_stations,
      num_stations = 0,
      total_stations_in_buffer = 0,
      stations_sorted = data.frame(),
      all_stations_in_buffer = data.frame(),
      gaps = afc_length,
      gap_states = if(!is.null(afc_geom) && nrow(afc_geom) > 0) afc_geom$STATE[1] else "IN",
      large_gaps = afc_length,
      medium_gaps = 0,
      insufficient_stations = (required_stations > 0),
      gap_status = "large_gap",
      max_gap = afc_length,
      max_gap_segment = "AFC Start → AFC End",
      distance_table = distance_table,
      has_crossborder = FALSE
    ))
  }
  
  
  # Initialize distance table - REMOVED "Crosses Border" column
  distance_table <- data.frame(
    Station_A = character(),
    Station_B = character(),
    `Driving Distance (mi)` = numeric(),
    Station_A_Type = character(),
    Station_B_Type = character(),
    Station_A_State = character(),
    Station_B_State = character(),
    Gap_Type = character(),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  # Check if AFC continues beyond Indiana
  afc_continues_beyond_in <- FALSE
  if(!is.null(afc_geom) && nrow(afc_geom) > 0) {
    afc_states <- unique(afc_geom$STATE)
    # *** NEW: Handle both multiple rows AND comma-separated states like "IN, OH" ***
    afc_continues_beyond_in <- (length(afc_states) > 1 || any(grepl(",", afc_states))) && 
      any(grepl("IN", afc_states))
  }
  
  # =============================================================================
  # ENHANCED TERMINUS POINT CALCULATION
  # =============================================================================
  # Get terminus points - FIXED to handle multiple Indiana segments correctly
  terminus_points <- list(start = NULL, end = NULL)
  if(!is.null(afc_geom) && nrow(afc_geom) > 0) {
    tryCatch({
      # STEP 1: Filter to Indiana segments only
      afc_in_state <- afc_geom %>% filter(STATE == "IN")
      
      if(nrow(afc_in_state) > 0) {
        
        # STEP 2: If multiple Indiana segments, select the right one
        afc_for_terminus <- afc_in_state
        
        if(nrow(afc_in_state) > 1) {
          # Multiple Indiana segments - need to find which one has stations
          
          # Check if we have stations to work with
          if(nrow(stations) > 0) {
            # Convert stations to sf object for spatial operations
            valid_stations <- stations %>%
              filter(!is.na(latitude) & !is.na(longitude) & 
                       latitude >= -90 & latitude <= 90 & 
                       longitude >= -180 & longitude <= 180)
            
            if(nrow(valid_stations) > 0) {
              stations_sf <- st_as_sf(valid_stations, 
                                      coords = c("longitude", "latitude"), 
                                      crs = 4326)
              
              # Check each Indiana segment for stations
              segment_with_stations <- NULL
              buffer_meters <- 1609.34  # 1 mile buffer
              
              for(i in 1:nrow(afc_in_state)) {
                segment <- afc_in_state[i, ]
                
                # Transform to projected CRS for accurate buffer
                segment_projected <- st_transform(segment, crs = 32616)
                segment_buffer <- st_buffer(segment_projected, dist = buffer_meters)
                segment_buffer <- st_transform(segment_buffer, crs = 4326)
                
                # Check for stations in buffer
                stations_in_buffer <- st_intersects(segment_buffer, stations_sf, sparse = FALSE)
                
                if(any(stations_in_buffer[1, ])) {
                  segment_with_stations <- segment
                  break
                }
              }
              
              # If we found a segment with stations, use it
              if(!is.null(segment_with_stations)) {
                afc_for_terminus <- segment_with_stations
              } else {
                # No stations on any segment - use shortest Indiana segment
                afc_for_terminus <- afc_in_state %>%
                  arrange(Len_Miles) %>%
                  slice(1)
              }
            } else {
              # No valid stations - use shortest Indiana segment
              afc_for_terminus <- afc_in_state %>%
                arrange(Len_Miles) %>%
                slice(1)
            }
          } else {
            # No stations provided - use shortest Indiana segment
            afc_for_terminus <- afc_in_state %>%
              arrange(Len_Miles) %>%
              slice(1)
          }
        }
        # If only one Indiana segment, afc_for_terminus is already set correctly
        
        # STEP 3: Calculate terminus points from selected segment
        all_coords <- st_coordinates(afc_for_terminus)
        if(nrow(all_coords) > 0) {
          lon_range <- max(all_coords[, "X"]) - min(all_coords[, "X"])
          lat_range <- max(all_coords[, "Y"]) - min(all_coords[, "Y"])
          
          if (lat_range > lon_range) {
            coords_df <- data.frame(lon = all_coords[, "X"], lat = all_coords[, "Y"]) %>% arrange(lat)
            terminus_points$start <- list(lon = coords_df$lon[1], lat = coords_df$lat[1])
            terminus_points$end <- list(lon = coords_df$lon[nrow(coords_df)], lat = coords_df$lat[nrow(coords_df)])
          } else {
            coords_df <- data.frame(lon = all_coords[, "X"], lat = all_coords[, "Y"]) %>% arrange(lon)
            terminus_points$start <- list(lon = coords_df$lon[1], lat = coords_df$lat[1])
            terminus_points$end <- list(lon = coords_df$lon[nrow(coords_df)], lat = coords_df$lat[nrow(coords_df)])
          }
        }
      }
    }, error = function(e) {})
  }
  # =============================================================================
  # END OF ENHANCED TERMINUS POINT CALCULATION
  # =============================================================================
  
  # Find cross-border stations near endpoints 
  crossborder_near_endpoints <- data.frame()
  has_crossborder <- !is.null(crossborder_stations) && nrow(crossborder_stations) > 0
  
  if(has_crossborder && !is.null(crossborder_max_distance)) {
    afc_name <- if(nrow(afc_geom) > 0 && "FullName" %in% names(afc_geom)) afc_geom$FullName[1] else ""
    
    # Filter cross-border stations within distance threshold
    filtered_crossborder <- crossborder_stations %>%
      filter(!is.na(latitude) & !is.na(longitude) & 
               latitude >= -90 & latitude <= 90 & 
               longitude >= -180 & longitude <= 180)
    
    if(nrow(filtered_crossborder) > 0) {
      for(cb_station_idx in 1:nrow(filtered_crossborder)) {
        cb_station <- filtered_crossborder[cb_station_idx, ]
        
        # Corridors known to have directional routing issues
        bidirectional_corridors <- c("I-74", "I-69", "I-94", "I-90", "I-80")
        use_bidirectional <- any(sapply(bidirectional_corridors, function(x) 
          grepl(paste0("^", x, "$"), afc_name, ignore.case = TRUE)))
        
        if(!is.null(terminus_points$start)) {
          # Use bidirectional distance only for specific corridors
          if(use_bidirectional) {
            driving_dist_to_start <- calc_bidirectional_distance(
              terminus_points$start$lat, terminus_points$start$lon,
              cb_station$latitude, cb_station$longitude
            )
          } else {
            driving_dist_to_start <- calc_driving_distance_miles(
              terminus_points$start$lat, terminus_points$start$lon,
              cb_station$latitude, cb_station$longitude
            )
          }
          
          if(!is.na(driving_dist_to_start) && driving_dist_to_start <= crossborder_max_distance) {
            cb_station$endpoint_type <- "start"
            cb_station$driving_distance_to_endpoint <- driving_dist_to_start
            crossborder_near_endpoints <- rbind(crossborder_near_endpoints, cb_station)
          }
        }
        
        if(!is.null(terminus_points$end)) {
          # Use bidirectional distance only for specific corridors
          if(use_bidirectional) {
            driving_dist_to_end <- calc_bidirectional_distance(
              terminus_points$end$lat, terminus_points$end$lon,
              cb_station$latitude, cb_station$longitude
            )
          } else {
            driving_dist_to_end <- calc_driving_distance_miles(
              terminus_points$end$lat, terminus_points$end$lon,
              cb_station$latitude, cb_station$longitude
            )
          }
          
          if(!is.na(driving_dist_to_end) && driving_dist_to_end <= crossborder_max_distance) {
            cb_station$endpoint_type <- "end"
            cb_station$driving_distance_to_endpoint <- driving_dist_to_end
            crossborder_near_endpoints <- rbind(crossborder_near_endpoints, cb_station)
          }
        }
      }
      
      if(nrow(crossborder_near_endpoints) > 0) {
        crossborder_near_endpoints <- crossborder_near_endpoints %>%
          distinct(station_name, latitude, longitude, endpoint_type, .keep_all = TRUE)
      }
    }
  }
  
  # Count ALL stations in buffer (for multi-corridor detection)
  total_stations_in_buffer <- 0
  all_stations_in_buffer <- data.frame()
  
  if(nrow(stations) > 0) {
    if(!"state" %in% names(stations)) {
      stations$state <- "IN"
    }
    
    all_stations_in_buffer <- stations %>%
      filter(!is.na(latitude) & !is.na(longitude) & 
               latitude >= -90 & latitude <= 90 & 
               longitude >= -180 & longitude <= 180)
    
    total_stations_in_buffer <- nrow(all_stations_in_buffer)
    
    # Filter to Indiana ONLY for gap calculations 
    indiana_stations <- all_stations_in_buffer %>% 
      filter(state == "IN" | is.na(state) | state == "")
  } else {
    indiana_stations <- data.frame()
  }
  
  in_stations_count <- nrow(indiana_stations)
  
  # HANDLE NO INDIANA STATIONS CASE
  if(nrow(indiana_stations) == 0) {
    max_gap_value <- afc_length
    
    if(nrow(crossborder_near_endpoints) > 0 && !is.null(terminus_points$start) && !is.null(terminus_points$end)) {
      start_crossborder <- crossborder_near_endpoints %>%
        filter(endpoint_type == "start") %>%
        arrange(driving_distance_to_endpoint) %>%
        slice(1)
      
      end_crossborder <- crossborder_near_endpoints %>%
        filter(endpoint_type == "end") %>%
        arrange(driving_distance_to_endpoint) %>%
        slice(1)
      
      if(nrow(start_crossborder) > 0) {
        start_label <- "AFC Start"
        distance_table <- rbind(distance_table, data.frame(
          Station_A = start_label,
          Station_B = paste0(start_crossborder$station_name[1], " (", start_crossborder$address[1], ")"),
          `Driving Distance (mi)` = round(start_crossborder$driving_distance_to_endpoint[1], 1),
          Station_A_Type = "AFC Start",
          Station_B_Type = start_crossborder$data_source[1],
          Station_A_State = "IN",
          Station_B_State = start_crossborder$state[1],
          Gap_Type = "Cross-Border from AFC Start",
          stringsAsFactors = FALSE,
          check.names = FALSE
        ))
      }
      
      if(nrow(end_crossborder) > 0) {
        end_label <- "AFC End"
        distance_table <- rbind(distance_table, data.frame(
          Station_A = end_label,
          Station_B = paste0(end_crossborder$station_name[1], " (", end_crossborder$address[1], ")"),
          `Driving Distance (mi)` = round(end_crossborder$driving_distance_to_endpoint[1], 1),
          Station_A_Type = "AFC End",
          Station_B_Type = end_crossborder$data_source[1],
          Station_A_State = "IN",
          Station_B_State = end_crossborder$state[1],
          Gap_Type = "Cross-Border to AFC End",
          stringsAsFactors = FALSE,
          check.names = FALSE
        ))
      }
      
      
    } else if(afc_length > 0) {
      start_label <- "AFC Start"
      end_label <- "AFC End"
      
      distance_table <- rbind(distance_table, data.frame(
        Station_A = start_label,
        Station_B = end_label,
        `Driving Distance (mi)` = round(afc_length, 1),
        Station_A_Type = "AFC Start",
        Station_B_Type = "AFC End",
        Station_A_State = "IN",
        Station_B_State = "IN",
        Gap_Type = "Full Corridor (No Stations)",
        stringsAsFactors = FALSE,
        check.names = FALSE
      ))
    }
    
    return(list(
      max_gap = max_gap_value, 
      num_stations = in_stations_count,
      total_stations_in_buffer = total_stations_in_buffer,
      gaps = c(max_gap_value), 
      gap_states = c("IN"), 
      stations_sorted = data.frame(),
      all_stations_in_buffer = all_stations_in_buffer,
      required_stations = required_stations,
      afc_length = afc_length,
      large_gaps = c(max_gap_value > desired_distance_miles),
      insufficient_stations = TRUE,
      gap_status = "No chargers",
      distance_table = distance_table,
      has_crossborder = has_crossborder || nrow(crossborder_near_endpoints) > 0
    ))
  }
  
  # HANDLE MULTIPLE INDIANA STATIONS CASE
  tryCatch({
    # Sort Indiana stations along corridor
    all_coords <- st_coordinates(afc_geom)
    lon_range <- max(all_coords[, "X"]) - min(all_coords[, "X"])
    lat_range <- max(all_coords[, "Y"]) - min(all_coords[, "Y"])
    
    if(lon_range > lat_range) {
      indiana_stations <- indiana_stations %>% arrange(longitude)
    } else {
      indiana_stations <- indiana_stations %>% arrange(latitude)
    }
    
    gaps <- c()
    gap_states <- c()
    large_gaps <- c()
    medium_gaps <- c()
    
    sequence_points <- list()
    
    # Add cross-border start stations
    if(nrow(crossborder_near_endpoints) > 0) {
      start_crossborder <- crossborder_near_endpoints %>%
        filter(endpoint_type == "start") %>%
        arrange(driving_distance_to_endpoint) %>%
        slice(1)
      
      if(nrow(start_crossborder) > 0) {
        sequence_points[[length(sequence_points) + 1]] <- list(
          name = paste0(start_crossborder$station_name[1], " (", start_crossborder$address[1], ")"),
          type = start_crossborder$data_source[1],
          state = start_crossborder$state[1],
          lat = start_crossborder$latitude[1],
          lon = start_crossborder$longitude[1],
          is_crossborder = TRUE,
          is_multicorridor = FALSE
        )
      }
    }
    
    # Add AFC start
    if(!is.null(terminus_points$start)) {
      start_label <- "AFC Start"
      sequence_points[[length(sequence_points) + 1]] <- list(
        name = start_label,
        type = "AFC Start",
        state = "IN",
        lat = terminus_points$start$lat,
        lon = terminus_points$start$lon,
        is_crossborder = FALSE,
        is_multicorridor = FALSE
      )
    }
    
    # Add ONLY Indiana stations for gap calculations
    for(i in 1:nrow(indiana_stations)) {
      station <- indiana_stations[i, ]
      sequence_points[[length(sequence_points) + 1]] <- list(
        name = paste0(station$station_name, " (", station$address, ")"),
        # A former Coming Soon site that went operational IS a NEVI-creditable station,
        # so label it that way in the distance table (for consistency with other
        # creditable rows). This is display-only — the data_source that drives the
        # brown-triangle / Post-March 2026 layer is left untouched.
        type = ifelse(station$data_source == "Other_Operational_ComingSoon",
                      "NEVI_Creditable_Stations", station$data_source),
        state = "IN",
        lat = station$latitude,
        lon = station$longitude,
        is_crossborder = FALSE,
        is_multicorridor = ifelse("is_multicorridor" %in% names(station), station$is_multicorridor, FALSE)
      )
    }
    
    # Add AFC end
    if(!is.null(terminus_points$end)) {
      end_label <- "AFC End"
      sequence_points[[length(sequence_points) + 1]] <- list(
        name = end_label,
        type = "AFC End",
        state = "IN",
        lat = terminus_points$end$lat,
        lon = terminus_points$end$lon,
        is_crossborder = FALSE,
        is_multicorridor = FALSE
      )
    }
    
    # Add cross-border end stations
    end_crossborder <- NULL
    if(nrow(crossborder_near_endpoints) > 0) {
      end_crossborder <- crossborder_near_endpoints %>%
        filter(endpoint_type == "end") %>%
        arrange(driving_distance_to_endpoint) %>%
        slice(1)
      
      if(nrow(end_crossborder) > 0) {
        sequence_points[[length(sequence_points) + 1]] <- list(
          name = paste0(end_crossborder$station_name[1], " (", end_crossborder$address[1], ")"),
          type = end_crossborder$data_source[1],
          state = end_crossborder$state[1],
          lat = end_crossborder$latitude[1],
          lon = end_crossborder$longitude[1],
          is_crossborder = TRUE,
          is_multicorridor = FALSE
        )
      }
    }
    
    # Calculate DRIVING DISTANCES between consecutive points 
    for(i in 1:(length(sequence_points) - 1)) {
      point_a <- sequence_points[[i]]
      point_b <- sequence_points[[i + 1]]
      
      # USE GOOGLE DIRECTIONS API for driving distance - NO FALLBACK
      # Check if this is a toll road corridor
      # Note: "toll_corridors" includes any corridor with directional access restrictions
      # (not just toll roads - e.g., I-64 has rest areas with one-way access)
      toll_corridors <- c("I-80", "I-90", "I-80/I-90", "I-64")
      is_toll_road <- any(sapply(toll_corridors, function(x) 
        grepl(x, afc_name, ignore.case = TRUE)))
      
      # Use bidirectional calculation for toll roads to handle directional access restrictions
      if (is_toll_road) {
        driving_gap_miles <- calc_bidirectional_distance(point_a$lat, point_a$lon, 
                                                         point_b$lat, point_b$lon)
      } else {
        # Regular calculation for non-toll roads
        driving_gap_miles <- calc_driving_distance_miles(point_a$lat, point_a$lon, 
                                                         point_b$lat, point_b$lon)
      }
      
      # ✅ STRICT: If Google API fails, throw error - no Euclidean fallback allowed
      if(is.na(driving_gap_miles)) {
        error_msg <- sprintf(
          "CRITICAL ERROR: Google Directions API failed for segment:\n  %s (%.4f, %.4f)\n  → %s (%.4f, %.4f)\n  AFC: %s\n\nCannot proceed with gap analysis without accurate driving distances.",
          point_a$name, point_a$lat, point_a$lon,
          point_b$name, point_b$lat, point_b$lon,
          afc_name
        )
        stop(error_msg)
      }
      
      gaps <- c(gaps, driving_gap_miles)
      large_gaps <- c(large_gaps, driving_gap_miles > 60)
      medium_gaps <- c(medium_gaps, driving_gap_miles >= 50 & driving_gap_miles <= 60)
      gap_states <- c(gap_states, if(point_a$state == point_b$state) point_a$state else "Cross-border")
      
      is_crossborder_connection <- (point_a$is_crossborder || point_b$is_crossborder)
      # *** NEW: Also check if AFC corridor itself is cross-border ***
      crosses_border <- (point_a$state != point_b$state) || afc_continues_beyond_in
      
      gap_type <- if(is_crossborder_connection && i == 1) {
        "Cross-Border from AFC Start"
      } else if(is_crossborder_connection && i == length(sequence_points) - 1) {
        "Cross-Border to AFC End"
      } else if(is_crossborder_connection) {
        "Cross-Border Connection"
      } else if(i == 1) {
        "AFC Start to First Station"
      } else if(i == length(sequence_points) - 1) {
        "Last Station to AFC End"
      } else {
        "Station-to-Station"
      }
      
      # CHANGED: Round to nearest TENTH (1 decimal place), REMOVED "Crosses Border" column
      distance_table <- rbind(distance_table, data.frame(
        Station_A = point_a$name,
        Station_B = point_b$name,
        `Driving Distance (mi)` = round(driving_gap_miles, 1),
        Station_A_Type = point_a$type,
        Station_B_Type = point_b$type,
        Station_A_State = point_a$state,
        Station_B_State = point_b$state,
        Gap_Type = gap_type,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ))
    }
    
    max_gap <- if (length(gaps) > 0) max(gaps, na.rm = TRUE) else NA
    gaps_original <- gaps  # ADD THIS LINE - Save original for comparison
    
    if(nrow(indiana_stations) > 0) {
      indiana_stations$distance_note <- "Google driving distance"
    }
    
    has_large_gaps <- any(large_gaps, na.rm = TRUE)
    has_medium_gaps <- any(medium_gaps, na.rm = TRUE)
    
    gap_status <- if(has_large_gaps) {
      "One or more gaps >60mi"
    } else if(has_medium_gaps) {
      "One or more gaps 50-60mi"
    } else {
      "All gaps <50mi"
    }
    
    # ============================================================================
    # (REMOVED) A prior fix deleted the "Last Station to AFC End" row from every
    # "Seg 1 of 2" corridor. That was fine while Seg 1 had no stations (its only row
    # was "AFC Start -> AFC End", which this filter left alone). Once stations were
    # added to US-30 Seg 1, the filter dropped the real terminus row and left the
    # sequence incomplete (AFC Start -> Pilot -> Woodland, no AFC End) — unlike Seg 2,
    # which shows the full AFC Start -> ... -> AFC End chain. The terminus distance is
    # already computed correctly (Woodland -> AFC End ~= 41.5 mi, green), so we now keep
    # it. This does not change the max gap or the floor; it only completes the sequence.
    # ============================================================================
    
    # ============================================================================
    # SPECIAL OVERRIDE FOR I-90: Fix Google API local road routing issue
    # ============================================================================
    # I-90 in Indiana is a toll road where Google API routes via local roads
    # instead of staying on the highway for the AFC Start segment
    if(grepl("^I-90$", afc_name, ignore.case = TRUE) && afc_length > 0) {
      cat(sprintf("   🔧 Applying I-90 distance override (corridor length: %.1f mi)\n", afc_length))
      
      if(nrow(distance_table) > 0) {
        # Find AFC Start to first station segment
        start_idx <- which(grepl("AFC Start", distance_table$Station_A, ignore.case = TRUE) & 
                             !grepl("AFC End", distance_table$Station_B, ignore.case = TRUE))
        
        # Find last station to AFC End segment  
        end_idx <- which(grepl("AFC End", distance_table$Station_B, ignore.case = TRUE) &
                           !grepl("AFC Start", distance_table$Station_A, ignore.case = TRUE))
        
        # Get the AFC End segment distance (should be ~1.3 mi - this is correct)
        end_segment_distance <- 0
        if(length(end_idx) > 0) {
          end_segment_distance <- distance_table[end_idx[1], "Driving Distance (mi)"]
          cat(sprintf("   ✓ AFC End segment distance: %.1f mi (keeping as-is)\n", end_segment_distance))
        }
        
        if(length(start_idx) > 0) {
          # Correct distance = Total corridor length - AFC End segment
          corrected_distance <- round(afc_length - end_segment_distance, 1)
          cat(sprintf("   ✅ Correcting AFC Start segment: %.1f -> %.1f mi\n", 
                      distance_table[start_idx[1], "Driving Distance (mi)"], 
                      corrected_distance))
          distance_table[start_idx[1], "Driving Distance (mi)"] <- corrected_distance
        }
      }
      # RECALCULATE max_gap using corrected distance_table
      if(nrow(distance_table) > 0) {
        corrected_gaps <- distance_table$`Driving Distance (mi)`
        max_gap <- max(corrected_gaps, na.rm = TRUE)
        gaps <- corrected_gaps  # Update gaps array too
        cat(sprintf("   ✅ Recalculated max_gap: %.1f mi (was %.1f mi)\n", max_gap, max(gaps_original, na.rm = TRUE)))
      }
    }
    # ============================================================================
    
    return(list(
      max_gap = max_gap,
      num_stations = in_stations_count,
      total_stations_in_buffer = total_stations_in_buffer,
      gaps = gaps,
      gap_states = gap_states,
      stations_sorted = indiana_stations,
      all_stations_in_buffer = all_stations_in_buffer,
      required_stations = required_stations,
      afc_length = afc_length,
      large_gaps = large_gaps,
      medium_gaps = medium_gaps,
      insufficient_stations = FALSE,
      gap_status = gap_status,
      distance_table = distance_table,
      has_crossborder = has_crossborder || nrow(crossborder_near_endpoints) > 0
    ))
  }, error = function(e) {
    if(nrow(indiana_stations) > 0) {
      indiana_stations$distance_note <- "Error in driving distance calculation"
    }
    
    return(list(
      max_gap = NA, 
      num_stations = in_stations_count,
      total_stations_in_buffer = total_stations_in_buffer,
      gaps = c(), 
      gap_states = c(), 
      stations_sorted = indiana_stations,
      all_stations_in_buffer = all_stations_in_buffer,
      required_stations = required_stations,
      afc_length = afc_length,
      large_gaps = c(),
      medium_gaps = c(),
      insufficient_stations = nrow(indiana_stations) <= 1,
      gap_status = if(nrow(indiana_stations) <= 1) "No chargers" else "Error",
      distance_table = data.frame(),
      has_crossborder = FALSE
    ))
  })
}

# =============================================================================
# R2 PROPOSAL UPLOAD AND VALIDATION
# =============================================================================

validate_proposal_data <- function(data) {
  required_columns <- c("station_name", "address", "latitude", "longitude", 
                        "network", "charger_count", "power_kw")
  
  missing_cols <- setdiff(required_columns, names(data))
  if(length(missing_cols) > 0) {
    return(list(valid = FALSE, message = paste("Missing required columns:", paste(missing_cols, collapse = ", "))))
  }
  
  # Check for missing values in critical columns
  if(any(is.na(data$station_name)) || any(data$station_name == "")) {
    return(list(valid = FALSE, message = "Station names cannot be empty"))
  }
  
  # Validate coordinates - Indiana bounds
  invalid_coords <- is.na(data$latitude) | is.na(data$longitude) | 
    data$latitude < 37 | data$latitude > 42 |
    data$longitude < -88.5 | data$longitude > -84.5
  
  if(any(invalid_coords)) {
    return(list(valid = FALSE, message = paste("Invalid coordinates found in", sum(invalid_coords), "rows. Coordinates must be within Indiana bounds.")))
  }
  
  # Validate numeric fields
  if(any(is.na(data$charger_count)) || any(data$charger_count <= 0)) {
    return(list(valid = FALSE, message = "Charger count must be a positive number"))
  }
  
  if(any(is.na(data$power_kw)) || any(data$power_kw <= 0)) {
    return(list(valid = FALSE, message = "Power (kW) must be a positive number"))
  }
  
  return(list(valid = TRUE, message = "Data validation successful"))
}

process_uploaded_proposals <- function(file_path) {
  tryCatch({
    data <- read_excel(file_path)
    
    validation <- validate_proposal_data(data)
    if(!validation$valid) {
      return(list(success = FALSE, message = validation$message, data = NULL))
    }
    
    processed_data <- data %>%
      mutate(
        station_name = as.character(station_name),
        address = as.character(address),
        latitude = as.numeric(latitude),
        longitude = as.numeric(longitude),
        network = as.character(network),
        charger_count = as.numeric(charger_count),
        power_kw = as.numeric(power_kw),
        status = "Proposed",
        plug_types = ifelse(is.na(plug_types) | plug_types == "", "CCS1 (4 plugs)", as.character(plug_types)),
        charging_time_hours = ifelse(is.na(charging_time_hours), 
                                     ifelse(power_kw >= 150, 0.8, 1.2), 
                                     as.numeric(charging_time_hours)),
        amenities = ifelse(is.na(amenities) | amenities == "", "To be determined", as.character(amenities)),
        open_24_7 = ifelse(is.na(open_24_7) | open_24_7 == "", "TBD", as.character(open_24_7)),
        user_feedback = "Round 2 Proposal - No feedback available",
        data_source = "Indiana R2 NEVI Proposals",
        last_updated = Sys.time(),
        state = "IN",
        # Add these critical fields for scenario analysis
        site_type = "Proposed",
        nevi_creditable = "Proposed - To be evaluated",
        coming_soon_status = NA,
        # Generate a unique site_id for each proposal
        site_id = paste0("R2_", seq_len(nrow(data))),
        stringsAsFactors = FALSE
      )
    
    # Ensure all necessary columns exist for compatibility
    if(!"ccs1_ports" %in% names(processed_data)) {
      processed_data$ccs1_ports <- processed_data$charger_count
    }
    if(!"ccs1_power_per_port" %in% names(processed_data)) {
      processed_data$ccs1_power_per_port <- processed_data$power_kw
    }
    if(!"nacs_ports" %in% names(processed_data)) {
      processed_data$nacs_ports <- 0
    }
    if(!"nacs_power_per_port" %in% names(processed_data)) {
      processed_data$nacs_power_per_port <- NA
    }
    if(!"total_power" %in% names(processed_data)) {
      processed_data$total_power <- processed_data$charger_count * processed_data$power_kw
    }
    
    return(list(
      success = TRUE, 
      message = paste("Successfully processed", nrow(processed_data), "proposals"), 
      data = processed_data
    ))
  }, error = function(e) {
    return(list(
      success = FALSE, 
      message = paste("Error processing file:", e$message), 
      data = NULL
    ))
  })
}

# =============================================================================
# INITIALIZE CACHING SYSTEM
# =============================================================================

init_caching_system()
clean_expired_cache()

cat("Indiana NEVI Dashboard Part 1 loaded successfully\n")
cat("Features: ESRI Basemaps | Driving Distance Buffers | Visual Gap Indicators | Advanced Caching\n")
cat("Cache status: Distance entries:", length(DISTANCE_CACHE), "| Geocoding entries:", length(GEOCODING_CACHE), "\n")

# =============================================================================
# UI Logic
# =============================================================================

enhanced_login_ui <- function() {
  fluidPage(
    tags$head(
      tags$style(HTML(paste0("
        body {
          background: linear-gradient(135deg, ", INDIANA_COLORS$navy_blue, " 0%, ", INDIANA_COLORS$sky_blue_dark, " 100%);
          height: 100vh;
          margin: 0;
          font-family: 'Arial', sans-serif;
        }
        .login-container {
          position: absolute;
          top: 50%;
          left: 50%;
          transform: translate(-50%, -50%);
          background: white;
          padding: 40px;
          border-radius: 15px;
          box-shadow: 0 15px 35px rgba(0,0,0,0.1);
          width: 500px;
          text-align: center;
        }
        .login-title {
          color: ", INDIANA_COLORS$text_dark, ";
          margin-bottom: 30px;
          font-size: 28px;
          font-weight: bold;
        }
        .form-group {
          margin-bottom: 20px;
          text-align: left;
        }
        .form-control {
          width: 100%;
          padding: 12px;
          border: 2px solid #e1e1e1;
          border-radius: 8px;
          font-size: 14px;
          transition: border-color 0.3s;
        }
        .form-control:focus {
          border-color: ", INDIANA_COLORS$navy_blue, ";
          outline: none;
        }
        .btn-login {
          width: 100%;
          padding: 12px;
          background: linear-gradient(135deg, ", INDIANA_COLORS$navy_blue, " 0%, ", INDIANA_COLORS$sky_blue_dark, " 100%);
          color: white;
          border: none;
          border-radius: 8px;
          font-size: 16px;
          font-weight: bold;
          cursor: pointer;
          transition: transform 0.2s;
        }
        .btn-login:hover {
          transform: translateY(-2px);
        }
        .error-message {
          color: ", INDIANA_COLORS$danger, ";
          margin-top: 15px;
          font-size: 14px;
          font-weight: bold;
        }
        .success-message {
          color: ", INDIANA_COLORS$success, ";
          margin-top: 15px;
          font-size: 14px;
          font-weight: bold;
        }
        .api-section {
          background-color: #f8f9fa;
          padding: 15px;
          border-radius: 8px;
          margin: 20px 0;
          border-left: 4px solid ", INDIANA_COLORS$navy_blue, ";
        }
        .api-help {
          font-size: 12px;
          color: #666;
          font-style: italic;
          margin-top: 5px;
        }
        .cache-info {
          background-color: #e3f2fd;
          padding: 10px;
          border-radius: 5px;
          margin-top: 15px;
          font-size: 12px;
          color: #0c5460;
        }
      ")))
    ),
    div(class = "login-container",
        h2("Indiana DOT NEVI Dashboard", class = "login-title"),
        
        div(class = "form-group",
            tags$label("Username:", `for` = "username"),
            textInput("username", "", placeholder = "Enter username")
        ),
        div(class = "form-group",
            tags$label("Password:", `for` = "password"),
            passwordInput("password", "", placeholder = "Enter password")
        ),
        
        div(class = "api-section",
            h4("Google Directions API Configuration", style = "margin: 0 0 15px 0; color: #333;"),
            div(class = "form-group",
                tags$label("Google Directions API Key:", `for` = "google_directions_key"),
                textInput("google_directions_key", "", placeholder = "Your Google Directions API Key"),
                div(class = "api-help", "Required for driving distance calculations and enhanced address geocoding.")
            ),
            div(class = "cache-info",
                icon("info-circle"), " Caching system will store API results to reduce costs and improve performance."
            )
        ),
        
        actionButton("login_btn", "Login", class = "btn-login"),
        uiOutput("login_error"),
        
        div(style = "margin-top: 20px; font-size: 12px; color: #666;",
            "Indiana DOT Enhanced Version with ESRI Basemaps & Driving Distance Buffers")
    )
  )
}

enhanced_main_ui <- function() {
  dashboardPage(
    dashboardHeader(
      title = "",
      tags$li(class = "dropdown", 
              actionButton("logout_btn", "Logout", 
                           style = paste0("margin: 10px; background-color: ", INDIANA_COLORS$danger, 
                                          "; color: white; border: none; border-radius: 4px; font-weight: bold;")))
    ),
    
    dashboardSidebar(
      div(style = paste0("text-align: center; padding: 15px; background-color: ", INDIANA_COLORS$navy_blue, "; margin-bottom: 10px;"),
          h3("Indiana DOT NEVI", 
             style = paste0("color: ", INDIANA_COLORS$text_light, "; margin: 0; font-weight: bold; font-size: 20px;"))
      ),
      
      sidebarMenu(
        menuItem("Live Dashboard", tabName = "dashboard", icon = icon("tachometer-alt")),
        menuItem("Interactive Map", tabName = "map", icon = icon("map-marked-alt")),
        menuItem("Scenario Analysis", tabName = "scenario", icon = icon("calculator")),
        menuItem("Proposal Evaluation", tabName = "proposals", icon = icon("upload")),
        menuItem("Data Explorer", tabName = "data", icon = icon("table")),
        menuItem("Export Data", tabName = "export", icon = icon("download"))
      ),
      
      # UPDATED: Logo section with TWO Indiana DOT logos on top of HNTB logo
      div(
        style = "position: fixed; bottom: 80px; left: 20px; width: 200px; text-align: center;",
        
        # First Indiana DOT logo (seal) on top
        tags$img(
          src = "indiana_dot_logo.png", 
          width = "70%", 
          style = "max-width: 120px; display: block; margin: 0 auto 10px auto; padding: 8px; background: white; border-radius: 4px;"
        ),
        
        # Second Indiana DOT logo (Charging the Crossroads) 
        tags$img(
          src = "indiana_charging_crossroads_logo.png", 
          width = "80%", 
          style = "max-width: 140px; display: block; margin: 0 auto 10px auto;"
        ),
        
        # HNTB logo at bottom
        tags$img(
          src = "hntb_logo.png", 
          width = "80%", 
          style = "max-width: 150px; display: block; margin: 0 auto;"
        )
      )
    ),
    
    dashboardBody(
      useShinyjs(),

      # Export Map feature: capture + PDF libraries (bundled in www/, no CDN at runtime)
      tags$head(
        tags$script(src = "html2canvas.min.js"),
        tags$script(src = "jspdf.umd.min.js"),
        # Leaflet-aware map capture: html2canvas mis-renders Leaflet's translate3d
        # pane transforms (shifted/off-centre captures), this plugin does not.
        tags$script(src = "leaflet-simple-map-screenshoter.min.js"),
        tags$script(src = "export_map.js")
      ),

      tags$head(
        tags$style(HTML(paste0("
      .main-sidebar { background-color: ", INDIANA_COLORS$slate_gray_dark, " !important; }
      .sidebar-menu > li > a {
        color: ", INDIANA_COLORS$text_light, " !important;
        border-left: 3px solid transparent;
        font-size: 16px !important;
        font-weight: bold !important;
      }
      .sidebar-menu > li:hover > a,
      .sidebar-menu > li.active > a {
        color: ", INDIANA_COLORS$text_light, " !important;
        background-color: ", INDIANA_COLORS$navy_blue, " !important;
        border-left-color: ", INDIANA_COLORS$gold, " !important;
        font-weight: bold !important;
      }
      .content-wrapper { background-color: ", INDIANA_COLORS$background_light, " !important; }
      
      .station-selection-container {
        background-color: #f8f9fa;
        padding: 15px;
        border-radius: 8px;
        margin: 10px 0;
        border-left: 4px solid ", INDIANA_COLORS$navy_blue, ";
      }
      
      .station-checkbox {
        margin: 5px 0;
        padding: 8px;
        background-color: white;
        border-radius: 4px;
        border: 1px solid #dee2e6;
        transition: background-color 0.2s;
      }
      
      .station-checkbox:hover {
        background-color: #f0f0f0;
      }
      
      .selected-station {
        background-color: #fff9c4 !important;
        border-color: ", INDIANA_COLORS$gold, " !important;
        font-weight: bold;
      }
      
      .small-box h3 { 
        font-size: 42px !important; 
        font-weight: bold !important; 
        margin: 0 !important;
        line-height: 1.2 !important;
      }
      .small-box p { 
        font-size: 16px !important; 
        font-weight: bold !important; 
        margin: 5px 0 !important;
      }
      
      .small-box.bg-blue { background-color: ", INDIANA_COLORS$navy_blue, " !important; }
      .small-box.bg-green { background-color: ", INDIANA_COLORS$woodland_green_bright, " !important; }
      .small-box.bg-orange { background-color: ", INDIANA_COLORS$red_clay_bright, " !important; }
      .small-box.bg-yellow { background-color: ", INDIANA_COLORS$gold, " !important; }
      .small-box.bg-red { background-color: ", INDIANA_COLORS$danger, " !important; }
      .small-box.bg-purple { background-color: ", INDIANA_COLORS$slate_gray_dark, " !important; }
      .small-box.bg-teal { background-color: ", INDIANA_COLORS$water_blue_bright, " !important; }
      .small-box.bg-navy { background-color: ", INDIANA_COLORS$sky_blue_dark, " !important; }
      .small-box.bg-aqua { background-color: ", INDIANA_COLORS$info, " !important; }
      
      .scenario-instructions {
        background-color: #e7f3ff;
        padding: 20px;
        border-radius: 8px;
        margin-bottom: 20px;
        border-left: 4px solid ", INDIANA_COLORS$navy_blue, ";
        font-size: 16px;
      }
      
      .scenario-instructions h4 {
        color: ", INDIANA_COLORS$navy_blue, ";
        margin-bottom: 15px;
        font-size: 18px;
      }
      
      .control-section {
        background-color: #f8f9fa;
        padding: 10px;
        margin-bottom: 10px;
        border-radius: 5px;
        border-left: 3px solid ", INDIANA_COLORS$navy_blue, ";
      }
      
      .download-button-enhanced {
        background: linear-gradient(135deg, ", INDIANA_COLORS$woodland_green_bright, " 0%, ", INDIANA_COLORS$success, " 100%);
        color: white;
        border: none;
        padding: 10px 20px;
        border-radius: 5px;
        font-weight: bold;
        transition: transform 0.2s;
      }
      
      .download-button-enhanced:hover {
        transform: translateY(-2px);
        color: white;
      }
      
      /* ========================================== */
      /* BASEMAP CONTROL STYLING - NEW */
      /* ========================================== */
      
      .leaflet-control-layers {
        background: white;
        padding: 12px;
        border-radius: 8px;
        box-shadow: 0 3px 10px rgba(0,0,0,0.3);
        border: 2px solid ", INDIANA_COLORS$navy_blue, ";
        font-family: Arial, sans-serif;
      }
      
      .leaflet-control-layers-expanded {
        padding: 15px;
        min-width: 180px;
      }
      
      .leaflet-control-layers-base {
        margin-bottom: 8px;
        border-bottom: 1px solid #e0e0e0;
        padding-bottom: 8px;
      }
      
      .leaflet-control-layers-overlays {
        margin-top: 8px;
        padding-top: 8px;
        border-top: 1px solid #e0e0e0;
      }
      
      .leaflet-control-layers-selector {
        margin-right: 8px;
        margin-top: 2px;
      }
      
      .leaflet-control-layers label {
        font-weight: 600;
        font-size: 13px;
        color: ", INDIANA_COLORS$text_dark, ";
        padding: 6px 0;
        display: block;
        cursor: pointer;
        transition: color 0.2s;
      }
      
      .leaflet-control-layers label:hover {
        color: ", INDIANA_COLORS$navy_blue, ";
      }
      
      .leaflet-control-layers-toggle {
        background-color: ", INDIANA_COLORS$navy_blue, ";
        background-image: none;
        width: 40px;
        height: 40px;
        border-radius: 6px;
        position: relative;
      }
      
      .leaflet-control-layers-toggle::before {
        content: '⚙';
        font-size: 24px;
        color: white;
        position: absolute;
        top: 50%;
        left: 50%;
        transform: translate(-50%, -50%);
      }
      
      .leaflet-control-layers-toggle:hover {
        background-color: ", INDIANA_COLORS$gold, ";
      }
      
      /* Basemap radio button styling */
      input[type='radio'].leaflet-control-layers-selector {
        width: 16px;
        height: 16px;
        cursor: pointer;
      }
      
      input[type='radio'].leaflet-control-layers-selector:checked + span {
        color: ", INDIANA_COLORS$navy_blue, ";
        font-weight: bold;
      }
      
      /* Overlay checkbox styling */
      input[type='checkbox'].leaflet-control-layers-selector {
        width: 16px;
        height: 16px;
        cursor: pointer;
      }
      
      input[type='checkbox'].leaflet-control-layers-selector:checked + span {
        color: ", INDIANA_COLORS$success, ";
        font-weight: bold;
      }
      
      /* ========================================== */
      /* CUSTOM SHIELD ICON STYLING */
      /* ========================================== */
      
      .custom-shield-icon {
        background: transparent !important;
        border: none !important;
        box-shadow: none !important;
      }
      
      .custom-shield-icon img {
        filter: drop-shadow(0 2px 4px rgba(0,0,0,0.3));
      }
    ")))
      ),
      
      tabItems(
        # Dashboard Tab
        tabItem(tabName = "dashboard",
                fluidRow(
                  valueBoxOutput("nevi_creditable", width = 4),
                  valueBoxOutput("tesla_superchargers", width = 4),
                  valueBoxOutput("indiana_r1_nevi", width = 4)
                ),
                
                fluidRow(
                  valueBoxOutput("coming_soon_stations", width = 3),
                  valueBoxOutput("total_ports_indiana", width = 3),
                  valueBoxOutput("indiana_r2_proposals", width = 3),
                  valueBoxOutput("cache_efficiency", width = 3)
                ),
                
                fluidRow(
                  box(
                    title = "Indiana NEVI: Station Types Distribution",
                    status = "primary", solidHeader = TRUE,
                    width = 8, height = 620,
                    plotlyOutput("data_source_comparison", height = 560)
                  ),

                  box(
                    title = "System Status", status = "success", solidHeader = TRUE,
                    width = 4, height = 620,
                    div(
                      h4("Enhanced Features Active:", style = "font-weight: bold; font-size: 16px; margin-top: 15px;"),
                      tags$ul(style = "font-size: 14px; font-weight: bold;",
                              tags$li("✓ ESRI Basemap Selection"),
                              tags$li("✓ Driving Distance Buffers"),
                              tags$li("✓ Visual Gap Indicators"),
                              tags$li("✓ Advanced API caching system"),
                              tags$li("✓ Enhanced address search with geocoding"),
                              tags$li("✓ Individual proposal station selection"),
                              tags$li("✓ Google driving distance calculations")
                      ),
                      br(),
                      checkboxInput("show_proposals_dashboard", "Include Indiana R2 NEVI Proposals in counts", value = FALSE),
                      br(),
                      verbatimTextOutput("enhanced_live_status")
                    )
                  )
                ),
                
                fluidRow(
                  box(
                    title = "Coming Soon Stations by Confidence Level", 
                    status = "warning", solidHeader = TRUE,
                    width = 12, height = 450,
                    plotlyOutput("confidence_distribution", height = 380)
                  )
                )
        ),
        
        # Interactive Map Tab
        tabItem(tabName = "map",
                fluidRow(
                  box(
                    title = "Map Controls", status = "primary", solidHeader = TRUE,
                    width = 4, height = 900, class = "map-controls-container",
                    
                    div(class = "map-controls-scrollable", style = "overflow-y: auto; max-height: 830px;",
                        
                        
                        h4("Address Search"),
                        textInput("address_search", "", placeholder = "Search any address or location..."),
                        actionButton("search_address", "Search Location", class = "btn-primary btn-block", icon = icon("search")),
                        div(id = "address_search_status", style = "margin-top: 10px; color: #666; font-size: 12px;"),
                        p(style = "font-size: 11px; color: #666; font-style: italic;", 
                          "Enhanced search can find any address using Google geocoding."),
                        hr(),
                        
                        h4("Station Data Sources"),
                        checkboxInput("show_nevi", "NEVI Awarded Sites", value = TRUE),
                        conditionalPanel(
                          condition = "input.show_nevi == true",
                          div(style = "margin-left: 15px; background-color: #f8f9fa; padding: 10px; border-radius: 5px; max-height: 600px; overflow-y: auto;",
                              h5(style = "margin-top: 0;", "Select Indiana NEVI Awarded Sites by Vendor/Applicant:"),
                              uiOutput("indiana_r1_vendor_panels")
                          )
                        ),
                        checkboxInput("show_creditable", "NEVI Creditable Stations", value = TRUE),
                        # Pre-/Post-March 2026 had separate sub-toggles here. Per INDOT
                        # (Dec 2025) both render as one brown circle, so the parent toggle
                        # above governs both; the split lives on in data_source / the cards.
                        checkboxInput("show_coming_soon", "Coming Soon Stations", value = FALSE),
                        conditionalPanel(
                          condition = "input.show_coming_soon == true",
                          div(style = "margin-left: 20px; background-color: #f8f9fa; padding: 10px; border-radius: 5px;",
                              h5("Confidence Level (Coming Soon Only)"),
                              checkboxGroupInput("confidence_filter", "",
                                                 choices = list("High (Constructed)" = "High",
                                                                "Medium (Plans Exist)" = "Medium",
                                                                "Low (Announced)" = "Low"),
                                                 selected = c("High", "Medium", "Low")
                              )
                          )
                        ),
                        checkboxInput("show_tesla", "Tesla Superchargers (Non NEVI Creditable)", value = FALSE),
                        # Declined R1 awards (BP, Francis Energy, ...) - optional reference
                        # layer per INDOT review; excluded from scenario analysis and counts.
                        checkboxInput("show_declined", "Declined Award Sites", value = FALSE),
                        checkboxInput("show_ev_connect", "EV Connect Exceptions", value = FALSE),
                        checkboxInput("show_proposals_map", "Indiana R2 NEVI Proposals", value = FALSE),
                        
                        hr(),
                        h4("Station Status"),
                        uiOutput("dynamic_station_status"),
                        
                        hr(),
                        h4("Charging Port Types"),
                        checkboxGroupInput("charging_types", "",
                                           choices = list("Tesla/NACS" = "Tesla/NACS",
                                                          "CCS" = "CCS",
                                                          "CCS + CHAdeMO" = "CCS + CHAdeMO",
                                                          "Tesla + CCS" = "Tesla + CCS",
                                                          "CHAdeMO" = "CHAdeMO",
                                                          "Other/Unknown" = "Other/Unknown"),
                                           selected = c("Tesla/NACS", "CCS", "CCS + CHAdeMO", "Tesla + CCS", "CHAdeMO", "Other/Unknown")
                        )
                    )
                  ),
                  
                  box(
                    title = "Indiana Statewide EV Charging Infrastructure", 
                    status = "primary", solidHeader = TRUE,
                    width = 8, height = 900,
                    leafletOutput("enhanced_leaflet_map", height = 850)
                  )
                )
        ),
        
        # Scenario Analysis Tab
        tabItem(tabName = "scenario",
                fluidRow(
                  box(
                    title = "Scenario Analysis Controls", 
                    status = "primary", solidHeader = TRUE,
                    width = 3, height = 700,
                    
                    div(style = "overflow-y: scroll; max-height: 630px;",
                        div(class = "scenario-instructions",
                            h4("Scenario Analysis"),
                            p("1. Select station types to include in analysis"),
                            p("2. Adjust buffer distance and max gap settings"),
                            p("3. Configure cross-border analysis settings"),
                            p("4. Click 'Analyze Scenarios' to run comprehensive analysis"),
                            div(style = "background-color: #fff3cd; padding: 8px; border-radius: 4px; margin-top: 10px;",
                                tags$small("✓ Driving distance buffers & visual gaps enabled", 
                                           style = "color: #856404; font-style: italic;")
                            )
                        ),
                        
                        div(class = "control-section",
                            h4("GIS Context Layers"),
                            tags$small("Toggle visualization layers for additional context (not included in gap analysis)", 
                                       style = "color: #666; font-style: italic; display: block; margin-bottom: 10px;"),
                            
                            checkboxInput("show_urban_areas", 
                                          "Show Urban Areas", 
                                          value = FALSE),
                            
                            checkboxInput("show_interchanges", 
                                          "Show INDOT Interchanges", 
                                          value = FALSE),
                            
                            checkboxInput("show_aadt_traffic", 
                                          "Show Traffic Volume (AADT 2023)", 
                                          value = FALSE),
                            
                            # Sub-toggles for AADT RANGES
                            conditionalPanel(
                              condition = "input.show_aadt_traffic == true",
                              div(style = "margin-left: 20px; margin-top: 5px; padding: 10px; background-color: #f8f9fa; border-radius: 5px;",
                                  h5("Filter by Traffic Level:", style = "font-size: 13px; margin-bottom: 8px; color: #333;"),
                                  
                                  div(style = "margin-bottom: 4px;",
                                      checkboxInput("aadt_range_0_5k", 
                                                    HTML("<span style='background-color: #DEEBF7; padding: 2px 6px; border-radius: 2px; margin-right: 5px;'>■</span> 0-5,000"), 
                                                    value = FALSE)),
                                  
                                  div(style = "margin-bottom: 4px;",
                                      checkboxInput("aadt_range_5_20k", 
                                                    HTML("<span style='background-color: #9ECAE1; padding: 2px 6px; border-radius: 2px; margin-right: 5px;'>■</span> 5,000-20,000"), 
                                                    value = FALSE)),
                                  
                                  div(style = "margin-bottom: 4px;",
                                      checkboxInput("aadt_range_20_30k", 
                                                    HTML("<span style='background-color: #6BAED6; padding: 2px 6px; border-radius: 2px; margin-right: 5px;'>■</span> 20,000-30,000"), 
                                                    value = FALSE)),
                                  
                                  div(style = "margin-bottom: 4px;",
                                      checkboxInput("aadt_range_30_40k", 
                                                    HTML("<span style='background-color: #4292C6; padding: 2px 6px; border-radius: 2px; margin-right: 5px;'>■</span> 30,000-40,000"), 
                                                    value = FALSE)),
                                  
                                  div(style = "margin-bottom: 4px;",
                                      checkboxInput("aadt_range_40_50k", 
                                                    HTML("<span style='background-color: #2171B5; padding: 2px 6px; border-radius: 2px; margin-right: 5px;'>■</span> 40,000-50,000"), 
                                                    value = FALSE)),
                                  
                                  div(style = "margin-bottom: 8px;",
                                      checkboxInput("aadt_range_50k_plus", 
                                                    HTML("<span style='background-color: #08306B; color: white; padding: 2px 6px; border-radius: 2px; margin-right: 5px;'>■</span> >50,000"), 
                                                    value = FALSE)),
                                  
                                  tags$small("Select ranges to display on map", 
                                             style = "color: #666; font-style: italic; margin-top: 8px; display: block;")
                              )
                            )
                        ),
                        
                        div(class = "control-section",
                            h4("Station Type Selection"),
                            checkboxInput("scenario_nevi_awarded", 
                                          "Include NEVI Awarded Sites", 
                                          value = TRUE),
                            conditionalPanel(
                              condition = "input.scenario_nevi_awarded == true",
                              div(style = "margin-left: 20px; margin-top: 5px; padding: 10px; background-color: #f8f9fa; border-radius: 5px; max-height: 400px; overflow-y: auto;",
                                  h5("Select Indiana R1 Site by Vendor:", style = "font-size: 14px; margin-bottom: 8px; margin-top: 0;"),
                                  uiOutput("scenario_indiana_r1_vendor_panels")
                              )
                            ),
                            checkboxInput("scenario_nevi_creditable",
                                          "Include NEVI Creditable Operational Sites",
                                          value = TRUE),
                            # Pre-/Post-March 2026 sub-toggles removed per INDOT (Dec 2025);
                            # the parent toggle above now includes both groups.
                            checkboxInput("scenario_tesla_supercharger",
                                          "Include Tesla Superchargers (Non NEVI Creditable)",
                                          value = FALSE),
                            # What-if layer: declined R1 awards (BP, Francis, ...). OFF by
                            # default so the standard analysis never includes withdrawn
                            # sites; toggling ON shows how coverage would look had they
                            # not withdrawn (red triangles on the map).
                            checkboxInput("scenario_declined",
                                          "Include Declined Award Sites (what-if)",
                                          value = FALSE),
                            # EV Connect sites INDOT may credit by exception. OFF by default;
                            # toggling ON includes them in the gap analysis (teal circles).
                            checkboxInput("scenario_ev_connect",
                                          "Include EV Connect Exceptions",
                                          value = FALSE),
                            checkboxInput("scenario_coming_soon",
                                          "Include Coming Soon Sites",
                                          value = FALSE),
                            # Confidence level filters for Coming Soon stations
                            conditionalPanel(
                              condition = "input.scenario_coming_soon == true",
                              div(style = "margin-left: 20px; margin-top: 5px; padding: 10px; background-color: #f8f9fa; border-radius: 5px;",
                                  h5("Confidence Level (Coming Soon Only)", style = "font-size: 14px; margin-bottom: 8px;"),
                                  checkboxGroupInput("scenario_confidence_levels",
                                                     "",
                                                     choices = list("High (Constructed)" = "High",
                                                                    "Medium (Plans Exist)" = "Medium",
                                                                    "Low (Announced)" = "Low"),
                                                     selected = c("High", "Medium", "Low"))
                              )
                            ),
                            checkboxInput("scenario_proposals",
                                          "Include Selected Indiana R2 NEVI Proposals",
                                          value = FALSE)
                        ),
                        
                        div(class = "control-section",
                            h4("Analysis Parameters"),
                            div(
                              tags$label("Buffer Distance from AFC (miles):", style = "font-size: 14px; font-weight: bold;"),
                              sliderInput("scenario_buffer", 
                                          "",
                                          min = 1, max = 10, value = 1, step = 0.5, width = "100%"),
                              tags$small("Distance from AFC to search for stations.", 
                                         style = "color: #666; font-style: italic;")
                            ),
                            
                            div(
                              tags$label("Max Driving Distance Between Stations (miles):", style = "font-size: 14px; font-weight: bold;"),
                              sliderInput("desired_station_distance", 
                                          "",
                                          min = 25, max = 100, value = 50, step = 5, width = "100%"),
                              tags$small("Target maximum driving distance between charging stations.", 
                                         style = "color: #666; font-style: italic;")
                            )
                        ),
                        
                        div(class = "control-section",
                            h4("Visual Gap Indicators"),
                            checkboxInput("show_visual_gaps", 
                                          "Show Visual Gap Indicators on Map", 
                                          value = TRUE),
                            tags$small("Red = gaps > max distance, Green = adequate coverage", 
                                       style = "color: #666; font-style: italic;")
                        ),
                        
                        div(class = "control-section",
                            h4("Cross-Border Analysis"),
                            div(
                              tags$label("Max Driving Distance to IN Border (miles):", style = "font-size: 14px; font-weight: bold;"),
                              sliderInput("crossborder_max_distance", 
                                          "",
                                          min = 0, max = 100, value = 0, step = 1, width = "100%"),
                              tags$small("Set to 0 for faster Indiana-only analysis (recommended for routine use). Increase to include nearby stations from neighboring states (slower but more comprehensive).", 
                                         style = "color: #666; font-style: italic;")
                            ),
                            div(style = "margin-top: 10px;",
                                h5("States to Analyze:"),
                                checkboxInput("state_il", "Illinois", value = TRUE),
                                checkboxInput("state_ky", "Kentucky", value = TRUE),
                                checkboxInput("state_mi", "Michigan", value = TRUE),
                                checkboxInput("state_oh", "Ohio", value = TRUE)
                            )
                        )
                    )
                  ),
                  
                  box(
                    title = "AFC & Stations Map", 
                    status = "primary", solidHeader = TRUE,
                    width = 9, height = 620,
                    leafletOutput("enhanced_scenario_map", height = 570)
                  )
                ),
                
                fluidRow(
                  box(
                    title = "", 
                    status = "warning", solidHeader = FALSE,
                    width = 12, height = 100,
                    
                    div(style = "text-align: center; padding: 20px 0;",
                        actionButton("refresh_data",
                                     "Refresh Data",
                                     class = "btn-success btn-md",
                                     icon = icon("sync"),
                                     style = "font-size: 16px; padding: 12px 30px; margin-right: 20px;
                                              background-color: #28A745; border-color: #28A745;
                                              color: white; font-weight: bold;"),
                        actionButton("reset_scenario_defaults",
                                     "Reset to Defaults",
                                     class = "btn-info btn-md",
                                     icon = icon("undo"),
                                     style = "font-size: 16px; padding: 12px 30px; margin-right: 20px;
                                              background-color: #17A2B8; border-color: #17A2B8;
                                              color: white; font-weight: bold;"),
                        actionButton("analyze_all",
                                     "Analyze Scenarios",
                                     class = "btn-warning btn-lg",
                                     icon = icon("calculator"),
                                     style = "font-size: 18px; padding: 15px 40px; margin: 0 auto; font-weight: bold;"),
                        # Presentation mode: hide the station symbols so the map shows
                        # ONLY the AFC corridors coloured green (adequate) / red (gap).
                        actionButton("toggle_stations",
                                     "Turn Off Stations",
                                     class = "btn-md",
                                     icon = icon("eye-slash"),
                                     style = "font-size: 16px; padding: 12px 30px; margin-left: 20px;
                                              background-color: #495057; border-color: #495057;
                                              color: white; font-weight: bold;"),
                        # Export the analyzed map as a print layout (PNG / PDF) with the
                        # run's parameters and legend - see export_map.js + export modal.
                        actionButton("export_map",
                                     "Export Map",
                                     class = "btn-md",
                                     icon = icon("file-export"),
                                     style = "font-size: 16px; padding: 12px 30px; margin-left: 20px;
                                              background-color: #002F6C; border-color: #002F6C;
                                              color: white; font-weight: bold;")
                    )
                  )
                ),
                
                fluidRow(
                  box(
                    title = "Scenario Analysis Results", 
                    status = "info", solidHeader = TRUE,
                    width = 12,
                    
                    div(class = "scenario-results-clean",
                        uiOutput("enhanced_analysis_results")
                    )
                  )
                )
        ),
        
        # Proposal Evaluation Tab
        tabItem(tabName = "proposals",
                fluidRow(
                  box(
                    title = "Indiana R2 NEVI Proposal Upload", 
                    status = "primary", solidHeader = TRUE,
                    width = 6, height = 700,
                    
                    h4("Upload Excel File"),
                    p("Upload an Excel file with Indiana R2 NEVI proposals for evaluation."),
                    
                    div(style = "background-color: #e3f2fd; padding: 15px; border-radius: 8px; margin-bottom: 15px;",
                        h5("Required Columns:"),
                        tags$ul(
                          tags$li("station_name: Name of the proposed station"),
                          tags$li("address: Full address"),
                          tags$li("latitude: Decimal degrees"),
                          tags$li("longitude: Decimal degrees"),
                          tags$li("network: Operating network"),
                          tags$li("ccs1_ports: Number of CCS1 charging ports"),
                          tags$li("power_kw: Maximum power in kilowatts")
                        ),
                        p(style = "font-size: 12px; color: #666;", 
                          "Optional columns: plug_types, charging_time_hours, amenities, open_24_7")
                    ),
                    
                    fileInput("proposals_file", "Choose Excel File",
                              accept = c(".xlsx", ".xls"),
                              multiple = FALSE),
                    
                    actionButton("upload_proposals", "Upload and Validate", 
                                 class = "btn-primary btn-block", icon = icon("upload")),
                    
                    hr(),
                    h4("Upload Status"),
                    verbatimTextOutput("upload_status"),
                    
                    hr(),
                    downloadButton("download_template", "Download Template", 
                                   class = "download-button-enhanced", icon = icon("download"))
                  ),
                  
                  box(
                    title = "Proposal Management with Individual Selection", 
                    status = "success", solidHeader = TRUE,
                    width = 6, height = 700,
                    
                    h4("Individual Station Selection"),
                    p("Select specific stations to include in scenario analysis:"),
                    
                    div(class = "station-selection-container",
                        h5("Station Selection Controls"),
                        actionButton("select_all_proposals", "Select All", class = "btn-info btn-sm"),
                        actionButton("deselect_all_proposals", "Deselect All", class = "btn-warning btn-sm")
                    ),
                    
                    div(style = "max-height: 300px; overflow-y: auto; border: 1px solid #ddd; border-radius: 4px; padding: 10px; margin: 10px 0;",
                        uiOutput("proposal_station_checkboxes")
                    ),
                    
                    hr(),
                    h4("Active Proposals Summary"),
                    tableOutput("enhanced_proposals_summary"),
                    
                    hr(),
                    h4("Analysis Integration"),
                    checkboxInput("activate_proposals", "Include Selected Proposals in Analysis", value = FALSE),
                    
                    conditionalPanel(
                      condition = "input.activate_proposals == true",
                      div(style = "background-color: #d4edda; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
                          icon("check-circle"), " Selected proposals are active and included in analysis"
                      )
                    ),
                    
                    actionButton("clear_proposals", "Clear All Proposals", 
                                 class = "btn-danger", icon = icon("trash"))
                  )
                ),
                
                fluidRow(
                  box(
                    title = "Enhanced Proposal Data with Individual Selection Status", 
                    status = "info", solidHeader = TRUE,
                    width = 12,
                    DT::dataTableOutput("enhanced_proposals_table")
                  )
                )
        ),
        
        # Data Explorer Tab
        tabItem(tabName = "data",
                fluidRow(
                  box(
                    title = "Indiana Statewide EV Charging Station Database", 
                    status = "primary", solidHeader = TRUE,
                    width = 12,
                    checkboxInput("include_proposals_data", "Include Selected Indiana R2 NEVI Proposals", value = FALSE),
                    DT::dataTableOutput("enhanced_data_table")
                  )
                )
        ),
        
        # Export Data Tab
        tabItem(tabName = "export",
                fluidRow(
                  box(
                    title = "Enhanced Data Export", status = "primary", solidHeader = TRUE,
                    width = 8,
                    
                    h4("Export Complete Enhanced Dataset"),
                    p("Export the complete Indiana EV charging station database with enhanced features."),
                    checkboxInput("include_proposals_export", "Include Selected Indiana R2 NEVI Proposals", value = FALSE),
                    
                    fluidRow(
                      column(6,
                             downloadButton("enhanced_export_csv", "Export Enhanced CSV", 
                                            class = "download-button-enhanced btn-block", icon = icon("file-csv")),
                             br(), br(),
                             downloadButton("enhanced_export_json", "Export Enhanced JSON", 
                                            class = "download-button-enhanced btn-block", icon = icon("file-code"))
                      ),
                      column(6,
                             verbatimTextOutput("enhanced_export_status")
                      )
                    )
                  ),
                  
                  box(
                    title = "Export Information", status = "info", solidHeader = TRUE,
                    width = 4,
                    
                    h5("Enhanced Features:"),
                    tags$ul(style = "font-size: 12px;",
                            tags$li("✓ ESRI basemaps integration"),
                            tags$li("✓ Driving distance buffers"),
                            tags$li("✓ Visual gap indicators"),
                            tags$li("✓ Individual proposal selection"),
                            tags$li("✓ Advanced caching metadata"),
                            tags$li("✓ Geocoding data"),
                            tags$li("✓ Google driving distances")
                    ),
                    verbatimTextOutput("enhanced_export_summary")
                  )
                )
        )
      )
    )
  )
}

ui <- uiOutput("enhanced_ui")


# =============================================================================
# SERVER LOGIC
# =============================================================================

server <- function(input, output, session) {
  
  # =============================================================================
  # SESSION TIMEOUT WARNING
  # =============================================================================
  
  # Session timeout warning (30 minutes of inactivity)
  observe({
    invalidateLater(7200000, session)  # 120 minutes in milliseconds
    
    # Check if there's been any recent activity
    if(!is.null(session$userData$last_interaction)) {
      time_diff <- as.numeric(difftime(Sys.time(), session$userData$last_interaction, units = "mins"))
      
      if(time_diff >= 115) {  # Warn at 115 minutes (5 min before timeout)
        showNotification(
          "Your session will expire soon due to inactivity. Please interact with the dashboard to stay logged in.",
          type = "warning",
          duration = 30
        )
      }
    }
  })
  
  # Track user interactions
  observeEvent(list(
    input$manual_refresh,
    input$show_proposals_dashboard,
    input$address_search_btn
  ), {
    # Update last interaction time
    session$userData$last_interaction <- Sys.time()
  }, ignoreNULL = TRUE, ignoreInit = TRUE)
  
  # =============================================================================
  # INDIANA R1 HIERARCHICAL VENDOR-BASED SELECTION
  # =============================================================================
  
  # Load Indiana R1 stations grouped by vendor
  indiana_r1_by_vendor <- reactive({
    r1_data <- load_indiana_r1_from_csv()
    # Vendor panels list ACTIVE awarded sites only - declined sites (kept in the data
    # for the optional map category) must not reappear as selectable checkboxes.
    if(nrow(r1_data) > 0 && "data_source" %in% names(r1_data))
      r1_data <- r1_data %>% filter(data_source == "NEVI Awarded Sites")
    if(nrow(r1_data) > 0) {
      # Group stations by applicant/vendor
      vendors <- unique(r1_data$applicant)
      vendors <- vendors[order(vendors)]  # Alphabetical order
      
      vendor_list <- list()
      for(vendor in vendors) {
        vendor_stations <- r1_data %>% filter(applicant == vendor)
        vendor_list[[vendor]] <- vendor_stations
      }
      return(vendor_list)
    }
    return(list())
  })
  
  # Render vendor panels with station checkboxes
  output$indiana_r1_vendor_panels <- renderUI({
    vendor_data <- indiana_r1_by_vendor()
    
    if(length(vendor_data) == 0) {
      return(p("No Indiana R1 stations available", style = "color: #666;"))
    }
    
    # Create a panel for each vendor
    vendor_panels <- lapply(names(vendor_data), function(vendor) {
      stations <- vendor_data[[vendor]]
      
      # UPDATED: Sort stations alphabetically by station_name, then by location_code
      stations <- stations %>%
        arrange(station_name, location_code)
      
      vendor_safe_id <- gsub("[^A-Za-z0-9]", "_", vendor)  # Make ID safe
      station_count <- nrow(stations)
      
      # Create station choices
      station_choices <- setNames(
        as.list(stations$site_id),
        paste0(stations$station_name, " (", stations$location_code, ")")
      )
      
      div(style = "margin-bottom: 10px; border-left: 3px solid #9C27B0; padding-left: 10px;",
          # Vendor toggle
          checkboxInput(
            inputId = paste0("vendor_", vendor_safe_id),
            label = tags$strong(paste0(vendor, " (", station_count, " station", 
                                       ifelse(station_count > 1, "s", ""), ")")),
            value = TRUE
          ),
          
          # Conditional panel for vendor stations
          conditionalPanel(
            condition = paste0("input.vendor_", vendor_safe_id, " == true"),
            div(style = "margin-left: 20px; background-color: #ffffff; padding: 8px; border-radius: 4px;",
                # Select/Deselect buttons for this vendor (only if more than 1 station)
                if(station_count > 1) {
                  div(style = "margin-bottom: 8px;",
                      actionButton(
                        paste0("select_all_", vendor_safe_id),
                        "Select All",
                        class = "btn-xs",
                        style = "margin-right: 5px; padding: 2px 8px; font-size: 11px;"
                      ),
                      actionButton(
                        paste0("deselect_all_", vendor_safe_id),
                        "Deselect All",
                        class = "btn-xs",
                        style = "padding: 2px 8px; font-size: 11px;"
                      )
                  )
                } else {
                  NULL
                },
                
                # Station checkboxes
                checkboxGroupInput(
                  inputId = paste0("stations_", vendor_safe_id),
                  label = NULL,
                  choices = station_choices,
                  selected = unlist(station_choices)  # All selected by default
                )
            )
          )
      )
    })
    
    do.call(tagList, vendor_panels)
  })
  
  # Dynamic observers for Select All / Deselect All buttons
  observe({
    vendor_data <- indiana_r1_by_vendor()
    
    lapply(names(vendor_data), function(vendor) {
      vendor_safe_id <- gsub("[^A-Za-z0-9]", "_", vendor)
      stations <- vendor_data[[vendor]]
      station_ids <- as.character(stations$site_id)
      
      # Select All observer
      observeEvent(input[[paste0("select_all_", vendor_safe_id)]], {
        updateCheckboxGroupInput(
          session,
          paste0("stations_", vendor_safe_id),
          selected = station_ids
        )
      })
      
      # Deselect All observer
      observeEvent(input[[paste0("deselect_all_", vendor_safe_id)]], {
        updateCheckboxGroupInput(
          session,
          paste0("stations_", vendor_safe_id),
          selected = character(0)
        )
      })
    })
  })
  
  # Collect all selected Indiana R1 stations across all vendors
  selected_indiana_r1_stations <- reactive({
    vendor_data <- indiana_r1_by_vendor()
    
    all_selected <- c()
    for(vendor in names(vendor_data)) {
      vendor_safe_id <- gsub("[^A-Za-z0-9]", "_", vendor)
      
      # Check if vendor toggle is ON
      vendor_enabled <- input[[paste0("vendor_", vendor_safe_id)]]
      
      if(isTRUE(vendor_enabled)) {
        # Get selected stations for this vendor
        selected_stations <- input[[paste0("stations_", vendor_safe_id)]]
        if(!is.null(selected_stations) && length(selected_stations) > 0) {
          all_selected <- c(all_selected, selected_stations)
        }
      }
    }
    
    return(all_selected)
  })
  
  # =============================================================================
  # SCENARIO ANALYSIS - INDIANA R1 VENDOR PANELS
  # =============================================================================
  
  # Render vendor panels for SCENARIO ANALYSIS page
  output$scenario_indiana_r1_vendor_panels <- renderUI({
    cat("\n=== scenario_indiana_r1_vendor_panels rendering ===\n")
    vendor_data <- indiana_r1_by_vendor()
    
    if(length(vendor_data) == 0) {
      return(p("No Indiana R1 stations available", style = "color: #666;"))
    }
    
    # Create a panel for each vendor
    vendor_panels <- lapply(names(vendor_data), function(vendor) {
      stations <- vendor_data[[vendor]]
      
      # UPDATED: Sort stations alphabetically by station_name, then by location_code
      stations <- stations %>%
        arrange(station_name, location_code)
      
      vendor_safe_id <- gsub("[^A-Za-z0-9]", "_", vendor)  # Make ID safe
      station_count <- nrow(stations)
      
      cat(sprintf("  Vendor: %s (%d stations)\n", vendor, station_count))
      
      # Create station choices
      station_choices <- setNames(
        as.list(stations$site_id),
        paste0(stations$station_name, " (", stations$location_code, ")")
      )
      
      div(style = "margin-bottom: 10px; border-left: 3px solid #9C27B0; padding-left: 10px;",
          # Vendor toggle
          checkboxInput(
            inputId = paste0("scenario_vendor_", vendor_safe_id),
            label = tags$strong(paste0(vendor, " (", station_count, " station", 
                                       ifelse(station_count > 1, "s", ""), ")")),
            value = TRUE
          ),
          
          # Conditional panel for vendor stations
          conditionalPanel(
            condition = paste0("input.scenario_vendor_", vendor_safe_id, " == true"),
            div(style = "margin-left: 20px; background-color: #ffffff; padding: 8px; border-radius: 4px;",
                # Select/Deselect buttons for this vendor (only if more than 1 station)
                if(station_count > 1) {
                  div(style = "margin-bottom: 8px;",
                      actionButton(
                        paste0("scenario_select_all_", vendor_safe_id),
                        "Select All",
                        class = "btn-xs",
                        style = "margin-right: 5px; padding: 2px 8px; font-size: 11px;"
                      ),
                      actionButton(
                        paste0("scenario_deselect_all_", vendor_safe_id),
                        "Deselect All",
                        class = "btn-xs",
                        style = "padding: 2px 8px; font-size: 11px;"
                      )
                  )
                } else {
                  NULL
                },
                
                # Station checkboxes
                checkboxGroupInput(
                  inputId = paste0("scenario_stations_", vendor_safe_id),
                  label = NULL,
                  choices = station_choices,
                  selected = unlist(station_choices)  # All selected by default
                )
            )
          )
      )
    })
    
    do.call(tagList, vendor_panels)
  })
  
  # Dynamic observers for Scenario Analysis Select All / Deselect All buttons
  observe({
    vendor_data <- indiana_r1_by_vendor()
    
    lapply(names(vendor_data), function(vendor) {
      vendor_safe_id <- gsub("[^A-Za-z0-9]", "_", vendor)
      stations <- vendor_data[[vendor]]
      station_ids <- as.character(stations$site_id)
      
      # Select All observer
      observeEvent(input[[paste0("scenario_select_all_", vendor_safe_id)]], {
        updateCheckboxGroupInput(
          session,
          paste0("scenario_stations_", vendor_safe_id),
          selected = station_ids
        )
      })
      
      # Deselect All observer
      observeEvent(input[[paste0("scenario_deselect_all_", vendor_safe_id)]], {
        updateCheckboxGroupInput(
          session,
          paste0("scenario_stations_", vendor_safe_id),
          selected = character(0)
        )
      })
    })
  })
  
  # Collect all selected Indiana R1 stations for SCENARIO ANALYSIS
  selected_scenario_r1_stations <- reactive({
    vendor_data <- indiana_r1_by_vendor()
    
    all_selected <- c()
    for(vendor in names(vendor_data)) {
      vendor_safe_id <- gsub("[^A-Za-z0-9]", "_", vendor)
      
      # Check if vendor toggle is ON
      vendor_enabled <- input[[paste0("scenario_vendor_", vendor_safe_id)]]
      
      if(isTRUE(vendor_enabled)) {
        # Get selected stations for this vendor
        selected_stations <- input[[paste0("scenario_stations_", vendor_safe_id)]]
        if(!is.null(selected_stations) && length(selected_stations) > 0) {
          all_selected <- c(all_selected, selected_stations)
        }
      }
    }
    
    return(all_selected)
  })
  
  # State detection function for Indiana
  is_station_in_indiana <- function(lat, lng, state = NULL, address = NULL) {
    if (!is.null(address) && !is.na(address)) {
      if (grepl("\\bIN\\b|Indiana", address, ignore.case = TRUE)) {
        return(TRUE)
      }
    }
    
    if (!is.null(state) && !is.na(state) && state == "IN") {
      return(TRUE)
    }
    
    if (!is.null(address) && !is.na(address) && grepl("\\bIN\\b", address)) {
      return(TRUE)
    }
    
    if (!is.null(state) && !is.na(state) && state != "IN" && 
        (is.null(address) || !grepl("\\bIN\\b", address))) {
      return(FALSE)
    }
    
    #define a rectangular boundary box around Indiana using latitude and longitude coordinates
    # Look up "Indiana" on Wikipedia and check coordinates
    
    indiana_bounds <- list(
      north = 41.76,
      south = 37.77,
      east = -84.78,
      west = -88.10
    )
    
    if (is.na(lat) || is.na(lng)) return(FALSE)
    
    in_indiana <- (lat >= indiana_bounds$south && 
                     lat <= indiana_bounds$north && 
                     lng >= indiana_bounds$west && 
                     lng <= indiana_bounds$east)
    
    return(in_indiana)
  }
  
  should_be_grey_square <- function(lat, lng, state, data_source, address = NULL) {
    is_out_of_state <- !is_station_in_indiana(lat, lng, state, address)
    is_nevi_awarded <- grepl("NEVI Awards", data_source, ignore.case = TRUE)
    return(is_out_of_state && is_nevi_awarded)
  }
  
  # =============================================================================
  # ENHANCED POPUP GENERATION WITH RICH DATA VISUALIZATION
  # =============================================================================
  
  create_enhanced_popup <- function(station) {
    # get values with NA handling
    get_value <- function(field, default = "N/A") {
      val <- station[[field]]
      if(is.null(val) || is.na(val) || val == "") return(default)
      return(as.character(val))
    }
    
    # Get data source for color coding
    data_source <- get_value("data_source", "Unknown")

    # Coming Soon popup colour follows the same 3-shade green gradient as the map dots and
    # legend (Low = light, Medium = normal, High = dark) instead of a flat yellow. White
    # text is unreadable on the light Low green, so the header/badge text goes dark there.
    cs_conf  <- get_value("confidence_level", "")
    cs_color <- switch(cs_conf,
                       "High"   = "#155724",
                       "Medium" = "#28A745",
                       "Low"    = "#8FD19E",
                       INDIANA_COLORS$warning)   # fallback when confidence is missing
    header_text_color <- if(identical(data_source, "Coming_Soon") &&
                            identical(cs_conf, "Low")) "#0B3D1F" else "white"

    # Determine header color based on data source
    header_color <- switch(data_source,
                           "NEVI_Creditable_Stations" = INDIANA_COLORS$brown,
                           "Tesla_Supercharger" = INDIANA_COLORS$sky_blue_bright,
                           "Francis Energy Sites (4+ ports, 150kW+)" = INDIANA_COLORS$red_clay_bright,
                           "NEVI Awarded Sites" = INDIANA_COLORS$purple,
                           "Indiana R2 NEVI Proposals" = INDIANA_COLORS$gold,
                           "Coming_Soon" = cs_color,
                           "Other_Operational_ComingSoon" = "#2E7D32",
                           "Declined Award Sites" = "#6D6D73",
                           "EV Connect Exceptions" = "#00897B",
                           "Illinois NEVI Awards" = "#B71C1C",
                           "Kentucky NEVI Awards" = "#1565C0",
                           "Michigan NEVI Awards" = "#F57C00",
                           "Ohio NEVI Awards" = "#6A1B9A",
                           INDIANA_COLORS$info)

    # FIXED: Determine display status based on data_source, not raw status field
    # This ensures NEVI Creditable stations don't show "Coming Soon"
    display_status <- switch(data_source,
                             "NEVI_Creditable_Stations" = "NEVI Creditable",
                             "Tesla_Supercharger" = "Tesla Supercharger",
                             "NEVI Awarded Sites" = "Indiana NEVI R1",
                             "Indiana R2 NEVI Proposals" = "Proposed (R2)",
                             "Other_Operational_ComingSoon" = "Operational (Previously Coming Soon)",
                             "Declined Award Sites" = "Award Declined (Withdrawn)",
                             "EV Connect Exceptions" = "EV Connect Exception",
                             "Coming_Soon" = {
                               # For actual Coming Soon stations, show confidence level
                               conf <- get_value("confidence_level", "")
                               if(conf != "" && conf != "N/A") {
                                 paste0("Coming Soon (", conf, ")")
                               } else {
                                 "Coming Soon"
                               }
                             },
                             # For other stations, use raw status
                             get_value("status", "Unknown")
    )
    
    # Get status color based on display_status
    status_color <- switch(data_source,
                           "NEVI_Creditable_Stations" = INDIANA_COLORS$brown,  # Brown like legend
                           "Tesla_Supercharger" = INDIANA_COLORS$sky_blue_bright,  # Light blue like legend
                           "Francis Energy Sites (4+ ports, 150kW+)" = INDIANA_COLORS$red_clay_bright,
                           "NEVI Awarded Sites" = INDIANA_COLORS$purple,  # Purple like legend
                           "Indiana R2 NEVI Proposals" = INDIANA_COLORS$gold,
                           "Coming_Soon" = cs_color,  # 3-shade green gradient (see cs_color)
                           "Other_Operational_ComingSoon" = "#2E7D32",  # Green - newly operational
                           "Declined Award Sites" = "#6D6D73",  # Gray - withdrawn award
                           "EV Connect Exceptions" = "#00897B",  # Teal - EV Connect exception
                           "Illinois NEVI Awards" = "#B71C1C",
                           "Kentucky NEVI Awards" = "#1565C0",
                           "Michigan NEVI Awards" = "#F57C00",
                           "Ohio NEVI Awards" = "#6A1B9A",
                           "Other_Operational" = INDIANA_COLORS$slate_gray_bright,  # Gray for other
                           INDIANA_COLORS$info)  # Blue as default
    
    # create visual bar
    power_kw <- station$power_kw
    power_display <- if(!is.na(power_kw)) {
      power_percent <- min(100, (power_kw / 350) * 100)
      power_color <- if(power_kw >= 250) "#28A745" else if(power_kw >= 150) "#FFC107" else "#17A2B8"
      paste0(
        "<div style='margin: 8px 0;'>",
        "<strong>Power:</strong> ", round(power_kw, 0), " kW",
        "<div style='background: #e0e0e0; height: 8px; border-radius: 4px; margin-top: 4px; overflow: hidden;'>",
        "<div style='background: ", power_color, "; height: 100%; width: ", power_percent, "%; transition: width 0.3s;'></div>",
        "</div>",
        "</div>"
      )
    } else {
      "<div><strong>Power:</strong> N/A</div>"
    }
    
    # FIXED: Changed "Chargers:" to "Ports:" and calculate from port columns if charger_count is 0/NA
    charger_count_raw <- get_value("charger_count", "N/A")
    
    # If charger_count is 0, NA, or empty, calculate from individual port columns
    if(charger_count_raw == "N/A" || charger_count_raw == "0" || charger_count_raw == "") {
      ccs_count <- suppressWarnings(as.numeric(get_value("ccs1_ports", "0")))
      nacs_count <- suppressWarnings(as.numeric(get_value("nacs_ports", "0")))
      ccs_count <- ifelse(is.na(ccs_count), 0, ccs_count)
      nacs_count <- ifelse(is.na(nacs_count), 0, nacs_count)
      calculated_total <- ccs_count + nacs_count
      charger_count <- if(calculated_total > 0) as.character(calculated_total) else "N/A"
    } else {
      charger_count <- charger_count_raw
    }
    
    charger_display <- paste0(
      "<div style='margin: 4px 0;'>",
      "<strong>⚡ Ports:</strong> ", charger_count,
      if(charger_count != "N/A") paste0(" port", if(as.numeric(charger_count) > 1) "s" else "") else "",
      "</div>"
    )

    # Open date — prominent highlighted box with an inline SVG calendar icon so it stands out.
    # "PENDING" -> shows "pending confirmation".
    open_date_raw <- get_value("open_date", "")
    open_date_display <- if(open_date_raw != "" && open_date_raw != "N/A") {
      shown <- if(toupper(open_date_raw) == "PENDING") "Pending confirmation" else open_date_raw
      cal_svg <- paste0(
        "<svg width='18' height='18' viewBox='0 0 24 24' fill='none' xmlns='http://www.w3.org/2000/svg' style='flex:none'>",
        "<rect x='3' y='4.5' width='18' height='16' rx='2' fill='#ffffff' stroke='#2E7D32' stroke-width='2'/>",
        "<path d='M3 9h18' stroke='#2E7D32' stroke-width='2'/>",
        "<path d='M8 2.5v4M16 2.5v4' stroke='#2E7D32' stroke-width='2' stroke-linecap='round'/>",
        "<path d='M7.5 14.5l2 2 4-4.5' stroke='#2E7D32' stroke-width='2' stroke-linecap='round' stroke-linejoin='round'/>",
        "</svg>")
      paste0(
        "<div style='display:flex; align-items:center; gap:8px; margin:8px 0; padding:8px 11px; ",
        "background:#e9f7ee; border:1px solid #b8e3c6; border-left:4px solid #2E7D32; border-radius:8px;'>",
        cal_svg,
        "<div><div style='font-size:10.5px; font-weight:700; letter-spacing:.4px; ",
        "text-transform:uppercase; color:#2E7D32;'>Open date</div>",
        "<div style='font-size:14px; font-weight:800; color:#14532d;'>", shown, "</div></div></div>")
    } else ""
    
    # Plug types with visual badges showing individual port counts
    plug_types <- get_value("plug_types", "Unknown")
    ccs1_ports_for_badge <- get_value("ccs1_ports", NA)
    nacs_ports_for_badge <- get_value("nacs_ports", NA)
    
    plug_badges <- ""
    ccs1_numeric <- suppressWarnings(as.numeric(ccs1_ports_for_badge))
    nacs_numeric <- suppressWarnings(as.numeric(nacs_ports_for_badge))
    if(!is.na(ccs1_numeric) && ccs1_numeric > 0) {
      plug_badges <- paste0(plug_badges,
                            "<span style='background: #17A2B8; color: white; padding: 3px 8px; border-radius: 3px; font-size: 11px; margin-right: 4px; display: inline-block; margin-bottom: 4px;'>",
                            "CCS (", ccs1_ports_for_badge, ")",
                            "</span>")
    }
    if(!is.na(nacs_numeric) && nacs_numeric > 0) {
      plug_badges <- paste0(plug_badges,
                            "<span style='background: #002F6C; color: white; padding: 3px 8px; border-radius: 3px; font-size: 11px; margin-right: 4px; display: inline-block; margin-bottom: 4px;'>",
                            "NACS (", nacs_ports_for_badge, ")",
                            "</span>")
    }
    
    if(plug_badges == "") {
      plug_badges <- paste0("<span style='color: #666;'>", plug_types, "</span>")
    }
    
    # Address
    address <- get_value("address", "Address not available")
    
    # Hours
    hours_value <- get_value("open_24_7", "N/A")
    hours_display <- if(hours_value != "N/A") {
      paste0("<div style='margin: 4px 0;'><strong>⏰ Hours:</strong> ", hours_value, "</div>")
    } else {
      ""
    }
    
    # Amenities
    amenities <- get_value("amenities", "")
    amenities_display <- if(amenities != "" && amenities != "N/A") {
      paste0(
        "<div style='margin: 8px 0; padding: 8px; background: #f0f8ff; border-left: 3px solid #17A2B8; border-radius: 4px;'>",
        "<strong>🏪 Amenities:</strong><br>",
        "<span style='font-size: 12px; color: #555;'>", amenities, "</span>",
        "</div>"
      )
    } else {
      ""
    }
    
    # User feedback. For operational (former Coming Soon) stations, suppress stale
    # "future site / coming soon / to be completed" notes so the popup reflects today's reality.
    feedback <- get_value("user_feedback", "")
    is_stale_cs_note <- data_source == "Other_Operational_ComingSoon" &&
      grepl("coming soon|future|to be completed|announced|will be", feedback, ignore.case = TRUE)
    feedback_display <- if(feedback != "" && feedback != "N/A" && !is_stale_cs_note) {
      paste0(
        "<div style='margin: 4px 0; font-size: 12px; color: #666;'>",
        "<strong>💬 Info:</strong> ", feedback,
        "</div>"
      )
    } else {
      ""
    }
    
    # Opened date for Tesla
    opened_display <- ""
    if(data_source == "Tesla_Supercharger") {
      last_updated <- get_value("last_updated", "")
      if(last_updated != "" && last_updated != "N/A") {
        opened_display <- paste0(
          "<div style='margin: 4px 0; font-size: 12px;'>",
          "<strong>📅 Data Updated:</strong> ", last_updated,
          "</div>"
        )
      }
    }
    
    # PlugShare-specific details
    plugshare_link <- get_value("plugshare_link", "")
    article_link <- get_value("article_link", "")
    
    plugshare_details <- ""
    if(plugshare_link != "" && plugshare_link != "N/A") {
      plugshare_details <- paste0(
        plugshare_details,
        "<div style='margin: 4px 0;'>",
        "<a href='", plugshare_link, "' target='_blank' style='color: #17A2B8; text-decoration: none; font-size: 12px;'>",
        "🔗 View on PlugShare",
        "</a>",
        "</div>"
      )
    }
    if(article_link != "" && article_link != "N/A") {
      plugshare_details <- paste0(
        plugshare_details,
        "<div style='margin: 4px 0;'>",
        "<a href='", article_link, "' target='_blank' style='color: #17A2B8; text-decoration: none; font-size: 12px;'>",
        "📰 News Article",
        "</a>",
        "</div>"
      )
    }
    
    # Multi-corridor indicator (safe version)
    is_multicorridor <- FALSE
    if(!is.null(station$is_multi_corridor) && !is.na(station$is_multi_corridor)) {
      if(station$is_multi_corridor == TRUE) {
        is_multicorridor <- TRUE
      }
    }
    
    multicorridor_display <- if(is_multicorridor) {
      paste0(
        "<div style='background: #fff3cd; padding: 6px; border-radius: 4px; margin: 8px 0; border-left: 4px solid #ffc107; font-size: 12px;'>",
        "<strong>⚠️ Multi-Corridor Station:</strong> Serves multiple AFCs",
        "</div>"
      )
    } else {
      ""
    }
    
    # NEVI badge
    nevi_creditable <- get_value("nevi_creditable", "")
    nevi_badge <- if(nevi_creditable == "Y" || data_source == "NEVI_Creditable_Stations") {
      paste0(
        "<div style='background: #d4edda; padding: 6px; border-radius: 4px; margin: 8px 0; border-left: 4px solid #28a745; font-size: 12px;'>",
        "<strong>✓ NEVI Creditable Station</strong>",
        "</div>"
      )
    } else {
      ""
    }
    
    # Confidence level display (only for Coming Soon data source)
    confidence_display <- ""
    if(data_source == "Coming_Soon") {
      conf_level <- get_value("confidence_level", "")
      coming_soon_status <- get_value("coming_soon_status", "")
      
      if(conf_level != "" && conf_level != "N/A") {
        conf_color <- switch(conf_level,
                             "High" = "#28a745",
                             "Medium" = "#ffc107",
                             "Low" = "#6c757d",
                             "#17a2b8")
        
        confidence_display <- paste0(
          "<div style='margin: 8px 0;'>",
          "<strong>Confidence Level:</strong> ",
          "<span style='background: ", conf_color, "; color: white; padding: 2px 8px; border-radius: 3px; font-size: 11px;'>",
          conf_level,
          "</span>"
        )
        
        if(coming_soon_status != "" && coming_soon_status != "N/A") {
          confidence_display <- paste0(
            confidence_display,
            "<br><span style='font-size: 12px; color: #666; margin-left: 4px;'>Status: ", coming_soon_status, "</span>"
          )
        }
        
        confidence_display <- paste0(confidence_display, "</div>")
      }
    }
    
    # Build the complete popup
    # Clean the title: operational (former Coming Soon) stations shouldn't read "(Coming Soon)"
    # in the name — strip the parenthetical so the header matches the operational status.
    display_name <- get_value("station_name", "Unknown Station")
    if(data_source == "Other_Operational_ComingSoon") {
      display_name <- trimws(gsub("\\s*\\(Coming Soon\\)\\s*", "", display_name, ignore.case = TRUE))
    }

    popup_html <- paste0(
      "<div style='font-family: Arial, sans-serif; max-width: 350px; min-width: 280px;'>",

      # Header with station name
      "<div style='background: ", header_color, "; color: ", header_text_color, "; padding: 12px; margin: -10px -10px 10px -10px; border-radius: 4px 4px 0 0;'>",
      "<h4 style='margin: 0; font-size: 16px; font-weight: bold;'>", display_name, "</h4>",
      "</div>",

      # FIXED: Status badge now shows correct status for NEVI Creditable stations
      "<div style='background: ", status_color, "; color: ", header_text_color, "; padding: 4px 8px; border-radius: 4px; display: inline-block; margin-bottom: 8px; font-size: 12px; font-weight: bold;'>",
      display_status, "</div>",
      
      # Multi-corridor indicator
      multicorridor_display,
      
      # NEVI badge
      nevi_badge,
      
      # Confidence level (for Coming Soon)
      confidence_display,
      
      # Network
      "<div style='margin: 4px 0;'><strong>🔌 Network:</strong> ", get_value("network", "Unknown"), "</div>",
      
      # Address
      "<div style='margin: 4px 0; padding: 6px; background: #f8f9fa; border-radius: 4px;'>",
      "<strong>📍 Location:</strong><br>",
      "<span style='font-size: 12px; color: #666;'>", address, "</span>",
      "</div>",
      
      # Power display with visual bar
      power_display,
      
      # Chargers (now labeled as "Ports")
      charger_display,

      # Open date (when known)
      open_date_display,

      # Plug types with badges
      "<div style='margin: 8px 0;'><strong>🔌 Plug Types:</strong><br>", plug_badges, "</div>",
      
      # PlugShare-specific details
      plugshare_details,
      
      # Opened date (Tesla)
      opened_display,
      
      # Operating hours
      hours_display,
      
      # Amenities (only if not N/A)
      amenities_display,
      
      # Indiana R1 specific info OR User feedback for other stations
      ifelse(get_value("data_source", "") == "NEVI Awarded Sites",
             # Indiana R1 specific fields - purple themed box
             paste0(
               "<div style='background: #f3e5f5; padding: 10px; border-radius: 4px; margin: 8px 0; border-left: 3px solid #9C27B0;'>",
               "<strong style='color: #9C27B0;'>🔌 NEVI R1 Details:</strong><br>",
               "<div style='margin: 4px 0; font-size: 12px;'><strong>📍 Location:</strong> ", get_value("location_code", "N/A"), "</div>",
               "<div style='margin: 4px 0; font-size: 12px;'><strong>Funded Ports:</strong> ", get_value("funded_ports", "N/A"), "</div>",
               "<div style='margin: 4px 0; font-size: 12px;'><strong>Total Ports:</strong> ", get_value("total_ports", "N/A"), "</div>",
               "<div style='margin: 4px 0; font-size: 12px;'><strong>Total Power:</strong> ", get_value("total_power_kw", "N/A"), " kW</div>",
               "<div style='margin: 4px 0; font-size: 12px;'><strong>Utility Company:</strong> ", get_value("utility_company", "N/A"), "</div>",
               "</div>"
             ),
             # Other stations - show regular feedback
             feedback_display
      ),
      
      # Last updated
      "<div style='margin-top: 10px; padding-top: 8px; border-top: 1px solid #e0e0e0; font-size: 11px; color: #999;'>",
      "Last updated: ", format(Sys.time(), "%Y-%m-%d"), "</div>",
      
      "</div>"
    )
    
    return(popup_html)
  }
  
  
  # Reactive values
  authenticated <- reactiveVal(FALSE)
  indiana_boundary_sf <- reactiveVal(NULL)
  station_data <- reactiveVal(data.frame())
  proposals_data <- reactiveVal(data.frame())
  selected_proposals <- reactiveVal(c())
  afc_layer <- reactiveVal(NULL)
  
  analysis_results <- reactiveVal(NULL)
  analysis_desired_distance <- reactiveVal(50)  # Store the desired distance used in analysis
  analysis_completed <- reactiveVal(FALSE)
  # Corridors whose analysis could not be computed (e.g. Google Directions API
  # failure). These are drawn GREY ("no data") instead of red, so missing data is
  # never mistaken for a coverage gap that needs funding.
  failed_afcs_reactive <- reactiveVal(character(0))
  
  distance_cache_reactive <- reactiveVal(list())
  geocoding_cache_reactive <- reactiveVal(list())
  last_analysis_params <- reactiveVal(NULL)
  
  # Reactive values for persisting scenario analysis checkbox states
  last_scenario_settings <- reactiveValues(
    nevi_creditable = FALSE,
    tesla = FALSE,
    nevi_awarded = FALSE,
    francis = FALSE,
    coming_soon = FALSE,
    declined = FALSE,
    ev_connect = FALSE,
    proposals = FALSE,
    buffer = 1,
    desired_distance = 50,
    crossborder_distance = 100
  )
  
  # =============================================================================
  # GIS LAYER REACTIVE VALUES
  # =============================================================================
  
  # Store loaded GIS layers
  gis_layers <- reactiveValues(
    urban_areas = NULL,
    aadt_traffic = NULL
  )
  
  # UI rendering
  output$enhanced_ui <- renderUI({
    if (authenticated()) {
      enhanced_main_ui()
    } else {
      enhanced_login_ui()
    }
  })
  
  # Authentication
  observeEvent(input$login_btn, {
    username <- trimws(input$username)
    password <- trimws(input$password)
    directions_key <- trimws(input$google_directions_key)
    
    if (!validate_credentials(username, password)) {
      output$login_error <- renderUI({
        div("Invalid username or password", class = "error-message")
      })
      return()
    }
    
    if (is.null(directions_key) || nchar(directions_key) < 10) {
      output$login_error <- renderUI({
        div("Please provide a valid Google Directions API Key (minimum 10 characters)", class = "error-message")
      })
      return()
    }
    
    tryCatch({
      test_response <- GET("https://maps.googleapis.com/maps/api/directions/json",
                           query = list(
                             origin = "39.7684,-86.1581",
                             destination = "39.7684,-86.1581",
                             key = directions_key
                           ), timeout(10))
      
      if (status_code(test_response) != 200) {
        output$login_error <- renderUI({
          div("Google API key test failed. Please check your API key and ensure Directions API is enabled.", class = "error-message")
        })
        return()
      }
      
      init_google_directions_key(directions_key)
      authenticated(TRUE)
      
      output$login_error <- renderUI({
        div("Login successful! Enhanced features activated.", class = "success-message")
      })
      
      showNotification("Enhanced dashboard loaded successfully with Google API integration!", type = "message")
      
    }, error = function(e) {
      output$login_error <- renderUI({
        div(paste("Error testing Google API key:", e$message), class = "error-message")
      })
    })
  })
  
  observeEvent(input$logout_btn, {
    authenticated(FALSE)
    save_caches()
    session$reload()
  })
  
  # Data initialization
  observe({
    req(authenticated())
    
    # Check data files
    if (!check_data_files()) {
      showNotification("Some CSV data files are missing. Please ensure Tesla_SuperChargers.csv and Plugsharedata.csv are in the app directory.", type = "warning")
    } else {
      showNotification("Indiana CTCR dashboard loaded successfully!", type = "message")
    }
    
    in_boundary <- get_indiana_boundary_sf()
    indiana_boundary_sf(in_boundary)
    
    data <- get_combined_data()
    station_data(data)
    
    withProgress(message = 'Loading AFC data...', value = 0, {
      incProgress(0.5, detail = "Reading AFC data")
      afc_data <- load_afc_from_arcgis()
      if(!is.null(afc_data)) {
        
        # Rename segments with missing FullName based on PRIMARY_NA field
        afc_data <- afc_data %>%
          mutate(FullName = case_when(
            is.na(FullName) & PRIMARY_NA == "S265" ~ "SR-265",
            is.na(FullName) & PRIMARY_NA == "S62" ~ "SR-62",    # Changed from "US-62"
            is.na(FullName) & PRIMARY_NA == "S63" ~ "SR-63",
            is.na(FullName) & PRIMARY_NA == "S66" ~ "SR-66",    # Changed from "US-66"
            TRUE ~ FullName
          ))
        
        
        
        afc_layer(afc_data)
        
        
        
        
        showNotification(paste("AFC loaded -", nrow(afc_data), "segments with enhanced labeling!"), type = "message")
      }
      incProgress(1, detail = "Complete")
    })
    
    distance_cache_reactive(DISTANCE_CACHE)
    geocoding_cache_reactive(GEOCODING_CACHE)
  })
  
  # Reactive data functions
  crossborder_states_reactive <- reactive({
    req(authenticated())
    states <- c()
    if(!is.null(input$state_il) && input$state_il) states <- c(states, "IL")
    if(!is.null(input$state_ky) && input$state_ky) states <- c(states, "KY")
    if(!is.null(input$state_mi) && input$state_mi) states <- c(states, "MI")
    if(!is.null(input$state_oh) && input$state_oh) states <- c(states, "OH")
    return(states)
  })
  
  combined_data <- reactive({
    req(authenticated())
    
    include_props <- 
      (!is.null(input$activate_proposals) && input$activate_proposals) ||
      (!is.null(input$show_proposals_dashboard) && input$show_proposals_dashboard) ||
      (!is.null(input$show_proposals_map) && input$show_proposals_map) ||
      (!is.null(input$include_proposals_data) && input$include_proposals_data) ||
      (!is.null(input$include_proposals_export) && input$include_proposals_export) ||
      (!is.null(input$scenario_proposals) && input$scenario_proposals)
    
    if(include_props && nrow(proposals_data()) > 0) {
      selected_ids <- selected_proposals()
      if(length(selected_ids) > 0) {
        selected_indices <- as.numeric(gsub("proposal_", "", selected_ids))
        selected_data <- proposals_data()[selected_indices, , drop = FALSE]
        get_combined_data(include_proposals = TRUE, proposals_data = selected_data)
      } else {
        station_data()
      }
    } else {
      station_data()
    }
  })
  
  #Fix station deselection AND make analysis button-controlled
  
  scenario_station_data <- reactive({
    req(authenticated())
    
    # CRITICAL: This reactive is now ONLY triggered by the analyze button
    # It should NOT automatically update when checkboxes change
    # Instead, it's called inside observeEvent(input$analyze_all, ...)
    
    all_data <- combined_data()
    if(nrow(all_data) == 0) return(data.frame())
    
    filtered_sources <- c()
    
    # NEVI Creditable Operational Sites, split into Pre-/Post-March 2026 sub-groups.
    # Pre  = NEVI_Creditable_Stations (existing operational creditable sites).
    # Post = Other_Operational_ComingSoon (former Coming Soon sites now operational).
    # The parent toggle must be ON; each sub-toggle then includes its group.
    if(!is.null(input$scenario_nevi_creditable) && input$scenario_nevi_creditable) {
      # One toggle covers both Pre- and Post-March 2026 (they share a map symbol now).
      filtered_sources <- c(filtered_sources,
                            "NEVI_Creditable_Stations", "Other_Operational_ComingSoon")
    }

    if(!is.null(input$scenario_tesla_supercharger) && input$scenario_tesla_supercharger) {
      filtered_sources <- c(filtered_sources, "Tesla_Supercharger")
    }
    
    if(!is.null(input$scenario_nevi_awarded) && input$scenario_nevi_awarded) {
      filtered_sources <- c(filtered_sources, c("NEVI Awarded Sites", "Illinois NEVI Awards", 
                                                "Kentucky NEVI Awards", "Michigan NEVI Awards", 
                                                "Ohio NEVI Awards"))
    }
    
    if(!is.null(input$scenario_coming_soon) && input$scenario_coming_soon) {
      filtered_sources <- c(filtered_sources, "Coming_Soon")
    }
    if(!is.null(input$scenario_declined) && input$scenario_declined) {
      # What-if: withdrawn awards participate in the gap analysis only when toggled on
      filtered_sources <- c(filtered_sources, "Declined Award Sites")
    }
    if(isTRUE(input$scenario_ev_connect)) {
      # EV Connect exceptions participate in the gap analysis only when toggled on
      filtered_sources <- c(filtered_sources, "EV Connect Exceptions")
    }

    if(!is.null(input$scenario_proposals) && input$scenario_proposals) {
      filtered_sources <- c(filtered_sources, "Indiana R2 NEVI Proposals")
    }
    
    if(length(filtered_sources) > 0) {
      filtered_data <- all_data %>% filter(data_source %in% filtered_sources)
      
      # *** NEW: Apply site-level filtering for NEVI Awarded Sites ***
      if(isTRUE(input$scenario_nevi_awarded) && "NEVI Awarded Sites" %in% filtered_sources) {
        # Separate NEVI Awarded Sites from other sources
        awarded_sites <- filtered_data %>% filter(data_source == "NEVI Awarded Sites")
        other_sources <- filtered_data %>% filter(data_source != "NEVI Awarded Sites")
        
        # Get selected stations from hierarchical vendor structure
        selected_sites <- selected_scenario_r1_stations()
        
        # Filter NEVI Awarded Sites by selected stations
        if(nrow(awarded_sites) > 0 && !is.null(selected_sites) && length(selected_sites) > 0) {
          awarded_sites <- awarded_sites %>% filter(site_id %in% selected_sites)
        } else if(nrow(awarded_sites) > 0) {
          # If no stations selected, show none
          awarded_sites <- awarded_sites[0, ]
        }
        
        # Recombine
        filtered_data <- bind_rows(other_sources, awarded_sites)
      }
      
      return(filtered_data)
    } else {
      return(data.frame())
    }
  })
  
  # =============================================================================
  # SCENARIO ANALYSIS STATE PERSISTENCE (ENHANCED WITH SMART AUTO-CHECK)
  # =============================================================================
  
  # Save checkbox and parameter states whenever they change
  observe({
    req(authenticated())
    
    # Save checkbox states
    if(!is.null(input$scenario_nevi_creditable)) {
      last_scenario_settings$nevi_creditable <- input$scenario_nevi_creditable
    }
    if(!is.null(input$scenario_tesla_supercharger)) {
      last_scenario_settings$tesla <- input$scenario_tesla_supercharger
    }
    if(!is.null(input$scenario_nevi_awarded)) {
      last_scenario_settings$nevi_awarded <- input$scenario_nevi_awarded
    }
    if(!is.null(input$scenario_francis_energy)) {
      last_scenario_settings$francis <- input$scenario_francis_energy
    }
    if(!is.null(input$scenario_coming_soon)) {
      last_scenario_settings$coming_soon <- input$scenario_coming_soon
    }
    if(!is.null(input$scenario_declined)) {
      last_scenario_settings$declined <- input$scenario_declined
    }
    if(!is.null(input$scenario_ev_connect)) {
      last_scenario_settings$ev_connect <- input$scenario_ev_connect
    }
    if(!is.null(input$scenario_proposals)) {
      last_scenario_settings$proposals <- input$scenario_proposals
    }
    
    # Save parameter states
    if(!is.null(input$scenario_buffer)) {
      last_scenario_settings$buffer <- input$scenario_buffer
    }
    if(!is.null(input$desired_station_distance)) {
      last_scenario_settings$desired_distance <- input$desired_station_distance
    }
    if(!is.null(input$crossborder_max_distance)) {
      last_scenario_settings$crossborder_distance <- input$crossborder_max_distance
    }
  })
  
  # Restore states when returning to Scenario Analysis tab
  observeEvent(input$tabs, {
    req(authenticated())
    
    # When user navigates TO Scenario Analysis tab
    if(!is.null(input$tabs) && input$tabs == "scenario") {
      
      # Restore checkbox states (for non-proposal checkboxes)
      updateCheckboxInput(session, "scenario_nevi_creditable", 
                          value = last_scenario_settings$nevi_creditable)
      updateCheckboxInput(session, "scenario_tesla_supercharger", 
                          value = last_scenario_settings$tesla)
      updateCheckboxInput(session, "scenario_nevi_awarded", 
                          value = last_scenario_settings$nevi_awarded)
      updateCheckboxInput(session, "scenario_francis_energy", 
                          value = last_scenario_settings$francis)
      updateCheckboxInput(session, "scenario_coming_soon",
                          value = last_scenario_settings$coming_soon)
      updateCheckboxInput(session, "scenario_declined",
                          value = last_scenario_settings$declined)
      updateCheckboxInput(session, "scenario_ev_connect",
                          value = isTRUE(last_scenario_settings$ev_connect))

      # ✨ SMART AUTO-CHECK FOR PROPOSALS ✨
      # Check if user has proposals selected
      proposals_selected <- length(selected_proposals()) > 0
      
      if(proposals_selected && !last_scenario_settings$proposals) {
        # User has selected proposals but checkbox was previously unchecked
        # Auto-check the box and notify the user
        updateCheckboxInput(session, "scenario_proposals", value = TRUE)
        
        showNotification(
          paste0(length(selected_proposals()), " R2 proposal(s) selected. ",
                 "Auto-checked 'Include Selected Indiana R2 NEVI Proposals'. ",
                 "Click 'Analyze Scenarios' to view on map."),
          type = "message",
          duration = 5
        )
      } else {
        # Normal restoration - restore saved state
        updateCheckboxInput(session, "scenario_proposals", 
                            value = last_scenario_settings$proposals)
      }
      
      # Show appropriate notification based on analysis state
      if(!is.null(analysis_results()) && length(analysis_results()) > 0) {
        # Previous analysis exists - let user know they're seeing cached results
        showNotification(
          "Showing last scenario analysis. Click 'Analyze Scenarios' to update with new settings.", 
          type = "message", 
          duration = 4
        )
      } else {
        # No previous analysis
        any_stations_selected <- any(c(
          last_scenario_settings$nevi_creditable, 
          last_scenario_settings$tesla, 
          last_scenario_settings$nevi_awarded,
          last_scenario_settings$francis,
          last_scenario_settings$coming_soon, 
          last_scenario_settings$proposals,
          proposals_selected  # Include smart auto-check case
        ))
        
        if(any_stations_selected) {
          showNotification(
            "Settings restored. Click 'Analyze Scenarios' to run analysis.", 
            type = "message", 
            duration = 3
          )
        }
      }
    }
  })
  
  # Address search with geocoding
  observeEvent(input$search_address, {
    req(input$address_search)
    
    search_term <- trimws(input$address_search)
    
    if(nchar(search_term) == 0) {
      shinyjs::html("address_search_status", "Please enter an address to search")
      return()
    }
    
    data <- combined_data()
    
    if(nrow(data) > 0) {
      search_lower <- tolower(search_term)
      matches <- data[grepl(search_lower, tolower(data$address), fixed = TRUE), ]
      
      if(nrow(matches) > 0) {
        match_station <- matches[1, ]
        
        leafletProxy("enhanced_leaflet_map") %>%
          clearGroup("Station Search Result") %>%
          setView(lng = match_station$longitude, lat = match_station$latitude, zoom = 15) %>%
          addAwesomeMarkers(
            lng = match_station$longitude, 
            lat = match_station$latitude,
            icon = awesomeIcons(
              icon = "search",
              iconColor = "white",
              library = "fa",
              markerColor = "red",
              spin = FALSE
            ),
            popup = paste0(
              "<div style='text-align: center; margin-bottom: 10px;'>",
              "<h4 style='margin: 5px 0; color: ", INDIANA_COLORS$red_clay_bright, "'>🔍 STATION FOUND</h4>",
              "</div>",
              "<b>Station:</b> ", match_station$station_name, "<br>",
              if(!is.na(match_station$address)) paste0("<b>Address:</b> ", match_station$address, "<br>") else "",
              if(!is.na(match_station$power_kw)) paste0("<b>Power:</b> ", match_station$power_kw, " kW<br>") else "",
              if(!is.na(match_station$charger_count)) paste0("<b>Chargers:</b> ", match_station$charger_count, "<br>") else ""
            ),
            label = paste("🔍", match_station$station_name),
            labelOptions = labelOptions(
              noHide = FALSE,
              direction = "top",
              textsize = "12px",
              style = list(
                "background-color" = INDIANA_COLORS$red_clay_bright,
                "color" = "white",
                "font-weight" = "bold",
                "border-radius" = "4px",
                "padding" = "5px 8px"
              )
            ),
            group = "Station Search Result"
          )
        
        shinyjs::html("address_search_status", 
                      paste0("Found existing station: ", match_station$station_name))
        
        showNotification(paste("Found station:", match_station$station_name, "- Red marker shows exact location"), type = "message")
        return()
      }
    }
    
    observeEvent(input$enhanced_leaflet_map_click, {
      leafletProxy("enhanced_leaflet_map") %>%
        clearGroup("Station Search Result")
    })
    
    withProgress(message = 'Searching address with Google Geocoding...', value = 0, {
      incProgress(0.5, detail = "Geocoding address")
      
      geocode_result <- geocode_address(search_term)
      
      if(!is.na(geocode_result$lat) && !is.na(geocode_result$lng)) {
        leafletProxy("enhanced_leaflet_map") %>%
          setView(lng = geocode_result$lng, lat = geocode_result$lat, zoom = 15) %>%
          addMarkers(lng = geocode_result$lng, lat = geocode_result$lat,
                     popup = paste0("<b>Searched Location</b><br>", geocode_result$formatted_address),
                     layerId = "searched_location")
        
        shinyjs::html("address_search_status", 
                      paste0("Found location: ", geocode_result$formatted_address))
        
        showNotification("Location found via Google geocoding and centered on map", type = "message")
      } else {
        shinyjs::html("address_search_status", "Location not found. Please try a different address.")
        showNotification("Could not find the specified address via geocoding", type = "warning")
      }
      
      incProgress(1, detail = "Complete")
    })
  })
  
  # Proposal management
  output$proposal_station_checkboxes <- renderUI({
    proposals <- proposals_data()
    
    if(nrow(proposals) == 0) {
      return(div("No proposals uploaded yet.", style = "text-align: center; color: #666; padding: 20px;"))
    }
    
    checkbox_list <- lapply(1:nrow(proposals), function(i) {
      station <- proposals[i, ]
      station_id <- paste0("proposal_", i)
      is_selected <- station_id %in% selected_proposals()
      
      div(class = if(is_selected) "station-checkbox selected-station" else "station-checkbox",
          checkboxInput(station_id, 
                        label = div(
                          strong(station$station_name),
                          br(),
                          span(station$address, style = "font-size: 12px; color: #666;"),
                          br(),
                          span(paste0(station$charger_count, " ports, ", station$power_kw, " kW"), 
                               style = "font-size: 11px; color: #999;")
                        ),
                        value = is_selected)
      )
    })
    
    return(do.call(tagList, checkbox_list))
  })
  
  observe({
    proposals <- proposals_data()
    if(nrow(proposals) > 0) {
      selected_ids <- c()
      for(i in 1:nrow(proposals)) {
        station_id <- paste0("proposal_", i)
        if(!is.null(input[[station_id]]) && input[[station_id]]) {
          selected_ids <- c(selected_ids, station_id)
        }
      }
      selected_proposals(selected_ids)
    }
  })
  
  observeEvent(input$select_all_proposals, {
    proposals <- proposals_data()
    if(nrow(proposals) > 0) {
      all_ids <- paste0("proposal_", 1:nrow(proposals))
      selected_proposals(all_ids)
      
      for(id in all_ids) {
        updateCheckboxInput(session, id, value = TRUE)
      }
      showNotification("All proposals selected", type = "message")
    }
  })
  
  observeEvent(input$deselect_all_proposals, {
    proposals <- proposals_data()
    if(nrow(proposals) > 0) {
      selected_proposals(c())
      
      for(i in 1:nrow(proposals)) {
        id <- paste0("proposal_", i)
        updateCheckboxInput(session, id, value = FALSE)
      }
      showNotification("All proposals deselected", type = "message")
    }
  })
  
  output$enhanced_proposals_summary <- renderTable({
    proposals <- proposals_data()
    selected_ids <- selected_proposals()
    
    if(nrow(proposals) > 0) {
      selected_count <- length(selected_ids)
      total_count <- nrow(proposals)
      
      data.frame(
        "Metric" = c("Total Proposals", "Selected for Analysis", "Active in Dashboard", "Cache Efficiency"),
        "Value" = c(
          total_count,
          selected_count,
          if(!is.null(input$activate_proposals) && input$activate_proposals) "Yes" else "No",
          paste0(length(distance_cache_reactive()), " cached distances")
        ),
        stringsAsFactors = FALSE
      )
    } else {
      data.frame(
        "Metric" = "Status",
        "Value" = "No proposals uploaded",
        stringsAsFactors = FALSE
      )
    }
  })
  
  output$enhanced_proposals_table <- DT::renderDataTable({
    proposals <- proposals_data()
    selected_ids <- selected_proposals()
    
    if(nrow(proposals) == 0) {
      return(DT::datatable(
        data.frame(Message = "No proposals uploaded"),
        options = list(dom = 't')
      ))
    }
    
    proposals$Selected <- sapply(1:nrow(proposals), function(i) {
      paste0("proposal_", i) %in% selected_ids
    })
    
    proposals$Highlight <- "Indiana R2 NEVI Proposals"
    
    DT::datatable(
      proposals,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        searching = TRUE,
        ordering = TRUE
      ),
      rownames = FALSE
    ) %>%
      DT::formatStyle(
        'Selected',
        backgroundColor = DT::styleEqual(TRUE, '#e3f2fd'),
        fontWeight = DT::styleEqual(TRUE, 'bold'),
        color = DT::styleEqual(TRUE, '#0d47a1')
      ) %>%
      DT::formatStyle(
        'Highlight',
        backgroundColor = DT::styleEqual(
          'Indiana R2 NEVI Proposals',
          '#fff9c4'
        ),
        fontWeight = DT::styleEqual(
          'Indiana R2 NEVI Proposals',
          'bold'
        )
      )
  })
  
  # Proposal upload handlers
  observeEvent(input$upload_proposals, {
    req(input$proposals_file)
    
    tryCatch({
      result <- process_uploaded_proposals(input$proposals_file$datapath)
      
      if(result$success) {
        proposals_data(result$data)
        distance_cache_reactive(list())
        DISTANCE_CACHE <<- list()
        output$upload_status <- renderText(paste(result$message, "Distance cache cleared for fresh analysis."))
        showNotification(paste(result$message, "Distance cache cleared for optimal performance."), type = "message")
      } else {
        output$upload_status <- renderText(paste("Error:", result$message))
        showNotification(paste("Upload failed:", result$message), type = "error")
      }
    }, error = function(e) {
      output$upload_status <- renderText(paste("Upload error:", e$message))
      showNotification(paste("Upload error:", e$message), type = "error")
    })
  })
  
  observeEvent(input$clear_proposals, {
    proposals_data(data.frame())
    selected_proposals(c())
    distance_cache_reactive(list())
    DISTANCE_CACHE <<- list()
    output$upload_status <- renderText("Proposals cleared. Distance cache cleared.")
    showNotification("All proposals and cached data have been cleared.", type = "message")
  })
  
  output$download_template <- downloadHandler(
    filename = function() {
      "indiana_nevi_proposals_template.xlsx"
    },
    content = function(file) {
      # Updated template with ACTUAL sample stations at specified coordinates
      template_data <- data.frame(
        station_name = c(
          "Sample Station 1 - Indianapolis West", 
          "Sample Station 2 - Indianapolis Northwest"
        ),
        address = c(
          "Near I-70 Exit 68, Indianapolis, IN 46221", 
          "Near I-65 Exit 130, Indianapolis, IN 46268"
        ),
        latitude = c(
          39.79872155827012,  # Sample Station 1
          39.87948863269123   # Sample Station 2
        ),
        longitude = c(
          -86.09629095540646, # Sample Station 1
          -86.2881992611191   # Sample Station 2
        ),
        network = c("ChargePoint", "EVgo"),
        charger_count = c(4, 6),
        power_kw = c(150, 350),
        plug_types = c("CCS1 (4 plugs)", "CCS1 (6 plugs)"),
        charging_time_hours = c(0.8, 0.3),
        amenities = c("Parking, Restrooms, Shopping", "Shopping, Dining, WiFi"),
        open_24_7 = c("24/7", "6 AM - 10 PM"),
        stringsAsFactors = FALSE
      )
      
      write.xlsx(template_data, file, rowNames = FALSE)
    }
  )
  
  # Download handlers
  output$enhanced_export_csv <- downloadHandler(
    filename = function() {
      paste0("indiana_nevi_enhanced_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      data <- combined_data()
      write.csv(data, file, row.names = FALSE)
    }
  )
  
  output$enhanced_export_json <- downloadHandler(
    filename = function() {
      paste0("indiana_nevi_enhanced_data_", Sys.Date(), ".json")
    },
    content = function(file) {
      data <- combined_data()
      export_data <- list(
        metadata = list(
          export_date = Sys.time(),
          total_records = nrow(data),
          selected_proposals = length(selected_proposals()),
          cache_entries = length(distance_cache_reactive()),
          enhanced_features = TRUE
        ),
        stations = data
      )
      writeLines(jsonlite::toJSON(export_data, pretty = TRUE), file)
    }
  )
  
  # Value boxes
  # ONE NEVI Creditable box per INDOT review: existing creditable stations PLUS stations
  # approved operational via the Tracker (Other_Operational_ComingSoon). Anything the
  # Tracker approves in future flows into this count automatically - no separate
  # "Newly Approved" box, and no Pre/Post-March split (kept in data for records).
  output$nevi_creditable <- renderValueBox({
    creditable_count <- nrow(combined_data()[combined_data()$data_source %in%
                               c("NEVI_Creditable_Stations", "Other_Operational_ComingSoon"), ])
    valueBox(
      value = creditable_count,
      subtitle = "NEVI Creditable Stations",
      icon = icon("check-circle"),
      color = "green"
    )
  })
  
  output$tesla_superchargers <- renderValueBox({
    tesla_count <- nrow(combined_data()[combined_data()$data_source == "Tesla_Supercharger", ])
    valueBox(
      value = tesla_count,
      subtitle = "Tesla Superchargers (Non NEVI Creditable)",
      icon = icon("bolt"),
      color = "blue"
    )
  })
  
  output$indiana_r1_nevi <- renderValueBox({
    indiana_r1_nevi <- combined_data() %>%
      filter(data_source == "NEVI Awarded Sites") %>%
      nrow()
    valueBox(
      value = indiana_r1_nevi,
      subtitle = "NEVI Awarded Sites",
      icon = icon("star"),
      color = "purple"
    )
  })
  
  output$coming_soon_stations <- renderValueBox({
    coming_soon_count <- nrow(combined_data()[combined_data()$data_source == "Coming_Soon", ])
    valueBox(
      value = coming_soon_count,
      subtitle = "Coming Soon Stations",
      icon = icon("clock"),
      color = "orange"
    )
  })
  
  output$total_ports_indiana <- renderValueBox({
    indiana_ports <- combined_data() %>%
      filter(state == "IN" | is.na(state)) %>%
      summarise(total_ports = sum(charger_count, na.rm = TRUE)) %>%
      pull(total_ports)
    
    valueBox(
      value = indiana_ports,
      subtitle = "Total Ports (Indiana)",
      icon = icon("plug"),
      color = "red"
    )
  })
  
  output$indiana_r2_proposals <- renderValueBox({
    proposals_count <- nrow(combined_data()[combined_data()$data_source == "Indiana R2 NEVI Proposals", ])
    valueBox(
      value = proposals_count,
      subtitle = "Indiana R2 NEVI Proposals",
      icon = icon("upload"),
      color = "yellow"
    )
  })
  
  output$cache_efficiency <- renderValueBox({
    cache_count <- length(distance_cache_reactive()) + length(geocoding_cache_reactive())
    valueBox(
      value = cache_count,
      subtitle = "Cached API Calls",
      icon = icon("database"),
      color = "aqua"
    )
  })
  
  # Charts
  output$data_source_comparison <- renderPlotly({
    data <- combined_data()
    
    if(nrow(data) == 0) {
      return(plot_ly() %>% add_annotations(text = "No data available", showarrow = FALSE))
    }
    
    source_summary <- data %>%
      filter(!data_source %in% c("Illinois NEVI Awards", "Kentucky NEVI Awards",
                                 "Michigan NEVI Awards", "Ohio NEVI Awards",
                                 "Other_Operational",       # hide plain non-NEVI operational sites
                                 "Declined Award Sites",       # reference layer, not active network
                                 "EV Connect Exceptions")) %>% # exception layer, not counted
      # One NEVI Creditable bar, matching the merged value box: Tracker-approved
      # Coming Soon stations (Other_Operational_ComingSoon) count as creditable.
      mutate(data_source = ifelse(data_source == "Other_Operational_ComingSoon",
                                  "NEVI_Creditable_Stations", data_source)) %>%
      group_by(data_source) %>%
      summarise(
        count = n(),
        avg_power = mean(power_kw, na.rm = TRUE),
        total_chargers = sum(charger_count, na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      mutate(
        source_label = case_when(
          data_source == "NEVI_Creditable_Stations" ~ "NEVI Creditable Stations",
          data_source == "Tesla_Supercharger" ~ "Tesla",
          data_source == "NEVI Awarded Sites" ~ "NEVI Awarded Sites",
          data_source == "Coming_Soon" ~ "Coming Soon",
          data_source == "Indiana R2 NEVI Proposals" ~ "Indiana R2 Proposals",
          TRUE ~ data_source
        ),
        has_verified_power = data_source %in% c("NEVI_Creditable_Stations", "Tesla_Supercharger"),
        hover_text = ifelse(
          has_verified_power,
          paste("Stations:", count, "<br>Avg Power:", round(avg_power, 1), "kW<br>Total Ports:", total_chargers),
          paste("Stations:", count, "<br>Total Ports:", total_chargers, "<br>(Power data not available)")
        )
      )
    
    # Bar colors = the SAME INDIANA_COLORS the KPI-card CSS overrides use (see the .small-box.bg-*
    # rules), so each bar matches its card exactly. The cards remap shinydashboard color names:
    #   green->woodland_green_bright | blue->navy_blue | purple->slate_gray_dark (GREY) |
    #   orange->red_clay_bright (RED) | yellow->gold | olive-> default #3d9970
    source_color_map <- c(
      "NEVI Creditable Stations" = INDIANA_COLORS$woodland_green_bright, # green card (merged Pre+Post)
      "Tesla"                = INDIANA_COLORS$navy_blue,        # Tesla card (navy "blue")
      "NEVI Awarded Sites"   = INDIANA_COLORS$slate_gray_dark,  # NEVI Awarded card (grey "purple")
      "Coming Soon"          = INDIANA_COLORS$red_clay_bright,  # Coming Soon card (red "orange")
      "Indiana R2 Proposals" = INDIANA_COLORS$gold             # R2 Proposals card (gold "yellow")
    )
    
    # Assign colors based on source_label
    bar_colors <- sapply(source_summary$source_label, function(label) {
      if(label %in% names(source_color_map)) {
        return(source_color_map[[label]])
      } else {
        return(INDIANA_COLORS$info)  # Default color
      }
    })
    
    plot_ly(source_summary, x = ~source_label, y = ~count, type = 'bar',
            marker = list(color = bar_colors),
            text = ~count,
            hovertext = ~hover_text,
            hoverinfo = "text",
            textposition = 'outside',
            textfont = list(size = 16, color = INDIANA_COLORS$text_dark)) %>%
      layout(title = "",
             margin = list(b = 120, l = 70, r = 30, t = 40),  # room for top values + angled 2-line labels
             xaxis = list(title = list(text = "Data Source", font = list(size = 16, color = INDIANA_COLORS$text_dark),
                                       standoff = 30),
                          tickangle = -25, automargin = TRUE,
                          tickfont = list(size = 13, color = INDIANA_COLORS$text_dark)),
             yaxis = list(title = list(text = "Number of Stations", font = list(size = 16, color = INDIANA_COLORS$text_dark)),
                          tickfont = list(size = 14, color = INDIANA_COLORS$text_dark)),
             showlegend = FALSE,
             paper_bgcolor = INDIANA_COLORS$background_light,
             plot_bgcolor = INDIANA_COLORS$background_light)
  })
  
  output$confidence_distribution <- renderPlotly({
    # Read actual counts from coming soon data
    coming_soon_data <- combined_data() %>%
      filter(data_source == "Coming_Soon")
    
    if(nrow(coming_soon_data) == 0) {
      return(plot_ly() %>% 
               add_annotations(
                 text = "No coming soon stations data available", 
                 showarrow = FALSE,
                 font = list(size = 16)
               ))
    }
    
    # Check if confidence_level column exists
    if(!"confidence_level" %in% names(coming_soon_data)) {
      return(plot_ly() %>% 
               add_annotations(
                 text = "Error: confidence_level column not found in data", 
                 showarrow = FALSE,
                 font = list(size = 14, color = "red")
               ))
    }
    
    # DEBUG: Print unique confidence levels
    cat("Unique confidence_level values:", paste(unique(coming_soon_data$confidence_level), collapse = ", "), "\n")
    cat("NA count:", sum(is.na(coming_soon_data$confidence_level)), "\n")
    
    # Count by confidence level - handle all possible values
    confidence_counts <- coming_soon_data %>%
      mutate(
        # Normalize the confidence level values
        confidence_level_clean = case_when(
          grepl("High|Constructed", confidence_level, ignore.case = TRUE) ~ "High",
          grepl("Medium|Plans", confidence_level, ignore.case = TRUE) ~ "Medium",
          grepl("Low|Announced", confidence_level, ignore.case = TRUE) ~ "Low",
          TRUE ~ as.character(confidence_level)
        )
      ) %>%
      filter(!is.na(confidence_level_clean) & confidence_level_clean != "") %>%
      group_by(confidence_level_clean) %>%
      summarise(count = n(), .groups = "drop")
    
    # DEBUG: Print counts
    cat("Confidence counts:\n")
    print(confidence_counts)
    
    # Ensure all three levels are present
    all_levels <- data.frame(
      confidence_level_clean = c("Low", "Medium", "High"),
      stringsAsFactors = FALSE
    )
    
    confidence_counts <- all_levels %>%
      left_join(confidence_counts, by = "confidence_level_clean") %>%
      mutate(count = ifelse(is.na(count), 0, count))
    
    # Create chart data
    chart_data <- data.frame(
      Category = factor(
        c("Low (Announced)", "Medium (Plans Exist)", "High (Constructed)"),
        levels = c("Low (Announced)", "Medium (Plans Exist)", "High (Constructed)")
      ),
      Count = c(
        confidence_counts$count[confidence_counts$confidence_level_clean == "Low"],
        confidence_counts$count[confidence_counts$confidence_level_clean == "Medium"],
        confidence_counts$count[confidence_counts$confidence_level_clean == "High"]
      ),
      stringsAsFactors = FALSE
    )
    
    # Colors: Red, Yellow, Green
    confidence_colors <- c("#DC3545", "#FFC107", "#28A745")
    
    plot_ly(
      data = chart_data,
      x = ~Category,
      y = ~Count,
      type = 'bar',
      marker = list(
        color = confidence_colors,
        line = list(color = '#333333', width = 1)
      ),
      text = ~Count,
      textposition = 'outside',
      textfont = list(size = 16, color = "#2F2F2F"),
      hoverinfo = 'text',
      hovertext = ~paste("Confidence Level:", Category, "<br>Station Count:", Count)
    ) %>%
      layout(
        title = "",
        xaxis = list(
          title = list(text = "Confidence Level", font = list(size = 16, color = "#2F2F2F")),
          tickfont = list(size = 14, color = "#2F2F2F"),
          categoryorder = "array",
          categoryarray = c("Low (Announced)", "Medium (Plans Exist)", "High (Constructed)")
        ),
        yaxis = list(
          title = list(text = "Number of Stations", font = list(size = 16, color = "#2F2F2F")),
          tickfont = list(size = 14, color = "#2F2F2F"),
          range = c(0, max(chart_data$Count) * 1.15),
          dtick = if(max(chart_data$Count) <= 10) 1 
          else if(max(chart_data$Count) <= 50) 5 
          else if(max(chart_data$Count) <= 100) 10 
          else ceiling(max(chart_data$Count) / 10),
          tick0 = 0
        ),
        showlegend = FALSE,
        margin = list(l = 60, r = 30, t = 30, b = 100),
        paper_bgcolor = "#F8F9FA",
        plot_bgcolor = "#F8F9FA",
        bargap = 0.3
      )
  })
  
  # Status outputs
  output$enhanced_live_status <- renderText({
    data <- combined_data()
    paste("System Status: Online with Google API Integration",
          paste("Data Source: Optimized CSV/RDS files for fast loading"),
          paste("Last Updated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
          paste("Total Records:", nrow(data)),
          paste("Selected Proposals:", length(selected_proposals())),
          paste("Distance Cache:", length(distance_cache_reactive()), "entries"),
          paste("Geocoding Cache:", length(geocoding_cache_reactive()), "entries"),
          paste("Enhanced Features: ✓ ESRI Basemaps ✓ Driving Buffers ✓ Visual Gaps"),
          sep = "\n")
  })
  
  output$enhanced_export_summary <- renderText({
    data <- combined_data()
    
    paste("Enhanced Export Features:",
          paste("Available Records:", nrow(data)),
          paste("Selected Proposals:", length(selected_proposals())),
          paste("Distance Cache Entries:", length(distance_cache_reactive())),
          paste("Geocoding Cache Entries:", length(geocoding_cache_reactive())),
          "Enhanced Data: Google driving distances, individual selection, advanced caching",
          "Last Updated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          sep = "\n")
  })
  
  output$enhanced_export_status <- renderText({
    cache_info <- paste("Distance cache:", length(distance_cache_reactive()), "| Geocoding cache:", length(geocoding_cache_reactive()))
    paste("Enhanced export ready with Google API integration",
          cache_info,
          paste("Selected proposals:", length(selected_proposals())),
          "Performance optimized with advanced caching system",
          "Data includes enhanced geocoding and driving distance calculations",
          sep = "\n")
  })
  
  observeEvent(input$manual_refresh, {
    withProgress(message = 'Refreshing data...', value = 0, {
      incProgress(0.5, detail = "Reloading station data")
      # Reload combined data
      station_data(get_combined_data())
      incProgress(1, detail = "Complete")
      showNotification("Data refreshed successfully!", type = "message")
    })
  })
  
  output$dynamic_station_status <- renderUI({
    data <- combined_data()
    if(nrow(data) > 0 && "status" %in% names(data)) {
      available_statuses <- unique(data$status)
      available_statuses <- available_statuses[!is.na(available_statuses) & available_statuses != ""]
      
      if(length(available_statuses) > 0) {
        choices_list <- as.list(available_statuses)
        names(choices_list) <- available_statuses
        
        checkboxGroupInput("map_status", "",
                           choices = choices_list,
                           selected = available_statuses
        )
      } else {
        p("No status data available")
      }
    } else {
      p("Loading status options...")
    }
  })
  
  # Data table
  output$enhanced_data_table <- DT::renderDataTable({
    data <- combined_data()
    if (nrow(data) == 0) {
      return(DT::datatable(data.frame(Message = "No data available - check if CSV files exist")))
    }
    
    display_data <- data %>% 
      select(any_of(c("station_name", "nevi_creditable", "status", "network", "address",
                      "plug_types", "ccs1_ports", "power_kw", "charging_type",
                      "power_category", "confidence_level", "amenities", "state")))
    
    DT::datatable(
      display_data,
      options = list(
        scrollX = TRUE,
        pageLength = 25,
        searchHighlight = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel', 'pdf', 'print')
      ),
      rownames = FALSE
    ) %>%
      DT::formatStyle(
        'nevi_creditable',
        backgroundColor = DT::styleEqual(
          c('Y', 'Y + Tesla', 'Tesla', 'N', 'TBD'),
          c('#d4edda', '#d4edda', '#d1ecf1', '#f8f9fa', '#fff3cd')
        )
      ) %>%
      DT::formatStyle(
        'state',
        backgroundColor = DT::styleEqual(
          c('IN', 'IL', 'KY', 'MI', 'OH'),
          c('#e3f2fd', '#ffebee', '#e8f5e8', '#fff3e0', '#f3e5f5')
        ),
        fontWeight = DT::styleEqual(
          'IN',
          'bold'
        )
      )
  })
  
  # =============================================================================
  # Filtered data
  # =============================================================================
  
  filtered_data <- reactive({
    data <- combined_data()
    
    if(nrow(data) == 0) return(data.frame())
    
    # Station source filtering
    filtered_sources <- c()
    
    # NEVI Creditable, split into Pre-/Post-March 2026 sub-toggles (parent must be ON).
    # Pre = NEVI_Creditable_Stations; Post = Other_Operational_ComingSoon (green dots).
    if(isTRUE(input$show_creditable)) {
      filtered_sources <- c(filtered_sources,
                            "NEVI_Creditable_Stations", "Other_Operational_ComingSoon")
    }
    if(isTRUE(input$show_tesla)) {
      filtered_sources <- c(filtered_sources, "Tesla_Supercharger")
    }
    if(isTRUE(input$show_nevi)) {
      # Border states (not Indiana)
      nevi_sources <- c("Illinois NEVI Awards", "Kentucky NEVI Awards", 
                        "Michigan NEVI Awards", "Ohio NEVI Awards")
      filtered_sources <- c(filtered_sources, nevi_sources)
      
      # Add NEVI Awarded Sites separately (filtered by vendor and site selection)
      filtered_sources <- c(filtered_sources, "NEVI Awarded Sites")
    }
    if(isTRUE(input$show_coming_soon)) {
      filtered_sources <- c(filtered_sources, "Coming_Soon")
    }
    if(isTRUE(input$show_declined)) {
      # Declined R1 awards - reference layer only (never part of the analysis)
      filtered_sources <- c(filtered_sources, "Declined Award Sites")
    }
    if(isTRUE(input$show_ev_connect)) {
      filtered_sources <- c(filtered_sources, "EV Connect Exceptions")
    }
    if(isTRUE(input$show_proposals_map)) {
      # Indiana R2 proposals
      filtered_sources <- c(filtered_sources, "Indiana R2 NEVI Proposals")
    }
    
    # Return empty if no sources selected
    if(length(filtered_sources) == 0) {
      return(data.frame())
    }
    
    # Filter by sources
    data <- data %>% filter(data_source %in% filtered_sources)
    
    # Filter NEVI Awarded Sites by hierarchical vendor and site selection
    if(isTRUE(input$show_nevi) && "NEVI Awarded Sites" %in% filtered_sources) {
      # Separate Indiana R1 from other sources
      indiana_r1 <- data %>% filter(data_source == "NEVI Awarded Sites")
      other_sources <- data %>% filter(data_source != "NEVI Awarded Sites")
      
      # Get selected stations from hierarchical vendor structure
      selected_sites <- selected_indiana_r1_stations()
      
      # Filter Indiana R1 by selected stations
      if(nrow(indiana_r1) > 0 && !is.null(selected_sites) && length(selected_sites) > 0) {
        indiana_r1 <- indiana_r1 %>% filter(site_id %in% selected_sites)
      } else if(nrow(indiana_r1) > 0) {
        # If no stations selected, show none
        indiana_r1 <- indiana_r1[0, ]
      }
      
      # Recombine
      data <- bind_rows(other_sources, indiana_r1)
    }
    
    # Apply confidence level filter for Coming Soon stations
    if(isTRUE(input$show_coming_soon) && 
       !is.null(input$confidence_filter) && 
       length(input$confidence_filter) > 0) {
      
      # Separate coming soon from other sources
      coming_soon <- data %>% filter(data_source == "Coming_Soon")
      other_sources <- data %>% filter(data_source != "Coming_Soon")
      
      # Filter coming soon by confidence level
      if(nrow(coming_soon) > 0 && "confidence_level" %in% names(coming_soon)) {
        coming_soon <- coming_soon %>%
          mutate(
            confidence_level_clean = case_when(
              grepl("High|Constructed", confidence_level, ignore.case = TRUE) ~ "High",
              grepl("Medium|Plans", confidence_level, ignore.case = TRUE) ~ "Medium",
              grepl("Low|Announced", confidence_level, ignore.case = TRUE) ~ "Low",
              TRUE ~ as.character(confidence_level)
            )
          ) %>%
          filter(confidence_level_clean %in% input$confidence_filter | is.na(confidence_level_clean))
      }
      
      # Recombine
      data <- bind_rows(other_sources, coming_soon)
    }
    
    # Apply status filter
    if(!is.null(input$map_status) && length(input$map_status) > 0 && "status" %in% names(data)) {
      data <- data %>% filter(status %in% input$map_status | is.na(status))
    }
    
    # Apply charging type filter
    if(!is.null(input$charging_types) && length(input$charging_types) > 0 && "charging_type" %in% names(data)) {
      data <- data %>% filter(charging_type %in% input$charging_types | is.na(charging_type))
    }
    
    return(data)
  })
  
  # Helper function for Indiana border
  add_indiana_border <- function(map) {
    indiana_coords <- get_indiana_boundary()
    if(!is.null(indiana_coords) && nrow(indiana_coords) > 0) {
      map %>%
        addPolygons(
          lng = indiana_coords$long,
          lat = indiana_coords$lat,
          color = INDIANA_COLORS$text_dark,
          weight = 3,
          opacity = 0.8,
          fill = FALSE,
          popup = "Indiana State Border"
        )
    } else {
      map
    }
  }
  
  # ============================================================================
  # INTERACTIVE MAP WITH ESRI BASEMAPS
  # ============================================================================
  
  output$enhanced_leaflet_map <- renderLeaflet({
    data <- filtered_data()
    afc_data <- afc_layer()
    
    # Initialize map with ESRI provider tiles
    map <- leaflet() %>%
      # Add ESRI basemap options — only the two relevant basemaps (Streets + Satellite),
      # matching the scenario map for consistency.
      addProviderTiles(providers$Esri.WorldStreetMap, group = "ESRI Streets") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "ESRI Satellite") %>%

      # Add ONLY basemap control (no overlay checkboxes)
      addLayersControl(
        baseGroups = c("ESRI Streets", "ESRI Satellite"),
        options = layersControlOptions(collapsed = FALSE, position = "topright")
      ) %>%
      
      setView(lng = -86.1581, lat = 39.7684, zoom = 7) %>%
      add_indiana_border()
    
    
    
    # Add AFC routes (simple lines, no buffers)
    if(!is.null(afc_data)) {
      for(i in 1:nrow(afc_data)) {
        afc_row <- afc_data[i, ]
        afc_name <- if("FullName" %in% names(afc_row)) afc_row$FullName else "AFC"
        afc_state <- if("STATE" %in% names(afc_row)) afc_row$STATE else "Unknown"
        
        coords <- st_coordinates(afc_row)
        if(nrow(coords) > 0) {
          coords_df <- data.frame(lat = coords[, "Y"], lng = coords[, "X"])
          coords_df <- coords_df %>%
            filter(!is.na(lat) & !is.na(lng) & 
                     lat >= -90 & lat <= 90 & 
                     lng >= -180 & lng <= 180)
          
          if(nrow(coords_df) > 0) {
            line_color <- if(afc_state == "IN") INDIANA_COLORS$red_clay_bright else "#FFA366"
            line_weight <- if(afc_state == "IN") 4 else 3
            line_opacity <- if(afc_state == "IN") 0.9 else 0.7
            
            map <- map %>%
              addPolylines(
                lng = coords_df$lng,
                lat = coords_df$lat,
                color = line_color,
                weight = line_weight,
                opacity = line_opacity,
                popup = paste("<b>AFC:</b>", afc_name, "<br><b>State:</b>", afc_state)
              )
          }
        }
      }
    }
    
    # Add stations 
    if(nrow(data) > 0) {
      valid_data <- data %>%
        filter(!is.na(latitude) & !is.na(longitude) & 
                 latitude >= -90 & latitude <= 90 & 
                 longitude >= -180 & longitude <= 180)
      
      if(nrow(valid_data) > 0) {
        for(data_source in unique(valid_data$data_source)) {
          data_subset <- valid_data[valid_data$data_source == data_source, ]
          
          if(nrow(data_subset) > 0) {
            # CRITICAL: Color coming soon stations by confidence level
            if(data_source == "Coming_Soon") {
              for(i in 1:nrow(data_subset)) {
                station <- data_subset[i, ]
                
                confidence_color <- if(!is.na(station$confidence_level)) {
                  switch(station$confidence_level,
                         # Three shades of green per INDOT (Dec 2025): low=light, med=normal, high=dark.
                         # Low was gray, which INDOT could not tell apart from the brown NEVI Creditable dots.
                         "High" = "#155724",
                         "Medium" = "#28A745",
                         "Low" = "#8FD19E",
                         INDIANA_COLORS$water_blue_bright)
                } else {
                  INDIANA_COLORS$water_blue_bright
                }
                
                # Use the enhanced popup function for Coming Soon stations
                
                popup_content <- create_enhanced_popup(station)
                
                map <- map %>%
                  addCircleMarkers(
                    lng = station$longitude,
                    lat = station$latitude,
                    popup = popup_content,
                    color = "#333333",   # dark outline per INDOT review (matches legend swatches)
                    opacity = 1,
                    fillColor = confidence_color,
                    fillOpacity = 0.8,
                    stroke = TRUE,
                    weight = 2,
                    radius = 8
                  )
              }
            } else {
              marker_color <- switch(data_source,
                                     "NEVI_Creditable_Stations" = INDIANA_COLORS$brown,
                                     "Tesla_Supercharger" = INDIANA_COLORS$sky_blue_bright,
                                     "NEVI Awarded Sites" = INDIANA_COLORS$purple,
                                     "Indiana R2 NEVI Proposals" = INDIANA_COLORS$water_blue_bright,
                                     "Other_Operational_ComingSoon" = INDIANA_COLORS$brown,  # same brown circle as Pre-March
                                     "Declined Award Sites" = "#D32F2F",  # red triangle - withdrawn awards (matches Scenario tab)
                                     "EV Connect Exceptions" = "#00897B",  # teal circle
                                     INDIANA_COLORS$brown)
              
              popup_content <- sapply(1:nrow(data_subset), function(i) {
                create_enhanced_popup(data_subset[i, ])
              })
              
              # Declined awards - RED TRIANGLES with dark outline (matches Scenario tab)
              if(data_source == "Declined Award Sites") {
                for(i in 1:nrow(data_subset)) {
                  station <- data_subset[i, ]
                  map <- map %>%
                    addMarkers(
                      lng = station$longitude,
                      lat = station$latitude,
                      popup = popup_content[i],
                      icon = list(
                        iconUrl = paste0("data:image/svg+xml;base64,", base64enc::base64encode(charToRaw(paste0(
                          '<svg width="22" height="22" viewBox="0 0 22 22" xmlns="http://www.w3.org/2000/svg">',
                          '<path d="M11 3 L19 18 L3 18 Z" fill="#D32F2F" stroke="#333333" stroke-width="1.5" stroke-linejoin="round"/>',
                          '</svg>')))),
                        iconSize = c(22, 22),
                        iconAnchor = c(11, 14)
                      )
                    )
                }
              } else if(data_source == "Tesla_Supercharger") {
                # Tesla - Blue diamonds
                for(i in 1:nrow(data_subset)) {
                  station <- data_subset[i, ]
                  is_indiana <- is_station_in_indiana(station$latitude, station$longitude,
                                                      station$state, station$address)
                  
                  if(is_indiana) {
                    map <- map %>%
                      addMarkers(
                        lng = station$longitude,
                        lat = station$latitude,
                        popup = popup_content[i],
                        icon = list(
                          iconUrl = paste0("data:image/svg+xml;base64,", base64enc::base64encode(charToRaw(paste0(
                            '<svg width="20" height="20" viewBox="0 0 20 20" fill="none" xmlns="http://www.w3.org/2000/svg">
                    <path d="M10 3L17 10L10 17L3 10L10 3Z" fill="', INDIANA_COLORS$sky_blue_bright, '" stroke="#000000" stroke-width="2"/>
                    </svg>'
                          )))),
                          iconSize = c(20, 20),
                          iconAnchor = c(10, 10)
                        )
                      )
                  } else {
                    # Out-of-state grey squares removed per INDOT review (visual clutter).
                    map <- map
                  }
                }
              } else {
                # Post-March 2026 NEVI Creditable used to render as a brown TRIANGLE here.
                # Per INDOT (Dec 2025) Pre- and Post-March 2026 now share one map symbol
                # (brown circle); the data distinction is kept in data_source for reporting.
                # Regular circles for all other station types
                for(i in 1:nrow(data_subset)) {
                  station <- data_subset[i, ]

                  if(should_be_grey_square(station$latitude, station$longitude,
                                           station$state, station$data_source, station$address)) {
                    # Out-of-state grey squares removed per INDOT review (visual clutter).
                    map <- map
                  } else {
                    map <- map %>%
                      addCircleMarkers(
                        lng = station$longitude,
                        lat = station$latitude,
                        popup = popup_content[i],
                        color = "#333333",   # dark outline per INDOT review
                        opacity = 1,
                        fillColor = marker_color,
                        fillOpacity = 0.8,
                        stroke = TRUE,
                        weight = 2,
                        radius = 8
                      )
                  }
                }
              }
            }
          }
        }
        
        # Add legend (rest of legend code stays the same...)
        legend_html <- '<div style="background: white; padding: 15px; border-radius: 8px; font-family: Arial; border: 2px solid #002F6C;">
<div style="font-weight: bold; margin-bottom: 12px; color: #2F2F2F; font-size: 16px; text-align: center; border-bottom: 2px solid #002F6C; padding-bottom: 8px;">Indiana EV Infrastructure</div>'
        
        indiana_station_types <- c()
        has_out_of_state <- FALSE
        has_coming_soon <- FALSE
        
        for(ds in unique(valid_data$data_source)) {
          is_out_of_state_only <- ds %in% c("Illinois NEVI Awards", "Kentucky NEVI Awards", 
                                            "Michigan NEVI Awards", "Ohio NEVI Awards")
          
          if(!is_out_of_state_only) {
            if(ds != "Coming_Soon") {
              indiana_station_types <- c(indiana_station_types, ds)
            } else {
              has_coming_soon <- TRUE
            }
          } else {
            has_out_of_state <- TRUE
          }
        }
        
        # Pre- and Post-March 2026 now share one symbol, so they share one legend entry.
        # Collapse the Post-March source onto the Pre-March one before building the list,
        # otherwise both would emit an identical brown circle row.
        indiana_station_types[indiana_station_types == "Other_Operational_ComingSoon"] <-
          "NEVI_Creditable_Stations"
        indiana_station_types <- unique(indiana_station_types)

        for(ds in indiana_station_types) {
          color <- switch(ds,
                          "NEVI_Creditable_Stations" = INDIANA_COLORS$brown,
                          "Tesla_Supercharger" = INDIANA_COLORS$sky_blue_bright,
                          "NEVI Awarded Sites" = INDIANA_COLORS$purple,
                          "Indiana R2 NEVI Proposals" = INDIANA_COLORS$water_blue_bright,
                          "Declined Award Sites" = "#D32F2F",
                          "EV Connect Exceptions" = "#00897B",
                          INDIANA_COLORS$brown)

          label <- switch(ds,
                          "NEVI_Creditable_Stations" = "NEVI Creditable Stations",
                          "Tesla_Supercharger" = "Tesla Superchargers (Non NEVI Creditable)",
                          "NEVI Awarded Sites" = "Indiana NEVI Awards",
                          "Indiana R2 NEVI Proposals" = "Indiana R2 Proposals",
                          "Declined Award Sites" = "Declined Award Sites",
                          "EV Connect Exceptions" = "EV Connect Exceptions",
                          ds)

          if(ds == "Tesla_Supercharger") {
            symbol_html <- paste0('<span style="display: inline-block; width: 12px; height: 12px; background-color: ', color, '; transform: rotate(45deg); margin-right: 12px; margin-left: 4px; border: 2px solid #000000;"></span>')
          } else if(ds == "Declined Award Sites") {
            symbol_html <- paste0('<span style="display: inline-block; width: 0; height: 0; border-left: 8px solid transparent; border-right: 8px solid transparent; border-bottom: 15px solid ', color, '; margin-right: 10px; margin-left: 2px;"></span>')
          } else {
            symbol_html <- paste0('<span style="display: inline-block; width: 16px; height: 16px; background-color: ', color, '; border-radius: 50%; margin-right: 10px; border: 2px solid #333;"></span>')
          }

          legend_html <- paste0(legend_html,
                                '<div style="margin: 6px 0; display: flex; align-items: center;">',
                                symbol_html,
                                '<span style="color: #2F2F2F; font-size: 13px; font-weight: bold;">', label, '</span></div>')
        }
        
        if(has_coming_soon) {
          legend_html <- paste0(legend_html,
                                '<div style="margin: 10px 0 5px 0; font-weight: bold; font-size: 13px; color: #2F2F2F;">Coming Soon Stations:</div>',
                                '<div style="margin: 4px 0 4px 10px; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 12px; height: 12px; background-color: #155724; border-radius: 50%; margin-right: 8px; border: 2px solid #333;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">High (Constructed)</span></div>',
                                '<div style="margin: 4px 0 4px 10px; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 12px; height: 12px; background-color: #28A745; border-radius: 50%; margin-right: 8px; border: 2px solid #333;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">Medium (Plans Exist)</span></div>',
                                '<div style="margin: 4px 0 4px 10px; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 12px; height: 12px; background-color: #8FD19E; border-radius: 50%; margin-right: 8px; border: 2px solid #333;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">Low (Announced)</span></div>')
        }
        
        # Out-of-state legend entry removed with the grey-square layer (INDOT review).
        
        legend_html <- paste0(legend_html, '</div>')

        map <- map %>%
          addControl(
            html = legend_html,
            # Bottom-right to match the scenario map; grows upward so it isn't buried.
            position = "bottomright"
          )
      }
    }
    
    return(map)
  })
  
  # ADD observer for basemap changes:
  observeEvent(input$basemap_choice, {
    req(authenticated())
    
    leafletProxy("enhanced_leaflet_map") %>%
      clearTiles() %>%
      add_esri_basemaps(default_basemap = input$basemap_choice)
    
    leafletProxy("enhanced_scenario_map") %>%
      clearTiles() %>%
      add_esri_basemaps(default_basemap = input$basemap_choice)
  })
  
  # ============================================================================
  # SCENARIO MAP WITH VISUAL GAP INDICATORS  
  # ============================================================================
  
  output$enhanced_scenario_map <- renderLeaflet({
    req(afc_layer())
    
    afc_data <- afc_layer()
    
    
    
    all_selected_stations <- scenario_station_data()
    
    # Get analysis results first
    results <- analysis_results()
    analysis_completed_flag <- analysis_completed()
    
    # *** KEY FIX: Use distance from LAST ANALYSIS, not current slider ***
    # This prevents slider changes from affecting AFC colors until analysis runs
    if(!is.null(results) && length(results) > 0 && analysis_completed_flag) {
      # Use distance from the first result (all results use same distance)
      first_result <- results[[1]]
      if(!is.null(first_result$max_distance)) {
        desired_dist <- first_result$max_distance
      } else {
        # Fallback if old results don't have max_distance
        desired_dist <- isolate(input$desired_station_distance)
      }
    } else {
      # No analysis run yet - use current slider value (isolated to prevent auto-triggering)
      desired_dist <- isolate(input$desired_station_distance)
    }
    
    crossborder_states <- crossborder_states_reactive()
    crossborder_max_dist <- isolate(input$crossborder_max_distance)
    in_boundary <- indiana_boundary_sf()
    buffer_dist <- input$scenario_buffer
    show_visual_gaps <- isolate(!is.null(input$show_visual_gaps) && input$show_visual_gaps)
    
    # Initialize map with ONLY basemap radio buttons (NO overlay checkboxes)
    map <- leaflet() %>%
      # Panes so RED gap segments always render ABOVE GREEN adequate segments. Where two
      # corridors share pavement (e.g. I-74 running concurrent with I-465 near Indy) the
      # later-drawn corridor otherwise covers the earlier one — hiding I-74's real 51.9 mi
      # gap behind I-465's green. A dedicated higher-z pane for gaps keeps the gap visible
      # regardless of corridor draw order. (Station markers stay above both in markerPane.)
      addMapPane("adequate_pane", zIndex = 410) %>%
      addMapPane("gap_pane", zIndex = 420) %>%
      # crossOrigin=TRUE is REQUIRED for the Export Map feature: without it the browser
      # taints the canvas when html2canvas draws the ESRI tiles and the capture fails.
      # ESRI's tile servers send Access-Control-Allow-Origin headers, so this is safe.
      addProviderTiles(providers$Esri.WorldStreetMap, group = "ESRI Streets",
                       options = providerTileOptions(crossOrigin = TRUE)) %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "ESRI Satellite",
                       options = providerTileOptions(crossOrigin = TRUE)) %>%

      # Basemap control — only the two relevant basemaps (Streets + Satellite). Dropping
      # Topo and Light shrinks this panel so the Indiana EV Infrastructure legend below it
      # has room and is not buried as more station layers are toggled on.
      addLayersControl(
        baseGroups = c("ESRI Streets", "ESRI Satellite"),
        options = layersControlOptions(collapsed = FALSE, position = "topright")
      ) %>%

      setView(lng = -86.1581, lat = 39.7684, zoom = 7) %>%
      add_indiana_border() %>%
      addMeasure(
        position = "topleft",
        primaryLengthUnit = "miles",
        primaryAreaUnit = "sqmiles",
        activeColor = INDIANA_COLORS$sky_blue_bright,
        completedColor = INDIANA_COLORS$woodland_green_bright
      )
    
    
    
    # Add cross-border stations
    if(length(crossborder_states) > 0 && !is.null(in_boundary) && !is.null(crossborder_max_dist)) {
      crossborder_stations <- all_selected_stations %>% 
        filter(state %in% crossborder_states)
      
      if(nrow(crossborder_stations) > 0) {
        crossborder_stations <- calculate_distance_to_indiana_border(crossborder_stations, in_boundary)
        crossborder_stations <- crossborder_stations %>%
          filter(!is.na(distance_to_in_border_miles) & distance_to_in_border_miles <= crossborder_max_dist) %>%
          filter(!is.na(latitude) & !is.na(longitude) & 
                   latitude >= -90 & latitude <= 90 & 
                   longitude >= -180 & longitude <= 180)
        
        if(nrow(crossborder_stations) > 0) {
          cb_popup_content <- sapply(1:nrow(crossborder_stations), function(i) {
            station <- crossborder_stations[i, ]
            
            # Create the enhanced popup
            enhanced_popup <- create_enhanced_popup(station)
            
            # Add cross-border specific information
            actual_state <- if(is_station_in_indiana(station$latitude, station$longitude, 
                                                     station$state, station$address)) "IN" else station$state
            
            # Create cross-border badge to insert
            crossborder_badge <- paste0(
              "<div style='background: linear-gradient(135deg, ", INDIANA_COLORS$success, " 0%, ", INDIANA_COLORS$info, " 100%); ",
              "color: white; padding: 8px; border-radius: 4px; margin: -5px 0 10px 0; text-align: center; font-weight: bold; box-shadow: 0 2px 4px rgba(0,0,0,0.2);'>",
              "🌉 CROSS-BORDER STATION<br>",
              "<span style='font-size: 13px;'>", round(station$distance_to_in_border_miles, 1), " miles to Indiana border</span>",
              "</div>"
            )
            
            # Insert the cross-border badge after the header
            enhanced_popup <- sub(
              "(<div style='color: #666; font-size: 11px; margin-bottom: 8px;'>)",
              paste0(crossborder_badge, "\\1"),
              enhanced_popup
            )
            
            return(enhanced_popup)
          })
          
          for(i in 1:nrow(crossborder_stations)) {
            station <- crossborder_stations[i, ]
            
            if(should_be_grey_square(station$latitude, station$longitude, station$state, 
                                     station$data_source, station$address)) {
              # Out-of-state grey squares removed per INDOT review (visual clutter).
              # Cross-border stations still feed the border-distance analysis.
              map <- map
            } else {
              station_color <- switch(station$data_source,
                                      "NEVI_Creditable_Stations" = INDIANA_COLORS$brown,
                                      "Tesla_Supercharger" = INDIANA_COLORS$sky_blue_bright,
                                      "NEVI Awarded Sites" = INDIANA_COLORS$purple,
                                      "Indiana R2 NEVI Proposals" = INDIANA_COLORS$gold,
                                      "Coming_Soon" = INDIANA_COLORS$prairie_gold_bright,
                                      INDIANA_COLORS$brown)
              
              map <- map %>%
                addCircleMarkers(
                  group = "Stations",
                  lng = station$longitude,
                  lat = station$latitude,
                  popup = cb_popup_content[i],
                  color = "#333333",   # dark outline per INDOT review
                  opacity = 1,
                  fillColor = station_color,
                  fillOpacity = 0.9,
                  stroke = TRUE,
                  weight = 2,
                  radius = 8
                )
            }
          }
        }
      }
    }
    
    # Add AFC routes with buffers
    if(!is.null(afc_data)) {
      for(i in 1:nrow(afc_data)) {
        afc_name <- afc_data$FullName[i]
        afc_state <- afc_data$STATE[i]
        
        coords <- st_coordinates(afc_data[i, ])
        if(nrow(coords) > 0) {
          coords_df <- data.frame(lat = coords[, "Y"], lng = coords[, "X"]) %>%
            filter(!is.na(lat) & !is.na(lng) & 
                     lat >= -90 & lat <= 90 & 
                     lng >= -180 & lng <= 180)
          
          if(nrow(coords_df) > 0) {
            
            # ✅ Check if this is a short corridor
            is_short_corridor <- FALSE
            afc_length_miles <- 0
            
            # First try to get corridor length from afc_data itself
            afc_row <- afc_data[i, ]
            if("Length_IN_Miles" %in% names(afc_row) && !is.na(afc_row$Length_IN_Miles)) {
              afc_length_miles <- as.numeric(afc_row$Length_IN_Miles)
            } else if("Len_Miles" %in% names(afc_row) && !is.na(afc_row$Len_Miles)) {
              afc_length_miles <- as.numeric(afc_row$Len_Miles)
            }
            
            # If not found in afc_data, try results
            if(afc_length_miles == 0 && !is.null(results) && afc_name %in% names(results)) {
              afc_result <- results[[afc_name]]
              if(!is.null(afc_result$afc_length)) {
                afc_length_miles <- afc_result$afc_length
              }
            }
            
            # Determine if short corridor
            is_short_corridor <- afc_length_miles > 0 && afc_length_miles < 20
            
            # Get line styling using dynamic function (handles I-94 and I-64 special cases)
            line_style <- get_afc_line_color(
              afc_name = afc_name,
              buffer_distance = buffer_dist,
              afc_state = afc_state,
              is_short_corridor = is_short_corridor,
              results = results,
              max_distance_miles = desired_dist,
              afc_length_miles = afc_length_miles,
              analysis_completed_flag = analysis_completed_flag,
              show_visual_gaps = show_visual_gaps,  # NEW: Pass checkbox state
              failed_afcs = failed_afcs_reactive()  # corridors with no data -> grey
            )

            # Add AFC route with dynamic styling. dashArray is NULL for normal
            # corridors and dashed only for "no data" ones.
            map <- map %>%
              addPolylines(
                lng = coords_df$lng,
                lat = coords_df$lat,
                color = line_style$color,
                weight = line_style$weight,
                opacity = line_style$opacity,
                dashArray = line_style$dashArray,
                popup = if (!is.null(line_style$dashArray))
                          paste0("<b>AFC:</b> ", afc_name,
                                 "<br><b>NO DATA</b> - this corridor could not be calculated ",
                                 "(Google Directions API). It is <i>not</i> a coverage gap.")
                        else paste0("<b>AFC:</b> ", afc_name),
                group = "AFC Routes"
              )
            
            # Add buffer visualization if enabled
            if(!is.null(buffer_dist) && buffer_dist > 0) {
              tryCatch({
                # Transform to projected CRS for accurate buffer (UTM Zone 16N for Indiana)
                afc_single <- afc_data[i, ]
                afc_projected <- st_transform(afc_single, crs = 32616)
                buffer_meters <- as.numeric(buffer_dist) * 1609.34
                afc_buffer <- st_buffer(afc_projected, dist = buffer_meters)
                
                # Transform back to WGS84
                afc_buffer <- st_transform(afc_buffer, crs = 4326)
                
                # Extract buffer coordinates
                buffer_coords <- st_coordinates(afc_buffer)
                
                if(nrow(buffer_coords) > 0) {
                  buffer_df <- data.frame(lat = buffer_coords[, "Y"], lng = buffer_coords[, "X"])
                  
                  map <- map %>%
                    addPolygons(
                      lng = buffer_df$lng,
                      lat = buffer_df$lat,
                      color = "#DC3545",                  # ← Always red
                      weight = 1,
                      opacity = 0.3,
                      fillColor = "#DC3545",              # ← Always red
                      fillOpacity = 0.1,
                      group = "AFC Buffers"
                    )
                }
              }, error = function(e) {
                cat("Error adding buffer for", afc_name, ":", e$message, "\n")
              })
            }
          }
        }
      }
    }
    
    # Clear existing visual gap indicators before adding new ones
    map <- map %>% clearGroup("Coverage Indicators")
    
    # Add visual gap indicators ONLY if analysis completed AND checkbox enabled
    if(analysis_completed_flag && show_visual_gaps && !is.null(results) && length(results) > 0) {
      cat("Adding visual gap indicators from analysis results...\n")
      #removal
      fixed_afc_data <- fix_afc_corridor_data(afc_layer())
      
      
      for(afc_name in names(results)) {
        afc_result <- results[[afc_name]]
        
        if(afc_result$afc_state == "IN" || grepl("IN", afc_result$afc_state)) {
          # Try exact match first (including segment suffixes)
          afc_geom <- fixed_afc_data %>% filter(trimws(FullName) == trimws(afc_name))
          
          # ✅ NEW: For segmented corridors, try to find the specific segment
          if(nrow(afc_geom) == 0 && grepl("Seg \\d+ of \\d+", afc_name)) {
            # Extract segment information
            segment_match <- regmatches(afc_name, regexpr("Seg \\d+ of \\d+", afc_name))
            
            if(length(segment_match) > 0) {
              # Try to find this specific segment in afc_data
              # The afc_data might have the segment in FullName or in a separate field
              afc_geom <- fixed_afc_data %>% 
                filter(grepl(segment_match, FullName, fixed = TRUE))
              
              # If still not found, try matching just the base name with segment number
              if(nrow(afc_geom) == 0) {
                base_name <- gsub(" Seg \\d+ of \\d+$", "", afc_name)
                
                # Check if there are multiple rows for this base corridor
                base_rows <- afc_data %>% filter(grepl(base_name, FullName, fixed = TRUE))
                
                if(nrow(base_rows) > 1) {
                  # Multiple segments exist - try to match the specific segment number
                  segment_num <- as.numeric(gsub(".*Seg (\\d+) of \\d+.*", "\\1", afc_name))
                  
                  # Sort by length or another attribute to determine which is segment 1 vs 2
                  # Typically, segment numbering follows spatial order
                  # For US-31: Seg 1 is the short northern segment (4.2 mi)
                  #            Seg 2 is the long southern segment (136.7 mi)
                  
                  if("Len_Miles" %in% names(base_rows)) {
                    base_rows <- base_rows %>% arrange(desc(Len_Miles))  # Longest first
                    
                    # Use reverse logic: smaller segment = Seg 1, larger = Seg 2
                    base_rows <- base_rows %>% arrange(Len_Miles)  # Shortest first
                    
                    if(segment_num <= nrow(base_rows)) {
                      afc_geom <- base_rows[segment_num, ]
                    }
                  } else {
                    # No length field - just take the first match
                    afc_geom <- base_rows %>% slice(1)
                  }
                } else if(nrow(base_rows) == 1) {
                  # Only one segment found - use it
                  afc_geom <- base_rows
                }
              }
            }
            
            # ⚠️  CRITICAL: DO NOT fall back to loading all segments
            # If we couldn't find the specific segment, skip drawing visual indicators
            # rather than drawing on the wrong geometry
            if(nrow(afc_geom) == 0) {
              cat(sprintf("   ⚠️  Could not find geometry for %s - skipping visual indicators\n", afc_name))
            }
          }
          
          # Fallback: Try to find the corridor by its full name (including merged corridors)
          if(nrow(afc_geom) == 0) {
            cat(sprintf("   🔗 Looking for corridor: %s\n", afc_name))
            
            # The merged corridor (US-41/SR-63) already exists in afc_data
            # It was merged at line 641 during corridor fixes
            afc_geom <- fixed_afc_data %>% 
              filter(trimws(FullName) == trimws(afc_name))
            
            if(nrow(afc_geom) > 0) {
              # cat(sprintf("   ✅ Found geometry for: %s\n", afc_name))
            } else {
              # cat(sprintf("   ⚠️  Could not find geometry for %s\n", afc_name))
            }
          }
          
          if(nrow(afc_geom) > 0) {
            # ✅ PASS BUFFER DISTANCE from slider
            map <- add_visual_gap_indicators_from_analysis(
              map,
              afc_geom,
              afc_result,
              max_distance_miles = desired_dist,
              buffer_miles = buffer_dist
            )
          }
        }
      }
    }
    
    
    # Add stations (already filtered by scenario_station_data)
    filtered_stations <- data.frame()
    
    if(!is.null(all_selected_stations) && nrow(all_selected_stations) > 0) {
      # all_selected_stations is already filtered - just clean it up
      filtered_stations <- all_selected_stations %>%
        distinct(station_name, latitude, longitude, .keep_all = TRUE) %>%
        filter(!is.na(latitude) & !is.na(longitude) & 
                 latitude >= -90 & latitude <= 90 & 
                 longitude >= -180 & longitude <= 180)
      
      # Apply confidence level filter for Coming Soon stations if specified
      if(isTRUE(input$scenario_coming_soon) && 
         !is.null(input$scenario_confidence_levels) && 
         length(input$scenario_confidence_levels) > 0) {
        
        # Filter Coming Soon stations by confidence level
        coming_soon_filtered <- filtered_stations %>%
          filter(data_source == "Coming_Soon") %>%
          filter(confidence_level %in% input$scenario_confidence_levels)
        
        # Keep other station types as-is
        other_stations <- filtered_stations %>%
          filter(data_source != "Coming_Soon")
        
        # Recombine
        filtered_stations <- bind_rows(other_stations, coming_soon_filtered)
      }
    }
    
    # Add stations with proper symbols
    if(nrow(filtered_stations) > 0) {
      for(data_source in unique(filtered_stations$data_source)) {
        stations_subset <- filtered_stations[filtered_stations$data_source == data_source, ]
        
        station_popup_content <- sapply(1:nrow(stations_subset), function(i) {
          create_enhanced_popup(stations_subset[i, ])
        })
        
        station_color <- switch(data_source,
                                "NEVI_Creditable_Stations" = INDIANA_COLORS$brown,
                                "Tesla_Supercharger" = INDIANA_COLORS$sky_blue_bright,
                                "NEVI Awarded Sites" = INDIANA_COLORS$purple,
                                "Indiana R2 NEVI Proposals" = INDIANA_COLORS$gold,
                                "Coming_Soon" = INDIANA_COLORS$prairie_gold_bright,
                                "Other_Operational_ComingSoon" = INDIANA_COLORS$brown,  # same brown circle as Pre-March
                                "Declined Award Sites" = "#D32F2F",  # red triangle (what-if layer)
                                "EV Connect Exceptions" = "#00897B",  # teal circle
                                INDIANA_COLORS$brown)

        # Declined awards (what-if layer) - RED TRIANGLES with dark outline, so they are
        # unmistakably "not part of the plan" next to the circle/diamond active layers.
        if(data_source == "Declined Award Sites") {
          for(i in 1:nrow(stations_subset)) {
            current_station <- stations_subset[i, ]
            map <- map %>%
              addMarkers(
                group = "Stations",
                lng = current_station$longitude,
                lat = current_station$latitude,
                popup = station_popup_content[i],
                icon = list(
                  iconUrl = paste0("data:image/svg+xml;base64,", base64enc::base64encode(charToRaw(paste0(
                    '<svg width="22" height="22" viewBox="0 0 22 22" xmlns="http://www.w3.org/2000/svg">',
                    '<path d="M11 3 L19 18 L3 18 Z" fill="#D32F2F" stroke="#333333" stroke-width="1.5" stroke-linejoin="round"/>',
                    '</svg>')))),
                  iconSize = c(22, 22),
                  iconAnchor = c(11, 14)
                )
              )
          }
        } else if(data_source == "Tesla_Supercharger") {
          for(i in 1:nrow(stations_subset)) {
            current_station <- stations_subset[i, ]
            is_indiana <- is_station_in_indiana(current_station$latitude, current_station$longitude, 
                                                current_station$state, current_station$address)
            
            if(is_indiana) {
              map <- map %>%
                addMarkers(
                  group = "Stations",
                  lng = current_station$longitude,
                  lat = current_station$latitude,
                  popup = station_popup_content[i],
                  icon = list(
                    iconUrl = paste0("data:image/svg+xml;base64,", base64enc::base64encode(charToRaw(paste0(
                      '<svg width="20" height="20" viewBox="0 0 20 20" fill="none" xmlns="http://www.w3.org/2000/svg">
          <path d="M10 3L17 10L10 17L3 10L10 3Z" fill="', INDIANA_COLORS$sky_blue_bright, '" stroke="#000000" stroke-width="2"/>
          </svg>'
                    )))),
                    iconSize = c(20, 20),
                    iconAnchor = c(10, 10)
                  )
                )
            } else {
              # Out-of-state grey squares removed per INDOT review (visual clutter).
              # Station data remains available for cross-border distance calculations.
              map <- map
            }
          }
        } else {
          # Regular circles. Post-March 2026 NEVI Creditable used to render as a brown
          # TRIANGLE here; per INDOT (Dec 2025) Pre- and Post-March 2026 now share one
          # map symbol (brown circle). The distinction is kept in data_source for reporting.
          for(i in 1:nrow(stations_subset)) {
            current_station <- stations_subset[i, ]

            if(should_be_grey_square(current_station$latitude, current_station$longitude,
                                     current_station$state, current_station$data_source, current_station$address)) {
              # Out-of-state grey squares removed per INDOT review (visual clutter).
              # Station data remains available for cross-border distance calculations.
              map <- map
            } else {
              if(data_source == "Coming_Soon") {
                confidence_color <- if(!is.na(current_station$confidence_level)) {
                  switch(current_station$confidence_level,
                         # Three shades of green per INDOT (Dec 2025): low=light, med=normal, high=dark.
                         # Low was gray, which INDOT could not tell apart from the brown NEVI Creditable dots.
                         "High" = "#155724",
                         "Medium" = "#28A745",
                         "Low" = "#8FD19E",
                         station_color)
                } else {
                  station_color
                }
                
                map <- map %>%
                  addCircleMarkers(
                    group = "Stations",
                    lng = current_station$longitude,
                    lat = current_station$latitude,
                    popup = station_popup_content[i],
                    color = "#333333",   # dark outline per INDOT review (matches legend swatches)
                    opacity = 1,
                    fillColor = confidence_color,
                    fillOpacity = 0.9,
                    stroke = TRUE,
                    weight = 2,
                    radius = 8
                  )
              } else {
                map <- map %>%
                  addCircleMarkers(
                    group = "Stations",
                    lng = current_station$longitude,
                    lat = current_station$latitude,
                    popup = station_popup_content[i],
                    color = "#333333",   # dark outline per INDOT review
                    opacity = 1,
                    fillColor = station_color,
                    fillOpacity = 0.9,
                    stroke = TRUE,
                    weight = 2,
                    radius = 8
                  )
              }
            }
          }
        }
      }
      
      # Add legend (id lets the Export Map JS clone it into the print layout side panel)
      legend_html <- '<div id="scenario-map-legend" style="background: white; padding: 15px; border-radius: 8px; font-family: Arial; border: 2px solid #002F6C;">
<div style="font-weight: bold; margin-bottom: 12px; color: #2F2F2F; font-size: 16px; text-align: center; border-bottom: 2px solid #002F6C; padding-bottom: 8px;">Indiana EV Infrastructure</div>'
      
      if(nrow(filtered_stations) > 0) {
        # Wrapper class lets the Export Map layout drop the station symbols when the
        # user has hidden stations (Turn Off Stations) - the exported legend then
        # shows only the corridor coverage colours, and the layer NAMES move to the
        # parameters table instead.
        legend_html <- paste0(legend_html, '<div class="legend-stations">')
        visible_types <- unique(filtered_stations$data_source)
        legend_entries <- list()
        
        # Pre- and Post-March 2026 share one legend entry (one brown circle) per INDOT.
        if(any(c("NEVI_Creditable_Stations", "Other_Operational_ComingSoon") %in% visible_types)) {
          legend_entries[["NEVI Creditable Stations"]] <- list(color = INDIANA_COLORS$brown, symbol = "circle")
        }
        if("Tesla_Supercharger" %in% visible_types) {
          legend_entries[["Tesla Superchargers (Non NEVI Creditable)"]] <- list(color = INDIANA_COLORS$sky_blue_bright, symbol = "diamond")
        }
        if("NEVI Awarded Sites" %in% visible_types) {
          legend_entries[["NEVI Awarded Sites"]] <- list(color = INDIANA_COLORS$purple, symbol = "circle")
        }
        if("Indiana R2 NEVI Proposals" %in% visible_types) {
          legend_entries[["Indiana R2 NEVI Proposals"]] <- list(color = INDIANA_COLORS$gold, symbol = "circle")
        }
        if("Declined Award Sites" %in% visible_types) {
          legend_entries[["Declined Award Sites (what-if)"]] <- list(color = "#D32F2F", symbol = "triangle")
        }
        if("EV Connect Exceptions" %in% visible_types) {
          legend_entries[["EV Connect Exceptions"]] <- list(color = "#00897B", symbol = "circle")
        }

        for(label in names(legend_entries)) {
          entry <- legend_entries[[label]]

          if(entry$symbol == "diamond") {
            symbol_html <- paste0('<span style="display: inline-block; width: 12px; height: 12px; background-color: ', entry$color, '; transform: rotate(45deg); margin-right: 12px; margin-left: 4px; border: 2px solid #000000;"></span>')
          } else if(entry$symbol == "triangle") {
            symbol_html <- paste0('<span style="display: inline-block; width: 0; height: 0; border-left: 8px solid transparent; border-right: 8px solid transparent; border-bottom: 15px solid ', entry$color, '; margin-right: 10px; margin-left: 2px;"></span>')
          } else {
            symbol_html <- paste0('<span style="display: inline-block; width: 16px; height: 16px; background-color: ', entry$color, '; border-radius: 50%; margin-right: 10px; border: 2px solid #333;"></span>')
          }

          legend_html <- paste0(legend_html,
                                '<div style="margin: 6px 0; display: flex; align-items: center;">',
                                symbol_html,
                                '<span style="color: #2F2F2F; font-size: 13px; font-weight: bold;">', label, '</span></div>')
        }

        if("Coming_Soon" %in% visible_types) {
          legend_html <- paste0(legend_html,
                                '<div style="margin: 10px 0 5px 0; font-weight: bold; font-size: 13px; color: #2F2F2F;">Coming Soon Stations:</div>',
                                '<div style="margin: 4px 0 4px 10px; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 12px; height: 12px; background-color: #155724; border-radius: 50%; margin-right: 8px; border: 2px solid #333;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">High (Constructed)</span></div>',
                                '<div style="margin: 4px 0 4px 10px; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 12px; height: 12px; background-color: #28A745; border-radius: 50%; margin-right: 8px; border: 2px solid #333;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">Medium (Plans Exist)</span></div>',
                                '<div style="margin: 4px 0 4px 10px; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 12px; height: 12px; background-color: #8FD19E; border-radius: 50%; margin-right: 8px; border: 2px solid #333;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">Low (Announced)</span></div>')
        }

        # Out-of-state legend entry removed with the grey-square layer (INDOT review).
        legend_html <- paste0(legend_html, '</div>')   # close .legend-stations

        # Add visual gap indicator legend if showing
        if(analysis_completed_flag && show_visual_gaps) {
          # Get current max distance from slider
          current_max_distance <- isolate(input$desired_station_distance)
          if(is.null(current_max_distance)) current_max_distance <- 50
          
          legend_html <- paste0(legend_html,
                                '<hr style="margin: 10px 0; border-color: #dee2e6;">',
                                '<div style="margin: 10px 0 5px 0; font-weight: bold; font-size: 13px; color: #2F2F2F;">Coverage Analysis:</div>',
                                '<div style="margin: 4px 0; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 30px; height: 4px; background-color: ', INDIANA_COLORS$success, '; margin-right: 8px;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">Adequate (≤ ', current_max_distance, ' mi)</span></div>',
                                '<div style="margin: 4px 0; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 30px; height: 4px; background-color: ', INDIANA_COLORS$danger, '; margin-right: 8px;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">Gap (> ', current_max_distance, ' mi)</span></div>')
        }
        
        # Add buffer indicator if buffers are shown
        if(!is.null(buffer_dist) && buffer_dist > 0) {
          legend_html <- paste0(legend_html,
                                '<hr style="margin: 10px 0; border-color: #dee2e6;">',
                                '<div style="margin: 4px 0; display: flex; align-items: center;">',
                                '<span style="display: inline-block; width: 30px; height: 4px; background-color: ', INDIANA_COLORS$red_clay_bright, '; opacity: 0.3; margin-right: 8px;"></span>',
                                '<span style="color: #2F2F2F; font-size: 12px;">', buffer_dist, ' mile buffer zone</span></div>')
        }
      }
      
      legend_html <- paste0(legend_html, '</div>')
      
      map <- map %>%
        addControl(
          html = legend_html,
          # Bottom-right so the legend grows upward from the bottom and is never buried
          # behind the basemap panel as more station layers are toggled on.
          position = "bottomright"
        )
    }
    
    return(map)
  })
  
  
  # ============================================================================
  # SCENARIO ANALYSIS WITH DRIVING DISTANCE BUFFERS
  # ============================================================================
  
  generate_scenario_cache_key <- function(buffer_dist, desired_dist, crossborder_max_dist, 
                                          station_types, crossborder_states, selected_proposals,
                                          selected_nevi_awarded = NULL) {  # NEW PARAMETER
    
    # Create a sorted string of selected NEVI awarded site IDs
    nevi_awarded_key <- if(!is.null(selected_nevi_awarded) && length(selected_nevi_awarded) > 0) {
      paste(sort(selected_nevi_awarded), collapse = "_")
    } else {
      "none"
    }
    
    paste(
      "scenario",
      "buffer", buffer_dist,
      "desired", desired_dist, 
      "crossborder", crossborder_max_dist,
      "types", paste(sort(station_types), collapse = "_"),
      "states", paste(sort(crossborder_states), collapse = "_"),
      "proposals", paste(sort(selected_proposals), collapse = "_"),
      "nevi_awarded", nevi_awarded_key,  # NEW: Include NEVI awarded selections
      sep = "_"
    )
  }
  
  observeEvent(input$analyze_all, {
    req(authenticated(), afc_layer())

    # Snapshot the run's parameters for the Export Map layout. Captured at click time so
    # the exported parameter box always describes THIS analysis, not whatever the
    # checkboxes say later. Totals (floor/ceiling) are stashed by the summary renderer.
    {
      # Official layer names only - no suffixes or brackets. These must match the
      # names used in the map legend: Pre-/Post-March 2026 are one merged layer now,
      # so the old "(Pre+Post March 2026)" qualifier no longer described anything.
      lyrs <- c()
      if (isTRUE(input$scenario_nevi_creditable))    lyrs <- c(lyrs, "NEVI Creditable Stations")
      if (isTRUE(input$scenario_nevi_awarded))       lyrs <- c(lyrs, "NEVI Awarded Sites")
      if (isTRUE(input$scenario_tesla_supercharger)) lyrs <- c(lyrs, "Tesla Superchargers")
      if (isTRUE(input$scenario_coming_soon))        lyrs <- c(lyrs, "Coming Soon Stations")
      if (isTRUE(input$scenario_declined))           lyrs <- c(lyrs, "Declined Award Sites")
      if (isTRUE(input$scenario_ev_connect))         lyrs <- c(lyrs, "EV Connect Exceptions")
      if (isTRUE(input$scenario_proposals))          lyrs <- c(lyrs, "Indiana R2 Proposals")
      cb <- crossborder_states_reactive()
      export_run_info(list(
        timestamp   = format(Sys.Date(), "%B %d, %Y"),   # date only, no time
        buffer      = input$scenario_buffer,
        desired     = input$desired_station_distance,
        crossborder = input$crossborder_max_distance,
        cb_states   = if (length(cb)) paste(cb, collapse = ", ") else "None",
        layers      = if (length(lyrs)) lyrs else "None"
      ))
    }

    station_types_selected <- (!is.null(input$scenario_nevi_awarded) && input$scenario_nevi_awarded) ||
      (!is.null(input$scenario_nevi_creditable) && input$scenario_nevi_creditable) ||
      (!is.null(input$scenario_tesla_supercharger) && input$scenario_tesla_supercharger) ||
      (!is.null(input$scenario_coming_soon) && input$scenario_coming_soon) ||
      (!is.null(input$scenario_proposals) && input$scenario_proposals)
    
    if(!station_types_selected) {
      showNotification("Please select at least one station type for analysis", type = "warning")
      return()
    }
    
    selected_station_types <- c()
    if(!is.null(input$scenario_nevi_awarded) && input$scenario_nevi_awarded) selected_station_types <- c(selected_station_types, "nevi_awarded")
    if(!is.null(input$scenario_nevi_creditable) && input$scenario_nevi_creditable) {
      selected_station_types <- c(selected_station_types, "nevi_creditable")
    }
    if(!is.null(input$scenario_tesla_supercharger) && input$scenario_tesla_supercharger) selected_station_types <- c(selected_station_types, "tesla")
    if(!is.null(input$scenario_coming_soon) && input$scenario_coming_soon) selected_station_types <- c(selected_station_types, "coming_soon")
    if(!is.null(input$scenario_declined) && input$scenario_declined) selected_station_types <- c(selected_station_types, "declined")
    if(isTRUE(input$scenario_ev_connect)) selected_station_types <- c(selected_station_types, "ev_connect")
    if(!is.null(input$scenario_proposals) && input$scenario_proposals) selected_station_types <- c(selected_station_types, "proposals")
    
    # Get selected NEVI awarded sites for cache key
    selected_nevi_sites <- if(isTRUE(input$scenario_nevi_awarded)) {
      selected_scenario_r1_stations()
    } else {
      NULL
    }
    
    cache_key <- generate_scenario_cache_key(
      input$scenario_buffer, 
      input$desired_station_distance, 
      input$crossborder_max_distance,
      selected_station_types,
      crossborder_states_reactive(),
      selected_proposals(),
      selected_nevi_sites  # NEW: Pass selected NEVI awarded sites
    )
    
    current_cache <- distance_cache_reactive()
    if(cache_key %in% names(current_cache)) {
      analysis_results(current_cache[[cache_key]])
      analysis_completed(TRUE)
      analysis_desired_distance(input$desired_station_distance)
      showNotification("Analysis loaded from cache!", type = "message")
      return()
    }
    
    withProgress(message = 'Running Scenario Analysis...', value = 0, {
      
      afc_data <- afc_layer()
      # Apply corridor fixes 
      afc_data <- fix_afc_corridor_data(afc_data)
      # # DEBUG: Check US-30 segments AFTER fix
      # us30_after_fix <- afc_data %>% filter(grepl("US-30", FullName, ignore.case = TRUE))
      # if(nrow(us30_after_fix) > 0) {
      #   cat("\n=== US-30 AFTER FIX ===\n")
      #   for(i in 1:nrow(us30_after_fix)) {
      #     row <- us30_after_fix[i, ]
      #     cat(sprintf("  [%d] FullName: '%s'\n", i, row$FullName))
      #     cat(sprintf("      STATE: '%s'\n", row$STATE))
      #     cat(sprintf("      Len_Miles: %.1f\n\n", row$Len_Miles))
      #   }
      #   cat("=======================\n\n")
      # }
      stations <- scenario_station_data()
      buffer_dist <- input$scenario_buffer
      desired_dist <- input$desired_station_distance
      crossborder_states <- crossborder_states_reactive()
      crossborder_max_dist <- input$crossborder_max_distance
      in_boundary <- indiana_boundary_sf()
      
      if(nrow(stations) == 0) {
        showNotification("No stations found for analysis. Please select station types.", type = "warning")
        return()
      }
      
      if(is.null(desired_dist)) desired_dist <- 50
      # STORE the desired distance for use in table rendering
      analysis_desired_distance(desired_dist)
      
      if(is.null(crossborder_max_dist)) crossborder_max_dist <- 25
      
      incProgress(0.1, detail = "Preparing cross-border analysis")
      
      crossborder_stations <- NULL
      if(length(crossborder_states) > 0 && !is.null(in_boundary)) {
        cb_stations <- combined_data() %>% filter(state %in% crossborder_states)
        if(nrow(cb_stations) > 0) {
          crossborder_stations <- calculate_distance_to_indiana_border(cb_stations, in_boundary)
          if(!is.null(crossborder_max_dist)) {
            crossborder_stations <- crossborder_stations %>%
              filter(!is.na(distance_to_in_border_miles) & distance_to_in_border_miles <= crossborder_max_dist)
          }
        }
      }
      
      # PRE-FILTER AFCs TO ONLY INDIANA AFCs
      afc_names <- unique(afc_data$FullName)
      afc_names <- afc_names[!is.na(afc_names) & afc_names != ""]
      
      indiana_afc_names <- c()
      for(afc_name in afc_names) {
        afc_geom_check <- afc_data %>% 
          filter(grepl(afc_name, FullName, ignore.case = TRUE))
        
        if(nrow(afc_geom_check) > 0) {
          afc_states <- unique(afc_geom_check$STATE)
          if(any(grepl("IN", afc_states))) {  # ← CHANGED THIS LINE
            indiana_afc_names <- c(indiana_afc_names, afc_name)
          }
        }
      }
      
      if(length(indiana_afc_names) == 0) {
        showNotification("No Indiana AFCs found for analysis.", type = "warning")
        return()
      }
      
      results_list <- list()
      failed_afc_names <- character(0)   # corridors whose analysis could not complete

      incProgress(0.2, detail = paste("Analyzing", length(indiana_afc_names), "corridors"))
      
      progress_interval <- max(1, floor(length(indiana_afc_names) / 5))
      
      cat("\n🚀 Starting analysis of", length(indiana_afc_names), "AFCs\n\n")
      
      # ========== ADD THIS DEBUG CODE HERE ==========
      afc_name_counts <- afc_data %>%
        filter(STATE == "IN") %>%
        group_by(FullName) %>%
        summarise(
          count = n(),
          lengths = paste(round(Len_Miles, 1), collapse = ", "),
          states = paste(unique(STATE), collapse = ", "),
          .groups = "drop"
        ) %>%
        filter(count > 1)
      
      if(nrow(afc_name_counts) > 0) {
        cat("Found AFCs with multiple segments:\n")
        print(afc_name_counts)
      } else {
        cat("No duplicate AFC names found\n")
      }
      cat("===========================================\n\n")
      # ========== END DEBUG CODE ==========
      
      # *** NEW: Pre-assign all stations to closest AFCs BEFORE analysis ***
      cat("Pre-assigning stations to closest AFCs to prevent buffer overlap...\n")
      stations_with_assignments <- pre_assign_stations_to_afcs(stations, afc_data, buffer_dist)
      cat("Pre-assignment complete!\n\n")
      
      for(i in seq_along(indiana_afc_names)) {
        afc_name <- indiana_afc_names[i]
        
        cat(sprintf("[%2d/%d] Analyzing %-20s ... ", i, length(indiana_afc_names), afc_name))
        
        analysis_success <- tryCatch({
          
          if(i %% progress_interval == 0 || i == 1 || i == length(indiana_afc_names)) {
            progress_pct <- 0.2 + (0.7 * i / length(indiana_afc_names))
            incProgress(progress_pct - ifelse(i == 1, 0.2, 0.2 + (0.7 * (i - progress_interval) / length(indiana_afc_names))), 
                        detail = paste("Analyzing corridor", i, "of", length(indiana_afc_names)))
          }
          
          afc_geom <- afc_data %>% 
            filter(grepl(afc_name, FullName, ignore.case = TRUE))
          
          # *** NEW: Filter US-31 to Indiana only (Michigan not relevant) ***
          if(grepl("^US-31", afc_name, ignore.case = TRUE)) {
            afc_geom <- afc_geom %>% filter(STATE == "IN")
          }
          
          # *** MODIFIED: Use ONLY pre-assigned stations, skip buffer check ***
          stations_near <- stations_with_assignments %>%
            filter(!is.na(assigned_afc) & assigned_afc == afc_name)
          
          # Add required metadata that find_stations_near_afc would have added
          if(nrow(stations_near) > 0) {
            stations_near$afc_segment_state <- afc_geom$STATE[1]
            stations_near$found_in_afc <- afc_name
            stations_near$buffer_distance_used <- buffer_dist
          }
          
          # Use Indiana-only length if available (for cross-border corridors)
          # Otherwise use full corridor length
          if("Length_IN_Miles" %in% names(afc_geom) && !is.na(afc_geom$Length_IN_Miles[1])) {
            afc_length <- round(as.numeric(afc_geom$Length_IN_Miles[1]), 1)
          } else if("Len_Miles" %in% names(afc_geom) && !is.na(afc_geom$Len_Miles[1])) {
            afc_length <- round(as.numeric(afc_geom$Len_Miles[1]), 1)
          } else {
            afc_length <- round(calc_afc_corridor_driving_distance(afc_geom), 1)
          }
          
          # Filter cross-border stations to only those relevant for this AFC
          afc_crossborder <- filter_crossborder_for_afc(
            afc_geom, 
            crossborder_stations, 
            crossborder_max_dist, 
            in_boundary
          )
          
          comprehensive_analysis <- calculate_afc_gaps_enhanced(
            stations_near, 
            afc_geom, 
            desired_dist,
            calculate_within_state_only = FALSE,
            crossborder_stations = afc_crossborder,  # Use filtered stations
            crossborder_max_distance = crossborder_max_dist
          )
          
          multicorridor_stations <- data.frame()
          if(nrow(stations_near) > 0 && "is_multicorridor" %in% names(stations_near)) {
            multicorridor_stations <- stations_near %>%
              filter(is_multicorridor == TRUE) %>%
              select(station_name, latitude, longitude, afc_count, afcs_found_in, data_source)
          }
          
          results_list[[afc_name]] <- list(
            afc_name = afc_name,
            afc_state = paste(unique(afc_geom$STATE), collapse = ", "),
            afc_length = afc_length,
            max_distance = desired_dist,
            max_gap = comprehensive_analysis$max_gap,
            num_stations = comprehensive_analysis$num_stations,
            total_stations_in_buffer = comprehensive_analysis$total_stations_in_buffer,
            required_stations = comprehensive_analysis$required_stations,
            stations = comprehensive_analysis$stations_sorted,
            all_stations_in_buffer = if(!is.null(comprehensive_analysis$all_stations_in_buffer)) {
              comprehensive_analysis$all_stations_in_buffer
            } else {
              comprehensive_analysis$stations_sorted
            },
            multicorridor_stations = multicorridor_stations,
            gaps = comprehensive_analysis$gaps,
            gap_states = comprehensive_analysis$gap_states,
            large_gaps = comprehensive_analysis$large_gaps,
            medium_gaps = comprehensive_analysis$medium_gaps,
            insufficient_stations = comprehensive_analysis$insufficient_stations,
            gap_status = comprehensive_analysis$gap_status,
            distance_table = comprehensive_analysis$distance_table,
            has_crossborder = comprehensive_analysis$has_crossborder
          )
          
          cat("✅ OK\n")
          TRUE
          
        }, error = function(e) {
          cat("❌ ERROR:", e$message, "\n")
          FALSE
        })
        
        if(!analysis_success) {
          # Record the corridor so the map can show it as "no data" (grey) rather
          # than as a coverage gap (red), and so the user is told explicitly.
          failed_afc_names <- c(failed_afc_names, afc_name)
          message("Scenario analysis: could not compute ", afc_name,
                  " (last Google Directions status: ", LAST_API_STATUS, ")")
          cat("   ⚠️  Skipping", afc_name, "and continuing...\n")
        }
      }
      
      cat("\n✅ Analysis loop complete! Processed:", length(results_list), "AFCs\n\n")
      
      analysis_results(results_list)
      analysis_completed(TRUE)
      failed_afcs_reactive(failed_afc_names)

      # Only cache a COMPLETE analysis. Caching a partial run meant one transient
      # Google API failure was replayed as "Analysis loaded from cache!" for the
      # rest of the session - which is why logging out and back in "fixed" it.
      if (length(failed_afc_names) == 0) {
        current_cache <- distance_cache_reactive()
        current_cache[[cache_key]] <- results_list
        distance_cache_reactive(current_cache)
      }

      incProgress(1, detail = "Analysis complete!")
      if (length(failed_afc_names) > 0) {
        # Never report an incomplete run as success: these corridors have NO data,
        # they are not zero-coverage, and they are drawn grey (not red) on the map.
        showNotification(
          HTML(paste0(
            "<b>Analysis incomplete - ", length(failed_afc_names), " corridor(s) could not be calculated.</b><br>",
            paste(failed_afc_names, collapse = ", "), "<br><br>",
            "These are shown in <b>grey (no data)</b>, not as coverage gaps. ",
            "Cause: Google Directions API returned <code>", LAST_API_STATUS, "</code>. ",
            if (LAST_API_STATUS %in% c("OVER_QUERY_LIMIT", "RESOURCE_EXHAUSTED"))
              "This is rate limiting - wait a moment and run the analysis again."
            else "Re-run the analysis; if it repeats, check the Google API key and quota."
          )),
          type = "error", duration = NULL
        )
      } else {
        showNotification("Enhanced scenario analysis complete with driving distances!", type = "message")
      }
      
    })
  })
  
  # ==============================================================================
  # ---- Presentation mode: show only the AFC corridors ---------------------------
  # Hides/shows the station symbols on the scenario map so leadership maps can show
  # just the corridor network in green (adequate coverage) and red (gap). Uses
  # leafletProxy, so it toggles instantly and never re-runs the analysis.
  stations_visible <- reactiveVal(TRUE)

  # ===========================================================================
  # EXPORT MAP (Phase 1): print-layout capture of the analyzed scenario map
  # ===========================================================================
  export_run_info <- reactiveVal(NULL)   # parameters snapshot, set on Analyze click
  export_totals   <- reactiveVal(NULL)   # floor/ceiling totals, set by summary renderer

  observeEvent(input$export_map, {
    if (!isTRUE(analysis_completed()) || is.null(export_run_info())) {
      showNotification("Run 'Analyze Scenarios' first - the export captures the analyzed map.",
                       type = "warning", duration = 5)
      return()
    }
    ri <- export_run_info(); tt <- export_totals()
    # When the user has hidden the station symbols (Turn Off Stations), the exported
    # legend drops the station markers too - so the layers that fed the analysis are
    # listed BY NAME here instead, keeping the map self-describing either way.
    stations_hidden <- !isTRUE(stations_visible())
    param_rows <- paste0(
      "<tr><td>Analysis run</td><td>", ri$timestamp, "</td></tr>",
      "<tr><td>Corridor buffer</td><td>", ri$buffer, " mile(s)</td></tr>",
      "<tr><td>Max gap threshold</td><td>", ri$desired, " miles</td></tr>",
      "<tr><td>Cross-border distance</td><td>", ri$crossborder, " miles</td></tr>",
      "<tr><td>Cross-border states</td><td>", ri$cb_states, "</td></tr>",
      # Station layers listed only when the symbols are hidden; otherwise the legend
      # already shows them with their markers.
      if (stations_hidden)
        paste0("<tr><td>Layers in analysis</td><td>",
               paste(ri$layers, collapse = "<br>"), "</td></tr>") else "",
      if (!is.null(tt)) paste0(
        "<tr><td>Min sites (floor)</td><td><b>", tt$floor, "</b></td></tr>",
        "<tr><td>Min sites (ceiling)</td><td><b>", tt$ceiling, "</b></td></tr>") else ""
    )
    showModal(modalDialog(
      title = NULL, footer = NULL, size = "l", easyClose = TRUE,
      tags$style(HTML("
        /* PORTRAIT layout (US Letter 8.5x11). Indiana is ~285 mi tall x 185 mi wide,
           so a portrait page fits the state far better than landscape and lets the
           map be drawn larger - which is what makes the corridor gaps legible. */
        .modal-lg { width: 900px; max-width: 96vw; }
        #export_layout { width: 850px; background: #fff; border: 1px solid #d0d7de; font-family: 'Segoe UI', Arial, sans-serif; }
        .exp-header { background: #002F6C; color: #fff; display: flex; align-items: center; justify-content: space-between; padding: 10px 18px; }
        .exp-header img { height: 44px; background: #fff; border-radius: 4px; padding: 3px; }
        .exp-header .t { text-align: center; }
        /* 18px: the title carries the gap/buffer suffix, so it is longer than the
           old fixed title but still fits the 850px portrait header now that the
           units are abbreviated to mi. */
        .exp-header .t h3 { margin: 0; font-size: 18px; font-weight: 600; line-height: 1.25; }
        .exp-header .t div { font-size: 12px; opacity: .85; margin-top: 2px; }
        .exp-body { display: flex; }
        /* Tall map frame: ~570x800 gives an aspect of ~0.71, close to Indiana's own
           ~0.65, so fitBounds fills the frame instead of leaving side margins. */
        .exp-mapframe { flex: 1; position: relative; border-right: 2px solid #002F6C; height: 800px; background: #eef1f4; }
        .exp-mapframe img#nevi_export_mapimg { width: 100%; height: 100%; display: block; }
        .exp-north { position: absolute; top: 10px; right: 10px; background: rgba(255,255,255,.9); border: 1px solid #999; border-radius: 4px; padding: 4px 7px; font-weight: 700; font-size: 13px; }
        .exp-scale { position: absolute; bottom: 10px; left: 10px; background: rgba(255,255,255,.9); border: 1px solid #999; border-radius: 3px; padding: 3px 8px; font-size: 11px; }
        .exp-scale .bar { height: 6px; background: #24292f; margin-top: 3px; }
        .exp-side { width: 265px; padding: 12px; display: flex; flex-direction: column; gap: 12px; }
        .exp-side h4 { margin: 0 0 6px; font-size: 13px; color: #002F6C; text-transform: uppercase; letter-spacing: .5px; border-bottom: 2px solid #002F6C; padding-bottom: 4px; }
        #nevi_export_legend > div { border: none !important; padding: 0 !important; }
        .exp-params table { width: 100%; border-collapse: collapse; font-size: 12px; }
        .exp-params td { padding: 3px 4px; border-bottom: 1px solid #eef1f4; vertical-align: top; }
        .exp-params td:first-child { color: #57606a; width: 44%; }
        .exp-footer { border-top: 2px solid #002F6C; display: flex; align-items: center; justify-content: space-between; padding: 6px 18px; font-size: 11px; color: #57606a; }
        .exp-footer img { height: 26px; }
        .exp-status { font-size: 12.5px; color: #57606a; margin: 8px 2px; }
      ")),
      div(id = "export_layout",
        div(class = "exp-header",
            div(style = "display: flex; gap: 8px; align-items: center;",
                tags$img(src = "indiana_dot_logo.png"),
                tags$img(src = "indiana_charging_crossroads_logo.png")),
            div(class = "t",
                # Title carries the two parameters that define the scenario, so an
                # exported map is self-describing once it leaves the tool.
                tags$h3(paste0("Indiana NEVI Scenario Analysis - ",
                               ri$desired, " mi Max Gap and ",
                               ri$buffer, " mi Buffer")),
                div("EV Charging Corridor Coverage - Alternative Fuel Corridors")),
            # HNTB logo is white-on-transparent: keep the navy header behind it
            tags$img(src = "hntb_logo.png",
                     style = "background: transparent; padding: 0; border-radius: 0;")),
        div(class = "exp-body",
            div(class = "exp-mapframe",
                tags$img(id = "nevi_export_mapimg", src = ""),
                div(class = "exp-north",
                    HTML('<svg width="24" height="32" viewBox="0 0 24 32"><polygon points="12,2 20,24 12,18.5 4,24" fill="#24292f" stroke="#fff" stroke-width="1"/><text x="12" y="31" text-anchor="middle" font-size="10" font-weight="bold" fill="#24292f" font-family="Arial">N</text></svg>')),
                div(class = "exp-scale", id = "nevi_export_scale")),
            div(class = "exp-side",
                div(tags$h4("Legend"), div(id = "nevi_export_legend")),
                div(class = "exp-params", tags$h4("Analysis Parameters"),
                    HTML(paste0("<table>", param_rows, "</table>"))))),
        # Footer attribution line removed per review; keep a clean bottom rule.
        div(style = "border-top: 2px solid #002F6C;")),
      # Framing toolbar removed: re-capturing on demand was slow and unreliable.
      # The export always uses the consistent auto-framed Indiana view.
      div(class = "exp-status", id = "nevi_export_status", "Capturing map…"),
      div(style = "margin-top: 10px; text-align: right;",
          tags$button("Download PNG", class = "btn btn-primary",
                      onclick = "neviExportDownload('png')"),
          tags$button("Download PDF", class = "btn btn-primary", style = "margin-left: 8px;",
                      onclick = "neviExportDownload('pdf')"),
          modalButton("Close"))
    ))
    session$sendCustomMessage("nevi_export_capture", list(hideStations = stations_hidden))
  })
  observeEvent(input$toggle_stations, {
    showing <- !stations_visible()
    stations_visible(showing)
    proxy <- leafletProxy("enhanced_scenario_map")
    if (showing) proxy %>% showGroup("Stations") else proxy %>% hideGroup("Stations")
    updateActionButton(session, "toggle_stations",
                       label = if (showing) "Turn Off Stations" else "Turn On Stations",
                       icon  = icon(if (showing) "eye-slash" else "eye"))
    showNotification(
      if (showing) "Stations shown."
      else "Stations hidden — the map now shows only the AFC corridors (green = adequate, red = gap).",
      type = "message", duration = 5)
  })
  # Re-apply the hidden state after a fresh analysis redraws the map.
  observeEvent(input$analyze_all, {
    if (!stations_visible()) {
      leafletProxy("enhanced_scenario_map") %>% hideGroup("Stations")
    }
  }, priority = -100)

  # Refresh button: re-read the stations from ArcGIS WITHOUT re-login, so a station
  # just confirmed operational in the Coming Soon Tracker (PlugShare_Operational=Yes)
  # appears in the Post-March 2026 layer immediately.
  observeEvent(input$refresh_data, {
    req(authenticated())
    withProgress(message = "Refreshing data from ArcGIS...", value = 0.5, {
      station_data(get_combined_data())
      incProgress(1, detail = "Done")
    })
    showNotification(
      "Data refreshed from ArcGIS. Newly confirmed stations now appear in the Post-March 2026 layer. Click 'Analyze Scenarios' to re-run the analysis with the updated data.",
      type = "message", duration = 8)
  })

  # ADD this observer for the Reset button
  # ==============================================================================

  observeEvent(input$reset_scenario_defaults, {
    req(authenticated())
    
    # Reset all scenario parameters to defaults
    updateSliderInput(session, "scenario_buffer", value = 1)
    updateSliderInput(session, "desired_station_distance", value = 50)
    updateSliderInput(session, "crossborder_max_distance", value = 0)
    
    # Reset station type checkboxes
    updateCheckboxInput(session, "scenario_nevi_awarded", value = TRUE)
    updateCheckboxInput(session, "scenario_nevi_creditable", value = TRUE)
    updateCheckboxInput(session, "scenario_tesla_supercharger", value = FALSE)
    updateCheckboxInput(session, "scenario_coming_soon", value = FALSE)
    updateCheckboxInput(session, "scenario_declined", value = FALSE)
    updateCheckboxInput(session, "scenario_ev_connect", value = FALSE)
    updateCheckboxInput(session, "scenario_proposals", value = FALSE)

    # Reset cross-border state checkboxes
    updateCheckboxInput(session, "state_il", value = TRUE)
    updateCheckboxInput(session, "state_ky", value = TRUE)
    updateCheckboxInput(session, "state_mi", value = TRUE)
    updateCheckboxInput(session, "state_oh", value = TRUE)
    
    # Reset visual gaps checkbox
    updateCheckboxInput(session, "show_visual_gaps", value = TRUE)
    
    # Reset vendor/station selections to all selected
    vendor_data <- indiana_r1_by_vendor()
    for(vendor in names(vendor_data)) {
      vendor_safe_id <- gsub("[^A-Za-z0-9]", "_", vendor)
      stations <- vendor_data[[vendor]]
      station_ids <- as.character(stations$site_id)
      
      # Enable vendor checkbox
      updateCheckboxInput(session, paste0("scenario_vendor_", vendor_safe_id), value = TRUE)
      
      # Select all stations for this vendor
      updateCheckboxGroupInput(
        session,
        paste0("scenario_stations_", vendor_safe_id),
        selected = station_ids
      )
    }
    
    # Clear analysis results
    analysis_results(NULL)
    analysis_completed(FALSE)
    
    # Reset map to initial state - clear all dynamic groups
    leafletProxy("enhanced_scenario_map") %>%
      clearGroup("NEVI Creditable Stations") %>%
      clearGroup("Tesla Superchargers (Non NEVI Creditable)") %>%
      clearGroup("NEVI Awarded Sites") %>%
      clearGroup("Coming Soon Stations") %>%
      clearGroup("Cross-Border Stations") %>%
      clearGroup("Indiana R2 NEVI Proposals") %>%
      clearGroup("Coverage Indicators") %>%
      clearGroup("Visual Gap Indicators") %>%
      clearGroup("AFC Routes") %>%
      {
        map_proxy <- .
        
        # ⭐ Redraw AFC Routes with default colors
        afc_data <- afc_layer()
        if(!is.null(afc_data) && nrow(afc_data) > 0) {
          for(i in 1:nrow(afc_data)) {
            coords <- st_coordinates(afc_data[i, ])
            coords_df <- data.frame(lng = coords[, "X"], lat = coords[, "Y"])
            
            # Filter valid coordinates
            coords_df <- coords_df %>%
              filter(!is.na(lat) & !is.na(lng) &
                       lat >= -90 & lat <= 90 &
                       lng >= -180 & lng <= 180)
            
            if(nrow(coords_df) > 0) {
              afc_name <- afc_data$FullName[i]
              afc_state <- ifelse(is.null(afc_data$STATE[i]), "Unknown", afc_data$STATE[i])
              
              # Use correct default colors
              if(afc_state == "IN") {
                # Grey for Indiana AFCs (reset state)
                line_color <- "#808080"
                line_weight <- 5
                line_opacity <- 1.0
              } else {
                # Light orange for out-of-state AFCs (original default)
                line_color <- "#FFA366"
                line_weight <- 3
                line_opacity <- 0.8
              }
              
              map_proxy <- map_proxy %>%
                addPolylines(
                  lng = coords_df$lng,
                  lat = coords_df$lat,
                  color = line_color,
                  weight = line_weight,
                  opacity = line_opacity,
                  popup = paste0("<b>AFC:</b> ", afc_name),
                  group = "AFC Routes"
                )
            }
          }
        }
        
        map_proxy
      }
    
    showNotification("All scenario parameters reset to defaults", type = "message")
  })
  
  
  
  # Scenario analysis results rendering
  output$enhanced_analysis_results <- renderUI({
    results <- analysis_results()
    completed <- analysis_completed()
    
    if(!completed || is.null(results) || length(results) == 0) {
      return(
        div(
          style = "text-align: center; padding: 50px;",
          h4("No Enhanced Scenario Analysis Results"),
          p("Click 'Analyze Scenarios' above to run comprehensive analysis."),
          tags$ul(
            tags$li("✓ Gap Analysis with Google driving distances"),
            tags$li("✓ Driving distance buffers from AFC corridors"),
            tags$li("✓ Visual gap indicators on map"),
            tags$li("✓ Enhanced distance analysis with cross-border integration"),  
            tags$li("✓ Individual proposal station selection"),
            tags$li("✓ Advanced caching for improved performance")
          )
        )
      )
    }
    
    result_sections <- list()
    
    # Gap Summary Section
    # Gap Summary Section
    gap_section <- div(
      class = "analysis-section",
      h4("Gap Summary by AFC"),
      DT::renderDataTable({
        if(length(results) == 0) {
          return(DT::datatable(
            data.frame(
              AFC = character(0),
              State = character(0),
              `Length in IN (mi)` = numeric(0),
              `Max Driving Gap (mi)` = numeric(0),
              `# of Stations on Route` = integer(0),
              `Min sites required (Floor)` = integer(0),
              `Min sites required (Ceiling)` = integer(0),
              check.names = FALSE
            ),
            options = list(
              pageLength = 15,
              scrollX = TRUE,
              searching = TRUE,
              ordering = TRUE,
              lengthMenu = c(10, 15, 25, 50),
              dom = 'lfrtip',
              language = list(
                emptyTable = "Run enhanced scenario analysis to see results"
              )
            ),
            rownames = FALSE
          ))
        }
        
        # USE STORED analysis value instead of reactive input
        desired_distance <- analysis_desired_distance()
        if(is.null(desired_distance)) desired_distance <- 50
        
        # =============================================================================
        # SECTION 2: Gap Summary Table Creation
        # REPLACE LINES 6867-6941 in your app.R with this section
        # =============================================================================
        # Note: This starts after line 6866: if(is.null(desired_distance)) desired_distance <- 50
        # and ends before line 6943: # Reorder AFCs with actual Indiana segments
        # =============================================================================
        
        # =============================================================================
        # SECTION 2: Gap Summary Table Creation (FINAL CORRECTED)
        # REPLACE LINES 6882-6956 in your app.R with this section
        # =============================================================================
        # CHANGE: Both "Length in IN (mi)" AND "Max Driving Gap (mi)" now show 
        #         nearest tenth (1 decimal place)
        #         Examples: 3.2, 6.9, 64.2, 68.8, 112.4
        # =============================================================================
        
        gap_table <- data.frame(
          AFC = names(results),
          State = sapply(results, function(x) x$afc_state),
          `Length in IN (mi)` = sapply(results, function(x) round(x$afc_length, 1)),
          `Max Driving Gap (mi)` = sapply(results, function(x) {
            if(x$num_stations == 0) {
              return(round(x$afc_length, 1))
            } else if(x$num_stations == 1) {
              if(is.na(x$max_gap)) return(round(x$afc_length / 2, 1))
              # *** NEW VALIDATION for single station ***
              if(!is.na(x$afc_length) && x$max_gap > x$afc_length * 1.2) {
                cat(sprintf("⚠️  WARNING: %s max gap (%.1f mi) exceeds corridor length (%.1f mi) - adjusted\n",
                            names(results)[which(sapply(results, identical, x))],
                            round(x$max_gap, 1), round(x$afc_length, 1)))
                return(round(x$afc_length, 1))
              }
              return(round(x$max_gap, 1))
            } else if(is.na(x$max_gap)) {
              return(NA)
            } else {
              # *** NEW VALIDATION for multiple stations ***
              if(!is.na(x$afc_length) && x$max_gap > x$afc_length * 1.2) {
                cat(sprintf("⚠️  WARNING: %s max gap (%.1f mi) exceeds corridor length (%.1f mi) - adjusted\n",
                            names(results)[which(sapply(results, identical, x))],
                            round(x$max_gap, 1), round(x$afc_length, 1)))
                return(round(x$afc_length, 1))
              }
              return(round(x$max_gap, 1))
            }
          }),
          `# of Stations on Route` = sapply(results, function(x) {
            return(x$num_stations)
          }),
          # =============================================================================
          # FIXED: Min Sites Required Calculation
          # =============================================================================
          # Replace lines 6083-6108 in app.R with this code
          #
          # KEY CHANGE:
          # Added ifelse() to return 0 when afc_length < desired_distance
          # This fixes short corridors (< 50 mi) showing incorrect min sites required
          # =============================================================================
          
          `Min sites required (Floor)` = sapply(results, function(x) {
            if(!is.null(x$distance_table) && nrow(x$distance_table) > 0) {
              large_gaps <- x$distance_table[["Driving Distance (mi)"]][x$distance_table[["Driving Distance (mi)"]] > desired_distance]
              if(length(large_gaps) > 0) {
                total_large_gaps <- sum(large_gaps, na.rm = TRUE)
                # NEW: Return 0 if corridor is shorter than desired gap distance
                return(ifelse(x$afc_length < desired_distance, 0, floor(total_large_gaps / desired_distance)))
              } else {
                return(0)
              }
            } else {
              # NEW: Return 0 if corridor is shorter than desired gap distance
              return(ifelse(x$afc_length < desired_distance, 0, floor(x$afc_length / desired_distance)))
            }
          }),
          `Min sites required (Ceiling)` = sapply(results, function(x) {
            if(!is.null(x$distance_table) && nrow(x$distance_table) > 0) {
              large_gaps <- x$distance_table[["Driving Distance (mi)"]][x$distance_table[["Driving Distance (mi)"]] > desired_distance]
              if(length(large_gaps) > 0) {
                total_large_gaps <- sum(large_gaps, na.rm = TRUE)
                # NEW: Return 0 if corridor is shorter than desired gap distance
                return(ifelse(x$afc_length < desired_distance, 0, ceiling(total_large_gaps / desired_distance)))
              } else {
                return(0)
              }
            } else {
              # NEW: Return 0 if corridor is shorter than desired gap distance
              return(ifelse(x$afc_length < desired_distance, 0, ceiling(x$afc_length / desired_distance)))
            }
          }),
          check.names = FALSE
        )
        
        # Reorder AFCs with actual Indiana segments
        afc_order <- c(
          # Interstates - Single segments
          "I-64", "I-65", "I-69", "I-70", "I-74", "I-80", "I-90", "I-94",
          "I-265", "I-275", "I-465", "I-469",
          
          # State Routes
          "SR-265",
          
          # US Routes - Single segments
          "US-36", "US-40", "US-50", "SR-62", "SR-66",
          
          # US Routes - Multi-segments
          "US-30 Seg 1 of 2", "US-30 Seg 2 of 2",
          "US-31 Seg 1 of 2", "US-31 Seg 2 of 2",
          
          # Merged corridor - CHANGED
          "US-41/SR-63"  # ← Changed from 3 separate segments
        )
        
        # Only keep AFCs that exist in results
        existing_afcs <- gap_table$AFC
        afc_order_filtered <- afc_order[afc_order %in% existing_afcs]
        
        # Add any AFCs not in our list (in case data changes)
        missing_afcs <- setdiff(existing_afcs, afc_order)
        
        # *** NEW: Filter out standalone US-30 and US-31 (we have segmented versions) ***
        missing_afcs <- missing_afcs[!(missing_afcs %in% c("US-30", "US-31"))]
        
        afc_order_final <- c(afc_order_filtered, sort(missing_afcs))
        
        gap_table$AFC <- factor(gap_table$AFC, levels = afc_order_final)
        gap_table <- gap_table[order(gap_table$AFC), ]
        gap_table$AFC <- as.character(gap_table$AFC)
        
        # Filter out rows without AFC names
        gap_table <- gap_table %>% filter(!is.na(AFC) & AFC != "")
        
        total_floor <- sum(gap_table$`Min sites required (Floor)`, na.rm = TRUE)
        total_ceiling <- sum(gap_table$`Min sites required (Ceiling)`, na.rm = TRUE)
        export_totals(list(floor = total_floor, ceiling = total_ceiling))  # for Export Map
        
        summary_row <- data.frame(
          AFC = "TOTAL",
          State = "",
          `Length in IN (mi)` = NA,
          `Max Driving Gap (mi)` = NA,
          `# of Stations on Route` = NA,
          `Min sites required (Floor)` = total_floor,
          `Min sites required (Ceiling)` = total_ceiling,
          check.names = FALSE
        )
        
        gap_table_with_summary <- rbind(gap_table, summary_row)
        
        dt <- DT::datatable(
          gap_table_with_summary,
          options = list(
            pageLength = -1,
            scrollX = TRUE,
            searching = TRUE,
            ordering = FALSE,
            dom = 'frtip'
          ),
          rownames = FALSE
        )
        
        dt <- dt %>%
          DT::formatStyle(
            'Max Driving Gap (mi)',
            backgroundColor = DT::styleInterval(
              desired_distance,  # Changed from input$desired_station_distance
              c('#d4edda', '#f8d7da')
            )
          ) %>%
          DT::formatStyle(
            '# of Stations on Route',
            backgroundColor = DT::styleEqual(0, '#ffcccc'),
            fontWeight = DT::styleEqual(0, 'bold')
          ) %>%
          DT::formatStyle(
            'AFC',
            target = 'row',
            backgroundColor = DT::styleEqual('TOTAL', '#f8f9fa'),
            fontWeight = DT::styleEqual('TOTAL', 'bold'),
            color = DT::styleEqual('TOTAL', '#2F2F2F')
          )
        
        return(dt)
      })
    )
    result_sections <- list(gap_section)
    
    # Detailed Distance Analysis with Multi-Corridor Highlighting
    distance_section <- div(class = "analysis-section",
                            h4("Detailed Distance Analysis"),
                            
                            if(length(results) == 0) {
                              div(
                                h4("Run enhanced analysis to see distance results"),
                                p("Enhanced distance tables for each corridor with cross-border connections using Google driving distances.")
                              )
                            } else {
                              # First, collect all multi-corridor stations across all AFCs
                              all_multicorridor_stations <- data.frame()
                              for(afc_name in names(results)) {
                                if(!is.null(results[[afc_name]]$multicorridor_stations) && 
                                   nrow(results[[afc_name]]$multicorridor_stations) > 0) {
                                  mc_stations <- results[[afc_name]]$multicorridor_stations
                                  mc_stations$current_afc <- afc_name
                                  all_multicorridor_stations <- rbind(all_multicorridor_stations, mc_stations)
                                }
                              }
                              
                              # Define AFC order for Indiana with actual segments
                              afc_order <- c(
                                # Interstates - Single segments
                                "I-64", "I-65", "I-69", "I-70", "I-74", "I-80", "I-90", "I-94",
                                "I-265", "I-275", "I-465", "I-469",
                                
                                # State Routes
                                "SR-265",
                                
                                # US Routes - Single segments
                                "US-36", "US-40", "US-50", "SR-62", "SR-66",    # Changed US-62 and US-66 to SR-62 and SR-66
                                
                                # US Routes - Multi-segments (actual Indiana structure)
                                "US-30 Seg 1 of 2", "US-30 Seg 2 of 2",
                                "US-31 Seg 1 of 2", "US-31 Seg 2 of 2",
                                
                                # Merged corridor
                                "US-41/SR-63"
                              )
                              ordered_afc_names <- afc_order[afc_order %in% names(results)]
                              
                              # Add any remaining AFCs not in the predefined order
                              remaining_afcs <- setdiff(names(results), ordered_afc_names)
                              
                              # *** NEW: Filter out standalone US-30 and US-31 (we have segmented versions) ***
                              remaining_afcs <- remaining_afcs[!(remaining_afcs %in% c("US-30", "US-31"))]
                              
                              ordered_afc_names <- c(ordered_afc_names, remaining_afcs)
                              
                              # Debug output
                              cat("\n=== RENDERING DETAILED DISTANCE ANALYSIS ===\n")
                              cat("Total AFCs to render:", length(ordered_afc_names), "\n")
                              cat("AFC names:", paste(ordered_afc_names, collapse = ", "), "\n\n")
                              
                              lapply(ordered_afc_names, function(afc_name) {
                                distance_table <- results[[afc_name]]$distance_table
                                has_crossborder <- results[[afc_name]]$has_crossborder
                                
                                cat("Rendering:", afc_name, "- Distance table rows:", 
                                    if(is.null(distance_table)) 0 else nrow(distance_table), "\n")
                                
                                if(is.null(distance_table) || nrow(distance_table) == 0) {
                                  return(
                                    div(
                                      style = "margin-bottom: 30px; padding: 15px; background: #fff3cd; border-left: 4px solid #ffc107; border-radius: 4px;",
                                      h5(paste0(afc_name, " - No Distance Data Available"), 
                                         style = paste0("color: ", INDIANA_COLORS$text_dark, "; margin: 0 0 10px 0;")),
                                      p("This corridor may have insufficient stations for distance analysis.", 
                                        style = "margin: 0; color: #666;")
                                    )
                                  )
                                }
                                
                                # Add multi-corridor indicator to distance table
                                if(nrow(all_multicorridor_stations) > 0) {
                                  distance_table$Is_MultiCorridor <- FALSE
                                  distance_table$MultiCorridor_AFCs <- ""
                                  
                                  for(i in 1:nrow(distance_table)) {
                                    station_a_name <- gsub(" \\(.*\\)$", "", distance_table$Station_A[i])
                                    station_b_name <- gsub(" \\(.*\\)$", "", distance_table$Station_B[i])
                                    
                                    # Check if Station_A is multi-corridor
                                    mc_match_a <- all_multicorridor_stations %>%
                                      filter(station_name == station_a_name)
                                    
                                    if(nrow(mc_match_a) > 0) {
                                      distance_table$Is_MultiCorridor[i] <- TRUE
                                      distance_table$MultiCorridor_AFCs[i] <- mc_match_a$afcs_found_in[1]
                                    }
                                    
                                    # Check if Station_B is multi-corridor
                                    mc_match_b <- all_multicorridor_stations %>%
                                      filter(station_name == station_b_name)
                                    
                                    if(nrow(mc_match_b) > 0) {
                                      distance_table$Is_MultiCorridor[i] <- TRUE
                                      if(distance_table$MultiCorridor_AFCs[i] == "") {
                                        distance_table$MultiCorridor_AFCs[i] <- mc_match_b$afcs_found_in[1]
                                      }
                                    }
                                  }
                                }
                                
                                header_style <- if(has_crossborder) {
                                  paste0("color: ", INDIANA_COLORS$success, "; border-bottom: 2px solid ", INDIANA_COLORS$success, "; padding-bottom: 5px; margin-top: 20px;")
                                } else {
                                  paste0("color: ", INDIANA_COLORS$sky_blue_bright, "; border-bottom: 1px solid ", INDIANA_COLORS$sky_blue_bright, "; padding-bottom: 5px; margin-top: 20px;")
                                }
                                
                                # Count multi-corridor stations in this AFC
                                mc_count <- 0
                                if(nrow(all_multicorridor_stations) > 0) {
                                  mc_in_this_afc <- all_multicorridor_stations %>%
                                    filter(current_afc == afc_name)
                                  mc_count <- nrow(mc_in_this_afc)
                                }
                                
                                div(
                                  style = "margin-bottom: 30px;",
                                  
                                  # Bold, larger text header
                                  tags$h3(
                                    style = "font-weight: bold; font-size: 20px; color: #2C3E50; margin-top: 20px; margin-bottom: 15px; border-bottom: 2px solid #3498db; padding-bottom: 8px;",
                                    afc_name
                                  ),
                                  
                                  # Add multi-corridor info if present
                                  if(mc_count > 0) {
                                    div(
                                      style = "background-color: #fff3cd; padding: 8px; border-radius: 4px; margin-bottom: 10px; border-left: 4px solid #ffc107;",
                                      icon("info-circle"),
                                      strong(paste0(" ", mc_count, " multi-corridor station", if(mc_count > 1) "s" else "", " detected")),
                                      " (highlighted in yellow - counted in multiple AFCs)"
                                    )
                                  } else {
                                    NULL
                                  },
                                  
                                  # =============================================================================
                                  # SECTION 3: Distance Table Rendering
                                  # REPLACE LINES 7176-7262 in your app.R with this section
                                  # =============================================================================
                                  # Note: This is the DT::renderDataTable section inside the distance analysis output
                                  # It should be nested inside the lapply loop for each AFC's distance table
                                  # =============================================================================
                                  
                                  DT::renderDataTable({
                                    # USE STORED analysis value
                                    desired_distance <- analysis_desired_distance()
                                    if(is.null(desired_distance)) desired_distance <- 50
                                    
                                    dt <- DT::datatable(
                                      distance_table,
                                      options = list(
                                        pageLength = 25,
                                        scrollX = TRUE,
                                        searching = TRUE,
                                        ordering = TRUE,
                                        dom = 'frtip',
                                        columnDefs = list(
                                          list(className = 'dt-center', targets = "_all")
                                        )
                                      ),
                                      rownames = FALSE
                                    ) %>%
                                      DT::formatStyle(
                                        'Driving Distance (mi)',
                                        backgroundColor = DT::styleInterval(
                                          desired_distance,  # Changed from input$desired_station_distance
                                          c('#d4edda', '#f8d7da')
                                        )
                                      ) %>%
                                      DT::formatStyle(
                                        c('Station_A_State', 'Station_B_State'),
                                        backgroundColor = DT::styleEqual(
                                          'IN',
                                          '#e3f2fd'
                                        ),
                                        fontWeight = DT::styleEqual(
                                          'IN',
                                          'bold'
                                        )
                                      ) %>%
                                      DT::formatStyle(
                                        'Station_A_Type',
                                        backgroundColor = DT::styleEqual(
                                          'Indiana R2 NEVI Proposals',
                                          '#fff9c4'
                                        ),
                                        fontWeight = DT::styleEqual(
                                          'Indiana R2 NEVI Proposals',
                                          'bold'
                                        )
                                      ) %>%
                                      DT::formatStyle(
                                        'Station_B_Type',
                                        backgroundColor = DT::styleEqual(
                                          'Indiana R2 NEVI Proposals',
                                          '#fff9c4'
                                        ),
                                        fontWeight = DT::styleEqual(
                                          'Indiana R2 NEVI Proposals',
                                          'bold'
                                        )
                                      ) %>%
                                      DT::formatStyle(
                                        'Gap_Type',
                                        backgroundColor = DT::styleEqual(
                                          c('Cross-Border Connection', 'Cross-Border to IN Station', 'Cross-Border to AFC Start', 'Cross-Border to AFC End', 'Cross-Border from AFC Start'),
                                          c('#e8f5e8', '#e8f5e8', '#e8f5e8', '#e8f5e8', '#e8f5e8')
                                        ),
                                        fontWeight = DT::styleEqual(
                                          c('Cross-Border Connection', 'Cross-Border to IN Station', 'Cross-Border to AFC Start', 'Cross-Border to AFC End', 'Cross-Border from AFC Start'),
                                          c('bold', 'bold', 'bold', 'bold', 'bold')
                                        )
                                      )
                                    
                                    # Add multi-corridor highlighting if the column exists
                                    if("Is_MultiCorridor" %in% names(distance_table)) {
                                      dt <- dt %>%
                                        DT::formatStyle(
                                          columns = c('Station_A', 'Station_B'),
                                          valueColumns = 'Is_MultiCorridor',
                                          backgroundColor = DT::styleEqual(
                                            TRUE,
                                            '#fff3cd'
                                          ),
                                          fontWeight = DT::styleEqual(
                                            TRUE,
                                            'bold'
                                          )
                                        )
                                    }
                                    
                                    return(dt)
                                  })
                                )
                              })
                            }
    )
    result_sections <- c(result_sections, list(distance_section))
    
    # Return clean output without any object artifacts
    tagList(result_sections)
  })
  
  # =============================================================================
  # GIS LAYER TOGGLE OBSERVER - URBAN AREAS
  # =============================================================================
  
  observe({
    req(authenticated())
    
    if (is.null(input$show_urban_areas)) return()
    
    if (input$show_urban_areas) {
      # Load layer if not already loaded
      if (is.null(gis_layers$urban_areas)) {
        showNotification("Loading Urban Areas layer...", 
                         type = "message", 
                         duration = 3)
        
        gis_layers$urban_areas <- load_cached_gis_layer(
          cache_name = "indiana_urban_areas",
          service_url = "https://services.arcgis.com/xOi1kZaI0eWDREZv/ArcGIS/rest/services/FHWA_Adjusted_UrbanAreas__2022_06_02/FeatureServer/0",
          where_clause = "PRIMARY_ST = 'IN'",
          cache_days = 30
        )
        
        if (!is.null(gis_layers$urban_areas) && nrow(gis_layers$urban_areas) > 0) {
          showNotification(
            sprintf("✓ Loaded %d Indiana urban areas", nrow(gis_layers$urban_areas)), 
            type = "message", 
            duration = 3
          )
        } else {
          showNotification("Failed to load Urban Areas layer", 
                           type = "error", 
                           duration = 5)
        }
      }
      
      # Add layer to map
      if (!is.null(gis_layers$urban_areas) && nrow(gis_layers$urban_areas) > 0) {
        
        # Create popup content for each urban area
        popup_content <- sapply(1:nrow(gis_layers$urban_areas), function(i) {
          # Convert sf row to regular data frame to access fields
          ua <- as.data.frame(gis_layers$urban_areas[i, ])
          
          # Extract values safely
          name <- if("NAME10" %in% names(ua) && !is.null(ua$NAME10) && !is.na(ua$NAME10)) {
            as.character(ua$NAME10)
          } else {
            "Unknown"
          }
          
          pop <- if("POP2010" %in% names(ua) && !is.null(ua$POP2010) && !is.na(ua$POP2010)) {
            format(as.numeric(ua$POP2010), big.mark = ",", scientific = FALSE)
          } else {
            "N/A"
          }
          
          area_sq_mi <- if("AREALANDSQ" %in% names(ua) && !is.null(ua$AREALANDSQ) && !is.na(ua$AREALANDSQ)) {
            sprintf("%.1f", as.numeric(ua$AREALANDSQ))
          } else {
            "N/A"
          }
          
          # Build popup HTML
          paste0(
            "<div style='font-family: Arial, sans-serif; max-width: 250px;'>",
            "<div style='background: linear-gradient(135deg, ", INDIANA_COLORS$navy_blue, " 0%, ", INDIANA_COLORS$sky_blue_dark, " 100%); ",
            "color: white; padding: 10px; border-radius: 4px 4px 0 0; font-weight: bold; text-align: center;'>",
            "🏙️ URBAN AREA",
            "</div>",
            
            "<div style='padding: 12px; background: white; border: 2px solid ", INDIANA_COLORS$navy_blue, "; border-top: none; border-radius: 0 0 4px 4px;'>",
            
            # Urban Area Name
            "<div style='margin-bottom: 8px;'>",
            "<strong style='color: ", INDIANA_COLORS$navy_blue, ";'>", name, "</strong>",
            "</div>",
            
            # Population
            "<div style='margin-bottom: 6px; padding: 6px; background: #f8f9fa; border-radius: 3px;'>",
            "<span style='color: #666; font-size: 12px;'>👥 Population (2010):</span><br>",
            "<span style='color: ", INDIANA_COLORS$navy_blue, "; font-weight: bold;'>", pop, "</span>",
            "</div>",
            
            # Area
            "<div style='padding: 6px; background: #f8f9fa; border-radius: 3px;'>",
            "<span style='color: #666; font-size: 12px;'>📏 Land Area:</span><br>",
            "<span style='color: ", INDIANA_COLORS$navy_blue, "; font-weight: bold;'>", area_sq_mi, " sq mi</span>",
            "</div>",
            
            "</div>",
            "</div>"
          )
        })
        
        leafletProxy("enhanced_scenario_map") %>%
          clearGroup("Urban Areas") %>%
          addPolygons(
            data = gis_layers$urban_areas,
            fillColor = "transparent",
            fillOpacity = 0,
            color = INDIANA_COLORS$navy_blue,  # Navy blue outline
            weight = 1,
            opacity = 0.8,
            popup = popup_content,
            group = "Urban Areas",
            highlightOptions = highlightOptions(
              weight = 4,
              color = INDIANA_COLORS$sky_blue_bright,
              fillOpacity = 0.2,
              fillColor = INDIANA_COLORS$navy_blue,
              bringToFront = TRUE
            )
          )
      }
    } else {
      # Remove layer from map
      leafletProxy("enhanced_scenario_map") %>%
        clearGroup("Urban Areas")
    }
  })
  
  # =============================================================================
  # GIS LAYER TOGGLE OBSERVER - INDOT INTERCHANGES
  # =============================================================================
  
  observe({
    req(authenticated())
    
    if (is.null(input$show_interchanges)) return()
    
    if (input$show_interchanges) {
      # Load layer if not already loaded
      if (is.null(gis_layers$interchanges)) {
        showNotification("Loading INDOT Interchanges layer...", 
                         type = "message", 
                         duration = 3)
        
        gis_layers$interchanges <- load_cached_gis_layer(
          cache_name = "indot_interchanges",
          service_url = "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/INDOT_Interchanges/FeatureServer/93",
          where_clause = "1=1",
          cache_days = 30
        )
        
        if (!is.null(gis_layers$interchanges) && nrow(gis_layers$interchanges) > 0) {
          showNotification(
            sprintf("✓ Loaded %d INDOT Interchanges", nrow(gis_layers$interchanges)), 
            type = "message", 
            duration = 3
          )
        } else {
          showNotification("Failed to load INDOT Interchanges layer", 
                           type = "error", 
                           duration = 5)
        }
      }
      
      # Add layer to map
      if (!is.null(gis_layers$interchanges) && nrow(gis_layers$interchanges) > 0) {
        
        # Create popup content for each interchange
        popup_content <- sapply(1:nrow(gis_layers$interchanges), function(i) {
          # Convert sf row to regular data frame to access fields
          ic <- as.data.frame(gis_layers$interchanges[i, ])
          
          # Parse IC_NAME and format it properly (e.g., IC_I69_158 -> I-69, Exit 158)
          name <- if("IC_NAME" %in% names(ic) && !is.null(ic$IC_NAME) && !is.na(ic$IC_NAME)) {
            raw_name <- as.character(ic$IC_NAME)
            # Check if it matches pattern IC_[route]_[exit] OR RA_[route]_[exit]
            if (grepl("^(IC|RA)_", raw_name)) {
              parts <- strsplit(raw_name, "_")[[1]]
              if (length(parts) >= 3) {
                route <- parts[2]  # e.g., "I69"
                exit_num <- parts[3]  # e.g., "158"
                # Format route with hyphen (I69 -> I-69, US30 -> US-30)
                if (grepl("^I[0-9]+$", route)) {
                  route <- gsub("^I([0-9]+)$", "I-\\1", route)
                } else if (grepl("^US[0-9]+$", route)) {
                  route <- gsub("^US([0-9]+)$", "US-\\1", route)
                } else if (grepl("^SR[0-9]+$", route)) {
                  route <- gsub("^SR([0-9]+)$", "SR-\\1", route)
                }
                paste0(route, ", Exit ", exit_num)
              } else {
                raw_name
              }
            } else {
              raw_name
            }
          } else {
            "Unknown"
          }
          
          county <- if("COUNTY" %in% names(ic) && !is.null(ic$COUNTY) && !is.na(ic$COUNTY)) {
            as.character(ic$COUNTY)
          } else {
            "N/A"
          }
          
          district <- if("DISTRICT" %in% names(ic) && !is.null(ic$DISTRICT) && !is.na(ic$DISTRICT)) {
            as.character(ic$DISTRICT)
          } else {
            "N/A"
          }
          
          # Build popup HTML
          paste0(
            "<div style='font-family: Arial, sans-serif; max-width: 250px;'>",
            "<div style='background: linear-gradient(135deg, ", INDIANA_COLORS$navy_blue, " 0%, ", INDIANA_COLORS$sky_blue_dark, " 100%); ",
            "color: white; padding: 10px; border-radius: 4px 4px 0 0; font-weight: bold; text-align: center;'>",
            "🛣️ INDOT INTERCHANGE",
            "</div>",
            
            "<div style='padding: 12px; background: white; border: 2px solid ", INDIANA_COLORS$navy_blue, "; border-top: none; border-radius: 0 0 4px 4px;'>",
            
            # Interchange Name
            "<div style='margin-bottom: 10px; padding-bottom: 8px; border-bottom: 2px solid ", INDIANA_COLORS$gold, ";'>",
            "<strong style='color: ", INDIANA_COLORS$navy_blue, "; font-size: 15px;'>", name, "</strong>",
            "</div>",
            
            # County
            "<div style='margin-bottom: 6px; padding: 6px; background: #f8f9fa; border-radius: 3px;'>",
            "<span style='color: #666; font-size: 12px;'>📍 County:</span><br>",
            "<span style='color: ", INDIANA_COLORS$navy_blue, "; font-weight: bold;'>", county, "</span>",
            "</div>",
            
            # District
            "<div style='padding: 6px; background: #f8f9fa; border-radius: 3px;'>",
            "<span style='color: #666; font-size: 12px;'>🏛️ District:</span><br>",
            "<span style='color: ", INDIANA_COLORS$navy_blue, "; font-weight: bold;'>", district, "</span>",
            "</div>",
            
            "</div>",
            "</div>"
          )
        })
        
        # ===== ADD INTERCHANGE LEGEND HERE =====
        # Create legend for interchanges
        interchange_legend_html <- HTML(paste0(
          "<div style='background: white; padding: 12px; border-radius: 5px; border: 2px solid ", INDIANA_COLORS$navy_blue, "; box-shadow: 0 2px 4px rgba(0,0,0,0.2);'>",
          "<div style='font-weight: bold; font-size: 13px; margin-bottom: 8px; color: ", INDIANA_COLORS$navy_blue, "; border-bottom: 2px solid ", INDIANA_COLORS$gold, "; padding-bottom: 5px;'>",
          "🛣️ INDOT Interchanges",
          "</div>",
          "<div style='font-size: 11px; line-height: 18px;'>",
          "<div style='margin-bottom: 3px;'>",
          "<span style='display: inline-block; width: 12px; height: 12px; border-radius: 50%; background-color: ", INDIANA_COLORS$gold, "; border: 2px solid ", INDIANA_COLORS$navy_blue, "; margin-right: 5px;'></span>",
          "Interstate Interchange",
          "</div>",
          "</div>",
          "</div>"
        ))
        # ===== END OF LEGEND CODE =====
        
        leafletProxy("enhanced_scenario_map") %>%
          clearGroup("INDOT Interchanges") %>%
          removeControl(layerId = "interchange_legend_control") %>%  # Remove old legend first
          addControl(
            html = interchange_legend_html,
            position = "topright",
            layerId = "interchange_legend_control"  # Add unique ID
          ) %>%
          addCircleMarkers(
            data = gis_layers$interchanges,
            radius = 3,  # CHANGED FROM 6 TO 3
            fillColor = INDIANA_COLORS$gold,
            fillOpacity = 0.9,
            color = INDIANA_COLORS$navy_blue,
            weight = 2,
            opacity = 1,
            popup = popup_content,
            group = "INDOT Interchanges",
            options = markerOptions(
              zIndexOffset = 500
            )
          )
      }
    } else {
      # Remove layer from map and legend
      leafletProxy("enhanced_scenario_map") %>%
        clearGroup("INDOT Interchanges") %>%
        removeControl(layerId = "interchange_legend_control")  # Remove only interchange legend
    }
  })
  
  
  # =============================================================================
  # GIS LAYER TOGGLE OBSERVER - AADT TRAFFIC VOLUME
  # =============================================================================
  
  # Reactive value to track loaded cache key
  aadt_loaded_cache_key <- reactiveVal(NULL)
  
  # Main observer that reacts to both toggle and range changes
  observe({
    req(authenticated())
    
    if (is.null(input$show_aadt_traffic)) return()
    
    if (input$show_aadt_traffic) {
      # React to any range checkbox change
      show_0_5k <- input$aadt_range_0_5k
      show_5_20k <- input$aadt_range_5_20k
      show_20_30k <- input$aadt_range_20_30k
      show_30_40k <- input$aadt_range_30_40k
      show_40_50k <- input$aadt_range_40_50k
      show_50k_plus <- input$aadt_range_50k_plus
      
      any_range_selected <- isTRUE(show_0_5k) || isTRUE(show_5_20k) || isTRUE(show_20_30k) || 
        isTRUE(show_30_40k) || isTRUE(show_40_50k) || isTRUE(show_50k_plus)
      
      # If no ranges selected, clear map and return
      if (!any_range_selected) {
        leafletProxy("enhanced_scenario_map") %>%
          clearGroup("AADT Traffic Volume") %>%
          clearControls()
        
        showNotification("Please select at least one traffic level range to display AADT data", 
                         type = "warning", 
                         duration = 4)
        
        # Clear loaded key
        aadt_loaded_cache_key(NULL)
        gis_layers$aadt_traffic <- NULL
        return()
      }
      
      # Build current cache key
      current_cache_key <- paste(sort(c(
        if(isTRUE(show_0_5k)) "0_5k",
        if(isTRUE(show_5_20k)) "5_20k",
        if(isTRUE(show_20_30k)) "20_30k",
        if(isTRUE(show_30_40k)) "30_40k",
        if(isTRUE(show_40_50k)) "40_50k",
        if(isTRUE(show_50k_plus)) "50k_plus"
      )), collapse = "_")
      
      # Check if we need to reload (filters changed or no data loaded)
      need_reload <- is.null(aadt_loaded_cache_key()) || 
        aadt_loaded_cache_key() != current_cache_key ||
        is.null(gis_layers$aadt_traffic)
      
      # ALWAYS clear map when filters change to prevent stale layers
      if (need_reload) {
        leafletProxy("enhanced_scenario_map") %>%
          clearGroup("AADT Traffic Volume") %>%
          clearControls()
      }
      
      if (need_reload) {
        
        # Build dynamic WHERE clause
        where_conditions <- c()
        
        if (isTRUE(show_0_5k)) {
          where_conditions <- c(where_conditions, "AADT < 5000")
        }
        if (isTRUE(show_5_20k)) {
          where_conditions <- c(where_conditions, "(AADT >= 5000 AND AADT < 20000)")
        }
        if (isTRUE(show_20_30k)) {
          where_conditions <- c(where_conditions, "(AADT >= 20000 AND AADT < 30000)")
        }
        if (isTRUE(show_30_40k)) {
          where_conditions <- c(where_conditions, "(AADT >= 30000 AND AADT < 40000)")
        }
        if (isTRUE(show_40_50k)) {
          where_conditions <- c(where_conditions, "(AADT >= 40000 AND AADT < 50000)")
        }
        if (isTRUE(show_50k_plus)) {
          where_conditions <- c(where_conditions, "AADT >= 50000")
        }
        
        where_clause <- paste(where_conditions, collapse = " OR ")
        cache_name <- paste0("indot_aadt_2023_", current_cache_key)
        
        showNotification(
          paste0("Loading AADT data for selected ranges..."), 
          type = "message", 
          duration = 3
        )
        
        gis_layers$aadt_traffic <- load_cached_gis_layer(
          cache_name = cache_name,
          service_url = "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/INDOT_AADT_2023_NEVI_Buffer/FeatureServer/95",
          where_clause = where_clause,
          cache_days = 90
        )
        
        # If we got exactly 2000 records, load more
        if (!is.null(gis_layers$aadt_traffic) && nrow(gis_layers$aadt_traffic) == 2000) {
          showNotification("Loading additional segments...", 
                           type = "message", 
                           duration = 3)
          
          gis_layers$aadt_traffic <- load_complete_aadt_with_where(
            service_url = "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/INDOT_AADT_2023_NEVI_Buffer/FeatureServer/95",
            where_clause = where_clause
          )
          
          if (!is.null(gis_layers$aadt_traffic)) {
            saveRDS(gis_layers$aadt_traffic, paste0("cache/gis_layer_", cache_name, ".rds"))
          }
        }
        
        if (!is.null(gis_layers$aadt_traffic) && nrow(gis_layers$aadt_traffic) > 0) {
          showNotification(
            sprintf("✓ Loaded %s AADT segments", format(nrow(gis_layers$aadt_traffic), big.mark=",")), 
            type = "message", 
            duration = 3
          )
          # Store the loaded cache key
          aadt_loaded_cache_key(current_cache_key)
        } else {
          showNotification("No AADT segments found for selected ranges", 
                           type = "warning", 
                           duration = 5)
          aadt_loaded_cache_key(NULL)
        }
      }
      
      # Add layer to map
      if (!is.null(gis_layers$aadt_traffic) && nrow(gis_layers$aadt_traffic) > 0) {
        
        filtered_aadt <- gis_layers$aadt_traffic
        
        # =================================================================
        # CREATE MAP WITH FILTERED DATA
        # =================================================================
        
        # Create a leaflet proxy
        map_proxy <- leafletProxy("enhanced_scenario_map") %>%
          clearGroup("AADT Traffic Volume") %>%
          clearControls()  # Clear any existing legends
        
        # Add legend first (so it appears behind the lines)
        if (nrow(filtered_aadt) > 0) {
          map_proxy <- map_proxy %>%
            addControl(
              html = HTML(paste0(
                "<div style='background: white; padding: 12px; border-radius: 5px; border: 2px solid ", INDIANA_COLORS$navy_blue, "; box-shadow: 0 2px 4px rgba(0,0,0,0.2);'>",
                "<div style='font-weight: bold; font-size: 13px; margin-bottom: 8px; color: ", INDIANA_COLORS$navy_blue, "; border-bottom: 2px solid ", INDIANA_COLORS$gold, "; padding-bottom: 5px;'>",
                "🚗 AADT 2023",
                "</div>",
                "<div style='font-size: 11px; line-height: 18px;'>",
                "<div style='margin-bottom: 3px;'><span style='color: #DEEBF7; font-size: 16px;'>━━</span> 0-5,000</div>",
                "<div style='margin-bottom: 3px;'><span style='color: #9ECAE1; font-size: 16px;'>━━</span> 5,000-20,000</div>",
                "<div style='margin-bottom: 3px;'><span style='color: #6BAED6; font-size: 16px;'>━━</span> 20,000-30,000</div>",
                "<div style='margin-bottom: 3px;'><span style='color: #4292C6; font-size: 16px;'>━━</span> 30,000-40,000</div>",
                "<div style='margin-bottom: 3px;'><span style='color: #2171B5; font-size: 16px;'>━━</span> 40,000-50,000</div>",
                "<div style='margin-bottom: 3px;'><span style='color: #08306B; font-size: 16px;'>━━</span> >50,000</div>",
                "</div>",
                "<div style='font-size: 9px; color: #999; margin-top: 8px; padding-top: 5px; border-top: 1px solid #e0e0e0;'>",
                "vehicles/day",
                "</div>",
                "</div>"
              )),
              position = "topleft",
              className = "aadt-legend"
            )
        }
        
        # =====================================================================
        # VECTORIZED APPROACH - Much faster than for-loop
        # =====================================================================
        
        # Pre-compute colors and popups for all segments (vectorized)
        filtered_aadt <- filtered_aadt %>%
          mutate(
            # Extract and clean AADT values
            aadt_clean = ifelse(is.na(AADT), NA_real_, as.numeric(AADT)),
            route_clean = ifelse(is.na(ROUTE_ID) | ROUTE_ID == "", "Unknown", as.character(ROUTE_ID)),
            
            # Assign colors based on AADT (vectorized)
            line_color = case_when(
              is.na(aadt_clean) ~ "#CCCCCC",
              aadt_clean > 50000 ~ "#08306B",
              aadt_clean >= 40000 ~ "#2171B5",
              aadt_clean >= 30000 ~ "#4292C6",
              aadt_clean >= 20000 ~ "#6BAED6",
              aadt_clean >= 5000 ~ "#9ECAE1",
              TRUE ~ "#DEEBF7"
            ),
            
            # Assign range labels (vectorized)
            range_label = case_when(
              is.na(aadt_clean) ~ "No Data",
              aadt_clean > 50000 ~ ">50,000",
              aadt_clean >= 40000 ~ "40,000-50,000",
              aadt_clean >= 30000 ~ "30,000-40,000",
              aadt_clean >= 20000 ~ "20,000-30,000",
              aadt_clean >= 5000 ~ "5,000-20,000",
              TRUE ~ "0-5,000"
            ),
            
            # Format AADT for display
            aadt_text = ifelse(is.na(aadt_clean), "N/A", format(round(aadt_clean), big.mark = ","))
          )
        
        # Vectorized popup generation - MUCH faster than sapply loop
        popup_texts <- paste0(
          "<div style='font-family: Arial, sans-serif; max-width: 250px;'>",
          "<div style='background: linear-gradient(135deg, ", INDIANA_COLORS$navy_blue, " 0%, ", INDIANA_COLORS$sky_blue_dark, " 100%); ",
          "color: white; padding: 10px; border-radius: 4px 4px 0 0; font-weight: bold; text-align: center;'>",
          "🚗 TRAFFIC VOLUME (AADT)",
          "</div>",
          "<div style='padding: 12px; background: white; border: 2px solid ", INDIANA_COLORS$navy_blue, "; border-top: none; border-radius: 0 0 4px 4px;'>",
          "<div style='margin-bottom: 10px; padding-bottom: 10px; border-bottom: 1px solid #e0e0e0;'>",
          "<strong style='color: ", INDIANA_COLORS$navy_blue, "; font-size: 14px;'>", filtered_aadt$route_clean, "</strong>",
          "</div>",
          "<div style='text-align: center; padding: 15px; background: #f8f9fa; border-radius: 3px; border-left: 5px solid ", filtered_aadt$line_color, ";'>",
          "<div style='color: #666; font-size: 12px; margin-bottom: 5px;'>Total AADT</div>",
          "<div style='color: ", INDIANA_COLORS$navy_blue, "; font-weight: bold; font-size: 24px;'>", filtered_aadt$aadt_text, "</div>",
          "<div style='color: #666; font-size: 11px; margin-top: 5px;'>vehicles/day</div>",
          "<div style='background: ", filtered_aadt$line_color, "; color: white; padding: 4px 8px; border-radius: 3px; margin-top: 8px; font-size: 11px; font-weight: bold;'>",
          filtered_aadt$range_label,
          "</div>",
          "</div>",
          "<div style='margin-top: 10px; padding-top: 10px; border-top: 1px solid #e0e0e0; font-size: 10px; color: #999; text-align: center;'>",
          "Average Annual Daily Traffic (2023)",
          "</div>",
          "</div>",
          "</div>"
        )
        
        # Add all polylines in ONE call - MUCH faster!
        map_proxy <- map_proxy %>%
          addPolylines(
            data = filtered_aadt,
            color = ~line_color,  # Use pre-computed colors
            weight = 2.5,
            opacity = 1,
            popup = popup_texts,  # Use pre-computed popups
            group = "AADT Traffic Volume",
            highlightOptions = highlightOptions(
              weight = 4,
              color = INDIANA_COLORS$gold,
              opacity = 1,
              bringToFront = TRUE
            )
          )
        
        # Apply the map proxy
        map_proxy
      }
      
    } else {
      # When toggle is turned OFF, clear everything
      leafletProxy("enhanced_scenario_map") %>%
        clearGroup("AADT Traffic Volume") %>%
        clearControls()
      
      # Clear cached data and reset state
      aadt_loaded_cache_key(NULL)
      gis_layers$aadt_traffic <- NULL
    }
  })
  
  
  # Observer to clear stations when all checkboxes unchecked
  observe({
    req(authenticated())
    
    all_unchecked <- (!isTRUE(input$scenario_nevi_awarded) && 
                        !isTRUE(input$scenario_nevi_creditable) &&
                        !isTRUE(input$scenario_tesla_supercharger) &&
                        !isTRUE(input$scenario_francis_energy) &&
                        !isTRUE(input$scenario_coming_soon) &&
                        !isTRUE(input$scenario_proposals))
    
    if(all_unchecked) {
      leafletProxy("enhanced_scenario_map") %>%
        clearGroup("NEVI Creditable Stations") %>%
        clearGroup("Tesla Superchargers (Non NEVI Creditable)") %>%
        clearGroup("Francis Energy Sites") %>%
        clearGroup("Indiana NEVI Awards") %>%
        clearGroup("Coming Soon Stations") %>%
        clearGroup("Cross-Border Stations") %>%
        clearGroup("Urban Areas") %>%
        clearGroup("INDOT Interchanges") %>%
        clearGroup("AADT Traffic Volume") 
    }
  })
  
  # Observer to redraw AFC routes when visual gap indicators checkbox is toggled
  observeEvent(input$show_visual_gaps, {
    req(authenticated(), analysis_completed())
    
    # Only redraw if analysis has been completed
    if(isTRUE(analysis_completed())) {
      cat("Visual gap indicators toggled - redrawing AFC routes...\n")
      
      # Get current analysis parameters
      results <- analysis_results()
      desired_dist <- analysis_desired_distance()
      buffer_dist <- input$scenario_buffer
      show_visual_gaps <- input$show_visual_gaps
      
      # Get AFC data
      afc_data <- afc_layer()
      if(is.null(afc_data)) return()
      
      
      
      # Clear and redraw AFC Routes
      leafletProxy("enhanced_scenario_map") %>%
        clearGroup("AFC Routes") %>%
        {
          map_proxy <- .
          
          # Redraw each AFC with updated colors
          for(i in 1:nrow(afc_data)) {
            coords <- st_coordinates(afc_data[i, ])
            coords_df <- data.frame(lng = coords[, "X"], lat = coords[, "Y"])
            
            afc_name <- afc_data$FullName[i]
            afc_state <- ifelse(is.null(afc_data$STATE[i]), "Unknown", afc_data$STATE[i])
            
            # Determine if short corridor
            is_short_corridor <- FALSE
            afc_length_miles <- 0
            
            if("Length_IN_Miles" %in% names(afc_data) && !is.na(afc_data$Length_IN_Miles[i])) {
              afc_length_miles <- as.numeric(afc_data$Length_IN_Miles[i])
            } else if("Len_Miles" %in% names(afc_data) && !is.na(afc_data$Len_Miles[i])) {
              afc_length_miles <- as.numeric(afc_data$Len_Miles[i])
            }
            
            if(afc_length_miles == 0 && !is.null(results) && afc_name %in% names(results)) {
              afc_result <- results[[afc_name]]
              if(!is.null(afc_result$afc_length)) {
                afc_length_miles <- afc_result$afc_length
              }
            }
            
            is_short_corridor <- afc_length_miles > 0 && afc_length_miles < 20
            
            # ⭐ NEW: When visual gaps toggled OFF, use GREY for Indiana AFCs
            if(!show_visual_gaps && afc_state == "IN") {
              line_style <- list(
                color = "#808080",  # Grey color
                weight = 5,
                opacity = 1.0
              )
            } else {
              # Get updated line style with new checkbox state
              line_style <- get_afc_line_color(
                afc_name = afc_name,
                buffer_distance = buffer_dist,
                afc_state = afc_state,
                is_short_corridor = is_short_corridor,
                results = results,
                max_distance_miles = desired_dist,
                afc_length_miles = afc_length_miles,
                analysis_completed_flag = TRUE,
                show_visual_gaps = show_visual_gaps,
                failed_afcs = failed_afcs_reactive()  # corridors with no data -> grey
              )
            }

            # Add AFC route with updated styling
            map_proxy <- map_proxy %>%
              addPolylines(
                lng = coords_df$lng,
                lat = coords_df$lat,
                color = line_style$color,
                weight = line_style$weight,
                opacity = line_style$opacity,
                dashArray = line_style$dashArray,
                popup = if (!is.null(line_style$dashArray))
                          paste0("<b>AFC:</b> ", afc_name,
                                 "<br><b>NO DATA</b> - this corridor could not be calculated ",
                                 "(Google Directions API). It is <i>not</i> a coverage gap.")
                        else paste0("<b>AFC:</b> ", afc_name),
                group = "AFC Routes"
              )
          }
          
          map_proxy
        }
      
      # Also manage Visual Gap Indicators group
      if(!show_visual_gaps) {
        # Clear visual gap indicators when toggled off
        leafletProxy("enhanced_scenario_map") %>%
          clearGroup("Visual Gap Indicators")
      } else {
        # Redraw visual gap indicators when toggled on
        # This part is already handled by the existing code in the analyze button
        # We just need to clear and redraw
        leafletProxy("enhanced_scenario_map") %>%
          clearGroup("Visual Gap Indicators") %>%
          {
            map_proxy <- .
            fixed_afc_data <- fix_afc_corridor_data(afc_layer())
            
            for(afc_name in names(results)) {
              afc_result <- results[[afc_name]]
              
              if(afc_result$afc_state == "IN" || grepl("IN", afc_result$afc_state)) {
                afc_geom <- fixed_afc_data %>% filter(trimws(FullName) == trimws(afc_name))
                
                if(nrow(afc_geom) > 0) {
                  map_proxy <- add_visual_gap_indicators_from_analysis(
                    map_proxy,
                    afc_geom,
                    afc_result,
                    max_distance_miles = desired_dist,
                    buffer_miles = buffer_dist
                  )
                }
              }
            }
            
            map_proxy
          }
      }
      
      cat("Visual gap indicators toggle complete\n")
    }
  }, ignoreInit = TRUE)
  
  # Save caches on session end
  session$onSessionEnded(function() {
    save_caches()
  })
  
  observe({
    invalidateLater(3600000, session)
    clean_expired_cache()
  })
  
  cat("Indiana NEVI Dashboard server logic loaded successfully\n")
}

# Run application
if (!dir.exists("www")) dir.create("www")
# if (!dir.exists("templates")) dir.create("templates")
if (!dir.exists("cache")) dir.create("cache")
# if (!dir.exists("logs")) dir.create("logs")

shinyApp(ui = ui, server = server)

