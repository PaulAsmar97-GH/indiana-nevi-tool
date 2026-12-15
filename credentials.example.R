# credentials.example.R - TEMPLATE for credentials.R (the real file is never committed to git).
# Copy this file to credentials.R in the app folder, then replace every <...> value.
# Get the real logins from the previous maintainer through an approved channel (HNTB password
# manager), or create new ones (handover guide 9.8). Everything else below is the live configuration.

# credentials.R - Indiana DOT NEVI Dashboard Configuration
# DO NOT commit this file to version control - add to .gitignore

# =============================================================================
# AUTHENTICATION CREDENTIALS
# =============================================================================

# Dashboard login credentials for Indiana DOT users
DASHBOARD_CREDENTIALS <- list(
  # HNTB Team
  list(
    username = "<username>",
    password = "<a strong password>"
  ),
  
  # Indiana DOT Users (REPLACE WITH ACTUAL CREDENTIALS)
  list(
    username = "<username>",
    password = "<a strong password>"
  ),
  
  list(
    username = "<username>",
    password = "<a strong password>"
  ),
  
  list(
    username = "<username>",
    password = "<a strong password>"
  ),
  
  list(
    username = "<username>",
    password = "<a strong password>"
  ),

  list(
    username = "<username>",
    password = "<a strong password>"
  )
)

# =============================================================================
# API CONFIGURATION
# =============================================================================


# Google allows ~50 requests/second
# With 0.1 sec delay = 10 requests/second
# You're using only 20% of allowed rate! 

# Google API settings for Indiana
GOOGLE_API_CONFIG <- list(
  # Leave empty to require user input at login
  # This is REQUIRED for driving distance calculations
  directions_key = "",  #the app asks user to enter it at login
  
  # Rate limiting settings (stricter for production)
  rate_limit_delay = 0.1,  # seconds between API calls
  max_retries = 3,  #Number of times to retry a failed API call before giving up
  timeout_seconds = 30, #Maximum time to wait for Google to respond to a single API call during Google server overloads
  
  # Batch processing
  # How Many Stations to Process at Once
  batch_size = 100,  # Number of distance calculations to process in one batch
  batch_delay = 0.1  # Time to pause between processing each batch
)

# =============================================================================
# CACHING CONFIGURATION
# =============================================================================

CACHE_CONFIG <- list(
  # Enable caching (CRITICAL for cost savings with Google API)
  enable_distance_cache = TRUE,
  enable_geocoding_cache = TRUE,
  
  # Cache size limits
  max_cache_entries = 2000,  # Larger cache for Indiana
  cache_expiry_hours = 72,   # 3 days (longer than Oklahoma)
  
  # Cache file locations
  distance_cache_file = "cache/indiana_distance_cache.rds",
  geocoding_cache_file = "cache/indiana_geocoding_cache.rds",
  
  # AFC segmentation cache (NEW for Indiana)
  afc_segmentation_cache_file = "cache/afc_segmentation_cache.rds"
)

# =============================================================================
# INDIANA-SPECIFIC CONFIGURATION
# =============================================================================

INDIANA_CONFIG <- list(
  # State boundaries for analysis
  target_state = "IN",
  neighboring_states = c("IL", "KY", "MI", "OH"),
  
  # =========================================================================
  # HYBRID APPROACH SETTINGS (COST-OPTIMIZED)
  # =========================================================================
  # Uses Euclidean buffer to find stations (fast, free)
  # Uses driving distance only for gap calculations (accurate, low cost)
  
  use_driving_distance_buffers = FALSE,  # ← CHANGED: Disable expensive segmentation
  fallback_to_euclidean = TRUE,          # ← Keep this TRUE (now the primary method)
  
  # These settings are NO LONGER USED with hybrid approach:
  # afc_segment_distance_miles = 5.0,  # ← REMOVED: Not needed anymore
  
  # =========================================================================
  
  # Visual gap indicators (INNOVATION - still works with hybrid approach!)
  enable_visual_gaps = TRUE,
  gap_color = "#DC3545",  # Red
  normal_color = "#28A745",  # Green
  gap_line_weight = 8,
  normal_line_weight = 6,
  
  # ESRI basemap settings
  default_basemap = "streets",  # Options: streets, topo, light, satellite
  enable_basemap_selector = TRUE,
  available_basemaps = c("streets", "topo", "light", "satellite"),
  
  # Cross-border analysis
  crossborder_max_distance_miles = 25,
  include_neighboring_state_data = TRUE
)

# =============================================================================
# SERVER CONFIGURATION
# =============================================================================

SERVER_CONFIG <- list(
  # File upload settings
  max_file_size_mb = 15,  # Larger than Oklahoma
  allowed_file_types = c(".xlsx", ".xls", ".csv"),
  
  # Download paths
  template_file_path = "templates/indiana_nevi_proposals_template.xlsx",
  
  # Logging
  enable_logging = TRUE,
  log_file = "logs/indiana_dashboard.log",
  log_level = "INFO",  # DEBUG, INFO, WARNING, ERROR
  
  # Performance settings
  enable_parallel_processing = FALSE,  # Set TRUE if server supports it
  max_concurrent_api_calls = 5
)

# =============================================================================
# DATA SOURCE URLS (Indiana and Region)
# =============================================================================

DATA_SOURCES <- list(
  # AFC corridors
  afc_url = "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/AltFuelCorridors_R1to7_WGS84_Public_View/FeatureServer/0",
  
  # NEVI funded stations
  nevi_url = "https://services.arcgis.com/rD2ylXRs80UroD90/arcgis/rest/services/NEVI_Funded_Stations_Public_View/FeatureServer/0",
  
  # DOE Alternative Fuel Data Center
  doe_afdc_url = "https://developer.nrel.gov/api/alt-fuel-stations/v1.json",
  doe_api_key = "<your NREL / DOE AFDC API key>",  # Public demo key - replace with your own
  
  # State-specific queries
  states_to_query = c("IN", "IL", "KY", "MI", "OH")
)

# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

# Validate credentials
validate_credentials <- function(username, password) {
  for (user in DASHBOARD_CREDENTIALS) {
    if (username == user$username && password == user$password) {
      return(TRUE)
    }
  }
  return(FALSE)
}

# Initialize cache directories
init_cache_directories <- function() {
  # Create cache directory
  if (CACHE_CONFIG$enable_distance_cache || CACHE_CONFIG$enable_geocoding_cache) {
    if (!dir.exists("cache")) {
      dir.create("cache", recursive = TRUE)
      cat("Created cache directory\n")
    }
  }
  
  # REMOVED: logs, templates, and data directory creation
  # These directories are not needed for the application
}

# Get API configuration
get_google_api_config <- function() {
  return(GOOGLE_API_CONFIG)
}

# Get cache configuration
get_cache_config <- function() {
  return(CACHE_CONFIG)
}

# Get server configuration
get_server_config <- function() {
  return(SERVER_CONFIG)
}

# Get Indiana-specific configuration
get_indiana_config <- function() {
  return(INDIANA_CONFIG)
}

# Get data sources
get_data_sources <- function() {
  return(DATA_SOURCES)
}

# Log function
log_message <- function(message, level = "INFO") {
  if (SERVER_CONFIG$enable_logging) {
    timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    log_entry <- paste0("[", timestamp, "] [", level, "] ", message, "\n")
    
    tryCatch({
      cat(log_entry, file = SERVER_CONFIG$log_file, append = TRUE)
    }, error = function(e) {
      cat("Logging error:", e$message, "\n")
    })
  }
}

cat("Indiana DOT NEVI Dashboard configuration loaded\n")
cat("✓ Authentication configured\n")
cat("✓ Google API settings ready\n")
cat("✓ Caching enabled\n")
cat("✓ Indiana-specific features enabled\n")