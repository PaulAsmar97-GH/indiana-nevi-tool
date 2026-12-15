# Indiana NEVI Scenario Analysis tool: instructions for GitHub Copilot

## What this repository is
- An R Shiny dashboard (shinydashboard) for INDOT. It maps EV fast-charging stations along Indiana's
  Alternative Fuel Corridors and finds gaps longer than a chosen distance.
- Live at https://hntbok.shinyapps.io/indiana-nevi/ (shinyapps.io account `hntbok`, app ID 17633235).
- **A push to GitHub does not deploy.** Deploying means running `deploy_scenario_tool.R` from the handover folder.
- **Station data is not here.** The app reads the *Indiana NEVI Stations* and *Indiana R1 Awards* layers from
  ArcGIS Online when a session starts. To add, change or remove a station, use the Coming Soon Tracker
  (repository `coming-soon-tracker`) or its `tools/indiana_stations.R` and Copilot skills. Not this repository.
- Full documentation: `IN_NEVI_Technical_Handover.pdf` in the project's handover folder.
- How and why it was built: `DEVELOPMENT_CONTEXT.md`. Read it before a larger change.

## Files
- `app.R` is the whole app (about 11,000 lines). Find these by name:
  - ArcGIS sign-in and reading: `.arc_authenticate()`, `load_source_df()`
  - `get_master_data()`, the station category rules (`case_when`)
  - `calculate_afc_gaps_enhanced()`, the gap analysis
  - `ui`, `server`, `create_enhanced_popup()` and `generate_scenario_cache_key()`
- `credentials.R` (not in git) holds the dashboard logins. `.Renviron` (not in git) holds the ArcGIS sign-in.
  `credentials.example.R` and `.Renviron.example` show their shape.
- `www/` holds logos and the map-export JavaScript. `Indiana_State_Boundary_2020/` is the state outline.
  `cache/` holds the distance cache.

## Rules
1. **Never commit `credentials.R`, `.Renviron` or `rsconnect/`.** Add files by name; never `git add .`.
   Never print passwords, the Google key or `ARC_CLIENT_SECRET`.
2. **The category rules exist twice.** `get_master_data()` here and `build_base()` in the Tracker must agree.
   Change both or neither, and say so to the user.
3. **The app only reads ArcGIS.** Do not add code that writes to the layers from this app.
4. After editing `app.R`:
   - check it parses: `Rscript -e "invisible(parse('app.R'))"`
   - run it: `Rscript -e "shiny::runApp(launch.browser = TRUE)"`
   - sign in with a dashboard login and a Google Maps API key
   - if every value box shows 0, the ArcGIS sign-in failed (check `.Renviron`)
5. A change that affects the gap analysis must also change `generate_scenario_cache_key()` if it adds a setting.
   Otherwise cached results from before the change are reused.
6. Never change `appId` or `appName` in the deploy script: a new app would get a new address.
7. The terminal is PowerShell. Use `Rscript` or `R.exe`; plain `R` is a PowerShell command.
