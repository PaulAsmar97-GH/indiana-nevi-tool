# Indiana NEVI Scenario Analysis tool

An R Shiny dashboard for the INDOT NEVI program. It maps every EV fast-charging site that matters to Indiana's
Alternative Fuel Corridors and finds the gaps where the driving distance between stations is longer than the limit
(50 miles by default).

- **Live:** https://hntbok.shinyapps.io/indiana-nevi/ (shinyapps.io account `hntbok`, app ID 17633235)
- **Database:** ArcGIS Online, HNTB organization (`hntbcorp.maps.arcgis.com`). The app reads *Indiana NEVI
  Stations* and *Indiana R1 Awards* (both *Feature layer (hosted)*) and signs in with the *Application* item
  *Indiana Tracker/Scenario - ArcGIS sync v2*. The Coming Soon Tracker (repository `coming-soon-tracker`) writes to
  the two layers. The app also reads five public layers owned by others (guide 4.2).
- **Handover folder:** `K:\Other IIJA States\Indiana NEVI\Handover_IN_NEVI_Tool`. It holds the guide
  (`IN_NEVI_Technical_Handover.pdf`), the slides, the scripts, and `IN Dec 116 2025`: a working copy of this
  repository with the two secret files in place. Section numbers below refer to the guide.

This repository starts from version **IN Dec 116 2025**, deployed on 13 October 2026. Before it, every version was
a dated folder under `C:\CTCR Mapping Tool`. From now on, a change is a commit and not a new folder.

## What is here

| Path | What it is |
|---|---|
| `app.R` | The whole app: UI, server, data loading, gap analysis, exports |
| `www/` | Logos, the map-export script and three JavaScript libraries (`www/shields/` holds spare road-shield icons) |
| `Indiana_State_Boundary_2020/` | State outline shapefile |
| `cache/indiana_distance_cache.rds` | Distance cache. Optional, and expires at start-up |
| `credentials.example.R` | Template for `credentials.R`, with the dashboard logins and settings |
| `.Renviron.example` | Template for `.Renviron`, with the ArcGIS Online sign-in |
| `.github/copilot-instructions.md` | Rules GitHub Copilot follows here; skill `/deploy-scenario-tool` in `.github/skills/` |
| `DEVELOPMENT_CONTEXT.md` | How and why the app was built: timeline, design decisions, points that took time |

## Two files that are not in git

The app needs two secret files in this folder, and `.gitignore` keeps them out of git:

- **`credentials.R`**: the dashboard logins. Without it the app stops at start-up.
- **`.Renviron`**: `ARC_SOURCE_ENABLED`, `ARC_CLIENT_ID` and `ARC_CLIENT_SECRET`. Without it the app starts with
  every value box at 0.

The working copy in the handover folder (`IN Dec 116 2025`) already has both. For your own clone, copy them from
there or from the HNTB password manager (guide 9.1). Use the `.example` files only to see the expected shape.
**Never commit them, and never use `git add .`**: add files by name.

## Run it on your PC

Work in the handover folder's working copy (open the handover folder in VS Code), or in your own clone:

```powershell
Rscript "<handover folder>\install_packages.R"     # once
cd "<handover folder>\IN Dec 116 2025"            # or your own clone
git pull
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

The handover folder is shared, so one person edits at a time. If Git reports "dubious ownership" on the network
drive, run the `git config --global --add safe.directory` line it prints.

Sign in with a dashboard login and a Google Maps API key. The app only reads ArcGIS Online, so local testing is
safe. Google requests are billed as usual.

## Google Maps API key

Each user types a Google Maps API key at sign-in; Google bills that key's project. The Indiana team already has
one: ask **Scott Lowry** or **Ricardo** (HNTB Indiana). Never put a key in a file or in GitHub. To create a new
key (Directions API and Geocoding API, restricted, with a quota and a budget alert), see guide 9.9.

## Deploy

A push to GitHub does **not** deploy. To publish:

1. Test locally.
2. `app_dir` in `deploy_scenario_tool.R` (in the handover folder) points to `IN Dec 116 2025`. Change it only if
   you deploy from your own clone.
3. Run the script: `Rscript "<handover folder>\deploy_scenario_tool.R"`

The script updates the existing app (ID 17633235), so the address stays the same. Then do the checks in guide 10.1,
commit, and tag the deploy:

```powershell
git add app.R
git commit -m "Describe the change"
git tag -a deployed-YYYY-MM-DD -m "Deployed to shinyapps.io"
git push --follow-tags
```

## Changing station data

Stations and awards are not in this repository: they are rows in ArcGIS Online. Change them in the Coming Soon
Tracker, or with `tools/indiana_stations.R` and the Copilot skills in the `coming-soon-tracker` repository
(guide 9.17).

## Station categories

The app and the Tracker both turn the ArcGIS fields into categories. The rules are in guide 4.6, and the two copies
must stay in step: if you change one, change the other.
