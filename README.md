# Indiana NEVI Scenario Analysis tool

An R Shiny dashboard for the INDOT NEVI program. It maps every EV fast-charging site that matters to Indiana's
Alternative Fuel Corridors and finds the gaps where the driving distance between stations is longer than the limit
(50 miles by default).

- **Live:** https://hntbok.shinyapps.io/indiana-nevi/ (shinyapps.io account `hntbok`, app ID 17633235)
- **Database:** ArcGIS Online, HNTB organization (`hntbcorp.maps.arcgis.com`). The app reads the *Indiana NEVI
  Stations* and *Indiana R1 Awards* layers. The Coming Soon Tracker (repository `coming-soon-tracker`) writes to them.
- **Full documentation:** `IN_NEVI_Technical_Handover.pdf` in the project's handover folder (`Handover_IN_NEVI_Tool`).
  Section numbers below refer to that guide.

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

## Two files that are not in git

The app needs two secret files in this folder, and `.gitignore` keeps them out of git:

- **`credentials.R`**: the dashboard logins. Without it the app stops at start-up.
- **`.Renviron`**: `ARC_SOURCE_ENABLED`, `ARC_CLIENT_ID` and `ARC_CLIENT_SECRET`. Without it the app starts with
  every value box at 0.

Copy both from the HNTB password manager (guide 9.1). Use the `.example` files only to see the expected shape.
**Never commit them, and never use `git add .`**: add files by name.

## Run it on your PC

```powershell
Rscript "<handover folder>\install_packages.R"     # once
cd "<your clone>\indiana-nevi-tool"
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

Sign in with a dashboard login and a Google Maps API key. The app only reads ArcGIS Online, so local testing is
safe. Google requests are billed as usual.

## Deploy

A push to GitHub does **not** deploy. To publish:

1. Test locally.
2. Set `app_dir` in `deploy_scenario_tool.R` to this folder. The script is in the handover folder.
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
