# Development context: Indiana NEVI Scenario Analysis tool

This file explains **how the tool came to be and why it is built the way it is**. It is for the next maintainer, and
for an AI assistant (GitHub Copilot) working in this repository: read it before a larger change.

It was written in December 2026 at handover. Its sources are:
- the working notes the AI coding assistant (Claude Code) kept while the tool was developed (June to July 2026)
- the deployment history and the git history
- the handover guide `IN_NEVI_Technical_Handover.pdf` (handover folder
  `K:\Other IIJA States\Indiana NEVI\Handover_IN_NEVI_Tool`)

It is a summary, not a transcript. Section numbers refer to the guide.

## What the tool is for

INDOT's NEVI program funds DC fast chargers along FHWA's Alternative Fuel Corridors (AFCs). A corridor is built out
when there is a qualifying station at least every 50 miles of driving and within 1 mile of the corridor. This tool
answers two questions: **where are the gaps**, and **what if we add these sites?** It is an R Shiny app on
shinyapps.io (account `hntbok`, app ID 17633235). The station list behind it lives in ArcGIS Online, and the Coming
Soon Tracker (repository `coming-soon-tracker`) keeps that list current.

## Timeline

| When | What changed | Why |
|---|---|---|
| Nov 2025 – Oct 2026 | Every version is a folder under `C:\CTCR Mapping Tool`: `IN Nov 07 2025`, then `IN Dec 01 2025` to `IN Dec 116 2025` (the number kept counting into 2026) | There was no git: a change was a new folder |
| Jan – Jul 2026 | Deploys 85–107 to the first app ID (16176406) | Routine updates and data refreshes |
| Jun 2026 | New category `Other_Operational_ComingSoon` (`PlugShare_Operational` = Yes, checked first) | Coming Soon stations confirmed open on PlugShare must count as operational |
| Jun 2026 | NEVI Creditable split into **Pre-March 2026** and **Post-March 2026** sub-toggles, with `open_date` in popups and a brown triangle for Post-March | Manager request. The split is only in the display and the filter: `data_source` is unchanged |
| Jun 2026 | Live Dashboard KPI split into Pre/Post-March; chart labels matched to the KPI cards | Consistent wording across the tool |
| Jun 2026 | GOEVIN award list adopted as the authority for awarded sites; three stations removed after manager review (not NEVI compliant) | PlugShare is not the authority for awards |
| Jun – Jul 2026 | A small status service on Render (`nevi-status-api`, `STATUS_API_URL`) carried Tracker confirmations to this tool | Connect Cloud wipes the Tracker's files on restart |
| 17 Jul 2026 | **Moved to ArcGIS Online** ("Option B"): reads the hosted layers *Indiana NEVI Stations* and *Indiana R1 Awards*; the CSV copies were removed; Render retired | One source of truth for both apps (see below) |
| 20 Jul 2026 | New credential "ArcGIS sync v2" (adds the Audit Log); latitude/longitude recovered from geometry when missing; gap lines limited to Indiana; confidence values fixed | Lessons from the first days on ArcGIS (see below) |
| 22 Jul 2026 | First deploy to the current app ID 17633235 (version 109) | New app record on shinyapps.io |
| 3 Aug 2026 | Export Map: portrait Letter layout, title with gap and buffer, official layer names | Reports for INDOT |
| 25 Sep 2026 | ArcGIS token renewal; new category **EV Connect Exceptions** (`NEVI_creditable` = `Exception`) | INDOT may credit some EV Connect sites by exception |
| 13 Oct 2026 | Version 116: both Indiana Toll Road Exit 56 plazas count | The live version |
| 15 Dec 2026 | This repository created from `IN Dec 116 2025`; Copilot instructions and a deploy skill added | Handover |

## Design decisions, and why

- **ArcGIS Online is the database.** The usual options each failed one test:
  - A file inside the app vanishes when a cloud container restarts.
  - Points need a coordinate system.
  - INDOT staff must be able to open and fix the data in ArcGIS Pro or Map Viewer.
  - Two apps, a web map and a Pro project must all read one copy.

  The trade-off is speed, so the app reads each layer once per session and keeps it in memory (guide 4.10).
- **Field names are mapped back on read.** ArcGIS replaces dots in field names (`Total.Power..kW.` becomes
  `Total_Power__kW_`). `load_source_df()` strips punctuation on both sides and restores the original CSV names, so
  the rest of `app.R` did not have to change.
- **The classification rules exist twice**: here (`case_when`, guide 4.6) and in the Tracker. The order matters, because
  the first match wins:
  1. `PlugShare_Operational` = Yes
  2. Exception, before TBD and Tesla
  3. Coming Soon with TBD, before Tesla

  If you change one copy, change the other.
- **Secrets are in two files that are not in git.** `credentials.R` holds the dashboard logins and settings; `.Renviron`
  holds the ArcGIS sign-in. shinyapps.io does not accept `deployApp(envVars = …)`, so `.Renviron` is uploaded with the
  app. That is why the deploy script checks that it is present.
- **Each user brings a Google Maps key.** Driving distances come from the Google Directions API. The app caches
  distances, retries with back-off when Google says the quota is exceeded, and tests the key once at sign-in. The
  Indiana team's key is available from Scott Lowry or Ricardo (HNTB Indiana) (guide 9.9).
- **The AFC layer is national.** Corridors are filtered to `STATE == "IN"` before their parts are joined. Only the
  longest continuous run is kept, so no straight connector lines are drawn across other states.
- **Both apps read the `latitude` and `longitude` attributes, not the point geometry.** If one is missing, it is
  recovered from the geometry on read.
- **Confidence lives in `Coming_Soon_Status`**: Constructed = High, Announced = Medium, Planned = Low. Each level has its
  own value so that an edit in the Tracker comes back unchanged.

## Points that took time to get right

- `arcgisutils::auth_client(client =, secret =, host =)`: the arguments are `client` and `secret`. `set_arc_token()` is
  in **arcgisutils**, not arcgislayers.
- A credential's item access is fixed when it is created. To add an item, create a new credential (guide 4.12, 9.11).
- Deploy with `appId = 17633235`. A deploy without it once created a second app (`indiana-nevi-v2`).
- "Timeout was reached" while shinyapps.io starts instances usually means the upload worked. Open the app before
  trying again.
- `get_combined_data()` rebuilds each station group with a fixed column list (`all_columns`). A new field must be added
  there, or it disappears before it reaches the popups.
- The scenario cache key must include every toggle that changes which stations take part. The Pre/Post-March
  sub-toggles were added to it for this reason.
- In PowerShell, `R` repeats the last command. Type `R.exe` for an R console.

## Working with an AI assistant here

- `.github/copilot-instructions.md` holds the standing rules. `.github/skills/deploy-scenario-tool/` is the deploy
  procedure; Copilot runs it when you type `/deploy-scenario-tool`.
- Station data is not in this repository. To change stations, use the Tracker or the skills in `coming-soon-tracker`
  (guide 9.17).
- Ask the assistant to read this file and the README first, to show a dry run or a diff before any change, and never to
  commit `credentials.R` or `.Renviron`.
- The original AI conversations from 2025–2026 are not kept: Claude Code deletes sessions after 30 days. This file and
  the handover guide hold what they established.
