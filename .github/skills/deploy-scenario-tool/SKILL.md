---
name: deploy-scenario-tool
description: Use when asked to deploy, publish or release a change to the Indiana NEVI Scenario Analysis tool on shinyapps.io.
---

# Deploy the Scenario tool

1. `git status` and `git diff`: show the user what changed. `credentials.R`, `.Renviron` and `rsconnect/` must
   not appear as tracked or staged.
2. Check that the code parses: `Rscript -e "invisible(parse('app.R'))"`.
3. Ask the user to run the app locally and test the change:
   `Rscript -e "shiny::runApp(launch.browser = TRUE)"`. They sign in with a dashboard login and a Google
   Maps API key. The app only reads ArcGIS, so this is safe.
4. Check that `credentials.R` and `.Renviron` are present in this folder (do not open or print them). The
   deploy uploads both: shinyapps.io reads its settings from the bundled `.Renviron`.
5. **Ask before deploying**: "Deploy to the live Scenario tool now?" After a yes, run
   `Rscript "<handover folder>\deploy_scenario_tool.R"`. The script:
   - lists the files
   - stops if `app.R`, `credentials.R`, `.Renviron` or the boundary shapefile is missing
   - updates the existing app (ID 17633235)

   The first time on a PC, the user must connect the `hntbok` account (handover guide 9.10).
6. If it stops with "Timeout was reached" while starting instances, the upload usually worked: open
   https://hntbok.shinyapps.io/indiana-nevi/ before retrying.
7. Do the checks in handover guide 10.1. Then commit by name and tag the deploy:
   ```powershell
   git add app.R <other changed files>
   git commit -m "<what changed and why>"
   git tag -a deployed-YYYY-MM-DD -m "Deployed to shinyapps.io"
   git push --follow-tags
   ```
