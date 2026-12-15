// =============================================================================
// Export Map (Phase 1) - capture the analyzed scenario map into a print layout
// and download it as PNG or PDF.
//
// Flow: server shows the export modal, then sends 'nevi_export_capture'.
//  1. The map container is temporarily resized to the layout frame's aspect at
//     1.5x resolution, auto-framed on Indiana, captured with
//     leaflet-simple-map-screenshoter (html2canvas mis-renders Leaflet's
//     translate3d panes), then RESTORED to the original size/view. If the capture
//     comes back blank or stalls, the resolution steps down and retries.
//  2. The on-map legend (#scenario-map-legend) is CLONED into the side panel.
//  3. A segmented scale bar is computed from the framed view.
//  4. Downloads re-capture #export_layout with html2canvas at 3x (static DOM,
//     which html2canvas handles correctly).
// =============================================================================

(function () {
  var MAP_ID = "enhanced_scenario_map";

  // The export ALWAYS uses the auto-framed Indiana view: consistent output every
  // time, and no on-demand re-capturing (which proved slow and unreliable).
  // Capture resolution multiplier. 1.5x is the highest value that reliably renders
  // here: at 2x the screenshot plugin returned a blank/unrendered canvas (the
  // container becomes ~1600x1240+ and the capture silently produces nothing).
  // degradeFactor() steps it down and re-captures if a blank still comes back.
  // 1x: capture at the frame's own pixel size. The screenshot plugin rasterises on
  // the main thread, so its cost scales with canvas area - dropping 1.25 -> 1 cuts
  // that work by ~36% and is the single biggest lever on export speed. The portrait
  // layout already makes the map physically larger on the page, which is what makes
  // the gaps readable; the PDF is still composed at 2x on top of this.
  var exportState = { factor: 1, hideStations: false };
  var FACTOR_STEPS = [1, 0.9, 0.8];
  var capturing = false;

  function setStatus(msg, isError) {
    var el = document.getElementById("nevi_export_status");
    if (el) {
      el.textContent = msg;
      el.style.color = isError ? "#cf222e" : "#57606a";
    }
  }

  function getLeafletMap() {
    try {
      var w = HTMLWidgets.find("#" + MAP_ID);
      return w ? w.getMap() : null;
    } catch (e) { return null; }
  }

  // Segmented scale bar (ArcGIS style) computed from the framed view.
  // factor = map-pixels per displayed-pixel (capture is factor x frame size).
  function buildScaleBar(factor) {
    factor = factor || 1;
    var map = getLeafletMap();
    var box = document.getElementById("nevi_export_scale");
    if (!map || !box) return;
    try {
      var size = map.getSize(), y = size.y / 2, x0 = size.x / 2;
      var p1 = map.containerPointToLatLng([x0, y]);
      var p2 = map.containerPointToLatLng([x0 + 160 * factor, y]);
      var milesRef = map.distance(p1, p2) / 1609.344;
      var nice = [1, 2, 4, 5, 10, 20, 40, 50, 100, 200].filter(function (v) { return v <= milesRef; }).pop() || 1;
      var px = Math.round(160 * nice / milesRef);
      var seg = px / 4, segs = "";
      for (var i = 0; i < 4; i++) {
        segs += "<div style='width:" + seg + "px;height:7px;display:inline-block;" +
                "background:" + (i % 2 ? "#ffffff" : "#24292f") + ";" +
                "border:1px solid #24292f;border-left:" + (i ? "none" : "1px solid #24292f") + ";'></div>";
      }
      box.innerHTML =
        "<div style='display:flex;justify-content:space-between;width:" + px + "px;" +
        "font-size:10px;color:#24292f;margin-bottom:1px;'>" +
        "<span>0</span><span>" + (nice / 2) + "</span><span>" + nice + " mi</span></div>" +
        "<div style='font-size:0;line-height:0;'>" + segs + "</div>";
      box.style.display = "";
    } catch (e) { box.style.display = "none"; }
  }

  function cloneLegend() {
    var src = document.getElementById("scenario-map-legend");
    var dst = document.getElementById("nevi_export_legend");
    if (!dst) return;
    if (!src) {
      dst.innerHTML = "<div style='font-size:12px;color:#57606a'>(legend not available - no layers visible)</div>";
      return;
    }
    dst.innerHTML = src.outerHTML;
    // Stations hidden on the map (Turn Off Stations) -> drop their symbols from the
    // exported legend too, so it only explains what is actually drawn. The layer
    // names appear in the parameters table instead.
    if (exportState.hideStations) {
      var stationBlock = dst.querySelector(".legend-stations");
      if (stationBlock) stationBlock.remove();
    }
  }

  // Step the capture resolution down one notch. Returns FALSE when already at the
  // lowest step, so callers know to stop retrying and report an honest failure.
  function degradeFactor() {
    var i = FACTOR_STEPS.indexOf(exportState.factor);
    if (i === -1) { exportState.factor = FACTOR_STEPS[FACTOR_STEPS.length - 1]; return true; }
    if (i >= FACTOR_STEPS.length - 1) return false;
    exportState.factor = FACTOR_STEPS[i + 1];
    return true;
  }

  // Indiana's true extent (S/W to N/E). Previously padded out to 37.70/-88.20 ->
  // 41.80/-84.70, which framed a band of neighbouring states around it. Tightened
  // to the actual borders so the export zooms in on Indiana and the red/green
  // corridor gaps read clearly.
  // Trimmed inside Indiana's borders (not to them): fitBounds guarantees the box is
  // fully visible, so using the exact borders still left slivers of neighbouring
  // states on the long axis. Pulling in ~0.1 deg and dropping padding to 2px zooms
  // the state to fill the portrait frame, which is what makes the gaps legible.
  var INDIANA_BOUNDS = [[37.87, -87.95], [41.70, -84.90]];
  var FIT_PADDING = [2, 2];

  function captureMap(attempt) {
    attempt = attempt || 0;
    var mapEl = document.getElementById(MAP_ID);
    var img = document.getElementById("nevi_export_mapimg");
    if (!mapEl || !img) {              // modal DOM may not be painted yet
      if (attempt < 10) return setTimeout(function () { captureMap(attempt + 1); }, 200);
      return setStatus("Export failed: map element not found.", true);
    }
    if (capturing) return;             // one capture at a time
    capturing = true;

    var map = getLeafletMap();
    var savedCenter = map ? map.getCenter() : null;
    var savedZoom = map ? map.getZoom() : null;
    var frameEl = document.querySelector(".exp-mapframe");
    var mapWidget = document.getElementById(MAP_ID);
    var savedW = mapWidget ? mapWidget.style.width : null;
    var savedH = mapWidget ? mapWidget.style.height : null;
    var factor = exportState.factor;

    if (map && frameEl && mapWidget) {
      setStatus("Framing map and loading tiles...");
      var fw = frameEl.clientWidth || 800, fh = frameEl.clientHeight || 620;
      // Capture at the frame's EXACT aspect so the image fills it (scale bar sits
      // on the map), at `factor` x resolution for sharp print output.
      mapWidget.style.width = (fw * factor) + "px";
      mapWidget.style.height = (fh * factor) + "px";
      // invalidateSize is CRITICAL: Leaflet's cached size is stale after both the
      // modal opening (scrollbar removal) and the resize above.
      map.invalidateSize({ animate: false });
      map.fitBounds(INDIANA_BOUNDS, { padding: FIT_PADDING, animate: false });
    } else if (map) {
      setStatus("Framing map and loading tiles...");
      map.invalidateSize({ animate: false });
      map.fitBounds(INDIANA_BOUNDS, { padding: FIT_PADDING, animate: false });
    }

    var controls = mapEl.querySelector(".leaflet-control-container");
    // Attach the screenshooter to THIS map instance, not to `window`. renderLeaflet
    // rebuilds the scenario map every time the analysis re-runs, so a window-level
    // shooter kept pointing at the previous, detached map object and captured a
    // blank grey image on every export after the first analysis re-run.
    var shooter = null;
    if (map && window.L && L.simpleMapScreenshoter) {
      if (!map._neviShooter) {
        map._neviShooter = L.simpleMapScreenshoter({
          hidden: true, preventDownload: true,
          hideElementsWithSelectors: [".leaflet-control-container"]
        }).addTo(map);
      }
      shooter = map._neviShooter;
    }

    var finished = false, watchdog = null;
    function finish(ok, payload, silent) {
      if (finished) return;            // idempotent: watchdog + capture can both call
      finished = true;
      capturing = false;
      if (watchdog) clearTimeout(watchdog);
      if (controls) controls.style.visibility = "";

      // SHOW THE RESULT FIRST. Restoring the live map re-renders it and reloads a
      // full set of tiles - doing that before painting the image made the export
      // feel ~twice as slow as it is, because the user waited on work they never
      // see (the live map is hidden behind the modal anyway).
      if (ok) {
        img.src = payload;
        cloneLegend();
        setStatus("Ready - use the buttons below to download.");
      } else if (!silent) {
        setStatus("Capture failed (" + payload + "). If this mentions a tainted canvas, " +
                  "the basemap tiles were loaded without CORS - reload the app and re-run the analysis.", true);
      }

      // Restore the live map afterwards, off the critical path.
      setTimeout(function () {
        if (mapWidget && savedW !== null) { mapWidget.style.width = savedW; mapWidget.style.height = savedH; }
        if (map) map.invalidateSize({ animate: false });
        if (map && savedCenter) map.setView(savedCenter, savedZoom, { animate: false });
      }, 0);
    }

    // Wait for the re-framed tiles to ACTUALLY finish loading before capturing.
    // A fixed delay was a guess: after the resize the map needs ~4x more tiles, and
    // if they had not painted yet the capture came back blank/grey. Leaflet's tile
    // layer fires 'load' when every visible tile is in, so listen for that and only
    // fall back to a timer if it never fires.
    function whenTilesReady(cb) {
      // 5s cap (was 12s): if 'load' has already fired before we attached, or a tile
      // errors, we would otherwise sit idle for the full timeout doing nothing -
      // which is most of the "export is slow" complaint.
      var TILE_TIMEOUT = 5000, done = false;
      function go() { if (!done) { done = true; cb(); } }
      var layer = null;
      try {
        map.eachLayer(function (l) { if (!layer && l instanceof L.TileLayer) layer = l; });
      } catch (e) { layer = null; }
      if (!layer) return setTimeout(go, 800);
      if (layer.isLoading && !layer.isLoading()) {
        setTimeout(go, 120);           // already idle - brief settle for rendering
      } else {
        layer.once("load", function () { setTimeout(go, 120); });
      }
      setTimeout(go, TILE_TIMEOUT);    // safety net if 'load' never fires
    }

    whenTilesReady(function () {
      var usePlugin = !!shooter;
      setStatus("Capturing map (" + (usePlugin ? "leaflet screenshoter" : "html2canvas fallback") +
                ") - this can take ~10 seconds...");
      buildScaleBar(factor);           // scale reflects the framed (captured) view
      // Watchdog: if the engine stalls, restore the map and auto-retry once at a
      // lighter resolution instead of stranding the map at capture size.
      watchdog = setTimeout(function () {
        finish(false, "timeout", true);
        if (degradeFactor()) {
          setStatus("Capture stalled - retrying at lower resolution...");
          setTimeout(function () { captureMap(0); }, 500);
        } else {
          setStatus("Capture timed out at every resolution (engine: " +
                    (usePlugin ? "leaflet screenshoter" : "html2canvas") +
                    "). Reload the page and re-run the analysis.", true);
        }
      }, 25000);
      try {
        if (usePlugin) {
          shooter.takeScreen("image")
            .then(function (dataUrl) {
              // Blank-capture guard: a real map screenshot is hundreds of KB; a
              // blank/uniform image compresses to almost nothing. Rather than
              // showing an empty grey frame and reporting "Ready", say so.
              if (!dataUrl || dataUrl.length < 20000) {
                // Blank capture: step the resolution down and try again before
                // giving up (large canvases are what the plugin chokes on).
                if (degradeFactor()) {
                  finish(false, "blank", true);          // silent - retry follows
                  setStatus("Capture came back blank - retrying at lower resolution...");
                  setTimeout(function () { captureMap(0); }, 400);
                } else {
                  finish(false, "the map came back blank at every resolution - reload the page " +
                                "and re-run the analysis", false);
                }
                return;
              }
              finish(true, dataUrl);
            })
            .catch(function (err) { finish(false, err); });
        } else {
          // Fallback if the plugin failed to load (container already at factor x,
          // so capture at scale 1 - no further multiplication).
          if (controls) controls.style.visibility = "hidden";
          html2canvas(mapEl, { useCORS: true, scale: 1, logging: false, backgroundColor: "#ffffff" })
            .then(function (canvas) { finish(true, canvas.toDataURL("image/png")); })
            .catch(function (err) { finish(false, err); });
        }
      } catch (err) { finish(false, err); }
    });
  }

  Shiny.addCustomMessageHandler("nevi_export_capture", function (msg) {
    exportState.factor = FACTOR_STEPS[0];   // start at the highest reliable step
    exportState.hideStations = !!(msg && msg.hideStations);
    setTimeout(function () { captureMap(0); }, 200);  // let the modal render first
  });

  // Called by the modal's Download buttons. Layout is static DOM: html2canvas is
  // reliable here; 3x scale gives ~300+ DPI at Letter size.
  window.neviExportDownload = function (fmt) {
    var layout = document.getElementById("export_layout");
    var img = document.getElementById("nevi_export_mapimg");
    if (!layout) return;
    if (!img || !img.src || img.src === window.location.href) {
      return setStatus("Map capture not ready yet - wait for 'Ready' above.", true);
    }
    setStatus("Building " + fmt.toUpperCase() + "...");
    var stamp = new Date().toISOString().slice(0, 10);
    // scale 2 (was 3): the portrait layout is ~850x900, so scale 3 meant rasterising
    // ~6.7 MILLION pixels on the main thread - long enough for the browser to show
    // its "wait or close program" dialog. Scale 2 is ~3 million and still ~200 DPI
    // on a US Letter page, which prints cleanly.
    html2canvas(layout, { useCORS: true, scale: 2, logging: false, backgroundColor: "#ffffff" })
      .then(function (canvas) {
        if (fmt === "png") {
          var a = document.createElement("a");
          a.download = "NEVI_Scenario_Analysis_" + stamp + ".png";
          a.href = canvas.toDataURL("image/png");
          a.click();
        } else {
          var jsPDF = window.jspdf.jsPDF;
          // PORTRAIT US Letter: the layout is now taller than wide to suit Indiana's
          // shape, so the page must match or the map would be scaled down to fit.
          var pdf = new jsPDF({ orientation: "portrait", unit: "in", format: "letter" });
          var margin = 0.3, pw = 8.5 - 2 * margin, ph = 11 - 2 * margin;
          var ar = canvas.width / canvas.height;
          var w = pw, h = w / ar;
          if (h > ph) { h = ph; w = h * ar; }
          pdf.addImage(canvas.toDataURL("image/png"), "PNG",
                       margin + (pw - w) / 2, margin + (ph - h) / 2, w, h);
          pdf.save("NEVI_Scenario_Analysis_" + stamp + ".pdf");
        }
        setStatus("Ready - use the buttons below to download.");
      })
      .catch(function (err) { setStatus("Download failed: " + err, true); });
  };
})();
