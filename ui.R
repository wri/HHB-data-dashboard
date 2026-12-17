# ============================================================================
# UI (what the app looks like)
# ============================================================================
# Layout only: the city / age-group row and the 3 tabs
#   1. Heat-Health Mapping   2. Data Explorer   3. Information
# The logic that fills them in lives in server.R.
# All text comes from data/translations.xlsx via tr("key") (see global.R).
# ============================================================================

# One small map: coloured title, the map, and its horizontal legend below.
# The title bar is the dark end of the variable's map palette, and carries the
# unit for the legend numbers.
map_units <- c(mean_temp = "°C", population_density = "/ha", perc_informal = "%",
               perc_imperv = "%", perc_no_tree = "%")
mini_map_card <- function(column, output_id, tr) {
  color <- var_palette(column)[if (column == "population_density") 4 else 5]
  card(
    class = "mini-card",
    card_header(tags$span(var_label(column, tr), if (column %in% names(map_units)) sprintf("(%s)", map_units[[column]])),
                var_info(column, tr),
                class = "d-flex justify-content-between align-items-center gap-1",
                style = sprintf("background: %s; color: white;", color)),
    leafletOutput(output_id, height = "100%"),   # fills its grid cell
    uiOutput(paste0(output_id, "_legend"))
  )
}

# EN | PT links at the right of the tab bar. Each reloads the page in that
# language; the current one is shown in bold.
language_switch <- function(lang) {
  link <- function(code, label) {
    if (code == lang) tags$strong(label) else tags$a(href = paste0("?lang=", code), label)
  }
  tags$span(class = "small", link("en", "EN"), " | ", link("pt", "PT"))
}

# ---- Heat-Health Mapping tab pieces ------------------------------------------
map_card <- function(tr) card(
  class = "map-card",
  fill = FALSE,   # let the card grow to fit the maps and legend
  # One map for Total EDF; two side by side for the split view (server.R).
  tags$div(
    id = "explorer_maps",
    tags$div(
      tags$div(class = "map-head",
        uiOutput("explorer_title1")
      ),
      leafletOutput("explorer_map", height = 480)
    ),
    tags$div(class = "map2wrap", tags$div(class = "map-head", uiOutput("explorer_title2")),
             leafletOutput("explorer_map2", height = 480))
  ),
  uiOutput("explorer_legend")
)

curve_card <- function(tr) card(
  card_header(tr("curve_title")),
  # Chart on the left, a narrow legend to its right. The row grows to fill the
  # card (the card is as tall as the stats box beside it) and the chart fills
  # the row, never shorter than the minimum height.
  tags$div(
    style = "display: flex; gap: 8px; flex: 1 1 auto; min-height: 150px;",
    tags$div(style = "flex: 1; min-width: 0;", plotOutput("rr_curve", height = "100%",
                                                  hover = hoverOpts("curve_hover", delay = 80, delayType = "debounce", nullOutside = FALSE),
                                                  click = "curve_click")),
    tags$div(style = "flex: 0 0 130px; align-self: center;", uiOutput("rr_legend"))
  )
)

detail_card <- card(
  card_header(uiOutput("explorer_detail_title")),
  uiOutput("explorer_detail", style = "font-size: 13px;")   # smaller text for the stats
)

reference_cards <- function(tr) list(
  mini_map_card("mean_temp",          "mini_map_temp",        tr),
  mini_map_card("deprivation_group",  "mini_map_deprivation", tr),
  mini_map_card("population_density", "mini_map_density",     tr),
  mini_map_card("perc_informal",      "mini_map_informal",    tr),
  mini_map_card("perc_imperv",        "mini_map_imperv",      tr),
  mini_map_card("perc_no_tree",       "mini_map_tree",        tr)
)

# Top row = city / age-group controls, the curve, and the stats box; bottom
# row = main map(s) on the left and the six reference maps on the right (2 rows
# of 3, stretched to the same height as the main map card).
vulnerability_panel <- function(tr) {
  # What the main map(s) show: one map (total or disparity) or the two-map split.
  edf_view_choices <- setNames(c("total", "disparity", "split"),
                               # a zero-width space after "/" lets long names wrap there
                               gsub("/", "/\u200b", c(tr("view_total"), tr("view_disparity"), tr("view_split")), fixed = TRUE))
  nav_panel(
    tr("tab_mapping"), value = "mapping",
    layout_columns(
      col_widths = c(2, 6, 4),
      tags$div(
        selectInput("city", tr("label_city"), choices = cities, selected = cities[1]),
        uiOutput("age_group_ui"),
        selectInput("edf_view", tr("label_health_outcome"), choices = edf_view_choices, selected = "total"),
        # Optional. Choices (the city's neighborhoods) are filled in by server.R
        selectizeInput("zoom_barrio", tr("label_zoom_barrio"), choices = NULL,
                       options = list(placeholder = tr("zoom_barrio_placeholder"), plugins = list("clear_button")))
      ),
      curve_card(tr),
      detail_card
    ),
    layout_columns(
      col_widths = c(6, 6),
      map_card(tr),
      tags$div(class = "ref-grid", reference_cards(tr))
    )
  )
}

# ---- Information tab: glossary ------------------------------------------------
# Terms are spreadsheet keys (term name, definition); variables reuse their
# names and the same definitions as the (i) buttons.
glossary_card <- function(tr) {
  terms <- c("percentile", "relative_risk", "exposure", "vulnerability", "health_area", "ci")
  entry <- function(term, definition) list(tags$dt(term), tags$dd(definition))
  card(
    card_header(tr("glossary_title")),
    tags$dl(
      lapply(layer_vars, function(v) entry(var_label(v, tr), tr(paste0("info_", v)))),
      lapply(terms, function(t) entry(tr(paste0("term_", t)), tr(paste0("info_", t))))
    )
  )
}

# The page is built per visitor, in the language from the URL (?lang=pt).
ui <- function(request) {
  lang <- get_language(request$QUERY_STRING)
  tr <- make_tr(lang)

  page_fluid(
    title = tr("app_title"),
    lang = lang,
    theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#c1440e"),  # other looks: https://bootswatch.com

    # Small JavaScript helper for the Data Explorer map. The R code can't
    # change a map layer's opacity / stacking order / visibility without
    # redrawing (and re-zooming) the whole map, so R sends a message here
    # and we change the layer's "pane" in the browser instead.
    # (It retries for a few seconds in case the map isn't drawn yet.)
    tags$script(HTML("
      Shiny.addCustomMessageHandler('layer_style', function(layers) {
        function apply(tries) {
          var widget = HTMLWidgets.find('#dx_map');
          var map = widget && widget.getMap ? widget.getMap() : null;
          if (!map) { if (tries < 20) setTimeout(function() { apply(tries + 1); }, 250); return; }
          var missing = false;
          layers.forEach(function(layer) {
            var pane = map.getPane(layer.pane);
            if (!pane) { missing = true; return; }
            pane.style.opacity = layer.opacity;
            pane.style.zIndex = layer.z;
            pane.style.display = layer.show ? '' : 'none';
          });
          if (missing && tries < 20) setTimeout(function() { apply(tries + 1); }, 250);
        }
        apply(0);
      });

      // Keep the maps on the Heat-Health Mapping tab panning and zooming together.
      // Checks twice a second whether the maps exist and links them (a redrawn
      // map is a new object, so it gets linked again).
      var referenceMapIds = ['mini_map_temp', 'mini_map_deprivation', 'mini_map_density',
                             'mini_map_informal', 'mini_map_imperv', 'mini_map_tree'];
      function getMap(id) {
        var widget = HTMLWidgets.find('#' + id);
        return widget && widget.getMap ? widget.getMap() : null;
      }
      // Move every reference map to follow a main map: same centre, and the same
      // zoom CHANGE (each reference map starts fitted to the city, so we apply
      // the change in zoom rather than copying the zoom level).
      function moveReferenceMaps(source) {
        referenceMapIds.forEach(function(id) {
          var ref = getMap(id);
          if (!ref || !ref._mapPane || !source._mapPane || ref._baseZoom === undefined) return;
          ref.setView(source.getCenter(), ref._baseZoom + (source.getZoom() - ref._mainBaseZoom), {animate: false});
        });
      }
      setInterval(function() {
        var mapA = getMap('explorer_map'), mapB = getMap('explorer_map2');
        if (!mapA) return;

        // the two split maps follow each other
        if (mapB && !(mapA._synced === mapB && mapB._synced === mapA)) {
          mapA._synced = mapB; mapB._synced = mapA;
          var busy = false;
          function follow(from, to) {
            from.on('moveend zoomend', function() {
              if (busy || !from._mapPane || !to._mapPane) return;   // a redrawn map
              busy = true;
              to.setView(from.getCenter(), from.getZoom(), {animate: false});
              busy = false;
            });
          }
          follow(mapA, mapB); follow(mapB, mapA);
          mapB.setView(mapA.getCenter(), mapA.getZoom(), {animate: false});
        }

        // reference maps follow the main map(s)
        [mapA, mapB].forEach(function(main) {
          if (main && !main._refHandler) {
            main._refHandler = true;
            main.on('moveend zoomend', function() { moveReferenceMaps(main); });
          }
        });
        referenceMapIds.forEach(function(id) {
          var ref = getMap(id);
          if (ref && ref._followsMain !== mapA) {
            // The main map was (re)built. Put this reference map back at the city
            // view, then apply however far the main map is zoomed in from its own.
            ref._afterRefit = null;
            if (ref._refit) ref._refit();
            ref._followsMain = mapA;
            ref._baseZoom = ref.getZoom();
            ref._mainBaseZoom = mapA._cityZoom !== undefined ? mapA._cityZoom : mapA.getZoom();
            // If this map refits itself later (e.g. the window is resized), it goes
            // back to the city view; put it back in step with the main map's zoom.
            ref._afterRefit = (function(r, main) { return function() {
              if (!main._mapPane) return;   // the main map was replaced; relinked shortly
              r._baseZoom = r.getZoom();
              r.setView(main.getCenter(), r._baseZoom + (main.getZoom() - r._mainBaseZoom), {animate: false});
            }; })(ref, mapA);
            ref._afterRefit();
          }
        });
      }, 500);
    ")),

    tags$script(src = "Sortable.min.js"),   # drag-and-drop library (saved in www/)

    tags$style(HTML("
      /* Vulnerability maps: one column for Total, two side by side for Split. Both
         map widgets stay in the page permanently (rebuilding them made the left
         map lose its hover/click events); only their layout changes. */
      #explorer_maps { display: grid; gap: 0.5rem; grid-template-columns: minmax(0, 1fr); }
      #explorer_maps.split { grid-template-columns: repeat(2, minmax(0, 1fr)); }
      #explorer_maps:not(.split) .map2wrap { display: none; }

      /* Selected barrio's value on a legend bar: a blue line (colour set in
         server.R) with a thin dark casing, the same height as the bar */
      .legend-bar { position: relative; }
      .legend-marker { position: absolute; top: 0; bottom: 0; width: 3px; margin-left: -1.5px;
                       border-radius: 1px; box-shadow: 0 0 0 1px #111; }

      /* Legend labels, placed on the class edges (see class_legend in global.R) */
      .legend-labels { position: relative; height: 1.3em; line-height: 1.3; }
      .legend-labels span { position: absolute; top: 0; white-space: nowrap; }
      .mini-legend .legend-labels, .dx-key .legend-labels { font-size: 10.5px; }

      /* (i) definition buttons */
      .info-btn { border: 0; background: none; padding: 0 0 0 4px; color: inherit; opacity: 0.75; line-height: 1; }
      .info-btn:hover, .info-btn:focus-visible { opacity: 1; }

      /* Long dropdown choices wrap inside the box instead of running past it */
      .selectize-input .item, .selectize-dropdown .option { white-space: normal; overflow-wrap: break-word; }
      .selectize-control.single .selectize-input { padding-right: 28px !important; }   /* room for the arrow */
      .selectize-control.single .selectize-input > input { max-width: 100%; }

      /* Don't fade the curve chart and its legend while a hover redraws them */
      #rr_curve.recalculating, #rr_legend.recalculating { opacity: 1; }

      /* The two maps share title / map rows, so split maps stay level. */
      #explorer_maps > div { display: grid; grid-template-rows: subgrid; grid-row: span 2; }
      .map-head { display: flex; flex-wrap: wrap; align-items: center; gap: 4px 8px; }

      /* Less padding around the main map's legend */
      .map-card .card-body { gap: 0.15rem; padding-bottom: 0.5rem; }

      /* Less padding around the reference maps and their legends */
      .mini-card .card-body { padding: 0.5rem; gap: 0.5rem; }   /* gap under the map = padding at its sides */

      /* Reference maps: white background */
      [id^=\"mini_map_\"].leaflet-container { background: white; }

      /* Reference maps in a 3 x 2 grid that fills the height of the main map card */
      .ref-grid { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); grid-template-rows: repeat(2, minmax(0, 1fr)); gap: 0.5rem; height: 100%; }
      .ref-grid .card { min-height: 0; margin-bottom: 0; }

      /* Data Explorer layer rows: handle, name, histogram icon, expand arrow.
         The legend and opacity slider are hidden until the row is expanded. */
      .dx-row { display: flex; flex-wrap: wrap; align-items: center; padding: 4px 0; border-bottom: 1px solid #eee; background: white; }
      .dx-handle { cursor: grab; color: #999; padding: 0 8px 0 2px; font-size: 16px; user-select: none; }
      .dx-name { flex: 1; min-width: 0; overflow: hidden; white-space: nowrap; text-overflow: ellipsis; }
      .dx-name label { white-space: nowrap; }
      .dx-row .shiny-input-container { margin: 0 !important; width: auto !important; }
      .dx-row .form-check, .dx-row .checkbox { margin: 0; min-height: 0; }
      .dx-hist { padding: 0 6px; color: #555; }
      .dx-toggle { cursor: pointer; color: #777; padding: 0 6px; user-select: none; transition: transform 0.1s; }
      .dx-row.open .dx-toggle { transform: rotate(90deg); }
      .dx-detail { display: none; flex-basis: 100%; padding: 2px 8px 6px 26px; font-size: 13px; }
      .dx-row.open .dx-detail { display: block; }
      .dx-detail .shiny-input-container { width: 100% !important; }
      /* Opacity slider: hide the 0 / 1 end labels and the value bubble */
      .dx-detail .irs-min, .dx-detail .irs-max, .dx-detail .irs-single,
      .dx-detail .irs-from, .dx-detail .irs-to, .dx-detail .irs-grid { display: none; }
      .dx-detail .irs { height: 26px; margin-top: -14px; }   /* pull the slider up toward the legend */
      .dx-detail .dx-key { margin-top: 8px; }                /* space between layer name and legend */
      .dx-detail .form-group { margin-bottom: 0; }
    ")),

    # Toggle the map layout when the view radio changes, and make the Data
    # Explorer layer list draggable.
    tags$script(HTML("
      $(document).on('shiny:inputchanged', function(e) {
        if (e.name === 'edf_view') {
          var maps = document.getElementById('explorer_maps');
          if (maps) maps.classList.toggle('split', e.value === 'split');
        }
      });
      // The six small-map card titles are all the same height: if one needs two
      // lines they all get two. Re-measured whenever the grid changes width.
      function equalizeMiniHeaders() {
        var headers = Array.from(document.querySelectorAll('.ref-grid .card-header'));
        if (!headers.length) return;
        headers.forEach(function(h) { h.style.minHeight = ''; });
        var tallest = Math.max.apply(null, headers.map(function(h) { return h.offsetHeight; }));
        headers.forEach(function(h) { h.style.minHeight = tallest + 'px'; });
      }
      $(document).on('shiny:connected', function() {
        var grid = document.querySelector('.ref-grid');
        if (grid && window.ResizeObserver) new ResizeObserver(equalizeMiniHeaders).observe(grid);
        if (document.fonts && document.fonts.ready) document.fonts.ready.then(equalizeMiniHeaders);
        equalizeMiniHeaders();
      });
      window.addEventListener('resize', equalizeMiniHeaders);
      $(document).on('shown.bs.tab', equalizeMiniHeaders);   // the grid has no size while its tab is hidden
      // Curve hover highlighting is cleared when the mouse leaves the chart.
      $(document).on('mouseleave', '#rr_curve', function() {
        Shiny.setInputValue('curve_leave', true, {priority: 'event'});
      });
      // Close an open (i) definition on a click anywhere else, or on Escape.
      function closeDefinitions(target) {
        document.querySelectorAll('.info-btn[aria-describedby]').forEach(function(button) {
          if (!target || !button.contains(target)) button.click();
        });
      }
      document.addEventListener('click', function(e) {
        if (!e.target.closest('.popover')) closeDefinitions(e.target);
      }, true);   // capture phase: the maps stop click events from bubbling
      document.addEventListener('keydown', function(e) {
        if (e.key === 'Escape') closeDefinitions(null);
      });
      function initDxSortable() {
        var list = document.getElementById('dx_list');
        if (!list || list._sortable) return;
        list._sortable = Sortable.create(list, {
          handle: '.dx-handle', animation: 120,
          onEnd: function() {
            var ids = Array.from(list.children).map(function(row) { return row.getAttribute('data-id'); });
            Shiny.setInputValue('dx_order', ids, {priority: 'event'});
          }
        });
      }
      new MutationObserver(initDxSortable).observe(document.documentElement, {childList: true, subtree: true});
    ")),

    navset_tab(
      id = "main_tabs",

      vulnerability_panel(tr),

      # ---- TAB 2: Data Explorer ------------------------------------------
      nav_panel(
        tr("tab_explorer"), value = "dx",
        # This tab has its own City / Age group dropdowns.
        layout_columns(
          col_widths = c(3, 3),
          selectInput("dx_city", tr("label_city"), choices = cities, selected = cities[1]),
          uiOutput("dx_age_group_ui")
        ),
        layout_columns(
          col_widths = c(4, 8),
          card(
            height = 860,
            card_header(tr("dx_layers")),
            tags$div(style = "overflow-y: auto;", uiOutput("dx_controls"))
          ),
          card(
            height = 860,
            full_screen = TRUE,
            card_header(tr("dx_map")),
            leafletOutput("dx_map", height = 780)
          )
        )
      ),

      # ---- TAB 3: Information --------------------------------------------
      nav_panel(
        tr("tab_info"), value = "info",
        # The text is info_body in data/translations.xlsx. The box is left out
        # while that cell is empty.
        if (has_text("info_body")) card(
          card_header(tr("info_title")),
          text_paragraphs(tr("info_body"))
        ),
        glossary_card(tr)
      ),

      # Language switch, pushed to the right of the tabs.
      nav_spacer(),
      nav_item(language_switch(lang))
    )
  )
}
