# Results app: domestic wells in and near flood zones in Kern, Kings and Tulare counties. Shows the committed results
# only; its data file is written by scripts/25_app_data.R and the display helpers are in R/helpers.R (loaded by Shiny).
# Run from the project root with shiny::runApp("app").
library(shiny)
library(bslib)
library(leaflet)
library(sf)

app <- readRDS("data/app_data.rds")
sections <- app$sections
systems <- app$systems
communities <- app$communities
meta <- app$meta
places <- sort(unique(sections$nearest_place))
county_names <- sort(unique(sections$county))
fmt <- function(x) format(x, big.mark = ",")
# USGS National Map tiles: public domain, no key.
usgs_tiles <- function(service) sprintf("https://basemap.nationalmap.gov/arcgis/rest/services/%s/MapServer/tile/{z}/{y}/{x}", service)

# Water systems without a service area are drawn as points, one marker per well.
is_area <- grepl("POLYGON", st_geometry_type(systems))
sys_area <- systems[is_area, ]
sys_point <- suppressWarnings(st_cast(st_cast(systems[!is_area, ], "MULTIPOINT"), "POINT"))
sys_point$marker <- paste0("sys_", sys_point$pwsid, "_", seq_len(nrow(sys_point)))

swatch <- function(label, fill, border = fill, dash = "solid")
  span(class = "key", tags$i(class = "swatch", style = sprintf("background:%s;border:1.5px %s %s", fill, dash, border)), label)
layer_style <- list(
  fema_1pct = list(fill = "#37474f", opacity = 0.14, line = "#37474f", weight = 1.4, dash = NULL),
  dwr_awareness = list(fill = "#6d4c1d", opacity = 0.22, line = "#6d4c1d", weight = 1.2, dash = NULL),
  fema_0.2pct = list(fill = "#37474f", opacity = 0.05, line = "#37474f", weight = 1.2, dash = "5 4"),
  observed_2023 = list(fill = "#12a5bd", opacity = 0.75, line = "#12a5bd", weight = 0, dash = NULL),
  observed_2017 = list(fill = "#0b4f86", opacity = 0.6, line = "#0b4f86", weight = 0, dash = NULL),
  damage = list(fill = "#111111", opacity = 0, line = "#d81b9a", weight = 3, dash = NULL))
layer_names <- list(
  swatch("High-risk flood zone (FEMA)", "#37474f33", "#37474f"), swatch("High-risk flood zone (state)", "#6d4c1d44", "#6d4c1d"),
  swatch("Moderate-risk flood zone (FEMA)", "#37474f11", "#37474f", "dashed"),
  swatch("Background: radar water, Jan to May 2023", "#12a5bd"), swatch("Background: radar water, Jan to Mar 2017", "#0b4f86"),
  swatch("Sections with flood damage found in 2023", "transparent", "#d81b9a"),
  swatch("Water systems, by screening group", "#8a63c4"))

tier_switches <- lapply(seq_along(tier_palette()), function(i) { t <- names(tier_palette())[i]
  span(class = "tier-switch", tags$i(class = "swatch ramp", style = paste0("background:", tier_key(t))), span(class = "what", unname(tier_label[t])), textOutput(paste0("n_tier_", i), inline = TRUE)) })

distance_input <- function(id) radioButtons(id, "Count as near a flood zone", selected = meta$near_m,
                                            choices = setNames(meta$distances, sprintf("Within %s m (%s ft)", meta$distances, feet(meta$distances))))
tier_choices <- setNames(tier_ids, tier_label[tier_ids])
empty_text <- function(what) list(emptyTable = sprintf("No %s match these filters.", what), zeroRecords = sprintf("No %s match this search.", what))

css <- "
.leaflet-container,.irs{font-family:'Times New Roman',Times,serif!important}
.key{display:inline-flex;align-items:flex-start;font-size:.9rem;line-height:1.3}
.swatch{flex:none;width:14px;height:14px;margin:2px 7px 0 0;border-radius:2px}
#layers .checkbox label,#tiers .checkbox label{display:flex} #layers .checkbox input,#tiers .checkbox input{flex:none;margin-right:7px}
#tiers .checkbox label>span{flex:1} .tier-switch{display:flex;align-items:flex-start;gap:8px;font-size:.9rem;line-height:1.3} .tier-switch .what{flex:1} .tier-switch .shiny-text-output{color:#5f5d57;font-variant-numeric:tabular-nums}
.tier-switch .ramp{margin:2px 0 0} .swatch.ramp,.badge-key i.ramp{width:34px}
.badge-key{display:inline-flex;align-items:center;font-weight:600;white-space:nowrap}
.badge-key i{width:14px;height:14px;margin-right:6px;border-radius:2px;border:1.5px solid #3a3936}
#card h3{font-size:1.15rem;margin:0 0 2px} #card .sub{color:#5f5d57;font-size:.88rem;margin-bottom:10px}
#card .lead{font-size:1rem;margin-bottom:10px} #card .note,.hint{color:#5f5d57;font-size:.84rem}
#card dl{margin:0 0 10px} #card dt{font-weight:400;color:#5f5d57;font-size:.84rem;margin-top:7px} #card dd{margin:0;font-weight:600}
#card table{width:100%;font-size:.88rem;margin-bottom:8px;font-variant-numeric:tabular-nums}
#card th{font-weight:400;color:#5f5d57} #card td,#card th{padding:3px 4px;border-bottom:1px solid #e6e4de;text-align:right}
#card td:first-child,#card th:first-child{text-align:left}
.leaflet-context-pane,.leaflet-context-pane canvas{pointer-events:none!important}
.navbar .place{font-size:.8rem;font-weight:400;opacity:.9;display:block}
@media (max-width:767px){
#map{height:62vh!important;min-height:360px}
.navbar-brand{white-space:normal;max-width:calc(100vw - 95px);font-size:1rem;line-height:1.25}
}
.method{max-width:760px} .method h2{font-size:1.2rem;margin-top:1.6rem} .method table{font-size:.92rem} .method caption{caption-side:top}
.start{max-width:980px;margin:0 auto;padding:8px 4px 40px;font-size:1.02rem;line-height:1.55} .start h1{font-size:1.75rem;margin:.4rem 0 .6rem}
.start h2{font-size:1.3rem;margin:2.1rem 0 .5rem} .start .lead{font-size:1.12rem;font-weight:400} .start .go{display:flex;flex-wrap:wrap;gap:10px;margin:14px 0 22px}
.start .count{color:#5f5d57;font-size:.92rem} .tier-table td:nth-child(2){white-space:nowrap}
.start dl{display:grid;grid-template-columns:200px 1fr;gap:8px 18px} .start dt,.start dd{margin:0}
@media (max-width:767px){.tier-table td,.tier-table th{padding:6px 5px} .tier-table td:nth-child(2){white-space:normal} .tier-table tr>:nth-child(n+4){display:none} .start h1{font-size:1.4rem} .start dl{display:block} .start dd{margin-bottom:10px} .start table{font-size:.88rem}}
.summary{margin-bottom:6px} table.dataTable{font-size:.88rem} table.dataTable thead th{font-weight:600} .sys-key{display:flex;flex-wrap:wrap;gap:4px 14px;margin:-6px 0 10px 28px}
"

# Zoom to a box after a tab switch: the map first has to measure itself again, or it zooms in too far.
fit_js <- "Shiny.addCustomMessageHandler('fit', function(b) { setTimeout(function() {
  var m = HTMLWidgets.find('#map').getMap(); m.invalidateSize(false);
  m.fitBounds([[b[1], b[0]], [b[3], b[2]]], {maxZoom: 13, padding: [25, 25]});
}, 150); });"

ui <- page_navbar(
  title = div("Flood Exposure of Domestic Wells in the Southern San Joaquin Valley", span(class = "place", "Kern, Kings and Tulare counties, California")),
  window_title = "Flood Exposure of Domestic Wells in the Southern San Joaquin Valley", id = "tab", lang = "en",
  theme = bs_theme(version = 5, primary = "#2b4a6f", base_font = font_collection("Times New Roman", "Times", "serif"), font_scale = 1.08), navbar_options = navbar_options(bg = "#2b4a6f", theme = "dark"),
  header = tags$head(tags$style(HTML(css)), tags$script(HTML(fit_js))),

  nav_panel("Start here", start_page(sections, meta, div(class = "go", actionButton("go_map", "Open the map", class = "btn-primary"),
                                                         actionButton("go_list", "See the screening list")))),

  nav_panel("Map", layout_sidebar(
    border = FALSE, fillable = TRUE, padding = 0,
    sidebar = sidebar(
      width = 300, title = NULL,
      selectizeInput("place", "Find a community", choices = c("Type a name" = "", places)),
      distance_input("dist_map"),
      div(checkboxGroupInput("tiers", "Flood exposure (number of squares)", choiceNames = tier_switches, choiceValues = names(tier_palette()), selected = names(tier_palette())),
          p(class = "hint", "Darker: more of the square is in or near the flood zone.", actionLink("go_start", "What do these mean?"))),
      checkboxGroupInput("layers", "Add to the map", choiceNames = layer_names, choiceValues = c(names(layer_style), "systems")),
      conditionalPanel("input.layers && input.layers.indexOf('systems') >= 0", div(class = "sys-key", unname(Map(swatch, names(bin_palette()), bin_palette(), "#2c1a52")))),
      p(class = "hint", "Flood zones set the tiers. Radar water is surface water mapped by satellite, shown for background. State inspections after the 2023 flood covered parts of Tulare County.")),
    layout_sidebar(
      border = FALSE, padding = 0,
      sidebar = sidebar(position = "right", width = 330, open = list(desktop = "always", mobile = "always"), uiOutput("card")),
      leafletOutput("map", height = "100%")))),

  nav_panel("Screening list", layout_sidebar(
    border = FALSE,
    sidebar = sidebar(
      width = 300, title = NULL,
      radioButtons("unit", "Show", c("Sections" = "sections", "Communities" = "communities"), inline = TRUE),
      distance_input("dist_list"),
      selectizeInput("f_county", "County", county_names, multiple = TRUE, options = list(placeholder = "All counties")),
      selectizeInput("f_tier", "Tier", tier_choices, multiple = TRUE, options = list(placeholder = "All tiers")),
      input_switch("f_dac", "Disadvantaged communities only", FALSE),
      input_switch("f_damage", "Flood damage found in 2023 only", FALSE),
      sliderInput("f_share", "Minimum share of wells near the zone", 0, 100, 0, step = 5, post = "%"),
      downloadButton("dl_list", "Download this list (CSV)", class = "btn-primary"),
      actionButton("show_list", "Show row on map")),
    div(class = "summary", textOutput("list_summary")), DT::DTOutput("list"))),

  nav_panel("Water systems", layout_sidebar(
    border = FALSE,
    sidebar = sidebar(
      width = 300, title = NULL,
      p(class = "hint", "Water systems are on their own list, because an operator monitors their water."),
      selectizeInput("s_county", "County", county_names, multiple = TRUE, options = list(placeholder = "All counties")),
      selectizeInput("s_bin", "Screening group", names(bin_palette()), multiple = TRUE, options = list(placeholder = "All groups")),
      input_switch("s_dac", "Disadvantaged communities only", FALSE),
      sliderInput("s_share", "Minimum share of wells or sources near a zone", 0, 100, 0, step = 5, post = "%"),
      downloadButton("dl_sys", "Download this list (CSV)", class = "btn-primary"),
      actionButton("show_sys", "Show row on map")),
    div(class = "summary", textOutput("sys_summary")), DT::DTOutput("sys"))),

  nav_panel("Screening Methodology", div(class = "method", uiOutput("method"))))

server <- function(input, output, session) {
  # One distance for the whole app. Only the control on the open tab sets it; the other follows, and its echo is ignored,
  # so quick changes cannot bounce between the two.
  dist <- reactiveVal(meta$near_m)
  sync <- function(id, tab) observeEvent(input[[id]], if (input$tab == tab) dist(as.numeric(input[[id]])), ignoreInit = TRUE)
  sync("dist_map", "Map"); sync("dist_list", "Screening list")
  observeEvent(dist(), updateRadioButtons(session, if (input$tab == "Map") "dist_list" else "dist_map", selected = dist()), ignoreInit = TRUE)

  # What is selected (a section, water system or community) drives the card and the outline on the map.
  sel <- reactiveVal(NULL)
  observeEvent(input$go_map, nav_select("tab", "Map")); observeEvent(input$go_list, nav_select("tab", "Screening list"))
  observeEvent(input$go_start, nav_select("tab", "Start here"))
  # The map is drawn when its tab first opens; anything sent to it before that would be lost, so it waits for this.
  map_ready <- reactiveVal(FALSE)
  observeEvent(input$map_bounds, map_ready(TRUE), once = TRUE)
  go_to <- reactiveVal(NULL)

  draw_sections <- function(map, d) {
    tier <- sections[[sprintf("tier_%dm", d)]]; share <- sections[[sprintf("share_%dm", d)]]
    for (t in names(tier_palette())) {   # one map group per tier, so each can be switched on and off
      k <- tier == t; off <- t == "not listed"
      map <- addPolygons(map, data = sections[k, ], layerId = ~section_id, group = paste0("tier_", t), fillColor = shade(tier[k], share[k]),
                         fillOpacity = if (off) 0.25 else 0.78, color = "#ffffff", weight = 0.5, opacity = if (off) 0.4 else 0.9,
                         label = paste0(tier_name(t), if (t %in% names(tier_ramp)) paste0(", ", pct(share[k]), " of the square in or near the zone"), ", near ", sections$nearest_place[k]))
    }
    map
  }
  draw_systems <- function(map) {
    pal <- bin_palette()
    map |>
      addPolygons(data = sys_area, layerId = ~paste0("sys_", pwsid), group = "systems", fillColor = unname(pal[sys_area$priority_bin]),
                  fillOpacity = 0.7, color = "#2c1a52", weight = 1, label = system_name(sys_area$name)) |>
      addCircleMarkers(data = sys_point, layerId = ~marker, group = "systems", radius = 5, fillColor = unname(pal[sys_point$priority_bin]),
                       fillOpacity = 0.9, color = "#2c1a52", weight = 1, label = system_name(sys_point$name))
  }

  output$map <- renderLeaflet({
    b <- unname(st_bbox(sections))
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      addMapPane("context", zIndex = 420) |>
      addTiles(usgs_tiles("USGSTopo"), group = "Street map", attribution = "Map: USGS The National Map",
               options = tileOptions(maxNativeZoom = 16, maxZoom = 18, opacity = 0.55)) |>
      addTiles(usgs_tiles("USGSImageryOnly"), group = "Aerial imagery", attribution = "Imagery: USGS The National Map",
               options = tileOptions(maxNativeZoom = 16, maxZoom = 18)) |>
      addLayersControl(baseGroups = c("Street map", "Aerial imagery"), options = layersControlOptions(collapsed = FALSE)) |>
      addScaleBar("bottomleft") |>
      addPolylines(data = st_cast(meta$counties, "MULTILINESTRING"), color = "#52514e", weight = 1.5, opacity = 0.9,
                   options = pathOptions(pane = "context", interactive = FALSE)) |>
      draw_sections(isolate(dist())) |>
      fitBounds(b[1], b[2], b[3], b[4])
  })
  map <- leafletProxy("map")
  observeEvent(dist(), {
    draw_sections(map, dist())
    if ("systems" %in% input$layers) draw_systems(map)
  }, ignoreInit = TRUE)

  # Layers are sent to the browser only when switched on.
  shown <- reactiveVal(character())
  observeEvent(list(input$layers, map_ready()), {
    req(map_ready())
    now <- as.character(input$layers)
    for (l in setdiff(shown(), now)) clearGroup(map, l)
    for (l in setdiff(now, shown())) if (l == "systems") draw_systems(map) else {
      s <- layer_style[[l]]
      addPolygons(map, data = app$layers[[l]], group = l, fillColor = s$fill, fillOpacity = s$opacity, color = s$line, weight = s$weight,
                  stroke = s$weight > 0, dashArray = s$dash, options = pathOptions(pane = "context", interactive = FALSE))
    }
    shown(now)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # Tier switches: all on at the start. Counts follow the distance.
  lapply(seq_along(tier_palette()), function(i) output[[paste0("n_tier_", i)]] <- renderText(fmt(sum(sections[[sprintf("tier_%dm", dist())]] == names(tier_palette())[i]))))
  observeEvent(list(input$tiers, map_ready()), {
    req(map_ready())
    on <- names(tier_palette()) %in% input$tiers; g <- paste0("tier_", names(tier_palette()))
    if (any(!on)) hideGroup(map, g[!on])
    if (any(on)) showGroup(map, g[on])
    if ("systems" %in% input$layers) draw_systems(map)   # squares switched back on would cover them
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # A click clears the community search, so the same community can be picked again.
  click <- function(id) {
    updateSelectizeInput(session, "place", selected = "")
    sel(if (startsWith(id, "sys_")) list(type = "system", id = strsplit(id, "_")[[1]][2]) else list(type = "section", id = id))
  }
  observeEvent(input$map_shape_click, if (!is.null(input$map_shape_click$id)) click(input$map_shape_click$id))
  observeEvent(input$map_marker_click, if (!is.null(input$map_marker_click$id)) click(input$map_marker_click$id))
  observeEvent(input$place, if (nzchar(input$place)) {
    sel(list(type = "place", id = input$place)); go_to(community_bbox(sections, input$place))
  })

  selected <- function(s) switch(s$type, section = sections[sections$section_id == s$id, ], system = systems[systems$pwsid == s$id, ],
                                 place = sections[sections$nearest_place == s$id, ])
  output$card <- renderUI({
    s <- sel()
    if (is.null(s)) return(tagList(tags$h3("Click a square on the map"), p("Each square is about one square mile with private wells. Red squares are in or near a high-risk flood zone and yellow ones a moderate-risk zone. Darker means more of the land is in or near the zone."),
                                   p("Or search for a community by name in the side panel, which also has the color key and map layers (on a phone, open it with the arrow at the top left). The Start here tab explains the tiers and flood zones.")))
    HTML(switch(s$type, section = section_card(selected(s), dist()), system = system_card(selected(s)),
                place = community_card(communities, sections, s$id, dist())))
  })
  observeEvent(list(sel(), map_ready()), {
    req(sel(), map_ready())
    clearGroup(map, "selected")
    x <- selected(sel())
    opt <- pathOptions(pane = "context", interactive = FALSE)
    if (any(grepl("POINT", st_geometry_type(x)))) {
      addCircleMarkers(map, data = suppressWarnings(st_cast(st_cast(x, "MULTIPOINT"), "POINT")), group = "selected", radius = 9, fill = FALSE, color = "#000000", weight = 3, options = opt)
    } else addPolygons(map, data = x, group = "selected", fill = FALSE, color = "#000000", weight = if (sel()$type == "place") 1.5 else 3, opacity = 1, options = opt)
  })
  # Move the map only once its tab is showing (see fit_js).
  observe({
    b <- req(go_to()); req(input$tab == "Map", map_ready())
    session$sendCustomMessage("fit", b)
    go_to(NULL)
  })

  # Screening list.
  listed <- reactive({
    x <- if (input$unit == "sections") testing_list(sections, dist()) else community_list(communities, dist())
    filter_list(x, input$f_county, input$f_tier, input$f_dac, input$f_damage, input$f_share / 100)
  })
  output$list_summary <- renderText({
    x <- listed()
    if (!nrow(x)) return("Nothing matches these filters.")
    sprintf("%s %s with %s domestic wells. Ordered by tier, then by share of wells in or near the flood zone.%s", fmt(nrow(x)),
            if (input$unit == "sections") "sections" else "communities", fmt(sum(x$domestic_wells)),
            if (input$unit == "sections") "" else " A community takes the tier of its highest section, and its share counts every well nearest to it.")
  })
  output$list <- DT::renderDT({
    x <- listed()
    x$tier <- tier_name(x$tier); x$share <- round(100 * x$share); x$damage <- NULL
    if (!is.null(x$combined_risk)) { x$combined_risk <- risk_text(x$combined_risk); x$flood_damage_2023 <- damage_text(x$flood_damage_2023); x$flood_zone <- zone_text(x$flood_zone)
      x$latitude <- maps_link(x$latitude, x$longitude, "Google Maps"); x$longitude <- NULL }
    head <- if (input$unit == "sections") c("Tier", "Nearest community", "County", "Section", "Share near zone (%)", "Disadvantaged area", "Domestic wells",
                                            "Median year completed", "State water-quality risk", "Flood zone (at 100 m)", "2023 inspections", "Location") else
      c("Tier", "Rank in tier", "Community", "County of wells", "Share of all wells near zone (%)", "Disadvantaged community", "Sections on the list", "Listed sections in disadvantaged areas", "Sections with 2023 damage", "All domestic wells nearby")
    DT::datatable(x, rownames = FALSE, colnames = head, escape = which(names(x) != "latitude"), selection = "single", class = "compact stripe hover",
                  options = list(pageLength = 25, dom = "ftip", scrollX = TRUE, language = empty_text(input$unit)))
  })
  output$dl_list <- downloadHandler(
    filename = function() sprintf("well_screening_%s_%dm_%s.csv", input$unit, dist(), Sys.Date()),
    content = function(file) {
      x <- listed(); x$damage <- NULL
      names(x)[names(x) == "share"] <- "share_of_wells_near_zone"
      write.csv(cbind(x, distance_m = rep(dist(), nrow(x))), file, row.names = FALSE)
    })
  observeEvent(input$show_list, {
    i <- input$list_rows_selected
    if (!length(i)) return(showNotification("Select a row in the table first."))
    x <- listed()[i, ]
    updateCheckboxGroupInput(session, "tiers", selected = union(input$tiers, x$tier))
    s <- if (input$unit == "sections") list(type = "section", id = x$section_id) else list(type = "place", id = x$nearest_place)
    sel(s); go_to(unname(as.numeric(st_bbox(selected(s))))); nav_select("tab", "Map")
  })

  # Water systems.
  sys_listed <- reactive(filter_list(system_list(systems), input$s_county, input$s_bin, input$s_dac, FALSE, input$s_share / 100))
  output$sys_summary <- renderText({
    x <- sys_listed()
    if (!nrow(x)) "Nothing matches these filters." else
      sprintf("%s water systems, in screening order. The order combines the flood zone a system is in, its likely warning time and the share of its supply in or near the zone. Tied systems share a rank.", fmt(nrow(x)))
  })
  output$sys <- DT::renderDT({
    x <- sys_listed(); x$share <- round(100 * x$share); x$damage <- NULL
    DT::datatable(x, rownames = FALSE, selection = "single", class = "compact stripe hover",
                  colnames = c("Screening group", "Rank", "Name", "System ID", "Type", "County", "Flood zone from", "Share of wells or sources near a zone (%)", "Disadvantaged community"),
                  options = list(pageLength = 25, dom = "ftip", scrollX = TRUE, language = empty_text("water systems")))
  })
  output$dl_sys <- downloadHandler(
    filename = function() sprintf("water_systems_%s.csv", Sys.Date()),
    content = function(file) {
      x <- sys_listed(); x$damage <- NULL
      names(x)[match(c("tier", "share"), names(x))] <- c("screening_group", "share_of_sources_near_zone")
      write.csv(x, file, row.names = FALSE)
    })
  observeEvent(input$show_sys, {
    i <- input$sys_rows_selected
    if (!length(i)) return(showNotification("Select a row in the table first."))
    s <- list(type = "system", id = sys_listed()$pwsid[i])
    updateCheckboxGroupInput(session, "layers", selected = union(input$layers, "systems"))
    sel(s); go_to(unname(as.numeric(st_bbox(selected(s))))); nav_select("tab", "Map")
  })

  output$method <- renderUI(screening_methodology(sections, systems, meta, file.exists("www/extension_brief.pdf")))
}

shinyApp(ui, server)
