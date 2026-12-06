# ==============================================================================
# Single Address Interactive Workout Dashboard - Option A Geo-Addressing
# (Supports Straight & Curved Multi-Vertex Street Polylines)
# ==============================================================================
# Required R packages (all Shinylive/webR compatible):
#   install.packages(c("shiny", "bslib", "leaflet", "stringr"))
# ==============================================================================

library(shiny)
library(bslib)
library(leaflet)
library(stringr)

EARTH_R <- 6371000.0

parse_coord <- function(val) {
  if (is.null(val) || is.na(val)) return(NULL)
  s <- trimws(as.character(val))
  if (!nzchar(s)) return(NULL)
  parts <- trimws(strsplit(s, ",", fixed = TRUE)[[1]])
  if (length(parts) != 2) return(NULL)
  lat <- suppressWarnings(as.numeric(parts[1]))
  lon <- suppressWarnings(as.numeric(parts[2]))
  if (is.na(lat) || is.na(lon)) return(NULL)
  c(lat, lon)
}

parse_polyline <- function(val) {
  if (is.null(val) || is.na(val)) return(list())
  s <- trimws(as.character(val))
  if (!nzchar(s)) return(list())
  raw_pts <- strsplit(s, "[;\r\n]+")[[1]]
  pts <- lapply(raw_pts, parse_coord)
  Filter(Negate(is.null), pts)
}

fmt_coord <- function(pt) {
  if (is.null(pt)) return("")
  sprintf("%.14f, %.14f", pt[1], pt[2])
}

haversine_m <- function(p1, p2) {
  if (is.null(p1) || is.null(p2)) return(0.0)
  rad <- pi / 180.0
  lat1 <- p1[1] * rad; lon1 <- p1[2] * rad
  lat2 <- p2[1] * rad; lon2 <- p2[2] * rad
  dlat <- lat2 - lat1
  dlon <- lon2 - lon1
  a <- sin(dlat / 2)^2 + cos(lat1) * cos(lat2) * sin(dlon / 2)^2
  2.0 * EARTH_R * asin(min(1.0, sqrt(a)))
}

project_onto_segment <- function(p, a, b) {
  if (is.null(p) || is.null(a) || is.null(b)) {
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = 0.0, side = "R", proj_pt = a))
  }
  lat0 <- 0.5 * (a[1] + b[1]) * pi / 180.0
  m_per_deg_lat <- 111132.92 - 559.82 * cos(2.0 * lat0)
  m_per_deg_lon <- 111412.84 * cos(lat0)
  bx <- (b[2] - a[2]) * m_per_deg_lon
  by <- (b[1] - a[1]) * m_per_deg_lat
  px <- (p[2] - a[2]) * m_per_deg_lon
  py <- (p[1] - a[1]) * m_per_deg_lat
  seg_len <- sqrt(bx^2 + by^2)
  if (seg_len < 1e-6) {
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = sqrt(px^2 + py^2), side = "R", proj_pt = a))
  }
  t_val <- max(0.0, min(1.0, (px * bx + py * by) / (seg_len^2)))
  proj_x <- t_val * bx
  proj_y <- t_val * by
  perp_m <- sqrt((px - proj_x)^2 + (py - proj_y)^2)
  side <- ifelse((bx * py - by * px) > 0, "L", "R")
  proj_lat <- a[1] + (proj_y / m_per_deg_lat)
  proj_lon <- a[2] + (proj_x / m_per_deg_lon)
  list(
    along_m = t_val * seg_len,
    seg_len = seg_len,
    perp_m = perp_m,
    side = side,
    proj_pt = c(proj_lat, proj_lon)
  )
}

project_onto_polyline <- function(p, pts) {
  if (is.null(p) || length(pts) < 2L) {
    fallback <- if (length(pts) >= 1L) pts[[1]] else p
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = 0.0, side = "R", proj_pt = fallback, seg_idx = 1L))
  }
  
  n_seg <- length(pts) - 1L
  seg_lens <- numeric(n_seg)
  for (i in seq_len(n_seg)) {
    seg_lens[i] <- haversine_m(pts[[i]], pts[[i + 1L]])
  }
  cum_before <- c(0.0, cumsum(seg_lens))[seq_len(n_seg)]
  
  best <- list(
    along_m = 0.0,
    seg_len = sum(seg_lens),
    perp_m = 1e18,
    side = "R",
    proj_pt = pts[[1]],
    seg_idx = 1L
  )
  
  for (i in seq_len(n_seg)) {
    pr <- project_onto_segment(p, pts[[i]], pts[[i + 1L]])
    if (pr$perp_m < best$perp_m) {
      best$along_m <- cum_before[i] + pr$along_m
      best$perp_m <- pr$perp_m
      best$side <- pr$side
      best$proj_pt <- pr$proj_pt
      best$seg_idx <- i
    }
  }
  
  best
}

apply_parity <- function(dist_m, side) {
  n <- max(1L, as.integer(round(dist_m)))
  if (side == "L") {
    if (n %% 2L == 1L) n else n + 1L
  } else {
    if (n %% 2L == 0L) n else n + 1L
  }
}

# Custom inline SVG star icons matching the wireframe markers
red_star_icon <- makeIcon(
  iconUrl = paste0(
    "data:image/svg+xml;utf8,",
    URLencode('<svg xmlns="http://www.w3.org/2000/svg" width="28" height="28" viewBox="0 0 24 24"><polygon points="12,2 15.09,8.26 22,9.27 17,14.14 18.18,21.02 12,17.77 5.82,21.02 7,14.14 2,9.27 8.91,8.26" fill="#e53935" stroke="#ffffff" stroke-width="1.5"/></svg>')
  ),
  iconWidth = 28, iconHeight = 28, iconAnchorX = 14, iconAnchorY = 14
)

blue_star_icon <- makeIcon(
  iconUrl = paste0(
    "data:image/svg+xml;utf8,",
    URLencode('<svg xmlns="http://www.w3.org/2000/svg" width="28" height="28" viewBox="0 0 24 24"><polygon points="12,2 15.09,8.26 22,9.27 17,14.14 18.18,21.02 12,17.77 5.82,21.02 7,14.14 2,9.27 8.91,8.26" fill="#1e88e5" stroke="#ffffff" stroke-width="1.5"/></svg>')
  ),
  iconWidth = 28, iconHeight = 28, iconAnchorX = 14, iconAnchorY = 14
)

# ==============================================================================
# UI
# ==============================================================================
ui <- page_fillable(
  title = "Single Address Interactive Workout — Option A Geo-Addressing",
  theme = bs_theme(bootswatch = "flatly"),
  padding = "12px",
  layout_columns(
    col_widths = c(7, 5),
    # LEFT PANEL: Interactive Map + Click Target Selector
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
        span(strong("Interactive Map Workout"), " — Click map to set active point or trace curved street bends"),
        div(
          style = "min-width: 210px;",
          selectInput(
            "map_tiles",
            label = NULL,
            choices = c(
              "Esri Satellite Imagery" = "Esri.WorldImagery",
              "Esri World Street Map" = "Esri.WorldStreetMap",
              "OpenStreetMap" = "OSM",
              "CartoDB Positron" = "CartoDB.Positron"
            ),
            selected = "Esri.WorldImagery",
            width = "100%"
          )
        )
      ),
      card_body(
        padding = "8px",
        div(
          class = "bg-light p-2 rounded mb-2 border",
          radioButtons(
            "active_pin",
            label = strong("Map Click Mode (Select which marker a map click updates):"),
            choices = c(
              "🟣 Street Start" = "start",
              "🟡 Street Bend (Append)" = "bend",
              "🟢 Street End" = "end",
              "🔴★ Property Location" = "prop",
              "🔵★ Street Location" = "street"
            ),
            selected = "prop",
            inline = TRUE
          )
        ),
        leafletOutput("workout_map", height = "580px")
      )
    ),
    # RIGHT PANEL: Reference Inputs, Curve Vertices, Toggle, Street/City, and Suggested Address
    card(
      card_header(strong("Reference & Address Parameters")),
      card_body(
        style = "overflow-y: auto;",
        # Reference Section
        h6(class = "text-uppercase text-muted fw-bold mb-2", "Reference Corridor (Straight or Curved)"),
        div(
          class = "d-flex align-items-center gap-2 mb-2",
          span(style = "color:#7b1fa2; font-size: 1.3rem;", "●"),
          div(
            class = "flex-grow-1",
            textInput(
              "coord_start",
              "Street Start (lat, lon)",
              value = "27.70784098983305, 85.32153933665951",
              width = "100%"
            )
          )
        ),
        div(
          class = "d-flex align-items-start gap-2 mb-2",
          span(style = "color:#f9a825; font-size: 1.3rem; margin-top: 24px;", "●"),
          div(
            class = "flex-grow-1",
            textAreaInput(
              "coord_bends",
              "Intermediate Curve Vertices (Opt., 'lat, lon; lat, lon' in Start -> End order)",
              value = "",
              rows = 2,
              placeholder = "Leave blank for straight street, or click map in 'Street Bend (Append)' mode",
              width = "100%"
            )
          )
        ),
        div(
          class = "d-flex align-items-center gap-2 mb-2",
          span(style = "color:#2e7d32; font-size: 1.3rem;", "●"),
          div(
            class = "flex-grow-1",
            textInput(
              "coord_end",
              "Street End (lat, lon)",
              value = "27.709666308304914, 85.32207756232401",
              width = "100%"
            )
          )
        ),
        div(
          class = "mb-3",
          actionButton(
            "btn_clear_bends",
            "Clear Bend Vertices",
            class = "btn-outline-warning btn-sm"
          )
        ),
        hr(class = "my-2"),
        # Property & Proximal Street Section
        h6(class = "text-uppercase text-muted fw-bold mb-2", "Target Property & Proximal Street"),
        div(
          class = "d-flex align-items-center gap-2 mb-2",
          span(style = "color:#e53935; font-size: 1.3rem;", "★"),
          div(
            class = "flex-grow-1",
            textInput(
              "coord_prop",
              "Property Location (lat, lon)",
              value = "27.709181526036744, 85.32184690049654",
              width = "100%"
            )
          )
        ),
        div(
          class = "d-flex align-items-center gap-2 mb-2",
          span(style = "color:#1e88e5; font-size: 1.3rem;", "★"),
          div(
            class = "flex-grow-1",
            textInput(
              "coord_street",
              "Street Location / Proximal Road Point (lat, lon)",
              value = "27.709081957767413, 85.32200955806319",
              width = "100%"
            )
          )
        ),
        div(
          class = "d-flex gap-2 mb-3 flex-wrap",
          actionButton(
            "btn_snap_street",
            "Auto-Snap Street Location to Corridor",
            class = "btn-outline-primary btn-sm"
          ),
          actionButton(
            "btn_reset_demo",
            "Reset Ramshah Path Demo",
            class = "btn-outline-secondary btn-sm"
          )
        ),
        hr(class = "my-2"),
        # Side Toggle & Threshold
        fluidRow(
          column(
            7,
            radioButtons(
              "side_override",
              strong("Side Toggle (Left = ODD, Right = EVEN)"),
              choices = c(
                "Auto (From Geometry)" = "AUTO",
                "Left (ODD)" = "L",
                "Right (EVEN)" = "R"
              ),
              selected = "AUTO",
              inline = TRUE
            )
          ),
          column(
            5,
            numericInput(
              "walk_thresh",
              "Walk Suffix Min (m)",
              value = 5,
              min = 0,
              max = 100
            )
          )
        ),
        # Street Name, Unit & City
        fluidRow(
          column(
            6,
            textInput("street_name", "Street Name", value = "Ramshah Path", width = "100%")
          ),
          column(
            3,
            textInput("city_name", "City", value = "Kathmandu", width = "100%")
          ),
          column(
            3,
            textInput("unit_suffix", "Unit (Opt.)", value = "", placeholder = "e.g. 2F", width = "100%")
          )
        ),
        hr(class = "my-2"),
        # Suggested Address Output Box
        div(
          class = "p-3 rounded border bg-light",
          div(class = "text-uppercase text-muted small fw-bold mb-1", "Suggested Address"),
          h4(class = "text-primary fw-bold mb-2", textOutput("suggested_addr")),
          uiOutput("calc_breakdown")
        )
      )
    )
  )
)

# ==============================================================================
# SERVER
# ==============================================================================
server <- function(input, output, session) {
  # Map click -> updates active coordinate input or appends a curve vertex
  observeEvent(input$workout_map_click, {
    clk <- input$workout_map_click
    req(clk$lat, clk$lng)
    new_str <- sprintf("%.14f, %.14f", clk$lat, clk$lng)
    target <- input$active_pin
    if (identical(target, "start")) {
      updateTextInput(session, "coord_start", value = new_str)
    } else if (identical(target, "bend")) {
      existing <- trimws(input$coord_bends)
      updated <- if (nzchar(existing)) paste0(existing, ";\n", new_str) else new_str
      updateTextAreaInput(session, "coord_bends", value = updated)
    } else if (identical(target, "end")) {
      updateTextInput(session, "coord_end", value = new_str)
    } else if (identical(target, "prop")) {
      updateTextInput(session, "coord_prop", value = new_str)
    } else if (identical(target, "street")) {
      updateTextInput(session, "coord_street", value = new_str)
    }
  })
  
  observeEvent(input$btn_clear_bends, {
    updateTextAreaInput(session, "coord_bends", value = "")
  })
  
  # Snap blue street location onto the curved or straight corridor closest to Property red star
  observeEvent(input$btn_snap_street, {
    s_pt <- parse_coord(input$coord_start)
    e_pt <- parse_coord(input$coord_end)
    p_pt <- parse_coord(input$coord_prop)
    req(s_pt, e_pt, p_pt)
    bends <- parse_polyline(input$coord_bends)
    corridor_pts <- c(list(s_pt), bends, list(e_pt))
    proj <- project_onto_polyline(p_pt, corridor_pts)
    if (!is.null(proj$proj_pt)) {
      updateTextInput(session, "coord_street", value = fmt_coord(proj$proj_pt))
    }
  })
  
  # Reset to Ramshah Path example coordinates
  observeEvent(input$btn_reset_demo, {
    updateTextInput(session, "coord_start", value = "27.70784098983305, 85.32153933665951")
    updateTextAreaInput(session, "coord_bends", value = "")
    updateTextInput(session, "coord_end", value = "27.709666308304914, 85.32207756232401")
    updateTextInput(session, "coord_prop", value = "27.709181526036744, 85.32184690049654")
    updateTextInput(session, "coord_street", value = "27.709081957767413, 85.32200955806319")
    updateRadioButtons(session, "side_override", selected = "AUTO")
    updateTextInput(session, "street_name", value = "Ramshah Path")
    updateTextInput(session, "city_name", value = "Kathmandu")
    updateTextInput(session, "unit_suffix", value = "")
  })
  
  # Live Option A Geo-Address calculation along curved or straight polyline
  calc_state <- reactive({
    s_pt <- parse_coord(input$coord_start)
    e_pt <- parse_coord(input$coord_end)
    bends <- parse_polyline(input$coord_bends)
    p_pt <- parse_coord(input$coord_prop)
    st_pt <- parse_coord(input$coord_street)
    
    anchor_road <- if (!is.null(st_pt)) st_pt else p_pt
    target_prop <- if (!is.null(p_pt)) p_pt else st_pt
    
    if (is.null(s_pt) || is.null(e_pt) || is.null(anchor_road)) {
      return(list(valid = FALSE, s_pt = s_pt, e_pt = e_pt, bends = bends, p_pt = p_pt, st_pt = st_pt))
    }
    
    corridor_pts <- c(list(s_pt), bends, list(e_pt))
    proj_road <- project_onto_polyline(anchor_road, corridor_pts)
    along_m <- proj_road$along_m
    seg_len <- proj_road$seg_len
    
    # Determine Left vs Right side locally on the matched curve sub-segment
    auto_side <- if (!is.null(target_prop)) {
      project_onto_polyline(target_prop, corridor_pts)$side
    } else {
      proj_road$side
    }
    eff_side <- if (input$side_override %in% c("L", "R")) input$side_override else auto_side
    
    # Walk distance from proximal street point to property
    walk_m <- if (!is.null(st_pt) && !is.null(p_pt)) {
      as.integer(round(haversine_m(st_pt, p_pt)))
    } else {
      0L
    }
    
    road_num <- apply_parity(along_m, eff_side)
    thresh <- ifelse(is.na(input$walk_thresh), 5L, as.integer(input$walk_thresh))
    walk_part <- if (walk_m >= thresh && walk_m > 0L) sprintf("-%d%s", walk_m, eff_side) else ""
    unit_clean <- trimws(input$unit_suffix)
    unit_part <- if (nzchar(unit_clean)) sprintf("-%s", unit_clean) else ""
    
    street_clean <- trimws(input$street_name)
    city_clean <- trimws(input$city_name)
    num_token <- sprintf("%d%s%s", road_num, walk_part, unit_part)
    full_addr <- trimws(sprintf("%s %s, %s", num_token, street_clean, city_clean))
    
    list(
      valid = TRUE,
      s_pt = s_pt,
      e_pt = e_pt,
      bends = bends,
      corridor_pts = corridor_pts,
      p_pt = p_pt,
      st_pt = st_pt,
      seg_len = round(seg_len, 1),
      along_m = round(along_m, 1),
      walk_m = walk_m,
      auto_side = auto_side,
      eff_side = eff_side,
      road_num = road_num,
      seg_idx = proj_road$seg_idx,
      n_segs = length(corridor_pts) - 1L,
      full_addr = full_addr
    )
  })
  
  output$suggested_addr <- renderText({
    st <- calc_state()
    if (!st$valid) return("Enter valid Start, End, and Property/Street coordinates")
    st$full_addr
  })
  
  output$calc_breakdown <- renderUI({
    st <- calc_state()
    if (!st$valid) return(NULL)
    side_text <- if (st$eff_side == "L") "Left (ODD)" else "Right (EVEN)"
    auto_note <- if (input$side_override == "AUTO") "Auto-detected" else "Manual override"
    geom_note <- if (length(st$bends) > 0L) {
      sprintf("Curved (%d bends, seg %d/%d)", length(st$bends), st$seg_idx, st$n_segs)
    } else {
      "Straight (0 bends)"
    }
    tags$div(
      class = "small text-secondary",
      tags$div(
        strong("Corridor Arc Length: "), paste0(st$seg_len, " m"), paste0(" [", geom_note, "] | "),
        strong("Along-Curve Distance: "), paste0(st$along_m, " m"), " → ",
        strong("Base Number: "), st$road_num
      ),
      tags$div(
        strong("Active Side: "), side_text, paste0(" (", auto_note, ")"), " | ",
        strong("Walk Offset (Blue ★ → Red ★): "), paste0(st$walk_m, " m")
      )
    )
  })
  
  # Render base map once
  output$workout_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      setView(lng = 85.32185, lat = 27.70885, zoom = 18)
  })
  
  # Switch tile layer cleanly without resetting markers
  observeEvent(input$map_tiles, {
    proxy <- leafletProxy("workout_map") %>% clearTiles()
    if (input$map_tiles == "OSM") {
      proxy %>% addTiles(
        urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = "&copy; OpenStreetMap contributors"
      )
    } else if (input$map_tiles == "CartoDB.Positron") {
      proxy %>% addProviderTiles(providers$CartoDB.Positron)
    } else if (input$map_tiles == "Esri.WorldStreetMap") {
      proxy %>% addProviderTiles(providers$Esri.WorldStreetMap)
    } else {
      proxy %>% addProviderTiles(providers$Esri.WorldImagery)
    }
  })
  
  # Update polyline, bend vertices, markers, and connecting lines dynamically
  observe({
    st <- calc_state()
    proxy <- leafletProxy("workout_map") %>% clearShapes() %>% clearMarkers()
    
    # Multi-vertex corridor polyline (Start -> Bend 1 -> ... -> End)
    if (!is.null(st$s_pt) && !is.null(st$e_pt)) {
      line_pts <- c(list(st$s_pt), st$bends, list(st$e_pt))
      proxy <- proxy %>% addPolylines(
        lng = vapply(line_pts, function(x) x[2], numeric(1)),
        lat = vapply(line_pts, function(x) x[1], numeric(1)),
        color = "#ffeb3b",
        weight = 4,
        opacity = 0.85,
        popup = paste0("<b>", input$street_name, "</b><br>Arc Length: ", st$seg_len, " m")
      )
    }
    
    # Walk / Offset connector line (Blue Street Star -> Red Property Star)
    if (!is.null(st$st_pt) && !is.null(st$p_pt)) {
      proxy <- proxy %>% addPolylines(
        lng = c(st$st_pt[2], st$p_pt[2]),
        lat = c(st$st_pt[1], st$p_pt[1]),
        color = "#ff5252",
        weight = 3,
        dashArray = "5,5",
        opacity = 0.95,
        popup = paste0("<b>Walk Offset:</b> ", st$walk_m, " m")
      )
    }
    
    # Yellow circles: Intermediate Bend Vertices
    if (length(st$bends) > 0L) {
      for (idx in seq_along(st$bends)) {
        b_pt <- st$bends[[idx]]
        proxy <- proxy %>% addCircleMarkers(
          lng = b_pt[2], lat = b_pt[1],
          radius = 7, color = "#ffffff", weight = 1.5,
          fillColor = "#f9a825", fillOpacity = 0.95,
          popup = paste0("<b>Bend Vertex ", idx, "</b><br>", fmt_coord(b_pt))
        )
      }
    }
    
    # Purple circle: Street Start
    if (!is.null(st$s_pt)) {
      proxy <- proxy %>% addCircleMarkers(
        lng = st$s_pt[2], lat = st$s_pt[1],
        radius = 10, color = "#ffffff", weight = 2,
        fillColor = "#7b1fa2", fillOpacity = 0.95,
        popup = paste0("<b>Street Start</b><br>", fmt_coord(st$s_pt))
      )
    }
    
    # Green circle: Street End
    if (!is.null(st$e_pt)) {
      proxy <- proxy %>% addCircleMarkers(
        lng = st$e_pt[2], lat = st$e_pt[1],
        radius = 10, color = "#ffffff", weight = 2,
        fillColor = "#2e7d32", fillOpacity = 0.95,
        popup = paste0("<b>Street End</b><br>", fmt_coord(st$e_pt))
      )
    }
    
    # Red star: Property Location
    if (!is.null(st$p_pt)) {
      proxy <- proxy %>% addMarkers(
        lng = st$p_pt[2], lat = st$p_pt[1],
        icon = red_star_icon,
        popup = paste0("<b>Property Location</b><br>", fmt_coord(st$p_pt))
      )
    }
    
    # Blue star: Street Location (Proximal Road Point)
    if (!is.null(st$st_pt)) {
      proxy <- proxy %>% addMarkers(
        lng = st$st_pt[2], lat = st$st_pt[1],
        icon = blue_star_icon,
        popup = paste0("<b>Street Location</b><br>", fmt_coord(st$st_pt))
      )
    }
  })
}

shinyApp(ui, server)