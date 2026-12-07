# ==============================================================================
# Universal Reference-Anchored Geo-Addressing Engine v2.2 (Clean Surveyor UI)
# ==============================================================================
# Updates in v2.1:
#   - Added manual 5-digit ZIP / Postal Code inputs for both Urban Street and
#     Rural Territory modes with strict 5-digit normalization/validation.
#   - Added `ZipCode` column to candidate grid, assigned records, live address
#     preview, map popups, and CSV export/import.
# Updates in v2.2:
#   - Added variable angular spoke density (`r_spokes`, 12–144 rays) to Rural
#     Territory grid generation for dense settlements (e.g., mountain bazaars).
#   - Added collision-free sub-indexing for overlapping radial distance/quadrant
#     slots while keeping base quadrant-distance numbering intact.
# ==============================================================================

library(shiny)
library(bslib)
library(DT)
library(leaflet)
library(dplyr)
library(stringr)

EARTH_R <- 6371000.0

# ------------------------------------------------------------------------------
# Geospatial & Addressing Helper Functions
# ------------------------------------------------------------------------------
parse_coord <- function(val) {
  if (is.null(val) || is.na(val)) return(NULL)
  s <- trimws(as.character(val))
  if (s == "" || tolower(s) %in% c("nan", "na")) return(NULL)
  parts <- trimws(strsplit(s, ",", fixed = TRUE)[[1]])
  if (length(parts) != 2L) return(NULL)
  lat <- suppressWarnings(as.numeric(parts[1]))
  lon <- suppressWarnings(as.numeric(parts[2]))
  if (is.na(lat) || is.na(lon)) return(NULL)
  c(lat, lon)
}

parse_polyline <- function(val) {
  if (is.null(val) || is.na(val)) return(list())
  s <- trimws(as.character(val))
  if (!nzchar(s) || tolower(s) %in% c("nan", "na")) return(list())
  raw_pts <- strsplit(s, "[;\r\n]+")[[1]]
  pts <- lapply(raw_pts, parse_coord)
  Filter(Negate(is.null), pts)
}

fmt_coord <- function(pt, digits = 8L) {
  if (is.null(pt)) return("")
  fmt <- paste0("%.", digits, "f, %.", digits, "f")
  sprintf(fmt, pt[1], pt[2])
}

normalize_zip5 <- function(val) {
  if (is.null(val) || is.na(val)) return("")
  digits <- gsub("[^0-9]", "", trimws(as.character(val)))
  if (!nzchar(digits)) return("")
  if (nchar(digits) > 5L) digits <- substr(digits, 1L, 5L)
  if (nchar(digits) == 5L) digits else sprintf("%05d", suppressWarnings(as.integer(digits)))
}

is_valid_zip5 <- function(val) {
  s <- trimws(as.character(val))
  !nzchar(s) || grepl("^[0-9]{5}$", s)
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

initial_bearing_deg <- function(p1, p2) {
  if (is.null(p1) || is.null(p2)) return(0.0)
  rad <- pi / 180.0
  lat1 <- p1[1] * rad; lon1 <- p1[2] * rad
  lat2 <- p2[1] * rad; lon2 <- p2[2] * rad
  dlon <- lon2 - lon1
  x <- sin(dlon) * cos(lat2)
  y <- cos(lat1) * sin(lat2) - sin(lat1) * cos(lat2) * cos(dlon)
  ((atan2(x, y) * 180.0 / pi) + 360.0) %% 360.0
}

meters_per_deg <- function(lat_deg) {
  lat0 <- lat_deg * pi / 180.0
  list(
    lat = 111132.92 - 559.82 * cos(2.0 * lat0),
    lon = 111412.84 * cos(lat0)
  )
}

offset_bearing_pt <- function(center_pt, dist_m, bearing_deg) {
  if (dist_m <= 0) return(center_pt)
  mpd <- meters_per_deg(center_pt[1])
  rad <- bearing_deg * pi / 180.0
  dx <- dist_m * sin(rad)
  dy <- dist_m * cos(rad)
  c(center_pt[1] + dy / mpd$lat, center_pt[2] + dx / mpd$lon)
}

project_onto_segment <- function(p, a, b) {
  if (is.null(p) || is.null(a) || is.null(b)) {
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = 1e9, side = "R", proj_pt = a))
  }
  mpd <- meters_per_deg(0.5 * (a[1] + b[1]))
  bx <- (b[2] - a[2]) * mpd$lon
  by <- (b[1] - a[1]) * mpd$lat
  px <- (p[2] - a[2]) * mpd$lon
  py <- (p[1] - a[1]) * mpd$lat
  seg_len <- sqrt(bx^2 + by^2)
  if (seg_len < 1e-6) {
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = sqrt(px^2 + py^2), side = "R", proj_pt = a))
  }
  t_val <- max(0.0, min(1.0, (px * bx + py * by) / (seg_len^2)))
  proj_x <- t_val * bx
  proj_y <- t_val * by
  perp_m <- sqrt((px - proj_x)^2 + (py - proj_y)^2)
  side <- ifelse((bx * py - by * px) > 0, "L", "R")
  proj_lat <- a[1] + (proj_y / mpd$lat)
  proj_lon <- a[2] + (proj_x / mpd$lon)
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
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = 1e9, side = "R", proj_pt = fallback, seg_idx = 1L))
  }
  n_seg <- length(pts) - 1L
  seg_lens <- vapply(seq_len(n_seg), function(i) haversine_m(pts[[i]], pts[[i + 1L]]), numeric(1))
  cum_before <- c(0.0, cumsum(seg_lens))[seq_len(n_seg)]
  best <- list(along_m = 0.0, seg_len = sum(seg_lens), perp_m = 1e18, side = "R", proj_pt = pts[[1]], seg_idx = 1L)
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

sample_polyline_at_dist <- function(pts, target_dist) {
  n_seg <- length(pts) - 1L
  seg_lens <- vapply(seq_len(n_seg), function(i) haversine_m(pts[[i]], pts[[i + 1L]]), numeric(1))
  total_len <- sum(seg_lens)
  d_clamped <- max(0.0, min(total_len, target_dist))
  
  cum_end <- cumsum(seg_lens)
  seg_i <- which(cum_end >= d_clamped)[1]
  if (is.na(seg_i)) seg_i <- n_seg
  
  prev_cum <- if (seg_i == 1L) 0.0 else cum_end[seg_i - 1L]
  s_len <- seg_lens[seg_i]
  frac <- if (s_len > 1e-6) (d_clamped - prev_cum) / s_len else 0.0
  
  a <- pts[[seg_i]]
  b <- pts[[seg_i + 1L]]
  mpd <- meters_per_deg(0.5 * (a[1] + b[1]))
  bx <- (b[2] - a[2]) * mpd$lon
  by <- (b[1] - a[1]) * mpd$lat
  len_xy <- sqrt(bx^2 + by^2)
  tx <- if (len_xy > 1e-6) bx / len_xy else 1.0
  ty <- if (len_xy > 1e-6) by / len_xy else 0.0
  
  px <- frac * bx
  py <- frac * by
  pt <- c(a[1] + py / mpd$lat, a[2] + px / mpd$lon)
  list(pt = pt, tx = tx, ty = ty, mpd = mpd, seg_idx = seg_i)
}

offset_lateral_pt <- function(pt, tx, ty, mpd, offset_m, side) {
  if (abs(offset_m) < 1e-6) return(pt)
  if (side == "L") {
    nx <- -ty; ny <- tx
  } else {
    nx <- ty; ny <- -tx
  }
  dx <- offset_m * nx
  dy <- offset_m * ny
  c(pt[1] + dy / mpd$lat, pt[2] + dx / mpd$lon)
}

dist_to_parity_num <- function(dist_m, side) {
  base_n <- max(1L, as.integer(round(dist_m)))
  if (side == "L") {
    if (base_n %% 2L == 1L) base_n else base_n + 1L
  } else {
    if (base_n %% 2L == 0L) base_n else base_n + 1L
  }
}

format_address_with_floor_unit <- function(base_num, floor_code, unit_code, place_name, city_name, zip_code = "") {
  fl <- trimws(as.character(floor_code))
  un <- trimws(as.character(unit_code))
  zp <- trimws(as.character(zip_code))
  token <- as.character(base_num)
  if (nzchar(fl) && fl != "0") token <- paste0(token, "-", fl)
  if (nzchar(un)) token <- paste0(token, "-", un)
  base_str <- sprintf("%s %s, %s", token, trimws(place_name), trimws(city_name))
  if (grepl("^[0-9]{5}$", zp)) {
    paste0(base_str, " ", zp)
  } else {
    base_str
  }
}

# ------------------------------------------------------------------------------
# Rural 4-Quadrant Territory Logic (East=1000, West=2000, North=3000, South=4000)
# ------------------------------------------------------------------------------
bearing_to_quadrant <- function(bearing_deg) {
  b <- bearing_deg %% 360.0
  if (b >= 45.0 && b < 135.0) {
    list(code = "E", label = "East (1000s)", prefix = 1000L, color = "#e67e22")
  } else if (b >= 135.0 && b < 225.0) {
    list(code = "S", label = "South (4000s)", prefix = 4000L, color = "#27ae60")
  } else if (b >= 225.0 && b < 315.0) {
    list(code = "W", label = "West (2000s)", prefix = 2000L, color = "#2980b9")
  } else {
    list(code = "N", label = "North (3000s)", prefix = 3000L, color = "#8e44ad")
  }
}

compute_rural_number <- function(dist_m, quad_prefix) {
  d_int <- max(1L, as.integer(round(dist_m)))
  km_ring <- d_int %/% 1000L
  rem_m <- d_int %% 1000L
  if (rem_m == 0L) rem_m <- 1L
  km_ring * 10000L + as.integer(quad_prefix) + rem_m
}

generate_rural_territory_grid <- function(center_pt, radius_m = 400, ring_step_m = 25,
                                          n_spokes = 36, territory_name = "Tole / Village",
                                          city_name = "Municipality", zip_code = "") {
  if (is.null(center_pt)) {
    return(list(valid = FALSE, df = data.frame(), center_pt = NULL, radius_m = 0, n_spokes = 0L))
  }
  radius_m <- max(50.0, as.numeric(radius_m))
  ring_step_m <- max(5.0, as.numeric(ring_step_m))
  n_spokes <- max(12L, min(144L, as.integer(n_spokes)))
  sector_deg <- 360.0 / n_spokes
  zp_clean <- if (grepl("^[0-9]{5}$", trimws(zip_code))) trimws(zip_code) else ""
  
  rings <- seq(ring_step_m, radius_m, by = ring_step_m)
  bearings <- seq(0.0, 360.0 - sector_deg, length.out = n_spokes)
  
  rows <- vector("list", length(rings) * length(bearings))
  idx <- 1L
  for (r_m in rings) {
    for (brg in bearings) {
      q <- bearing_to_quadrant(brg)
      base_num <- compute_rural_number(r_m, q$prefix)
      pt <- offset_bearing_pt(center_pt, r_m, brg)
      
      rows[[idx]] <- data.frame(
        CandidateID = sprintf("R%05d", idx),
        Mode = "RURAL_TERRITORY",
        Status = "AVAILABLE",
        City = trimws(city_name),
        ZipCode = zp_clean,
        StreetOrTerritory = trimws(territory_name),
        LayerOrQuadrant = q$label,
        QuadrantCode = q$code,
        TierBase = q$prefix,
        DistFromOrigin_m = round(r_m, 1),
        BearingDeg = round(brg, 1),
        BaseNumber = base_num,
        CandidateNumber = as.character(base_num),
        CandidateAddress = "",
        Lat = round(pt[1], 8),
        Lon = round(pt[2], 8),
        Coordinates = sprintf("%.8f, %.8f", pt[1], pt[2]),
        StreetEntryCoordinates = fmt_coord(center_pt, 8L),
        HouseCoordinates = "",
        FloorCode = "",
        UnitCode = "",
        AssignedAddress = "",
        OccupantName = "",
        SurveyorNotes = "",
        AssignedCount = 0L,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
  
  out_df <- bind_rows(rows)
  # Disambiguate multiple spokes sharing the exact same BaseNumber while keeping BaseNumber intact
  out_df <- out_df[order(out_df$BaseNumber, out_df$BearingDeg), , drop = FALSE]
  ray_seq <- ave(out_df$BaseNumber, out_df$BaseNumber, FUN = seq_along)
  out_df$CandidateNumber <- ifelse(ray_seq == 1L, as.character(out_df$BaseNumber), paste0(out_df$BaseNumber, "-", ray_seq))
  out_df$CandidateAddress <- vapply(
    seq_len(nrow(out_df)),
    function(i) format_address_with_floor_unit(out_df$CandidateNumber[i], "", "", out_df$StreetOrTerritory[i], out_df$City[i], zp_clean),
    character(1)
  )
  out_df <- out_df[order(out_df$CandidateID), , drop = FALSE]
  rownames(out_df) <- NULL
  
  list(
    valid = TRUE,
    df = out_df,
    center_pt = center_pt,
    radius_m = radius_m,
    n_spokes = n_spokes
  )
}

# ------------------------------------------------------------------------------
# Urban Street Multi-Layer Grid Generator (With Shared Layer-1 Entry Pin)
# ------------------------------------------------------------------------------
generate_urban_street_grid <- function(s_pt, e_pt, bends = list(),
                                       gap_m = 15, max_layers = 5,
                                       base_setback_m = 10, layer_depth_m = 12,
                                       street_name = "Main Street",
                                       city_name = "City", zip_code = "") {
  if (is.null(s_pt) || is.null(e_pt)) {
    return(list(valid = FALSE, df = data.frame(), total_len_m = 0, tier_step = 1000L))
  }
  poly_pts <- c(list(s_pt), bends, list(e_pt))
  n_seg <- length(poly_pts) - 1L
  seg_lens <- vapply(seq_len(n_seg), function(i) haversine_m(poly_pts[[i]], poly_pts[[i + 1L]]), numeric(1))
  total_len_m <- sum(seg_lens)
  if (total_len_m <= 0) {
    return(list(valid = FALSE, df = data.frame(), total_len_m = 0, tier_step = 1000L))
  }
  
  zp_clean <- if (grepl("^[0-9]{5}$", trimws(zip_code))) trimws(zip_code) else ""
  tier_step <- if (total_len_m < 1000.0) 1000L else 10000L
  gap_m <- max(1.0, as.numeric(gap_m))
  max_layers <- max(1L, min(5L, as.integer(max_layers)))
  dists <- seq(0.0, total_len_m, by = gap_m)
  if (length(dists) == 0L) dists <- c(0.0, total_len_m)
  
  sides <- c("L", "R")
  rows <- vector("list", length(dists) * length(sides) * max_layers)
  idx <- 1L
  
  for (d in dists) {
    sp <- sample_polyline_at_dist(poly_pts, d)
    for (sd in sides) {
      parity_num <- dist_to_parity_num(d, sd)
      side_label <- if (sd == "L") "Left (ODD)" else "Right (EVEN)"
      l1_pt <- offset_lateral_pt(sp$pt, sp$tx, sp$ty, sp$mpd, as.numeric(base_setback_m), sd)
      l1_entry_str <- sprintf("%.8f, %.8f", l1_pt[1], l1_pt[2])
      
      for (lyr in seq_len(max_layers)) {
        cand_num <- lyr * tier_step + parity_num
        lat_offset_m <- as.numeric(base_setback_m) + (lyr - 1L) * as.numeric(layer_depth_m)
        pt_cand <- offset_lateral_pt(sp$pt, sp$tx, sp$ty, sp$mpd, lat_offset_m, sd)
        full_addr <- format_address_with_floor_unit(cand_num, "", "", street_name, city_name, zp_clean)
        
        rows[[idx]] <- data.frame(
          CandidateID = sprintf("U%05d", idx),
          Mode = "URBAN_STREET",
          Status = "AVAILABLE",
          City = trimws(city_name),
          ZipCode = zp_clean,
          StreetOrTerritory = trimws(street_name),
          LayerOrQuadrant = sprintf("Layer %d | %s", lyr, side_label),
          QuadrantCode = sd,
          TierBase = lyr * tier_step,
          DistFromOrigin_m = round(d, 1),
          BearingDeg = round(lat_offset_m, 1),
          BaseNumber = cand_num,
          CandidateNumber = as.character(cand_num),
          CandidateAddress = full_addr,
          Lat = round(pt_cand[1], 8),
          Lon = round(pt_cand[2], 8),
          Coordinates = sprintf("%.8f, %.8f", pt_cand[1], pt_cand[2]),
          StreetEntryCoordinates = l1_entry_str,
          HouseCoordinates = "",
          FloorCode = "",
          UnitCode = "",
          AssignedAddress = "",
          OccupantName = "",
          SurveyorNotes = "",
          AssignedCount = 0L,
          stringsAsFactors = FALSE
        )
        idx <- idx + 1L
      }
    }
  }
  
  list(
    valid = TRUE,
    df = bind_rows(rows),
    poly_pts = poly_pts,
    total_len_m = round(total_len_m, 1),
    tier_step = tier_step
  )
}

# ==============================================================================
# UI DEFINITION (CLEAN 2-TAB SURVEYOR DRAWING BOARD)
# ==============================================================================
floor_choices <- c(
  "Ground / Base Building" = "0",
  stats::setNames(
    as.character(seq(100, 2000, by = 100)),
    sprintf("Floor %d (%d)", 1:20, seq(100, 2000, by = 100))
  )
)

ui <- page_navbar(
  title = "Geo-Addressing Field Surveyor Board v2.2",
  theme = bs_theme(bootswatch = "flatly"),
  tags$head(
    tags$script(HTML("
      Shiny.addCustomMessageHandler('download_csv_blob', function(msg) {
        var blob = new Blob([msg.content], { type: 'text/csv;charset=utf-8;' });
        var url = URL.createObjectURL(blob);
        var a = document.createElement('a');
        a.href = url;
        a.download = msg.filename;
        document.body.appendChild(a);
        a.click();
        document.body.removeChild(a);
        URL.revokeObjectURL(url);
      });
    "))
  ),
  
  # ----------------------------------------------------------------------------
  # TAB 1: GRID & TERRITORY SURVEYOR
  # ----------------------------------------------------------------------------
  nav_panel(
    "Grid & Territory Surveyor",
    div(
      class = "px-2 pt-2",
      layout_columns(
        col_widths = c(4, 8),
        
        # LEFT PANEL: MODE, SETUP & SURVEYOR ASSIGNMENT
        card(
          card_header(
            class = "bg-primary text-white fw-bold",
            "1. Select Mode & Assign Properties"
          ),
          card_body(
            style = "overflow-y: auto;",
            radioButtons(
              "survey_mode",
              strong("Addressing Environment:"),
              choices = c(
                "🏙️ Urban Street (Corridor & Layers)" = "URBAN",
                "🌾 Rural Territory (4 Quadrants: E/W/N/S)" = "RURAL"
              ),
              selected = "URBAN",
              inline = FALSE
            ),
            
            # --- URBAN STREET SETTINGS ---
            conditionalPanel(
              condition = "input.survey_mode == 'URBAN'",
              radioButtons(
                "urban_click_mode",
                strong("Map Click Action:"),
                choices = c(
                  "🏠 Place House Pin" = "survey",
                  "🟣 Street Start" = "start",
                  "🟡 Bend" = "bend",
                  "🟢 Street End" = "end"
                ),
                selected = "survey",
                inline = TRUE
              ),
              tags$details(
                open = FALSE,
                class = "mb-2 p-2 border rounded bg-light",
                tags$summary(class = "fw-bold small text-primary", "Street Corridor & Layer Grid Settings (Click to Edit)"),
                br(),
                textInput("u_start", "Street Start (lat, lon)", value = "27.70528000, 85.32482000", width = "100%"),
                textAreaInput("u_bends", "Curve Bends (Opt., 'lat, lon; lat, lon')", value = "", rows = 2, width = "100%"),
                textInput("u_end", "Street End (lat, lon)", value = "27.70685000, 85.32045000", width = "100%"),
                actionButton("u_btn_clear_bends", "Clear Bends", class = "btn-outline-warning btn-sm mb-2"),
                fluidRow(
                  column(6, numericInput("u_gap_m", "Lot Spacing (m)", value = 15, min = 3, max = 500)),
                  column(6, sliderInput("u_layers", "Layers (1–5)", min = 1, max = 5, value = 5, step = 1))
                ),
                fluidRow(
                  column(6, numericInput("u_setback_m", "Layer 1 Setback (m)", value = 10, min = 0, max = 100)),
                  column(6, numericInput("u_depth_m", "Layer Depth Step (m)", value = 12, min = 2, max = 100))
                ),
                fluidRow(
                  column(5, textInput("u_street", "Street Name", value = "Dilli Bazaar Sadak", width = "100%")),
                  column(4, textInput("u_city", "City / Ward", value = "Kathmandu", width = "100%")),
                  column(3, textInput("u_zip", "5-Digit ZIP", value = "", placeholder = "44600", width = "100%"))
                )
              )
            ),
            
            # --- RURAL TERRITORY SETTINGS ---
            conditionalPanel(
              condition = "input.survey_mode == 'RURAL'",
              radioButtons(
                "rural_click_mode",
                strong("Map Click Action:"),
                choices = c(
                  "🏠 Place House Pin (Auto-Quadrant)" = "survey",
                  "🎯 Set Village / Territory Center (0 m)" = "center"
                ),
                selected = "survey",
                inline = TRUE
              ),
              tags$details(
                open = FALSE,
                class = "mb-2 p-2 border rounded bg-light",
                tags$summary(class = "fw-bold small text-primary", "Village Center & Quadrant Grid Settings (Click to Edit)"),
                br(),
                textInput("r_center", "Territory / Village Center (lat, lon)", value = "27.80466291, 86.71046459", width = "100%"),
                fluidRow(
                  column(4, numericInput("r_radius_m", "Grid Radius (m)", value = 400, min = 50, max = 5000, step = 25)),
                  column(4, numericInput("r_ring_m", "Ring Step (m)", value = 20, min = 5, max = 500, step = 5)),
                  column(4, numericInput("r_spokes", "Angular Spokes", value = 36, min = 12, max = 144, step = 4))
                ),
                fluidRow(
                  column(5, textInput("r_territory", "Village / Tole Name", value = "Namche Bazaar", width = "100%")),
                  column(4, textInput("r_city", "Municipality", value = "Khumbu Pasang Lhamu", width = "100%")),
                  column(3, textInput("r_zip", "5-Digit ZIP", value = "44800", placeholder = "44800", width = "100%"))
                )
              )
            ),
            
            uiOutput("grid_summary_banner"),
            hr(class = "my-2"),
            
            # --- UNIFIED SURVEYOR ASSIGNMENT FORM ---
            h6(class = "text-uppercase text-muted fw-bold mb-2", "2. Property & Building Assignment"),
            textInput(
              "sv_house_coord",
              "Property Rooftop Coordinate (lat, lon)",
              value = "",
              placeholder = "Click building on map or enter lat, lon",
              width = "100%"
            ),
            conditionalPanel(
              condition = "input.survey_mode == 'URBAN'",
              selectInput(
                "sv_candidate_id",
                "Matched Candidate Slot (Left=ODD, Right=EVEN):",
                choices = c("Click house on map or select slot..." = ""),
                width = "100%"
              ),
              checkboxInput(
                "sv_inherit_l1_entry",
                "Keep Layer-1 (1xxx) Street Entry Pin for alley navigation",
                value = TRUE
              ),
              checkboxInput(
                "sv_allow_multi",
                "Allow multiple floors/units on same building number",
                value = TRUE
              )
            ),
            conditionalPanel(
              condition = "input.survey_mode == 'RURAL'",
              uiOutput("rural_live_calc_box")
            ),
            fluidRow(
              column(
                4,
                selectInput("sv_floor", "Floor Tier", choices = floor_choices, selected = "0", width = "100%")
              ),
              column(
                4,
                textInput("sv_unit", "Unit / Shutter", value = "", placeholder = "e.g. A, 101", width = "100%")
              ),
              column(
                4,
                textInput("sv_zip_override", "5-Digit ZIP", value = "", placeholder = "5 digits", width = "100%")
              )
            ),
            textInput("sv_occupant", "Household / Shop Name (Opt.)", value = "", placeholder = "e.g. R. Shrestha / Kirana Store", width = "100%"),
            textInput("sv_notes", "Navigation / Alley Cue (Opt.)", value = "", placeholder = "e.g. Alley left of 1045, 3rd house", width = "100%"),
            
            div(
              class = "p-2 rounded border bg-light mb-2",
              div(class = "text-uppercase text-muted small fw-bold", "Assigned Address Preview"),
              div(class = "fw-bold text-primary fs-5", textOutput("sv_addr_preview")),
              uiOutput("sv_sub_info")
            ),
            div(
              class = "d-flex gap-2 mb-2",
              actionButton("btn_assign_save", "Assign & Record Address", icon = icon("check"), class = "btn-primary flex-grow-1"),
              actionButton("btn_release_slot", "Clear / Release", class = "btn-outline-danger btn-sm")
            ),
            div(class = "small text-success fw-bold mb-2", textOutput("sv_status_msg")),
            hr(class = "my-2"),
            
            # --- CSV EXPORT & OFFLINE RE-UPLOAD ---
            h6(class = "text-uppercase text-muted fw-bold mb-2", "3. Export & Offline Spreadsheet Sync"),
            actionButton("btn_download_csv", "Download Grid & Assigned Database (CSV)", icon = icon("download"), class = "btn-success w-100 mb-2"),
            fileInput("file_upload_csv", "Re-Upload Edited CSV (Merge Assigned Rows)", accept = ".csv", width = "100%")
          )
        ),
        
        # RIGHT PANEL: INTERACTIVE MAP & LIVE DATABASE TABLE
        card(
          full_screen = TRUE,
          card_header(
            class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
            span(strong("Surveyor Map"), " — Colored = Available | Gray = Assigned | Red = House Pin"),
            div(
              class = "d-flex gap-2 align-items-center flex-wrap",
              selectInput(
                "filter_status",
                label = NULL,
                choices = c("All Slots" = "ALL", "Available" = "AVAILABLE", "Assigned" = "ASSIGNED"),
                selected = "ALL",
                width = "125px"
              ),
              selectInput(
                "filter_group",
                label = NULL,
                choices = c("All Layers / Quads" = "ALL"),
                selected = "ALL",
                width = "165px"
              ),
              checkboxInput("show_map_labels", "Numbers", value = FALSE),
              selectInput(
                "map_basemap",
                label = NULL,
                choices = c(
                  "Esri Satellite" = "Esri.WorldImagery",
                  "OpenStreetMap" = "OSM",
                  "CartoDB Light" = "CartoDB.Positron"
                ),
                selected = "Esri.WorldImagery",
                width = "145px"
              )
            )
          ),
          card_body(
            padding = "8px",
            leafletOutput("survey_map", height = "480px"),
            br(),
            div(
              class = "d-flex justify-content-between align-items-center mb-1",
              h6(class = "mb-0 fw-bold", "Survey Database (Live Candidate Grid & Assigned Properties)"),
              span(class = "badge bg-dark", textOutput("badge_assigned_count", inline = TRUE))
            ),
            DTOutput("tbl_survey_db")
          )
        )
      )
    )
  ),
  
  # ----------------------------------------------------------------------------
  # TAB 2: SYSTEM GUIDE & NUMBERING LOGIC
  # ----------------------------------------------------------------------------
  nav_panel(
    "System Guide & Numbering Logic",
    div(
      class = "container py-3",
      h3("Field Surveyor Guide: Urban Street & Rural Territory Addressing"),
      p(
        class = "lead text-muted",
        "A unified geo-addressing board that assigns human-readable, distance-based house numbers—with optional 5-digit ZIP/postal codes—without exposing raw latitude/longitude coordinates to residents or delivery drivers."
      ),
      hr(),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(class = "bg-dark text-white fw-bold", "Mode A: Urban Street & Multi-Layer Grid"),
          card_body(
            tags$ul(
              tags$li(tags$strong("Corridor Anchor (Start -> End): "), "Every street has a defined Start (0 m) and End point, including intermediate curve vertices."),
              tags$li(tags$strong("Strict Parity Rule: "), "Facing from Start toward End, buildings on the ", tags$strong("Left = ODD"), " and buildings on the ", tags$strong("Right = EVEN"), "."),
              tags$li(tags$strong("Multi-Layer Depth (1xxx to 5xxx): "), "Buildings behind the front row along unnamed pedestrian alleys keep the same along-street distance and parity, incremented by ", tags$code("+1000"), " per layer (< 1 km street) or ", tags$code("+10000"), " (>= 1 km street)."),
              tags$li(tags$strong("Alley Entry Anchor: "), "When assigning a rear building (e.g., ", tags$code("2045"), " or ", tags$code("3045"), "), the system records its exact rooftop ", tags$code("HouseCoordinates"), " while linking its ", tags$code("StreetEntryCoordinates"), " to the Layer-1 (", tags$code("1045"), ") road entrance so navigation routes to the alley mouth."),
              tags$li(tags$strong("Intersection Frontage Rule: "), "Corner buildings belong to the street where their primary entrance/shutter opens.")
            )
          )
        ),
        card(
          card_header(class = "bg-success text-white fw-bold", "Mode B: Rural Territory (4-Quadrant Village System)"),
          card_body(
            p("For villages, hamlets, or rural settlements without formal street grids, properties are indexed radially from a single ", tags$strong("Territory / Village Center (0 m)"), " using configurable ring spacing and angular spoke density:"),
            tags$table(
              class = "table table-sm table-bordered",
              tags$thead(
                tags$tr(
                  tags$th("Quadrant"),
                  tags$th("Compass Bearing from Center"),
                  tags$th("Prefix Added"),
                  tags$th("Example (at 1 m / 45 m)")
                )
              ),
              tags$tbody(
                tags$tr(tags$td("East (E)"), tags$td("45° to 135°"), tags$td(tags$code("+1000")), tags$td(tags$code("1001"), " / ", tags$code("1045"))),
                tags$tr(tags$td("West (W)"), tags$td("225° to 315°"), tags$td(tags$code("+2000")), tags$td(tags$code("2001"), " / ", tags$code("2045"))),
                tags$tr(tags$td("North (N)"), tags$td("315° to 45°"), tags$td(tags$code("+3000")), tags$td(tags$code("3001"), " / ", tags$code("3045"))),
                tags$tr(tags$td("South (S)"), tags$td("135° to 225°"), tags$td(tags$code("+4000")), tags$td(tags$code("4001"), " / ", tags$code("4045")))
              )
            ),
            p(
              class = "small text-muted mb-0",
              tags$strong("Beyond 1 km Radius: "),
              "If a house sits >= 1,000 m from the village center, ", tags$code("+10000"),
              " is added per kilometer ring (e.g., 1,250 m East = ", tags$code("11250"), "), preserving both the quadrant code and exact meter distance."
            )
          )
        )
      ),
      br(),
      card(
        card_header(class = "fw-bold", "5-Digit ZIP Code & Offline Spreadsheet Workflow"),
        card_body(
          tags$ul(
            tags$li(tags$strong("Manual 5-Digit ZIP Entry: "), "Enter a default 5-digit postal/ZIP code in the corridor/territory setup panel, or override per property in the ", tags$strong("5-Digit ZIP"), " field during assignment (automatically formatted to 5 digits if numeric)."),
            tags$li(tags$strong("Export & Re-Upload: "), "Click ", tags$strong("Download Grid & Assigned Database (CSV)"), " to edit in Excel/Calc, then use ", tags$strong("Re-Upload Edited CSV"), " to merge your updates back into the live map and table.")
          )
        )
      )
    )
  )
)

# ==============================================================================
# SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  db_store <- reactiveVal(data.frame())
  status_text <- reactiveVal("")
  
  # Sync default ZIP from corridor/territory settings into assignment ZIP field when blank
  observeEvent(list(input$survey_mode, input$u_zip, input$r_zip), {
    default_z <- if (identical(input$survey_mode, "URBAN")) trimws(input$u_zip) else trimws(input$r_zip)
    if (!nzchar(trimws(input$sv_zip_override)) && nzchar(default_z)) {
      updateTextInput(session, "sv_zip_override", value = normalize_zip5(default_z))
    }
  }, ignoreInit = TRUE)
  
  # Build base candidate grid whenever mode or geometry settings change
  base_grid_obj <- reactive({
    if (identical(input$survey_mode, "URBAN")) {
      generate_urban_street_grid(
        s_pt = parse_coord(input$u_start),
        e_pt = parse_coord(input$u_end),
        bends = parse_polyline(input$u_bends),
        gap_m = input$u_gap_m,
        max_layers = input$u_layers,
        base_setback_m = input$u_setback_m,
        layer_depth_m = input$u_depth_m,
        street_name = input$u_street,
        city_name = input$u_city,
        zip_code = normalize_zip5(input$u_zip)
      )
    } else {
      generate_rural_territory_grid(
        center_pt = parse_coord(input$r_center),
        radius_m = input$r_radius_m,
        ring_step_m = input$r_ring_m,
        n_spokes = input$r_spokes,
        territory_name = input$r_territory,
        city_name = input$r_city,
        zip_code = normalize_zip5(input$r_zip)
      )
    }
  })
  
  observeEvent(base_grid_obj(), {
    obj <- base_grid_obj()
    if (isTRUE(obj$valid) && nrow(obj$df) > 0L) {
      db_store(obj$df)
    } else {
      db_store(data.frame())
    }
    updateTextInput(session, "sv_house_coord", value = "")
    status_text("")
  })
  
  # Update filter dropdown & slot dropdown when store changes
  observeEvent(list(db_store(), input$sv_allow_multi), {
    df <- db_store()
    if (is.null(df) || nrow(df) == 0L) {
      updateSelectInput(session, "filter_group", choices = c("All Layers / Quads" = "ALL"), selected = "ALL")
      updateSelectInput(session, "sv_candidate_id", choices = c("No grid generated" = ""), selected = "")
      return()
    }
    
    grp_vals <- sort(unique(df$LayerOrQuadrant))
    cur_grp <- if (!is.null(input$filter_group) && input$filter_group %in% c("ALL", grp_vals)) input$filter_group else "ALL"
    updateSelectInput(session, "filter_group", choices = c("All Layers / Quads" = "ALL", grp_vals), selected = cur_grp)
    
    if (identical(input$survey_mode, "URBAN")) {
      pool <- if (isTRUE(input$sv_allow_multi)) df else df[df$Status == "AVAILABLE", , drop = FALSE]
      if (nrow(pool) == 0L) {
        updateSelectInput(session, "sv_candidate_id", choices = c("No available slots" = ""), selected = "")
      } else {
        lbls <- sprintf("%s (%s | %s) [%s]", pool$CandidateNumber, pool$LayerOrQuadrant, pool$CandidateID, pool$Status)
        ch <- c("Select candidate slot..." = "", stats::setNames(pool$CandidateID, lbls))
        cur_id <- if (!is.null(input$sv_candidate_id) && input$sv_candidate_id %in% pool$CandidateID) input$sv_candidate_id else ""
        updateSelectInput(session, "sv_candidate_id", choices = ch, selected = cur_id)
      }
    }
  })
  
  observeEvent(input$u_btn_clear_bends, {
    updateTextAreaInput(session, "u_bends", value = "")
  })
  
  # Direct click on candidate dot on map
  observeEvent(input$survey_map_marker_click, {
    clk <- input$survey_map_marker_click
    req(!is.null(clk$id), startsWith(clk$id, "slot_"))
    cid <- sub("^slot_", "", clk$id)
    df <- db_store()
    req(nrow(df) > 0L, cid %in% df$CandidateID)
    row_c <- df[df$CandidateID == cid, , drop = FALSE]
    
    updateTextInput(session, "sv_house_coord", value = sprintf("%.8f, %.8f", row_c$Lat[1], row_c$Lon[1]))
    if (nzchar(trimws(row_c$ZipCode[1])) && !nzchar(trimws(input$sv_zip_override))) {
      updateTextInput(session, "sv_zip_override", value = row_c$ZipCode[1])
    }
    if (identical(input$survey_mode, "URBAN")) {
      lbls <- sprintf("%s (%s | %s) [%s]", df$CandidateNumber, df$LayerOrQuadrant, df$CandidateID, df$Status)
      ch <- c("Select candidate slot..." = "", stats::setNames(df$CandidateID, lbls))
      updateSelectInput(session, "sv_candidate_id", choices = ch, selected = cid)
    }
    status_text(sprintf("Selected %s (%s) from map.", row_c$CandidateNumber[1], row_c$LayerOrQuadrant[1]))
  })
  
  # Map background click: either sets geometry anchor or places House Pin
  observeEvent(input$survey_map_click, {
    clk <- input$survey_map_click
    req(clk$lat, clk$lng)
    pt_str <- sprintf("%.8f, %.8f", clk$lat, clk$lng)
    
    if (identical(input$survey_mode, "URBAN")) {
      cm <- input$urban_click_mode
      if (identical(cm, "start")) {
        updateTextInput(session, "u_start", value = pt_str)
      } else if (identical(cm, "bend")) {
        cur <- trimws(input$u_bends)
        updateTextAreaInput(session, "u_bends", value = if (nzchar(cur)) paste0(cur, ";\n", pt_str) else pt_str)
      } else if (identical(cm, "end")) {
        updateTextInput(session, "u_end", value = pt_str)
      } else {
        updateTextInput(session, "sv_house_coord", value = pt_str)
        df <- db_store()
        obj <- base_grid_obj()
        req(nrow(df) > 0L, isTRUE(obj$valid))
        h_pt <- c(clk$lat, clk$lng)
        proj <- project_onto_polyline(h_pt, obj$poly_pts)
        
        pool <- df[df$Status == "AVAILABLE" & df$QuadrantCode == proj$side, , drop = FALSE]
        if (nrow(pool) == 0L) pool <- df[df$Status == "AVAILABLE", , drop = FALSE]
        if (nrow(pool) == 0L && isTRUE(input$sv_allow_multi)) pool <- df[df$QuadrantCode == proj$side, , drop = FALSE]
        
        if (nrow(pool) > 0L) {
          dists <- vapply(seq_len(nrow(pool)), function(i) haversine_m(h_pt, c(pool$Lat[i], pool$Lon[i])), numeric(1))
          best_i <- which.min(dists)
          best_cid <- pool$CandidateID[best_i]
          
          avail_pool <- if (isTRUE(input$sv_allow_multi)) df else df[df$Status == "AVAILABLE", , drop = FALSE]
          lbls <- sprintf("%s (%s | %s) [%s]", avail_pool$CandidateNumber, avail_pool$LayerOrQuadrant, avail_pool$CandidateID, avail_pool$Status)
          ch <- c("Select candidate slot..." = "", stats::setNames(avail_pool$CandidateID, lbls))
          updateSelectInput(session, "sv_candidate_id", choices = ch, selected = best_cid)
          status_text(sprintf("Auto-snapped to %s (%s, %.1f m away).", pool$CandidateNumber[best_i], pool$LayerOrQuadrant[best_i], dists[best_i]))
        }
      }
    } else {
      cm <- input$rural_click_mode
      if (identical(cm, "center")) {
        updateTextInput(session, "r_center", value = pt_str)
      } else {
        updateTextInput(session, "sv_house_coord", value = pt_str)
        c_pt <- parse_coord(input$r_center)
        if (!is.null(c_pt)) {
          h_pt <- c(clk$lat, clk$lng)
          d_m <- haversine_m(c_pt, h_pt)
          brg <- initial_bearing_deg(c_pt, h_pt)
          q <- bearing_to_quadrant(brg)
          r_num <- compute_rural_number(d_m, q$prefix)
          status_text(sprintf("Rural Territory Pin: %s quadrant | %.1f m from center -> Number %d.", q$label, d_m, r_num))
        }
      }
    }
  })
  
  # Compute active assignment preview
  active_assignment_calc <- reactive({
    h_pt <- parse_coord(input$sv_house_coord)
    fl <- trimws(input$sv_floor)
    un <- trimws(input$sv_unit)
    raw_zip <- trimws(input$sv_zip_override)
    zp <- if (nzchar(raw_zip)) normalize_zip5(raw_zip) else ""
    
    if (identical(input$survey_mode, "URBAN")) {
      df <- db_store()
      cid <- input$sv_candidate_id
      if (is.null(df) || nrow(df) == 0L || is.null(cid) || !nzchar(cid)) return(NULL)
      hit <- df[df$CandidateID == cid, , drop = FALSE]
      if (nrow(hit) == 0L) return(NULL)
      r <- hit[1, , drop = FALSE]
      
      if (!nzchar(zp)) zp <- trimws(r$ZipCode[1])
      entry_coord <- if (isTRUE(input$sv_inherit_l1_entry)) r$StreetEntryCoordinates[1] else r$Coordinates[1]
      full_addr <- format_address_with_floor_unit(r$CandidateNumber[1], fl, un, r$StreetOrTerritory[1], r$City[1], zp)
      snap_d <- if (!is.null(h_pt)) haversine_m(h_pt, c(r$Lat[1], r$Lon[1])) else 0.0
      
      list(
        mode = "URBAN",
        cid = r$CandidateID[1],
        num = r$CandidateNumber[1],
        base_num = if ("BaseNumber" %in% names(r)) r$BaseNumber[1] else suppressWarnings(as.integer(r$CandidateNumber[1])),
        group_label = r$LayerOrQuadrant[1],
        quad_code = r$QuadrantCode[1],
        tier_base = r$TierBase[1],
        dist_m = r$DistFromOrigin_m[1],
        bearing_or_lat = r$BearingDeg[1],
        place_name = r$StreetOrTerritory[1],
        city_name = r$City[1],
        zip_code = zp,
        full_addr = full_addr,
        house_pt = if (!is.null(h_pt)) h_pt else c(r$Lat[1], r$Lon[1]),
        entry_coord = entry_coord,
        snap_dist_m = round(snap_d, 1)
      )
    } else {
      c_pt <- parse_coord(input$r_center)
      if (is.null(c_pt) || is.null(h_pt)) return(NULL)
      d_m <- haversine_m(c_pt, h_pt)
      brg <- initial_bearing_deg(c_pt, h_pt)
      q <- bearing_to_quadrant(brg)
      r_num <- compute_rural_number(d_m, q$prefix)
      t_name <- trimws(input$r_territory)
      c_name <- trimws(input$r_city)
      if (!nzchar(zp)) zp <- normalize_zip5(input$r_zip)
      full_addr <- format_address_with_floor_unit(r_num, fl, un, t_name, c_name, zp)
      
      df <- db_store()
      matched_cid <- ""
      matched_num_lbl <- as.character(r_num)
      if (nrow(df) > 0L) {
        dists <- vapply(seq_len(nrow(df)), function(i) haversine_m(h_pt, c(df$Lat[i], df$Lon[i])), numeric(1))
        ring_tol <- max(8.0, as.numeric(input$r_ring_m) * 0.65)
        if (min(dists) <= ring_tol) {
          best_idx <- which.min(dists)
          matched_cid <- df$CandidateID[best_idx]
          matched_num_lbl <- df$CandidateNumber[best_idx]
        }
      }
      
      list(
        mode = "RURAL",
        cid = matched_cid,
        num = matched_num_lbl,
        base_num = r_num,
        group_label = q$label,
        quad_code = q$code,
        tier_base = q$prefix,
        dist_m = round(d_m, 1),
        bearing_or_lat = round(brg, 1),
        place_name = t_name,
        city_name = c_name,
        zip_code = zp,
        full_addr = full_addr,
        house_pt = h_pt,
        entry_coord = fmt_coord(c_pt, 8L),
        snap_dist_m = 0.0
      )
    }
  })
  
  output$rural_live_calc_box <- renderUI({
    calc <- active_assignment_calc()
    if (is.null(calc) || calc$mode != "RURAL") {
      return(tags$div(class = "small text-muted mb-2", "Click any house on the map to compute its East (1000s), West (2000s), North (3000s), or South (4000s) number from center."))
    }
    tags$div(
      class = "p-2 rounded border bg-white small mb-2",
      tags$div(tags$strong("Quadrant: "), calc$group_label, " | ", tags$strong("Bearing: "), paste0(calc$bearing_or_lat, "°")),
      tags$div(tags$strong("Distance from Center: "), paste0(calc$dist_m, " m -> "), tags$strong("Base Number: "), calc$base_num)
    )
  })
  
  output$sv_addr_preview <- renderText({
    calc <- active_assignment_calc()
    if (is.null(calc)) return("Click a house on the map to preview address")
    calc$full_addr
  })
  
  output$sv_sub_info <- renderUI({
    calc <- active_assignment_calc()
    if (is.null(calc)) return(NULL)
    zip_txt <- if (nzchar(calc$zip_code)) calc$zip_code else "Not set"
    if (calc$mode == "URBAN") {
      tags$div(
        class = "small text-secondary mt-1",
        tags$strong("Slot: "), calc$cid, " (", calc$group_label, ") | ",
        tags$strong("ZIP: "), zip_txt, " | ",
        tags$strong("Nav Entry: "), calc$entry_coord
      )
    } else {
      tags$div(
        class = "small text-secondary mt-1",
        tags$strong("Village Center: "), calc$entry_coord, " | ",
        tags$strong("ZIP: "), zip_txt, " | ",
        tags$strong("Radius: "), paste0(calc$dist_m, " m")
      )
    }
  })
  
  # Save Assignment to Database (enforces 5-digit ZIP when provided)
  observeEvent(input$btn_assign_save, {
    raw_zip <- trimws(input$sv_zip_override)
    if (nzchar(raw_zip) && !grepl("^[0-9]{1,5}$", gsub("[^0-9]", "", raw_zip))) {
      status_text("Please enter a valid 5-digit ZIP code (00000–99999).")
      return()
    }
    calc <- active_assignment_calc()
    req(!is.null(calc))
    df <- db_store()
    if (!"ZipCode" %in% names(df)) df$ZipCode <- ""
    if (!"BaseNumber" %in% names(df)) df$BaseNumber <- suppressWarnings(as.integer(df$CandidateNumber))
    
    h_str <- fmt_coord(calc$house_pt, 8L)
    fl_val <- if (!is.null(input$sv_floor) && input$sv_floor != "0") trimws(input$sv_floor) else ""
    un_val <- trimws(input$sv_unit)
    zp_val <- calc$zip_code
    occ_val <- trimws(input$sv_occupant)
    note_val <- trimws(input$sv_notes)
    
    if (nzchar(calc$cid) && calc$cid %in% df$CandidateID) {
      idx <- which(df$CandidateID == calc$cid)[1]
      prev_addr <- df$AssignedAddress[idx]
      df$Status[idx] <- "ASSIGNED"
      df$BaseNumber[idx] <- calc$base_num
      df$CandidateNumber[idx] <- as.character(calc$num)
      df$CandidateAddress[idx] <- format_address_with_floor_unit(calc$base_num, "", "", calc$place_name, calc$city_name, zp_val)
      if (nzchar(zp_val)) df$ZipCode[idx] <- zp_val
      df$StreetEntryCoordinates[idx] <- calc$entry_coord
      df$HouseCoordinates[idx] <- h_str
      df$FloorCode[idx] <- if (nzchar(df$FloorCode[idx]) && nzchar(fl_val)) paste(df$FloorCode[idx], fl_val, sep = "; ") else if (nzchar(fl_val)) fl_val else df$FloorCode[idx]
      df$UnitCode[idx] <- if (nzchar(df$UnitCode[idx]) && nzchar(un_val)) paste(df$UnitCode[idx], un_val, sep = "; ") else if (nzchar(un_val)) un_val else df$UnitCode[idx]
      df$AssignedAddress[idx] <- if (nzchar(prev_addr)) paste(prev_addr, calc$full_addr, sep = " | ") else calc$full_addr
      df$OccupantName[idx] <- if (nzchar(df$OccupantName[idx]) && nzchar(occ_val)) paste(df$OccupantName[idx], occ_val, sep = "; ") else if (nzchar(occ_val)) occ_val else df$OccupantName[idx]
      df$SurveyorNotes[idx] <- if (nzchar(df$SurveyorNotes[idx]) && nzchar(note_val)) paste(df$SurveyorNotes[idx], note_val, sep = "; ") else if (nzchar(note_val)) note_val else df$SurveyorNotes[idx]
      df$AssignedCount[idx] <- df$AssignedCount[idx] + 1L
      db_store(df)
      status_text(sprintf("Saved %s (Slot %s).", calc$full_addr, calc$cid))
    } else {
      new_id <- sprintf("R%05d", nrow(df) + 1L)
      new_row <- data.frame(
        CandidateID = new_id,
        Mode = "RURAL_TERRITORY",
        Status = "ASSIGNED",
        City = calc$city_name,
        ZipCode = zp_val,
        StreetOrTerritory = calc$place_name,
        LayerOrQuadrant = calc$group_label,
        QuadrantCode = calc$quad_code,
        TierBase = calc$tier_base,
        DistFromOrigin_m = calc$dist_m,
        BearingDeg = calc$bearing_or_lat,
        BaseNumber = calc$base_num,
        CandidateNumber = as.character(calc$base_num),
        CandidateAddress = format_address_with_floor_unit(calc$base_num, "", "", calc$place_name, calc$city_name, zp_val),
        Lat = round(calc$house_pt[1], 8),
        Lon = round(calc$house_pt[2], 8),
        Coordinates = h_str,
        StreetEntryCoordinates = calc$entry_coord,
        HouseCoordinates = h_str,
        FloorCode = fl_val,
        UnitCode = un_val,
        AssignedAddress = calc$full_addr,
        OccupantName = occ_val,
        SurveyorNotes = note_val,
        AssignedCount = 1L,
        stringsAsFactors = FALSE
      )
      db_store(bind_rows(df, new_row))
      status_text(sprintf("Saved %s (%s).", calc$full_addr, new_id))
    }
  })
  
  # Release / Clear slot
  observeEvent(input$btn_release_slot, {
    calc <- active_assignment_calc()
    req(!is.null(calc), nzchar(calc$cid))
    df <- db_store()
    idx <- which(df$CandidateID == calc$cid)[1]
    req(!is.na(idx))
    df$Status[idx] <- "AVAILABLE"
    df$HouseCoordinates[idx] <- ""
    df$FloorCode[idx] <- ""
    df$UnitCode[idx] <- ""
    df$AssignedAddress[idx] <- ""
    df$OccupantName[idx] <- ""
    df$SurveyorNotes[idx] <- ""
    df$AssignedCount[idx] <- 0L
    db_store(df)
    status_text(sprintf("Released %s back to AVAILABLE.", calc$cid))
  })
  
  # Client-side CSV Download
  observeEvent(input$btn_download_csv, {
    df <- db_store()
    req(!is.null(df), nrow(df) > 0L)
    slug <- gsub("[^A-Za-z0-9_-]+", "_", trimws(df$StreetOrTerritory[1]))
    if (!nzchar(slug)) slug <- "survey"
    fname <- sprintf("GeoAddress_%s_%s.csv", tolower(df$Mode[1]), slug)
    
    tc <- textConnection("csv_lines", "w", local = TRUE)
    write.csv(df, tc, row.names = FALSE)
    close(tc)
    session$sendCustomMessage("download_csv_blob", list(
      filename = fname,
      content = paste(csv_lines, collapse = "\n")
    ))
  })
  
  # Offline Edited CSV Re-Upload
  observeEvent(input$file_upload_csv, {
    req(input$file_upload_csv$datapath)
    up_df <- tryCatch(
      read.csv(input$file_upload_csv$datapath, stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) NULL
    )
    req(!is.null(up_df), nrow(up_df) > 0L, "CandidateID" %in% names(up_df), "Status" %in% names(up_df))
    if (!"ZipCode" %in% names(up_df)) up_df$ZipCode <- ""
    if (!"BaseNumber" %in% names(up_df)) up_df$BaseNumber <- suppressWarnings(as.integer(up_df$CandidateNumber))
    db_store(up_df)
    n_assgn <- sum(up_df$Status == "ASSIGNED", na.rm = TRUE)
    status_text(sprintf("Loaded %d rows from CSV (%d ASSIGNED).", nrow(up_df), n_assgn))
  })
  
  # Filtered view for Map and DataTable
  filtered_db <- reactive({
    df <- db_store()
    if (is.null(df) || nrow(df) == 0L) return(data.frame())
    if (!is.null(input$filter_status) && input$filter_status != "ALL") {
      df <- df[df$Status == input$filter_status, , drop = FALSE]
    }
    if (!is.null(input$filter_group) && input$filter_group != "ALL") {
      df <- df[df$LayerOrQuadrant == input$filter_group, , drop = FALSE]
    }
    df
  })
  
  output$grid_summary_banner <- renderUI({
    df <- db_store()
    obj <- base_grid_obj()
    if (!isTRUE(obj$valid) || nrow(df) == 0L) {
      return(tags$div(class = "alert alert-warning small py-1", "Set valid coordinates to generate grid."))
    }
    n_avail <- sum(df$Status == "AVAILABLE", na.rm = TRUE)
    n_assgn <- sum(df$Status == "ASSIGNED", na.rm = TRUE)
    zp_disp <- if (!is.null(df$ZipCode[1]) && nzchar(df$ZipCode[1])) df$ZipCode[1] else "None"
    if (identical(input$survey_mode, "URBAN")) {
      tier_lbl <- if (obj$tier_step == 1000L) "< 1 km (+1,000/layer)" else ">= 1 km (+10,000/layer)"
      tags$div(
        class = "p-2 rounded border bg-light small",
        tags$div(tags$strong("Corridor: "), paste0(obj$total_len_m, " m | "), tags$strong("Tier: "), tier_lbl, " | ", tags$strong("ZIP: "), zp_disp),
        tags$div(tags$span(class = "text-success fw-bold", paste0(n_avail, " Available")), " / ", tags$span(class = "fw-bold", paste0(n_assgn, " Assigned")))
      )
    } else {
      deg_step <- round(360 / obj$n_spokes, 1)
      tags$div(
        class = "p-2 rounded border bg-light small",
        tags$div(tags$strong("Spokes: "), paste0(obj$n_spokes, " (", deg_step, "°) | "), tags$strong("Quadrants: "), "E=1000s | W=2000s | N=3000s | S=4000s | ", tags$strong("ZIP: "), zp_disp),
        tags$div(tags$span(class = "text-success fw-bold", paste0(n_avail, " Grid Slots")), " / ", tags$span(class = "fw-bold", paste0(n_assgn, " Assigned")))
      )
    }
  })
  
  output$sv_status_msg <- renderText({ status_text() })
  output$badge_assigned_count <- renderText({
    df <- db_store()
    n_a <- if (nrow(df) > 0L) sum(df$Status == "ASSIGNED", na.rm = TRUE) else 0L
    sprintf("%d Assigned / %d Total", n_a, nrow(df))
  })
  
  output$tbl_survey_db <- renderDT({
    datatable(filtered_db(), options = list(scrollX = TRUE, pageLength = 10))
  })
  
  # ----------------------------------------------------------------------------
  # LEAFLET MAP RENDERING
  # ----------------------------------------------------------------------------
  output$survey_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      setView(lng = 86.71046459, lat = 27.80466291, zoom = 17)
  })
  
  observeEvent(input$map_basemap, {
    proxy <- leafletProxy("survey_map") %>% clearTiles()
    if (input$map_basemap == "OSM") {
      proxy %>% addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png", attribution = "&copy; OpenStreetMap")
    } else if (input$map_basemap == "CartoDB.Positron") {
      proxy %>% addProviderTiles(providers$CartoDB.Positron)
    } else {
      proxy %>% addProviderTiles(providers$Esri.WorldImagery)
    }
  })
  
  observeEvent(input$survey_mode, {
    if (identical(input$survey_mode, "URBAN")) {
      s_pt <- parse_coord(input$u_start)
      if (!is.null(s_pt)) leafletProxy("survey_map") %>% setView(lng = s_pt[2], lat = s_pt[1], zoom = 17)
    } else {
      c_pt <- parse_coord(input$r_center)
      if (!is.null(c_pt)) leafletProxy("survey_map") %>% setView(lng = c_pt[2], lat = c_pt[1], zoom = 17)
    }
  }, ignoreInit = TRUE)
  
  observe({
    obj <- base_grid_obj()
    df <- filtered_db()
    h_pt <- parse_coord(input$sv_house_coord)
    calc <- active_assignment_calc()
    
    proxy <- leafletProxy("survey_map") %>%
      clearGroup("base_geom") %>%
      clearGroup("grid_dots") %>%
      clearGroup("house_pin")
    
    if (identical(input$survey_mode, "URBAN") && isTRUE(obj$valid) && length(obj$poly_pts) >= 2L) {
      proxy <- proxy %>%
        addPolylines(
          lng = vapply(obj$poly_pts, function(x) x[2], numeric(1)),
          lat = vapply(obj$poly_pts, function(x) x[1], numeric(1)),
          group = "base_geom", color = "#ffeb3b", weight = 4, opacity = 0.9,
          options = pathOptions(interactive = FALSE)
        ) %>%
        addCircleMarkers(
          lng = obj$poly_pts[[1]][2], lat = obj$poly_pts[[1]][1],
          group = "base_geom", radius = 8, color = "#ffffff", weight = 2,
          fillColor = "#7b1fa2", fillOpacity = 1, label = "Street Start (0 m)"
        ) %>%
        addCircleMarkers(
          lng = obj$poly_pts[[length(obj$poly_pts)]][2], lat = obj$poly_pts[[length(obj$poly_pts)]][1],
          group = "base_geom", radius = 8, color = "#ffffff", weight = 2,
          fillColor = "#2e7d32", fillOpacity = 1, label = "Street End"
        )
    } else if (identical(input$survey_mode, "RURAL") && isTRUE(obj$valid) && !is.null(obj$center_pt)) {
      c_pt <- obj$center_pt
      r_m <- obj$radius_m
      for (diag_brg in c(45, 135, 225, 315)) {
        end_diag <- offset_bearing_pt(c_pt, r_m, diag_brg)
        proxy <- proxy %>% addPolylines(
          lng = c(c_pt[2], end_diag[2]), lat = c(c_pt[1], end_diag[1]),
          group = "base_geom", color = "#ffeb3b", weight = 2.5, dashArray = "6,6", opacity = 0.85,
          options = pathOptions(interactive = FALSE)
        )
      }
      proxy <- proxy %>% addCircleMarkers(
        lng = c_pt[2], lat = c_pt[1],
        group = "base_geom", radius = 9, color = "#ffffff", weight = 2,
        fillColor = "#d32f2f", fillOpacity = 1,
        label = "Village Center (0 m)",
        popup = paste0("<b>Village / Territory Center (0 m)</b><br>", fmt_coord(c_pt, 8L))
      )
    }
    
    if (nrow(df) > 0L) {
      quad_cols <- c("E" = "#e67e22", "W" = "#2980b9", "N" = "#8e44ad", "S" = "#27ae60", "L" = "#1f77b4", "R" = "#2ca02c")
      lyr_cols <- c("#1f77b4", "#2ca02c", "#ff7f0e", "#9467bd", "#d62728")
      
      pt_cols <- ifelse(
        df$Status == "ASSIGNED",
        "#616161",
        ifelse(
          df$Mode == "RURAL_TERRITORY",
          unname(quad_cols[df$QuadrantCode]),
          lyr_cols[((as.integer(df$TierBase %/% 1000L) - 1L) %% length(lyr_cols)) + 1L]
        )
      )
      pt_cols[is.na(pt_cols)] <- "#1f77b4"
      
      lbl_txt <- ifelse(
        df$Status == "ASSIGNED",
        paste0(df$CandidateNumber, " ✓"),
        as.character(df$CandidateNumber)
      )
      
      dot_rad <- if (nrow(df) > 600L) 3.8 else if (nrow(df) > 250L) 4.5 else 5.5
      
      proxy <- proxy %>% addCircleMarkers(
        data = df,
        layerId = ~paste0("slot_", CandidateID),
        lng = ~Lon, lat = ~Lat,
        group = "grid_dots",
        radius = dot_rad, color = "#ffffff", weight = 1.1,
        fillColor = pt_cols, fillOpacity = 0.92,
        label = if (isTRUE(input$show_map_labels)) lbl_txt else NULL,
        labelOptions = labelOptions(noHide = TRUE, direction = "top", textsize = "10px", style = list("font-weight" = "bold", "padding" = "1px 3px")),
        popup = ~paste0(
          "<b>", CandidateNumber, "</b> [", Status, "]<br>",
          "<b>Zone:</b> ", LayerOrQuadrant, "<br>",
          "<b>Dist / Bearing:</b> ", DistFromOrigin_m, " m / ", BearingDeg, "°<br>",
          ifelse(nzchar(ZipCode), paste0("<b>ZIP:</b> ", ZipCode, "<br>"), ""),
          "<b>Base Address:</b> ", CandidateAddress, "<br>",
          ifelse(nzchar(AssignedAddress), paste0("<b>Assigned:</b> ", AssignedAddress, "<br>"), ""),
          ifelse(nzchar(OccupantName), paste0("<b>Occupant:</b> ", OccupantName, "<br>"), ""),
          "<b>Nav Entry:</b> ", StreetEntryCoordinates
        )
      )
    }
    
    if (!is.null(h_pt)) {
      proxy <- proxy %>%
        addCircleMarkers(
          lng = h_pt[2], lat = h_pt[1],
          group = "house_pin", radius = 12, color = "#e53935", weight = 3,
          fillColor = "#ff1744", fillOpacity = 0.35, options = pathOptions(interactive = FALSE)
        ) %>%
        addCircleMarkers(
          lng = h_pt[2], lat = h_pt[1],
          group = "house_pin", radius = 6, color = "#ffffff", weight = 2,
          fillColor = "#e53935", fillOpacity = 1.0,
          popup = paste0("<b>Property House Pin</b><br>", fmt_coord(h_pt, 8L))
        )
      
      if (!is.null(calc)) {
        entry_pt <- parse_coord(calc$entry_coord)
        if (!is.null(entry_pt)) {
          proxy <- proxy %>%
            addCircleMarkers(
              lng = entry_pt[2], lat = entry_pt[1],
              group = "house_pin", radius = 6, color = "#ffffff", weight = 2,
              fillColor = "#00acc1", fillOpacity = 0.95,
              popup = paste0("<b>Navigation Entry / Center Anchor</b><br>", calc$entry_coord)
            ) %>%
            addPolylines(
              lng = c(entry_pt[2], h_pt[2]), lat = c(entry_pt[1], h_pt[1]),
              group = "house_pin", color = "#ff5252", weight = 2.5, dashArray = "5,5", opacity = 0.95,
              options = pathOptions(interactive = FALSE)
            )
        }
      }
    }
  })
}

shinyApp(ui, server)