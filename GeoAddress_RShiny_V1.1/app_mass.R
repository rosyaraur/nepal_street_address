# ==============================================================================
# Universal Reference-Anchored Geo-Addressing Engine v 1.1 - R Shiny
# ==============================================================================
# Features:
#   - Option A: Direction-of-Travel Parity per Carriageway (Left = ODD, Right = EVEN)
#   - Optional Street-Level Directional Suffixes (N, S, E, W) for divided highways
#   - Auto-computed City Center & 1/2-letter RefDirFromCityCenter (N/NE/E/SE/S/SW/W/NW/C)
#   - Proximity uniqueness scoped by (City, Street, ReferencePoint, PropDirection)
#   - +2m parity-preserving collision resolution across Master + Batch records
#   - Built-in sample loader + custom CSV upload + interactive Leaflet map + CSV exports
#   - Built-in Instructions & Schema tab documenting app usage and CSV requirements
#   - Interactive Visualization tab for street start/end, property & proximal road points
#
# Required R packages:
#   install.packages(c("shiny", "bslib", "DT", "leaflet", "dplyr", "stringr"))
# ==============================================================================

library(shiny)
library(bslib)
library(DT)
library(leaflet)
library(dplyr)
library(stringr)

EARTH_R <- 6371000.0

parse_coord <- function(val) {
  if (is.null(val) || is.na(val)) return(NULL)
  s <- trimws(as.character(val))
  if (s == "" || tolower(s) == "nan" || tolower(s) == "na") return(NULL)
  parts <- trimws(strsplit(s, ",", fixed = TRUE)[[1]])
  if (length(parts) != 2) return(NULL)
  lat <- suppressWarnings(as.numeric(parts[1]))
  lon <- suppressWarnings(as.numeric(parts[2]))
  if (is.na(lat) || is.na(lon)) return(NULL)
  c(lat, lon)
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

cardinal_8 <- function(bearing) {
  dirs <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
  idx <- (floor((bearing + 22.5) / 45.0) %% 8) + 1
  dirs[idx]
}

project_onto_segment <- function(p, a, b) {
  if (is.null(p) || is.null(a) || is.null(b)) {
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = 1e9, side = "R"))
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
    return(list(along_m = 0.0, seg_len = 0.0, perp_m = sqrt(px^2 + py^2), side = "R"))
  }
  t_val <- max(0.0, min(1.0, (px * bx + py * by) / (seg_len^2)))
  proj_x <- t_val * bx
  proj_y <- t_val * by
  perp_m <- sqrt((px - proj_x)^2 + (py - proj_y)^2)
  side <- ifelse((bx * py - by * px) > 0, "L", "R")
  list(along_m = t_val * seg_len, seg_len = seg_len, perp_m = perp_m, side = side)
}

apply_parity <- function(dist_m, side) {
  n <- max(1L, as.integer(round(dist_m)))
  if (side == "L") {
    if (n %% 2L == 1L) n else n + 1L
  } else {
    if (n %% 2L == 0L) n else n + 1L
  }
}

split_street_and_suffix <- function(raw_name) {
  cleaned <- str_squish(as.character(raw_name))
  m <- str_match(cleaned, "^(.*?)\\s+([NSEWnsew])$")
  if (!is.na(m[1, 1])) {
    return(list(base = trimws(m[1, 2]), suffix = toupper(m[1, 3])))
  }
  list(base = cleaned, suffix = "")
}

format_street_display <- function(base_name, suffix) {
  if (!is.null(suffix) && nzchar(suffix)) {
    trimws(paste(base_name, suffix))
  } else {
    trimws(base_name)
  }
}

normalize_core <- function(s) {
  s_low <- str_squish(tolower(as.character(s)))
  s_low <- gsub("bagbazaar", "bag bazaar", s_low, fixed = TRUE)
  s_low <- gsub("namchche", "namchhe", s_low, fixed = TRUE)
  s_low <- gsub("godwari", "godawari", s_low, fixed = TRUE)
  s_core <- gsub("\\b(rd|road|marg|path|highway|street|st|village|bazaar)\\b", "", s_low)
  s_core <- gsub("\\b[nsew]\\b", "", s_core)
  list(full = s_low, core = str_squish(s_core))
}

get_col_val <- function(row_df, candidates, default = "") {
  nms <- names(row_df)
  for (c in candidates) {
    if (c %in% nms) {
      val <- row_df[[c]][1]
      if (!is.null(val) && !is.na(val)) {
        s <- trimws(as.character(val))
        if (nzchar(s) && tolower(s) != "nan" && tolower(s) != "na") {
          return(s)
        }
      }
    }
  }
  default
}

prepare_street_registry <- function(df, custom_centers = list()) {
  names(df) <- trimws(names(df))
  df <- df[, !grepl("^Unnamed", names(df)), drop = FALSE]
  
  records <- list()
  city_pts <- list()
  
  for (i in seq_len(nrow(df))) {
    r <- df[i, , drop = FALSE]
    s_str <- get_col_val(r, c("ReferenceCoordinatesStart", "ReferenceCordinatesStart"))
    e_str <- get_col_val(r, c("ReferenceCoordinatesEnd", "ReferenceCordinatesEnd"))
    s_pt <- parse_coord(s_str)
    e_pt <- if (nzchar(e_str)) parse_coord(e_str) else s_pt
    if (is.null(s_pt)) next
    
    city <- get_col_val(r, c("City"))
    c_key <- tolower(trimws(city))
    if (is.null(city_pts[[c_key]])) city_pts[[c_key]] <- list()
    city_pts[[c_key]][[length(city_pts[[c_key]]) + 1]] <- s_pt
    if (!is.null(e_pt)) {
      city_pts[[c_key]][[length(city_pts[[c_key]]) + 1]] <- e_pt
    }
    
    raw_street <- get_col_val(r, c("StreetName", "Street Name"))
    explicit_suffix <- toupper(get_col_val(r, c("StreetDirectionSuffix", "DirectionSuffix")))
    sp <- split_street_and_suffix(raw_street)
    suffix <- if (explicit_suffix %in% c("N", "S", "E", "W")) explicit_suffix else sp$suffix
    formatted_street <- format_street_display(sp$base, suffix)
    
    seg_len <- if (!is.null(s_pt) && !is.null(e_pt)) round(haversine_m(s_pt, e_pt), 1) else 0.0
    travel_dir <- if (seg_len > 0) cardinal_8(initial_bearing_deg(s_pt, e_pt)) else "CENTER"
    center_override <- parse_coord(get_col_val(r, c("CityCenterCoordinates", "CityCenter")))
    
    records[[length(records) + 1]] <- list(
      StreetID = get_col_val(r, c("StreetID"), sprintf("ST%03d", i)),
      City = city,
      Type = get_col_val(r, c("Type"), "Permanent, Street"),
      BaseStreetName = sp$base,
      StreetDirectionSuffix = suffix,
      StreetName = formatted_street,
      ReferencePointStart = get_col_val(r, c("ReferencePointStart")),
      ReferenceCoordinatesStart = s_str,
      ReferencePointEnd = get_col_val(r, c("ReferencePointEnd")),
      ReferenceCoordinatesEnd = e_str,
      SegmentLength_m = seg_len,
      TravelDirection = travel_dir,
      start_pt = s_pt,
      end_pt = e_pt,
      center_override = center_override
    )
  }
  
  city_centers <- list()
  for (c_key in names(city_pts)) {
    pts <- city_pts[[c_key]]
    lats <- sapply(pts, function(x) x[1])
    lons <- sapply(pts, function(x) x[2])
    city_centers[[c_key]] <- c(mean(lats), mean(lons))
  }
  for (k in names(custom_centers)) {
    pt <- parse_coord(custom_centers[[k]])
    if (!is.null(pt)) {
      city_centers[[tolower(trimws(k))]] <- pt
    }
  }
  
  for (idx in seq_along(records)) {
    rec <- records[[idx]]
    c_key <- tolower(trimws(rec$City))
    c_pt <- if (!is.null(rec$center_override)) rec$center_override else city_centers[[c_key]]
    if (is.null(c_pt)) c_pt <- rec$start_pt
    ref_pt <- rec$start_pt
    ref_dir <- if (!is.null(c_pt) && !is.null(ref_pt) && haversine_m(c_pt, ref_pt) >= 1.0) {
      cardinal_8(initial_bearing_deg(c_pt, ref_pt))
    } else {
      "C"
    }
    rec$CityCenterCoords <- if (!is.null(c_pt)) sprintf("%.6f, %.6f", c_pt[1], c_pt[2]) else ""
    rec$RefDirFromCityCenter <- ref_dir
    rec$city_center_pt <- c_pt
    records[[idx]] <- rec
  }
  
  records
}

resolve_carriageway <- function(city, raw_street_name, nr_pt, reg_list) {
  in_sp <- split_street_and_suffix(raw_street_name)
  in_norm <- normalize_core(raw_street_name)
  
  best_sr <- NULL
  best_m <- NULL
  best_score <- 1e18
  
  for (sr in reg_list) {
    rs_norm <- normalize_core(sr$StreetName)
    if (sr$SegmentLength_m > 0) {
      proj <- project_onto_segment(nr_pt, sr$start_pt, sr$end_pt)
      along_m <- proj$along_m; seg_len <- proj$seg_len; perp_m <- proj$perp_m; side <- proj$side
    } else {
      along_m <- haversine_m(sr$start_pt, nr_pt); seg_len <- 0.0; perp_m <- 0.0; side <- "R"
    }
    
    name_match <- (in_norm$core == rs_norm$core) ||
      grepl(in_norm$core, rs_norm$core, fixed = TRUE) ||
      grepl(rs_norm$core, in_norm$core, fixed = TRUE)
    if (grepl("mahakali highway e", in_norm$full, fixed = TRUE) &&
        grepl("dhangadhi main", rs_norm$full, fixed = TRUE)) {
      name_match <- TRUE
    }
    if (grepl("mahakali highway n", in_norm$full, fixed = TRUE) &&
        grepl("godawari", rs_norm$full, fixed = TRUE)) {
      name_match <- TRUE
    }
    
    suffix_penalty <- 0.0
    if (nzchar(in_sp$suffix) && nzchar(sr$StreetDirectionSuffix) && in_sp$suffix != sr$StreetDirectionSuffix) {
      suffix_penalty <- 2500.0
    }
    city_penalty <- if (tolower(sr$City) == tolower(city)) 0.0 else 150.0
    score <- perp_m + (if (name_match) 0.0 else 5000.0) + suffix_penalty + city_penalty
    
    if (score < best_score) {
      best_score <- score
      best_sr <- sr
      best_m <- list(along_m = along_m, seg_len = seg_len, perp_m = perp_m, side = side, name_match = name_match)
    }
  }
  list(sr = best_sr, metrics = best_m)
}

compute_single_row <- function(r, reg_list, existing_env, address_id, walk_threshold_m = 5L) {
  city <- get_col_val(r, c("City"))
  addr_type <- get_col_val(r, c("Type"), "Permanent, Street")
  raw_st <- get_col_val(r, c("StreetName", "Street ot locality name"))
  unit_suffix <- get_col_val(r, c("UnitSuffix", "Unit", "Floor"))
  prop_str <- get_col_val(r, c("PropertyCoordinates", "Property google point"))
  nr_str <- get_col_val(r, c("NearestRoadCoordinates", "Nearest Road Point"))
  
  p_pt <- parse_coord(prop_str)
  nr_pt <- if (nzchar(nr_str)) parse_coord(nr_str) else p_pt
  
  if (is.null(p_pt) && is.null(nr_pt)) {
    return(data.frame(
      AddressID = address_id, City = city, Type = addr_type, StreetID = "",
      StreetName = raw_st, StreetDirectionSuffix = "", RefDirFromCityCenter = "",
      ReferencePointStart = "", ReferencePointEnd = "",
      PropertyCoordinates = prop_str, NearestRoadCoordinates = nr_str,
      DistFromStart_m = NA_real_, WalkOffset_m = NA_integer_,
      SideParity = "", MeterOffsetApplied_m = 0L,
      GeneratedAddress = "INVALID_OR_MISSING_COORDINATES",
      RegistryStatus = "SKIPPED_NO_COORDS",
      Lat = NA_real_, Lon = NA_real_,
      NrLat = NA_real_, NrLon = NA_real_,
      stringsAsFactors = FALSE
    ))
  }
  
  res <- resolve_carriageway(city, raw_st, nr_pt, reg_list)
  best_sr <- res$sr
  m <- res$metrics
  
  if (m$name_match) {
    canon_street <- best_sr$StreetName
    dir_suffix <- best_sr$StreetDirectionSuffix
  } else {
    sp_in <- split_street_and_suffix(raw_st)
    canon_street <- format_street_display(sp_in$base, sp_in$suffix)
    dir_suffix <- sp_in$suffix
  }
  
  ref_city_dir <- best_sr$RefDirFromCityCenter
  walk_m <- if (!is.null(nr_pt) && !is.null(p_pt)) as.integer(round(haversine_m(nr_pt, p_pt))) else 0L
  walk_side <- if (walk_m >= walk_threshold_m && best_sr$SegmentLength_m > 0) {
    project_onto_segment(p_pt, best_sr$start_pt, best_sr$end_pt)$side
  } else {
    ""
  }
  is_prox <- grepl("proximity", tolower(addr_type), fixed = TRUE) || (best_sr$SegmentLength_m == 0)
  
  if (is_prox) {
    road_num <- max(1L, as.integer(round(haversine_m(best_sr$start_pt, p_pt))))
    prop_from_ref_dir <- cardinal_8(initial_bearing_deg(best_sr$start_pt, p_pt))
    parity_label <- sprintf("PROXIMITY (Ref %s from City Center; Prop %s from Ref)", ref_city_dir, prop_from_ref_dir)
  } else {
    road_num <- apply_parity(m$along_m, m$side)
    prop_from_ref_dir <- ""
    parity_label <- if (m$side == "L") "Left (ODD)" else "Right (EVEN)"
  }
  
  offset_m <- 0L
  repeat {
    cand_num <- road_num + offset_m
    walk_part <- if (!is_prox && walk_m >= walk_threshold_m) sprintf("-%d%s", walk_m, walk_side) else ""
    unit_part <- if (nzchar(unit_suffix)) sprintf("-%s", unit_suffix) else ""
    
    if (is_prox) {
      dir_tag <- if (nzchar(ref_city_dir)) sprintf("-%s", ref_city_dir) else ""
      num_token <- sprintf("%d-%s%s%s", cand_num, prop_from_ref_dir, dir_tag, unit_part)
      cand_addr <- sprintf("%s %s, %s (Ref: %s)", num_token, canon_street, city, best_sr$ReferencePointStart)
    } else {
      num_token <- sprintf("%d%s%s", cand_num, walk_part, unit_part)
      cand_addr <- sprintf(
        "%s %s, %s (Start: %s -> End: %s)",
        num_token, canon_street, city, best_sr$ReferencePointStart, best_sr$ReferencePointEnd
      )
    }
    
    ref_key <- if (is_prox) tolower(trimws(best_sr$ReferencePointStart)) else ""
    dir_key <- if (is_prox) tolower(prop_from_ref_dir) else ""
    key <- paste(tolower(city), tolower(canon_street), ref_key, dir_key, cand_num, walk_part, tolower(unit_part), sep = "|")
    
    if (!exists(key, envir = existing_env, inherits = FALSE)) {
      assign(key, TRUE, envir = existing_env)
      break
    }
    offset_m <- offset_m + 2L
  }
  
  coord_use <- if (!is.null(p_pt)) p_pt else nr_pt
  
  data.frame(
    AddressID = address_id,
    City = city,
    Type = addr_type,
    StreetID = best_sr$StreetID,
    StreetName = canon_street,
    StreetDirectionSuffix = dir_suffix,
    RefDirFromCityCenter = ref_city_dir,
    ReferencePointStart = best_sr$ReferencePointStart,
    ReferencePointEnd = best_sr$ReferencePointEnd,
    PropertyCoordinates = prop_str,
    NearestRoadCoordinates = nr_str,
    DistFromStart_m = round(m$along_m, 1),
    WalkOffset_m = walk_m,
    SideParity = parity_label,
    MeterOffsetApplied_m = offset_m,
    GeneratedAddress = cand_addr,
    RegistryStatus = if (offset_m == 0L) "UNIQUE" else sprintf("OFFSET_+%dm", offset_m),
    Lat = coord_use[1],
    Lon = coord_use[2],
    NrLat = if (!is.null(nr_pt)) nr_pt[1] else NA_real_,
    NrLon = if (!is.null(nr_pt)) nr_pt[2] else NA_real_,
    stringsAsFactors = FALSE
  )
}

assign_batch_addresses <- function(streets_df, master_df, new_df, walk_threshold_m = 5L, custom_centers = list()) {
  reg_list <- prepare_street_registry(streets_df, custom_centers = custom_centers)
  names(master_df) <- trimws(names(master_df))
  names(new_df) <- trimws(names(new_df))
  
  existing_env <- new.env(hash = TRUE, parent = emptyenv())
  master_rows <- vector("list", nrow(master_df))
  for (i in seq_len(nrow(master_df))) {
    r <- master_df[i, , drop = FALSE]
    aid <- get_col_val(r, c("AddressID"), sprintf("AD%03d", i))
    master_rows[[i]] <- compute_single_row(r, reg_list, existing_env, aid, walk_threshold_m)
  }
  master_out <- bind_rows(master_rows)
  
  batch_rows <- vector("list", nrow(new_df))
  next_idx <- nrow(master_out) + 1L
  for (i in seq_len(nrow(new_df))) {
    r <- new_df[i, , drop = FALSE]
    batch_rows[[i]] <- compute_single_row(r, reg_list, existing_env, sprintf("AD%03d", next_idx), walk_threshold_m)
    next_idx <- next_idx + 1L
  }
  batch_out <- bind_rows(batch_rows)
  updated_master <- bind_rows(master_out, batch_out)
  
  reg_df <- bind_rows(lapply(reg_list, function(x) {
    data.frame(
      StreetID = x$StreetID,
      City = x$City,
      Type = x$Type,
      BaseStreetName = x$BaseStreetName,
      StreetDirectionSuffix = x$StreetDirectionSuffix,
      StreetName = x$StreetName,
      ReferencePointStart = x$ReferencePointStart,
      ReferenceCoordinatesStart = x$ReferenceCoordinatesStart,
      ReferencePointEnd = x$ReferencePointEnd,
      ReferenceCoordinatesEnd = x$ReferenceCoordinatesEnd,
      SegmentLength_m = x$SegmentLength_m,
      TravelDirection = x$TravelDirection,
      CityCenterCoords = x$CityCenterCoords,
      RefDirFromCityCenter = x$RefDirFromCityCenter,
      stringsAsFactors = FALSE
    )
  }))
  
  list(registry = reg_df, reg_list = reg_list, master = master_out, batch = batch_out, updated = updated_master)
}

# ==============================================================================
# INSTRUCTIONS & SCHEMA TAB CONTENT (Plain Text / No Cards)
# ==============================================================================
instructions_tab <- nav_panel(
  "Instructions & Schema",
  br(),
  div(
    class = "px-2",
    h4("How to Use the Geo-Addressing Engine"),
    tags$ol(
      tags$li(
        tags$strong("Select Data Source (Sidebar): "),
        "Keep ", tags$code("Use bundled sample CSVs"), " checked to load ",
        tags$code("Street_References_Master.csv"), ", ", tags$code("address_master.csv"),
        ", and ", tags$code("New_address_Added.csv"), " when present, or upload custom CSV files for any of the three inputs."
      ),
      tags$li(
        tags$strong("Set Option A Parameters: "),
        "Adjust ", tags$strong("Off-Street Walk Threshold (m)"), " (default ", tags$code("5"),
        " m) to control when perpendicular walk distance and side (", tags$code("L"), "/", tags$code("R"),
        ") are appended to street numbers, and enter optional ", tags$strong("City Center Overrides"),
        " as ", tags$code("City = lat, lon"), " lines."
      ),
      tags$li(
        tags$strong("Review Outputs & Export CSVs: "),
        "Inspect ", tags$strong("New Batch Output"), ", ", tags$strong("Updated Master Book"),
        ", ", tags$strong("Initial Master Book"), ", and ", tags$strong("Normalized Street Registry"),
        ", and click the download buttons to save results."
      ),
      tags$li(
        tags$strong("Explore the Interactive Map & Visualization: "),
        "Open ", tags$strong("Interactive Map View"), " or ", tags$strong("Visualization"),
        ", filter by city, street, or address, switch base map tiles, and click corridor lines, anchor pins, or address markers for details."
      )
    ),
    hr(),
    h4("Coordinate & Parity Rules (Option A)"),
    tags$ul(
      tags$li(
        tags$strong("Coordinate Format: "),
        "Coordinates must be comma-separated decimal degrees (", tags$code("lat, lon"), "), e.g., ",
        tags$code("28.7045, 80.5665"), ". Missing or non-numeric pairs are flagged as ",
        tags$code("INVALID_OR_MISSING_COORDINATES"), "."
      ),
      tags$li(
        tags$strong("Direction-of-Travel Parity: "),
        "Along a corridor from Start to End, properties on the Left receive ", tags$strong("ODD"),
        " meter-based numbers and properties on the Right receive ", tags$strong("EVEN"), " numbers."
      ),
      tags$li(
        tags$strong("Directional Suffixes & Proximity Anchors: "),
        "Trailing ", tags$code("N"), ", ", tags$code("S"), ", ", tags$code("E"), ", or ", tags$code("W"),
        " street suffixes are preserved for divided corridors; proximity or zero-length anchors compute distance and bearing from the reference point."
      ),
      tags$li(
        tags$strong("Collision Resolution: "),
        "Duplicate address keys across initial master and new batch records increment by ",
        tags$code("+2m"), " to preserve odd/even parity."
      )
    ),
    hr(),
    h4("Required CSV Column Names"),
    p("All uploaded files must be UTF-8 CSVs with header names trimmed automatically (leading/trailing spaces and ", tags$code("Unnamed"), " columns are ignored)."),
    h5("1. Street References Master CSV (default: Street_References_Master.csv)"),
    tags$table(
      class = "table table-sm table-bordered table-striped",
      tags$thead(tags$tr(tags$th("Column Name"), tags$th("Accepted Aliases"), tags$th("Required / Notes"))),
      tags$tbody(
        tags$tr(tags$td(tags$code("City")), tags$td(tags$em("None")), tags$td("Required; city or locality name")),
        tags$tr(tags$td(tags$code("StreetName")), tags$td(tags$code("Street Name")), tags$td("Required; street or corridor name (optional trailing N/S/E/W)")),
        tags$tr(tags$td(tags$code("ReferenceCoordinatesStart")), tags$td(tags$code("ReferenceCordinatesStart")), tags$td("Required; start/anchor point as 'lat, lon'")),
        tags$tr(tags$td(tags$code("ReferenceCoordinatesEnd")), tags$td(tags$code("ReferenceCordinatesEnd")), tags$td("Optional (defaults to Start if blank); end point as 'lat, lon'")),
        tags$tr(tags$td(tags$code("StreetID")), tags$td(tags$em("Auto-generated if omitted")), tags$td("Optional; falls back to ST001, ST002, ...")),
        tags$tr(tags$td(tags$code("Type")), tags$td(tags$em("Defaults to 'Permanent, Street'")), tags$td("Optional; e.g., 'Permanent, Street' or proximity anchor type")),
        tags$tr(tags$td(tags$code("StreetDirectionSuffix")), tags$td(tags$code("DirectionSuffix")), tags$td("Optional; explicit N, S, E, or W suffix")),
        tags$tr(tags$td(tags$code("ReferencePointStart")), tags$td(tags$em("None")), tags$td("Optional; label for start/reference landmark")),
        tags$tr(tags$td(tags$code("ReferencePointEnd")), tags$td(tags$em("None")), tags$td("Optional; label for end landmark")),
        tags$tr(tags$td(tags$code("CityCenterCoordinates")), tags$td(tags$code("CityCenter")), tags$td("Optional; 'lat, lon' override per street row"))
      )
    ),
    h5("2. Initial Master & New Batch Address CSVs (defaults: address_master.csv & New_address_Added.csv)"),
    tags$table(
      class = "table table-sm table-bordered table-striped",
      tags$thead(tags$tr(tags$th("Column Name"), tags$th("Accepted Aliases"), tags$th("Required / Notes"))),
      tags$tbody(
        tags$tr(tags$td(tags$code("City")), tags$td(tags$em("None")), tags$td("Required; city or locality name")),
        tags$tr(tags$td(tags$code("StreetName")), tags$td(tags$code("Street ot locality name")), tags$td("Required; target street or locality name")),
        tags$tr(tags$td(tags$code("PropertyCoordinates")), tags$td(tags$code("Property google point")), tags$td("Required (or NearestRoadCoordinates); 'lat, lon'")),
        tags$tr(tags$td(tags$code("NearestRoadCoordinates")), tags$td(tags$code("Nearest Road Point")), tags$td("Optional (falls back to PropertyCoordinates); 'lat, lon'")),
        tags$tr(tags$td(tags$code("AddressID")), tags$td(tags$em("Auto-generated in Master")), tags$td("Optional in Master (AD001...); auto-assigned AD### after Master for Batch")),
        tags$tr(tags$td(tags$code("Type")), tags$td(tags$em("Defaults to 'Permanent, Street'")), tags$td("Optional; include 'proximity' for proximity-based numbering")),
        tags$tr(tags$td(tags$code("UnitSuffix")), tags$td(tags$code("Unit"), ", ", tags$code("Floor")), tags$td("Optional; appended unit/floor suffix (e.g., '-A' or '-2F')"))
      )
    ),
    hr(),
    h4("Examples: Distance Calculations & Address Numbering"),
    p("All distances use spherical Haversine distance (Earth radius = 6,371,000 m) and local planar segment projection from Start to End coordinates."),
    tags$ul(
      tags$li(
        tags$strong("Along-Corridor Distance (DistFromStart_m): "),
        "Projects ", tags$code("NearestRoadCoordinates"), " onto the Start-to-End segment (clamped to ",
        tags$code("[0, segment_length]"), ") and rounds to 1 decimal place. For example, if the nearest road point projects ",
        tags$code("142.36 m"), " from Start toward End, ", tags$code("DistFromStart_m = 142.4"), "."
      ),
      tags$li(
        tags$strong("Off-Street Walk Distance (WalkOffset_m): "),
        "Computes ", tags$code("round(haversine_m(NearestRoadCoordinates, PropertyCoordinates))"),
        " (or ", tags$code("0"), " if only one coordinate is provided). For example, if the road point is at ",
        tags$code("27.7050, 85.3180"), " and the property is at ", tags$code("27.7051, 85.3181"),
        ", ", tags$code("WalkOffset_m = 15"), " m."
      ),
      tags$li(
        tags$strong("Left = ODD / Right = EVEN Numbering: "),
        "Rounds ", tags$code("DistFromStart_m"), " to a positive integer ", tags$code("n"),
        ". On the Left (", tags$code("L"), ") of Start -> End, even numbers bump to ", tags$code("n + 1"),
        " (e.g., ", tags$code("142.4 m"), " on Left becomes ", tags$code("143"), "). On the Right (",
        tags$code("R"), "), odd numbers bump to ", tags$code("n + 1"), " (e.g., ", tags$code("142.4 m"),
        " on Right becomes ", tags$code("142"), ")."
      ),
      tags$li(
        tags$strong("Walk & Unit Suffixes: "),
        "When not in proximity mode and ", tags$code("WalkOffset_m >= walk_thresh"),
        ", ", tags$code("-<WalkOffset_m><L|R>"), " is added (e.g., ", tags$code("143-15L"),
        "). With ", tags$code("UnitSuffix = B2"), ", it becomes ",
        tags$code("143-15L-B2 Main Rd, City (Start: ... -> End: ...)"), "."
      ),
      tags$li(
        tags$strong("Proximity Mode & +2m Collision Offset: "),
        "For proximity or zero-length anchors, distance and 8-direction bearing are measured from ",
        tags$code("ReferenceCoordinatesStart"), " to ", tags$code("PropertyCoordinates"),
        " (e.g., ", tags$code("85-NE-S Main Rd, City (Ref: Clock Tower)"), "). If an address key already exists, ",
        "the number increases by ", tags$code("+2m"), " (", tags$code("2, 4, 6, ..."),
        ") until unique while keeping parity intact."
      )
    )
  )
)

# ==============================================================================
# VISUALIZATION TAB CONTENT (Street Start/End, Property & Proximal Road Point)
# ==============================================================================
viz_tab <- nav_panel(
  "Visualization",
  br(),
  div(
    class = "px-2",
    fluidRow(
      column(
        4,
        selectInput("viz_city", "1. Select City / Locality:", choices = c("All"), selected = "All")
      ),
      column(
        4,
        selectInput("viz_street", "2. Select Street / Corridor:", choices = c("All"), selected = "All")
      ),
      column(
        4,
        selectInput(
          "viz_layer_mode",
          "3. Layers to Display:",
          choices = c(
            "All Points & Lines" = "all",
            "Street Start & End Only" = "street_only",
            "Property & Proximal Road Only" = "addr_only"
          ),
          selected = "all"
        )
      )
    ),
    fluidRow(
      column(
        6,
        selectInput("viz_address", "4. Highlight Specific Address (Optional):", choices = c("All in Selection"), selected = "All in Selection")
      ),
      column(
        6,
        selectInput(
          "viz_tiles",
          "5. Base Map Tiles:",
          choices = c(
            "OpenStreetMap (Default)" = "OSM",
            "CartoDB Positron (Light)" = "CartoDB.Positron",
            "Esri World Street Map" = "Esri.WorldStreetMap",
            "Esri Satellite Imagery" = "Esri.WorldImagery"
          ),
          selected = "OSM"
        )
      )
    ),
    p(
      tags$strong("Legend: "),
      tags$span(style = "color:#d35400; font-weight:bold;", "● Street Start"), " | ",
      tags$span(style = "color:#8e44ad; font-weight:bold;", "● Street End"), " | ",
      tags$span(style = "color:#2c3e50; font-weight:bold;", "— Street Segment"), " | ",
      tags$span(style = "color:#16a085; font-weight:bold;", "● Property Coordinate"), " | ",
      tags$span(style = "color:#c0392b; font-weight:bold;", "● Proximal Street Coordinate"), " | ",
      tags$span(style = "color:#e67e22; font-weight:bold;", "-- Walk / Proximity Link")
    ),
    leafletOutput("viz_map", height = "620px"),
    br(),
    h5("Selected Coordinates Summary"),
    DTOutput("tbl_viz_coords")
  )
)

# ==============================================================================
# SHINY UI & SERVER
# ==============================================================================
ui <- page_sidebar(
  title = "Universal Reference-Anchored Geo-Addressing Engine v 1.1 - R Shiny",
  theme = bs_theme(bootswatch = "flatly"),
  sidebar = sidebar(
    width = 330,
    h5("1. Input Data Source"),
    checkboxInput("use_sample", "Use bundled sample CSVs (if present in folder)", value = TRUE),
    fileInput("f_streets", "Street References Master (CSV)", accept = ".csv"),
    fileInput("f_master", "Address Master Book (CSV)", accept = ".csv"),
    fileInput("f_batch", "New Addresses Batch (CSV)", accept = ".csv"),
    hr(),
    h5("2. Option A Parameters"),
    sliderInput("walk_thresh", "Off-Street Walk Threshold (m)", min = 1, max = 25, value = 5),
    textAreaInput(
      "custom_centers",
      "City Center Overrides (City = lat, lon)",
      rows = 3,
      placeholder = "Dhangadhi = 28.7045, 80.5665
Kathmandu = 27.7050, 85.3180"
    ),
    hr(),
    helpText("Option A Rules: Left of Start->End = ODD; Right = EVEN; optional E/W/N/S carriageway suffix; +2m collision offset.")
  ),
  layout_columns(
    fill = FALSE,
    value_box(title = "Registered Corridors / Anchors", value = textOutput("vb_streets"), theme = "primary"),
    value_box(title = "Initial Master Addresses", value = textOutput("vb_master"), theme = "info"),
    value_box(title = "New Batch Processed", value = textOutput("vb_batch"), theme = "success"),
    value_box(title = "Total Updated Master Book", value = textOutput("vb_total"), theme = "dark")
  ),
  navset_card_tab(
    nav_panel(
      "New Batch Output",
      br(),
      downloadButton("dl_batch", "Download New Batch Output CSV", class = "btn-primary mb-2"),
      DTOutput("tbl_batch")
    ),
    nav_panel(
      "Updated Master Book",
      br(),
      downloadButton("dl_updated", "Download Updated Master Book CSV", class = "btn-success mb-2"),
      DTOutput("tbl_updated")
    ),
    nav_panel(
      "Initial Master Book",
      br(),
      downloadButton("dl_initial", "Download Initial Master Book CSV", class = "btn-secondary mb-2"),
      DTOutput("tbl_initial")
    ),
    nav_panel(
      "Normalized Street Registry",
      br(),
      downloadButton("dl_registry", "Download Normalized Street Registry CSV", class = "btn-info mb-2"),
      DTOutput("tbl_registry")
    ),
    nav_panel(
      "Interactive Map View",
      br(),
      fluidRow(
        column(6, selectInput("map_city", "Filter Map by City / Locality:", choices = "All", selected = "All")),
        column(6, selectInput(
          "map_tiles",
          "Base Map Tiles (No API Key Required):",
          choices = c(
            "OpenStreetMap (Default)" = "OSM",
            "CartoDB Positron (Light)" = "CartoDB.Positron",
            "Esri World Street Map" = "Esri.WorldStreetMap",
            "Esri Satellite Imagery" = "Esri.WorldImagery"
          ),
          selected = "OSM"
        ))
      ),
      leafletOutput("geo_map", height = "600px")
    ),
    viz_tab,
    instructions_tab
  )
)

server <- function(input, output, session) {
  parsed_centers <- reactive({
    res <- list()
    txt <- trimws(input$custom_centers)
    if (nzchar(txt)) {
      lines <- strsplit(txt, "\\r?\\n")[[1]]
      for (ln in lines) {
        if (grepl("=", ln, fixed = TRUE)) {
          kv <- strsplit(ln, "=", fixed = TRUE)[[1]]
          res[[trimws(kv[1])]] <- trimws(kv[2])
        }
      }
    }
    res
  })
  
  datasets <- reactive({
    s_path <- if (!is.null(input$f_streets)) input$f_streets$datapath else if (input$use_sample && file.exists("Street_References_Master.csv")) "Street_References_Master.csv" else NULL
    m_path <- if (!is.null(input$f_master)) input$f_master$datapath else if (input$use_sample && file.exists("address_master.csv")) "address_master.csv" else NULL
    b_path <- if (!is.null(input$f_batch)) input$f_batch$datapath else if (input$use_sample && file.exists("New_address_Added.csv")) "New_address_Added.csv" else NULL
    
    req(s_path, m_path, b_path)
    s_df <- read.csv(s_path, stringsAsFactors = FALSE, check.names = FALSE)
    m_df <- read.csv(m_path, stringsAsFactors = FALSE, check.names = FALSE)
    b_df <- read.csv(b_path, stringsAsFactors = FALSE, check.names = FALSE)
    
    assign_batch_addresses(s_df, m_df, b_df, walk_threshold_m = input$walk_thresh, custom_centers = parsed_centers())
  })
  
  observeEvent(datasets(), {
    d <- datasets()
    cities <- c("All", sort(unique(d$updated$City[nzchar(d$updated$City)])))
    updateSelectInput(session, "map_city", choices = cities, selected = "All")
    updateSelectInput(session, "viz_city", choices = cities, selected = "All")
    
    streets <- c("All", sort(unique(c(d$registry$StreetName, d$updated$StreetName))))
    streets <- streets[nzchar(streets)]
    updateSelectInput(session, "viz_street", choices = streets, selected = "All")
  })
  
  observeEvent(list(datasets(), input$viz_city), {
    d <- datasets()
    sub_df <- d$updated
    reg_df <- d$registry
    if (!is.null(input$viz_city) && input$viz_city != "All") {
      sub_df <- sub_df[sub_df$City == input$viz_city, , drop = FALSE]
      reg_df <- reg_df[reg_df$City == input$viz_city, , drop = FALSE]
    }
    streets <- c("All", sort(unique(c(reg_df$StreetName, sub_df$StreetName))))
    streets <- streets[nzchar(streets)]
    cur_st <- if (!is.null(input$viz_street) && input$viz_street %in% streets) input$viz_street else "All"
    updateSelectInput(session, "viz_street", choices = streets, selected = cur_st)
  })
  
  observeEvent(list(datasets(), input$viz_city, input$viz_street), {
    d <- datasets()
    sub_df <- d$updated
    if (!is.null(input$viz_city) && input$viz_city != "All") {
      sub_df <- sub_df[sub_df$City == input$viz_city, , drop = FALSE]
    }
    if (!is.null(input$viz_street) && input$viz_street != "All") {
      sub_df <- sub_df[sub_df$StreetName == input$viz_street, , drop = FALSE]
    }
    addr_choices <- c("All in Selection", paste0(sub_df$AddressID, " — ", sub_df$GeneratedAddress))
    updateSelectInput(session, "viz_address", choices = addr_choices, selected = "All in Selection")
  })
  
  output$vb_streets <- renderText({ nrow(datasets()$registry) })
  output$vb_master  <- renderText({ nrow(datasets()$master) })
  output$vb_batch   <- renderText({ nrow(datasets()$batch) })
  output$vb_total   <- renderText({ nrow(datasets()$updated) })
  
  drop_coords <- function(df) df[, !(names(df) %in% c("Lat", "Lon", "NrLat", "NrLon")), drop = FALSE]
  
  output$tbl_batch    <- renderDT({ datatable(drop_coords(datasets()$batch), options = list(scrollX = TRUE, pageLength = 15)) })
  output$tbl_updated  <- renderDT({ datatable(drop_coords(datasets()$updated), options = list(scrollX = TRUE, pageLength = 15)) })
  output$tbl_initial  <- renderDT({ datatable(drop_coords(datasets()$master), options = list(scrollX = TRUE, pageLength = 15)) })
  output$tbl_registry <- renderDT({ datatable(datasets()$registry, options = list(scrollX = TRUE, pageLength = 15)) })
  
  output$dl_batch <- downloadHandler(
    filename = function() "New_Addresses_Batch_Output_v1.1.csv",
    content = function(file) write.csv(drop_coords(datasets()$batch), file, row.names = FALSE)
  )
  output$dl_updated <- downloadHandler(
    filename = function() "Address_Master_Book_Updated_v1.1.csv",
    content = function(file) write.csv(drop_coords(datasets()$updated), file, row.names = FALSE)
  )
  output$dl_initial <- downloadHandler(
    filename = function() "Address_Master_Book_Initial_v1.1.csv",
    content = function(file) write.csv(drop_coords(datasets()$master), file, row.names = FALSE)
  )
  output$dl_registry <- downloadHandler(
    filename = function() "Street_Registry_OptionA_v1.1.csv",
    content = function(file) write.csv(datasets()$registry, file, row.names = FALSE)
  )
  
  viz_filtered <- reactive({
    d <- datasets()
    reg_list <- d$reg_list
    pts <- d$updated
    
    if (!is.null(input$viz_city) && input$viz_city != "All") {
      reg_list <- Filter(function(x) x$City == input$viz_city, reg_list)
      pts <- pts[pts$City == input$viz_city, , drop = FALSE]
    }
    if (!is.null(input$viz_street) && input$viz_street != "All") {
      reg_list <- Filter(function(x) x$StreetName == input$viz_street, reg_list)
      pts <- pts[pts$StreetName == input$viz_street, , drop = FALSE]
    }
    if (!is.null(input$viz_address) && input$viz_address != "All in Selection") {
      selected_id <- trimws(strsplit(input$viz_address, " — ", fixed = TRUE)[[1]][1])
      pts <- pts[pts$AddressID == selected_id, , drop = FALSE]
    }
    list(reg_list = reg_list, pts = pts)
  })
  
  output$viz_map <- renderLeaflet({
    vf <- viz_filtered()
    reg_list <- vf$reg_list
    pts <- vf$pts
    mode <- if (is.null(input$viz_layer_mode)) "all" else input$viz_layer_mode
    
    tile_src <- input$viz_tiles
    if (is.null(tile_src) || !nzchar(tile_src)) tile_src <- "OSM"
    
    m <- leaflet()
    if (tile_src == "OSM") {
      m <- m %>% addTiles(
        urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = "&copy; OpenStreetMap contributors"
      )
    } else if (tile_src == "CartoDB.Positron") {
      m <- m %>% addProviderTiles(providers$CartoDB.Positron)
    } else if (tile_src == "Esri.WorldStreetMap") {
      m <- m %>% addProviderTiles(providers$Esri.WorldStreetMap)
    } else if (tile_src == "Esri.WorldImagery") {
      m <- m %>% addProviderTiles(providers$Esri.WorldImagery)
    }
    
    if (mode %in% c("all", "street_only") && length(reg_list) > 0) {
      for (sr in reg_list) {
        if (sr$SegmentLength_m > 0 && !is.null(sr$end_pt)) {
          m <- m %>% addPolylines(
            lng = c(sr$start_pt[2], sr$end_pt[2]),
            lat = c(sr$start_pt[1], sr$end_pt[1]),
            color = "#2c3e50", weight = 4, opacity = 0.85,
            popup = paste0(
              "<b>Street:</b> ", sr$StreetName, " (", sr$StreetID, ")<br>",
              "<b>Start:</b> ", sr$ReferencePointStart, " (", sr$ReferenceCoordinatesStart, ")<br>",
              "<b>End:</b> ", sr$ReferencePointEnd, " (", sr$ReferenceCoordinatesEnd, ")<br>",
              "<b>Length:</b> ", sr$SegmentLength_m, " m"
            )
          )
          m <- m %>% addCircleMarkers(
            lng = sr$end_pt[2], lat = sr$end_pt[1],
            radius = 7, color = "#8e44ad", fillColor = "#8e44ad",
            fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
            popup = paste0(
              "<b>Street End Point</b><br>",
              "<b>Street:</b> ", sr$StreetName, "<br>",
              "<b>Landmark:</b> ", sr$ReferencePointEnd, "<br>",
              "<b>Coords:</b> ", sr$ReferenceCoordinatesEnd
            )
          )
        }
        m <- m %>% addCircleMarkers(
          lng = sr$start_pt[2], lat = sr$start_pt[1],
          radius = 7, color = "#d35400", fillColor = "#d35400",
          fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
          popup = paste0(
            "<b>Street Start Point</b><br>",
            "<b>Street:</b> ", sr$StreetName, "<br>",
            "<b>Landmark:</b> ", sr$ReferencePointStart, "<br>",
            "<b>Coords:</b> ", sr$ReferenceCoordinatesStart
          )
        )
      }
    }
    
    if (mode %in% c("all", "addr_only") && nrow(pts) > 0) {
      prop_pts <- pts[!is.na(pts$Lat) & !is.na(pts$Lon), , drop = FALSE]
      prox_pts <- pts[!is.na(pts$NrLat) & !is.na(pts$NrLon), , drop = FALSE]
      
      if (nrow(prop_pts) > 0) {
        m <- m %>% addCircleMarkers(
          data = prop_pts,
          lng = ~Lon, lat = ~Lat,
          radius = 6, color = "#16a085", fillColor = "#16a085",
          fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
          popup = ~paste0(
            "<b>Property Coordinate (", AddressID, ")</b><br>",
            "<b>Address:</b> ", GeneratedAddress, "<br>",
            "<b>Property Coords:</b> ", PropertyCoordinates, "<br>",
            "<b>Proximal Road Coords:</b> ", NearestRoadCoordinates, "<br>",
            "<b>Dist From Start:</b> ", DistFromStart_m, " m | <b>Walk:</b> ", WalkOffset_m, " m"
          )
        )
      }
      
      if (nrow(prox_pts) > 0) {
        m <- m %>% addCircleMarkers(
          data = prox_pts,
          lng = ~NrLon, lat = ~NrLat,
          radius = 6, color = "#c0392b", fillColor = "#c0392b",
          fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
          popup = ~paste0(
            "<b>Proximal Street Coordinate (", AddressID, ")</b><br>",
            "<b>Street:</b> ", StreetName, "<br>",
            "<b>Proximal Road Coords:</b> ", NearestRoadCoordinates, "<br>",
            "<b>Property Coords:</b> ", PropertyCoordinates, "<br>",
            "<b>Walk Offset:</b> ", WalkOffset_m, " m"
          )
        )
      }
      
      for (i in seq_len(nrow(pts))) {
        row_i <- pts[i, , drop = FALSE]
        if (!is.na(row_i$Lat) && !is.na(row_i$Lon) && !is.na(row_i$NrLat) && !is.na(row_i$NrLon)) {
          m <- m %>% addPolylines(
            lng = c(row_i$NrLon, row_i$Lon),
            lat = c(row_i$NrLat, row_i$Lat),
            color = "#e67e22", weight = 2, dashArray = "4,4", opacity = 0.85,
            popup = paste0(
              "<b>Proximal Road -> Property (", row_i$AddressID, ")</b><br>",
              "<b>Walk / Offset Distance:</b> ", row_i$WalkOffset_m, " m"
            )
          )
        }
      }
    }
    
    m
  })
  
  output$tbl_viz_coords <- renderDT({
    vf <- viz_filtered()
    summary_df <- vf$pts[, intersect(
      c(
        "AddressID", "City", "StreetName", "GeneratedAddress",
        "ReferencePointStart", "ReferencePointEnd",
        "PropertyCoordinates", "NearestRoadCoordinates",
        "DistFromStart_m", "WalkOffset_m", "SideParity"
      ),
      names(vf$pts)
    ), drop = FALSE]
    datatable(summary_df, options = list(scrollX = TRUE, pageLength = 10))
  })
  
  output$geo_map <- renderLeaflet({
    d <- datasets()
    pts <- d$updated[!is.na(d$updated$Lat) & !is.na(d$updated$Lon), , drop = FALSE]
    reg_list <- d$reg_list
    
    if (!is.null(input$map_city) && input$map_city != "All") {
      pts <- pts[pts$City == input$map_city, , drop = FALSE]
      reg_list <- Filter(function(x) x$City == input$map_city, reg_list)
    }
    
    tile_src <- input$map_tiles
    if (is.null(tile_src) || !nzchar(tile_src)) tile_src <- "OSM"
    
    m <- leaflet()
    if (tile_src == "OSM") {
      m <- m %>% addTiles(
        urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = "&copy; OpenStreetMap contributors"
      )
    } else if (tile_src == "CartoDB.Positron") {
      m <- m %>% addProviderTiles(providers$CartoDB.Positron)
    } else if (tile_src == "Esri.WorldStreetMap") {
      m <- m %>% addProviderTiles(providers$Esri.WorldStreetMap)
    } else if (tile_src == "Esri.WorldImagery") {
      m <- m %>% addProviderTiles(providers$Esri.WorldImagery)
    }
    
    for (sr in reg_list) {
      if (sr$SegmentLength_m > 0) {
        m <- m %>% addPolylines(
          lng = c(sr$start_pt[2], sr$end_pt[2]),
          lat = c(sr$start_pt[1], sr$end_pt[1]),
          color = "#2c3e50", weight = 4, opacity = 0.75,
          popup = paste0("<b>", sr$StreetName, "</b> (", sr$StreetID, ")<br>Start: ", sr$ReferencePointStart, "<br>End: ", sr$ReferencePointEnd)
        )
      }
      m <- m %>% addCircleMarkers(
        lng = sr$start_pt[2], lat = sr$start_pt[1],
        radius = 6, color = "#e67e22", fillOpacity = 0.9, stroke = FALSE,
        popup = paste0("<b>Anchor:</b> ", sr$ReferencePointStart, "<br>Street: ", sr$StreetName)
      )
    }
    
    if (nrow(pts) > 0) {
      pal <- colorFactor(c("#16a085", "#c0392b", "#2980b9"), domain = unique(pts$RegistryStatus))
      m <- m %>% addCircleMarkers(
        data = pts,
        lng = ~Lon, lat = ~Lat,
        radius = 6,
        color = ~pal(RegistryStatus),
        fillOpacity = 0.85,
        stroke = TRUE, weight = 1,
        popup = ~paste0(
          "<b>", AddressID, "</b> (", RegistryStatus, ")<br>",
          "<b>Address:</b> ", GeneratedAddress, "<br>",
          "<b>Parity / Mode:</b> ", SideParity, "<br>",
          "<b>Dist:</b> ", DistFromStart_m, " m | <b>Walk:</b> ", WalkOffset_m, " m"
        )
      )
    }
    m
  })
}

shinyApp(ui, server)