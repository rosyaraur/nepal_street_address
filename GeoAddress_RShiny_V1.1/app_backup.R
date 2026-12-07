# ==============================================================================
# Universal Reference-Anchored Geo-Addressing Engine v 1.3 (Full Merged App)
# ==============================================================================
# Features:
#   - Option A: Direction-of-Travel Parity per Carriageway (Left = ODD, Right = EVEN)
#   - Straight & Curved Multi-Vertex Street Polylines in Batch & Single Workout
#   - Two-way bridge: Load any Batch/Master row into Single Workout, or append
#     Single Workout addresses directly into the Updated Master Book
#   - Clickable Existing Master/Batch address points on Single Workout map:
#     displays full Master Database address popup & side-panel card on click
#   - Candidate Grid & Layers + Interactive Surveyor Assignment:
#     * Pre-generates Left = ODD, Right = EVEN candidate grid across Layers 1..5
#       (+1000/layer < 1 km; +10000/layer 1-10 km)
#     * Surveyor clicks house on map (auto-snaps to nearest AVAILABLE candidate
#       slot on same side) or clicks a candidate marker directly
#     * Optional Floor tier (100 = 1st floor .. 2000 = 20th floor), Unit,
#       Occupant/Business Name, and Survey Notes
#     * Marks candidate slots AVAILABLE vs ASSIGNED, supports multi-floor/unit
#       sharing on the same building, and appends directly to Updated Master Book
#   - Client-side Blob CSV downloads for Shinylive / webR compatibility
#
# Required R packages (all Shinylive/webR compatible):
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

parse_polyline <- function(val) {
  if (is.null(val) || is.na(val)) return(list())
  s <- trimws(as.character(val))
  if (!nzchar(s) || tolower(s) %in% c("nan", "na")) return(list())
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

meters_per_deg <- function(lat_deg) {
  lat0 <- lat_deg * pi / 180.0
  list(
    lat = 111132.92 - 559.82 * cos(2.0 * lat0),
    lon = 111412.84 * cos(lat0)
  )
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

format_candidate_with_floor_unit <- function(base_num, floor_code, unit_code, street_name, city_name) {
  fl <- trimws(as.character(floor_code))
  un <- trimws(as.character(unit_code))
  token <- as.character(base_num)
  if (nzchar(fl) && fl != "0") {
    token <- paste0(token, "-", fl)
  }
  if (nzchar(un)) {
    token <- paste0(token, "-", un)
  }
  sprintf("%s %s, %s", token, trimws(street_name), trimws(city_name))
}

generate_candidate_grid <- function(s_pt, e_pt, bends = list(),
                                    gap_m = 12,
                                    max_layers = 5,
                                    base_setback_m = 12,
                                    layer_depth_m = 10,
                                    street_name = "Street",
                                    city_name = "City") {
  if (is.null(s_pt) || is.null(e_pt)) {
    return(list(valid = FALSE, df = data.frame(), total_len_m = 0, tier_step = 1000))
  }
  poly_pts <- c(list(s_pt), bends, list(e_pt))
  n_seg <- length(poly_pts) - 1L
  seg_lens <- vapply(seq_len(n_seg), function(i) haversine_m(poly_pts[[i]], poly_pts[[i + 1L]]), numeric(1))
  total_len_m <- sum(seg_lens)
  if (total_len_m <= 0) {
    return(list(valid = FALSE, df = data.frame(), total_len_m = 0, tier_step = 1000))
  }
  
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
      for (lyr in seq_len(max_layers)) {
        cand_num <- lyr * tier_step + parity_num
        lat_offset_m <- as.numeric(base_setback_m) + (lyr - 1L) * as.numeric(layer_depth_m)
        pt_cand <- offset_lateral_pt(sp$pt, sp$tx, sp$ty, sp$mpd, lat_offset_m, sd)
        full_addr <- sprintf("%d %s, %s", cand_num, trimws(street_name), trimws(city_name))
        
        rows[[idx]] <- data.frame(
          CandidateID = sprintf("C%04d", idx),
          Status = "AVAILABLE",
          City = trimws(city_name),
          StreetName = trimws(street_name),
          Layer = lyr,
          TierBase = lyr * tier_step,
          TierStep_m = tier_step,
          Side = sd,
          SideParity = side_label,
          DistFromStart_m = round(d, 1),
          LateralOffset_m = round(lat_offset_m, 1),
          BaseParityNum = parity_num,
          CandidateNumber = cand_num,
          CandidateAddress = full_addr,
          Lat = round(pt_cand[1], 8),
          Lon = round(pt_cand[2], 8),
          Coordinates = sprintf("%.8f, %.8f", pt_cand[1], pt_cand[2]),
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
  
  out_df <- bind_rows(rows)
  list(
    valid = TRUE,
    df = out_df,
    poly_pts = poly_pts,
    total_len_m = round(total_len_m, 1),
    tier_step = tier_step
  )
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
    bends_str <- get_col_val(r, c("RoadVertices", "CurveVertices", "IntermediateVertices"))
    bends <- parse_polyline(bends_str)
    
    s_pt <- parse_coord(s_str)
    e_pt <- if (nzchar(e_str)) parse_coord(e_str) else s_pt
    if (is.null(s_pt)) next
    
    poly_pts <- c(list(s_pt), bends, if (!is.null(e_pt)) list(e_pt) else list())
    
    city <- get_col_val(r, c("City"))
    c_key <- tolower(trimws(city))
    if (is.null(city_pts[[c_key]])) city_pts[[c_key]] <- list()
    for (pt in poly_pts) {
      city_pts[[c_key]][[length(city_pts[[c_key]]) + 1]] <- pt
    }
    
    raw_street <- get_col_val(r, c("StreetName", "Street Name"))
    explicit_suffix <- toupper(get_col_val(r, c("StreetDirectionSuffix", "DirectionSuffix")))
    sp <- split_street_and_suffix(raw_street)
    suffix <- if (explicit_suffix %in% c("N", "S", "E", "W")) explicit_suffix else sp$suffix
    formatted_street <- format_street_display(sp$base, suffix)
    
    arc_len <- if (length(poly_pts) >= 2L) {
      round(sum(vapply(seq_len(length(poly_pts) - 1L), function(k) {
        haversine_m(poly_pts[[k]], poly_pts[[k + 1L]])
      }, numeric(1))), 1)
    } else {
      0.0
    }
    
    travel_dir <- if (arc_len > 0 && !is.null(e_pt)) {
      cardinal_8(initial_bearing_deg(s_pt, e_pt))
    } else {
      "CENTER"
    }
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
      RoadVertices = bends_str,
      SegmentLength_m = arc_len,
      TravelDirection = travel_dir,
      start_pt = s_pt,
      end_pt = e_pt,
      bends = bends,
      poly_pts = poly_pts,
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
    if (sr$SegmentLength_m > 0 && length(sr$poly_pts) >= 2L) {
      proj <- project_onto_polyline(nr_pt, sr$poly_pts)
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
    project_onto_polyline(p_pt, best_sr$poly_pts)$side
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
      RoadVertices = x$RoadVertices,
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
# SINGLE ADDRESS INTERACTIVE WORKOUT TAB (WITH BATCH BRIDGE & MASTER CLICK)
# ==============================================================================
single_workout_tab <- nav_panel(
  "Single Address Workout",
  br(),
  div(
    class = "px-2",
    div(
      class = "bg-light p-2 rounded border mb-3 d-flex align-items-end gap-2 flex-wrap",
      div(
        style = "min-width: 340px; flex-grow: 1;",
        selectInput(
          "bridge_row_select",
          strong("Bridge — Load Record from Updated Master / Batch into Workout:"),
          choices = c("Ramshah Path Demo (Default)" = "__DEMO__"),
          selected = "__DEMO__",
          width = "100%"
        )
      ),
      actionButton(
        "btn_load_bridge_row",
        "Load Selected Row into Workout",
        class = "btn-outline-dark btn-sm mb-2"
      ),
      actionButton(
        "sw_btn_zoom_active",
        "Zoom to Active Pins",
        class = "btn-outline-primary btn-sm mb-2"
      )
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span(strong("Interactive Map Workout"), " — Click teal markers to view Master address; click map to place active pin"),
          div(
            style = "min-width: 210px;",
            selectInput(
              "sw_map_tiles",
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
            class = "bg-light p-2 rounded mb-2 border d-flex justify-content-between align-items-center flex-wrap gap-2",
            radioButtons(
              "sw_active_pin",
              label = strong("Map Click Mode:"),
              choices = c(
                "🟣 Street Start" = "start",
                "🟡 Street Bend (Append)" = "bend",
                "🟢 Street End" = "end",
                "🔴 Property Location" = "prop",
                "🔵 Street Location" = "street"
              ),
              selected = "prop",
              inline = TRUE
            ),
            checkboxInput(
              "sw_show_existing",
              strong("Show Existing Addresses & Streets (Teal)"),
              value = TRUE
            )
          ),
          leafletOutput("sw_map", height = "580px")
        )
      ),
      card(
        card_header(strong("Reference & Address Parameters")),
        card_body(
          style = "overflow-y: auto;",
          h6(class = "text-uppercase text-muted fw-bold mb-2", "Reference Corridor (Straight or Curved)"),
          div(
            class = "d-flex align-items-center gap-2 mb-2",
            span(style = "color:#7b1fa2; font-size: 1.3rem;", "●"),
            div(
              class = "flex-grow-1",
              textInput("sw_coord_start", "Street Start (lat, lon)", value = "27.70784098983305, 85.32153933665951", width = "100%")
            )
          ),
          div(
            class = "d-flex align-items-start gap-2 mb-2",
            span(style = "color:#f9a825; font-size: 1.3rem; margin-top: 24px;", "●"),
            div(
              class = "flex-grow-1",
              textAreaInput(
                "sw_coord_bends",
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
              textInput("sw_coord_end", "Street End (lat, lon)", value = "27.709666308304914, 85.32207756232401", width = "100%")
            )
          ),
          div(
            class = "mb-3",
            actionButton("sw_btn_clear_bends", "Clear Bend Vertices", class = "btn-outline-warning btn-sm")
          ),
          hr(class = "my-2"),
          h6(class = "text-uppercase text-muted fw-bold mb-2", "Target Property & Proximal Street"),
          div(
            class = "d-flex align-items-center gap-2 mb-2",
            span(style = "color:#e53935; font-size: 1.3rem;", "◉"),
            div(
              class = "flex-grow-1",
              textInput("sw_coord_prop", "Property Location (lat, lon)", value = "27.709181526036744, 85.32184690049654", width = "100%")
            )
          ),
          div(
            class = "d-flex align-items-center gap-2 mb-2",
            span(style = "color:#1e88e5; font-size: 1.3rem;", "◉"),
            div(
              class = "flex-grow-1",
              textInput("sw_coord_street", "Street Location / Proximal Road Point (lat, lon)", value = "27.709081957767413, 85.32200955806319", width = "100%")
            )
          ),
          div(
            class = "d-flex gap-2 mb-3 flex-wrap",
            actionButton("sw_btn_snap_street", "Auto-Snap Street Location to Corridor", class = "btn-outline-primary btn-sm"),
            actionButton("sw_btn_reset_demo", "Reset Ramshah Path Demo", class = "btn-outline-secondary btn-sm")
          ),
          hr(class = "my-2"),
          fluidRow(
            column(
              7,
              radioButtons(
                "sw_side_override",
                strong("Side Toggle (Left = ODD, Right = EVEN)"),
                choices = c("Auto (From Geometry)" = "AUTO", "Left (ODD)" = "L", "Right (EVEN)" = "R"),
                selected = "AUTO",
                inline = TRUE
              )
            ),
            column(
              5,
              numericInput("sw_walk_thresh", "Walk Suffix Min (m)", value = 5, min = 0, max = 100)
            )
          ),
          fluidRow(
            column(6, textInput("sw_street_name", "Street Name", value = "Ramshah Path", width = "100%")),
            column(3, textInput("sw_city_name", "City", value = "Kathmandu", width = "100%")),
            column(3, textInput("sw_unit_suffix", "Unit (Opt.)", value = "", placeholder = "e.g. 2F", width = "100%"))
          ),
          hr(class = "my-2"),
          div(
            class = "p-3 rounded border bg-light",
            div(class = "text-uppercase text-muted small fw-bold mb-1", "Suggested Address"),
            h4(class = "text-primary fw-bold mb-2", textOutput("sw_suggested_addr")),
            uiOutput("sw_calc_breakdown"),
            br(),
            actionButton(
              "btn_append_to_master",
              "Append to Updated Master Book",
              class = "btn-success btn-sm"
            ),
            span(class = "ms-2 small text-muted", textOutput("sw_append_status", inline = TRUE))
          ),
          div(
            class = "p-3 rounded border bg-white mt-3",
            div(
              class = "d-flex justify-content-between align-items-center mb-1",
              span(class = "text-uppercase text-muted small fw-bold", "Master Database Address (Clicked Marker)"),
              div(
                class = "d-flex gap-1",
                actionButton("sw_btn_load_clicked_master", "Load into Workout", class = "btn-outline-primary btn-sm py-0 px-2"),
                actionButton("sw_btn_clear_clicked_master", "Clear", class = "btn-outline-secondary btn-sm py-0 px-2")
              )
            ),
            uiOutput("sw_clicked_master_card")
          )
        )
      )
    )
  )
)

# ==============================================================================
# CANDIDATE ADDRESS, MULTI-LAYER & INTERACTIVE SURVEYOR ASSIGNMENT TAB
# ==============================================================================
floor_choices <- c(
  "None (Base Building)" = "0",
  stats::setNames(
    as.character(seq(100, 2000, by = 100)),
    sprintf("Floor %d (%d)", 1:20, seq(100, 2000, by = 100))
  )
)

candidate_grid_tab <- nav_panel(
  "Candidate Grid & Surveyor",
  br(),
  div(
    class = "px-2",
    layout_columns(
      col_widths = c(4, 8),
      card(
        card_header(strong("1. Corridor Setup & 2. Surveyor Assignment")),
        card_body(
          style = "overflow-y: auto;",
          radioButtons(
            "cg_click_mode",
            strong("Map Click Mode:"),
            choices = c(
              "🏠 Surveyor House Pin" = "survey",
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
            tags$summary(class = "fw-bold small text-primary", "Corridor, Gap & Layer Grid Settings (Expand to Edit)"),
            br(),
            textInput("cg_start", "Street Start (lat, lon)", value = "27.70784098983305, 85.32153933665951", width = "100%"),
            textAreaInput(
              "cg_bends",
              "Intermediate Curve Vertices (Opt.)",
              value = "",
              rows = 2,
              width = "100%"
            ),
            textInput("cg_end", "Street End (lat, lon)", value = "27.709666308304914, 85.32207756232401", width = "100%"),
            div(
              class = "d-flex gap-2 mb-2 flex-wrap",
              actionButton("cg_btn_clear_bends", "Clear Bends", class = "btn-outline-warning btn-sm"),
              actionButton("cg_btn_1km_demo", "Demo ~1.5 km (10k Tier)", class = "btn-outline-secondary btn-sm")
            ),
            fluidRow(
              column(6, numericInput("cg_gap_m", "Building / Lot Gap (m)", value = 12, min = 2, max = 500, step = 1)),
              column(6, sliderInput("cg_layers", "Layers (1–5)", min = 1, max = 5, value = 5, step = 1))
            ),
            fluidRow(
              column(6, numericInput("cg_setback_m", "Layer 1 Setback (m)", value = 12, min = 0, max = 100, step = 1)),
              column(6, numericInput("cg_layer_depth_m", "Extra Depth / Layer (m)", value = 10, min = 1, max = 100, step = 1))
            ),
            fluidRow(
              column(7, textInput("cg_street", "Street Name", value = "Yogbir Singh Marg", width = "100%")),
              column(5, textInput("cg_city", "City", value = "Kathmandu", width = "100%"))
            )
          ),
          uiOutput("cg_summary_box"),
          hr(class = "my-2"),
          h6(class = "text-uppercase text-muted fw-bold mb-2", "Surveyor Interactive Assignment"),
          p(
            class = "small text-muted mb-2",
            "Click a house on the map in ", tags$strong("Surveyor House Pin"),
            " mode to auto-snap to the nearest AVAILABLE odd/even candidate slot, or click any candidate dot directly."
          ),
          textInput(
            "sv_house_coord",
            "House / Property Coordinate (lat, lon)",
            value = "",
            placeholder = "Click house on map or enter lat, lon",
            width = "100%"
          ),
          selectInput(
            "sv_candidate_id",
            "Matched / Selected Candidate Slot (Strict Left=ODD, Right=EVEN):",
            choices = c("Click map or choose slot..." = ""),
            width = "100%"
          ),
          checkboxInput(
            "sv_allow_multi_tenant",
            "Allow additional Floor/Unit on an already ASSIGNED building number",
            value = TRUE
          ),
          fluidRow(
            column(
              6,
              selectInput(
                "sv_floor_code",
                "Floor Tier (100s–2000s)",
                choices = floor_choices,
                selected = "0",
                width = "100%"
              )
            ),
            column(
              6,
              textInput(
                "sv_unit_code",
                "Unit / Shop # (Opt.)",
                value = "",
                placeholder = "e.g. A, 101, U2",
                width = "100%"
              )
            )
          ),
          textInput(
            "sv_occupant_name",
            "Business / Household Name (Opt.)",
            value = "",
            placeholder = "e.g. Himalayan Traders / S. Shrestha",
            width = "100%"
          ),
          textInput(
            "sv_notes",
            "Surveyor Notes (Opt.)",
            value = "",
            placeholder = "e.g. 4-story concrete building, blue gate",
            width = "100%"
          ),
          div(
            class = "p-2 rounded border bg-light mb-2",
            div(class = "text-uppercase text-muted small fw-bold", "Final Address to Assign"),
            div(class = "fw-bold text-primary fs-5", textOutput("sv_preview_addr")),
            uiOutput("sv_snap_info")
          ),
          div(
            class = "d-flex gap-2 flex-wrap mb-2",
            actionButton(
              "sv_btn_assign",
              "Assign & Save to Updated Master Book",
              class = "btn-primary flex-grow-1"
            ),
            actionButton(
              "sv_btn_reset_slot",
              "Release Slot",
              class = "btn-outline-danger btn-sm"
            )
          ),
          div(class = "small text-success fw-bold mb-2", textOutput("sv_assign_status")),
          hr(class = "my-2"),
          actionButton("btn_dl_candidate_grid", "Download Candidate Database CSV (with Status)", icon = icon("download"), class = "btn-success w-100")
        )
      ),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          span(strong("Candidate & Surveyor Map"), " — Colored = AVAILABLE | Gray = ASSIGNED | Red = House Pin"),
          div(
            class = "d-flex gap-2 align-items-center flex-wrap",
            selectInput(
              "cg_filter_status",
              label = NULL,
              choices = c("All Status" = "ALL", "Available Only" = "AVAILABLE", "Assigned Only" = "ASSIGNED"),
              selected = "ALL",
              width = "140px"
            ),
            selectInput(
              "cg_filter_layer",
              label = NULL,
              choices = c("All Layers", "Layer 1", "Layer 2", "Layer 3", "Layer 4", "Layer 5"),
              selected = "All Layers",
              width = "125px"
            ),
            selectInput(
              "cg_filter_side",
              label = NULL,
              choices = c("Both Sides" = "ALL", "Left (ODD)" = "L", "Right (EVEN)" = "R"),
              selected = "ALL",
              width = "135px"
            ),
            checkboxInput("cg_show_labels", "Labels", value = TRUE),
            selectInput(
              "cg_tiles",
              label = NULL,
              choices = c(
                "Esri Satellite" = "Esri.WorldImagery",
                "OpenStreetMap" = "OSM",
                "CartoDB Positron" = "CartoDB.Positron",
                "Esri Street" = "Esri.WorldStreetMap"
              ),
              selected = "Esri.WorldImagery",
              width = "145px"
            )
          )
        ),
        card_body(
          padding = "8px",
          leafletOutput("cg_map", height = "480px"),
          br(),
          h6("Candidate Address Database (Live Availability & Assigned Records)"),
          DTOutput("tbl_candidate_grid")
        )
      )
    )
  )
)

# ==============================================================================
# INSTRUCTIONS & SCHEMA TAB CONTENT
# ==============================================================================
instructions_tab <- nav_panel(
  "Instructions & Schema",
  br(),
  div(
    class = "px-2",
    h4("How to Use the Geo-Addressing Engine"),
    tags$ol(
      tags$li(
        tags$strong("Batch CSV Mode (Sidebar): "),
        "Keep ", tags$code("Use bundled sample CSVs"), " checked or upload ",
        tags$code("Street_References_Master.csv"), ", ", tags$code("address_master.csv"),
        ", and ", tags$code("New_address_Added.csv"), " to compute addresses across full datasets."
      ),
      tags$li(
        tags$strong("Single Address Workout + Master Click Inspection: "),
        "Use ", tags$strong("Single Address Workout"), " to click any teal marker on the map to view its Master Database address popup and details card, place active workout pins, or append newly verified addresses into the ",
        tags$strong("Updated Master Book"), "."
      ),
      tags$li(
        tags$strong("Candidate Grid & Interactive Surveyor Assignment: "),
        "Generate strict Left = ODD / Right = EVEN candidate numbers across Layers 1–5 (+1000/layer < 1 km; +10000/layer 1–10 km). In ",
        tags$strong("Surveyor House Pin"), " mode, click any building on the map to auto-snap to the nearest AVAILABLE slot on that side, optionally add Floor (",
        tags$code("100"), "–", tags$code("2000"), "), Unit, Occupant, and Notes, and save directly into the ",
        tags$strong("Updated Master Book"), "."
      ),
      tags$li(
        tags$strong("Curved Street Polylines: "),
        "Supply semicolon-separated ", tags$code("lat, lon"), " bend points in ",
        tags$code("RoadVertices"), " (CSV) or ", tags$code("Intermediate Curve Vertices"),
        " to measure arc-length distance and local Left/Right side parity along curves."
      ),
      tags$li(
        tags$strong("Export Results: "),
        "Download ", tags$code("New Batch Output"), ", ", tags$code("Updated Master Book"),
        ", ", tags$code("Initial Master Book"), ", ", tags$code("Normalized Street Registry"),
        ", or ", tags$code("Candidate Database CSV"), "."
      )
    ),
    hr(),
    h4("Optional Curve Vertex Column"),
    p(
      "In ", tags$code("Street_References_Master.csv"), ", add an optional ",
      tags$code("RoadVertices"), " column containing semicolon-separated ",
      tags$code("lat, lon"), " intermediate vertices between ",
      tags$code("ReferenceCoordinatesStart"), " and ", tags$code("ReferenceCoordinatesEnd"),
      ". If omitted or blank, straight start-to-end projection is used."
    )
  )
)

# ==============================================================================
# VISUALIZATION TAB CONTENT
# ==============================================================================
viz_tab <- nav_panel(
  "Visualization",
  br(),
  div(
    class = "px-2",
    fluidRow(
      column(4, selectInput("viz_city", "1. Select City / Locality:", choices = c("All"), selected = "All")),
      column(4, selectInput("viz_street", "2. Select Street / Corridor:", choices = c("All"), selected = "All")),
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
      column(6, selectInput("viz_address", "4. Highlight Specific Address (Optional):", choices = c("All in Selection"), selected = "All in Selection")),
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
      tags$span(style = "color:#2c3e50; font-weight:bold;", "— Street Corridor"), " | ",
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
# SHINY UI
# ==============================================================================
ui <- page_sidebar(
  title = "Universal Reference-Anchored Geo-Addressing Engine v 1.3 - R Shiny",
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
      placeholder = "Dhangadhi = 28.7045, 80.5665\nKathmandu = 27.7050, 85.3180"
    ),
    hr(),
    helpText("Option A Rules: Left of Start->End = ODD; Right = EVEN; curved polylines supported via RoadVertices; +2m collision offset.")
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
      actionButton("btn_dl_batch", "Download New Batch Output CSV", icon = icon("download"), class = "btn-primary mb-2"),
      DTOutput("tbl_batch")
    ),
    nav_panel(
      "Updated Master Book",
      br(),
      actionButton("btn_dl_updated", "Download Updated Master Book CSV", icon = icon("download"), class = "btn-success mb-2"),
      DTOutput("tbl_updated")
    ),
    nav_panel(
      "Initial Master Book",
      br(),
      actionButton("btn_dl_initial", "Download Initial Master Book CSV", icon = icon("download"), class = "btn-secondary mb-2"),
      DTOutput("tbl_initial")
    ),
    nav_panel(
      "Normalized Street Registry",
      br(),
      actionButton("btn_dl_registry", "Download Normalized Street Registry CSV", icon = icon("download"), class = "btn-info mb-2"),
      DTOutput("tbl_registry")
    ),
    single_workout_tab,
    candidate_grid_tab,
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

# ==============================================================================
# SHINY SERVER
# ==============================================================================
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
  
  base_datasets <- reactive({
    s_path <- if (!is.null(input$f_streets)) input$f_streets$datapath else if (input$use_sample && file.exists("Street_References_Master.csv")) "Street_References_Master.csv" else NULL
    m_path <- if (!is.null(input$f_master)) input$f_master$datapath else if (input$use_sample && file.exists("address_master.csv")) "address_master.csv" else NULL
    b_path <- if (!is.null(input$f_batch)) input$f_batch$datapath else if (input$use_sample && file.exists("New_address_Added.csv")) "New_address_Added.csv" else NULL
    
    req(s_path, m_path, b_path)
    s_df <- read.csv(s_path, stringsAsFactors = FALSE, check.names = FALSE)
    m_df <- read.csv(m_path, stringsAsFactors = FALSE, check.names = FALSE)
    b_df <- read.csv(b_path, stringsAsFactors = FALSE, check.names = FALSE)
    
    assign_batch_addresses(s_df, m_df, b_df, walk_threshold_m = input$walk_thresh, custom_centers = parsed_centers())
  })
  
  extra_master_rows <- reactiveVal(NULL)
  append_msg <- reactiveVal("")
  clicked_master_row <- reactiveVal(NULL)
  
  observeEvent(base_datasets(), {
    extra_master_rows(NULL)
    append_msg("")
    clicked_master_row(NULL)
  })
  
  active_datasets <- reactive({
    d <- base_datasets()
    extras <- extra_master_rows()
    if (!is.null(extras) && nrow(extras) > 0L) {
      d$updated <- bind_rows(d$updated, extras)
    }
    d
  })
  
  observeEvent(active_datasets(), {
    d <- active_datasets()
    cities <- c("All", sort(unique(d$updated$City[nzchar(d$updated$City)])))
    updateSelectInput(session, "map_city", choices = cities, selected = "All")
    updateSelectInput(session, "viz_city", choices = cities, selected = "All")
    
    streets <- c("All", sort(unique(c(d$registry$StreetName, d$updated$StreetName))))
    streets <- streets[nzchar(streets)]
    updateSelectInput(session, "viz_street", choices = streets, selected = "All")
    
    row_choices <- c("Ramshah Path Demo (Default)" = "__DEMO__")
    if (nrow(d$updated) > 0L) {
      labels <- paste0(d$updated$AddressID, " | ", d$updated$City, " | ", d$updated$GeneratedAddress)
      vals <- paste0("ROW_", seq_len(nrow(d$updated)))
      row_choices <- c(row_choices, stats::setNames(vals, labels))
    }
    cur_sel <- if (!is.null(input$bridge_row_select) && input$bridge_row_select %in% row_choices) input$bridge_row_select else "__DEMO__"
    updateSelectInput(session, "bridge_row_select", choices = row_choices, selected = cur_sel)
  })
  
  observeEvent(list(active_datasets(), input$viz_city), {
    d <- active_datasets()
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
  
  observeEvent(list(active_datasets(), input$viz_city, input$viz_street), {
    d <- active_datasets()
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
  
  output$vb_streets <- renderText({ nrow(active_datasets()$registry) })
  output$vb_master  <- renderText({ nrow(active_datasets()$master) })
  output$vb_batch   <- renderText({ nrow(active_datasets()$batch) })
  output$vb_total   <- renderText({ nrow(active_datasets()$updated) })
  
  drop_coords <- function(df) df[, !(names(df) %in% c("Lat", "Lon", "NrLat", "NrLon")), drop = FALSE]
  
  output$tbl_batch    <- renderDT({ datatable(drop_coords(active_datasets()$batch), options = list(scrollX = TRUE, pageLength = 15)) })
  output$tbl_updated  <- renderDT({ datatable(drop_coords(active_datasets()$updated), options = list(scrollX = TRUE, pageLength = 15)) })
  output$tbl_initial  <- renderDT({ datatable(drop_coords(active_datasets()$master), options = list(scrollX = TRUE, pageLength = 15)) })
  output$tbl_registry <- renderDT({ datatable(active_datasets()$registry, options = list(scrollX = TRUE, pageLength = 15)) })
  
  send_csv_blob <- function(df, fname) {
    req(!is.null(df), nrow(df) > 0L)
    tc <- textConnection("csv_lines", "w", local = TRUE)
    write.csv(df, tc, row.names = FALSE)
    close(tc)
    csv_str <- paste(csv_lines, collapse = "\n")
    session$sendCustomMessage("download_csv_blob", list(
      filename = fname,
      content = csv_str
    ))
  }
  
  observeEvent(input$btn_dl_batch, {
    send_csv_blob(drop_coords(active_datasets()$batch), "New_Addresses_Batch_Output_v1.3.csv")
  })
  observeEvent(input$btn_dl_updated, {
    send_csv_blob(drop_coords(active_datasets()$updated), "Address_Master_Book_Updated_v1.3.csv")
  })
  observeEvent(input$btn_dl_initial, {
    send_csv_blob(drop_coords(active_datasets()$master), "Address_Master_Book_Initial_v1.3.csv")
  })
  observeEvent(input$btn_dl_registry, {
    send_csv_blob(active_datasets()$registry, "Street_Registry_OptionA_v1.3.csv")
  })
  observeEvent(input$btn_dl_candidate_grid, {
    st_slug <- gsub("[^A-Za-z0-9_-]+", "_", trimws(input$cg_street))
    if (!nzchar(st_slug)) st_slug <- "street"
    send_csv_blob(cg_store(), sprintf("Candidate_Database_%s.csv", st_slug))
  })
  
  # --- Helper to Load a Master Row into Single Workout Inputs ---
  load_master_record_into_workout <- function(row_df, d) {
    reg_match <- NULL
    if ("StreetID" %in% names(row_df) && nzchar(row_df$StreetID[1])) {
      hits <- Filter(function(x) identical(x$StreetID, row_df$StreetID[1]), d$reg_list)
      if (length(hits) > 0L) reg_match <- hits[[1]]
    }
    if (!is.null(reg_match)) {
      updateTextInput(session, "sw_coord_start", value = reg_match$ReferenceCoordinatesStart)
      updateTextAreaInput(session, "sw_coord_bends", value = reg_match$RoadVertices)
      updateTextInput(session, "sw_coord_end", value = reg_match$ReferenceCoordinatesEnd)
    }
    if ("PropertyCoordinates" %in% names(row_df) && nzchar(row_df$PropertyCoordinates[1])) {
      updateTextInput(session, "sw_coord_prop", value = row_df$PropertyCoordinates[1])
    }
    if ("NearestRoadCoordinates" %in% names(row_df) && nzchar(row_df$NearestRoadCoordinates[1])) {
      updateTextInput(session, "sw_coord_street", value = row_df$NearestRoadCoordinates[1])
    }
    if ("StreetName" %in% names(row_df) && nzchar(row_df$StreetName[1])) {
      updateTextInput(session, "sw_street_name", value = row_df$StreetName[1])
    }
    if ("City" %in% names(row_df) && nzchar(row_df$City[1])) {
      updateTextInput(session, "sw_city_name", value = row_df$City[1])
    }
  }
  
  # --- Single Address Workout Bridge & Map Logic ---
  zoom_to_sw_pins <- function(st) {
    pts <- Filter(Negate(is.null), c(list(st$s_pt, st$e_pt, st$p_pt, st$st_pt), st$bends))
    if (length(pts) == 0L) return()
    lats <- vapply(pts, function(x) x[1], numeric(1))
    lons <- vapply(pts, function(x) x[2], numeric(1))
    if (length(pts) == 1L || (diff(range(lats)) < 1e-6 && diff(range(lons)) < 1e-6)) {
      leafletProxy("sw_map") %>% setView(lng = lons[1], lat = lats[1], zoom = 18)
    } else {
      leafletProxy("sw_map") %>% fitBounds(
        lng1 = min(lons), lat1 = min(lats),
        lng2 = max(lons), lat2 = max(lats),
        options = list(padding = c(40, 40))
      )
    }
  }
  
  observeEvent(input$sw_btn_zoom_active, {
    zoom_to_sw_pins(sw_state())
  })
  
  observeEvent(input$btn_load_bridge_row, {
    sel <- input$bridge_row_select
    if (is.null(sel) || identical(sel, "__DEMO__")) {
      updateTextInput(session, "sw_coord_start", value = "27.70784098983305, 85.32153933665951")
      updateTextAreaInput(session, "sw_coord_bends", value = "")
      updateTextInput(session, "sw_coord_end", value = "27.709666308304914, 85.32207756232401")
      updateTextInput(session, "sw_coord_prop", value = "27.709181526036744, 85.32184690049654")
      updateTextInput(session, "sw_coord_street", value = "27.709081957767413, 85.32200955806319")
      updateTextInput(session, "sw_street_name", value = "Ramshah Path")
      updateTextInput(session, "sw_city_name", value = "Kathmandu")
    } else {
      idx <- suppressWarnings(as.integer(sub("^ROW_", "", sel)))
      d <- active_datasets()
      req(!is.na(idx), idx >= 1L, idx <= nrow(d$updated))
      load_master_record_into_workout(d$updated[idx, , drop = FALSE], d)
    }
    session$onFlushed(function() {
      zoom_to_sw_pins(isolate(sw_state()))
    }, once = TRUE)
  })
  
  observeEvent(input$sw_map_marker_click, {
    clk <- input$sw_map_marker_click
    req(!is.null(clk$id), startsWith(clk$id, "master_pt_"))
    idx <- suppressWarnings(as.integer(sub("^master_pt_", "", clk$id)))
    d <- active_datasets()
    pts <- d$updated[!is.na(d$updated$Lat) & !is.na(d$updated$Lon), , drop = FALSE]
    req(!is.na(idx), idx >= 1L, idx <= nrow(pts))
    clicked_master_row(pts[idx, , drop = FALSE])
  })
  
  observeEvent(input$sw_btn_clear_clicked_master, {
    clicked_master_row(NULL)
  })
  
  observeEvent(input$sw_btn_load_clicked_master, {
    r <- clicked_master_row()
    req(!is.null(r), nrow(r) > 0L)
    d <- active_datasets()
    load_master_record_into_workout(r, d)
    session$onFlushed(function() {
      zoom_to_sw_pins(isolate(sw_state()))
    }, once = TRUE)
  })
  
  output$sw_clicked_master_card <- renderUI({
    r <- clicked_master_row()
    if (is.null(r) || nrow(r) == 0L) {
      return(tags$div(
        class = "small text-muted",
        "Click any teal existing address marker on the map to display its Master Database address."
      ))
    }
    tags$div(
      class = "small",
      tags$div(class = "fw-bold text-success fs-6 mb-1", r$GeneratedAddress[1]),
      tags$div(
        tags$strong("Address ID: "), r$AddressID[1], " | ",
        tags$strong("Status: "), r$RegistryStatus[1]
      ),
      tags$div(
        tags$strong("City / Street: "), r$City[1], " — ", r$StreetName[1]
      ),
      tags$div(
        tags$strong("Parity: "), r$SideParity[1], " | ",
        tags$strong("Dist: "), r$DistFromStart_m[1], " m | ",
        tags$strong("Walk: "), r$WalkOffset_m[1], " m"
      ),
      tags$div(
        class = "text-muted mt-1",
        tags$strong("Property Coords: "), r$PropertyCoordinates[1]
      )
    )
  })
  
  observeEvent(input$sw_map_click, {
    clk <- input$sw_map_click
    req(clk$lat, clk$lng)
    new_str <- sprintf("%.14f, %.14f", clk$lat, clk$lng)
    target <- input$sw_active_pin
    if (identical(target, "start")) {
      updateTextInput(session, "sw_coord_start", value = new_str)
    } else if (identical(target, "bend")) {
      existing <- trimws(input$sw_coord_bends)
      updated <- if (nzchar(existing)) paste0(existing, ";\n", new_str) else new_str
      updateTextAreaInput(session, "sw_coord_bends", value = updated)
    } else if (identical(target, "end")) {
      updateTextInput(session, "sw_coord_end", value = new_str)
    } else if (identical(target, "prop")) {
      updateTextInput(session, "sw_coord_prop", value = new_str)
    } else if (identical(target, "street")) {
      updateTextInput(session, "sw_coord_street", value = new_str)
    }
  })
  
  observeEvent(input$sw_btn_clear_bends, {
    updateTextAreaInput(session, "sw_coord_bends", value = "")
  })
  
  observeEvent(input$sw_btn_snap_street, {
    s_pt <- parse_coord(input$sw_coord_start)
    e_pt <- parse_coord(input$sw_coord_end)
    p_pt <- parse_coord(input$sw_coord_prop)
    req(s_pt, e_pt, p_pt)
    bends <- parse_polyline(input$sw_coord_bends)
    proj <- project_onto_polyline(p_pt, c(list(s_pt), bends, list(e_pt)))
    if (!is.null(proj$proj_pt)) {
      updateTextInput(session, "sw_coord_street", value = fmt_coord(proj$proj_pt))
    }
  })
  
  observeEvent(input$sw_btn_reset_demo, {
    updateTextInput(session, "sw_coord_start", value = "27.70784098983305, 85.32153933665951")
    updateTextAreaInput(session, "sw_coord_bends", value = "")
    updateTextInput(session, "sw_coord_end", value = "27.709666308304914, 85.32207756232401")
    updateTextInput(session, "sw_coord_prop", value = "27.709181526036744, 85.32184690049654")
    updateTextInput(session, "sw_coord_street", value = "27.709081957767413, 85.32200955806319")
    updateRadioButtons(session, "sw_side_override", selected = "AUTO")
    updateTextInput(session, "sw_street_name", value = "Ramshah Path")
    updateTextInput(session, "sw_city_name", value = "Kathmandu")
    updateTextInput(session, "sw_unit_suffix", value = "")
  })
  
  sw_state <- reactive({
    s_pt <- parse_coord(input$sw_coord_start)
    e_pt <- parse_coord(input$sw_coord_end)
    bends <- parse_polyline(input$sw_coord_bends)
    p_pt <- parse_coord(input$sw_coord_prop)
    st_pt <- parse_coord(input$sw_coord_street)
    
    anchor_road <- if (!is.null(st_pt)) st_pt else p_pt
    target_prop <- if (!is.null(p_pt)) p_pt else st_pt
    
    if (is.null(s_pt) || is.null(e_pt) || is.null(anchor_road)) {
      return(list(valid = FALSE, s_pt = s_pt, e_pt = e_pt, bends = bends, p_pt = p_pt, st_pt = st_pt))
    }
    
    corridor_pts <- c(list(s_pt), bends, list(e_pt))
    proj_road <- project_onto_polyline(anchor_road, corridor_pts)
    along_m <- proj_road$along_m
    seg_len <- proj_road$seg_len
    
    auto_side <- if (!is.null(target_prop)) project_onto_polyline(target_prop, corridor_pts)$side else proj_road$side
    eff_side <- if (input$sw_side_override %in% c("L", "R")) input$sw_side_override else auto_side
    
    walk_m <- if (!is.null(st_pt) && !is.null(p_pt)) as.integer(round(haversine_m(st_pt, p_pt))) else 0L
    road_num <- apply_parity(along_m, eff_side)
    thresh <- ifelse(is.na(input$sw_walk_thresh), 5L, as.integer(input$sw_walk_thresh))
    walk_part <- if (walk_m >= thresh && walk_m > 0L) sprintf("-%d%s", walk_m, eff_side) else ""
    unit_clean <- trimws(input$sw_unit_suffix)
    unit_part <- if (nzchar(unit_clean)) sprintf("-%s", unit_clean) else ""
    
    street_clean <- trimws(input$sw_street_name)
    city_clean <- trimws(input$sw_city_name)
    num_token <- sprintf("%d%s%s", road_num, walk_part, unit_part)
    full_addr <- trimws(sprintf("%s %s, %s", num_token, street_clean, city_clean))
    
    list(
      valid = TRUE,
      s_pt = s_pt, e_pt = e_pt, bends = bends, corridor_pts = corridor_pts,
      p_pt = p_pt, st_pt = st_pt,
      seg_len = round(seg_len, 1), along_m = round(along_m, 1),
      walk_m = walk_m, auto_side = auto_side, eff_side = eff_side,
      road_num = road_num, seg_idx = proj_road$seg_idx, n_segs = length(corridor_pts) - 1L,
      street_clean = street_clean, city_clean = city_clean, full_addr = full_addr
    )
  })
  
  observeEvent(input$btn_append_to_master, {
    st <- sw_state()
    req(st$valid)
    cur_total <- nrow(active_datasets()$updated)
    new_id <- sprintf("AD%03d", cur_total + 1L)
    coord_use <- if (!is.null(st$p_pt)) st$p_pt else st$st_pt
    
    new_rec <- data.frame(
      AddressID = new_id,
      City = st$city_clean,
      Type = "Permanent, Street (Interactive)",
      StreetID = "SW001",
      StreetName = st$street_clean,
      StreetDirectionSuffix = "",
      RefDirFromCityCenter = "",
      ReferencePointStart = "Start",
      ReferencePointEnd = "End",
      PropertyCoordinates = fmt_coord(st$p_pt),
      NearestRoadCoordinates = fmt_coord(st$st_pt),
      DistFromStart_m = st$along_m,
      WalkOffset_m = st$walk_m,
      SideParity = if (st$eff_side == "L") "Left (ODD)" else "Right (EVEN)",
      MeterOffsetApplied_m = 0L,
      GeneratedAddress = st$full_addr,
      RegistryStatus = "INTERACTIVE_ADDED",
      Lat = if (!is.null(coord_use)) coord_use[1] else NA_real_,
      Lon = if (!is.null(coord_use)) coord_use[2] else NA_real_,
      NrLat = if (!is.null(st$st_pt)) st$st_pt[1] else NA_real_,
      NrLon = if (!is.null(st$st_pt)) st$st_pt[2] else NA_real_,
      stringsAsFactors = FALSE
    )
    
    prev <- extra_master_rows()
    extra_master_rows(if (is.null(prev)) new_rec else bind_rows(prev, new_rec))
    append_msg(paste0("Added ", new_id, " (", st$full_addr, ") to Updated Master Book."))
  })
  
  output$sw_append_status <- renderText({ append_msg() })
  
  output$sw_suggested_addr <- renderText({
    st <- sw_state()
    if (!st$valid) return("Enter valid Start, End, and Property/Street coordinates")
    st$full_addr
  })
  
  output$sw_calc_breakdown <- renderUI({
    st <- sw_state()
    if (!st$valid) return(NULL)
    side_text <- if (st$eff_side == "L") "Left (ODD)" else "Right (EVEN)"
    auto_note <- if (input$sw_side_override == "AUTO") "Auto-detected" else "Manual override"
    geom_note <- if (length(st$bends) > 0L) sprintf("Curved (%d bends, seg %d/%d)", length(st$bends), st$seg_idx, st$n_segs) else "Straight (0 bends)"
    tags$div(
      class = "small text-secondary",
      tags$div(
        strong("Corridor Arc Length: "), paste0(st$seg_len, " m"), paste0(" [", geom_note, "] | "),
        strong("Along-Curve Distance: "), paste0(st$along_m, " m"), " -> ",
        strong("Base Number: "), st$road_num
      ),
      tags$div(
        strong("Active Side: "), side_text, paste0(" (", auto_note, ") | "),
        strong("Walk Offset (Blue -> Red): "), paste0(st$walk_m, " m")
      )
    )
  })
  
  output$sw_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      setView(lng = 85.32185, lat = 27.70885, zoom = 18)
  })
  
  observeEvent(input$sw_map_tiles, {
    proxy <- leafletProxy("sw_map") %>% clearTiles()
    if (input$sw_map_tiles == "OSM") {
      proxy %>% addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png", attribution = "&copy; OpenStreetMap contributors")
    } else if (input$sw_map_tiles == "CartoDB.Positron") {
      proxy %>% addProviderTiles(providers$CartoDB.Positron)
    } else if (input$sw_map_tiles == "Esri.WorldStreetMap") {
      proxy %>% addProviderTiles(providers$Esri.WorldStreetMap)
    } else {
      proxy %>% addProviderTiles(providers$Esri.WorldImagery)
    }
  })
  
  observe({
    proxy <- leafletProxy("sw_map") %>% clearGroup("existing_context")
    if (!isTRUE(input$sw_show_existing)) return()
    
    d <- tryCatch(active_datasets(), error = function(e) NULL)
    if (is.null(d)) return()
    
    if (length(d$reg_list) > 0L) {
      for (sr in d$reg_list) {
        if (sr$SegmentLength_m > 0 && length(sr$poly_pts) >= 2L) {
          proxy <- proxy %>% addPolylines(
            lng = vapply(sr$poly_pts, function(x) x[2], numeric(1)),
            lat = vapply(sr$poly_pts, function(x) x[1], numeric(1)),
            group = "existing_context",
            color = "#00acc1",
            weight = 2.5,
            dashArray = "4,4",
            opacity = 0.65,
            options = pathOptions(interactive = FALSE)
          )
        }
      }
    }
    
    pts <- d$updated[!is.na(d$updated$Lat) & !is.na(d$updated$Lon), , drop = FALSE]
    if (nrow(pts) > 0L) {
      pts$.row_idx <- seq_len(nrow(pts))
      proxy <- proxy %>% addCircleMarkers(
        data = pts,
        layerId = ~paste0("master_pt_", .row_idx),
        lng = ~Lon,
        lat = ~Lat,
        group = "existing_context",
        radius = 7,
        color = "#ffffff",
        weight = 1.5,
        fillColor = "#00bfa5",
        fillOpacity = 0.9,
        options = pathOptions(interactive = TRUE),
        popup = ~paste0(
          "<b>Master Record: ", AddressID, "</b> (", RegistryStatus, ")<br>",
          "<b>Address:</b> ", GeneratedAddress, "<br>",
          "<b>Parity:</b> ", SideParity, "<br>",
          "<b>Dist:</b> ", DistFromStart_m, " m | <b>Walk:</b> ", WalkOffset_m, " m"
        ),
        label = ~paste0(AddressID, ": ", GeneratedAddress),
        labelOptions = labelOptions(
          noHide = FALSE,
          direction = "top",
          textsize = "11px"
        )
      )
    }
  })
  
  observe({
    st <- sw_state()
    proxy <- leafletProxy("sw_map") %>% clearGroup("active_workout")
    
    if (!is.null(st$s_pt) && !is.null(st$e_pt)) {
      line_pts <- c(list(st$s_pt), st$bends, list(st$e_pt))
      proxy <- proxy %>% addPolylines(
        lng = vapply(line_pts, function(x) x[2], numeric(1)),
        lat = vapply(line_pts, function(x) x[1], numeric(1)),
        group = "active_workout",
        color = "#ffeb3b", weight = 4, opacity = 0.9,
        options = pathOptions(interactive = FALSE)
      )
    }
    
    if (!is.null(st$st_pt) && !is.null(st$p_pt)) {
      proxy <- proxy %>% addPolylines(
        lng = c(st$st_pt[2], st$p_pt[2]),
        lat = c(st$st_pt[1], st$p_pt[1]),
        group = "active_workout",
        color = "#ff5252", weight = 3, dashArray = "5,5", opacity = 0.95,
        options = pathOptions(interactive = FALSE)
      )
    }
    
    if (length(st$bends) > 0L) {
      for (idx in seq_along(st$bends)) {
        b_pt <- st$bends[[idx]]
        proxy <- proxy %>% addCircleMarkers(
          lng = b_pt[2], lat = b_pt[1],
          group = "active_workout",
          radius = 7, color = "#ffffff", weight = 1.5,
          fillColor = "#f9a825", fillOpacity = 0.95,
          popup = paste0("<b>Bend Vertex ", idx, "</b><br>", fmt_coord(b_pt))
        )
      }
    }
    
    if (!is.null(st$s_pt)) {
      proxy <- proxy %>% addCircleMarkers(
        lng = st$s_pt[2], lat = st$s_pt[1],
        group = "active_workout",
        radius = 10, color = "#ffffff", weight = 2,
        fillColor = "#7b1fa2", fillOpacity = 0.95,
        popup = paste0("<b>Street Start</b><br>", fmt_coord(st$s_pt))
      )
    }
    
    if (!is.null(st$e_pt)) {
      proxy <- proxy %>% addCircleMarkers(
        lng = st$e_pt[2], lat = st$e_pt[1],
        group = "active_workout",
        radius = 10, color = "#ffffff", weight = 2,
        fillColor = "#2e7d32", fillOpacity = 0.95,
        popup = paste0("<b>Street End</b><br>", fmt_coord(st$e_pt))
      )
    }
    
    if (!is.null(st$p_pt)) {
      proxy <- proxy %>%
        addCircleMarkers(
          lng = st$p_pt[2], lat = st$p_pt[1],
          group = "active_workout",
          radius = 12, color = "#e53935", weight = 3,
          fillColor = "#ff1744", fillOpacity = 0.35,
          options = pathOptions(interactive = FALSE)
        ) %>%
        addCircleMarkers(
          lng = st$p_pt[2], lat = st$p_pt[1],
          group = "active_workout",
          radius = 6, color = "#ffffff", weight = 2,
          fillColor = "#e53935", fillOpacity = 1.0,
          popup = paste0("<b>Property Location</b><br>", fmt_coord(st$p_pt))
        )
    }
    
    if (!is.null(st$st_pt)) {
      proxy <- proxy %>%
        addCircleMarkers(
          lng = st$st_pt[2], lat = st$st_pt[1],
          group = "active_workout",
          radius = 12, color = "#1e88e5", weight = 3,
          fillColor = "#2979ff", fillOpacity = 0.35,
          options = pathOptions(interactive = FALSE)
        ) %>%
        addCircleMarkers(
          lng = st$st_pt[2], lat = st$st_pt[1],
          group = "active_workout",
          radius = 6, color = "#ffffff", weight = 2,
          fillColor = "#1e88e5", fillOpacity = 1.0,
          popup = paste0("<b>Street Location</b><br>", fmt_coord(st$st_pt))
        )
    }
  })
  
  # ============================================================================
  # CANDIDATE GRID & INTERACTIVE SURVEYOR ASSIGNMENT LOGIC
  # ============================================================================
  cg_store <- reactiveVal(data.frame())
  sv_assign_msg <- reactiveVal("")
  
  cg_base_grid <- reactive({
    s_pt <- parse_coord(input$cg_start)
    e_pt <- parse_coord(input$cg_end)
    bends <- parse_polyline(input$cg_bends)
    generate_candidate_grid(
      s_pt = s_pt,
      e_pt = e_pt,
      bends = bends,
      gap_m = input$cg_gap_m,
      max_layers = input$cg_layers,
      base_setback_m = input$cg_setback_m,
      layer_depth_m = input$cg_layer_depth_m,
      street_name = input$cg_street,
      city_name = input$cg_city
    )
  })
  
  observeEvent(cg_base_grid(), {
    res <- cg_base_grid()
    if (isTRUE(res$valid) && nrow(res$df) > 0L) {
      cg_store(res$df)
    } else {
      cg_store(data.frame())
    }
    sv_assign_msg("")
  })
  
  refresh_sv_dropdown <- function(df, selected_id = NULL, allow_multi = TRUE) {
    if (is.null(df) || nrow(df) == 0L) {
      updateSelectInput(session, "sv_candidate_id", choices = c("No candidates generated" = ""), selected = "")
      return()
    }
    eligible <- if (isTRUE(allow_multi)) df else df[df$Status == "AVAILABLE", , drop = FALSE]
    if (nrow(eligible) == 0L) {
      updateSelectInput(session, "sv_candidate_id", choices = c("No available slots" = ""), selected = "")
      return()
    }
    labels <- sprintf(
      "%d (%s | L%d | %s) [%s]",
      eligible$CandidateNumber,
      eligible$SideParity,
      eligible$Layer,
      eligible$CandidateID,
      eligible$Status
    )
    choices <- c("Select candidate slot..." = "", stats::setNames(eligible$CandidateID, labels))
    sel <- if (!is.null(selected_id) && selected_id %in% eligible$CandidateID) selected_id else ""
    updateSelectInput(session, "sv_candidate_id", choices = choices, selected = sel)
  }
  
  observeEvent(list(cg_store(), input$sv_allow_multi_tenant), {
    refresh_sv_dropdown(cg_store(), selected_id = isolate(input$sv_candidate_id), allow_multi = input$sv_allow_multi_tenant)
  })
  
  observeEvent(input$cg_btn_clear_bends, {
    updateTextAreaInput(session, "cg_bends", value = "")
  })
  
  observeEvent(input$cg_btn_1km_demo, {
    updateTextInput(session, "cg_start", value = "27.70784098983305, 85.32153933665951")
    updateTextAreaInput(session, "cg_bends", value = "27.71150000000000, 85.32550000000000")
    updateTextInput(session, "cg_end", value = "27.71550000000000, 85.33100000000000")
    updateNumericInput(session, "cg_gap_m", value = 50)
    updateSliderInput(session, "cg_layers", value = 5)
    updateTextInput(session, "cg_street", value = "Ring Road Corridor")
  })
  
  # Clicking a candidate marker directly on the map selects it for Surveyor Assignment
  observeEvent(input$cg_map_marker_click, {
    clk <- input$cg_map_marker_click
    req(!is.null(clk$id), startsWith(clk$id, "cand_pt_"))
    cid <- sub("^cand_pt_", "", clk$id)
    df <- cg_store()
    req(nrow(df) > 0L, cid %in% df$CandidateID)
    row_c <- df[df$CandidateID == cid, , drop = FALSE]
    if (!nzchar(trimws(input$sv_house_coord))) {
      updateTextInput(session, "sv_house_coord", value = sprintf("%.8f, %.8f", row_c$Lat[1], row_c$Lon[1]))
    }
    refresh_sv_dropdown(df, selected_id = cid, allow_multi = TRUE)
    sv_assign_msg(sprintf("Selected candidate %d (%s) from map.", row_c$CandidateNumber[1], row_c$SideParity[1]))
  })
  
  # Clicking the map in Surveyor / Start / Bend / End mode
  observeEvent(input$cg_map_click, {
    clk <- input$cg_map_click
    req(clk$lat, clk$lng)
    coord_txt <- sprintf("%.14f, %.14f", clk$lat, clk$lng)
    mode <- input$cg_click_mode
    
    if (identical(mode, "start")) {
      updateTextInput(session, "cg_start", value = coord_txt)
    } else if (identical(mode, "bend")) {
      cur <- trimws(input$cg_bends)
      upd <- if (nzchar(cur)) paste0(cur, ";\n", coord_txt) else coord_txt
      updateTextAreaInput(session, "cg_bends", value = upd)
    } else if (identical(mode, "end")) {
      updateTextInput(session, "cg_end", value = coord_txt)
    } else if (identical(mode, "survey")) {
      updateTextInput(session, "sv_house_coord", value = sprintf("%.8f, %.8f", clk$lat, clk$lng))
      df <- cg_store()
      res <- cg_base_grid()
      req(nrow(df) > 0L, isTRUE(res$valid))
      
      h_pt <- c(clk$lat, clk$lng)
      proj <- project_onto_polyline(h_pt, res$poly_pts)
      house_side <- proj$side
      
      # Prefer AVAILABLE slots on the same side (strict Left=ODD, Right=EVEN); fallback to any AVAILABLE slot
      pool <- df[df$Status == "AVAILABLE" & df$Side == house_side, , drop = FALSE]
      if (nrow(pool) == 0L) {
        pool <- df[df$Status == "AVAILABLE", , drop = FALSE]
      }
      if (nrow(pool) == 0L && isTRUE(input$sv_allow_multi_tenant)) {
        pool <- df[df$Side == house_side, , drop = FALSE]
      }
      if (nrow(pool) > 0L) {
        dists_m <- vapply(seq_len(nrow(pool)), function(i) {
          haversine_m(h_pt, c(pool$Lat[i], pool$Lon[i]))
        }, numeric(1))
        best_i <- which.min(dists_m)
        best_cid <- pool$CandidateID[best_i]
        refresh_sv_dropdown(df, selected_id = best_cid, allow_multi = input$sv_allow_multi_tenant)
        sv_assign_msg(sprintf(
          "Auto-snapped to nearest %s slot: %d (%.1f m away).",
          pool$SideParity[best_i], pool$CandidateNumber[best_i], dists_m[best_i]
        ))
      }
    }
  })
  
  sv_selected_row <- reactive({
    df <- cg_store()
    cid <- input$sv_candidate_id
    if (is.null(df) || nrow(df) == 0L || is.null(cid) || !nzchar(cid)) return(NULL)
    hit <- df[df$CandidateID == cid, , drop = FALSE]
    if (nrow(hit) == 0L) NULL else hit[1, , drop = FALSE]
  })
  
  output$sv_preview_addr <- renderText({
    r <- sv_selected_row()
    if (is.null(r)) return("Click house on map or select a candidate slot")
    format_candidate_with_floor_unit(
      base_num = r$CandidateNumber[1],
      floor_code = input$sv_floor_code,
      unit_code = input$sv_unit_code,
      street_name = r$StreetName[1],
      city_name = r$City[1]
    )
  })
  
  output$sv_snap_info <- renderUI({
    r <- sv_selected_row()
    if (is.null(r)) return(NULL)
    h_pt <- parse_coord(input$sv_house_coord)
    dist_txt <- if (!is.null(h_pt)) sprintf(" | Snap dist: %.1f m", haversine_m(h_pt, c(r$Lat[1], r$Lon[1]))) else ""
    tags$div(
      class = "small text-secondary mt-1",
      tags$strong("Slot: "), r$CandidateID[1], " (Layer ", r$Layer[1], ", ", r$SideParity[1], ", ", r$Status[1], ")", dist_txt
    )
  })
  
  observeEvent(input$sv_btn_assign, {
    r <- sv_selected_row()
    req(!is.null(r))
    df <- cg_store()
    cid <- r$CandidateID[1]
    idx <- which(df$CandidateID == cid)[1]
    req(!is.na(idx))
    
    h_pt <- parse_coord(input$sv_house_coord)
    coord_use <- if (!is.null(h_pt)) h_pt else c(r$Lat[1], r$Lon[1])
    house_coord_str <- sprintf("%.8f, %.8f", coord_use[1], coord_use[2])
    
    fl_val <- if (!is.null(input$sv_floor_code) && input$sv_floor_code != "0") input$sv_floor_code else ""
    un_val <- trimws(input$sv_unit_code)
    occ_val <- trimws(input$sv_occupant_name)
    note_val <- trimws(input$sv_notes)
    
    final_addr <- format_candidate_with_floor_unit(
      base_num = r$CandidateNumber[1],
      floor_code = fl_val,
      unit_code = un_val,
      street_name = r$StreetName[1],
      city_name = r$City[1]
    )
    
    # Update Candidate Grid table status & metadata
    prev_assigned <- df$AssignedAddress[idx]
    df$Status[idx] <- "ASSIGNED"
    df$HouseCoordinates[idx] <- house_coord_str
    df$FloorCode[idx] <- if (nzchar(df$FloorCode[idx]) && nzchar(fl_val)) paste(df$FloorCode[idx], fl_val, sep = "; ") else if (nzchar(fl_val)) fl_val else df$FloorCode[idx]
    df$UnitCode[idx] <- if (nzchar(df$UnitCode[idx]) && nzchar(un_val)) paste(df$UnitCode[idx], un_val, sep = "; ") else if (nzchar(un_val)) un_val else df$UnitCode[idx]
    df$AssignedAddress[idx] <- if (nzchar(prev_assigned)) paste(prev_assigned, final_addr, sep = " | ") else final_addr
    df$OccupantName[idx] <- if (nzchar(df$OccupantName[idx]) && nzchar(occ_val)) paste(df$OccupantName[idx], occ_val, sep = "; ") else if (nzchar(occ_val)) occ_val else df$OccupantName[idx]
    df$SurveyorNotes[idx] <- if (nzchar(df$SurveyorNotes[idx]) && nzchar(note_val)) paste(df$SurveyorNotes[idx], note_val, sep = "; ") else if (nzchar(note_val)) note_val else df$SurveyorNotes[idx]
    df$AssignedCount[idx] <- df$AssignedCount[idx] + 1L
    cg_store(df)
    
    # Append to Updated Master Book
    cur_total <- nrow(active_datasets()$updated)
    new_id <- sprintf("AD%03d", cur_total + 1L)
    meta_parts <- c(
      if (nzchar(occ_val)) paste0("Occupant: ", occ_val) else NULL,
      if (nzchar(note_val)) paste0("Notes: ", note_val) else NULL
    )
    addr_with_meta <- if (length(meta_parts) > 0L) {
      sprintf("%s [%s]", final_addr, paste(meta_parts, collapse = "; "))
    } else {
      final_addr
    }
    
    new_rec <- data.frame(
      AddressID = new_id,
      City = r$City[1],
      Type = sprintf("Candidate Grid L%d (Surveyor)", r$Layer[1]),
      StreetID = r$CandidateID[1],
      StreetName = r$StreetName[1],
      StreetDirectionSuffix = "",
      RefDirFromCityCenter = "",
      ReferencePointStart = "Start",
      ReferencePointEnd = "End",
      PropertyCoordinates = house_coord_str,
      NearestRoadCoordinates = r$Coordinates[1],
      DistFromStart_m = r$DistFromStart_m[1],
      WalkOffset_m = as.integer(round(r$LateralOffset_m[1])),
      SideParity = r$SideParity[1],
      MeterOffsetApplied_m = as.integer(r$TierBase[1]),
      GeneratedAddress = addr_with_meta,
      RegistryStatus = "SURVEYOR_ASSIGNED",
      Lat = coord_use[1],
      Lon = coord_use[2],
      NrLat = r$Lat[1],
      NrLon = r$Lon[1],
      stringsAsFactors = FALSE
    )
    prev_m <- extra_master_rows()
    extra_master_rows(if (is.null(prev_m)) new_rec else bind_rows(prev_m, new_rec))
    
    sv_assign_msg(sprintf("Assigned %s -> saved as %s in Updated Master Book.", final_addr, new_id))
  })
  
  observeEvent(input$sv_btn_reset_slot, {
    r <- sv_selected_row()
    req(!is.null(r))
    df <- cg_store()
    idx <- which(df$CandidateID == r$CandidateID[1])[1]
    req(!is.na(idx))
    df$Status[idx] <- "AVAILABLE"
    df$HouseCoordinates[idx] <- ""
    df$FloorCode[idx] <- ""
    df$UnitCode[idx] <- ""
    df$AssignedAddress[idx] <- ""
    df$OccupantName[idx] <- ""
    df$SurveyorNotes[idx] <- ""
    df$AssignedCount[idx] <- 0L
    cg_store(df)
    sv_assign_msg(sprintf("Released candidate %d back to AVAILABLE.", r$CandidateNumber[1]))
  })
  
  output$sv_assign_status <- renderText({ sv_assign_msg() })
  
  cg_filtered_df <- reactive({
    df <- cg_store()
    if (is.null(df) || nrow(df) == 0L) return(data.frame())
    if (!is.null(input$cg_filter_status) && input$cg_filter_status != "ALL") {
      df <- df[df$Status == input$cg_filter_status, , drop = FALSE]
    }
    if (!is.null(input$cg_filter_layer) && input$cg_filter_layer != "All Layers") {
      lyr_num <- as.integer(sub("^Layer\\s+", "", input$cg_filter_layer))
      df <- df[df$Layer == lyr_num, , drop = FALSE]
    }
    if (!is.null(input$cg_filter_side) && input$cg_filter_side != "ALL") {
      df <- df[df$Side == input$cg_filter_side, , drop = FALSE]
    }
    df
  })
  
  output$cg_summary_box <- renderUI({
    res <- cg_base_grid()
    df <- cg_store()
    if (!isTRUE(res$valid)) {
      return(tags$div(class = "alert alert-warning small py-2", "Enter valid Start and End coordinates (lat, lon)."))
    }
    n_avail <- if (nrow(df) > 0L) sum(df$Status == "AVAILABLE") else 0L
    n_assgn <- if (nrow(df) > 0L) sum(df$Status == "ASSIGNED") else 0L
    tier_label <- if (res$tier_step == 1000L) "< 1 km (Step +1,000)" else "1–10 km (Step +10,000)"
    tags$div(
      class = "p-2 rounded border bg-light small",
      tags$div(tags$strong("Corridor: "), paste0(res$total_len_m, " m | "), tags$strong("Tier: "), tier_label),
      tags$div(
        tags$strong("Slots: "), nrow(df), " total (",
        tags$span(class = "text-success fw-bold", paste0(n_avail, " AVAILABLE")), " / ",
        tags$span(class = "text-secondary fw-bold", paste0(n_assgn, " ASSIGNED")), ")"
      )
    )
  })
  
  output$cg_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      setView(lng = 85.32185, lat = 27.70885, zoom = 18)
  })
  
  observeEvent(input$cg_tiles, {
    proxy <- leafletProxy("cg_map") %>% clearTiles()
    if (input$cg_tiles == "OSM") {
      proxy %>% addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png", attribution = "&copy; OpenStreetMap contributors")
    } else if (input$cg_tiles == "CartoDB.Positron") {
      proxy %>% addProviderTiles(providers$CartoDB.Positron)
    } else if (input$cg_tiles == "Esri.WorldStreetMap") {
      proxy %>% addProviderTiles(providers$Esri.WorldStreetMap)
    } else {
      proxy %>% addProviderTiles(providers$Esri.WorldImagery)
    }
  })
  
  observe({
    res <- cg_base_grid()
    df <- cg_filtered_df()
    sel_row <- sv_selected_row()
    h_pt <- parse_coord(input$sv_house_coord)
    
    proxy <- leafletProxy("cg_map") %>%
      clearGroup("cg_corridor") %>%
      clearGroup("cg_candidates") %>%
      clearGroup("cg_survey_pin")
    
    if (isTRUE(res$valid) && length(res$poly_pts) >= 2L) {
      proxy <- proxy %>%
        addPolylines(
          lng = vapply(res$poly_pts, function(x) x[2], numeric(1)),
          lat = vapply(res$poly_pts, function(x) x[1], numeric(1)),
          group = "cg_corridor",
          color = "#ffeb3b", weight = 4, opacity = 0.85,
          options = pathOptions(interactive = FALSE)
        ) %>%
        addCircleMarkers(
          lng = res$poly_pts[[1]][2], lat = res$poly_pts[[1]][1],
          group = "cg_corridor",
          radius = 8, color = "#ffffff", weight = 2, fillColor = "#7b1fa2", fillOpacity = 1,
          label = "Start", popup = paste0("<b>Start</b><br>", fmt_coord(res$poly_pts[[1]]))
        ) %>%
        addCircleMarkers(
          lng = res$poly_pts[[length(res$poly_pts)]][2], lat = res$poly_pts[[length(res$poly_pts)]][1],
          group = "cg_corridor",
          radius = 8, color = "#ffffff", weight = 2, fillColor = "#2e7d32", fillOpacity = 1,
          label = "End", popup = paste0("<b>End</b><br>", fmt_coord(res$poly_pts[[length(res$poly_pts)]]))
        )
    }
    
    if (nrow(df) > 0L) {
      lyr_cols <- c("#1f77b4", "#2ca02c", "#ff7f0e", "#9467bd", "#d62728")
      pt_cols <- ifelse(
        df$Status == "ASSIGNED",
        "#7f8c8d",
        lyr_cols[((df$Layer - 1L) %% length(lyr_cols)) + 1L]
      )
      lbl_txt <- ifelse(
        df$Status == "ASSIGNED",
        paste0(df$CandidateNumber, " ✓"),
        as.character(df$CandidateNumber)
      )
      
      if (isTRUE(input$cg_show_labels)) {
        proxy <- proxy %>% addCircleMarkers(
          data = df,
          layerId = ~paste0("cand_pt_", CandidateID),
          lng = ~Lon, lat = ~Lat,
          group = "cg_candidates",
          radius = 5.5, color = "#ffffff", weight = 1.2,
          fillColor = pt_cols, fillOpacity = 0.92,
          label = lbl_txt,
          labelOptions = labelOptions(
            noHide = TRUE,
            direction = "top",
            textsize = "10px",
            style = list("font-weight" = "bold", "padding" = "1px 4px")
          ),
          popup = ~paste0(
            "<b>", CandidateNumber, "</b> [", Status, "]<br>",
            "<b>Layer ", Layer, " | ", SideParity, "</b><br>",
            "<b>Base Address:</b> ", CandidateAddress, "<br>",
            ifelse(nzchar(AssignedAddress), paste0("<b>Assigned:</b> ", AssignedAddress, "<br>"), ""),
            ifelse(nzchar(OccupantName), paste0("<b>Occupant:</b> ", OccupantName, "<br>"), ""),
            "<b>Coords:</b> ", Coordinates
          )
        )
      } else {
        proxy <- proxy %>% addCircleMarkers(
          data = df,
          layerId = ~paste0("cand_pt_", CandidateID),
          lng = ~Lon, lat = ~Lat,
          group = "cg_candidates",
          radius = 5.5, color = "#ffffff", weight = 1.2,
          fillColor = pt_cols, fillOpacity = 0.92,
          popup = ~paste0(
            "<b>", CandidateNumber, "</b> [", Status, "]<br>",
            "<b>Layer ", Layer, " | ", SideParity, "</b><br>",
            "<b>Base Address:</b> ", CandidateAddress, "<br>",
            ifelse(nzchar(AssignedAddress), paste0("<b>Assigned:</b> ", AssignedAddress, "<br>"), ""),
            ifelse(nzchar(OccupantName), paste0("<b>Occupant:</b> ", OccupantName, "<br>"), ""),
            "<b>Coords:</b> ", Coordinates
          )
        )
      }
    }
    
    if (!is.null(h_pt)) {
      proxy <- proxy %>%
        addCircleMarkers(
          lng = h_pt[2], lat = h_pt[1],
          group = "cg_survey_pin",
          radius = 12, color = "#e53935", weight = 3,
          fillColor = "#ff1744", fillOpacity = 0.35,
          options = pathOptions(interactive = FALSE)
        ) %>%
        addCircleMarkers(
          lng = h_pt[2], lat = h_pt[1],
          group = "cg_survey_pin",
          radius = 6, color = "#ffffff", weight = 2,
          fillColor = "#e53935", fillOpacity = 1.0,
          popup = paste0("<b>Surveyor House Pin</b><br>", sprintf("%.8f, %.8f", h_pt[1], h_pt[2]))
        )
      if (!is.null(sel_row)) {
        proxy <- proxy %>% addPolylines(
          lng = c(h_pt[2], sel_row$Lon[1]),
          lat = c(h_pt[1], sel_row$Lat[1]),
          group = "cg_survey_pin",
          color = "#ff5252", weight = 2.5, dashArray = "5,5", opacity = 0.95,
          options = pathOptions(interactive = FALSE)
        )
      }
    }
  })
  
  output$tbl_candidate_grid <- renderDT({
    df <- cg_filtered_df()
    datatable(df, options = list(scrollX = TRUE, pageLength = 12))
  })
  
  # --- Visualization & Batch Map Tabs ---
  viz_filtered <- reactive({
    d <- active_datasets()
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
      m <- m %>% addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png", attribution = "&copy; OpenStreetMap contributors")
    } else if (tile_src == "CartoDB.Positron") {
      m <- m %>% addProviderTiles(providers$CartoDB.Positron)
    } else if (tile_src == "Esri.WorldStreetMap") {
      m <- m %>% addProviderTiles(providers$Esri.WorldStreetMap)
    } else if (tile_src == "Esri.WorldImagery") {
      m <- m %>% addProviderTiles(providers$Esri.WorldImagery)
    }
    
    if (mode %in% c("all", "street_only") && length(reg_list) > 0) {
      for (sr in reg_list) {
        if (sr$SegmentLength_m > 0 && length(sr$poly_pts) >= 2L) {
          m <- m %>% addPolylines(
            lng = vapply(sr$poly_pts, function(x) x[2], numeric(1)),
            lat = vapply(sr$poly_pts, function(x) x[1], numeric(1)),
            color = "#2c3e50", weight = 4, opacity = 0.85,
            popup = paste0(
              "<b>Street:</b> ", sr$StreetName, " (", sr$StreetID, ")<br>",
              "<b>Start:</b> ", sr$ReferencePointStart, " (", sr$ReferenceCoordinatesStart, ")<br>",
              "<b>End:</b> ", sr$ReferencePointEnd, " (", sr$ReferenceCoordinatesEnd, ")<br>",
              "<b>Arc Length:</b> ", sr$SegmentLength_m, " m"
            )
          )
          if (!is.null(sr$end_pt)) {
            m <- m %>% addCircleMarkers(
              lng = sr$end_pt[2], lat = sr$end_pt[1],
              radius = 7, color = "#8e44ad", fillColor = "#8e44ad",
              fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
              popup = paste0("<b>Street End Point</b><br><b>Street:</b> ", sr$StreetName, "<br><b>Coords:</b> ", sr$ReferenceCoordinatesEnd)
            )
          }
        }
        m <- m %>% addCircleMarkers(
          lng = sr$start_pt[2], lat = sr$start_pt[1],
          radius = 7, color = "#d35400", fillColor = "#d35400",
          fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
          popup = paste0("<b>Street Start Point</b><br><b>Street:</b> ", sr$StreetName, "<br><b>Coords:</b> ", sr$ReferenceCoordinatesStart)
        )
      }
    }
    
    if (mode %in% c("all", "addr_only") && nrow(pts) > 0) {
      prop_pts <- pts[!is.na(pts$Lat) & !is.na(pts$Lon), , drop = FALSE]
      prox_pts <- pts[!is.na(pts$NrLat) & !is.na(pts$NrLon), , drop = FALSE]
      
      if (nrow(prop_pts) > 0) {
        m <- m %>% addCircleMarkers(
          data = prop_pts, lng = ~Lon, lat = ~Lat,
          radius = 6, color = "#16a085", fillColor = "#16a085",
          fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
          popup = ~paste0("<b>Property (", AddressID, ")</b><br>", GeneratedAddress, "<br><b>Walk:</b> ", WalkOffset_m, " m")
        )
      }
      if (nrow(prox_pts) > 0) {
        m <- m %>% addCircleMarkers(
          data = prox_pts, lng = ~NrLon, lat = ~NrLat,
          radius = 6, color = "#c0392b", fillColor = "#c0392b",
          fillOpacity = 0.9, stroke = TRUE, weight = 1.5,
          popup = ~paste0("<b>Proximal Street (", AddressID, ")</b><br>", StreetName, "<br><b>Walk:</b> ", WalkOffset_m, " m")
        )
      }
      for (i in seq_len(nrow(pts))) {
        row_i <- pts[i, , drop = FALSE]
        if (!is.na(row_i$Lat) && !is.na(row_i$Lon) && !is.na(row_i$NrLat) && !is.na(row_i$NrLon)) {
          m <- m %>% addPolylines(
            lng = c(row_i$NrLon, row_i$Lon), lat = c(row_i$NrLat, row_i$Lat),
            color = "#e67e22", weight = 2, dashArray = "4,4", opacity = 0.85,
            popup = paste0("<b>Walk / Offset (", row_i$AddressID, "):</b> ", row_i$WalkOffset_m, " m")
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
    d <- active_datasets()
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
      m <- m %>% addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png", attribution = "&copy; OpenStreetMap contributors")
    } else if (tile_src == "CartoDB.Positron") {
      m <- m %>% addProviderTiles(providers$CartoDB.Positron)
    } else if (tile_src == "Esri.WorldStreetMap") {
      m <- m %>% addProviderTiles(providers$Esri.WorldStreetMap)
    } else if (tile_src == "Esri.WorldImagery") {
      m <- m %>% addProviderTiles(providers$Esri.WorldImagery)
    }
    
    for (sr in reg_list) {
      if (sr$SegmentLength_m > 0 && length(sr$poly_pts) >= 2L) {
        m <- m %>% addPolylines(
          lng = vapply(sr$poly_pts, function(x) x[2], numeric(1)),
          lat = vapply(sr$poly_pts, function(x) x[1], numeric(1)),
          color = "#2c3e50", weight = 4, opacity = 0.75,
          popup = paste0("<b>", sr$StreetName, "</b> (", sr$StreetID, ")<br>Arc Length: ", sr$SegmentLength_m, " m")
        )
      }
      m <- m %>% addCircleMarkers(
        lng = sr$start_pt[2], lat = sr$start_pt[1],
        radius = 6, color = "#e67e22", fillOpacity = 0.9, stroke = FALSE,
        popup = paste0("<b>Anchor:</b> ", sr$ReferencePointStart, "<br>Street: ", sr$StreetName)
      )
    }
    
    if (nrow(pts) > 0) {
      pal <- colorFactor(c("#16a085", "#c0392b", "#2980b9", "#8e44ad"), domain = unique(pts$RegistryStatus))
      m <- m %>% addCircleMarkers(
        data = pts, lng = ~Lon, lat = ~Lat,
        radius = 6, color = ~pal(RegistryStatus),
        fillOpacity = 0.85, stroke = TRUE, weight = 1,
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