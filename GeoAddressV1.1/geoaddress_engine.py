import re
import math
import pandas as pd

EARTH_R = 6371000.0

def parse_coord(val):
    if val is None or pd.isna(val):
        return None
    s = str(val).strip()
    if s == "" or s.lower() == "nan":
        return None
    parts = [p.strip() for p in s.split(",")]
    if len(parts) != 2:
        return None
    try:
        return (float(parts[0]), float(parts[1]))
    except ValueError:
        return None

def haversine(p1, p2):
    if p1 is None or p2 is None:
        return 0.0
    lat1, lon1 = map(math.radians, p1)
    lat2, lon2 = map(math.radians, p2)
    dlat, dlon = lat2 - lat1, lon2 - lon1
    a = math.sin(dlat / 2) ** 2 + math.cos(lat1) * math.cos(lat2) * math.sin(dlon / 2) ** 2
    return 2.0 * EARTH_R * math.asin(math.sqrt(a))

def initial_bearing(p1, p2):
    """Returns clockwise bearing in degrees [0, 360) from p1 (origin) to p2 (target)."""
    if p1 is None or p2 is None:
        return 0.0
    lat1, lon1 = map(math.radians, p1)
    lat2, lon2 = map(math.radians, p2)
    dlon = lon2 - lon1
    x = math.sin(dlon) * math.cos(lat2)
    y = math.cos(lat1) * math.sin(lat2) - math.sin(lat1) * math.cos(lat2) * math.cos(dlon)
    return (math.degrees(math.atan2(x, y)) + 360.0) % 360.0

def cardinal_8(bearing):
    """Maps a bearing [0, 360) to 1- or 2-letter direction: N, NE, E, SE, S, SW, W, NW."""
    dirs = ["N", "NE", "E", "SE", "S", "SW", "W", "NW"]
    return dirs[int((bearing + 22.5) // 45) % 8]

def project_onto_segment(p, a, b):
    """
    Projects point p onto directed carriageway vector a (Start) -> b (End).
    Option A (Direction-of-Travel Parity per Carriageway):
      Facing from Start -> End along traffic flow:
        - Left side (cross > 0)  -> 'L' -> ODD numbers (1, 3, 5...)
        - Right side (cross <= 0) -> 'R' -> EVEN numbers (2, 4, 6...)
    """
    if p is None or a is None or b is None:
        return 0.0, 0.0, 1e9, "R"
    lat0 = math.radians(0.5 * (a[0] + b[0]))
    m_per_deg_lat = 111132.92 - 559.82 * math.cos(2.0 * lat0)
    m_per_deg_lon = 111412.84 * math.cos(lat0)
    bx, by = (b[1] - a[1]) * m_per_deg_lon, (b[0] - a[0]) * m_per_deg_lat
    px, py = (p[1] - a[1]) * m_per_deg_lon, (p[0] - a[0]) * m_per_deg_lat
    seg_len = math.hypot(bx, by)
    if seg_len < 1e-6:
        return 0.0, 0.0, math.hypot(px, py), "R"
    t = max(0.0, min(1.0, (px * bx + py * by) / (seg_len * seg_len)))
    proj_x, proj_y = t * bx, t * by
    perp_m = math.hypot(px - proj_x, py - proj_y)
    side = "L" if (bx * py - by * px) > 0 else "R"
    return t * seg_len, seg_len, perp_m, side

def apply_parity(dist_m, side):
    """Left of Start->End = ODD (1, 3, 5...), Right of Start->End = EVEN (2, 4, 6...)."""
    n = max(1, int(round(dist_m)))
    return (n if n % 2 == 1 else n + 1) if side == "L" else (n if n % 2 == 0 else n + 1)

def split_street_and_suffix(raw_name):
    cleaned = re.sub(r"\s+", " ", str(raw_name).strip())
    m = re.match(r"^(.*?)\s+([NSEW])$", cleaned, flags=re.IGNORECASE)
    if m:
        return m.group(1).strip(), m.group(2).upper()
    return cleaned, ""

def format_street_display(base_name, suffix):
    return f"{base_name} {suffix}".strip() if suffix else base_name.strip()

def normalize_core(s):
    s = re.sub(r"\s+", " ", str(s).lower().strip())
    s = s.replace("bagbazaar", "bag bazaar").replace("namchche", "namchhe").replace("godwari", "godawari")
    s_core = re.sub(r"\b(rd|road|marg|path|highway|street|st|village|bazaar)\b", "", s)
    s_core = re.sub(r"\b[nsew]\b", "", s_core)
    return s, re.sub(r"\s+", " ", s_core).strip()

def get_col(row, candidates, default=""):
    for c in candidates:
        if c in row.index and pd.notna(row[c]):
            val = str(row[c]).strip()
            if val != "" and val.lower() != "nan":
                return val
    return default

def prepare_street_registry(df, custom_city_centers=None):
    """
    Prepares the normalized Street Registry and automatically computes a city center
    coordinate per city (from explicit CityCenterCoordinates column, custom_city_centers dict,
    or the mean lat/lon of registered reference points in that city).
    """
    df = df.copy()
    df.columns = [c.strip() for c in df.columns]
    df = df.loc[:, ~df.columns.str.startswith("Unnamed")]
    rows = []
    city_pts = {}

    for idx, r in df.iterrows():
        s_str = get_col(r, ["ReferenceCoordinatesStart", "ReferenceCordinatesStart"])
        e_str = get_col(r, ["ReferenceCoordinatesEnd", "ReferenceCordinatesEnd"])
        s_pt = parse_coord(s_str)
        e_pt = parse_coord(e_str) if e_str else s_pt
        if s_pt is None:
            continue

        city = get_col(r, ["City"])
        city_key = city.lower().strip()
        city_pts.setdefault(city_key, []).append(s_pt)
        if e_pt is not None:
            city_pts[city_key].append(e_pt)

        raw_street = get_col(r, ["StreetName", "Street Name"])
        explicit_suffix = get_col(r, ["StreetDirectionSuffix", "DirectionSuffix"]).upper()
        base_name, parsed_suffix = split_street_and_suffix(raw_street)
        suffix = explicit_suffix if explicit_suffix in {"N", "S", "E", "W"} else parsed_suffix
        formatted_street = format_street_display(base_name, suffix)

        seg_len = round(haversine(s_pt, e_pt), 1) if (s_pt and e_pt) else 0.0
        travel_bearing = round(initial_bearing(s_pt, e_pt), 1) if seg_len > 0 else 0.0
        travel_dir = cardinal_8(travel_bearing) if seg_len > 0 else "CENTER"

        rows.append({
            "StreetID": get_col(r, ["StreetID"], f"ST{idx+1:03d}"),
            "City": city,
            "Type": get_col(r, ["Type"], "Permanent, Street"),
            "BaseStreetName": base_name,
            "StreetDirectionSuffix": suffix,
            "StreetName": formatted_street,
            "ReferencePointStart": get_col(r, ["ReferencePointStart"]),
            "ReferenceCoordinatesStart": s_str,
            "ReferencePointEnd": get_col(r, ["ReferencePointEnd"]),
            "ReferenceCoordinatesEnd": e_str,
            "SegmentLength_m": seg_len,
            "TravelDirection": travel_dir,
            "_start_pt": s_pt,
            "_end_pt": e_pt,
            "_row_center_override": parse_coord(get_col(r, ["CityCenterCoordinates", "CityCenter"])),
        })

    # Compute city centers
    city_centers = {}
    for c_key, pts in city_pts.items():
        avg_lat = sum(p[0] for p in pts) / len(pts)
        avg_lon = sum(p[1] for p in pts) / len(pts)
        city_centers[c_key] = (avg_lat, avg_lon)

    if custom_city_centers:
        for k, v in custom_city_centers.items():
            pt = parse_coord(v) if isinstance(v, str) else v
            if pt is not None:
                city_centers[str(k).lower().strip()] = pt

    for row in rows:
        c_key = row["City"].lower().strip()
        center_pt = row.pop("_row_center_override") or city_centers.get(c_key) or row["_start_pt"]
        ref_pt = row["_start_pt"]
        if center_pt and ref_pt and haversine(center_pt, ref_pt) >= 1.0:
            ref_dir = cardinal_8(initial_bearing(center_pt, ref_pt))
        else:
            ref_dir = "C"
        row["CityCenterCoords"] = f"{center_pt[0]:.6f}, {center_pt[1]:.6f}" if center_pt else ""
        row["RefDirFromCityCenter"] = ref_dir
        row["_city_center_pt"] = center_pt

    return pd.DataFrame(rows)

def resolve_carriageway(city, raw_street_name, nr_pt, reg):
    in_base, in_suffix = split_street_and_suffix(raw_street_name)
    s_full, s_core = normalize_core(raw_street_name)

    best_sr, best_m, best_score = None, None, 1e18
    for _, sr in reg.iterrows():
        rs_full, rs_core = normalize_core(sr["StreetName"])
        a, b = sr["_start_pt"], sr["_end_pt"]
        if sr["SegmentLength_m"] > 0:
            along_m, seg_len, perp_m, side = project_onto_segment(nr_pt, a, b)
        else:
            along_m, seg_len, perp_m, side = haversine(a, nr_pt), 0.0, 0.0, "R"

        name_match = (s_core == rs_core) or (s_core in rs_core) or (rs_core in s_core)
        if "mahakali highway e" in s_full and "dhangadhi main" in rs_full:
            name_match = True
        if "mahakali highway n" in s_full and "godawari" in rs_full:
            name_match = True

        suffix_penalty = 0.0
        if in_suffix and sr["StreetDirectionSuffix"] and in_suffix != sr["StreetDirectionSuffix"]:
            suffix_penalty = 2500.0

        city_penalty = 0.0 if sr["City"].lower() == city.lower() else 150.0
        score = perp_m + (0.0 if name_match else 5000.0) + suffix_penalty + city_penalty

        if score < best_score:
            best_score = score
            best_sr = sr
            best_m = (along_m, seg_len, perp_m, side, name_match)

    return best_sr, best_m

def compute_single_row(r, reg, existing_keys, address_id, walk_threshold_m=5):
    city = get_col(r, ["City"])
    addr_type = get_col(r, ["Type"], "Permanent, Street")
    raw_st = get_col(r, ["StreetName", "Street ot locality name"])
    unit_suffix = get_col(r, ["UnitSuffix", "Unit", "Floor"])
    prop_str = get_col(r, ["PropertyCoordinates", "Property google point"])
    nr_str = get_col(r, ["NearestRoadCoordinates", "Nearest Road Point"])

    p_pt = parse_coord(prop_str)
    nr_pt = parse_coord(nr_str) if nr_str else p_pt

    if p_pt is None and nr_pt is None:
        return {
            "AddressID": address_id,
            "City": city,
            "Type": addr_type,
            "StreetID": "",
            "StreetName": raw_st,
            "StreetDirectionSuffix": "",
            "RefDirFromCityCenter": "",
            "ReferencePointStart": "",
            "ReferencePointEnd": "",
            "PropertyCoordinates": prop_str,
            "NearestRoadCoordinates": nr_str,
            "DistFromStart_m": None,
            "WalkOffset_m": None,
            "SideParity": "",
            "MeterOffsetApplied_m": 0,
            "GeneratedAddress": "INVALID_OR_MISSING_COORDINATES",
            "RegistryStatus": "SKIPPED_NO_COORDS",
        }

    best_sr, (along_m, seg_len, perp_m, side, name_match) = resolve_carriageway(city, raw_st, nr_pt, reg)

    if name_match:
        canon_street = best_sr["StreetName"]
        dir_suffix = best_sr["StreetDirectionSuffix"]
    else:
        b_in, s_in = split_street_and_suffix(raw_st)
        canon_street = format_street_display(b_in, s_in)
        dir_suffix = s_in

    ref_city_dir = best_sr.get("RefDirFromCityCenter", "")
    walk_m = int(round(haversine(nr_pt, p_pt))) if (nr_pt and p_pt) else 0
    walk_side = (
        project_onto_segment(p_pt, best_sr["_start_pt"], best_sr["_end_pt"])[3]
        if (walk_m >= walk_threshold_m and best_sr["SegmentLength_m"] > 0)
        else ""
    )
    is_prox = ("proximity" in addr_type.lower()) or (best_sr["SegmentLength_m"] == 0)

    if is_prox:
        road_num = max(1, int(round(haversine(best_sr["_start_pt"], p_pt))))
        prop_from_ref_dir = cardinal_8(initial_bearing(best_sr["_start_pt"], p_pt))
        parity_label = f"PROXIMITY (Ref {ref_city_dir} from City Center; Prop {prop_from_ref_dir} from Ref)"
    else:
        road_num = apply_parity(along_m, side)
        prop_from_ref_dir = ""
        parity_label = "Left (ODD)" if side == "L" else "Right (EVEN)"

    offset_m = 0
    while True:
        cand_num = road_num + offset_m
        walk_part = f"-{walk_m}{walk_side}" if (not is_prox and walk_m >= walk_threshold_m) else ""
        unit_part = f"-{unit_suffix}" if unit_suffix else ""

        if is_prox:
            # Includes 1- or 2-letter direction of the reference point from city center (e.g., 46-NW-NE)
            dir_tag = f"-{ref_city_dir}" if ref_city_dir else ""
            num_token = f"{cand_num}-{prop_from_ref_dir}{dir_tag}{unit_part}"
            cand_addr = f"{num_token} {canon_street}, {city} (Ref: {best_sr['ReferencePointStart']})"
        else:
            num_token = f"{cand_num}{walk_part}{unit_part}"
            cand_addr = (
                f"{num_token} {canon_street}, {city} "
                f"(Start: {best_sr['ReferencePointStart']} -> End: {best_sr['ReferencePointEnd']})"
            )

        ref_key = best_sr["ReferencePointStart"].lower().strip() if is_prox else ""
        dir_key = prop_from_ref_dir.lower() if is_prox else ""
        key = (city.lower(), canon_street.lower(), ref_key, dir_key, cand_num, walk_part, unit_part.lower())
        if key not in existing_keys:
            existing_keys.add(key)
            break
        offset_m += 2

    return {
        "AddressID": address_id,
        "City": city,
        "Type": addr_type,
        "StreetID": best_sr["StreetID"],
        "StreetName": canon_street,
        "StreetDirectionSuffix": dir_suffix,
        "RefDirFromCityCenter": ref_city_dir,
        "ReferencePointStart": best_sr["ReferencePointStart"],
        "ReferencePointEnd": best_sr["ReferencePointEnd"],
        "PropertyCoordinates": prop_str,
        "NearestRoadCoordinates": nr_str,
        "DistFromStart_m": round(along_m, 1),
        "WalkOffset_m": walk_m,
        "SideParity": parity_label,
        "MeterOffsetApplied_m": offset_m,
        "GeneratedAddress": cand_addr,
        "RegistryStatus": "UNIQUE" if offset_m == 0 else f"OFFSET_+{offset_m}m",
    }

def assign_batch_addresses(streets_df, master_df, new_df, walk_threshold_m=5, custom_city_centers=None):
    reg = prepare_street_registry(streets_df, custom_city_centers=custom_city_centers)
    master_df = master_df.copy()
    master_df.columns = [c.strip() for c in master_df.columns]
    new_df = new_df.copy()
    new_df.columns = [c.strip() for c in new_df.columns]

    existing_keys = set()
    populated_master_rows = []
    for idx, r in master_df.iterrows():
        aid = get_col(r, ["AddressID"], f"AD{idx+1:03d}")
        populated_master_rows.append(compute_single_row(r, reg, existing_keys, aid, walk_threshold_m))
    populated_master_df = pd.DataFrame(populated_master_rows)

    batch_rows = []
    next_idx = len(populated_master_df) + 1
    for _, r in new_df.iterrows():
        batch_rows.append(compute_single_row(r, reg, existing_keys, f"AD{next_idx:03d}", walk_threshold_m))
        next_idx += 1
    batch_df = pd.DataFrame(batch_rows)
    updated_master_df = pd.concat([populated_master_df, batch_df], ignore_index=True)
    return reg, populated_master_df, batch_df, updated_master_df
