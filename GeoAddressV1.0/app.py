import io
import json
import math
from typing import Any, Dict, List, Optional, Tuple

import folium
import pandas as pd
import streamlit as st
from streamlit_folium import st_folium

st.set_page_config(
    page_title="Nepal Universal GeoAddress Studio",
    page_icon="📍",
    layout="wide",
)

# ---------------------------------------------------------------------------
# Geodesic, Curved-Road & Off-Street Combo Addressing Engine
# ---------------------------------------------------------------------------
def parse_pt(val: Any) -> Optional[Tuple[float, float]]:
    if val is None or (isinstance(val, float) and math.isnan(val)):
        return None
    text = str(val).strip()
    if not text:
        return None
    parts = [float(x.strip()) for x in text.split(",")]
    if len(parts) < 2:
        raise ValueError(f"Invalid lat,lon pair: {val}")
    return (parts[0], parts[1])


def parse_polyline(poly_str: Any, ref_pt: Tuple[float, float]) -> List[Tuple[float, float]]:
    if poly_str is None or (isinstance(poly_str, float) and math.isnan(poly_str)):
        return []
    text = str(poly_str).strip()
    if not text:
        return []
    pts: List[Tuple[float, float]] = []
    for token in text.split(";"):
        token = token.strip()
        if not token:
            continue
        lat, lon = [float(x.strip()) for x in token.split(",")]
        pts.append((lat, lon))
    if pts and math.hypot(pts[0][0] - ref_pt[0], pts[0][1] - ref_pt[1]) > 1e-5:
        pts.insert(0, ref_pt)
    return pts


def haversine_m(lat1: float, lon1: float, lat2: float, lon2: float) -> float:
    r = 6_371_000.0
    p1, p2 = math.radians(lat1), math.radians(lat2)
    dp = math.radians(lat2 - lat1)
    dl = math.radians(lon2 - lon1)
    a = math.sin(dp / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ** 2
    return 2 * r * math.atan2(math.sqrt(a), math.sqrt(1 - a))


def latlon_to_xy_m(lat: float, lon: float, ref_lat: float, ref_lon: float) -> Tuple[float, float]:
    rad = math.radians(ref_lat)
    m_lat = 111132.954 - 559.822 * math.cos(2 * rad) + 1.175 * math.cos(4 * rad)
    m_lon = 111319.488 * math.cos(rad)
    return (lon - ref_lon) * m_lon, (lat - ref_lat) * m_lat


def corridor_unit_vector(dir_char: str) -> Tuple[float, float]:
    vectors = {
        "E": (1.0, 0.0),
        "W": (-1.0, 0.0),
        "N": (0.0, 1.0),
        "S": (0.0, -1.0),
    }
    return vectors.get(dir_char.upper(), (1.0, 0.0))


def apply_parity(num: float, parity: str, step_m: float = 1.0) -> int:
    raw = max(1, int(round(num / step_m) * step_m)) if step_m != 1.0 else max(1, int(round(num)))
    if parity.upper() == "ODD":
        return raw if raw % 2 == 1 else raw + 1
    return raw if raw % 2 == 0 else raw + 1


def along_polyline_distance_and_tangent(
    ref_lat: float,
    ref_lon: float,
    target_lat: float,
    target_lon: float,
    poly: List[Tuple[float, float]],
) -> Tuple[float, float, Tuple[float, float], Tuple[float, float]]:
    pts_xy = [latlon_to_xy_m(lat, lon, ref_lat, ref_lon) for lat, lon in poly]
    tx_pt, ty_pt = latlon_to_xy_m(target_lat, target_lon, ref_lat, ref_lon)

    best_perp = float("inf")
    best_along = 0.0
    best_tangent = (1.0, 0.0)
    best_proj = (0.0, 0.0)
    cum_len = 0.0

    for i in range(len(pts_xy) - 1):
        ax, ay = pts_xy[i]
        bx, by = pts_xy[i + 1]
        dx, dy = bx - ax, by - ay
        seg_len_sq = dx * dx + dy * dy
        seg_len = math.sqrt(seg_len_sq)
        if seg_len_sq == 0:
            continue
        t = max(0.0, min(1.0, ((tx_pt - ax) * dx + (ty_pt - ay) * dy) / seg_len_sq))
        proj_x = ax + t * dx
        proj_y = ay + t * dy
        perp = math.hypot(tx_pt - proj_x, ty_pt - proj_y)
        if perp < best_perp:
            best_perp = perp
            best_along = cum_len + t * seg_len
            best_tangent = (dx / seg_len, dy / seg_len)
            best_proj = (proj_x, proj_y)
        cum_len += seg_len

    return best_along, best_perp, best_tangent, best_proj


def compute_universal_address(
    tmpl: Dict[str, Any],
    prop_lat: float,
    prop_lon: float,
    nearest_road: Optional[Tuple[float, float]] = None,
    unit_str: str = "",
    left_parity: str = "ODD",
    step_m: float = 1.0,
) -> Dict[str, Any]:
    city = str(tmpl.get("city", "Dhangadhi")).strip()
    addr_type = str(tmpl.get("type", "Permanent, Street")).strip()
    ref_name = str(tmpl.get("ref_name", "Ref")).strip()
    street_loc = str(tmpl.get("street_loc", "Main Rd")).strip()
    ref_lat = float(tmpl["ref_lat"])
    ref_lon = float(tmpl["ref_lon"])
    poly = tmpl.get("polyline") or []

    suffix = street_loc.rsplit(" ", 1)[-1] if " " in street_loc else ""
    dir_char = suffix if suffix in {"N", "S", "E", "W"} else "E"

    # Separate road anchor vs property entrance if off-road walk > 1m
    if nearest_road is not None:
        road_lat, road_lon = nearest_road
        off_road_walk_m = haversine_m(road_lat, road_lon, prop_lat, prop_lon)
        is_off_road = off_road_walk_m > 1.0
    else:
        road_lat, road_lon = prop_lat, prop_lon
        off_road_walk_m = 0.0
        is_off_road = False

    straight_to_road_m = haversine_m(ref_lat, ref_lon, road_lat, road_lon)
    rx_m, ry_m = latlon_to_xy_m(road_lat, road_lon, ref_lat, ref_lon)

    if len(poly) >= 2:
        road_dist_m, perp_offset_m, tangent, proj_xy = along_polyline_distance_and_tangent(
            ref_lat, ref_lon, road_lat, road_lon, poly
        )
        vx, vy = rx_m - proj_xy[0], ry_m - proj_xy[1]
        tx, ty = tangent
        dist_method = "curved_road_polyline"
    else:
        road_dist_m = straight_to_road_m
        tx, ty = corridor_unit_vector(dir_char)
        vx, vy = rx_m, ry_m
        perp_offset_m = abs(tx * vy - ty * vx)
        dist_method = "straight_proximity"

    cross_road = tx * vy - ty * vx
    side = "Left" if cross_road >= 0 else "Right"
    right_parity = "EVEN" if left_parity.upper() == "ODD" else "ODD"
    parity = left_parity.upper() if side == "Left" else right_parity
    road_num = apply_parity(road_dist_m, parity, step_m=step_m)

    if is_off_road:
        px_m, py_m = latlon_to_xy_m(prop_lat, prop_lon, ref_lat, ref_lon)
        norm_r = math.hypot(rx_m, ry_m)
        w_tx, w_ty = (rx_m / norm_r, ry_m / norm_r) if norm_r > 0 else (tx, ty)
        walk_cross = w_tx * (py_m - ry_m) - w_ty * (px_m - rx_m)
        walk_side = "L" if walk_cross >= 0 else "R"
        walk_m = max(1, int(round(off_road_walk_m)))
        base_code = f"{road_num}-{walk_m}{walk_side}"
        mode = "combo_off_road"
    else:
        walk_side = None
        walk_m = 0
        base_code = f"{road_num}-{dir_char}"
        mode = "proximity_rural" if "Proximity" in addr_type or nearest_road is None else "street_corridor"

    clean_unit = unit_str.strip()
    code = f"{base_code}-{clean_unit}" if clean_unit else base_code
    formatted_address = f"{code}, {street_loc}, {city} (Ref: {ref_name})"
    prop_url = f"https://www.google.com/maps?q={prop_lat:.6f},{prop_lon:.6f}"
    road_url = f"https://www.google.com/maps?q={road_lat:.6f},{road_lon:.6f}"

    return {
        "city": city,
        "type": addr_type,
        "mode": mode,
        "dist_method": dist_method,
        "reference_point": ref_name,
        "street_or_locality": street_loc,
        "code": code,
        "formatted_address": formatted_address,
        "road_dist_m": round(road_dist_m, 1),
        "straight_to_road_m": round(straight_to_road_m, 1),
        "off_road_walk_m": round(off_road_walk_m, 1),
        "walk_side": walk_side,
        "perp_offset_m": round(perp_offset_m, 1),
        "side": side,
        "parity": parity,
        "prop_lat": round(prop_lat, 6),
        "prop_lon": round(prop_lon, 6),
        "road_lat": round(road_lat, 6),
        "road_lon": round(road_lon, 6),
        "google_maps_pin": prop_url,
        "nearest_road_pin": road_url,
    }


# ---------------------------------------------------------------------------
# Default Multi-City Nepal Templates (Dhangadhi, Kathmandu, Lalitpur, Bharatpur, Lumle, Namchhe)
# ---------------------------------------------------------------------------
DEFAULT_TEMPLATES: List[Dict[str, Any]] = [
    {
        "city": "Dhangadhi",
        "type": "Permanent, Street",
        "ref_name": "H14&NHOS",
        "street_loc": "Mahakali Highway E",
        "ref_lat": 28.7045508506327,
        "ref_lon": 80.5657528875662,
        "polyline": [],
    },
    {
        "city": "Dhangadhi",
        "type": "Permanent, Street",
        "ref_name": "H14&NHOS",
        "street_loc": "Mahakali Highway S",
        "ref_lat": 28.7045508506327,
        "ref_lon": 80.5657528875662,
        "polyline": [
            (28.7045508506327, 80.5657528875662),
            (28.7012, 80.5618),
            (28.6978, 80.5582),
            (28.695396, 80.555594),
            (28.694157, 80.553875),
        ],
    },
    {
        "city": "Kathmandu",
        "type": "Permanent, Street",
        "ref_name": "Ramshah Path & Bag Bazar",
        "street_loc": "Ramshah Path N",
        "ref_lat": 27.710206,
        "ref_lon": 85.322143,
        "polyline": [],
    },
    {
        "city": "Kathmandu",
        "type": "Permanent, Street",
        "ref_name": "Ramshah Path & Bag Bazar",
        "street_loc": "Bagbazaar E",
        "ref_lat": 27.710206,
        "ref_lon": 85.322143,
        "polyline": [],
    },
    {
        "city": "Kathmandu",
        "type": "Permanent, Street",
        "ref_name": "Dakchhinkali Road & TU Rd",
        "street_loc": "TU Rd",
        "ref_lat": 27.678710,
        "ref_lon": 85.297152,
        "polyline": [],
    },
    {
        "city": "Lalitpur",
        "type": "Permanent, Street",
        "ref_name": "NH39&KantilokPath",
        "street_loc": "Kantilok  Path",
        "ref_lat": 27.657869,
        "ref_lon": 85.322504,
        "polyline": [],
    },
    {
        "city": "Bharatpur",
        "type": "Permanent, Street",
        "ref_name": "Mini Ring Rd & Bypass Rd",
        "street_loc": "Mini Ring Rd",
        "ref_lat": 27.700737,
        "ref_lon": 84.441168,
        "polyline": [],
    },
    {
        "city": "Lumle",
        "type": "Temporary, Proximity",
        "ref_name": "Lumle center",
        "street_loc": "Lumle village",
        "ref_lat": 28.371163,
        "ref_lon": 83.825491,
        "polyline": [],
    },
    {
        "city": "Namchhe bazaar",
        "type": "Temporary, Proximity",
        "ref_name": "Namchhe Bazaar center",
        "street_loc": "Namchche bazaar",
        "ref_lat": 27.804349469279547,
        "ref_lon": 86.71047643332767,
        "polyline": [],
    },
]

# ---------------------------------------------------------------------------
# Session State Initialization
# ---------------------------------------------------------------------------
if "templates" not in st.session_state:
    st.session_state.templates = [dict(t) for t in DEFAULT_TEMPLATES]
if "prop_lat" not in st.session_state:
    st.session_state.prop_lat = 27.705480
if "prop_lon" not in st.session_state:
    st.session_state.prop_lon = 85.320755
if "road_lat" not in st.session_state:
    st.session_state.road_lat = 27.705679
if "road_lon" not in st.session_state:
    st.session_state.road_lon = 85.320608
if "use_separate_road_pt" not in st.session_state:
    st.session_state.use_separate_road_pt = True
if "registry" not in st.session_state:
    st.session_state.registry = []
if "curve_draft" not in st.session_state:
    st.session_state.curve_draft = []

# ---------------------------------------------------------------------------
# Sidebar: Settings & CSV Batch / Template Loader
# ---------------------------------------------------------------------------
with st.sidebar:
    st.header("Universal Addressing Settings")
    left_parity = st.selectbox("Left Side of Corridor Parity", ["ODD", "EVEN"], index=0)
    step_m = st.selectbox("Distance Step (meters)", [1.0, 2.0, 5.0, 10.0], index=0)
    click_mode = st.radio(
        "Map Click Action",
        [
            "Set Property / Home Pin",
            "Set Nearest Road Point Pin",
            "Append Waypoint to Curved Road Draft",
        ],
    )

    st.divider()
    st.subheader("Load nepal_map.csv or Template CSV")
    uploaded = st.file_uploader("Upload CSV (nepal_map.csv)", type=["csv"])
    if uploaded is not None:
        try:
            imp_df = pd.read_csv(uploaded)
            imp_df.columns = [c.strip() for c in imp_df.columns]
            new_tmpls = []
            seen_keys = set()
            batch_rows = []

            for _, row in imp_df.iterrows():
                city = str(row.get("City", "Dhangadhi")).strip()
                atype = str(row.get("Type", "Permanent, Street")).strip()
                ref_name = str(row["Reference point"]).strip()
                street_loc = str(row["Street ot locality name"]).strip()
                rlat, rlon = parse_pt(row["Google address to reference point"])
                poly = parse_polyline(row.get("Road polyline", ""), (rlat, rlon))

                key = (city, ref_name, street_loc, atype)
                tmpl_obj = {
                    "city": city,
                    "type": atype,
                    "ref_name": ref_name,
                    "street_loc": street_loc,
                    "ref_lat": rlat,
                    "ref_lon": rlon,
                    "polyline": poly,
                }
                if key not in seen_keys:
                    seen_keys.add(key)
                    new_tmpls.append(tmpl_obj)

                if "Property google point" in row and pd.notna(row["Property google point"]):
                    plat, plon = parse_pt(row["Property google point"])
                    nroad = parse_pt(row.get("Nearest Road Point"))
                    batch_rows.append(
                        compute_universal_address(
                            tmpl_obj,
                            plat,
                            plon,
                            nearest_road=nroad,
                            left_parity=left_parity,
                            step_m=step_m,
                        )
                    )

            if new_tmpls:
                st.session_state.templates = new_tmpls
            if batch_rows:
                st.session_state.registry = batch_rows
                st.success(f"Loaded {len(new_tmpls)} templates and generated {len(batch_rows)} addresses.")
        except Exception as exc:
            st.error(f"CSV parse error: {exc}")

# ---------------------------------------------------------------------------
# Main Header & Tabs
# ---------------------------------------------------------------------------
st.title("Nepal Universal GeoAddress Studio")
st.caption(
    "Supports urban street corridors, off-road combo addresses ([Road_m]-[Walk_m][L/R]) via Nearest Road Point, and rural/proximity reference numbering."
)

tab_gen, tab_muni = st.tabs(["Interactive Map Generator", "Municipal Templates & Batch Registry"])

with tab_gen:
    col_map, col_panel = st.columns([1.45, 1.0], gap="medium")

    with col_panel:
        cities = sorted({t.get("city", "Dhangadhi") for t in st.session_state.templates})
        sel_city = st.selectbox("City / Municipality", cities)
        city_indices = [
            i for i, t in enumerate(st.session_state.templates) if t.get("city", "Dhangadhi") == sel_city
        ]
        sel_global_idx = st.selectbox(
            "Reference Corridor / Locality",
            city_indices,
            format_func=lambda i: f"{st.session_state.templates[i]['street_loc']} [Ref: {st.session_state.templates[i]['ref_name']}]",
        )
        active_tmpl = st.session_state.templates[sel_global_idx]

        p1, p2 = st.columns(2)
        with p1:
            m_plat = st.number_input(
                "Property Latitude", value=float(st.session_state.prop_lat), format="%.6f", step=0.00005
            )
        with p2:
            m_plon = st.number_input(
                "Property Longitude", value=float(st.session_state.prop_lon), format="%.6f", step=0.00005
            )
        if abs(m_plat - st.session_state.prop_lat) > 1e-7 or abs(m_plon - st.session_state.prop_lon) > 1e-7:
            st.session_state.prop_lat = m_plat
            st.session_state.prop_lon = m_plon

        use_sep = st.checkbox(
            "Off-Street / Dense Alley Mode (use separate Nearest Road Point for combo address)",
            value=bool(st.session_state.use_separate_road_pt),
        )
        st.session_state.use_separate_road_pt = use_sep

        nearest_road_tuple: Optional[Tuple[float, float]] = None
        if use_sep:
            r1, r2 = st.columns(2)
            with r1:
                m_rlat = st.number_input(
                    "Nearest Road Lat", value=float(st.session_state.road_lat), format="%.6f", step=0.00005
                )
            with r2:
                m_rlon = st.number_input(
                    "Nearest Road Lon", value=float(st.session_state.road_lon), format="%.6f", step=0.00005
                )
            if abs(m_rlat - st.session_state.road_lat) > 1e-7 or abs(m_rlon - st.session_state.road_lon) > 1e-7:
                st.session_state.road_lat = m_rlat
                st.session_state.road_lon = m_rlon
            nearest_road_tuple = (st.session_state.road_lat, st.session_state.road_lon)

        unit_str = st.text_input("Optional Unit / Floor / Gate Suffix", placeholder="e.g., 1B, GF, Flat-3")

        calc = compute_universal_address(
            active_tmpl,
            st.session_state.prop_lat,
            st.session_state.prop_lon,
            nearest_road=nearest_road_tuple,
            unit_str=unit_str,
            left_parity=left_parity,
            step_m=step_m,
        )

        st.subheader("Generated Universal Address")
        st.success(f"**{calc['formatted_address']}**")

        k1, k2, k3 = st.columns(3)
        k1.metric("Road Dist", f"{calc['road_dist_m']} m")
        k2.metric("Walk Offset", f"{calc['off_road_walk_m']} m" if calc["walk_side"] is None else f"{calc['off_road_walk_m']} m ({calc['walk_side']})")
        k3.metric("Corridor Side", f"{calc['side']} ({calc['parity']})")

        st.caption(f"Mode: `{calc['mode']}` • Distance Basis: `{calc['dist_method']}`")
        st.markdown(f"- **Property Pin:** [{calc['google_maps_pin']}]({calc['google_maps_pin']})")
        if calc["mode"] == "combo_off_road":
            st.markdown(f"- **Nearest Road Pin:** [{calc['nearest_road_pin']}]({calc['nearest_road_pin']})")

        sos_lines = [
            "EMERGENCY / DISPATCH ADDRESS:",
            f"Address: {calc['formatted_address']}",
            f"Mode: {calc['mode']} | Side: {calc['side']} ({calc['parity']})",
            f"Property Pin: {calc['google_maps_pin']}",
        ]
        if calc["mode"] == "combo_off_road":
            sos_lines.append(f"Nearest Road Pin: {calc['nearest_road_pin']}")
        st.text_area("Copyable Dispatch / SMS Summary", value="\n".join(sos_lines), height=115)

        if st.button("Save to Registry", type="primary", use_container_width=True):
            st.session_state.registry.insert(0, dict(calc))
            st.toast(f"Saved: {calc['formatted_address']}")

    with col_map:
        fmap = folium.Map(
            location=[st.session_state.prop_lat, st.session_state.prop_lon],
            zoom_start=16,
            control_scale=True,
        )

        # Reference node marker
        folium.Marker(
            location=[active_tmpl["ref_lat"], active_tmpl["ref_lon"]],
            popup=f"Reference: {active_tmpl['ref_name']}",
            tooltip=f"Ref: {active_tmpl['ref_name']}",
            icon=folium.Icon(color="blue", icon="flag"),
        ).add_to(fmap)

        # Curved road polyline or direct line
        if active_tmpl.get("polyline") and len(active_tmpl["polyline"]) >= 2:
            folium.PolyLine(
                locations=active_tmpl["polyline"],
                color="#0f6cbd",
                weight=5,
                opacity=0.85,
                tooltip=f"Curved Road: {active_tmpl['street_loc']}",
            ).add_to(fmap)
        else:
            target_for_line = nearest_road_tuple if nearest_road_tuple else (st.session_state.prop_lat, st.session_state.prop_lon)
            folium.PolyLine(
                locations=[
                    [active_tmpl["ref_lat"], active_tmpl["ref_lon"]],
                    [target_for_line[0], target_for_line[1]],
                ],
                color="#475569",
                weight=3,
                dash_array="6,6",
                tooltip="Reference to Road/Proximity Line",
            ).add_to(fmap)

        # Nearest Road Point marker & walk connector for combo off-road addresses
        if nearest_road_tuple is not None:
            folium.Marker(
                location=[nearest_road_tuple[0], nearest_road_tuple[1]],
                popup=f"Nearest Road Point ({calc['road_dist_m']}m from ref)",
                tooltip="Nearest Road Point",
                icon=folium.Icon(color="orange", icon="road"),
            ).add_to(fmap)
            folium.PolyLine(
                locations=[
                    [nearest_road_tuple[0], nearest_road_tuple[1]],
                    [st.session_state.prop_lat, st.session_state.prop_lon],
                ],
                color="#d97706",
                weight=3,
                dash_array="4,4",
                tooltip=f"Walk Offset: {calc['off_road_walk_m']}m",
            ).add_to(fmap)

        # Property marker
        folium.Marker(
            location=[st.session_state.prop_lat, st.session_state.prop_lon],
            popup=calc["formatted_address"],
            tooltip=f"Property: {calc['code']}",
            icon=folium.Icon(color="red", icon="home"),
        ).add_to(fmap)

        if st.session_state.curve_draft:
            folium.PolyLine(
                locations=st.session_state.curve_draft,
                color="#16a34a",
                weight=4,
                tooltip="Curved Road Draft",
            ).add_to(fmap)

        map_state = st_folium(fmap, height=560, width="100%", key="nepal_universal_map")

        if map_state and map_state.get("last_clicked"):
            clat = map_state["last_clicked"]["lat"]
            clon = map_state["last_clicked"]["lng"]
            if click_mode == "Set Property / Home Pin":
                if abs(clat - st.session_state.prop_lat) > 1e-7 or abs(clon - st.session_state.prop_lon) > 1e-7:
                    st.session_state.prop_lat = clat
                    st.session_state.prop_lon = clon
                    st.rerun()
            elif click_mode == "Set Nearest Road Point Pin":
                st.session_state.use_separate_road_pt = True
                if abs(clat - st.session_state.road_lat) > 1e-7 or abs(clon - st.session_state.road_lon) > 1e-7:
                    st.session_state.road_lat = clat
                    st.session_state.road_lon = clon
                    st.rerun()
            elif click_mode == "Append Waypoint to Curved Road Draft":
                if not st.session_state.curve_draft or (
                    abs(clat - st.session_state.curve_draft[-1][0]) > 1e-7
                    or abs(clon - st.session_state.curve_draft[-1][1]) > 1e-7
                ):
                    st.session_state.curve_draft.append((clat, clon))
                    st.rerun()

with tab_muni:
    m_left, m_right = st.columns([1.0, 1.3], gap="medium")

    with m_left:
        st.subheader("Add Municipal Reference / Road Template")
        t_city = st.text_input("City / Municipality", value="Kathmandu")
        t_ref = st.text_input("Reference Point Name", value="New Road Gate")
        t_street = st.text_input("Street / Locality + Direction", value="New Road E")
        t_type = st.selectbox("Type", ["Permanent, Street", "Temporary, Proximity"])
        t_ref_pt = st.text_input("Reference Point Lat, Lon", value="27.704200, 85.313500")
        draft_txt = "; ".join(f"{lat:.6f},{lon:.6f}" for lat, lon in st.session_state.curve_draft)
        t_poly = st.text_area("Optional Curved Road Polyline (lat,lon; lat,lon)", value=draft_txt, height=85)

        c_b1, c_b2 = st.columns(2)
        with c_b1:
            if st.button("Clear Draft Curve", use_container_width=True):
                st.session_state.curve_draft = []
                st.rerun()
        with c_b2:
            if st.button("Save Template", type="primary", use_container_width=True):
                try:
                    rlat, rlon = parse_pt(t_ref_pt)
                    poly = parse_polyline(t_poly, (rlat, rlon))
                    st.session_state.templates.append(
                        {
                            "city": t_city.strip(),
                            "type": t_type,
                            "ref_name": t_ref.strip(),
                            "street_loc": t_street.strip(),
                            "ref_lat": rlat,
                            "ref_lon": rlon,
                            "polyline": poly,
                        }
                    )
                    st.session_state.curve_draft = []
                    st.success(f"Added {t_street} ({t_city})")
                    st.rerun()
                except Exception as exc:
                    st.error(f"Error adding template: {exc}")

    with m_right:
        st.subheader(f"Address Registry ({len(st.session_state.registry)} records)")
        if st.session_state.registry:
            reg_df = pd.DataFrame(st.session_state.registry)
            st.dataframe(reg_df, use_container_width=True, height=340)

            csv_out = io.StringIO()
            reg_df.to_csv(csv_out, index=False)
            st.download_button(
                "Download Registry CSV",
                data=csv_out.getvalue(),
                file_name="nepal_universal_registry.csv",
                mime="text/csv",
            )
            st.download_button(
                "Download Registry JSON",
                data=json.dumps(st.session_state.registry, indent=2),
                file_name="nepal_universal_registry.json",
                mime="application/json",
            )
        else:
            st.info("Upload `nepal_map.csv` in the sidebar or save addresses from the map tab.")
