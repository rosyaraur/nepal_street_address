import pandas as pd
import streamlit as st
from geoaddress_engine import assign_batch_addresses

st.set_page_config(page_title="Nepal Geo-Addressing Engine (v3.2)", layout="wide")
st.title("Universal Reference-Anchored Geo-Addressing Engine (v3.2)")
st.caption("Option A: Direction-of-Travel Parity per Carriageway • Auto City-Center Ref Direction (N/NE/E/SE/S/SW/W/NW) • Master Deduplication (+2m)")

with st.sidebar:
    st.header("Numbering Rules (Option A)")
    walk_thresh = st.slider(
        "Off-Street Walk Threshold (m)",
        min_value=1,
        max_value=25,
        value=5,
        help="Walk distances below this threshold omit the secondary walk code.",
    )
    custom_center_raw = st.text_area(
        "Optional City Center Overrides (one per line: City = lat, lon)",
        value="",
        placeholder="Dhangadhi = 28.7045, 80.5665\nKathmandu = 27.7050, 85.3180",
        help="Leave blank to auto-compute each city's center from registered reference points.",
    )

custom_centers = {}
if custom_center_raw.strip():
    for line in custom_center_raw.strip().splitlines():
        if "=" in line:
            k, v = line.split("=", 1)
            custom_centers[k.strip()] = v.strip()

col1, col2, col3 = st.columns(3)
with col1:
    f_streets = st.file_uploader("1. Street References Master (CSV)", type=["csv"])
with col2:
    f_master = st.file_uploader("2. Address Master Book (CSV)", type=["csv"])
with col3:
    f_batch = st.file_uploader("3. New Addresses Batch (CSV)", type=["csv"])

if f_streets and f_master and f_batch:
    s_df = pd.read_csv(f_streets)
    m_df = pd.read_csv(f_master)
    b_df = pd.read_csv(f_batch)

    reg_out, master_out, batch_out, updated_master = assign_batch_addresses(
        s_df, m_df, b_df, walk_threshold_m=walk_thresh, custom_city_centers=custom_centers
    )
    st.success(
        f"Processed {len(batch_out)} batch records against {len(master_out)} master records "
        f"(Total: {len(updated_master)})."
    )

    tab1, tab2, tab3, tab4 = st.tabs([
        "New Batch Output",
        "Updated Master Book",
        "Initial Master Book",
        "Normalized Street Registry",
    ])
    with tab1:
        st.dataframe(batch_out, use_container_width=True)
        st.download_button("Download New Batch Output CSV", batch_out.to_csv(index=False), "New_Addresses_Batch_Output_v3.2.csv", "text/csv")
    with tab2:
        st.dataframe(updated_master, use_container_width=True)
        st.download_button("Download Updated Master Book CSV", updated_master.to_csv(index=False), "Address_Master_Book_Updated_v3.2.csv", "text/csv")
    with tab3:
        st.dataframe(master_out, use_container_width=True)
    with tab4:
        st.dataframe(reg_out.drop(columns=["_start_pt", "_end_pt", "_city_center_pt"]), use_container_width=True)
