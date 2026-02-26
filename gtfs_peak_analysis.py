"""
SEPTA Bus: Rush-Hour Wait Time Analysis
========================================
Audience : General public transit riders
Question : Did service cuts lengthen rush-hour waits? Did service recover?
Metric   : Minutes between buses during AM rush (6-9 am) & PM rush (4-7 pm)
Feeds    : Spring 2025 (baseline) → Cut → School Restore → After Cut
"""

import io
import zipfile
import warnings
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.patches as mpatches
import matplotlib.ticker as mticker
from matplotlib.colors import TwoSlopeNorm
import seaborn as sns

warnings.filterwarnings("ignore")

# ── 0. Settings ───────────────────────────────────────────────────────────────

PEAK_WINDOW = 180        # minutes in each peak window
AM_S, AM_E  = 6, 9      # AM rush  6:00 – 9:00
PM_S, PM_E  = 16, 19    # PM rush  16:00 – 19:00
MAX_HW      = 90         # cap displayed headway (min)

BASE_DIR = Path("/Users/zhanchaoyang/Desktop/gtfs-comparison")
OUT_DIR  = BASE_DIR / "output"
OUT_DIR.mkdir(exist_ok=True)

FEED_ORDER = ["Spring 2025", "Cut", "School Restore", "After Cut"]

FEED_FILES = {
    "Spring 2025":    BASE_DIR / "spring-2025.zip",
    "Cut":            BASE_DIR / "cut.zip",
    "School Restore": BASE_DIR / "school-restore.zip",
    "After Cut":      BASE_DIR / "after-cut.zip",
}

FEED_LABELS = {
    "Spring 2025":    "Spring 2025\n(Baseline)",
    "Cut":            "After Cuts\nImplemented",
    "School Restore": "School Year\nRestored",
    "After Cut":      "Current\nSchedule",
}

FEED_COLORS = {
    "Spring 2025":    "#1565C0",
    "Cut":            "#B71C1C",
    "School Restore": "#E65100",
    "After Cut":      "#1B5E20",
}

AM_PERIOD = "AM Rush\n(6-9 am)"
PM_PERIOD = "PM Rush\n(4-7 pm)"
PERIODS   = [AM_PERIOD, PM_PERIOD]

# ── 1. Region assignment ──────────────────────────────────────────────────────

REGIONS = [
    # (lat_min, lat_max, lon_min, lon_max, label)
    (39.930, 39.978, -75.210, -75.110, "Center City"),
    (39.870, 39.930, -75.250, -75.095, "South Philadelphia"),
    (39.920, 39.978, -75.310, -75.210, "West Philadelphia"),
    (39.978, 40.065, -75.215, -75.110, "North Philadelphia"),
    (39.960, 40.145, -75.110, -74.940, "Northeast Philadelphia"),
    (39.960, 40.145, -75.320, -75.215, "Northwest Philadelphia"),
    (39.800, 39.960, -99.000, -75.280, "Delaware County"),
    (40.060, 40.340, -75.620, -75.160, "Montgomery County"),
    (40.000, 40.145, -99.000, -75.400, "Chester County"),
    (40.140, 99.000, -75.300, -74.900, "Bucks County"),
]


def assign_regions(lat: pd.Series, lon: pd.Series) -> pd.Series:
    """Vectorised region assignment from lat/lon."""
    result = pd.Series("Other", index=lat.index)
    for lat_min, lat_max, lon_min, lon_max, name in REGIONS:
        mask = (lat >= lat_min) & (lat < lat_max) & (lon >= lon_min) & (lon < lon_max)
        result[mask] = name
    return result


# ── 2. GTFS loader ────────────────────────────────────────────────────────────

def load_bus_gtfs(outer_zip_path: Path, label: str) -> dict:
    """Read bus GTFS tables from a nested zip (outer → google_bus.zip)."""
    print(f"  Loading {label} …")
    tables = {}
    needed = ["routes", "trips", "stop_times", "stops", "calendar"]

    with zipfile.ZipFile(outer_zip_path, "r") as outer:
        bus_names = [
            n for n in outer.namelist()
            if "bus" in n.lower() and n.endswith(".zip") and "__MACOSX" not in n
        ]
        if not bus_names:
            raise ValueError(f"No bus zip found inside {outer_zip_path}")

        with outer.open(bus_names[0]) as fh:
            bus_bytes = io.BytesIO(fh.read())

        with zipfile.ZipFile(bus_bytes, "r") as inner:
            stem_map = {
                Path(n).stem: n for n in inner.namelist()
                if n.endswith(".txt") and "__MACOSX" not in n
            }
            for tbl in needed:
                if tbl in stem_map:
                    with inner.open(stem_map[tbl]) as fh:
                        tables[tbl] = pd.read_csv(fh, dtype=str, low_memory=False)
                else:
                    tables[tbl] = pd.DataFrame()

    return tables


# ── 3. Peak-hour headway calculator ──────────────────────────────────────────

def parse_hours(series: pd.Series) -> pd.Series:
    """HH:MM:SS → decimal hours (GTFS times can exceed 24:00).
    Strips leading/trailing whitespace first (some SEPTA feeds have leading spaces).
    """
    parts = series.str.strip().str.extract(r"^(\d+):(\d+)", expand=True).astype(float)
    return parts[0] + parts[1] / 60.0


def calc_peak_headways(tables: dict, label: str) -> pd.DataFrame:
    """Return avg AM and PM peak headway per route for one feed."""
    print(f"  Headways: {label}")

    # Weekday service IDs (Mon–Fri all = 1)
    cal = tables["calendar"].copy()
    day_cols = ["monday", "tuesday", "wednesday", "thursday", "friday"]
    for c in day_cols:
        cal[c] = pd.to_numeric(cal[c], errors="coerce").fillna(0).astype(int)
    wk_svc = set(cal[cal[day_cols].min(axis=1) == 1]["service_id"])

    trips = tables["trips"]
    wk_trips = trips[trips["service_id"].isin(wk_svc)][
        ["trip_id", "route_id", "direction_id"]
    ]
    wk_ids = set(wk_trips["trip_id"])

    # First stop (sequence == 1) of each weekday trip — fast filter
    st = tables["stop_times"].copy()
    st["stop_sequence"] = pd.to_numeric(st["stop_sequence"], errors="coerce")
    first = st[(st["stop_sequence"] == 1) & st["trip_id"].isin(wk_ids)].copy()

    first["dep_h"] = parse_hours(first["departure_time"])
    am_mask = (first["dep_h"] >= AM_S) & (first["dep_h"] < AM_E)
    pm_mask = (first["dep_h"] >= PM_S) & (first["dep_h"] < PM_E)
    peak = first[am_mask | pm_mask].copy()
    peak["period"] = np.where(peak["dep_h"] < 12, AM_PERIOD, PM_PERIOD)

    peak = peak.merge(wk_trips, on="trip_id", how="inner")

    # Headway = window_length / n_trips per route × direction × period
    counts = (
        peak.groupby(["route_id", "direction_id", "period"])
        .size()
        .reset_index(name="n_trips")
    )
    counts["headway_min"] = PEAK_WINDOW / counts["n_trips"]

    # Average across directions
    hw = counts.groupby(["route_id", "period"])["headway_min"].mean().reset_index()
    hw["feed"] = label
    return hw


# ── 4. Route → region mapping ─────────────────────────────────────────────────

def get_route_regions(all_tables: dict) -> pd.DataFrame:
    """Compute each route's geographic centroid; assign to a region."""
    frames = []
    for label, tables in all_tables.items():
        st    = tables["stop_times"][["trip_id", "stop_id"]].drop_duplicates()
        tr    = tables["trips"][["trip_id", "route_id"]].drop_duplicates()
        stops = tables["stops"][["stop_id", "stop_lat", "stop_lon"]].copy()
        stops["stop_lat"] = pd.to_numeric(stops["stop_lat"], errors="coerce")
        stops["stop_lon"] = pd.to_numeric(stops["stop_lon"], errors="coerce")

        merged = st.merge(tr, on="trip_id").merge(stops, on="stop_id")
        centroids = (
            merged.groupby("route_id")
            .agg(route_lat=("stop_lat", "median"), route_lon=("stop_lon", "median"))
            .reset_index()
        )
        centroids["feed_src"] = label
        frames.append(centroids)

    all_c = pd.concat(frames, ignore_index=True)
    all_c["feed_order"] = pd.Categorical(all_c["feed_src"], categories=FEED_ORDER, ordered=True)
    all_c = (
        all_c.sort_values("feed_order")
        .drop_duplicates("route_id", keep="first")
        .drop(columns=["feed_order", "feed_src"])
        .reset_index(drop=True)
    )
    all_c["region"] = assign_regions(all_c["route_lat"], all_c["route_lon"])
    return all_c


# ── 5. Load & compute ─────────────────────────────────────────────────────────

print("Loading GTFS bus feeds …")
all_tables = {lbl: load_bus_gtfs(path, lbl) for lbl, path in FEED_FILES.items()}

print("\nComputing peak-hour headways …")
hw_all = pd.concat(
    [calc_peak_headways(tbl, lbl) for lbl, tbl in all_tables.items()],
    ignore_index=True,
)
hw_all["feed"] = pd.Categorical(hw_all["feed"], categories=FEED_ORDER, ordered=True)

print("Assigning regions …")
route_regions = get_route_regions(all_tables)

# Join and clean
hw = hw_all.merge(route_regions, on="route_id", how="left")
hw = hw[hw["region"].notna() & (hw["region"] != "Other")].copy()
hw["headway_disp"] = hw["headway_min"].clip(upper=MAX_HW)

# Delta vs Spring 2025 baseline
baseline = hw[hw["feed"] == "Spring 2025"][
    ["route_id", "period", "headway_min"]
].rename(columns={"headway_min": "base_hw"})

hw_delta = (
    hw[hw["feed"] != "Spring 2025"]
    .merge(baseline, on=["route_id", "period"], how="inner")
)
hw_delta["delta_min"]  = hw_delta["headway_min"] - hw_delta["base_hw"]
hw_delta["recovered"]  = hw_delta["delta_min"] <= 2   # within 2 min = "restored"

# Route names (for labels in P5)
route_names = pd.concat(
    [t["routes"][["route_id", "route_short_name"]] for t in all_tables.values()]
).drop_duplicates("route_id")

# ── 6. Shared plot style ──────────────────────────────────────────────────────

plt.rcParams.update({
    "figure.facecolor":   "white",
    "axes.facecolor":     "white",
    "axes.grid":          True,
    "grid.alpha":         0.30,
    "grid.color":         "#CCCCCC",
    "axes.spines.top":    False,
    "axes.spines.right":  False,
    "font.family":        "sans-serif",
    "font.size":          11,
    "axes.titlesize":     12,
    "axes.titleweight":   "bold",
    "axes.labelsize":     11,
    "xtick.labelsize":    10,
    "ytick.labelsize":    10,
})

FEED_LEGEND = [
    mpatches.Patch(facecolor=FEED_COLORS[f], label=FEED_LABELS[f].replace("\n", " "))
    for f in FEED_ORDER
]


def save_fig(fname, dpi=150):
    plt.savefig(OUT_DIR / fname, dpi=dpi, bbox_inches="tight", facecolor="white")
    plt.close("all")
    print(f"  Saved: {fname}")


# ─────────────────────────────────────────────────────────────────────────────
# CHART 1 — "How often did buses come during rush hour?"
# Citywide average headway — the headline number
# ─────────────────────────────────────────────────────────────────────────────

city_avg = (
    hw.groupby(["feed", "period"])["headway_min"]
    .mean()
    .reset_index(name="avg_hw")
)
city_avg["feed"] = pd.Categorical(city_avg["feed"], categories=FEED_ORDER, ordered=True)
city_avg = city_avg.sort_values("feed")

fig, axes = plt.subplots(1, 2, figsize=(14, 7), sharey=False)
fig.suptitle(
    "How Often Did Buses Come During Rush Hour?",
    fontsize=16, fontweight="bold", y=1.02,
)
fig.text(
    0.5, 0.97,
    "Average minutes between buses across all SEPTA bus routes.\n"
    "Lower bar = buses came more often = less time standing at the stop.",
    ha="center", va="top", fontsize=11, color="#555555",
)

for ax, period in zip(axes, PERIODS):
    sub = city_avg[city_avg["period"] == period].set_index("feed").reindex(FEED_ORDER)
    xs  = range(len(FEED_ORDER))
    bars = ax.bar(xs, sub["avg_hw"],
                  color=[FEED_COLORS[f] for f in FEED_ORDER],
                  width=0.62, alpha=0.92, zorder=3)

    baseline_val = sub.loc["Spring 2025", "avg_hw"]
    ax.axhline(baseline_val, color="#1565C0", linestyle="--", linewidth=1.6, zorder=4)
    ax.text(0.01, baseline_val + 0.6, "← Spring 2025 baseline",
            transform=ax.get_yaxis_transform(), fontsize=9, color="#1565C0")

    for bar, val in zip(bars, sub["avg_hw"]):
        if pd.notna(val):
            ax.text(bar.get_x() + bar.get_width() / 2, bar.get_height() + 0.8,
                    f"Every\n{val:.0f} min",
                    ha="center", va="bottom", fontsize=11, fontweight="bold")

    ax.set_title(period.replace("\n", " "), fontsize=13)
    ax.set_xticks(xs)
    ax.set_xticklabels([FEED_LABELS[f] for f in FEED_ORDER], fontsize=10)
    ax.set_ylabel("Avg. minutes between buses")
    ax.set_ylim(0, (np.nanmax(sub["avg_hw"]) if not sub["avg_hw"].isna().all() else 60) * 1.28)
    ax.grid(axis="x", alpha=0)
    ax.set_axisbelow(True)

fig.text(0.5, -0.02,
         "Weekday service only.  Dashed line = Spring 2025 baseline.",
         ha="center", fontsize=9, color="#777777")
plt.tight_layout()
save_fig("P1_citywide_rush_hour_wait.png")


# ─────────────────────────────────────────────────────────────────────────────
# CHART 2 — "Which neighborhoods waited the longest?" (AM Rush)
# Regional grouped bars, faceted by neighborhood
# ─────────────────────────────────────────────────────────────────────────────

reg_avg = (
    hw[hw["period"] == AM_PERIOD]
    .groupby(["feed", "region"])["headway_min"]
    .mean()
    .reset_index(name="avg_hw")
)
reg_avg["feed"] = pd.Categorical(reg_avg["feed"], categories=FEED_ORDER, ordered=True)

# Sort regions by their Spring 2025 avg (longest wait first)
_spring_reg = reg_avg[reg_avg["feed"].astype(str) == "Spring 2025"]
region_order = (
    _spring_reg.sort_values("avg_hw", ascending=False)["region"].tolist()
    if not _spring_reg.empty
    else sorted(reg_avg["region"].unique().tolist())
)

n_regions = len(region_order)
n_cols = 3
n_rows = int(np.ceil(n_regions / n_cols))

fig, axes = plt.subplots(n_rows, n_cols, figsize=(15, 4 * n_rows), sharey=False)
axes = axes.flatten()

fig.suptitle("Morning Rush Hour Wait Times by Neighborhood",
             fontsize=16, fontweight="bold", y=1.01)
fig.text(0.5, 0.98,
         "6-9 am weekdays. Lower bar = buses arrive more often.\n"
         "Dashed line = Spring 2025 baseline per neighborhood.",
         ha="center", va="top", fontsize=11, color="#555555")

for i, region in enumerate(region_order):
    ax  = axes[i]
    sub = reg_avg[reg_avg["region"] == region].set_index("feed").reindex(FEED_ORDER)
    xs  = range(len(FEED_ORDER))

    ax.bar(xs, sub["avg_hw"], color=[FEED_COLORS[f] for f in FEED_ORDER],
           width=0.62, alpha=0.9, zorder=3)

    if "Spring 2025" in sub.index and not np.isnan(sub.loc["Spring 2025", "avg_hw"]):
        bval = sub.loc["Spring 2025", "avg_hw"]
        ax.axhline(bval, color="#1565C0", linestyle="--", linewidth=1.3, zorder=4)

    for x, val in zip(xs, sub["avg_hw"]):
        if not np.isnan(val):
            ax.text(x, val + 0.5, f"{val:.0f}", ha="center", va="bottom",
                    fontsize=9, fontweight="bold")

    ax.set_title(region, fontsize=11)
    ax.set_xticks(xs)
    ax.set_xticklabels([FEED_LABELS[f].replace("\n", " ") for f in FEED_ORDER],
                       fontsize=8, rotation=20, ha="right")
    ax.set_ylabel("Min between buses")
    ax.set_ylim(0, (sub["avg_hw"].max() if not sub["avg_hw"].isna().all() else 60) * 1.3)
    ax.set_axisbelow(True)
    ax.grid(axis="x", alpha=0)

# Hide unused panels
for j in range(len(region_order), len(axes)):
    axes[j].set_visible(False)

fig.legend(handles=FEED_LEGEND, loc="lower center", ncol=4,
           fontsize=10, frameon=False,
           bbox_to_anchor=(0.5, -0.03))
plt.tight_layout()
save_fig("P2_neighborhood_AM_wait.png")


# ─────────────────────────────────────────────────────────────────────────────
# CHART 3 — "How many extra minutes did cuts add to your wait?"
# Diverging horizontal bars per neighborhood, faceted by feed
# ─────────────────────────────────────────────────────────────────────────────

reg_delta = (
    hw_delta[hw_delta["period"] == AM_PERIOD]
    .groupby(["feed", "region"])["delta_min"]
    .mean()
    .reset_index()
)
reg_delta["feed"] = pd.Categorical(reg_delta["feed"],
                                    categories=FEED_ORDER[1:], ordered=True)
reg_delta = reg_delta.sort_values("feed")

non_baseline_feeds = FEED_ORDER[1:]
fig, axes = plt.subplots(1, 3, figsize=(17, 7), sharey=True)
fig.suptitle("Extra Minutes Added to Your Morning Commute Wait",
             fontsize=16, fontweight="bold", y=1.02)
fig.text(0.5, 0.98,
         "Compared to Spring 2025 baseline. Red = longer wait (worse). Green = less waiting (better).",
         ha="center", va="top", fontsize=11, color="#555555")

for ax, feed in zip(axes, non_baseline_feeds):
    sub = reg_delta[reg_delta["feed"] == feed].copy()
    # Sort by delta_min
    sub = sub.sort_values("delta_min")
    colors = ["#C62828" if v > 0 else "#2E7D32" for v in sub["delta_min"]]

    ax.barh(sub["region"], sub["delta_min"], color=colors, alpha=0.9, height=0.6)
    ax.axvline(0, color="black", linewidth=1.2)

    for _, row in sub.iterrows():
        xpos = row["delta_min"] + (0.3 if row["delta_min"] >= 0 else -0.3)
        ha   = "left" if row["delta_min"] >= 0 else "right"
        ax.text(xpos, row["region"], f"{row['delta_min']:+.1f} min",
                va="center", ha=ha, fontsize=9, fontweight="bold")

    ax.set_title(FEED_LABELS[feed].replace("\n", " "), fontsize=12)
    ax.set_xlabel("Change in min between buses\n(vs Spring 2025)", fontsize=10)
    ax.set_xlim(-18, 28)
    ax.xaxis.set_major_formatter(mticker.FuncFormatter(
        lambda x, _: f"+{int(x)} min" if x > 0 else f"{int(x)} min"))
    ax.grid(axis="y", alpha=0)
    ax.set_axisbelow(True)

fig.text(0.5, -0.02, "AM Rush, 6-9 am weekdays.",
         ha="center", fontsize=9, color="#777777")
plt.tight_layout()
save_fig("P3_extra_wait_by_neighborhood.png")


# ─────────────────────────────────────────────────────────────────────────────
# CHART 4 — "Did the current schedule fully restore service?"
# Scatter: Spring 2025 vs After Cut headway, faceted by region
# ─────────────────────────────────────────────────────────────────────────────

recovery = (
    hw[hw["period"] == AM_PERIOD][["route_id", "feed", "headway_min", "region"]]
    .pivot_table(index=["route_id", "region"], columns="feed",
                 values="headway_min", aggfunc="first")
    .reset_index()
)
recovery.columns.name = None
if "Spring 2025" not in recovery.columns or "After Cut" not in recovery.columns:
    print("  Skipping P4 — missing columns")
else:
    recovery = recovery.dropna(subset=["Spring 2025", "After Cut"])
    recovery["status"] = np.select(
        [
            recovery["After Cut"] <= recovery["Spring 2025"] + 2,
            recovery["After Cut"] <= recovery["Spring 2025"] + 10,
        ],
        ["✔ Restored or Better", "≈ Slightly Worse"],
        default="✘ Still Much Worse",
    )

    STATUS_COLORS = {
        "✔ Restored or Better": "#2E7D32",
        "≈ Slightly Worse":     "#E65100",
        "✘ Still Much Worse":   "#B71C1C",
    }

    n_r   = len(region_order)
    n_c4  = 3
    n_r4  = int(np.ceil(n_r / n_c4))
    fig, axes = plt.subplots(n_r4, n_c4, figsize=(15, 5 * n_r4), sharey=False)
    axes = axes.flatten()

    fig.suptitle("Did the Current Schedule Restore Rush-Hour Service?",
                 fontsize=16, fontweight="bold", y=1.01)
    fig.text(0.5, 0.98,
             "Each dot = one bus route (AM rush, 6-9 am weekdays).\n"
             "Dots on or below the dashed line = service as good or better than Spring 2025.",
             ha="center", va="top", fontsize=11, color="#555555")

    for i, region in enumerate(region_order):
        ax  = axes[i]
        sub = recovery[recovery["region"] == region].copy()
        for status, grp in sub.groupby("status"):
            ax.scatter(grp["Spring 2025"].clip(upper=MAX_HW),
                       grp["After Cut"].clip(upper=MAX_HW),
                       color=STATUS_COLORS.get(status, "grey"),
                       alpha=0.6, s=40, label=status, zorder=3)

        lim = max(sub[["Spring 2025", "After Cut"]].clip(upper=MAX_HW).max().max(), 20)
        ax.plot([0, lim], [0, lim], "--", color="grey", linewidth=1.2, zorder=2)
        ax.text(5, lim * 0.78, "Worse →", color="#B71C1C",
                fontsize=8, fontstyle="italic")
        ax.text(lim * 0.55, 5, "← Restored", color="#2E7D32",
                fontsize=8, fontstyle="italic")

        ax.set_title(region, fontsize=11)
        ax.set_xlabel("Spring 2025 (min between buses)", fontsize=9)
        ax.set_ylabel("After Cut (min between buses)", fontsize=9)
        ax.set_xlim(0, MAX_HW)
        ax.set_ylim(0, MAX_HW)
        ax.set_axisbelow(True)

    for j in range(len(region_order), len(axes)):
        axes[j].set_visible(False)

    legend_patches = [
        mpatches.Patch(facecolor=c, label=s) for s, c in STATUS_COLORS.items()
    ]
    fig.legend(handles=legend_patches, loc="lower center", ncol=3,
               fontsize=10, frameon=False, bbox_to_anchor=(0.5, -0.03))
    fig.text(0.5, -0.06, "Routes capped at 90 min for readability.",
             ha="center", fontsize=9, color="#777777")
    plt.tight_layout()
    save_fig("P4_service_recovery_scatter.png")


# ─────────────────────────────────────────────────────────────────────────────
# CHART 5 — "The routes hit hardest — did they bounce back?"
# Lollipop: top 25 routes by headway increase during Cut
# ─────────────────────────────────────────────────────────────────────────────

top_cut = (
    hw_delta[(hw_delta["feed"] == "Cut") & (hw_delta["period"] == AM_PERIOD)]
    .nlargest(25, "delta_min")
    .merge(route_names, on="route_id", how="left")
)
top_cut["route_label"] = top_cut["route_short_name"].fillna(top_cut["route_id"])
top_cut = top_cut.sort_values("delta_min")

after_vals = (
    hw_delta[
        (hw_delta["feed"] == "After Cut")
        & (hw_delta["period"] == AM_PERIOD)
        & hw_delta["route_id"].isin(top_cut["route_id"])
    ]
    .merge(route_names, on="route_id", how="left")
)
after_vals["route_label"] = after_vals["route_short_name"].fillna(after_vals["route_id"])

lollipop_df = pd.concat(
    [
        top_cut.assign(scenario="After Cuts Implemented"),
        after_vals.assign(scenario="Current Schedule"),
    ]
)
lollipop_df["route_label"] = pd.Categorical(
    lollipop_df["route_label"],
    categories=top_cut["route_label"].tolist(),
    ordered=True,
)

LOLLIPOP_COLORS = {
    "After Cuts Implemented": "#B71C1C",
    "Current Schedule":       "#1B5E20",
}

fig, ax = plt.subplots(figsize=(13, 10))
fig.suptitle("Top 25 Routes Hit Hardest by Cuts — Did They Bounce Back?",
             fontsize=15, fontweight="bold", y=1.01)
fig.text(0.5, 0.98,
         "Extra minutes between buses during AM rush, compared to Spring 2025.\n"
         "Green dot near 0 = service was restored on the current schedule.",
         ha="center", va="top", fontsize=11, color="#555555")

offsets = {"After Cuts Implemented": -0.18, "Current Schedule": 0.18}
for scenario, grp in lollipop_df.groupby("scenario"):
    off   = offsets[scenario]
    color = LOLLIPOP_COLORS[scenario]
    ys    = [grp[grp["route_label"] == r]["delta_min"].values[0]
             if len(grp[grp["route_label"] == r]) > 0 else np.nan
             for r in top_cut["route_label"]]
    for i, (y_val, route) in enumerate(zip(ys, top_cut["route_label"])):
        if not np.isnan(y_val):
            ax.plot([y_val, 0], [i + off, i + off], color=color,
                    linewidth=2, alpha=0.7, solid_capstyle="round")
            ax.plot(y_val, i + off, "o", color=color, markersize=8, alpha=0.9)

ax.axvline(0, color="black", linewidth=1.2)
ax.set_yticks(range(len(top_cut)))
ax.set_yticklabels(top_cut["route_label"].tolist(), fontsize=9)
ax.set_xlabel("Extra minutes between buses (vs Spring 2025)")
ax.xaxis.set_major_formatter(mticker.FuncFormatter(
    lambda x, _: f"+{int(x)} min" if x > 0 else f"{int(x)} min"))
ax.set_axisbelow(True)
ax.grid(axis="x")

legend_patches = [
    mpatches.Patch(facecolor=c, label=s) for s, c in LOLLIPOP_COLORS.items()
]
ax.legend(handles=legend_patches, loc="lower right", fontsize=10, frameon=True)
fig.text(0.5, -0.02,
         "AM Rush 6-9 am, weekdays.  Positive = longer wait than Spring 2025.",
         ha="center", fontsize=9, color="#777777")
plt.tight_layout()
save_fig("P5_top_routes_recovery.png")


# ─────────────────────────────────────────────────────────────────────────────
# CHART 6 — "Rush-Hour Service Report Card"
# Heatmap: neighborhood × feed → colour = avg extra wait vs Spring 2025
# ─────────────────────────────────────────────────────────────────────────────

report = (
    hw_delta[hw_delta["base_hw"].notna()]
    .groupby(["feed", "region", "period"])
    .agg(avg_delta=("delta_min", "mean"))
    .reset_index()
)
report["feed"] = pd.Categorical(report["feed"],
                                 categories=FEED_ORDER[1:], ordered=True)

fig, axes = plt.subplots(1, 2, figsize=(16, 7), sharey=True)
fig.suptitle("Rush-Hour Service Report Card",
             fontsize=16, fontweight="bold", y=1.02)
fig.text(0.5, 0.98,
         "How each neighborhood's wait time changed from Spring 2025.\n"
         "Green = shorter wait (better). Red = longer wait (worse). Number = avg extra minutes.",
         ha="center", va="top", fontsize=11, color="#555555")

vmax = report["avg_delta"].abs().max() * 1.05
norm = TwoSlopeNorm(vmin=-vmax, vcenter=0, vmax=vmax)

for ax, period in zip(axes, PERIODS):
    sub = report[report["period"] == period]
    pivot = (sub.pivot_table(index="region", columns="feed",
                              values="avg_delta", aggfunc="first")
               .reindex(columns=FEED_ORDER[1:])
               .reindex(index=region_order))

    im = ax.imshow(pivot.values, cmap="RdYlGn_r", norm=norm, aspect="auto")

    ax.set_xticks(range(len(FEED_ORDER[1:])))
    ax.set_xticklabels(
        [FEED_LABELS[f].replace("\n", " ") for f in FEED_ORDER[1:]], fontsize=10)
    ax.set_yticks(range(len(region_order)))
    ax.set_yticklabels(region_order, fontsize=10)
    ax.set_title(period.replace("\n", " "), fontsize=12)

    # Annotate cells
    for r_idx in range(pivot.shape[0]):
        for c_idx in range(pivot.shape[1]):
            val = pivot.iloc[r_idx, c_idx]
            if not np.isnan(val):
                sign = "+" if val > 0 else ""
                text_color = "white" if abs(val) > vmax * 0.55 else "black"
                ax.text(c_idx, r_idx, f"{sign}{val:.1f}\nmin",
                        ha="center", va="center", fontsize=9,
                        fontweight="bold", color=text_color, linespacing=1.3)

cbar = fig.colorbar(im, ax=axes, orientation="vertical",
                    fraction=0.02, pad=0.02, shrink=0.85)
cbar.set_label("Extra wait vs Spring 2025 (min)", fontsize=10)
cbar.ax.yaxis.set_major_formatter(
    mticker.FuncFormatter(lambda x, _: f"+{int(x)}" if x > 0 else f"{int(x)}"))

fig.text(0.5, -0.02,
         "Data: SEPTA GTFS feeds. Weekday peak-hour bus service.",
         ha="center", fontsize=9, color="#777777")
plt.tight_layout()
save_fig("P6_report_card_heatmap.png")


# ─────────────────────────────────────────────────────────────────────────────
# CHART 7 — "What share of routes were restored?"
# Stacked 100% horizontal bars per neighborhood
# ─────────────────────────────────────────────────────────────────────────────

hw_delta["status"] = np.select(
    [hw_delta["delta_min"] <= 2, hw_delta["delta_min"] <= 10],
    ["Fully Restored", "Slightly Worse"],
    default="Still Much Worse",
)

recovery_pct = (
    hw_delta[(hw_delta["period"] == AM_PERIOD) & (hw_delta["base_hw"].notna())]
    .groupby(["feed", "region", "status"])
    .size()
    .reset_index(name="n")
)
total = recovery_pct.groupby(["feed", "region"])["n"].sum().reset_index(name="total")
recovery_pct = recovery_pct.merge(total, on=["feed", "region"])
recovery_pct["pct"] = recovery_pct["n"] / recovery_pct["total"] * 100
recovery_pct["feed"] = pd.Categorical(
    recovery_pct["feed"], categories=FEED_ORDER[1:], ordered=True)

STATUS_COLORS_P7 = {
    "Fully Restored":   "#2E7D32",
    "Slightly Worse":   "#E65100",
    "Still Much Worse": "#B71C1C",
}
STATUS_ORDER = ["Fully Restored", "Slightly Worse", "Still Much Worse"]

# Sort regions by "After Cut" fully-restored pct (lowest first)
after_sort = (
    recovery_pct[
        (recovery_pct["feed"] == "After Cut") & (recovery_pct["status"] == "Fully Restored")
    ].set_index("region")["pct"]
)
region_p7_order = after_sort.reindex(region_order).sort_values().index.tolist()

fig, axes = plt.subplots(1, 3, figsize=(17, 7), sharey=True)
fig.suptitle("What Percentage of Routes Had Their Rush-Hour Service Restored?",
             fontsize=15, fontweight="bold", y=1.02)
fig.text(0.5, 0.98,
         "Morning rush (6-9 am). 'Restored' = wait time within 2 min of Spring 2025 levels.",
         ha="center", va="top", fontsize=11, color="#555555")

for ax, feed in zip(axes, FEED_ORDER[1:]):
    sub = recovery_pct[recovery_pct["feed"] == feed]
    left = pd.Series(0.0, index=region_p7_order)

    for status in STATUS_ORDER:
        vals = (sub[sub["status"] == status]
                .set_index("region")["pct"]
                .reindex(region_p7_order)
                .fillna(0))
        color = STATUS_COLORS_P7[status]
        ax.barh(region_p7_order, vals, left=left,
                color=color, alpha=0.9, height=0.65, label=status)

        # Label "Fully Restored" share inside bar
        if status == "Fully Restored":
            for region, val in vals.items():
                if val > 8:
                    ax.text(left[region] + val / 2, region,
                            f"{val:.0f}%", ha="center", va="center",
                            fontsize=9, fontweight="bold", color="white")
        left += vals

    ax.set_title(FEED_LABELS[feed].replace("\n", " "), fontsize=11)
    ax.set_xlabel("Share of routes (%)", fontsize=10)
    ax.set_xlim(0, 100)
    ax.xaxis.set_major_formatter(mticker.PercentFormatter())
    ax.grid(axis="y", alpha=0)
    ax.set_axisbelow(True)

legend_patches = [
    mpatches.Patch(facecolor=STATUS_COLORS_P7[s], label=s) for s in STATUS_ORDER
]
fig.legend(handles=legend_patches, loc="lower center", ncol=3,
           fontsize=10, frameon=False, bbox_to_anchor=(0.5, -0.04))
fig.text(0.5, -0.08,
         "Compared to Spring 2025 baseline per route.",
         ha="center", fontsize=9, color="#777777")
plt.tight_layout()
save_fig("P7_recovery_rate_by_neighborhood.png")


# ─────────────────────────────────────────────────────────────────────────────
# Console summary
# ─────────────────────────────────────────────────────────────────────────────

print("\n" + "─" * 65)
print("  SEPTA Bus — Rush-Hour Summary")
print("─" * 65)

city_wide = (
    hw.groupby(["feed", "period"])["headway_min"]
    .mean()
    .round(1)
    .reset_index(name="avg_headway")
)
print(city_wide.to_string(index=False))

print()
after_cut_delta = hw_delta[hw_delta["feed"] == "After Cut"]
restored = (
    after_cut_delta.groupby("period")
    .agg(n_routes=("recovered", "count"), n_restored=("recovered", "sum"))
    .assign(pct_restored=lambda x: (x["n_restored"] / x["n_routes"] * 100).round(1))
)
print("Routes restored to Spring 2025 levels (After Cut vs baseline):")
print(restored.to_string())

print(f"\n✓ All 7 charts saved to: {OUT_DIR}")
