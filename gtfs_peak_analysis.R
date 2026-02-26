# =============================================================================
# SEPTA Bus: Rush-Hour Wait Time Analysis
# Audience : General public transit riders
# Question : Did service cuts lengthen rush-hour waits? Did service recover?
# Metric   : "Minutes between buses" during AM rush (6-9 am) & PM rush (4-7 pm)
# Feeds    : Spring 2025 (baseline) → Cut → School Restore → After Cut
# =============================================================================

suppressPackageStartupMessages({
  library(tidytransit)
  library(tidyverse)
  library(patchwork)
  library(scales)
})

# ── 0. Global settings ────────────────────────────────────────────────────────

PEAK_WINDOW <- 180L          # minutes in each peak window
AM_S <- 6L;  AM_E  <- 9L    # AM rush  6:00 – 9:00
PM_S <- 16L; PM_E  <- 19L   # PM rush  16:00 – 19:00
MAX_DISPLAY_HW <- 90         # cap displayed headway at 90 min

feed_order <- c("Spring 2025", "Cut", "School Restore", "After Cut")

# User-friendly axis labels (two lines for space)
feed_labels <- c(
  "Spring 2025"    = "Spring 2025\n(Baseline)",
  "Cut"            = "After Cuts\nImplemented",
  "School Restore" = "School Year\nRestored",
  "After Cut"      = "Current\nSchedule"
)

feed_colors <- c(
  "Spring 2025"    = "#1565C0",
  "Cut"            = "#B71C1C",
  "School Restore" = "#E65100",
  "After Cut"      = "#1B5E20"
)

# Region bounding boxes — covers Philadelphia city + inner-ring suburbs
# (SEPTA bus lat 39.80–40.33, lon –75.83 – –74.75)
assign_region <- function(lat, lon) {
  case_when(
    # ── Philadelphia neighborhoods ──────────────────────────────────────────
    lat >= 39.930 & lat <  39.978 & lon >= -75.210 & lon < -75.110 ~ "Center City",
    lat >= 39.870 & lat <  39.930 & lon >= -75.250 & lon < -75.095 ~ "South Philadelphia",
    lat >= 39.920 & lat <  39.978 & lon >= -75.310 & lon < -75.210 ~ "West Philadelphia",
    lat >= 39.978 & lat <  40.065 & lon >= -75.215 & lon < -75.110 ~ "North Philadelphia",
    lat >= 39.960 & lat <  40.145 & lon >= -75.110 & lon < -74.940 ~ "Northeast Philadelphia",
    lat >= 39.960 & lat <  40.145 & lon >= -75.320 & lon < -75.215 ~ "Northwest Philadelphia",
    # ── Suburban counties ──────────────────────────────────────────────────
    lat >= 39.800 & lat <  39.960 & lon <  -75.280                  ~ "Delaware County",
    lat >= 40.060 & lat <  40.340 & lon >= -75.620 & lon < -75.160  ~ "Montgomery County",
    lat >= 40.000 & lat <  40.145 & lon <  -75.400                  ~ "Chester County",
    lat >= 40.140 &                  lon >= -75.300 & lon < -74.900  ~ "Bucks County",
    TRUE                                                              ~ "Other"
  )
}

# ── 1. GTFS loader (re-used from previous script) ─────────────────────────────
load_nested_gtfs <- function(outer_zip, label, mode = "bus") {
  outer_dir <- file.path(tempdir(), paste0("pk_", label, "_outer"))
  if (dir.exists(outer_dir)) unlink(outer_dir, recursive = TRUE)
  dir.create(outer_dir, recursive = TRUE)

  # Use system unzip to avoid macOS quarantine issues with R's built-in unzip
  # system2 passes args directly (no shell), so no quoting needed
  system2("unzip", args = c("-o", "-q", outer_zip, "-d", outer_dir))

  inner_zips <- list.files(outer_dir, pattern = "\\.zip$",
                           full.names = TRUE, recursive = TRUE)
  inner_zips <- inner_zips[!grepl("__MACOSX", inner_zips)]
  selected   <- inner_zips[grepl(mode, basename(inner_zips))]

  txt_dir <- file.path(tempdir(), paste0("pk_", label, "_", mode, "_txt"))
  if (dir.exists(txt_dir)) unlink(txt_dir, recursive = TRUE)
  dir.create(txt_dir, recursive = TRUE)

  for (iz in selected) {
    all_e <- unzip(iz, list = TRUE)$Name
    txt_e <- all_e[grepl("\\.txt$", all_e) & !grepl("__MACOSX", all_e)]
    unzip(iz, files = txt_e, exdir = txt_dir, overwrite = TRUE, junkpaths = TRUE)
  }

  out_zip <- file.path(tempdir(), paste0("pk_", label, "_", mode, "_clean.zip"))
  if (file.exists(out_zip)) file.remove(out_zip)
  old_wd <- setwd(txt_dir)
  zip(out_zip, files = list.files(txt_dir, pattern = "\\.txt$"))
  setwd(old_wd)
  read_gtfs(out_zip, quiet = TRUE)
}

# ── 2. Load all four bus feeds ────────────────────────────────────────────────
base_dir <- "/Users/zhanchaoyang/Desktop/gtfs-comparison"

feed_files <- c(
  "Spring 2025"    = file.path(base_dir, "spring-2025.zip"),
  "Cut"            = file.path(base_dir, "cut.zip"),
  "School Restore" = file.path(base_dir, "school-restore.zip"),
  "After Cut"      = file.path(base_dir, "after-cut.zip")
)

message("Loading GTFS bus feeds …")
feeds <- imap(feed_files, \(path, lbl) {
  message("  ", lbl)
  load_nested_gtfs(path, gsub(" ", "_", lbl), mode = "bus")
})

# ── 3. Compute peak-hour headways ─────────────────────────────────────────────
parse_h <- function(t) {
  p <- str_split_fixed(t, ":", 3)
  as.numeric(p[, 1]) + as.numeric(p[, 2]) / 60
}

calc_peak_headways <- function(gtfs, label) {
  message("  Headways: ", label)

  # Weekday service IDs (Mon–Fri = 1)
  wk_svc <- if (!is.null(gtfs$calendar) && nrow(gtfs$calendar) > 0) {
    gtfs$calendar |>
      filter(monday == 1, tuesday == 1, wednesday == 1,
             thursday == 1, friday == 1) |>
      pull(service_id)
  } else unique(gtfs$trips$service_id)

  wk_trips <- gtfs$trips |>
    filter(service_id %in% wk_svc) |>
    select(trip_id, route_id, direction_id)

  # First stop (stop_sequence == 1) for each weekday trip → dep time → peak filter
  peak <- gtfs$stop_times |>
    filter(stop_sequence == 1) |>
    semi_join(wk_trips, by = "trip_id") |>
    mutate(dep_h = parse_h(departure_time)) |>
    filter((dep_h >= AM_S & dep_h < AM_E) | (dep_h >= PM_S & dep_h < PM_E)) |>
    mutate(period = if_else(dep_h < 12, "AM Rush\n(6–9 am)", "PM Rush\n(4–7 pm)")) |>
    inner_join(wk_trips, by = "trip_id")

  # Trips per route × direction × period → headway = window / trips
  peak |>
    count(route_id, direction_id, period) |>
    mutate(headway_min = PEAK_WINDOW / n) |>
    group_by(route_id, period) |>
    summarise(headway_min = mean(headway_min), .groups = "drop") |>
    mutate(feed = factor(label, levels = feed_order))
}

message("\nComputing peak-hour headways …")
hw_all <- imap_dfr(feeds, calc_peak_headways)

# ── 4. Assign routes to geographic regions ────────────────────────────────────
message("Assigning regions …")

# Build one region table from all feeds (Spring 2025 takes priority)
route_regions <- imap_dfr(feeds, \(g, lbl) {
  g$stop_times |>
    distinct(trip_id, stop_id) |>
    inner_join(g$trips  |> select(trip_id, route_id),         by = "trip_id") |>
    inner_join(g$stops  |> select(stop_id, stop_lat, stop_lon), by = "stop_id") |>
    group_by(route_id) |>
    summarise(route_lat = median(stop_lat, na.rm = TRUE),
              route_lon = median(stop_lon, na.rm = TRUE),
              .groups = "drop") |>
    mutate(feed_src = lbl)
}) |>
  # Keep Spring 2025 values when available, else first available feed
  arrange(factor(feed_src, levels = feed_order)) |>
  distinct(route_id, .keep_all = TRUE) |>
  mutate(region = assign_region(route_lat, route_lon)) |>
  select(route_id, route_lat, route_lon, region)

# Join headways + regions; cap extreme headways for display
hw <- hw_all |>
  left_join(route_regions, by = "route_id") |>
  filter(!is.na(region), region != "Other") |>
  mutate(
    region        = factor(region),
    headway_disp  = pmin(headway_min, MAX_DISPLAY_HW),
    wait_avg      = headway_min / 2   # random-arrival average wait
  )

# Delta vs Spring 2025 baseline
baseline_hw <- hw |>
  filter(feed == "Spring 2025") |>
  select(route_id, period, base_hw = headway_min)

hw_delta <- hw |>
  filter(feed != "Spring 2025") |>
  left_join(baseline_hw, by = c("route_id", "period")) |>
  filter(!is.na(base_hw)) |>
  mutate(
    delta_min  = headway_min - base_hw,          # positive = longer wait
    recovered  = delta_min <= 2                   # within 2 min = "restored"
  )

# ── 5. Route short names (for labelling) ──────────────────────────────────────
route_names <- bind_rows(lapply(feeds, \(g) g$routes |> select(route_id, route_short_name))) |>
  distinct(route_id, .keep_all = TRUE)

# ── 6. Shared theme ───────────────────────────────────────────────────────────
theme_transit <- theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", size = 15, color = "#111111",
                                    margin = margin(b = 4)),
    plot.subtitle    = element_text(color = "#555555", size = 11,
                                    margin = margin(b = 10), lineheight = 1.3),
    plot.caption     = element_text(color = "#888888", size = 9, hjust = 0,
                                    margin = margin(t = 8)),
    panel.grid.minor = element_blank(),
    strip.text       = element_text(face = "bold", size = 11),
    legend.position  = "bottom",
    legend.title     = element_blank(),
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

out_dir <- file.path(base_dir, "output")
dir.create(out_dir, showWarnings = FALSE)

save_plot <- function(p, fname, w = 13, h = 8) {
  ggsave(file.path(out_dir, fname), p, width = w, height = h, dpi = 150, bg = "white")
  message("  Saved: ", fname)
}

# =============================================================================
# CHART 1 ── "How often did buses come during rush hour?"
# Simple citywide average — the headline number
# =============================================================================
city_avg <- hw |>
  group_by(feed, period) |>
  summarise(avg_hw = mean(headway_min, na.rm = TRUE), .groups = "drop") |>
  mutate(period = factor(period, levels = c("AM Rush\n(6–9 am)", "PM Rush\n(4–7 pm)")))

# Baseline reference lines
baseline_city <- city_avg |> filter(feed == "Spring 2025") |>
  select(period, base = avg_hw)

p1 <- ggplot(city_avg, aes(feed, avg_hw, fill = feed)) +
  geom_col(width = 0.65, alpha = 0.92) +
  geom_hline(data = baseline_city,
             aes(yintercept = base),
             linetype = "dashed", linewidth = 0.9, color = "#1565C0") +
  geom_text(aes(label = sprintf("Every\n%.0f min", avg_hw)),
            vjust = -0.25, size = 4.2, fontface = "bold", lineheight = 0.9) +
  geom_text(data = baseline_city,
            aes(x = 0.5, y = base + 0.8, label = "← Spring 2025 baseline"),
            inherit.aes = FALSE, hjust = 0, size = 3.4, color = "#1565C0") +
  facet_wrap(~period, ncol = 2) +
  scale_fill_manual(values = feed_colors, labels = feed_labels, guide = "none") +
  scale_x_discrete(labels = feed_labels) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22)),
                     labels = \(x) paste0(x, " min")) +
  labs(
    title    = "How Often Did Buses Come During Rush Hour?",
    subtitle = "Average minutes between buses across all SEPTA bus routes.\nLower bars = buses came more often = less time waiting at the stop.",
    x = NULL,
    y = "Average minutes between buses",
    caption  = "Weekday service only. Dashed line = Spring 2025 baseline."
  ) +
  theme_transit

save_plot(p1, "P1_citywide_rush_hour_wait.png", w = 13, h = 7)

# =============================================================================
# CHART 2 ── "Which neighborhoods waited the longest?" (AM Rush)
# Regional bar chart — shows geographic equity of cuts
# =============================================================================
region_avg <- hw |>
  filter(period == "AM Rush\n(6–9 am)") |>
  group_by(feed, region) |>
  summarise(avg_hw = mean(headway_min, na.rm = TRUE), .groups = "drop") |>
  mutate(region = fct_reorder(region, avg_hw, .fun = max, .desc = TRUE))

p2 <- ggplot(region_avg, aes(feed, avg_hw, fill = feed)) +
  geom_col(width = 0.68, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.0f min", avg_hw)),
            vjust = -0.3, size = 3.3, fontface = "bold") +
  geom_hline(data = region_avg |> filter(feed == "Spring 2025") |>
               rename(base = avg_hw) |> select(-feed),
             aes(yintercept = base),
             linetype = "dashed", linewidth = 0.7, color = "#1565C0") +
  facet_wrap(~region, ncol = 3) +
  scale_fill_manual(values = feed_colors, labels = feed_labels) +
  scale_x_discrete(labels = \(x) feed_labels[x]) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22)),
                     labels = \(x) paste0(x, " min")) +
  labs(
    title    = "Morning Rush Hour Wait Times by Neighborhood",
    subtitle = "6 – 9 am weekdays. Lower = buses come more often.\nDashed line = Spring 2025 baseline for each neighborhood.",
    x = NULL,
    y = "Avg. minutes between buses",
    caption  = "Each bar = average across all bus routes serving that area."
  ) +
  theme_transit +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        legend.key.size = unit(0.45, "cm"))

save_plot(p2, "P2_neighborhood_AM_wait.png", w = 15, h = 10)

# =============================================================================
# CHART 3 ── "How many extra minutes did cuts add to your wait?"
# Diverging bars: positive = worse, negative = improved
# =============================================================================
reg_delta <- hw_delta |>
  filter(period == "AM Rush\n(6–9 am)") |>
  group_by(feed, region) |>
  summarise(avg_delta = mean(delta_min, na.rm = TRUE), .groups = "drop") |>
  mutate(
    feed      = factor(feed, levels = feed_order[-1]),
    region    = fct_reorder(region, avg_delta, .fun = mean),
    direction = if_else(avg_delta > 0, "Longer wait ▲", "Shorter wait ▼")
  )

p3 <- ggplot(reg_delta, aes(avg_delta, region, fill = direction)) +
  geom_col(width = 0.65, alpha = 0.9) +
  geom_vline(xintercept = 0, linewidth = 0.9, color = "black") +
  geom_text(
    aes(
      label = sprintf("%+.1f min", avg_delta),
      hjust = if_else(avg_delta >= 0, -0.12, 1.12)
    ),
    size = 3.6, fontface = "bold"
  ) +
  facet_wrap(~feed, nrow = 1,
             labeller = as_labeller(feed_labels, default = label_wrap_gen(12))) +
  scale_fill_manual(values = c("Longer wait ▲" = "#C62828",
                               "Shorter wait ▼" = "#2E7D32")) +
  scale_x_continuous(
    limits = c(-18, 28),
    labels = \(x) paste0(if_else(x > 0, "+", ""), x, " min")
  ) +
  labs(
    title    = "Extra Minutes Added to Your Morning Commute Wait",
    subtitle = "Compared to Spring 2025 baseline. Positive (red) = longer wait. Negative (green) = less waiting.",
    x        = "Change in minutes between buses (vs Spring 2025)",
    y        = NULL,
    fill     = NULL,
    caption  = "AM Rush, 6–9 am weekdays."
  ) +
  theme_transit

save_plot(p3, "P3_extra_wait_by_neighborhood.png", w = 16, h = 7)

# =============================================================================
# CHART 4 ── "Did the current schedule fully restore service?"
# Scatter: Spring 2025 vs After Cut — per route, faceted by region
# =============================================================================
recovery_data <- hw |>
  filter(period == "AM Rush\n(6–9 am)") |>
  select(route_id, feed, headway_min, region) |>
  pivot_wider(names_from = feed, values_from = headway_min) |>
  filter(!is.na(`Spring 2025`), !is.na(`After Cut`)) |>
  mutate(
    status = case_when(
      `After Cut` <= `Spring 2025` + 2  ~ "✔ Restored or Better",
      `After Cut` <= `Spring 2025` + 10 ~ "≈ Slightly Worse",
      TRUE                              ~ "✘ Still Much Worse"
    ),
    status = factor(status,
                    levels = c("✔ Restored or Better", "≈ Slightly Worse", "✘ Still Much Worse"))
  )

status_summary <- recovery_data |>
  count(region, status) |>
  group_by(region) |>
  mutate(pct = n / sum(n), total = sum(n)) |>
  ungroup()

p4 <- ggplot(recovery_data, aes(`Spring 2025`, `After Cut`, color = status)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              linewidth = 0.85, color = "grey40") +
  geom_point(alpha = 0.55, size = 2.2) +
  # Label the diagonal
  annotate("text", x = 10, y = 7, label = "← Service fully\n   recovered",
           size = 3.2, color = "grey40", fontface = "italic", hjust = 0) +
  annotate("text", x = 7, y = 40, label = "Worse than\nSpring 2025 →",
           size = 3.2, color = "#B71C1C", fontface = "italic", hjust = 0) +
  facet_wrap(~region, ncol = 3) +
  scale_color_manual(values = c(
    "✔ Restored or Better" = "#2E7D32",
    "≈ Slightly Worse"     = "#E65100",
    "✘ Still Much Worse"   = "#B71C1C"
  )) +
  scale_x_continuous(limits = c(0, MAX_DISPLAY_HW),
                     labels = \(x) paste0(x, " min")) +
  scale_y_continuous(limits = c(0, MAX_DISPLAY_HW),
                     labels = \(x) paste0(x, " min")) +
  labs(
    title    = "Did the Current Schedule Restore Rush-Hour Service?",
    subtitle = "Each dot = one bus route (AM rush, 6–9 am weekdays).\nDots on or below the dashed line = service as good or better than Spring 2025.",
    x        = "Spring 2025 — minutes between buses",
    y        = "Current Schedule (After Cut) — minutes between buses",
    color    = NULL,
    caption  = "Routes capped at 90 min for readability."
  ) +
  theme_transit +
  theme(legend.position = "bottom")

save_plot(p4, "P4_service_recovery_scatter.png", w = 15, h = 11)

# =============================================================================
# CHART 5 ── "The routes hit hardest — did they bounce back?"
# Lollipop chart: top 25 routes by peak-hour headway increase during Cut
# =============================================================================
top_cut <- hw_delta |>
  filter(feed == "Cut", period == "AM Rush\n(6–9 am)") |>
  slice_max(delta_min, n = 25) |>
  left_join(route_names, by = "route_id") |>
  mutate(route_label = coalesce(route_short_name, as.character(route_id)))

# After Cut values for those same routes
after_vals <- hw_delta |>
  filter(feed == "After Cut", period == "AM Rush\n(6–9 am)",
         route_id %in% top_cut$route_id) |>
  left_join(route_names, by = "route_id") |>
  mutate(route_label = coalesce(route_short_name, as.character(route_id)))

lollipop_data <- bind_rows(
  top_cut    |> mutate(scenario = "After Cuts Implemented"),
  after_vals |> mutate(scenario = "Current Schedule")
) |>
  mutate(
    route_label = factor(route_label,
                         levels = top_cut |>
                           arrange(delta_min) |>
                           pull(route_label)),
    scenario = factor(scenario,
                      levels = c("After Cuts Implemented", "Current Schedule"))
  )

p5 <- ggplot(lollipop_data, aes(delta_min, route_label, color = scenario)) +
  geom_segment(aes(x = 0, xend = delta_min, y = route_label, yend = route_label),
               position = position_dodge(width = 0.6),
               linewidth = 1.1, alpha = 0.7) +
  geom_point(position = position_dodge(width = 0.6), size = 3.5, alpha = 0.9) +
  geom_vline(xintercept = 0, linewidth = 0.8, color = "black") +
  scale_color_manual(values = c(
    "After Cuts Implemented" = "#B71C1C",
    "Current Schedule"       = "#1B5E20"
  )) +
  scale_x_continuous(
    labels = \(x) paste0(if_else(x >= 0, "+", ""), x, " min"),
    expand = expansion(mult = c(0.02, 0.12))
  ) +
  labs(
    title    = "Top 25 Routes Hit Hardest by Cuts — Did They Bounce Back?",
    subtitle = "Extra minutes between buses during AM rush, compared to Spring 2025.\nGreen dot closer to 0 = service was restored on current schedule.",
    x        = "Extra minutes between buses (vs Spring 2025)",
    y        = "Bus Route",
    color    = NULL,
    caption  = "AM Rush 6–9 am, weekdays. Positive = longer wait than Spring 2025."
  ) +
  theme_transit

save_plot(p5, "P5_top_routes_recovery.png", w = 13, h = 10)

# =============================================================================
# CHART 6 ── "Recovery Report Card"
# Heatmap: neighborhood × feed → color = avg extra wait vs Spring 2025
# =============================================================================
report_card <- hw_delta |>
  filter(!is.na(base_hw)) |>
  group_by(feed, region, period) |>
  summarise(
    avg_delta     = mean(delta_min,  na.rm = TRUE),
    pct_recovered = mean(recovered,  na.rm = TRUE) * 100,
    n_routes      = n(),
    .groups       = "drop"
  ) |>
  mutate(
    feed   = factor(feed, levels = feed_order[-1]),
    region = fct_reorder(region, avg_delta, .fun = mean, .desc = TRUE),
    label  = sprintf("%+.1f\nmin", avg_delta),
    white_text = abs(avg_delta) > 7
  )

p6 <- ggplot(report_card, aes(feed, region, fill = avg_delta)) +
  geom_tile(color = "white", linewidth = 1.0) +
  geom_text(aes(label = label, color = white_text),
            size = 3.5, fontface = "bold", lineheight = 0.95) +
  facet_wrap(~period, ncol = 2) +
  scale_fill_gradient2(
    low      = "#1B5E20",
    mid      = "white",
    high     = "#B71C1C",
    midpoint = 0,
    limits   = c(-15, 22),
    oob      = scales::squish,
    name     = "Extra wait\nvs Spring 2025",
    labels   = \(x) paste0(if_else(x > 0, "+", ""), x, " min")
  ) +
  scale_color_manual(values = c("FALSE" = "black", "TRUE" = "white"),
                     guide  = "none") +
  scale_x_discrete(labels = \(x) {
    lbl <- feed_labels[x]
    str_replace(lbl, "\n", " ")
  }) +
  labs(
    title    = "Rush-Hour Service Report Card",
    subtitle = "How each neighborhood's wait time changed from Spring 2025.\nGreen = shorter wait (better). Red = longer wait (worse). Number = avg extra minutes.",
    x        = NULL,
    y        = NULL,
    caption  = "Data: SEPTA GTFS feeds. Weekday peak-hour bus service."
  ) +
  theme_transit +
  theme(
    panel.grid   = element_blank(),
    axis.text.x  = element_text(size = 10.5),
    axis.text.y  = element_text(size = 11.5),
    legend.key.height = unit(1.2, "cm")
  )

save_plot(p6, "P6_report_card_heatmap.png", w = 14, h = 8)

# =============================================================================
# CHART 7 ── "What share of routes were restored?" (recovery bar)
# Per region: stacked 100% bar showing restored vs not
# =============================================================================
recovery_pct <- hw_delta |>
  filter(!is.na(base_hw)) |>
  mutate(
    status = case_when(
      delta_min <= 2               ~ "Fully Restored",
      delta_min <= 10              ~ "Slightly Worse",
      TRUE                         ~ "Still Much Worse"
    ),
    status = factor(status, levels = c("Fully Restored", "Slightly Worse", "Still Much Worse"))
  ) |>
  count(feed, region, period, status) |>
  group_by(feed, region, period) |>
  mutate(pct = n / sum(n) * 100) |>
  ungroup() |>
  filter(period == "AM Rush\n(6–9 am)",
         region != "Other") |>
  mutate(feed = factor(feed, levels = feed_order[-1]))

# Compute region ordering by avg % restored (After Cut only)
region_order_p7 <- recovery_pct |>
  filter(feed == "After Cut", status == "Fully Restored") |>
  arrange(pct) |>
  pull(region)

recovery_pct <- recovery_pct |>
  mutate(region = factor(region, levels = unique(c(region_order_p7,
                                                    unique(region)))))

p7 <- ggplot(recovery_pct, aes(pct, region, fill = status)) +
  geom_col(width = 0.7, alpha = 0.9) +
  geom_text(
    data = recovery_pct |> filter(status == "Fully Restored"),
    aes(label = sprintf("%.0f%%\nrestored", pct)),
    x = 1, hjust = 0, size = 3.2, fontface = "bold", color = "white"
  ) +
  facet_wrap(~feed, nrow = 1,
             labeller = as_labeller(feed_labels, default = label_wrap_gen(14))) +
  scale_fill_manual(values = c(
    "Fully Restored"   = "#2E7D32",
    "Slightly Worse"   = "#E65100",
    "Still Much Worse" = "#B71C1C"
  )) +
  scale_x_continuous(labels = \(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(
    title    = "What Percentage of Routes Had Their Rush-Hour Service Restored?",
    subtitle = "Morning rush (6–9 am). 'Restored' = wait time within 2 minutes of Spring 2025 levels.",
    x        = "Share of routes",
    y        = NULL,
    fill     = NULL,
    caption  = "Compared to Spring 2025 baseline per route."
  ) +
  theme_transit

save_plot(p7, "P7_recovery_rate_by_neighborhood.png", w = 16, h = 8)

# =============================================================================
# SUMMARY STATS (printed to console)
# =============================================================================
cat("\n", strrep("─", 65), "\n")
cat("  SEPTA Bus — Rush-Hour Summary\n")
cat(strrep("─", 65), "\n\n")

city_wide <- hw |>
  group_by(feed, period) |>
  summarise(avg_headway = round(mean(headway_min, na.rm = TRUE), 1),
            .groups = "drop")
print(city_wide)

cat("\n")
cat("Routes restored to Spring 2025 levels ('After Cut' vs baseline):\n")
hw_delta |>
  filter(feed == "After Cut") |>
  group_by(period) |>
  summarise(
    n_routes    = n(),
    n_restored  = sum(recovered, na.rm = TRUE),
    pct_restored = round(n_restored / n_routes * 100, 1)
  ) |>
  print()

cat("\n✓ All 7 charts saved to:", out_dir, "\n")
