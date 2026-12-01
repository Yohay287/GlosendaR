# GlosendaR

An R package for downloading GPS and sensor tracking data from the [Glosendas OrniTrack](https://cpanel.glosendas.net) wildlife tracking portal.

## Features

- **Automatic device discovery** — reads all devices from the portal on every run; new tags are picked up instantly
- **Flexible filtering** — filter by species name keyword, specific tag S/N numbers, or both combined
- **All data formats** — GPS+SENSORS V1/V2, GPS only, sensors only
- **Tidy output** — returns a clean data frame with a `tag_name` column added, `UTC_datetime` parsed as `POSIXct`
- **Optional CSV backup** — choose whether to save a timestamped CSV file; the R data frame is always returned

- For any comments or suggestions - you are welcome to contact me at: yohay287@gmail.com

## Installation

```r
# install.packages("remotes")  # if not already installed
remotes::install_github("Yohay287/GlosendaR")
```

## Quick Start

```r
library(GlosendaR)

# Download last 7 days of GPS+SENSORS_V2 data for all Houbara devices
df <- glosendas_download(
  username    = "myuser",
  password    = "mypass",
  filter_word = "Houbara"
)

head(df)
table(df$tag_name)
```

## Main Functions

### `glosendas_download()`

Downloads data and returns a data frame. All parameters except `username` and `password` are optional.

```r
df <- glosendas_download(
  username        = "myuser",
  password        = "mypass",
  filter_word     = "Houbara",          # keyword filter on device name; "" = all devices
  tag_numbers     = NULL,               # specific S/N list, e.g. c("216417", "223083")
  from_dt         = "2026-01-01 00:00", # start date (UTC); default = 7 days ago
  to_dt           = "2026-05-12 23:59", # end date (UTC);   default = now
  format_code     = 3,                  # data format (see table below)
  save_csv        = FALSE,              # save a CSV file? (default off)
  output_dir      = "glosendas_data",   # folder for CSV (used when save_csv = TRUE)
  drop_empty_cols = TRUE,               # drop columns that are entirely NA?
  verbose         = TRUE                # print progress messages?
)
```

**`format_code` options:**

| Code | Format |
|------|--------|
| 0 | GPS+SENSORS (V1) |
| 1 | GPS only (V1) |
| 2 | SENSORS only (V1) |
| **3** | **GPS+SENSORS_V2 (default)** |
| 4 | GPS only (V2) |
| 5 | SENSORS only (V2) |

#### Filtering options

**By name keyword** — downloads all devices whose name contains the word:
```r
df <- glosendas_download("myuser", "mypass", filter_word = "Houbara")
df <- glosendas_download("myuser", "mypass", filter_word = "BE 20")
df <- glosendas_download("myuser", "mypass", filter_word = "")   # all devices
```

**By tag S/N number** — downloads only the listed tags:
```r
df <- glosendas_download(
  username    = "myuser",
  password    = "mypass",
  tag_numbers = c("216417", "223083", "227064")
)
```

**Both combined** — only tags that match the keyword AND are in the S/N list:
```r
df <- glosendas_download(
  username    = "myuser",
  password    = "mypass",
  filter_word = "Houbara",
  tag_numbers = c("216417", "223083")
)
```

#### Saving to CSV

CSV saving is **off by default** (`save_csv = FALSE`). When enabled, the file
is written from the clean R dataframe — so no gap rows, ever.

```r
# Save to default folder (glosendas_data/) with auto-generated filename
df <- glosendas_download("myuser", "mypass",
        filter_word = "Houbara",
        save_csv    = TRUE)

# Save to a custom folder and filename
df <- glosendas_download("myuser", "mypass",
        filter_word = "Houbara",
        save_csv    = TRUE,
        output_dir  = "C:/MyData")

# Save after ACC analysis
gps_df <- analyze_acc(df)
glosendas_save(gps_df, output_dir = "C:/MyData")
```

---

### `glosendas_list_devices()`

Explore what devices are on the portal without downloading any data. Supports the same filtering options as `glosendas_download()`.

```r
# All devices on the account
all_devices <- glosendas_list_devices("myuser", "mypass")

# Only Houbara devices
houbara <- glosendas_list_devices("myuser", "mypass", filter_word = "Houbara")

# Only Black Eagle devices
eagles <- glosendas_list_devices("myuser", "mypass", filter_word = "BE 20")

# Specific tags by S/N
some <- glosendas_list_devices("myuser", "mypass",
                               tag_numbers = c("216417", "223083", "227064"))
```

Returns a data frame with columns `sn`, `name`, and `imei`.


---




---

### `detect_gps_burst()`

> **Multi-individual datasets:** works correctly on data containing multiple birds — tag boundaries are treated as infinite gaps so bursts are never detected across individuals.

Analyses the GPS fix pattern and automatically detects programmed GPS bursts. Fully vectorised — runs in milliseconds on any dataset size.

```r
# Detect dominant burst size (default: must appear >= 10 times)
info <- detect_gps_burst(df)

# Include truncated bursts (partial sequences from missed fixes)
info <- detect_gps_burst(df, include_truncated = TRUE)

# Lower threshold for shorter datasets
info <- detect_gps_burst(df, min_sequences = 5)

# Pipe directly into collapse_gps_burst()
df_c <- collapse_gps_burst(df, burst_size = info$burst_size)

# Collapse dominant + truncated sizes (apply largest first)
for (sz in rev(info$collapse_sizes)) {
  df_c <- collapse_gps_burst(df_c, burst_size = sz)
}
```

**Parameters:**

| Parameter | Description | Default |
|-----------|-------------|---------|
| `min_sequences` | Min times a run length must appear to be a valid burst | `10` |
| `max_gap_sec` | Max seconds between fixes within the same burst | `2` |
| `include_truncated` | Include shorter (truncated) bursts in `collapse_sizes` | `FALSE` |

**The returned list contains:** `burst_size`, `n_bursts`, `burst_pct`, `interval_summary` (median/mean/SD/range), `collapse_sizes` (ready to pass to `collapse_gps_burst()`), `all_candidates`, `all_run_lengths`, `total_gps_fixes`.

---

### `collapse_gps_burst()`

> **Multi-individual datasets:** works correctly on data containing multiple birds — burst detection never spans across tag boundaries.

Identifies GPS bursts — runs of **exactly** `burst_size` consecutive GPS fixes each ≤ `max_gap_sec` seconds apart — and collapses each burst into a single representative row. All other rows (ACC bursts, SENSORS, flight detection sequences of a different length) are left completely untouched.

```r
# Collapse 5-fix bursts using the mean (default)
df_c <- collapse_gps_burst(df, burst_size = 5)

# Use the first or last fix instead
df_c <- collapse_gps_burst(df, burst_size = 5, method = "first")
df_c <- collapse_gps_burst(df, burst_size = 5, method = "last")

# Chain with ACC analysis
df_c   <- collapse_gps_burst(df, burst_size = 5)
gps_df <- analyze_acc(df_c)
```

**Parameters:**

| Parameter | Description | Default |
|-----------|-------------|---------|
| `burst_size` | Exact number of fixes per burst (device setting, constant) | `5` |
| `method` | `"mean"`, `"first"`, or `"last"` | `"mean"` |
| `max_gap_sec` | Max seconds between consecutive fixes in the same burst | `2` |

**Key behaviour:**
- Only collapses runs of **exactly** `burst_size` — longer flight detection sequences are never touched
- `"mean"` rounds each column to the same decimal precision as the raw data
- Datetime columns always use the first fix of the burst (averaging timestamps is meaningless)

---

### `add_event_id()`

Assigns a unique `Event_ID` to each event in the data frame. An event is a group of consecutive rows belonging to the same activity — a GPS fix (possibly a burst), an ACC burst, a flight sequence, or any other multi-row event.

**Event_ID format:** `"<tag_name>_<UTC_timestamp_of_first_row>"`
e.g. `"Houbara Kelach 2_2026-02-07 03:27:55"`

```r
# Add Event_ID column (default)
df_ev <- add_event_id(df_acc)

# Also add Event_count (number of rows per event)
df_ev <- add_event_id(df_acc, add_event_count = TRUE)

# Wider gap threshold
df_ev <- add_event_id(df_acc, max_gap_sec = 60)
```

**Event boundary rules — a new event starts when:**
1. Tag name changes
2. Time gap from the previous row exceeds `max_gap_sec` (default: 30 s)
3. A GPS/GPSF row appears after a non-GPS row (e.g. after `ACC_END`) — this always signals a new fix/event

**Key behaviour:**
- A GPS/GPSF burst immediately followed by an ACC burst = **one** event
- `ACC_END` → `GPSF` = **two** events (the GPSF starts a new event)
- `Event_count` (when enabled) is the same value on every row of the same event — useful for filtering by event size

```r
# Filter to a specific event
one <- df_ev[df_ev$Event_ID == "Houbara Kelach 2_2026-02-07 03:27:55", ]

# Filter to large events (e.g. flights > 60 rows)
df_ev   <- add_event_id(df_acc, add_event_count = TRUE)
flights <- df_ev[df_ev$Event_count > 60, ]
```

| Parameter | Description | Default |
|-----------|-------------|---------|
| `max_gap_sec` | Max seconds between rows in the same event | `30` |
| `add_event_count` | Add `Event_count` column | `FALSE` |


---

### `add_day_id()`

Assigns a unique `Day_ID` to each row based on **sunrise/sunset at the GPS location**. Requires the `suncalc` package.

**Day_ID format:** `"<tag_name>_<YYYYMMDD>"`
e.g. `"Houbara Kelach 2_20260207"`

A day runs from one sunrise (diurnal) or sunset (nocturnal) to the following one. The crossing time is found by a vectorised binary search to ~1 second precision. Run `add_event_id()` **before** `add_day_id()` so that ACC rows without coordinates inherit their `Day_ID` from the GPS row in the same event.

```r
# Recommended workflow
df_acc <- analyze_acc(df)
df_ev  <- add_event_id(df_acc)    # must come first
df_day <- add_day_id(df_ev)       # diurnal, civil twilight (-6 deg)

# Nocturnal animals
df_day <- add_day_id(df_ev, type = "nocturnal")

# Add sun angle and day progress columns
df_day <- add_day_id(df_ev, add_sun_angle = TRUE, day_progress = TRUE)
```

**Parameters:**

| Parameter | Description | Default |
|-----------|-------------|---------|
| `type` | `"diurnal"` or `"nocturnal"` | `"diurnal"` |
| `sun_angle` | Solar altitude (degrees) defining the day boundary | `-6` |
| `add_sun_angle` | Add `sun_angle_deg` column (2 d.p.) | `FALSE` |
| `day_progress` | Add `day_progress` column (0-200, 2 d.p.) | `FALSE` |

**Common `sun_angle` values:** `0` = geometric horizon, `-6` = civil twilight (default), `-12` = nautical twilight, `-18` = astronomical twilight.

Rows recorded before the first crossing of the record — a track that starts just after midnight begins *before* that day's sunrise — belong to the previous solar day. That day's crossing is not in the data, so one extra day is computed at each end of every individual's track to anchor them. Without it those rows receive a `Day_ID` but no `day_progress`.

**`day_progress` scale:** `0` = day start (sunrise/sunset), `100` = midpoint (sunset/sunrise), `200` = next day start.

All original columns are preserved. ACC rows without coordinates inherit all new columns from the GPS row in the same event via `Event_ID`.


---

### `fix_gps_time_order()`

Repairs corrupted timestamps inside GPS sequences. Some tags occasionally write a bad timestamp, so the recorded time steps backwards even though the fixes themselves are sound:

```
19:20:08   lon 34.471325
19:20:09   lon 34.471455
19:20:10   lon 34.471592
19:20:09   lon 34.471638   <- time goes back; position keeps advancing
19:20:12   lon 34.471958
```

The position moves smoothly throughout, so the row order is correct and only the clock is wrong — that row should read `19:20:11`.

```r
# Inspect first, without changing anything
invisible(fix_gps_time_order(df, update_cols = FALSE))

# Repair, then review what changed
df     <- fix_gps_time_order(df)
report <- attr(df, "gps_time_repairs")
subset(report, !repaired)          # cases needing a manual look
```

**Corrections only ever move forward.** A corrupted reading is one whose seconds field failed to increment, so the recorded time is always *behind* the true one. No fix is ever moved to an earlier time. The replacement is the smallest forward value that restores a strictly increasing sequence:

```
recorded   34, 41, 40, 43, 42, 45, 44, 47
repaired   34, 41, 42, 43, 44, 45, 46, 47      +2 s on three rows
```

Setting `forward_only = FALSE` additionally allows a transposition to be repaired by swapping two recorded timestamps back into order (shifts of ±1 s). That is off by default because it moves a fix backwards in time.

**Which side is wrong?** A backward step means one of the two rows is faulty, and position decides which. If the *earlier* row sits more than `max_jump_m` away from the clean sequence that follows, it is a spurious fix rather than a clock fault — it is reported with `method = "flagged"` and nothing is rewritten, because anchoring on it would drag sound timestamps forward and destroy the burst. Only when the track is continuous is the later row treated as the corrupt one and repaired.

**Not every inversion is a clock fault.** Sometimes the row *before* the inversion is a spurious fix — a bad position that happens to carry a late timestamp. Anchoring on it would drag the good rows that follow forward and destroy a real sequence, so two guards prevent that:

- if that row sits more than `max_jump_m` from the sequence that follows, it is the outlier and is flagged, not repaired;
- if accommodating it would require rewriting more than `max_consecutive` rows, it is the likelier fault by parsimony and is flagged instead. This guard does not use coordinates, so it also protects a stationary bird where position gives no clue.

Flagged rows appear in the report with `repaired = FALSE` and a reason, and their timestamps are left exactly as recorded for you to inspect or drop.

**How it decides.** Every backward step between two consecutive GPS rows of the same individual is a candidate. Before rewriting anything the function checks the coordinates: the fix must stay within `max_jump_m` (default 1000 m) of its temporally adjacent neighbours. If the position jumped too, the problem is not merely a clock fault — the case is reported but left untouched for you to inspect. The replacement time is interpolated from the surrounding sound fixes, or continued at the sequence's own sampling rate when the run ends before recovering.

**Spatial objects.** `sf` and `move2` objects are returned with their class, geometry and track metadata intact, and their coordinates are read from the geometry column when `Latitude`/`Longitude` are absent. If no coordinates can be found at all the function warns, because the position check that separates a clock fault from a spurious fix cannot run without them.

**What it never does:** reorder rows, alter coordinates, or touch ACC rows. A GPS timestamp falling slightly after the following `ACC_START` is the normal acquisition lag, not a fault, and is ignored.

| Parameter | Description | Default |
|-----------|-------------|---------|
| `max_jump_m` | Max distance (m) to adjacent fixes for a repair to be accepted | `1000` |
| `max_gap_sec` | Only inspect inversions inside a fix sequence this tight | `60` |
| `forward_only` | Never move a timestamp to an earlier time | `TRUE` |
| `max_consecutive` | Max rows rewritten to accommodate one earlier row | `2` |
| `update_cols` | Write repaired times back into all time columns | `TRUE` |

Run it before `detect_gps_burst()` so that burst detection sees a clean, monotone time series.


---

## Working with the Data

```r
# Explore
names(df)
unique(df$tag_name)
table(df$tag_name)

# Filter to one individual
kelach2 <- subset(df, tag_name == "Houbara Kelach 2")

# All Hazerim birds
hazerim <- subset(df, grepl("Hazerim", tag_name))

# With dplyr
library(dplyr)
df |>
  filter(tag_name == "Houbara Kelach 2") |>
  arrange(UTC_datetime) |>
  select(UTC_datetime, Latitude, Longitude)
```

## Notes

- **Rows must be sorted by `tag_name` and time.** Data from `glosendas_download()` already is. If you reorder or combine data frames yourself, sort before analysing:
  ```r
  df <- df[order(df$tag_name, df$UTC_datetime), ]
  ```
  The analysis functions warn if they detect unsorted input rather than returning silently wrong results.
- All processing functions (`detect_gps_burst`, `collapse_gps_burst`, `analyze_acc`, `add_event_id`, `add_day_id`) work correctly on datasets containing **multiple individuals** — each function respects `tag_name` boundaries so data from different birds is never mixed.
- Credentials are passed directly to the portal and are never stored by the package.
- `drop_empty_cols = TRUE` (default) removes columns where every value is `NA` (e.g. `depth_m`, `conductivity_mS/cm`) — set to `FALSE` to keep all portal columns.
- When `save_csv = TRUE`, the `output_dir` folder is created automatically if it does not already exist.
- `from_dt` and `to_dt` are always sent to the portal in UTC. If you pass a string with a timezone label (e.g. `"2023-03-06 18:47 IST"`) or a `POSIXct` object in any timezone, it is automatically converted to UTC. Plain strings without a timezone label (e.g. `"2023-03-06 18:47"`) are treated as UTC directly.
- The portal uses per-device session tokens; the package handles these automatically.
- Devices with no data in the requested date range are reported in the preview but do not cause errors.
- `tag_numbers` accepts both character (`"216417"`) and numeric (`216417`) vectors.
- `verbose = FALSE` suppresses all progress messages for quiet/batch operation.

## Requirements

R >= 4.0.0 and the following packages (installed automatically):

- `httr`
- `stringr`
- `curl`
- `moments` (accelerometer statistics)
- `suncalc` (solar day boundaries)

## License

MIT

---

### `analyze_acc()`

Processes ACC bursts in the data frame returned by `glosendas_download()` and attaches per-burst summary statistics to the corresponding GPS fix.

As described by Vaadia et al. (2025):

Vaadia, G., Acácio, M., Agassi, T., Anglister, N., Miller, Y., Hatzofe, O., Mateo-Tomás, P., Rodríguez-Pérez, J., Fernández-García, M., Olea, P. P., Otero, I., Pinter-Wollman, N., Shahar, M., & Spiegel, O. (2025). Using accelerometer-based behavioural classification to enhance scavenger conservation. Journal of Applied Ecology, 62, 2987–3004. https://doi.org/10.1111/1365-2664.70180

```r
# Download data then analyse ACC bursts
df     <- glosendas_download("myuser", "mypass", filter_word = "Houbara")
gps_df <- analyze_acc(df)
```

**How GPS fixes are matched to ACC bursts:**

A GPS fix is assigned to a burst when **both** conditions are met:
1. The GPS row is **exactly one row before** `ACC_START`
2. The GPS timestamp is within **`adj_gps_max_min` minutes** (default: 2 min) before **or** after the burst start time

A small negative time gap is valid and expected — when GPS and ACC are triggered simultaneously, the GPS precise timestamp can be fractionally later than the burst start due to device acquisition lag.

If no GPS fix matches, the burst is recorded as an `ACC_SUMMARY` row with no GPS coordinates.

**What it does:**
- Detects all ACC bursts automatically (any frequency — 5 Hz, 10 Hz, 20 Hz, 50 Hz, or other)
- Includes both START and END rows in calculations (they contain valid readings)
- Uses `UTC_date` + `UTC_time` + `milliseconds` for sub-second duration accuracy
- GPS rows with ACC stats attached are labelled `GPS_ACC` in the `datatype` column
- Handles truncated bursts (no END marker) gracefully

**Basic columns added (always):**

| Column | Description |
|--------|-------------|
| `acc_burst_n` | Number of ACC readings in the burst |
| `acc_freq_hz` | Sampling frequency (Hz) |
| `acc_duration_sec` | Burst duration in seconds |
| `mean_x` / `sd_x` | Mean and SD — X axis |
| `mean_y` / `sd_y` | Mean and SD — Y axis |
| `mean_z` / `sd_z` | Mean and SD — Z axis |
| `acc_odba` | Overall Dynamic Body Acceleration |
| `acc_burst_type` | Burst type string (e.g. `"SEN_ACC_10Hz"`) |
| `gps_to_burst_sec` | Signed time gap (seconds) between GPS fix and burst start (positive = GPS before burst, negative = acquisition lag, NA = no GPS assigned) |

**Advanced columns added (`advanced = TRUE`):**

| Columns | Description |
|---------|-------------|
| `range_x/y/z` | Value range per axis |
| `max_x/y/z`, `min_x/y/z` | Max and min per axis |
| `norm_x/y/z` | L2-norm per axis |
| `q25_x/y/z`, `q50_x/y/z`, `q75_x/y/z` | 25th, 50th, 75th percentile per axis |
| `skewness_x/y/z` | Skewness per axis |
| `kurtosis_x/y/z` | Kurtosis per axis |
| `cov_x_y`, `cov_x_z`, `cov_y_z` | Covariance between axis pairs |
| `cor_x_y`, `cor_x_z`, `cor_y_z` | Correlation between axis pairs |
| `mean_diff_x_y/x_z/y_z` | Mean of axis differences |
| `sd_diff_x_y/x_z/y_z` | SD of axis differences |
| `mean_amplitude_x/y/z` | Mean absolute amplitude of successive differences |

```r
# Default: GPS rows only, ACC stats attached, raw ACC rows removed
gps_df <- analyze_acc(df)

# Wider matching threshold (default 2 minutes)
gps_df <- analyze_acc(df, adj_gps_max_min = 10)

# Keep all original rows (raw ACC rows retained)
full_df <- analyze_acc(df, include_burst_rows = TRUE)

# Advanced metrics (requires: install.packages("moments"))
gps_df <- analyze_acc(df, advanced = TRUE)
```

**GPS–ACC matching parameter:**

| Parameter | Description | Default |
|-----------|-------------|---------|
| `adj_gps_max_min` | Max minutes the GPS fix can be before **or** after the burst start time (GPS must be exactly one row before `ACC_START`) | `2` |



---

### `fix_gps_time_order()`

Repairs corrupted timestamps inside GPS sequences. Some tags occasionally write a bad timestamp, so the recorded time steps backwards even though the fixes themselves are sound:

```
19:20:08   lon 34.471325
19:20:09   lon 34.471455
19:20:10   lon 34.471592
19:20:09   lon 34.471638   <- time goes back; position keeps advancing
19:20:12   lon 34.471958
```

The position moves smoothly throughout, so the row order is correct and only the clock is wrong — that row should read `19:20:11`.

```r
# Inspect first, without changing anything
invisible(fix_gps_time_order(df, update_cols = FALSE))

# Repair, then review what changed
df     <- fix_gps_time_order(df)
report <- attr(df, "gps_time_repairs")
subset(report, !repaired)          # cases needing a manual look
```

**Corrections only ever move forward.** A corrupted reading is one whose seconds field failed to increment, so the recorded time is always *behind* the true one. No fix is ever moved to an earlier time. The replacement is the smallest forward value that restores a strictly increasing sequence:

```
recorded   34, 41, 40, 43, 42, 45, 44, 47
repaired   34, 41, 42, 43, 44, 45, 46, 47      +2 s on three rows
```

Setting `forward_only = FALSE` additionally allows a transposition to be repaired by swapping two recorded timestamps back into order (shifts of ±1 s). That is off by default because it moves a fix backwards in time.

**Which side is wrong?** A backward step means one of the two rows is faulty, and position decides which. If the *earlier* row sits more than `max_jump_m` away from the clean sequence that follows, it is a spurious fix rather than a clock fault — it is reported with `method = "flagged"` and nothing is rewritten, because anchoring on it would drag sound timestamps forward and destroy the burst. Only when the track is continuous is the later row treated as the corrupt one and repaired.

**Not every inversion is a clock fault.** Sometimes the row *before* the inversion is a spurious fix — a bad position that happens to carry a late timestamp. Anchoring on it would drag the good rows that follow forward and destroy a real sequence, so two guards prevent that:

- if that row sits more than `max_jump_m` from the sequence that follows, it is the outlier and is flagged, not repaired;
- if accommodating it would require rewriting more than `max_consecutive` rows, it is the likelier fault by parsimony and is flagged instead. This guard does not use coordinates, so it also protects a stationary bird where position gives no clue.

Flagged rows appear in the report with `repaired = FALSE` and a reason, and their timestamps are left exactly as recorded for you to inspect or drop.

**How it decides.** Every backward step between two consecutive GPS rows of the same individual is a candidate. Before rewriting anything the function checks the coordinates: the fix must stay within `max_jump_m` (default 1000 m) of its temporally adjacent neighbours. If the position jumped too, the problem is not merely a clock fault — the case is reported but left untouched for you to inspect. The replacement time is interpolated from the surrounding sound fixes, or continued at the sequence own sampling rate when the run ends before recovering.

**Spatial objects.** `sf` and `move2` objects are returned with their class, geometry and track metadata intact, and their coordinates are read from the geometry column when `Latitude`/`Longitude` are absent. If no coordinates can be found at all the function warns, because the position check that separates a clock fault from a spurious fix cannot run without them.

**What it never does:** reorder rows, alter coordinates, or touch ACC rows. A GPS timestamp falling slightly after the following `ACC_START` is the normal acquisition lag, not a fault, and is ignored.

| Parameter | Description | Default |
|-----------|-------------|---------|
| `max_jump_m` | Max distance (m) to adjacent fixes for a repair to be accepted | `1000` |
| `max_gap_sec` | Only inspect inversions inside a fix sequence this tight | `60` |
| `forward_only` | Never move a timestamp to an earlier time | `TRUE` |
| `max_consecutive` | Max rows rewritten to accommodate one earlier row | `2` |
| `update_cols` | Write repaired times back into all time columns | `TRUE` |

Run it before `detect_gps_burst()` so that burst detection sees a clean, monotone time series.

