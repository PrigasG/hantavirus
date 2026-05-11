# R/data_utils.R
# Functions for pulling CDC NNDSS hantavirus data and managing the local RDS cache.
# All functions are pure (no side effects except the write_* helpers).

# ------------------------------------------------------------
# API pull
# ------------------------------------------------------------

pull_hantavirus_year <- function(year, weeks = NULL) {
  where <- paste0(
    "year='", year, "'",
    " AND upper(label) like '%HANTAVIRUS%'"
  )
  if (!is.null(weeks) && length(weeks) > 0) {
    weeks <- sort(unique(as.integer(weeks)))
    where <- paste0(where, " AND week in('", paste(weeks, collapse = "','"), "')")
  }

  raw <- httr2::request(CDC_API_URL) |>
    httr2::req_url_query(
      `$limit` = 50000,
      `$where` = where
    ) |>
    httr2::req_timeout(60) |>
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE)

  if (length(raw) == 0) return(tibble())

  df <- as_tibble(raw)

  # Normalise column names to snake_case.
  names(df) <- names(df) |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_replace_all("_+$", "")

  # Guarantee required columns exist before selecting.
  needed_cols <- c(
    "year", "week", "label", "states",
    "m1", "m2", "m3", "m4"
  )
  for (col in setdiff(needed_cols, names(df))) df[[col]] <- NA

  area_raw <- str_squish(str_to_upper(df$states))
  area <- AREA_NAME_LOOKUP[area_raw]
  area[is.na(area)] <- str_to_title(str_to_lower(area_raw[is.na(area)]))

  df |>
    mutate(
      year                  = as.integer(year),
      week                  = as.integer(week),
      current_week          = clean_num(m1),
      previous_52_weeks_max = clean_num(m2),
      cum_ytd_current_year  = clean_num(m3),
      cum_ytd_previous_year = clean_num(m4),
      condition             = label,
      area                  = unname(area)
    ) |>
    left_join(STATE_ABBR_LOOKUP, by = "area") |>
    mutate(
      geography_type = case_when(
        is_national_area(area) ~ "National",
        !is.na(state_abbr)     ~ "State",
        TRUE                   ~ "Other"
      )
    ) |>
    select(
      year, week, condition, area, state_abbr, geography_type,
      current_week, previous_52_weeks_max,
      cum_ytd_current_year, cum_ytd_previous_year
    ) |>
    arrange(year, week, condition, area)
}

# Pulls multiple years and removes duplicate rows.
pull_hantavirus <- function(years, weeks = NULL) {
  map(years, pull_hantavirus_year, weeks = weeks) |>
    list_rbind() |>
    distinct()
}

# ------------------------------------------------------------
# Cache read / write
# ------------------------------------------------------------

read_cached_data <- function() {
  if (file.exists(DATA_CACHE_FILE)) readRDS(DATA_CACHE_FILE) else tibble()
}

read_cache_meta <- function() {
  if (file.exists(DATA_META_FILE)) {
    readRDS(DATA_META_FILE)
  } else {
    list(
      last_pulled = NA_character_,
      latest_year = NA_integer_,
      latest_week = NA_integer_,
      rows        = 0L
    )
  }
}

cache_age_hours <- function(meta = read_cache_meta()) {
  pulled <- suppressWarnings(as.POSIXct(meta$last_pulled, tz = Sys.timezone()))
  if (is.na(pulled)) return(Inf)
  as.numeric(difftime(Sys.time(), pulled, units = "hours"))
}

cache_health <- function(meta = read_cache_meta(), max_age_hours = 24) {
  age <- cache_age_hours(meta)
  if (is.infinite(age) || is.na(meta$rows) || meta$rows == 0) {
    "empty"
  } else if (age > max_age_hours) {
    "stale"
  } else {
    "fresh"
  }
}

write_cached_data <- function(df) {
  saveRDS(df, DATA_CACHE_FILE)

  meta <- list(
    last_pulled = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    latest_year = if (nrow(df) > 0) max(df$year, na.rm = TRUE) else NA_integer_,
    latest_week = if (nrow(df) > 0) max(df$week, na.rm = TRUE) else NA_integer_,
    rows        = nrow(df)
  )

  saveRDS(meta, DATA_META_FILE)
  invisible(meta)
}

# ------------------------------------------------------------
# Smart refresh
# ------------------------------------------------------------
# Strategy:
#   "full"                  -> re-pull every requested year, replace cache entirely.
#   "missing_and_current"   -> keep cached rows for years we are NOT touching;
#                              always re-pull current_year; pull years absent from cache.

refresh_cached_data <- function(years, weeks = NULL, mode = c("missing_and_current", "full")) {
  mode    <- match.arg(mode)
  old     <- read_cached_data()
  has_old <- nrow(old) > 0
  weeks   <- if (is.null(weeks) || length(weeks) == 0) 1:53 else sort(unique(as.integer(weeks)))

  if (mode == "full" || !has_old) {
    new_data <- pull_hantavirus(years, weeks = weeks)
    write_cached_data(new_data)
    return(new_data)
  }

  current_year         <- max(years, na.rm = TRUE)
  cached_years         <- unique(old$year)
  # Years requested but absent from cache (excluding current, which is always refreshed).
  missing_years        <- setdiff(setdiff(years, current_year), cached_years)
  # Years we keep verbatim from cache (not current, not newly requested missing).
  passthrough_years    <- setdiff(cached_years, c(current_year, missing_years))

  touched_years <- c(current_year, missing_years)
  rows_kept <- old |>
    filter(
      year %in% passthrough_years |
        !(year %in% touched_years & week %in% weeks)
    )
  current_pull <- pull_hantavirus(current_year, weeks = weeks)
  missing_pull <- if (length(missing_years) > 0) pull_hantavirus(missing_years, weeks = weeks) else tibble()

  combined <- bind_rows(rows_kept, current_pull, missing_pull) |>
    distinct() |>
    arrange(year, week, condition, area)

  write_cached_data(combined)
  combined
}
