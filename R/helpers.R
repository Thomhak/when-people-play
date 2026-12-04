# Data preparation, models and contrasts for "What gives way to play?". Sourced by preprocessing.qmd and index.qmd.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(stringr)
})

# ---- Constants -------------------------------------------------------------------------------------------------------

# Diary category -> part. "Other" has been coded into the named categories before this map is used (code_other()).
ACTIVITY_MAP <- c(
  "Sleep"                         = "sleep",
  "Personal Care"                 = "personal_care",
  "Household and Family Care"     = "household",
  "Work and Employment"           = "work",
  "Video Gaming"                  = "gaming",
  "Other Digital Media Use"       = "other_digital",
  "Offline Leisure & Social Life" = "offline_leisure",
  "Travel and Transportation"     = "travel",
  "Exercise and Sports"           = "exercise",
  "Education"                     = "education"
)

PARTS <- c("gaming", "sleep", "other_digital", "work", "education", "household", "personal_care", "travel",
             "offline_leisure", "exercise")

DAY_MIN   <- 1440
DL_MIN    <- 10    # diary resolution in minutes
MIN_TOTAL <- 1350  # a window may leave at most 90 minutes unaccounted

DAY_TYPE_LEVELS <- c("work_day", "day_off", "weekend", "holiday_vacation", "other")

# Intake time zone -> IANA zone, so that survey times convert correctly across daylight-saving changes.
IANA_TZ <- c("GMT-0500" = "America/New_York", "GMT-0600" = "America/Chicago",
             "GMT-0700" = "America/Denver",   "GMT-0800" = "America/Los_Angeles",
             "GMT-0900" = "America/Anchorage", "GMT-1000" = "Pacific/Honolulu",
             "GMT+0000" = "Europe/London")

# ---- Data preparation ------------------------------------------------------------------------------------------------

# The three clean files, and the raw daily export, which alone carries the wave label the diary is keyed on.
read_open_play <- function(data_dir) {
  list(
    timeuse   = read_csv(file.path(data_dir, "timeuse.csv.gz"),      show_col_types = FALSE),
    daily     = read_csv(file.path(data_dir, "survey_daily.csv.gz"), show_col_types = FALSE),
    intake    = read_csv(file.path(data_dir, "survey_intake.csv.gz"), show_col_types = FALSE),
    daily_raw = read_csv(file.path(data_dir, "..", "raw", "survey_daily_raw.csv.gz"),
                         show_col_types = FALSE)
  )
}

# Diary participants from the UK soft launch.
uk_pilot_pids <- function(timeuse, intake) {
  intersect(unique(timeuse$pid), intake$pid[intake$country == "UK"])
}

# Gives every "Other" episode the category that `table` gives its typed description; episodes whose description is
# not in the table are dropped. Returns the coded diary and one record row per "Other" episode.
norm_other <- function(x) x |> str_to_lower() |> str_replace_all("[\u2018\u2019]", "'") |> str_squish()
code_other <- function(timeuse, table) {
  is_other <- timeuse$activity == "Other"
  key      <- norm_other(timeuse$activity_other)
  new      <- table$category[match(key, table$description)]
  stopifnot(!anyDuplicated(table$description), !any(table$category == "Other"), all(table$category %in% timeuse$activity),
            !any(is_other & is.na(timeuse$activity_other)))
  record <- tibble(pid = timeuse$pid, daily_wave = timeuse$daily_wave, date = timeuse$date,
                   minutes = as.numeric(difftime(timeuse$end_time, timeuse$start_time, units = "mins")),
                   description = match(key, unique(key[is_other])), category = new)[is_other, ]
  timeuse$activity[is_other & !is.na(new)] <- new[is_other & !is.na(new)]
  list(timeuse = timeuse[!(is_other & is.na(new)), ], record = record)
}

# Episodes with duration and part. A wave label with diaries on two arrival dates keeps the earliest.
prep_episodes <- function(timeuse) {
  timeuse |>
    mutate(
      dur_min = as.numeric(difftime(end_time, start_time, units = "mins")),
      part    = unname(ACTIVITY_MAP[activity])
    ) |>
    filter(!is.na(part)) |>
    filter(date == min(date), .by = c(pid, daily_wave))
}

# One row per diary day, minutes per part. The day runs from 04:00 to 04:00; its date is that of a first episode
# starting at 04:00, otherwise that of the minute-weighted median episode midpoint minus four hours.
prep_days <- function(episodes) {
  anchor <- episodes |>
    mutate(mid = start_time + dur_min * 30) |>
    arrange(pid, daily_wave, mid) |>
    mutate(cw = cumsum(dur_min), tot = sum(dur_min),
           first_start = min(start_time), .by = c(pid, daily_wave)) |>
    filter(cw >= tot / 2) |>
    slice_head(n = 1, by = c(pid, daily_wave)) |>
    transmute(pid, daily_wave,
              first_at_4   = hour(first_start) == 4 & minute(first_start) == 0,
              date_first   = as_date(first_start - dhours(4)),
              date_median  = as_date(mid - dhours(4)),
              covered_date = if_else(first_at_4, date_first, date_median))
  day <- episodes |>
    summarise(dur = sum(dur_min), .by = c(pid, daily_wave, date, part)) |>
    pivot_wider(names_from = part, values_from = dur, values_fill = 0)
  for (p in setdiff(PARTS, names(day))) day[[p]] <- 0
  day |>
    mutate(total_raw = rowSums(pick(all_of(PARTS)))) |>
    left_join(episodes |> distinct(pid, daily_wave, quality_flag),
              by = c("pid", "daily_wave")) |>
    left_join(anchor, by = c("pid", "daily_wave")) |>
    mutate(
      good_quality    = quality_flag == "Good quality",
      weekend_covered = wday(covered_date, week_start = 1) >= 6
    ) |>
    slice_min(date, n = 1, by = c(pid, daily_wave), with_ties = FALSE)
}

close_days <- function(day) {
  day |> mutate(across(all_of(PARTS), \(x) x / total_raw * DAY_MIN))
}

# UTC times -> local clock times labelled UTC, comparable with the diary times.
to_local_wallclock <- function(utc, tz) {
  out <- utc
  for (z in unique(na.omit(tz))) {
    m <- !is.na(tz) & tz == z
    out[m] <- force_tz(with_tz(utc[m], tzone = z), tzone = "UTC")
  }
  out[is.na(tz)] <- NA
  out
}

# Daily surveys with the raw wave label, local submission time and the items used.
prep_survey <- function(daily, daily_raw, intake) {
  keys <- daily_raw |>
    transmute(pid, date, original_wave = wave) |>
    filter(!is.na(original_wave)) |>
    distinct(pid, date, .keep_all = TRUE)
  person <- intake |>
    transmute(pid, iana_tz = unname(IANA_TZ[local_timezone]), qualified, panel_source)
  daily |>
    inner_join(keys, by = c("pid", "date")) |>
    left_join(person, by = "pid") |>
    mutate(
      survey_utc    = date,
      survey_local  = to_local_wallclock(date, iana_tz),
      baseline_day  = as_date(survey_local) - if_else(hour(survey_local) < 4, 1L, 0L),
      affect        = as.numeric(affective_valence),
      life_sat      = as.numeric(life_sat),
      had_stress    = had_stress == "Yes",
      day_type = factor(case_when(
        sleep_diary_day_type == "Regular work day" ~ "work_day",
        sleep_diary_day_type == "Regular day off"  ~ "day_off",
        sleep_diary_day_type == "Weekend"          ~ "weekend",
        sleep_diary_day_type %in% c("Holiday", "Vacation day") ~ "holiday_vacation",
        !is.na(sleep_diary_day_type) ~ "other"), levels = DAY_TYPE_LEVELS)
    ) |>
    select(pid, wave, original_wave, survey_utc, survey_local, baseline_day, iana_tz,
           affect, life_sat, had_stress, day_type, qualified, panel_source)
}

OUTCOME_COLS <- c("affect", "life_sat", "had_stress", "day_type")

# Each diary day with two surveys: *_same, made on the diary day itself, and *_next, made the day after. The diary's
# own submission gives the study day; a pairing whose dates do not fit is dropped.
link_diary_survey <- function(day, survey) {
  own <- day |>
    inner_join(survey |> select(pid, original_wave, wave, survey_utc, survey_local,
                                baseline_day, iana_tz, qualified, panel_source),
               by = c("pid", "daily_wave" = "original_wave"),
               relationship = "many-to-many") |>
    mutate(link_gap = as.numeric(covered_date - baseline_day)) |>
    slice_min(tibble(abs(coalesce(link_gap, -1) + 1), survey_utc), n = 1,
              by = c(pid, daily_wave), with_ties = FALSE) |>
    filter(is.na(link_gap) | link_gap %in% c(-1, 0)) |>
    slice_min(survey_utc, n = 1, by = c(pid, covered_date), with_ties = FALSE) |>
    rename(survey_local_own = survey_local, survey_utc_own = survey_utc,
           baseline_day_own = baseline_day)
  partner <- function(offset, suffix) {
    survey |>
      filter(!is.na(baseline_day)) |>
      slice_min(survey_utc, n = 1, by = c(pid, baseline_day), with_ties = FALSE) |>
      mutate(covered_date = baseline_day - offset) |>
      select(pid, covered_date, all_of(OUTCOME_COLS), survey_local) |>
      rename_with(\(x) paste0(x, suffix), all_of(c(OUTCOME_COLS, "survey_local")))
  }
  own |>
    left_join(partner(0L, "_same"), by = c("pid", "covered_date")) |>
    left_join(partner(1L, "_next"), by = c("pid", "covered_date")) |>
    mutate(
      window_end      = as.POSIXct(paste(covered_date + 1, "04:00:00"), tz = "UTC"),
      report_lag_same = as.numeric(difftime(survey_local_same, window_end, units = "hours")),
      report_lag_next = as.numeric(difftime(survey_local_next, window_end, units = "hours")),
      weekend_report  = wday(covered_date + 1, week_start = 1) >= 6
    ) |>
    arrange(pid, covered_date) |>
    mutate(study_day_c = as.numeric(scale(wave)))
}

zero_report <- function(day) {
  tibble(
    part = PARTS,
    pct_zero = vapply(PARTS, \(p) mean(day[[p]] == 0) * 100, numeric(1)),
    mean_min = vapply(PARTS, \(p) mean(day[[p]]), numeric(1))
  ) |> arrange(pct_zero)
}

# Minutes of [start, end) inside the clock hours [h1, h2), also across midnight.
overlap_minutes <- function(start, end, h1, h2) {
  base <- floor_date(start, "day")
  s <- as.numeric(difftime(start, base, units = "hours"))
  e <- as.numeric(difftime(end,   base, units = "hours"))
  w <- \(lo, hi) pmax(0, pmin(e, hi) - pmax(s, lo)) * 60
  w(h1, h2) + w(h1 - 24, h2 - 24) + w(h1 + 24, h2 + 24)
}

# Evaluates `expr` once and keeps the value in `file`.
cache_rds <- function(expr, file) {
  if (file.exists(file)) return(readRDS(file))
  val <- expr
  saveRDS(val, file)
  val
}

# ---- RQ1: what gives way to play -------------------------------------------------------------------------------------

SOMETIMES <- c("other_digital", "work", "household", "offline_leisure", "exercise", "travel", "education")

# Minutes of each activity on a day with play against the same person's day without (acct), and for the activities
# that do not happen every day the split into minutes lost by being left out (dropped) and by being cut short
# (shortened): minutes = D * usual + D * (minutes - usual). Linear mixed models.
play_transfer <- function(day) {
  rhs <- c("Dg_w", "ga_w", "Dg_b", "ga_b", "weekend", "study_day_c", "(1 | pid)")
  lab <- c(Dg_w = "play day vs no-play day", ga_w = "extra hour on a play day")
  x <- day |>
    mutate(Dg = as.numeric(gaming > 0)) |>
    mutate(rate_g = mean(Dg), gm = mean(gaming[gaming > 0]), .by = pid) |>
    mutate(Dg_w = Dg - rate_g, ga_w = if_else(Dg == 1, (gaming - gm) / 60, 0))
  per <- x |> distinct(pid, rate_g, gm)
  x <- x |>
    mutate(Dg_b = rate_g - mean(per$rate_g),
           ga_b = if_else(rate_g > 0, gm / 60 - mean(per$gm, na.rm = TRUE) / 60, 0))
  tidy <- function(m, a, q) {
    ci <- confint(m, parm = names(lab), method = "Wald")
    tibble(activity = a, contrast = unname(lab), quantity = q,
           est = unname(lme4::fixef(m)[names(lab)]), lo = ci[, 1], hi = ci[, 2])
  }
  acct <- purrr::map_dfr(PARTS, \(a) tidy(lme4::lmer(reformulate(rhs, response = a), data = x), a, "minutes"))
  form <- purrr::map_dfr(SOMETIMES, \(a) {
    xa <- x |>
      mutate(Dk = as.numeric(.data[[a]] > 0)) |>
      mutate(usual = mean(.data[[a]][Dk == 1]), .by = pid) |>
      mutate(part_presence = if_else(Dk == 1, usual, 0), part_amount = .data[[a]] - part_presence)
    bind_rows(
      tidy(lme4::lmer(reformulate(rhs, response = "part_presence"), data = xa), a, "dropped"),
      tidy(lme4::lmer(reformulate(rhs, response = "part_amount"),   data = xa), a, "shortened"),
      tidy(lme4::lmer(reformulate(rhs, response = "Dk"),            data = xa), a, "dp"),
      tidy(lme4::lmer(reformulate(rhs, response = a), data = xa |> filter(Dk == 1)), a, "dm"))
  })
  list(acct = acct, form = form, n_days = nrow(x), n_pids = n_distinct(x$pid))
}

# The same within regular work days and within days without work.
transfer_daytype <- function(d) {
  x <- d |> filter(!is.na(day_type_same), day_type_same != "other") |>
    mutate(kind = if_else(day_type_same == "work_day", "work day", "day without work"), weekend = weekend_covered)
  purrr::map_dfr(c("work day", "day without work"), \(k) {
    pt <- play_transfer(x |> filter(kind == k))
    pt$acct |> mutate(kind = k, n_days = pt$n_days, n_pids = pt$n_pids)
  })
}

# ---- The 24 hours before each daily survey ---------------------------------------------------------------------------

WIN_HOURS <- 24

# One row per daily survey with a previous survey and diaries for both days the window spans.
report_windows <- function(d) {
  has_next <- d |> transmute(pid, covered_date = covered_date - 1)
  d |>
    filter(!is.na(affect_next), !is.na(affect_same), !is.na(survey_local_next), !is.na(survey_local_same)) |>
    semi_join(has_next, by = c("pid", "covered_date")) |>
    transmute(pid, base_date = covered_date,
              t_report = survey_local_next, t_prev = survey_local_same,
              t_start  = t_report - hours(WIN_HOURS),
              gap_h    = as.numeric(difftime(t_report, t_prev, units = "hours")),
              affect = affect_next, affect_prev = affect_same,
              life_sat = life_sat_next, life_sat_prev = life_sat_same,
              weekend_start = weekend_covered, weekend_report, study_day_c,
              stress = had_stress_next)
}

# Sleep episodes no more than 10 minutes apart form one period, rejoining nights split at 04:00.
sleep_periods <- function(episodes) {
  episodes |>
    filter(part == "sleep") |>
    arrange(pid, start_time) |>
    mutate(new = is.na(lag(end_time)) | as.numeric(difftime(start_time, lag(end_time), units = "mins")) > 10, .by = pid) |>
    mutate(per = cumsum(new), .by = pid) |>
    summarise(sleep_on = min(start_time), sleep_off = max(end_time), .by = c(pid, per))
}

# Minutes of each part in each window, closed to 1,440, with the night (the longest sleep period of three hours or
# more) and play before it and since waking.
window_minutes <- function(win, episodes) {
  key <- c("pid", "base_date")
  ov  <- function(s, e, a, b) pmax(0, as.numeric(difftime(pmin(e, b), pmax(s, a), units = "mins")))
  night <- win |> select(all_of(key), t_start, t_report) |>
    inner_join(sleep_periods(episodes), by = "pid", relationship = "many-to-many") |>
    mutate(in_win = ov(sleep_on, sleep_off, t_start, t_report)) |>
    filter(in_win >= 180) |>
    slice_max(in_win, n = 1, by = all_of(key), with_ties = FALSE) |>
    transmute(pid, base_date, night_on = pmax(sleep_on, t_start), night_off = pmin(sleep_off, t_report),
              sleep_cut = sleep_on < t_start)
  x <- win |> select(all_of(key), t_start, t_report) |>
    left_join(night, by = key) |>
    inner_join(episodes |> select(pid, part, start_time, end_time), by = "pid", relationship = "many-to-many") |>
    filter(end_time > t_start, start_time < t_report) |>
    mutate(min     = ov(start_time, end_time, t_start, t_report),
           evening = ov(start_time, end_time, t_start, night_on),
           today   = ov(start_time, end_time, night_off, t_report))
  tot <- x |> summarise(across(c(min, evening, today), sum), .by = c(all_of(key), part))
  wide <- tot |> select(all_of(key), part, min) |>
    pivot_wider(names_from = part, values_from = min, values_fill = 0)
  for (p in setdiff(PARTS, names(wide))) wide[[p]] <- 0
  wide <- wide |> mutate(covered = rowSums(pick(all_of(PARTS)))) |> filter(covered >= MIN_TOTAL, covered <= DAY_MIN + 60)
  play <- tot |> filter(part == "gaming") |> transmute(pid, base_date, gaming_evening = evening, gaming_today = today)
  win |>
    inner_join(wide, by = key) |>
    left_join(night, by = key) |>
    left_join(play, by = key) |>
    mutate(across(c(gaming_evening, gaming_today), \(v) coalesce(v, 0)),
           scale = DAY_MIN / covered,
           across(c(all_of(PARTS), gaming_evening, gaming_today), \(v) v * scale),
           play_today = gaming_today, play_evening = gaming - gaming_today,
           rep_h = (hour(t_report) + minute(t_report) / 60 - 4) %% 24,
           evening_h = as.numeric(difftime(night_on, t_start, units = "hours")),
           night_h   = as.numeric(difftime(night_off, night_on, units = "hours")),
           today_h   = as.numeric(difftime(t_report, night_off, units = "hours")))
}

# The night in each window and the hours of play before it, within and between persons.
night_data <- function(win, d) {
  win |>
    filter(!is.na(night_on), !sleep_cut) |>
    left_join(d |> transmute(pid, base_date = covered_date, work_next = as.numeric(day_type_next == "work_day")),
              by = c("pid", "base_date")) |>
    mutate(noon    = as.POSIXct(paste(base_date, "12:00:00"), tz = tz(night_on)),
           onset_h = as.numeric(difftime(night_on, noon, units = "hours")),
           wake_h  = as.numeric(difftime(night_off, noon, units = "hours")) - 12,
           play_h  = play_evening / 60) |>
    mutate(play_b = mean(play_h), play_w = play_h - play_b, .by = pid) |>
    mutate(play_b = play_b - mean(play_b))
}

# Minutes of sleep onset, waking and night length per hour of play before the night, overall and before a work day
# or a day without work. Linear mixed models.
night_models <- function(nd) {
  ctl <- c("weekend_start", "study_day_c")
  est <- function(b, V, w, term) {
    e <- sum(w * b[names(w)]); se <- sqrt(drop(t(w) %*% V[names(w), names(w)] %*% w))
    tibble(term = term, est = e * 60, lo = (e - 1.96 * se) * 60, hi = (e + 1.96 * se) * 60)
  }
  purrr::imap_dfr(c(onset = "onset_h", wake = "wake_h", length = "night_h"), \(y, nm) {
    m  <- lme4::lmer(reformulate(c("play_w", "play_b", "work_next", ctl, "(1 + play_w | pid)"), response = y), data = nd)
    mi <- lme4::lmer(reformulate(c("play_w * work_next", "play_b", ctl, "(1 + play_w | pid)"), response = y), data = nd)
    b <- lme4::fixef(mi); V <- as.matrix(stats::vcov(mi))
    bind_rows(est(lme4::fixef(m), as.matrix(stats::vcov(m)), c(play_w = 1), "per hour of play"),
              est(b, V, c(play_w = 1), "before a day without work"),
              est(b, V, c(play_w = 1, `play_w:work_next` = 1), "before a work day"),
              est(b, V, c(`play_w:work_next` = 1), "difference")) |>
      mutate(outcome = nm, n = nrow(nd), n_pids = n_distinct(nd$pid), .before = 1)
  })
}

# ---- The wellbeing model ---------------------------------------------------------------------------------------------
# Ten parts; each enters with its presence and, when present, its centred log-ratio among the parts present.
# Sleep and personal care are always present and have an amount only.

WB_ORDER  <- c("play", "sleep", "exercise", "offline_leisure", "other_digital", "personal_care", "work", "household",
               "travel", "education")
WB_SPARSE <- setdiff(WB_ORDER, c("sleep", "personal_care"))
WB_RE     <- c("play", "sleep")                                       # amounts with a person-specific slope
WB_PW <- paste0("Pw_", WB_SPARSE); WB_PB <- paste0("Pb_", WB_SPARSE)
WB_ZW <- paste0("zw", seq_len(length(WB_ORDER) - 1)); WB_ZB <- paste0("zb", seq_len(length(WB_ORDER) - 1))
WB_IX <- c("ix_p_ww", "ix_p_wb")
WB_A  <- paste0("a_", WB_RE)
WB_WITHIN <- c(WB_PW, WB_ZW, WB_IX)                                   # the terms an edited window can change
WB_COV    <- c("lag_b", "lag_w", "weekend_start", "weekend_report", "study_day_c", "rep_h_w", "rep_h_b", "gap_c")
WB_MAIN   <- c("affect", "lifesat")
WB_FITS   <- c("affect", "lifesat", "affect_stress", "lifesat_stress", "affect_near24", "lifesat_near24")
WB_Y      <- c(affect = "affect", lifesat = "life_sat")

# Centred log-ratios among the parts present; zero for an absent part.
wb_clr <- function(X) {
  pres <- X > 0
  L <- log(ifelse(pres, X, 1))
  ifelse(pres, L - rowSums(L) / rowSums(pres), 0)
}
# Orthonormal basis: contrast m sets part m against the mean of the parts after it.
wb_basis <- function(D = length(WB_ORDER)) {
  V <- matrix(0, D, D - 1, dimnames = list(WB_ORDER, paste0("z", 1:(D - 1))))
  for (m in 1:(D - 1)) { r <- D - m; V[m, m] <- sqrt(r / (r + 1)); V[(m + 1):D, m] <- -1 / sqrt(r * (r + 1)) }
  V
}
# Person means: presence rates, centred log-ratios when present, and the play-by-work product.
wb_stats <- function(dat) {
  X <- as.matrix(dat[, WB_ORDER]); C <- wb_clr(X)
  pids <- sort(unique(dat$pid)); g <- factor(dat$pid, levels = pids)
  rate  <- apply(X > 0, 2, \(v) tapply(v, g, mean))
  cmean <- sapply(WB_ORDER, \(k) tapply(seq_len(nrow(X)), g, \(i) mean(C[i, k][X[i, k] > 0])))
  Pw <- (X > 0) - rate[as.integer(g), , drop = FALSE]
  list(pids = pids, rate = rate, cmean = cmean, grand_rate = colMeans(rate), grand_cmean = colMeans(cmean, na.rm = TRUE),
       ixmean = as.vector(tapply(Pw[, "play"] * Pw[, "work"], g, mean)))
}
# Model terms of windows: Pw_*/zw* presence and amount within persons, Pb_*/zb* between persons, a_* the amounts with
# person-specific slopes, ix_* play by work (the within-person product centred on the person's mean).
wb_design <- function(dat, st) {
  V <- wb_basis(); X <- as.matrix(dat[, WB_ORDER]); i <- match(dat$pid, st$pids)
  pres <- X > 0
  R <- st$rate[i, , drop = FALSE]; M <- st$cmean[i, , drop = FALSE]
  Pw <- pres - R; Pb <- sweep(R, 2, st$grand_rate)
  A  <- ifelse(pres & !is.na(M), wb_clr(X) - M, 0)
  B  <- ifelse(R > 0, sweep(M, 2, st$grand_cmean), 0)
  out <- cbind(Pw[, WB_SPARSE], A %*% V, Pb[, WB_SPARSE], B %*% V, A[, WB_RE])
  colnames(out) <- c(WB_PW, WB_ZW, WB_PB, WB_ZB, WB_A)
  out <- as_tibble(out)
  out$ix_p_ww <- out$Pw_play * out$Pw_work - st$ixmean[i]; out$ix_p_wb <- out$Pw_play * out$Pb_work
  out
}
# Analysis rows for one outcome, with the previous measure and the survey time split within and between persons.
wb_data <- function(win, y, ylag) {
  dat <- win |>
    filter(!is.na(night_on), !is.na(.data[[y]]), !is.na(.data[[ylag]])) |>
    mutate(play = gaming) |>
    mutate(lag_b = mean(.data[[ylag]]), lag_w = .data[[ylag]] - lag_b,
           rep_h_b = mean(rep_h), rep_h_w = rep_h - rep_h_b, .by = pid) |>
    mutate(rep_h_b = rep_h_b - mean(rep_h_b), gap_c = gap_h - 24)
  bind_cols(dat, wb_design(dat, wb_stats(dat)))
}
wb_formula <- function(y, extra = NULL) {
  as.formula(paste(y, "~", paste(c(WB_PW, WB_ZW, WB_IX, WB_PB, WB_ZB, WB_COV, extra), collapse = " + "), "+",
                   "(1 + Pw_play + a_play + a_sleep | pid)"))
}
# Data of each fit: the model ("affect", "lifesat"), with the stress item ("_stress"), surveys 22 to 26 hours apart
# ("_near24").
wb_fit_data <- function(win, nm) {
  y <- unname(WB_Y[sub("_.*", "", nm)]); ylag <- paste0(y, "_prev")
  kind <- sub("^[a-z]+_?", "", nm); if (kind == "") kind <- "main"
  switch(kind,
    main = wb_data(win, y, ylag),
    stress = wb_data(win |> filter(!is.na(stress)), y, ylag) |>
      mutate(stress_b = mean(stress), stress_w = stress - stress_b, .by = pid) |>
      mutate(stress_b = stress_b - mean(stress_b)),
    near24 = wb_data(win |> filter(abs(gap_h - 24) <= 2), y, ylag))
}
wb_fit_formula <- function(nm) {
  y <- unname(WB_Y[sub("_.*", "", nm)])
  wb_formula(y, extra = if (grepl("_stress$", nm)) c("stress_w", "stress_b"))
}

# ---- Contrasts -------------------------------------------------------------------------------------------------------
# A contrast is the expected difference between a window as recorded and the same window edited, averaged within
# persons over the windows where the edit is possible (ok), then over persons. cf makes the edited window.

wb_exchange <- function(from, to, t) list(                 # t minutes from one part to another
  ok = \(x) x[[from]] >= t + DL_MIN & x[[to]] > 0,
  cf = \(x) { x[[from]] <- x[[from]] - t; x[[to]] <- x[[to]] + t; x })
wb_left_out <- function(k, into) list(                     # part k left out, its minutes to part `into`
  ok = \(x) x[[k]] > 0 & x[[into]] > 0,
  cf = \(x) { x[[into]] <- x[[into]] + x[[k]]; x[[k]] <- 0; x })

ACTS    <- setdiff(WB_ORDER, "play")
ABSENT  <- setdiff(WB_SPARSE, "play")
MINUTES <- c(5, 10, 15, 20, 30, 45, 60, 90, 120)

wb_qs <- function(v) {
  v <- as.numeric(v); q <- unname(stats::quantile(v, c(.025, .17, .83, .975)))
  tibble(est = mean(v), lo = q[1], lo66 = q[2], hi66 = q[3], hi = q[4])
}
wb_pmean <- function(M, pid) { S <- rowsum(M, pid); S / as.vector(table(pid)[rownames(S)]) }

# Everything the manuscript takes from one fit: convergence (diag), activities cut short for play (cut), left out
# (left), play against another replacement (replacements), mean residuals by tenths of each part's amount (shape),
# posterior draws for the figures (draws) and the out-of-sample fit (elpd). The refit with added terms passes its
# own stats, design and within.
wb_results <- function(fit, dat, nm, keep_draws = FALSE, stats = wb_stats, design = wb_design, within = WB_WITHIN) {
  st <- stats(dat)
  dm <- posterior::as_draws_matrix(fit)
  dr <- matrix(as.vector(dm), nrow = nrow(dm), dimnames = list(NULL, colnames(dm)))
  B  <- dr[, paste0("b_", within)]
  terms <- c(within, WB_A)
  obs <- as.matrix(dat[, terms]); X <- as.matrix(dat[, WB_ORDER])
  stopifnot(max(abs(as.matrix(design(dat, st)[, terms]) - obs)) < 1e-9)
  delta <- function(ed, keep = TRUE) {
    rows <- which(ed$ok(dat) & keep)
    cf   <- dat[rows, c("pid", WB_ORDER)] |> ed$cf()
    list(pm = wb_pmean(as.matrix(design(cf, st)[, terms]) - obs[rows, , drop = FALSE], dat$pid[rows]), rows = rows,
         minutes = mean(tapply(rowSums(abs(as.matrix(cf[, WB_ORDER]) - X[rows, , drop = FALSE])) / 2, dat$pid[rows], mean)))
  }
  pop  <- \(pd) drop(B %*% colMeans(pd$pm[, within, drop = FALSE]))
  size <- \(pd) tibble(n_pids = nrow(pd$pm), n_windows = length(pd$rows), minutes = pd$minutes)
  kept <- list()
  keep <- function(kind, activity, other, v) {
    if (keep_draws) kept[[length(kept) + 1]] <<- tibble(fit = nm, kind = kind, activity = activity, other = other,
                                                        draw = seq_along(v), value = v)
    wb_qs(v)
  }

  cut <- purrr::pmap_dfr(expand_grid(k = ACTS, m = MINUTES), \(k, m) {
    pd <- delta(wb_exchange(k, "play", m)); v <- pop(pd)
    bind_cols(tibble(fit = nm, activity = k, moved = m), size(pd),
              share = length(pd$rows) / sum(X[, k] > 0 & X[, "play"] > 0),
              if (m == 30) keep("cut", k, NA_character_, v) else wb_qs(v)) })
  left <- purrr::pmap_dfr(expand_grid(k = ABSENT, into = WB_ORDER) |> filter(k != into), \(k, into) {
    pd <- delta(wb_left_out(k, into)); v <- pop(pd)
    bind_cols(tibble(fit = nm, activity = k, into = into), size(pd),
              if (into == "play") keep("left", k, NA_character_, v) else wb_qs(v)) })
  replacements <- purrr::pmap_dfr(expand_grid(k = ABSENT, other = ACTS) |> filter(k != other), \(k, other) {
    a <- delta(wb_left_out(k, "play"), dat[[other]] > 0); b <- delta(wb_left_out(k, other), dat$play > 0)
    stopifnot(identical(a$rows, b$rows))
    bind_cols(tibble(fit = nm, activity = k, other = other), size(a), keep("replacement", k, other, pop(a) - pop(b))) })

  A  <- wb_clr(X) - st$cmean[match(dat$pid, st$pids), ]
  res <- stats::residuals(fit, method = "posterior_epred", draw_ids = seq(1, brms::ndraws(fit), by = 4))[, "Estimate"]
  shape <- purrr::map_dfr(WB_ORDER, \(p) {
    i <- which(X[, p] > 0)
    tibble(tenth = ntile(A[i, p], 10), a = A[i, p], res = res[i]) |>
      summarise(n = n(), centred_log_ratio = mean(a), mean_residual = mean(res),
                se = stats::sd(res) / sqrt(n()), .by = tenth) |>
      arrange(tenth) |> mutate(fit = nm, part = p, .before = 1) })

  s <- summary(fit); fx <- rbind(s$fixed, s$spec_pars)
  n_div <- sum(brms::nuts_params(fit, pars = "divergent__")$Value)
  list(diag = tibble(fit = nm, n = nrow(dat), n_pids = n_distinct(dat$pid), max_rhat = max(fx$Rhat),
                     min_bulk = min(fx$Bulk_ESS), min_tail = min(fx$Tail_ESS), divergent = n_div),
       shape = shape, cut = cut, left = left, replacements = replacements,
       draws = bind_rows(kept), elpd = wb_elpd(fit))
}
# Pointwise leave-one-out fit, and the difference between two fits to the same windows.
wb_elpd <- function(fit) {
  l <- brms::loo(fit)
  list(pointwise = unname(l$pointwise[, "elpd_loo"]), k_high = sum(l$diagnostics$pareto_k > 0.7))
}
elpd_diff <- function(a, b) {
  stopifnot(length(a$pointwise) == length(b$pointwise))
  d <- a$pointwise - b$pointwise
  tibble(elpd_diff = sum(d), se_diff = sqrt(length(d)) * stats::sd(d), k_high = max(a$k_high, b$k_high))
}

# ---- Robustness checks -----------------------------------------------------------------------------------------------

# Reverse direction: minutes and presence of each part in the next window per 10 points of wellbeing.
wb_reverse <- function(win) {
  win <- win |> filter(!is.na(night_on)) |> mutate(play = gaming)
  nxt <- win |> transmute(pid, base_date = base_date - 1, weekend_next = weekend_report,
                          !!!setNames(lapply(WB_ORDER, as.name), paste0("n_", WB_ORDER)))
  purrr::map_dfr(WB_Y, .id = "outcome", \(y) {
    x <- win |> inner_join(nxt, by = c("pid", "base_date")) |> filter(!is.na(.data[[y]])) |>
      mutate(y_b = mean(.data[[y]]), y_w = (.data[[y]] - y_b) / 10, .by = pid)
    purrr::map_dfr(WB_ORDER, \(k) {
      xx <- x |> mutate(nk = .data[[paste0("n_", k)]], ck_b = mean(.data[[k]]) / 60, ck_w = .data[[k]] / 60 - ck_b, .by = pid) |>
        mutate(pk = as.numeric(nk > 0))
      f   <- \(resp) lme4::lmer(reformulate(c("y_w", "y_b", "ck_w", "ck_b", "weekend_report", "weekend_next", "study_day_c",
                                              "(1 | pid)"), response = resp), data = xx)
      one <- \(m, q) { ci <- stats::confint(m, parm = "y_w", method = "Wald")
        tibble(part = k, quantity = q, est = lme4::fixef(m)[["y_w"]], lo = ci[1], hi = ci[2]) }
      bind_rows(one(f("nk"), "minutes"), if (k %in% WB_SPARSE) one(f("pk"), "presence"))
    }) |> mutate(n = nrow(x), n_pids = n_distinct(x$pid))
  })
}

# Zeros replaced by c minutes (multiplicative replacement, Martin-Fernandez et al., 2003), then the log-ratio
# coordinates of the whole window within (qw*) and between (qb*) persons.
ZR_C   <- c(1, 6.5, 30)
ZR_LAB <- paste(ZR_C, "min")
ZR_QW <- paste0("qw", seq_len(length(WB_ORDER) - 1)); ZR_QB <- paste0("qb", seq_len(length(WB_ORDER) - 1)); ZR_A <- paste0("qa_", WB_RE)
zr_replace <- function(X, c_min) { z <- X == 0; ifelse(z, c_min, X * (1 - rowSums(z) * c_min / rowSums(X))) }
zr_clr     <- function(X, c_min) { L <- log(zr_replace(X, c_min)); L - rowMeans(L) }
zr_stats <- function(dat, c_min) {
  pids  <- sort(unique(dat$pid))
  cmean <- wb_pmean(zr_clr(as.matrix(dat[, WB_ORDER]), c_min), dat$pid)[as.character(pids), , drop = FALSE]
  list(pids = pids, c_min = c_min, cmean = cmean, grand_cmean = colMeans(cmean))
}
zr_design <- function(dat, st) {
  V <- wb_basis(); M <- st$cmean[match(dat$pid, st$pids), , drop = FALSE]
  A <- zr_clr(as.matrix(dat[, WB_ORDER]), st$c_min) - M
  out <- cbind(A %*% V, sweep(M, 2, st$grand_cmean) %*% V, A[, WB_RE])
  colnames(out) <- c(ZR_QW, ZR_QB, ZR_A)
  as_tibble(out)
}
zr_fit_data <- function(win, nm, c_min) {
  dat <- wb_fit_data(win, nm)
  bind_cols(dat, zr_design(dat, zr_stats(dat, c_min)))
}
zr_formula <- function(y) {
  as.formula(paste(y, "~", paste(c(ZR_QW, ZR_QB, WB_COV), collapse = " + "), "+ (1 +", paste(ZR_A, collapse = " + "), "| pid)"))
}
# The RQ2 contrasts of one fit, by the same edits as wb_results().
zr_results <- function(fit, dat, nm, c_min) {
  st <- zr_stats(dat, c_min)
  dm <- posterior::as_draws_matrix(fit)
  B  <- matrix(as.vector(dm), nrow = nrow(dm), dimnames = list(NULL, colnames(dm)))[, paste0("b_", ZR_QW)]
  obs <- as.matrix(dat[, ZR_QW])
  stopifnot(max(abs(as.matrix(zr_design(dat, st)[, ZR_QW]) - obs)) < 1e-9)
  one <- function(kind, k, ed) {
    rows <- which(ed$ok(dat)); cf <- dat[rows, c("pid", WB_ORDER)] |> ed$cf()
    pm <- wb_pmean(as.matrix(zr_design(cf, st)[, ZR_QW]) - obs[rows, , drop = FALSE], dat$pid[rows])
    bind_cols(tibble(fit = nm, c_min = c_min, kind = kind, activity = k, n_pids = nrow(pm), n_windows = length(rows)),
              wb_qs(drop(B %*% colMeans(pm))))
  }
  s <- summary(fit); fx <- rbind(s$fixed, s$spec_pars)
  n_div <- sum(brms::nuts_params(fit, pars = "divergent__")$Value)
  list(diag = tibble(fit = nm, c_min = c_min, n = nrow(dat), n_pids = n_distinct(dat$pid), max_rhat = max(fx$Rhat),
                     min_bulk = min(fx$Bulk_ESS), min_tail = min(fx$Tail_ESS), divergent = n_div),
       contrasts = bind_rows(purrr::map_dfr(ACTS, \(k) one("cut", k, wb_exchange(k, "play", 30))),
                             purrr::map_dfr(ABSENT, \(k) one("left", k, wb_left_out(k, "play")))),
       elpd = wb_elpd(fit))
}

# Added terms: the presence of each activity that can be absent times the presence (xp_*) and the amount (xa_*) of
# play, centred on the person's mean.
AX_TERMS <- setdiff(c(paste0("xp_", ABSENT), paste0("xa_", ABSENT)), "xp_work")
ax_products <- function(D) {
  P <- cbind(sapply(ABSENT, \(k) D[[paste0("Pw_", k)]] * D$Pw_play), sapply(ABSENT, \(k) D[[paste0("Pw_", k)]] * D$a_play))
  colnames(P) <- c(paste0("xp_", ABSENT), paste0("xa_", ABSENT))
  P[, AX_TERMS, drop = FALSE]
}
ax_stats <- function(dat) {
  st <- wb_stats(dat)
  st$xmean <- wb_pmean(ax_products(wb_design(dat, st)), dat$pid)[as.character(st$pids), , drop = FALSE]
  st
}
ax_design <- function(dat, st) {
  D <- wb_design(dat, st)
  bind_cols(D, as_tibble(ax_products(D) - st$xmean[match(dat$pid, st$pids), , drop = FALSE]))
}
ax_fit_data <- function(win, nm) {
  dat <- wb_fit_data(win, nm)
  bind_cols(dat, ax_design(dat, ax_stats(dat))[, AX_TERMS])
}

# Robustness values (Cinelli & Hazlett, 2020) on the fixed-effects counterpart of the model, with measured day-level
# variables as benchmarks.
wb_sensitivity <- function(dat, y, targets, bench) {
  within <- c(WB_WITHIN, "lag_w", "rep_h_w", "weekend_start", "weekend_report", "study_day_c", "gap_c")
  dm  <- function(v) { v <- as.numeric(v); v - stats::ave(v, dat$pid) }
  X   <- sapply(within, \(v) dm(dat[[v]])); Y <- dm(dat[[y]]); n_pid <- n_distinct(dat$pid)
  rv  <- function(f) ifelse(f > 0, 0.5 * (sqrt(f^4 + 4 * f^2) - f^2), 0)
  f0  <- stats::lm(Y ~ X - 1); df <- f0$df.residual - n_pid
  purrr::map_dfr(targets, \(tg) {
    j  <- match(tg, within)
    cf <- summary(f0)$coefficients[paste0("X", tg), ]; t <- cf[["t value"]] * sqrt(df / f0$df.residual)
    f  <- abs(t) / sqrt(df); fa <- f - stats::qt(.975, df - 1) / sqrt(df - 1)
    bm <- purrr::imap_dfr(bench, \(bn, bname) {
      Zb <- sapply(bn, \(v) dm(dat[[v]])); if (is.null(dim(Zb))) Zb <- matrix(Zb, ncol = 1)
      part_r2 <- \(full, red) (sum(red$residuals^2) - sum(full$residuals^2)) / sum(red$residuals^2)
      tibble(benchmark = as.character(bname),
             r2_y = part_r2(stats::lm.fit(cbind(X, Zb), Y), stats::lm.fit(X, Y)),
             r2_d = part_r2(stats::lm.fit(cbind(X[, -j], Zb), X[, j]), stats::lm.fit(X[, -j], X[, j])))
    })
    tibble(outcome = y, term = tg, est = cf[["Estimate"]], rv = rv(f), rv_alpha = rv(fa), benchmarks = list(bm))
  })
}
