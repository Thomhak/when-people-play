# Figures of "What gives way to play?": theme, palettes, labels, and one function per figure. Sourced after
# R/helpers.R.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(dplyr)
  library(tidyr)
})

# ---- Labels, palettes, theme -----------------------------------------------------------------------------------------

LAB_PARTS <- c(
  sleep = "Sleep", personal_care = "Personal care", household = "Household & family",
  work = "Work", other_digital = "Other digital media",
  offline_leisure = "Offline leisure & social", travel = "Travel",
  exercise = "Exercise", education = "Education", gaming = "Video game play", play = "Video game play")

# Activities by mean minutes per diary day.
ACT_ORDER <- c("sleep", "other_digital", "work", "personal_care", "offline_leisure", "household", "travel", "education",
               "exercise")
act_lab   <- \(x, order = ACT_ORDER) factor(unname(LAB_PARTS[x]), levels = unname(LAB_PARTS[order]))

# One colour per activity (Okabe-Ito plus three); play is dark grey in the flow diagram.
pal_activity <- c("Video game play" = "#886BEE", "Sleep" = "#56B4E9", "Other digital media" = "#0072B2",
                  "Work" = "#D55E00", "Household & family" = "#E69F00", "Offline leisure & social" = "#CC79A7",
                  "Personal care" = "#F0E442", "Travel" = "#009E73", "Exercise" = "#1B2A6B", "Education" = "#87544B")
PLAY_GREY <- "#3D3D3D"
pal_outcome  <- c("Affect" = "#0072B2", "Life satisfaction" = "#D55E00")
# Figure 1B: the dashed black line is drawn over the solid grey one.
pal_week  <- c("Weekday" = "#8C8C8C", "Weekend" = "#1A1A1A")

OUTCOME_LAB   <- c(affect = "Affect", lifesat = "Life satisfaction", life_sat = "Life satisfaction")
shape_outcome <- c("Affect" = 16, "Life satisfaction" = 17)
lab_outcome   <- function(x) factor(unname(OUTCOME_LAB[x]), levels = names(pal_outcome))

LAB_WB2   <- "Difference in wellbeing\n(points on the 0 to 100 scale)"
MIN_SHOWN <- 50                                             # a contrast is drawn when this many people can make it

theme_wpp <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor    = element_blank(),
      panel.grid.major    = element_line(colour = "grey92", linewidth = 0.35),
      panel.background    = element_rect(fill = "white", colour = NA),
      plot.background     = element_rect(fill = "white", colour = NA),
      panel.border        = element_rect(fill = NA, colour = "grey60", linewidth = 0.4),
      plot.title          = element_text(face = "bold", hjust = 0, size = rel(1),
                                         margin = margin(b = 6)),
      plot.title.position = "plot",
      plot.tag            = element_text(face = "bold", size = rel(1)),
      axis.title          = element_text(size = rel(0.9)),
      axis.text           = element_text(colour = "grey25"),
      strip.text          = element_text(size = rel(0.9), hjust = 0, margin = margin(2, 2, 4, 2)),
      strip.text.y        = element_text(hjust = 0.5, margin = margin(2, 2, 2, 4)),
      legend.position     = "bottom",
      legend.title        = element_text(size = rel(0.9)),
      legend.text         = element_text(size = rel(0.85)),
      legend.margin       = margin(0, 0, 0, 0),
      legend.box.spacing  = unit(6, "pt"),
      plot.margin         = margin(6, 8, 6, 6)
    )
}

# Panel tags on the title line.
tags_inline <- function() {
  theme(plot.tag.location = "plot", plot.tag.position = c(0, 1),
        plot.tag = element_text(face = "bold", hjust = 0, vjust = 1),
        plot.title = element_text(margin = margin(l = 14, b = 6)))
}

lab_num <- scales::label_number(style_negative = "minus")

# Diary clock: hours since midnight of the diary date (04:00 to 28:00).
clock_lab   <- function(h) sprintf("%02d:00", as.integer(round(h)) %% 24L)
hours_since <- function(t, t0) as.numeric(difftime(t, t0, units = "hours"))

zero_v <- function() geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.35, linetype = "22")
zero_h <- function() geom_hline(yintercept = 0, colour = "grey35", linewidth = 0.35, linetype = "22")

# ---- Figure 1: the data --------------------------------------------------------------------------------------------

# The participant with the most good diary days whose mean play is closest to the median.
anatomy_pick <- function(d) {
  pm  <- d |>
    filter(good_quality) |>
    summarise(n_good = n(), mean_gaming = mean(gaming), .by = pid)
  med <- median(pm$mean_gaming)
  pm |>
    filter(n_good == max(n_good)) |>
    arrange(abs(mean_gaming - med), pid) |>
    slice(1) |>
    mutate(median_person_mean = med)
}

# Figure 1A: one participant's diary days, the daily surveys and one 24-hour window.
panel_diary <- function(d, episodes, win, pid) {
  days <- d |>
    filter(.data$pid == .env$pid, good_quality) |>
    arrange(covered_date) |>
    mutate(day = as.integer(covered_date - min(covered_date)) + 1L,
           t0  = as.POSIXct(covered_date))
  ep <- episodes |>
    inner_join(days |> select(pid, daily_wave, day, t0), by = c("pid", "daily_wave")) |>
    mutate(x0 = pmax(hours_since(start_time, t0), 4), x1 = pmin(hours_since(end_time, t0), 28),
           activity = factor(LAB_PARTS[part], levels = names(pal_activity))) |>
    filter(x1 > x0)
  reps <- days |> filter(!is.na(survey_local_same)) |>
    transmute(day, x = hours_since(survey_local_same, t0))
  w    <- win |> filter(.data$pid == .env$pid) |>
    inner_join(days |> select(base_date = covered_date, day, t0), by = "base_date") |>
    arrange(day)
  w    <- w[ceiling(nrow(w) / 2), ]
  x    <- hours_since(w$t_start, w$t0)
  box  <- tibble(xmin = c(x, 4), xmax = c(28, x), day = c(w$day, w$day + 1L))
  ggplot() +
    geom_rect(data = ep, aes(xmin = x0, xmax = x1, ymin = day - 0.4, ymax = day + 0.4, fill = activity),
              show.legend = TRUE) +
    geom_rect(data = box, aes(xmin = xmin, xmax = xmax, ymin = day - 0.47, ymax = day + 0.47),
              fill = NA, colour = "black", linewidth = 0.6) +
    geom_point(data = reps, aes(x, day), shape = 21, size = 1.7, fill = "black", colour = "white", stroke = 0.45) +
    scale_fill_manual(values = pal_activity, limits = names(pal_activity), name = NULL) +
    scale_x_continuous(breaks = seq(4, 28, 4), labels = clock_lab, limits = c(4, 28),
                       expand = expansion(add = 0.3)) +
    scale_y_reverse(breaks = c(1, seq(5, max(days$day), 5)), expand = expansion(add = 0.6)) +
    guides(fill = guide_legend(nrow = 3)) +
    labs(title = "One participant's diary days, the daily surveys (dots), and one 24-hour window (outline)",
         x = "Clock time, from 04:00 to 04:00", y = "Study day") +
    theme_wpp() +
    theme(panel.grid.major.y = element_blank(),
          legend.key.size = unit(10, "pt"))
}

# Figure 1C: mean minutes per day with one between-person SD, and the share of days without the activity.
panel_composition <- function(tab1) {
  tc <- tab1 |>
    arrange(mean_min) |>
    mutate(activity = unname(LAB_PARTS[part]), y = row_number(),
           lo = pmax(mean_min - between_sd, 0), hi = mean_min + between_sd,
           zero = case_when(pct_zero == 0 ~ "0%", pct_zero < 1 ~ "<1%",
                            .default = sprintf("%.0f%%", pct_zero)))
  ggplot(tc, aes(mean_min, y)) +
    geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.45, colour = "grey45") +
    geom_point(aes(fill = activity), shape = 21, size = 2.3, colour = "grey15", stroke = 0.35) +
    scale_fill_manual(values = pal_activity, guide = "none") +
    scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0.02, 0.05))) +
    scale_y_continuous(breaks = tc$y, labels = tc$activity, expand = expansion(add = 0.6),
                       sec.axis = dup_axis(name = "Days at zero", labels = tc$zero)) +
    labs(title = "The day's composition", x = "Minutes per day", y = NULL) +
    theme_wpp() +
    theme(axis.title.y.right = element_text(size = rel(0.8), colour = "grey25"))
}

# Figure 1: (A) diary, (B) play by clock hour, (C) composition, (D) wellbeing measures.
fig_data <- function(d, episodes, win, tempo, comp, wd) {
  pa <- panel_diary(d, episodes, win, anatomy_pick(d)$pid)
  pc <- panel_composition(comp)
  tp <- tempo |>
    mutate(x = hour + 24 * (hour < 4) + 0.5,
           day = factor(if_else(weekend, "Weekend", "Weekday"), levels = names(pal_week))) |>
    arrange(day, x)
  pb <- ggplot(tp, aes(x, p, colour = day, linetype = day)) +
    geom_line(linewidth = 0.8) +
    scale_colour_manual(values = pal_week, name = NULL) +
    scale_linetype_manual(values = c(Weekday = "solid", Weekend = "42"), name = NULL) +
    scale_x_continuous(breaks = c(4, 12, 20, 28), labels = clock_lab, limits = c(4, 28), expand = expansion(add = 0.3)) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 1), limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
    labs(title = "When play happens", x = "Clock hour", y = "Diary days with play") +
    theme_wpp() + theme(legend.position = "bottom", legend.key.width = unit(18, "pt"))
  pd <- wd |>
    select(affect, life_sat) |>
    pivot_longer(everything(), names_to = "item", values_to = "score") |>
    mutate(item = lab_outcome(item)) |>
    ggplot(aes(score, fill = item)) +
    geom_histogram(binwidth = 5, boundary = 0, closed = "left") +
    facet_wrap(~item, ncol = 1) +
    scale_fill_manual(values = pal_outcome, guide = "none") +
    scale_x_continuous(breaks = seq(0, 100, 25), expand = expansion(add = 1)) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.08))) +
    labs(title = "Wellbeing", x = "Score (0 to 100)", y = "Measurements") +
    theme_wpp()
  pa / (pb | pc | pd) +
    plot_layout(heights = c(1.3, 1)) +
    plot_annotation(tag_levels = "A") &
    tags_inline()
}

# ---- Figure 2 (RQ1): what gives way to play ------------------------------------------------------------------------

# Minutes each activity loses on a play day, cut short or left out.
gives_way_flows <- function(pt) {
  con <- "play day vs no-play day"
  net <- pt$acct |> filter(activity != "gaming", contrast == con) |> transmute(activity, net = -est)
  frm <- pt$form |> filter(contrast == con, quantity %in% c("dropped", "shortened")) |>
    transmute(activity, how = if_else(quantity == "dropped", "Left out", "Cut short"), minutes = -est) |>
    pivot_wider(names_from = how, values_from = minutes)
  net |> left_join(frm, by = "activity") |>
    mutate(`Left out` = pmin(pmax(coalesce(`Left out`, 0), 0), net), `Cut short` = net - `Left out`) |>
    pivot_longer(c(`Cut short`, `Left out`), names_to = "how", values_to = "minutes") |>
    filter(minutes > 0)
}
# Whole numbers that add up to the rounded total.
round_parts <- function(parts) {
  out <- floor(parts); k <- round(sum(parts)) - sum(out)
  i <- order(parts - out, decreasing = TRUE)[seq_len(k)]
  out[i] <- out[i] + 1
  out
}
tint  <- function(col, f) { m <- grDevices::col2rgb(col); grDevices::rgb(t(m + (255 - m) * f), maxColorValue = 255) }
shade <- function(col, f) { m <- grDevices::col2rgb(col); grDevices::rgb(t(m * (1 - f)), maxColorValue = 255) }
# One stream of the flow diagram, from [l0, l1] at x0 to [r0, r1] at x1.
flow_ribbon <- function(x0, x1, l0, l1, r0, r1, n = 80) {
  t <- seq(0, 1, length.out = n); s <- t^3 * (10 - 15 * t + 6 * t^2)
  tibble(x = x0 + (x1 - x0) * t, ymin = l0 + (r0 - l0) * s, ymax = l1 + (r1 - l1) * s)
}
# Figure 2: play fans out into one stream per activity, which splits into cut short and left out.
fig_gives_way <- function(pt, slot = 14, gap = 4, sep = 30) {
  fl <- gives_way_flows(pt) |> pivot_wider(names_from = how, values_from = minutes, values_fill = 0) |>
    arrange(desc(net)) |> rename(cut = `Cut short`, left = `Left out`)
  total <- sum(fl$net); play <- PLAY_GREY; grey <- "grey35"
  h   <- pmax(fl$net, slot)
  top <- -cumsum(c(0, head(h + gap, -1)))
  fl  <- fl |> mutate(mid = top - h / 2, y1 = mid + net / 2, yc = y1 - cut, y0 = y1 - net,
                      l1 = cumsum(c(0, head(net, -1))), c1 = cumsum(c(0, head(cut, -1))), f1 = cumsum(c(0, head(left, -1))),
                      lab = unname(LAB_PARTS[activity]), col = unname(pal_activity[lab]), edge = shade(col, 0.3))
  centre <- (max(fl$y1) + min(fl$y0)) / 2
  p1  <- centre + total / 2
  how <- tibble(how = c("Cut short", "Left out"), v = c(sum(fl$cut), sum(fl$left)), r = round_parts(v),
                y1 = centre + (total + sep) / 2 - c(0, v[1] + sep), y0 = y1 - v, fill = c(grey, tint(grey, 0.45)))
  x <- c(1.5, 1.72, 4.55, 4.69, 7.55, 7.77)
  rib <- bind_rows(
    fl |> rowwise() |> reframe(id = paste(activity, "in"), fill = tint(col, 0.12), edge, a = 1, flow_ribbon(x[2], x[3], p1 - l1 - net, p1 - l1, y0, y1)),
    fl |> rowwise() |> reframe(id = paste(activity, "cut"), fill = tint(col, 0.12), edge, a = 0.92, flow_ribbon(x[4], x[5], yc, y1, how$y1[1] - c1 - cut, how$y1[1] - c1)),
    fl |> filter(left > 0) |> rowwise() |>
      reframe(id = paste(activity, "left"), fill = tint(col, 0.72), edge, a = 0.92, flow_ribbon(x[4], x[5], y0, yc, how$y1[2] - f1 - left, how$y1[2] - f1)))
  ggplot() +
    geom_ribbon(data = rib, aes(x, ymin = ymin, ymax = ymax, group = id, fill = fill, colour = edge, alpha = a), linewidth = 0.2) +
    annotate("rect", xmin = x[1], xmax = x[2], ymin = p1 - total, ymax = p1, fill = play, colour = shade(play, 0.3), linewidth = 0.2) +
    geom_rect(data = fl, aes(xmin = x[3], xmax = x[4], ymin = y0, ymax = y1, fill = col, colour = edge), linewidth = 0.2) +
    geom_rect(data = how, aes(xmin = x[5], xmax = x[6], ymin = y0, ymax = y1, fill = fill), colour = shade(grey, 0.3), linewidth = 0.2) +
    annotate("text", x = x[1] - 0.1, y = centre, label = "Video game\nplay", hjust = 1, vjust = -0.15, size = 3.7, fontface = "bold", lineheight = 0.95) +
    annotate("text", x = x[1] - 0.1, y = centre, label = paste0(round(total), " minutes"), hjust = 1, vjust = 1.5, size = 3.5) +
    geom_label(data = fl, aes(x = x[3] - 0.07, y = mid, label = paste0(lab, "  ", round(net))), hjust = 1, size = 3.2, fill = "white", alpha = 0.88,
               linewidth = 0, label.padding = unit(2.2, "pt")) +
    geom_text(data = how, aes(x = x[6] + 0.1, y = (y0 + y1) / 2, label = how), hjust = 0, vjust = -0.15, size = 3.7, fontface = "bold") +
    geom_text(data = how, aes(x = x[6] + 0.1, y = (y0 + y1) / 2, label = paste(r, "minutes")), hjust = 0, vjust = 1.5, size = 3.5) +
    scale_fill_identity() + scale_colour_identity() + scale_alpha_identity() +
    scale_x_continuous(limits = c(0.2, 9.1), expand = c(0, 0)) + scale_y_continuous(expand = expansion(mult = 0.03)) +
    labs(x = NULL, y = NULL) +
    theme_wpp() +
    theme(panel.grid = element_blank(), panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          panel.border = element_blank(), axis.text = element_blank(), axis.ticks = element_blank())
}

# ---- Figures 3 to 5 (RQ2 and RQ3) and the appendix figures --------------------------------------------------------

# Posterior distributions of contrasts for both measures, one row per label.
halfeye_panel <- function(dr, rows) {
  x <- dr |> filter(fit %in% WB_MAIN) |> mutate(outcome = lab_outcome(fit), row = factor(row, levels = rev(rows)))
  ggplot(x, aes(value, row, colour = outcome, fill = outcome, shape = outcome)) +
    zero_v() +
    ggdist::stat_halfeye(aes(group = outcome), .width = c(0.66, 0.95), point_interval = ggdist::mean_qi, normalize = "xy",
                         scale = 0.82, slab_alpha = 0.32, slab_colour = NA, interval_size_range = c(0.45, 1.25), fatten_point = 1.5,
                         position = position_dodge(width = 0.86)) +
    scale_colour_manual(values = pal_outcome, name = NULL) +
    scale_fill_manual(values = pal_outcome, name = NULL) +
    scale_shape_manual(values = shape_outcome, name = NULL) +
    scale_x_continuous(labels = lab_num) +
    scale_y_discrete(drop = FALSE, expand = expansion(add = c(0.25, 0.75))) +
    labs(x = LAB_WB2, y = NULL) +
    theme_wpp() + theme(axis.text.y = element_text(colour = "black"), panel.grid.major.y = element_blank())
}
# Figure 3: (A) 30 minutes cut short for play, (B) an activity left out for play.
fig_presence_amount <- function(draws) {
  pa <- halfeye_panel(draws |> filter(kind == "cut") |> mutate(row = as.character(act_lab(activity))), unname(LAB_PARTS[ACT_ORDER])) +
    labs(title = "Cut short: 30 minutes move into play from")
  pb <- halfeye_panel(draws |> filter(kind == "left") |> mutate(row = as.character(act_lab(activity))), unname(LAB_PARTS[ACT_ORDER])) +
    labs(title = "Left out: play takes the time of") + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  (pa | pb) + plot_layout(guides = "collect") + plot_annotation(tag_levels = "A") & tags_inline() & theme(legend.position = "bottom")
}
# Figure 4: the contrast of Figure 3A from 5 to 60 minutes.
fig_minutes <- function(cut, upto = 60) {
  x <- cut |> filter(fit %in% WB_MAIN, n_pids >= MIN_SHOWN, moved <= upto) |> mutate(outcome = lab_outcome(fit), activity = act_lab(activity))
  ggplot(x, aes(moved, est, colour = outcome, fill = outcome, linetype = outcome)) +
    zero_h() +
    geom_vline(xintercept = 30, colour = "grey45", linewidth = 0.3, linetype = "13") +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.13, colour = NA) +
    geom_ribbon(aes(ymin = lo66, ymax = hi66), alpha = 0.22, colour = NA) +
    geom_line(linewidth = 0.7) +
    facet_wrap(~activity, ncol = 3, axes = "all_x") +
    scale_colour_manual(values = pal_outcome, name = NULL) +
    scale_fill_manual(values = pal_outcome, name = NULL) +
    scale_linetype_manual(values = c("Affect" = "solid", "Life satisfaction" = "42"), name = NULL) +
    scale_x_continuous(breaks = seq(0, upto, 10), limits = c(0, upto), expand = expansion(mult = c(0.02, 0.04))) +
    scale_y_continuous(labels = lab_num, breaks = scales::breaks_width(1)) +
    coord_cartesian(ylim = c(floor(min(x$lo)), ceiling(max(x$hi)))) +
    labs(x = "Minutes moved into play from the activity", y = LAB_WB2) +
    theme_wpp() + theme(legend.position = "bottom", legend.key.width = unit(26, "pt"), legend.text = element_text(size = rel(1)),
                        panel.spacing.x = unit(12, "pt"), panel.spacing.y = unit(10, "pt"), panel.grid.minor = element_blank())
}
# Figure 5: play against another replacement of an activity left out.
fig_replacements <- function(draws, repl, shown = c("offline_leisure", "exercise")) {
  ok <- repl |> filter(fit == "affect", n_pids >= MIN_SHOWN) |> select(activity, other)
  x  <- draws |> filter(kind == "replacement", activity %in% shown) |> semi_join(ok, by = c("activity", "other")) |>
    mutate(row = as.character(act_lab(other)),
           head = factor(paste(unname(LAB_PARTS[activity]), "left out"), levels = paste(unname(LAB_PARTS[shown]), "left out")))
  halfeye_panel(x, unname(LAB_PARTS[ACT_ORDER])) +
    facet_wrap(~head, nrow = 1) +
    labs(x = "Wellbeing with play as the replacement minus wellbeing with the other replacement\n(points on the 0 to 100 scale)",
         y = "Play takes the time instead of") +
    theme(legend.position = "bottom", panel.spacing.x = unit(14, "pt"))
}
# Every replacement comparison; a dot marks an interval that excludes zero.
fig_replacement_matrix <- function(repl) {
  ab <- intersect(ACT_ORDER, ABSENT)
  x <- repl |> filter(fit %in% WB_MAIN, n_pids >= MIN_SHOWN) |>
    mutate(outcome = lab_outcome(fit), left = factor(unname(LAB_PARTS[activity]), levels = rev(unname(LAB_PARTS[ab]))),
           other = act_lab(other), clear = lo > 0 | hi < 0)
  ggplot(x, aes(other, left, fill = est)) +
    geom_tile(colour = "white", linewidth = 0.6) +
    geom_text(aes(label = scales::label_number(accuracy = 0.1, style_negative = "minus")(est)), size = 2.6, colour = "grey10") +
    geom_point(data = \(z) filter(z, clear), aes(other, left), inherit.aes = FALSE, shape = 16, size = 0.9, colour = "grey10",
               position = position_nudge(y = -0.3)) +
    facet_wrap(~outcome, nrow = 1) +
    scale_fill_gradient2(low = "#D55E00", mid = "white", high = "#0072B2", midpoint = 0, limits = c(-4, 4), oob = scales::squish,
                         name = "Play minus the other replacement (points)") +
    scale_x_discrete(guide = guide_axis(angle = 40)) +
    labs(x = "Other replacement", y = "Activity left out") +
    theme_wpp(11) + theme(panel.grid = element_blank(), legend.key.width = unit(40, "pt"), legend.key.height = unit(7, "pt"),
                          legend.title.position = "top")
}
# Mean residual by tenths of each part's amount.
fig_shape <- function(shape) {
  sh <- shape |> filter(fit %in% WB_MAIN) |>
    mutate(outcome = lab_outcome(fit), part = factor(unname(LAB_PARTS[part]), levels = unname(LAB_PARTS[c("play", ACT_ORDER)])))
  ggplot(sh, aes(centred_log_ratio, mean_residual, colour = outcome, shape = outcome)) +
    zero_h() +
    geom_line(linewidth = 0.4, alpha = 0.5) +
    geom_linerange(aes(ymin = mean_residual - se, ymax = mean_residual + se), linewidth = 0.5) +
    geom_point(size = 1.3) +
    scale_colour_manual(values = pal_outcome, name = NULL) +
    scale_shape_manual(values = shape_outcome, name = NULL) +
    scale_x_continuous(labels = lab_num) +
    scale_y_continuous(labels = lab_num) +
    facet_wrap(~part, nrow = 3, scales = "free_x") +
    labs(x = "Amount of the part: its log-ratio relative to the person's own mean when present",
         y = "Mean residual \u00b1 1 standard error\n(points on the 0 to 100 scale)") +
    theme_wpp(11) +
    theme(panel.spacing.x = unit(8, "pt"))
}
