library(tidyverse)
library(readxl)
library(gganimate)

# =============================================================================
# Competing risks teaching animations
#
# Outcome of interest: neuropathy. Competing event: permanent treatment
# discontinuation (neuropathy is not observed after discontinuation).
#
# Three outputs, meant to be shown in this order:
#   "naive"   - animation: 1 - KM for neuropathy, discontinuation treated as
#               censoring
#   "compare" - animation: the Aalen-Johansen cumulative incidence (CIF)
#               added, showing how far 1 - KM overstates the risk, and that
#               the arm comparison changes
#   "stacked" - static chart: per arm, the three states (neuropathy /
#               discontinued / event-free) adding to 100%
# =============================================================================

# -----------------------------
# Parameters (edit these)
# -----------------------------
data_file   <- "Data_Time_to_event_competing_risk.xlsx"
views       <- c("naive", "compare", "stacked")   # which outputs to make
report_time <- 12    # months; the time point quoted in the end-of-animation summary
n_steps     <- 200   # animation time steps (frames before the end pause)
end_pause   <- 20    # frames that hold the final picture

# -----------------------------
# 0. Groups, outcomes and colours
# -----------------------------
groups       <- c("Experimental", "Standard of care")
group_colors <- c(Experimental = "#1b9e77", `Standard of care` = "#7570b3")
outcomes     <- c("Censored", "Neuropathy", "Discontinued")   # codes 0, 1, 2

lighten <- function(col, amount = 0.55) {
  rgb(t(col2rgb(col) * (1 - amount) + 255 * amount), maxColorValue = 255)
}
# At risk = muted shade; every end state = full group colour (told apart by shape)
state_colors <- c(
  group_colors,
  setNames(lighten(group_colors), paste(groups, "At risk")),
  setNames(rep(group_colors, 3), paste(rep(groups, 3), rep(outcomes, each = 2))),
  Neutral = "grey25",
  Naive   = "grey10"
)
marker_shapes <- c("At risk" = 16, Neuropathy = 16, Discontinued = 4, Censored = 1)
marker_sizes  <- c("At risk" = 0.6, Neuropathy = 1.8, Discontinued = 1.8, Censored = 1.6)

# Stacked chart: neuropathy = group colour, discontinued = grey, event-free = pale group colour
band_levels <- c("Event-free", "Discontinued", "Neuropathy")
band_fills  <- c(
  setNames(group_colors, paste(groups, "Neuropathy")),
  setNames(rep("grey60", 2), paste(groups, "Discontinued")),
  setNames(lighten(group_colors, 0.82), paste(groups, "Event-free"))
)

# -----------------------------
# 1. Read the data
# -----------------------------
surv_data <- read_excel(data_file, sheet = "Patient data") |>
  transmute(
    id      = subject_id,
    group   = factor(treatment, levels = groups),
    time    = followup_months,
    status  = first_event_code,                   # 0 censored, 1 neuropathy, 2 discontinued
    outcome = outcomes[first_event_code + 1]
  )
stopifnot(!anyNA(surv_data$group), all(surv_data$status %in% 0:2))

n <- nrow(surv_data)

# Individuals panel: one row per patient, arms in two blocks (Experimental on top).
# Rows are placed on a fixed 0-ind_height scale so the panel height does not
# depend on n.
ind_height <- 130
gap_rows   <- 12
surv_data <- surv_data |>
  arrange(group, id) |>
  mutate(row   = row_number() + gap_rows * (as.integer(group) - 1),
         y_pos = ind_height * (1 - (row - 0.5) / (n + gap_rows)))

max_time <- max(surv_data$time)
fu_end   <- surv_data |> group_by(group) |> summarise(fu_end = max(time))

x_right <- max_time + 0.5
left_w  <- 0.24 * x_right       # left margin for the key and y-axis labels
time_grid <- seq(0, max_time, length.out = n_steps)

# -----------------------------
# 2. Estimators (per arm)
# -----------------------------
# At each distinct event time:
#   n_risk     = patients still in follow-up and event-free just before t
#   event_free = KM for "any event"                     S(t)
#   cif_*      = Aalen-Johansen: sum of S(t-) * d_k / n_risk
#   km_*       = 1 - KM treating the other event as censoring (the naive approach)
# Tied times are handled by working with distinct times.
aj_by_group <- function(d) {
  ev_times <- sort(unique(d$time[d$status > 0]))
  n_risk   <- map_dbl(ev_times, ~ sum(d$time >= .x))
  d_neuro  <- map_dbl(ev_times, ~ sum(d$time == .x & d$status == 1))
  d_disc   <- map_dbl(ev_times, ~ sum(d$time == .x & d$status == 2))
  s_any    <- cumprod(1 - (d_neuro + d_disc) / n_risk)
  s_before <- c(1, head(s_any, -1))
  tibble(
    time       = c(0, ev_times),
    event_free = c(1, s_any),
    cif_neuro  = c(0, cumsum(s_before * d_neuro / n_risk)),
    cif_disc   = c(0, cumsum(s_before * d_disc  / n_risk)),
    km_neuro   = c(0, 1 - cumprod(1 - d_neuro / n_risk)),
    km_disc    = c(0, 1 - cumprod(1 - d_disc  / n_risk))
  )
}

est <- surv_data |>
  group_by(group) |>
  group_modify(~ aj_by_group(.x)) |>
  mutate(interval = row_number()) |>
  ungroup() |>
  left_join(fu_end, by = "group")

value_at <- function(g, col, tt) {
  e <- filter(est, group == g, time <= tt)
  e[[col]][nrow(e)]
}

# Cross-check the hand-written Aalen-Johansen against survival::survfit
if (requireNamespace("survival", quietly = TRUE)) {
  fit <- survival::survfit(
    survival::Surv(time, factor(status, 0:2)) ~ group, data = surv_data
  )
  ps     <- summary(fit, times = report_time, extend = TRUE)
  theirs <- t(ps$pstate[, match(c("1", "2"), fit$states)])
  ours   <- sapply(groups, function(g) c(value_at(g, "cif_neuro", report_time),
                                         value_at(g, "cif_disc",  report_time)))
  stopifnot(isTRUE(all.equal(unname(ours), unname(theirs), tolerance = 1e-8)))
}

# Each frame: the steps reached so far, plus an end point at the cursor.
# Curves stop at each arm's last follow-up time.
frame_steps <- function(tt) {
  est |>
    filter(time <= pmin(tt, fu_end)) |>
    group_by(group) |>
    group_modify(function(d, key) {
      bind_rows(d, mutate(slice_tail(d, n = 1), time = min(tt, d$fu_end[1])))
    }) |>
    ungroup() |>
    mutate(t = tt)
}
est_frames <- map(time_grid, frame_steps) |> list_rbind()

# Individual patients over time
anim_data <- expand_grid(surv_data, t = time_grid) |>
  mutate(
    kind  = if_else(t < time, "At risk", outcome),
    state = paste(group, kind),
    trace = paste(group, "At risk"),
    x     = pmin(t, time),
    size  = marker_sizes[kind]
  )

fmt_pct <- function(x) if_else(is.na(x), "NR", paste0(formatC(100 * x, format = "f", digits = 1), "%"))

# -----------------------------
# 3. Animations: "naive" and "compare"
# -----------------------------
make_anim <- function(view) {
  stopifnot(view %in% c("naive", "compare"))

  curve_panels <- "Cumulative incidence of neuropathy"
  panel_levels <- c("Individuals", curve_panels)
  pf <- function(x) factor(x, levels = panel_levels)
  at_end <- function(t) if_else(t >= max_time - 1e-9, 1, 0)

  # --- Individuals panel ---
  ind <- mutate(anim_data, panel = pf("Individuals"))

  # --- Curves ---
  methods <- switch(view, naive = "km_neuro", compare = c("cif_neuro", "km_neuro"))
  lines <- est_frames |>
    pivot_longer(all_of(methods), names_to = "method", values_to = "value") |>
    mutate(
      panel    = pf(curve_panels),
      col_key  = as.character(group),
      linetype = if (view == "naive") "solid" else if_else(method == "km_neuro", "22", "solid"),
      line_id  = paste(group, method)
    ) |>
    # Steps drawn as segments (a flat piece, then the drop/rise at the next time)
    # rather than geom_step: avoids path tweening, which is slow and fragile
    group_by(t, line_id) |>
    mutate(x_next = lead(time), y_next = lead(value)) |>
    ungroup() |>
    filter(!is.na(x_next))
  lines <- bind_rows(
    mutate(lines, xs = time,   xe = x_next, ys = value, ye = value,  seg = "h"),
    mutate(lines, xs = x_next, xe = x_next, ys = value, ye = y_next, seg = "v")
  ) |>
    mutate(seg_id = paste(line_id, interval, seg))

  # --- Panel titles (drawn as text, strips are hidden) ---
  titles <- tibble(
    panel = pf(panel_levels),
    label = c(sprintf("Individual patients (n = %d)", n),
              switch(view,
                     naive   = "Neuropathy: 1 - KM, discontinuation treated as censored",
                     compare = "Neuropathy: Aalen-Johansen vs 1 - KM")),
    y = c(ind_height, 100) * 1.075
  )

  # --- Manual y axis for the curve panels ---
  y_ticks <- expand_grid(panel = pf(curve_panels), y = c(0, 25, 50, 75, 100)) |>
    mutate(label = paste0(y, "%"))
  y_title <- tibble(panel = pf(curve_panels),
                    # 1 - KM is not a cumulative incidence when there are competing
                    # events, so the naive view is labelled for what it is
                    label = switch(view, naive   = "1 - KM for neuropathy",
                                         compare = "Probability of neuropathy"))

  # --- Key in the Individuals panel margin ---
  key_pts <- tibble(
    panel = pf("Individuals"),
    label = c("At risk", "Neuropathy", "Discontinued", "Censored"),
    y     = ind_height * c(0.64, 0.555, 0.47, 0.385),
    col   = c("grey70", "grey25", "grey25", "grey25")
  )
  group_lab <- surv_data |>
    group_by(group) |>
    summarise(y = mean(y_pos)) |>
    mutate(panel = pf("Individuals"), state = as.character(group))

  # --- End-of-animation summary ---
  # Value columns sit just after the longest label (labels differ by view)
  val_x <- switch(view, naive = 0.31, compare = 0.355)
  ann_row <- function(panel, y, name, vals) {
    tibble(panel = pf(panel), y = y,
           x = c(0.02, val_x, val_x + 0.03, val_x + 0.06) * x_right,
           hjust = c(0, 1, 0.5, 0),
           who = c("Neutral", groups[1], "Neutral", groups[2]),
           label = c(name, vals[1], "vs", vals[2]))
  }
  vals <- function(col) fmt_pct(map_dbl(groups, value_at, col = col, tt = report_time))
  summary_txt <- switch(view,
    naive = ann_row(curve_panels, 72, sprintf("1 - KM at %g months:", report_time),
                    vals("km_neuro")),
    compare = bind_rows(
      ann_row(curve_panels, 66, sprintf("Aalen-Johansen at %g m:", report_time),
              vals("cif_neuro")),
      ann_row(curve_panels, 57, sprintf("1 - KM at %g m:", report_time),
              vals("km_neuro"))
    )
  )
  summary_txt <- mutate(summary_txt, id = row_number())

  # Line-type key (compare view only), top left of the curve panel
  lt_key <- if (view == "compare") {
    tibble(panel = pf(curve_panels), y = c(93, 85),
           lt = c("solid", "22"),
           label = c("Aalen-Johansen (competing risks)",
                     "1 - KM (discontinuation censored)"))
  } else NULL

  expand_end <- function(d) {
    if (is.null(d)) return(NULL)
    expand_grid(d, t = time_grid) |> mutate(alpha_val = at_end(t))
  }

  cursor_df <- expand_grid(panel = pf(panel_levels), t = time_grid)

  # --- Plot ---
  p <- ggplot() +
    geom_vline(data = cursor_df, aes(xintercept = t),
               color = "grey35", linewidth = 0.6, linetype = "dashed")

  p <- p +
    # Individuals: faint trace from time 0, then a marker for the current state
    geom_segment(data = ind,
                 aes(x = 0, xend = x, y = y_pos, yend = y_pos, color = trace, group = id),
                 linewidth = 0.25, alpha = 0.6) +
    geom_point(data = ind,
               aes(x = x, y = y_pos, color = state, shape = kind, size = size, group = id),
               stroke = 0.8) +
    scale_shape_manual(values = marker_shapes, guide = "none") +
    scale_size_identity() +

    # Curves
    geom_segment(data = lines,
                 aes(x = xs, xend = xe, y = 100 * ys, yend = 100 * ye,
                     color = col_key, linetype = linetype, group = seg_id),
                 linewidth = 1.2, lineend = "square") +
    scale_linetype_identity() +

    # Reference line at report_time, appears at the end
    geom_segment(data = expand_end(tibble(panel = pf(curve_panels))),
                 aes(x = report_time, xend = report_time, y = 0, yend = 100,
                     alpha = alpha_val),
                 color = "grey20", linewidth = 0.5, linetype = "dotted") +

    # Manual y axis for the curve panels
    geom_segment(data = tibble(panel = pf(curve_panels)),
                 aes(x = 0, xend = 0, y = 0, yend = 100), color = "grey30", linewidth = 1) +
    geom_segment(data = y_ticks,
                 aes(x = -0.05 * left_w, xend = 0, y = y, yend = y),
                 color = "grey30", linewidth = 0.8) +
    geom_text(data = y_ticks,
              aes(x = -0.09 * left_w, y = y, label = label),
              hjust = 1, size = 4.5, color = "#333333") +
    geom_text(data = y_title,
              aes(x = -0.72 * left_w, y = 50, label = label),
              angle = 90, size = 5.5, color = "#333333") +

    # Time-zero line in the Individuals panel
    geom_vline(data = tibble(panel = pf("Individuals")), aes(xintercept = 0),
               color = "grey30", linewidth = 0.3) +

    # Panel titles, centred on the panel (including the left margin)
    geom_text(data = titles, aes(x = (x_right - left_w) / 2, y = y, label = label),
              hjust = 0.5, size = 6.5, fontface = "bold", color = "#333333") +

    # Key and arm labels for the Individuals panel
    geom_point(data = key_pts,
               aes(x = -0.93 * left_w, y = y, shape = label),
               color = key_pts$col, size = 2.6, stroke = 1) +
    geom_text(data = key_pts,
              aes(x = -0.85 * left_w, y = y, label = label),
              hjust = 0, size = 4.5, color = "grey25") +
    geom_text(data = group_lab,
              aes(x = -0.12 * left_w, y = y, label = state, color = state),
              angle = 90, size = 5, fontface = "bold") +

    # End-of-animation summary
    geom_text(data = expand_end(summary_txt),
              aes(x = x, y = y, label = label, color = who, hjust = hjust,
                  alpha = alpha_val, group = id),
              size = 5, fontface = "bold")

  if (view == "compare") {
    p <- p +
      geom_segment(data = lt_key,
                   aes(x = 0.02 * x_right, xend = 0.09 * x_right, y = y, yend = y,
                       linetype = lt),
                   color = "grey25", linewidth = 1.1) +
      geom_text(data = lt_key,
                aes(x = 0.11 * x_right, y = y, label = label),
                hjust = 0, size = 4.5, color = "grey25")
  }

  p <- p +
    scale_color_manual(values = state_colors, guide = "none") +
    scale_alpha_identity() +
    facet_grid(panel ~ ., scales = "free_y", space = "free_y") +
    coord_cartesian(clip = "off") +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0.03, 0.13))) +
    scale_x_continuous(breaks = seq(0, floor(max_time), by = 3),
                       limits = c(-left_w, x_right), expand = expansion(0)) +
    labs(x = "Months", y = NULL) +
    theme_minimal(base_size = 16) +
    theme(
      strip.text       = element_blank(),
      axis.text.y      = element_blank(),
      axis.ticks.y     = element_blank(),
      axis.text.x      = element_text(size = 18),
      axis.title.x     = element_text(size = 18),
      plot.background  = element_rect(fill = "#FCF7E4", color = NA),
      panel.background = element_rect(fill = "#FCF7E4", color = NA),
      legend.position  = "none",
      panel.grid       = element_blank(),
      panel.border     = element_rect(color = "grey30", linewidth = 1.2, fill = NA),
      panel.spacing    = unit(1.2, "lines"),
      axis.line.x      = element_line(color = "grey30", linewidth = 1.2),
      axis.ticks.x     = element_line(color = "grey30", linewidth = 1),
      plot.margin      = margin(t = 10, r = 15, b = 10, l = 15)
    ) +
    transition_time(t) +
    ease_aes("linear")

  # end_pause frames count towards nframes, so nframes = n_steps + end_pause
  renderer <- if (requireNamespace("gifski", quietly = TRUE)) {
    gifski_renderer(loop = FALSE)
  } else {
    magick_renderer(loop = FALSE)
  }
  anim <- animate(p, nframes = n_steps + end_pause, fps = 10, end_pause = end_pause,
                  width = 900, height = 950,
                  renderer = renderer)
  out <- sprintf("neuropathy_competing_risks_%s.gif", view)
  anim_save(out, anim)
  invisible(out)
}

# -----------------------------
# 4. Static chart: "stacked"
# -----------------------------
# One panel per arm. At every time the three states add to 100%:
#   neuropathy (Aalen-Johansen CIF) + discontinued (CIF) + event-free (KM, any event).
make_stacked <- function() {
  pf <- function(x) factor(x, levels = groups)
  left_s <- 2.8    # left margin (months) for the y-axis labels

  bands <- est |>
    group_by(group) |>
    mutate(xmin = time, xmax = lead(time, default = fu_end[1])) |>
    ungroup()
  bands <- bind_rows(
    mutate(bands, band = "Neuropathy",   ymin = 0,                    ymax = cif_neuro),
    mutate(bands, band = "Discontinued", ymin = cif_neuro,            ymax = cif_neuro + cif_disc),
    mutate(bands, band = "Event-free",   ymin = cif_neuro + cif_disc, ymax = 1)
  ) |>
    mutate(panel = pf(as.character(group)), fill_key = paste(group, band),
           ymin = 100 * ymin, ymax = 100 * ymax)

  band_txt <- map(groups, function(g) {
    n1 <- value_at(g, "cif_neuro", report_time)
    n2 <- value_at(g, "cif_disc",  report_time)
    tibble(panel = pf(g), x = report_time + 0.25,
           y = 100 * c(n1 / 2, n1 + n2 / 2, (1 + n1 + n2) / 2),
           label = paste(c("Neuropathy", "Discontinued", "Event-free"),
                         fmt_pct(c(n1, n2, 1 - n1 - n2))),
           col = c("white", "white", "grey15"))
  }) |> list_rbind()

  note_txt <- tibble(panel = pf(groups), y = 92,
                     label = "Bands = Aalen-Johansen estimates")

  titles  <- tibble(panel = pf(groups), label = groups)
  y_ticks <- expand_grid(panel = pf(groups), y = c(0, 25, 50, 75, 100)) |>
    mutate(label = paste0(y, "%"))

  p <- ggplot() +
    geom_rect(data = bands,
              aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
                  fill = fill_key, color = fill_key),
              linewidth = 0.2) +            # outline in the fill colour hides hairline seams
    scale_fill_manual(values = band_fills, guide = "none") +
    scale_color_manual(values = band_fills, guide = "none") +
    geom_vline(xintercept = report_time, color = "grey20", linewidth = 0.5,
               linetype = "dotted") +
    geom_text(data = band_txt, aes(x = x, y = y, label = label),
              color = band_txt$col, hjust = 0, size = 4.5, fontface = "bold") +
    geom_text(data = note_txt, aes(x = 0.02 * x_right, y = y, label = label),
              hjust = 0, size = 4.5, fontface = "bold", color = "grey25") +
    # Panel headings, centred on the panel (including the left margin)
    geom_text(data = titles, aes(x = (x_right - left_s) / 2, y = 107.5, label = label),
              hjust = 0.5, size = 6.5, fontface = "bold", color = "#333333") +
    # Manual y axis
    geom_segment(data = tibble(panel = pf(groups)),
                 aes(x = 0, xend = 0, y = 0, yend = 100), color = "grey30", linewidth = 1) +
    geom_segment(data = y_ticks, aes(x = -0.2, xend = 0, y = y, yend = y),
                 color = "grey30", linewidth = 0.8) +
    geom_text(data = y_ticks, aes(x = -0.35, y = y, label = label),
              hjust = 1, size = 4.5, color = "#333333") +
    geom_text(data = tibble(panel = pf(groups)),
              aes(x = -0.8 * left_s, y = 50, label = "Probability"),
              angle = 90, size = 5.5, color = "#333333") +
    facet_wrap(~panel, ncol = 1) +
    coord_cartesian(ylim = c(0, 100), clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0.03, 0.13))) +
    scale_x_continuous(breaks = seq(0, floor(max_time), by = 3),
                       limits = c(-left_s, x_right), expand = expansion(0)) +
    labs(x = "Months", y = NULL) +
    theme_minimal(base_size = 16) +
    theme(
      strip.text       = element_blank(),
      axis.text.y      = element_blank(),
      axis.ticks.y     = element_blank(),
      axis.text.x      = element_text(size = 18),
      axis.title.x     = element_text(size = 18),
      plot.background  = element_rect(fill = "#FCF7E4", color = NA),
      panel.background = element_rect(fill = "#FCF7E4", color = NA),
      panel.grid       = element_blank(),
      panel.border     = element_rect(color = "grey30", linewidth = 1.2, fill = NA),
      panel.spacing    = unit(1.2, "lines"),
      axis.line.x      = element_line(color = "grey30", linewidth = 1.2),
      axis.ticks.x     = element_line(color = "grey30", linewidth = 1),
      plot.margin      = margin(t = 10, r = 15, b = 10, l = 15)
    )

  out <- "neuropathy_competing_risks_stacked.png"
  ggsave(out, p, width = 9, height = 8.5, dpi = 100, bg = "#FCF7E4")
  invisible(out)
}

# -----------------------------
# 5. Make the outputs
# -----------------------------
walk(views, function(v) if (v == "stacked") make_stacked() else make_anim(v))
