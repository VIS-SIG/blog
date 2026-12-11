# Wonderful Wednesday, December 2026: Treatment Safety
# Is the new treatment safer, or are patients simply stopping it earlier?
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ragg)

path <- "Data_Time_to_event_competing_risk.xlsx"
lab_exp <- "Experimental"
lab_soc <- "Standard of care"

d <- read_excel(path, sheet = "Patient data") |>
  mutate(
    arm  = factor(treatment, levels = c(lab_exp, lab_soc)),
    t    = followup_months,
    ev   = first_event_code,
    tadm = as.numeric(administrative_followup_months),   # stored as text in the Excel file
    reason = recode(discontinuation_reason, "Gastrointestinal intolerance" = "GI intolerance")
  )

#####
# Rates for Figure 2
#####
fmt_ci <- function(x, d = 2) sprintf(paste0("%.", d, "f (95%% CI %.", d, "f to %.", d, "f)"), x[1], x[2], x[3])

rates <- d |>
  group_by(arm) |>
  summarise(n = n(), neu = sum(ev == 1), months = sum(t), .groups = "drop") |>
  mutate(rate100 = 100 * neu / months)
r <- setNames(split(rates, rates$arm), rates$arm)
rate_ci <- t(sapply(levels(d$arm), function(a) 100 * poisson.test(r[[a]]$neu, r[[a]]$months)$conf.int))
rates$rate_lo <- rate_ci[as.character(rates$arm), 1]
rates$rate_hi <- rate_ci[as.character(rates$arm), 2]

pt <- poisson.test(c(r[[lab_exp]]$neu, r[[lab_soc]]$neu), c(r[[lab_exp]]$months, r[[lab_soc]]$months))
irr <- c(pt$estimate, pt$conf.int)

#####
# Design
#####
ink      <- "#1D1D1B"
grey_txt <- "#6B6B67"
col_neu  <- "#A63A2B"
col_dis  <- "#3E5A75"
col_cen  <- "#6B6B67"
col_bar  <- "#93938F"
col_gap  <- "#C6CFD8"   # time after discontinuation
fam <- "Liberation Sans"   
arm_col <- setNames(c(col_neu, col_neu), c(lab_exp, lab_soc))
arm_lty <- setNames(c("solid", "22"), c(lab_exp, lab_soc))

theme_ww <- function(base = 11) {
  theme_classic(base_family = fam, base_size = base) +
    theme(
      text = element_text(colour = ink),
      axis.line = element_line(colour = ink, linewidth = 0.3),
      axis.ticks = element_line(colour = ink, linewidth = 0.3),
      axis.text = element_text(colour = ink, size = base - 1),
      axis.title = element_text(colour = ink, size = base - 0.5),
      plot.title = element_text(face = "plain", size = base + 3, lineheight = 1.15,
                                margin = margin(b = 14)),
      plot.title.position = "plot",
      plot.caption = element_text(hjust = 0, size = base - 2.5, colour = grey_txt,
                                  lineheight = 1.25, margin = margin(t = 12)),
      plot.caption.position = "plot",
      strip.background = element_blank(),
      strip.text = element_blank(),
      legend.position = "none",
      plot.margin = margin(16, 22, 12, 16)
    )
}
authors <- "Steffen Jeske and Dennis Busse"
src <- paste("Data: PSI VIS SIG Wonderful Wednesday, Nov 2026 (simulated)",
             paste("Graphic:", authors), sep = "  ·  ")

#####
# Figure 1: swimmer plot, discontinuations split by reason
#####
reasons <- c("GI intolerance", "Lack of efficacy", "Other adverse event", "Patient preference")
grp_lev <- c("Neuropathy", reasons, "No event observed")
gap_before <- c(0, 12, 0, 0, 0, 8)  
sw <- d |>
  mutate(grp = factor(case_when(ev == 1 ~ "Neuropathy", ev == 2 ~ reason, TRUE ~ "No event observed"),
                      levels = grp_lev)) |>
  arrange(arm, grp, t) |>
  group_by(arm) |>
  mutate(y = row_number() + cumsum(gap_before)[as.integer(grp)]) |>
  ungroup()

blocks <- sw |>
  group_by(arm, grp) |>
  summarise(ymid = mean(y), ytop = min(y), n = n(), .groups = "drop")
lab_x <- -0.6
n_arm <- table(d$arm)
np <- function(n, a) sprintf("%d (%.0f%%)", n, 100 * n / as.numeric(n_arm[as.character(a)]))
main_lab <- bind_rows(
  blocks |> filter(grp %in% c("Neuropathy", "No event observed")) |>
    transmute(arm, y = ymid, lab = paste0(grp, "\n", np(n, arm)), vj = 0.5,
              col = ifelse(grp == "Neuropathy", col_neu, col_cen)),
  blocks |> filter(grp == "GI intolerance") |>
    left_join(sw |> filter(ev == 2) |> count(arm, name = "n_dis"), by = "arm") |>
    transmute(arm, y = ytop - 1.2, lab = paste0("Permanent treatment\ndiscontinuation ", np(n_dis, arm)),
              vj = 0, col = col_dis)
)
sub_lab <- blocks |>
  filter(grp %in% reasons) |>
  transmute(arm, y = ymid, lab = paste0(grp, "  ", np(n, arm)))
bracket <- sw |>
  group_by(arm, ev) |>
  summarise(y0 = min(y) - 0.5, y1 = max(y) + 0.5, .groups = "drop") |>
  mutate(col = c("0" = col_cen, "1" = col_neu, "2" = col_dis)[as.character(ev)])
arm_head <- tibble(arm = factor(levels(d$arm), levels = levels(d$arm)), y = -5) |>
  mutate(lab = sprintf("%s (N = %d)", arm, as.integer(n_arm[as.character(arm)])))
bracket_ends <- pivot_longer(bracket, c(y0, y1), values_to = "y")
notch <- blocks |> filter(grp %in% reasons[-4]) |> transmute(arm, y = ytop + n - 0.5)   # boundaries between reasons
y_axis1 <- max(sw$y) + 3
ticks1 <- seq(0, 18, 3)

p1 <- ggplot(sw) +
  geom_segment(aes(x = 0, xend = t, y = y, yend = y), colour = col_bar, linewidth = 0.3) +
  geom_segment(data = filter(sw, ev == 2), aes(x = t, xend = tadm, y = y, yend = y),
               colour = col_gap, linewidth = 0.3) +
  geom_point(data = filter(sw, ev == 1), aes(x = t, y = y), colour = col_neu, size = 0.85) +
  geom_point(data = filter(sw, ev == 2), aes(x = t, y = y), colour = col_dis, size = 0.85) +
  geom_point(data = filter(sw, ev == 0), aes(x = t, y = y), shape = "|", size = 1.4, colour = col_cen) +
  geom_segment(data = bracket, aes(x = -0.25, xend = -0.25, y = y0, yend = y1),
               colour = bracket$col, linewidth = 0.4) +
  geom_segment(data = notch, aes(x = -0.5, xend = -0.25, y = y, yend = y), colour = col_dis, linewidth = 0.4) +
  geom_segment(data = bracket_ends, aes(x = -0.5, xend = -0.25, y = y, yend = y), colour = bracket_ends$col,
               linewidth = 0.4) +
  geom_text(data = main_lab, aes(x = lab_x, y = y, label = lab, vjust = vj), colour = main_lab$col,
            hjust = 1, size = 3.3, lineheight = 1.05, family = fam) +
  geom_text(data = sub_lab, aes(x = lab_x, y = y, label = lab), colour = col_dis,
            hjust = 1, size = 3.1, family = fam) +
  geom_text(data = arm_head, aes(x = 0, y = y, label = lab), hjust = 0, size = 4, family = fam,
            colour = ink) +
  # hand-drawn time axis, unit at the last tick
  annotate("segment", x = 0, xend = 18, y = y_axis1, yend = y_axis1, colour = ink, linewidth = 0.3) +
  geom_segment(data = tibble(x = ticks1), aes(x = x, xend = x, y = y_axis1, yend = y_axis1 + 2),
               colour = ink, linewidth = 0.3) +
  geom_text(data = tibble(x = ticks1), aes(x = x, y = y_axis1 + 6, label = x), size = 3.0,
            family = fam, colour = ink) +
  annotate("text", x = 18.65, y = y_axis1 + 6, label = "months", hjust = 0, size = 3.0, family = fam,
           colour = ink) +
  facet_wrap(~arm, ncol = 2) +
  scale_y_reverse(expand = expansion(add = c(2, 2))) +
  scale_x_continuous(expand = expansion(add = 0)) +
  coord_cartesian(xlim = c(-9.6, 18.3), clip = "off") +
  labs(
    title = "Figure 1. Time to neuropathy or permanent treatment discontinuation for each patient, by treatment arm",
    x = NULL, y = NULL,
    caption = paste0("GI, gastrointestinal; N, patients randomised per arm.\n",
                     "Lines show months since randomisation. Percentages refer to all patients in the arm. ",
                     "No event observed means neither neuropathy nor discontinuation during follow-up.\n",
                     "Months after discontinuation up to the planned end of follow-up are shown in light blue. ",
                     "Neuropathy was not systematically recorded during this period.\n",
                     src)
  ) +
  theme_ww() +
  theme(axis.text = element_blank(), axis.ticks = element_blank(), axis.line = element_blank(),
        panel.spacing = unit(3, "lines"), plot.margin = margin(16, 40, 12, 28))

#####
# Figure 2: cumulative neuropathies against patient-months on treatment
#####
tt <- seq(0, 18, by = 0.01)
cum <- d |>
  group_by(arm) |>
  reframe(pm = sapply(tt, function(u) sum(pmin(t, u))),
          n  = sapply(tt, function(u) sum(t <= u & ev == 1)))
arm_lab <- rates |>
  mutate(lx = 1062,   
         ly = ifelse(arm == lab_exp, 34, 25.5),
         detail = sprintf("%d neuropathies in %s months on treatment\n%.1f per 100 patient-months (95%% CI %.1f to %.1f)",
                          neu, format(round(months), big.mark = ",", trim = TRUE), rate100, rate_lo, rate_hi))

p2 <- ggplot() +
  geom_step(data = cum, aes(pm, n, colour = arm, linetype = arm), linewidth = 0.9, direction = "hv") +
  geom_point(data = rates, aes(months, neu, colour = arm), size = 2) +
  geom_segment(data = arm_lab, aes(x = lx, xend = lx + 45, y = ly, yend = ly, colour = arm, linetype = arm),
               linewidth = 0.9) +
  geom_text(data = arm_lab, aes(lx + 58, ly, label = sprintf("%s (N = %d)", arm, n)), hjust = 0, vjust = 0.5,
            size = 3.2, fontface = "bold", family = fam, colour = ink) +
  geom_text(data = arm_lab, aes(lx + 58, ly - 1.6, label = detail), hjust = 0, vjust = 1, size = 3,
            lineheight = 1.1, family = fam, colour = ink) +
  annotate("segment", x = 1062, xend = 1440, y = 19.3, yend = 19.3, colour = grey_txt, linewidth = 0.3) +
  annotate("text", x = 1120, y = 17.3, hjust = 0, vjust = 1, size = 3.2, fontface = "bold", family = fam,
           colour = ink, lineheight = 1.05, label = "Incidence rate ratio\n(per month on treatment)") +
  annotate("text", x = 1120, y = 13.6, hjust = 0, vjust = 1, size = 3, family = fam, colour = ink,
           lineheight = 1.1, label = paste0("Experimental vs standard of care\n", fmt_ci(irr))) +
  scale_colour_manual(values = arm_col) +
  scale_linetype_manual(values = arm_lty) +
  scale_x_continuous(breaks = seq(0, 1500, 250), labels = scales::comma, expand = expansion(add = c(0, 0))) +
  scale_y_continuous(breaks = seq(0, 60, 10), expand = expansion(add = c(0, 1))) +
  coord_cartesian(xlim = c(0, 1500), ylim = c(0, 60), clip = "off") +
  labs(
    title = "Figure 2. Cumulative neuropathies by accumulated patient-months on treatment",
    x = "Total patient-months on treatment", y = "Cumulative neuropathies",
    caption = paste0("Patient-months are the time from randomisation to neuropathy, permanent treatment discontinuation or end of follow-up, whichever came first, summed over all patients of the arm.\n",
                     "The incidence rate was calculated as neuropathies divided by patient-months on treatment. Neuropathy was not systematically recorded after discontinuation.\n",
                     src)
  ) +
  theme_ww() +
  theme(plot.margin = margin(16, 30, 12, 16))

#####
# Export
#####
agg_png("fig1_swimmer.png", width = 10, height = 7.8, units = "in", res = 300)
print(p1); invisible(dev.off())
agg_png("fig2_rate.png", width = 10.5, height = 6.8, units = "in", res = 300)
print(p2); invisible(dev.off())