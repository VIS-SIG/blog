# Load Required Packages
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(gganimate)
library(gifski)

# Read data
df <- read_excel('Data_Time_to_event_competing_risk.xlsx', sheet='Patient data')

set.seed(123)

# State mapping
anim_df <- df %>%
  mutate(
    state = case_when(
      first_event_label == 'Neuropathy' ~ 'Neuropathy',
      discontinuation_reason == 'Lack of efficacy' ~ 'Lack of efficacy',
      discontinuation_reason == 'Gastrointestinal intolerance' ~ 'GI intolerance',
      discontinuation_reason == 'Other adverse event' ~ 'Other adverse event',
      discontinuation_reason == 'Patient preference' ~ 'Patient preference',
      TRUE ~ 'Event-free'
    )
  )

nodes <- tibble(
  treatment = c(rep('Experimental', 6), rep('Standard of care', 6)),
  state = rep(
    c(
      'Event-free',
      'Neuropathy',
      'Lack of efficacy',
      'GI intolerance',
      'Other adverse event',
      'Patient preference'
    ),
    2
  ),
  x = c(3, 3, 1, 1, 5, 5, 11, 11, 9, 9, 13, 13),
  y = c(5, 9, 7, 3, 7, 3, 5, 9, 7, 3, 7, 3)
) %>%
  mutate(
    node_size = ifelse(state == "Event-free", 25, 18)
  )

treatment_labels <- tibble(
  x = c(3, 11),
  y = c(10.5, 10.5),
  label = c(
    "Experimental",
    "Standard of Care"
  )
)

starts <- nodes %>%
  filter(state == 'Event-free') %>%
  select(treatment, sx = x, sy = y)

ends <- nodes %>%
  rename(state2 = state, ex = x, ey = y)

anim_df <- anim_df %>%
  left_join(starts, by = 'treatment') %>%
  left_join(ends, by = c('treatment','state' = 'state2')) %>%
  mutate(
    
    start_dx = case_when(
      state == "Neuropathy" ~  0.00,
      state == "Lack of efficacy" ~ -0.60,
      state == "GI intolerance" ~ -0.35,
      state == "Other adverse event" ~ 0.60,
      state == "Patient preference" ~ 0.35,
      TRUE ~ 0
    ),
    
    start_dy = case_when(
      state == "Neuropathy" ~ 0.65,
      state == "Lack of efficacy" ~ 0.15,
      state == "GI intolerance" ~ -0.45,
      state == "Other adverse event" ~ 0.15,
      state == "Patient preference" ~ -0.45,
      TRUE ~ 0
    ),
    
    sx = sx + start_dx + rnorm(n(), 0, .12),
    sy = sy + start_dy + rnorm(n(), 0, .12),
    
    ex = ex + rnorm(n(), 0, .25),
    ey = ey + rnorm(n(), 0, .25)
  )

nframes <- 180

anim_fun <- function(i){
  
  r <- anim_df[i,]
  arrival_frame <- r$followup_months / 18 * nframes
  travel_frames <- 12
  t0 <- arrival_frame - travel_frames
  
  data.frame(
    frame = 1:nframes,
    subject_id = r$subject_id,
    state = r$state,
    x = if(r$state == 'Event-free') r$sx 
        else ifelse((1:nframes)<t0, r$sx, 
                  r$sx + (r$ex - r$sx)*pmin(((1:nframes) - t0)/12, 1)),
    y = if(r$state == 'Event-free') r$sy 
        else ifelse((1:nframes)<t0, r$sy,
                  r$sy + (r$ey - r$sy)*pmin(((1:nframes) - t0)/12, 1)),
    alpha = if(r$state == 'Event-free') ifelse((1:nframes)<t0, 0.9, 0.25) 
            else 0.9
  )
}

frames <- lapply(seq_len(nrow(anim_df)), anim_fun)

plot_df <- bind_rows(frames)

cols <- c(
 'Event-free' = 'grey60',
 'Neuropathy' = '#C00000',
 'Lack of efficacy' = '#4575b4',
 'GI intolerance' = '#fdae61',
 'Other adverse event' = '#7b3294',
 'Patient preference' = '#1b9e77'
)

p <- ggplot() +
  
  geom_label(
    data = treatment_labels,
    aes(x, y, label = label),
    fontface = "bold",
    size = 6,
    fill = "grey95",
    linewidth = 0.3
  ) +
  
  geom_point(
    data = nodes,
    aes(x, y, size = node_size),
    colour = "grey92"
  ) +
  
  scale_size_identity() +
  
  geom_text(
    data = nodes %>%
      mutate(
        label_y = y + 1.0,
      ),
    aes(
      x,
      label_y,
      label = state
    ),
    fontface = "bold",
    size = 4.8
  ) +
  
 geom_point(
   data=plot_df,
   aes(x,
       y,
       colour = state,
       alpha = alpha,
       group = subject_id),
   size = 3.5) +
  
 scale_colour_manual(values = cols) +
  
 scale_alpha_identity() + 
  
 coord_cartesian(xlim = c(0, 14), ylim = c(0, 11))+
  labs(
    title='Treatment Safety Journey',
    subtitle='Follow-Up Month: {round(frame/10,1)}',
    caption=paste(
    '   •   Grey = Event-free under observation',
    '   •   Faded grey = Censored',
    '   •   Coloured points = Neuropathy or treatment discontinuation')
  ) + 
  
  theme_void()+
  
  theme(
    
    legend.position='none',
    
    plot.title = element_text(
      size = 24,
      face = "bold",
      hjust = 0.5
    ),
    
    plot.subtitle = element_text(
      size = 18,
      hjust = 0.5,
      face = "bold"
    ),
    
    plot.caption = element_text(
      size = 12,
      hjust = 0
    )
  ) +
  
 transition_manual(frame)

animate(
  p,
  width = 1600,
  height = 900,
  fps = 20,
  duration = 30,
  end_pause = 80,
  renderer = gifski_renderer(
    'treatment_safety_journey.gif'
  )
)
