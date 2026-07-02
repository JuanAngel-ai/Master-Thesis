## ------------------------------------------------------------------------------------
## -------------------------------------- LIBRARIES & DATA -----------------------------------
## ------------------------------------------------------------------------------------

library(baseballr)
library(readr)
library(dplyr)
library(tidyverse)
library(spdep)
library(DescTools)
library(ggplot2)
library(tidyr)
library(ggtext)
library(knitr)
library(spatialreg)
library(spgwr)
library(broom)
library(nnet)
library(mgcv)
library(spatstat)

## ------------------------------------------------------------------------------------
## -------------------------------------- SOTO -----------------------------------
## ------------------------------------------------------------------------------------


seasons = c(2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025)

fetch_season_data = function(season) {
  url = paste0(
    'https://baseballsavant.mlb.com/statcast_search/csv?all=true',
    '&hfGT=R%7C',
    '&hfSea=', season, '%7C',
    '&player_type=batter',
    '&batters_lookup%5B%5D=665742',  
    '&min_pitches=0&min_results=0',
    '&group_by=name',
    '&sort_col=pitches',
    '&player_event_sort=h_launch_speed',
    '&sort_order=desc',
    '&min_abs=0',
    '&type=details'
  )

  message("Fetching season: ", season)

  tryCatch({
    df = read.csv(url)
    df$season <- season
    return(df)
  }, error = function(e) {
    warning("Failed to fetch season ", season, ": ", e$message)
    return(NULL)
  })
}

# Fetch all seasons 
all_seasons_list = lapply(seasons, fetch_season_data)

# Remove any failed seasons and bind
data_soto = bind_rows(Filter(Negate(is.null), all_seasons_list))

variable.names(data_soto)

pitch_data_soto = data_soto %>%
  select(
    player_name,
    batter,
    pitcher,
    p_throws,
    stand,
    events,
    description,          
    plate_x,
    plate_z,
    sz_top,
    sz_bot,
    balls,
    strikes,
    outs_when_up,
    pitch_type,
    pitch_name,           
    game_date,
    game_year,
    inning,               
    inning_topbot,       
    bat_score,            
    fld_score,            
    if_fielding_alignment,
    of_fielding_alignment
  )

pitchers_faced_soto = pitch_data_soto %>%
  group_by(pitcher) %>%
  summarise(pitches = n(), .groups = "drop") %>%
  arrange(desc(pitches))

head(pitchers_faced_soto, 10)


Matchup_soto = pitch_data_soto %>% 
  filter(
    batter == 665742,
    pitcher %in% c(605400, 554430),
    !is.na(plate_x),
    !is.na(plate_z),
    !is.na(sz_top),
    !is.na(sz_bot)
  )

med_top = median(Matchup_soto$sz_top)
med_bot = median(Matchup_soto$sz_bot)

Matchup_soto %>% 
  filter(pitcher %in% c(605400,554430)) %>%
  mutate(
    pitcher_name = case_when(
      pitcher == 605400 ~ "Aaron Nola",
      pitcher == 554430 ~ "Zack Wheeler",
    )
  ) %>% 
  ggplot() +
  geom_point(aes(x = plate_x, y = plate_z, color = pitcher_name), alpha = 0.5) +
  geom_rect(aes(xmin = -0.7083, xmax = 0.7083, ymin = med_bot, ymax = med_top),
            alpha = 0, fill = NA, color = "gray60", linewidth = 1) +
  labs(title = "Juan Soto vs Aaron Nola and Zack Wheeler", 
      subtitle = "Pitches drown by Aaron Nola & Zack Wheeler to Juan Soto",
      caption = "The box is plotted to show Juan Soto's rulebook strikezone") +
  scale_color_manual(values = c("Aaron Nola" = "orange", "Zack Wheeler" = "blue"),
                    name = "Pitcher") +
  coord_fixed(ratio = 1) +
  theme_bw() +
  theme(
    text = element_text(family = "roboto"),
    legend.position = "none") +
  facet_wrap(~pitcher_name)

## ------------------------------------------------------------------------------------
## -------------------------------------- GRID -----------------------------------
## ------------------------------------------------------------------------------------

x_breaks = seq(-3, 2.5, by = 0.5)
z_breaks = seq(-1, 5, by = 0.5)

Matchup_soto = Matchup_soto %>% 
  mutate(
    x_bin = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin = cut(plate_z, breaks = z_breaks, include.lowest = TRUE)
  )

grid_counts = Matchup_soto %>%
  group_by(pitcher, x_bin, z_bin) %>%
  summarise(count = n(), .groups = 'drop')

grid_counts = pivot_wider(
  grid_counts, 
  names_from = pitcher, 
  values_from = count, 
  values_fill = list(count = 0)
)

x_mids = (x_breaks[-length(x_breaks)] + x_breaks[-1]) / 2
z_mids = (z_breaks[-length(z_breaks)] + z_breaks[-1]) / 2

full_grid = expand.grid(x_bin = levels(Matchup_soto$x_bin), 
                        z_bin = levels(Matchup_soto$z_bin))

grid_counts_full = full_grid %>%
  left_join(grid_counts, by = c("x_bin", "z_bin")) %>%
  mutate(
    `605400` = replace_na(`605400`, 0),
    `554430` = replace_na(`554430`, 0),
    x_mid = x_mids[as.numeric(x_bin)],
    z_mid = z_mids[as.numeric(z_bin)],
    prop_nola = `605400` / sum(`605400`),
    prop_wheeler = `554430` / sum(`554430`)
  ) %>%
  arrange(z_bin, x_bin) 

## ------------------------------------------------------------------------------------
## -------------------------------------- LEE TEST -----------------------------------
## ------------------------------------------------------------------------------------

neighbors_list = cell2nb(nrow = length(z_mids), 
                         ncol = length(x_mids), 
                         type = "queen")
neighbors_list = nb2listw(neighbors_list, style = "W", zero.policy = TRUE)
lee.mc(grid_counts_full$prop_nola,
       grid_counts_full$prop_wheeler,
       neighbors_list,
       nsim = 9999,
       alternative = "greater")

lee_result = lee(
  x = grid_counts_full$prop_nola,
  y = grid_counts_full$prop_wheeler,
  listw = neighbors_list,
  n = nrow(grid_counts_full)
)

global_L = lee_result$L

grid_counts_full$local_lee = lee_result$localL



## ------------------------------------------------------------------------------------
## -------------------------------------- HEATMAP -----------------------------------
## ------------------------------------------------------------------------------------

heatmap_data = grid_counts_full %>%
  pivot_longer(
    cols      = c(prop_nola, prop_wheeler),
    names_to  = "pitcher",
    values_to = "prop"
  ) %>%
  mutate(
    pitcher_name = case_when(
      pitcher == "prop_nola" ~ "Aaron Nola",
      pitcher == "prop_wheeler" ~ "Zack Wheeler"
    ),
    pitcher_name = factor(pitcher_name, levels = c("Aaron Nola", "Zack Wheeler"))
  )

# Palette 
bg_col       = "#0d0d0f"
panel_col    = "#111114"
strip_col    = "#1a1a1f"  
grid_col     = "#1f1f25"
text_col     = "#e8e8e8"
subtext_col  = "#888899"
gausman_col  = "#f97316"   
strider_col  = "#3b82f6"   

# Theme 
heatmap_theme = theme(
  plot.background   = element_rect(fill = bg_col,    color = NA),
  panel.background  = element_rect(fill = panel_col, color = NA),
  panel.grid        = element_blank(),
  panel.border      = element_rect(color = grid_col, fill = NA, linewidth = 0.5),
  strip.background  = element_rect(fill = strip_col, color = NA),
  strip.text        = element_text(
                        color  = text_col,
                        family = "roboto",
                        face   = "bold",
                        size   = 13,
                        margin = margin(8, 0, 8, 0)
                      ),
  axis.text         = element_text(color = subtext_col, family = "roboto", size = 9),
  axis.title        = element_text(color = text_col,    family = "roboto", size = 10, margin = margin(t = 6)),
  axis.ticks        = element_line(color = grid_col),
  legend.background = element_rect(fill = bg_col, color = NA),
  legend.key        = element_rect(fill = bg_col, color = NA),
  legend.key.width  = unit(1.8, "cm"),
  legend.key.height = unit(0.35, "cm"),
  legend.text       = element_text(color = subtext_col, family = "roboto", size = 8),
  legend.title      = element_text(color = text_col,    family = "roboto", size = 9,
                                   margin = margin(b = 4)),
  legend.position   = "bottom",
  legend.direction  = "horizontal",
  plot.title        = element_text(color = text_col,    family = "roboto",
                                   face  = "bold", size = 17,
                                   margin = margin(b = 6)),
  plot.subtitle     = element_text(color = subtext_col, family = "roboto",
                                   size  = 10,
                                   lineheight = 1.4,
                                   margin = margin(b = 14)),
  plot.caption      = element_text(color = subtext_col, family = "roboto",
                                   size  = 7,
                                   margin = margin(t = 8)),
  plot.margin       = margin(16, 16, 12, 16),
  panel.spacing     = unit(1.2, "lines")
)

# Color scale 
heat_scale = scale_fill_gradientn(
  colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
  values = scales::rescale(c(0, 0.005, 0.015, 0.03, 0.045, 0.06, 0.084)),
  name   = "Pitch proportion",
  labels = scales::percent_format(accuracy = 0.1),
  guide  = guide_colorbar(
    title.position = "top",
    title.hjust    = 0.5,
    barwidth       = 12,
    barheight      = 0.5,
    ticks          = FALSE,
    frame.colour   = grid_col
  )
)

# Strike zone 
sz_box = list(
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9, alpha = 0.9),
  annotate("text",
           x = 0.7083, y = med_top + 0.25,
           label = "Strike zone", hjust = -0.1, vjust = 1,
           color = "white", family = "roboto", size = 2.8)
)

# p1: Side-by-side
p1 = ggplot(heatmap_data, aes(x = x_mid, y = z_mid, fill = prop)) +
  geom_tile(color = grid_col, linewidth = 0.25) +
  heat_scale +
  sz_box +
  facet_wrap(~pitcher_name) +
  coord_fixed() +
  labs(
    title    = "Pitch Location vs Juan Soto",
    subtitle = "Proportion of pitches thrown to each zone | Shared color scale",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · Regular season"
  ) +
  heatmap_theme

print(p1)

# p2: Combined
combined_data = grid_counts_full %>%
  mutate(
    total      = `605400` + `554430`,
    total_prop = total / sum(total)
  )

p2 = ggplot(combined_data, aes(x = x_mid, y = z_mid, fill = total_prop)) +
  geom_tile(color = grid_col, linewidth = 0.25) +
  heat_scale +
  sz_box +
  coord_fixed() +
  labs(
    title    = "Combined Pitch Location vs Juan Soto",
    subtitle = "Gausman + Strider — proportion of total pitches per zone",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · Regular season"
  ) +
  heatmap_theme

print(p2)


ggplot(grid_counts_full,
       aes(x = x_mid,
           y = z_mid,
           fill = local_lee)) +

  geom_tile(color = "white") +

  scale_fill_gradient2(
    low = "#2166ac",
    mid = "white", 
    high = "#b2182b",
    midpoint = 0,
    name = "Local Lee"
  ) +

  annotate(
    "rect",
    xmin = -0.7083,
    xmax = 0.7083,
    ymin = med_bot,
    ymax = med_top,
    fill = NA,
    color = "black"
  ) +

  coord_fixed() +

  labs(
    title = "Local Lee Statistics (Juan Soto)",
    subtitle = paste("Global Lee L =", round(global_L,3)),
    x = "Horizontal location",
    y = "Vertical location"
  )

## ------------------------------------------------------------------------------------
## -------------------------------------- HIT OUTCOME PLOT -----------------------------------
## ------------------------------------------------------------------------------------

# Define hit types
hit_events = c("single", "double", "triple", "home_run")

# Filter for Soto vs Nola & Wheeler, only hits
hits_data = pitch_data_soto %>%
  filter(
    batter == 665742,
    pitcher %in% c(605400, 554430),
    events %in% hit_events,
    !is.na(plate_x),
    !is.na(plate_z)
  ) %>%
  mutate(
    pitcher_name = case_when(
      pitcher == 605400 ~ "Aaron Nola",
      pitcher == 554430 ~ "Zack Wheeler"
    ),
    pitcher_name = factor(pitcher_name, levels = c("Aaron Nola", "Zack Wheeler")),
    hit_type = factor(events, levels = hit_events,
                      labels = c("Single", "Double", "Triple", "Home Run"))
  )

# Bin into the same grid as before
hits_data = hits_data %>%
  mutate(
    x_bin  = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin  = cut(plate_z, breaks = z_breaks, include.lowest = TRUE),
    x_mid  = x_mids[as.numeric(x_bin)],
    z_mid  = z_mids[as.numeric(z_bin)]
  )

# Aggregate: count per pitcher × zone × hit type
hit_grid = hits_data %>%
  group_by(pitcher_name, x_mid, z_mid, hit_type) %>%
  summarise(count = n(), .groups = "drop")

# Color palette for hit types
hit_colors = c(
  "Single"   = "#60a5fa",   # light blue
  "Double"   = "#34d399",   # green
  "Triple"   = "#fbbf24",   # amber
  "Home Run" = "#f87171"    # red
)

# Background heatmap: total pitches seen (for context)
bg_grid = Matchup_soto %>%
  mutate(
    pitcher_name = case_when(
      pitcher == 605400 ~ "Aaron Nola",
      pitcher == 554430 ~ "Zack Wheeler"
    ),
    pitcher_name = factor(pitcher_name, levels = c("Aaron Nola", "Zack Wheeler")),
    x_bin = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin = cut(plate_z, breaks = z_breaks, include.lowest = TRUE),
    x_mid = x_mids[as.numeric(x_bin)],
    z_mid = z_mids[as.numeric(z_bin)]
  ) %>%
  group_by(pitcher_name, x_mid, z_mid) %>%
  summarise(n_pitches = n(), .groups = "drop") %>%
  group_by(pitcher_name) %>%
  mutate(prop = n_pitches / sum(n_pitches)) %>%
  ungroup()

# Plot
p_hits = ggplot() +
  # Background: pitch proportion heatmap (low opacity for context)
  geom_tile(
    data  = bg_grid,
    aes(x = x_mid, y = z_mid, fill = prop),
    color = NA, alpha = 0.85
  ) +
  scale_fill_gradientn(
    colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
    values = scales::rescale(c(0, 0.005, 0.015, 0.03, 0.045, 0.06, 0.084)),
    name   = "Pitch proportion",
    labels = scales::percent_format(accuracy = 0.1),
    guide  = guide_colorbar(
      title.position = "top", title.hjust = 0.5,
      barwidth = 10, barheight = 0.4,
      ticks = FALSE, frame.colour = "#1f1f25"
    )
  ) +
  # Hit outcome dots — jitter slightly so multiple hit types per zone are visible
  geom_jitter(
    data   = hits_data,
    aes(x = x_mid, y = z_mid, color = hit_type),
    size   = 2.8,
    alpha  = 0.9,
    width  = 0.12,
    height = 0.12,
    shape  = 19
  ) +
  scale_color_manual(
    values = hit_colors,
    name   = "Hit outcome",
    guide  = guide_legend(
      title.position  = "top",
      title.hjust     = 0.5,
      override.aes    = list(size = 3.5),
      nrow            = 1
    )
  ) +
  # Strike zone box
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9, alpha = 0.9) +
  annotate("text",
           x = 0.7083, y = med_top + 0.25,
           label = "Strike zone", hjust = -0.1, vjust = 1,
           color = "white", family = "roboto", size = 2.8) +
  facet_wrap(~pitcher_name) +
  coord_fixed() +
  labs(
    title    = "Pitch Location & Hit Outcomes vs Juan Soto",
    subtitle = "Background = pitch proportion · Dots = singles, doubles, triples, HRs",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · Regular season 2018–2025"
  ) +
  heatmap_theme +
  theme(legend.box = "horizontal")   # stacks both legends side by side at bottom

print(p_hits)


## ------------------------------------------------------------------------------------
## -------------------------------------- POINT PATTERN ANALYSIS -----------
## ------------------------------------------------------------------------------------


x_range = range(Matchup_soto$plate_x)
z_range = range(Matchup_soto$plate_z)

W = owin(
  xrange = x_range + c(-0.2, 0.2),
  yrange = z_range + c(-0.2, 0.2)
)

ppp_nola    = ppp(filter(Matchup_soto, pitcher == 605400)$plate_x,
                  filter(Matchup_soto, pitcher == 605400)$plate_z,
                  window = W)

ppp_wheeler = ppp(filter(Matchup_soto, pitcher == 554430)$plate_x,
                  filter(Matchup_soto, pitcher == 554430)$plate_z,
                  window = W)

## ------------------------------------------------------------------------------------
## -- 1. Intensity (density) — smooth version of the pitch heatmaps -------------------
## ------------------------------------------------------------------------------------

dens_nola    = density(ppp_nola, sigma = 0.25)
dens_wheeler = density(ppp_wheeler, sigma = 0.25)

plot(dens_nola,    main = "Nola — pitch intensity to Soto")
plot(dens_wheeler, main = "Wheeler — pitch intensity to Soto")

## ------------------------------------------------------------------------------------
## -- 2. Quadrat counts + Chi-square test of CSR --------------------------------------
## ------------------------------------------------------------------------------------

qc_nola    = quadratcount(ppp_nola, nx = 5, ny = 5)
qc_wheeler = quadratcount(ppp_wheeler, nx = 5, ny = 5)

plot(ppp_nola, main = "Nola vs. Soto — quadrat counts")
plot(qc_nola, add = TRUE, col = "red")

plot(ppp_wheeler, main = "Wheeler — quadrat counts")
plot(qc_wheeler, add = TRUE, col = "red")

quadrat.test(ppp_nola, nx = 5, ny = 5)
quadrat.test(ppp_wheeler, nx = 5, ny = 5)

## ------------------------------------------------------------------------------------
## -- 3. Ripley's K-function — multi-scale clustering ---------------------------------
## ------------------------------------------------------------------------------------

K_nola    = Kest(ppp_nola, correction = "border")
K_wheeler = Kest(ppp_wheeler, correction = "border")

plot(K_nola,    main = "Nola — Ripley's K")
plot(K_wheeler, main = "Wheeler — Ripley's K")

env_nola    = envelope(ppp_nola,    Kest, nsim = 99, correction = "border")
env_wheeler = envelope(ppp_wheeler, Kest, nsim = 99, correction = "border")

plot(env_nola,    main = "Nola vs. Soto — K vs CSR envelope")
plot(env_wheeler, main = "Wheeler vs. Soto — K vs CSR envelope")

## ------------------------------------------------------------------------------------
## -- 4. Pair correlation function g(r) ------------------------------------------------
## ------------------------------------------------------------------------------------

g_nola    = pcf(ppp_nola)
g_wheeler = pcf(ppp_wheeler)

plot(g_nola,    main = "Nola — pair correlation g(r)")
plot(g_wheeler, main = "Wheeler — pair correlation g(r)")

## ------------------------------------------------------------------------------------
## -- 5. Clark-Evans test --------------------------------------------------------------
## ------------------------------------------------------------------------------------

clarkevans.test(ppp_nola,    correction = "Donnelly", alternative = "clustered")
clarkevans.test(ppp_wheeler, correction = "Donnelly", alternative = "clustered")

## ------------------------------------------------------------------------------------
## -------------------------------------- UPDATED SELECT -----------------------------------
## ------------------------------------------------------------------------------------

pitch_data_soto = data_soto %>%
  select(
    player_name,
    batter,
    pitcher,
    p_throws,
    stand,
    events,
    description,
    plate_x,
    plate_z,
    sz_top,
    sz_bot,
    balls,
    strikes,
    outs_when_up,
    pitch_type,
    pitch_name,
    game_date,
    game_year,
    inning,
    inning_topbot,
    bat_score,
    fld_score,
    if_fielding_alignment,
    of_fielding_alignment,
    game_pk,              
    at_bat_number,        
    pitch_number,         
    release_speed,        
    release_pos_x,        
    release_pos_z,        
    release_spin_rate    
  )

Matchup_soto = pitch_data_soto %>% 
  filter(
    batter == 665742,
    pitcher %in% c(605400, 554430),
    !is.na(plate_x),
    !is.na(plate_z),
    !is.na(sz_top),
    !is.na(sz_bot)
  )

Matchup_soto = Matchup_soto %>% 
  mutate(
    x_bin = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin = cut(plate_z, breaks = z_breaks, include.lowest = TRUE)
  )

Matchup_soto = Matchup_soto %>% 
  mutate(
    x_bin = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin = cut(plate_z, breaks = z_breaks, include.lowest = TRUE)
  )



## ------------------------------------------------------------------------------------
## -------------------------------------- UPDATED FEATURE ENGINEERING -----------------------------------
## ------------------------------------------------------------------------------------

model_data = Matchup_soto %>%
  mutate(
    score_diff = bat_score - fld_score,

    is_swing = as.integer(description %in% c(
      "swinging_strike", "swinging_strike_blocked",
      "foul", "foul_tip", "hit_into_play",
      "hit_into_play_no_out", "hit_into_play_score"
    )),
    is_whiff = as.integer(description %in% c(
      "swinging_strike", "swinging_strike_blocked"
    )),

    # Renamed to match GAM formula
    is_late_and_close = as.integer(inning >= 7 & abs(score_diff) <= 2),
    is_three_balls    = as.integer(balls == 3),

    count_state = case_when(
      balls == 0 & strikes == 0 ~ "0-0",
      strikes == 2              ~ "two_strike",
      balls == 3                ~ "three_ball",
      balls > strikes           ~ "hitter_ahead",
      strikes > balls           ~ "pitcher_ahead",
      TRUE                      ~ "even"
    ),
    count_state = factor(count_state,
                         levels = c("0-0", "hitter_ahead", "even",
                                    "pitcher_ahead", "two_strike", "three_ball")),

    outs_f = factor(outs_when_up, levels = c(0, 1, 2)),

    pitcher_name = case_when(
      pitcher == 605400 ~ "Nola",
      pitcher == 554430 ~ "Wheeler"
    ),
    pitcher_name = factor(pitcher_name),

    pitch_family = case_when(
      pitch_type %in% c("FF", "SI", "FC")        ~ "fastball",
      pitch_type %in% c("SL", "CU", "KC", "SV")  ~ "breaking",
      pitch_type %in% c("CH", "FS")              ~ "offspeed",
      TRUE                                        ~ "other"
    ),
    pitch_family = factor(pitch_family,
                          levels = c("fastball", "breaking", "offspeed", "other")),

    pitch_type = factor(pitch_type),   

    spin_rate_scaled = scale(release_spin_rate)[, 1],

    zone_id = paste0(as.integer(x_bin), "_", as.integer(z_bin)),
    zone_id  = factor(zone_id)
  )

## ------------------------------------------------------------------------------------
## -------------------------------------- SWING FILTER + LAG FEATURES -----------------------------------
## ------------------------------------------------------------------------------------

Matchup_soto_swings = model_data %>%
  filter(is_swing == 1) %>%
  arrange(game_pk, at_bat_number, pitch_number) %>%
  group_by(game_pk, at_bat_number) %>%
  mutate(
    velocity_change  = release_speed - lag(release_speed),
    prev_was_swing   = lag(is_swing),
    pitch_num_scaled = pitch_number / 2
  ) %>%
  ungroup() %>%
  mutate(
    velocity_change = if_else(is.na(velocity_change), 0, velocity_change),
    prev_was_swing  = if_else(is.na(prev_was_swing),  0, prev_was_swing),
    dist_from_zone_top = plate_z - sz_top,
    dist_from_zone_bot = plate_z - sz_bot
  )

## ------------------------------------------------------------------------------------
## -------------------------------------- GAM -----------------------------------
## ------------------------------------------------------------------------------------

fit_soto_whiff_apex = gam(
  is_whiff ~ te(plate_x, plate_z) +        
             pitcher_name +                
             dist_from_zone_top +
             dist_from_zone_bot +
             velocity_change +
             prev_was_swing +
             pitch_num_scaled +
             release_speed +
             pitch_type +
             spin_rate_scaled +
             count_state +
             is_late_and_close +
             is_three_balls +
             outs_f,
  family = binomial,
  data   = Matchup_soto_swings,
  method = "REML"
)

summary(fit_soto_whiff_apex)

# Separation problem 
table(Matchup_soto_swings$pitch_type, Matchup_soto_swings$is_whiff)

# Drop ST
Matchup_soto_swings = Matchup_soto_swings %>% 
  filter(pitch_type != "ST")

table(Matchup_soto_swings$pitch_family, Matchup_soto_swings$is_whiff)

Matchup_soto_swings = Matchup_soto_swings %>% 
  filter(pitch_family != "other") %>% 
  mutate(pitch_family = droplevels(pitch_family)) 

fit_soto_whiff_v2 = gam(
  is_whiff ~ te(plate_x, plate_z) +
             dist_from_zone_top +
             dist_from_zone_bot +
             release_speed +
             pitch_family +
             spin_rate_scaled +
             is_late_and_close,
  family = binomial,
  data   = Matchup_soto_swings,
  method = "REML"
)

summary(fit_soto_whiff_v2)

levels(Matchup_soto_swings$pitch_family)

concurvity(fit_soto_whiff_v2, full = FALSE)

Matchup_soto_swings %>%
  group_by(pitch_family) %>%
  summarise(
    n             = n(),
    whiff_rate    = mean(is_whiff),
    mean_spin     = mean(release_spin_rate, na.rm = TRUE),
    mean_speed    = mean(release_speed, na.rm = TRUE)
  )

fit_soto_whiff_v3 = gam(
  is_whiff ~ te(plate_x, plate_z) +
             dist_from_zone_bot +
             release_speed +
             pitch_family +
             spin_rate_scaled +
             pitch_family:spin_rate_scaled +  # does spin matter differently per family?
             is_late_and_close,
  family = binomial,
  data   = Matchup_soto_swings,
  method = "REML"
)

summary(fit_soto_whiff_v3)
AIC(fit_soto_whiff_v2, fit_soto_whiff_v3)
gam.check(fit_soto_whiff_v2)

table(Matchup_soto_swings$pitcher_name, Matchup_soto_swings$is_whiff)

fit_soto_whiff_v4 = gam(
  is_whiff ~ te(plate_x, plate_z, k = c(4,4)) +
             dist_from_zone_bot +
             release_speed +
             pitch_family +
             spin_rate_scaled +
             is_late_and_close,
  family = binomial,
  data   = Matchup_soto_swings,
  method = "REML"
)
gam.check(fit_soto_whiff_v4)
AIC(fit_soto_whiff_v2, fit_soto_whiff_v4)


# Null deviance vs residual deviance
fit_soto_whiff_v2$null.deviance
fit_soto_whiff_v2$deviance

# And calibration — are predicted probabilities sensible?
hist(fitted(fit_soto_whiff_v2), 
     main = "Predicted whiff probabilities",
     xlab = "P(whiff)")


Matchup_soto_swings %>%
  mutate(pred = fitted(fit_soto_whiff_v2)) %>%
  filter(pred < 0.1) %>%
  count(pitch_family, is_whiff)


# 1. Build a prediction grid
pred_grid = expand.grid(
  plate_x        = seq(-1.5, 1.5, by = 0.05),
  plate_z        = seq(1.0,  4.5, by = 0.05)
) %>%
  mutate(
    dist_from_zone_top = plate_z - med_top,
    dist_from_zone_bot = plate_z - med_bot,
    release_speed      = median(Matchup_soto_swings$release_speed, na.rm = TRUE),
    pitch_family       = factor("fastball", levels = levels(Matchup_soto_swings$pitch_family)),
    spin_rate_scaled   = 0,   # average spin (scaled = 0 is the mean)
    is_late_and_close  = 0    # neutral context
  )

# 2. Get predictions on the response scale
pred_grid$whiff_prob = predict(fit_soto_whiff_v2, 
                                newdata = pred_grid, 
                                type = "response")

# 3. Plot
ggplot(pred_grid, aes(x = plate_x, y = plate_z, fill = whiff_prob)) +
  geom_tile() +
  scale_fill_gradientn(
  colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
  values = scales::rescale(c(0.05, 0.08, 0.12, 0.18, 0.25, 0.35, 0.45)),  # adjust to actual range
  limits = c(min(pred_grid$whiff_prob), max(pred_grid$whiff_prob)),
  name   = "P(whiff)",
  labels = scales::percent_format(accuracy = 1),
    guide  = guide_colorbar(
      title.position = "top",
      title.hjust    = 0.5,
      barwidth       = 12,
      barheight      = 0.5,
      ticks          = FALSE
    )
  ) +
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9) +
  annotate("text",
           x = 0.7083, y = med_top + 0.15,
           label = "Strike zone", hjust = -0.1,
           color = "white", family = "roboto", size = 2.8) +
  coord_fixed() +
  labs(
    title    = "Whiff Probability Surface — Juan Soto",
    subtitle = "GAM predictions at median velocity & spin · Fastball family · Neutral context",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · vs Nola & Wheeler · Regular season 2018–2025"
  ) +
  heatmap_theme

summary(pred_grid$whiff_prob)

## ------------------------------------------------------------------------------------
## -------------------------------------- GAM SWING -----------------------------------
## ------------------------------------------------------------------------------------

soto_all_pitches = model_data %>%
  arrange(game_pk, at_bat_number, pitch_number) %>%
  group_by(game_pk, at_bat_number) %>%
  mutate(
    velocity_change  = release_speed - lag(release_speed),
    prev_was_swing   = lag(is_swing),
    pitch_num_scaled = pitch_number / 2
  ) %>%
  ungroup() %>%
  mutate(
    velocity_change    = if_else(is.na(velocity_change), 0, velocity_change),
    prev_was_swing     = if_else(is.na(prev_was_swing),  0, prev_was_swing),
    dist_from_zone_top = plate_z - sz_top,
    dist_from_zone_bot = plate_z - sz_bot
  ) %>%
  filter(pitch_family != "other") %>%
  mutate(pitch_family = droplevels(pitch_family))

fit_soto_swing = gam(
  is_swing ~ te(plate_x, plate_z) +
             dist_from_zone_top +
             dist_from_zone_bot +
             release_speed +
             pitch_family +
             spin_rate_scaled +
             is_late_and_close +
             count_state,
  family = binomial,
  data   = soto_all_pitches,
  method = "REML"
)

summary(fit_soto_swing)

gam.check(fit_soto_swing)


pred_grid_swing_soto = expand.grid(
  plate_x = seq(-1.5, 1.5, by = 0.05),
  plate_z = seq(1.2,  3.8, by = 0.05)
) %>%
  mutate(
    dist_from_zone_top = plate_z - med_top,
    dist_from_zone_bot = plate_z - med_bot,
    release_speed      = median(soto_all_pitches$release_speed, na.rm = TRUE),
    pitch_family       = factor("fastball", levels = levels(soto_all_pitches$pitch_family)),
    spin_rate_scaled   = 0,
    is_late_and_close  = 0,
    count_state        = factor("0-0", levels = levels(soto_all_pitches$count_state))
  )

pred_grid_swing_soto$swing_prob = predict(fit_soto_swing,
                                          newdata = pred_grid_swing_soto,
                                          type    = "response")

ggplot(pred_grid_swing_soto, aes(x = plate_x, y = plate_z, fill = swing_prob)) +
  geom_tile() +
  scale_fill_gradientn(
    colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
    values = scales::rescale(c(0.05, 0.15, 0.25, 0.40, 0.55, 0.70, 0.85)),
    limits = c(min(pred_grid_swing_soto$swing_prob), max(pred_grid_swing_soto$swing_prob)),
    name   = "P(swing)",
    labels = scales::percent_format(accuracy = 1),
    guide  = guide_colorbar(
      title.position = "top",
      title.hjust    = 0.5,
      barwidth       = 12,
      barheight      = 0.5,
      ticks          = FALSE
    )
  ) +
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9) +
  annotate("text",
           x = 0.7083, y = med_top + 0.15,
           label = "Strike zone", hjust = -0.1,
           color = "white", family = "roboto", size = 2.8) +
  coord_fixed() +
  labs(
    title    = "Swing Probability Surface — Juan Soto",
    subtitle = "GAM predictions at median velocity & spin · Fastball family · 0-0 count · Neutral context",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · vs Nola & Wheeler · Regular season 2018–2025"
  ) +
  heatmap_theme


## ------------------------------------------------------------------------------------
## -------------------------------------- ACUÑA JR -----------------------------------
## ------------------------------------------------------------------------------------


seasons = c(2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025)

fetch_season_data = function(season) {
  url = paste0(
    'https://baseballsavant.mlb.com/statcast_search/csv?all=true',
    '&hfGT=R%7C',
    '&hfSea=', season, '%7C',
    '&player_type=batter',
    '&batters_lookup%5B%5D=660670',  # Ronald Acuña Jr.
    '&min_pitches=0&min_results=0',
    '&group_by=name',
    '&sort_col=pitches',
    '&player_event_sort=h_launch_speed',
    '&sort_order=desc',
    '&min_abs=0',
    '&type=details'
  )

  message("Fetching season: ", season)

  tryCatch({
    df = read.csv(url)
    df$season = season
    return(df)
  }, error = function(e) {
    warning("Failed to fetch season ", season, ": ", e$message)
    return(NULL)
  })
}

# Fetch all seasons 
all_seasons_list = lapply(seasons, fetch_season_data)

# Remove any failed seasons and bind
data_acuna = bind_rows(Filter(Negate(is.null), all_seasons_list))

variable.names(data_acuna)

pitch_data_acuna = data_acuna %>%
  select(
    player_name,
    batter,
    pitcher,
    p_throws,
    stand,
    events,
    description,
    plate_x,
    plate_z,
    sz_top,
    sz_bot,
    balls,
    strikes,
    outs_when_up,
    pitch_type,
    pitch_name,
    game_date,
    game_year,
    inning,
    inning_topbot,
    bat_score,
    fld_score,
    if_fielding_alignment,
    of_fielding_alignment,
    game_pk,
    at_bat_number,
    pitch_number,
    release_speed,
    release_pos_x,
    release_pos_z,
    release_spin_rate
  )

pitchers_faced_acuña = pitch_data_acuna %>%
  group_by(pitcher) %>%
  summarise(pitches = n(), .groups = "drop") %>%
  arrange(desc(pitches))

head(pitchers_faced_acuña, 10)

Matchup_acuna = pitch_data_acuna %>% 
  filter(
    batter == 660670,
    pitcher %in% c(605400, 554430),
    !is.na(plate_x),
    !is.na(plate_z),
    !is.na(sz_top),
    !is.na(sz_bot)
  )

med_top = median(Matchup_acuna$sz_top)
med_bot = median(Matchup_acuna$sz_bot)

Matchup_acuna %>% 
  filter(pitcher %in% c(605400, 554430)) %>%
  mutate(
    pitcher_name = case_when(
      pitcher == 605400 ~ "Aaron Nola",
      pitcher == 554430 ~ "Zack Wheeler",
    )
  ) %>% 
  ggplot() +
  geom_point(aes(x = plate_x, y = plate_z, color = pitcher_name), alpha = 0.5) +
  geom_rect(aes(xmin = -0.7083, xmax = 0.7083, ymin = med_bot, ymax = med_top),
            alpha = 0, fill = NA, color = "gray60", linewidth = 1) +
  labs(title = "Ronald Acuña Jr. vs Aaron Nola and Zack Wheeler", 
      subtitle = "Pitches thrown by Aaron Nola & Zack Wheeler to Ronald Acuña Jr.",
      caption = "The box is plotted to show Ronald Acuña Jr.'s rulebook strikezone") +
  scale_color_manual(values = c("Aaron Nola" = "orange", "Zack Wheeler" = "blue"),
                    name = "Pitcher") +
  coord_fixed(ratio = 1) +
  theme_bw() +
  theme(
    text = element_text(family = "roboto"),
    legend.position = "none") +
  facet_wrap(~pitcher_name)

## ------------------------------------------------------------------------------------
## -------------------------------------- GRID -----------------------------------
## ------------------------------------------------------------------------------------

x_breaks = seq(-3, 2.5, by = 0.5)
z_breaks = seq(-1, 5, by = 0.5)

Matchup_acuna = Matchup_acuna %>% 
  mutate(
    x_bin = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin = cut(plate_z, breaks = z_breaks, include.lowest = TRUE)
  )

grid_counts = Matchup_acuna %>%
  group_by(pitcher, x_bin, z_bin) %>%
  summarise(count = n(), .groups = 'drop')

grid_counts = pivot_wider(
  grid_counts, 
  names_from = pitcher, 
  values_from = count, 
  values_fill = list(count = 0)
)

x_mids = (x_breaks[-length(x_breaks)] + x_breaks[-1]) / 2
z_mids = (z_breaks[-length(z_breaks)] + z_breaks[-1]) / 2

full_grid = expand.grid(x_bin = levels(Matchup_acuna$x_bin), 
                        z_bin = levels(Matchup_acuna$z_bin))

grid_counts_full = full_grid %>%
  left_join(grid_counts, by = c("x_bin", "z_bin")) %>%
  mutate(
    `605400` = replace_na(`605400`, 0),
    `554430` = replace_na(`554430`, 0),
    x_mid = x_mids[as.numeric(x_bin)],
    z_mid = z_mids[as.numeric(z_bin)],
    prop_nola = `605400` / sum(`605400`),
    prop_wheeler = `554430` / sum(`554430`)
  ) %>%
  arrange(z_bin, x_bin) 

## ------------------------------------------------------------------------------------
## -------------------------------------- LEE TEST -----------------------------------
## ------------------------------------------------------------------------------------

neighbors_list = cell2nb(nrow = length(z_mids), 
                         ncol = length(x_mids), 
                         type = "queen")
neighbors_list = nb2listw(neighbors_list, style = "W", zero.policy = TRUE)
lee.mc(grid_counts_full$prop_nola,
       grid_counts_full$prop_wheeler,
       neighbors_list,
       nsim = 9999,
       alternative = "greater")

lee_result_acuna = lee(
  x = grid_counts_full$prop_nola,
  y = grid_counts_full$prop_wheeler,
  listw = neighbors_list,
  n = nrow(grid_counts_full)
)

global_L_acuna = lee_result_acuna$L

grid_counts_full$local_lee = lee_result_acuna$localL

## ------------------------------------------------------------------------------------
## -------------------------------------- HEATMAP -----------------------------------
## ------------------------------------------------------------------------------------

heatmap_data = grid_counts_full %>%
  pivot_longer(
    cols      = c(prop_nola, prop_wheeler),
    names_to  = "pitcher",
    values_to = "prop"
  ) %>%
  mutate(
    pitcher_name = case_when(
      pitcher == "prop_nola" ~ "Aaron Nola",
      pitcher == "prop_wheeler" ~ "Zack Wheeler"
    ),
    pitcher_name = factor(pitcher_name, levels = c("Aaron Nola", "Zack Wheeler"))
  )

# Palette 
bg_col       = "#0d0d0f"
panel_col    = "#111114"
strip_col    = "#1a1a1f"  
grid_col     = "#1f1f25"
text_col     = "#e8e8e8"
subtext_col  = "#888899"
nola_col     = "#f97316"   
wheeler_col  = "#3b82f6"   

# Theme 
heatmap_theme = theme(
  plot.background   = element_rect(fill = bg_col,    color = NA),
  panel.background  = element_rect(fill = panel_col, color = NA),
  panel.grid        = element_blank(),
  panel.border      = element_rect(color = grid_col, fill = NA, linewidth = 0.5),
  strip.background  = element_rect(fill = strip_col, color = NA),
  strip.text        = element_text(
                        color  = text_col,
                        family = "roboto",
                        face   = "bold",
                        size   = 13,
                        margin = margin(8, 0, 8, 0)
                      ),
  axis.text         = element_text(color = subtext_col, family = "roboto", size = 9),
  axis.title        = element_text(color = text_col,    family = "roboto", size = 10, margin = margin(t = 6)),
  axis.ticks        = element_line(color = grid_col),
  legend.background = element_rect(fill = bg_col, color = NA),
  legend.key        = element_rect(fill = bg_col, color = NA),
  legend.key.width  = unit(1.8, "cm"),
  legend.key.height = unit(0.35, "cm"),
  legend.text       = element_text(color = subtext_col, family = "roboto", size = 8),
  legend.title      = element_text(color = text_col,    family = "roboto", size = 9,
                                   margin = margin(b = 4)),
  legend.position   = "bottom",
  legend.direction  = "horizontal",
  plot.title        = element_text(color = text_col,    family = "roboto",
                                   face  = "bold", size = 17,
                                   margin = margin(b = 6)),
  plot.subtitle     = element_text(color = subtext_col, family = "roboto",
                                   size  = 10,
                                   lineheight = 1.4,
                                   margin = margin(b = 14)),
  plot.caption      = element_text(color = subtext_col, family = "roboto",
                                   size  = 7,
                                   margin = margin(t = 8)),
  plot.margin       = margin(16, 16, 12, 16),
  panel.spacing     = unit(1.2, "lines")
)

# Color scale 
heat_scale = scale_fill_gradientn(
  colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
  values = scales::rescale(c(0, 0.005, 0.015, 0.03, 0.045, 0.06, 0.084)),
  name   = "Pitch proportion",
  labels = scales::percent_format(accuracy = 0.1),
  guide  = guide_colorbar(
    title.position = "top",
    title.hjust    = 0.5,
    barwidth       = 12,
    barheight      = 0.5,
    ticks          = FALSE,
    frame.colour   = grid_col
  )
)

# Strike zone 
sz_box = list(
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9, alpha = 0.9),
  annotate("text",
           x = 0.7083, y = med_top + 0.25,
           label = "Strike zone", hjust = -0.1, vjust = 1,
           color = "white", family = "roboto", size = 2.8)
)

# p1: Side-by-side
p1 = ggplot(heatmap_data, aes(x = x_mid, y = z_mid, fill = prop)) +
  geom_tile(color = grid_col, linewidth = 0.25) +
  heat_scale +
  sz_box +
  facet_wrap(~pitcher_name) +
  coord_fixed() +
  labs(
    title    = "Pitch Location vs Ronald Acuña Jr.",
    subtitle = "Proportion of pitches thrown to each zone | Shared color scale",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · Regular season"
  ) +
  heatmap_theme

print(p1)

# p2: Combined
combined_data = grid_counts_full %>%
  mutate(
    total      = `605400` + `554430`,
    total_prop = total / sum(total)
  )

p2 = ggplot(combined_data, aes(x = x_mid, y = z_mid, fill = total_prop)) +
  geom_tile(color = grid_col, linewidth = 0.25) +
  heat_scale +
  sz_box +
  coord_fixed() +
  labs(
    title    = "Combined Pitch Location vs Ronald Acuña Jr.",
    subtitle = "Nola + Wheeler — proportion of total pitches per zone",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · Regular season"
  ) +
  heatmap_theme

print(p2)

ggplot(grid_counts_full,
       aes(x = x_mid,
           y = z_mid,
           fill = local_lee)) +

  geom_tile(color = "white") +

  scale_fill_gradient2(
    low = "#2166ac",
    mid = "white",
    high = "#b2182b",
    midpoint = 0,
    name = "Local Lee"
  ) +

  annotate(
    "rect",
    xmin = -0.7083,
    xmax = 0.7083,
    ymin = med_bot,
    ymax = med_top,
    fill = NA,
    color = "black"
  ) +

  coord_fixed() +

  labs(
    title = "Local Lee Statistics (Acuña Jr.)",
    subtitle = paste("Global Lee L =", round(global_L_acuna, 3)),
    x = "Horizontal location",
    y = "Vertical location"
  )

## ------------------------------------------------------------------------------------
## -------------------------------------- HIT OUTCOME PLOT — ACUÑA JR ----------------------------
## ------------------------------------------------------------------------------------

hit_events = c("single", "double", "triple", "home_run")

# Filter hits for Acuña vs Nola & Wheeler
hits_data_acuna = pitch_data_acuna %>%
  filter(
    batter == 660670,
    pitcher %in% c(605400, 554430),
    events %in% hit_events,
    !is.na(plate_x),
    !is.na(plate_z)
  ) %>%
  mutate(
    pitcher_name = case_when(
      pitcher == 605400 ~ "Aaron Nola",
      pitcher == 554430 ~ "Zack Wheeler"
    ),
    pitcher_name = factor(pitcher_name, levels = c("Aaron Nola", "Zack Wheeler")),
    hit_type = factor(events, levels = hit_events,
                      labels = c("Single", "Double", "Triple", "Home Run"))
  ) %>%
  mutate(
    x_bin = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin = cut(plate_z, breaks = z_breaks, include.lowest = TRUE),
    x_mid = x_mids[as.numeric(x_bin)],
    z_mid = z_mids[as.numeric(z_bin)]
  )

# Background pitch proportion grid for Acuña
bg_grid_acuna = Matchup_acuna %>%
  mutate(
    pitcher_name = case_when(
      pitcher == 605400 ~ "Aaron Nola",
      pitcher == 554430 ~ "Zack Wheeler"
    ),
    pitcher_name = factor(pitcher_name, levels = c("Aaron Nola", "Zack Wheeler")),
    x_bin = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin = cut(plate_z, breaks = z_breaks, include.lowest = TRUE),
    x_mid = x_mids[as.numeric(x_bin)],
    z_mid = z_mids[as.numeric(z_bin)]
  ) %>%
  group_by(pitcher_name, x_mid, z_mid) %>%
  summarise(n_pitches = n(), .groups = "drop") %>%
  group_by(pitcher_name) %>%
  mutate(prop = n_pitches / sum(n_pitches)) %>%
  ungroup()

# Hit colors
hit_colors = c(
  "Single"   = "#60a5fa",
  "Double"   = "#34d399",
  "Triple"   = "#fbbf24",
  "Home Run" = "#f87171"
)

# Plot
p_hits_acuna = ggplot() +
  # Background heatmap
  geom_tile(
    data  = bg_grid_acuna,
    aes(x = x_mid, y = z_mid, fill = prop),
    color = NA, alpha = 0.85
  ) +
  scale_fill_gradientn(
    colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
    values = scales::rescale(c(0, 0.005, 0.015, 0.03, 0.045, 0.06, 0.084)),
    name   = "Pitch proportion",
    labels = scales::percent_format(accuracy = 0.1),
    guide  = guide_colorbar(
      title.position = "top", title.hjust = 0.5,
      barwidth = 10, barheight = 0.4,
      ticks = FALSE, frame.colour = "#1f1f25"
    )
  ) +
  # Hit outcome dots
  geom_jitter(
    data   = hits_data_acuna,
    aes(x = x_mid, y = z_mid, color = hit_type),
    size   = 2.8,
    alpha  = 0.9,
    width  = 0.12,
    height = 0.12,
    shape  = 19
  ) +
  scale_color_manual(
    values = hit_colors,
    name   = "Hit outcome",
    guide  = guide_legend(
      title.position = "top",
      title.hjust    = 0.5,
      override.aes   = list(size = 3.5),
      nrow           = 1
    )
  ) +
  # Strike zone
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9, alpha = 0.9) +
  annotate("text",
           x = 0.7083, y = med_top + 0.25,
           label = "Strike zone", hjust = -0.1, vjust = 1,
           color = "white", family = "roboto", size = 2.8) +
  facet_wrap(~pitcher_name) +
  coord_fixed() +
  labs(
    title    = "Pitch Location & Hit Outcomes vs Ronald Acuña Jr.",
    subtitle = "Background = pitch proportion · Dots = singles, doubles, triples, HRs",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · Regular season 2018–2025"
  ) +
  heatmap_theme +
  theme(legend.box = "horizontal")

print(p_hits_acuna)


## ------------------------------------------------------------------------------------
## -------------------------------------- POINT PATTERN ANALYSIS ---------------------
## ------------------------------------------------------------------------------------

x_range = range(Matchup_acuna$plate_x)
z_range = range(Matchup_acuna$plate_z)

W = owin(
  xrange = x_range + c(-0.2, 0.2),
  yrange = z_range + c(-0.2, 0.2)
)

ppp_nola    = ppp(filter(Matchup_acuna, pitcher == 605400)$plate_x,
                  filter(Matchup_acuna, pitcher == 605400)$plate_z,
                  window = W)

ppp_wheeler = ppp(filter(Matchup_acuna, pitcher == 554430)$plate_x,
                  filter(Matchup_acuna, pitcher == 554430)$plate_z,
                  window = W)

## ------------------------------------------------------------------------------------
## -- 1. Intensity (density) — smooth version of the pitch heatmaps -------------------
## ------------------------------------------------------------------------------------

dens_nola    = density(ppp_nola, sigma = 0.25)
dens_wheeler = density(ppp_wheeler, sigma = 0.25)

plot(dens_nola,    main = "Nola — pitch intensity to Acuña")
plot(dens_wheeler, main = "Wheeler — pitch intensity to Acuña")

## ------------------------------------------------------------------------------------
## -- 2. Quadrat counts + Chi-square test of CSR --------------------------------------
## ------------------------------------------------------------------------------------

qc_nola    = quadratcount(ppp_nola, nx = 5, ny = 5)
qc_wheeler = quadratcount(ppp_wheeler, nx = 5, ny = 5)

plot(ppp_nola, main = "Nola — quadrat counts (vs Acuña)")
plot(qc_nola, add = TRUE, col = "red")

plot(ppp_wheeler, main = "Wheeler — quadrat counts (vs Acuña)")
plot(qc_wheeler, add = TRUE, col = "red")

quadrat.test(ppp_nola, nx = 5, ny = 5)
quadrat.test(ppp_wheeler, nx = 5, ny = 5)

## ------------------------------------------------------------------------------------
## -- 3. Ripley's K-function — multi-scale clustering ---------------------------------
## ------------------------------------------------------------------------------------

K_nola    = Kest(ppp_nola, correction = "border")
K_wheeler = Kest(ppp_wheeler, correction = "border")

plot(K_nola,    main = "Nola — Ripley's K (vs Acuña)")
plot(K_wheeler, main = "Wheeler — Ripley's K (vs Acuña)")

env_nola    = envelope(ppp_nola,    Kest, nsim = 99, correction = "border")
env_wheeler = envelope(ppp_wheeler, Kest, nsim = 99, correction = "border")

plot(env_nola,    main = "Nola vs. Acuña — K vs CSR envelope")
plot(env_wheeler, main = "Wheeler vs. Acuña — K vs CSR envelope")

## ------------------------------------------------------------------------------------
## -- 4. Pair correlation function g(r) ------------------------------------------------
## ------------------------------------------------------------------------------------

g_nola    = pcf(ppp_nola)
g_wheeler = pcf(ppp_wheeler)

plot(g_nola,    main = "Nola — pair correlation g(r) (vs Acuña)")
plot(g_wheeler, main = "Wheeler — pair correlation g(r) (vs Acuña)")

## ------------------------------------------------------------------------------------
## -- 5. Clark-Evans test --------------------------------------------------------------
## ------------------------------------------------------------------------------------

clarkevans.test(ppp_nola,    correction = "Donnelly", alternative = "clustered")
clarkevans.test(ppp_wheeler, correction = "Donnelly", alternative = "clustered")

## ------------------------------------------------------------------------------------
## -------------------------------------- GAM -----------------------------------
## ------------------------------------------------------------------------------------

model_data_acuna = Matchup_acuna %>%
  mutate(
    score_diff = bat_score - fld_score,

    is_swing = as.integer(description %in% c(
      "swinging_strike", "swinging_strike_blocked",
      "foul", "foul_tip", "hit_into_play",
      "hit_into_play_no_out", "hit_into_play_score"
    )),
    is_whiff = as.integer(description %in% c(
      "swinging_strike", "swinging_strike_blocked"
    )),

    is_late_and_close = as.integer(inning >= 7 & abs(score_diff) <= 2),
    is_three_balls    = as.integer(balls == 3),

    count_state = case_when(
      balls == 0 & strikes == 0 ~ "0-0",
      strikes == 2              ~ "two_strike",
      balls == 3                ~ "three_ball",
      balls > strikes           ~ "hitter_ahead",
      strikes > balls           ~ "pitcher_ahead",
      TRUE                      ~ "even"
    ),
    count_state = factor(count_state,
                         levels = c("0-0", "hitter_ahead", "even",
                                    "pitcher_ahead", "two_strike", "three_ball")),

    outs_f = factor(outs_when_up, levels = c(0, 1, 2)),

    pitcher_name = case_when(
      pitcher == 605400 ~ "Nola",
      pitcher == 554430 ~ "Wheeler"
    ),
    pitcher_name = factor(pitcher_name),

    pitch_family = case_when(
      pitch_type %in% c("FF", "SI", "FC")       ~ "fastball",
      pitch_type %in% c("SL", "CU", "KC", "SV") ~ "breaking",
      pitch_type %in% c("CH", "FS")             ~ "offspeed",
      TRUE                                       ~ "other"
    ),
    pitch_family = factor(pitch_family,
                          levels = c("fastball", "breaking", "offspeed", "other")),

    pitch_type       = factor(pitch_type),
    spin_rate_scaled = scale(release_spin_rate)[, 1],

    x_bin   = cut(plate_x, breaks = x_breaks, include.lowest = TRUE),
    z_bin   = cut(plate_z, breaks = z_breaks, include.lowest = TRUE),
    zone_id = factor(paste0(as.integer(x_bin), "_", as.integer(z_bin)))
  )

acuna_swings = model_data_acuna %>%
  filter(is_swing == 1) %>%
  arrange(game_pk, at_bat_number, pitch_number) %>%
  group_by(game_pk, at_bat_number) %>%
  mutate(
    velocity_change  = release_speed - lag(release_speed),
    prev_was_swing   = lag(is_swing),
    pitch_num_scaled = pitch_number / 2
  ) %>%
  ungroup() %>%
  mutate(
    velocity_change    = if_else(is.na(velocity_change), 0, velocity_change),
    prev_was_swing     = if_else(is.na(prev_was_swing),  0, prev_was_swing),
    dist_from_zone_top = plate_z - sz_top,
    dist_from_zone_bot = plate_z - sz_bot
  )

# Check for separation problems first
table(acuna_swings$pitch_type,   acuna_swings$is_whiff)
table(acuna_swings$pitch_family, acuna_swings$is_whiff)

# Drop sparse/problematic types (adjust based on your table output)
acuna_swings = acuna_swings %>%
  filter(!pitch_type %in% c("ST", "PO", "FA")) %>%   # tweak after inspecting table
  filter(pitch_family != "other") %>%
  mutate(
    pitch_type   = droplevels(pitch_type),
    pitch_family = droplevels(pitch_family)
  )

# Fit
fit_acuna_whiff = gam(
  is_whiff ~ te(plate_x, plate_z) +
             dist_from_zone_top +
             dist_from_zone_bot +
             release_speed +
             pitch_family +
             spin_rate_scaled +
             is_late_and_close +
            count_state,
  family = binomial,
  data   = acuna_swings,
  method = "REML"
)

summary(fit_acuna_whiff)
concurvity(fit_acuna_whiff, full = FALSE)

pred_grid_acuna = expand.grid(
  plate_x = seq(-1.5, 1.5, by = 0.05),
  plate_z = seq(1.0,  4.5, by = 0.05)
) %>%
  mutate(
    dist_from_zone_top = plate_z - med_top,
    dist_from_zone_bot = plate_z - med_bot,
    release_speed      = median(acuna_swings$release_speed, na.rm = TRUE),
    pitch_family       = factor("fastball", levels = levels(acuna_swings$pitch_family)),
    spin_rate_scaled   = 0,
    is_late_and_close  = 0,
    count_state        = factor("0-0", levels = levels(acuna_swings$count_state))
  )

pred_grid_acuna$whiff_prob = predict(fit_acuna_whiff,
                                     newdata = pred_grid_acuna,
                                     type    = "response")

ggplot(pred_grid_acuna, aes(x = plate_x, y = plate_z, fill = whiff_prob)) +
  geom_tile() +
  scale_fill_gradientn(
    colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
    values = scales::rescale(c(0.05, 0.08, 0.12, 0.18, 0.25, 0.35, 0.45)),
    limits = c(min(pred_grid_acuna$whiff_prob), max(pred_grid_acuna$whiff_prob)),
    name   = "P(whiff)",
    labels = scales::percent_format(accuracy = 1),
    guide  = guide_colorbar(
      title.position = "top", title.hjust = 0.5,
      barwidth = 12, barheight = 0.5, ticks = FALSE
    )
  ) +
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9) +
  annotate("text",
           x = 0.7083, y = med_top + 0.15,
           label = "Strike zone", hjust = -0.1,
           color = "white", family = "roboto", size = 2.8) +
  coord_fixed() +
  labs(
    title    = "Whiff Probability Surface — Ronald Acuña Jr.",
    subtitle = "GAM predictions at median velocity & spin · Fastball family · Neutral context",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · vs Nola & Wheeler · Regular season 2018–2025"
  ) +
  heatmap_theme

## ------------------------------------------------------------------------------------
## -------------------------------------- GAM SWING -----------------------------------
## ------------------------------------------------------------------------------------

acuna_all_pitches = model_data_acuna %>%
  arrange(game_pk, at_bat_number, pitch_number) %>%
  group_by(game_pk, at_bat_number) %>%
  mutate(
    velocity_change  = release_speed - lag(release_speed),
    prev_was_swing   = lag(is_swing),
    pitch_num_scaled = pitch_number / 2
  ) %>%
  ungroup() %>%
  mutate(
    velocity_change    = if_else(is.na(velocity_change), 0, velocity_change),
    prev_was_swing     = if_else(is.na(prev_was_swing),  0, prev_was_swing),
    dist_from_zone_top = plate_z - sz_top,
    dist_from_zone_bot = plate_z - sz_bot
  ) %>%
  filter(pitch_family != "other") %>%
  mutate(pitch_family = droplevels(pitch_family))

fit_acuna_swing = gam(
  is_swing ~ te(plate_x, plate_z) +
             dist_from_zone_top +
             dist_from_zone_bot +
             release_speed +
             pitch_family +
             spin_rate_scaled +
             is_late_and_close +
             count_state,   
  family = binomial,
  data   = acuna_all_pitches,
  method = "REML"
)

summary(fit_acuna_swing)

gam.check(fit_acuna_swing)

pred_grid_swing = expand.grid(
  plate_x = seq(-1.5, 1.5, by = 0.05),
  plate_z = seq(1.2,  3.8, by = 0.05)
) %>%
  mutate(
    dist_from_zone_top = plate_z - med_top,
    dist_from_zone_bot = plate_z - med_bot,
    release_speed      = median(acuna_all_pitches$release_speed, na.rm = TRUE),
    pitch_family       = factor("fastball", levels = levels(acuna_all_pitches$pitch_family)),
    spin_rate_scaled   = 0,
    is_late_and_close  = 0,
    count_state        = factor("0-0", levels = levels(acuna_all_pitches$count_state))
  )

pred_grid_swing$swing_prob = predict(fit_acuna_swing,
                                     newdata = pred_grid_swing,
                                     type    = "response")

ggplot(pred_grid_swing, aes(x = plate_x, y = plate_z, fill = swing_prob)) +
  geom_tile() +
  scale_fill_gradientn(
    colors = c("#0a0520", "#3b0764", "#7e22ce", "#c2410c", "#ea580c", "#f97316", "#fbbf24"),
    values = scales::rescale(c(0.05, 0.15, 0.25, 0.40, 0.55, 0.70, 0.85)),
    limits = c(min(pred_grid_swing$swing_prob), max(pred_grid_swing$swing_prob)),
    name   = "P(swing)",
    labels = scales::percent_format(accuracy = 1),
    guide  = guide_colorbar(
      title.position = "top",
      title.hjust    = 0.5,
      barwidth       = 12,
      barheight      = 0.5,
      ticks          = FALSE
    )
  ) +
  annotate("rect",
           xmin = -0.7083, xmax = 0.7083,
           ymin = med_bot,  ymax = med_top,
           fill = NA, color = "white", linewidth = 0.9) +
  annotate("text",
           x = 0.7083, y = med_top + 0.15,
           label = "Strike zone", hjust = -0.1,
           color = "white", family = "roboto", size = 2.8) +
  coord_fixed() +
  labs(
    title    = "Swing Probability Surface — Ronald Acuña Jr.",
    subtitle = "GAM predictions at median velocity & spin · Fastball family · 0-0 count · Neutral context",
    x        = "Horizontal position (ft)  —  catcher's perspective",
    y        = "Vertical position (ft)",
    caption  = "Data: Baseball Savant · vs Nola & Wheeler · Regular season 2018–2025"
  ) +
  heatmap_theme
