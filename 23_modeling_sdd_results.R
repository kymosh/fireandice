packages <- c('mgcv', 'ggplot2', 'pdp', 'dplyr', 'tidyr', 'purrr', 'grid')
install.packages(setdiff(packages, rownames(installed.packages())))
lapply(packages, library, character.only = T)

# ==============================================================================
# Setup
# ==============================================================================
# ----- read in and initialze dfs -----
# get dataframe
set.seed(61)
dir <- 'data/processed/processed/rds/' 

df.500.raw <- readRDS(file.path(dir, 'df_500m_raw.rds'))

# years common to all fires
common.years <- df.500.raw %>%
  filter(fire != 'dixie') %>%
  distinct(fire, wy) %>%
  count(wy) %>%
  filter(n == 3) %>%   # 3 remaining fires
  pull(wy)

# remove dixie fire and non-common years
df.500 <- df.500.raw %>%
  filter(
    fire != 'dixie',
    wy %in% common.years) %>%
  mutate(
    fire = recode(
      fire,
      'caldor' = 'Caldor',
      'creek' = 'Creek'),
    fire_burned = interaction(fire, burned, sep = '_')
  ) %>%
  droplevels()

# make balanced prediction sample
df.pred <- df.500 %>%
  group_by(fire, wy, burned) %>%
  slice_sample(n = 500) %>%
  ungroup()

# --- new df with the 3 elevation bands ---
df.elev <- df.500 %>%
  mutate(
    elev_band = cut(
      elevation,
      breaks = c(-Inf, 1750, 2500, Inf),
      labels = c(
        '< 1750 m',
        '1750–2500 m',
        '> 2500 m'
      ),
      right = FALSE
    )
  )

# --- representative elevation from all 3 fires ---
elev.values <- df.elev %>%
  group_by(elev_band) %>%
  summarise(
    elevation = median(elevation, na.rm = TRUE),
    .groups = 'drop'
  )




burn.cols <- c(
  'unburned' = '#00868B',
  'burned' = '#EE2C2C'
)

fire.colors <- c(
  'Caldor' = '#3b435c',
  'Castle' = '#ffa600',
  'Creek' = '#c55488'
)

model.colors <- c(
  'Fire Severity' = '#915984',
  'Canopy' = '#98ba3c',
  'Topography' = '#009ec4'
)

elev.colors.fire <- c(
  'Caldor_< 1750 m' = '#3b435c',
  'Caldor_1750–2500 m' = '#868eaa',
  'Caldor_> 2500 m' = '#d8e1ff',
  
  'Castle_< 1750 m' = '#ffa600',
  'Castle_1750–2500 m' = '#ffc171',
  'Castle_> 2500 m' = '#fbddbe',
  
  'Creek_< 1750 m' = '#c55488',
  'Creek_1750–2500 m' = '#e396b8',
  'Creek_> 2500 m' = '#ffd5e8'
)

elev.colors <- c(
  '< 1750 m' = '#004c6d',
  '1750–2500 m' = '#4291b5',
  '> 2500 m' = '#7cdeff')
  


# ----- helper functions -----
get.metrics <- function(fitted.model, model.name, fire.name) {
  
  s <- summary(fitted.model)
  
  data.frame(
    fire = fire.name,
    model_name = model.name,
    r.squared = s$r.sq,
    dev.expl = s$dev.expl,
    AIC = AIC(fitted.model),
    BIC = BIC(fitted.model),
    edf = sum(s$edf)
  )
}

get.metrics.combined <- function(fitted.model, model.name) {
  
  s <- summary(fitted.model)
  
  data.frame(
    model_name = model.name,
    r.squared = s$r.sq,
    dev.expl = s$dev.expl,
    AIC = AIC(fitted.model),
    BIC = BIC(fitted.model),
    edf = sum(s$edf)
  )
}

cv_bam_sdd <- function(formula, data, k_folds = 5) {
  
  # empty dataframes to store results
  cv.results <- data.frame()
  cv.fire.results <- data.frame()
  
  # loop through each spatial fold
  for (fold in 1:k_folds) {
    
    # use all other folds to train the model
    train <- data %>%
      filter(fold_id != fold)
    
    # hold out the current fold for model evaluation
    test <- data %>%
      filter(fold_id == fold)
    
    # fit GAM to training data
    model <- bam(
      formula,
      data = train,
      method = 'fREML',
      discrete = TRUE
    )
    
    # predict response for held-out fold
    pred <- predict(
      model,
      newdata = test,
      type = 'response'
    )
    
    # get observed response exactly as specified
    # on the left side of the model formula
    obs <- eval(
      formula[[2]],
      envir = test
    )
    
    # ----- overall fold metrics -----
    
    rmse <- sqrt(
      mean(
        (obs - pred)^2,
        na.rm = TRUE
      )
    )
    
    mae <- mean(
      abs(obs - pred),
      na.rm = TRUE
    )
    
    r2 <- cor(
      obs,
      pred,
      use = 'complete.obs'
    )^2
    
    cv.results <- bind_rows(
      cv.results,
      data.frame(
        fold = fold,
        RMSE = rmse,
        MAE = mae,
        R2 = r2
      )
    )
    
    # ----- fire-specific metrics -----
    
    fire.results <- test %>%
      mutate(
        obs = obs,
        pred = pred
      ) %>%
      group_by(fire) %>%
      summarize(
        n = n(),
        RMSE = sqrt(
          mean(
            (obs - pred)^2,
            na.rm = TRUE
          )
        ),
        MAE = mean(
          abs(obs - pred),
          na.rm = TRUE
        ),
        R2 = cor(
          obs,
          pred,
          use = 'complete.obs'
        )^2,
        .groups = 'drop'
      ) %>%
      mutate(
        fold = fold
      )
    
    cv.fire.results <- bind_rows(
      cv.fire.results,
      fire.results
    )
  }
  
  # summarize overall performance across folds
  cv.summary <- cv.results %>%
    summarize(
      RMSE_mean = mean(RMSE),
      RMSE_sd = sd(RMSE),
      MAE_mean = mean(MAE),
      MAE_sd = sd(MAE),
      R2_mean = mean(R2),
      R2_sd = sd(R2)
    )
  
  # return all results
  list(
    fold.results = cv.results,
    fire.results = cv.fire.results,
    summary = cv.summary
  )
}

# ----- models -----

model.sdd <- bam(
  sdd ~ wy * fire +
    s(elevation, by = wy, k = 20) +
    s(rad_dtm_accum, k = 20) +
    s(aspect_sin, k = 20) +
    s(tpi1200, k = 10) +
    s(slope, k = 10) +
    s(gap_percent, k = 20) +
    s(ht_zmax, k = 10) +
    s(swe_peak, k = 20) +
    ti(gap_percent, elevation, k = c(10, 10)) +
    ti(gap_percent, swe_peak, k = c(10, 10)) +
    ti(elevation, swe_peak, k = c(10, 10)),
  data = df.500,
  method = 'fREML',
  discrete = TRUE
)


model.sdd.burned <- bam(
  sdd ~ wy * fire + burned * fire +
    s(elevation, by = wy, k = 20) +
    s(rad_dtm_accum, k = 20) +
    s(aspect_sin, k = 20) +
    s(tpi1200, k = 10) +
    s(slope, k = 10) +
    s(ht_zmax, k = 10) +
    s(gap_percent, k = 20) +
    s(swe_peak, k = 20) +
    ti(gap_percent, elevation, k = c(10, 10)) +
    ti(gap_percent, swe_peak, k = c(10, 10)) +
    ti(elevation, swe_peak, k = c(10, 10)),
  data = df.500,
  method = 'fREML',
  discrete = TRUE
)

# ==============================================================================
# Model Evaluation/
# ==============================================================================
# ----- Cross-fold Validation -----
# -- simple model ---
cv.sdd <- cv_bam_sdd(formula = formula(model.sdd),
                 data = df.500,
                 k_folds = 5)

# fire-specific summary
cv.sdd.summary.byfire <- cv.sdd$fire.results %>%
  group_by(fire) %>%
  summarise(
    RMSE_mean = mean(RMSE),
    RMSE_sd = sd(RMSE),
    MAE_mean = mean(MAE),
    MAE_sd = sd(MAE),
    R2_mean = mean(R2),
    R2_sd = sd(R2),
    .groups = 'drop'
  )

# overall summary
cv.sdd.summary.overall <- cv.sdd$fold.results %>%
  summarise(
    fire = 'Overall',
    RMSE_mean = mean(RMSE),
    RMSE_sd = sd(RMSE),
    MAE_mean = mean(MAE),
    MAE_sd = sd(MAE),
    R2_mean = mean(R2),
    R2_sd = sd(R2)
  )

# combine
cv.sdd.summary <- bind_rows(
  cv.sdd.summary.overall,
  cv.sdd.summary.byfire %>%
    mutate(fire = as.character(fire))
)

cv.sdd.summary

cv.sdd.summary.display <- cv.sdd.summary %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

cv.sdd.summary.display

# --- burned model ---
cv.sdd.burned <- cv_bam_sdd(formula = formula(model.sdd.burned),
                 data = df.500,
                 k_folds = 5)

# fire-specific summary
cv.sdd.burned.summary.byfire <- cv.sdd.burned$fire.results %>%
  group_by(fire) %>%
  summarise(
    RMSE_mean = mean(RMSE),
    RMSE_sd = sd(RMSE),
    MAE_mean = mean(MAE),
    MAE_sd = sd(MAE),
    R2_mean = mean(R2),
    R2_sd = sd(R2),
    .groups = 'drop'
  )

# overall summary
cv.sdd.burned.summary.overall <- cv.sdd.burned$fold.results %>%
  summarise(
    fire = 'Overall',
    RMSE_mean = mean(RMSE),
    RMSE_sd = sd(RMSE),
    MAE_mean = mean(MAE),
    MAE_sd = sd(MAE),
    R2_mean = mean(R2),
    R2_sd = sd(R2)
  )

# combine
cv.sdd.burned.summary <- bind_rows(
  cv.sdd.burned.summary.overall,
  cv.sdd.burned.summary.byfire %>%
    mutate(fire = as.character(fire))
)

cv.sdd.burned.summary

cv.sdd.burned.summary.display <- cv.sdd.burned.summary %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

cv.sdd.burned.summary.display


# ==============================================================================
# Generate Predictions 
# ==============================================================================
# ---------- Gap x elevation x SWE marginal predictions ----------
# ----- make predictions -----
# --- create elevation and SWE bands for determining representative values ---

# global SWE tercile breaks

# divide observed SWE into thirds
swe.breaks <- quantile(
  df.500$swe_peak,
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE
)

df.pred.bands <- df.500 %>%
  mutate(
    elev_band = cut(
      elevation,
      breaks = c(-Inf, 1750, 2500, Inf),
      labels = c(
        '< 1750 m',
        '1750–2500 m',
        '> 2500 m'
      ),
      right = FALSE
    ),
    
    swe_level = cut(
      swe_peak,
      breaks = swe.breaks,
      labels = c(
        'Low SWE',
        'Mid SWE',
        'High SWE'
      ),
      include.lowest = TRUE
    )
  )


# --- representative elevation values ---

elev.values <- df.pred.bands %>%
  group_by(elev_band) %>%
  summarise(
    elevation = median(
      elevation,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )


# --- representative SWE values ---

# median SWE within each third
swe.values <- df.pred.bands %>%
  group_by(swe_level) %>%
  summarise(
    swe_peak = median(
      swe_peak,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )


elev.values
swe.values

# --- supported gap ranges within elevation x SWE conditions ---

gap.ranges <- df.pred.bands %>%
  group_by(
    elev_band,
    swe_level
  ) %>%
  summarise(
    gap.low = quantile(
      gap_percent,
      0.01,
      na.rm = TRUE
    ),
    gap.high = quantile(
      gap_percent,
      0.99,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )

# --- combine representative elevation and SWE values ---

pred.values <- crossing(
  elev.values,
  swe.values
) %>%
  left_join(
    gap.ranges,
    by = c(
      'elev_band',
      'swe_level'
    )
  )

pred.values

# --- coefficient simulations ---

set.seed(61)

n.sim <- 500

beta.sim <- MASS::mvrnorm(
  n = n.sim,
  mu = coef(model.sdd),
  Sigma = vcov(model.sdd)
)

# --- marginal predictions ---

# gap.elev.swe.pred <- map_dfr(
#   seq_len(nrow(pred.values)),
#   function(i) {
# 
#     elev.value <- pred.values$elevation[i]
#     band.name <- pred.values$elev_band[i]
# 
#     swe.value <- pred.values$swe_peak[i]
#     swe.name <- pred.values$swe_level[i]
# 
#     # observed gap range within this elevation x SWE condition
#     gap.seq <- seq(
#       pred.values$gap.low[i],
#       pred.values$gap.high[i],
#       length.out = 100
#     )
# 
#     map_dfr(
#       gap.seq,
#       function(gap.value) {
# 
#         # set focal predictors for entire balanced prediction sample
#         newdata <- df.pred %>%
#           mutate(
#             gap_percent = gap.value,
#             elevation = elev.value,
#             swe_peak = swe.value
#           )
# 
#         # central prediction
#         # linear predictor matrix
#         Xp <- predict(
#           model.sdd,
#           newdata = newdata,
#           type = 'lpmatrix'
#         )
# 
#         # average across the prediction sample
#         Xp.mean <- colMeans(
#           Xp,
#           na.rm = TRUE
#         )
# 
#         # central marginal prediction
#         fit <- drop(
#           Xp.mean %*% coef(model.sdd)
#         )
# 
#         # marginal predictions from simulated coefficient sets
#         sim.sdd <- drop(
#           Xp.mean %*% t(beta.sim)
#         )
# 
#         tibble(
#           elev_band = band.name,
#           elevation = elev.value,
#           swe_level = swe.name,
#           swe_peak = swe.value,
#           gap_percent = gap.value,
#           sdd = fit,
#           lower = quantile(
#             sim.sdd,
#             0.025,
#             na.rm = TRUE
#           ),
#           upper = quantile(
#             sim.sdd,
#             0.975,
#             na.rm = TRUE
#           )
#         )
#       }
#     )
#   }
# )
# 
# saveRDS(gap.elev.swe.pred, 'data/processed/processed/rds/gap_elev_swe_predictions.rds')


# ----- summary stats -----
gap.elev.swe.pred <- readRDS('data/processed/processed/rds/gap_elev_swe_predictions.rds')

gap.sdd.summary <- gap.elev.swe.pred %>%
  group_by(
    elev_band,
    swe_level,
    elevation,
    swe_peak
  ) %>%
  arrange(gap_percent, .by_group = TRUE) %>%
  summarise(
    # supported gap range
    gap_low = first(gap_percent),
    gap_high = last(gap_percent),
    
    # predicted SDD at ends of supported gap range
    sdd_low_gap = first(sdd),
    sdd_high_gap = last(sdd),
    
    # net change from low to high gap
    delta_sdd = sdd_high_gap - sdd_low_gap,
    
    # minimum predicted SDD along curve
    min_sdd = min(sdd),
    gap_at_min_sdd = gap_percent[which.min(sdd)],
    
    # maximum predicted SDD along curve
    max_sdd = max(sdd),
    gap_at_max_sdd = gap_percent[which.max(sdd)],
    
    # total variation across the fitted curve
    sdd_range = max_sdd - min_sdd,
    
    .groups = 'drop'
  )

gap.sdd.summary <- gap.sdd.summary %>%
  mutate(
    across(
      c(
        elevation,
        swe_peak,
        gap_low,
        gap_high,
        sdd_low_gap,
        sdd_high_gap,
        delta_sdd,
        min_sdd,
        gap_at_min_sdd,
        max_sdd,
        gap_at_max_sdd,
        sdd_range
      ),
      ~ round(.x, 1)
    )
  )

print(
  gap.sdd.summary,
  n = Inf,
  width = Inf
)


# ----- plot -----
elev.colors <- c(
  '< 1750 m' = '#004c6d',
  '1750–2500 m' = '#4291b5',
  '> 2500 m' = '#7cdeff'
)

elev.labels <- c(
  '< 1750 m' = 'Low elevation',
  '1750–2500 m' = 'Mid elevation',
  '> 2500 m' = 'High elevation'
)

# calc scale limits so y scale is the same for all
sdd.limits <- range(
  gap.elev.swe.pred$lower,
  gap.elev.swe.pred$upper,
  na.rm = TRUE
)

# round outward to nearest 10 days
sdd.limits <- c(
  floor(sdd.limits[1] / 10) * 10,
  ceiling(sdd.limits[2] / 10) * 10
)

make_swe_plot <- function(data, swe.name) {
  
  data %>%
    filter(swe_level == swe.name) %>%
    ggplot(
      aes(
        x = gap_percent,
        y = sdd,
        color = elev_band,
        fill = elev_band
      )
    ) +
    geom_ribbon(
      aes(
        ymin = lower,
        ymax = upper
      ),
      alpha = 0.15,
      color = NA
    ) +
    geom_line(
      linewidth = 0.5
    ) +
    scale_color_manual(
      values = elev.colors,
      labels = elev.labels,
      name = 'Elevation',
      guide = guide_legend(reverse = TRUE)
    ) +
    scale_fill_manual(
      values = elev.colors,
      guide = 'none'
    ) +
    scale_y_continuous(
      limits = sdd.limits,
      breaks = seq(
        sdd.limits[1],
        sdd.limits[2],
        by = 10
      )
    ) +
    labs(
      x = 'Canopy gap (%)',
      y = 'Predicted snow disappearance date (day of year)',
      title = swe.name
    ) +
    theme_classic(
      base_family = 'Times New Roman',
      base_size = 10
    ) +
    theme(
      plot.title = element_text(
        size = 12,
        face = 'bold',
        hjust = 0.5
      ),
      axis.title = element_text(size = 10),
      axis.text = element_text(
        size = 10,
        color = 'black'
      ),
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 10)
    )
}

# --- create plots for low, mid, and high swe ---

# remove redundant y axes from middle and right panels
no.y.axis <- theme(
  axis.title.y = element_blank(),
  axis.text.y = element_blank(),
  axis.ticks.y = element_blank(),
  axis.line.y = element_blank()
)

p.low <- make_swe_plot(gap.elev.swe.pred, 'Low SWE')

p.mid <- make_swe_plot(gap.elev.swe.pred, 'Mid SWE') +
  no.y.axis

p.high <- make_swe_plot(gap.elev.swe.pred, 'High SWE') +
  no.y.axis

# --- combine ---

p.combined <- (p.low | p.mid | p.high) +
  plot_layout(guides = 'collect') &
  theme(
    legend.position = 'right'
  )

p.combined

# --- save ---

ggsave(
  'figures/sdd_gap_swe_elevation.png',
  plot = p.combined,
  width = 180,
  height = 80,
  units = 'mm',
  dpi = 300,
  bg = 'white',
  device = ragg::agg_png
)

# ----- plot for presentation (without SWE levels) -----
# --- colors and labels ---

elev.colors <- c(
  '< 1750 m' = '#004c6d',
  '1750–2500 m' = '#4291b5',
  '> 2500 m' = '#7cdeff'
)

elev.labels <- c(
  '< 1750 m' = 'Low elevation',
  '1750–2500 m' = 'Mid elevation',
  '> 2500 m' = 'High elevation'
)

# --- plot ---



windowsFonts(
  'Times New Roman' = windowsFont('TT Times New Roman')
)

p.sdd <- gap.elev.swe.pred %>%
  filter(swe_level == 'Mid SWE') %>%
  ggplot(
    aes(
      x = gap_percent,
      y = sdd,
      color = elev_band,
      fill = elev_band
    )
  ) +
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    alpha = 0.15,
    color = NA
  ) +
  geom_line(
    linewidth = 0.8
  ) +
  scale_color_manual(
    values = elev.colors,
    labels = elev.labels,
    name = 'Elevation',
    guide = guide_legend(reverse = TRUE)
  ) +
  scale_fill_manual(
    values = elev.colors,
    guide = 'none'
  ) +
  labs(
    x = 'Canopy gap (%)',
    y = 'Predicted snow disappearance date (day of year)'
  ) +
  theme_classic(
    base_family = 'Times New Roman',
    base_size = 12
  ) +
  theme(
    axis.title = element_text(size = 18),
    axis.text = element_text(
      size = 16,
      color = 'black'
    ),
    legend.title = element_text(size = 16),
    legend.text = element_text(size = 15),
    legend.position = 'right'
  )
  

p.sdd

# --- save ---

ggsave(
  'figures/sdd_gap_elevation_presentation.png',
  plot = p.sdd,
  width = 180,
  height = 100,
  units = 'mm',
  dpi = 300,
  bg = 'white',
  device = ragg::agg_png
)

# ------------------------ Ht_zmax Marginal Predictions ------------------------
# ----- predict ----
set.seed(61)

# simulate coefficient draws
n.sim <- 500

beta.sim <- MASS::mvrnorm(
  n = n.sim,
  mu = coef(model.sdd),
  Sigma = vcov(model.sdd)
)

# prediction range across all fires
ht.seq <- seq(
  quantile(
    df.500$ht_zmax,
    0.01,
    na.rm = TRUE
  ),
  quantile(
    df.500$ht_zmax,
    0.99,
    na.rm = TRUE
  ),
  length.out = 100
)

# marginal predictions
ht.sdd.pred <- map_dfr(
  ht.seq,
  function(ht.value) {
    
    # set maximum canopy height for entire prediction sample
    newdata <- df.pred %>%
      mutate(ht_zmax = ht.value)
    
    # linear predictor matrix
    Xp <- predict(
      model.sdd,
      newdata = newdata,
      type = 'lpmatrix'
    )
    
    # average across prediction sample
    Xp.mean <- colMeans(
      Xp,
      na.rm = TRUE
    )
    
    # central marginal prediction
    fit <- drop(
      Xp.mean %*% coef(model.sdd)
    )
    
    # marginal predictions from simulated coefficient sets
    sim.sdd <- drop(
      Xp.mean %*% t(beta.sim)
    )
    
    tibble(
      ht_zmax = ht.value,
      sdd = fit,
      lower = quantile(
        sim.sdd,
        0.025,
        na.rm = TRUE
      ),
      upper = quantile(
        sim.sdd,
        0.975,
        na.rm = TRUE
      )
    )
  }
)

# ----- summary stats -----
ht.sdd.summary <- ht.sdd.pred %>%
  arrange(ht_zmax) %>%
  summarise(
    ht_low = first(ht_zmax),
    ht_high = last(ht_zmax),
    
    sdd_low_ht = first(sdd),
    sdd_high_ht = last(sdd),
    
    # net change across height gradient
    delta_sdd = sdd_high_ht - sdd_low_ht,
    
    # minimum predicted SDD
    min_sdd = min(sdd),
    ht_at_min_sdd = ht_zmax[which.min(sdd)],
    
    # maximum predicted SDD
    max_sdd = max(sdd),
    ht_at_max_sdd = ht_zmax[which.max(sdd)],
    
    # total variation across fitted curve
    sdd_range = max_sdd - min_sdd
  ) %>%
  mutate(
    across(
      everything(),
      ~ round(.x, 1)
    )
  )

print(ht.sdd.summary, width = Inf)

# ----- plot -----
p.ht.sdd <- ggplot(
  ht.sdd.pred,
  aes(x = ht_zmax, y = sdd)
) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    fill = 'grey70',
    alpha = 0.3
  ) +
  geom_line(
    color = 'black',
    linewidth = 0.5
  ) +
  scale_y_continuous(
    limits = sdd.limits,
    breaks = seq(
      sdd.limits[1],
      sdd.limits[2],
      by = 10
    )
  ) +
  labs(
    x = 'Maximum canopy height (m)',
    y = 'Predicted snow disappearance date (day of year)'
  ) +
  theme_classic(
    base_family = 'Times New Roman',
    base_size = 10
  ) +
  theme(
    axis.text = element_text(color = 'black')
  )

p.ht.sdd

ggsave(
  'figures/sdd_ht_marginaleffectplot.png',
  plot = p.ht.sdd,
  width = 140,
  height = 100,
  units = 'mm',
  dpi = 300,
  bg = 'white',
  device = ragg::agg_png
)
# ------------------------ Gap x elevation x SWE predictions by burned status ------------------------
# ----- make predictions -----
# --- supported gap ranges within elevation x SWE x burned ---
# global SWE tercile breaks

# divide observed SWE into thirds
swe.breaks <- quantile(
  df.500$swe_peak,
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE
)

df.pred.bands <- df.500 %>%
  mutate(
    elev_band = cut(
      elevation,
      breaks = c(-Inf, 1750, 2500, Inf),
      labels = c(
        '< 1750 m',
        '1750–2500 m',
        '> 2500 m'
      ),
      right = FALSE
    ),
    
    swe_level = cut(
      swe_peak,
      breaks = swe.breaks,
      labels = c(
        'Low SWE',
        'Mid SWE',
        'High SWE'
      ),
      include.lowest = TRUE
    )
  )

# --- representative elevation values ---

elev.values <- df.pred.bands %>%
  group_by(elev_band) %>%
  summarise(
    elevation = median(
      elevation,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )


# --- representative SWE values ---

# median SWE within each third
swe.values <- df.pred.bands %>%
  group_by(swe_level) %>%
  summarise(
    swe_peak = median(
      swe_peak,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )


# --- supported gap ranges within elevation x SWE conditions ---

gap.ranges <- df.pred.bands %>%
  group_by(
    elev_band,
    swe_level
  ) %>%
  summarise(
    gap.low = quantile(
      gap_percent,
      0.01,
      na.rm = TRUE
    ),
    gap.high = quantile(
      gap_percent,
      0.99,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )


gap.ranges.burn <- df.pred.bands %>%
  group_by(
    elev_band,
    swe_level,
    burned
  ) %>%
  summarise(
    gap.low = quantile(
      gap_percent,
      0.01,
      na.rm = TRUE
    ),
    gap.high = quantile(
      gap_percent,
      0.99,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )

# --- common burned/unburned overlap ---

gap.ranges.common <- gap.ranges.burn %>%
  group_by(
    elev_band,
    swe_level
  ) %>%
  summarise(
    gap.low = max(gap.low),
    gap.high = min(gap.high),
    .groups = 'drop'
  )

# --- combine representative elevation and SWE values ---

pred.values.burn <- crossing(
  elev.values,
  swe.values
) %>%
  left_join(
    gap.ranges.common,
    by = c(
      'elev_band',
      'swe_level'
    )
  )

set.seed(61)

n.sim <- 500

beta.sim.burn <- MASS::mvrnorm(
  n = n.sim,
  mu = coef(model.sdd.burned),
  Sigma = vcov(model.sdd.burned)
)

burn.levels <- levels(df.500$burned)

# gap.elev.swe.burn.pred <- map_dfr(
#   seq_len(nrow(pred.values.burn)),
#   function(i) {
# 
#     elev.value <- pred.values.burn$elevation[i]
#     band.name <- pred.values.burn$elev_band[i]
# 
#     swe.value <- pred.values.burn$swe_peak[i]
#     swe.name <- pred.values.burn$swe_level[i]
# 
#     gap.seq <- seq(
#       pred.values.burn$gap.low[i],
#       pred.values.burn$gap.high[i],
#       length.out = 100
#     )
# 
#     map_dfr(
#       burn.levels,
#       function(burn.value) {
# 
#         map_dfr(
#           gap.seq,
#           function(gap.value) {
# 
#             newdata <- df.pred %>%
#               mutate(
#                 gap_percent = gap.value,
#                 elevation = elev.value,
#                 swe_peak = swe.value,
#                 burned = factor(
#                   burn.value,
#                   levels = levels(df.500$burned)
#                 )
#               )
# 
#             # linear predictor matrix
#             Xp <- predict(
#               model.sdd.burned,
#               newdata = newdata,
#               type = 'lpmatrix'
#             )
#             
#             # average across prediction sample
#             Xp.mean <- colMeans(
#               Xp,
#               na.rm = TRUE
#             )
#             
#             # central marginal prediction
#             fit <- drop(
#               Xp.mean %*% coef(model.sdd.burned)
#             )
#             
#             # marginal predictions from simulated coefficient sets
#             sim.sdd <- drop(
#               Xp.mean %*% t(beta.sim.burn)
#             )
# 
#             tibble(
#               elev_band = band.name,
#               elevation = elev.value,
#               swe_level = swe.name,
#               swe_peak = swe.value,
#               burned = burn.value,
#               gap_percent = gap.value,
#               sdd = fit,
#               lower = quantile(
#                 sim.sdd,
#                 0.025,
#                 na.rm = TRUE
#               ),
#               upper = quantile(
#                 sim.sdd,
#                 0.975,
#                 na.rm = TRUE
#               )
#             )
#           }
#         )
#       }
#     )
#   }
# )
# 
# saveRDS(gap.elev.swe.burn.pred, 'data/processed/processed/rds/gap_elev_swe_burn_predictions.rds')

gap.elev.swe.burn.pred <- readRDS('data/processed/processed/rds/gap_elev_swe_burn_predictions.rds')

# ----- summary stats -----
# ----- fire-specific burned effects -----

b <- coef(model.sdd.burned)
V <- vcov(model.sdd.burned)


# --- gap effect summaries from burned-status model ---

gap.sdd.burn.summary <- gap.elev.swe.burn.pred %>%
  group_by(
    elev_band,
    swe_level,
    burned,
    elevation,
    swe_peak
  ) %>%
  arrange(
    gap_percent,
    .by_group = TRUE
  ) %>%
  summarise(
    gap_low = first(gap_percent),
    gap_high = last(gap_percent),
    
    sdd_low_gap = first(sdd),
    sdd_high_gap = last(sdd),
    
    delta_sdd = sdd_high_gap - sdd_low_gap,
    
    min_sdd = min(sdd),
    gap_at_min_sdd = gap_percent[which.min(sdd)],
    
    max_sdd = max(sdd),
    gap_at_max_sdd = gap_percent[which.max(sdd)],
    
    sdd_range = max_sdd - min_sdd,
    
    .groups = 'drop'
  ) %>%
  mutate(
    across(
      c(
        elevation,
        swe_peak,
        gap_low,
        gap_high,
        sdd_low_gap,
        sdd_high_gap,
        delta_sdd,
        min_sdd,
        gap_at_min_sdd,
        max_sdd,
        gap_at_max_sdd,
        sdd_range
      ),
      ~ round(.x, 1)
    )
  )

print(
  gap.sdd.burn.summary,
  n = Inf,
  width = Inf
)


# --- function for linear combinations of model coefficients ---

get_contrast <- function(weights) {
  
  L <- rep(0, length(b))
  names(L) <- names(b)
  
  L[names(weights)] <- weights
  
  estimate <- sum(L * b)
  
  se <- sqrt(
    as.numeric(
      t(L) %*% V %*% L
    )
  )
  
  tibble(
    estimate = estimate,
    SE = se,
    lower = estimate - 1.96 * se,
    upper = estimate + 1.96 * se
  )
}


# --- fire-specific burned vs unburned differences ---

burn.effect.fire <- bind_rows(
  
  Caldor = get_contrast(
    c(
      'burnedburned' = 1
    )
  ),
  
  Castle = get_contrast(
    c(
      'burnedburned' = 1,
      'fireCastle:burnedburned' = 1
    )
  ),
  
  Creek = get_contrast(
    c(
      'burnedburned' = 1,
      'fireCreek:burnedburned' = 1
    )
  ),
  
  .id = 'fire'
) %>%
  mutate(
    across(
      c(
        estimate,
        SE,
        lower,
        upper
      ),
      ~ round(.x, 2)
    )
  )

burn.effect.fire

# ----- plot -----
burn.cols <- c(
  'unburned' = '#00868B',
  'burned' = '#EE2C2C'
)

make_swe_burn_plot <- function(data, swe.name) {
  
  data %>%
    filter(swe_level == swe.name) %>%
    ggplot(
      aes(
        x = gap_percent,
        y = sdd,
        color = burned,
        fill = burned
      )
    ) +
    geom_ribbon(
      aes(
        ymin = lower,
        ymax = upper
      ),
      alpha = 0.12,
      color = NA
    ) +
    geom_line(
      linewidth = .5
    ) +
    facet_wrap(
      ~ elev_band,
      nrow = 1
    ) +
    scale_color_manual(
      values = burn.cols,
      name = NULL
    ) +
    scale_fill_manual(
      values = burn.cols,
      guide = 'none'
    ) +
    labs(
      x = 'Canopy gap (%)',
      y = 'Predicted snow disappearance date (day of year)',
      title = swe.name
    ) +
    scale_x_continuous(
      limits = c(0, 100),
      breaks = seq(20, 100, by = 20)
    ) +
    theme_classic(
      base_family = 'Times New Roman',
      base_size = 10
    ) +
    theme(
      plot.title = element_text(
        size = 12,
        face = 'bold',
        hjust = 0.5
      ),
      strip.background = element_blank(),
      strip.text = element_text(
        size = 10,
        face = 'bold'
      ),
      axis.title = element_text(size = 12),
      axis.text = element_text(
        size = 10,
        color = 'black'
      ),
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 10)
    )
}

# --- create individual plots ---
p.low.burn <- make_swe_burn_plot(
  gap.elev.swe.burn.pred,
  'Low SWE'
) +
  labs(x = NULL, y = NULL) +
  coord_cartesian(ylim = c(165, 225))

p.mid.burn <- make_swe_burn_plot(
  gap.elev.swe.burn.pred,
  'Mid SWE'
) +
  labs(x = NULL, y = NULL) +
  coord_cartesian(ylim = c(185, 235))

p.high.burn <- make_swe_burn_plot(
  gap.elev.swe.burn.pred,
  'High SWE'
) +
  labs(y = NULL) +
  coord_cartesian(ylim = c(195, 260))
# --- shared y-axis title ---

y.title <- wrap_elements(
  full = textGrob(
    'Predicted snow disappearance date (day of year)',
    rot = 90,
    gp = gpar(
      fontsize = 12,
      fontfamily = 'Times New Roman'
    )
  )
)

# --- combine ---
p.plots <- (
  p.low.burn /
    p.mid.burn /
    p.high.burn
) +
  plot_layout(
    guides = 'collect'
  ) &
  theme(
    legend.position = 'none'
  )

# add shared y-axis title
p.burn.combined <- (
  y.title | p.plots
) +
  plot_layout(
    widths = c(0.07, 1)
  )

p.burn.combined
# --- save ---

ggsave(
  'figures/sdd_gap_swe_elevation_burn.png',
  plot = p.burn.combined,
  width = 180,
  height = 180,
  units = 'mm',
  dpi = 300,
  bg = 'white',
  device = ragg::agg_png
)




