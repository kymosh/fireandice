packages <- c('mgcv', 'ggplot2', 'pdp', 'tidyr', 'dplyr', 'purrr')
install.packages(setdiff(packages, rownames(installed.packages())))
lapply(packages, library, character.only = T)

# ==============================================================================
# Initialize Dataframe
# ==============================================================================
# ----- setup -----
# get dataframe
set.seed(61)
dir <- 'data/processed/processed/rds/' 

df.50.raw <- readRDS(file.path(dir, 'df_50m_raw.rds'))

fire.levels <- c('Caldor', 'Creek', 'Castle')

# years common to all fires
common.years <- df.50.raw %>%
  filter(fire != 'dixie') %>%
  distinct(fire, wy) %>%
  count(wy) %>%
  filter(n == 3) %>%   # 3 remaining fires
  pull(wy)

# remove dixie fire and non-common years
df.50 <- df.50.raw %>%
  filter(
    fire != 'dixie',
    wy %in% common.years) %>%
  mutate(
    fire = recode(
      fire,
      'caldor' = 'Caldor',
      'creek' = 'Creek'
    ),
    fire = factor(
      fire,
      levels = fire.levels
    ),
    fire_burned = interaction(
      fire,
      burned,
      sep = '_'
    )
  ) %>%
  droplevels()


# make balanced prediction sample
df.pred <- df.50 %>%
  group_by(fire, wy, burned) %>%
  slice_sample(n = 1000) %>%
  mutate(
    fire = factor(
      fire,
      levels = fire.levels)) %>%
  ungroup()

# df.50.balanced <- readRDS(file.path(dir, 'df_50m_raw_balanced.rds')) 

# str(df.50.raw)

# df.50.raw.test <- df.50.raw %>%
#   group_by(fire) %>%
#   slice_sample(n = 10000) %>%
#   ungroup()

# df.50.balanced.test <- df.50.balanced %>%
#   group_by(fire) %>%
#   slice_sample(n = 10000) %>%
#   ungroup()


burn.cols <- c(
  'unburned' = '#00868B',
  'burned' = '#EE2C2C'
)

fire.colors <- c(
  'Caldor' = '#3b435c',
  'Castle' = '#ffa600',
  'Creek' = '#c55488'
)


elev.colors <- c(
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



# ----- functions -----
cv_bam_swe <- function(formula, data, k_folds = 5) {
  
  cv.results <- data.frame()
  cv.fire.results <- data.frame()
  
  for (fold in 1:k_folds) {
    
    train <- data %>%
      filter(fold_id != fold)
    
    test <- data %>%
      filter(fold_id == fold)
    
    model <- bam(
      formula,
      data = train,
      method = 'fREML',
      discrete = TRUE
    )
    
    # prediction on sqrt(SWE) scale
    pred.sqrt <- predict(
      model,
      newdata = test,
      type = 'response'
    )
    
    # back-transform to SWE
    pred <- pred.sqrt^2
    
    # observed SWE on original scale
    obs <- test$swe_peak
    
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
      summarise(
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
    ) }
  
  cv.summary <- cv.results %>%
    summarise(
      RMSE_mean = mean(RMSE),
      RMSE_sd = sd(RMSE),
      MAE_mean = mean(MAE),
      MAE_sd = sd(MAE),
      R2_mean = mean(R2),
      R2_sd = sd(R2)
    )
  
  list(
    fold.results = cv.results,
    fire.results = cv.fire.results,
    summary = cv.summary
  )
}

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
# ----- models -----

model.swe <- bam(sqrt(swe_peak) ~ wy * fire
                 + s(elevation, by = wy, k = 20)
                 + s(rad_dtm_accum, k = 10) + s(slope, k = 10) + s(aspect_sin, k = 10) + s(tpi150, k = 10) + s(tpi2010, k = 10)
                 + s(ht_zmax, by = fire, k = 10) + s(gap_percent, by = fire, k = 10) + s(ht_zpcum2, k = 10),
                 data = df.50,
                 method = 'fREML',
                 discrete = TRUE)



# + burned status
model.swe.burned <- bam(sqrt(swe_peak) ~ wy * fire + burned * fire
                 + s(elevation, by = wy, k = 20)
                 + s(rad_dtm_accum, k = 10) + s(slope, k = 10) + s(aspect_sin, k = 10) + s(tpi150, k = 10) + s(tpi2010, k = 10) 
                 + s(ht_zmax, by = fire_burned, k = 10) + s(gap_percent, by = fire_burned, k = 10) + s(ht_zpcum2, by = burned, k = 10),
                 data = df.50,
                 method = 'fREML',
                 discrete = TRUE)


# ==============================================================================
# Model Evaluation/
# ==============================================================================
# ----- Cross-fold Validation -----
# -- simple model ---
cv.swe <- cv_bam_swe(formula = formula(model.swe),
                 data = df.50,
                 k_folds = 5)

# fire-specific summary
cv.swe.summary.byfire <- cv.swe$fire.results %>%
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
cv.swe.summary.overall <- cv.swe$fold.results %>%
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
cv.swe.summary <- bind_rows(
  cv.swe.summary.overall,
  cv.swe.summary.byfire %>%
    mutate(fire = as.character(fire))
)

cv.swe.summary.display <- cv.swe.summary %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

cv.swe.summary.display



# -- burned model ---
cv.swe.burned <- cv_bam_swe(formula = formula(model.swe.burned),
                     data = df.50,
                     k_folds = 5)

# fire-specific summary
cv.swe.burned.summary.byfire <- cv.swe.burned$fire.results %>%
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
cv.swe.burned.summary.overall <- cv.swe.burned$fold.results %>%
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
cv.swe.burned.summary <- bind_rows(
  cv.swe.burned.summary.overall,
  cv.swe.burned.summary.byfire %>%
    mutate(fire = as.character(fire))
)

cv.swe.burned.summary

cv.swe.burned.summary.display <- cv.swe.burned.summary %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 2)
    )
  )

cv.swe.burned.summary.display



# explore
# --- CV with mean not max ht ---
model.swe.test <- bam(sqrt(swe_peak) ~ wy * fire
                 + s(elevation, by = wy, k = 20)
                 + s(rad_dtm_accum, k = 10) + s(slope, k = 10) + s(aspect_sin, k = 10) + s(tpi150, k = 10) + s(tpi2010, k = 10) 
                 + s(ht_zmax, by = fire, k = 10) + s(gap_percent, by = fire, k = 10),
                 data = df.50,
                 method = 'fREML',
                 discrete = TRUE)

cv.swe.test <- cv_bam_swe(
  formula(model.swe.test),
  df.50
)

cv.test.comparison <- bind_rows(
  'With zmax' = cv.swe$summary,
  'With zmax' = cv.swe.test$summary,
  .id = 'model'
)

cv.test.comparison

# --- CV burned ---
cv.swe.noskew <- cv_bam_swe(
  formula(model.swe.noskew),
  df.50
)

cv.skew.comparison <- bind_rows(
  'With skew' = cv.swe$summary,
  'Without skew' = cv.swe.noskew$summary,
  .id = 'model'
)

cv.skew.comparison

# ==============================================================================
# Generate Predictions - Fire-specific
# ==============================================================================
# ----------------------------------- ** MARGINAL EFFECT PLOTS ** ------------------------------------
# ----- simulate coefficients for CI interval -----
#  simulate 500 plausible sets of model coefficients based on the fitted coefficients and their uncertainty; used to calculate 95% confidence intervals
set.seed(61)
n.sim <- 500

beta.sim <- MASS::mvrnorm(
  n = n.sim,
  mu = coef(model.swe),
  Sigma = vcov(model.swe)
)
# --------------- gap percent ----------------
# --- predict ---
gap.pred <- map_dfr(levels(df.pred$fire), function(fire.name) {
  
  # prediction sample for fire
  df.fire <- df.pred %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # create 100 gap values spanning the fire-specific 1st–99th percentile range from the full dataset
  gap.seq <- seq(
    quantile(
      df.50$gap_percent[df.50$fire == fire.name],
      0.01,
      na.rm = TRUE
    ),
    quantile(
      df.50$gap_percent[df.50$fire == fire.name],
      0.99,
      na.rm = TRUE
    ),
    length.out = 100
  )
  
  map_dfr(gap.seq, function(gap.value) {
    
    # set gap percent to the focal value for all observations while keeping all other predictors at their observed values
    newdata <- df.fire %>%
      mutate(gap_percent = gap.value)
    
    # predict sqrt(SWE), back-transform each prediction, and average across observations to get marginal predicted SWE
    pred <- predict(
      model.swe,
      newdata = newdata,
      type = 'response'
    )
    
    fit <- mean(pred^2)
    
    # create linear predictor matrix so predictions can be recalculated using each of the 500 simulated coefficient sets
    Xp <- predict(
      model.swe,
      newdata = newdata,
      type = 'lpmatrix'
    )
    
    # predict sqrt(SWE) for each observation using each of the 500 plausible coefficient sets
    sim.sqrt.swe <- Xp %*% t(beta.sim)
    
    # back-transform each observation, then average within simulation
    sim.swe <- colMeans(sim.sqrt.swe^2)
    
    # save central marginal prediction and 95% confidence interval from simulated coefficient uncertainty
    tibble(
      fire = fire.name,
      gap_percent = gap.value,
      swe_peak = fit,
      lower = quantile(sim.swe, 0.025),
      upper = quantile(sim.swe, 0.975)
    )
  })
})

# --- observed density for gap percent ---

gap.density.0 <- df.50 %>%
  filter(
    !is.na(gap_percent),
    !is.na(fire)
  ) %>%
  mutate(
    gap_bin = cut(
      gap_percent,
      breaks = seq(0, 100, by = 5),
      include.lowest = TRUE
    )
  ) %>%
  group_by(
    fire,
    gap_bin
  ) %>%
  summarise(
    gap_percent = mean(gap_percent, na.rm = TRUE),
    n = n(),
    .groups = 'drop'
  )

gap.density <- gap.density.0 %>%
  group_by(fire) %>%
  mutate(
    swe_peak = approx(
      x = gap.pred$gap_percent[
        gap.pred$fire == first(fire)
      ],
      y = gap.pred$swe_peak[
        gap.pred$fire == first(fire)
      ],
      xout = gap_percent,
      rule = 1
    )$y
  ) %>%
  ungroup() %>%
  filter(!is.na(swe_peak)
      #   ,fire != 'Castle')
  )



# ----- plot -----


p.gap.opt <- ggplot(
  gap.pred, # gap.pred.plot if filtering out castle
  aes(
    x = gap_percent,
    y = swe_peak,
    color = fire,
    fill = fire
  )
   ) +
  
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    alpha = 0.3,
    color = NA
  ) +
  
  geom_line(
    linewidth = 1
  ) +
  
  geom_point(
    data = gap.density,
    aes(
      x = gap_percent,
      y = swe_peak,
      size = n,
      color = fire
    ),
    inherit.aes = FALSE,
    alpha = 0.7
  ) +
  
  labs(
    x = 'Canopy gap (%)',
    y = 'Predicted peak SWE (m)'
  ) +
  
  facet_wrap(
    ~ fire,
    nrow = 1,
    drop = FALSE
  ) +
  
  scale_color_manual(values = fire.colors) +
  scale_fill_manual(values = fire.colors) +
  
  scale_size_continuous(
    name = 'Observations',
    limits = c(0, 250000),
    breaks = c(
      50000,
      100000,
      150000,
      250000
    ),
    labels = scales::comma,
    range = c(1.5, 5)

  ) +
  
  guides(
    color = 'none',
    fill = 'none',
    size = 'none'
  ) +
  
  theme_classic() +

  theme(
    legend.position = 'none'
  )
  

p.gap.opt

# ----- summary results -----
gap.summary <- gap.pred %>%
  group_by(fire) %>%
  filter(fire != 'Castle') %>%
  summarise(
    gap_min = min(gap_percent),
    gap_max = max(gap_percent),
    
    swe_at_gap_min = swe_peak[which.min(gap_percent)],
    swe_at_gap_max = swe_peak[which.max(gap_percent)],
    
    max_swe = max(swe_peak),
    gap_at_max = gap_percent[which.max(swe_peak)],
    
    increase_to_max = max_swe - swe_at_gap_min,
    
    increase_to_max_pct =
      (max_swe - swe_at_gap_min) /
      swe_at_gap_min * 100,
    
    change_full_range =
      swe_at_gap_max - swe_at_gap_min,
    
    lower_at_max = lower[which.max(swe_peak)],
    upper_at_max = upper[which.max(swe_peak)],
    
    threshold_95 = 0.95 * max_swe,
    
    gap_95_low = min(
      gap_percent[swe_peak >= threshold_95]
    ),
    
    gap_95_high = max(
      gap_percent[swe_peak >= threshold_95]
    ),
    
    .groups = 'drop'
  )

print(gap.summary, width = Inf)
# ---------------- maximum canopy height ---------------

ht.pred <- map_dfr(levels(df.pred$fire), function(fire.name) {
  
  # prediction sample for fire
  df.fire <- df.pred %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # fire-specific prediction range
  ht.seq <- seq(
    quantile(
      df.50$ht_zmax[df.50$fire == fire.name],
      0.01,
      na.rm = TRUE
    ),
    quantile(
      df.50$ht_zmax[df.50$fire == fire.name],
      0.99,
      na.rm = TRUE
    ),
    length.out = 100
  )
  
  map_dfr(ht.seq, function(ht.value) {
    
    newdata <- df.fire %>%
      mutate(ht_zmax = ht.value)
    
    # central prediction
    pred <- predict(
      model.swe,
      newdata = newdata,
      type = 'response'
    )
    
    fit <- mean(pred^2)
    
    # linear predictor matrix for uncertainty
    Xp <- predict(
      model.swe,
      newdata = newdata,
      type = 'lpmatrix'
    )
    
    # predictions for simulated coefficients
    sim.sqrt.swe <- Xp %*% t(beta.sim)
    
    # back-transform each observation, then average
    sim.swe <- colMeans(sim.sqrt.swe^2)
    
    tibble(
      fire = fire.name,
      ht_zmax = ht.value,
      swe_peak = fit,
      lower = quantile(sim.swe, 0.025),
      upper = quantile(sim.swe, 0.975)
    )
  })
})

ht.density <- df.50 %>%
  filter(
    !is.na(ht_zmax),
    !is.na(fire)
  ) %>%
  mutate(
    ht_bin = cut(
      ht_zmax,
      breaks = seq(0, 100, by = 3),
      include.lowest = TRUE
    )
  ) %>%
  group_by(
    fire,
    ht_bin
  ) %>%
  summarise(
    ht_zmax = mean(ht_zmax, na.rm = TRUE),
    n = n(),
    .groups = 'drop'
  ) %>%
  group_by(fire) %>%
  mutate(
    swe_peak = approx(
      x = ht.pred$ht_zmax[
        ht.pred$fire == first(fire)
      ],
      y = ht.pred$swe_peak[
        ht.pred$fire == first(fire)
      ],
      xout = ht_zmax,
      rule = 1
    )$y
  ) %>%
  ungroup() %>%
  filter(!is.na(swe_peak))


# --- identify thresholds/optima ---

ht.optimum <- ht.pred %>%
  group_by(fire) %>%
  summarise(
    max.swe = max(swe_peak),
    
    ht.at.max = ht_zmax[which.max(swe_peak)],
    
    threshold.95 = 0.95 * max.swe,
    
    ht.95.low = min(
      ht_zmax[swe_peak >= threshold.95]
    ),
    
    ht.95.high = max(
      ht_zmax[swe_peak >= threshold.95]
    )
  )


# --- reorder ---
ht.pred <- ht.pred %>%
  mutate(
    fire = factor(fire, levels = fire.levels)
  )
ht.optimum <- ht.optimum %>%
  mutate(
    fire = factor(fire, levels = fire.levels)
  )
 


# ----- plot -----
p.ht.opt <- ggplot(
  ht.pred,
  aes(
    x = ht_zmax,
    y = swe_peak,
    color = fire,
    fill = fire
  )
) +
  
  # 95% CI
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    alpha = 0.3,
    color = NA
  ) +
  
  # marginal prediction
  geom_line(linewidth = 1) +
  
  geom_point(
    data = ht.density,
    aes(
      x = ht_zmax,
      y = swe_peak,
      size = n,
      color = fire
    ),
    inherit.aes = FALSE,
    alpha = 0.7
  ) +
  
  facet_wrap(
    ~ fire,
    nrow = 1
  ) +
  
  scale_color_manual(values = fire.colors) +
  scale_fill_manual(values = fire.colors) +
  
  
  # used this for zmax
  scale_size_continuous(
    range = c(1.5, 5)
  ) +
  
  scale_x_continuous(
    limits = c(0, 65),
    breaks = seq(0, 60, by = 20)) +
  
  scale_y_continuous(
    limits = c(0.38, 0.82),
    breaks = seq(0.4, 0.8, 0.1)
  ) +

  theme_classic() +
  
  labs(
    x = 'Maximum canopy height (m)',
    y = 'Predicted peak SWE (m)',
    size = 'Observations'
  ) +
  
  guides(
    color = 'none',
    fill = 'none',
    size = 'none'
  ) 



p.ht.opt


# ----- summary results -----
ht.summary <- ht.pred %>%
  group_by(fire) %>%
  summarise(
    ht_min = min(ht_zmax),
    ht_max = max(ht_zmax),
    
    swe_at_ht_min = swe_peak[which.min(ht_zmax)],
    swe_at_ht_max = swe_peak[which.max(ht_zmax)],
    
    max_swe = max(swe_peak),
    ht_at_max = ht_zmax[which.max(swe_peak)],
    
    increase_to_max = max_swe - swe_at_ht_min,
    
    increase_to_max_pct =
      (max_swe - swe_at_ht_min) /
      swe_at_ht_min * 100,
    
    change_full_range =
      swe_at_ht_max - swe_at_ht_min,
    
    lower_at_max = lower[which.max(swe_peak)],
    upper_at_max = upper[which.max(swe_peak)],
    
    threshold_95 = 0.95 * max_swe,
    
    ht_95_low = min(
      ht_zmax[swe_peak >= threshold_95]
    ),
    
    ht_95_high = max(
      ht_zmax[swe_peak >= threshold_95]
    ),
    
    .groups = 'drop'
  )

print(ht.summary, width = Inf)

saveRDS(
  list(
    gap.pred = gap.pred,
    gap.density = gap.density,
    ht.pred = ht.pred,
    ht.density = ht.density
  ),
  'data/plot_data/swe_marginal_effects.rds'
)
# ------------------ combined plot -------------------
library(patchwork)

# ----- common theme -----

optimum.theme <- theme_classic(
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
      size = 12,
      face = 'bold'
    ),
    axis.title.x = element_text(size = 10),
    axis.title.y = element_text(size = 10),
    axis.text = element_text(
      size = 10,
      color = 'black'
    ),
    legend.position = 'none',
    plot.margin = margin(
      t = 5,
      r = 5,
      b = 5,
      l = 5
    )
  )

# ----- combine plots -----

canopy.optimum.fig <- (
  p.gap.opt /
    p.ht.opt
) &
  optimum.theme &
  scale_y_continuous(
    limits = c(0.38, 0.82),
    breaks = seq(0.4, 0.8, 0.1)
  )

canopy.optimum.fig

ggsave(
  'figures/swe_marginaleffectplots.png',
  plot = canopy.optimum.fig,
  width = 180,
  height = 120,
  units = 'mm',
  dpi = 300,
  bg = 'white'
)

# ----------------------------------- ** BURN EFFECTS ** --------------------------------------------------
# ----- set scale once -----
burn.obs.size.scale <- scale_size_continuous(
  name = 'Observations',
  limits = c(0, 150000),
  breaks = c(
    50000,
    100000,
    150000
  ),
  labels = scales::comma,
  range = c(1.5, 5)
)

# generate coefficient sims
set.seed(61)

beta.sim.burned <- MASS::mvrnorm(
  n = 500,
  mu = coef(model.swe.burned),
  Sigma = vcov(model.swe.burned)
)
# --------------- Gap percent ---------------
# --- supported gap range within each fire x burn class ---
gap.ranges.burn <- df.50 %>%
  group_by(fire, burned) %>%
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

# --- overlap between burned and unburned within each fire ---
gap.ranges.common <- gap.ranges.burn %>%
  group_by(fire) %>%
  summarise(
    gap.low = max(gap.low),
    gap.high = min(gap.high),
    .groups = 'drop'
  )

burn.levels <- levels(df.50$burned)

# --- predictions ---
gap.burn.pred <- map_dfr(
  levels(df.pred$fire),
  function(fire.name) {

    # prediction sample for this fire
    df.fire <- df.pred %>%
      filter(fire == fire.name) %>%
      droplevels()

    # shared supported gap range
    fire.range <- gap.ranges.common %>%
      filter(fire == fire.name)

    gap.seq <- seq(
      fire.range$gap.low,
      fire.range$gap.high,
      length.out = 100
    )

    map_dfr(
      burn.levels,
      function(burn.value) {

        map_dfr(
          gap.seq,
          function(gap.value) {

            newdata <- df.fire %>%
              mutate(
                gap_percent = gap.value,
                burned = factor(
                  burn.value,
                  levels = levels(df.50$burned)
                ),
                fire_burned = interaction(
                  fire,
                  burned,
                  sep = '_'
                ),
                fire_burned = factor(
                  fire_burned,
                  levels = levels(df.50$fire_burned)
                )
              )

            # central prediction
            pred <- predict(
              model.swe.burned,
              newdata = newdata,
              type = 'response'
            )

            fit <- mean(pred^2)

            # linear predictor matrix
            Xp <- predict(
              model.swe.burned,
              newdata = newdata,
              type = 'lpmatrix'
            )

            # predictions for simulated coefficients
            sim.sqrt.swe <- Xp %*% t(beta.sim.burned)

            # back-transform each observation, then average
            sim.swe <- colMeans(sim.sqrt.swe^2)

            tibble(
              fire = fire.name,
              burned = burn.value,
              gap_percent = gap.value,
              swe_peak = fit,
              lower = quantile(sim.swe, 0.025),
              upper = quantile(sim.swe, 0.975)

            )
          }
        )
      }
    )
  }
)

saveRDS(gap.burn.pred, 'data/processed/processed/rds/swe_gap_burn_marginalpredictions.rds')
# gap.burn.pred <- readRDS('data/processed/processed/rds/swe_gap_burn_marginalpredictions.rds')

# --- observed density by fire x burned x gap bin ---
gap.burn.density.0 <- df.50 %>%
  filter(
    !is.na(gap_percent),
    !is.na(burned),
    !is.na(fire)
  ) %>%
  mutate(
    gap_bin = cut(
      gap_percent,
      breaks = seq(0, 100, by = 5),
      include.lowest = TRUE
    )
  ) %>%
  group_by(
    fire,
    burned,
    gap_bin
  ) %>%
  summarise(
    gap_percent = mean(
      gap_percent,
      na.rm = TRUE
    ),
    n = n(),
    .groups = 'drop'
  )

gap.burn.density <- gap.burn.density.0 %>%
  group_by(fire, burned) %>%
  mutate(
    swe_peak = approx(
      x = gap.burn.pred$gap_percent[
        gap.burn.pred$fire == first(fire) &
          gap.burn.pred$burned == first(burned)
      ],
      y = gap.burn.pred$swe_peak[
        gap.burn.pred$fire == first(fire) &
          gap.burn.pred$burned == first(burned)
      ],
      xout = gap_percent,
      rule = 1
    )$y
  ) %>%
  ungroup() %>%
  filter(!is.na(swe_peak))


gap.burn.density.plot <- gap.burn.density %>%
  mutate(
    fire = factor(
      fire,
      levels = fire.levels))

# ----- plot -----
p.gap.burn <- ggplot(
  gap.burn.pred.plot,
  aes(
    x = gap_percent,
    y = swe_peak,
    color = burned
  )
) +
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper,
      fill = burned
    ),
    alpha = 0.2,
    color = NA
  ) +
  geom_line(linewidth = 1) +
  
  geom_point(
    data = gap.burn.density.plot,
    aes(
      x = gap_percent,
      y = swe_peak,
      size = n,
      color = burned
    ),
    inherit.aes = FALSE,
    alpha = 0.75
  ) +
  
  facet_wrap(
    ~ fire,
    nrow = 1
  ) +
  
  scale_color_manual(values = burn.cols) +
  scale_fill_manual(values = burn.cols) +
  
  labs(
    x = 'Canopy gap (%)',
    y = 'Predicted peak SWE (m)',
    color = NULL,
    size = 'Observations'
  )  +
  burn.obs.size.scale  +
  
  guides(
    color = 'none',
    fill = 'none',
    size = 'none'
  ) +
  
  theme_classic() +
  
  theme(
    legend.position = 'none'
  )

p.gap.burn


# --------------- Zmax ---------------
# ----- supported height range within each fire x burn class -----
ht.ranges.burn <- df.50 %>%
  group_by(fire, burned) %>%
  summarise(
    ht.low = quantile(
      ht_zmax,
      0.01,
      na.rm = TRUE
    ),
    ht.high = quantile(
      ht_zmax,
      0.99,
      na.rm = TRUE
    ),
    .groups = 'drop'
  )

# ----- overlap between burned and unburned within each fire -----
ht.ranges.common <- ht.ranges.burn %>%
  group_by(fire) %>%
  summarise(
    ht.low = max(ht.low),
    ht.high = min(ht.high),
    .groups = 'drop'
  )

# ----- predictions -----
ht.burn.pred <- map_dfr(
  levels(df.pred$fire),
  function(fire.name) {

    # prediction sample for this fire
    df.fire <- df.pred %>%
      filter(fire == fire.name) %>%
      droplevels()

    # shared supported height range
    fire.range <- ht.ranges.common %>%
      filter(fire == fire.name)

    ht.seq <- seq(
      fire.range$ht.low,
      fire.range$ht.high,
      length.out = 100
    )

    map_dfr(
      burn.levels,
      function(burn.value) {

        map_dfr(
          ht.seq,
          function(ht.value) {

            newdata <- df.fire %>%
              mutate(
                ht_zmax = ht.value,
                burned = factor(
                  burn.value,
                  levels = levels(df.50$burned)
                ),
                fire_burned = interaction(
                  fire,
                  burned,
                  sep = '_'
                ),
                fire_burned = factor(
                  fire_burned,
                  levels = levels(df.50$fire_burned)
                )
              )

            # central prediction
            pred <- predict(
              model.swe.burned,
              newdata = newdata,
              type = 'response'
            )

            fit <- mean(pred^2)

            # linear predictor matrix
            Xp <- predict(
              model.swe.burned,
              newdata = newdata,
              type = 'lpmatrix'
            )

            # predictions for simulated coefficients
            sim.sqrt.swe <- Xp %*% t(beta.sim.burned)

            # back-transform each observation, then average
            sim.swe <- colMeans(sim.sqrt.swe^2)

            tibble(
              fire = fire.name,
              burned = burn.value,
              ht_zmax = ht.value,
              swe_peak = fit,
              lower = quantile(sim.swe, 0.025),
              upper = quantile(sim.swe, 0.975)
            )
          }
        )
      }
    )
  }
)

saveRDS(ht.burn.pred, 'data/processed/processed/rds/swe_ht_burn_marginalpredictions.rds')
# ht.burn.pred <- readRDS('data/processed/processed/rds/swe_ht_burn_marginalpredictions.rds')

# restore correct order of fires
ht.burn.pred <- ht.burn.pred %>%
  mutate(
    fire = factor(
      fire,
      levels = fire.levels
    )
  )

# ----- observation-density dots -----
ht.burn.density.0 <- df.50 %>%
  filter(
    !is.na(ht_zmax),
    !is.na(burned),
    !is.na(fire)
  ) %>%
  mutate(
    ht_bin = cut(
      ht_zmax,
      breaks = seq(0, 100, by = 3),
      include.lowest = TRUE
    )
  ) %>%
  group_by(
    fire,
    burned,
    ht_bin
  ) %>%
  summarise(
    ht_zmax = mean(
      ht_zmax,
      na.rm = TRUE
    ),
    n = n(),
    .groups = 'drop'
  )

ht.burn.density <- ht.burn.density.0 %>%
  group_by(fire, burned) %>%
  mutate(
    swe_peak = approx(
      x = ht.burn.pred$ht_zmax[
        ht.burn.pred$fire == first(fire) &
          ht.burn.pred$burned == first(burned)
      ],
      y = ht.burn.pred$swe_peak[
        ht.burn.pred$fire == first(fire) &
          ht.burn.pred$burned == first(burned)
      ],
      xout = ht_zmax,
      rule = 1
    )$y
  ) %>%
  ungroup() %>%
  filter(!is.na(swe_peak)) %>%
  mutate(
    fire = factor(
      fire,
      levels = fire.levels
    )
  )

# ----- plot -----
p.ht.burn <- ggplot(
  ht.burn.pred,
  aes(
    x = ht_zmax,
    y = swe_peak,
    color = burned
  )
) +
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper,
      fill = burned
    ),
    alpha = 0.2,
    color = NA
  ) +
  geom_line(
    linewidth = 1
  ) +
  
  geom_point(
    data = ht.burn.density,
    aes(
      x = ht_zmax,
      y = swe_peak,
      size = n,
      color = burned
    ),
    inherit.aes = FALSE,
    alpha = 0.75
  ) +
  
  facet_wrap(
    ~ fire,
    nrow = 1
  ) +
  
  scale_color_manual(values = burn.cols) +
  scale_fill_manual(values = burn.cols) +
  
  labs(
    x = 'Maximum canopy height (m)',
    y = 'Predicted peak SWE (m)',
    color = NULL,
    size = 'Observations'
  )  +
  burn.obs.size.scale  +
  
  guides(
    color = 'none',
    fill = 'none',
    size = 'none'
  ) +
  
  theme_classic() +
  
  theme(
    legend.position = 'none'
  )


p.ht.burn
# -------------- Summary Stats ------------
# ----- summary results -----
summarize_burn_differences <- function(data, predictor) {
  
  data %>%
    select(fire, burned, all_of(predictor), swe_peak) %>%
    pivot_wider(
      names_from = burned,
      values_from = swe_peak
    ) %>%
    mutate(
      burn_difference_cm = (burned - unburned) * 100,
      burn_difference_pct =
        (burned - unburned) / unburned * 100
    ) %>%
    group_by(fire) %>%
    arrange(.data[[predictor]], .by_group = TRUE) %>%
    summarise(
      predictor_min = min(.data[[predictor]]),
      predictor_max = max(.data[[predictor]]),
      
      mean_difference_cm = mean(burn_difference_cm),
      min_difference_cm = min(burn_difference_cm),
      max_difference_cm = max(burn_difference_cm),
      
      mean_abs_difference_cm = mean(abs(burn_difference_cm)),
      
      difference_at_min_cm = first(burn_difference_cm),
      difference_at_max_cm = last(burn_difference_cm),
      
      mean_difference_pct = mean(burn_difference_pct),
      
      .groups = 'drop'
    )
}

gap.burn.summary <- summarize_burn_differences(
  gap.burn.pred,
  'gap_percent'
) %>%
  filter(fire != 'Castle')

ht.burn.summary <- summarize_burn_differences(
  ht.burn.pred,
  'ht_zmax'
)

print(gap.burn.summary, width = Inf)
print(ht.burn.summary, width = Inf)
# -------------- Combined Plot ----------------
library(patchwork)

# ----- common theme -----

optimum.theme <- theme_classic(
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
      size = 12,
      face = 'bold'
    ),
    axis.title.x = element_text(size = 10),
    axis.title.y = element_text(size = 10),
    axis.text = element_text(
      size = 10,
      color = 'black'
    ),
    legend.position = 'bottom',
    legend.direction = 'horizontal',
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    plot.margin = margin(
      t = 5,
      r = 5,
      b = 5,
      l = 5
    )
  )

# ----- combine plots -----

canopy.burn.fig <- (
  p.gap.burn /
    p.ht.burn
) +
  plot_layout(
    guides = 'collect'
  ) &
  optimum.theme &
  guides(
    size = 'none',
    fill = 'none',
    color = guide_legend(
      override.aes = list(size = 2)
    )
  ) &
  scale_y_continuous(
    limits = c(0.38, 0.82),
    breaks = seq(0.4, 0.8, 0.1)
  )

canopy.burn.fig

# ----- save -----

ggsave(
  'figures/swe_burn_marginaleffectplots.png',
  plot = canopy.burn.fig,
  width = 180,
  height = 120,
  units = 'mm',
  dpi = 300,
  bg = 'white',
  device = ragg::agg_png
)

# ==============================================================================
# Observed Plots
# ==============================================================================
# SWE vs Canopy Gap for each fire, by burned status
# needs refining- takes too long to plot
ggplot(
  df.50,
  aes(
    x = gap_percent,
    y = swe_peak,
    color = burned
  )
) +
  geom_point(
    alpha = 0.03
  ) +
  geom_smooth(
    method = 'gam',
    formula = y ~ s(x, k = 10),
    se = TRUE
  ) +
  facet_wrap(
    ~ fire,
    nrow = 1
  ) +
  scale_color_manual(
    values = burn.cols
  ) +
  labs(
    x = 'Canopy gap (%)',
    y = 'Peak SWE',
    color = 'Burn status'
  ) +
  theme_classic()



# ----- troubleshooting -----
ht.density %>%
  filter(fire == 'Creek') %>%
  select(ht_bin, ht_zmax, n, swe_peak)

df.50 %>%
  filter(
    fire == 'Creek',
    ht_zmax >= 30,
    ht_zmax <= 45
  ) %>%
  summarise(
    n = n(),
    min = min(ht_zmax),
    max = max(ht_zmax)
  )

ht.density %>%
  filter(fire == 'Creek') %>%
  arrange(ht_zmax) %>%
  print(n = Inf)


# Overall observed SWE distribution
summary(df.50$swe_peak)
sd(df.50$swe_peak, na.rm = TRUE)

# Relative RMSE
0.253 / mean(df.50$swe_peak, na.rm = TRUE)

cv.swe.summary %>%
  rename_with(~ paste0(.x, '_simple'), -fire) %>%
  left_join(
    cv.swe.burned.summary %>%
      rename_with(~ paste0(.x, '_burned'), -fire),
    by = 'fire'
  ) %>%
  mutate(
    RMSE_diff = RMSE_mean_burned - RMSE_mean_simple,
    MAE_diff = MAE_mean_burned - MAE_mean_simple,
    R2_diff = R2_mean_burned - R2_mean_simple
  ) %>%
  select(
    fire,
    RMSE_diff,
    MAE_diff,
    R2_diff
  )


# ------- test --------
# ---------------- maximum canopy height ---------------

set.seed(61)
n.sim <- 500

beta.sim <- MASS::mvrnorm(
  n = n.sim,
  mu = coef(model.swe),
  Sigma = vcov(model.swe)
)

ht.pred <- map_dfr(levels(df.pred$fire), function(fire.name) {
  
  # prediction sample for fire
  df.fire <- df.pred %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # fire-specific prediction range
  ht.seq <- seq(
    quantile(
      df.50$gap_dist_to_canopy_mean[df.50$fire == fire.name],
      0.01,
      na.rm = TRUE
    ),
    quantile(
      df.50$gap_dist_to_canopy_mean[df.50$fire == fire.name],
      0.99,
      na.rm = TRUE
    ),
    length.out = 100
  )
  
  map_dfr(ht.seq, function(ht.value) {
    
    newdata <- df.fire %>%
      mutate(gap_dist_to_canopy_mean = ht.value)
    
    # central prediction
    pred <- predict(
      model.swe,
      newdata = newdata,
      type = 'response'
    )
    
    fit <- mean(pred^2)
    
    # linear predictor matrix for uncertainty
    Xp <- predict(
      model.swe,
      newdata = newdata,
      type = 'lpmatrix'
    )
    
    # predictions for simulated coefficients
    sim.sqrt.swe <- Xp %*% t(beta.sim)
    
    # back-transform each observation, then average
    sim.swe <- colMeans(sim.sqrt.swe^2)
    
    tibble(
      fire = fire.name,
      gap_dist_to_canopy_mean = ht.value,
      swe_peak = fit,
      lower = quantile(sim.swe, 0.025),
      upper = quantile(sim.swe, 0.975)
    )
  })
})

ht.density <- df.50 %>%
  filter(
    !is.na(gap_dist_to_canopy_mean),
    !is.na(fire)
  ) %>%
  mutate(
    ht_bin = cut(
      gap_dist_to_canopy_mean,
      breaks = seq(0, 100, by = 1),
      include.lowest = TRUE
    )
  ) %>%
  group_by(
    fire,
    ht_bin
  ) %>%
  summarise(
    gap_dist_to_canopy_mean = mean(gap_dist_to_canopy_mean, na.rm = TRUE),
    n = n(),
    .groups = 'drop'
  ) %>%
  group_by(fire) %>%
  mutate(
    swe_peak = approx(
      x = ht.pred$gap_dist_to_canopy_mean[
        ht.pred$fire == first(fire)
      ],
      y = ht.pred$swe_peak[
        ht.pred$fire == first(fire)
      ],
      xout = gap_dist_to_canopy_mean,
      rule = 1
    )$y
  ) %>%
  ungroup() %>%
  filter(!is.na(swe_peak))


# --- identify thresholds/optima ---

ht.optimum <- ht.pred %>%
  group_by(fire) %>%
  summarise(
    max.swe = max(swe_peak),
    
    ht.at.max = gap_dist_to_canopy_mean[which.max(swe_peak)],
    
    threshold.95 = 0.95 * max.swe,
    
    ht.95.low = min(
      gap_dist_to_canopy_mean[swe_peak >= threshold.95]
    ),
    
    ht.95.high = max(
      gap_dist_to_canopy_mean[swe_peak >= threshold.95]
    )
  )


# --- reorder ---
ht.pred <- ht.pred %>%
  mutate(
    fire = factor(fire, levels = fire.levels)
  )
ht.optimum <- ht.optimum %>%
  mutate(
    fire = factor(fire, levels = fire.levels)
  )



# ----- plot -----
p.ht.opt <- ggplot(
  ht.pred,
  aes(
    x = gap_dist_to_canopy_mean,
    y = swe_peak,
    color = fire,
    fill = fire
  )
) +
  
  # 95% CI
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    alpha = 0.3,
    color = NA
  ) +
  
  # marginal prediction
  geom_line(linewidth = 1) +
  
  geom_point(
    data = ht.density,
    aes(
      x = gap_dist_to_canopy_mean,
      y = swe_peak,
      size = n,
      color = fire
    ),
    inherit.aes = FALSE,
    alpha = 0.7
  ) +
  
  facet_wrap(
    ~ fire,
    nrow = 1
  ) +
  
  scale_color_manual(values = fire.colors) +
  scale_fill_manual(values = fire.colors) +
  
  
  # used this for zmax
  scale_size_continuous(
    range = c(1.5, 5)
  ) +
  
  theme_classic() +
  
  labs(
    x = 'gap_dist_to_canopy_mean',
    y = 'Predicted peak SWE (m)',
    size = 'Observations'
  ) +
  
  guides(
    color = 'none',
    fill = 'none',
    size = 'none'
  ) 



p.ht.opt

ggplot(
  ht.pred,
  aes(
    x = gap_dist_to_canopy_mean,
    y = swe_peak,
    color = fire
  )
) +
  geom_line(linewidth = 1) +
  geom_point(
    data = ht.density,
    aes(size = n),
    alpha = 0.7
  ) +
  facet_wrap(~ fire, nrow = 1) +
  scale_color_manual(values = fire.colors) +
  theme_classic() +
  labs(
    x = 'Mean distance to canopy (m)',
    y = 'Predicted peak SWE (m)'
  ) +
  guides(
    color = 'none',
    size = 'none'
  )


# ---- plot smooths ----
# identify smooth indices for distance to canopy
dist.smooths <- which(
  sapply(
    model.swe$smooth,
    function(x) grepl(
      'gap_dist_to_canopy_mean',
      x$label
    )
  )
)

# plot the individual smooths
par(mfrow = c(1, 3))

for (i in dist.smooths) {
  plot(
    model.swe,
    select = i,
    shade = TRUE,
    rug = FALSE,
    seWithMean = FALSE
  )
}

par(mfrow = c(1, 1))

# check
model.swe$converged

model.swe$outer.info

model.swe$rank

length(coef(model.swe))

summary(model.swe)

set.seed(61)

gam.check(
  model.swe,
  k.sample = 10000,
  k.rep = 200
)


# check predictions
set.seed(61)

# sample observed forest conditions
df.test <- df.pred %>%
  filter(fire == 'Creek') %>%
  slice_sample(n = 5000)

# observed predictor combinations
pred.observed <- predict(
  model.swe,
  newdata = df.test,
  type = 'response',
  se.fit = TRUE,
  discrete = FALSE
)

# modified predictor combinations
df.modified <- df.test %>%
  mutate(gap_dist_to_canopy_mean = 15)

pred.modified <- predict(
  model.swe,
  newdata = df.modified,
  type = 'response',
  se.fit = TRUE,
  discrete = FALSE
)

# compare prediction uncertainty
summary(pred.observed$se.fit)
summary(pred.modified$se.fit)

# compare predicted SWE
summary(pred.observed$fit^2)
summary(pred.modified$fit^2)

uncertainty.compare <- bind_rows(
  tibble(
    scenario = 'Observed conditions',
    se = pred.observed$se.fit
  ),
  tibble(
    scenario = 'Modified conditions',
    se = pred.modified$se.fit
  )
)

ggplot(
  uncertainty.compare,
  aes(x = scenario, y = se, fill = scenario)
) +
  geom_boxplot() +
  scale_y_log10() +
  labs(
    x = NULL,
    y = 'Prediction standard error (sqrt SWE scale)'
  ) +
  theme_classic() +
  theme(legend.position = 'none')

# check model smooths
par(mfrow = c(1, 2))

for (mod in list(model.swe.2, model.swe.3)) {
  
  i <- which(
    sapply(
      mod$smooth,
      function(x) x$label == 's(gap_percent):fireCastle'
    )
  )
  
  plot(
    mod,
    select = i,
    shade = TRUE,
    rug = FALSE,
    seWithMean = FALSE,
    xlim = c(0, 100),
    ylim = c(-0.15, 0.15),
    xlab = 'Canopy gap (%)',
    ylab = 'Partial effect on sqrt(SWE)'
  )
}

par(mfrow = c(1, 1))
