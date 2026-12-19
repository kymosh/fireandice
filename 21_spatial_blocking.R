# ==============================================================================
# examining spatial autocorreltion to determine block size 
# ==============================================================================
packages <- c('sf', 'ggplot2', 'blockCV', 'tidyr', 'gstat', 'purrr')
install.packages(setdiff(packages, rownames(installed.packages())))
lapply(packages, library, character.only = T)

# ------------------- SWE ----------------------
# ----- initialize dataframe -----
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

# confirm 3 fires and 3 water years
df.50 %>%
  count(fire, wy)



# ----- calculation semivariograms -----
# Create random sample of 5000 observations per combination
set.seed(61)

df.50.vario <- df.50 %>%
  select(fire, wy, x, y, swe_peak) %>%
  filter(
    is.finite(x),
    is.finite(y),
    is.finite(swe_peak)
  ) %>%
  group_by(fire, wy) %>%
  slice_sample(n = 20000) %>%
  ungroup()

# verify
df.50.vario %>%
  count(fire, wy)

# start with just Caldor 2024 to test
caldor.2024.sf <- df.50.vario %>%
  filter(
    fire == 'Caldor',
    wy == '2024'
  ) %>%
  st_as_sf(
    coords = c('x', 'y'),
    crs = 32610
  )

sac.caldor.2024 <- cv_spatial_autocor(
  x = caldor.2024.sf,
  column = 'swe_peak',
  plot = TRUE
)

sac.caldor.2024$range

# check lag distance
bb <- st_bbox(caldor.2024.sf)

diagonal <- sqrt(
  (bb$xmax - bb$xmin)^2 +
    (bb$ymax - bb$ymin)^2
)

# maximum lag distance in km
diagonal * 0.35 / 1000




# ---------- calculate residual spatial autocorrelation ----------
model.swe <- bam(sqrt(swe_peak) ~ wy * fire
                 + s(elevation, by = wy, k = 20)
                 + s(rad_dtm_accum, k = 10) + s(slope, k = 10) + s(aspect_sin, k = 10) + s(tpi150, k = 10) + s(tpi2010, k = 10)
                 + s(ht_zmax, by = fire, k = 10) + s(gap_percent, by = fire, k = 10) + s(ht_zpcum6, k = 10),
                 data = df.50,
                 method = 'fREML',
                 discrete = TRUE)

# ----- automated for all 9 sets -----
# sample 20k observations per fire x water year
df.50.resid <- df.50 %>%
  group_by(fire, wy) %>%
  slice_sample(n = 20000) %>%
  ungroup()

# generate model predictions
df.50.resid$pred.sqrt <- predict(
  model.swe,
  newdata = df.50.resid,
  type = 'response'
)

# calculate residuals on model scale
df.50.resid <- df.50.resid %>%
  mutate(
    residual = sqrt(swe_peak) - pred.sqrt
  ) %>%
  filter(is.finite(residual))

# --- residual spatial autocorrelation ---

swe.sac <- df.50.resid %>%
  select(fire, wy, x, y, residual) %>%
  group_by(fire, wy) %>%
  nest() %>%
  ungroup() %>%
  mutate(
    
    # convert to sf using appropriate UTM zone
    sf.data = map2(data, fire, function(df, fire.name) {
      
      st_as_sf(
        df,
        coords = c('x', 'y'),
        crs = if (fire.name == 'Caldor') 32610 else 32611
      )
      
    }),
    
    # estimate autocorrelation range
    sac = map(sf.data, function(df) {
      
      cv_spatial_autocor(
        x = df,
        column = 'residual',
        plot = FALSE
      )
      
    }),
    
    # extract estimated range
    range_m = map_dbl(sac, 'range'),
    range_km = range_m / 1000
  )

# summarize estimated ranges
swe.sac %>%
  select(fire, wy, range_km) %>%
  arrange(fire, wy)

# --- empirical residual semivariograms ---
swe.resid.vario <- swe.sac %>%
  mutate(
    vario = map(sf.data, function(df) {
      
      gstat::variogram(
        residual ~ 1,
        data = df,
        cutoff = 35000,
        width = 1000
      ) %>%
        as.data.frame()
      
    })
  ) %>%
  select(fire, wy, vario) %>%
  unnest(vario)

# plot all 9 semivariograms
ggplot(swe.resid.vario,
       aes(x = dist / 1000, y = gamma)) +
  geom_line() +
  geom_point(size = 1.5) +
  geom_vline(
    xintercept = 8,
    linetype = 'dashed',
    color = 'red'
  ) +
  facet_grid(
    fire ~ wy,
    scales = 'free_y'
  ) +
  labs(
    x = 'Distance (km)',
    y = 'Semivariance',
    title = 'SWE model residual semivariograms'
  ) +
  theme_bw() +
  theme(
    text = element_text(
      family = 'Times New Roman',
      size = 12
    )
  )


# ==============================================================================
# Spatial Blocking for cross validation
# ==============================================================================
# ---------------- 16k blocks -------------------
# ----- spatial blocking -----

# change this depending on what block size
block.m <- 16000

# ----- this goes unchanged -----
res <- 50
df <- df.50

fire.levels <- c('Caldor', 'Creek', 'Castle')

epsg.fire <- c(
  Caldor = 32610,
  Creek = 32611,
  Castle = 32611
)

# create dataframe of distinct spatial cells
df.cells <- df %>%
  distinct(fire, cell_id, x, y)

# verify each cell corresponds to only one coordinate pair
stopifnot(
  !anyDuplicated(df.cells[c('fire', 'cell_id')])
)

# lists to store blocking results
sb.list <- list()
blocked.list <- list()

# --- create spatial blocks for each fire ---

for (fire.name in fire.levels) {
  
  # subset unique cells for fire
  cells.fire <- df.cells %>%
    filter(fire == fire.name)
  
  # convert to sf using fire-specific CRS
  dat.sf <- st_as_sf(
    cells.fire,
    coords = c('x', 'y'),
    crs = epsg.fire[[fire.name]],
    remove = FALSE
  )
  
  # create spatial folds
  sb <- cv_spatial(
    x = dat.sf,
    column = NULL,
    r = NULL,
    size = block.m,
    k = 5,
    selection = 'random',
    iteration = 100,
    biomod2 = FALSE,
    progress = TRUE,
    report = TRUE,
    seed = 61
  )
  
  # save spatial blocking object
  sb.list[[fire.name]] <- sb
  
  # assign fold IDs to distinct cells
  dat.blocked <- dat.sf %>%
    st_drop_geometry() %>%
    mutate(
      fold_id = sb$folds_ids
    ) %>%
    select(fire, cell_id, fold_id)
  
  # verify fold assignments
  stopifnot(
    nrow(dat.blocked) == nrow(cells.fire),
    !anyDuplicated(dat.blocked$cell_id),
    !anyNA(dat.blocked$fold_id),
    n_distinct(dat.blocked$fold_id) == 5
  )
  
  blocked.list[[fire.name]] <- dat.blocked
  
}

# examine
cv_plot(sb.list[['Caldor']])

cv_plot(sb.list[['Creek']])

cv_plot(sb.list[['Castle']])


# --- combine spatial fold assignments ---

dat.blocked <- bind_rows(blocked.list)

stopifnot(
  !anyDuplicated(dat.blocked[c('fire', 'cell_id')]),
  nrow(dat.blocked) == nrow(df.cells),
  !anyNA(dat.blocked$fold_id)
)

n.before <- nrow(df)

# replace original fold assignments
df.50.blocked <- df %>%
  select(-any_of('fold_id')) %>%
  left_join(
    dat.blocked,
    by = c('fire', 'cell_id')
  )

# verify join
stopifnot(
  nrow(df.50.blocked) == n.before,
  !anyNA(df.50.blocked$fold_id)
)

# verify repeated observations stay in the same fold
fold.check <- df.50.blocked %>%
  group_by(fire, cell_id) %>%
  summarize(
    n_folds = n_distinct(fold_id),
    .groups = 'drop'
  )

stopifnot(all(fold.check$n_folds == 1))

# --- examine distribution of obs across water years ---
print(n = Inf, df.50.blocked %>%
  count(fire, wy, fold_id) %>%
  group_by(fire, wy) %>%
  mutate(
    pct = round(100 * n / sum(n), 1)
  ) %>%
  ungroup())

# check elevational represtation
df.50.blocked %>%
  group_by(fire, wy, fold_id) %>%
  summarize(
    elev_min = min(elevation),
    elev_q05 = quantile(elevation, 0.05),
    elev_median = median(elevation),
    elev_q95 = quantile(elevation, 0.95),
    elev_max = max(elevation),
    .groups = 'drop'
  ) %>%
  print(n = Inf)

# check burn status representation
df.50.blocked %>%
  count(fire, wy, fold_id, burned) %>%
  group_by(fire, wy, fold_id) %>%
  mutate(
    pct = round(100 * n / sum(n), 1)
  ) %>%
  ungroup() %>%
  print(n = Inf)

# verify that only fold_id has changed
stopifnot(
  identical(
    df.50 %>% select(-fold_id),
    df.50.blocked %>% select(-fold_id)
  )
)

# ----- save updated spatially blocked dataframe -----

dir <- 'data/processed/processed/rds/'

saveRDS(
  df.50.blocked,
  file.path(dir, 'df_50m_16km_blocked.rds')
)

# J: drive
saveRDS(
  df.50.blocked,
  'J:/Fire_Snow/fireandice/data/processed/processed/rds/df_50m_16km_blocked.rds'
)

# G: drive backup
saveRDS(
  df.50.blocked,
  'G:/Fire_Snow_Dynamics_backup/data/processed/processed/rds/df_50m_16km_blocked.rds'
)


# ----- cross fold validation -----
# --- run model ---
model.swe <- bam(sqrt(swe_peak) ~ wy * fire
                 + s(elevation, by = wy, k = 20)
                 + s(rad_dtm_accum, k = 10) + s(slope, k = 10) + s(aspect_sin, k = 10) + s(tpi150, k = 10) + s(tpi2010, k = 10)
                 + s(ht_zmax, by = fire, k = 10) + s(gap_percent, by = fire, k = 10) + s(ht_zpcum6, k = 10),
                 data = df.50,
                 method = 'fREML',
                 discrete = TRUE)

# -- cv function ---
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

# ----- 16km -----
cv.swe.16km <- cv_bam_swe(
  formula = formula(model.swe),
  data = df.50.blocked,
  k_folds = 5
)

cv.swe.16km$summary
cv.swe.16km$fold.results
cv.swe.16km$fire.results %>%
  group_by(fire) %>%
  summarize(
    R2_mean = mean(R2),
    R2_sd = sd(R2),
    RMSE_mean = mean(RMSE),
    RMSE_sd = sd(RMSE),
    MAE_mean = mean(MAE),
    MAE_sd = sd(MAE),
    .groups = 'drop'
  )

saveRDS(
  cv.swe.16km,
  file.path(dir, 'cv_swe_stage2_16km.rds')
)

# ----- 20km -----
cv.swe.20km <- cv_bam_swe(
  formula = formula(model.swe),
  data = df.50.blocked,
  k_folds = 5
)

cv.swe.20km$summary
cv.swe.20km$fold.results
cv.swe.20km$fire.results %>%
  group_by(fire) %>%
  summarize(
    R2_mean = mean(R2),
    R2_sd = sd(R2),
    RMSE_mean = mean(RMSE),
    RMSE_sd = sd(RMSE),
    MAE_mean = mean(MAE),
    MAE_sd = sd(MAE),
    .groups = 'drop'
  )

saveRDS(
  cv.swe.20km,
  file.path(dir, 'cv_swe_stage2_20km.rds')
)

