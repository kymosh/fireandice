packages <- c('tidymodels', 'dplyr', 'tidyr', 'lme4', 'lmtest', 'ranger', 'tictoc', 'mgcv', 'ggplot2')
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
      'creek' = 'Creek'
    )
  ) %>%
  droplevels()

burn.cols <- c(
  'unburned' = 'turquoise4',
  'burned' = 'firebrick2'
)

model.colors <- c(
  'Fire Severity' = '#915984',
  'Canopy' = '#98ba3c',
  'Topography' = '#009ec4'
)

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

cv_bam <- function(formula, data, k_folds = 5) {
  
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

# ----- balanced dataset -----
df.500.balanced.0 <- readRDS(file.path(dir, 'df_500m_raw_balanced.rds')) 
df.500.balanced <- df.500.balanced.0 %>%
  filter(fire != 'dixie') %>%
  mutate(
    fire = factor(
      fire,
      levels = c('caldor', 'Castle', 'creek'),
      labels = c('Caldor', 'Castle', 'Creek') # capitalize
    )) %>%
  droplevels()





# ----- plot SDD distributions for all fires -----

for (f in unique(df.500.raw$fire)) {
  
  p <- df.500.raw %>%
    filter(fire == f) %>%
    ggplot(aes(x = sdd)) +
    geom_density(
      fill = 'steelblue',
      alpha = 0.4,
      na.rm = TRUE
    ) +
    facet_wrap(~wy, scales = 'free') +
    labs(
      title = tools::toTitleCase(f),
      x = 'Snow Disappearance Day (DOY)',
      y = 'Density'
    ) +
    theme_bw()
  
  print(p)
}

# ----- correlation matrix -----
all.vars <- c(
  'ht_zpcum6',
  'ht_zpcum9',
  'ht_zpcum1',
  'ht_zpcum2',
  'ht_zskew',
  'ht_zkurt',
  'ht_zmax',
  'gap_dist_to_canopy_mean',
  'gap_percent',
  'slope',
  'rad_dtm_accum',
  'rad_dtm_melt',
  'tpi150',
  'tpi510',
  'tpi1200',
  'tpi2010',
  'aspect_sin',
  'aspect_cos',
  'swe_peak',
  'elevation'
)

df.500.matrix <- df.500 %>%
  select(all_of(all.vars))

cor.matrix <- cor(df.500.matrix, use = 'pairwise.complete.obs', method = 'pearson')

library(corrplot)

corrplot(
  cor.matrix,
  method = 'color',
  type = 'upper',
  order = 'hclust',
  addCoef.col = 'black',
  number.cex = 0.6,
  tl.cex = 0.8,
  tl.col = 'black',
  diag = FALSE
)
  

# ==============================================================================
# Stage 1 Modeling - Single family predictors
# ==============================================================================
# ------------------------- Topo-only Model ------------------------------

# ----- Stepwise 1 -----

topo.vars <- c(
  'slope',
  'rad_dtm_accum',
  'rad_dtm_melt',
  'tpi150',
  'tpi510',
  'tpi1200',
  'tpi2010',
  'aspect_sin',
  'aspect_cos'
)

topo.results <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # elevation baseline
  model.elev <- bam(sdd ~
                      wy +
                      s(elevation, k = 10),
                    data = fire.df,
                    method = 'fREML')
  
  topo.results <- bind_rows(
    topo.results,
    get.metrics(
      fitted.model = model.elev,
      model.name = 'elevation',
      fire.name = fire.name
    )
  )
  
  
  # test each additional topographic variable
  for (var in topo.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + s(elevation, k = 10) + s(' , var, ', k = 10)'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML'
    )
    
    topo.results <- bind_rows(
      topo.results,
      get.metrics(
        fitted.model = model,
        model.name = paste0('elevation + ', var), 
        fire.name = fire.name
      )
    )
    
  }
}

topo.results <- topo.results %>%
  group_by(fire) %>%
  mutate(
    AIC.elevation = AIC[model_name == 'elevation'],
    delta.AIC.elevation = AIC - AIC.elevation,
    delta.r.squared = r.squared - r.squared[model_name == 'elevation']
  ) %>%
  ungroup()

topo.results %>%
  arrange(fire, desc(dev.expl)) %>%
  print(n = Inf)

# shows that radiation definitely adds the most. Continue on to stepwise to see if adding additional variables improves the model

# ----- stepwise 2 -----

# updated vars
topo.vars <- c(
  'slope',
  'tpi150',
  'tpi510',
  'tpi1200',
  'tpi2010',
  'aspect_sin',
  'aspect_cos'
)

topo.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # elevation + radiation baseline
  topo.elev.rad <- bam(
    sdd ~ wy + s(elevation) + s(rad_dtm_accum),
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  topo.results.step <- bind_rows(
    topo.results.step,
    get.metrics(
      fitted.model = topo.elev.rad,
      model.name = 'topo.elev.rad',
      fire.name = fire.name
    )
  )
  
  # test each additional variable
  for (var in topo.vars) {
    
    model.formula <- as.formula(
      paste0('sdd ~ wy + s(elevation) + s(rad_dtm_accum) + 
             s(', var, ')')
    )
    
    model <- bam(model.formula,
                 data = fire.df,
                 method = 'fREML',
                 discrete = TRUE)
    
    # add results
    topo.results.step <- bind_rows(
      topo.results.step,
      get.metrics(
        fitted.model = model,
        model.name = paste0('topo.elev.rad.', var),
        fire.name = fire.name
        
        
      )
    )
    
  }
  
}

topo.results.step %>%
  arrange(fire, desc(dev.expl))

topo.results.step.2 <- topo.results.step

# slope performs best in 3/4

# ----- stepwise 3 ------
# updated vars
topo.vars <- c(
  'tpi150',
  'tpi510',
  'tpi1200',
  'tpi2010',
  'aspect_sin',
  'aspect_cos'
)

topo.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # elevation + radiation baseline
  topo.elev.rad.slope <- bam(
    sdd ~ wy + s(elevation) + s(rad_dtm_accum) + s(slope),
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  topo.results.step <- bind_rows(
    topo.results.step,
    get.metrics(
      fitted.model = topo.elev.rad.slope,
      model.name = 'topo.elev.rad.slope',
      fire.name = fire.name
    )
  )
  
  # test each additional variable
  for (var in topo.vars) {
    
    model.formula <- as.formula(
      paste0('sdd ~ wy + s(elevation) + s(rad_dtm_accum) + s(slope) + 
             s(', var, ')')
    )
    
    model <- bam(model.formula,
                 data = fire.df,
                 method = 'fREML',
                 discrete = TRUE)
    
    # add results
    topo.results.step <- bind_rows(
      topo.results.step,
      get.metrics(
        fitted.model = model,
        model.name = paste0('topo.elev.rad.slope', var),
        fire.name = fire.name
        
        
      )
    )
    
  }
  
}

topo.results.step %>%
  arrange(fire, desc(dev.expl))

topo.results.step.3 <- topo.results.step

# ----- stepwise 4 ------
# updated vars
topo.vars <- c(
  'tpi150',
  'tpi510',
  'tpi2010',
  'aspect_sin',
  'aspect_cos'
)

topo.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # elevation + radiation baseline
  topo.elev.rad.slope.tpi <- bam(
    sdd ~ wy + s(elevation) + s(rad_dtm_accum) + s(slope) + s(tpi1200),
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  topo.results.step <- bind_rows(
    topo.results.step,
    get.metrics(
      fitted.model = topo.elev.rad.slope.tpi,
      model.name = 'topo.elev.rad.slope.tpi.',
      fire.name = fire.name
    )
  )
  
  # test each additional variable
  for (var in topo.vars) {
    
    model.formula <- as.formula(
      paste0('sdd ~ wy + s(elevation) + s(rad_dtm_accum) + s(slope) + s(tpi1200) +
             s(', var, ')')
    )
    
    model <- bam(model.formula,
                 data = fire.df,
                 method = 'fREML',
                 discrete = TRUE)
    
    # add results
    topo.results.step <- bind_rows(
      topo.results.step,
      get.metrics(
        fitted.model = model,
        model.name = paste0('topo.elev.rad.slope.tpi.', var),
        fire.name = fire.name
        
        
      )
    )
    
  }
  
}

topo.results.step %>%
  arrange(fire, desc(dev.expl))

topo.results.step.4 <- topo.results.step






# ------------------------- Canopy-only Model ------------------------------
# ------ stepwise 1 -----
# canopy variables
canopy.vars <- c(
  'ht_zpcum6',
  'ht_zpcum9',
  'ht_zpcum1',
  'ht_zpcum2',
  'ht_zskew',
  'ht_zkurt',
  'ht_zmax',
  'gap_dist_to_canopy_mean',
  'gap_percent'
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # wy only baseline
  base.model <- bam(
    sdd ~ wy,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    get.metrics(
      fitted.model = base.model,
      model.name = 'wy only',
      fire.name = fire.name
    )
  )
  
  # test each additional variable
  for (var in canopy.vars) {
    
    model.formula <- as.formula(
      paste0('sdd ~ wy +  
             s(', var, ')')
    )
    
    model <- bam(model.formula,
                 data = fire.df,
                 method = 'fREML',
                 discrete = TRUE)
    
    # add results
    canopy.results.step <- bind_rows(
      canopy.results.step,
      get.metrics(
        fitted.model = model,
        model.name = paste0('wy + ', var),
        fire.name = fire.name
        
        
      )
    )
    
  }
  
}
canopy.results.step <- canopy.results.step %>%
  group_by(fire) %>%
  mutate(
    base.dev.expl = dev.expl[model_name == 'wy only'],
    delta_dev_expl = dev.expl - base.dev.expl
  ) %>%
  ungroup()

canopy.results.step.1 <- canopy.results.step

canopy.results.step %>%
  arrange(fire, desc(delta_dev_expl)) %>%
  print(n = Inf)

canopy.results.step.1 <- canopy.results.step

# ----- stepwise 2 -----

best.var.lookup <- c(
  caldor = 'gap_dist_to_canopy_mean',
  castle = 'ht_zkurt',
  creek = 'ht_zpcum2',
  dixie = 'ht_zskew'
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # identify first-selected canopy variable
  best.var <- unname(best.var.lookup[fire.name])
  
  # remove selected variable from candidates
  remaining.vars <- setdiff(canopy.vars, best.var)
  
  # base formula: WY + selected canopy variable
  base.formula <- as.formula(
    paste0(
      'sdd ~ wy + s(', best.var, ')'
    )
  )
  
  # fit base model
  base.model <- bam(
    base.formula,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  # get base-model metrics
  base.metrics <- get.metrics(
    fitted.model = base.model,
    model.name = paste0('wy + ', best.var),
    fire.name = fire.name
  ) %>%
    mutate(
      added_var = NA_character_,
      delta_dev_expl = 0
    )
  
  # save base deviance explained
  base.dev.expl <- base.metrics$dev.expl
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    base.metrics
  )
  
  # models with each additional variable
  for (var in remaining.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + ',
        's(', best.var, ') + ',
        's(', var, ')'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML',
      discrete = TRUE
    )
    
    model.metrics <- get.metrics(
      fitted.model = model,
      model.name = paste0(
        'wy + ',
        best.var,
        ' + ',
        var
      ),
      fire.name = fire.name
    ) %>%
      mutate(
        added_var = var,
        delta_dev_expl = dev.expl - base.dev.expl
      )
    
    canopy.results.step <- bind_rows(
      canopy.results.step,
      model.metrics
    )
  }
}

canopy.results.step %>%
  arrange(fire, desc(delta_dev_expl))

canopy.results.step.2 <- canopy.results.step


# ----- stepwise 3 -----

best.var.lookup <- list(
  caldor = c('gap_dist_to_canopy_mean', 'ht_zkurt'),
  castle = c('ht_zkurt','gap_percent'),
  creek = c('ht_zpcum2','ht_zmax'),
  dixie = c('ht_zskew', 'ht_zpcum1')
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # identify the best-selected canopy vars for each fire
  best.vars <- best.var.lookup[[fire.name]]
  
  # remove the selected variables from the candidate variables
  remaining.vars <- setdiff(canopy.vars, best.vars)
  
  # base formula: WY + previously selected canopy variables
  base.formula <- as.formula(
    paste0(
      'sdd ~ wy + ',
      's(', best.vars[1], ') + ',
      's(', best.vars[2], ')'
    )
  )
  
  base.model <- bam(
    base.formula,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  # get base-model metrics
  base.metrics <- get.metrics(
    fitted.model = base.model,
    model.name = paste0(
      'wy + ',
      best.vars[1],
      ' + ',
      best.vars[2]
    ),
    fire.name = fire.name
  ) %>%
    mutate(
      added_var = NA_character_,
      delta_dev_expl = 0
    )
  
  # save base-model deviance explained
  base.dev.expl <- base.metrics$dev.expl
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    base.metrics
  )
  
  # models with each additional variable
  for (var in remaining.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + ',
        's(', best.vars[1], ') + ',
        's(', best.vars[2], ') + ',
        's(', var, ')'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML',
      discrete = TRUE
    )
    
    model.metrics <- get.metrics(
      fitted.model = model,
      model.name = paste0(
        'wy + ',
        best.vars[1],
        ' + ',
        best.vars[2],
        ' + ',
        var
      ),
      fire.name = fire.name
    ) %>%
      mutate(
        added_var = var,
        delta_dev_expl = dev.expl - base.dev.expl
      )
    
    canopy.results.step <- bind_rows(
      canopy.results.step,
      model.metrics
    )
  }
}

canopy.results.step %>%
  arrange(fire, desc(delta_dev_expl))

canopy.results.step.3 <- canopy.results.step


# ----- stepwise 4 -----

best.var.lookup <- list(
  caldor = c('gap_dist_to_canopy_mean', 'ht_zkurt', 'ht_zpcum6'),
  castle = c('ht_zkurt','gap_percent', 'ht_zmax'),
  creek = c('ht_zpcum2', 'ht_zmax', 'gap_percent'),
  dixie = c('ht_zskew', 'ht_zpcum1', 'gap_percent')
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # identify the best-selected canopy vars for each fire
  best.vars <- best.var.lookup[[fire.name]]
  
  # remove the selected variables from the candidate variables
  remaining.vars <- setdiff(canopy.vars, best.vars)
  
  # base formula: WY + previously selected canopy variables
  base.formula <- as.formula(
    paste0(
      'sdd ~ wy + ',
      's(', best.vars[1], ') + ',
      's(', best.vars[2], ') + ',
      's(', best.vars[3], ')'
    )
  )
  
  base.model <- bam(
    base.formula,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  # get base-model metrics
  base.metrics <- get.metrics(
    fitted.model = base.model,
    model.name = paste0(
      'wy + ',
      best.vars[1],
      ' + ',
      best.vars[2],
      ' + ',
      best.vars[3]
    ),
    fire.name = fire.name
  ) %>%
    mutate(
      added_var = NA_character_,
      delta_dev_expl = 0
    )
  
  # save base-model deviance explained
  base.dev.expl <- base.metrics$dev.expl
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    base.metrics
  )
  
  # models with each additional variable
  for (var in remaining.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + ',
        's(', best.vars[1], ') + ',
        's(', best.vars[2], ') + ',
        's(', best.vars[3], ') + ',
        's(', var, ')'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML',
      discrete = TRUE
    )
    
    model.metrics <- get.metrics(
      fitted.model = model,
      model.name = paste0(
        'wy + ',
        best.vars[1],
        ' + ',
        best.vars[2],
        ' + ',
        best.vars[3],
        ' + ',
        var
      ),
      fire.name = fire.name
    ) %>%
      mutate(
        added_var = var,
        delta_dev_expl = dev.expl - base.dev.expl
      )
    
    canopy.results.step <- bind_rows(
      canopy.results.step,
      model.metrics
    )
  }
}

canopy.results.step %>%
  arrange(fire, desc(delta_dev_expl))

canopy.results.step.4 <- canopy.results.step





# ----- stepwise 5 -----

best.var.lookup <- list(
  caldor = c('gap_dist_to_canopy_mean', 'ht_zkurt', 'ht_zpcum6', 'ht_zmax'),
  castle = c('ht_zkurt','gap_percent', 'ht_zmax', 'ht_zskew'),
  creek = c('ht_zpcum2', 'ht_zmax', 'gap_percent', 'ht_zpcum6'),
  dixie = c('ht_zskew', 'ht_zpcum1', 'gap_percent', 'ht_zpcum2')
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # identify the best-selected canopy vars for each fire
  best.vars <- best.var.lookup[[fire.name]]
  
  # remove the selected variables from the candidate variables
  remaining.vars <- setdiff(canopy.vars, best.vars)
  
  # base formula: WY + previously selected canopy variables
  base.formula <- as.formula(
    paste0(
      'sdd ~ wy + ',
      's(', best.vars[1], ') + ',
      's(', best.vars[2], ') + ',
      's(', best.vars[3], ') + ',
      's(', best.vars[4], ')'
    )
  )
  
  base.model <- bam(
    base.formula,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  # get base-model metrics
  base.metrics <- get.metrics(
    fitted.model = base.model,
    model.name = paste0(
      'wy + ',
      best.vars[1],
      ' + ',
      best.vars[2],
      ' + ',
      best.vars[3],
      ' + ',
      best.vars[4]
    ),
    fire.name = fire.name
  ) %>%
    mutate(
      added_var = NA_character_,
      delta_dev_expl = 0
    )
  
  # save base-model deviance explained
  base.dev.expl <- base.metrics$dev.expl
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    base.metrics
  )
  
  # models with each additional variable
  for (var in remaining.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + ',
        's(', best.vars[1], ') + ',
        's(', best.vars[2], ') + ',
        's(', best.vars[3], ') + ',
        's(', best.vars[4], ') + ',
        's(', var, ')'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML',
      discrete = TRUE
    )
    
    model.metrics <- get.metrics(
      fitted.model = model,
      model.name = paste0(
        'wy + ',
        best.vars[1],
        ' + ',
        best.vars[2],
        ' + ',
        best.vars[3],
        ' + ',
        best.vars[4],
        ' + ',
        var
      ),
      fire.name = fire.name
    ) %>%
      mutate(
        added_var = var,
        delta_dev_expl = dev.expl - base.dev.expl
      )
    
    canopy.results.step <- bind_rows(
      canopy.results.step,
      model.metrics
    )
  }
}

canopy.results.step %>%
  arrange(fire, desc(delta_dev_expl)) %>%
  select(-model_name)

canopy.results.step.5 <- canopy.results.step

# ----- stepwise 6 -----

best.var.lookup <- list(
  caldor = c('gap_dist_to_canopy_mean', 'ht_zkurt', 'ht_zpcum6', 'ht_zmax', 'gap_percent'),
  castle = c('ht_zkurt','gap_percent', 'ht_zmax', 'ht_zskew', 'ht_zpcum2'),
  creek = c('ht_zpcum2', 'ht_zmax', 'gap_percent', 'ht_zpcum6', 'ht_zskew'),
  dixie = c('ht_zskew', 'ht_zpcum1', 'gap_percent', 'ht_zpcum2', 'ht_zkurt')
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # identify the best-selected canopy vars for each fire
  best.vars <- best.var.lookup[[fire.name]]
  
  # remove the selected variables from the candidate variables
  remaining.vars <- setdiff(canopy.vars, best.vars)
  
  # base formula: WY + previously selected canopy variables
  base.formula <- as.formula(
    paste0(
      'sdd ~ wy + ',
      's(', best.vars[1], ') + ',
      's(', best.vars[2], ') + ',
      's(', best.vars[3], ') + ',
      's(', best.vars[4], ') + ',
      's(', best.vars[5], ')'
    )
  )
  
  base.model <- bam(
    base.formula,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  # get base-model metrics
  base.metrics <- get.metrics(
    fitted.model = base.model,
    model.name = paste0(
      'wy + ',
      best.vars[1],
      ' + ',
      best.vars[2],
      ' + ',
      best.vars[3],
      ' + ',
      best.vars[4],
      ' + ',
      best.vars[5]
    ),
    fire.name = fire.name
  ) %>%
    mutate(
      added_var = NA_character_,
      delta_dev_expl = 0
    )
  
  # save base-model deviance explained
  base.dev.expl <- base.metrics$dev.expl
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    base.metrics
  )
  
  # models with each additional variable
  for (var in remaining.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + ',
        's(', best.vars[1], ') + ',
        's(', best.vars[2], ') + ',
        's(', best.vars[3], ') + ',
        's(', best.vars[4], ') + ',
        's(', best.vars[5], ') + ',
        's(', var, ')'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML',
      discrete = TRUE
    )
    
    model.metrics <- get.metrics(
      fitted.model = model,
      model.name = paste0(
        'wy + ',
        best.vars[1],
        ' + ',
        best.vars[2],
        ' + ',
        best.vars[3],
        ' + ',
        best.vars[4],
        ' + ',
        best.vars[5],
        ' + ',
        var
      ),
      fire.name = fire.name
    ) %>%
      mutate(
        added_var = var,
        delta_dev_expl = dev.expl - base.dev.expl
      )
    
    canopy.results.step <- bind_rows(
      canopy.results.step,
      model.metrics
    )
  }
}

canopy.results.step %>%
  arrange(fire, BIC) %>%
  select(-model_name)

canopy.results.step.6 <- canopy.results.step

# ----- stepwise 7 -----

best.var.lookup <- list(
  caldor = c('gap_dist_to_canopy_mean', 'ht_zkurt', 'ht_zpcum6', 'ht_zmax', 'gap_percent', 'ht_zpcum9'),
  castle = c('ht_zkurt','gap_percent', 'ht_zmax', 'ht_zskew', 'ht_zpcum2', 'ht_zpcum6'),
  creek = c('ht_zpcum2', 'ht_zmax', 'gap_percent', 'ht_zpcum6', 'ht_zskew', 'ht_zkurt'),
  dixie = c('ht_zskew', 'ht_zpcum1', 'gap_percent', 'ht_zpcum2', 'ht_zkurt', 'gap_dist_to_canopy_mean')
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # identify the best-selected canopy vars for each fire
  best.vars <- best.var.lookup[[fire.name]]
  
  # remove the selected variables from the candidate variables
  remaining.vars <- setdiff(canopy.vars, best.vars)
  
  # base formula: WY + previously selected canopy variables
  base.formula <- as.formula(
    paste0(
      'sdd ~ wy + ',
      's(', best.vars[1], ') + ',
      's(', best.vars[2], ') + ',
      's(', best.vars[3], ') + ',
      's(', best.vars[4], ') + ',
      's(', best.vars[5], ') + ',
      's(', best.vars[6], ')'
    )
  )
  
  base.model <- bam(
    base.formula,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  # get base-model metrics
  base.metrics <- get.metrics(
    fitted.model = base.model,
    model.name = paste0(
      'wy + ',
      best.vars[1],
      ' + ',
      best.vars[2],
      ' + ',
      best.vars[3],
      ' + ',
      best.vars[4],
      ' + ',
      best.vars[5],
      ' + ',
      best.vars[6]
    ),
    fire.name = fire.name
  ) %>%
    mutate(
      added_var = NA_character_,
      delta_dev_expl = 0
    )
  
  # save base-model deviance explained
  base.dev.expl <- base.metrics$dev.expl
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    base.metrics
  )
  
  # models with each additional variable
  for (var in remaining.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + ',
        's(', best.vars[1], ') + ',
        's(', best.vars[2], ') + ',
        's(', best.vars[3], ') + ',
        's(', best.vars[4], ') + ',
        's(', best.vars[5], ') + ',
        's(', best.vars[6], ') + ',
        's(', var, ')'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML',
      discrete = TRUE
    )
    
    model.metrics <- get.metrics(
      fitted.model = model,
      model.name = paste0(
        'wy + ',
        best.vars[1],
        ' + ',
        best.vars[2],
        ' + ',
        best.vars[3],
        ' + ',
        best.vars[4],
        ' + ',
        best.vars[5],
        ' + ',
        best.vars[6],
        ' + ',
        var
      ),
      fire.name = fire.name
    ) %>%
      mutate(
        added_var = var,
        delta_dev_expl = dev.expl - base.dev.expl
      )
    
    canopy.results.step <- bind_rows(
      canopy.results.step,
      model.metrics
    )
  }
}

canopy.results.step.7 <- canopy.results.step

canopy.results.step.7 %>%
  arrange(fire, BIC) %>%
  select(-model_name)

canopy.results.step.7 <- canopy.results.step

# ----- stepwise 8 -----

best.var.lookup <- list(
  caldor = c('gap_dist_to_canopy_mean', 'ht_zkurt', 'ht_zpcum6', 'ht_zmax', 'gap_percent', 'ht_zpcum9', 'ht_zskew'),
  castle = c('ht_zkurt','gap_percent', 'ht_zmax', 'ht_zskew', 'ht_zpcum2', 'ht_zpcum6', 'gap_dist_to_canopy_mean'),
  creek = c('ht_zpcum2', 'ht_zmax', 'gap_percent', 'ht_zpcum6', 'ht_zskew', 'ht_zkurt', 'gap_dist_to_canopy_mean'),
  dixie = c('ht_zskew', 'ht_zpcum1', 'gap_percent', 'ht_zpcum2', 'ht_zkurt', 'gap_dist_to_canopy_mean', 'ht_zmax')
)

canopy.results.step <- data.frame()

for (fire.name in unique(df.500.raw$fire)) {
  
  # create fire-specific df
  fire.df <- df.500.raw %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # identify the best-selected canopy vars for each fire
  best.vars <- best.var.lookup[[fire.name]]
  
  # remove the selected variables from the candidate variables
  remaining.vars <- setdiff(canopy.vars, best.vars)
  
  # base formula: WY + previously selected canopy variables
  base.formula <- as.formula(
    paste0(
      'sdd ~ wy + ',
      's(', best.vars[1], ') + ',
      's(', best.vars[2], ') + ',
      's(', best.vars[3], ') + ',
      's(', best.vars[4], ') + ',
      's(', best.vars[5], ') + ',
      's(', best.vars[6], ') + ',
      's(', best.vars[7], ')'
    )
  )
  
  base.model <- bam(
    base.formula,
    data = fire.df,
    method = 'fREML',
    discrete = TRUE
  )
  
  # get base-model metrics
  base.metrics <- get.metrics(
    fitted.model = base.model,
    model.name = paste0(
      'wy + ',
      best.vars[1],
      ' + ',
      best.vars[2],
      ' + ',
      best.vars[3],
      ' + ',
      best.vars[4],
      ' + ',
      best.vars[5],
      ' + ',
      best.vars[6],
      ' + ',
      best.vars[7]
    ),
    fire.name = fire.name
  ) %>%
    mutate(
      added_var = NA_character_,
      delta_dev_expl = 0
    )
  
  # save base-model deviance explained
  base.dev.expl <- base.metrics$dev.expl
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    base.metrics
  )
  
  # models with each additional variable
  for (var in remaining.vars) {
    
    model.formula <- as.formula(
      paste0(
        'sdd ~ wy + ',
        's(', best.vars[1], ') + ',
        's(', best.vars[2], ') + ',
        's(', best.vars[3], ') + ',
        's(', best.vars[4], ') + ',
        's(', best.vars[5], ') + ',
        's(', best.vars[6], ') + ',
        's(', best.vars[7], ') + ',
        's(', var, ')'
      )
    )
    
    model <- bam(
      model.formula,
      data = fire.df,
      method = 'fREML',
      discrete = TRUE
    )
    
    model.metrics <- get.metrics(
      fitted.model = model,
      model.name = paste0(
        'wy + ',
        best.vars[1],
        ' + ',
        best.vars[2],
        ' + ',
        best.vars[3],
        ' + ',
        best.vars[4],
        ' + ',
        best.vars[5],
        ' + ',
        best.vars[6],
        ' + ',
        best.vars[7],
        ' + ',
        var
      ),
      fire.name = fire.name
    ) %>%
      mutate(
        added_var = var,
        delta_dev_expl = dev.expl - base.dev.expl
      )
    
    canopy.results.step <- bind_rows(
      canopy.results.step,
      model.metrics
    )
  }
}

canopy.results.step %>%
  arrange(fire, BIC)%>%
  select(-model_name)

canopy.results.step.8 <- canopy.results.step

# ---- Plot BIC -----

# Put all saved stepwise tables in order
step.results <- list(
  `1` = canopy.results.step.1,
  `2` = canopy.results.step.2,
  `3` = canopy.results.step.3,
  `4` = canopy.results.step.4,
  `5` = canopy.results.step.5,
  `6` = canopy.results.step.6,
  `7` = canopy.results.step.7,
  `8` = canopy.results.step.8
)

model.path <- imap_dfr(
  step.results,
  function(results, step.number) {
    
    if (step.number == '1') {
      
      results %>%
        filter(model_name == 'wy only')
      
    } else {
      
      results %>%
        filter(is.na(added_var))
    }
    
  },
  .id = 'step'
) %>%
  mutate(
    step = as.integer(step),
    
    # Step 1 has zero canopy predictors,
    # Step 2 has one, Step 3 has two, etc.
    canopy_n = step - 1
  )

# check to make sure 4 base models were identified for each step
imap_dfr(
  step.results,
  ~ tibble(
    step = .y,
    n_base_rows = sum(.x$delta_dev_expl == 0, na.rm = TRUE)
  )
)

final.selected <- step.results[[length(step.results)]] %>%
  filter(delta_dev_expl != 0) %>%
  group_by(fire) %>%
  slice_min(
    BIC,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  mutate(
    step = length(step.results) + 1,
    canopy_n = length(step.results)
  )

model.path <- bind_rows(
  model.path,
  final.selected
)

model.path <- model.path %>%
  group_by(fire) %>%
  mutate(
    full_n = max(canopy_n),
    variables_removed = full_n - canopy_n
  ) %>%
  ungroup()

ggplot(
  model.path,
  aes(
    x = variables_removed,
    y = BIC,
    group = 1
  )
) +
  geom_line() +
  geom_point(size = 2) +
  facet_wrap(
    ~fire,
    scales = 'free_y'
  ) +
  scale_x_continuous(
    breaks = seq(
      0,
      max(model.path$variables_removed),
      by = 1
    )
  ) +
  labs(
    x = 'Number of canopy variables removed',
    y = 'BIC',
    title = 'Change in BIC as canopy variables are removed'
  ) +
  theme_bw()


# ------------------------- Final Model Comparisons -----------------------
# ----- compare models -----
fires <- c('Castle', 'Caldor', 'Creek')

df <- df.500 # df.500 OR df.500.balanced
stage.one.results <- data.frame()

for (fire.name in fires) {
  
  # create fire-specific df
  fire.df <- df %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  # --- topo ---
  topo <- bam(sdd ~ wy + s(elevation) + s(rad_dtm_accum) + s(slope) + s(aspect_sin) + s(tpi1200),
              data = fire.df,
              method = 'fREML',
              discrete = TRUE)
  
  # --- canopy --- 
   
  if (fire.name == 'Caldor') {
    
    canopy <- bam(sdd ~ wy + s(gap_dist_to_canopy_mean) + s(ht_zkurt) + s(ht_zpcum6) + s(ht_zmax) + s(gap_percent),
                  data = fire.df,
                  method = 'fREML',
                  discrete = TRUE)
    
  } else if (fire.name == 'Castle') {
    
    canopy <- bam(sdd ~ wy + s(ht_zkurt) + s(gap_percent) + s(ht_zmax) + s(ht_zskew) + s(ht_zpcum2),
                  data = fire.df,
                  method = 'fREML',
                  discrete = TRUE)
    
  } else if (fire.name == 'Creek') {
    
    canopy <- bam(sdd ~ wy + s(ht_zpcum2) + s(ht_zmax) + s(gap_percent) + s(ht_zpcum6),
                  data = fire.df,
                  method = 'fREML',
                  discrete = TRUE)  
  }
  # } else if (fire.name == 'dixie') {
  #   canopy <- bam(sdd ~ wy + s(ht_zskew) + s(ht_zpcum1) + s(gap_percent) + s(ht_zpcum2) + s(ht_zkurt) + s(gap_dist_to_canopy_mean),
  #                 data = fire.df,
  #                 method = 'fREML',
  #                 discrete = TRUE)
  # }
  
  # burned <- bam(sdd ~ wy + burned,
  #               data = fire.df,
  #               method = 'fREML',
  #               discrete = TRUE)
  
  cbi <- bam(sdd ~ wy + s(cbibc),
             data = fire.df,
             method = 'fREML',
             discrete = TRUE)
  
  stage.one.results <- bind_rows(
    stage.one.results,
    get.metrics(topo, 'Topography', fire.name),
    get.metrics(canopy, 'Canopy', fire.name),
    # get.metrics(burned, 'Burned Status', fire.name),
    get.metrics(cbi, 'Burned Severity', fire.name)
  )
  
}

stage.one.results %>%
  arrange(fire, desc(dev.expl))

# saveRDS(stage.one.results, paste0(dir, 'stage_one_results_sdd.rds'))

# --------------- plot results ---------------
# ----- deviance explained -----
ggplot(
  stage.one.results,
  aes(
    x = fire,
    y = dev.expl * 100,
    fill = model_name
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  scale_fill_manual(
    values = c(
      'Topography' = 'steelblue3',
      'Canopy' = 'forestgreen',
      'Burned Status' = 'darkorange2',
      'Burned Severity' = 'firebrick3'
    )
  ) +
  labs(
    x = NULL,
    y = 'Deviance Explained (%)',
    fill = NULL
  ) +
  theme_classic() +
  theme(
    legend.position = 'top'
  )

# ----- R2 -----
ggplot(
  stage.one.results,
  aes(
    x = fire,
    y = r.squared * 100,
    fill = model_name
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  scale_fill_manual(
    values = c(
      'Topography' = 'steelblue3',
      'Canopy' = 'forestgreen',
      'Burned Status' = 'darkorange2',
      'Burned Severity' = 'firebrick3'
    )
  ) +
  labs(
    x = NULL,
    y = 'R Squared',
    fill = NULL
  ) +
  theme_classic() +
  theme(
    legend.position = 'top'
  )

# ------------------------- cross-validation -------------------------

cv_bam_sdd_stage1 <- function(formula, data, k_folds = 5) {
  
  cv.results <- data.frame()
  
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
    
    # prediction on original SDD scale
    pred <- predict(
      model,
      newdata = test,
      type = 'response'
    )
    
    obs <- test$sdd
    
    # performance metrics
    rmse <- sqrt(
      mean(
        (obs - pred)^2,
        na.rm = TRUE
      )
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
        R2 = r2
      )
    )
  }
  
  cv.results
}

# --- stage 1 cross-validation ---
fires <- c('Caldor', 'Creek', 'Castle')

df <- df.500.balanced # OR df.500.balanced

stage.one.sdd.cv.0 <- data.frame()

for (fire.name in fires) {
  
  fire.df <- df %>%
    filter(fire == fire.name) %>%
    droplevels()
  
  
  # ---------------- topography ----------------
  
  topo.formula <- sdd ~
    wy +
    s(elevation) +
    s(rad_dtm_accum) +
    s(slope) +
    s(aspect_sin) +
    s(tpi1200)
  
  
  # ---------------- canopy ----------------
  
  if (fire.name == 'Caldor') {
    
    canopy.formula <- sdd ~
      wy +
      s(gap_dist_to_canopy_mean) +
      s(ht_zkurt) +
      s(ht_zpcum6) +
      s(ht_zmax) +
      s(gap_percent)
    
  } else if (fire.name == 'Castle') {
    
    canopy.formula <- sdd ~
      wy +
      s(ht_zkurt) +
      s(gap_percent) +
      s(ht_zmax) +
      s(ht_zskew) +
      s(ht_zpcum2)
    
  } else if (fire.name == 'Creek') {
    
    canopy.formula <- sdd ~
      wy +
      s(ht_zpcum2) +
      s(ht_zmax) +
      s(gap_percent) +
      s(ht_zpcum6)
  }
  
  
  # ---------------- fire severity ----------------
  
  cbi.formula <- sdd ~
    wy +
    s(cbibc)
  
  
  # ---------------- run CV ----------------
  
  topo.cv <- cv_bam_sdd_stage1(
    formula = topo.formula,
    data = fire.df
  ) %>%
    mutate(
      fire = fire.name,
      model = 'Topography'
    )
  
  
  canopy.cv <- cv_bam_sdd_stage1(
    formula = canopy.formula,
    data = fire.df
  ) %>%
    mutate(
      fire = fire.name,
      model = 'Canopy'
    )
  
  
  cbi.cv <- cv_bam_sdd_stage1(
    formula = cbi.formula,
    data = fire.df
  ) %>%
    mutate(
      fire = fire.name,
      model = 'Fire Severity'
    )
  
  
  stage.one.sdd.cv.0 <- bind_rows(
    stage.one.sdd.cv.0,
    topo.cv,
    canopy.cv,
    cbi.cv
  )
}

stage.one.sdd.cv <- stage.one.sdd.cv.0 %>%
  mutate(
    fire = factor(
      fire,
      levels = fires
    ),
    model = factor(
      model,
      levels = c(
        'Topography',
        'Canopy',
        'Fire Severity'
      )
    )
  )


stage.one.sdd.cv.summary <- stage.one.sdd.cv %>%
  group_by(fire, model) %>%
  summarise(
    RMSE_mean = mean(RMSE),
    RMSE_sd = sd(RMSE),
    R2_mean = mean(R2),
    R2_sd = sd(R2),
    .groups = 'drop'
  ) %>%
  arrange(fire, desc(R2_mean))

stage.one.sdd.cv.summary

# ----- point + error bar plot -----

p.stage1.sdd.r2 <- ggplot() +
  geom_point(
    data = stage.one.sdd.cv,
    aes(
      x = model,
      y = R2,
      color = model
    ),
    position = position_jitter(width = 0.08),
    alpha = 0.35,
    size = 1.8
  ) +
  geom_errorbar(
    data = stage.one.sdd.cv.summary,
    aes(
      x = model,
      ymin = R2_mean - R2_sd,
      ymax = R2_mean + R2_sd,
      color = model
    ),
    width = 0.12,
    linewidth = 0.6
  ) +
  geom_point(
    data = stage.one.sdd.cv.summary,
    aes(
      x = model,
      y = R2_mean,
      color = model
    ),
    size = 3
  ) +
  scale_color_manual(
    values = model.colors
  ) +
  facet_wrap(~ fire) +
  labs(
    x = NULL,
    y = expression('Cross-validated R'^2)
  ) +
  theme_classic() +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(
      face = 'bold',
      size = 11
    ),
    axis.text.x = element_text(
      angle = 25,
      hjust = 1
    ),
    legend.position = 'none'
  )

p.stage1.sdd.r2

# ----- grouped bar plot -----

p.stage1.sdd.presentation <- ggplot(
  stage.one.sdd.cv.summary,
  aes(
    x = fire,
    y = R2_mean,
    fill = model
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = R2_mean - R2_sd,
      ymax = R2_mean + R2_sd
    ),
    position = position_dodge(width = 0.8),
    width = 0.18,
    linewidth = 0.7
  ) +
  scale_fill_manual(
    values = model.colors
  ) +
  labs(
    x = NULL,
    y = expression('Cross-validated R'^2),
    fill = NULL
  ) +
  geom_text(
    aes(
      y = R2_mean + R2_sd,
      label = sprintf('%.2f', R2_mean)
    ),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 4
  ) +
  
  theme_classic() +
  theme(
    axis.title.y = element_text(
      size = 13
    ),
    axis.text = element_text(
      size = 11
    ),
    axis.text.x = element_text(
      face = 'bold'
    ),
    legend.position = 'top',
    legend.text = element_text(
      size = 11
    ),
    legend.key.size = unit(
      0.6,
      'cm'
    )
  )

p.stage1.sdd.presentation

# ----- plot combing SWE and SDD results -----
library(patchwork)


p.stage1.combined <-
  (p.stage1.r2 +
     labs(title = 'A) Peak SWE') +
     coord_cartesian(ylim = c(0, 0.9))) /
  plot_spacer() /
  (p.stage1.sdd.r2 +
     labs(title = 'B) Snow disappearance date') +
     coord_cartesian(ylim = c(0, 0.9))) +
  plot_layout(heights = c(1, 0.12, 1)) &
  theme(
    text = element_text(
      family = 'Times New Roman'
    ),
    plot.title = element_text(
      family = 'Times New Roman',
      face = 'bold',
      size = 12,
      hjust = 0
    ),
    axis.title = element_text(
      size = 10
    ),
    axis.text = element_text(
      size = 10,
      color = 'black'
    ),
    legend.title = element_text(
      size = 10
    ),
    legend.text = element_text(
      size = 10
    )
  )

p.stage1.combined

# save
ggsave(
  'figures/stage1_results_boxplots.png',
  plot = p.stage1.combined,
  width = 180,
  height = 150,
  units = 'mm',
  dpi = 300,
  bg = 'white',
  device = ragg::agg_png
)


# ==============================================================================
# Stage 2 Modeling - Combined Model
# ==============================================================================
# --------------- Topo Stepwise Selection ---------------
# ----- Stepwise 1 -----
topo.vars <- c(
  'slope',
  'rad_dtm_accum',
  'rad_dtm_melt',
  'tpi150',
  'tpi510',
  'tpi1200',
  'tpi2010',
  'aspect_sin',
  'aspect_cos'
)

topo.results.step <- data.frame()

# elevation baseline
base <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 10),
            data = df.500,
            method = 'fREML',
            discrete = TRUE)

base.1.model <- base

topo.results.step <- bind_rows(
  topo.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'elevation'
  ) %>%
    mutate(added_var = NA_character_)
)


# test each additional topographic variable
for (var in topo.vars) {
  
  model.formula <- as.formula(
    paste0(
      'sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(' , var, ', k = 20)'
    )
  )
  
  model <- bam(
    model.formula,
    data = df.500,
    method = 'fREML',
    discrete = TRUE
  )
  
  topo.results.step <- bind_rows(
    topo.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0('elevation + ', var)
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

topo.results.step <- topo.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared - r.squared[is.na(added_var)]
  )

topo.results.step %>%
  arrange(BIC) 

topo.results.step.1 <- topo.results.step


# ----- stepwise 2 -----

# updated vars
topo.vars <- c(
  'slope',
 # 'rad_dtm_melt', # too correlated with rad_dtm_accum 
  'tpi150',
  'tpi510',
  'tpi1200',
  'tpi2010',
  'aspect_sin'
  #'aspect_cos' # too correlated with rad_dtm_accum -0.92
)

topo.results.step <- data.frame()

# elevation + radiation baseline
base <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 20),
             data = df.500,
             method = 'fREML',
             discrete = TRUE
)

base.2.model <- base

topo.results.step <- bind_rows(
  topo.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'topo.elev.rad'
  ) %>%
    mutate(
      added_var = NA_character_
    )
)

# test each additional variable
for (var in topo.vars) {
  
  model.formula <- as.formula(
    paste0('sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 20) + s(', var, ', k = 20)')
  )
  
  model <- bam(model.formula,
               data = df.500,
               method = 'fREML',
               discrete = TRUE)
  
  # add results
  topo.results.step <- bind_rows(
    topo.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0('topo.elev.rad.', var)
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

topo.results.step <- topo.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared -
      r.squared[is.na(added_var)]
  )


topo.results.step %>%
  arrange(BIC)

topo.results.step.2 <- topo.results.step



# ----- stepwise 3 -----

# updated vars
topo.vars <- c(
 'tpi150', 
 'tpi510',
 'tpi1200',
 'tpi2010', 
#'aspect_cos',
  'slope'
)

topo.results.step <- data.frame()

# new baseline
base <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20),
            data = df.500,
            method = 'fREML',
            discrete = TRUE
)

base.3.model <- base

topo.results.step <- bind_rows(
  topo.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'base'
  ) %>%
    mutate(
      added_var = NA_character_
    )
)

# test each additional variable
for (var in topo.vars) {
  
  model.formula <- as.formula(
    paste0('sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20) + s(', var, ', k = 20)')
  )
  
  model <- bam(model.formula,
               data = df.500,
               method = 'fREML',
               discrete = TRUE)
  
  # add results
  topo.results.step <- bind_rows(
    topo.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0('base + ', var) 
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

topo.results.step <- topo.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared -
      r.squared[is.na(added_var)]
  )


topo.results.step %>%
  arrange(BIC)

topo.results.step.3 <- topo.results.step

# ----- stepwise 4 -----

# updated vars
topo.vars <- c(
  #'tpi150', # correlation of 0.0.73 with tpi1200
  #'tpi510', # correlation of 0.88 with tpi1200
  #'tpi2010', # correlation of 0.93 with tpi1200
  #'aspect_cos',
  'slope'
)

topo.results.step <- data.frame()

# new baseline
base <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20) + s(tpi1200, k = 20),
            data = df.500,
            method = 'fREML',
            discrete = TRUE
)

base.4.model <- base

topo.results.step <- bind_rows(
  topo.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'base'
  ) %>%
    mutate(
      added_var = NA_character_
    )
)

# test each additional variable
for (var in topo.vars) {
  
  model.formula <- as.formula(
    paste0('sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 20) + s(tpi1200, k = 20) + s(aspect_sin, k = 20) + s(', var, ', k = 20)')
  )
  
  model <- bam(model.formula,
               data = df.500,
               method = 'fREML',
               discrete = TRUE)
  
  # add results
  topo.results.step <- bind_rows(
    topo.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0('base + ', var) 
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

topo.results.step <- topo.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared -
      r.squared[is.na(added_var)]
  )


topo.results.step %>%
  arrange(BIC)

topo.results.step.4 <- topo.results.step



# ----- plot BIC -----
windowsFonts(
  'Times New Roman' = windowsFont('Times New Roman')
)

# saved stepwise tables in order
step.results <- list(
  `1` = topo.results.step.1,
  `2` = topo.results.step.2,
  `3` = topo.results.step.3,
  `4` = topo.results.step.4
)

# extract baseline model from each step
model.path <- imap_dfr(
  step.results,
  function(results, step.number) {
    
    results %>%
      filter(is.na(added_var))
    
  },
  .id = 'step'
) %>%
  mutate(
    step = as.integer(step),
    
    # step 1 = elevation
    # step 2 = elevation + radiation
    # etc.
    predictor_n = step
  )

# check that exactly one baseline model was identified per step
imap_dfr(
  step.results,
  ~ tibble(
    step = .y,
    n_base_rows = sum(is.na(.x$added_var))
  )
)

# best candidate from final step
final.selected <- step.results[[length(step.results)]] %>%
  filter(!is.na(added_var)) %>%
  slice_min(
    BIC,
    n = 1,
    with_ties = FALSE
  ) %>%
  mutate(
    step = length(step.results) + 1,
    predictor_n = length(step.results) + 1
  )

# add final candidate to model path
model.path <- bind_rows(
  model.path,
  final.selected
)

# calculate incremental improvements
BIC.improvements.topo <- model.path %>%
  arrange(step) %>%
  mutate(
    selection_step = step - 1,
    predictor_n = step,
    added_var = c(
      'elevation',
      'rad_dtm_accum',
      'tpi1200',
      'aspect_sin',
      final.selected$added_var
    ),
    BIC.base = lag(BIC),
    delta.BIC = BIC - lag(BIC),
    delta.r.squared = r.squared - lag(r.squared),
    pct.BIC.improvement = 100 * (lag(BIC) - BIC) / abs(lag(BIC))
  ) %>%
  select(
    selection_step,
    predictor_n,
    added_var,
    BIC,
    delta.BIC,
    pct.BIC.improvement,
    r.squared,
    delta.r.squared
  )

BIC.improvements.topo

# plot
sdd.topo.stepwise.plot <- ggplot(
  BIC.improvements.topo,
  aes(x = predictor_n, y = BIC)
) +
  geom_line() +
  geom_point(size = 2.5) +
  geom_vline(
    xintercept = 4.5,
    linetype = 'dashed'
  ) +
  scale_x_continuous(breaks = 1:7) +
  labs(
    x = 'Number of topographic predictors',
    y = 'BIC'
  ) +
  theme_bw() +
  theme(
    text = element_text(
      family = 'Times New Roman',
      size = 10
    ),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  )

sdd.topo.stepwise.plot


# ----- cv results for each step -----

topo.step.models <- list(
  `1` = base.1.model,
  `2` = base.2.model,
  `3` = base.3.model,
  `4` = base.4.model,
  `5` = base.5.model,
  `6` = base.6.model
)

topo.cv.fold.results <- imap_dfr(
  topo.step.models,
  function(model, step) {
    
    cv <- cv_bam(
      formula = formula(model),
      data = df.500,
      k_folds = 5
    )
    
    cv$fold.results %>%
      mutate(
        step = as.integer(step)
      )
  }
)

topo.cv.summary <- topo.cv.fold.results %>%
  group_by(step) %>%
  summarise(
    mean_RMSE = mean(RMSE),
    sd_RMSE = sd(RMSE),
    mean_R2 = mean(R2),
    sd_R2 = sd(R2),
    .groups = 'drop'
  )

topo.cv.summary

ggplot(
  topo.cv.summary,
  aes(
    x = step,
    y = mean_R2
  )
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = mean_R2 - sd_R2,
      ymax = mean_R2 + sd_R2
    ),
    width = 0.15
  ) +
  scale_x_continuous(
    breaks = 1:7
  ) +
  labs(
    x = 'topo stepwise selection step',
    y = expression(CV~R^2),
    title = 'Cross-validated model performance'
  ) +
  theme_bw()
# ---------- Topo k-value Selection ----------
topo <- bam(sdd ~ wy + fire + s(elevation, k = 10) + s(rad_dtm_accum, k = 10) + s(tpi1200, k = 10) + s(aspect_sin, k = 10),
            data = df.500,
            method = 'fREML',
            discrete = TRUE)

summary(topo)
k.check(topo, subsample = 10000, n.rep = 400)
plot(topo, pages = 1, scale = 0)

# --------------- Canopy Stepwise Selection ---------------
# ----- Stepwise 1 -----

canopy.vars <- c(
  'ht_zpcum6',
  'ht_zpcum1',
  'ht_zpcum2',
  'ht_zskew',
  'ht_zkurt',
  'ht_zmax',
  'gap_dist_to_canopy_mean',
  'gap_percent'
)

canopy.results.step <- data.frame()

# baseline
base.formula <- 'sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 10) + s(aspect_sin, k = 10) + s(tpi1200, k = 10) + s(slope, k = 10)'

base <- bam(as.formula(base.formula),
            data = df.500,
            method = 'fREML',
            discrete = TRUE)

base.1.model <- base

canopy.results.step <- bind_rows(
  canopy.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'base'
  ) %>%
    mutate(added_var = NA_character_)
)


# test each additional canopy variable
for (var in canopy.vars) {
  
  model.formula <- as.formula(
    paste0(base.formula, ' + s(' , var, ', k = 20)'
    )
  )
  
  model <- bam(
    model.formula,
    data = df.500,
    method = 'fREML',
    discrete = TRUE
  )
  
  canopy.results.step <- bind_rows(
    canopy.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0('base + ', var)
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

canopy.results.step <- canopy.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared - r.squared[is.na(added_var)]
  )

canopy.results.step %>%
  arrange(BIC) 

canopy.results.step.1 <- canopy.results.step


# ----- stepwise 2 -----

new.var.1 <- 'ht_zmax'

# updated vars
canopy.vars <- c(
  'ht_zpcum6', 
  'ht_zpcum1',
  'ht_zpcum2',
  'ht_zskew',
  'ht_zkurt',
  'gap_dist_to_canopy_mean',
  'gap_percent'
)


canopy.results.step <- data.frame()

# new baseline formula
new.base.formula <- paste0(base.formula, ' + s(', new.var.1, ', k = 20)')
# new baseline model
base <- bam(as.formula(new.base.formula),
             data = df.500,
             method = 'fREML',
             discrete = TRUE)

base.2.model <- base

canopy.results.step <- bind_rows(
  canopy.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'base'
  ) %>%
    mutate(
      added_var = NA_character_
    )
)

# test each additional variable
for (var in canopy.vars) {
  
  model.formula <- as.formula(
    paste0(new.base.formula, ' + s(', var, ', k = 20)')
  )
  
  model <- bam(model.formula,
               data = df.500,
               method = 'fREML',
               discrete = TRUE)
  
  # add results
  canopy.results.step <- bind_rows(
    canopy.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0(' + ', var)
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

canopy.results.step <- canopy.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared -
      r.squared[is.na(added_var)]
  )


canopy.results.step %>%
  arrange(BIC)

canopy.results.step.2 <- canopy.results.step


# ----- stepwise 3 -----

new.var.2 <- 'gap_dist_to_canopy_mean'

# updated vars
canopy.vars <- c(
 # 'ht_zpcum6', # correlation of 0.65 with dist to canopy mean
  'ht_zpcum1',
  'ht_zpcum2',
  'ht_zskew',
  'ht_zkurt',
  'gap_percent'
)


canopy.results.step <- data.frame()

# new baseline formula
new.base.formula <- paste0(base.formula, ' + s(', new.var.1, ', k = 20) + s(', new.var.2, ', k = 20)')
# new baseline model
base <- bam(as.formula(new.base.formula),
             data = df.500,
             method = 'fREML',
             discrete = TRUE)

base.3.model <- base

canopy.results.step <- bind_rows(
  canopy.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'base'
  ) %>%
    mutate(
      added_var = NA_character_
    )
)

# test each additional variable
for (var in canopy.vars) {
  
  model.formula <- as.formula(
    paste0(new.base.formula, ' + s(', var, ', k = 20)')
  )
  
  model <- bam(model.formula,
               data = df.500,
               method = 'fREML',
               discrete = TRUE)
  
  # add results
  canopy.results.step <- bind_rows(
    canopy.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0(' + ', var)
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

canopy.results.step <- canopy.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared -
      r.squared[is.na(added_var)]
  )


canopy.results.step %>%
  arrange(BIC)

canopy.results.step.3 <- canopy.results.step

# gap percent wins

# ----- stepwise 4 -----

new.var.3 <- 'gap_percent'

# updated vars
canopy.vars <- c(
  # 'ht_zpcum6', # correlation of 0.65 with dist to canopy mean
  'ht_zpcum1',
  'ht_zpcum2',
  'ht_zskew',
  'ht_zkurt'
)


canopy.results.step <- data.frame()

# new baseline formula
new.base.formula <- paste0(base.formula, ' + s(', new.var.1, ', k = 20) + s(', new.var.2, ', k = 20) + s(', new.var.3, ', k = 20)')
# new baseline model
base <- bam(as.formula(new.base.formula),
            data = df.500,
            method = 'fREML',
            discrete = TRUE)

base.3.model <- base

canopy.results.step <- bind_rows(
  canopy.results.step,
  get.metrics.combined(
    fitted.model = base,
    model.name = 'base'
  ) %>%
    mutate(
      added_var = NA_character_
    )
)

# test each additional variable
for (var in canopy.vars) {
  
  model.formula <- as.formula(
    paste0(new.base.formula, ' + s(', var, ', k = 20)')
  )
  
  model <- bam(model.formula,
               data = df.500,
               method = 'fREML',
               discrete = TRUE)
  
  # add results
  canopy.results.step <- bind_rows(
    canopy.results.step,
    get.metrics.combined(
      fitted.model = model,
      model.name = paste0(' + ', var)
    ) %>%
      mutate(
        added_var = var
      )
  )
  
}

canopy.results.step <- canopy.results.step %>%
  mutate(
    BIC.base = BIC[is.na(added_var)],
    delta.BIC = BIC - BIC.base,
    delta.r.squared =
      r.squared -
      r.squared[is.na(added_var)]
  )


canopy.results.step %>%
  arrange(BIC)

canopy.results.step.4 <- canopy.results.step

# zskew does not improve BIC by more than 100, so stop after adding gap_percent


# ----- cv results for each step -----

canopy.step.models <- list(
  `1` = base.1.model,
  `2` = base.2.model,
  `3` = base.3.model,
  `4` = base.4.model,
  `5` = base.5.model,
  `6` = base.6.model
)

canopy.cv.fold.results <- imap_dfr(
  canopy.step.models,
  function(model, step) {
    
    cv <- cv_bam(
      formula = formula(model),
      data = df.500,
      k_folds = 5
    )
    
    cv$fold.results %>%
      mutate(
        step = as.integer(step)
      )
  }
)

canopy.cv.summary <- canopy.cv.fold.results %>%
  group_by(step) %>%
  summarise(
    mean_RMSE = mean(RMSE),
    sd_RMSE = sd(RMSE),
    mean_R2 = mean(R2),
    sd_R2 = sd(R2),
    .groups = 'drop'
  )

canopy.cv.summary

ggplot(
  canopy.cv.summary,
  aes(
    x = step,
    y = mean_R2
  )
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = mean_R2 - sd_R2,
      ymax = mean_R2 + sd_R2
    ),
    width = 0.15
  ) +
  scale_x_continuous(
    breaks = 1:7
  ) +
  labs(
    x = 'Canopy stepwise selection step',
    y = expression(CV~R^2),
    title = 'Cross-validated model performance'
  ) +
  theme_bw()

# ----- plot BIC -----

# saved stepwise tables in order
step.results <- list(
  `1` = canopy.results.step.1,
  `2` = canopy.results.step.2,
  `3` = canopy.results.step.3,
  `4` = canopy.results.step.4
)

# best candidate from final step
final.selected <- step.results[[length(step.results)]] %>%
  filter(!is.na(added_var)) %>%
  slice_min(
    BIC,
    n = 1,
    with_ties = FALSE
  ) %>%
  mutate(
    step = length(step.results) + 1,
    predictor_n = length(step.results) + 1
  )

# extract baseline model from each step
model.path <- imap_dfr(
  step.results,
  function(results, step.number) {
    
    results %>%
      filter(is.na(added_var))
    
  },
  .id = 'step'
) %>%
  mutate(
    step = as.integer(step),
    
    # step 1 = elevation
    # step 2 = elevation + radiation
    # etc.
    predictor_n = step
  )

# append best candidate from final step
model.path <- bind_rows(
  model.path,
  final.selected
)

# check that exactly one baseline model was identified per step
imap_dfr(
  step.results,
  ~ tibble(
    step = .y,
    n_base_rows = sum(is.na(.x$added_var))
  )
)

# calculate incremental improvements
BIC.improvements.canopy <- model.path %>%
  arrange(step) %>%
  mutate(
    selection_step = step - 1,
    predictor_n = step - 1,
    added_var = c(
      NA_character_,
      new.var.1,
      new.var.2,
      new.var.3,
      final.selected$added_var
    ),
    BIC.base = lag(BIC),
    delta.BIC = BIC - lag(BIC),
    delta.r.squared = r.squared - lag(r.squared),
    pct.BIC.improvement = 100 * (lag(BIC) - BIC) / abs(lag(BIC))
  ) %>%
  select(
    selection_step,
    predictor_n,
    added_var,
    BIC,
    delta.BIC,
    pct.BIC.improvement,
    r.squared,
    delta.r.squared
  )

BIC.improvements.canopy

# plot
sdd.canopy.stepwise.plot <- ggplot(
  BIC.improvements.canopy,
  aes(x = predictor_n, y = BIC)
) +
  geom_line() +
  geom_point(size = 2.5) +
  geom_vline(
    xintercept = 3.5,
    linetype = 'dashed'
  ) +
  scale_x_continuous(
    breaks = 0:max(BIC.improvements.canopy$predictor_n)
  ) +
  labs(
    x = 'Number of canopy predictors',
    y = 'BIC'
  ) +
  theme_bw() +
  theme(
    text = element_text(
      family = 'Times New Roman',
      size = 10
    ),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  )

sdd.canopy.stepwise.plot



# ----- plot BIC improvements through whole stepwise -----
# topographic baseline models
topo.steps <- list(
  topo.results.step.1,
  topo.results.step.2,
  topo.results.step.3,
  topo.results.step.4
)

topo.path <- map_dfr(
  topo.steps,
  ~ .x %>%
    filter(is.na(added_var))
) %>%
  mutate(
    predictor_n = 1:4,
    family = 'Topography'
  )


# canopy baseline models
# exclude canopy step 1 because its baseline
# is already represented by final topo model
canopy.steps <- list(
  canopy.results.step.2,
  canopy.results.step.3,
  canopy.results.step.4,
  canopy.results.step.5,
  canopy.results.step.6
)

canopy.path <- map_dfr(
  canopy.steps,
  ~ .x %>%
    filter(is.na(added_var))
) %>%
  mutate(
    predictor_n = 5:9,
    family = 'Canopy'
  )


# combine
model.path <- bind_rows(
  topo.path,
  canopy.path
)

sdd.canopy.stepwise.plot <- ggplot(
  model.path,
  aes(
    x = predictor_n,
    y = BIC,
    group = 1
  )
) +
  geom_line() +
  geom_point(size = 2) +
  geom_vline(
    xintercept = 4.5,
    linetype = 'dashed'
  ) +
  scale_x_continuous(
    breaks = 1:12
  ) +
  labs(
    x = 'Number of selected predictors',
    y = 'BIC'
  ) +
  theme_bw()

sdd.canopy.stepwise.plot <- sdd.canopy.stepwise.plot +
  labs(title = NULL) +
  theme(
    text = element_text(
      family = 'Times New Roman',
      size = 10
    ),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  )

sdd.canopy.stepwise.plot



# ----- current model ----
# chosen using BIC threshold of 100
# ---------- Canopy k-value Selection ----------

# start with everything with k = 10, and plot

model.sdd <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 10) + s(rad_dtm_accum, k = 10) + s(aspect_sin, k = 10) + s(tpi1200, k = 10) + s(slope, k = 10) + s(ht_zmax, k = 10) + s(gap_dist_to_canopy_mean) + s(gap_percent, k = 10),
                 data = df.500,
                 method = 'fREML',
                 discrete = TRUE)

k.check(model.sdd, subsample = 10000, n.rep = 400)
plot(model.sdd, pages = 3)

# increase all to 20 and plot again

model.sdd <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 20) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20) + s(tpi1200, k = 20) + s(slope, k = 20) + s(ht_zmax, k = 20) + s(gap_dist_to_canopy_mean) + s(gap_percent, k = 20),
              data = df.500,
              method = 'fREML',
              discrete = TRUE)

k.check(model.sdd, subsample = 10000, n.rep = 400)
plot(model.sdd, pages = 3)

# if adding complexity revealed new, non-noisy relationships, keep at 20, if smooths appear the same, go back to 10. For those at 20, bump up to 30 and examine if that additionally reveals new relationships

model.sdd <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 30) + s(rad_dtm_accum, k = 30) + s(aspect_sin, k = 30) + s(tpi1200, k = 10) + s(slope, k = 10) + s(ht_zmax, k = 10) + s(gap_dist_to_canopy_mean) + s(gap_percent, k = 30),
                 data = df.500,
                 method = 'fREML',
                 discrete = TRUE)

k.check(model.sdd, subsample = 10000, n.rep = 400)
plot(model.sdd, pages = 3)

# changing to 30 did not reveal new relationships, so bring those back to 20.

model.sdd <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 20) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20) + s(tpi1200, k = 10) + s(slope, k = 10) + s(ht_zmax, k = 10) + s(gap_dist_to_canopy_mean) + s(gap_percent, k = 20),
                 data = df.500,
                 method = 'fREML',
                 discrete = TRUE)


# -------- Model Diagnostics -----------


model.sdd <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 20) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20) + s(tpi1200, k = 10) + s(slope, k = 10) + s(ht_zmax, k = 10) + s(gap_dist_to_canopy_mean, k = 20) + s(gap_percent, k = 20),
                 data = df.500,
                 method = 'fREML',
                 discrete = TRUE)


# --- concurvity ---
concurvity(model.sdd, full = TRUE) 

# gap_dist_to_canopy_mean has concuvity of 0.96, so remove and rerun

model.sdd <- bam(sdd ~ wy * fire + s(elevation, by = wy, k = 20) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20) + s(tpi1200, k = 10) + s(slope, k = 10) + s(ht_zmax, k = 20) + s(gap_percent, k = 20),
                 data = df.500,
                 method = 'fREML',
                 discrete = TRUE)

concurvity(model.sdd, full = TRUE) 

# concurvities now under 0.9

# --- Residuals check ---
set.seed(61)

resid.df <- tibble(
  fitted = fitted(model.sdd),
  residual = residuals(model.sdd, type = 'deviance')
) %>%
  slice_sample(n = 20000)

ggplot(
  resid.df,
  aes(
    x = fitted,
    y = residual
  )
) +
  geom_point(alpha = 0.15) +
  geom_hline(yintercept = 0) +
  geom_smooth(
    method = 'loess',
    se = FALSE
  ) +
  labs(
    x = 'Fitted values',
    y = 'Deviance residuals'
  ) +
  theme_bw()



# ==============================================================================
# Stage 2 Modeling - Explore gap percent relationship
# ==============================================================================
# ---------------- elevation bands ----------------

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
    ),
    elev_band = as.factor(elev_band)
  )


model.sdd.elev <- bam(sdd ~ wy * fire + elev_band +
                   s(elevation, by = wy, k = 20) + s(rad_dtm_accum, k = 20) + s(aspect_sin, k = 20) + s(tpi1200, k = 10) + 
                   s(ht_zmax, by = fire, k = 20) + s(gap_percent, by = elev_band, k = 20),
                 data = df.elev,
                 method = 'fREML',
                 discrete = TRUE)


# ---------------- gap predictions by elevation band ----------------

gap.elev.pred <- map_dfr(levels(df.elev$elev_band), function(band.name) {
  
  df.band <- df.elev %>%
    filter(elev_band == band.name)
  
  # observed gap range within elevation band
  gap.seq <- seq(
    quantile(df.band$gap_percent, 0.01, na.rm = TRUE),
    quantile(df.band$gap_percent, 0.99, na.rm = TRUE),
    length.out = 100
  )
  
  # prediction data
  newdata <- expand.grid(
    gap_percent = gap.seq,
    wy = levels(df.elev$wy)[1],
    fire = levels(df.elev$fire)[1],
    elev_band = band.name
  ) %>%
    mutate(
      wy = factor(wy, levels = levels(df.elev$wy)),
      fire = factor(fire, levels = levels(df.elev$fire)),
      elev_band = factor(
        elev_band,
        levels = levels(df.elev$elev_band)
      ),
      elevation = median(df.band$elevation, na.rm = TRUE),
      rad_dtm_accum = median(df.band$rad_dtm_accum, na.rm = TRUE),
      aspect_sin = median(df.band$aspect_sin, na.rm = TRUE),
      tpi1200 = median(df.band$tpi1200, na.rm = TRUE),
      ht_zmax = median(df.band$ht_zmax, na.rm = TRUE),
      swe_peak = median(df.band$swe_peak, na.rm = TRUE),
      ht_zskew = median(df.band$ht_zskew, na.rm = TRUE)
    )
  
  pred <- predict(
    model.sdd.elev,
    newdata = newdata,
    se.fit = TRUE,
    type = 'response'
  )
  
  newdata %>%
    mutate(
      fit = pred$fit,
      lower = pred$fit - 1.96 * pred$se.fit,
      upper = pred$fit + 1.96 * pred$se.fit
    )
})

ggplot(
  gap.elev.pred,
  aes(
    x = gap_percent,
    y = fit
  )
) +
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    alpha = 0.2
  ) +
  geom_line(
    linewidth = 1
  ) +
  facet_wrap(
    ~ elev_band,
    scales = 'free_x'
  ) +
  theme_classic() +
  labs(
    x = 'Gap percent',
    y = 'Predicted snow disappearance date'
  )

summary(model.sdd)

# ----- experiment by adding in ti interaction with elevation, peak swe, and gap percent -----

# base model without interactions
model.sdd <- bam(
  sdd ~ wy * fire +
    s(elevation, by = wy, k = 20) +
    s(rad_dtm_accum, k = 20) +
    s(aspect_sin, k = 20) +
    s(tpi1200, k = 10) +
    s(slope, k = 10) +
    s(gap_percent, k = 20) +
    s(ht_zmax, k = 10) +
    s(swe_peak, k = 20),
  data = df.500,
  method = 'fREML',
  discrete = TRUE
)

# model adding just interaction between gap percent and elevation
model.sdd.ti.gap.elev <- bam(
  sdd ~ wy * fire +
    s(elevation, by = wy, k = 20) +
    s(rad_dtm_accum, k = 20) +
    s(aspect_sin, k = 20) +
    s(tpi1200, k = 10) +
    s(slope, k = 10) +
    s(gap_percent, k = 20) +
    s(ht_zmax, k = 10) +
    s(swe_peak, k = 20) +
    ti(gap_percent, elevation, k = c(10, 10)),
  data = df.500,
  method = 'fREML',
  discrete = TRUE
)

# model adding in pairwise interaction between gap percent, elev, and peak swe
model.sdd.ti.pairwise <- bam(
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

# model adding in pairwise interaction between gap percent, elev, and peak swe
model.sdd.ti.pairwise.5 <- bam(
  sdd ~ wy * fire +
    s(elevation, by = wy, k = 20) +
    s(rad_dtm_accum, k = 20) +
    s(aspect_sin, k = 20) +
    s(tpi1200, k = 10) +
    s(slope, k = 10) +
    s(gap_percent, k = 20) +
    s(ht_zmax, k = 10) +
    s(swe_peak, k = 20) +
    ti(gap_percent, elevation, k = c(5, 5)) +
    ti(gap_percent, swe_peak, k = c(5, 5)) +
    ti(elevation, swe_peak, k = c(5, 5)),
  data = df.500,
  method = 'fREML',
  discrete = TRUE
)

# model adding additional 3-way interaction
model.sdd.ti.gap.elev.swe <- bam(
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
    ti(elevation, swe_peak, k = c(10, 10)) +
    ti(gap_percent, elevation, swe_peak,
       k = c(5, 5, 5)
    ),
  data = df.500,
  method = 'fREML',
  discrete = TRUE
)

# compare
AIC(
  model.sdd,
  model.sdd.ti.gap.elev,
  model.sdd.ti.pairwise,
  model.sdd.ti.pairwise.5,
  model.sdd.ti.gap.elev.swe
)

BIC(
  model.sdd,
  model.sdd.ti.gap.elev,
  model.sdd.ti.pairwise,
  model.sdd.ti.pairwise.5,
  model.sdd.ti.gap.elev.swe
)
