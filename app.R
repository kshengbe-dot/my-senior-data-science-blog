library(shiny)
library(bslib)
library(tidycensus)
library(sf)
library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(recipes)
library(parsnip)
library(workflows)
library(workflowsets)
library(tune)
library(yardstick)
library(spdep)
library(spatialreg)
library(leaflet)

if (file.exists("~/.Renviron")) {
  readRenviron("~/.Renviron")
}

lisa_palette_map <- c(
  "High-High" = "#b2182b",
  "Low-Low" = "#2166ac",
  "High-Low" = "#ef8a62",
  "Low-High" = "#67a9cf",
  "Not Significant" = "#d9d9d9",
  "Missing" = "#9e9e9e"
)

classify_lisa <- function(z_val, lag_z_val, p_val, alpha = 0.05) {
  dplyr::case_when(
    is.na(z_val) | is.na(lag_z_val) | is.na(p_val) ~ "Missing",
    p_val >= alpha ~ "Not Significant",
    z_val > 0 & lag_z_val > 0 ~ "High-High",
    z_val < 0 & lag_z_val < 0 ~ "Low-Low",
    z_val > 0 & lag_z_val < 0 ~ "High-Low",
    z_val < 0 & lag_z_val > 0 ~ "Low-High",
    TRUE ~ "Not Significant"
  )
}

compute_spatial_diagnostics <- function(x_vec, lw, alpha = 0.05) {
  x_clean <- as.numeric(x_vec)
  x_sd <- stats::sd(x_clean, na.rm = TRUE)
  z_val <- if (is.finite(x_sd) && x_sd > 0) {
    (x_clean - mean(x_clean, na.rm = TRUE)) / x_sd
  } else {
    rep(0, length(x_clean))
  }

  lag_x <- as.numeric(spdep::lag.listw(lw, x_clean, zero.policy = TRUE))
  lag_sd <- stats::sd(lag_x, na.rm = TRUE)
  lag_z <- if (is.finite(lag_sd) && lag_sd > 0) {
    (lag_x - mean(lag_x, na.rm = TRUE)) / lag_sd
  } else {
    rep(0, length(lag_x))
  }

  global_test <- spdep::moran.test(x_clean, listw = lw, zero.policy = TRUE)
  lisa_mat <- spdep::localmoran(x_clean, listw = lw, zero.policy = TRUE)

  lisa_i <- as.numeric(lisa_mat[, "Ii"])
  lisa_z <- as.numeric(lisa_mat[, "Z.Ii"])
  p_col <- grep("^Pr\\(", colnames(lisa_mat))
  lisa_p <- if (length(p_col) > 0) {
    as.numeric(lisa_mat[, p_col[1]])
  } else {
    2 * stats::pnorm(abs(lisa_z), lower.tail = FALSE)
  }

  list(
    z = z_val,
    lag_z = lag_z,
    lag_x = lag_x,
    lisa_i = lisa_i,
    lisa_z = lisa_z,
    lisa_p = lisa_p,
    lisa_cluster = classify_lisa(z_val, lag_z, lisa_p, alpha),
    moran_i = unname(global_test$estimate[["Moran I statistic"]]),
    expectation = unname(global_test$estimate[["Expectation"]]),
    p_value = global_test$p.value
  )
}

build_queen_listw <- function(sf_subset) {
  n_obs <- nrow(sf_subset)
  if (n_obs < 2) {
    return(NULL)
  }
  coords_mat <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(sf_subset)))
  nb_queen <- spdep::poly2nb(sf_subset, queen = TRUE, snap = 1e-4)
  no_nb <- which(spdep::card(nb_queen) == 0)
  if (length(no_nb) > 0) {
    k_use <- min(1L, n_obs - 1L)
    knn_nb <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = k_use))
    for (i in no_nb) nb_queen[[i]] <- knn_nb[[i]]
  }
  spdep::nb2listw(nb_queen, style = "W", zero.policy = TRUE)
}

assign_spatial_blocks <- function(coords_mat, v = 5L, seed = 2026L) {
  n <- nrow(coords_mat)
  v_eff <- min(as.integer(v), n)
  if (v_eff < 2L) {
    return(rep(1L, n))
  }
  set.seed(seed)
  scaled_xy <- scale(coords_mat)
  scaled_xy[!is.finite(scaled_xy)] <- 0
  uniq_pts <- nrow(unique(scaled_xy))
  centers <- min(v_eff, uniq_pts)
  if (centers < 2L) {
    return(((seq_len(n) - 1L) %% v_eff) + 1L)
  }
  km <- stats::kmeans(scaled_xy, centers = centers, nstart = 25, iter.max = 50)
  as.integer(km$cluster)
}

compute_spatial_cv_metrics <- function(dat_sf, rec, v = 5L, seed = 2026L) {
  coords_mat <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(dat_sf)))
  folds <- assign_spatial_blocks(coords_mat, v = v, seed = seed)
  fold_ids <- sort(unique(folds))
  n <- nrow(dat_sf)

  model_names <- c(
    "base_lm",
    "base_rf",
    "spatial_lag_sar",
    "spatial_durbin_sdm",
    "spatial_error_sem"
  )
  oof_preds <- lapply(model_names, function(x) rep(NA_real_, n))
  names(oof_preds) <- model_names

  model_df <- sf::st_drop_geometry(dat_sf)
  spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors

  for (fid in fold_ids) {
    test_idx <- which(folds == fid)
    train_idx <- which(folds != fid)
    if (length(train_idx) < 8L || length(test_idx) == 0L) {
      next
    }

    train_df <- model_df[train_idx, , drop = FALSE]
    test_df <- model_df[test_idx, , drop = FALSE]

    # Fit preprocessing strictly inside training fold to prevent data leakage
    prepped_fold <- recipes::prep(rec, training = train_df)
    train_baked <- recipes::bake(prepped_fold, new_data = train_df)
    test_baked <- recipes::bake(prepped_fold, new_data = test_df)

    # 1. Non-spatial OLS (base_lm)
    lm_fold <- stats::lm(spatial_formula, data = train_baked)
    oof_preds[["base_lm"]][test_idx] <- as.numeric(stats::predict(lm_fold, newdata = test_baked))

    # 2. Non-spatial Random Forest (base_rf)
    rf_spec <- parsnip::rand_forest(trees = 300) %>%
      parsnip::set_engine("ranger", seed = seed + fid) %>%
      parsnip::set_mode("regression")
    rf_fold <- parsnip::fit(rf_spec, spatial_formula, data = train_baked)
    oof_preds[["base_rf"]][test_idx] <- stats::predict(rf_fold, new_data = test_baked)$.pred

    # Build training-only spatial weights for spatialreg models
    lw_train <- build_queen_listw(dat_sf[train_idx, ])
    if (is.null(lw_train)) {
      next
    }

    # Trend-only out-of-sample prediction (X_test * beta) for SAR
    sar_fold <- tryCatch(
      spatialreg::lagsarlm(spatial_formula, data = train_baked, listw = lw_train, zero.policy = TRUE),
      error = function(e) NULL
    )
    if (!is.null(sar_fold)) {
      p_sar <- tryCatch(
        as.numeric(stats::predict(sar_fold, newdata = test_baked, listw = lw_train, pred.type = "trend", zero.policy = TRUE)),
        error = function(e) {
          X_te <- stats::model.matrix(spatial_formula, data = test_baked)
          as.numeric(X_te %*% stats::coef(sar_fold)[colnames(X_te)])
        }
      )
      oof_preds[["spatial_lag_sar"]][test_idx] <- p_sar
    }

    # Out-of-sample Spatial Durbin trend prediction (X_test * beta + W_test * X_test * theta)
    sdm_fold <- tryCatch(
      spatialreg::lagsarlm(spatial_formula, data = train_baked, listw = lw_train, Durbin = TRUE, zero.policy = TRUE),
      error = function(e) NULL
    )
    if (!is.null(sdm_fold)) {
      lw_test <- build_queen_listw(dat_sf[test_idx, ])
      p_sdm <- tryCatch({
        if (!is.null(lw_test)) {
          as.numeric(stats::predict(sdm_fold, newdata = test_baked, listw = lw_test, pred.type = "trend", zero.policy = TRUE))
        } else {
          as.numeric(stats::predict(sdm_fold, newdata = test_baked, listw = lw_train, pred.type = "trend", zero.policy = TRUE))
        }
      }, error = function(e) {
        X_te <- stats::model.matrix(spatial_formula, data = test_baked)
        b_all <- stats::coef(sdm_fold)
        shared_cols <- intersect(colnames(X_te), names(b_all))
        as.numeric(X_te[, shared_cols, drop = FALSE] %*% b_all[shared_cols])
      })
      oof_preds[["spatial_durbin_sdm"]][test_idx] <- p_sdm
    }

    # Out-of-sample Spatial Error trend prediction (X_test * beta)
    sem_fold <- tryCatch(
      spatialreg::errorsarlm(spatial_formula, data = train_baked, listw = lw_train, zero.policy = TRUE),
      error = function(e) NULL
    )
    if (!is.null(sem_fold)) {
      p_sem <- tryCatch(
        as.numeric(stats::predict(sem_fold, newdata = test_baked, listw = lw_train, pred.type = "trend", zero.policy = TRUE)),
        error = function(e) {
          X_te <- stats::model.matrix(spatial_formula, data = test_baked)
          as.numeric(X_te %*% stats::coef(sem_fold)[colnames(X_te)])
        }
      )
      oof_preds[["spatial_error_sem"]][test_idx] <- p_sem
    }
  }

  y_true <- model_df$log_median_rent
  cv_summary <- purrr::imap_dfr(oof_preds, function(pred_vec, m_id) {
    valid <- is.finite(y_true) & is.finite(pred_vec)
    if (sum(valid) < 3L) {
      return(tibble::tibble(model_id = m_id, cv_rmse_log = NA_real_, cv_rsq_log = NA_real_))
    }
    tibble::tibble(
      model_id = m_id,
      cv_rmse_log = yardstick::rmse_vec(y_true[valid], pred_vec[valid]),
      cv_rsq_log = yardstick::rsq_vec(y_true[valid], pred_vec[valid])
    )
  })

  list(
    blocks = folds,
    n_blocks = length(fold_ids),
    summary = cv_summary
  )
}

build_leaflet_style <- function(df, map_metric, cluster_filter = "All Counties") {
  is_lisa <- map_metric == "lisa_cluster"
  is_div <- map_metric %in% c("resid_rent", "resid_log")

  metric_titles <- c(
    lisa_cluster = "LISA Cluster",
    resid_log = "Log-Rent Residual",
    resid_rent = "Rent Residual ($)",
    observed_rent = "Observed Rent ($)",
    predicted_rent = "Predicted Rent ($)",
    rent_moe = "ACS Rent MOE ($)"
  )
  legend_title <- if (map_metric %in% names(metric_titles)) metric_titles[[map_metric]] else map_metric

  if (is_lisa) {
    clusters <- as.character(df$lisa_cluster)
    fill_cols <- unname(lisa_palette_map[clusters])
    fill_cols[is.na(fill_cols)] <- "#9e9e9e"
    present <- intersect(names(lisa_palette_map), unique(clusters))
    if (length(present) == 0) present <- "Not Significant"
    legend_spec <- list(
      type = "categorical",
      colors = unname(lisa_palette_map[present]),
      labels = present,
      title = legend_title
    )
  } else if (is_div) {
    vals <- as.numeric(df$active_value)
    finite_vals <- vals[is.finite(vals)]
    m_abs <- if (length(finite_vals) > 0) max(abs(finite_vals)) else 1
    if (!is.finite(m_abs) || m_abs == 0) m_abs <- 1
    domain <- c(-m_abs, m_abs)
    pal <- leaflet::colorNumeric("RdBu", domain = domain, reverse = TRUE, na.color = "#9e9e9e")
    fill_cols <- pal(vals)
    legend_spec <- list(
      type = "numeric",
      pal = pal,
      values = domain,
      title = legend_title
    )
  } else {
    vals <- as.numeric(df$active_value)
    finite_vals <- vals[is.finite(vals)]
    domain <- if (length(finite_vals) > 0) {
      rng <- range(finite_vals)
      if (rng[1] == rng[2]) rng + c(-1, 1) else rng
    } else {
      c(0, 1)
    }
    pal <- leaflet::colorNumeric("viridis", domain = domain, na.color = "#9e9e9e")
    fill_cols <- pal(vals)
    legend_spec <- list(
      type = "numeric",
      pal = pal,
      values = domain,
      title = legend_title
    )
  }

  matching_n <- if (cluster_filter == "All Counties") {
    nrow(df)
  } else {
    sum(as.character(df$lisa_cluster) == cluster_filter, na.rm = TRUE)
  }

  fill_opacity <- if (cluster_filter == "All Counties" || matching_n == 0) {
    rep(0.82, nrow(df))
  } else {
    ifelse(as.character(df$lisa_cluster) == cluster_filter, 0.90, 0.20)
  }

  list(
    fill_cols = fill_cols,
    fill_opacity = fill_opacity,
    legend = legend_spec,
    matching_n = matching_n
  )
}

summarize_lisa_counts <- function(lisa_vec) {
  levels_order <- c("High-High", "Low-Low", "High-Low", "Low-High", "Not Significant")
  n_total <- length(lisa_vec)
  counts <- vapply(levels_order, function(lvl) sum(lisa_vec == lvl, na.rm = TRUE), integer(1))
  pct <- if (n_total > 0) round(100 * counts / n_total, 1) else rep(0, length(levels_order))
  tibble::tibble(
    cluster = levels_order,
    counties = counts,
    share_pct = pct
  )
}

extract_impacts_table <- function(fit_obj, lw, model_label, R = 499) {
  imp_obj <- spatialreg::impacts(fit_obj, listw = lw, R = R)
  imp_sum <- summary(imp_obj, zstats = TRUE, short = TRUE)

  vars <- attr(imp_obj, "bnames")
  if (is.null(vars)) {
    vars <- rownames(imp_sum$res$direct)
  }

  tibble::tibble(
    model = model_label,
    variable = vars,
    direct = as.numeric(imp_sum$res$direct),
    direct_p = as.numeric(imp_sum$pzmat[, "Direct"]),
    indirect = as.numeric(imp_sum$res$indirect),
    indirect_p = as.numeric(imp_sum$pzmat[, "Indirect"]),
    total = as.numeric(imp_sum$res$total),
    total_p = as.numeric(imp_sum$pzmat[, "Total"])
  )
}

extract_lr_row <- function(unrestricted_fit, restricted_fit, comparison_label, null_hypothesis) {
  lr_obj <- spatialreg::LR.Sarlm(unrestricted_fit, restricted_fit)
  p_val <- as.numeric(lr_obj$p.value)
  decision <- dplyr::case_when(
    is.na(p_val) ~ "Unavailable",
    p_val < 0.05 ~ "Reject H0 (SDM preferred at 5%)",
    TRUE ~ "Fail to reject H0 (restricted adequate)"
  )
  tibble::tibble(
    comparison = comparison_label,
    null_restriction = null_hypothesis,
    logLik_SDM = as.numeric(lr_obj$estimate[1]),
    logLik_restricted = as.numeric(lr_obj$estimate[2]),
    lr_chisq = unname(as.numeric(lr_obj$statistic)),
    df = unname(as.numeric(lr_obj$parameter)),
    p_value = p_val,
    conclusion = decision
  )
}

build_rent_spatial_data <- function(state_code = "ID", year = 2024, alpha = 0.05, cv_folds = 5L) {
  acs_vars <- c(
    median_rent = "B25064_001",
    median_income = "B19013_001",
    median_home_value = "B25077_001",
    total_pop = "B01003_001",
    bachelors_plus = "B15003_022"
  )

  raw_sf <- tidycensus::get_acs(
    geography = "county",
    state = state_code,
    variables = acs_vars,
    year = year,
    survey = "acs5",
    output = "wide",
    geometry = TRUE,
    cb = TRUE
  )

  n_raw <- nrow(raw_sf)

  dat <- raw_sf %>%
    sf::st_transform(4326) %>%
    dplyr::transmute(
      GEOID,
      county = NAME,
      median_rent = median_rentE,
      rent_moe = median_rentM,
      median_income = median_incomeE,
      median_home_value = median_home_valueE,
      total_pop = total_popE,
      pct_bachelors = dplyr::if_else(total_popE > 0, 100 * bachelors_plusE / total_popE, NA_real_),
      log_median_rent = dplyr::if_else(!is.na(median_rentE) & median_rentE > 0, log(median_rentE), NA_real_),
      log_median_income = dplyr::if_else(!is.na(median_incomeE) & median_incomeE > 0, log(median_incomeE), NA_real_),
      log_home_value = dplyr::if_else(!is.na(median_home_valueE) & median_home_valueE > 0, log(median_home_valueE), NA_real_),
      geometry
    ) %>%
    tidyr::drop_na(
      median_rent, median_income, median_home_value, total_pop, pct_bachelors,
      log_median_rent, log_median_income, log_home_value
    )

  model_df <- sf::st_drop_geometry(dat)

  rec <- recipes::recipe(
    log_median_rent ~ log_median_income + log_home_value + pct_bachelors,
    data = model_df
  ) %>%
    recipes::step_impute_median(recipes::all_numeric_predictors()) %>%
    recipes::step_normalize(recipes::all_numeric_predictors())

  # Out-of-sample spatial block cross-validation (v-block k-means on county centroids)
  spatial_cv <- compute_spatial_cv_metrics(dat, rec, v = cv_folds, seed = 2026L)
  dat$spatial_block <- spatial_cv$blocks
  cv_lookup <- spatial_cv$summary

  get_cv_pair <- function(m_id) {
    row <- dplyr::filter(cv_lookup, model_id == m_id)
    if (nrow(row) == 0) {
      return(list(rmse = NA_real_, rsq = NA_real_))
    }
    list(rmse = row$cv_rmse_log[1], rsq = row$cv_rsq_log[1])
  }

  wf_set <- workflowsets::workflow_set(
    preproc = list(base = rec),
    models = list(
      lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"),
      rf = parsnip::rand_forest(trees = 300) %>%
        parsnip::set_engine("ranger", seed = 2026) %>%
        parsnip::set_mode("regression")
    )
  )

  coords_mat <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(dat)))
  nb_queen <- spdep::poly2nb(dat, queen = TRUE, snap = 1e-4)
  no_nb <- which(spdep::card(nb_queen) == 0)
  if (length(no_nb) > 0) {
    knn1_nb <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = 1))
    for (i in no_nb) nb_queen[[i]] <- knn1_nb[[i]]
  }
  lw_queen <- spdep::nb2listw(nb_queen, style = "W", zero.policy = TRUE)

  obs_diag <- compute_spatial_diagnostics(dat$median_rent, lw_queen, alpha)

  # 0. Pure Observed EDA Target (no model residuals)
  model_outputs <- list(
    observed_eda = list(
      pred_rent = dat$median_rent,
      resid_log = rep(0, nrow(dat)),
      resid_rent = rep(0, nrow(dat)),
      spatial_diag = obs_diag,
      summary = tibble::tibble(
        model = "Observed: median_rent (EDA)",
        spatial_param = NA_real_,
        aic = NA_real_,
        rmse_log = NA_real_,
        rsq_log = NA_real_,
        cv_rmse_log = NA_real_,
        cv_rsq_log = NA_real_,
        moran_i = obs_diag$moran_i,
        p_value = obs_diag$p_value
      )
    )
  )

  # 1. Non-spatial tidymodels workflows (OLS + Random Forest)
  wf_outputs <- purrr::map(wf_set$wflow_id, function(wf_id) {
    fitted_wf <- parsnip::fit(tune::extract_workflow(wf_set, id = wf_id), data = model_df)
    preds <- stats::predict(fitted_wf, new_data = model_df) %>% dplyr::pull(.pred)
    pred_rent <- exp(preds)
    resid_log <- model_df$log_median_rent - preds
    resid_rent <- model_df$median_rent - pred_rent
    res_diag <- compute_spatial_diagnostics(resid_log, lw_queen, alpha)
    cv_m <- get_cv_pair(wf_id)

    list(
      pred_rent = pred_rent,
      resid_log = resid_log,
      resid_rent = resid_rent,
      spatial_diag = res_diag,
      summary = tibble::tibble(
        model = wf_id,
        spatial_param = NA_real_,
        aic = if (wf_id == "base_lm") stats::AIC(workflows::extract_fit_engine(fitted_wf)) else NA_real_,
        rmse_log = yardstick::rmse_vec(model_df$log_median_rent, preds),
        rsq_log = yardstick::rsq_vec(model_df$log_median_rent, preds),
        cv_rmse_log = cv_m$rmse,
        cv_rsq_log = cv_m$rsq,
        moran_i = res_diag$moran_i,
        p_value = res_diag$p_value
      )
    )
  })
  names(wf_outputs) <- wf_set$wflow_id
  model_outputs <- c(model_outputs, wf_outputs)

  # Standardized predictors shared across spatialreg and nested OLS models
  prepped_rec <- recipes::prep(rec, training = model_df)
  baked_df <- recipes::bake(prepped_rec, new_data = model_df)
  spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors

  # OLS fit on identical standardized data for exact LR nesting vs. SAR/SEM/SDM
  ols_std_fit <- stats::lm(spatial_formula, data = baked_df)

  # 2. Spatial Lag Model (SAR: y = rho * W * y + X * beta + e)
  sar_fit <- spatialreg::lagsarlm(
    formula = spatial_formula,
    data = baked_df,
    listw = lw_queen,
    zero.policy = TRUE
  )
  sar_preds <- as.numeric(stats::fitted(sar_fit))
  sar_resid_log <- as.numeric(stats::residuals(sar_fit))
  sar_pred_rent <- exp(sar_preds)
  sar_resid_rent <- model_df$median_rent - sar_pred_rent
  sar_diag <- compute_spatial_diagnostics(sar_resid_log, lw_queen, alpha)
  sar_cv <- get_cv_pair("spatial_lag_sar")

  model_outputs[["spatial_lag_sar"]] <- list(
    pred_rent = sar_pred_rent,
    resid_log = sar_resid_log,
    resid_rent = sar_resid_rent,
    spatial_diag = sar_diag,
    summary = tibble::tibble(
      model = "spatial_lag_sar (rho)",
      spatial_param = unname(sar_fit$rho),
      aic = stats::AIC(sar_fit),
      rmse_log = yardstick::rmse_vec(model_df$log_median_rent, sar_preds),
      rsq_log = yardstick::rsq_vec(model_df$log_median_rent, sar_preds),
      cv_rmse_log = sar_cv$rmse,
      cv_rsq_log = sar_cv$rsq,
      moran_i = sar_diag$moran_i,
      p_value = sar_diag$p_value
    )
  )

  # 3. Spatial Durbin Model (SDM: y = rho * W * y + X * beta + W * X * theta + e)
  sdm_fit <- spatialreg::lagsarlm(
    formula = spatial_formula,
    data = baked_df,
    listw = lw_queen,
    Durbin = TRUE,
    zero.policy = TRUE
  )
  sdm_preds <- as.numeric(stats::fitted(sdm_fit))
  sdm_resid_log <- as.numeric(stats::residuals(sdm_fit))
  sdm_pred_rent <- exp(sdm_preds)
  sdm_resid_rent <- model_df$median_rent - sdm_pred_rent
  sdm_diag <- compute_spatial_diagnostics(sdm_resid_log, lw_queen, alpha)
  sdm_cv <- get_cv_pair("spatial_durbin_sdm")

  model_outputs[["spatial_durbin_sdm"]] <- list(
    pred_rent = sdm_pred_rent,
    resid_log = sdm_resid_log,
    resid_rent = sdm_resid_rent,
    spatial_diag = sdm_diag,
    summary = tibble::tibble(
      model = "spatial_durbin_sdm (rho)",
      spatial_param = unname(sdm_fit$rho),
      aic = stats::AIC(sdm_fit),
      rmse_log = yardstick::rmse_vec(model_df$log_median_rent, sdm_preds),
      rsq_log = yardstick::rsq_vec(model_df$log_median_rent, sdm_preds),
      cv_rmse_log = sdm_cv$rmse,
      cv_rsq_log = sdm_cv$rsq,
      moran_i = sdm_diag$moran_i,
      p_value = sdm_diag$p_value
    )
  )

  # 4. Spatial Error Model (SEM: y = X * beta + u, u = lambda * W * u + e)
  sem_fit <- spatialreg::errorsarlm(
    formula = spatial_formula,
    data = baked_df,
    listw = lw_queen,
    zero.policy = TRUE
  )
  sem_preds <- as.numeric(stats::fitted(sem_fit))
  sem_resid_log <- as.numeric(stats::residuals(sem_fit))
  sem_pred_rent <- exp(sem_preds)
  sem_resid_rent <- model_df$median_rent - sem_pred_rent
  sem_diag <- compute_spatial_diagnostics(sem_resid_log, lw_queen, alpha)
  sem_cv <- get_cv_pair("spatial_error_sem")

  model_outputs[["spatial_error_sem"]] <- list(
    pred_rent = sem_pred_rent,
    resid_log = sem_resid_log,
    resid_rent = sem_resid_rent,
    spatial_diag = sem_diag,
    summary = tibble::tibble(
      model = "spatial_error_sem (lambda)",
      spatial_param = unname(sem_fit$lambda),
      aic = stats::AIC(sem_fit),
      rmse_log = yardstick::rmse_vec(model_df$log_median_rent, sem_preds),
      rsq_log = yardstick::rsq_vec(model_df$log_median_rent, sem_preds),
      cv_rmse_log = sem_cv$rmse,
      cv_rsq_log = sem_cv$rsq,
      moran_i = sem_diag$moran_i,
      p_value = sem_diag$p_value
    )
  )

  # Likelihood-Ratio (LR.Sarlm) nesting tests: SDM vs. SAR, SDM vs. SEM, SDM vs. OLS
  lr_nesting_table <- dplyr::bind_rows(
    extract_lr_row(
      unrestricted_fit = sdm_fit,
      restricted_fit = sar_fit,
      comparison_label = "SDM vs. SAR",
      null_hypothesis = "theta = 0 (no spatial covariate lags WX)"
    ),
    extract_lr_row(
      unrestricted_fit = sdm_fit,
      restricted_fit = sem_fit,
      comparison_label = "SDM vs. SEM (Common Factor)",
      null_hypothesis = "theta + rho * beta = 0"
    ),
    extract_lr_row(
      unrestricted_fit = sdm_fit,
      restricted_fit = ols_std_fit,
      comparison_label = "SDM vs. OLS",
      null_hypothesis = "rho = 0 and theta = 0"
    )
  )

  # Direct, Indirect & Total Impacts (LeSage & Pace) for SDM and SAR
  set.seed(2026)
  impacts_tables <- list(
    spatial_durbin_sdm = extract_impacts_table(sdm_fit, lw_queen, "Spatial Durbin (SDM)", R = 499),
    spatial_lag_sar = extract_impacts_table(sar_fit, lw_queen, "Spatial Lag (SAR)", R = 499)
  )

  # Lagrange Multiplier (Rao's score) diagnostic tests from spdep on OLS residuals
  lm_tests <- spdep::lm.RStests(
    ols_std_fit,
    listw = lw_queen,
    test = c("LMerr", "LMlag", "RLMerr", "RLMlag", "SARMA"),
    zero.policy = TRUE
  )
  lm_test_table <- purrr::imap_dfr(lm_tests, function(tst, nm) {
    tibble::tibble(
      test = nm,
      statistic = unname(tst$statistic),
      df = unname(tst$parameter),
      p_value = tst$p.value
    )
  })

  moran_table <- purrr::map_dfr(model_outputs, "summary")

  state_full <- {
    idx <- match(state_code, state.abb)
    if (!is.na(idx)) state.name[idx] else if (state_code == "DC") "District of Columbia" else state_code
  }

  meta <- list(
    state_code = state_code,
    state_name = state_full,
    acs_year = year,
    n_raw = n_raw,
    n_complete = nrow(dat),
    n_bridged_islands = length(no_nb),
    n_cv_blocks = spatial_cv$n_blocks,
    median_rent_state = stats::median(dat$median_rent, na.rm = TRUE),
    median_moe_state = stats::median(dat$rent_moe, na.rm = TRUE)
  )

  list(
    spatial = dat,
    obs_diag = obs_diag,
    model_outputs = model_outputs,
    moran_table = moran_table,
    lr_nesting_table = lr_nesting_table,
    lm_test_table = lm_test_table,
    impacts_tables = impacts_tables,
    meta = meta
  )
}

ui <- bslib::page_sidebar(
  title = "ACS Rent: Spatial EDA, LISA & Spatial Econometrics",
  sidebar = bslib::sidebar(
    shiny::textInput("state_code", "State postal code", value = "ID"),
    shiny::numericInput("acs_year", "ACS 5-year end year", value = 2024, min = 2015, max = 2025, step = 1),
    shiny::selectInput(
      "model_id",
      "Diagnostic target / model",
      choices = c(
        "Observed Rent (Pure EDA)" = "observed_eda",
        "Spatial Durbin SDM (Durbin = TRUE)" = "spatial_durbin_sdm",
        "Spatial Lag SAR (lagsarlm)" = "spatial_lag_sar",
        "Spatial Error SEM (errorsarlm)" = "spatial_error_sem",
        "OLS Baseline (base_lm)" = "base_lm",
        "Random Forest (base_rf)" = "base_rf"
      ),
      selected = "observed_eda"
    ),
    shiny::selectInput(
      "map_metric",
      "Map layer",
      choices = c(
        "LISA Cluster (Local Moran I)" = "lisa_cluster",
        "Observed Median Rent ($)" = "observed_rent",
        "ACS Rent Margin of Error ($)" = "rent_moe",
        "Residual: Log Rent" = "resid_log",
        "Residual: Observed - Predicted ($)" = "resid_rent",
        "Predicted Median Rent ($)" = "predicted_rent"
      ),
      selected = "lisa_cluster"
    ),
    shiny::sliderInput("lisa_alpha", "Local Moran I alpha", min = 0.01, max = 0.10, value = 0.05, step = 0.01),
    shiny::sliderInput("cv_folds", "Spatial CV blocks (k)", min = 3, max = 10, value = 5, step = 1),
    shiny::selectInput(
      "cluster_filter",
      "Highlight LISA cluster",
      choices = c("All Counties", "High-High", "Low-Low", "High-Low", "Low-High", "Not Significant"),
      selected = "All Counties"
    ),
    shiny::actionButton("run_btn", "Load / Refresh Data", class = "btn-primary w-100"),
    shiny::hr(),
    bslib::card(
      bslib::card_header("LISA Cluster Counts"),
      shiny::tableOutput("lisa_counts_table")
    )
  ),
  shiny::uiOutput("status_banner"),
  bslib::layout_columns(
    col_widths = c(7, 5),
    bslib::card(
      bslib::card_header("County Choropleth Map"),
      leaflet::leafletOutput("rent_map", height = "460px")
    ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Moran & Model Comparison",
        shiny::plotOutput("moran_scatter", height = "235px"),
        bslib::card_header("In-Sample Fit, Spatial Block CV (Out-of-Sample) & Moran's I"),
        shiny::tableOutput("diagnostics_table")
      ),
      bslib::nav_panel(
        "LR Nesting (SDM vs SAR/SEM)",
        bslib::card_header("Likelihood-Ratio Tests (spatialreg::LR.Sarlm)"),
        shiny::tableOutput("lr_nesting_table")
      ),
      bslib::nav_panel(
        "Direct / Indirect Impacts",
        bslib::card_header("Spatial Spillover Decomposition (spatialreg::impacts)"),
        shiny::selectInput(
          "impacts_model",
          "Impacts model",
          choices = c(
            "Spatial Durbin Model (SDM)" = "spatial_durbin_sdm",
            "Spatial Lag Model (SAR)" = "spatial_lag_sar"
          ),
          selected = "spatial_durbin_sdm"
        ),
        shiny::tableOutput("impacts_table")
      ),
      bslib::nav_panel(
        "LM Specification Tests",
        bslib::card_header("spdep::lm.RStests() on OLS Residuals"),
        shiny::tableOutput("lm_tests_table")
      ),
      bslib::nav_panel(
        "Observed vs. Predicted",
        shiny::plotOutput("pred_plot", height = "380px")
      )
    )
  ),
  bslib::card(
    bslib::card_header("County Local Moran I (LISA) Inspection"),
    shiny::tableOutput("lisa_table")
  )
)

server <- function(input, output, session) {
  bundle <- shiny::eventReactive(input$run_btn, {
    shiny::req(nzchar(trimws(input$state_code)))
    build_rent_spatial_data(
      toupper(trimws(input$state_code)),
      input$acs_year,
      input$lisa_alpha,
      cv_folds = as.integer(input$cv_folds)
    )
  }, ignoreNULL = FALSE)

  mapped_sf <- shiny::reactive({
    b <- bundle()
    shiny::req(input$model_id %in% names(b$model_outputs))
    m_out <- b$model_outputs[[input$model_id]]
    sp_diag <- m_out$spatial_diag
    lisa_c <- classify_lisa(sp_diag$z, sp_diag$lag_z, sp_diag$lisa_p, input$lisa_alpha)

    df <- b$spatial %>%
      dplyr::mutate(
        predicted_rent = m_out$pred_rent,
        resid_rent = m_out$resid_rent,
        resid_log = m_out$resid_log,
        z_resid = sp_diag$z,
        lag_z_resid = sp_diag$lag_z,
        lisa_i = sp_diag$lisa_i,
        lisa_z = sp_diag$lisa_z,
        lisa_p = sp_diag$lisa_p,
        lisa_cluster = lisa_c
      )

    val <- switch(
      input$map_metric,
      observed_rent = df$median_rent,
      rent_moe = df$rent_moe,
      predicted_rent = df$predicted_rent,
      resid_rent = df$resid_rent,
      resid_log = df$resid_log,
      lisa_cluster = df$lisa_cluster
    )
    df %>% dplyr::mutate(active_value = val)
  })

  output$status_banner <- shiny::renderUI({
    b <- bundle()
    m <- b$meta
    df <- sf::st_drop_geometry(mapped_sf())
    style_info <- build_leaflet_style(df, input$map_metric, input$cluster_filter)

    weights_note <- if (m$n_bridged_islands > 0) {
      sprintf("Queen contiguity + k=1 nearest-neighbor bridge for %d island county(ies)", m$n_bridged_islands)
    } else {
      "Queen contiguity (style = W)"
    }

    filter_note <- if (input$cluster_filter == "All Counties") {
      "Showing all counties"
    } else if (style_info$matching_n == 0) {
      sprintf("Filter '%s' matched 0 counties at alpha = %.2f (showing full map)", input$cluster_filter, input$lisa_alpha)
    } else {
      sprintf("Highlighting %d '%s' county(ies) at alpha = %.2f", style_info$matching_n, input$cluster_filter, input$lisa_alpha)
    }

    bslib::card(
      class = "mb-2 bg-light border-0",
      bslib::card_body(
        class = "py-2 px-3 small",
        shiny::HTML(sprintf(
          "<strong>Dataset:</strong> %s (%s) &bull; <strong>ACS Vintage:</strong> %d&ndash;%d 5-Year (%d/%d counties complete) &bull; <strong>Median Rent:</strong> $%s (median MOE &plusmn;$%s)<br/><strong>Weights:</strong> %s &bull; <strong>Spatial CV:</strong> %d geographic blocks &bull; <strong>Selection:</strong> %s",
          m$state_name,
          m$state_code,
          m$acs_year - 4L,
          m$acs_year,
          m$n_complete,
          m$n_raw,
          format(round(m$median_rent_state), big.mark = ","),
          format(round(m$median_moe_state), big.mark = ","),
          weights_note,
          m$n_cv_blocks,
          filter_note
        ))
      )
    )
  })

  output$lisa_counts_table <- shiny::renderTable({
    df <- sf::st_drop_geometry(mapped_sf())
    summarize_lisa_counts(df$lisa_cluster)
  }, digits = 1)

  output$rent_map <- leaflet::renderLeaflet({
    df <- mapped_sf()
    style_info <- build_leaflet_style(df, input$map_metric, input$cluster_filter)

    pop <- sprintf(
      "<strong>%s</strong> (Block %d)<br/>LISA: <strong>%s</strong> (I=%.3f, p=%.4f)<br/>z=%.2f | Lag z=%.2f<br/>Obs Rent: $%s (&plusmn;$%s MOE)<br/>Pred: $%s | Resid: $%s",
      df$county,
      df$spatial_block,
      df$lisa_cluster,
      df$lisa_i,
      df$lisa_p,
      df$z_resid,
      df$lag_z_resid,
      format(round(df$median_rent), big.mark = ","),
      format(round(df$rent_moe), big.mark = ","),
      format(round(df$predicted_rent), big.mark = ","),
      format(round(df$resid_rent), big.mark = ",")
    )

    m <- leaflet::leaflet(df) %>%
      leaflet::addTiles() %>%
      leaflet::addPolygons(
        fillColor = style_info$fill_cols,
        fillOpacity = style_info$fill_opacity,
        color = "#444444",
        weight = 1,
        popup = pop,
        highlightOptions = leaflet::highlightOptions(weight = 2.5, color = "#111111", bringToFront = TRUE)
      )

    if (style_info$legend$type == "categorical") {
      m %>% leaflet::addLegend(
        colors = style_info$legend$colors,
        labels = style_info$legend$labels,
        opacity = 0.85,
        title = style_info$legend$title
      )
    } else {
      m %>% leaflet::addLegend(
        pal = style_info$legend$pal,
        values = style_info$legend$values,
        opacity = 0.85,
        title = style_info$legend$title
      )
    }
  })

  output$moran_scatter <- shiny::renderPlot({
    df <- sf::st_drop_geometry(mapped_sf())
    m_info <- bundle()$model_outputs[[input$model_id]]$spatial_diag
    pt_cols <- unname(lisa_palette_map[as.character(df$lisa_cluster)])
    pt_cex <- if (input$cluster_filter == "All Counties") rep(1.2, nrow(df)) else ifelse(df$lisa_cluster == input$cluster_filter, 1.5, 0.8)
    x_lab <- if (input$model_id == "observed_eda") {
      "Std. Observed Median Rent (z)"
    } else {
      "Std. Log-Rent Residual (z)"
    }

    op <- graphics::par(mar = c(3.8, 3.8, 2.2, 0.8), mgp = c(2.2, 0.7, 0))
    on.exit(graphics::par(op), add = TRUE)

    plot(
      df$z_resid,
      df$lag_z_resid,
      xlim = range(c(df$z_resid, -3, 3), na.rm = TRUE),
      ylim = range(c(df$lag_z_resid, -3, 3), na.rm = TRUE),
      xlab = x_lab,
      ylab = "Spatial Lag (Wz)",
      pch = 19,
      cex = pt_cex,
      col = pt_cols,
      cex.main = 0.95,
      main = sprintf("Moran (%s): I=%.3f, p=%.4f", input$model_id, m_info$moran_i, m_info$p_value)
    )
    abline(h = 0, v = 0, lty = 3, col = "gray50")
    if (stats::sd(df$z_resid, na.rm = TRUE) > 0) {
      abline(stats::lm(lag_z_resid ~ z_resid, data = df), lwd = 2, col = "#1b1b1b")
    }
    legend(
      "topleft",
      legend = c("High-High", "Low-Low", "High-Low", "Low-High", "Not Sig."),
      col = unname(lisa_palette_map[c("High-High", "Low-Low", "High-Low", "Low-High", "Not Significant")]),
      pch = 19,
      bty = "n",
      cex = 0.75
    )
  }, res = 96)

  output$pred_plot <- shiny::renderPlot({
    df <- sf::st_drop_geometry(mapped_sf())
    rng <- range(c(df$median_rent, df$predicted_rent), na.rm = TRUE)
    op <- graphics::par(mar = c(3.8, 4.0, 1.5, 0.8), mgp = c(2.4, 0.7, 0))
    on.exit(graphics::par(op), add = TRUE)
    plot(df$predicted_rent, df$median_rent, xlim = rng, ylim = rng, xlab = "Predicted Median Rent ($)", ylab = "Observed Median Rent ($)", pch = 19, col = "#1f78b4")
    abline(0, 1, lty = 2, col = "firebrick")
  }, res = 96)

  output$diagnostics_table <- shiny::renderTable({
    bundle()$moran_table
  }, digits = 4)

  output$lr_nesting_table <- shiny::renderTable({
    bundle()$lr_nesting_table
  }, digits = 4)

  output$impacts_table <- shiny::renderTable({
    shiny::req(input$impacts_model %in% names(bundle()$impacts_tables))
    bundle()$impacts_tables[[input$impacts_model]]
  }, digits = 4)

  output$lm_tests_table <- shiny::renderTable({
    bundle()$lm_test_table
  }, digits = 4)

  output$lisa_table <- shiny::renderTable({
    df <- sf::st_drop_geometry(mapped_sf())
    if (input$cluster_filter != "All Counties") {
      df <- dplyr::filter(df, lisa_cluster == input$cluster_filter)
    }
    df %>%
      dplyr::arrange(dplyr::desc(abs(lisa_i))) %>%
      dplyr::select(county, spatial_block, lisa_cluster, lisa_i, lisa_p, z_resid, lag_z_resid, median_rent, rent_moe, predicted_rent, resid_rent) %>%
      utils::head(15)
  }, digits = 4)
}

shiny::shinyApp(ui = ui, server = server)
