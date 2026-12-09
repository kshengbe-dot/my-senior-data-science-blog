library(shiny)
library(bslib)
library(tidycensus)
library(sf)
library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(recipes)
library(rsample)
library(parsnip)
library(workflows)
library(workflowsets)
library(tune)
library(dials)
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

# Major Idaho higher-education & international student county hubs
idaho_campus_hubs <- tibble::tibble(
  GEOID = c("16065", "16057", "16001", "16027", "16005", "16083", "16055"),
  campus_hub = c(
    "BYU-Idaho (Rexburg)",
    "Univ. of Idaho (Moscow)",
    "Boise State Univ. (Boise)",
    "College of Idaho / CWI (Nampa-Caldwell)",
    "Idaho State Univ. (Pocatello)",
    "College of Southern Idaho (Twin Falls)",
    "North Idaho College (Coeur d'Alene)"
  )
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

predict_sar_oof <- function(sar_fit, test_baked, formula_obj) {
  X_te <- stats::model.matrix(formula_obj, data = test_baked)
  beta_hat <- stats::coef(sar_fit)
  beta_vec <- beta_hat[colnames(X_te)]
  rho_hat <- as.numeric(sar_fit$rho)
  if (!is.finite(rho_hat) || abs(rho_hat) >= 0.999) {
    rho_hat <- 0
  }
  as.numeric(X_te %*% beta_vec) / (1 - rho_hat)
}

predict_sdm_oof <- function(sdm_fit, all_baked, lw_full, train_idx, test_idx, formula_obj) {
  X_all <- stats::model.matrix(formula_obj, data = all_baked)
  pred_cols <- setdiff(colnames(X_all), "(Intercept)")

  W_mat <- spdep::listw2mat(lw_full)
  W_tt <- W_mat[test_idx, test_idx, drop = FALSE]
  row_sums <- rowSums(W_tt)
  W_tt_norm <- sweep(W_tt, 1, ifelse(row_sums > 0, row_sums, 1), "/")
  W_tt_norm[row_sums == 0, ] <- 0

  X_te <- X_all[test_idx, , drop = FALSE]
  WX_te <- W_tt_norm %*% X_te[, pred_cols, drop = FALSE]
  colnames(WX_te) <- paste0("lag.", pred_cols)

  b_all <- stats::coef(sdm_fit)
  b_x <- b_all[colnames(X_te)]
  b_wx <- b_all[colnames(WX_te)]
  b_wx[is.na(b_wx)] <- 0

  rho_hat <- as.numeric(sdm_fit$rho)
  if (!is.finite(rho_hat) || abs(rho_hat) >= 0.999) {
    rho_hat <- 0
  }

  linear_part <- as.numeric(X_te %*% b_x + WX_te %*% b_wx)
  linear_part / (1 - rho_hat)
}

predict_sem_oof <- function(sem_fit, test_baked, formula_obj) {
  X_te <- stats::model.matrix(formula_obj, data = test_baked)
  beta_hat <- stats::coef(sem_fit)
  beta_vec <- beta_hat[colnames(X_te)]
  as.numeric(X_te %*% beta_vec)
}

run_milestone3_pipeline <- function(dat_sf, rec_base, rec_eng, lw_full, v = 5L, seed = 2026L) {
  coords_mat <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(dat_sf)))
  folds <- assign_spatial_blocks(coords_mat, v = v, seed = seed)
  fold_ids <- sort(unique(folds))
  n <- nrow(dat_sf)
  model_df <- sf::st_drop_geometry(dat_sf)
  model_df$spatial_block <- folds

  splits_list <- purrr::map(fold_ids, function(b_id) {
    rsample::make_splits(
      list(
        analysis = which(folds != b_id),
        assessment = which(folds == b_id)
      ),
      data = model_df
    )
  })
  spatial_rset <- rsample::manual_rset(
    splits = splits_list,
    ids = sprintf("Block_%d", fold_ids)
  )

  rf_tune_spec <- parsnip::rand_forest(
    mtry = tune::tune(),
    min_n = tune::tune(),
    trees = 350
  ) %>%
    parsnip::set_engine("ranger", seed = seed) %>%
    parsnip::set_mode("regression")

  wf_tune_set <- workflowsets::workflow_set(
    preproc = list(base = rec_base, eng_spatial = rec_eng),
    models = list(
      lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"),
      rf = rf_tune_spec
    ),
    cross = TRUE
  ) %>%
    workflowsets::option_add(
      grid = tidyr::crossing(mtry = c(1L, 2L, 3L), min_n = c(2L, 5L, 8L)),
      id = "base_rf"
    ) %>%
    workflowsets::option_add(
      grid = tidyr::crossing(mtry = c(2L, 4L, 6L, 9L, 12L), min_n = c(2L, 5L, 8L)),
      id = "eng_spatial_rf"
    )

  set.seed(seed)
  tuned_res <- wf_tune_set %>%
    workflowsets::workflow_map(
      fn = "tune_grid",
      resamples = spatial_rset,
      metrics = yardstick::metric_set(yardstick::rmse, yardstick::mae, yardstick::rsq),
      verbose = FALSE
    )

  tuning_leaderboard <- workflowsets::rank_results(
    tuned_res,
    rank_metric = "rmse",
    select_best = TRUE
  ) %>%
    dplyr::filter(.metric %in% c("rmse", "rsq")) %>%
    dplyr::select(wflow_id, model, .config, .metric, mean, std_err) %>%
    tidyr::pivot_wider(names_from = .metric, values_from = c(mean, std_err)) %>%
    dplyr::arrange(mean_rmse)

  best_base_rf_params <- tune::select_best(
    workflowsets::extract_workflow_set_result(tuned_res, id = "base_rf"),
    metric = "rmse"
  )
  best_eng_rf_params <- tune::select_best(
    workflowsets::extract_workflow_set_result(tuned_res, id = "eng_spatial_rf"),
    metric = "rmse"
  )

  final_base_rf_wf <- tune::finalize_workflow(
    tune::extract_workflow(wf_tune_set, id = "base_rf"),
    best_base_rf_params
  )
  final_eng_rf_wf <- tune::finalize_workflow(
    tune::extract_workflow(wf_tune_set, id = "eng_spatial_rf"),
    best_eng_rf_params
  )
  final_base_lm_wf <- tune::extract_workflow(wf_tune_set, id = "base_lm")
  final_eng_lm_wf <- tune::extract_workflow(wf_tune_set, id = "eng_spatial_lm")

  model_names <- c(
    "base_lm",
    "base_rf_tuned",
    "eng_spatial_lm",
    "eng_spatial_rf_tuned",
    "spatial_lag_sar",
    "spatial_durbin_sdm",
    "spatial_error_sem"
  )
  oof_preds <- lapply(model_names, function(x) rep(NA_real_, n))
  names(oof_preds) <- model_names

  spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors

  for (fid in fold_ids) {
    test_idx <- which(folds == fid)
    train_idx <- which(folds != fid)
    if (length(train_idx) < 8L || length(test_idx) == 0L) {
      next
    }

    train_df <- model_df[train_idx, , drop = FALSE]
    test_df <- model_df[test_idx, , drop = FALSE]

    oof_preds[["base_lm"]][test_idx] <- stats::predict(
      parsnip::fit(final_base_lm_wf, data = train_df), new_data = test_df
    )$.pred
    oof_preds[["base_rf_tuned"]][test_idx] <- stats::predict(
      parsnip::fit(final_base_rf_wf, data = train_df), new_data = test_df
    )$.pred
    oof_preds[["eng_spatial_lm"]][test_idx] <- stats::predict(
      parsnip::fit(final_eng_lm_wf, data = train_df), new_data = test_df
    )$.pred
    oof_preds[["eng_spatial_rf_tuned"]][test_idx] <- stats::predict(
      parsnip::fit(final_eng_rf_wf, data = train_df), new_data = test_df
    )$.pred

    prepped_fold <- recipes::prep(rec_base, training = train_df)
    train_baked <- recipes::bake(prepped_fold, new_data = train_df)
    test_baked <- recipes::bake(prepped_fold, new_data = test_df)
    all_baked <- recipes::bake(prepped_fold, new_data = model_df)

    lw_train <- build_queen_listw(dat_sf[train_idx, ])
    if (is.null(lw_train)) {
      next
    }

    sar_fold <- tryCatch(
      spatialreg::lagsarlm(spatial_formula, data = train_baked, listw = lw_train, zero.policy = TRUE),
      error = function(e) NULL
    )
    if (!is.null(sar_fold)) {
      oof_preds[["spatial_lag_sar"]][test_idx] <- predict_sar_oof(sar_fold, test_baked, spatial_formula)
    }

    sdm_fold <- tryCatch(
      spatialreg::lagsarlm(spatial_formula, data = train_baked, listw = lw_train, Durbin = TRUE, zero.policy = TRUE),
      error = function(e) NULL
    )
    if (!is.null(sdm_fold)) {
      oof_preds[["spatial_durbin_sdm"]][test_idx] <- predict_sdm_oof(
        sdm_fold, all_baked, lw_full, train_idx, test_idx, spatial_formula
      )
    }

    sem_fold <- tryCatch(
      spatialreg::errorsarlm(spatial_formula, data = train_baked, listw = lw_train, zero.policy = TRUE),
      error = function(e) NULL
    )
    if (!is.null(sem_fold)) {
      oof_preds[["spatial_error_sem"]][test_idx] <- predict_sem_oof(sem_fold, test_baked, spatial_formula)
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
    summary = cv_summary,
    tuning_leaderboard = tuning_leaderboard,
    final_workflows = list(
      base_lm = final_base_lm_wf,
      base_rf_tuned = final_base_rf_wf,
      eng_spatial_lm = final_eng_lm_wf,
      eng_spatial_rf_tuned = final_eng_rf_wf
    ),
    best_params = list(
      base_rf = best_base_rf_params,
      eng_spatial_rf = best_eng_rf_params
    )
  )
}

build_leaflet_style <- function(df, map_metric, filter_mode = "All Idaho Counties") {
  is_lisa <- map_metric == "lisa_cluster"
  is_div <- map_metric %in% c("resid_rent", "resid_log")

  metric_titles <- c(
    lisa_cluster = "LISA Cluster",
    observed_rent = "Observed Rent ($/mo)",
    rent_burden_pct = "Rent Share of Income (%)",
    college_enrolled_pct = "College Enrollment Share (%)",
    foreign_born_pct = "International / Foreign-Born (%)",
    renter_share_pct = "Renter-Occupied Units (%)",
    rent_moe = "ACS Rent MOE ($)",
    resid_log = "Log-Rent Residual",
    resid_rent = "Rent Residual ($)",
    predicted_rent = "Predicted Rent ($/mo)"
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

  is_match <- if (filter_mode == "All Idaho Counties") {
    rep(TRUE, nrow(df))
  } else if (filter_mode == "Idaho University & College Hubs") {
    df$is_campus_hub
  } else {
    as.character(df$lisa_cluster) == filter_mode
  }

  matching_n <- sum(is_match, na.rm = TRUE)
  fill_opacity <- if (filter_mode == "All Idaho Counties" || matching_n == 0) {
    rep(0.84, nrow(df))
  } else {
    ifelse(is_match, 0.92, 0.18)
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

build_idaho_student_rent_data <- function(year = 2024, alpha = 0.05, cv_folds = 5L) {
  # ACS 5-year variables tailored to Idaho student & international student rental markets
  acs_vars <- c(
    median_rent = "B25064_001",        # Median gross rent ($)
    median_income = "B19013_001",      # Median household income ($)
    median_home_value = "B25077_001",  # Median owner-occupied home value ($)
    total_pop = "B01003_001",          # Total population
    bachelors_plus = "B15003_022",     # Bachelor's degree attainment (25+)
    college_undergrad = "B14001_008",  # Enrolled in college, undergraduate
    college_grad = "B14001_009",       # Enrolled in graduate or professional school
    foreign_born = "B05002_013",       # Foreign-born population (international residents/students)
    non_citizen = "B05001_006",        # Non-U.S. citizen population (F-1/J-1/H-1B/visa holders)
    renter_occ = "B25003_003",         # Renter-occupied housing units
    tenure_total = "B25003_001"        # Total occupied housing units
  )

  raw_sf <- tidycensus::get_acs(
    geography = "county",
    state = "ID",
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
    dplyr::left_join(idaho_campus_hubs, by = "GEOID") %>%
    dplyr::transmute(
      GEOID,
      county = gsub(", Idaho$", "", NAME),
      campus_hub = dplyr::coalesce(campus_hub, "Non-hub Idaho county"),
      is_campus_hub = !is.na(campus_hub) & campus_hub != "Non-hub Idaho county",
      median_rent = median_rentE,
      rent_moe = median_rentM,
      annual_rent_est = 12 * median_rentE,
      median_income = median_incomeE,
      rent_burden_pct = dplyr::if_else(median_incomeE > 0, 100 * (12 * median_rentE) / median_incomeE, NA_real_),
      median_home_value = median_home_valueE,
      total_pop = total_popE,
      pct_bachelors = dplyr::if_else(total_popE > 0, 100 * bachelors_plusE / total_popE, NA_real_),
      college_enrolled_pct = dplyr::if_else(total_popE > 0, 100 * (college_undergradE + college_gradE) / total_popE, NA_real_),
      foreign_born_pct = dplyr::if_else(total_popE > 0, 100 * foreign_bornE / total_popE, NA_real_),
      non_citizen_pct = dplyr::if_else(total_popE > 0, 100 * non_citizenE / total_popE, NA_real_),
      renter_share_pct = dplyr::if_else(tenure_totalE > 0, 100 * renter_occE / tenure_totalE, NA_real_),
      log_median_rent = dplyr::if_else(!is.na(median_rentE) & median_rentE > 0, log(median_rentE), NA_real_),
      log_median_income = dplyr::if_else(!is.na(median_incomeE) & median_incomeE > 0, log(median_incomeE), NA_real_),
      log_home_value = dplyr::if_else(!is.na(median_home_valueE) & median_home_valueE > 0, log(median_home_valueE), NA_real_),
      log_pop = dplyr::if_else(!is.na(total_popE) & total_popE > 0, log(total_popE), NA_real_),
      value_to_income_ratio = median_home_valueE / median_incomeE,
      edu_income_interact = (pct_bachelors / 100) * log_median_income,
      geometry
    ) %>%
    tidyr::drop_na(
      median_rent, median_income, median_home_value, total_pop, pct_bachelors,
      college_enrolled_pct, foreign_born_pct, non_citizen_pct, renter_share_pct,
      log_median_rent, log_median_income, log_home_value, log_pop,
      value_to_income_ratio, edu_income_interact
    )

  coords_mat <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(dat)))
  nb_queen <- spdep::poly2nb(dat, queen = TRUE, snap = 1e-4)
  no_nb <- which(spdep::card(nb_queen) == 0)
  if (length(no_nb) > 0) {
    knn1_nb <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = 1))
    for (i in no_nb) nb_queen[[i]] <- knn1_nb[[i]]
  }
  lw_queen <- spdep::nb2listw(nb_queen, style = "W", zero.policy = TRUE)

  # Exogenous spatial covariate lags (WX) across neighboring Idaho counties
  dat <- dat %>%
    dplyr::mutate(
      wx_log_income = as.numeric(spdep::lag.listw(lw_queen, log_median_income, zero.policy = TRUE)),
      wx_log_home_value = as.numeric(spdep::lag.listw(lw_queen, log_home_value, zero.policy = TRUE)),
      wx_pct_bachelors = as.numeric(spdep::lag.listw(lw_queen, pct_bachelors, zero.policy = TRUE))
    )

  model_df <- sf::st_drop_geometry(dat)

  rec_base <- recipes::recipe(
    log_median_rent ~ log_median_income + log_home_value + pct_bachelors,
    data = model_df
  ) %>%
    recipes::step_impute_median(recipes::all_numeric_predictors()) %>%
    recipes::step_zv(recipes::all_predictors()) %>%
    recipes::step_normalize(recipes::all_numeric_predictors())

  # Engineered recipe including Idaho student enrollment, international/foreign-born share, renter share & spatial lags (WX)
  rec_eng <- recipes::recipe(
    log_median_rent ~ log_median_income + log_home_value + pct_bachelors +
      log_pop + value_to_income_ratio + edu_income_interact +
      college_enrolled_pct + foreign_born_pct + renter_share_pct +
      wx_log_income + wx_log_home_value + wx_pct_bachelors,
    data = model_df
  ) %>%
    recipes::step_impute_median(recipes::all_numeric_predictors()) %>%
    recipes::step_zv(recipes::all_predictors()) %>%
    recipes::step_normalize(recipes::all_numeric_predictors())

  m3_res <- run_milestone3_pipeline(dat, rec_base, rec_eng, lw_queen, v = cv_folds, seed = 2026L)
  dat$spatial_block <- m3_res$blocks
  cv_lookup <- m3_res$summary

  get_cv_pair <- function(m_id) {
    row <- dplyr::filter(cv_lookup, model_id == m_id)
    if (nrow(row) == 0) {
      return(list(rmse = NA_real_, rsq = NA_real_))
    }
    list(rmse = row$cv_rmse_log[1], rsq = row$cv_rsq_log[1])
  }

  obs_diag <- compute_spatial_diagnostics(dat$median_rent, lw_queen, alpha)

  model_outputs <- list(
    observed_eda = list(
      pred_rent = dat$median_rent,
      resid_log = rep(0, nrow(dat)),
      resid_rent = rep(0, nrow(dat)),
      spatial_diag = obs_diag,
      summary = tibble::tibble(
        model = "Observed: Idaho median_rent (EDA)",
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

  wf_labels <- c(
    base_lm = "base_lm (Core ACS)",
    base_rf_tuned = sprintf(
      "base_rf_tuned (mtry=%d, min_n=%d)",
      m3_res$best_params$base_rf$mtry,
      m3_res$best_params$base_rf$min_n
    ),
    eng_spatial_lm = "eng_idaho_student_lm (+Student, Intl & WX)",
    eng_spatial_rf_tuned = sprintf(
      "eng_idaho_student_rf (mtry=%d, min_n=%d)",
      m3_res$best_params$eng_spatial_rf$mtry,
      m3_res$best_params$eng_spatial_rf$min_n
    )
  )

  wf_outputs <- purrr::imap(m3_res$final_workflows, function(wf_obj, wf_key) {
    fitted_wf <- parsnip::fit(wf_obj, data = model_df)
    preds <- stats::predict(fitted_wf, new_data = model_df) %>% dplyr::pull(.pred)
    pred_rent <- exp(preds)
    resid_log <- model_df$log_median_rent - preds
    resid_rent <- model_df$median_rent - pred_rent
    res_diag <- compute_spatial_diagnostics(resid_log, lw_queen, alpha)
    cv_m <- get_cv_pair(wf_key)

    aic_val <- if (grepl("_lm$", wf_key)) {
      stats::AIC(workflows::extract_fit_engine(fitted_wf))
    } else {
      NA_real_
    }

    list(
      pred_rent = pred_rent,
      resid_log = resid_log,
      resid_rent = resid_rent,
      spatial_diag = res_diag,
      summary = tibble::tibble(
        model = wf_labels[[wf_key]],
        spatial_param = NA_real_,
        aic = aic_val,
        rmse_log = yardstick::rmse_vec(model_df$log_median_rent, preds),
        rsq_log = yardstick::rsq_vec(model_df$log_median_rent, preds),
        cv_rmse_log = cv_m$rmse,
        cv_rsq_log = cv_m$rsq,
        moran_i = res_diag$moran_i,
        p_value = res_diag$p_value
      )
    )
  })
  model_outputs <- c(model_outputs, wf_outputs)

  prepped_rec <- recipes::prep(rec_base, training = model_df)
  baked_df <- recipes::bake(prepped_rec, new_data = model_df)
  spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors

  ols_std_fit <- stats::lm(spatial_formula, data = baked_df)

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

  set.seed(2026)
  impacts_tables <- list(
    spatial_durbin_sdm = extract_impacts_table(sdm_fit, lw_queen, "Spatial Durbin (SDM)", R = 499),
    spatial_lag_sar = extract_impacts_table(sar_fit, lw_queen, "Spatial Lag (SAR)", R = 499)
  )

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

  campus_summary_table <- dat %>%
    sf::st_drop_geometry() %>%
    dplyr::filter(is_campus_hub) %>%
    dplyr::arrange(dplyr::desc(college_enrolled_pct)) %>%
    dplyr::transmute(
      county,
      campus_hub,
      median_rent_mo = median_rent,
      annual_rent_est,
      rent_burden_pct,
      college_enrolled_pct,
      foreign_born_pct,
      non_citizen_pct,
      renter_share_pct
    )

  meta <- list(
    acs_year = year,
    n_raw = n_raw,
    n_complete = nrow(dat),
    n_bridged_islands = length(no_nb),
    n_cv_blocks = m3_res$n_blocks,
    median_rent_idaho = stats::median(dat$median_rent, na.rm = TRUE),
    median_moe_idaho = stats::median(dat$rent_moe, na.rm = TRUE),
    madison_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16065")$median_rent[1],
    latah_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16057")$median_rent[1],
    ada_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16001")$median_rent[1]
  )

  list(
    spatial = dat,
    obs_diag = obs_diag,
    model_outputs = model_outputs,
    moran_table = moran_table,
    tuning_leaderboard = m3_res$tuning_leaderboard,
    lr_nesting_table = lr_nesting_table,
    lm_test_table = lm_test_table,
    impacts_tables = impacts_tables,
    campus_summary_table = campus_summary_table,
    meta = meta
  )
}

ui <- bslib::page_sidebar(
  title = "Idaho Student & International Housing Rent Analytics (All 44 Counties)",
  sidebar = bslib::sidebar(
    shiny::div(
      class = "p-2 mb-2 rounded bg-primary-subtle border border-primary-subtle small",
      shiny::HTML("<strong>Scope: State of Idaho (FIPS 16)</strong><br/>Built for Idaho college students &amp; international F-1/J-1 students planning off-campus housing budgets across Rexburg, Moscow, Boise, Pocatello, Nampa &amp; Twin Falls.")
    ),
    shiny::numericInput("acs_year", "Idaho ACS 5-year end year", value = 2024, min = 2015, max = 2025, step = 1),
    shiny::selectInput(
      "model_id",
      "Diagnostic target / model",
      choices = c(
        "Observed Idaho Rent (Pure EDA)" = "observed_eda",
        "Idaho Student + Intl Spatial RF (Tuned)" = "eng_spatial_rf_tuned",
        "Idaho Student + Intl Spatial OLS (+WX)" = "eng_spatial_lm",
        "Spatial Durbin SDM (Durbin = TRUE)" = "spatial_durbin_sdm",
        "Spatial Lag SAR (lagsarlm)" = "spatial_lag_sar",
        "Spatial Error SEM (errorsarlm)" = "spatial_error_sem",
        "Base OLS (Core ACS)" = "base_lm",
        "Base RF (Tuned)" = "base_rf_tuned"
      ),
      selected = "observed_eda"
    ),
    shiny::selectInput(
      "map_metric",
      "Idaho county map layer",
      choices = c(
        "LISA Cluster (Local Moran I)" = "lisa_cluster",
        "Observed Median Rent ($/mo)" = "observed_rent",
        "Rent Burden (% of Median Income)" = "rent_burden_pct",
        "College Student Enrollment (% of Pop)" = "college_enrolled_pct",
        "International / Foreign-Born Share (%)" = "foreign_born_pct",
        "Renter-Occupied Housing Share (%)" = "renter_share_pct",
        "ACS Rent Margin of Error ($)" = "rent_moe",
        "Residual: Log Rent" = "resid_log",
        "Residual: Observed - Predicted ($)" = "resid_rent",
        "Predicted Median Rent ($/mo)" = "predicted_rent"
      ),
      selected = "lisa_cluster"
    ),
    shiny::sliderInput("lisa_alpha", "Local Moran I alpha", min = 0.01, max = 0.10, value = 0.05, step = 0.01),
    shiny::sliderInput("cv_folds", "Idaho spatial CV blocks (k)", min = 3, max = 10, value = 5, step = 1),
    shiny::selectInput(
      "filter_mode",
      "Highlight Idaho counties",
      choices = c(
        "All Idaho Counties",
        "Idaho University & College Hubs",
        "High-High",
        "Low-Low",
        "High-Low",
        "Low-High",
        "Not Significant"
      ),
      selected = "All Idaho Counties"
    ),
    shiny::actionButton("run_btn", "Refresh Idaho ACS Data", class = "btn-primary w-100"),
    shiny::hr(),
    bslib::card(
      bslib::card_header("Idaho LISA Cluster Counts"),
      shiny::tableOutput("lisa_counts_table")
    )
  ),
  shiny::uiOutput("status_banner"),
  bslib::layout_columns(
    col_widths = c(7, 5),
    bslib::card(
      bslib::card_header("Idaho County Housing & Student Market Choropleth"),
      leaflet::leafletOutput("rent_map", height = "460px")
    ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Idaho Student & Intl Hubs",
        bslib::card_header("Rent & International Student Metrics in Idaho University Counties"),
        shiny::tableOutput("campus_hubs_table")
      ),
      bslib::nav_panel(
        "Moran & Model Comparison",
        shiny::plotOutput("moran_scatter", height = "300px"),
        bslib::card_header("In-Sample Fit, Idaho Spatial Block CV & Moran's I"),
        shiny::tableOutput("diagnostics_table")
      ),
      bslib::nav_panel(
        "Milestone 3 Tuning Grid",
        bslib::card_header("workflowsets::rank_results() Across Idaho Geographic Blocks"),
        shiny::tableOutput("tuning_table")
      ),
      bslib::nav_panel(
        "LR Nesting (SDM vs SAR/SEM)",
        bslib::card_header("Likelihood-Ratio Tests (spatialreg::LR.Sarlm)"),
        shiny::tableOutput("lr_nesting_table")
      ),
      bslib::nav_panel(
        "Direct / Indirect Impacts",
        bslib::card_header("Spatial Spillover Decomposition Across Idaho Counties"),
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
        bslib::card_header("spdep::lm.RStests() on Idaho OLS Residuals"),
        shiny::tableOutput("lm_tests_table")
      ),
      bslib::nav_panel(
        "Observed vs. Predicted",
        shiny::plotOutput("pred_plot", height = "340px")
      )
    )
  ),
  bslib::card(
    bslib::card_header("Idaho County Local Moran I (LISA) & Student Affordability Inspection"),
    shiny::tableOutput("lisa_table")
  )
)

server <- function(input, output, session) {
  bundle <- shiny::eventReactive(input$run_btn, {
    build_idaho_student_rent_data(
      year = input$acs_year,
      alpha = input$lisa_alpha,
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
      rent_burden_pct = df$rent_burden_pct,
      college_enrolled_pct = df$college_enrolled_pct,
      foreign_born_pct = df$foreign_born_pct,
      renter_share_pct = df$renter_share_pct,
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
    style_info <- build_leaflet_style(df, input$map_metric, input$filter_mode)

    filter_note <- if (input$filter_mode == "All Idaho Counties") {
      "Showing all 44 Idaho counties"
    } else if (input$filter_mode == "Idaho University & College Hubs") {
      sprintf("Highlighting %d major Idaho university/college hub counties", style_info$matching_n)
    } else if (style_info$matching_n == 0) {
      sprintf("Filter '%s' matched 0 Idaho counties at alpha = %.2f", input$filter_mode, input$lisa_alpha)
    } else {
      sprintf("Highlighting %d '%s' Idaho county(ies) at alpha = %.2f", style_info$matching_n, input$filter_mode, input$lisa_alpha)
    }

    bslib::card(
      class = "mb-2 bg-light border-0",
      bslib::card_body(
        class = "py-2 px-3 small",
        shiny::HTML(sprintf(
          "<strong>Idaho ACS Vintage:</strong> %d&ndash;%d 5-Year (%d/%d counties complete) &bull; <strong>Statewide County Median Rent:</strong> $%s/mo (MOE &plusmn;$%s)<br/><strong>Campus Benchmarks:</strong> Madison/Rexburg $%s/mo &bull; Latah/Moscow $%s/mo &bull; Ada/Boise $%s/mo &bull; <strong>Selection:</strong> %s",
          m$acs_year - 4L,
          m$acs_year,
          m$n_complete,
          m$n_raw,
          format(round(m$median_rent_idaho), big.mark = ","),
          format(round(m$median_moe_idaho), big.mark = ","),
          format(round(m$madison_rent), big.mark = ","),
          format(round(m$latah_rent), big.mark = ","),
          format(round(m$ada_rent), big.mark = ","),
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
    style_info <- build_leaflet_style(df, input$map_metric, input$filter_mode)

    pop <- sprintf(
      "<strong>%s County, ID</strong> (%s)<br/>LISA: <strong>%s</strong> (I=%.3f, p=%.4f)<br/>Obs Rent: <strong>$%s/mo</strong> (&plusmn;$%s MOE) | Est. Annual: $%s<br/>Rent Burden: %.1f%% of median income | Renter Share: %.1f%%<br/>College Enrolled: %.1f%% | Foreign-Born: %.1f%% (Non-Citizen: %.1f%%)<br/>Model Pred: $%s/mo | Resid: $%s",
      df$county,
      df$campus_hub,
      df$lisa_cluster,
      df$lisa_i,
      df$lisa_p,
      format(round(df$median_rent), big.mark = ","),
      format(round(df$rent_moe), big.mark = ","),
      format(round(df$annual_rent_est), big.mark = ","),
      df$rent_burden_pct,
      df$renter_share_pct,
      df$college_enrolled_pct,
      df$foreign_born_pct,
      df$non_citizen_pct,
      format(round(df$predicted_rent), big.mark = ","),
      format(round(df$resid_rent), big.mark = ",")
    )

    m <- leaflet::leaflet(df) %>%
      leaflet::addTiles() %>%
      leaflet::addPolygons(
        fillColor = style_info$fill_cols,
        fillOpacity = style_info$fill_opacity,
        color = ifelse(df$is_campus_hub, "#111111", "#555555"),
        weight = ifelse(df$is_campus_hub, 2.2, 1),
        popup = pop,
        highlightOptions = leaflet::highlightOptions(weight = 3, color = "#000000", bringToFront = TRUE)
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
    pt_cex <- ifelse(df$is_campus_hub, 1.45, 1.0)
    pt_pch <- ifelse(df$is_campus_hub, 17, 19)
    x_lab <- if (input$model_id == "observed_eda") {
      "Std. Idaho Median Rent (z)"
    } else {
      "Std. Log-Rent Residual (z)"
    }

    op <- graphics::par(
      mai = c(0.50, 0.55, 0.30, 0.12),
      mgp = c(1.5, 0.45, 0),
      tcl = -0.25
    )
    on.exit(graphics::par(op), add = TRUE)

    plot(
      df$z_resid,
      df$lag_z_resid,
      xlim = range(c(df$z_resid, -3, 3), na.rm = TRUE),
      ylim = range(c(df$lag_z_resid, -3, 3), na.rm = TRUE),
      xlab = x_lab,
      ylab = "Neighbor Spatial Lag (Wz)",
      pch = pt_pch,
      cex = pt_cex,
      col = pt_cols,
      cex.axis = 0.82,
      cex.lab = 0.88,
      cex.main = 0.90,
      main = sprintf("Idaho Moran (%s): I=%.3f, p=%.4f", input$model_id, m_info$moran_i, m_info$p_value)
    )
    abline(h = 0, v = 0, lty = 3, col = "gray50")
    if (stats::sd(df$z_resid, na.rm = TRUE) > 0) {
      abline(stats::lm(lag_z_resid ~ z_resid, data = df), lwd = 2, col = "#1b1b1b")
    }
    legend(
      "topleft",
      legend = c("High-High", "Low-Low", "High-Low", "Low-High", "Not Sig.", "Campus Hub (triangle)"),
      col = c(unname(lisa_palette_map[c("High-High", "Low-Low", "High-Low", "Low-High", "Not Significant")]), "#111111"),
      pch = c(19, 19, 19, 19, 19, 17),
      bty = "n",
      cex = 0.72
    )
  }, width = 460, height = 300, res = 72)

  output$pred_plot <- shiny::renderPlot({
    df <- sf::st_drop_geometry(mapped_sf())
    rng <- range(c(df$median_rent, df$predicted_rent), na.rm = TRUE)
    op <- graphics::par(
      mai = c(0.55, 0.65, 0.25, 0.15),
      mgp = c(1.7, 0.5, 0),
      tcl = -0.25
    )
    on.exit(graphics::par(op), add = TRUE)
    plot(
      df$predicted_rent,
      df$median_rent,
      xlim = rng,
      ylim = rng,
      xlab = "Predicted Idaho Median Rent ($/mo)",
      ylab = "Observed Idaho Median Rent ($/mo)",
      pch = ifelse(df$is_campus_hub, 17, 19),
      col = ifelse(df$is_campus_hub, "#b2182b", "#1f78b4")
    )
    abline(0, 1, lty = 2, col = "firebrick")
  }, width = 460, height = 340, res = 72)

  output$campus_hubs_table <- shiny::renderTable({
    bundle()$campus_summary_table
  }, digits = 1)

  output$diagnostics_table <- shiny::renderTable({
    bundle()$moran_table
  }, digits = 4)

  output$tuning_table <- shiny::renderTable({
    bundle()$tuning_leaderboard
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
    if (input$filter_mode == "Idaho University & College Hubs") {
      df <- dplyr::filter(df, is_campus_hub)
    } else if (input$filter_mode != "All Idaho Counties") {
      df <- dplyr::filter(df, lisa_cluster == input$filter_mode)
    }
    df %>%
      dplyr::arrange(dplyr::desc(is_campus_hub), dplyr::desc(abs(lisa_i))) %>%
      dplyr::select(
        county,
        campus_hub,
        lisa_cluster,
        median_rent,
        rent_moe,
        rent_burden_pct,
        college_enrolled_pct,
        foreign_born_pct,
        non_citizen_pct,
        predicted_rent,
        resid_rent
      ) %>%
      utils::head(20)
  }, digits = 2)
}

shiny::shinyApp(ui = ui, server = server)
