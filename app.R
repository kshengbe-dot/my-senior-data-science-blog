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
  "High-High" = "#e11d48",
  "Low-Low" = "#2563eb",
  "High-Low" = "#f59e0b",
  "Low-High" = "#06b6d4",
  "Not Significant" = "#cbd5e1",
  "Missing" = "#94a3b8"
)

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
  ),
  campus_short = c(
    "BYU-Idaho",
    "Univ. of Idaho",
    "Boise State",
    "CWI / Coll. of Idaho",
    "Idaho State",
    "Coll. Southern ID",
    "North Idaho Coll."
  ),
  intl_note = c(
    "BYU-Idaho International Services (Rexburg): high share of semester-contract shared student apartments; strong neighbor spillover from Bonneville/Fremont.",
    "Univ. of Idaho IPO (Moscow): high graduate & international researcher share on the Palouse; check cross-border options in Pullman/Whitman WA.",
    "Boise State ISS (Boise): largest metro job/internship market in Idaho; Canyon County next door offers lower rent along I-84.",
    "College of Idaho / CWI (Nampa-Caldwell): more affordable Treasure Valley alternative ~25 mins west of Boise.",
    "Idaho State IPO (Pocatello): strong STEM/pharmacy international community with lower rent-to-income burden than Boise.",
    "College of Southern Idaho (Twin Falls): Magic Valley hub with moderate rents and growing international enrollment.",
    "North Idaho College (Coeur d'Alene): resort-market spillover from Spokane/Kootenai raises off-campus rents—budget early."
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
    observed_rent = "Monthly Rent ($)",
    lisa_cluster = "LISA Hotspot Cluster",
    college_enrolled_pct = "College Students (%)",
    foreign_born_pct = "International / Foreign-Born (%)",
    rent_burden_pct = "Rent Burden (% Income)",
    renter_share_pct = "Renter Share (%)",
    predicted_rent = "Model Predicted Rent ($)",
    resid_rent = "Rent Residual ($)"
  )
  legend_title <- if (map_metric %in% names(metric_titles)) metric_titles[[map_metric]] else map_metric

  if (is_lisa) {
    clusters <- as.character(df$lisa_cluster)
    fill_cols <- unname(lisa_palette_map[clusters])
    fill_cols[is.na(fill_cols)] <- "#94a3b8"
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
    pal <- leaflet::colorNumeric("RdBu", domain = domain, reverse = TRUE, na.color = "#94a3b8")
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
    pal <- leaflet::colorNumeric("YlGnBu", domain = domain, na.color = "#94a3b8")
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
  } else if (filter_mode == "Campus Hubs Only") {
    df$is_campus_hub
  } else {
    as.character(df$lisa_cluster) == filter_mode
  }

  matching_n <- sum(is_match, na.rm = TRUE)
  fill_opacity <- if (filter_mode == "All Idaho Counties" || matching_n == 0) {
    rep(0.84, nrow(df))
  } else {
    ifelse(is_match, 0.92, 0.20)
  }

  list(
    fill_cols = fill_cols,
    fill_opacity = fill_opacity,
    legend = legend_spec,
    matching_n = matching_n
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
    Model = model_label,
    Predictor = vars,
    Direct = as.numeric(imp_sum$res$direct),
    Direct_p = as.numeric(imp_sum$pzmat[, "Direct"]),
    Indirect_Spillover = as.numeric(imp_sum$res$indirect),
    Indirect_p = as.numeric(imp_sum$pzmat[, "Indirect"]),
    Total = as.numeric(imp_sum$res$total),
    Total_p = as.numeric(imp_sum$pzmat[, "Total"])
  )
}

extract_lr_row <- function(unrestricted_fit, restricted_fit, comparison_label, null_hypothesis) {
  lr_obj <- spatialreg::LR.Sarlm(unrestricted_fit, restricted_fit)
  p_val <- as.numeric(lr_obj$p.value)
  decision <- dplyr::case_when(
    is.na(p_val) ~ "Unavailable",
    p_val < 0.05 ~ "SDM Preferred (p < 0.05)",
    TRUE ~ "Restricted Model Adequate"
  )
  tibble::tibble(
    Comparison = comparison_label,
    Null_Hypothesis = null_hypothesis,
    LR_Stat = unname(as.numeric(lr_obj$statistic)),
    df = unname(as.numeric(lr_obj$parameter)),
    p_value = p_val,
    Result = decision
  )
}

build_idaho_student_rent_data <- function(year = 2024, alpha = 0.05, cv_folds = 5L) {
  acs_vars <- c(
    median_rent = "B25064_001",
    median_income = "B19013_001",
    median_home_value = "B25077_001",
    total_pop = "B01003_001",
    bachelors_plus = "B15003_022",
    college_undergrad = "B14001_008",
    college_grad = "B14001_009",
    foreign_born = "B05002_013",
    non_citizen = "B05001_006",
    renter_occ = "B25003_003",
    tenure_total = "B25003_001"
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

  dat <- raw_sf %>%
    sf::st_transform(4326) %>%
    dplyr::left_join(idaho_campus_hubs, by = "GEOID") %>%
    dplyr::transmute(
      GEOID,
      county = gsub(", Idaho$", "", NAME),
      campus_hub = dplyr::coalesce(campus_hub, "Non-campus Idaho county"),
      campus_short = dplyr::coalesce(campus_short, "Regional County"),
      intl_note = dplyr::coalesce(
        intl_note,
        "Regional Idaho county: compare rent with neighboring campus counties when commuting or budgeting off-campus housing."
      ),
      is_campus_hub = !is.na(campus_hub) & campus_hub != "Non-campus Idaho county",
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
        Model = "Observed Idaho Rent (Baseline)",
        Spatial_Param = NA_real_,
        InSample_RMSE = NA_real_,
        SpatialCV_RMSE = NA_real_,
        SpatialCV_R2 = NA_real_,
        Moran_I = obs_diag$moran_i,
        Moran_p = obs_diag$p_value
      )
    )
  )

  wf_labels <- c(
    base_lm = "Base Linear Model (Core ACS)",
    base_rf_tuned = sprintf(
      "Base Random Forest (mtry=%d, min_n=%d)",
      m3_res$best_params$base_rf$mtry,
      m3_res$best_params$base_rf$min_n
    ),
    eng_spatial_lm = "Idaho Student + Intl Linear (+WX)",
    eng_spatial_rf_tuned = sprintf(
      "Idaho Student + Intl RF (mtry=%d, min_n=%d)",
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

    list(
      pred_rent = pred_rent,
      resid_log = resid_log,
      resid_rent = resid_rent,
      spatial_diag = res_diag,
      summary = tibble::tibble(
        Model = wf_labels[[wf_key]],
        Spatial_Param = NA_real_,
        InSample_RMSE = yardstick::rmse_vec(model_df$log_median_rent, preds),
        SpatialCV_RMSE = cv_m$rmse,
        SpatialCV_R2 = cv_m$rsq,
        Moran_I = res_diag$moran_i,
        Moran_p = res_diag$p_value
      )
    )
  })
  model_outputs <- c(model_outputs, wf_outputs)

  prepped_rec <- recipes::prep(rec_base, training = model_df)
  baked_df <- recipes::bake(prepped_rec, new_data = model_df)
  spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors
  ols_std_fit <- stats::lm(spatial_formula, data = baked_df)

  sar_fit <- spatialreg::lagsarlm(spatial_formula, data = baked_df, listw = lw_queen, zero.policy = TRUE)
  sar_preds <- as.numeric(stats::fitted(sar_fit))
  sar_resid_log <- as.numeric(stats::residuals(sar_fit))
  sar_diag <- compute_spatial_diagnostics(sar_resid_log, lw_queen, alpha)
  sar_cv <- get_cv_pair("spatial_lag_sar")

  model_outputs[["spatial_lag_sar"]] <- list(
    pred_rent = exp(sar_preds),
    resid_log = sar_resid_log,
    resid_rent = model_df$median_rent - exp(sar_preds),
    spatial_diag = sar_diag,
    summary = tibble::tibble(
      Model = "Spatial Lag (SAR rho)",
      Spatial_Param = unname(sar_fit$rho),
      InSample_RMSE = yardstick::rmse_vec(model_df$log_median_rent, sar_preds),
      SpatialCV_RMSE = sar_cv$rmse,
      SpatialCV_R2 = sar_cv$rsq,
      Moran_I = sar_diag$moran_i,
      Moran_p = sar_diag$p_value
    )
  )

  sdm_fit <- spatialreg::lagsarlm(spatial_formula, data = baked_df, listw = lw_queen, Durbin = TRUE, zero.policy = TRUE)
  sdm_preds <- as.numeric(stats::fitted(sdm_fit))
  sdm_resid_log <- as.numeric(stats::residuals(sdm_fit))
  sdm_diag <- compute_spatial_diagnostics(sdm_resid_log, lw_queen, alpha)
  sdm_cv <- get_cv_pair("spatial_durbin_sdm")

  model_outputs[["spatial_durbin_sdm"]] <- list(
    pred_rent = exp(sdm_preds),
    resid_log = sdm_resid_log,
    resid_rent = model_df$median_rent - exp(sdm_preds),
    spatial_diag = sdm_diag,
    summary = tibble::tibble(
      Model = "Spatial Durbin (SDM rho)",
      Spatial_Param = unname(sdm_fit$rho),
      InSample_RMSE = yardstick::rmse_vec(model_df$log_median_rent, sdm_preds),
      SpatialCV_RMSE = sdm_cv$rmse,
      SpatialCV_R2 = sdm_cv$rsq,
      Moran_I = sdm_diag$moran_i,
      Moran_p = sdm_diag$p_value
    )
  )

  sem_fit <- spatialreg::errorsarlm(spatial_formula, data = baked_df, listw = lw_queen, zero.policy = TRUE)
  sem_preds <- as.numeric(stats::fitted(sem_fit))
  sem_resid_log <- as.numeric(stats::residuals(sem_fit))
  sem_diag <- compute_spatial_diagnostics(sem_resid_log, lw_queen, alpha)
  sem_cv <- get_cv_pair("spatial_error_sem")

  model_outputs[["spatial_error_sem"]] <- list(
    pred_rent = exp(sem_preds),
    resid_log = sem_resid_log,
    resid_rent = model_df$median_rent - exp(sem_preds),
    spatial_diag = sem_diag,
    summary = tibble::tibble(
      Model = "Spatial Error (SEM lambda)",
      Spatial_Param = unname(sem_fit$lambda),
      InSample_RMSE = yardstick::rmse_vec(model_df$log_median_rent, sem_preds),
      SpatialCV_RMSE = sem_cv$rmse,
      SpatialCV_R2 = sem_cv$rsq,
      Moran_I = sem_diag$moran_i,
      Moran_p = sem_diag$p_value
    )
  )

  lr_nesting_table <- dplyr::bind_rows(
    extract_lr_row(sdm_fit, sar_fit, "SDM vs. SAR", "theta = 0 (no neighbor covariate lags)"),
    extract_lr_row(sdm_fit, sem_fit, "SDM vs. SEM", "theta + rho * beta = 0 (common factor)"),
    extract_lr_row(sdm_fit, ols_std_fit, "SDM vs. OLS", "rho = 0 and theta = 0 (no spatial effects)")
  )

  set.seed(2026)
  impacts_tables <- list(
    spatial_durbin_sdm = extract_impacts_table(sdm_fit, lw_queen, "Spatial Durbin (SDM)", R = 499),
    spatial_lag_sar = extract_impacts_table(sar_fit, lw_queen, "Spatial Lag (SAR)", R = 499)
  )

  moran_table <- purrr::map_dfr(model_outputs, "summary")

  campus_summary_table <- dat %>%
    sf::st_drop_geometry() %>%
    dplyr::filter(is_campus_hub) %>%
    dplyr::arrange(dplyr::desc(college_enrolled_pct)) %>%
    dplyr::transmute(
      County = county,
      University_Hub = campus_hub,
      Monthly_Rent = sprintf("$%s", format(round(median_rent), big.mark = ",")),
      Annual_Cost = sprintf("$%s", format(round(annual_rent_est), big.mark = ",")),
      Rent_Burden = sprintf("%.1f%%", rent_burden_pct),
      College_Students = sprintf("%.1f%%", college_enrolled_pct),
      Foreign_Born = sprintf("%.1f%%", foreign_born_pct),
      Non_Citizen = sprintf("%.1f%%", non_citizen_pct),
      Renter_Units = sprintf("%.1f%%", renter_share_pct)
    )

  meta <- list(
    acs_year = year,
    n_complete = nrow(dat),
    median_rent_idaho = stats::median(dat$median_rent, na.rm = TRUE),
    madison_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16065")$median_rent[1],
    latah_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16057")$median_rent[1],
    ada_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16001")$median_rent[1],
    bannock_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16005")$median_rent[1]
  )

  list(
    spatial = dat,
    obs_diag = obs_diag,
    model_outputs = model_outputs,
    moran_table = moran_table,
    tuning_leaderboard = m3_res$tuning_leaderboard,
    lr_nesting_table = lr_nesting_table,
    impacts_tables = impacts_tables,
    campus_summary_table = campus_summary_table,
    meta = meta
  )
}

generate_ai_student_advice <- function(df, selected_geoid, monthly_budget, roommate_split, model_id, moran_tbl) {
  row <- dplyr::filter(df, GEOID == selected_geoid)
  if (nrow(row) == 0) {
    row <- df[1, ]
  }
  r <- row[1, ]

  splits <- as.integer(roommate_split)
  if (is.na(splits) || splits < 1L) splits <- 1L

  est_county_rent <- r$median_rent
  est_pred_rent <- r$predicted_rent
  your_share <- est_county_rent / splits
  annual_share <- your_share * 12
  diff_budget <- monthly_budget - your_share

  afford_badge <- if (diff_budget >= 150) {
    list(cls = "success", label = "Comfortable Fit", icon = "check-circle")
  } else if (diff_budget >= 0) {
    list(cls = "warning", label = "Tight Budget Fit", icon = "exclamation-triangle")
  } else {
    list(cls = "danger", label = "Over Budget", icon = "x-circle")
  }

  best_cv_row <- moran_tbl %>%
    dplyr::filter(is.finite(SpatialCV_RMSE)) %>%
    dplyr::arrange(SpatialCV_RMSE) %>%
    utils::head(1)

  best_model_txt <- if (nrow(best_cv_row) > 0) {
    sprintf("%s (Spatial CV RMSE = %.3f)", best_cv_row$Model[1], best_cv_row$SpatialCV_RMSE[1])
  } else {
    "Spatial Durbin / Random Forest ensemble"
  }

  cheaper_peers <- df %>%
    dplyr::filter(is_campus_hub, median_rent < est_county_rent) %>%
    dplyr::arrange(median_rent) %>%
    utils::head(2)

  alt_tip <- if (nrow(cheaper_peers) > 0) {
    peers_str <- paste0(
      cheaper_peers$campus_short, " (", cheaper_peers$county, ": $",
      format(round(cheaper_peers$median_rent), big.mark = ","), "/mo)",
      collapse = " or "
    )
    sprintf("Looking to lower housing costs? Compare %s.", peers_str)
  } else {
    sprintf("%s already has the lowest median county rent among Idaho's 7 major university hubs.", r$campus_short)
  }

  lisa_tip <- dplyr::case_when(
    r$lisa_cluster == "High-High" ~ "High-High Spatial Hotspot: both this county and neighboring counties have elevated rents, meaning moving just across the county line may not yield huge rent drops.",
    r$lisa_cluster == "Low-Low" ~ "Low-Low Affordable Cluster: both local and neighboring county rents sit below the Idaho average—strong value for multi-year degree budgets.",
    r$lisa_cluster == "High-Low" ~ "High-Low Campus Island: campus demand pushes local rent higher than surrounding rural counties—consider a 15–20 min commute from a neighboring county.",
    r$lisa_cluster == "Low-High" ~ "Low-High Spillover Value: this county is noticeably cheaper than its high-rent neighbors (a classic commuter sweet spot).",
    TRUE ~ "Balanced Regional Market: local rent tracks closely with Idaho's broader structural fundamentals."
  )

  list(
    row = r,
    your_share = your_share,
    annual_share = annual_share,
    diff_budget = diff_budget,
    afford_badge = afford_badge,
    best_model_txt = best_model_txt,
    alt_tip = alt_tip,
    lisa_tip = lisa_tip,
    est_pred_rent = est_pred_rent
  )
}

premium_theme <- bslib::bs_theme(
  version = 5,
  bg = "#f8fafc",
  fg = "#0f172a",
  primary = "#1d4ed8",
  secondary = "#475569",
  success = "#059669",
  info = "#0284c7",
  warning = "#d97706",
  danger = "#e11d48",
  base_font = bslib::font_google("Inter"),
  heading_font = bslib::font_google("Plus Jakarta Sans"),
  code_font = bslib::font_google("JetBrains Mono"),
  "border-radius" = "0.9rem",
  "card-border-radius" = "1rem"
)

custom_css <- "
  body {
    background: linear-gradient(135deg, #f1f5f9 0%, #e2e8f0 100%);
    min-height: 100vh;
  }
  .hero-banner {
    background: linear-gradient(120deg, #0f172a 0%, #1e3a8a 55%, #0369a1 100%);
    color: #ffffff;
    border-radius: 1.15rem;
    padding: 1.35rem 1.75rem;
    margin-bottom: 1.15rem;
    box-shadow: 0 14px 30px -10px rgba(15, 23, 42, 0.35);
    border: 1px solid rgba(255, 255, 255, 0.14);
  }
  .hero-pill {
    display: inline-block;
    background: rgba(255, 255, 255, 0.15);
    backdrop-filter: blur(8px);
    border: 1px solid rgba(255, 255, 255, 0.25);
    color: #e0f2fe;
    font-size: 0.76rem;
    font-weight: 600;
    letter-spacing: 0.04em;
    text-transform: uppercase;
    padding: 0.25rem 0.75rem;
    border-radius: 999px;
    margin-bottom: 0.45rem;
  }
  .hero-title {
    font-weight: 800;
    font-size: 1.55rem;
    letter-spacing: -0.02em;
    margin: 0 0 0.3rem 0;
  }
  .hero-sub {
    color: #cbd5e1;
    font-size: 0.92rem;
    margin: 0;
  }
  .kpi-card {
    background: rgba(255, 255, 255, 0.92);
    backdrop-filter: blur(10px);
    border: 1px solid rgba(226, 232, 240, 0.95);
    border-radius: 1rem;
    padding: 1rem 1.2rem;
    box-shadow: 0 8px 20px -6px rgba(15, 23, 42, 0.08);
    transition: transform 0.18s ease, box-shadow 0.18s ease;
  }
  .kpi-card:hover {
    transform: translateY(-2px);
    box-shadow: 0 12px 24px -6px rgba(15, 23, 42, 0.14);
  }
  .kpi-label {
    font-size: 0.75rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    color: #64748b;
    margin-bottom: 0.25rem;
  }
  .kpi-value {
    font-size: 1.5rem;
    font-weight: 800;
    color: #0f172a;
    line-height: 1.15;
  }
  .kpi-foot {
    font-size: 0.78rem;
    color: #475569;
    margin-top: 0.25rem;
  }
  .glass-card {
    background: rgba(255, 255, 255, 0.95) !important;
    border: 1px solid rgba(226, 232, 240, 0.9) !important;
    box-shadow: 0 10px 25px -8px rgba(15, 23, 42, 0.08) !important;
  }
  .ai-panel {
    background: linear-gradient(160deg, #0f172a 0%, #1e293b 100%);
    color: #f8fafc;
    border-radius: 1.1rem;
    padding: 1.25rem;
    box-shadow: 0 14px 30px -8px rgba(15, 23, 42, 0.35);
    border: 1px solid rgba(56, 189, 248, 0.28);
  }
  .ai-badge {
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    background: linear-gradient(90deg, #0284c7, #6366f1);
    color: #ffffff;
    font-size: 0.74rem;
    font-weight: 700;
    padding: 0.25rem 0.7rem;
    border-radius: 999px;
    letter-spacing: 0.03em;
    text-transform: uppercase;
  }
  .ai-bubble {
    background: rgba(255, 255, 255, 0.07);
    border: 1px solid rgba(255, 255, 255, 0.12);
    border-radius: 0.85rem;
    padding: 0.9rem 1rem;
    margin-top: 0.75rem;
    font-size: 0.87rem;
    line-height: 1.5;
    color: #e2e8f0;
  }
  .ai-chip-row {
    display: flex;
    flex-wrap: wrap;
    gap: 0.4rem;
    margin-top: 0.65rem;
  }
  .table {
    font-size: 0.85rem;
  }
  .table thead th {
    background-color: #f1f5f9;
    color: #334155;
    font-weight: 700;
    text-transform: uppercase;
    font-size: 0.73rem;
    letter-spacing: 0.04em;
    border-bottom: 2px solid #cbd5e1;
  }
"

ui <- bslib::page_fillable(
  theme = premium_theme,
  shiny::tags$head(shiny::tags$style(shiny::HTML(custom_css))),
  shiny::div(
    class = "container-fluid py-3 px-4",
    # Premium Hero Header
    shiny::div(
      class = "hero-banner d-flex flex-wrap justify-content-between align-items-center gap-3",
      shiny::div(
        shiny::span(class = "hero-pill", "Idaho Student & International Housing Intelligence • All 44 Counties"),
        shiny::h1(class = "hero-title", "Idaho Campus Rent & AI Housing Advisor"),
        shiny::p(
          class = "hero-sub",
          "Compare off-campus rents, international student communities, and spatial spillovers across BYU-Idaho, U of I, Boise State, ISU, CWI & CSI."
        )
      ),
      shiny::div(
        class = "d-flex flex-wrap gap-2 align-items-center",
        shiny::selectInput(
          "acs_year",
          label = NULL,
          choices = c("2020–2024 ACS (Latest)" = 2024, "2019–2023 ACS" = 2023, "2018–2022 ACS" = 2022),
          selected = 2024,
          width = "205px"
        ),
        shiny::actionButton(
          "run_btn",
          "Refresh Data",
          icon = shiny::icon("rotate"),
          class = "btn-light fw-semibold shadow-sm"
        )
      )
    ),

    # Top KPI Summary Strip
    shiny::uiOutput("kpi_strip"),

    # Main 3-Zone Workspace: Simple Controls | Interactive Map & Tabs | AI Student Helper
    bslib::layout_columns(
      col_widths = c(3, 6, 3),

      # Left Column: Clean, Simple Controls
      bslib::card(
        class = "glass-card",
        bslib::card_header(
          class = "fw-bold",
          shiny::icon("sliders", class = "me-2 text-primary"),
          "1. Explore Idaho Markets"
        ),
        bslib::card_body(
          shiny::selectInput(
            "campus_select",
            "Choose an Idaho County / Campus",
            choices = c(
              "Madison County — BYU-Idaho (Rexburg)" = "16065",
              "Latah County — Univ. of Idaho (Moscow)" = "16057",
              "Ada County — Boise State (Boise)" = "16001",
              "Canyon County — CWI / Coll. of Idaho" = "16027",
              "Bannock County — Idaho State (Pocatello)" = "16005",
              "Twin Falls County — Coll. Southern ID" = "16083",
              "Kootenai County — North Idaho Coll." = "16055"
            ),
            selected = "16065"
          ),
          shiny::selectInput(
            "map_metric",
            "What to Show on the Map",
            choices = c(
              "Monthly Median Rent ($)" = "observed_rent",
              "Hotspot Clusters (LISA)" = "lisa_cluster",
              "College Student Share (%)" = "college_enrolled_pct",
              "International / Foreign-Born (%)" = "foreign_born_pct",
              "Rent Burden (% of Income)" = "rent_burden_pct",
              "Renter-Occupied Units (%)" = "renter_share_pct",
              "Model Predicted Rent ($)" = "predicted_rent"
            ),
            selected = "observed_rent"
          ),
          shiny::selectInput(
            "filter_mode",
            "Highlight on Map",
            choices = c(
              "All Idaho Counties",
              "Campus Hubs Only",
              "High-High",
              "Low-Low",
              "High-Low",
              "Low-High"
            ),
            selected = "All Idaho Counties"
          ),
          shiny::hr(class = "my-2"),
          shiny::div(class = "small fw-bold text-uppercase text-muted mb-2", "2. Your Student Budget"),
          shiny::sliderInput(
            "monthly_budget",
            "Your Max Monthly Rent ($)",
            min = 350,
            max = 2200,
            value = 850,
            step = 25,
            pre = "$"
          ),
          shiny::radioButtons(
            "roommate_split",
            "Living Setup",
            choices = c(
              "1-Bed / Studio (Solo)" = 1,
              "2-Person Shared (Split 2 ways)" = 2,
              "3-Person Shared (Split 3 ways)" = 3,
              "4-Person Student Apt (Split 4 ways)" = 4
            ),
            selected = 2
          ),
          shiny::selectInput(
            "model_id",
            "Prediction Model",
            choices = c(
              "Idaho Student + Intl RF (Tuned)" = "eng_spatial_rf_tuned",
              "Spatial Durbin (SDM Spillovers)" = "spatial_durbin_sdm",
              "Idaho Student + Intl OLS (+WX)" = "eng_spatial_lm",
              "Spatial Lag (SAR)" = "spatial_lag_sar",
              "Observed Rent (Pure ACS)" = "observed_eda"
            ),
            selected = "eng_spatial_rf_tuned"
          )
        )
      ),

      # Center Column: Interactive Map & Clean Tabs
      bslib::navset_card_pill(
        id = "main_tabs",
        wrapper = function(...) bslib::card(class = "glass-card", ...),
        bslib::nav_panel(
          title = "Interactive Idaho Map",
          icon = shiny::icon("map-location-dot"),
          leaflet::leafletOutput("rent_map", height = "485px"),
          shiny::div(
            class = "px-3 py-2 small text-muted d-flex justify-content-between",
            shiny::span("Dark outlines mark Idaho's 7 major university counties. Click any county for full student & visa metrics."),
            shiny::span("Source: U.S. Census ACS 5-Year")
          )
        ),
        bslib::nav_panel(
          title = "Campus Comparison",
          icon = shiny::icon("graduation-cap"),
          shiny::div(
            class = "p-2",
            shiny::h6(class = "fw-bold mb-1", "Idaho University & College County Benchmarks"),
            shiny::p(class = "small text-muted mb-3", "Compare monthly rent, annual cost, college enrollment, and international resident share across Idaho's 7 campus hubs."),
            shiny::tableOutput("campus_hubs_table")
          )
        ),
        bslib::nav_panel(
          title = "Spatial & ML Models",
          icon = shiny::icon("chart-line"),
          shiny::div(
            class = "p-2",
            shiny::plotOutput("moran_scatter", height = "270px"),
            shiny::h6(class = "fw-bold mt-2 mb-1", "Spatial Block Cross-Validation & Moran's I"),
            shiny::tableOutput("diagnostics_table")
          )
        ),
        bslib::nav_panel(
          title = "Spillovers & LR Tests",
          icon = shiny::icon("diagram-project"),
          shiny::div(
            class = "p-2",
            shiny::h6(class = "fw-bold mb-1", "Direct vs. Neighbor Spillover Impacts (Spatial Durbin SDM)"),
            shiny::tableOutput("impacts_table"),
            shiny::hr(),
            shiny::h6(class = "fw-bold mb-1", "Likelihood-Ratio Nesting Tests (SDM vs. SAR / SEM / OLS)"),
            shiny::tableOutput("lr_nesting_table")
          )
        )
      ),

      # Right Column: Interactive AI Student Housing Helper
      shiny::div(
        class = "ai-panel",
        shiny::div(
          class = "d-flex justify-content-between align-items-center mb-2",
          shiny::span(class = "ai-badge", shiny::icon("robot"), "AI Housing Helper"),
          shiny::span(class = "small text-info fw-semibold", "Idaho F-1 / Student Copilot")
        ),
        shiny::uiOutput("ai_helper_card"),
        shiny::div(
          class = "mt-3",
          shiny::div(class = "small fw-bold text-uppercase text-info mb-1", "Ask the Idaho Housing Helper"),
          shiny::div(
            class = "d-flex gap-1",
            shiny::textInput(
              "ai_question",
              label = NULL,
              placeholder = "e.g., Cheapest campus? Rexburg vs Boise?",
              width = "100%"
            ),
            shiny::actionButton("ask_ai_btn", label = NULL, icon = shiny::icon("paper-plane"), class = "btn-info text-white")
          ),
          shiny::div(
            class = "ai-chip-row",
            shiny::actionButton("q_cheapest", "Cheapest campus?", class = "btn btn-sm btn-outline-info"),
            shiny::actionButton("q_intl", "Intl student tips", class = "btn btn-sm btn-outline-info"),
            shiny::actionButton("q_spillover", "Why do rents spill over?", class = "btn btn-sm btn-outline-info")
          ),
          shiny::uiOutput("ai_chat_reply")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  bundle <- shiny::eventReactive(input$run_btn, {
    build_idaho_student_rent_data(year = as.integer(input$acs_year), alpha = 0.05, cv_folds = 5L)
  }, ignoreNULL = FALSE)

  mapped_sf <- shiny::reactive({
    b <- bundle()
    m_id <- if (input$model_id %in% names(b$model_outputs)) input$model_id else "observed_eda"
    m_out <- b$model_outputs[[m_id]]
    sp_diag <- m_out$spatial_diag
    lisa_c <- classify_lisa(sp_diag$z, sp_diag$lag_z, sp_diag$lisa_p, 0.05)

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
      lisa_cluster = df$lisa_cluster,
      college_enrolled_pct = df$college_enrolled_pct,
      foreign_born_pct = df$foreign_born_pct,
      rent_burden_pct = df$rent_burden_pct,
      renter_share_pct = df$renter_share_pct,
      predicted_rent = df$predicted_rent,
      resid_rent = df$resid_rent
    )
    df %>% dplyr::mutate(active_value = val)
  })

  # Sync map click with campus/county selector
  shiny::observeEvent(input$rent_map_shape_click, {
    click <- input$rent_map_shape_click
    if (!is.null(click$id) && nzchar(click$id)) {
      df <- sf::st_drop_geometry(mapped_sf())
      if (click$id %in% df$GEOID) {
        all_choices <- stats::setNames(
          df$GEOID,
          paste0(df$county, " County — ", df$campus_short)
        )
        shiny::updateSelectInput(session, "campus_select", choices = all_choices, selected = click$id)
      }
    }
  })

  output$kpi_strip <- shiny::renderUI({
    b <- bundle()
    m <- b$meta
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      class = "mb-3",
      shiny::div(
        class = "kpi-card",
        shiny::div(class = "kpi-label", "Idaho Statewide Median"),
        shiny::div(class = "kpi-value", sprintf("$%s/mo", format(round(m$median_rent_idaho), big.mark = ","))),
        shiny::div(class = "kpi-foot", sprintf("Across all %d Idaho counties", m$n_complete))
      ),
      shiny::div(
        class = "kpi-card",
        shiny::div(class = "kpi-label", "BYU-Idaho (Rexburg)"),
        shiny::div(class = "kpi-value text-primary", sprintf("$%s/mo", format(round(m$madison_rent), big.mark = ","))),
        shiny::div(class = "kpi-foot", "Madison County • Highest student share")
      ),
      shiny::div(
        class = "kpi-card",
        shiny::div(class = "kpi-label", "Univ. of Idaho (Moscow)"),
        shiny::div(class = "kpi-value text-info", sprintf("$%s/mo", format(round(m$latah_rent), big.mark = ","))),
        shiny::div(class = "kpi-foot", "Latah County • Palouse research hub")
      ),
      shiny::div(
        class = "kpi-card",
        shiny::div(class = "kpi-label", "Boise State (Boise)"),
        shiny::div(class = "kpi-value text-danger", sprintf("$%s/mo", format(round(m$ada_rent), big.mark = ","))),
        shiny::div(class = "kpi-foot", "Ada County • Largest metro market")
      )
    )
  })

  output$rent_map <- leaflet::renderLeaflet({
    df <- mapped_sf()
    style_info <- build_leaflet_style(df, input$map_metric, input$filter_mode)

    pop <- sprintf(
      "<div style='font-family: Inter, sans-serif; min-width: 210px;'>
        <div style='font-weight: 800; font-size: 14px; color: #0f172a;'>%s County, ID</div>
        <div style='color: #1d4ed8; font-weight: 600; font-size: 12px; margin-bottom: 6px;'>%s</div>
        <div><strong>Median Rent:</strong> $%s/mo (&plusmn;$%s MOE)</div>
        <div><strong>Model Predicted:</strong> $%s/mo</div>
        <div><strong>College Students:</strong> %.1f%% of pop</div>
        <div><strong>Foreign-Born / Intl:</strong> %.1f%% (Non-citizen: %.1f%%)</div>
        <div><strong>Renter Share:</strong> %.1f%% | <strong>Rent Burden:</strong> %.1f%%</div>
        <div><strong>LISA Cluster:</strong> %s (p=%.3f)</div>
      </div>",
      df$county,
      df$campus_hub,
      format(round(df$median_rent), big.mark = ","),
      format(round(df$rent_moe), big.mark = ","),
      format(round(df$predicted_rent), big.mark = ","),
      df$college_enrolled_pct,
      df$foreign_born_pct,
      df$non_citizen_pct,
      df$renter_share_pct,
      df$rent_burden_pct,
      df$lisa_cluster,
      df$lisa_p
    )

    m <- leaflet::leaflet(df) %>%
      leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) %>%
      leaflet::addPolygons(
        layerId = ~GEOID,
        fillColor = style_info$fill_cols,
        fillOpacity = style_info$fill_opacity,
        color = ifelse(df$is_campus_hub, "#0f172a", "#64748b"),
        weight = ifelse(df$is_campus_hub, 2.5, 1),
        popup = pop,
        label = ~sprintf("%s County: $%s/mo (%s)", county, format(round(median_rent), big.mark = ","), campus_short),
        highlightOptions = leaflet::highlightOptions(weight = 3.2, color = "#1d4ed8", bringToFront = TRUE)
      )

    if (style_info$legend$type == "categorical") {
      m %>% leaflet::addLegend(
        position = "bottomright",
        colors = style_info$legend$colors,
        labels = style_info$legend$labels,
        opacity = 0.88,
        title = style_info$legend$title
      )
    } else {
      m %>% leaflet::addLegend(
        position = "bottomright",
        pal = style_info$legend$pal,
        values = style_info$legend$values,
        opacity = 0.88,
        title = style_info$legend$title
      )
    }
  })

  output$ai_helper_card <- shiny::renderUI({
    df <- sf::st_drop_geometry(mapped_sf())
    adv <- generate_ai_student_advice(
      df = df,
      selected_geoid = input$campus_select,
      monthly_budget = input$monthly_budget,
      roommate_split = input$roommate_split,
      model_id = input$model_id,
      moran_tbl = bundle()$moran_table
    )
    r <- adv$row

    shiny::tagList(
      shiny::div(
        class = "ai-bubble",
        shiny::div(
          class = "d-flex justify-content-between align-items-start gap-2",
          shiny::div(
            shiny::div(class = "fw-bold text-white", sprintf("%s County", r$county)),
            shiny::div(class = "small text-info", r$campus_hub)
          ),
          shiny::span(
            class = sprintf("badge bg-%s", adv$afford_badge$cls),
            adv$afford_badge$label
          )
        ),
        shiny::hr(class = "border-secondary my-2"),
        shiny::div(
          class = "d-flex justify-content-between mb-1",
          shiny::span("Est. Your Monthly Share:"),
          shiny::strong(class = "text-white", sprintf("$%s / mo", format(round(adv$your_share), big.mark = ",")))
        ),
        shiny::div(
          class = "d-flex justify-content-between mb-1",
          shiny::span("12-Month I-20 / Lease Budget:"),
          shiny::strong(class = "text-info", sprintf("$%s / yr", format(round(adv$annual_share), big.mark = ",")))
        ),
        shiny::div(
          class = "d-flex justify-content-between",
          shiny::span("Buffer vs. Your Max Budget:"),
          shiny::strong(
            class = if (adv$diff_budget >= 0) "text-success" else "text-danger",
            sprintf("%s$%s / mo", ifelse(adv$diff_budget >= 0, "+", "-"), format(abs(round(adv$diff_budget)), big.mark = ","))
          )
        )
      ),
      shiny::div(
        class = "ai-bubble",
        shiny::div(class = "fw-bold text-info mb-1", shiny::icon("globe", class = "me-1"), "International & Campus Insight"),
        shiny::p(class = "mb-2", r$intl_note),
        shiny::p(class = "mb-2", shiny::strong("Spatial Pattern: "), adv$lisa_tip),
        shiny::p(class = "mb-0", shiny::strong("Comparison Tip: "), adv$alt_tip)
      )
    )
  })

  last_ai_prompt <- shiny::reactiveVal("Welcome! Click any county on the map or tap a quick question below for tailored Idaho student housing advice.")

  shiny::observeEvent(input$q_cheapest, {
    df <- sf::st_drop_geometry(mapped_sf()) %>%
      dplyr::filter(is_campus_hub) %>%
      dplyr::arrange(median_rent)
    top3 <- utils::head(df, 3)
    msg <- paste0(
      "Most affordable Idaho university counties by ACS median gross rent: ",
      paste0(
        seq_len(nrow(top3)), ". ", top3$campus_short, " (", top3$county, ": $",
        format(round(top3$median_rent), big.mark = ","), "/mo, ",
        sprintf("%.1f%%", top3$foreign_born_pct), " foreign-born)",
        collapse = "; "
      ),
      ". Splitting a 2- or 3-bedroom apartment cuts individual rent by 45%–60%."
    )
    last_ai_prompt(msg)
  })

  shiny::observeEvent(input$q_intl, {
    last_ai_prompt(
      "International Student (F-1/J-1) Checklist for Idaho: (1) Budget 12 months of rent + 1 month security deposit for your financial certification; (2) Ask landlords about alternative credit documentation (I-20 + bank statement) since most students lack a U.S. SSN/credit score; (3) In Rexburg (BYU-Idaho), verify approved student housing contracts; in Boise/Moscow, check campus shuttle routes to save on car insurance."
    )
  })

  shiny::observeEvent(input$q_spillover, {
    m_obs <- bundle()$obs_diag
    last_ai_prompt(sprintf(
      "Why spatial models matter in Idaho: Global Moran's I on county rent is %.3f (p = %.4f), proving rents cluster geographically. In the Treasure Valley, high home values and incomes in Ada County (Boise) spill over into neighboring Canyon County (Nampa-Caldwell), while in Eastern Idaho, Madison County (Rexburg) interacts with Bonneville and Fremont Counties.",
      m_obs$moran_i,
      m_obs$p_value
    ))
  })

  shiny::observeEvent(input$ask_ai_btn, {
    q <- tolower(trimws(input$ai_question))
    shiny::req(nzchar(q))
    df <- sf::st_drop_geometry(mapped_sf())
    hubs <- dplyr::filter(df, is_campus_hub) %>% dplyr::arrange(median_rent)

    reply <- if (grepl("cheap|afford|low|save|budget", q)) {
      sprintf(
        "Among Idaho's 7 campus hubs, %s (%s County) is lowest at $%s/mo, while %s (%s County) is highest at $%s/mo. With %s roommate(s), your share in your selected county is $%s/mo.",
        hubs$campus_short[1], hubs$county[1], format(round(hubs$median_rent[1]), big.mark = ","),
        hubs$campus_short[nrow(hubs)], hubs$county[nrow(hubs)], format(round(hubs$median_rent[nrow(hubs)]), big.mark = ","),
        input$roommate_split,
        format(round(dplyr::filter(df, GEOID == input$campus_select)$median_rent[1] / as.integer(input$roommate_split)), big.mark = ",")
      )
    } else if (grepl("intl|international|visa|f-1|f1|foreign", q)) {
      top_intl <- hubs %>% dplyr::arrange(dplyr::desc(foreign_born_pct)) %>% utils::head(2)
      sprintf(
        "Highest international/foreign-born shares among Idaho campus counties are in %s (%.1f%% foreign-born) and %s (%.1f%%). Always check your university's International Student Services housing board before wiring deposits.",
        top_intl$campus_short[1], top_intl$foreign_born_pct[1],
        top_intl$campus_short[2], top_intl$foreign_born_pct[2]
      )
    } else if (grepl("rexburg|byu|madison", q)) {
      r_m <- dplyr::filter(df, GEOID == "16065")[1, ]
      sprintf(
        "Madison County (BYU-Idaho, Rexburg): Median gross rent is $%s/mo, college enrollment is %.1f%% of population (highest in Idaho), and renter-occupied share is %.1f%%.",
        format(round(r_m$median_rent), big.mark = ","), r_m$college_enrolled_pct, r_m$renter_share_pct
      )
    } else if (grepl("boise|ada|bsu", q)) {
      r_a <- dplyr::filter(df, GEOID == "16001")[1, ]
      r_c <- dplyr::filter(df, GEOID == "16027")[1, ]
      sprintf(
        "Ada County (Boise State): Median rent is $%s/mo (%.1f%% foreign-born). Neighboring Canyon County (Nampa-Caldwell) averages $%s/mo—a common commuter option.",
        format(round(r_a$median_rent), big.mark = ","), r_a$foreign_born_pct, format(round(r_c$median_rent), big.mark = ",")
      )
    } else if (grepl("moscow|latah|uidaho|u of i", q)) {
      r_l <- dplyr::filter(df, GEOID == "16057")[1, ]
      sprintf(
        "Latah County (Univ. of Idaho, Moscow): Median rent is $%s/mo with %.1f%% college enrollment and %.1f%% foreign-born residents.",
        format(round(r_l$median_rent), big.mark = ","), r_l$college_enrolled_pct, r_l$foreign_born_pct
      )
    } else {
      r_cur <- dplyr::filter(df, GEOID == input$campus_select)[1, ]
      sprintf(
        "In %s County (%s), ACS median rent is $%s/mo (model prediction: $%s/mo), college enrollment is %.1f%%, and foreign-born share is %.1f%%. Try asking about 'cheapest campus', 'Rexburg', 'Boise', 'Moscow', or 'international visa tips'.",
        r_cur$county, r_cur$campus_short, format(round(r_cur$median_rent), big.mark = ","),
        format(round(r_cur$predicted_rent), big.mark = ","), r_cur$college_enrolled_pct, r_cur$foreign_born_pct
      )
    }
    last_ai_prompt(reply)
  })

  output$ai_chat_reply <- shiny::renderUI({
    shiny::div(
      class = "ai-bubble border-info",
      shiny::div(class = "small fw-bold text-info mb-1", shiny::icon("robot", class = "me-1"), "Copilot Answer"),
      shiny::div(last_ai_prompt())
    )
  })

  output$moran_scatter <- shiny::renderPlot({
    df <- sf::st_drop_geometry(mapped_sf())
    m_id <- if (input$model_id %in% names(bundle()$model_outputs)) input$model_id else "observed_eda"
    m_info <- bundle()$model_outputs[[m_id]]$spatial_diag
    pt_cols <- unname(lisa_palette_map[as.character(df$lisa_cluster)])
    pt_cex <- ifelse(df$is_campus_hub, 1.5, 1.05)
    pt_pch <- ifelse(df$is_campus_hub, 17, 19)

    op <- graphics::par(
      mai = c(0.48, 0.52, 0.30, 0.12),
      mgp = c(1.5, 0.45, 0),
      tcl = -0.25,
      bg = "white"
    )
    on.exit(graphics::par(op), add = TRUE)

    plot(
      df$z_resid,
      df$lag_z_resid,
      xlim = range(c(df$z_resid, -3, 3), na.rm = TRUE),
      ylim = range(c(df$lag_z_resid, -3, 3), na.rm = TRUE),
      xlab = if (m_id == "observed_eda") "Std. Idaho Median Rent (z)" else "Std. Model Residual (z)",
      ylab = "Neighbor Spatial Lag (Wz)",
      pch = pt_pch,
      cex = pt_cex,
      col = pt_cols,
      cex.axis = 0.82,
      cex.lab = 0.88,
      cex.main = 0.92,
      main = sprintf("Idaho Spatial Autocorrelation: Moran's I = %.3f (p = %.4f)", m_info$moran_i, m_info$p_value)
    )
    abline(h = 0, v = 0, lty = 3, col = "#94a3b8")
    if (stats::sd(df$z_resid, na.rm = TRUE) > 0) {
      abline(stats::lm(lag_z_resid ~ z_resid, data = df), lwd = 2.2, col = "#0f172a")
    }
    legend(
      "topleft",
      legend = c("High-High", "Low-Low", "High-Low", "Low-High", "Not Sig.", "Campus Hub"),
      col = c(unname(lisa_palette_map[c("High-High", "Low-Low", "High-Low", "Low-High", "Not Significant")]), "#0f172a"),
      pch = c(19, 19, 19, 19, 19, 17),
      bty = "n",
      cex = 0.74
    )
  }, width = 520, height = 265, res = 72)

  output$campus_hubs_table <- shiny::renderTable({
    bundle()$campus_summary_table
  }, striped = TRUE, hover = TRUE)

  output$diagnostics_table <- shiny::renderTable({
    bundle()$moran_table
  }, digits = 4, striped = TRUE, hover = TRUE)

  output$lr_nesting_table <- shiny::renderTable({
    bundle()$lr_nesting_table
  }, digits = 4, striped = TRUE, hover = TRUE)

  output$impacts_table <- shiny::renderTable({
    bundle()$impacts_tables[["spatial_durbin_sdm"]]
  }, digits = 4, striped = TRUE, hover = TRUE)
}

shiny::shinyApp(ui = ui, server = server)
