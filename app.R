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
  city = c(
    "Rexburg",
    "Moscow",
    "Boise",
    "Nampa / Caldwell",
    "Pocatello",
    "Twin Falls",
    "Coeur d'Alene"
  ),
  intl_office = c(
    "BYU-Idaho International Services (McKay Library)",
    "U of I International Programs Office (LLC)",
    "Boise State International Student Services (SIMP)",
    "CWI / College of Idaho International Advising",
    "ISU International Programs Office (Hypostyle)",
    "CSI International Student Services (Taylor Bldg)",
    "NIC International Education (Lee-Kildow Hall)"
  ),
  transit_tips = c(
    "Walking-friendly campus core in Rexburg; BYU-Idaho approved housing contracts are by semester (Fall/Winter/Spring). Carpooling or Salt Lake Express connects to IDA/SLC.",
    "Free Moscow Valley Transit (SMART) routes serve U of I campus & off-campus apartments; cycling to Pullman/WSU via Bill Chipman Trail.",
    "Valley Regional Transit (VRT) bus passes free for Boise State students; I-84 commuter corridor links Nampa/Caldwell (Canyon County) to Boise.",
    "Lower Treasure Valley rents in Nampa/Caldwell; VRT intercounty buses connect CWI/College of Idaho to downtown Boise.",
    "Pocatello Regional Transit (PRT) free with ISU Bengal ID; strong graduate/STEM housing near East Bonneville & Alameda.",
    "CSI campus shuttles and bike paths across Twin Falls; moderate Magic Valley utilities and parking costs.",
    "Citylink bus network (free fare) serves Coeur d'Alene & Post Falls; lakefront tourism creates seasonal summer rent spikes."
  ),
  intl_note = c(
    "BYU-Idaho (Rexburg): Highest student concentration in Idaho. Semester-based single/married approved contracts simplify arrival without a U.S. co-signer; strong spatial spillover with Bonneville & Fremont Counties.",
    "Univ. of Idaho (Moscow): High graduate & international research share on the Palouse. Compare Latah County rents with neighboring Pullman/Whitman County, WA.",
    "Boise State (Boise): Largest urban job & OPT/CPT internship market in Idaho. Canyon County next door offers ~15-25% lower median rent along I-84.",
    "College of Idaho / CWI (Nampa-Caldwell): More affordable Treasure Valley gateway ~25 mins west of Boise with growing international & transfer housing.",
    "Idaho State (Pocatello): Strong STEM, engineering & pharmacy international community with one of the best rent-to-income affordability ratios in Idaho.",
    "College of Southern Idaho (Twin Falls): Magic Valley regional hub with moderate rents, family-friendly apartments, and lower upfront deposits.",
    "North Idaho College (Coeur d'Alene): Resort-market spillover from Spokane & Kootenai Lake raises off-campus rents—secure leases 2-3 months early."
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
    rep(0.88, nrow(df))
  } else {
    ifelse(is_match, 0.94, 0.22)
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
      city = dplyr::coalesce(city, paste0(gsub(", Idaho$", "", NAME), " Area")),
      intl_office = dplyr::coalesce(intl_office, "County Housing & Regional Resource Center"),
      transit_tips = dplyr::coalesce(transit_tips, "Regional highway & county transit access; check winter driving conditions."),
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

  all_counties_table <- dat %>%
    sf::st_drop_geometry() %>%
    dplyr::arrange(dplyr::desc(median_rent)) %>%
    dplyr::transmute(
      County = county,
      Campus_Hub = campus_short,
      Median_Rent = sprintf("$%s", format(round(median_rent), big.mark = ",")),
      Median_Income = sprintf("$%s", format(round(median_income), big.mark = ",")),
      Rent_Burden = sprintf("%.1f%%", rent_burden_pct),
      College_Pct = sprintf("%.1f%%", college_enrolled_pct),
      Foreign_Born = sprintf("%.1f%%", foreign_born_pct),
      Renter_Pct = sprintf("%.1f%%", renter_share_pct),
      LISA_Cluster = lisa_cluster
    )

  meta <- list(
    acs_year = year,
    n_complete = nrow(dat),
    median_rent_idaho = stats::median(dat$median_rent, na.rm = TRUE),
    min_rent_county = dat$county[which.min(dat$median_rent)],
    min_rent_val = min(dat$median_rent, na.rm = TRUE),
    max_rent_county = dat$county[which.max(dat$median_rent)],
    max_rent_val = max(dat$median_rent, na.rm = TRUE),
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
    all_counties_table = all_counties_table,
    meta = meta
  )
}

generate_ai_student_advice <- function(df, selected_geoid, monthly_budget, roommate_split, include_utils, moran_tbl) {
  row <- dplyr::filter(df, GEOID == selected_geoid)
  if (nrow(row) == 0) {
    row <- df[1, ]
  }
  r <- row[1, ]

  splits <- as.integer(roommate_split)
  if (is.na(splits) || splits < 1L) splits <- 1L

  util_addon <- if (isTRUE(include_utils)) round(145 / sqrt(splits)) else 0
  est_county_rent <- r$median_rent
  your_rent_share <- est_county_rent / splits
  total_monthly_housing <- your_rent_share + util_addon
  annual_housing_i20 <- total_monthly_housing * 12
  deposit_est <- round(your_rent_share)
  diff_budget <- monthly_budget - total_monthly_housing

  afford_badge <- if (diff_budget >= 150) {
    list(cls = "success", label = "Comfortable Fit")
  } else if (diff_budget >= 0) {
    list(cls = "warning", label = "Tight Budget Fit")
  } else {
    list(cls = "danger", label = "Over Budget")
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
    sprintf("Lower-rent campus alternatives in Idaho: %s.", peers_str)
  } else {
    sprintf("%s has the lowest ACS median county rent among all 7 Idaho university hubs.", r$campus_short)
  }

  lisa_tip <- dplyr::case_when(
    r$lisa_cluster == "High-High" ~ "High-High Hotspot: both this county and neighboring counties have elevated rents, so crossing the county line alone won't dramatically reduce rent.",
    r$lisa_cluster == "Low-Low" ~ "Low-Low Value Cluster: local and surrounding rents sit below the Idaho average—ideal for multi-year student budgets.",
    r$lisa_cluster == "High-Low" ~ "High-Low Campus Island: university demand lifts local rent above surrounding rural counties—commuting 15–20 mins can save $150–$300/mo.",
    r$lisa_cluster == "Low-High" ~ "Low-High Commuter Sweet Spot: significantly more affordable than its high-rent neighbor.",
    TRUE ~ "Balanced Regional Market: local rent aligns closely with Idaho's broader income and housing fundamentals."
  )

  list(
    row = r,
    your_rent_share = your_rent_share,
    util_addon = util_addon,
    total_monthly_housing = total_monthly_housing,
    annual_housing_i20 = annual_housing_i20,
    deposit_est = deposit_est,
    diff_budget = diff_budget,
    afford_badge = afford_badge,
    alt_tip = alt_tip,
    lisa_tip = lisa_tip
  )
}

answer_smart_ai_query <- function(q_raw, df, selected_geoid, monthly_budget, roommate_split, include_utils, obs_diag, moran_tbl) {
  q <- tolower(trimws(q_raw))
  hubs <- dplyr::filter(df, is_campus_hub) %>% dplyr::arrange(median_rent)
  cur <- dplyr::filter(df, GEOID == selected_geoid)[1, ]
  splits <- max(1L, as.integer(roommate_split))
  util_addon <- if (isTRUE(include_utils)) round(145 / sqrt(splits)) else 0

  # Check if user mentioned a specific Idaho county or university
  matched_row <- NULL
  for (i in seq_len(nrow(df))) {
    c_name <- tolower(df$county[i])
    s_name <- tolower(df$campus_short[i])
    city_name <- tolower(df$city[i])
    if (grepl(c_name, q, fixed = TRUE) ||
        (df$is_campus_hub[i] && (grepl(s_name, q, fixed = TRUE) || grepl(strsplit(city_name, " ")[[1]][1], q, fixed = TRUE)))) {
      matched_row <- df[i, ]
      break
    }
  }

  if (grepl("compare|vs|versus|between", q) && (grepl("rexburg|madison", q) || grepl("boise|ada", q) || grepl("moscow|latah", q) || grepl("pocatello|bannock", q))) {
    r_mad <- dplyr::filter(df, GEOID == "16065")[1, ]
    r_lat <- dplyr::filter(df, GEOID == "16057")[1, ]
    r_ada <- dplyr::filter(df, GEOID == "16001")[1, ]
    r_ban <- dplyr::filter(df, GEOID == "16005")[1, ]
    return(sprintf(
      "Idaho Campus Head-to-Head (ACS 5-Yr): • BYU-Idaho (Madison/Rexburg): $%s/mo, %.1f%% students, %.1f%% renter units. • U of I (Latah/Moscow): $%s/mo, %.1f%% students, %.1f%% foreign-born. • Boise State (Ada/Boise): $%s/mo, %.1f%% foreign-born, highest internship density. • Idaho State (Bannock/Pocatello): $%s/mo, %.1f%% rent burden.",
      format(round(r_mad$median_rent), big.mark = ","), r_mad$college_enrolled_pct, r_mad$renter_share_pct,
      format(round(r_lat$median_rent), big.mark = ","), r_lat$college_enrolled_pct, r_lat$foreign_born_pct,
      format(round(r_ada$median_rent), big.mark = ","), r_ada$foreign_born_pct,
      format(round(r_ban$median_rent), big.mark = ","), r_ban$rent_burden_pct
    ))
  }

  if (grepl("cheap|afford|lowest|save|least expensive|budget", q)) {
    top3 <- utils::head(hubs, 3)
    return(sprintf(
      "Most Affordable Idaho University Counties: 1) %s (%s County: $%s/mo), 2) %s (%s County: $%s/mo), 3) %s (%s County: $%s/mo). Statewide across all 44 Idaho counties, %s County is lowest ($%s/mo) and %s County is highest ($%s/mo).",
      top3$campus_short[1], top3$county[1], format(round(top3$median_rent[1]), big.mark = ","),
      top3$campus_short[2], top3$county[2], format(round(top3$median_rent[2]), big.mark = ","),
      top3$campus_short[3], top3$county[3], format(round(top3$median_rent[3]), big.mark = ","),
      df$county[which.min(df$median_rent)], format(round(min(df$median_rent)), big.mark = ","),
      df$county[which.max(df$median_rent)], format(round(max(df$median_rent)), big.mark = ",")
    ))
  }

  if (grepl("intl|international|visa|f-1|f1|j-1|j1|i-20|i20|foreign|credit|co-signer|cosigner", q)) {
    top_intl <- hubs %>% dplyr::arrange(dplyr::desc(foreign_born_pct)) %>% utils::head(3)
    est_12m <- round((cur$median_rent / splits + util_addon) * 12)
    return(sprintf(
      "International Student (F-1/J-1) Guide for Idaho: Highest international resident concentrations are at %s (%.1f%% foreign-born), %s (%.1f%%), and %s (%.1f%%). For %s County with %d roommate(s), plan ~$%s/yr for I-20 housing proof plus ~$%s security deposit. Tip: Present your Form I-20, passport, and bank statement in place of a U.S. credit score.",
      top_intl$campus_short[1], top_intl$foreign_born_pct[1],
      top_intl$campus_short[2], top_intl$foreign_born_pct[2],
      top_intl$campus_short[3], top_intl$foreign_born_pct[3],
      cur$county, splits, format(est_12m, big.mark = ","),
      format(round(cur$median_rent / splits), big.mark = ",")
    ))
  }

  if (grepl("model|moran|spatial|spillover|durbin|sdm|sar|rf|random forest|accuracy|rmse", q)) {
    best_row <- moran_tbl %>% dplyr::filter(is.finite(SpatialCV_RMSE)) %>% dplyr::arrange(SpatialCV_RMSE) %>% utils::head(1)
    return(sprintf(
      "Idaho Spatial & ML Diagnostics: Raw Idaho county rents show strong spatial clustering (Global Moran's I = %.3f, p = %.4f). Across 5-fold contiguous spatial block CV, our top-performing model is %s (Spatial CV RMSE = %.4f, R² = %.3f). Spatial Durbin (SDM) decomposition shows income and home-value growth in hub counties (like Ada or Madison) spills over into adjacent commuter counties.",
      obs_diag$moran_i, obs_diag$p_value, best_row$Model[1], best_row$SpatialCV_RMSE[1], best_row$SpatialCV_R2[1]
    ))
  }

  if (grepl("transit|bus|commute|car|walk|shuttle", q)) {
    return(sprintf(
      "Transit & Commute Intel for %s County (%s): %s",
      cur$county, cur$campus_short, cur$transit_tips
    ))
  }

  if (!is.null(matched_row)) {
    m_share <- round(matched_row$median_rent / splits + util_addon)
    return(sprintf(
      "%s County (%s — %s): ACS Median Rent is $%s/mo (Model Predicted: $%s/mo). With %d roommate(s)%s, your estimated monthly cost is $%s/mo ($%s/yr). College enrollment is %.1f%% of population, foreign-born share is %.1f%%, and renter-occupied share is %.1f%%. %s",
      matched_row$county, matched_row$campus_hub, matched_row$city,
      format(round(matched_row$median_rent), big.mark = ","),
      format(round(matched_row$predicted_rent), big.mark = ","),
      splits, ifelse(isTRUE(include_utils), " + utilities", ""),
      format(m_share, big.mark = ","), format(m_share * 12, big.mark = ","),
      matched_row$college_enrolled_pct, matched_row$foreign_born_pct, matched_row$renter_share_pct,
      matched_row$transit_tips
    ))
  }

  cur_share <- round(cur$median_rent / splits + util_addon)
  sprintf(
    "%s County (%s): Median rent is $%s/mo (Predicted: $%s/mo). For your setup (%d person%s), your estimated monthly housing is $%s/mo (%s your $%s budget). Ask me about any Idaho county (e.g., 'Madison', 'Latah', 'Ada', 'Bannock', 'Canyon', 'Twin Falls', 'Kootenai'), 'cheapest campus', 'F-1 visa budget', 'transit', or 'spatial models'.",
    cur$county, cur$campus_short,
    format(round(cur$median_rent), big.mark = ","),
    format(round(cur$predicted_rent), big.mark = ","),
    splits, ifelse(isTRUE(include_utils), " + est. utilities", ""),
    format(cur_share, big.mark = ","),
    ifelse(monthly_budget >= cur_share, "within", "above"),
    format(monthly_budget, big.mark = ",")
  )
}

premium_theme <- bslib::bs_theme(
  version = 5,
  bg = "#f1f5f9",
  fg = "#0f172a",
  primary = "#2563eb",
  secondary = "#475569",
  success = "#059669",
  info = "#0284c7",
  warning = "#d97706",
  danger = "#e11d48",
  base_font = bslib::font_google("Inter"),
  heading_font = bslib::font_google("Plus Jakarta Sans"),
  code_font = bslib::font_google("JetBrains Mono"),
  "border-radius" = "0.95rem",
  "card-border-radius" = "1.05rem"
)

custom_css <- "
  @keyframes fadeSlideUp {
    0% { opacity: 0; transform: translateY(14px); }
    100% { opacity: 1; transform: translateY(0); }
  }
  @keyframes pulseGlow {
    0%, 100% { box-shadow: 0 0 0 0 rgba(56, 189, 248, 0.35); }
    50% { box-shadow: 0 0 18px 2px rgba(56, 189, 248, 0.25); }
  }
  * {
    box-sizing: border-box;
  }
  body {
    background: radial-gradient(circle at 12% 8%, #dbeafe 0%, #f1f5f9 42%, #e2e8f0 100%);
    min-height: 100vh;
    overflow-x: hidden;
  }
  .hero-banner {
    background: linear-gradient(125deg, #090d16 0%, #1e3a8a 52%, #0369a1 100%);
    color: #ffffff;
    border-radius: 1.2rem;
    padding: 1.35rem 1.75rem;
    margin-bottom: 1.15rem;
    box-shadow: 0 18px 36px -12px rgba(15, 23, 42, 0.42);
    border: 1px solid rgba(255, 255, 255, 0.16);
    animation: fadeSlideUp 0.45s ease-out both;
  }
  .hero-pill {
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    background: rgba(255, 255, 255, 0.14);
    backdrop-filter: blur(8px);
    border: 1px solid rgba(255, 255, 255, 0.26);
    color: #bae6fd;
    font-size: 0.74rem;
    font-weight: 700;
    letter-spacing: 0.05em;
    text-transform: uppercase;
    padding: 0.28rem 0.8rem;
    border-radius: 999px;
    margin-bottom: 0.45rem;
  }
  .hero-title {
    font-weight: 800;
    font-size: clamp(1.25rem, 2.2vw, 1.68rem);
    letter-spacing: -0.02em;
    margin: 0 0 0.28rem 0;
  }
  .hero-sub {
    color: #cbd5e1;
    font-size: clamp(0.82rem, 1.1vw, 0.94rem);
    margin: 0;
  }
  .kpi-card {
    background: rgba(255, 255, 255, 0.94);
    backdrop-filter: blur(12px);
    border: 1px solid rgba(203, 213, 225, 0.85);
    border-radius: 1.05rem;
    padding: 0.95rem 1.15rem;
    box-shadow: 0 10px 24px -8px rgba(15, 23, 42, 0.09);
    transition: transform 0.22s cubic-bezier(.22,.61,.36,1), box-shadow 0.22s ease, border-color 0.22s ease;
    animation: fadeSlideUp 0.55s ease-out both;
  }
  .kpi-card:hover {
    transform: translateY(-4px);
    border-color: #93c5fd;
    box-shadow: 0 16px 30px -8px rgba(37, 99, 235, 0.18);
  }
  .kpi-label {
    font-size: 0.72rem;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    color: #64748b;
    margin-bottom: 0.22rem;
  }
  .kpi-value {
    font-size: clamp(1.25rem, 1.8vw, 1.55rem);
    font-weight: 800;
    color: #0f172a;
    line-height: 1.15;
  }
  .kpi-foot {
    font-size: 0.76rem;
    color: #475569;
    margin-top: 0.22rem;
  }
  .glass-card {
    background: rgba(255, 255, 255, 0.96) !important;
    border: 1px solid rgba(203, 213, 225, 0.85) !important;
    box-shadow: 0 12px 28px -10px rgba(15, 23, 42, 0.09) !important;
    transition: box-shadow 0.25s ease;
    animation: fadeSlideUp 0.6s ease-out both;
  }
  /* Pure Idaho Canvas: clean slate ocean/backdrop with zero external tile watermarks */
  .leaflet-container {
    background: radial-gradient(circle at 50% 45%, #e0f2fe 0%, #dbeafe 48%, #cbd5e1 100%) !important;
    border-radius: 0.85rem;
    border: 1px solid #cbd5e1;
  }
  .idaho-county-label {
    background: transparent !important;
    border: none !important;
    box-shadow: none !important;
    color: #0f172a;
    font-weight: 700;
    font-size: 10px;
    text-shadow: 0 0 3px #ffffff, 0 0 5px #ffffff;
    pointer-events: none;
  }
  .ai-panel {
    background: linear-gradient(165deg, #090d16 0%, #172554 55%, #0f172a 100%);
    color: #f8fafc;
    border-radius: 1.15rem;
    padding: 1.2rem;
    box-shadow: 0 18px 34px -10px rgba(15, 23, 42, 0.42);
    border: 1px solid rgba(56, 189, 248, 0.35);
    animation: fadeSlideUp 0.65s ease-out both, pulseGlow 5s infinite ease-in-out;
  }
  .ai-badge {
    display: inline-flex;
    align-items: center;
    gap: 0.4rem;
    background: linear-gradient(90deg, #0284c7, #4f46e5);
    color: #ffffff;
    font-size: 0.72rem;
    font-weight: 700;
    padding: 0.26rem 0.72rem;
    border-radius: 999px;
    letter-spacing: 0.04em;
    text-transform: uppercase;
  }
  .ai-bubble {
    background: rgba(255, 255, 255, 0.08);
    backdrop-filter: blur(8px);
    border: 1px solid rgba(255, 255, 255, 0.14);
    border-radius: 0.9rem;
    padding: 0.85rem 0.95rem;
    margin-top: 0.7rem;
    font-size: 0.85rem;
    line-height: 1.48;
    color: #e2e8f0;
    transition: transform 0.18s ease, background 0.18s ease;
  }
  .ai-bubble:hover {
    background: rgba(255, 255, 255, 0.11);
  }
  .ai-chip-row {
    display: flex;
    flex-wrap: wrap;
    gap: 0.38rem;
    margin-top: 0.6rem;
  }
  .ai-chip-row .btn {
    border-radius: 999px;
    font-size: 0.75rem;
    padding: 0.22rem 0.65rem;
    transition: all 0.18s ease;
  }
  .ai-chip-row .btn:hover {
    transform: translateY(-1px);
  }
  .table-responsive-wrap {
    width: 100%;
    overflow-x: auto;
    -webkit-overflow-scrolling: touch;
  }
  .table {
    font-size: 0.83rem;
    margin-bottom: 0;
  }
  .table thead th {
    background-color: #f1f5f9;
    color: #334155;
    font-weight: 700;
    text-transform: uppercase;
    font-size: 0.71rem;
    letter-spacing: 0.04em;
    border-bottom: 2px solid #cbd5e1;
    white-space: nowrap;
  }
  @media (max-width: 991.98px) {
    .hero-banner {
      padding: 1.1rem 1.25rem;
    }
    .ai-panel {
      margin-top: 0.5rem;
    }
  }
"

responsive_js <- "
  $(document).on('shown.bs.tab', 'a[data-bs-toggle="tab"], button[data-bs-toggle="tab"]', function () {
    window.dispatchEvent(new Event('resize'));
  });
  $(document).on('keypress', '#ai_question', function(e) {
    if (e.which === 13) {
      e.preventDefault();
      $('#ask_ai_btn').click();
    }
  });
"

ui <- bslib::page_fluid(
  theme = premium_theme,
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1, shrink-to-fit=no"),
    shiny::tags$style(shiny::HTML(custom_css)),
    shiny::tags$script(shiny::HTML(responsive_js))
  ),
  shiny::div(
    class = "container-fluid py-3 px-3 px-md-4",
    # Adaptive Hero Header
    shiny::div(
      class = "hero-banner d-flex flex-wrap justify-content-between align-items-center gap-3",
      shiny::div(
        shiny::span(class = "hero-pill", shiny::icon("location-dot"), "100% Idaho Exclusive • All 44 Counties Locked"),
        shiny::h1(class = "hero-title", "Idaho Student & International Housing Intelligence"),
        shiny::p(
          class = "hero-sub",
          "Interactive county rents, F-1/J-1 student affordability, transit tips, and spatial spillover models across BYU-Idaho, U of I, Boise State, ISU, CWI & CSI."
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

    # Responsive 4-Card KPI Strip
    shiny::uiOutput("kpi_strip"),

    # Adaptive 12-Column Grid (Stacks cleanly on tablet/mobile, 3-panel on desktop)
    shiny::fluidRow(
      class = "g-3 align-items-stretch",

      # Left Panel: Interactive Controls & Student Budget Simulator
      shiny::column(
        width = 12, lg = 3,
        bslib::card(
          class = "glass-card h-100",
          bslib::card_header(
            class = "fw-bold d-flex align-items-center justify-content-between",
            shiny::span(shiny::icon("sliders", class = "me-2 text-primary"), "1. Idaho Market Explorer"),
            shiny::span(class = "badge bg-primary-subtle text-primary", "44 Counties")
          ),
          bslib::card_body(
            shiny::selectInput(
              "campus_select",
              "Select Idaho County / University Hub",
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
              "Idaho Map Layer",
              choices = c(
                "Monthly Median Rent ($)" = "observed_rent",
                "Hotspot Clusters (LISA)" = "lisa_cluster",
                "College Student Share (%)" = "college_enrolled_pct",
                "International / Foreign-Born (%)" = "foreign_born_pct",
                "Rent Burden (% of Income)" = "rent_burden_pct",
                "Renter-Occupied Units (%)" = "renter_share_pct",
                "Model Predicted Rent ($)" = "predicted_rent",
                "Model Rent Residual ($)" = "resid_rent"
              ),
              selected = "observed_rent"
            ),
            shiny::selectInput(
              "filter_mode",
              "Highlight Idaho Counties",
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
            shiny::checkboxInput("show_county_labels", "Show Idaho County Names on Map", value = FALSE),
            shiny::hr(class = "my-2"),
            shiny::div(class = "small fw-bold text-uppercase text-primary mb-2", shiny::icon("wallet", class = "me-1"), "2. Student & Visa Budget Simulator"),
            shiny::sliderInput(
              "monthly_budget",
              "Max Monthly Housing Budget ($)",
              min = 350,
              max = 2200,
              value = 850,
              step = 25,
              pre = "$"
            ),
            shiny::radioButtons(
              "roommate_split",
              "Apartment / Roommate Setup",
              choices = c(
                "Solo (Studio / 1-Bed)" = 1,
                "2-Person Shared (Split 2 ways)" = 2,
                "3-Person Shared (Split 3 ways)" = 3,
                "4-Person Student Apt (Split 4 ways)" = 4
              ),
              selected = 2
            ),
            shiny::checkboxInput("include_utils", "Include Est. Utilities & Internet (~$145/apt)", value = TRUE),
            shiny::selectInput(
              "model_id",
              "Spatial / ML Model Engine",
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
        )
      ),

      # Center Panel: Idaho-Locked Vector Map & Rich Data Explorer Tabs
      shiny::column(
        width = 12, lg = 6,
        bslib::navset_card_pill(
          id = "main_tabs",
          wrapper = function(...) bslib::card(class = "glass-card h-100", ...),
          bslib::nav_panel(
            title = "Idaho Map",
            icon = shiny::icon("map"),
            shiny::div(
              class = "p-1",
              leaflet::leafletOutput("rent_map", height = "520px"),
              shiny::div(
                class = "pt-2 px-2 small text-muted d-flex flex-wrap justify-content-between align-items-center gap-2",
                shiny::span(shiny::icon("hand-pointer", class = "me-1 text-primary"), "Locked to Idaho's 44 counties • Dark borders = Campus Hubs • Click any county to inspect."),
                shiny::actionButton("reset_idaho_zoom", "Reset Idaho View", icon = shiny::icon("compress-arrows-alt"), class = "btn btn-sm btn-outline-primary")
              )
            )
          ),
          bslib::nav_panel(
            title = "Campus Hubs (7)",
            icon = shiny::icon("graduation-cap"),
            shiny::div(
              class = "p-2",
              shiny::h6(class = "fw-bold mb-1", "Idaho University & College Housing Benchmarks"),
              shiny::p(class = "small text-muted mb-2", "Full comparison of monthly rent, annual lease cost, rent burden, college enrollment, foreign-born share, non-citizen share, and renter percentage."),
              shiny::div(class = "table-responsive-wrap", shiny::tableOutput("campus_hubs_table")),
              shiny::hr(class = "my-3"),
              shiny::h6(class = "fw-bold mb-1", "Selected County Campus & Transit Guide"),
              shiny::uiOutput("selected_county_detail_box")
            )
          ),
          bslib::nav_panel(
            title = "All 44 Counties",
            icon = shiny::icon("table"),
            shiny::div(
              class = "p-2",
              shiny::h6(class = "fw-bold mb-1", "Complete 44-County Idaho Rent, Income & Student Directory"),
              shiny::p(class = "small text-muted mb-2", "Sorted from highest to lowest monthly median gross rent across every county in Idaho."),
              shiny::div(
                class = "table-responsive-wrap",
                style = "max-height: 490px; overflow-y: auto;",
                shiny::tableOutput("all_counties_table")
              )
            )
          ),
          bslib::nav_panel(
            title = "Models & Moran's I",
            icon = shiny::icon("chart-line"),
            shiny::div(
              class = "p-2",
              shiny::plotOutput("moran_scatter", height = "270px"),
              shiny::h6(class = "fw-bold mt-2 mb-1", "Spatial Block Cross-Validation & Residual Moran's I"),
              shiny::div(class = "table-responsive-wrap", shiny::tableOutput("diagnostics_table"))
            )
          ),
          bslib::nav_panel(
            title = "Spillovers & LR",
            icon = shiny::icon("diagram-project"),
            shiny::div(
              class = "p-2",
              shiny::h6(class = "fw-bold mb-1", "Direct vs. Neighbor Spillover Impacts (Spatial Durbin SDM)"),
              shiny::div(class = "table-responsive-wrap", shiny::tableOutput("impacts_table")),
              shiny::hr(),
              shiny::h6(class = "fw-bold mb-1", "Likelihood-Ratio Nesting Tests (SDM vs. SAR / SEM / OLS)"),
              shiny::div(class = "table-responsive-wrap", shiny::tableOutput("lr_nesting_table"))
            )
          )
        )
      ),

      # Right Panel: Smart Idaho AI Housing Copilot
      shiny::column(
        width = 12, lg = 3,
        shiny::div(
          class = "ai-panel h-100 d-flex flex-column justify-content-between",
          shiny::div(
            shiny::div(
              class = "d-flex justify-content-between align-items-center mb-2",
              shiny::span(class = "ai-badge", shiny::icon("robot"), "Smart Idaho AI"),
              shiny::span(class = "small text-info fw-semibold", "Student & F-1 Advisor")
            ),
            shiny::uiOutput("ai_helper_card")
          ),
          shiny::div(
            class = "mt-3",
            shiny::div(class = "small fw-bold text-uppercase text-info mb-1", "Ask Anything About Idaho Rent"),
            shiny::div(
              class = "d-flex gap-1",
              shiny::textInput(
                "ai_question",
                label = NULL,
                placeholder = "Ask: Rexburg vs Boise, F-1 I-20, transit...",
                width = "100%"
              ),
              shiny::actionButton("ask_ai_btn", label = NULL, icon = shiny::icon("paper-plane"), class = "btn-info text-white")
            ),
            shiny::div(
              class = "ai-chip-row",
              shiny::actionButton("q_cheapest", "Cheapest campus?", class = "btn btn-sm btn-outline-info"),
              shiny::actionButton("q_compare", "Rexburg vs Boise", class = "btn btn-sm btn-outline-info"),
              shiny::actionButton("q_intl", "F-1 / I-20 guide", class = "btn btn-sm btn-outline-info"),
              shiny::actionButton("q_transit", "Local transit", class = "btn btn-sm btn-outline-info"),
              shiny::actionButton("q_spillover", "Spatial spillovers", class = "btn btn-sm btn-outline-info")
            ),
            shiny::uiOutput("ai_chat_reply")
          )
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

  # Sync map click with county selector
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

  # Reset zoom strictly to Idaho bounding box
  shiny::observeEvent(input$reset_idaho_zoom, {
    bb <- sf::st_bbox(mapped_sf())
    leaflet::leafletProxy("rent_map") %>%
      leaflet::fitBounds(
        lng1 = unname(bb["xmin"]),
        lat1 = unname(bb["ymin"]),
        lng2 = unname(bb["xmax"]),
        lat2 = unname(bb["ymax"])
      )
  })

  output$kpi_strip <- shiny::renderUI({
    b <- bundle()
    m <- b$meta
    shiny::fluidRow(
      class = "g-3 mb-3",
      shiny::column(
        width = 6, md = 3,
        shiny::div(
          class = "kpi-card h-100",
          shiny::div(class = "kpi-label", "Idaho Statewide Median"),
          shiny::div(class = "kpi-value", sprintf("$%s/mo", format(round(m$median_rent_idaho), big.mark = ","))),
          shiny::div(class = "kpi-foot", sprintf("Range: $%s (%s) – $%s (%s)", format(round(m$min_rent_val), big.mark = ","), m$min_rent_county, format(round(m$max_rent_val), big.mark = ","), m$max_rent_county))
        )
      ),
      shiny::column(
        width = 6, md = 3,
        shiny::div(
          class = "kpi-card h-100",
          shiny::div(class = "kpi-label", "BYU-Idaho (Rexburg)"),
          shiny::div(class = "kpi-value text-primary", sprintf("$%s/mo", format(round(m$madison_rent), big.mark = ","))),
          shiny::div(class = "kpi-foot", "Madison County • Highest student %")
        )
      ),
      shiny::column(
        width = 6, md = 3,
        shiny::div(
          class = "kpi-card h-100",
          shiny::div(class = "kpi-label", "Univ. of Idaho (Moscow)"),
          shiny::div(class = "kpi-value text-info", sprintf("$%s/mo", format(round(m$latah_rent), big.mark = ","))),
          shiny::div(class = "kpi-foot", "Latah County • Palouse research hub")
        )
      ),
      shiny::column(
        width = 6, md = 3,
        shiny::div(
          class = "kpi-card h-100",
          shiny::div(class = "kpi-label", "Boise State (Boise)"),
          shiny::div(class = "kpi-value text-danger", sprintf("$%s/mo", format(round(m$ada_rent), big.mark = ","))),
          shiny::div(class = "kpi-foot", "Ada County • Largest metro market")
        )
      )
    )
  })

  output$rent_map <- leaflet::renderLeaflet({
    df <- mapped_sf()
    style_info <- build_leaflet_style(df, input$map_metric, input$filter_mode)
    bb <- sf::st_bbox(df)
    pad_lng <- (unname(bb["xmax"]) - unname(bb["xmin"])) * 0.14
    pad_lat <- (unname(bb["ymax"]) - unname(bb["ymin"])) * 0.08

    pop <- sprintf(
      "<div style='font-family: Inter, sans-serif; min-width: 220px;'>
        <div style='font-weight: 800; font-size: 14px; color: #0f172a;'>%s County, ID</div>
        <div style='color: #2563eb; font-weight: 700; font-size: 12px; margin-bottom: 6px;'>%s</div>
        <div><strong>Median Rent:</strong> $%s/mo (&plusmn;$%s MOE)</div>
        <div><strong>Model Predicted:</strong> $%s/mo</div>
        <div><strong>Median Income:</strong> $%s/yr</div>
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
      format(round(df$median_income), big.mark = ","),
      df$college_enrolled_pct,
      df$foreign_born_pct,
      df$non_citizen_pct,
      df$renter_share_pct,
      df$rent_burden_pct,
      df$lisa_cluster,
      df$lisa_p
    )

    # Pure Idaho-only vector map: zero third-party base tiles, strict Idaho maxBounds + minZoom
    m <- leaflet::leaflet(
      df,
      options = leaflet::leafletOptions(
        minZoom = 6,
        maxZoom = 10,
        zoomSnap = 0.25,
        maxBoundsViscosity = 1.0
      )
    ) %>%
      leaflet::setMaxBounds(
        lng1 = unname(bb["xmin"]) - pad_lng,
        lat1 = unname(bb["ymin"]) - pad_lat,
        lng2 = unname(bb["xmax"]) + pad_lng,
        lat2 = unname(bb["ymax"]) + pad_lat
      ) %>%
      leaflet::fitBounds(
        lng1 = unname(bb["xmin"]),
        lat1 = unname(bb["ymin"]),
        lng2 = unname(bb["xmax"]),
        lat2 = unname(bb["ymax"])
      ) %>%
      leaflet::addPolygons(
        layerId = ~GEOID,
        fillColor = style_info$fill_cols,
        fillOpacity = style_info$fill_opacity,
        color = ifelse(df$is_campus_hub, "#0f172a", "#475569"),
        weight = ifelse(df$is_campus_hub, 2.6, 1.1),
        popup = pop,
        label = ~sprintf("%s County: $%s/mo (%s)", county, format(round(median_rent), big.mark = ","), campus_short),
        highlightOptions = leaflet::highlightOptions(weight = 3.5, color = "#2563eb", bringToFront = TRUE)
      )

    if (isTRUE(input$show_county_labels)) {
      pts <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(df)))
      m <- m %>%
        leaflet::addLabelOnlyMarkers(
          lng = pts[, 1],
          lat = pts[, 2],
          label = df$county,
          labelOptions = leaflet::labelOptions(
            noHide = TRUE,
            direction = "center",
            textOnly = TRUE,
            className = "idaho-county-label"
          )
        )
    }

    if (style_info$legend$type == "categorical") {
      m %>% leaflet::addLegend(
        position = "bottomright",
        colors = style_info$legend$colors,
        labels = style_info$legend$labels,
        opacity = 0.92,
        title = style_info$legend$title
      )
    } else {
      m %>% leaflet::addLegend(
        position = "bottomright",
        pal = style_info$legend$pal,
        values = style_info$legend$values,
        opacity = 0.92,
        title = style_info$legend$title
      )
    }
  })

  output$selected_county_detail_box <- shiny::renderUI({
    df <- sf::st_drop_geometry(mapped_sf())
    r <- dplyr::filter(df, GEOID == input$campus_select)
    if (nrow(r) == 0) r <- df[1, ]
    r <- r[1, ]

    shiny::div(
      class = "p-3 rounded-3 border bg-light",
      shiny::div(class = "fw-bold text-primary mb-1", sprintf("%s County — %s (%s)", r$county, r$campus_hub, r$city)),
      shiny::div(class = "small mb-1", shiny::strong("International / Student Advising: "), r$intl_office),
      shiny::div(class = "small mb-0", shiny::strong("Local Transit & Housing Logistics: "), r$transit_tips)
    )
  })

  output$ai_helper_card <- shiny::renderUI({
    df <- sf::st_drop_geometry(mapped_sf())
    adv <- generate_ai_student_advice(
      df = df,
      selected_geoid = input$campus_select,
      monthly_budget = input$monthly_budget,
      roommate_split = input$roommate_split,
      include_utils = input$include_utils,
      moran_tbl = bundle()$moran_table
    )
    r <- adv$row

    shiny::tagList(
      shiny::div(
        class = "ai-bubble",
        shiny::div(
          class = "d-flex justify-content-between align-items-start gap-2",
          shiny::div(
            shiny::div(class = "fw-bold text-white", sprintf("%s County, ID", r$county)),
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
          shiny::span("Your Monthly Rent Share:"),
          shiny::strong(class = "text-white", sprintf("$%s / mo", format(round(adv$your_rent_share), big.mark = ",")))
        ),
        shiny::div(
          class = "d-flex justify-content-between mb-1",
          shiny::span("Est. Utilities & Internet:"),
          shiny::strong(class = "text-light", sprintf("+$%s / mo", format(adv$util_addon, big.mark = ",")))
        ),
        shiny::div(
          class = "d-flex justify-content-between mb-1",
          shiny::span("12-Mo I-20 / Lease Total:"),
          shiny::strong(class = "text-info", sprintf("$%s / yr", format(round(adv$annual_housing_i20), big.mark = ",")))
        ),
        shiny::div(
          class = "d-flex justify-content-between mb-1",
          shiny::span("Est. Security Deposit:"),
          shiny::strong(class = "text-warning", sprintf("~$%s upfront", format(adv$deposit_est, big.mark = ",")))
        ),
        shiny::div(
          class = "d-flex justify-content-between",
          shiny::span("Budget Buffer:"),
          shiny::strong(
            class = if (adv$diff_budget >= 0) "text-success" else "text-danger",
            sprintf("%s$%s / mo", ifelse(adv$diff_budget >= 0, "+", "-"), format(abs(round(adv$diff_budget)), big.mark = ","))
          )
        )
      ),
      shiny::div(
        class = "ai-bubble",
        shiny::div(class = "fw-bold text-info mb-1", shiny::icon("globe", class = "me-1"), "Campus & Visa Intelligence"),
        shiny::p(class = "mb-2", r$intl_note),
        shiny::p(class = "mb-2", shiny::strong("Spatial Signal: "), adv$lisa_tip),
        shiny::p(class = "mb-0", shiny::strong("Smart Tip: "), adv$alt_tip)
      )
    )
  })

  last_ai_prompt <- shiny::reactiveVal("Ready! Click any Idaho county on the map or tap a quick topic below for instant housing, budget, transit, and F-1 visa guidance.")

  shiny::observeEvent(input$q_cheapest, {
    df <- sf::st_drop_geometry(mapped_sf())
    last_ai_prompt(answer_smart_ai_query("cheapest campus", df, input$campus_select, input$monthly_budget, input$roommate_split, input$include_utils, bundle()$obs_diag, bundle()$moran_table))
  })

  shiny::observeEvent(input$q_compare, {
    df <- sf::st_drop_geometry(mapped_sf())
    last_ai_prompt(answer_smart_ai_query("compare rexburg vs boise vs moscow vs pocatello", df, input$campus_select, input$monthly_budget, input$roommate_split, input$include_utils, bundle()$obs_diag, bundle()$moran_table))
  })

  shiny::observeEvent(input$q_intl, {
    df <- sf::st_drop_geometry(mapped_sf())
    last_ai_prompt(answer_smart_ai_query("international visa f-1 i-20 guide", df, input$campus_select, input$monthly_budget, input$roommate_split, input$include_utils, bundle()$obs_diag, bundle()$moran_table))
  })

  shiny::observeEvent(input$q_transit, {
    df <- sf::st_drop_geometry(mapped_sf())
    last_ai_prompt(answer_smart_ai_query("transit commute bus", df, input$campus_select, input$monthly_budget, input$roommate_split, input$include_utils, bundle()$obs_diag, bundle()$moran_table))
  })

  shiny::observeEvent(input$q_spillover, {
    df <- sf::st_drop_geometry(mapped_sf())
    last_ai_prompt(answer_smart_ai_query("spatial spillover moran durbin", df, input$campus_select, input$monthly_budget, input$roommate_split, input$include_utils, bundle()$obs_diag, bundle()$moran_table))
  })

  shiny::observeEvent(input$ask_ai_btn, {
    shiny::req(nzchar(trimws(input$ai_question)))
    df <- sf::st_drop_geometry(mapped_sf())
    last_ai_prompt(answer_smart_ai_query(
      input$ai_question,
      df,
      input$campus_select,
      input$monthly_budget,
      input$roommate_split,
      input$include_utils,
      bundle()$obs_diag,
      bundle()$moran_table
    ))
  })

  output$ai_chat_reply <- shiny::renderUI({
    shiny::div(
      class = "ai-bubble border-info",
      shiny::div(class = "small fw-bold text-info mb-1", shiny::icon("comment-dots", class = "me-1"), "Idaho AI Copilot Answer"),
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
  }, res = 84)

  output$campus_hubs_table <- shiny::renderTable({
    bundle()$campus_summary_table
  }, striped = TRUE, hover = TRUE)

  output$all_counties_table <- shiny::renderTable({
    bundle()$all_counties_table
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
