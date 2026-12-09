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

if (file.exists("~/.Renviron")) readRenviron("~/.Renviron")

lisa_palette_map <- c(
  "High-High" = "#e11d48", "Low-Low" = "#2563eb", "High-Low" = "#f59e0b",
  "Low-High" = "#06b6d4", "Not Significant" = "#cbd5e1", "Missing" = "#94a3b8"
)

hero_slides_catalog <- tibble::tribble(
  ~category_key, ~title, ~subtitle, ~badge, ~photo_url, ~fallback_grad,
  "Student Apartments", "Campus & Shared Student Living", "Compare semester by-the-bed rates, floor plans, deposits, and walking/bus commutes.", "Student & F-1 Focus", "https://images.unsplash.com/photo-1522708323590-d24dbb6b0267?auto=format&fit=crop&w=1400&q=80", "linear-gradient(120deg, #0f172a 0%, #1d4ed8 55%, #0284c7 100%)",
  "Non-Student Apartments", "Non-Student & Commuter Apartments", "Check non-student eligibility, 12-month leases, deposits, utilities, and fair rent targets.", "Non-Student Ready", "https://images.unsplash.com/photo-1502672260266-1c1ef2d93688?auto=format&fit=crop&w=1400&q=80", "linear-gradient(120deg, #0f172a 0%, #0369a1 55%, #0f766e 100%)",
  "Full Single-Family Houses", "Full Houses, Square Footage & School Commute", "Evaluate whole-home sq ft, deposits, kids' school commutes, and what you can negotiate.", "Full House & Family", "https://images.unsplash.com/photo-1568605114967-8130f3a36994?auto=format&fit=crop&w=1400&q=80", "linear-gradient(120deg, #1e1b4b 0%, #4338ca 55%, #2563eb 100%)"
)

listings_catalog <- tibble::tribble(
  ~GEOID, ~listing_name, ~neighborhood, ~property_category, ~housing_mode, ~floor_plan, ~sqft, ~monthly_whole, ~monthly_per_person, ~deposit_est, ~deposit_rules, ~lease_term, ~utilities_info, ~commute_schools, ~non_student_ok, ~pros, ~cons,
  "16065", "The Cedars / The Grand / Centre Square", "South Rexburg (Near BYU-I)", "Student Apartments", "Off-Campus (BYU-I Approved)", "3 Bed / 2 Bath (Shared or Private)", 1320L, 1740, 485, 150, "Refundable security deposit; BYU-I approved student housing contract.", "Per Semester (14 wks)", "Furniture, fiber Wi-Fi, smart TV, gym & utilities bundled.", "3-8 min walk/bike to BYU-I; ~6 min drive to Madison Jr/Sr High.", FALSE, "Strong amenities & bundled utilities at Rexburg student rates.", "Not open to non-students; parking pass extra; fills early.",
  "16065", "University Village (BYU-Idaho)", "Rexburg Campus Core", "Student Apartments", "On-Campus", "2 Bed / 1 Bath or Family Flat", 860L, 1480, 540, 150, "Managed via student housing/account; student/family rules apply.", "Semester / Track", "Utilities, internet & furniture included; single-bill simplicity.", "Steps to BYU-I classes; ~5 min drive to local schools.", FALSE, "Zero utility setup hassle; right next to campus.", "Student eligibility & campus rules; limited family units.",
  "16065", "Rexburg Non-Student & Family Apts", "West / North Rexburg & Sugar City", "Non-Student Apartments", "Off-Campus (Open Market)", "2 Bed / 1.5 Bath or 3 Bed / 2 Bath", 1160L, 1325, 665, 950, "Typically ~0.75-1x monthly rent; income/credit or co-signer reviewed.", "12-Month Lease", "Tenant typically pays electric/gas; water/trash varies.", "8-12 min drive to BYU-I/main roads; ~5-8 min to Madison District schools.", TRUE, "Open to non-students & families; steady 12-month lease.", "Higher whole-unit rent than shared student beds; fewer furnished options.",
  "16065", "Madison Single-Family Houses (3-4 BR)", "Rexburg / Sugar City Neighborhoods", "Full Single-Family Houses", "Off-Campus (Full House)", "3-4 Bed / 2 Bath Single-Family House", 1780L, 1950, 650, 1650, "Often ~1 month's rent; separate pet deposit/fee if pets allowed.", "12-Month Lease", "Tenant pays electric, gas, water/sewer/trash & yard/snow upkeep.", "8-15 min drive to campus/work; direct neighborhood school routes.", TRUE, "Full square footage, private yard, garage & negotiation room.", "Higher deposit & monthly utility/lawn/snow responsibility.",
  "16057", "The Republic on Main / AlmonPlex", "Moscow Campus Edge / Downtown", "Student Apartments", "Off-Campus (Walk to UI)", "4 Bed / 4 Bath or 2 Bed / 2 Bath", 1280L, 2680, 765, 650, "By-the-bed deposit; guarantor, income proof, or F-1 I-20 documentation.", "12-Month Lease", "Internet & laundry often included; electric/water split rules vary.", "2-8 min walk/bike to U of I; ~5 min to Moscow elementary/middle schools.", TRUE, "Private bath options; close to U of I & downtown Moscow.", "12-month commitment & higher per-bed cost than Rexburg.",
  "16057", "Palouse Non-Student Apartments", "East / South Moscow", "Non-Student Apartments", "Off-Campus (Open Market)", "1-2 Bed / 1-1.5 Bath", 840L, 1180, 590, 900, "Standard 12-month lease deposit; verify pet & parking fees.", "12-Month Lease", "SMART bus nearby; utilities split between landlord & tenant.", "5-10 min drive or SMART bus to campus/town; quick school access.", TRUE, "Good fit for non-students, grad couples & SMART bus riders.", "Winter heating bills & tight seasonal availability.",
  "16057", "Moscow Full Single-Family Houses", "Moscow Residential / South Hill", "Full Single-Family Houses", "Off-Campus (Full House)", "3 Bed / 2 Bath House + Yard", 1620L, 1890, 630, 1600, "Typically ~1 month's rent; clarify yard & snow duties upfront.", "12-Month Lease", "Tenant pays utilities, internet & seasonal yard/snow care.", "6-12 min drive to U of I, employers & Moscow school district.", TRUE, "Private yard, extra bedrooms & room to negotiate terms.", "Higher total monthly cost & maintenance duties.",
  "16001", "Broadway / Boise State Student Apts", "Boise State / Broadway Corridor", "Student Apartments", "Off-Campus / Near Campus", "2-4 Bed / 2 Bath Shared", 1240L, 2750, 925, 750, "Individual or joint lease deposit; garage/parking often separate.", "12-Month Lease", "Wi-Fi/amenities vary; electric & water often separate.", "Walk, bike or Valley Regional Transit (VRT) bus to Boise State.", TRUE, "Close to Boise State, river greenbelt & downtown jobs.", "High per-person rent & extra parking/garage costs.",
  "16001", "Boise Non-Student Apartments", "Bench / Meridian / Boise Metro", "Non-Student Apartments", "Off-Campus (Open Market)", "1-2 Bed / 1-2 Bath", 910L, 1560, 780, 1200, "Typically ~0.75-1x monthly rent; credit/income screening applies.", "12-Month Lease", "VRT bus routes across metro; utilities typically tenant-paid.", "10-20 min commute to downtown/Boise State; Boise/West Ada schools.", TRUE, "Broad non-student apartment choice & metro job access.", "Higher deposits & competitive metro rents.",
  "16001", "Treasure Valley Full Houses (Ada)", "Boise / Meridian / Eagle", "Full Single-Family Houses", "Off-Campus (Full House)", "3-4 Bed / 2.5 Bath Single-Family Home", 1850L, 2250, 750, 2100, "Usually ~1 month's rent; negotiate lease length, pet terms or move-in date.", "12-Month Lease", "Tenant pays utilities, commute/HOA & yard upkeep.", "12-25 min commute to central Boise; neighborhood school access.", TRUE, "Generous space, family neighborhoods & negotiable lease terms.", "Highest overall monthly outlay in the core set."
)

get_county_listings <- function(df, selected_geoid) {
  cur <- dplyr::filter(df, GEOID == selected_geoid)
  if (nrow(cur) == 0) cur <- df[1, ]
  r <- cur[1, ]
  existing <- dplyr::filter(listings_catalog, GEOID == r$GEOID)
  if (nrow(existing) > 0) return(existing)
  base_rent <- round(r$median_rent)
  stud_rent <- round(r$typical_student_bed_rent)
  house_rent <- round(max(base_rent * 1.32, 1350), -1)
  tibble::tibble(
    GEOID = rep(r$GEOID, 3),
    listing_name = c(sprintf("%s Shared Student / Roommate Apt", r$county), sprintf("%s Non-Student Apartment", r$county), sprintf("%s Full Single-Family House", r$county)),
    neighborhood = rep(paste0(r$city, " / ", r$county, " County"), 3),
    property_category = c("Student Apartments", "Non-Student Apartments", "Full Single-Family Houses"),
    housing_mode = c("Off-Campus (Shared)", "Off-Campus (Open Market)", "Off-Campus (Full House)"),
    floor_plan = c("2-3 Bed / 1.5 Bath Shared", "1-2 Bed / 1-1.5 Bath", "3 Bed / 2 Bath House"),
    sqft = c(1050L, 860L, 1650L),
    monthly_whole = c(base_rent, base_rent, house_rent),
    monthly_per_person = c(stud_rent, round(base_rent / 2), round(house_rent / 3)),
    deposit_est = c(round(stud_rent), round(base_rent * 0.85), house_rent),
    deposit_rules = c("Refundable deposit; verify F-1 I-20 / bank solvency flexibility if no U.S. credit.", "Typically ~0.85-1x monthly rent; refundable subject to inspection.", "Usually ~1 month's rent; separate pet deposit/fee if applicable."),
    lease_term = c("9-12 Month Lease", "12-Month Lease", "12-Month Lease"),
    utilities_info = c("Confirm whether winter heat & internet are included.", "Verify electric/gas heating & water/trash split before signing.", "Tenant typically covers utilities, internet & yard/snow care."),
    commute_schools = rep(paste0(r$transit_tips, " Check local elementary/secondary school routes."), 3),
    non_student_ok = c(TRUE, TRUE, TRUE),
    pros = c("Lower per-person monthly cost than renting solo.", "Straightforward non-student lease terms & local convenience.", "Full house square footage, privacy & room to negotiate terms."),
    cons = c("Shared common areas & roommate coordination.", "Fewer furnished short-term choices; car helpful.", "Higher total monthly rent & utility/upkeep responsibilities.")
  )
}

score_deserved_price <- function(item, county_row, renter_profile, budget) {
  is_student <- identical(renter_profile, "Student (BYU-I / College)")
  eligible <- is_student || isTRUE(item$non_student_ok)
  listed_val <- if (is_student && !is.na(item$monthly_per_person)) item$monthly_per_person else item$monthly_whole
  fair_val <- if (identical(item$property_category, "Full Single-Family Houses")) round(max(county_row$median_rent * 1.32, 1300), -1)
    else if (is_student) round(county_row$typical_student_bed_rent, -1)
    else round(county_row$median_rent, -1)
  pct_gap <- round(((listed_val - fair_val) / max(fair_val, 1)) * 100, 1)
  negotiable_text <- if (!isTRUE(item$non_student_ok)) "Base student rate is usually fixed; negotiate parking pass, storage locker, or contract transfer options."
    else if (identical(item$property_category, "Full Single-Family Houses")) "Negotiate 3-7% rent reduction on a 12-month lease, pet deposit/rent, yard/snow duties, or move-in date."
    else "Negotiate application/admin fee waivers, reserved parking, utility bundle perks, or renewal rate caps."
  firm_text <- if (!isTRUE(item$non_student_ok)) "Student enrollment / housing approval rules and standardized term contracts."
    else "Fixed municipal utility pass-throughs, baseline property expenses, and early-termination rules."
  verdict <- if (!eligible) "Not Eligible for Non-Student" else if (pct_gap <= -5) "Below Target (Strong Value)" else if (pct_gap <= 8) "Fair Market Price" else "Above Target (Negotiate)"
  badge_color <- if (!eligible) "danger" else if (pct_gap <= -5) "success" else if (pct_gap <= 8) "primary" else "warning"
  list(listed_val = listed_val, fair_val = fair_val, pct_gap = pct_gap, verdict = verdict, badge_color = badge_color, eligible = eligible, negotiable_text = negotiable_text, firm_text = firm_text, fits_budget = listed_val <= budget)
}

idaho_campus_hubs <- tibble::tibble(
  GEOID = c("16065", "16057", "16001", "16027", "16005", "16083", "16055"),
  campus_hub = c("BYU-Idaho (Rexburg)", "Univ. of Idaho (Moscow)", "Boise State Univ. (Boise)", "College of Idaho / CWI (Nampa-Caldwell)", "Idaho State Univ. (Pocatello)", "College of Southern Idaho (Twin Falls)", "North Idaho College (Coeur d'Alene)"),
  campus_short = c("BYU-Idaho", "Univ. of Idaho", "Boise State", "CWI / Coll. of Idaho", "Idaho State", "Coll. Southern ID", "North Idaho Coll."),
  city = c("Rexburg", "Moscow", "Boise", "Nampa / Caldwell", "Pocatello", "Twin Falls", "Coeur d'Alene"),
  typical_student_bed_rent = c(465, 765, 925, 645, 535, 565, 780),
  typical_luxury_bed_rent = c(560, 925, 1125, 780, 680, 690, 950),
  housing_structure_note = c(
    "Rexburg student housing often uses semester per-bed contracts with bundled amenities/utilities, while non-student apartments and full single-family houses follow whole-unit leases, deposits, and school/work commutes.",
    "Moscow has many 12-month leases where per-bed student units and whole-unit apartments/houses carry higher monthly costs than Rexburg.",
    "Boise features higher metro rents across student, non-student, and single-family rentals, with VRT bus corridors and family school neighborhoods.",
    "Nampa & Caldwell offer lower rents than central Boise with I-84 access to CWI, Boise, and local schools.",
    "Pocatello offers competitive 4-year public value with PRT buses and lower whole-unit rent baselines.",
    "Twin Falls offers moderate Magic Valley apartment and house options with family-friendly neighborhood layouts.",
    "Coeur d'Alene has higher lakefront/seasonal demand; Post Falls along Citylink buses can lower costs."
  ),
  intl_office = c("BYU-Idaho International Services", "U of I International Programs Office", "Boise State International Student Services", "CWI / College of Idaho International Advising", "ISU International Programs Office", "CSI International Student Services", "NIC International Education"),
  transit_tips = c(
    "Walkable near BYU-I; verify winter heating, parking & Madison school routes.",
    "Free Moscow SMART buses serve UI & town; watch 12-month leases & winter heat.",
    "Free Valley Regional Transit (VRT) with Boise State ID; check metro commute & parking.",
    "Free parking & I-84/VRT links across Nampa, Caldwell & Boise.",
    "Free Pocatello Regional Transit (PRT) with ISU ID; check winter commute & snow rules.",
    "Campus & local Twin Falls routes; car helpful for errands and schools.",
    "Free Citylink bus connects Coeur d'Alene & Post Falls."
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
  z_val <- if (is.finite(x_sd) && x_sd > 0) (x_clean - mean(x_clean, na.rm = TRUE)) / x_sd else rep(0, length(x_clean))
  lag_x <- as.numeric(spdep::lag.listw(lw, x_clean, zero.policy = TRUE))
  lag_sd <- stats::sd(lag_x, na.rm = TRUE)
  lag_z <- if (is.finite(lag_sd) && lag_sd > 0) (lag_x - mean(lag_x, na.rm = TRUE)) / lag_sd else rep(0, length(lag_x))
  global_test <- spdep::moran.test(x_clean, listw = lw, zero.policy = TRUE)
  lisa_mat <- spdep::localmoran(x_clean, listw = lw, zero.policy = TRUE)
  lisa_i <- as.numeric(lisa_mat[, "Ii"])
  lisa_z <- as.numeric(lisa_mat[, "Z.Ii"])
  p_col <- grep("^Pr\\(", colnames(lisa_mat))
  lisa_p <- if (length(p_col) > 0) as.numeric(lisa_mat[, p_col[1]]) else 2 * stats::pnorm(abs(lisa_z), lower.tail = FALSE)
  list(z = z_val, lag_z = lag_z, lag_x = lag_x, lisa_i = lisa_i, lisa_z = lisa_z, lisa_p = lisa_p, lisa_cluster = classify_lisa(z_val, lag_z, lisa_p, alpha), moran_i = unname(global_test$estimate[["Moran I statistic"]]), expectation = unname(global_test$estimate[["Expectation"]]), p_value = global_test$p.value)
}

build_spatial_listw <- function(sf_subset, weight_mode = "queen", k_nn = 4L) {
  n_obs <- nrow(sf_subset)
  if (n_obs < 2L) return(NULL)
  coords_mat <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(sf_subset)))
  if (identical(weight_mode, "knn")) {
    k_use <- max(1L, min(as.integer(k_nn), n_obs - 1L))
    nb_obj <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = k_use))
    w_label <- sprintf("Nearest %d Neighbors", k_use)
  } else {
    nb_obj <- spdep::poly2nb(sf_subset, queen = TRUE, snap = 1e-4)
    no_nb <- which(spdep::card(nb_obj) == 0)
    if (length(no_nb) > 0) {
      k_use <- min(1L, n_obs - 1L)
      knn_nb <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = k_use))
      for (i in no_nb) nb_obj[[i]] <- knn_nb[[i]]
    }
    w_label <- "Bordering Counties (Queen)"
  }
  list(lw = spdep::nb2listw(nb_obj, style = "W", zero.policy = TRUE), label = w_label)
}

assign_spatial_blocks <- function(coords_mat, v = 5L, seed = 2026L) {
  n <- nrow(coords_mat)
  v_eff <- min(as.integer(v), n)
  if (v_eff < 2L) return(rep(1L, n))
  set.seed(seed)
  scaled_xy <- scale(coords_mat)
  scaled_xy[!is.finite(scaled_xy)] <- 0
  centers <- min(v_eff, nrow(unique(scaled_xy)))
  if (centers < 2L) return(((seq_len(n) - 1L) %% v_eff) + 1L)
  as.integer(stats::kmeans(scaled_xy, centers = centers, nstart = 25, iter.max = 50)$cluster)
}

predict_sar_oof <- function(sar_fit, test_baked, formula_obj) {
  X_te <- stats::model.matrix(formula_obj, data = test_baked)
  beta_vec <- stats::coef(sar_fit)[colnames(X_te)]
  rho_hat <- as.numeric(sar_fit$rho)
  if (!is.finite(rho_hat) || abs(rho_hat) >= 0.999) rho_hat <- 0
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
  b_wx <- b_all[colnames(WX_te)]
  b_wx[is.na(b_wx)] <- 0
  rho_hat <- as.numeric(sdm_fit$rho)
  if (!is.finite(rho_hat) || abs(rho_hat) >= 0.999) rho_hat <- 0
  as.numeric(X_te %*% b_all[colnames(X_te)] + WX_te %*% b_wx) / (1 - rho_hat)
}

predict_sem_oof <- function(sem_fit, test_baked, formula_obj) {
  X_te <- stats::model.matrix(formula_obj, data = test_baked)
  as.numeric(X_te %*% stats::coef(sem_fit)[colnames(X_te)])
}

run_milestone3_pipeline <- function(dat_sf, rec_base, rec_eng, lw_full, weight_mode = "queen", k_nn = 4L, v = 5L, seed = 2026L) {
  coords_mat <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(dat_sf)))
  folds <- assign_spatial_blocks(coords_mat, v = v, seed = seed)
  fold_ids <- sort(unique(folds))
  n <- nrow(dat_sf)
  model_df <- sf::st_drop_geometry(dat_sf)
  model_df$spatial_block <- folds
  splits_list <- purrr::map(fold_ids, function(b_id) rsample::make_splits(list(analysis = which(folds != b_id), assessment = which(folds == b_id)), data = model_df))
  spatial_rset <- rsample::manual_rset(splits = splits_list, ids = sprintf("Block_%d", fold_ids))
  rf_tune_spec <- parsnip::rand_forest(mtry = tune::tune(), min_n = tune::tune(), trees = 300) %>% parsnip::set_engine("ranger", seed = seed) %>% parsnip::set_mode("regression")
  wf_tune_set <- workflowsets::workflow_set(
    preproc = list(base = rec_base, eng_spatial = rec_eng),
    models = list(lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"), rf = rf_tune_spec),
    cross = TRUE
  ) %>%
    workflowsets::option_add(grid = tidyr::crossing(mtry = c(1L, 2L, 3L), min_n = c(2L, 5L, 8L)), id = "base_rf") %>%
    workflowsets::option_add(grid = tidyr::crossing(mtry = c(2L, 4L, 6L, 9L, 12L), min_n = c(2L, 5L, 8L)), id = "eng_spatial_rf")
  set.seed(seed)
  tuned_res <- wf_tune_set %>% workflowsets::workflow_map(fn = "tune_grid", resamples = spatial_rset, metrics = yardstick::metric_set(yardstick::rmse, yardstick::mae, yardstick::rsq), verbose = FALSE)
  tuning_leaderboard <- workflowsets::rank_results(tuned_res, rank_metric = "rmse", select_best = TRUE) %>%
    dplyr::filter(.metric %in% c("rmse", "rsq")) %>% dplyr::select(wflow_id, model, .config, .metric, mean, std_err) %>%
    tidyr::pivot_wider(names_from = .metric, values_from = c(mean, std_err)) %>% dplyr::arrange(mean_rmse)
  best_base_rf_params <- tune::select_best(workflowsets::extract_workflow_set_result(tuned_res, id = "base_rf"), metric = "rmse")
  best_eng_rf_params <- tune::select_best(workflowsets::extract_workflow_set_result(tuned_res, id = "eng_spatial_rf"), metric = "rmse")
  final_base_rf_wf <- tune::finalize_workflow(tune::extract_workflow(wf_tune_set, id = "base_rf"), best_base_rf_params)
  final_eng_rf_wf <- tune::finalize_workflow(tune::extract_workflow(wf_tune_set, id = "eng_spatial_rf"), best_eng_rf_params)
  final_base_lm_wf <- tune::extract_workflow(wf_tune_set, id = "base_lm")
  final_eng_lm_wf <- tune::extract_workflow(wf_tune_set, id = "eng_spatial_lm")
  model_names <- c("base_lm", "base_rf_tuned", "eng_spatial_lm", "eng_spatial_rf_tuned", "spatial_lag_sar", "spatial_durbin_sdm", "spatial_error_sem")
  oof_preds <- lapply(model_names, function(x) rep(NA_real_, n))
  names(oof_preds) <- model_names
  spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors
  for (fid in fold_ids) {
    test_idx <- which(folds == fid)
    train_idx <- which(folds != fid)
    if (length(train_idx) < 8L || length(test_idx) == 0L) next
    train_df <- model_df[train_idx, , drop = FALSE]
    test_df <- model_df[test_idx, , drop = FALSE]
    oof_preds[["base_lm"]][test_idx] <- stats::predict(parsnip::fit(final_base_lm_wf, data = train_df), new_data = test_df)$.pred
    oof_preds[["base_rf_tuned"]][test_idx] <- stats::predict(parsnip::fit(final_base_rf_wf, data = train_df), new_data = test_df)$.pred
    oof_preds[["eng_spatial_lm"]][test_idx] <- stats::predict(parsnip::fit(final_eng_lm_wf, data = train_df), new_data = test_df)$.pred
    oof_preds[["eng_spatial_rf_tuned"]][test_idx] <- stats::predict(parsnip::fit(final_eng_rf_wf, data = train_df), new_data = test_df)$.pred
    prepped_fold <- recipes::prep(rec_base, training = train_df)
    train_baked <- recipes::bake(prepped_fold, new_data = train_df)
    test_baked <- recipes::bake(prepped_fold, new_data = test_df)
    all_baked <- recipes::bake(prepped_fold, new_data = model_df)
    w_train_obj <- build_spatial_listw(dat_sf[train_idx, ], weight_mode = weight_mode, k_nn = k_nn)
    if (is.null(w_train_obj)) next
    lw_train <- w_train_obj$lw
    sar_fold <- tryCatch(spatialreg::lagsarlm(spatial_formula, data = train_baked, listw = lw_train, zero.policy = TRUE), error = function(e) NULL)
    if (!is.null(sar_fold)) oof_preds[["spatial_lag_sar"]][test_idx] <- predict_sar_oof(sar_fold, test_baked, spatial_formula)
    sdm_fold <- tryCatch(spatialreg::lagsarlm(spatial_formula, data = train_baked, listw = lw_train, Durbin = TRUE, zero.policy = TRUE), error = function(e) NULL)
    if (!is.null(sdm_fold)) oof_preds[["spatial_durbin_sdm"]][test_idx] <- predict_sdm_oof(sdm_fold, all_baked, lw_full, train_idx, test_idx, spatial_formula)
    sem_fold <- tryCatch(spatialreg::errorsarlm(spatial_formula, data = train_baked, listw = lw_train, zero.policy = TRUE), error = function(e) NULL)
    if (!is.null(sem_fold)) oof_preds[["spatial_error_sem"]][test_idx] <- predict_sem_oof(sem_fold, test_baked, spatial_formula)
  }
  y_true <- model_df$log_median_rent
  cv_summary <- purrr::imap_dfr(oof_preds, function(pred_vec, m_id) {
    valid <- is.finite(y_true) & is.finite(pred_vec)
    if (sum(valid) < 3L) return(tibble::tibble(model_id = m_id, cv_rmse_log = NA_real_, cv_rsq_log = NA_real_))
    tibble::tibble(model_id = m_id, cv_rmse_log = yardstick::rmse_vec(y_true[valid], pred_vec[valid]), cv_rsq_log = yardstick::rsq_vec(y_true[valid], pred_vec[valid]))
  })
  list(blocks = folds, n_blocks = length(fold_ids), summary = cv_summary, tuning_leaderboard = tuning_leaderboard, final_workflows = list(base_lm = final_base_lm_wf, base_rf_tuned = final_base_rf_wf, eng_spatial_lm = final_eng_lm_wf, eng_spatial_rf_tuned = final_eng_rf_wf), best_params = list(base_rf = best_base_rf_params, eng_spatial_rf = best_eng_rf_params))
}

build_leaflet_style <- function(df, map_metric, filter_mode = "All 44 Counties") {
  is_lisa <- map_metric == "lisa_cluster"
  is_div <- map_metric %in% c("resid_rent", "resid_log")
  metric_titles <- c(student_bed_rent = "Student Cost / Person ($/mo)", observed_rent = "Whole-Unit Rent ($/mo)", lisa_cluster = "Neighborhood Rent Pattern", college_enrolled_pct = "College Students (%)", foreign_born_pct = "Foreign-Born (%)", acs_rent_pct_income = "Income Spent on Rent (%)", owner_cost_mtg = "Monthly Mortgage ($)", predicted_rent = "Predicted Rent ($/mo)", resid_rent = "Rent Residual ($)")
  legend_title <- if (map_metric %in% names(metric_titles)) metric_titles[[map_metric]] else map_metric
  if (is_lisa) {
    clusters <- as.character(df$lisa_cluster)
    fill_cols <- unname(lisa_palette_map[clusters])
    fill_cols[is.na(fill_cols)] <- "#94a3b8"
    present <- intersect(names(lisa_palette_map), unique(clusters))
    if (length(present) == 0) present <- "Not Significant"
    legend_spec <- list(type = "categorical", colors = unname(lisa_palette_map[present]), labels = present, title = legend_title)
  } else if (is_div) {
    vals <- as.numeric(df$active_value)
    m_abs <- max(abs(vals[is.finite(vals)]), 1)
    domain <- c(-m_abs, m_abs)
    pal <- leaflet::colorNumeric("RdBu", domain = domain, reverse = TRUE, na.color = "#94a3b8")
    legend_spec <- list(type = "numeric", pal = pal, values = domain, title = legend_title)
    fill_cols <- pal(vals)
  } else {
    vals <- as.numeric(df$active_value)
    finite_vals <- vals[is.finite(vals)]
    domain <- if (length(finite_vals) > 0) { rng <- range(finite_vals); if (rng[1] == rng[2]) rng + c(-1, 1) else rng } else c(0, 1)
    pal <- leaflet::colorNumeric("YlGnBu", domain = domain, na.color = "#94a3b8")
    legend_spec <- list(type = "numeric", pal = pal, values = domain, title = legend_title)
    fill_cols <- pal(vals)
  }
  is_match <- if (filter_mode == "All 44 Counties") rep(TRUE, nrow(df)) else if (filter_mode == "College & University Counties (7)") df$is_campus_hub else if (filter_mode == "Budget-Friendly (< $650/student)") df$typical_student_bed_rent < 650 else as.character(df$lisa_cluster) == filter_mode
  matching_n <- sum(is_match, na.rm = TRUE)
  fill_opacity <- if (filter_mode == "All 44 Counties" || matching_n == 0) rep(0.88, nrow(df)) else ifelse(is_match, 0.95, 0.20)
  list(fill_cols = fill_cols, fill_opacity = fill_opacity, legend = legend_spec, matching_n = matching_n)
}

extract_impacts_table <- function(fit_obj, lw, model_label, R = 499) {
  imp_obj <- spatialreg::impacts(fit_obj, listw = lw, R = R)
  imp_sum <- summary(imp_obj, zstats = TRUE, short = TRUE)
  vars <- attr(imp_obj, "bnames")
  if (is.null(vars)) vars <- rownames(imp_sum$res$direct)
  tibble::tibble(Model = model_label, Predictor = vars, Direct = as.numeric(imp_sum$res$direct), Direct_p = as.numeric(imp_sum$pzmat[, "Direct"]), Indirect_Spillover = as.numeric(imp_sum$res$indirect), Indirect_p = as.numeric(imp_sum$pzmat[, "Indirect"]), Total = as.numeric(imp_sum$res$total), Total_p = as.numeric(imp_sum$pzmat[, "Total"]))
}

extract_lr_row <- function(unrestricted_fit, restricted_fit, comparison_label, null_hypothesis) {
  lr_obj <- spatialreg::LR.Sarlm(unrestricted_fit, restricted_fit)
  p_val <- as.numeric(lr_obj$p.value)
  decision <- dplyr::case_when(is.na(p_val) ~ "Unavailable", p_val < 0.05 ~ "SDM Preferred (p < 0.05)", TRUE ~ "Restricted Model Adequate")
  tibble::tibble(Comparison = comparison_label, Null_Hypothesis = null_hypothesis, LR_Stat = unname(as.numeric(lr_obj$statistic)), df = unname(as.numeric(lr_obj$parameter)), p_value = p_val, Result = decision)
}

build_idaho_student_rent_data <- function(year = 2024, alpha = 0.05, weight_mode = "queen", k_nn = 4L, cv_folds = 5L) {
  acs_vars <- c(median_rent = "B25064_001", median_income = "B19013_001", acs_rent_pct_inc = "B25071_001", owner_cost_mtg = "B25088_001", median_home_value = "B25077_001", total_pop = "B01003_001", bachelors_plus = "B15003_022", college_undergrad = "B14001_008", college_grad = "B14001_009", foreign_born = "B05002_013", non_citizen = "B05001_006", renter_occ = "B25003_003", tenure_total = "B25003_001")
  raw_sf <- tidycensus::get_acs(geography = "county", state = "ID", variables = acs_vars, year = year, survey = "acs5", output = "wide", geometry = TRUE, cb = TRUE)
  dat <- raw_sf %>% sf::st_transform(4326) %>% dplyr::left_join(idaho_campus_hubs, by = "GEOID") %>%
    dplyr::transmute(
      GEOID, county = trimws(gsub("\\s*County,?\\s*Idaho$", "", NAME)),
      campus_hub = dplyr::coalesce(campus_hub, "Regional Idaho County"), campus_short = dplyr::coalesce(campus_short, "Regional Area"),
      city = dplyr::coalesce(city, paste0(trimws(gsub("\\s*County,?\\s*Idaho$", "", NAME)), " Area")),
      is_campus_hub = !is.na(campus_hub) & campus_hub != "Regional Idaho County",
      median_rent = median_rentE, rent_moe = median_rentM,
      typical_student_bed_rent = dplyr::coalesce(typical_student_bed_rent, round(median_rentE * 0.56)),
      typical_luxury_bed_rent = dplyr::coalesce(typical_luxury_bed_rent, round(median_rentE * 0.72)),
      housing_structure_note = dplyr::coalesce(housing_structure_note, "Standard apartment or house lease; check deposit, utilities, and school/work commute."),
      intl_office = dplyr::coalesce(intl_office, "County Housing & Regional Resource Center"),
      transit_tips = dplyr::coalesce(transit_tips, "Check local road/transit routes, school commute & winter driving."),
      annual_rent_est = 12 * dplyr::coalesce(typical_student_bed_rent, round(median_rentE * 0.56)),
      median_income = median_incomeE,
      acs_rent_pct_income = dplyr::coalesce(acs_rent_pct_incE, dplyr::if_else(median_incomeE > 0, 100 * (12 * median_rentE) / median_incomeE, NA_real_)),
      owner_cost_mtg = dplyr::coalesce(owner_cost_mtgE, round(median_rentE * 1.45)),
      rent_burden_pct = dplyr::if_else(median_incomeE > 0, 100 * (12 * median_rentE) / median_incomeE, NA_real_),
      median_home_value = median_home_valueE, total_pop = total_popE,
      pct_bachelors = dplyr::if_else(total_popE > 0, 100 * bachelors_plusE / total_popE, NA_real_),
      college_enrolled_pct = dplyr::if_else(total_popE > 0, 100 * (college_undergradE + college_gradE) / total_popE, NA_real_),
      foreign_born_pct = dplyr::if_else(total_popE > 0, 100 * foreign_bornE / total_popE, NA_real_),
      non_citizen_pct = dplyr::if_else(total_popE > 0, 100 * non_citizenE / total_popE, NA_real_),
      renter_share_pct = dplyr::if_else(tenure_totalE > 0, 100 * renter_occE / tenure_totalE, NA_real_),
      log_median_rent = dplyr::if_else(!is.na(median_rentE) & median_rentE > 0, log(median_rentE), NA_real_),
      log_median_income = dplyr::if_else(!is.na(median_incomeE) & median_incomeE > 0, log(median_incomeE), NA_real_),
      log_home_value = dplyr::if_else(!is.na(median_home_valueE) & median_home_valueE > 0, log(median_home_valueE), NA_real_),
      log_owner_cost = dplyr::if_else(!is.na(owner_cost_mtg) & owner_cost_mtg > 0, log(owner_cost_mtg), NA_real_),
      log_pop = dplyr::if_else(!is.na(total_popE) & total_popE > 0, log(total_popE), NA_real_),
      value_to_income_ratio = median_home_valueE / median_incomeE,
      edu_income_interact = (pct_bachelors / 100) * log_median_income, geometry
    ) %>% tidyr::drop_na(median_rent, median_income, median_home_value, total_pop, pct_bachelors, college_enrolled_pct, foreign_born_pct, non_citizen_pct, renter_share_pct, log_median_rent, log_median_income, log_home_value, log_owner_cost, log_pop, value_to_income_ratio, edu_income_interact)

  w_full_obj <- build_spatial_listw(dat, weight_mode = weight_mode, k_nn = k_nn)
  lw_queen <- w_full_obj$lw
  weight_label <- w_full_obj$label
  dat <- dat %>% dplyr::mutate(wx_log_income = as.numeric(spdep::lag.listw(lw_queen, log_median_income, zero.policy = TRUE)), wx_log_home_value = as.numeric(spdep::lag.listw(lw_queen, log_home_value, zero.policy = TRUE)), wx_pct_bachelors = as.numeric(spdep::lag.listw(lw_queen, pct_bachelors, zero.policy = TRUE)))
  model_df <- sf::st_drop_geometry(dat)
  rec_base <- recipes::recipe(log_median_rent ~ log_median_income + log_home_value + pct_bachelors, data = model_df) %>% recipes::step_impute_median(recipes::all_numeric_predictors()) %>% recipes::step_zv(recipes::all_predictors()) %>% recipes::step_normalize(recipes::all_numeric_predictors())
  rec_eng <- recipes::recipe(log_median_rent ~ log_median_income + log_home_value + pct_bachelors + log_pop + value_to_income_ratio + edu_income_interact + college_enrolled_pct + foreign_born_pct + renter_share_pct + acs_rent_pct_income + log_owner_cost + wx_log_income + wx_log_home_value + wx_pct_bachelors, data = model_df) %>% recipes::step_impute_median(recipes::all_numeric_predictors()) %>% recipes::step_zv(recipes::all_predictors()) %>% recipes::step_normalize(recipes::all_numeric_predictors())
  m3_res <- run_milestone3_pipeline(dat, rec_base, rec_eng, lw_queen, weight_mode = weight_mode, k_nn = k_nn, v = cv_folds, seed = 2026L)
  dat$spatial_block <- m3_res$blocks
  cv_lookup <- m3_res$summary
  get_cv_pair <- function(m_id) { row <- dplyr::filter(cv_lookup, model_id == m_id); if (nrow(row) == 0) return(list(rmse = NA_real_, rsq = NA_real_)); list(rmse = row$cv_rmse_log[1], rsq = row$cv_rsq_log[1]) }
  obs_diag <- compute_spatial_diagnostics(dat$median_rent, lw_queen, alpha)
  model_outputs <- list(observed_eda = list(pred_rent = dat$median_rent, resid_log = rep(0, nrow(dat)), resid_rent = rep(0, nrow(dat)), spatial_diag = obs_diag, summary = tibble::tibble(Model = "Observed Idaho Rent", Spatial_Param = NA_real_, InSample_RMSE = NA_real_, SpatialCV_RMSE = NA_real_, SpatialCV_R2 = NA_real_, Moran_I = obs_diag$moran_i, Moran_p = obs_diag$p_value)))
  wf_labels <- c(base_lm = "Base Linear Model", base_rf_tuned = sprintf("Base RF (mtry=%d, min_n=%d)", m3_res$best_params$base_rf$mtry, m3_res$best_params$base_rf$min_n), eng_spatial_lm = "Student + Intl Linear (+WX)", eng_spatial_rf_tuned = sprintf("Student + Intl RF (mtry=%d, min_n=%d)", m3_res$best_params$eng_spatial_rf$mtry, m3_res$best_params$eng_spatial_rf$min_n))
  wf_outputs <- purrr::imap(m3_res$final_workflows, function(wf_obj, wf_key) {
    fitted_wf <- parsnip::fit(wf_obj, data = model_df)
    preds <- stats::predict(fitted_wf, new_data = model_df) %>% dplyr::pull(.pred)
    pred_rent <- exp(preds); resid_log <- model_df$log_median_rent - preds; resid_rent <- model_df$median_rent - pred_rent
    res_diag <- compute_spatial_diagnostics(resid_log, lw_queen, alpha); cv_m <- get_cv_pair(wf_key)
    list(pred_rent = pred_rent, resid_log = resid_log, resid_rent = resid_rent, spatial_diag = res_diag, summary = tibble::tibble(Model = wf_labels[[wf_key]], Spatial_Param = NA_real_, InSample_RMSE = yardstick::rmse_vec(model_df$log_median_rent, preds), SpatialCV_RMSE = cv_m$rmse, SpatialCV_R2 = cv_m$rsq, Moran_I = res_diag$moran_i, Moran_p = res_diag$p_value))
  })
  model_outputs <- c(model_outputs, wf_outputs)
  prepped_rec <- recipes::prep(rec_base, training = model_df); baked_df <- recipes::bake(prepped_rec, new_data = model_df)
  spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors
  ols_std_fit <- stats::lm(spatial_formula, data = baked_df)
  for (spec in list(
    list(id = "spatial_lag_sar", lbl = "SAR (rho)", fit = spatialreg::lagsarlm(spatial_formula, data = baked_df, listw = lw_queen, zero.policy = TRUE), param = "rho"),
    list(id = "spatial_durbin_sdm", lbl = "SDM (rho)", fit = spatialreg::lagsarlm(spatial_formula, data = baked_df, listw = lw_queen, Durbin = TRUE, zero.policy = TRUE), param = "rho"),
    list(id = "spatial_error_sem", lbl = "SEM (lambda)", fit = spatialreg::errorsarlm(spatial_formula, data = baked_df, listw = lw_queen, zero.policy = TRUE), param = "lambda")
  )) {
    preds <- as.numeric(stats::fitted(spec$fit)); res_log <- as.numeric(stats::residuals(spec$fit)); diag_i <- compute_spatial_diagnostics(res_log, lw_queen, alpha); cv_i <- get_cv_pair(spec$id)
    model_outputs[[spec$id]] <- list(pred_rent = exp(preds), resid_log = res_log, resid_rent = model_df$median_rent - exp(preds), spatial_diag = diag_i, summary = tibble::tibble(Model = spec$lbl, Spatial_Param = unname(spec$fit[[spec$param]]), InSample_RMSE = yardstick::rmse_vec(model_df$log_median_rent, preds), SpatialCV_RMSE = cv_i$rmse, SpatialCV_R2 = cv_i$rsq, Moran_I = diag_i$moran_i, Moran_p = diag_i$p_value))
  }
  sar_fit <- spatialreg::lagsarlm(spatial_formula, data = baked_df, listw = lw_queen, zero.policy = TRUE)
  sdm_fit <- spatialreg::lagsarlm(spatial_formula, data = baked_df, listw = lw_queen, Durbin = TRUE, zero.policy = TRUE)
  sem_fit <- spatialreg::errorsarlm(spatial_formula, data = baked_df, listw = lw_queen, zero.policy = TRUE)
  lr_nesting_table <- dplyr::bind_rows(extract_lr_row(sdm_fit, sar_fit, "SDM vs. SAR", "theta = 0"), extract_lr_row(sdm_fit, sem_fit, "SDM vs. SEM", "theta + rho*beta = 0"), extract_lr_row(sdm_fit, ols_std_fit, "SDM vs. OLS", "rho = 0 and theta = 0"))
  set.seed(2026)
  impacts_tables <- list(spatial_durbin_sdm = extract_impacts_table(sdm_fit, lw_queen, "Spatial Durbin (SDM)", R = 499), spatial_lag_sar = extract_impacts_table(sar_fit, lw_queen, "Spatial Lag (SAR)", R = 499))
  campus_summary_table <- dat %>% sf::st_drop_geometry() %>% dplyr::filter(is_campus_hub) %>% dplyr::arrange(typical_student_bed_rent) %>% dplyr::transmute(County = county, University = campus_short, `Student / Mo` = sprintf("$%s", format(round(typical_student_bed_rent), big.mark = ",")), `Luxury / Mo` = sprintf("$%s", format(round(typical_luxury_bed_rent), big.mark = ",")), `Whole-Unit ACS` = sprintf("$%s", format(round(median_rent), big.mark = ",")), `Students %` = sprintf("%.1f%%", college_enrolled_pct))
  all_counties_table <- dat %>% sf::st_drop_geometry() %>% dplyr::arrange(typical_student_bed_rent) %>% dplyr::transmute(County = county, Hub = campus_short, `Student / Mo` = sprintf("$%s", format(round(typical_student_bed_rent), big.mark = ",")), `Whole-Unit` = sprintf("$%s", format(round(median_rent), big.mark = ",")), `Income` = sprintf("$%s", format(round(median_income), big.mark = ",")), `Rent % Inc` = sprintf("%.1f%%", acs_rent_pct_income), `Pattern` = obs_diag$lisa_cluster)
  meta <- list(acs_year = year, weight_label = weight_label, median_rent_idaho = stats::median(dat$median_rent, na.rm = TRUE), madison_student_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16065")$typical_student_bed_rent[1], latah_student_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16057")$typical_student_bed_rent[1], ada_student_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16001")$typical_student_bed_rent[1], bannock_student_rent = dplyr::filter(sf::st_drop_geometry(dat), GEOID == "16005")$typical_student_bed_rent[1])
  list(spatial = dat, obs_diag = obs_diag, model_outputs = model_outputs, moran_table = purrr::map_dfr(model_outputs, "summary"), lr_nesting_table = lr_nesting_table, impacts_tables = impacts_tables, campus_summary_table = campus_summary_table, all_counties_table = all_counties_table, meta = meta)
}

premium_theme <- bslib::bs_theme(version = 5, bg = "#f1f5f9", fg = "#0f172a", primary = "#2563eb", base_font = bslib::font_google("Inter"), heading_font = bslib::font_google("Plus Jakarta Sans"), "border-radius" = "0.95rem", "card-border-radius" = "1.05rem")

ui <- bslib::page_fluid(
  theme = premium_theme,
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1, shrink-to-fit=no"),
    shiny::tags$link(rel = "stylesheet", href = "styles.css"),
    shiny::tags$script(shiny::HTML("$(document).on('shown.bs.tab', 'a[data-bs-toggle=\"tab\"], button[data-bs-toggle=\"tab\"]', function () { window.dispatchEvent(new Event('resize')); });"))
  ),
  shiny::div(
    class = "container-fluid py-3 px-3 px-md-4",
    shiny::uiOutput("animated_hero_ui"),
    shiny::uiOutput("kpi_strip"),
    shiny::fluidRow(
      class = "g-3 align-items-stretch",
      shiny::column(
        width = 12, lg = 3,
        bslib::card(
          class = "glass-card h-100",
          bslib::card_header(class = "fw-bold", shiny::icon("filter", class = "me-2 text-primary"), "1. Profile, Category & County"),
          bslib::card_body(
            shiny::selectInput("renter_profile", "Who Are You?", choices = c("Student (BYU-I / College)", "Non-Student Adult / Roommates", "Family with Kids (School Commute)", "Full House / Multi-Gen"), selected = "Student (BYU-I / College)"),
            shiny::selectInput("property_category", "Home / Apartment Category", choices = c("All Options", "Student Apartments", "Non-Student Apartments", "Full Single-Family Houses"), selected = "All Options"),
            shiny::selectInput("filter_mode", "Filter Counties by Category", choices = c("All 44 Counties", "College & University Counties (7)", "Budget-Friendly (< $650/student)", "High-High", "Low-Low"), selected = "All 44 Counties"),
            shiny::selectInput("campus_select", "Choose an Idaho County", choices = c("Madison - BYU-Idaho ($465/student)" = "16065", "Latah - Univ. of Idaho ($765/student)" = "16057", "Ada - Boise State ($925/student)" = "16001"), selected = "16065"),
            shiny::sliderInput("monthly_budget", "Your Monthly Target ($)", min = 300, max = 2600, value = 750, step = 25, pre = "$"),
            shiny::selectInput("map_metric", "What to Color on the Map", choices = c("Student Cost per Person ($/mo)" = "student_bed_rent", "Whole-Unit Rent ($/mo)" = "observed_rent", "Neighborhood Rent Pattern" = "lisa_cluster", "College Students (%)" = "college_enrolled_pct", "Foreign-Born (%)" = "foreign_born_pct", "Income Spent on Rent (%)" = "acs_rent_pct_income", "Monthly Mortgage ($)" = "owner_cost_mtg"), selected = "student_bed_rent"),
            shiny::checkboxInput("show_county_labels", "Show County Names on Map", value = FALSE),
            shiny::tags$details(
              class = "mt-2 small text-muted",
              tags$summary(style = "cursor: pointer; font-weight: 600;", "Refresh & Spatial Model Options"),
              shiny::div(
                class = "pt-2",
                shiny::selectInput("acs_year", "ACS Data Vintage", choices = c("2020-2024" = 2024, "2019-2023" = 2023, "2018-2022" = 2022), selected = 2024),
                shiny::selectInput("weight_mode", "Spatial Weights", choices = c("Bordering (Queen)" = "queen", "Nearest Neighbors" = "knn"), selected = "queen"),
                shiny::conditionalPanel(condition = "input.weight_mode == 'knn'", shiny::sliderInput("k_nn", "k Neighbors", min = 3, max = 6, value = 4, step = 1)),
                shiny::selectInput("model_id", "Model Layer", choices = c("Student + Intl RF" = "eng_spatial_rf_tuned", "Spatial Durbin (SDM)" = "spatial_durbin_sdm", "Spatial Lag (SAR)" = "spatial_lag_sar", "Observed Rent" = "observed_eda"), selected = "eng_spatial_rf_tuned"),
                shiny::actionButton("run_btn", "Refresh Data", icon = shiny::icon("rotate"), class = "btn-sm btn-primary w-100 mt-1")
              )
            )
          )
        )
      ),
      shiny::column(
        width = 12, lg = 6,
        bslib::navset_card_pill(
          id = "main_tabs",
          wrapper = function(...) bslib::card(class = "glass-card h-100", ...),
          bslib::nav_panel(title = "Apartment & House Finder", icon = shiny::icon("building"), shiny::div(class = "p-2", shiny::uiOutput("finder_cards_ui"))),
          bslib::nav_panel(title = "Idaho Map", icon = shiny::icon("map"), shiny::div(class = "p-1", leaflet::leafletOutput("rent_map", height = "520px"), shiny::div(class = "pt-2 px-2 small text-muted d-flex justify-content-between align-items-center", shiny::span("Click any county on the map to update floor plans, deposits, schools & negotiation tips."), shiny::actionButton("reset_idaho_zoom", "Reset Map View", icon = shiny::icon("compress"), class = "btn btn-sm btn-outline-primary")))),
          bslib::nav_panel(title = "Campus & 44 Counties", icon = shiny::icon("table"), shiny::div(class = "p-2", shiny::h6(class = "fw-bold mb-1", "Campus Hub Comparison"), shiny::div(class = "table-responsive-wrap mb-3", shiny::tableOutput("campus_hubs_table")), shiny::h6(class = "fw-bold mb-1", "All 44 Idaho Counties"), shiny::div(class = "table-responsive-wrap", style = "max-height: 300px; overflow-y: auto;", shiny::tableOutput("all_counties_table")))),
          bslib::nav_panel(title = "Spatial & Spillovers", icon = shiny::icon("chart-line"), shiny::div(class = "p-2", shiny::plotOutput("moran_scatter", height = "240px"), shiny::div(class = "table-responsive-wrap mt-2", shiny::tableOutput("diagnostics_table")), shiny::div(class = "table-responsive-wrap mt-2", shiny::tableOutput("lr_nesting_table"))))
        )
      ),
      shiny::column(
        width = 12, lg = 3,
        shiny::div(
          class = "ai-panel h-100 d-flex flex-column justify-content-between",
          shiny::div(
            shiny::div(class = "d-flex justify-content-between align-items-center mb-2", shiny::span(class = "ai-badge", shiny::icon("wand-magic-sparkles"), "SMART IDAHO AI"), shiny::span(class = "small text-info fw-semibold", "Fair Price & Negotiation")),
            shiny::uiOutput("advisor_summary_ui"),
            shiny::div(class = "mt-2", shiny::downloadButton("download_csv", "Download 44-County CSV", class = "btn btn-sm btn-outline-info w-100 fw-semibold"))
          ),
          shiny::div(
            class = "mt-3",
            shiny::div(class = "small fw-bold text-uppercase text-info mb-1", "Ask About Rent, Deposits & Schools"),
            shiny::div(class = "d-flex gap-1", shiny::textInput("ai_question", label = NULL, placeholder = "e.g. deposit, non-student, kids school...", width = "100%"), shiny::actionButton("ask_ai_btn", label = NULL, icon = shiny::icon("paper-plane"), class = "btn-info text-white")),
            shiny::uiOutput("ai_chat_reply")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  slide_counter <- shiny::reactiveVal(1L)
  slide_tick <- shiny::reactiveTimer(4500)
  shiny::observeEvent(list(input$campus_select, input$property_category, input$renter_profile), { slide_counter(1L) })
  shiny::observeEvent(slide_tick(), { slide_counter(slide_counter() + 1L) })

  output$animated_hero_ui <- shiny::renderUI({
    deck <- if (identical(input$property_category, "All Options")) hero_slides_catalog else {
      sub_df <- dplyr::filter(hero_slides_catalog, category_key == input$property_category)
      if (nrow(sub_df) > 0) sub_df else hero_slides_catalog
    }
    pos <- ((slide_counter() - 1L) %% nrow(deck)) + 1L
    row_s <- deck[pos, ]
    shiny::div(
      class = "hero-banner hero-glide-anim d-flex flex-wrap justify-content-between align-items-center gap-3",
      style = sprintf("background-image: linear-gradient(112deg, rgba(9,13,22,0.88) 0%%, rgba(23,37,84,0.78) 55%%, rgba(3,105,161,0.72) 100%%), url('%s'), %s; background-size: cover, cover, cover; background-position: center;", row_s$photo_url, row_s$fallback_grad),
      shiny::div(shiny::span(class = "hero-pill", shiny::icon("house-chimney"), row_s$badge), shiny::h1(class = "hero-title", row_s$title), shiny::p(class = "hero-sub", row_s$subtitle)),
      shiny::div(class = "hero-slide-counter", sprintf("Photo %d / %d - %s", pos, nrow(deck), input$renter_profile))
    )
  })

  bundle <- shiny::eventReactive(list(input$run_btn, input$weight_mode, input$k_nn), {
    k_val <- if (is.null(input$k_nn)) 4L else as.integer(input$k_nn)
    build_idaho_student_rent_data(year = as.integer(input$acs_year), alpha = 0.05, weight_mode = input$weight_mode, k_nn = k_val, cv_folds = 5L)
  }, ignoreNULL = FALSE)

  mapped_sf <- shiny::reactive({
    b <- bundle()
    m_id <- if (input$model_id %in% names(b$model_outputs)) input$model_id else "observed_eda"
    m_out <- b$model_outputs[[m_id]]; sp_diag <- m_out$spatial_diag
    df <- b$spatial %>% dplyr::mutate(predicted_rent = m_out$pred_rent, resid_rent = m_out$resid_rent, resid_log = m_out$resid_log, z_resid = sp_diag$z, lag_z_resid = sp_diag$lag_z, lisa_cluster = classify_lisa(sp_diag$z, sp_diag$lag_z, sp_diag$lisa_p, 0.05))
    val <- switch(input$map_metric, student_bed_rent = df$typical_student_bed_rent, observed_rent = df$median_rent, lisa_cluster = df$lisa_cluster, college_enrolled_pct = df$college_enrolled_pct, foreign_born_pct = df$foreign_born_pct, acs_rent_pct_income = df$acs_rent_pct_income, owner_cost_mtg = df$owner_cost_mtg, df$typical_student_bed_rent)
    df %>% dplyr::mutate(active_value = val)
  })

  shiny::observeEvent(list(bundle(), input$filter_mode), {
    df <- sf::st_drop_geometry(mapped_sf())
    filtered_df <- if (input$filter_mode == "College & University Counties (7)") dplyr::filter(df, is_campus_hub) else if (input$filter_mode == "Budget-Friendly (< $650/student)") dplyr::filter(df, typical_student_bed_rent < 650) else if (input$filter_mode %in% c("High-High", "Low-Low")) dplyr::filter(df, as.character(lisa_cluster) == input$filter_mode) else df
    if (nrow(filtered_df) == 0) filtered_df <- df
    filtered_df <- filtered_df %>% dplyr::arrange(dplyr::desc(is_campus_hub), county)
    choices_vec <- stats::setNames(filtered_df$GEOID, ifelse(filtered_df$is_campus_hub, sprintf("%s - %s ($%s/student)", filtered_df$county, filtered_df$campus_short, format(round(filtered_df$typical_student_bed_rent), big.mark = ",")), sprintf("%s County ($%s/student)", filtered_df$county, format(round(filtered_df$typical_student_bed_rent), big.mark = ","))))
    cur_sel <- shiny::isolate(input$campus_select)
    if (!cur_sel %in% filtered_df$GEOID) cur_sel <- filtered_df$GEOID[1]
    shiny::updateSelectInput(session, "campus_select", choices = choices_vec, selected = cur_sel)
  })

  shiny::observeEvent(input$rent_map_shape_click, {
    click <- input$rent_map_shape_click
    if (!is.null(click$id) && nzchar(click$id)) {
      df <- sf::st_drop_geometry(mapped_sf())
      if (click$id %in% df$GEOID) shiny::updateSelectInput(session, "campus_select", selected = click$id)
    }
  })

  shiny::observeEvent(input$reset_idaho_zoom, {
    bb <- sf::st_bbox(mapped_sf())
    leaflet::leafletProxy("rent_map") %>% leaflet::fitBounds(lng1 = unname(bb["xmin"]), lat1 = unname(bb["ymin"]), lng2 = unname(bb["xmax"]), lat2 = unname(bb["ymax"]))
  })

  output$kpi_strip <- shiny::renderUI({
    m <- bundle()$meta
    shiny::fluidRow(
      class = "g-3 mb-3",
      shiny::column(width = 6, md = 3, shiny::div(class = "kpi-card h-100", shiny::div(class = "kpi-label", "BYU-Idaho (Rexburg)"), shiny::div(class = "kpi-value text-success", sprintf("~$%s/mo", format(round(m$madison_student_rent), big.mark = ","))), shiny::div(class = "kpi-foot", "Semester student pricing & bundles"))),
      shiny::column(width = 6, md = 3, shiny::div(class = "kpi-card h-100", shiny::div(class = "kpi-label", "Univ. of Idaho (Moscow)"), shiny::div(class = "kpi-value text-warning", sprintf("~$%s/mo", format(round(m$latah_student_rent), big.mark = ","))), shiny::div(class = "kpi-foot", "12-mo leases & higher per-bed cost"))),
      shiny::column(width = 6, md = 3, shiny::div(class = "kpi-card h-100", shiny::div(class = "kpi-label", "Boise State (Boise)"), shiny::div(class = "kpi-value text-danger", sprintf("~$%s/mo", format(round(m$ada_student_rent), big.mark = ","))), shiny::div(class = "kpi-foot", "Metro demand & commute tradeoffs"))),
      shiny::column(width = 6, md = 3, shiny::div(class = "kpi-card h-100", shiny::div(class = "kpi-label", "Idaho State (Pocatello)"), shiny::div(class = "kpi-value text-primary", sprintf("~$%s/mo", format(round(m$bannock_student_rent), big.mark = ","))), shiny::div(class = "kpi-foot", "4-yr public value & transit")))
    )
  })

  output$finder_cards_ui <- shiny::renderUI({
    df <- sf::st_drop_geometry(mapped_sf())
    cur <- dplyr::filter(df, GEOID == input$campus_select)
    if (nrow(cur) == 0) cur <- df[1, ]
    r <- cur[1, ]
    items <- get_county_listings(df, r$GEOID)
    if (!identical(input$property_category, "All Options")) {
      sub_items <- dplyr::filter(items, property_category == input$property_category)
      if (nrow(sub_items) > 0) items <- sub_items
    }
    cards <- purrr::map(seq_len(nrow(items)), function(i) {
      it <- items[i, ]; sc <- score_deserved_price(it, r, input$renter_profile, input$monthly_budget)
      card_cls <- if (identical(it$property_category, "Full Single-Family Houses")) "apt-rec-card full-house" else if (identical(it$property_category, "Student Apartments")) "apt-rec-card on-campus" else "apt-rec-card off-campus"
      shiny::div(
        class = card_cls, style = sprintf("animation-delay: %.2fs;", (i - 1) * 0.08),
        shiny::div(
          class = "d-flex flex-wrap justify-content-between align-items-start gap-2 mb-2",
          shiny::div(
            shiny::span(class = "badge bg-dark me-1", it$property_category),
            shiny::span(class = "badge bg-light text-dark border me-1", it$housing_mode),
            shiny::span(class = if (isTRUE(it$non_student_ok)) "badge bg-success-subtle text-success border" else "badge bg-secondary-subtle text-secondary border", if (isTRUE(it$non_student_ok)) "Non-Student Open" else "Student-Restricted"),
            shiny::h6(class = "fw-bold mt-1 mb-0", it$listing_name),
            shiny::div(class = "small text-muted", sprintf("%s - %s - %s sq ft", it$neighborhood, it$floor_plan, format(it$sqft, big.mark = ",")))
          ),
          shiny::div(class = "text-end", shiny::div(class = "fs-5 fw-bold text-primary", sprintf("$%s/mo", format(round(sc$listed_val), big.mark = ","))), shiny::span(class = sprintf("badge bg-%s", sc$badge_color), sc$verdict))
        ),
        shiny::div(
          class = "p-2 rounded bg-light border small mb-2",
          shiny::strong("Deserved Target: "), sprintf("~$%s/mo (%+.1f%% vs. target)", format(sc$fair_val, big.mark = ","), sc$pct_gap),
          shiny::span(" - "), shiny::strong("Deposit: "), sprintf("~$%s (%s)", format(it$deposit_est, big.mark = ","), it$deposit_rules),
          shiny::div(class = "mt-1", shiny::strong("Commute & Schools: "), it$commute_schools),
          shiny::div(class = "mt-1", shiny::strong("Lease & Utilities: "), sprintf("%s - %s", it$lease_term, it$utilities_info))
        ),
        shiny::div(class = "small text-primary mb-1", shiny::strong("Negotiable: "), sc$negotiable_text),
        shiny::div(class = "small text-secondary mb-1", shiny::strong("Usually Firm: "), sc$firm_text),
        shiny::div(class = "small text-success", shiny::strong("Pros: "), it$pros, shiny::span(" | ", class = "text-muted"), shiny::strong(class = "text-danger", "Cons: "), shiny::span(class = "text-danger", it$cons))
      )
    })
    shiny::tagList(shiny::div(class = "p-3 mb-3 rounded-3 border bg-light county-pop-anim", shiny::div(class = "fw-bold text-primary", sprintf("%s County (%s) - %s", r$county, r$city, input$renter_profile)), shiny::div(class = "small text-dark mt-1", r$housing_structure_note)), cards)
  })

  output$advisor_summary_ui <- shiny::renderUI({
    df <- sf::st_drop_geometry(mapped_sf()); cur <- dplyr::filter(df, GEOID == input$campus_select)
    if (nrow(cur) == 0) cur <- df[1, ]; r <- cur[1, ]; items <- get_county_listings(df, r$GEOID)
    sc <- score_deserved_price(items[1, ], r, input$renter_profile, input$monthly_budget); diff_budget <- input$monthly_budget - sc$listed_val
    shiny::div(
      class = "ai-bubble county-pop-anim",
      shiny::div(class = "fw-bold text-white", sprintf("%s County - %s", r$county, r$campus_short)),
      shiny::div(class = "small text-info mb-2", input$renter_profile),
      shiny::div(class = "d-flex justify-content-between mb-1", shiny::span("Estimated Rate:"), shiny::strong(class = "text-white", sprintf("$%s/mo", format(round(sc$listed_val), big.mark = ",")))),
      shiny::div(class = "d-flex justify-content-between mb-1", shiny::span("Deserved Target:"), shiny::strong(class = "text-info", sprintf("~$%s/mo", format(sc$fair_val, big.mark = ",")))),
      shiny::div(class = "d-flex justify-content-between mb-1", shiny::span("Budget Room:"), shiny::strong(class = if (diff_budget >= 0) "text-success" else "text-danger", sprintf("%s$%s/mo", ifelse(diff_budget >= 0, "+", "-"), format(abs(round(diff_budget)), big.mark = ",")))),
      shiny::hr(class = "border-secondary my-2"),
      shiny::div(class = "small", shiny::strong(class = "text-info", "Negotiation Play: "), sc$negotiable_text)
    )
  })

  output$download_csv <- shiny::downloadHandler(
    filename = function() sprintf("idaho-housing-%s.csv", input$acs_year),
    content = function(file) {
      export_df <- sf::st_drop_geometry(mapped_sf()) %>% dplyr::select(GEOID, county, campus_hub, city, typical_student_bed_rent, typical_luxury_bed_rent, median_rent, median_income, acs_rent_pct_income, college_enrolled_pct, foreign_born_pct, lisa_cluster, predicted_rent) %>% dplyr::arrange(typical_student_bed_rent)
      utils::write.csv(export_df, file, row.names = FALSE)
    }
  )

  last_ai_reply <- shiny::reactiveVal("Ask about deposits, student vs. non-student eligibility, full house sq ft, school commutes, or what to negotiate!")
  shiny::observeEvent(input$ask_ai_btn, {
    shiny::req(nzchar(trimws(input$ai_question)))
    df <- sf::st_drop_geometry(mapped_sf()); r <- dplyr::filter(df, GEOID == input$campus_select)[1, ]; items <- get_county_listings(df, r$GEOID); sc <- score_deserved_price(items[1, ], r, input$renter_profile, input$monthly_budget)
    last_ai_reply(sprintf("%s County (%s): Target ~$%s/mo vs. ~$%s/mo. Deposit: %s Commute/schools: %s Negotiate: %s", r$county, input$renter_profile, format(sc$fair_val, big.mark = ","), format(sc$listed_val, big.mark = ","), items[1, ]$deposit_rules, items[1, ]$commute_schools, sc$negotiable_text))
  })
  output$ai_chat_reply <- shiny::renderUI({ shiny::div(class = "ai-bubble border-info mt-2", shiny::div(last_ai_reply())) })

  output$rent_map <- leaflet::renderLeaflet({
    df <- mapped_sf(); st <- build_leaflet_style(df, input$map_metric, input$filter_mode); bb <- sf::st_bbox(df)
    pop <- sprintf("<strong>%s County, ID</strong><br/>Student/mo: ~$%s | Whole-unit: $%s/mo<br/>Students: %.1f%% | Foreign-born: %.1f%%<br/>Pattern: %s", df$county, format(round(df$typical_student_bed_rent), big.mark = ","), format(round(df$median_rent), big.mark = ","), df$college_enrolled_pct, df$foreign_born_pct, df$lisa_cluster)
    m <- leaflet::leaflet(df, options = leaflet::leafletOptions(minZoom = 6, maxZoom = 10, zoomSnap = 0.25)) %>%
      leaflet::fitBounds(lng1 = unname(bb["xmin"]), lat1 = unname(bb["ymin"]), lng2 = unname(bb["xmax"]), lat2 = unname(bb["ymax"])) %>%
      leaflet::addPolygons(layerId = ~GEOID, fillColor = st$fill_cols, fillOpacity = st$fill_opacity, color = ifelse(df$is_campus_hub, "#0f172a", "#475569"), weight = ifelse(df$is_campus_hub, 2.5, 1.1), popup = pop, label = ~sprintf("%s County (~$%s/student)", county, format(round(typical_student_bed_rent), big.mark = ",")), highlightOptions = leaflet::highlightOptions(weight = 3.5, color = "#2563eb", bringToFront = TRUE))
    if (isTRUE(input$show_county_labels)) {
      pts <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(df)))
      m <- m %>% leaflet::addLabelOnlyMarkers(lng = pts[, 1], lat = pts[, 2], label = df$county, labelOptions = leaflet::labelOptions(noHide = TRUE, direction = "center", textOnly = TRUE, className = "idaho-county-label"))
    }
    if (st$legend$type == "categorical") m %>% leaflet::addLegend(position = "bottomright", colors = st$legend$colors, labels = st$legend$labels, title = st$legend$title) else m %>% leaflet::addLegend(position = "bottomright", pal = st$legend$pal, values = st$legend$values, title = st$legend$title)
  })

  output$moran_scatter <- shiny::renderPlot({
    df <- sf::st_drop_geometry(mapped_sf()); m_id <- if (input$model_id %in% names(bundle()$model_outputs)) input$model_id else "observed_eda"; m_info <- bundle()$model_outputs[[m_id]]$spatial_diag
    plot(df$z_resid, df$lag_z_resid, xlab = "Std. Rent / Residual", ylab = "Neighbor Spatial Lag", pch = ifelse(df$is_campus_hub, 17, 19), col = unname(lisa_palette_map[as.character(df$lisa_cluster)]), main = sprintf("Moran's I = %.3f (p = %.4f)", m_info$moran_i, m_info$p_value))
    abline(h = 0, v = 0, lty = 3, col = "#94a3b8")
    if (stats::sd(df$z_resid, na.rm = TRUE) > 0) abline(stats::lm(lag_z_resid ~ z_resid, data = df), lwd = 2, col = "#0f172a")
  }, res = 84)

  output$campus_hubs_table <- shiny::renderTable({ bundle()$campus_summary_table }, striped = TRUE, hover = TRUE)
  output$all_counties_table <- shiny::renderTable({ bundle()$all_counties_table }, striped = TRUE, hover = TRUE)
  output$diagnostics_table <- shiny::renderTable({ bundle()$moran_table }, digits = 4, striped = TRUE, hover = TRUE)
  output$lr_nesting_table <- shiny::renderTable({ bundle()$lr_nesting_table }, digits = 4, striped = TRUE, hover = TRUE)
}

shiny::shinyApp(ui = ui, server = server)
