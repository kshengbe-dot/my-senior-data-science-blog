
format_official_site <- function(place_name, website_url) {
  if (!is.null(website_url) && !is.na(website_url) && nzchar(trimws(website_url))) {
    htmltools::tags$a(
      href = trimws(website_url),
      target = "_blank",
      rel = "noopener noreferrer",
      "Official Website ↗"
    )
  } else {
    htmltools::tags$span(
      style = "color: #64748b; font-weight: 600;",
      paste0("No official website listed for ", place_name)
    )
  }
}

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
if (file.exists("R/live_listings_helper.R")) source("R/live_listings_helper.R")

lisa_palette_map <- c(
  "High-High" = "#e11d48", "Low-Low" = "#2563eb", "High-Low" = "#f59e0b",
  "Low-High" = "#06b6d4", "Not Significant" = "#cbd5e1", "Missing" = "#94a3b8"
)

housing_options_bank <- tibble::tribble(
  ~GEOID, ~title, ~area_label, ~housing_track, ~household_fit, ~town_vibe, ~neighbor_vibe, ~monthly_est, ~deposit_est, ~sqft, ~photo_url, ~search_url, ~location_note, ~summary_plain, ~details_plain, ~schools_commute, ~negotiate_plain,
  "16065", "BYU-I Approved Shared Apartments", "South Rexburg (Near BYU-I Campus)", "Approved Student Housing", "Single Student", "Walkable Campus/Town", "Social/Roommates", 485, 150, 1320L,
  "https://images.unsplash.com/photo-1522708323590-d24dbb6b0267?auto=format&fit=crop&w=1000&q=80",
  "https://www.apartments.com/rexburg-id/",
  "South Rexburg · ~0.3–0.6 mi from BYU-Idaho",
  "Built for single college students who want semester contracts, furnished rooms, and bundled utilities near campus.",
  "Deposit is typically around $150 refundable under student housing rules; utilities and Wi-Fi are usually bundled.",
  "3–8 min walk or bike to BYU-I; ~6 min drive to Madison Jr/Sr High.",
  "Ask about parking pass discounts, storage lockers, or contract transfer options.",

  "16065", "University Village / Married & Family Student Housing", "Rexburg Campus & Family Zone", "On-Campus", "Married Student", "Quiet Family/Suburban", "Family-Friendly", 690, 200, 980L,
  "https://images.unsplash.com/photo-1560448204-e02f11c3d0e2?auto=format&fit=crop&w=1000&q=80",
  "https://www.zillow.com/rexburg-id/",
  "Rexburg · Campus-adjacent married & student family zone",
  "Designed for married students or student couples who want campus proximity with a quieter home rhythm.",
  "Student/campus account rules apply; low upfront deposit and predictable monthly billing make budgeting simpler.",
  "Steps to campus resources and ~5–7 min drive to local elementary and secondary schools.",
  "Confirm track/semester billing dates and ask about waitlist timing or parking rules.",

  "16065", "Rexburg Non-Student & Expecting-Family Apartments", "West / North Rexburg", "Non-Student Apartment", "Non-Student Adult", "Budget/Value", "Quiet/Study", 1325, 950, 1160L,
  "https://images.unsplash.com/photo-1502672260266-1c1ef2d93688?auto=format&fit=crop&w=1000&q=80",
  "https://www.apartments.com/rexburg-id/",
  "West & North Rexburg · Open-market apartments",
  "Open to non-students, working adults, and couples—including expecting parents—who need a standard 12-month lease without student-only restrictions.",
  "Expect roughly $950 deposit (~0.75–1x rent) and tenant-paid electric/gas depending on the building.",
  "8–12 min drive across town; ~5–8 min drive to Madison School District schools and clinics.",
  "Ask to waive application/admin fees, lock a renewal cap, or align move-in with your lease start.",

  "16065", "Madison Full Single-Family House (Kids & Expecting Ready)", "Rexburg / Sugar City Neighborhoods", "Normal Residential House", "Family with Kids", "Quiet Family/Suburban", "Family-Friendly", 1950, 1650, 1780L,
  "https://images.unsplash.com/photo-1568605114967-8130f3a36994?auto=format&fit=crop&w=1000&q=80",
  "https://www.zillow.com/homes/Rexburg,-ID_rb/",
  "Rexburg & Sugar City · Single-family residential neighborhoods",
  "A full house with extra rooms, privacy, and space for kids, a nursery, or visiting family—great for families with kids or expecting a baby.",
  "Plan on ~$1,650 deposit (often ~1 month's rent) plus separate utilities and seasonal yard/snow care.",
  "8–15 min drive to work/campus and direct neighborhood school routes in Madison County.",
  "Negotiate 3–7% off a 12-month lease, flexible move-in timing, or clear yard/snow responsibilities.",

  "16065", "Rexburg Expecting / New-Baby Starter Duplex", "East / Central Rexburg", "Off-Campus Student", "Expecting / New Baby", "Quiet Family/Suburban", "Quiet/Study", 1420, 1100, 1240L,
  "https://images.unsplash.com/photo-1600585154340-be6161a56a0c?auto=format&fit=crop&w=1000&q=80",
  "https://www.realtor.com/realestateandhomes-search/Rexburg_ID",
  "Central & East Rexburg · Residential duplex streets",
  "Helpful middle ground for expecting parents or student couples wanting a quiet extra room and fewer shared walls than big complexes.",
  "Typically ~$1,100 deposit; check winter heating bills and noise insulation before signing.",
  "5–10 min drive to campus, grocery stores, medical care, and local schools.",
  "Ask about a quiet-zone unit, lease length flexibility, or move-in allowance.",

  "16057", "U of I Campus-Edge Student Apartments", "Moscow Downtown / Campus Edge", "Off-Campus Student", "Single Student", "Walkable Campus/Town", "Social/Roommates", 765, 650, 1280L,
  "https://images.unsplash.com/photo-1522708323590-d24dbb6b0267?auto=format&fit=crop&w=1000&q=80",
  "https://www.apartments.com/moscow-id/",
  "Moscow · Walkable to Univ. of Idaho & Main St.",
  "Suited for students who want walkability to U of I and downtown Moscow with modern shared layouts.",
  "Per-bed rates often run around $765/mo with ~$650 deposit; verify whether electric/water are split.",
  "2–8 min walk/bike to UI or free SMART bus; ~5 min to Moscow schools.",
  "Ask about parking specials, private bath pricing, or lease move-in promos.",

  "16057", "Palouse Non-Student & Family Apartments", "East / South Moscow", "Non-Student Apartment", "Non-Student Adult", "Commuter/Transit", "Quiet/Study", 1180, 900, 840L,
  "https://images.unsplash.com/photo-1502672260266-1c1ef2d93688?auto=format&fit=crop&w=1000&q=80",
  "https://www.zillow.com/moscow-id/",
  "East & South Moscow · SMART bus & residential blocks",
  "Practical 12-month apartment option for non-students, couples, or small households using local transit.",
  "Deposit is usually ~$900; budget carefully for winter heating in the Palouse.",
  "5–10 min drive or free SMART bus; convenient access to Moscow elementary/middle schools.",
  "Negotiate reserved parking, fee waivers, or lease start dates.",

  "16057", "Moscow Full Single-Family House", "South Hill / Moscow Residential", "Normal Residential House", "Family with Kids", "Quiet Family/Suburban", "Family-Friendly", 1890, 1600, 1620L,
  "https://images.unsplash.com/photo-1568605114967-8130f3a36994?auto=format&fit=crop&w=1000&q=80",
  "https://www.realtor.com/realestateandhomes-search/Moscow_ID",
  "South Hill, Moscow · Tree-lined residential streets",
  "Full single-family house with yard space for kids, married households, or expecting families wanting room to grow.",
  "Expect ~$1,600 deposit (~1 month's rent) and tenant responsibility for utilities and snow/lawn upkeep.",
  "6–12 min drive to UI, local employers, and Moscow School District schools.",
  "Negotiate 12-month rent, pet rules, or who handles snow removal and yard work.",

  "16001", "Boise State Corridor Student Housing", "Broadway / Boise Metro", "Off-Campus Student", "Single Student", "Commuter/Transit", "Social/Roommates", 925, 750, 1240L,
  "https://images.unsplash.com/photo-1522708323590-d24dbb6b0267?auto=format&fit=crop&w=1000&q=80",
  "https://www.apartments.com/boise-id/",
  "Boise · Near Boise State & Valley Regional Transit",
  "Fits students looking for active city access, transit links, and shared apartment living near Boise State.",
  "Per-person rates average higher (~$925/mo) with ~$750 deposit; check parking and utility add-ons.",
  "Walk, bike, or ride VRT transit to Boise State and downtown Boise.",
  "Ask about parking/garage bundling, move-in specials, or utility caps.",

  "16001", "Treasure Valley Single-Family House", "Boise / Meridian / Eagle", "Normal Residential House", "Family with Kids", "Quiet Family/Suburban", "Family-Friendly", 2250, 2100, 1850L,
  "https://images.unsplash.com/photo-1568605114967-8130f3a36994?auto=format&fit=crop&w=1000&q=80",
  "https://www.zillow.com/boise-id/",
  "Ada County (Boise / Meridian / Eagle) · Metro neighborhoods",
  "Spacious full single-family house for families with kids, expecting parents, or multi-person non-student households.",
  "Higher deposits (~$2,100) and utilities/commute costs reflect larger metro home values.",
  "12–25 min commute across Treasure Valley with access to Boise and West Ada school routes.",
  "Negotiate lease length, move-in date, pet terms, or modest rent adjustments on longer leases."
)

get_options_for_county <- function(df, selected_geoid) {
  sub <- dplyr::filter(housing_options_bank, GEOID == selected_geoid)
  if (nrow(sub) > 0) return(sub)
  cur <- dplyr::filter(df, GEOID == selected_geoid)
  if (nrow(cur) == 0) cur <- df[1, ]
  r <- cur[1, ]
  base_r <- round(r$median_rent)
  stud_r <- round(r$typical_student_bed_rent)
  house_r <- round(max(base_r * 1.32, 1350), -1)
  tibble::tibble(
    GEOID = rep(r$GEOID, 3),
    title = c(sprintf("%s Student & Roommate Option", r$county), sprintf("%s Non-Student Apartment Option", r$county), sprintf("%s Full Single-Family House", r$county)),
    area_label = rep(sprintf("%s · %s County, ID", r$city, r$county), 3),
    housing_track = c("Off-Campus Student", "Non-Student Apartment", "Normal Residential House"),
    household_fit = c("Single Student", "Non-Student Adult", "Family with Kids"),
    town_vibe = c("Budget/Value", "Commuter/Transit", "Quiet Family/Suburban"),
    neighbor_vibe = c("Quiet/Study", "Quiet/Study", "Family-Friendly"),
    monthly_est = c(stud_r, base_r, house_r),
    deposit_est = c(round(stud_r), round(base_r * 0.85), house_r),
    sqft = c(1050L, 880L, 1680L),
    photo_url = c(
      "https://images.unsplash.com/photo-1522708323590-d24dbb6b0267?auto=format&fit=crop&w=1000&q=80",
      "https://images.unsplash.com/photo-1502672260266-1c1ef2d93688?auto=format&fit=crop&w=1000&q=80",
      "https://images.unsplash.com/photo-1568605114967-8130f3a36994?auto=format&fit=crop&w=1000&q=80"
    ),
    search_url = rep(sprintf("https://www.zillow.com/homes/%s,-ID_rb/", gsub(" ", "-", r$county)), 3),
    location_note = rep(sprintf("%s · ACS County Median Rent ~$%s/mo", r$city, format(base_r, big.mark = ",")), 3),
    summary_plain = c(
      sprintf("Lower per-person monthly cost (~$%s/mo) compared to renting a whole unit alone in %s County.", format(stud_r, big.mark = ","), r$county),
      sprintf("Standard non-student apartment benchmark (~$%s/mo) in %s County with typical 12-month terms.", format(base_r, big.mark = ","), r$county),
      sprintf("Full single-family house (~$%s/mo) in %s County for families, couples, or households needing extra space.", format(house_r, big.mark = ","), r$county)
    ),
    details_plain = c(
      "Verify deposit refund rules, utility inclusion, and student/roommate lease terms.",
      "Plan for roughly 0.75–1x monthly rent deposit and separate electric/gas/water bills.",
      "Plan for ~1 month's rent deposit plus utilities and yard or snow upkeep."
    ),
    schools_commute = rep(paste0(r$transit_tips, " Check local school attendance boundaries."), 3),
    negotiate_plain = c(
      "Ask about parking passes, storage, or lease-transfer flexibility.",
      "Ask about application/admin fee waivers, parking, or renewal terms.",
      "Negotiate 3–7% rent adjustment on longer leases, move-in dates, or upkeep duties."
    )
  )
}

score_option_match <- function(opt, budget, household, track, town_vibe, neighbor_vibe, county_row) {
  pts <- 50
  if (identical(opt$household_fit, household)) pts <- pts + 15
  if (identical(opt$housing_track, track) || identical(track, "Any Best Match")) pts <- pts + 15
  if (identical(opt$town_vibe, town_vibe) || identical(town_vibe, "Any Vibe")) pts <- pts + 10
  if (identical(opt$neighbor_vibe, neighbor_vibe) || identical(neighbor_vibe, "Any Vibe")) pts <- pts + 10
  diff_b <- budget - opt$monthly_est
  if (diff_b >= 0) pts <- pts + 10 else pts <- pts - min(25, round(abs(diff_b) / 40))
  pts <- max(35L, min(99L, as.integer(round(pts))))
  list(score = pts, diff_budget = diff_b)
}

idaho_campus_hubs <- tibble::tibble(
  GEOID = c("16065", "16057", "16001", "16027", "16005", "16083", "16055"),
  campus_hub = c("BYU-Idaho (Rexburg)", "Univ. of Idaho (Moscow)", "Boise State Univ. (Boise)", "College of Idaho / CWI (Nampa-Caldwell)", "Idaho State Univ. (Pocatello)", "College of Southern Idaho (Twin Falls)", "North Idaho College (Coeur d'Alene)"),
  campus_short = c("BYU-Idaho", "Univ. of Idaho", "Boise State", "CWI / Coll. of Idaho", "Idaho State", "Coll. Southern ID", "North Idaho Coll."),
  city = c("Rexburg", "Moscow", "Boise", "Nampa / Caldwell", "Pocatello", "Twin Falls", "Coeur d'Alene"),
  typical_student_bed_rent = c(465, 765, 925, 645, 535, 565, 780),
  typical_luxury_bed_rent = c(560, 925, 1125, 780, 680, 690, 950),
  housing_structure_note = c(
    "Rexburg mixes semester student contracts, married student units, non-student apartments, and full single-family houses.",
    "Moscow leans toward 12-month leases with higher per-bed and whole-home costs than Rexburg.",
    "Boise has higher metro rents across apartments and houses, with VRT bus corridors.",
    "Nampa & Caldwell offer lower rents than central Boise with I-84 access.",
    "Pocatello offers lower whole-unit rent baselines and PRT bus service.",
    "Twin Falls offers moderate Magic Valley apartment and house options.",
    "Coeur d'Alene has higher seasonal demand; nearby Post Falls can lower costs."
  ),
  transit_tips = c(
    "Walkable near BYU-I; check winter heating, parking & Madison schools.",
    "Free Moscow SMART buses; check winter heat & 12-month lease terms.",
    "Free VRT bus with Boise State ID; check metro commute & parking.",
    "Free parking & I-84/VRT links across Nampa, Caldwell & Boise.",
    "Free PRT bus with ISU ID; check winter commute & snow rules.",
    "Local Twin Falls routes; car helpful for errands & schools.",
    "Free Citylink bus links Coeur d'Alene & Post Falls."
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
  lisa_z <- as.numeric(lisa_mat[, "Z.Ii"])
  p_col <- grep("^Pr\\(", colnames(lisa_mat))
  lisa_p <- if (length(p_col) > 0) as.numeric(lisa_mat[, p_col[1]]) else 2 * stats::pnorm(abs(lisa_z), lower.tail = FALSE)
  list(z = z_val, lag_z = lag_z, lisa_p = lisa_p, lisa_cluster = classify_lisa(z_val, lag_z, lisa_p, alpha), moran_i = unname(global_test$estimate[["Moran I statistic"]]), p_value = global_test$p.value)
}

build_spatial_listw <- function(sf_subset, weight_mode = "queen", k_nn = 4L) {
  n_obs <- nrow(sf_subset)
  if (n_obs < 2L) return(NULL)
  coords_mat <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(sf_subset)))
  if (identical(weight_mode, "knn")) {
    k_use <- max(1L, min(as.integer(k_nn), n_obs - 1L))
    nb_obj <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = k_use))
  } else {
    nb_obj <- spdep::poly2nb(sf_subset, queen = TRUE, snap = 1e-4)
    no_nb <- which(spdep::card(nb_obj) == 0)
    if (length(no_nb) > 0) {
      knn_nb <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = min(1L, n_obs - 1L)))
      for (i in no_nb) nb_obj[[i]] <- knn_nb[[i]]
    }
  }
  list(lw = spdep::nb2listw(nb_obj, style = "W", zero.policy = TRUE))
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
  splits_list <- purrr::map(fold_ids, function(b_id) rsample::make_splits(list(analysis = which(folds != b_id), assessment = which(folds == b_id)), data = model_df))
  spatial_rset <- rsample::manual_rset(splits = splits_list, ids = sprintf("Block_%d", fold_ids))
  rf_tune_spec <- parsnip::rand_forest(mtry = tune::tune(), min_n = tune::tune(), trees = 250) %>% parsnip::set_engine("ranger", seed = seed) %>% parsnip::set_mode("regression")
  wf_tune_set <- workflowsets::workflow_set(
    preproc = list(base = rec_base, eng_spatial = rec_eng),
    models = list(lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"), rf = rf_tune_spec),
    cross = TRUE
  ) %>%
    workflowsets::option_add(grid = tidyr::crossing(mtry = c(1L, 2L, 3L), min_n = c(2L, 5L, 8L)), id = "base_rf") %>%
    workflowsets::option_add(grid = tidyr::crossing(mtry = c(2L, 4L, 6L, 9L, 12L), min_n = c(2L, 5L, 8L)), id = "eng_spatial_rf")
  set.seed(seed)
  tuned_res <- wf_tune_set %>% workflowsets::workflow_map(fn = "tune_grid", resamples = spatial_rset, metrics = yardstick::metric_set(yardstick::rmse, yardstick::mae, yardstick::rsq), verbose = FALSE)
  best_base_rf <- tune::select_best(workflowsets::extract_workflow_set_result(tuned_res, id = "base_rf"), metric = "rmse")
  best_eng_rf <- tune::select_best(workflowsets::extract_workflow_set_result(tuned_res, id = "eng_spatial_rf"), metric = "rmse")
  final_base_rf_wf <- tune::finalize_workflow(tune::extract_workflow(wf_tune_set, id = "base_rf"), best_base_rf)
  final_eng_rf_wf <- tune::finalize_workflow(tune::extract_workflow(wf_tune_set, id = "eng_spatial_rf"), best_eng_rf)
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
  list(summary = cv_summary, final_workflows = list(base_lm = final_base_lm_wf, base_rf_tuned = final_base_rf_wf, eng_spatial_lm = final_eng_lm_wf, eng_spatial_rf_tuned = final_eng_rf_wf))
}

build_idaho_student_rent_data <- function(year = 2024, alpha = 0.05, weight_mode = "queen", k_nn = 4L, cv_folds = 5L) {
  acs_vars <- c(median_rent = "B25064_001", median_income = "B19013_001", acs_rent_pct_inc = "B25071_001", median_home_value = "B25077_001", total_pop = "B01003_001", bachelors_plus = "B15003_022", college_undergrad = "B14001_008", college_grad = "B14001_009", foreign_born = "B05002_013", renter_occ = "B25003_003", tenure_total = "B25003_001")
  raw_sf <- tidycensus::get_acs(geography = "county", state = "ID", variables = acs_vars, year = year, survey = "acs5", output = "wide", geometry = TRUE, cb = TRUE)
  dat <- raw_sf %>% sf::st_transform(4326) %>% dplyr::left_join(idaho_campus_hubs, by = "GEOID") %>%
    dplyr::transmute(
      GEOID, county = trimws(gsub("\\s*County,?\\s*Idaho$", "", NAME)),
      campus_hub = dplyr::coalesce(campus_hub, "Regional Idaho County"),
      campus_short = dplyr::coalesce(campus_short, "Regional Area"),
      city = dplyr::coalesce(city, trimws(gsub("\\s*County,?\\s*Idaho$", "", NAME))),
      is_campus_hub = !is.na(campus_hub) & campus_hub != "Regional Idaho County",
      median_rent = median_rentE,
      typical_student_bed_rent = dplyr::coalesce(typical_student_bed_rent, round(median_rentE * 0.56)),
      housing_structure_note = dplyr::coalesce(housing_structure_note, "Standard apartment or house lease; check deposit, utilities, and commute."),
      transit_tips = dplyr::coalesce(transit_tips, "Check local transit, road & school routes."),
      median_income = median_incomeE,
      acs_rent_pct_income = dplyr::coalesce(acs_rent_pct_incE, dplyr::if_else(median_incomeE > 0, 100 * (12 * median_rentE) / median_incomeE, NA_real_)),
      median_home_value = median_home_valueE,
      total_pop = total_popE,
      pct_bachelors = dplyr::if_else(total_popE > 0, 100 * bachelors_plusE / total_popE, NA_real_),
      college_enrolled_pct = dplyr::if_else(total_popE > 0, 100 * (college_undergradE + college_gradE) / total_popE, NA_real_),
      foreign_born_pct = dplyr::if_else(total_popE > 0, 100 * foreign_bornE / total_popE, NA_real_),
      renter_share_pct = dplyr::if_else(tenure_totalE > 0, 100 * renter_occE / tenure_totalE, NA_real_),
      log_median_rent = dplyr::if_else(!is.na(median_rentE) & median_rentE > 0, log(median_rentE), NA_real_),
      log_median_income = dplyr::if_else(!is.na(median_incomeE) & median_incomeE > 0, log(median_incomeE), NA_real_),
      log_home_value = dplyr::if_else(!is.na(median_home_valueE) & median_home_valueE > 0, log(median_home_valueE), NA_real_),
      log_pop = dplyr::if_else(!is.na(total_popE) & total_popE > 0, log(total_popE), NA_real_),
      value_to_income_ratio = median_home_valueE / median_incomeE,
      edu_income_interact = (pct_bachelors / 100) * log_median_income,
      geometry
    ) %>% tidyr::drop_na(median_rent, median_income, median_home_value, total_pop, pct_bachelors, college_enrolled_pct, foreign_born_pct, renter_share_pct, log_median_rent, log_median_income, log_home_value, log_pop, value_to_income_ratio, edu_income_interact)

  lw <- build_spatial_listw(dat, weight_mode = weight_mode, k_nn = k_nn)$lw
  dat <- dat %>% dplyr::mutate(
    wx_log_income = as.numeric(spdep::lag.listw(lw, log_median_income, zero.policy = TRUE)),
    wx_log_home_value = as.numeric(spdep::lag.listw(lw, log_home_value, zero.policy = TRUE)),
    wx_pct_bachelors = as.numeric(spdep::lag.listw(lw, pct_bachelors, zero.policy = TRUE))
  )
  model_df <- sf::st_drop_geometry(dat)
  rec_base <- recipes::recipe(log_median_rent ~ log_median_income + log_home_value + pct_bachelors, data = model_df) %>%
    recipes::step_impute_median(recipes::all_numeric_predictors()) %>%
    recipes::step_zv(recipes::all_predictors()) %>%
    recipes::step_normalize(recipes::all_numeric_predictors())
  rec_eng <- recipes::recipe(log_median_rent ~ log_median_income + log_home_value + pct_bachelors + log_pop + value_to_income_ratio + edu_income_interact + college_enrolled_pct + foreign_born_pct + renter_share_pct + acs_rent_pct_income + wx_log_income + wx_log_home_value + wx_pct_bachelors, data = model_df) %>%
    recipes::step_impute_median(recipes::all_numeric_predictors()) %>%
    recipes::step_zv(recipes::all_predictors()) %>%
    recipes::step_normalize(recipes::all_numeric_predictors())
  m3_res <- run_milestone3_pipeline(dat, rec_base, rec_eng, lw, weight_mode = weight_mode, k_nn = k_nn, v = cv_folds, seed = 2026L)
  obs_diag <- compute_spatial_diagnostics(dat$median_rent, lw, alpha)
  model_outputs <- list(observed_eda = list(pred_rent = dat$median_rent, resid_log = rep(0, nrow(dat)), spatial_diag = obs_diag))
  for (wf_key in names(m3_res$final_workflows)) {
    fitted_wf <- parsnip::fit(m3_res$final_workflows[[wf_key]], data = model_df)
    preds <- stats::predict(fitted_wf, new_data = model_df) %>% dplyr::pull(.pred)
    model_outputs[[wf_key]] <- list(pred_rent = exp(preds), resid_log = model_df$log_median_rent - preds, spatial_diag = compute_spatial_diagnostics(model_df$log_median_rent - preds, lw, alpha))
  }
  prepped_rec <- recipes::prep(rec_base, training = model_df)
  baked_df <- recipes::bake(prepped_rec, new_data = model_df)
  sp_form <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors
  for (spec in list(
    list(id = "spatial_lag_sar", fit = spatialreg::lagsarlm(sp_form, data = baked_df, listw = lw, zero.policy = TRUE)),
    list(id = "spatial_durbin_sdm", fit = spatialreg::lagsarlm(sp_form, data = baked_df, listw = lw, Durbin = TRUE, zero.policy = TRUE)),
    list(id = "spatial_error_sem", fit = spatialreg::errorsarlm(sp_form, data = baked_df, listw = lw, zero.policy = TRUE))
  )) {
    preds <- as.numeric(stats::fitted(spec$fit))
    res_log <- as.numeric(stats::residuals(spec$fit))
    model_outputs[[spec$id]] <- list(pred_rent = exp(preds), resid_log = res_log, spatial_diag = compute_spatial_diagnostics(res_log, lw, alpha))
  }
  list(spatial = dat, model_outputs = model_outputs)
}

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(
    version = 5, bg = "#f8fafc", fg = "#0f172a", primary = "#2563eb",
    base_font = bslib::font_google("Inter"), heading_font = bslib::font_google("Plus Jakarta Sans")
  ),
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    shiny::tags$link(rel = "stylesheet", href = "styles.css")
  ),
  shiny::div(class = "app-shell", shiny::uiOutput("app_screen_ui"))
)

server <- function(input, output, session) {
  screen_stage <- shiny::reactiveVal("loading")
  user_name <- shiny::reactiveVal("Guest")
  terms_ok <- shiny::reactiveVal(FALSE)
  auth_tab <- shiny::reactiveVal("signin")

  q_step <- shiny::reactiveVal(1L)
  sel_geoid <- shiny::reactiveVal("16065")
  sel_household <- shiny::reactiveVal("Single Student")
  sel_track <- shiny::reactiveVal("Any Best Match")
  sel_town_vibe <- shiny::reactiveVal("Any Vibe")
  sel_neighbor_vibe <- shiny::reactiveVal("Any Vibe")
  sel_budget <- shiny::reactiveVal(800)
  sel_info <- shiny::reactiveVal("overview")
  card_idx <- shiny::reactiveVal(1L)
  show_map_panel <- shiny::reactiveVal(FALSE)
  live_cache <- shiny::reactiveValues()

  boot_timer <- shiny::reactiveTimer(1300)
  shiny::observeEvent(boot_timer(), {
    if (identical(screen_stage(), "loading")) screen_stage("welcome")
  })

  bundle <- shiny::reactive({
    build_idaho_student_rent_data(year = 2024, alpha = 0.05, weight_mode = "queen", k_nn = 4L, cv_folds = 5L)
  })

  greet_line <- shiny::reactive({
    hr <- as.integer(format(Sys.time(), "%H"))
    part <- if (!is.na(hr) && hr < 12) "Good morning" else if (!is.na(hr) && hr < 18) "Good afternoon" else "Good evening"
    sprintf("%s, %s!", part, user_name())
  })

  output$app_screen_ui <- shiny::renderUI({
    st <- screen_stage()

    if (identical(st, "loading")) {
      return(shiny::div(
        class = "center-stage",
        shiny::div(
          class = "app-card text-center",
          shiny::div(class = "app-logo-mark mx-auto mb-3", shiny::icon("house-chimney")),
          shiny::h4(class = "fw-bold mb-1", "Idaho Smart Housing Match"),
          shiny::p(class = "text-muted small mb-3", "Crunching Census benchmarks, neighborhood patterns & housing options in plain English..."),
          shiny::div(class = "loading-bar-track mx-auto mb-2", shiny::div(class = "loading-bar-fill")),
          shiny::div(class = "small text-primary fw-semibold", "Setting up your guided match...")
        )
      ))
    }

    if (identical(st, "welcome")) {
      is_signin <- identical(auth_tab(), "signin")
      return(shiny::div(
        class = "center-stage",
        shiny::div(
          class = "app-card",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-3",
            shiny::span(class = "pill-tag", shiny::icon("wand-magic-sparkles"), "Smart Housing Matcher"),
            shiny::actionButton("skip_guest_btn", "Continue as Guest", class = "btn btn-sm btn-link text-decoration-none fw-semibold")
          ),
          shiny::h3(class = "fw-bold mb-1", "Welcome! Let's place you in a great fit."),
          shiny::p(class = "text-muted small mb-3", "Sign in, create an account, or continue as a guest—everything is explained in plain English."),
          shiny::div(
            class = "btn-group w-100 mb-3",
            shiny::actionButton("tab_signin_btn", "Sign In", class = if (is_signin) "btn btn-primary btn-sm" else "btn btn-outline-primary btn-sm"),
            shiny::actionButton("tab_signup_btn", "Create Account", class = if (!is_signin) "btn btn-primary btn-sm" else "btn btn-outline-primary btn-sm")
          ),
          if (!is_signin) shiny::textInput("auth_name", "Your First Name", placeholder = "e.g. Shengbe", width = "100%"),
          shiny::textInput("auth_email", "Email Address", placeholder = "you@example.com", width = "100%"),
          shiny::passwordInput("auth_pass", "Password", placeholder = "Enter password", width = "100%"),
          shiny::div(
            class = "p-2 rounded bg-light border small mb-2",
            shiny::checkboxInput("agree_terms", "I agree to the Terms & Conditions and Privacy Notice.", value = terms_ok()),
            shiny::actionLink("open_terms_link", "Read Terms & Conditions in plain English", class = "small fw-semibold")
          ),
          shiny::uiOutput("auth_feedback"),
          shiny::div(
            class = "d-grid gap-2 mt-3",
            shiny::actionButton("submit_auth_btn", if (is_signin) "Sign In & Answer Questions" else "Create Account & Start", class = "btn btn-primary fw-semibold")
          )
        )
      ))
    }

    if (identical(st, "questions")) {
      step <- q_step()
      q_body <- if (step == 1L) {
        shiny::div(
          shiny::div(class = "step-pill mb-2", "Step 1 of 4 · Household & Situation"),
          shiny::h4(class = "fw-bold mb-1", "Who is renting and what fits your household?"),
          shiny::p(class = "text-muted small mb-3", "Tap one option below:"),
          shiny::div(
            class = "d-grid gap-2",
            shiny::actionButton("hh_single_stud", "Single Student", class = if (sel_household() == "Single Student") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("hh_married_stud", "Married Student Couple", class = if (sel_household() == "Married Student") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("hh_nonstud", "Non-Student Adult / Working Renter", class = if (sel_household() == "Non-Student Adult") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("hh_kids", "Family with Kids", class = if (sel_household() == "Family with Kids") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("hh_expecting", "Expecting a Baby / New Household", class = if (sel_household() == "Expecting / New Baby") "btn btn-primary text-start" else "btn btn-outline-secondary text-start")
          )
        )
      } else if (step == 2L) {
        shiny::div(
          shiny::div(class = "step-pill mb-2", "Step 2 of 4 · Housing Type"),
          shiny::h4(class = "fw-bold mb-1", "What kind of place are you looking for?"),
          shiny::p(class = "text-muted small mb-3", "Choose a housing style or keep Any Best Match so AI ranks the top fit:"),
          shiny::div(
            class = "d-grid gap-2",
            shiny::actionButton("tr_any", "Any Best Match (AI Ranked)", class = if (sel_track() == "Any Best Match") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("tr_approved", "Approved Student Housing", class = if (sel_track() == "Approved Student Housing") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("tr_oncampus", "On-Campus Housing", class = if (sel_track() == "On-Campus") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("tr_offcampus", "Off-Campus Student Apartment", class = if (sel_track() == "Off-Campus Student") "btn btn-primary text-start" else "btn btn-outline-secondary text-start"),
            shiny::actionButton("tr_nonstud", "Non-Student Apartment", class = if (sel_track() == "Non-Student Apartment") "btn btn-primary text-start" else "btn-outline-secondary text-start"),
            shiny::actionButton("tr_house", "Normal Single-Family House", class = if (sel_track() == "Normal Residential House") "btn btn-primary text-start" else "btn-outline-secondary text-start")
          )
        )
      } else if (step == 3L) {
        shiny::div(
          shiny::div(class = "step-pill mb-2", "Step 3 of 4 · Area, Town & Neighbor Vibe"),
          shiny::h4(class = "fw-bold mb-1", "Where in Idaho and what vibe do you want?"),
          shiny::div(
            class = "row g-2 mb-3",
            shiny::column(6, shiny::actionButton("hub_16065", "Rexburg (Madison)", class = if (sel_geoid() == "16065") "btn btn-primary w-100 btn-sm" else "btn btn-outline-secondary w-100 btn-sm")),
            shiny::column(6, shiny::actionButton("hub_16057", "Moscow (Latah)", class = if (sel_geoid() == "16057") "btn btn-primary w-100 btn-sm" else "btn btn-outline-secondary w-100 btn-sm")),
            shiny::column(6, shiny::actionButton("hub_16001", "Boise (Ada)", class = if (sel_geoid() == "16001") "btn btn-primary w-100 btn-sm" else "btn btn-outline-secondary w-100 btn-sm")),
            shiny::column(6, shiny::actionButton("hub_16005", "Pocatello (Bannock)", class = if (sel_geoid() == "16005") "btn btn-primary w-100 btn-sm" else "btn btn-outline-secondary w-100 btn-sm"))
          ),
          shiny::selectInput("q_county_all", "Or choose any Idaho county:", choices = c("Madison" = "16065", "Latah" = "16057", "Ada" = "16001", "Bannock" = "16005", "Canyon" = "16027", "Twin Falls" = "16083", "Kootenai" = "16055"), selected = sel_geoid(), width = "100%"),
          shiny::div(class = "small fw-semibold mb-1", "Town Vibe:"),
          shiny::div(
            class = "d-flex flex-wrap gap-1 mb-2",
            shiny::actionButton("tv_walk", "Walkable Campus/Town", class = if (sel_town_vibe() == "Walkable Campus/Town") "btn btn-primary btn-sm" else "btn btn-outline-primary btn-sm"),
            shiny::actionButton("tv_quiet", "Quiet Family/Suburban", class = if (sel_town_vibe() == "Quiet Family/Suburban") "btn btn-primary btn-sm" else "btn-outline-primary btn-sm"),
            shiny::actionButton("tv_val", "Budget/Value", class = if (sel_town_vibe() == "Budget/Value") "btn btn-primary btn-sm" else "btn-outline-primary btn-sm"),
            shiny::actionButton("tv_any", "Any Vibe", class = if (sel_town_vibe() == "Any Vibe") "btn btn-primary btn-sm" else "btn-outline-primary btn-sm")
          ),
          shiny::div(class = "small fw-semibold mb-1", "Neighbor Vibe:"),
          shiny::div(
            class = "d-flex flex-wrap gap-1",
            shiny::actionButton("nv_fam", "Family-Friendly", class = if (sel_neighbor_vibe() == "Family-Friendly") "btn btn-primary btn-sm" else "btn btn-outline-primary btn-sm"),
            shiny::actionButton("nv_quiet", "Quiet/Study", class = if (sel_neighbor_vibe() == "Quiet/Study") "btn btn-primary btn-sm" else "btn-outline-primary btn-sm"),
            shiny::actionButton("nv_soc", "Social/Roommates", class = if (sel_neighbor_vibe() == "Social/Roommates") "btn btn-primary btn-sm" else "btn-outline-primary btn-sm"),
            shiny::actionButton("nv_any", "Any Vibe", class = if (sel_neighbor_vibe() == "Any Vibe") "btn btn-primary btn-sm" else "btn-outline-primary btn-sm")
          )
        )
      } else {
        shiny::div(
          shiny::div(class = "step-pill mb-2", "Step 4 of 4 · Monthly Funds Range"),
          shiny::h4(class = "fw-bold mb-1", "What monthly budget range works for your funds?"),
          shiny::p(class = "text-muted small mb-2", "Slide to your exact monthly amount or tap a quick fund preset:"),
          shiny::sliderInput("q_budget_slider", label = NULL, min = 350, max = 2600, value = sel_budget(), step = 25, pre = "$", width = "100%"),
          shiny::div(
            class = "row g-2",
            shiny::column(6, shiny::actionButton("qb_500", "$500 / mo (Shared/Student)", class = "btn btn-outline-secondary w-100 btn-sm")),
            shiny::column(6, shiny::actionButton("qb_900", "$900 / mo (Mid Range)", class = "btn btn-outline-secondary w-100 btn-sm")),
            shiny::column(6, shiny::actionButton("qb_1450", "$1,450 / mo (Apt / Duplex)", class = "btn btn-outline-secondary w-100 btn-sm")),
            shiny::column(6, shiny::actionButton("qb_2100", "$2,100 / mo (Full House)", class = "btn btn-outline-secondary w-100 btn-sm"))
          )
        )
      }

      return(shiny::div(
        class = "center-stage",
        shiny::div(
          class = "app-card",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-3",
            shiny::span(class = "fw-bold text-primary small", greet_line()),
            shiny::actionButton("back_to_welcome_btn", "Account", class = "btn btn-sm btn-link text-decoration-none")
          ),
          q_body,
          shiny::div(
            class = "d-flex justify-content-between align-items-center mt-4 pt-2 border-top",
            if (step > 1L) shiny::actionButton("q_prev_btn", "Back", class = "btn btn-outline-secondary btn-sm") else shiny::span(),
            if (step < 4L) shiny::actionButton("q_next_btn", "Next", class = "btn btn-primary btn-sm px-4") else shiny::actionButton("q_finish_btn", "Find My Best Match", class = "btn btn-success btn-sm px-4 fw-semibold")
          )
        )
      ))
    }

    df <- sf::st_drop_geometry(bundle()$spatial)
    r <- dplyr::filter(df, GEOID == sel_geoid())[1, ]
    if (nrow(r) == 0) r <- df[1, ]

    live_hits <- NULL
    if (exists("fetch_live_rental_listings") && nzchar(Sys.getenv("RENTCAST_API_KEY"))) {
      ck <- paste(r$GEOID, sel_budget(), sep = "_")
      if (!is.null(live_cache[[ck]])) {
        live_hits <- live_cache[[ck]]
      } else {
        got <- fetch_live_rental_listings(r$city, "ID", max_rent = sel_budget() * 1.25, limit = 6L)
        live_cache[[ck]] <- if (is.null(got)) "NONE" else got
        if (!is.null(got)) live_hits <- got
      }
    }

    local_opts <- get_options_for_county(df, r$GEOID)
    opts <- if (!is.null(live_hits) && !identical(live_hits, "NONE") && nrow(live_hits) > 0) {
      dplyr::bind_rows(live_hits, local_opts)
    } else {
      local_opts
    }

    scores <- purrr::map_int(seq_len(nrow(opts)), function(i) {
      score_option_match(opts[i, ], sel_budget(), sel_household(), sel_track(), sel_town_vibe(), sel_neighbor_vibe(), r)$score
    })
    opts <- opts %>% dplyr::mutate(ai_match_pct = scores) %>% dplyr::arrange(dplyr::desc(ai_match_pct), abs(monthly_est - sel_budget()))
    idx <- ((card_idx() - 1L) %% nrow(opts)) + 1L
    it <- opts[idx, ]
    sc <- score_option_match(it, sel_budget(), sel_household(), sel_track(), sel_town_vibe(), sel_neighbor_vibe(), r)

    sp_diag <- bundle()$model_outputs[["spatial_durbin_sdm"]]$spatial_diag
    plain_market <- if (is.finite(sp_diag$p_value) && sp_diag$p_value < 0.05) {
      "Plain-English Market Note: Neighboring counties move together here—when nearby towns or campus hubs get tighter, surrounding rents feel the ripple effect."
    } else {
      "Plain-English Market Note: Local rents here are shaped mostly by local supply and household incomes rather than neighboring counties."
    }

    detail_panel <- switch(
      sel_info(),
      costs = shiny::div(
        shiny::div(shiny::strong("Estimated Monthly Cost: "), sprintf("$%s/mo", format(round(it$monthly_est), big.mark = ",")), shiny::span(class = "ms-2 small text-muted", if (sc$diff_budget >= 0) sprintf("($%s under your $%s budget)", format(abs(round(sc$diff_budget)), big.mark = ","), format(sel_budget(), big.mark = ",")) else sprintf("($%s over your $%s budget)", format(abs(round(sc$diff_budget)), big.mark = ","), format(sel_budget(), big.mark = ",")))),
        shiny::div(class = "mt-1", shiny::strong("Upfront Deposit & Bills: "), sprintf("~$%s deposit · %s", format(it$deposit_est, big.mark = ","), it$details_plain)),
        shiny::div(class = "mt-1 small text-muted", sprintf("County ACS Median Rent: ~$%s/mo · Typical Student Benchmark: ~$%s/mo", format(round(r$median_rent), big.mark = ","), format(round(r$typical_student_bed_rent), big.mark = ",")))
      ),
      place = shiny::div(
        shiny::div(shiny::strong("Accurate Location: "), it$location_note),
        shiny::div(class = "mt-1", shiny::strong("Schools & Commute: "), it$schools_commute),
        shiny::div(class = "mt-1", shiny::strong("Vibe Fit: "), sprintf("Town: %s · Neighbors: %s · Size: ~%s sq ft", it$town_vibe, it$neighbor_vibe, format(it$sqft, big.mark = ",")))
      ),
      negotiate = shiny::div(
        shiny::div(shiny::strong("How to Negotiate: "), it$negotiate_plain),
        shiny::div(class = "mt-2 plain-english-note", plain_market)
      ),
      shiny::div(
        shiny::div(class = "d-flex flex-wrap justify-content-between align-items-center mb-1",
          shiny::span(shiny::strong("AI Fit Score: "), sprintf("%d%% match for %s", it$ai_match_pct, sel_household())),
          shiny::span(class = "fw-bold text-primary", sprintf("~$%s/mo", format(round(it$monthly_est), big.mark = ",")))
        ),
        shiny::div(class = "plain-english-note mb-2", it$summary_plain),
        shiny::div(class = "small text-muted", it$location_note)
      )
    )

    shiny::div(
      class = "center-stage",
      shiny::div(
        class = "app-card wide",
        shiny::div(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-2 pb-2 mb-2 border-bottom",
          shiny::div(
            shiny::span(class = "fw-bold text-primary", greet_line()),
            shiny::span(class = "badge bg-light text-dark border ms-1", sprintf("%s County", r$county)),
            shiny::span(class = "badge bg-light text-dark border ms-1", sprintf("Funds: $%s/mo", format(sel_budget(), big.mark = ","))),
            shiny::span(class = "badge bg-success-subtle text-success border ms-1", sprintf("%d%% AI Match", it$ai_match_pct))
          ),
          shiny::div(
            class = "d-flex gap-1",
            shiny::actionButton("redo_q_btn", "Edit Answers", class = "btn btn-sm btn-outline-primary"),
            shiny::actionButton("toggle_map_btn", if (isTRUE(show_map_panel())) "Hide Map" else "Map", class = "btn btn-sm btn-outline-secondary"),
            shiny::actionButton("signout_btn", "Sign Out", class = "btn btn-sm btn-outline-dark")
          )
        ),
        shiny::div(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-2",
          shiny::div(
            shiny::span(class = "badge bg-dark me-1", it$housing_track),
            shiny::span(class = "small text-muted", sprintf("Ranked Option %d of %d", idx, nrow(opts)))
          ),
          shiny::div(
            class = "d-flex gap-1",
            shiny::actionButton("prev_opt_btn", "Prev Option", class = "btn btn-sm btn-outline-secondary"),
            shiny::actionButton("next_opt_btn", "Next Option", class = "btn btn-sm btn-primary"),
            shiny::tags$a(href = it$search_url, target = "_blank", rel = "noopener noreferrer", class = "btn btn-sm btn-success", shiny::icon("arrow-up-right-from-square"), " Browse Listings")
          )
        ),
        shiny::div(
          class = "row g-2 align-items-center mb-2",
          shiny::column(12, sm = 5, shiny::img(src = it$photo_url, alt = it$title, class = "listing-photo")),
          shiny::column(12, sm = 7,
            shiny::h5(class = "fw-bold mb-1", it$title),
            shiny::div(class = "small text-muted mb-1", it$area_label),
            shiny::div(class = "small", shiny::strong("Best For: "), it$household_fit, shiny::span(" · ", class = "text-muted"), shiny::strong("Est. Rent: "), sprintf("$%s/mo", format(round(it$monthly_est), big.mark = ",")))
          )
        ),
        shiny::div(
          class = "d-flex flex-wrap gap-1 mb-2",
          shiny::actionButton("info_ov_btn", "Why This Fits", class = if (sel_info() == "overview") "btn btn-sm btn-primary" else "btn btn-sm btn-outline-primary"),
          shiny::actionButton("info_co_btn", "Funds, Deposit & Bills", class = if (sel_info() == "costs") "btn btn-sm btn-primary" else "btn btn-sm btn-outline-primary"),
          shiny::actionButton("info_pl_btn", "Location, Vibe & Schools", class = if (sel_info() == "place") "btn btn-sm btn-primary" else "btn btn-sm btn-outline-primary"),
          shiny::actionButton("info_ne_btn", "Negotiate & Insights", class = if (sel_info() == "negotiate") "btn btn-sm btn-primary" else "btn btn-sm btn-outline-primary")
        ),
        shiny::div(class = "p-3 rounded-3 bg-light border", detail_panel),
        if (isTRUE(show_map_panel())) shiny::div(
          class = "mt-2 p-2 border rounded-3 bg-white",
          leaflet::leafletOutput("county_picker_map", height = "220px")
        )
      )
    )
  })

  shiny::observeEvent(input$tab_signin_btn, { auth_tab("signin") })
  shiny::observeEvent(input$tab_signup_btn, { auth_tab("signup") })
  shiny::observeEvent(input$open_terms_link, {
    shiny::showModal(shiny::modalDialog(
      title = "Terms & Conditions (Plain English)",
      shiny::p("1. Guidance Only: Estimates blend U.S. Census ACS county data with local housing patterns to help compare neighborhoods, budgets, and housing types."),
      shiny::p("2. Privacy: Your choices stay in your current session and are not sold."),
      shiny::p("3. Verify Details: Always confirm deposit rules, utility splits, school zones, and lease terms directly with the landlord or property manager."),
      easyClose = TRUE,
      footer = shiny::modalButton("Got It")
    ))
  })
  output$auth_feedback <- shiny::renderUI({ NULL })

  shiny::observeEvent(input$skip_guest_btn, { user_name("Guest"); q_step(1L); screen_stage("questions") })
  shiny::observeEvent(input$submit_auth_btn, {
    if (!isTRUE(input$agree_terms)) {
      output$auth_feedback <- shiny::renderUI({ shiny::div(class = "small text-danger fw-semibold mt-1", "Please check the Terms & Conditions box first.") })
      return()
    }
    nm <- trimws(if (!is.null(input$auth_name) && nzchar(trimws(input$auth_name))) input$auth_name else sub("@.*$", "", trimws(input$auth_email)))
    if (!nzchar(nm)) nm <- "Friend"
    user_name(tools::toTitleCase(nm))
    terms_ok(TRUE)
    output$auth_feedback <- shiny::renderUI({ NULL })
    q_step(1L)
    screen_stage("questions")
  })

  shiny::observeEvent(input$hh_single_stud, { sel_household("Single Student") })
  shiny::observeEvent(input$hh_married_stud, { sel_household("Married Student") })
  shiny::observeEvent(input$hh_nonstud, { sel_household("Non-Student Adult") })
  shiny::observeEvent(input$hh_kids, { sel_household("Family with Kids") })
  shiny::observeEvent(input$hh_expecting, { sel_household("Expecting / New Baby") })

  shiny::observeEvent(input$tr_any, { sel_track("Any Best Match") })
  shiny::observeEvent(input$tr_approved, { sel_track("Approved Student Housing") })
  shiny::observeEvent(input$tr_oncampus, { sel_track("On-Campus") })
  shiny::observeEvent(input$tr_offcampus, { sel_track("Off-Campus Student") })
  shiny::observeEvent(input$tr_nonstud, { sel_track("Non-Student Apartment") })
  shiny::observeEvent(input$tr_house, { sel_track("Normal Residential House") })

  shiny::observeEvent(input$hub_16065, { sel_geoid("16065") })
  shiny::observeEvent(input$hub_16057, { sel_geoid("16057") })
  shiny::observeEvent(input$hub_16001, { sel_geoid("16001") })
  shiny::observeEvent(input$hub_16005, { sel_geoid("16005") })
  shiny::observeEvent(input$q_county_all, { if (!is.null(input$q_county_all) && nzchar(input$q_county_all)) sel_geoid(input$q_county_all) })

  shiny::observeEvent(input$tv_walk, { sel_town_vibe("Walkable Campus/Town") })
  shiny::observeEvent(input$tv_quiet, { sel_town_vibe("Quiet Family/Suburban") })
  shiny::observeEvent(input$tv_val, { sel_town_vibe("Budget/Value") })
  shiny::observeEvent(input$tv_any, { sel_town_vibe("Any Vibe") })

  shiny::observeEvent(input$nv_fam, { sel_neighbor_vibe("Family-Friendly") })
  shiny::observeEvent(input$nv_quiet, { sel_neighbor_vibe("Quiet/Study") })
  shiny::observeEvent(input$nv_soc, { sel_neighbor_vibe("Social/Roommates") })
  shiny::observeEvent(input$nv_any, { sel_neighbor_vibe("Any Vibe") })

  shiny::observeEvent(input$q_budget_slider, { if (!is.null(input$q_budget_slider)) sel_budget(input$q_budget_slider) })
  shiny::observeEvent(input$qb_500, { sel_budget(500); shiny::updateSliderInput(session, "q_budget_slider", value = 500) })
  shiny::observeEvent(input$qb_900, { sel_budget(900); shiny::updateSliderInput(session, "q_budget_slider", value = 900) })
  shiny::observeEvent(input$qb_1450, { sel_budget(1450); shiny::updateSliderInput(session, "q_budget_slider", value = 1450) })
  shiny::observeEvent(input$qb_2100, { sel_budget(2100); shiny::updateSliderInput(session, "q_budget_slider", value = 2100) })

  shiny::observeEvent(input$q_prev_btn, { q_step(max(1L, q_step() - 1L)) })
  shiny::observeEvent(input$q_next_btn, { q_step(min(4L, q_step() + 1L)) })
  shiny::observeEvent(input$q_finish_btn, { card_idx(1L); sel_info("overview"); screen_stage("dashboard") })

  shiny::observeEvent(input$redo_q_btn, { q_step(1L); screen_stage("questions") })
  shiny::observeEvent(input$back_to_welcome_btn, { screen_stage("welcome") })
  shiny::observeEvent(input$signout_btn, { user_name("Guest"); screen_stage("welcome") })

  shiny::observeEvent(input$prev_opt_btn, { card_idx(max(1L, card_idx() - 1L)) })
  shiny::observeEvent(input$next_opt_btn, { card_idx(card_idx() + 1L) })

  shiny::observeEvent(input$info_ov_btn, { sel_info("overview") })
  shiny::observeEvent(input$info_co_btn, { sel_info("costs") })
  shiny::observeEvent(input$info_pl_btn, { sel_info("place") })
  shiny::observeEvent(input$info_ne_btn, { sel_info("negotiate") })

  shiny::observeEvent(input$toggle_map_btn, { show_map_panel(!isTRUE(show_map_panel())) })
  shiny::observeEvent(input$county_picker_map_shape_click, {
    click <- input$county_picker_map_shape_click
    if (!is.null(click$id) && nzchar(click$id)) { sel_geoid(click$id); card_idx(1L); show_map_panel(FALSE) }
  })

  output$county_picker_map <- leaflet::renderLeaflet({
    df <- bundle()$spatial
    pal <- leaflet::colorNumeric("YlGnBu", domain = range(df$typical_student_bed_rent, na.rm = TRUE), na.color = "#94a3b8")
    bb <- sf::st_bbox(df)
    leaflet::leaflet(df) %>%
      leaflet::fitBounds(lng1 = unname(bb["xmin"]), lat1 = unname(bb["ymin"]), lng2 = unname(bb["xmax"]), lat2 = unname(bb["ymax"])) %>%
      leaflet::addPolygons(layerId = ~GEOID, fillColor = ~pal(typical_student_bed_rent), fillOpacity = 0.85, color = "#334155", weight = 1.2, label = ~sprintf("%s (~$%d/mo)", county, round(typical_student_bed_rent)))
  })
}

shiny::shinyApp(ui = ui, server = server)
