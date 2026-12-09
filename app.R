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

build_rent_spatial_data <- function(state_code = "ID", year = 2024, alpha = 0.05) {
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

  dat <- raw_sf %>%
    sf::st_transform(4326) %>%
    dplyr::transmute(
      GEOID,
      county = NAME,
      median_rent = median_rentE,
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

  wf_set <- workflowsets::workflow_set(
    preproc = list(base = rec),
    models = list(
      lm = parsnip::linear_reg() %>% parsnip::set_engine("lm"),
      rf = parsnip::rand_forest(trees = 300) %>%
        parsnip::set_engine("ranger") %>%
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

  # 1. Non-spatial tidymodels workflows (OLS + Random Forest)
  model_outputs <- purrr::map(wf_set$wflow_id, function(wf_id) {
    fitted_wf <- parsnip::fit(tune::extract_workflow(wf_set, id = wf_id), data = model_df)
    preds <- stats::predict(fitted_wf, new_data = model_df) %>% dplyr::pull(.pred)
    pred_rent <- exp(preds)
    resid_log <- model_df$log_median_rent - preds
    resid_rent <- model_df$median_rent - pred_rent
    res_diag <- compute_spatial_diagnostics(resid_log, lw_queen, alpha)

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
        mae_log = yardstick::mae_vec(model_df$log_median_rent, preds),
        rsq_log = yardstick::rsq_vec(model_df$log_median_rent, preds),
        moran_i = res_diag$moran_i,
        expectation = res_diag$expectation,
        p_value = res_diag$p_value
      )
    )
  })
  names(model_outputs) <- wf_set$wflow_id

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
      mae_log = yardstick::mae_vec(model_df$log_median_rent, sar_preds),
      rsq_log = yardstick::rsq_vec(model_df$log_median_rent, sar_preds),
      moran_i = sar_diag$moran_i,
      expectation = sar_diag$expectation,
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
      mae_log = yardstick::mae_vec(model_df$log_median_rent, sdm_preds),
      rsq_log = yardstick::rsq_vec(model_df$log_median_rent, sdm_preds),
      moran_i = sdm_diag$moran_i,
      expectation = sdm_diag$expectation,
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
      mae_log = yardstick::mae_vec(model_df$log_median_rent, sem_preds),
      rsq_log = yardstick::rsq_vec(model_df$log_median_rent, sem_preds),
      moran_i = sem_diag$moran_i,
      expectation = sem_diag$expectation,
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

  moran_table <- dplyr::bind_rows(
    tibble::tibble(
      model = "Observed: median_rent",
      spatial_param = NA_real_,
      aic = NA_real_,
      rmse_log = NA_real_,
      mae_log = NA_real_,
      rsq_log = NA_real_,
      moran_i = obs_diag$moran_i,
      expectation = obs_diag$expectation,
      p_value = obs_diag$p_value
    ),
    purrr::map_dfr(model_outputs, "summary")
  )

  list(
    spatial = dat,
    obs_diag = obs_diag,
    model_outputs = model_outputs,
    moran_table = moran_table,
    lr_nesting_table = lr_nesting_table,
    lm_test_table = lm_test_table,
    impacts_tables = impacts_tables
  )
}

lisa_palette_map <- c(
  "High-High" = "#b2182b",
  "Low-Low" = "#2166ac",
  "High-Low" = "#ef8a62",
  "Low-High" = "#67a9cf",
  "Not Significant" = "#d9d9d9",
  "Missing" = "#9e9e9e"
)

ui <- bslib::page_sidebar(
  title = "ACS Rent: OLS, RF, SAR, Spatial Durbin (SDM) & SEM",
  sidebar = bslib::sidebar(
    shiny::textInput("state_code", "State postal code", value = "ID"),
    shiny::numericInput("acs_year", "ACS 5-year end year", value = 2024, min = 2015, max = 2025, step = 1),
    shiny::selectInput(
      "model_id",
      "Model specification",
      choices = c(
        "Spatial Durbin SDM (Durbin = TRUE)" = "spatial_durbin_sdm",
        "Spatial Lag SAR (lagsarlm)" = "spatial_lag_sar",
        "Spatial Error SEM (errorsarlm)" = "spatial_error_sem",
        "OLS Baseline (base_lm)" = "base_lm",
        "Random Forest (base_rf)" = "base_rf"
      ),
      selected = "spatial_durbin_sdm"
    ),
    shiny::selectInput(
      "map_metric",
      "Map layer",
      choices = c(
        "LISA Cluster (Local Moran I)" = "lisa_cluster",
        "Residual: Log Rent" = "resid_log",
        "Residual: Observed - Predicted ($)" = "resid_rent",
        "Observed Median Rent ($)" = "observed_rent",
        "Predicted Median Rent ($)" = "predicted_rent"
      ),
      selected = "lisa_cluster"
    ),
    shiny::sliderInput("lisa_alpha", "Local Moran I alpha", min = 0.01, max = 0.10, value = 0.05, step = 0.01),
    shiny::selectInput(
      "cluster_filter",
      "Highlight LISA cluster",
      choices = c("All Counties", "High-High", "Low-Low", "High-Low", "Low-High", "Not Significant"),
      selected = "All Counties"
    ),
    shiny::actionButton("run_btn", "Load / Refresh Data", class = "btn-primary w-100")
  ),
  bslib::layout_columns(
    col_widths = c(7, 5),
    bslib::card(
      bslib::card_header("County Map"),
      leaflet::leafletOutput("rent_map", height = "460px")
    ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Moran & Model Comparison",
        shiny::plotOutput("moran_scatter", height = "235px"),
        bslib::card_header("Residual Moran's I, Spatial Parameter & Fit"),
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
    build_rent_spatial_data(toupper(trimws(input$state_code)), input$acs_year, input$lisa_alpha)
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
      predicted_rent = df$predicted_rent,
      resid_rent = df$resid_rent,
      resid_log = df$resid_log,
      lisa_cluster = df$lisa_cluster
    )
    df %>% dplyr::mutate(active_value = val)
  })

  output$rent_map <- leaflet::renderLeaflet({
    df <- mapped_sf()
    is_lisa <- input$map_metric == "lisa_cluster"
    is_div <- input$map_metric %in% c("resid_rent", "resid_log")

    fill_cols <- if (is_lisa) {
      unname(lisa_palette_map[as.character(df$lisa_cluster)])
    } else if (is_div) {
      m_abs <- max(abs(as.numeric(df$active_value)), na.rm = TRUE)
      if (!is.finite(m_abs) || m_abs == 0) m_abs <- 1
      leaflet::colorNumeric("RdBu", c(-m_abs, m_abs), reverse = TRUE)(as.numeric(df$active_value))
    } else {
      leaflet::colorNumeric("viridis", as.numeric(df$active_value))(as.numeric(df$active_value))
    }

    op <- if (input$cluster_filter == "All Counties") {
      rep(0.82, nrow(df))
    } else {
      ifelse(df$lisa_cluster == input$cluster_filter, 0.9, 0.22)
    }

    pop <- sprintf(
      "<strong>%s</strong><br/>LISA: <strong>%s</strong> (I=%.3f, p=%.4f)<br/>z=%.2f | Lag z=%.2f<br/>Obs: $%s | Pred: $%s | Resid: $%s",
      df$county, df$lisa_cluster, df$lisa_i, df$lisa_p, df$z_resid, df$lag_z_resid,
      format(round(df$median_rent), big.mark = ","),
      format(round(df$predicted_rent), big.mark = ","),
      format(round(df$resid_rent), big.mark = ",")
    )

    m <- leaflet::leaflet(df) %>%
      leaflet::addTiles() %>%
      leaflet::addPolygons(
        fillColor = fill_cols,
        fillOpacity = op,
        color = "#444444",
        weight = 1,
        popup = pop,
        highlightOptions = leaflet::highlightOptions(weight = 2.5, color = "#111111", bringToFront = TRUE)
      )

    if (is_lisa) {
      pr <- intersect(names(lisa_palette_map), unique(as.character(df$lisa_cluster)))
      m %>% leaflet::addLegend(colors = unname(lisa_palette_map[pr]), labels = pr, opacity = 0.85, title = "LISA Cluster")
    } else if (is_div) {
      m_abs <- max(abs(as.numeric(df$active_value)), na.rm = TRUE)
      if (!is.finite(m_abs) || m_abs == 0) m_abs <- 1
      m %>% leaflet::addLegend(
        pal = leaflet::colorNumeric("RdBu", c(-m_abs, m_abs), reverse = TRUE),
        values = as.numeric(df$active_value),
        opacity = 0.85,
        title = input$map_metric
      )
    } else {
      m %>% leaflet::addLegend(
        pal = leaflet::colorNumeric("viridis", as.numeric(df$active_value)),
        values = as.numeric(df$active_value),
        opacity = 0.85,
        title = input$map_metric
      )
    }
  })

  output$moran_scatter <- shiny::renderPlot({
    df <- sf::st_drop_geometry(mapped_sf())
    m_info <- bundle()$model_outputs[[input$model_id]]$spatial_diag
    pt_cols <- unname(lisa_palette_map[as.character(df$lisa_cluster)])
    pt_cex <- if (input$cluster_filter == "All Counties") rep(1.2, nrow(df)) else ifelse(df$lisa_cluster == input$cluster_filter, 1.5, 0.8)

    plot(
      df$z_resid,
      df$lag_z_resid,
      xlim = range(c(df$z_resid, -3, 3), na.rm = TRUE),
      ylim = range(c(df$lag_z_resid, -3, 3), na.rm = TRUE),
      xlab = "Std. Log-Rent Residual (z)",
      ylab = "Spatial Lag (Wz)",
      pch = 19,
      cex = pt_cex,
      col = pt_cols,
      main = sprintf("Moran Scatterplot (%s): I=%.3f, p=%.4f", input$model_id, m_info$moran_i, m_info$p_value)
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
      cex = 0.8
    )
  })

  output$pred_plot <- shiny::renderPlot({
    df <- sf::st_drop_geometry(mapped_sf())
    rng <- range(c(df$median_rent, df$predicted_rent), na.rm = TRUE)
    plot(df$predicted_rent, df$median_rent, xlim = rng, ylim = rng, xlab = "Predicted Median Rent ($)", ylab = "Observed Median Rent ($)", pch = 19, col = "#1f78b4")
    abline(0, 1, lty = 2, col = "firebrick")
  })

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
      dplyr::select(county, lisa_cluster, lisa_i, lisa_p, z_resid, lag_z_resid, median_rent, predicted_rent, resid_rent) %>%
      utils::head(15)
  }, digits = 4)
}

shiny::shinyApp(ui = ui, server = server)
