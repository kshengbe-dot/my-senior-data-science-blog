#!/usr/bin/env Rscript

# Generate a 2-panel thumbnail PNG (Moran Scatterplot Comparison + SDM Spillover Impacts)
# Usage:
#   Rscript generate_thumbnail.R              # defaults to ID, 2024, posts/spatial-durbin-lr-spillovers/thumbnail.png
#   Rscript generate_thumbnail.R WA           # Washington state, 2024
#   Rscript generate_thumbnail.R WA 2024 custom_thumb.png

suppressPackageStartupMessages({
  library(tidycensus)
  library(sf)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(recipes)
  library(spdep)
  library(spatialreg)
  library(ggplot2)
  library(patchwork)
})

if (file.exists("~/.Renviron")) {
  readRenviron("~/.Renviron")
}

args <- commandArgs(trailingOnly = TRUE)

state_code <- if (length(args) >= 1 && nzchar(trimws(args[1]))) {
  toupper(trimws(args[1]))
} else {
  "ID"
}

acs_year <- if (length(args) >= 2 && nzchar(trimws(args[2]))) {
  as.integer(trimws(args[2]))
} else {
  2024L
}

if (!grepl("^[A-Z]{2}$", state_code)) {
  stop("Invalid state postal code: '", state_code, "'. Provide a 2-letter US state abbreviation (e.g., ID, WA, CA).")
}
if (is.na(acs_year) || acs_year < 2010L || acs_year > 2030L) {
  stop("Invalid ACS end year: '", args[2], "'. Provide a valid 4-digit year (e.g., 2024).")
}

out_dir <- "posts/spatial-durbin-lr-spillovers"
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

out_png <- if (length(args) >= 3 && nzchar(trimws(args[3]))) {
  trimws(args[3])
} else if (state_code == "ID") {
  file.path(out_dir, "thumbnail.png")
} else {
  file.path(out_dir, sprintf("thumbnail-%s.png", tolower(state_code)))
}

state_label <- {
  idx <- match(state_code, state.abb)
  if (!is.na(idx)) state.name[idx] else if (state_code == "DC") "District of Columbia" else state_code
}

message(sprintf("Generating Spatial Durbin thumbnail for %s (%s), ACS %d-%d...", state_label, state_code, acs_year - 4L, acs_year))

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
  year = acs_year,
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

baked_df <- recipes::bake(recipes::prep(rec, training = model_df), new_data = model_df)

coords_mat <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(dat)))
nb_queen <- spdep::poly2nb(dat, queen = TRUE, snap = 1e-4)
no_nb <- which(spdep::card(nb_queen) == 0)
if (length(no_nb) > 0) {
  knn1_nb <- spdep::knn2nb(spdep::knearneigh(coords_mat, k = 1))
  for (i in no_nb) nb_queen[[i]] <- knn1_nb[[i]]
}
lw_queen <- spdep::nb2listw(nb_queen, style = "W", zero.policy = TRUE)

spatial_formula <- log_median_rent ~ log_median_income + log_home_value + pct_bachelors

# Fit OLS baseline and Spatial Durbin Model (SDM)
ols_fit <- stats::lm(spatial_formula, data = baked_df)
sdm_fit <- spatialreg::lagsarlm(
  formula = spatial_formula,
  data = baked_df,
  listw = lw_queen,
  Durbin = TRUE,
  zero.policy = TRUE
)

make_moran_df <- function(resid_vec, lw, label) {
  z <- as.numeric(scale(resid_vec))
  wz <- as.numeric(spdep::lag.listw(lw, z, zero.policy = TRUE))
  mt <- spdep::moran.test(resid_vec, listw = lw, zero.policy = TRUE)
  mi <- unname(mt$estimate[["Moran I statistic"]])
  pv <- mt$p.value
  tibble::tibble(
    z = z,
    wz = wz,
    panel = sprintf("%s\nMoran's I = %.3f (p = %.4f)", label, mi, pv)
  )
}

moran_df <- dplyr::bind_rows(
  make_moran_df(stats::residuals(ols_fit), lw_queen, "OLS Baseline Residuals"),
  make_moran_df(stats::residuals(sdm_fit), lw_queen, "Spatial Durbin (SDM) Residuals")
) %>%
  dplyr::mutate(panel = factor(panel, levels = unique(panel)))

p_moran <- ggplot2::ggplot(moran_df, ggplot2::aes(x = z, y = wz, color = panel)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#9aa5b1", linewidth = 0.45) +
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#9aa5b1", linewidth = 0.45) +
  ggplot2::geom_point(size = 2.4, alpha = 0.85) +
  ggplot2::geom_smooth(method = "lm", se = FALSE, linewidth = 1.0) +
  ggplot2::facet_wrap(~panel, ncol = 1) +
  ggplot2::scale_color_manual(values = c("#b2182b", "#2166ac"), guide = "none") +
  ggplot2::labs(
    title = "A. Residual Spatial Autocorrelation",
    subtitle = "SDM absorbs cross-county residual clustering",
    x = "Standardized Log-Rent Residual (z)",
    y = "Spatial Lag (Wz)"
  ) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", size = 12, color = "#102a43"),
    plot.subtitle = ggplot2::element_text(size = 9.5, color = "#486581"),
    strip.text = ggplot2::element_text(face = "bold", size = 9.5, color = "#102a43"),
    panel.grid.minor = ggplot2::element_blank(),
    panel.border = ggplot2::element_rect(color = "#d9e2ec", fill = NA, linewidth = 0.6)
  )

# Compute LeSage & Pace Direct, Indirect, and Total Impacts for SDM
set.seed(2026)
imp_obj <- spatialreg::impacts(sdm_fit, listw = lw_queen, R = 499)
imp_sum <- summary(imp_obj, zstats = TRUE, short = TRUE)

var_labels <- c(
  log_median_income = "Log Median Income",
  log_home_value = "Log Home Value",
  pct_bachelors = "Bachelor's Degree (%)"
)

vars <- attr(imp_obj, "bnames")
if (is.null(vars)) vars <- rownames(imp_sum$res$direct)

impacts_df <- dplyr::bind_rows(
  tibble::tibble(
    variable = vars,
    effect = "Direct",
    estimate = as.numeric(imp_sum$res$direct),
    se = as.numeric(imp_sum$semat[, "Direct"])
  ),
  tibble::tibble(
    variable = vars,
    effect = "Indirect (Spillover)",
    estimate = as.numeric(imp_sum$res$indirect),
    se = as.numeric(imp_sum$semat[, "Indirect"])
  ),
  tibble::tibble(
    variable = vars,
    effect = "Total",
    estimate = as.numeric(imp_sum$res$total),
    se = as.numeric(imp_sum$semat[, "Total"])
  )
) %>%
  dplyr::mutate(
    label = dplyr::recode(variable, !!!var_labels),
    label = factor(label, levels = rev(unname(var_labels))),
    effect = factor(effect, levels = c("Direct", "Indirect (Spillover)", "Total")),
    ci_low = estimate - 1.96 * se,
    ci_high = estimate + 1.96 * se
  )

p_impacts <- ggplot2::ggplot(
  impacts_df,
  ggplot2::aes(x = estimate, y = label, color = effect)
) +
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#9aa5b1", linewidth = 0.5) +
  ggplot2::geom_errorbar(orientation = "y", 
    ggplot2::aes(xmin = ci_low, xmax = ci_high),
    height = 0.22,
    position = ggplot2::position_dodge(width = 0.55),
    linewidth = 0.85
  ) +
  ggplot2::geom_point(
    size = 3.0,
    position = ggplot2::position_dodge(width = 0.55)
  ) +
  ggplot2::scale_color_manual(
    values = c(
      "Direct" = "#1b4332",
      "Indirect (Spillover)" = "#d95f02",
      "Total" = "#386cb0"
    ),
    name = "Impact Type"
  ) +
  ggplot2::labs(
    title = "B. Spatial Durbin Spillover Decomposition",
    subtitle = "LeSage & Pace Direct, Indirect & Total Impacts (±95% CI)",
    x = "Standardized Effect on Log Median Rent",
    y = NULL
  ) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", size = 12, color = "#102a43"),
    plot.subtitle = ggplot2::element_text(size = 9.5, color = "#486581"),
    axis.text.y = ggplot2::element_text(face = "bold", size = 10, color = "#102a43"),
    legend.position = "bottom",
    legend.title = ggplot2::element_text(face = "bold", size = 9.5),
    panel.grid.minor = ggplot2::element_blank(),
    panel.border = ggplot2::element_rect(color = "#d9e2ec", fill = NA, linewidth = 0.6)
  )

combined_plot <- (p_moran | p_impacts) +
  patchwork::plot_layout(widths = c(1.05, 1.35)) +
  patchwork::plot_annotation(
    title = "Spatial Durbin vs. OLS: Residual Clustering & Regional Spillover Effects",
    subtitle = sprintf(
      "%d–%d 5-Year ACS County Median Rent (%s, n = %d Counties, Queen Contiguity)",
      acs_year - 4L, acs_year, state_label, nrow(dat)
    ),
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14, color = "#102a43"),
      plot.subtitle = ggplot2::element_text(size = 10.5, color = "#486581"),
      plot.background = ggplot2::element_rect(fill = "#ffffff", color = NA)
    )
  )

out_parent <- dirname(out_png)
if (!dir.exists(out_parent)) {
  dir.create(out_parent, recursive = TRUE)
}

ggplot2::ggsave(
  filename = out_png,
  plot = combined_plot,
  width = 12,
  height = 6.3,
  dpi = 300,
  bg = "#ffffff"
)

message("Saved Quarto thumbnail to: ", out_png)
