
# Helper: return direct official website link or explicit missing-site notice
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
library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(leaflet)

if (file.exists("~/.Renviron")) readRenviron("~/.Renviron")
if (file.exists("R/live_listings_helper.R")) source("R/live_listings_helper.R")

idaho_campus_hubs <- tibble::tibble(
  GEOID = c("16065", "16057", "16001", "16027", "16005", "16083", "16055", "16019", "16069"),
  campus_short = c("BYU-Idaho", "Univ. of Idaho", "Boise State", "CWI / Coll. of Idaho", "Idaho State", "Coll. Southern ID", "North Idaho Coll.", "CEI / Idaho Falls", "Lewis-Clark State"),
  typical_student_bed_rent = c(465, 765, 925, 645, 535, 565, 780, 620, 590),
  transit_tips = c(
    "Walkable near BYU-I; check winter heating, parking & Madison schools.",
    "Free Moscow SMART buses; check winter heat & 12-month lease terms.",
    "Free VRT bus with Boise State ID; check metro commute & parking.",
    "Free parking & I-84/VRT links across Nampa, Caldwell & Boise.",
    "Free PRT bus with ISU ID; check winter commute & snow rules.",
    "Local Twin Falls routes; car helpful for errands & schools.",
    "Free Citylink bus links Coeur d'Alene & Post Falls.",
    "GIFT transit & I-15 corridor across Idaho Falls / Ammon.",
    "Lewiston Transit routes near LCSC & Nez Perce schools."
  )
)

idaho_named_complexes <- tibble::tribble(
  ~GEOID, ~title, ~address, ~area_label, ~property_category, ~household_fit, ~monthly_est, ~sale_price_est, ~deposit_est, ~lat, ~lon, ~source_badge, ~direct_url, ~link_label, ~summary_plain, ~details_plain, ~schools_commute, ~negotiate_plain,
  "16065", "The Cedars Apartments", "245 W 2nd S, Rexburg, ID", "South Rexburg · Near BYU-Idaho", "Student Housing", "Single Student", 485, 295000, 150, 43.8226, -111.7924, "Verified Complex", "https://www.byui.edu/housing", "Complex Info",
  "Shared student apartment complex near BYU-Idaho with semester contracts.",
  "Refundable deposit (~$150); verify semester billing and parking.",
  "~4–7 min walk to BYU-Idaho; ~6 min drive to Madison Jr/Sr High.",
  "Ask about parking pass availability, storage, or contract transfer rules.",

  "16065", "University Village (BYU-Idaho)", "525 S Center St, Rexburg, ID", "Rexburg Campus Core", "Student Housing", "Married Student", 690, 340000, 200, 43.8168, -111.7845, "Verified Complex", "https://www.byui.edu/housing", "Complex Website",
  "Campus housing complex for married students and student couples near campus.",
  "Campus housing account & deposit rules apply; predictable billing.",
  "Steps to campus resources and ~5–7 min drive to local schools.",
  "Verify semester dates, parking rules, and waitlist timing.",

  "16065", "Teton West Apartments", "480 N 2nd W, Rexburg, ID", "West Rexburg · Apartment Complex", "Apartment Complex", "Non-Student Adult", 840, 365000, 750, 43.8312, -111.7938, "Verified Complex", "https://www.google.com/maps/search/?api=1&query=Teton+West+Apartments+480+N+2nd+W+Rexburg+ID", "Complex Location",
  "Apartment complex option in Rexburg suited to renters, couples, or families.",
  "Verify deposit, utility split, and 6–12 month lease terms.",
  "~8–12 min drive across Rexburg; ~5–8 min drive to Madison District schools.",
  "Ask about move-in specials, parking, or lease term discounts.",

  "16057", "The Republic on Main", "415 S Main St, Moscow, ID", "Downtown / Campus Edge, Moscow", "Student Housing", "Single Student", 765, 385000, 650, 46.7298, -117.0005, "Verified Complex", "https://www.google.com/maps/search/?api=1&query=The+Republic+on+Main+415+S+Main+St+Moscow+ID", "Complex Location",
  "Student apartment complex near University of Idaho and downtown Moscow.",
  "Per-bed deposit around $650; check electric/water split and parking.",
  "~3–8 min walk/bike to U of I or free SMART bus; ~5 min to Moscow schools.",
  "Ask about move-in specials, parking options, or lease promos.",

  "16001", "Boise State Corridor Flats", "1910 University Dr, Boise, ID", "University / Broadway, Boise", "Apartment Complex", "Single Student", 925, 445000, 750, 43.6025, -116.1988, "Verified Complex", "https://www.google.com/maps/search/?api=1&query=1910+University+Dr+Boise+ID", "Complex Location",
  "Apartment complex near Boise State with access to VRT transit and river greenbelt.",
  "Around $925/mo per bed with ~$750 deposit; check parking/garage fees.",
  "Walk, bike, or ride VRT bus to Boise State and downtown Boise.",
  "Ask about parking bundling, utility caps, or move-in incentives.",

  "16001", "Treasure Valley Single-Family Homes", "2450 E Fairview Ave, Meridian, ID", "Meridian / Boise Metro", "House", "Family with Kids", 2150, 525000, 2000, 43.6176, -116.3642, "Verified House", "https://www.google.com/maps/search/?api=1&query=2450+E+Fairview+Ave+Meridian+ID", "House Location",
  "Single-family residential house in the Boise/Meridian corridor for families.",
  "Rental deposit often ~$2,000; for-sale market around ~$525,000.",
  "~12–22 min commute toward central Boise with Boise/West Ada school routes.",
  "Negotiate lease length, closing credits, move-in date, or inspection terms."
)

build_all_44_idaho <- function() {
  all_44 <- tibble::tribble(
    ~GEOID, ~county, ~city, ~center_lat, ~center_lon, ~median_rent, ~median_sale,
    "16001", "Ada", "Boise", 43.6150, -116.2023, 1480, 495000,
    "16003", "Adams", "Council", 44.7318, -116.4376, 890, 385000,
    "16005", "Bannock", "Pocatello", 42.8713, -112.4455, 910, 345000,
    "16007", "Bear Lake", "Montpelier", 42.3138, -111.2966, 780, 330000,
    "16009", "Benewah", "St. Maries", 47.3177, -116.6256, 840, 325000,
    "16011", "Bingham", "Blackfoot", 43.1905, -112.3450, 880, 340000,
    "16013", "Blaine", "Hailey", 43.5196, -114.3153, 1520, 890000,
    "16015", "Boise", "Idaho City", 43.8288, -115.8376, 980, 430000,
    "16017", "Bonner", "Sandpoint", 48.2766, -116.5535, 1180, 560000,
    "16019", "Bonneville", "Idaho Falls", 43.4917, -112.0339, 1040, 395000,
    "16021", "Boundary", "Bonners Ferry", 48.6966, -116.3174, 860, 410000,
    "16023", "Butte", "Arco", 43.6355, -113.3016, 740, 250000,
    "16025", "Camas", "Fairfield", 43.3463, -114.7897, 810, 310000,
    "16027", "Canyon", "Nampa", 43.5407, -116.5635, 1290, 415000,
    "16029", "Caribou", "Soda Springs", 42.6544, -111.5966, 790, 295000,
    "16031", "Cassia", "Burley", 42.5357, -113.7925, 860, 315000,
    "16033", "Clark", "Dubois", 44.1735, -112.2336, 720, 240000,
    "16035", "Clearwater", "Orofino", 46.4760, -116.2546, 830, 290000,
    "16037", "Custer", "Challis", 44.5044, -114.2316, 840, 360000,
    "16039", "Elmore", "Mountain Home", 43.1330, -115.7162, 1080, 355000,
    "16041", "Franklin", "Preston", 42.0963, -111.8766, 870, 380000,
    "16043", "Fremont", "St. Anthony", 43.9660, -111.6830, 860, 375000,
    "16045", "Gem", "Emmett", 43.8735, -116.4993, 1060, 425000,
    "16047", "Gooding", "Gooding", 42.9388, -114.7142, 890, 310000,
    "16049", "Idaho", "Grangeville", 45.9266, -116.1221, 820, 315000,
    "16051", "Jefferson", "Rigby", 43.6727, -111.9150, 960, 415000,
    "16053", "Jerome", "Jerome", 42.7241, -114.5186, 980, 345000,
    "16055", "Kootenai", "Coeur d'Alene", 47.6777, -116.7804, 1340, 545000,
    "16057", "Latah", "Moscow", 46.7324, -117.0002, 1090, 435000,
    "16059", "Lemhi", "Salmon", 45.1757, -113.8961, 820, 350000,
    "16061", "Lewis", "Kamiah", 46.2288, -116.0252, 770, 260000,
    "16063", "Lincoln", "Shoshone", 42.9366, -114.4072, 850, 295000,
    "16065", "Madison", "Rexburg", 43.8260, -111.7897, 860, 410000,
    "16067", "Minidoka", "Rupert", 42.6177, -113.6772, 840, 290000,
    "16069", "Nez Perce", "Lewiston", 46.4165, -117.0177, 960, 365000,
    "16071", "Oneida", "Malad City", 42.1927, -112.2480, 780, 315000,
    "16073", "Owyhee", "Marsing", 43.5427, -116.8124, 920, 340000,
    "16075", "Payette", "Payette", 44.0782, -116.9338, 1020, 360000,
    "16077", "Power", "American Falls", 42.7824, -112.8555, 830, 285000,
    "16079", "Shoshone", "Kellogg", 47.5374, -116.1224, 790, 275000,
    "16081", "Teton", "Driggs", 43.7233, -111.1113, 1360, 760000,
    "16083", "Twin Falls", "Twin Falls", 42.5630, -114.4608, 1060, 385000,
    "16085", "Valley", "McCall", 44.9110, -116.0988, 1210, 680000,
    "16087", "Washington", "Weiser", 44.2510, -116.9693, 860, 330000
  )

  all_44 |>
    dplyr::left_join(idaho_campus_hubs, by = "GEOID") |>
    dplyr::mutate(
      is_campus_hub = !is.na(campus_short),
      campus_short = dplyr::coalesce(campus_short, "County Seat"),
      typical_student_bed_rent = dplyr::coalesce(typical_student_bed_rent, round(median_rent * 0.56)),
      transit_tips = dplyr::coalesce(transit_tips, "Check local road, transit & school routes.")
    )
}

initial_df <- build_all_44_idaho()

county_choices_list <- function(df) {
  df_ord <- df |> dplyr::arrange(county)
  labels <- ifelse(
    df_ord$is_campus_hub,
    sprintf("%s (%s · %s)", df_ord$county, df_ord$city, df_ord$campus_short),
    sprintf("%s (%s)", df_ord$county, df_ord$city)
  )
  c("ALL IDAHO COUNTIES (Statewide Scan)" = "ALL", stats::setNames(df_ord$GEOID, labels))
}

build_county_rows <- function(r) {
  named_sub <- dplyr::filter(idaho_named_complexes, GEOID == r$GEOID)
  base_r <- round(r$median_rent)
  stud_r <- round(r$typical_student_bed_rent)
  house_r <- round(max(base_r * 1.32, 1320), -1)
  sale_base <- round(r$median_sale)
  addr_main <- sprintf("%s, %s County, ID", r$city, r$county)

  synth <- tibble::tibble(
    GEOID = rep(r$GEOID, 3),
    title = c(
      sprintf("%s Student & Shared Units", r$city),
      sprintf("%s Apartment Complexes", r$city),
      sprintf("%s Single-Family Houses", r$city)
    ),
    address = rep(addr_main, 3),
    area_label = rep(sprintf("%s · %s County, ID", r$city, r$county), 3),
    property_category = c("Student Housing", "Apartment Complex", "House"),
    household_fit = c("Single Student", "Non-Student Adult", "Family with Kids"),
    monthly_est = c(stud_r, base_r, house_r),
    sale_price_est = c(round(sale_base * 0.65, -3), round(sale_base * 0.85, -3), sale_base),
    deposit_est = c(round(stud_r * 0.8), round(base_r * 0.85), house_r),
    lat = rep(r$center_lat, 3),
    lon = rep(r$center_lon, 3),
    source_badge = rep("County Benchmark", 3),
    direct_url = rep("", 3),
    link_label = rep("Pin & Route", 3),
    summary_plain = c(
      sprintf("Student/shared benchmark ~$%s/mo (or ~$%s buy) in %s.", format(stud_r, big.mark = ","), format(round(sale_base * 0.65, -3), big.mark = ","), r$city),
      sprintf("Apartment complex benchmark ~$%s/mo (or ~$%s buy) in %s.", format(base_r, big.mark = ","), format(round(sale_base * 0.85, -3), big.mark = ","), r$city),
      sprintf("Single-family house benchmark ~$%s/mo (or ~$%s buy) in %s.", format(house_r, big.mark = ","), format(sale_base, big.mark = ","), r$city)
    ),
    details_plain = rep("Click Scan Live Feed for active OSM complex pins or RentCast live listings.", 3),
    schools_commute = rep(paste0(r$transit_tips, " Check local school & commute routes."), 3),
    negotiate_plain = rep("Ask about move-in specials, parking, closing credits, or lease terms.", 3)
  )

  dplyr::bind_rows(named_sub, synth)
}

get_statewide_options <- function(df, selected_geoid, market_mode = "rent", budget_min = 400, budget_max = 950, strict_range = TRUE, category = "All Properties", keyword = "", live_hits = NULL, osm_hits = NULL) {
  b_min <- min(as.numeric(budget_min), as.numeric(budget_max))
  b_max <- max(as.numeric(budget_min), as.numeric(budget_max))
  b_mid <- (b_min + b_max) / 2
  kw <- tolower(trimws(keyword %||% ""))
  is_buy <- identical(market_mode, "buy")

  if (identical(selected_geoid, "ALL")) {
    combined <- purrr::map_dfr(seq_len(nrow(df)), function(i) {
      r <- df[i, ]
      build_county_rows(r) |> dplyr::mutate(county_name = r$county, city_name = r$city)
    })
    origin_lookup <- stats::setNames(sprintf("%s, %s County, ID", df$city, df$county), df$GEOID)
  } else {
    cur <- dplyr::filter(df, GEOID == selected_geoid)
    if (nrow(cur) == 0) cur <- df[1, ]
    r <- cur[1, ]
    base_rows <- build_county_rows(r)
    if (!is.null(osm_hits) && nrow(osm_hits) > 0) {
      osm_filled <- osm_hits |> dplyr::mutate(
        GEOID = r$GEOID,
        monthly_est = dplyr::if_else(property_category == "Student Housing", round(r$typical_student_bed_rent), round(r$median_rent)),
        sale_price_est = round(r$median_sale),
        deposit_est = round(monthly_est * 0.85)
      )
      base_rows <- dplyr::bind_rows(osm_filled, base_rows)
    }
    if (!is.null(live_hits) && nrow(live_hits) > 0) {
      base_rows <- dplyr::bind_rows(live_hits |> dplyr::mutate(GEOID = r$GEOID), base_rows)
    }
    combined <- base_rows |> dplyr::mutate(county_name = r$county, city_name = r$city)
    origin_lookup <- stats::setNames(sprintf("%s, %s County, ID", r$city, r$county), r$GEOID)
  }

  combined <- combined |> dplyr::mutate(active_price = if (is_buy) sale_price_est else monthly_est)

  if (!identical(category, "All Properties")) {
    combined <- combined |> dplyr::filter(property_category == category)
  }

  if (nzchar(kw)) {
    combined <- combined |> dplyr::filter(
      grepl(kw, tolower(title), fixed = TRUE) |
      grepl(kw, tolower(address), fixed = TRUE) |
      grepl(kw, tolower(property_category), fixed = TRUE) |
      grepl(kw, tolower(summary_plain), fixed = TRUE) |
      grepl(kw, tolower(county_name), fixed = TRUE)
    )
  }

  if (isTRUE(strict_range)) {
    combined <- combined |> dplyr::filter(is.finite(active_price), active_price >= b_min, active_price <= b_max)
  }

  if (nrow(combined) == 0) {
    return(combined |> dplyr::mutate(ai_match_pct = integer(0), directions_url = character(0)))
  }

  scores <- purrr::map_int(seq_len(nrow(combined)), function(i) {
    row_i <- combined[i, ]
    pts <- 64
    if (identical(category, "All Properties") || identical(row_i$property_category, category)) pts <- pts + 18
    in_band <- is.finite(row_i$active_price) && row_i$active_price >= b_min && row_i$active_price <= b_max
    if (in_band) pts <- pts + 14 else pts <- pts - 20
    max(40L, min(99L, as.integer(round(pts))))
  })

  combined |>
    dplyr::mutate(
      ai_match_pct = scores,
      directions_url = purrr::pmap_chr(list(address, lat, lon, GEOID), function(ad, la, lo, g) {
        orig <- origin_lookup[[g]] %||% ad
        build_directions_url(ad, la, lo, origin = orig, mode = "driving")
      })
    ) |>
    dplyr::arrange(dplyr::desc(ai_match_pct), abs(active_price - b_mid))
}

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(
    version = 5, bg = "#05080f", fg = "#ffffff", primary = "#3b82f6",
    base_font = bslib::font_google("Inter"), heading_font = bslib::font_google("Plus Jakarta Sans")
  ),
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"), shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"), shiny::tags$link(rel = "stylesheet", href = "custom.css"), shiny::tags$link(rel = "stylesheet", href = "unified-fix.css"), shiny::tags$link(rel = "stylesheet", href = "final-polish.css"), shiny::tags$link(rel = "stylesheet", href = "split-layout.css"), shiny::tags$link(rel = "stylesheet", href = "mobile-scanner.css")
  ),
  shiny::div(
    class = "bbw-shell",
    shiny::div(
      class = "bbw-banner d-flex flex-wrap justify-content-between align-items-center gap-3",
      shiny::div(
        shiny::div(class = "fw-bold fs-4", shiny::icon("bolt", class = "me-2 text-info"), "Idaho Live Rent & Buy Property Scanner"),
        shiny::div(class = "bbw-banner-sub", "All 44 counties · Rent or Buy · Apartment complexes, houses & student housing · Direct complex links & directions.")
      ),
      shiny::div(
        class = "d-flex flex-wrap gap-2",
        shiny::actionButton("statewide_all_btn", "Scan All 44 Counties", icon = shiny::icon("globe"), class = "btn btn-sm btn-bbw-white"),
        shiny::actionButton("random_county_btn", "Random County", icon = shiny::icon("shuffle"), class = "btn btn-sm btn-bbw-blue"),
        shiny::actionButton("reset_filters_btn", "Reset Filters", icon = shiny::icon("sliders"), class = "btn btn-sm btn-bbw-outline"),
        shiny::actionButton("live_sync_btn", "Scan Live Feed", icon = shiny::icon("rotate"), class = "btn btn-sm btn-bbw-outline")
      )
    ),
    shiny::uiOutput("kpi_strip_ui"),
    shiny::div(
      class = "bbw-panel",
      shiny::div(
        class = "row g-2 align-items-end mb-2",
        shiny::column(12, md = 2,
          shiny::selectInput("market_mode", "Rent or Buy", choices = c("Rent" = "rent", "Buy" = "buy"), selected = "rent")
        ),
        shiny::column(12, md = 3,
          shiny::selectInput("statewide_geoid", "County or All Idaho", choices = county_choices_list(initial_df), selected = "16065")
        ),
        shiny::column(12, md = 2,
          shiny::selectInput("property_category", "Property Type", choices = c(
            "All Properties", "Apartment Complex", "House", "Student Housing", "Townhome / Condo"
          ), selected = "All Properties")
        ),
        shiny::column(12, md = 2,
          shiny::textInput("search_everything", "Scan Keyword", value = "", placeholder = "Complex, street, bed...")
        ),
        shiny::column(4, md = 1,
          shiny::numericInput("budget_min", "Min ($)", value = 400, min = 0, max = 2000000, step = 25)
        ),
        shiny::column(8, md = 2,
          shiny::sliderInput("budget_max", "Max ($)", min = 400, max = 2600, value = 950, step = 25, pre = "$")
        )
      ),
      shiny::div(
        class = "d-flex flex-wrap justify-content-between align-items-center gap-2 pt-2 border-top border-primary",
        shiny::div(
          class = "d-flex flex-wrap align-items-center gap-1",
          shiny::span(class = "small fw-bold me-1", "Quick Range:"),
          shiny::actionButton("band_400_650", "$400–$650", class = "btn btn-sm btn-bbw-outline"),
          shiny::actionButton("band_400_950", "$400–$950", class = "btn btn-sm btn-bbw-outline"),
          shiny::actionButton("band_400_1500", "$400–$1,500", class = "btn btn-sm btn-bbw-outline"),
          shiny::actionButton("band_400_2600", "$400–$2,600", class = "btn btn-sm btn-bbw-outline")
        ),
        shiny::checkboxInput("strict_budget_only", "Show ONLY properties within Min–Max range", value = FALSE)
      )
    ),
    shiny::div(
      class = "row g-3",
      shiny::column(12, lg = 7, shiny::uiOutput("ranked_options_list_ui")),
      shiny::column(12, lg = 5,
        shiny::div(
          class = "bbw-panel",
          shiny::div(class = "fw-bold mb-2", shiny::icon("map-location-dot", class = "me-1"), "Idaho Map & Selected Property"),
          leaflet::leafletOutput("statewide_map", height = "290px"),
          shiny::div(class = "mt-3", shiny::uiOutput("selected_inspector_ui"))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  selected_idx <- shiny::reactiveVal(1L)
  live_scan_trigger <- shiny::reactiveVal(0L)
  live_store <- shiny::reactiveValues()

  shiny::observeEvent(input$market_mode, {
    if (identical(input$market_mode, "buy")) {
      shiny::updateNumericInput(session, "budget_min", value = 150000, step = 10000)
      shiny::updateSliderInput(session, "budget_max", min = 100000, max = 1500000, value = 650000, step = 10000, pre = "$")
    } else {
      shiny::updateNumericInput(session, "budget_min", value = 400, step = 25)
      shiny::updateSliderInput(session, "budget_max", min = 400, max = 2600, value = 950, step = 25, pre = "$")
    }
    selected_idx(1L)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$live_sync_btn, {
    geoid <- input$statewide_geoid %||% "16065"
    mode_val <- input$market_mode %||% "rent"
    if (!identical(geoid, "ALL")) {
      cur_row <- dplyr::filter(initial_df, GEOID == geoid)
      city_nm <- if (nrow(cur_row) > 0) cur_row$city[1] else "Rexburg"
      lat_v <- if (nrow(cur_row) > 0) cur_row$center_lat[1] else 43.8260
      lon_v <- if (nrow(cur_row) > 0) cur_row$center_lon[1] else -111.7897
      b_max_val <- if (!is.null(input$budget_max) && is.finite(input$budget_max)) input$budget_max else 950
      rc_hits <- fetch_rentcast_live(city_nm, mode = mode_val, state_abbr = "ID", max_price = b_max_val * 1.15, limit = 12L)
      osm_hits <- fetch_osm_idaho_complexes(geoid, city_nm, lat_v, lon_v, limit = 12L)
      live_store[[paste(mode_val, geoid, sep = "_")]] <- list(rc = rc_hits, osm = osm_hits)
    }
    live_scan_trigger(live_scan_trigger() + 1L)
    selected_idx(1L)
  })

  shiny::observeEvent(input$statewide_all_btn, { shiny::updateSelectInput(session, "statewide_geoid", selected = "ALL"); selected_idx(1L) })
  shiny::observeEvent(input$random_county_btn, { shiny::updateSelectInput(session, "statewide_geoid", selected = sample(initial_df$GEOID, 1)); selected_idx(1L) })
  shiny::observeEvent(input$reset_filters_btn, {
    shiny::updateSelectInput(session, "market_mode", selected = "rent")
    shiny::updateSelectInput(session, "statewide_geoid", selected = "16065")
    shiny::updateSelectInput(session, "property_category", selected = "All Properties")
    shiny::updateTextInput(session, "search_everything", value = "")
    shiny::updateNumericInput(session, "budget_min", value = 400, step = 25)
    shiny::updateSliderInput(session, "budget_max", min = 400, max = 2600, value = 950, step = 25, pre = "$")
    shiny::updateCheckboxInput(session, "strict_budget_only", value = FALSE)
    selected_idx(1L)
  })
  shiny::observeEvent(input$band_400_650, { shiny::updateNumericInput(session, "budget_min", value = 400); shiny::updateSliderInput(session, "budget_max", value = 650); selected_idx(1L) }, ignoreInit = TRUE)
  shiny::observeEvent(input$band_400_950, { shiny::updateNumericInput(session, "budget_min", value = 400); shiny::updateSliderInput(session, "budget_max", value = 950); selected_idx(1L) }, ignoreInit = TRUE)
  shiny::observeEvent(input$band_400_1500, { shiny::updateNumericInput(session, "budget_min", value = 400); shiny::updateSliderInput(session, "budget_max", value = 1500); selected_idx(1L) }, ignoreInit = TRUE)
  shiny::observeEvent(input$band_400_2600, { shiny::updateNumericInput(session, "budget_min", value = 400); shiny::updateSliderInput(session, "budget_max", value = 2600); selected_idx(1L) }, ignoreInit = TRUE)
  shiny::observeEvent(list(input$statewide_geoid, input$property_category, input$search_everything, input$budget_min, input$budget_max, input$strict_budget_only), { selected_idx(1L) })

  current_options <- shiny::reactive({
    .scan <- live_scan_trigger()
    mode_val <- input$market_mode %||% "rent"
    geoid <- input$statewide_geoid %||% "16065"
    b_max_val <- if (!is.null(input$budget_max) && is.finite(input$budget_max)) input$budget_max else if (identical(mode_val, "buy")) 650000 else 950
    b_min_val <- if (!is.null(input$budget_min) && is.finite(input$budget_min)) input$budget_min else if (identical(mode_val, "buy")) 150000 else 400

    st_pair <- if (!identical(geoid, "ALL")) live_store[[paste(mode_val, geoid, sep = "_")]] else NULL

    get_statewide_options(
      df = initial_df, selected_geoid = geoid, market_mode = mode_val,
      budget_min = b_min_val, budget_max = b_max_val,
      strict_range = isTRUE(input$strict_budget_only),
      category = input$property_category %||% "All Properties",
      keyword = input$search_everything,
      live_hits = if (!is.null(st_pair)) st_pair$rc else NULL,
      osm_hits = if (!is.null(st_pair)) st_pair$osm else NULL
    )
  })

  output$kpi_strip_ui <- shiny::renderUI({
    opts <- current_options()
    mode_val <- input$market_mode %||% "rent"
    b_lo <- min(input$budget_min %||% 400, input$budget_max %||% 950)
    b_hi <- max(input$budget_min %||% 400, input$budget_max %||% 950)
    geoid <- input$statewide_geoid %||% "16065"
    scope_lbl <- if (identical(geoid, "ALL")) "All 44 Counties" else {
      cur_row <- dplyr::filter(initial_df, GEOID == geoid)
      if (nrow(cur_row) > 0) sprintf("%s (44 ID)", cur_row$county[1]) else "Madison (44 ID)"
    }
    rc_active <- nzchar(trimws(Sys.getenv("RENTCAST_API_KEY")))

    shiny::div(
      class = "bbw-kpi-row",
      shiny::div(class = "bbw-kpi", shiny::div(class = "bbw-kpi-lbl", "Mode & Scope"), shiny::div(class = "bbw-kpi-val", sprintf("%s · %s", toupper(mode_val), scope_lbl))),
      shiny::div(class = "bbw-kpi", shiny::div(class = "bbw-kpi-lbl", "Price Window"), shiny::div(class = "bbw-kpi-val", sprintf("$%s–$%s", format(b_lo, big.mark = ","), format(b_hi, big.mark = ",")))),
      shiny::div(class = "bbw-kpi", shiny::div(class = "bbw-kpi-lbl", "Matches"), shiny::div(class = "bbw-kpi-val", as.character(nrow(opts)))),
      shiny::div(class = "bbw-kpi", shiny::div(class = "bbw-kpi-lbl", "Live Scanner"), shiny::div(class = "bbw-kpi-val", if (rc_active) "RentCast + OSM Ready" else "OSM + 44-County Ready"))
    )
  })

  output$ranked_options_list_ui <- shiny::renderUI({
    opts <- current_options()
    mode_val <- input$market_mode %||% "rent"
    suffix_lbl <- if (identical(mode_val, "buy")) "" else "/mo"

    if (nrow(opts) == 0) {
      return(
        shiny::div(
          class = "bbw-panel",
          shiny::div(class = "fw-bold mb-1", "No properties match this filter right now"),
          shiny::p(class = "small mb-3", "Scan All 44 Counties, switch Property Type to All Properties, or reset filters."),
          shiny::div(
            class = "d-flex flex-wrap gap-2",
            shiny::actionButton("statewide_all_btn", "Scan All 44 Counties", icon = shiny::icon("globe"), class = "btn btn-sm btn-bbw-white"),
            shiny::actionButton("reset_filters_btn", "Reset Filters", icon = shiny::icon("rotate-left"), class = "btn btn-sm btn-bbw-outline")
          )
        )
      )
    }

    shown_opts <- head(opts, 30L)
    cur_i <- min(max(1L, selected_idx()), nrow(shown_opts))
    cards <- purrr::map(seq_len(nrow(shown_opts)), function(i) {
      it <- shown_opts[i, ]
      is_sel <- (i == cur_i)
      shiny::div(
        class = if (is_sel) "bbw-card is-pinned" else "bbw-card",
        shiny::div(
          class = "d-flex flex-wrap justify-content-between align-items-start gap-2",
          shiny::div(
            shiny::span(class = "bbw-pill-match me-1", sprintf("%d%% Match", it$ai_match_pct)),
            shiny::span(class = "bbw-pill-src me-1", it$source_badge),
            shiny::span(class = "badge bg-primary text-white", it$property_category),
            shiny::h6(class = "fw-bold text-white mt-2 mb-0", it$title),
            shiny::div(class = "small text-info mt-1", shiny::icon("location-dot", class = "me-1"), it$address),
            shiny::div(class = "small text-light opacity-75", it$area_label)
          ),
          shiny::div(
            class = "text-end",
            shiny::div(class = "bbw-price", sprintf("~$%s%s", format(round(it$active_price), big.mark = ","), suffix_lbl)),
            shiny::div(class = "small text-light opacity-75", if (identical(mode_val, "rent") && is.finite(it$deposit_est)) sprintf("Deposit: ~$%s", format(round(it$deposit_est), big.mark = ",")) else it$county_name)
          )
        ),
        shiny::p(class = "small text-white mt-2 mb-2", it$summary_plain),
        shiny::div(
          class = "d-flex flex-wrap gap-2",
          shiny::actionButton(sprintf("pick_row_%d", i), if (is_sel) "Pinned on Map" else "Inspect & Pin", class = if (is_sel) "btn btn-sm btn-bbw-white" else "btn btn-sm btn-bbw-outline"),
          shiny::tags$a(href = it$directions_url, target = "_blank", rel = "noopener noreferrer", class = "btn btn-sm btn-bbw-blue", shiny::icon("route"), " Directions"),
          format_official_site(if (!is.null(it$title) && nzchar(it$title)) it$title else if (!is.null(it$name) && nzchar(it$name)) it$name else "this place", it$direct_url)
        )
      )
    })
    shiny::tagList(cards)
  })

  purrr::walk(1:30, function(i) {
    shiny::observeEvent(input[[sprintf("pick_row_%d", i)]], { selected_idx(as.integer(i)) }, ignoreInit = TRUE)
  })

  output$selected_inspector_ui <- shiny::renderUI({
    opts <- head(current_options(), 30L)
    if (nrow(opts) == 0) return(NULL)
    cur_i <- min(max(1L, selected_idx()), nrow(opts))
    it <- opts[cur_i, ]
    mode_val <- input$market_mode %||% "rent"
    suffix_lbl <- if (identical(mode_val, "buy")) "" else "/mo"

    shiny::div(
      shiny::div(class = "d-flex justify-content-between align-items-center mb-1",
        shiny::strong(class = "text-white", it$title),
        shiny::span(class = "bbw-pill-match", sprintf("%d%% Match", it$ai_match_pct))
      ),
      shiny::div(class = "small text-info mb-2", it$address),
      shiny::div(class = "bbw-advisor mb-2", sprintf("Estimated ~$%s%s (%s) in %s County.", format(round(it$active_price), big.mark = ","), suffix_lbl, it$property_category, it$county_name)),
      shiny::div(class = "small text-white mb-1", shiny::strong(class = "text-info", "Details: "), it$details_plain),
      shiny::div(class = "small text-white mb-1", shiny::strong(class = "text-info", "Route & Area: "), it$schools_commute),
      shiny::div(class = "small text-white", shiny::strong(class = "text-info", "Tip: "), it$negotiate_plain)
    )
  })

  output$statewide_map <- leaflet::renderLeaflet({
    opts <- head(current_options(), 30L)
    geoid <- input$statewide_geoid %||% "16065"
    m <- leaflet::leaflet() |> leaflet::addTiles()

    if (nrow(opts) == 0) {
      if (identical(geoid, "ALL")) return(m |> leaflet::setView(lng = -114.7420, lat = 44.0682, zoom = 6))
      cur_row <- dplyr::filter(initial_df, GEOID == geoid)
      c_lat <- if (nrow(cur_row) > 0) cur_row$center_lat[1] else 43.8260
      c_lon <- if (nrow(cur_row) > 0) cur_row$center_lon[1] else -111.7897
      return(m |> leaflet::setView(lng = c_lon, lat = c_lat, zoom = 11))
    }

    cur_i <- min(max(1L, selected_idx()), nrow(opts))
    sel_row <- opts[cur_i, ]
    valid_pts <- opts |> dplyr::filter(is.finite(lat), is.finite(lon))
    if (nrow(valid_pts) > 0) {
      m <- m |> leaflet::addCircleMarkers(
        lng = valid_pts$lon, lat = valid_pts$lat,
        radius = ifelse(seq_len(nrow(valid_pts)) == cur_i, 11, 7),
        color = ifelse(seq_len(nrow(valid_pts)) == cur_i, "#ffffff", "#3b82f6"),
        fillOpacity = 0.9,
        label = sprintf("%s (~$%s)", valid_pts$title, format(round(valid_pts$active_price), big.mark = ","))
      )
      if (identical(geoid, "ALL")) {
        m <- m |> leaflet::setView(lng = -114.5, lat = 44.3, zoom = 6)
      } else if (is.finite(sel_row$lat) && is.finite(sel_row$lon)) {
        m <- m |> leaflet::setView(lng = sel_row$lon, lat = sel_row$lat, zoom = 12)
      }
    }
    m
  })
}

shiny::shinyApp(ui = ui, server = server)
