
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

build_directions_url <- function(dest_label, lat = NA_real_, lon = NA_real_, origin = "", mode = "driving") {
  dest_param <- if (is.finite(lat) && is.finite(lon)) {
    sprintf("%.6f,%.6f", lat, lon)
  } else {
    dest_label
  }
  q <- paste0(
    "https://www.google.com/maps/dir/?api=1",
    "&destination=", utils::URLencode(dest_param, reserved = TRUE),
    "&travelmode=", utils::URLencode(mode, reserved = TRUE)
  )
  if (nzchar(trimws(origin))) {
    q <- paste0(q, "&origin=", utils::URLencode(trimws(origin), reserved = TRUE))
  }
  q
}

fetch_osm_idaho_complexes <- function(geoid, city_name, lat, lon, limit = 12L) {
  if (!is.finite(lat) || !is.finite(lon)) return(NULL)
  dir.create("cache/live_feed", recursive = TRUE, showWarnings = FALSE)
  cache_file <- file.path("cache/live_feed", sprintf("osm_complexes_%s.rds", geoid))
  if (file.exists(cache_file)) {
    age_hrs <- as.numeric(difftime(Sys.time(), file.info(cache_file)$mtime, units = "hours"))
    if (is.finite(age_hrs) && age_hrs < 12) {
      cached <- tryCatch(readRDS(cache_file), error = function(e) NULL)
      if (!is.null(cached) && nrow(cached) > 0) return(cached)
    }
  }

  query_str <- sprintf(
    "[out:json][timeout:3];(nwr[\"building\"~\"apartments|residential|dormitory|terrace|house\"][\"name\"](around:12000,%.5f,%.5f);nwr[\"amenity\"=\"student_accommodation\"][\"name\"](around:12000,%.5f,%.5f););out center %d;",
    lat, lon, lat, lon, as.integer(limit) * 2L
  )

  parsed <- tryCatch({
    req <- httr2::request("https://overpass-api.de/api/interpreter") |>
      httr2::req_user_agent("IdahoLivePropertyScanner/3.1") |>
      httr2::req_body_form(data = query_str) |>
      httr2::req_timeout(3)
    resp <- httr2::req_perform(req)
    if (httr2::resp_status(resp) != 200L) return(NULL)
    jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)
  }, error = function(e) NULL)

  els <- if (!is.null(parsed) && !is.null(parsed$elements)) parsed$elements else list()
  if (length(els) == 0) return(NULL)

  rows <- list()
  for (el in els) {
    tags <- el$tags
    if (is.null(tags) || is.null(tags$name) || !nzchar(trimws(tags$name))) next
    p_lat <- if (!is.null(el$lat)) as.numeric(el$lat) else if (!is.null(el$center$lat)) as.numeric(el$center$lat) else lat
    p_lon <- if (!is.null(el$lon)) as.numeric(el$lon) else if (!is.null(el$center$lon)) as.numeric(el$center$lon) else lon
    street <- if (!is.null(tags$`addr:street`)) trimws(tags$`addr:street`) else ""
    housenr <- if (!is.null(tags$`addr:housenumber`)) trimws(tags$`addr:housenumber`) else ""
    addr_line <- trimws(paste(housenr, street))
    full_addr <- if (nzchar(addr_line)) sprintf("%s, %s, ID", addr_line, city_name) else sprintf("%s, %s, ID", trimws(tags$name), city_name)

    raw_site <- if (!is.null(tags$website)) trimws(tags$website)
      else if (!is.null(tags$`contact:website`)) trimws(tags$`contact:website`)
      else ""
    if (nzchar(raw_site) && !grepl("^https?://", raw_site, ignore.case = TRUE)) {
      raw_site <- paste0("https://", raw_site)
    }

    is_stud <- identical(tags$amenity, "student_accommodation") || grepl("student|campus|university|college|dorm", tags$name, ignore.case = TRUE)
    is_house <- grepl("house|home|cottage|townhome|townhouse", tags$name, ignore.case = TRUE) || identical(tags$building, "house")
    cat_type <- if (is_stud) "Student Housing" else if (is_house) "House" else "Apartment Complex"

    rows[[length(rows) + 1L]] <- tibble::tibble(
      title = trimws(tags$name),
      address = full_addr,
      area_label = sprintf("%s, ID · %s", city_name, cat_type),
      property_category = cat_type,
      household_fit = if (is_stud) "Single Student" else if (is_house) "Family with Kids" else "Non-Student Adult",
      monthly_est = NA_real_,
      sale_price_est = NA_real_,
      deposit_est = NA_real_,
      lat = p_lat,
      lon = p_lon,
      source_badge = if (nzchar(raw_site)) "OSM Complex Site" else "Live OSM Complex",
      direct_url = if (nzchar(raw_site)) raw_site else "",
      link_label = if (nzchar(raw_site)) "Complex Website" else "Pin & Address",
      summary_plain = sprintf("Mapped %s in %s at %s.", tolower(cat_type), city_name, full_addr),
      details_plain = if (nzchar(raw_site)) sprintf("Direct complex site: %s", raw_site) else "Verify floor plans, pricing, and availability directly with property management.",
      schools_commute = sprintf("Use Directions for live route from %s.", full_addr),
      negotiate_plain = "Ask about current availability, move-in specials, parking, and lease or purchase terms."
    )
    if (length(rows) >= as.integer(limit)) break
  }

  if (length(rows) == 0) return(NULL)
  out <- dplyr::bind_rows(rows) |> dplyr::distinct(title, .keep_all = TRUE)
  tryCatch(saveRDS(out, cache_file), error = function(e) NULL)
  out
}

fetch_rentcast_live <- function(
  city_name,
  mode = c("rent", "buy"),
  state_abbr = "ID",
  max_price = NULL,
  limit = 12L,
  api_key = Sys.getenv("RENTCAST_API_KEY")
) {
  mode <- match.arg(mode)
  if (!nzchar(trimws(api_key))) return(NULL)
  clean_city <- trimws(strsplit(city_name, "/")[[1]][1])
  endpoint <- if (identical(mode, "buy")) {
    "https://api.rentcast.io/v1/listings/sale"
  } else {
    "https://api.rentcast.io/v1/listings/rental/long-term"
  }

  res <- tryCatch({
    req <- httr2::request(endpoint) |>
      httr2::req_headers("X-Api-Key" = api_key, "Accept" = "application/json") |>
      httr2::req_url_query(city = clean_city, state = state_abbr, status = "Active", limit = as.integer(limit)) |>
      httr2::req_timeout(3)

    if (!is.null(max_price) && is.finite(max_price)) {
      req <- httr2::req_url_query(req, price = sprintf("*:%d", as.integer(round(max_price))))
    }

    resp <- httr2::req_perform(req)
    if (httr2::resp_status(resp) != 200L) return(NULL)
    parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp), flatten = TRUE)
    if (is.null(parsed) || length(parsed) == 0) return(NULL)
    as.data.frame(parsed, stringsAsFactors = FALSE)
  }, error = function(e) NULL)

  if (is.null(res) || nrow(res) == 0) return(NULL)

  get_col <- function(df, col_name, default_val) {
    if (col_name %in% names(df)) df[[col_name]] else rep(default_val, nrow(df))
  }

  addr_vec <- as.character(get_col(res, "formattedAddress", ""))
  price_vec <- suppressWarnings(as.numeric(get_col(res, "price", NA_real_)))
  beds_vec <- suppressWarnings(as.integer(get_col(res, "bedrooms", NA_integer_)))
  baths_vec <- suppressWarnings(as.numeric(get_col(res, "bathrooms", NA_real_)))
  lat_vec <- suppressWarnings(as.numeric(get_col(res, "latitude", NA_real_)))
  lon_vec <- suppressWarnings(as.numeric(get_col(res, "longitude", NA_real_)))
  ptype_vec <- as.character(get_col(res, "propertyType", "Residential"))
  url_vec <- as.character(get_col(res, "url", ""))
  agent_site_vec <- as.character(get_col(res, "listingAgent.website", ""))
  office_site_vec <- as.character(get_col(res, "listingOffice.website", ""))

  valid_rows <- which(nzchar(trimws(addr_vec)) & is.finite(price_vec) & price_vec > 0)
  if (length(valid_rows) == 0) return(NULL)
  valid_rows <- head(valid_rows, as.integer(limit))

  chosen_url <- purrr::pmap_chr(
    list(url_vec[valid_rows], agent_site_vec[valid_rows], office_site_vec[valid_rows], addr_vec[valid_rows], lat_vec[valid_rows], lon_vec[valid_rows]),
    function(u1, u2, u3, ad, la, lo) {
      for (cand in c(u1, u2, u3)) {
        if (!is.na(cand) && nzchar(trimws(cand)) && grepl("^https?://", trimws(cand))) {
          return(trimws(cand))
        }
      }
      build_directions_url(ad, la, lo)
    }
  )

  cat_vec <- dplyr::case_when(
    grepl("Apartment|Multi-Family", ptype_vec[valid_rows], ignore.case = TRUE) ~ "Apartment Complex",
    grepl("Single Family", ptype_vec[valid_rows], ignore.case = TRUE) ~ "House",
    grepl("Townhouse|Condo", ptype_vec[valid_rows], ignore.case = TRUE) ~ "Townhome / Condo",
    TRUE ~ "House"
  )

  tibble::tibble(
    title = addr_vec[valid_rows],
    address = addr_vec[valid_rows],
    area_label = sprintf("%s, %s · %s", clean_city, state_abbr, ptype_vec[valid_rows]),
    property_category = cat_vec,
    household_fit = dplyr::if_else(!is.na(beds_vec[valid_rows]) & beds_vec[valid_rows] >= 3L, "Family with Kids", "Non-Student Adult"),
    monthly_est = if (identical(mode, "rent")) round(price_vec[valid_rows]) else NA_real_,
    sale_price_est = if (identical(mode, "buy")) round(price_vec[valid_rows]) else NA_real_,
    deposit_est = if (identical(mode, "rent")) round(price_vec[valid_rows]) else NA_real_,
    lat = lat_vec[valid_rows],
    lon = lon_vec[valid_rows],
    source_badge = if (identical(mode, "buy")) "Live For Sale" else "Live For Rent",
    direct_url = chosen_url,
    link_label = "Property / Complex Page",
    summary_plain = sprintf(
      "Active %s listing at $%s (%s bed / %s bath) in %s.",
      if (identical(mode, "buy")) "sale" else "rental",
      format(round(price_vec[valid_rows]), big.mark = ","),
      ifelse(is.na(beds_vec[valid_rows]), "?", as.character(beds_vec[valid_rows])),
      ifelse(is.na(baths_vec[valid_rows]), "?", as.character(baths_vec[valid_rows])),
      clean_city
    ),
    details_plain = sprintf("Property type: %s · Status: Active.", ptype_vec[valid_rows]),
    schools_commute = sprintf("Check route & commute from %s.", addr_vec[valid_rows]),
    negotiate_plain = if (identical(mode, "buy")) "Check HOA dues, days on market, and seller concessions." else "Ask about move-in specials, deposit terms, and lease length."
  )
}
