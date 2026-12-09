fetch_acs_with_fallback <- function(vars, year_primary = 2024L, year_fallback = 2023L) {
  for (yr in c(year_primary, year_fallback)) {
    for (attempt in 1:3) {
      res <- tryCatch(
        tidycensus::get_acs(
          geography = "county",
          state = "ID",
          variables = vars,
          year = yr,
          survey = "acs5",
          geometry = TRUE
        ),
        error = function(e) e
      )
      if (!inherits(res, "error")) {
        return(res)
      }
      Sys.sleep(2 * attempt)
    }
  }
  stop("Census API returned non-JSON/HTML across retry attempts.")
}
