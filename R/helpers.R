# -----------------------------
# 2. Helper functions
# -----------------------------

safe_input <- function(input, id, default) {
  val <- input[[id]]
  if (is.null(val) || length(val) == 0) return(default)
  if (length(val) == 1 && is.na(val)) return(default)
  val
}

make_id <- function(x) gsub("[^A-Za-z0-9_]", "_", x)

benefit_unit_label <- function(unit) {
  switch(
    unit,
    breeding_adults = "Additional breeding adults",
    fledglings = "Additional fledglings",
    adult_pairs = "Adult-pair equivalent benefit",
    "Benefit"
  )
}

convert_fledglings_to_selected_unit <- function(x, unit, fledglings_per_pair, survival_to_adulthood = 0.337) {
  switch(
    unit,
    breeding_adults = x * survival_to_adulthood,
    fledglings = x,
    adult_pairs = x / fledglings_per_pair,
    x
  )
}

convert_pairs_to_selected_unit <- function(x, unit, fledglings_per_pair, survival_to_adulthood = 0.337) {
  convert_fledglings_to_selected_unit(
    x = x * fledglings_per_pair,
    unit = unit,
    fledglings_per_pair = fledglings_per_pair,
    survival_to_adulthood = survival_to_adulthood
  )
}

realisation_fraction <- function(year, implementation_year, lag_years, ramp_years) {
  benefit_start_year <- implementation_year + lag_years
  ifelse(year < benefit_start_year, 0, pmin(1, (year - benefit_start_year + 1) / ramp_years))
}

default_project_allocation <- function(project_group) {
  allocation <- stats::setNames(rep(0, length(project_codes)), project_codes)
  eligible <- intersect(project_codes_from_group(project_group), project_codes)
  if (length(eligible) == 0 && "ODOW" %in% names(allocation)) eligible <- "ODOW"
  allocation[eligible] <- 1
  allocation / sum(allocation, na.rm = TRUE) * 100
}

calculate_benefits <- function(data, pair_divisor = 1.5, fledglings_per_adult_pair = 0.672) {
  data %>%
    mutate(
      historical_peak_pairs = historical_peak_ind / pair_divisor,
      current_pairs = current_ind / pair_divisor,
      future_pairs = future_ind / pair_divisor,
      current_fledglings = current_pairs * current_productivity,
      future_fledglings = future_pairs * future_productivity,
      total_benefit_fledglings = future_fledglings - current_fledglings,
      productivity_component_fledglings = current_pairs * (future_productivity - current_productivity),
      population_component_fledglings = (future_pairs - current_pairs) * future_productivity,
      adult_pair_equivalent_benefit = total_benefit_fledglings / fledglings_per_adult_pair,
      population_gain_ind = future_ind - current_ind,
      population_gain_pairs = future_pairs - current_pairs,
      current_status = current_pairs * current_productivity,
      future_status = future_pairs * future_productivity
    )
}
