# -----------------------------
# 1. Embedded data
# -----------------------------

colonies_raw <- tibble::tribble(
  ~site, ~historical_peak_ind, ~current_pop_ind, ~default_current_prod, ~project_group,
  "Tresungers Point",                67,    38,    NA,   "Five Estuaries / Rampion 2",
  "North Cornwall 2",               134,    38,  0.01,   "ODOW / Five Estuaries / Rampion 2",
  "Lye Rock",                       124,     0,    NA,   "Five Estuaries / Rampion 2",
  "Berry Head",                    1793,   774,  0.16,   "ODOW",
  "Cow and Calf",                  1308,   760,  0.11,   "ODOW",
  "Gulland Rock",                  1176,   580,  0.11,   "ODOW",
  "The Mouls",                      732,   678,  0.00,   "ODOW",
  "Ore Stone",                      339,    90,  0.11,   "ODOW",
  "North Cliffs 3",                 172,   172,  0.06,   "ODOW",
  "North Cornwall 3",               112,   108,  0.31,   "ODOW / North Falls",
  "Wringapeak",                     912,   530,    NA,   "North Falls",
  "Lynton 1&2",                     361,   240,    NA,   "Five Estuaries",
  "Gull Rock (Falmouth)",           309,   286,    NA,   "North Falls",
  "North Cliffs 1",                 154,   102,    NA,   "North Falls",
  "Seal Hole to Trevaunance",       122,    55,    NA,   "North Falls",
  "Highveer Point",                  53,    21,    NA,   "Five Estuaries",
  "Carters Rocks",                   47,  5.96,    NA,   "Five Estuaries",
  "St Agnes Head to Newdowns Head",  10,    10,    NA,   "North Falls",
  "Rillage Point to Ramsay Beach",    0,     0,    NA,   "North Falls"
)

site_locations <- tibble::tribble(
  ~site, ~lat, ~lon, ~location_note,
  "Tresungers Point",                 50.5961, -4.8147, "Approximate headland location",
  "North Cornwall 2",                 50.5500, -4.9200, "Approximate north Cornwall colony area",
  "Lye Rock",                         50.5700, -4.8800, "Approximate north Cornwall coastal location",
  "Berry Head",                       50.3961, -3.4893, "Berry Head headland",
  "Cow and Calf",                     50.4050, -3.5050, "Approximate Torbay / Devon coastal location",
  "Gulland Rock",                     50.5717, -4.9956, "Gulland Rock / Gulland Island",
  "The Mouls",                        50.5920, -4.9140, "Approximate offshore island near The Rumps",
  "Ore Stone",                        50.4560, -3.4750, "Approximate Ore Stone / Torbay location",
  "North Cliffs 3",                   50.2400, -5.3950, "Approximate North Cliffs coastal location",
  "North Cornwall 3",                 50.5850, -4.9300, "Approximate north Cornwall colony area",
  "Wringapeak",                       50.9950, -4.5250, "Approximate north Devon coastal location",
  "Lynton 1&2",                       51.2350, -3.8350, "Approximate Lynton coastal location",
  "Gull Rock (Falmouth)",             50.1420, -5.0200, "Approximate Falmouth Bay location",
  "North Cliffs 1",                   50.2350, -5.3800, "Approximate North Cliffs coastal location",
  "Seal Hole to Trevaunance",         50.3150, -5.2050, "Approximate St Agnes / Trevaunance location",
  "Highveer Point",                   50.5850, -4.6400, "Approximate north Cornwall coastal location",
  "Carters Rocks",                    50.2450, -4.7900, "Approximate south Cornwall coastal location",
  "St Agnes Head to Newdowns Head",   50.3120, -5.2400, "Approximate St Agnes Head location",
  "Rillage Point to Ramsay Beach",    51.2150, -4.1100, "Approximate north Devon coastal location"
)

# User-facing requirements are breeding pairs per annum.
# Internal rollout unit = additional fledglings per annum.
project_requirements_default <- tibble::tribble(
  ~project, ~design_requirement, ~success_requirement,
  "ODOW", 3326.4, 1605.8,
  "NF",     80.0,   54.0,
  "VE",     55.82,  55.82,
  "R2",     55.42,  55.42,
  "DBD",      NA,     NA
)
project_codes <- project_requirements_default$project

project_lookup <- tibble::tribble(
  ~project, ~project_name, ~project_display,
  "ODOW", "Outer Dowsing", "Outer Dowsing (ODOW)",
  "NF",   "North Falls",   "North Falls (NF)",
  "VE",   "Five Estuaries", "Five Estuaries (VE)",
  "R2",   "Rampion 2",      "Rampion 2 (R2)",
  "DBD",  "Dogger Bank D",  "Dogger Bank D (DBD)"
)

project_label <- function(project) {
  out <- project_lookup$project_display[match(project, project_lookup$project)]
  ifelse(is.na(out), project, out)
}

project_choices_named <- stats::setNames(project_lookup$project, project_lookup$project_display)

project_codes_from_group <- function(project_group) {
  out <- character(0)
  if (is.na(project_group) || !nzchar(project_group)) return(out)
  if (grepl("ODOW", project_group, ignore.case = TRUE)) out <- c(out, "ODOW")
  if (grepl("North Falls", project_group, ignore.case = TRUE)) out <- c(out, "NF")
  if (grepl("Five Estuaries", project_group, ignore.case = TRUE)) out <- c(out, "VE")
  if (grepl("Rampion 2", project_group, ignore.case = TRUE)) out <- c(out, "R2")
  if (grepl("DBD|Dogger Bank", project_group, ignore.case = TRUE)) out <- c(out, "DBD")
  unique(out)
}

project_site_eligibility_default <- colonies_raw %>%
  rowwise() %>%
  mutate(project = list(project_codes_from_group(project_group))) %>%
  ungroup() %>%
  select(site, project) %>%
  tidyr::unnest(project, keep_empty = FALSE) %>%
  select(project, site) %>%
  distinct()