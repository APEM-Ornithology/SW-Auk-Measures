
# -----------------------------
# 3. Annual allocation functions
# -----------------------------

make_annual_allocation_output <- function(year, projects, annual_allocation, annual_requirement) {
  tibble(
    year = year,
    project = projects,
    requirement = as.numeric(annual_requirement[projects]),
    annual_realised_benefit = as.numeric(annual_allocation[projects]),
    annual_compensation_debt = pmax(as.numeric(annual_requirement[projects] - annual_allocation[projects]), 0),
    annual_compensation_surplus = pmax(as.numeric(annual_allocation[projects] - annual_requirement[projects]), 0),
    annual_requirement_met = as.numeric(annual_allocation[projects]) >= as.numeric(annual_requirement[projects])
  )
}

add_cumulative_tracking <- function(allocation_df) {
  allocation_df %>%
    arrange(project, year) %>%
    group_by(project) %>%
    mutate(
      model_year_index = row_number(),
      cumulative_realised_benefit = cumsum(annual_realised_benefit),
      cumulative_requirement = cumsum(requirement),
      cumulative_compensation_debt = pmax(cumulative_requirement - cumulative_realised_benefit, 0),
      cumulative_compensation_surplus = pmax(cumulative_realised_benefit - cumulative_requirement, 0),
      cumulative_requirement_met = cumulative_realised_benefit >= cumulative_requirement
    ) %>%
    ungroup()
}

split_surplus <- function(pool, targets, annual_allocation) {
  targets <- targets[!is.na(targets)]
  if (pool > 1e-9 && length(targets) > 0) {
    annual_allocation[targets] <- annual_allocation[targets] + pool / length(targets)
  }
  annual_allocation
}

allocate_pool_by_ratio <- function(pool, targets, remaining_need, annual_allocation, mode = c("weighted", "equal")) {
  mode <- match.arg(mode)
  if (pool <= 1e-9 || length(targets) == 0) return(list(allocation = annual_allocation, pool = pool))
  
  if (mode == "weighted") {
    weights <- remaining_need[targets]
    weights <- weights / sum(weights, na.rm = TRUE)
  } else {
    weights <- stats::setNames(rep(1 / length(targets), length(targets)), targets)
  }
  
  proposed <- pool * weights
  actual <- pmin(proposed, remaining_need[targets])
  annual_allocation[targets] <- annual_allocation[targets] + actual
  pool <- pool - sum(actual)
  list(allocation = annual_allocation, pool = pool)
}


allocate_eligible_annual <- function(site_year, requirements_df, primary_mode = c("weighted", "equal")) {
  primary_mode <- match.arg(primary_mode)
  requirements_df <- requirements_df %>% mutate(requirement = coalesce(as.numeric(requirement), 0))
  projects <- requirements_df$project
  active_projects <- requirements_df %>% filter(requirement > 0) %>% pull(project)
  annual_requirement <- stats::setNames(requirements_df$requirement, projects)
  out <- list(); k <- 1
  site_year <- site_year %>% arrange(year, site)
  years <- sort(unique(site_year$year))
  
  for (yr in years) {
    year_rows <- site_year %>% filter(year == yr)
    annual_allocation <- stats::setNames(rep(0, length(projects)), projects)
    
    for (i in seq_len(nrow(year_rows))) {
      pool <- year_rows$annual_available_site_benefit[i]
      if (pool <= 1e-9) next
      
      eligible <- intersect(year_rows$eligible_projects[[i]], active_projects)
      if (length(eligible) == 0) next
      
      while (pool > 1e-9) {
        remaining_need <- pmax(annual_requirement - annual_allocation, 0)
        eligible_with_need <- eligible[remaining_need[eligible] > 1e-9]
        
        if (length(eligible_with_need) > 0) {
          result <- allocate_pool_by_ratio(pool, eligible_with_need, remaining_need, annual_allocation, primary_mode)
          annual_allocation <- result$allocation
          pool <- result$pool
        } else {
          # Surplus from this site is split between this site's eligible active projects.
          annual_allocation <- split_surplus(pool, eligible, annual_allocation)
          pool <- 0
        }
      }
    }
    
    out[[k]] <- make_annual_allocation_output(yr, projects, annual_allocation, annual_requirement)
    k <- k + 1
  }
  
  bind_rows(out) %>% add_cumulative_tracking()
}

allocate_all_projects_annual <- function(site_year, requirements_df, primary_mode = c("weighted", "equal")) {
  primary_mode <- match.arg(primary_mode)
  requirements_df <- requirements_df %>% mutate(requirement = coalesce(as.numeric(requirement), 0))
  projects <- requirements_df$project
  active_projects <- requirements_df %>% filter(requirement > 0) %>% pull(project)
  annual_requirement <- stats::setNames(requirements_df$requirement, projects)
  out <- list(); k <- 1
  
  annual_benefit_pool <- site_year %>%
    group_by(year) %>%
    summarise(annual_available_site_benefit = sum(annual_available_site_benefit, na.rm = TRUE), .groups = "drop") %>%
    arrange(year)
  
  for (i in seq_len(nrow(annual_benefit_pool))) {
    yr <- annual_benefit_pool$year[i]
    pool <- annual_benefit_pool$annual_available_site_benefit[i]
    annual_allocation <- stats::setNames(rep(0, length(projects)), projects)
    
    while (pool > 1e-9 && length(active_projects) > 0) {
      remaining_need <- pmax(annual_requirement - annual_allocation, 0)
      active_with_need <- active_projects[remaining_need[active_projects] > 1e-9]
      
      if (length(active_with_need) > 0) {
        result <- allocate_pool_by_ratio(pool, active_with_need, remaining_need, annual_allocation, primary_mode)
        annual_allocation <- result$allocation
        pool <- result$pool
      } else {
        # All active projects have met annual requirements; surplus split between all active projects.
        annual_allocation <- split_surplus(pool, active_projects, annual_allocation)
        pool <- 0
      }
    }
    
    out[[k]] <- make_annual_allocation_output(yr, projects, annual_allocation, annual_requirement)
    k <- k + 1
  }
  
  bind_rows(out) %>% add_cumulative_tracking()
}

allocate_manual_annual <- function(site_year, requirements_df) {
  requirements_df <- requirements_df %>% mutate(requirement = coalesce(as.numeric(requirement), 0))
  projects <- requirements_df$project
  active_projects <- requirements_df %>% filter(requirement > 0) %>% pull(project)
  annual_requirement <- stats::setNames(requirements_df$requirement, projects)
  out <- list(); k <- 1
  site_year <- site_year %>% arrange(year, site)
  years <- sort(unique(site_year$year))
  
  for (yr in years) {
    year_rows <- site_year %>% filter(year == yr)
    annual_allocation <- stats::setNames(rep(0, length(projects)), projects)
    
    for (i in seq_len(nrow(year_rows))) {
      benefit <- year_rows$annual_available_site_benefit[i]
      if (benefit <= 1e-9) next
      
      alloc <- year_rows$allocation_vector[[i]]
      alloc <- alloc[names(alloc) %in% active_projects]
      if (length(alloc) == 0) next
      
      proposed <- benefit * as.numeric(alloc)
      names(proposed) <- names(alloc)
      surplus_pool <- 0
      
      for (prj in names(proposed)) {
        remaining_need <- max(annual_requirement[prj] - annual_allocation[prj], 0)
        if (remaining_need > 1e-9) {
          actual <- min(proposed[prj], remaining_need)
          annual_allocation[prj] <- annual_allocation[prj] + actual
          surplus_pool <- surplus_pool + max(proposed[prj] - actual, 0)
        } else {
          surplus_pool <- surplus_pool + proposed[prj]
        }
      }
      
      manual_targets <- names(alloc)
      remaining_need <- pmax(annual_requirement - annual_allocation, 0)
      manual_targets_with_need <- manual_targets[remaining_need[manual_targets] > 1e-9]
      while (surplus_pool > 1e-9 && length(manual_targets) > 0) {
        if (length(manual_targets_with_need) > 0) {
          result <- allocate_pool_by_ratio(surplus_pool, manual_targets_with_need, remaining_need, annual_allocation, "equal")
          annual_allocation <- result$allocation
          surplus_pool <- result$pool
          remaining_need <- pmax(annual_requirement - annual_allocation, 0)
          manual_targets_with_need <- manual_targets[remaining_need[manual_targets] > 1e-9]
        } else {
          annual_allocation <- split_surplus(surplus_pool, manual_targets, annual_allocation)
          surplus_pool <- 0
        }
      }
    }
    
    out[[k]] <- make_annual_allocation_output(yr, projects, annual_allocation, annual_requirement)
    k <- k + 1
  }
  
  bind_rows(out) %>% add_cumulative_tracking()
}

enforce_annual_allocation_output <- function(allocation_df, requirements_df) {
  if (nrow(allocation_df) == 0) return(allocation_df)
  requirements_df <- requirements_df %>%
    mutate(project = as.character(project), requirement = coalesce(as.numeric(requirement), 0)) %>%
    distinct(project, .keep_all = TRUE)
  
  allocation_df %>%
    mutate(project = as.character(project)) %>%
    select(-any_of("requirement")) %>%
    left_join(requirements_df, by = "project") %>%
    mutate(
      requirement = coalesce(requirement, 0),
      annual_realised_benefit = ifelse(requirement <= 0, 0, annual_realised_benefit),
      annual_compensation_debt = pmax(requirement - annual_realised_benefit, 0),
      annual_compensation_surplus = pmax(annual_realised_benefit - requirement, 0),
      annual_requirement_met = annual_realised_benefit >= requirement
    ) %>%
    select(-any_of(c("model_year_index", "cumulative_realised_benefit", "cumulative_requirement", "cumulative_compensation_debt", "cumulative_compensation_surplus", "cumulative_requirement_met"))) %>%
    add_cumulative_tracking()
}
