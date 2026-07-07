
# -----------------------------
# 5. Server
# -----------------------------

server <- function(input, output, session) {
  observeEvent(input$select_all, { updateSelectizeInput(session, "selected_sites", selected = colonies_raw$site) })
  observeEvent(input$select_odow, { updateSelectizeInput(session, "selected_sites", selected = colonies_raw %>% filter(grepl("ODOW", project_group)) %>% pull(site)) })
  observeEvent(input$clear_sites, { updateSelectizeInput(session, "selected_sites", selected = character(0)) })
  
  selected_colonies <- reactive({ colonies_raw %>% filter(site %in% input$selected_sites) })
  
  project_requirements_current <- reactive({
    tibble(
      project = project_codes,
      design_requirement = sapply(project_codes, function(p) safe_input(input, paste0("req_design_", p), project_requirements_default$design_requirement[project_requirements_default$project == p])),
      success_requirement = sapply(project_codes, function(p) safe_input(input, paste0("req_success_", p), project_requirements_default$success_requirement[project_requirements_default$project == p]))
    ) %>%
      mutate(project = as.character(project), design_requirement_calc = coalesce(as.numeric(design_requirement), 0), success_requirement_calc = coalesce(as.numeric(success_requirement), 0), design_percent_of_total = ifelse(sum(design_requirement_calc, na.rm = TRUE) > 0, design_requirement_calc / sum(design_requirement_calc, na.rm = TRUE) * 100, 0))
  })
  
  lapply(project_codes, function(prj) {
    local({
      prj_local <- prj
      output[[paste0("req_equiv_", prj_local)]] <- renderUI({
        design_pairs <- coalesce(as.numeric(safe_input(input, paste0("req_design_", prj_local), project_requirements_default$design_requirement[project_requirements_default$project == prj_local])), 0)
        success_pairs <- coalesce(as.numeric(safe_input(input, paste0("req_success_", prj_local), project_requirements_default$success_requirement[project_requirements_default$project == prj_local])), 0)
        design_fledglings <- design_pairs * input$fledglings_per_pair
        success_fledglings <- success_pairs * input$fledglings_per_pair
        design_adults <- design_fledglings * input$survival_to_adulthood
        success_adults <- success_fledglings * input$survival_to_adulthood
        div(class = "req-equivalent-note", tags$hr(), tags$div(tags$strong("Design equivalent per annum: "), paste0(comma(round(design_fledglings, 1)), " fledglings; ", comma(round(design_adults, 1)), " breeding adults")), tags$div(tags$strong("Success equivalent per annum: "), paste0(comma(round(success_fledglings, 1)), " fledglings; ", comma(round(success_adults, 1)), " breeding adults")))
      })
    })
  })
  
  output$project_requirements_table <- renderDT({
    req_current <- project_requirements_current()
    unit_label <- benefit_unit_label(input$benefit_units)
    req <- req_current %>% mutate(design_selected_unit = convert_pairs_to_selected_unit(design_requirement_calc, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), success_selected_unit = convert_pairs_to_selected_unit(success_requirement_calc, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood)) %>% transmute(Project = project_label(project), `Design req., breeding pairs / yr` = round(design_requirement_calc, 2), `Success req., breeding pairs / yr` = round(success_requirement_calc, 2), !!paste0("Design req., ", unit_label, " / yr") := round(design_selected_unit, 1), !!paste0("Success req., ", unit_label, " / yr") := round(success_selected_unit, 1), `% of total design requirement` = round(design_percent_of_total, 2))
    total_row <- tibble(Project = "Total", `Design req., breeding pairs / yr` = round(sum(req_current$design_requirement_calc, na.rm = TRUE), 2), `Success req., breeding pairs / yr` = round(sum(req_current$success_requirement_calc, na.rm = TRUE), 2), !!paste0("Design req., ", unit_label, " / yr") := round(convert_pairs_to_selected_unit(sum(req_current$design_requirement_calc, na.rm = TRUE), input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), 1), !!paste0("Success req., ", unit_label, " / yr") := round(convert_pairs_to_selected_unit(sum(req_current$success_requirement_calc, na.rm = TRUE), input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), 1), `% of total design requirement` = 100)
    datatable(bind_rows(req, total_row), rownames = FALSE, options = list(dom = "t", pageLength = 20, scrollX = TRUE))
  })
  
  observeEvent(input$apply_default_future_prod, {
    dat <- selected_colonies()
    if (nrow(dat) == 0) return(NULL)
    for (i in seq_len(nrow(dat))) updateSliderInput(session, inputId = paste0("future_prod_", make_id(dat$site[i])), value = input$default_target_prod)
  })
  
  output$colony_editor <- renderUI({
    dat <- selected_colonies()
    if (nrow(dat) == 0) return(div(class = "alert alert-warning", "No colonies selected."))
    panels <- lapply(seq_len(nrow(dat)), function(i) {
      site <- dat$site[i]
      id <- make_id(site)
      hist_ind <- dat$historical_peak_ind[i]
      current_ind <- dat$current_pop_ind[i]
      current_prod <- ifelse(is.na(dat$default_current_prod[i]), input$default_prod, dat$default_current_prod[i])
      max_future <- max(hist_ind * 1.25, current_ind * 1.25, 10)
      accordion_panel(title = site, layout_columns(col_widths = c(6, 6), card(card_header("Current status"), div(class = "section-label", "Editable baseline"), numericInput(paste0("current_ind_", id), "Current colony count, individuals", value = current_ind, min = 0, step = 1), numericInput(paste0("current_prod_", id), "Current productivity", value = current_prod, min = 0, max = 1.2, step = 0.001), p(class = "small-note", paste0("Historical peak: ", comma(hist_ind), " individuals."))), card(card_header("Future scenario"), div(class = "section-label", "Adjustable future state"), sliderInput(paste0("future_prod_", id), "Future productivity", min = 0, max = 1.2, value = input$default_target_prod, step = 0.001), sliderInput(paste0("future_ind_", id), "Future colony count, individuals", min = 0, max = ceiling(max_future), value = round(max(current_ind, hist_ind)), step = 1))))
    })
    do.call(accordion, c(list(id = "colony_accordion", open = FALSE), panels))
  })
  
  scenario_data <- eventReactive(input$recalculate, {
    dat <- selected_colonies()
    if (nrow(dat) == 0) return(tibble())
    dat %>% rowwise() %>% mutate(site_id = make_id(site), current_ind = safe_input(input, paste0("current_ind_", site_id), current_pop_ind), current_productivity = safe_input(input, paste0("current_prod_", site_id), ifelse(is.na(default_current_prod), input$default_prod, default_current_prod)), future_productivity = safe_input(input, paste0("future_prod_", site_id), input$default_target_prod), future_ind = safe_input(input, paste0("future_ind_", site_id), historical_peak_ind)) %>% ungroup() %>% calculate_benefits(pair_divisor = input$pair_divisor, fledglings_per_adult_pair = input$fledglings_per_pair)
  }, ignoreNULL = FALSE)
  
  output$scenario_summary <- renderUI({
    dat <- scenario_data()
    if (nrow(dat) == 0) return(NULL)
    tagList(h5("Quick scenario summary"), layout_columns(col_widths = c(3, 3, 3, 3), div(class = "metric-card", div(class = "metric-title", "Colonies selected"), div(class = "metric-value", nrow(dat))), div(class = "metric-card", div(class = "metric-title", "Current count"), div(class = "metric-value", comma(round(sum(dat$current_ind, na.rm = TRUE), 0)))), div(class = "metric-card", div(class = "metric-title", "Future count"), div(class = "metric-value", comma(round(sum(dat$future_ind, na.rm = TRUE), 0)))), div(class = "metric-card", div(class = "metric-title", "Mean future productivity"), div(class = "metric-value", round(mean(dat$future_productivity, na.rm = TRUE), 3)))))
  })
  
  output$total_selected_benefit <- renderText({ comma(round(convert_fledglings_to_selected_unit(sum(scenario_data()$total_benefit_fledglings, na.rm = TRUE), input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), 1)) })
  output$selected_benefit_unit_label <- renderText({ paste0(benefit_unit_label(input$benefit_units), " / yr") })
  output$colonies_selected_top <- renderText({ nrow(scenario_data()) })
  output$future_population_total <- renderText({ comma(round(sum(scenario_data()$future_ind, na.rm = TRUE), 0)) })
  output$population_gain_total <- renderText({ comma(round(sum(scenario_data()$population_gain_ind, na.rm = TRUE), 0)) })
  
  output$results_table <- renderDT({
    dat <- scenario_data()
    if (nrow(dat) == 0) return(datatable(tibble(Message = "No colonies selected.")))
    unit_label <- paste0(benefit_unit_label(input$benefit_units), " / yr")
    out <- dat %>% mutate(benefit_selected_unit = convert_fledglings_to_selected_unit(total_benefit_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), productivity_component_selected_unit = convert_fledglings_to_selected_unit(productivity_component_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), population_component_selected_unit = convert_fledglings_to_selected_unit(population_component_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood)) %>% transmute(Site = site, `Current count` = round(current_ind, 1), `Future count` = round(future_ind, 1), `Current prod.` = round(current_productivity, 3), `Future prod.` = round(future_productivity, 3), !!unit_label := round(benefit_selected_unit, 1), `Prod. uplift` = round(productivity_component_selected_unit, 1), `Pop. recovery` = round(population_component_selected_unit, 1))
    datatable(out, rownames = FALSE, class = "compact stripe hover", options = list(pageLength = 20, dom = "tip", scrollX = FALSE, autoWidth = TRUE, columnDefs = list(list(width = "28%", targets = 0), list(className = "dt-center", targets = 1:7))))
  })
  
  output$rollout_editor <- renderUI({
    dat <- scenario_data()
    if (nrow(dat) == 0) return(div(class = "alert alert-warning", "No scenario benefits available. Click Recalculate benefits first."))
    panels <- lapply(seq_len(nrow(dat)), function(i) {
      site <- dat$site[i]
      id <- make_id(site)
      default_alloc <- default_project_allocation(dat$project_group[i])
      default_eligible <- project_site_eligibility_default %>% filter(site == !!site) %>% pull(project) %>% unique()
      if (identical(input$rollout_allocation_method, "site_manual")) {
        allocation_inputs <- lapply(project_codes, function(prj) numericInput(inputId = paste0("alloc_", prj, "_", id), label = project_label(prj), value = round(default_alloc[prj], 1), min = 0, max = 100, step = 1))
        allocation_ui <- tagList(h5("Project allocation, %"), do.call(layout_columns, c(list(col_widths = rep(3, length(project_codes))), allocation_inputs)), p(class = "small-note", "If allocations do not sum to 100%, the app normalises them in the calculation."))
      } else {
        allocation_ui <- tagList(checkboxGroupInput(inputId = paste0("eligible_", id), label = "Eligible projects for this site", choices = project_choices_named, selected = default_eligible, inline = TRUE), p(class = "small-note", "These tick boxes are used by eligible-project methods. All-project methods ignore site eligibility."))
      }
      accordion_panel(title = paste0(site, " — annual benefit: ", round(dat$total_benefit_fledglings[i], 1), " fledglings / yr"), layout_columns(col_widths = c(3, 3, 3, 3), numericInput(paste0("impl_year_", id), "Implementation year", input$rollout_start_year, min = 2020, max = 2100, step = 1), numericInput(paste0("lag_years_", id), "Lag before benefit starts", 0, min = 0, max = 30, step = 1), numericInput(paste0("ramp_years_", id), "Years to full benefit", 5, min = 1, max = 50, step = 1), numericInput(paste0("site_cap_", id), "Benefit cap, %", 100, min = 0, max = 100, step = 1)), allocation_ui)
    })
    do.call(accordion, c(list(id = "rollout_accordion", open = FALSE), panels))
  })
  
  rollout_plan <- eventReactive(input$recalculate_rollout, {
    dat <- scenario_data()
    if (nrow(dat) == 0) return(tibble())
    rows <- lapply(seq_len(nrow(dat)), function(i) {
      site <- dat$site[i]
      id <- make_id(site)
      default_eligible <- project_site_eligibility_default %>% filter(site == !!site) %>% pull(project) %>% unique()
      eligible <- input[[paste0("eligible_", id)]]
      if (is.null(eligible)) eligible <- default_eligible
      if (length(eligible) == 0) eligible <- character(0)
      default_alloc <- default_project_allocation(dat$project_group[i])
      alloc_raw <- sapply(project_codes, function(prj) safe_input(input, paste0("alloc_", prj, "_", id), default_alloc[prj]))
      names(alloc_raw) <- project_codes
      allocation_sum_raw <- sum(alloc_raw, na.rm = TRUE)
      allocation_sum_for_calc <- ifelse(allocation_sum_raw == 0, 1, allocation_sum_raw)
      alloc_norm <- alloc_raw / allocation_sum_for_calc
      tibble(site = dat$site[i], project_group = dat$project_group[i], adult_pair_equivalent_benefit = dat$adult_pair_equivalent_benefit[i], total_benefit_fledglings = dat$total_benefit_fledglings[i], implementation_year = safe_input(input, paste0("impl_year_", id), input$rollout_start_year), lag_years = safe_input(input, paste0("lag_years_", id), 0), ramp_years = safe_input(input, paste0("ramp_years_", id), 5), site_cap_percent = safe_input(input, paste0("site_cap_", id), 100), capped_site_benefit = dat$total_benefit_fledglings[i] * safe_input(input, paste0("site_cap_", id), 100) / 100, eligible_projects = list(eligible), eligible_projects_label = ifelse(length(eligible) == 0, "None", paste(eligible, collapse = ", ")), allocation_sum_raw = allocation_sum_raw, allocation_vector = list(alloc_norm), allocation_raw_vector = list(alloc_raw))
    })
    bind_rows(rows)
  }, ignoreNULL = FALSE)
  
  rollout_requirements <- reactive({
    req_current <- project_requirements_current()
    if (identical(input$rollout_requirement_type, "design")) {
      req_current <- req_current %>% mutate(requirement_pairs = design_requirement_calc)
    } else {
      req_current <- req_current %>% mutate(requirement_pairs = success_requirement_calc)
    }
    req_current %>% transmute(project = as.character(project), requirement_pairs = coalesce(as.numeric(requirement_pairs), 0), requirement = requirement_pairs * input$fledglings_per_pair)
  })
  
  annual_rollout <- reactive({
    input$recalculate_rollout
    plan <- rollout_plan()
    if (nrow(plan) == 0) return(tibble())
    start_year <- min(input$rollout_start_year, input$rollout_end_year)
    end_year <- max(input$rollout_start_year, input$rollout_end_year)
    years <- seq(start_year, end_year, by = 1)
    site_year <- tidyr::expand_grid(plan, year = years) %>% mutate(realisation = realisation_fraction(year, implementation_year, lag_years, ramp_years), annual_available_site_benefit = capped_site_benefit * realisation) %>% arrange(site, year)
    req <- rollout_requirements() %>% select(project, requirement)
    
    allocation_result <- switch(
      input$rollout_allocation_method,
      eligible_weighted = allocate_eligible_annual(site_year, req, primary_mode = "weighted"),
      eligible_equal = allocate_eligible_annual(site_year, req, primary_mode = "equal"),
      all_equal = allocate_all_projects_annual(site_year, req, primary_mode = "equal"),
      all_weighted = allocate_all_projects_annual(site_year, req, primary_mode = "weighted"),
      site_manual = allocate_manual_annual(site_year, req),
      allocate_eligible_annual(site_year, req, primary_mode = "weighted")
    )
    
    enforce_annual_allocation_output(allocation_df = allocation_result, requirements_df = req)
  })
  
  output$rollout_summary_table <- renderDT({
    dat <- annual_rollout()
    if (nrow(dat) == 0) return(datatable(tibble(Message = "No rollout data available.")))
    unit_label <- benefit_unit_label(input$benefit_units)
    out <- dat %>% mutate(requirement_selected_unit = convert_fledglings_to_selected_unit(requirement, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), annual_selected_unit = convert_fledglings_to_selected_unit(annual_realised_benefit, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), cumulative_selected_unit = convert_fledglings_to_selected_unit(cumulative_realised_benefit, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), cumulative_requirement_selected_unit = convert_fledglings_to_selected_unit(cumulative_requirement, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), annual_debt_selected_unit = convert_fledglings_to_selected_unit(annual_compensation_debt, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), annual_surplus_selected_unit = convert_fledglings_to_selected_unit(annual_compensation_surplus, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood)) %>% transmute(Year = year, Project = project_label(project), !!paste0("Annual requirement, ", unit_label) := round(requirement_selected_unit, 1), !!paste0("Annual allocated benefit, ", unit_label) := round(annual_selected_unit, 1), !!paste0("Annual shortfall, ", unit_label) := round(annual_debt_selected_unit, 1), !!paste0("Annual surplus, ", unit_label) := round(annual_surplus_selected_unit, 1), !!paste0("Cumulative requirement, ", unit_label) := round(cumulative_requirement_selected_unit, 1), !!paste0("Cumulative allocated benefit, ", unit_label) := round(cumulative_selected_unit, 1), `Annual requirement met?` = ifelse(annual_requirement_met, "Yes", "No"))
    datatable(out, rownames = FALSE, filter = "top", options = list(pageLength = 20, scrollX = TRUE))
  })
  
  output$rollout_site_table <- renderDT({
    plan <- rollout_plan()
    if (nrow(plan) == 0) return(datatable(tibble(Message = "No rollout plan available.")))
    unit_label <- benefit_unit_label(input$benefit_units)
    out <- plan %>% mutate(site_benefit_selected_unit = convert_fledglings_to_selected_unit(total_benefit_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), capped_site_benefit_selected_unit = convert_fledglings_to_selected_unit(capped_site_benefit, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood)) %>% transmute(Site = site, Project = project_group, `Eligible projects` = vapply(strsplit(eligible_projects_label, ", "), function(x) paste(project_label(x), collapse = ", "), character(1)), !!paste0("Annual site benefit, ", unit_label) := round(site_benefit_selected_unit, 1), !!paste0("Capped annual site benefit, ", unit_label) := round(capped_site_benefit_selected_unit, 1), `Implementation year` = implementation_year, `Lag years` = lag_years, `Years to full benefit` = ramp_years, `Benefit cap %` = site_cap_percent, `Allocation method` = case_when(input$rollout_allocation_method == "eligible_weighted" ~ "Weighted between eligible projects", input$rollout_allocation_method == "eligible_equal" ~ "Equal between eligible projects", input$rollout_allocation_method == "all_equal" ~ "Equal between all projects", input$rollout_allocation_method == "all_weighted" ~ "Weighted between all projects", input$rollout_allocation_method == "site_manual" ~ "Site-by-site manual", TRUE ~ "Unknown"))
    datatable(out, rownames = FALSE, filter = "top", options = list(pageLength = 20, scrollX = TRUE))
  })
  
  output$rollout_annual_allocation_plot <- renderPlot({
    dat <- annual_rollout()
    validate(need(nrow(dat) > 0, "No rollout data available. Click Recalculate rollout."))
    unit_label <- benefit_unit_label(input$benefit_units)
    plot_dat <- dat %>% mutate(project = project_label(project), annual_plot_value = convert_fledglings_to_selected_unit(annual_realised_benefit, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), requirement_plot_value = convert_fledglings_to_selected_unit(requirement, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood))
    req_dat <- plot_dat %>% distinct(project, requirement_plot_value)
    ggplot(plot_dat, aes(x = year, y = annual_plot_value, fill = project)) + geom_col(show.legend = FALSE) + geom_hline(data = req_dat, aes(yintercept = requirement_plot_value), linetype = "dashed", colour = "grey30") + facet_wrap(~project, scales = "free_y") + labs(x = "Year", y = paste(unit_label, "per annum"), title = "Annual allocated benefit by project", subtitle = "Dashed line is the selected annual project requirement") + apem_gg(12) + theme(plot.margin = margin(8, 8, 8, 8))
  }, height = 620, res = 96)
  
  output$rollout_requirement_tracking_plot <- renderPlot({
    dat <- annual_rollout()
    validate(need(nrow(dat) > 0, "No rollout data available. Click Recalculate rollout."))
    unit_label <- benefit_unit_label(input$benefit_units)
    req_lab <- ifelse(input$rollout_requirement_type == "design", "design requirement", "success requirement")
    plot_dat <- dat %>% mutate(project = project_label(project), cumulative_plot_value = convert_fledglings_to_selected_unit(cumulative_realised_benefit, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), cumulative_requirement_plot_value = convert_fledglings_to_selected_unit(cumulative_requirement, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood))
    ggplot(plot_dat, aes(x = year)) + geom_line(aes(y = cumulative_plot_value, colour = "Allocated"), linewidth = 1.1) + geom_line(aes(y = cumulative_requirement_plot_value, colour = "Cumulative requirement"), linetype = "dashed", linewidth = 0.9) + facet_wrap(~project, scales = "free_y") + scale_colour_manual(values = c("Allocated" = "#1FBBB0", "Cumulative requirement" = "grey30")) + labs(x = "Year", y = unit_label, colour = NULL, title = "Cumulative allocated benefit against cumulative annual requirement", subtitle = paste("Requirement accumulates annually using selected", req_lab)) + apem_gg(12) + theme(legend.position = "bottom", plot.margin = margin(8, 8, 8, 8))
  }, height = 620, res = 96)
  
  output$site_map <- renderLeaflet({
    benefits <- scenario_data() %>% select(site, total_benefit_fledglings, adult_pair_equivalent_benefit, future_ind, current_ind, future_productivity, current_productivity, productivity_component_fledglings, population_component_fledglings)
    map_dat <- site_locations %>% left_join(colonies_raw, by = "site") %>% left_join(benefits, by = "site") %>% mutate(selected_status = if_else(site %in% input$selected_sites, "Selected in scenario", "Not selected"), marker_colour = if_else(selected_status == "Selected in scenario", "#1FBBB0", "#7C8A8A"), marker_radius = if_else(selected_status == "Selected in scenario", 8, 5), benefit_label = if_else(!is.na(total_benefit_fledglings), paste0("Current scenario values after recalculation<br>", "Current count: ", round(current_ind, 1), " individuals<br>", "Future count: ", round(future_ind, 1), " individuals<br>", "Current productivity: ", round(current_productivity, 3), "<br>", "Future productivity: ", round(future_productivity, 3), "<br>", "Annual additional fledglings: ", round(total_benefit_fledglings, 1), "<br>", "Adult-pair equivalent annual benefit: ", round(adult_pair_equivalent_benefit, 1)), "No recalculated scenario benefit currently shown for this site."), popup_text = paste0("<strong>", site, "</strong><br>", "Status: ", selected_status, "<br>", "Project group: ", project_group, "<br>", "Historical peak: ", round(historical_peak_ind, 1), " individuals<br>", "Default current count: ", round(current_pop_ind, 1), " individuals<br>", "Location note: ", location_note, "<br><br>", benefit_label))
    leaflet(map_dat) %>% addProviderTiles(providers$CartoDB.Positron) %>% addCircleMarkers(lng = ~lon, lat = ~lat, radius = ~marker_radius, color = ~marker_colour, fillColor = ~marker_colour, fillOpacity = 0.85, weight = 2, popup = ~popup_text, label = ~site, clusterOptions = markerClusterOptions()) %>% addLegend(position = "bottomright", colors = c("#1FBBB0", "#7C8A8A"), labels = c("Selected in scenario", "Not selected"), title = "Colony status", opacity = 1) %>% fitBounds(lng1 = min(map_dat$lon, na.rm = TRUE), lat1 = min(map_dat$lat, na.rm = TRUE), lng2 = max(map_dat$lon, na.rm = TRUE), lat2 = max(map_dat$lat, na.rm = TRUE))
  })
  
  output$breakdown_plot <- renderPlot({
    dat <- scenario_data()
    if (nrow(dat) == 0) return(NULL)
    unit_label <- paste(benefit_unit_label(input$benefit_units), "per annum")
    width_max <- max(convert_fledglings_to_selected_unit(dat$total_benefit_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), na.rm = TRUE)
    label_threshold <- width_max * 0.04
    site_levels <- dat %>% arrange(total_benefit_fledglings) %>% pull(site)
    totals <- dat %>% mutate(site = factor(site, levels = site_levels), total_label = convert_fledglings_to_selected_unit(total_benefit_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood))
    plot_dat <- dat %>% mutate(`Productivity uplift` = convert_fledglings_to_selected_unit(productivity_component_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), `Population recovery` = convert_fledglings_to_selected_unit(population_component_fledglings, input$benefit_units, input$fledglings_per_pair, input$survival_to_adulthood), site = factor(site, levels = site_levels)) %>% select(site, `Productivity uplift`, `Population recovery`) %>% pivot_longer(cols = -site, names_to = "component", values_to = "benefit")
    ggplot(plot_dat, aes(x = site, y = benefit, fill = component)) + geom_col() + geom_text(aes(label = ifelse(abs(benefit) >= label_threshold, round(benefit, 1), "")), position = position_stack(vjust = 0.5), size = 3, colour = "white") + geom_text(data = totals, aes(x = site, y = total_label, label = paste0("Total: ", round(total_label, 1))), inherit.aes = FALSE, hjust = -0.05, size = 3.2) + coord_flip(clip = "off") + scale_y_continuous(expand = expansion(mult = c(0.01, 0.20))) + labs(x = NULL, y = unit_label, fill = "Benefit component", title = "Annual benefit contribution breakdown", subtitle = "Stacked bars show productivity uplift and population recovery; labels show component and total annual benefit") + apem_gg(13) + theme(legend.position = "bottom", plot.margin = margin(8, 60, 8, 8))
  }, height = 700, res = 96)
  
  output$download_results <- downloadHandler(filename = function() paste0("auk_compensation_benefit_scenario_", Sys.Date(), ".csv"), content = function(file) write.csv(scenario_data(), file, row.names = FALSE))
}

