
# -----------------------------
# 4. UI
# -----------------------------

ui <- page_sidebar(
  title = brand_header("Southwest Auk Compensation Benefit Explorer", "Annual benefit allocation and rollout planner"),
  theme = apem_theme,
  tags$head(tags$style(apem_css)),
  sidebar = sidebar(
    width = 360,
    h4("Scenario controls"),
    sliderInput("pair_divisor", "Individuals per breeding pair / AOS", min = 1, max = 2.5, value = 1.5, step = 0.05),
    numericInput("default_prod", "Default current productivity where missing", value = 0.10, min = 0, max = 1.2, step = 0.01),
    numericInput("default_target_prod", "Default future productivity", value = 0.823, min = 0, max = 1.2, step = 0.001),
    actionButton("apply_default_future_prod", "Apply default future productivity", width = "100%"),
    numericInput("fledglings_per_pair", "Fledglings per breeding pair requirement", value = 0.672, min = 0.1, max = 2, step = 0.001),
    numericInput("survival_to_adulthood", "Fledgling survival to adulthood", value = 0.337, min = 0, max = 1, step = 0.001),
    selectInput("benefit_units", "Benefit units shown throughout app", choices = c("Additional fledglings" = "fledglings", "Adult-pair equivalent benefit" = "adult_pairs", "Additional breeding adults" = "breeding_adults"), selected = "fledglings"),
    hr(),
    selectizeInput("selected_sites", "Colonies included in measure", choices = colonies_raw$site, selected = colonies_raw %>% filter(grepl("ODOW", project_group)) %>% pull(site), multiple = TRUE, options = list(plugins = list("remove_button"), placeholder = "Select colonies...")),
    div(style = "display: grid; gap: 8px;", actionButton("select_all", "Select all", width = "100%"), actionButton("select_odow", "ODOW emphasis", width = "100%"), actionButton("clear_sites", "Clear selection", width = "100%")),
    hr(),
    actionButton("recalculate", "Recalculate benefits", width = "100%", class = "btn-primary"),
    p(class = "small-note", "Edit colony inputs, optionally apply defaults, then click Recalculate benefits to update results."),
    hr(),
    downloadButton("download_results", "Download benefit results CSV", width = "100%")
  ),
  layout_columns(
    col_widths = c(3, 3, 3, 3),
    div(class = "metric-card", div(class = "metric-title", textOutput("selected_benefit_unit_label")), div(class = "metric-value", textOutput("total_selected_benefit")), div(class = "small-note", "Annual future status minus annual current status")),
    div(class = "metric-card", div(class = "metric-title", "Colonies selected"), div(class = "metric-value", textOutput("colonies_selected_top")), div(class = "small-note", "Included in current scenario")),
    div(class = "metric-card", div(class = "metric-title", "Future colony size"), div(class = "metric-value", textOutput("future_population_total")), div(class = "small-note", "Individuals across selected colonies")),
    div(class = "metric-card", div(class = "metric-title", "Population gain"), div(class = "metric-value", textOutput("population_gain_total")), div(class = "small-note", "Future count minus current count"))
  ),
  br(),
  navset_card_tab(
    title = "Scenario workspace",
    nav_panel("Colony editor", br(), p("Open a colony panel to edit current count, current productivity, future count and future productivity. Panels are collapsed by default."), div(class = "alert alert-info", strong("Workflow: "), "edit values, optionally click ", strong("Apply default future productivity"), ", then click ", strong("Recalculate benefits"), " to update results."), uiOutput("scenario_summary"), br(), uiOutput("colony_editor")),
    nav_panel("Results table", br(), DTOutput("results_table")),
    nav_panel("Benefit breakdown", br(), plotOutput("breakdown_plot", height = "700px", width = "100%")),
    nav_panel(
      "Rollout planner",
      br(),
      div(class = "alert alert-info", strong("Annual accounting: "), "project requirements and allocated benefits are treated as annual values. Surplus is split only within the relevant project set for the selected method."),
      h4("Editable project requirements"),
      p(class = "small-note", "Requirements are entered as breeding pairs per annum. Equivalent annual fledglings and breeding adults are shown in the final column."),
      div(
        class = "project-req-panel",
        div(class = "project-req-header", div("Project"), div("Design requirement"), div("Success requirement"), div("Annual equivalent")),
        lapply(seq_len(nrow(project_requirements_default)), function(i) {
          prj <- project_requirements_default$project[i]
          div(
            class = "project-req-row",
            div(class = "project-req-name", project_label(prj), span(class = "project-req-code", paste("Code:", prj))),
            numericInput(paste0("req_design_", prj), "Design requirement, breeding pairs per annum", value = project_requirements_default$design_requirement[i], min = 0, step = 0.01, width = "100%"),
            numericInput(paste0("req_success_", prj), "Success requirement, breeding pairs per annum", value = project_requirements_default$success_requirement[i], min = 0, step = 0.01, width = "100%"),
            uiOutput(paste0("req_equiv_", prj))
          )
        })
      ),
      br(), DTOutput("project_requirements_table"),
      br(), h4("Rollout controls"),
      div(class = "rollout-controls-grid",
          numericInput("rollout_start_year", "First year to model", value = 2027, min = 2020, max = 2100, step = 1),
          numericInput("rollout_end_year", "Final year to model", value = 2061, min = 2020, max = 2100, step = 1),
          radioButtons("rollout_requirement_type", "Requirement to track", choices = c("Design requirement" = "design", "Success requirement" = "success"), selected = "success"),
          selectInput("rollout_allocation_method", "Allocation method", choices = c("Weighted between eligible projects, surplus split between eligible projects" = "eligible_weighted", "Equal between eligible projects, surplus split between eligible projects" = "eligible_equal", "Equal between all projects, ignore eligibility" = "all_equal", "Weighted between all projects, ignore eligibility" = "all_weighted", "Site-by-site manual allocation" = "site_manual"), selected = "eligible_weighted"),
          actionButton("recalculate_rollout", "Recalculate rollout", width = "100%", class = "btn-primary")
      ),
      p(class = "small-note", "Annual available site benefit equals realised site benefit in that year, not the annual change in realised benefit."),
      br(), uiOutput("rollout_editor"),
      br(), div(class = "plot-card", h4("Annual allocated benefit by project"), plotOutput("rollout_annual_allocation_plot", height = "620px", width = "100%")),
      div(class = "plot-card", h4("Cumulative allocated benefit against cumulative project requirement"), plotOutput("rollout_requirement_tracking_plot", height = "620px", width = "100%")),
      br(), h4("Annual project summary"), DTOutput("rollout_summary_table"),
      br(), h4("Site rollout schedule"), DTOutput("rollout_site_table")
    ),
    nav_panel("Site map", br(), div(class = "alert alert-warning", strong("Note: "), "Map points are approximate first-pass locations for visualisation."), leafletOutput("site_map", height = "700px")),
    nav_panel("Scenario notes", br(), h4("Annual benefit units"), tags$pre("Core internal metric =\n  Additional fledglings per annum\n\nAdult-pair equivalent benefit =\n  Additional fledglings per annum / fledglings per breeding pair requirement\n\nAdditional breeding adults =\n  Additional fledglings per annum × fledgling survival to adulthood"), h4("Allocation methods"), tags$ol(tags$li("Weighted between eligible projects: each site's benefit goes to eligible projects according to remaining annual need; surplus is split equally between that site's eligible projects."), tags$li("Equal between eligible projects: each site's benefit is split equally between eligible projects with remaining annual need; surplus is split equally between that site's eligible projects."), tags$li("Equal between all projects: eligibility is ignored; annual benefit is pooled and split equally between all projects with remaining annual need; surplus is split equally between all active projects."), tags$li("Weighted between all projects: eligibility is ignored; annual benefit is pooled and weighted by remaining annual need; surplus is split equally between all active projects."), tags$li("Manual: site-by-site manual percentages are used; surplus is split between the manually selected projects for that site.")))
  )
)
