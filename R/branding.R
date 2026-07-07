# R/branding.R

apem_colours <- list(
  white = "#FFFFFF",
  blue = "#69B3E7",
  dark = "#1F2127",
  grey = "#63666A",
  light_grey = "#F3F3F0",
  mid_blue = "#46A4E4",
  deep_blue = "#00218D"
)

apem_theme <- bs_theme(
  version = 5,
  primary = apem_colours$blue,
  secondary = apem_colours$grey,
  info = apem_colours$mid_blue,
  success = "#6BA539",
  warning = "#FFD100",
  danger = "#FF5C39",
  base_font = font_collection("Circular", "Calibri", "Arial", "sans-serif"),
  headings_font = font_collection("Circular", "Calibri", "Arial", "sans-serif"),
  "border-radius" = "6px",
  "font-size-base" = "0.96rem"
)

apem_theme <- bs_theme_update(
  apem_theme,
  "body-bg" = apem_colours$white,
  "body-color" = apem_colours$dark,
  "light" = apem_colours$light_grey,
  "card-border-color" = "#E5E5E1",
  "link-color" = apem_colours$deep_blue
)

brand_header <- function(title, subtitle = NULL) {
  div(
    class = "apem-brand-header",
    tags$img(
      src = "images/apem-logo.png",
      alt = "APEM Group logo",
      class = "apem-brand-logo"
    ),
    div(
      class = "apem-brand-title-wrap",
      div(class = "apem-app-title", title),
      if (!is.null(subtitle)) div(class = "apem-app-subtitle", subtitle)
    )
  )
}

apem_css <- HTML('
  :root {
    --apem-blue: #69B3E7;
    --apem-dark: #1F2127;
    --apem-grey: #63666A;
    --apem-light-grey: #F3F3F0;
    --apem-mid-blue: #46A4E4;
    --apem-deep-blue: #00218D;
    --apem-border: #E5E5E1;
  }
  body { font-family: Circular, Calibri, Arial, sans-serif; color: var(--apem-dark); background: #FFFFFF; }
  .container-fluid { max-width: 1360px; }
  .apem-brand-header { display: flex; align-items: center; gap: 22px; padding: 18px 22px; border-bottom: 1px solid var(--apem-border); background: #FFFFFF; margin-bottom: 18px; }
  .apem-brand-logo { width: 240px; max-width: 34vw; height: auto; display: block; }
  .apem-app-title { font-size: 1.65rem; line-height: 1.15; font-weight: 700; color: var(--apem-dark); letter-spacing: -0.01em; }
  .apem-app-subtitle { margin-top: 4px; color: var(--apem-grey); font-size: 0.98rem; }
  h1, h2, h3, h4, h5, h6 { font-family: Circular, Calibri, Arial, sans-serif; color: var(--apem-dark); font-weight: 700; }
  .sidebar { background-color: var(--apem-light-grey) !important; border-right: 1px solid var(--apem-border); }
  .card, .bslib-card, .value-card, .metric-card, .plot-card, .project-req-panel { border: 1px solid var(--apem-border) !important; border-radius: 6px !important; background: #FFFFFF !important; box-shadow: none !important; }
  .value-card, .metric-card { padding: 16px 18px; }
  .metric-title, .value-card h6, .small-note, .text-muted { color: var(--apem-grey) !important; }
  .metric-value, .value-card .value { color: var(--apem-dark); font-weight: 700; }
  .section-label { color: var(--apem-grey); letter-spacing: 0.05em; }
  .btn-primary { background: var(--apem-blue) !important; border-color: var(--apem-blue) !important; color: var(--apem-dark) !important; font-weight: 700; box-shadow: none !important; }
  .btn-primary:hover, .btn-primary:focus { background: var(--apem-mid-blue) !important; border-color: var(--apem-mid-blue) !important; color: var(--apem-dark) !important; }
  .btn-secondary, .btn-outline-primary { color: var(--apem-dark) !important; border-color: var(--apem-grey) !important; background: #FFFFFF !important; }
  .btn-secondary:hover, .btn-outline-primary:hover { color: var(--apem-dark) !important; border-color: var(--apem-blue) !important; background: #EAF6FD !important; }
  .nav-tabs .nav-link { color: var(--apem-grey); font-weight: 700; }
  .nav-tabs .nav-link.active { color: var(--apem-dark); border-top: 3px solid var(--apem-blue); }
  .accordion-button { color: var(--apem-dark); font-weight: 700; }
  .accordion-button:not(.collapsed) { background: #EAF6FD; color: var(--apem-dark); }
  .form-control, .selectize-input { border-radius: 4px !important; border-color: #D7D7D2 !important; }
  .irs--shiny .irs-bar, .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to { background: var(--apem-blue) !important; border-color: var(--apem-blue) !important; color: var(--apem-dark) !important; }
  table.dataTable.compact thead th, table.dataTable thead th { background: var(--apem-dark) !important; color: #FFFFFF !important; border-color: var(--apem-dark) !important; font-weight: 700; }
  table.dataTable.stripe tbody tr:nth-child(odd) { background: #FAFAF8; }
  .dataTables_wrapper .dataTables_paginate .paginate_button.current { background: var(--apem-blue) !important; color: var(--apem-dark) !important; border: 1px solid var(--apem-blue) !important; }
  .alert-info { background:#EAF6FD; border-color:#C8E7F8; color:var(--apem-dark); }
  .alert-warning { background:#FFF8D6; border-color:#FFE889; color:var(--apem-dark); }
  a, .link-primary { color: var(--apem-deep-blue); }
  a:hover, .link-primary:hover { color: var(--apem-mid-blue); }
  .project-req-panel { padding: 10px 12px; }
  .project-req-header, .project-req-row { display: grid; grid-template-columns: minmax(170px, 1.15fr) minmax(180px, 1fr) minmax(180px, 1fr) minmax(260px, 1.5fr); gap: 12px; align-items: center; }
  .project-req-header { font-weight: 700; color: var(--apem-grey); border-bottom: 1px solid var(--apem-border); padding: 0 0 6px 0; margin-bottom: 4px; }
  .project-req-row { border-bottom: 1px solid #eee; padding: 6px 0; }
  .project-req-row:last-child { border-bottom: none; }
  .project-req-name { font-weight: 700; color: var(--apem-dark); }
  .project-req-code { display: block; color: var(--apem-grey); font-size: 0.82rem; font-weight: 400; }
  .project-req-row .form-group { margin-bottom: 0; }
  .project-req-row label { display: none; }
  .req-equivalent-note { margin-top: 0; font-size: 0.82rem; color: var(--apem-grey); line-height: 1.35; }
  .req-equivalent-note strong { color: var(--apem-dark); }
  @media (max-width: 980px) { .project-req-header { display:none; } .project-req-row { grid-template-columns: 1fr; gap: 4px; padding: 12px 0; } .project-req-row label { display: block; } }
')

apem_gg <- function(base_size = 12, base_family = "sans") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.title = element_text(face = "bold", color = apem_colours$dark, margin = margin(b = 6)),
      plot.subtitle = element_text(color = apem_colours$grey),
      axis.title = element_text(color = apem_colours$dark),
      axis.text = element_text(color = apem_colours$grey),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#E6E6E2"),
      strip.text = element_text(face = "bold", color = apem_colours$dark),
      legend.title = element_text(color = apem_colours$dark),
      legend.text = element_text(color = apem_colours$grey)
    )
}
