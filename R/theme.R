# One palette for the whole app: the same category has the same colour on every
# tab. Okabe-Ito, which stays readable for colour-blind users and in greyscale.

GROUP_COLOURS <- c(DSAI = "#0072B2", HCD = "#CC79A7", SET = "#E69F00")

STATUS_COLOURS <- c(
  draft = "#CFCFCF", submitted = "#F0E442", approved = "#56B4E9",
  running = "#009E73", finished = "#7F7F7F", rejected = "#D55E00"
)

# Detected communities (not research groups), so they use a different palette.
COMMUNITY_COLOURS <- c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#A6761D", "#666666")

# Nodes that are not tied to a group or status stay grey.
NEUTRAL_COLOUR <- "#B3B3B3"
ACCENT_COLOUR <- "#111111"

group_colour <- function(group) {
  unname(dplyr::coalesce(GROUP_COLOURS[group], NEUTRAL_COLOUR))
}

status_colour <- function(status) {
  unname(dplyr::coalesce(STATUS_COLOURS[status], NEUTRAL_COLOUR))
}

# Plotly layout shared by all charts: no chart junk, light grid only on the value axis.
clean_layout <- function(p, ...) {
  args <- utils::modifyList(
    list(font = list(family = "system-ui, sans-serif", size = 13),
         plot_bgcolor = "rgba(0,0,0,0)", paper_bgcolor = "rgba(0,0,0,0)",
         margin = list(l = 10, r = 10, t = 10, b = 10)),
    list(...)
  )
  do.call(plotly::layout, c(list(p), args)) |>
    plotly::config(displayModeBar = FALSE)
}

# ---- look and feel ----------------------------------------------------------

INK <- "#1F2A44"       # navbar, headings
PAGE_BG <- "#F4F6F9"   # page background; cards are white on top of it

#' The Bootstrap theme of the app
app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = PAGE_BG, fg = INK, primary = "#0072B2", secondary = "#6B7280",
    base_font = bslib::font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "sans-serif"),
    heading_font = bslib::font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "sans-serif"),
    `font-size-base` = "0.95rem",
    `card-bg` = "#FFFFFF", `card-border-width` = "0", `card-border-radius` = "14px",
    `card-box-shadow` = "0 1px 2px rgba(16,24,40,.06), 0 4px 14px rgba(16,24,40,.06)",
    `border-radius` = "10px"
  ) |>
    bslib::bs_add_rules("
      /* navigation bar */
      .navbar { background: #1F2A44 !important; box-shadow: 0 2px 10px rgba(16,24,40,.2); }
      .navbar .navbar-brand { color: #fff !important; font-weight: 700; letter-spacing: .01em; }
      .navbar .nav-link { color: rgba(255,255,255,.65) !important; font-weight: 500; padding: .8rem 1.1rem; }
      .navbar .nav-link:hover { color: #fff !important; }
      .navbar .nav-link.active { color: #fff !important; box-shadow: inset 0 -3px 0 #56B4E9; }
      .navbar .bi { margin-right: .4rem; }

      /* sidebar */
      .bslib-sidebar-layout > .sidebar { background: #FFFFFF; border-right: 1px solid #E5E8EE; }
      .sidebar label.control-label, .sidebar .shiny-input-container > label {
        font-size: .72rem; text-transform: uppercase; letter-spacing: .06em; color: #6B7280; font-weight: 600; }

      /* tabs inside cards */
      .card-header.bslib-navs-card-title, .card > .card-header { background: transparent; border-bottom: 1px solid #EEF0F4; }
      .nav-tabs .nav-link { border: 0; color: #6B7280; font-weight: 500; }
      .nav-tabs .nav-link:hover { color: #1F2A44; }
      .nav-tabs .nav-link.active { color: #0072B2; background: transparent; box-shadow: inset 0 -3px 0 #0072B2; }

      /* action titles above charts and tables */
      .action-title { font-size: 1.15rem; font-weight: 650; margin: .4rem 0 .9rem; padding-left: .75rem;
        border-left: 4px solid #0072B2; line-height: 1.3; }

      /* overview headline */
      .hero { padding: 1.6rem 1.8rem; margin-bottom: 1.2rem; border-radius: 16px; color: #fff;
        background: linear-gradient(120deg, #1F2A44 0%, #2C4A7A 100%);
        box-shadow: 0 6px 22px rgba(31,42,68,.25); }
      .hero-line { font-size: 1.9rem; font-weight: 700; line-height: 1.25; }
      .hero-num { display: inline-block; padding: 0 .5rem; margin: 0 -.15rem 0 .05rem; border-radius: 10px; }
      .hero-num.paper { background: rgba(255,255,255,.18); text-decoration: line-through; text-decoration-thickness: 2px; }
      .hero-num.real { background: #009E73; }
      .hero-sub { margin-top: .6rem; font-size: 1.02rem; color: rgba(255,255,255,.8); }

      /* start tab: the three questions */
      .start-intro h3 { font-weight: 700; margin: .2rem 0 .3rem; }
      .start-intro p { color: #6B7280; margin-bottom: 1.1rem; }
      .question-card { background: #fff; border-radius: 14px; padding: 1.1rem 1.2rem; height: 100%;
        box-shadow: 0 1px 2px rgba(16,24,40,.06), 0 4px 14px rgba(16,24,40,.06);
        display: flex; flex-direction: column; gap: .6rem; }
      .question-num { width: 2rem; height: 2rem; border-radius: 50%; background: #0072B2; color: #fff;
        font-weight: 700; display: flex; align-items: center; justify-content: center; }
      .question-text { font-size: 1.02rem; font-weight: 600; line-height: 1.35; margin: 0; flex: 1; }
      .question-card .btn { align-self: flex-start; }
      .section-label { font-size: .72rem; text-transform: uppercase; letter-spacing: .06em; color: #6B7280;
        font-weight: 600; margin: .3rem 0 .6rem; }
      .status-chip { font-size: .7rem; padding: .05rem .45rem; border-radius: 8px; color: #1F2A44; }
      .status-chip { display: inline-flex; align-items: center; height: 1.5em; line-height: 1; }
      table.dataTable .status-chip { font-size: .78rem; padding: 0 .55rem; }

      /* start tab: the dataset at a glance */
      .data-strip { margin-top: .4rem; }
      .data-stats { display: flex; flex-wrap: wrap; gap: .8rem; }
      .data-stat { background: #fff; border-radius: 12px; padding: .7rem 1rem; min-width: 8.5rem; flex: 1;
        box-shadow: 0 1px 2px rgba(16,24,40,.06), 0 4px 14px rgba(16,24,40,.06); }
      .data-num { font-size: 1.5rem; font-weight: 700; color: #0072B2; line-height: 1.1; }
      .data-lbl { font-size: .8rem; color: #6B7280; }

      /* people tab: rare skills list */
      .rare-list { list-style: none; padding: 0; margin: 0; }
      .rare-list li { padding: .7rem .2rem; border-bottom: 1px solid #EEF0F4; }
      .rare-list li:last-child { border-bottom: 0; }
      .rare-cat { font-size: .72rem; margin-left: .5rem; padding: .05rem .45rem; border-radius: 8px;
        background: #EEF2F7; color: #4B5563; }
      .rare-who { color: #4B5563; font-size: .9rem; margin-top: .15rem; }

      /* network controls on one line: drop the inputs' default bottom margin */
      .net-controls .form-group, .net-controls .shiny-input-container, .net-controls .checkbox {
        margin-bottom: 0 !important; margin-top: 0 !important; }

      /* network legend */
      .legend-row { display: flex; flex-wrap: wrap; gap: .3rem 1.6rem; font-size: .85rem; color: #4B5563; }
      .legend-group { white-space: nowrap; }
      .legend-row b { font-weight: 600; color: #1F2A44; margin-right: .5rem; }

      /* value boxes */
      .bslib-value-box .value-box-title { font-size: .78rem; text-transform: uppercase; letter-spacing: .06em; font-weight: 600; }
      .bslib-value-box .value-box-value { font-size: 2rem; font-weight: 700; }

      /* tables */
      table.dataTable { font-size: .86rem; border-collapse: collapse !important; }
      table.dataTable thead th { font-size: .72rem; text-transform: uppercase; letter-spacing: .05em; color: #6B7280;
        border-bottom: 2px solid #E5E8EE !important; font-weight: 600; }
      table.dataTable tbody td { border-top: 1px solid #F0F2F6 !important; padding: .55rem .6rem !important; }
      table.dataTable.stripe tbody tr.odd, table.dataTable.stripe tbody tr.even { background: transparent !important; }
      table.dataTable tbody tr:hover { background: #F4F8FC !important; }
      table.dataTable tbody tr.selected td { background: #DCEBF7 !important; box-shadow: none !important; color: #1F2A44 !important; }

      /* small print and legends */
      .text-muted { color: #6B7280 !important; }
      .btn-primary { font-weight: 600; border-radius: 10px; }
      .irs--shiny .irs-bar { background: #0072B2; border-color: #0072B2; }
      .irs--shiny .irs-handle { border-color: #0072B2; }
    ")
}

#' Status as a coloured chip (HTML), for tables rendered with escape = FALSE
status_chip_html <- function(status) {
  sprintf('<span class="status-chip" style="background:%s">%s</span>', status_colour(status), status)
}

#' A sentence stating the finding, shown above a chart or table
action_title <- function(...) {
  shiny::tags$h5(class = "action-title", ...)
}
