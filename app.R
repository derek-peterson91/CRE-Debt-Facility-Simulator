



################################################################

# Lender REPO FACILITY REPAYMENT ANALYSIS #

################################################################


source('model.R', local = TRUE)
library(shiny)
library(DT)

# Format monetary amounts with dollar signs and thousands separators.
money <- function(x)
  ifelse(is.na(x), '—', paste0('$', format(
    round(x, 0),
    big.mark = ',',
    scientific = FALSE,
    trim = TRUE
  )))
# Format decimal rates as percentages to one decimal place.
pct <- function(x)
  ifelse(is.na(x), '—', sprintf('%.1f%%', 100 * x))
# Display large dollar amounts in millions for dashboard tiles.
compact <- function(x)
  ifelse(is.na(x), '—', paste0('$', sprintf('%.1f', x / 1e6), 'M'))
# Convert formatted currency text inputs into numeric values.
parse_dollar_input <- function(x) {
  suppressWarnings(as.numeric(gsub('[,$[:space:]]', '', x)))
}
# INITIAL DATA: load the authoritative workbook and optional partial principal events.
initial_path <- file.path('data', 'Demo Inputs.xlsx')
if (!file.exists(initial_path))
  stop('Missing bundled input workbook: ', initial_path)
initial <- read_inputs(initial_path)
initial_partials <- read_principal_events(initial_path, initial)

# Render a visual indicator for triggered versus clear covenant tests.
status_icon <- function(triggered) {
  if (isTRUE(triggered)) {
    tags$span(
      class = "trigger-icon triggered",
      icon("times"),
      title = "TRIGGERED"
    )
  } else {
    tags$span(
      class = "trigger-icon clear",
      icon("check"),
      title = "Clear"
    )
  }
}

# USER INTERFACE: define visual styles, browser behaviors, controls, and seven application tabs.
ui <- fluidPage(
  tags$head(
    tags$style(
      HTML(
        '
    /* ---- Shared main-panel styling. Listed first so tab-specific rules
       (e.g. the Reporting scorecard) keep priority. ---- */
    .tab-content {padding-bottom:24px;}
    .tab-content .well {padding:18px 20px;margin-bottom:18px;border-color:#F1E5D6;
      box-shadow:0 2px 8px rgba(32,86,78,.04);}
    .tab-content .well > h4,.tab-content .tab-pane > h4 {font-size:16px;font-weight:700;
      color:#20564E;margin:0 0 12px;letter-spacing:-.1px;}
    .tab-content .tab-pane > h4 {margin-top:24px;}
    .tab-content .tab-pane > h3 {font-size:19px;font-weight:700;color:#20564E;margin:6px 0 14px;}
    .tab-content .well > .section-note {margin-top:-6px;}

    /* Form controls and buttons outside the sidebar. */
    .tab-content .control-label {color:#20564E;font-size:12px;font-weight:700;margin-bottom:6px;}
    .tab-content .form-control,.tab-content .selectize-input {border-radius:8px;border-color:#E4D0B7;
      box-shadow:none;font-size:13px;color:#20564E;}
    .tab-content .form-control:focus,.tab-content .selectize-input.focus {border-color:#249D94;
      box-shadow:0 0 0 3px rgba(36,157,148,.12);}
    .tab-content .btn-default {border-radius:8px;border-color:#E4D0B7;color:#20564E;font-weight:600;
      transition:background .15s,border-color .15s;}
    .tab-content .btn-default:hover,.tab-content .btn-default:focus {background:#F6EADC;border-color:#D6B994;color:#20564E;}
    .tab-content .btn-default .fa {color:#249D94;}
    .tab-content .btn:focus-visible {outline:2px solid #249D94;outline-offset:2px;}
    .principal-event-actions {display:flex;flex-wrap:wrap;gap:8px;margin:2px 0 16px;}

    /* DataTables: one consistent table look across tabs. */
    .tab-content .dataTables_wrapper {font-size:12.5px;color:#20564E;}
    .tab-content table.dataTable thead th {background:#F6EADC;color:#20564E;font-weight:700;
      border-bottom:1px solid #E4D0B7 !important;padding:9px 10px;vertical-align:bottom;}
    .tab-content table.dataTable tbody td {border-top:1px solid #F1E5D6;padding:8px 10px;}
    .tab-content table.dataTable tbody tr:not(.selected):hover > td {background-color:#FCF8F3;}
    .tab-content table.dataTable.no-footer {border-bottom:1px solid #F1E5D6;}
    .tab-content .dt-buttons {margin-bottom:8px;}
    .tab-content .dt-buttons .dt-button {background:#F6EADC;background-image:none;color:#20564E;
      border:1px solid #E4D0B7;border-radius:6px;padding:5px 11px;font-size:11px;font-weight:700;margin-right:5px;}
    .tab-content .dt-buttons .dt-button:hover:not(.disabled) {background:#F6EADC;background-image:none;
      border-color:#D6B994;color:#20564E;}
    .tab-content .dataTables_filter input,.tab-content .dt-search input {border:1px solid #E4D0B7;
      border-radius:6px;padding:5px 8px;outline:none;margin-left:6px;}
    .tab-content .dataTables_filter input:focus,.tab-content .dt-search input:focus {border-color:#249D94;
      box-shadow:0 0 0 3px rgba(36,157,148,.12);}
    .tab-content .dataTables_info,.tab-content .dt-info {font-size:11px;color:#55736C;padding-top:10px;}
    .tab-content .dataTables_paginate .paginate_button,.tab-content .dt-paging .dt-paging-button {
      border-radius:6px !important;font-size:12px;}
    .tab-content .dataTables_paginate .paginate_button.current,
    .tab-content .dataTables_paginate .paginate_button.current:hover,
    .tab-content .dt-paging .dt-paging-button.current,
    .tab-content .dt-paging .dt-paging-button.current:hover {background:#20564E !important;
      border-color:#20564E !important;color:#fff !important;}
    .tab-content table.dataTable thead td input,.tab-content table.dataTable thead td select {
      border:1px solid #E4D0B7;border-radius:5px;font-size:11px;}

    /* Plain Bootstrap tables (e.g. Facility Terms). */
    .tab-content .table > thead > tr > th {background:#F6EADC;color:#20564E;font-weight:700;
      border-bottom:1px solid #E4D0B7;}
    .tab-content .table-bordered,.tab-content .table-bordered > tbody > tr > td,
    .tab-content .table-bordered > thead > tr > th {border-color:#F1E5D6;}

    /* Adjustable executive scorecard. Slider changes the table only, not other tabs. */
    .executive-report {--report-font:18px;--report-header-font:17px;
      --report-pad-y:10px;--report-pad-x:14px;--report-pill-font:15px;}
    /* Balanced executive scorecard: readable, presentation-ready spacing. */
    .executive-report {background:#fff;border:1px solid #F1E5D6;border-radius:10px;
      box-shadow:0 4px 16px rgba(32,86,78,.06);padding:18px 20px 16px;margin:10px 0 18px;}
    .executive-report .report-eyebrow {color:#55736C;font-size:10px;font-weight:800;
      text-transform:uppercase;letter-spacing:1.4px;margin-bottom:3px;}
    .executive-report .report-heading {font-size:21px;letter-spacing:-.3px;
      font-weight:750;color:#20564E;margin:0 0 3px;}
    .executive-report .report-subheading {color:#55736C;font-size:11px;margin-bottom:10px;}
    .executive-report .dataTables_wrapper {font-size:var(--report-font);color:#20564E;}
    .executive-report .dataTables_scrollBody {overflow-x:auto!important;}
    .executive-report table.dataTable {border-collapse:collapse!important;border-spacing:0!important;
      width:auto!important;max-width:100%;border:1px solid #F1E5D6;table-layout:auto;}
    .executive-report table.dataTable thead th {background:#20564E!important;color:white!important;
      border:0!important;border-bottom:2px solid #D6B994!important;font-size:var(--report-header-font)!important;
      font-weight:700!important;letter-spacing:0;padding:var(--report-pad-y) var(--report-pad-x)!important;
      white-space:normal!important;vertical-align:bottom!important;line-height:1.2!important;}
    .executive-report table.dataTable thead th:nth-child(2),
    .executive-report table.dataTable thead th:nth-child(5),
    .executive-report table.dataTable thead th:nth-child(8) {border-left:2px solid #D6B994!important;}
    .executive-report table.dataTable tbody td {padding:var(--report-pad-y) var(--report-pad-x)!important;
      border:0!important;border-bottom:1px solid #F1E5D6!important;
      white-space:nowrap!important;vertical-align:middle!important;font-size:var(--report-font)!important;}
    .executive-report table.dataTable tbody tr:nth-child(even) {background:#FCF8F3!important;}
    .executive-report table.dataTable tbody tr:nth-child(odd) {background:white!important;}
    .executive-report table.dataTable tbody tr:hover {background:#F6EADC!important;}
    .executive-report table.dataTable tbody td:nth-child(2),
    .executive-report table.dataTable tbody td:nth-child(5),
    .executive-report table.dataTable tbody td:nth-child(8) {border-left:2px solid #F1E5D6!important;}
    .executive-report table.dataTable tbody td:first-child {font-weight:750;color:#20564E;}
    .executive-report table.dataTable tbody td:nth-child(2),
    .executive-report table.dataTable tbody td:nth-child(5),
    .executive-report table.dataTable tbody td:nth-child(8) {font-weight:750;color:#20564E;}
    .executive-report .report-pill {display:inline-block;padding:3px 8px;border-radius:4px;
      font-size:var(--report-pill-font);font-weight:800;letter-spacing:.025em;min-width:43px;text-align:center;}
    .executive-report .report-pass {color:#20564E;background:#E2F2EF;border:1px solid #A8D6CF;}
    .executive-report .report-fail {color:#823C27;background:#FBE9E2;border:1px solid #DC704C;}
    .executive-report .dt-buttons .dt-button {background:#F6EADC!important;color:#20564E!important;
      border:1px solid #E4D0B7!important;border-radius:5px!important;padding:4px 8px!important;
      font-size:10px!important;font-weight:700!important;margin-right:4px!important;}
    .executive-report .dataTables_filter input {border:1px solid #E4D0B7;border-radius:5px;
      padding:4px 6px;outline:none;}
    .executive-report .dataTables_info,.executive-report .dataTables_paginate {font-size:10px;color:#55736C;}
    .executive-report .dataTables_scrollHead {border-radius:6px 6px 0 0;}
    .executive-report .report-period-control {display:flex;justify-content:flex-start;align-items:end;gap:22px;margin:-2px 0 10px;flex-wrap:wrap;}
    .executive-report .report-size-control {width:260px;max-width:100%;}
    .executive-report .report-size-control .irs {margin-top:-8px;}
    .executive-report .report-size-control label {font-size:11px;color:#55736C;font-weight:700;margin-bottom:3px;}
    .executive-report .report-period-control .form-group {margin:0;}
    .executive-report .report-period-control label {font-size:11px;color:#55736C;font-weight:700;margin-bottom:3px;}
    .executive-report .report-period-control select {height:32px;font-size:12px;border:1px solid #E4D0B7;border-radius:5px;}
    body {background:#F6EADC;color:#20564E;font-family:Arial,sans-serif;}
    .well {background:white;border:1px solid #F1E5D6;border-radius:10px;}
    /* Full-width forest header with demo branding on the right. */
    .topbar {position:relative;display:flex;align-items:stretch;width:100%;margin:12px 0 18px;
      border-radius:10px;overflow:hidden;min-height:132px;
      /* Scenario Controls header treatment, stretched so the lighter shade
         builds steadily all the way to the right edge. */
      background:
        radial-gradient(ellipse 75% 160% at 100% 0%,rgba(214,185,148,.20) 0%,rgba(214,185,148,0) 70%),
        linear-gradient(100deg,#20564E 0%,#20564E 55%,#20564E 100%);
      border-bottom:3px solid #DC704C;}
    .topbar-title,.topbar-logo {position:relative;z-index:1;}
    .topbar-title {flex:0 0 50%;width:50%;padding:18px 22px;background:transparent;
      color:#fff;display:flex;flex-direction:column;justify-content:center;min-width:0;}
    .topbar-logo {flex: 1;min-width: 0;display: flex;justify-content: flex-end;align-items: center;
      overflow: visible;padding-right: 20px;}
    .topbar-logo img {max-width: none !important;flex-shrink: 0;}
    .topbar-logo-placeholder {font-size:12px;color:#F6EADC;text-align:right;}
    .topbar h2 {margin:0 0 6px;font-weight:700;color:#fff;}
    .topbar p {margin:0;color:#F6EADC;}
    @media (max-width:700px) {
      .topbar-title {padding:14px;}
      .topbar-logo {padding:10px;}
      .topbar h2 {font-size:19px;}
      .topbar-logo img {max-height:80px;}
    }
    .metric {background:white;border:1px solid #F1E5D6;border-radius:10px;padding:16px;margin-bottom:14px;min-height:95px;}
    .metric-label {font-size:12px;text-transform:uppercase;letter-spacing:.07em;color:#55736C;}
    .metric-value {font-size:26px;font-weight:700;margin-top:7px;color:#20564E;}
    /* Summary-only compact metric tiles. */
    .summary-compact-tiles .metric {padding:10px 14px;margin-bottom:8px;min-height:73px;}
    .summary-compact-tiles .metric-value {font-size:24px;margin-top:3px;line-height:1.2;}
    .summary-compact-tiles .metric-label {line-height:1.25;}
    /* Summary sweep-status tile: red=100%, amber=80%, green=pro-rata. */
    .metric.sweep-100 {background:#FBE9E2;border-color:#DC704C;}
    .metric.sweep-100 .metric-label,.metric.sweep-100 .metric-value {color:#823C27;}
    .metric.sweep-80 {background:#F4E5D0;border-color:#D6B994;}
    .metric.sweep-80 .metric-label,.metric.sweep-80 .metric-value {color:#70502F;}
    .metric.sweep-pro-rata {background:#E2F2EF;border-color:#A8D6CF;}
    .metric.sweep-pro-rata .metric-label {color:#20564E;}
    .metric.sweep-pro-rata .metric-value {color:#20564E;}
    /* Threshold-based Summary tiles reuse the established red/green palette. */
    .metric.threshold-high {background:#FBE9E2;border-color:#DC704C;}
    .metric.threshold-high .metric-label,.metric.threshold-high .metric-value {color:#823C27;}
    .metric.threshold-mid {background:#F4E5D0;border-color:#D6B994;}
    .metric.threshold-mid .metric-label,.metric.threshold-mid .metric-value {color:#70502F;}
    .metric.threshold-low {background:#E2F2EF;border-color:#A8D6CF;}
    .metric.threshold-low .metric-label {color:#20564E;}
    .metric.threshold-low .metric-value {color:#20564E;}

    .section-note {color:#55736C;font-size:12px;margin:6px 0 12px;}
    /* Summary: event navigation sits to the right of the as-of date note. */
    .summary-date-actions {display:flex;align-items:flex-end;justify-content:space-between;gap:14px;min-height:62px;}
    .summary-date-note {flex:1;min-width:0;margin-bottom:11px;}
    .summary-event-nav {flex-shrink:0;text-align:left;margin-bottom:10px;}
    .summary-event-nav-label {display:block;color:#55736C;font-size:12px;font-weight:700;margin-bottom:5px;}
    .summary-event-buttons {display:flex;gap:6px;justify-content:flex-end;}
    .summary-event-buttons .btn {border-radius:8px;font-weight:600;color:#20564E;border-color:#E4D0B7;}
    @media(max-width:900px) {.summary-date-actions {flex-wrap:wrap;}.summary-event-nav {margin-left:auto;}}

    /* Summary: emphasize dates with principal events, including partial paydowns. */
    .summary-principal-event {margin:8px 0 14px;padding:13px 16px;border:1px solid #E4D0B7;
      border-left:5px solid #249D94;border-radius:9px;background:#F6EADC;color:#20564E;}
    .summary-principal-event strong {font-weight:700;}
    .summary-principal-event .partial-event-tag {display:inline-block;margin-left:9px;
      padding:4px 8px;border-radius:5px;background:#F4E5D0;border:1px solid #D6B994;
      color:#70502F;font-size:12px;font-weight:700;}
    /* Main navigation: polished, compact tabs with a strong active state. */
    #mainContentAnchor + .tabbable > .nav-tabs,
    #mainContentAnchor ~ .tabbable > .nav-tabs {
      display:flex;flex-wrap:wrap;align-items:center;gap:7px;
      margin:0 0 20px;padding:7px;
      background:#F6EADC;border:1px solid #F1E5D6;
      border-radius:12px;box-shadow:0 2px 8px rgba(32,86,78,.035);
    }
    #mainContentAnchor ~ .tabbable > .nav-tabs > li {float:none;margin:0;}
    #mainContentAnchor ~ .tabbable > .nav-tabs > li > a {
      display:block;margin:0;padding:11px 15px;border:1px solid transparent;
      border-radius:8px;background:transparent;color:#55736C;
      font-size:13px;font-weight:600;line-height:1.35;
      white-space:nowrap;transition:background .15s,color .15s,box-shadow .15s;
    }
    #mainContentAnchor ~ .tabbable > .nav-tabs > li > a:hover,
    #mainContentAnchor ~ .tabbable > .nav-tabs > li > a:focus {
      background:#fff;color:#20564E;border-color:#F1E5D6;
    }
    #mainContentAnchor ~ .tabbable > .nav-tabs > li.active > a,
    #mainContentAnchor ~ .tabbable > .nav-tabs > li.active > a:hover,
    #mainContentAnchor ~ .tabbable > .nav-tabs > li.active > a:focus {
      background:#20564E;color:#fff;border-color:#20564E;
      font-weight:700;box-shadow:0 3px 9px rgba(32,86,78,.18);
    }
    #mainContentAnchor ~ .tabbable > .nav-tabs > li > a:focus-visible {
      outline:2px solid #249D94;outline-offset:2px;
    }
    @media(max-width:767px) {
      #mainContentAnchor ~ .tabbable > .nav-tabs {gap:5px;padding:6px;}
      #mainContentAnchor ~ .tabbable > .nav-tabs > li > a {padding:9px 11px;font-size:12px;}
    }
    .warn-note {padding:12px;background:#F4E5D0;border-left:4px solid #D6B994;margin:10px 0;}
    
    /* Scenario toggle: match the compact, rounded navigation tab styling. */
    .topbar .controls-toggle.btn {
      margin-top:10px;padding:11px 15px;border-radius:8px;
      background:#F6EADC;color:#20564E;border:1px solid #F1E5D6;
      font-size:13px;font-weight:700;line-height:1.35;
      box-shadow:0 3px 9px rgba(0,0,0,.14);
      transition:background .15s,color .15s,box-shadow .15s;
    }
    .topbar .controls-toggle.btn:hover,
    .topbar .controls-toggle.btn:focus {
      background:#fff;color:#20564E;border-color:#F1E5D6;
      box-shadow:0 4px 12px rgba(0,0,0,.2);
    }
    .topbar .controls-toggle.btn:focus-visible {
      outline:2px solid #249D94;outline-offset:2px;
    }
    .dataTables_wrapper {width:100%;}
    .dataTables_scrollBody {max-width:100%;}
    /* Loan Inputs: one table for header and body; no DataTables header clone.
       Both axes scroll in the same container, so sidebar resizing cannot
       separate header widths from their data columns. */
    #input_table .dataTables_wrapper,
    #input_table .dt-container {
      max-height: 550px;
      overflow: auto;
      width: 100%;
      position: relative;
    }
    #input_table table.dataTable {
      width: max-content !important;
      min-width: 100%;
      margin: 0 !important;
      border-collapse: separate;
      border-spacing: 0;
    }
    #input_table table.dataTable thead th,
    #input_table table.dataTable thead td {
      position: sticky;
      top: 0;
      z-index: 5;
      background: #F6EADC !important;
      box-shadow: 0 1px 0 #E4D0B7;
    }
    /* Loan Inputs: freeze the Loan Name column during horizontal scroll. */
    #input_table table.dataTable tbody td:first-child {
      position: sticky;
      left: 0;
      z-index: 3;
      background-color: #F6EADC !important;
      border-right: 1px solid #E4D0B7 !important;
      box-shadow: 4px 0 6px -4px rgba(32,86,78,.18);
      font-weight: 700;
      color: #20564E;
      white-space: nowrap;
    }
    #input_table table.dataTable tbody tr:hover td:first-child {
      background-color: #F6EADC !important;
    }
    #input_table table.dataTable thead th:first-child,
    #input_table table.dataTable thead td:first-child {
      left: 0;
      z-index: 6;
      border-right: 1px solid #E4D0B7 !important;
      box-shadow: 0 1px 0 #E4D0B7, 4px 0 6px -4px rgba(32,86,78,.18);
    }
    /* Non-scrolling detail tables should span the resized main panel. */
    #allocations table.dataTable { width:100% !important; }
    #collateral_removals table.dataTable { width:100% !important; }
    #loan_states table.dataTable { width:100% !important; }



    /* Scenario control panel: visual styling only (IDs and inputs unchanged). */
    .scenario-sidebar.well {padding:0;overflow:hidden;border:1px solid #F1E5D6;
      border-radius:12px;box-shadow:0 2px 8px rgba(32,86,78,.035),0 10px 28px rgba(32,86,78,.06);background:#fff;}

    /* Header: same forest as the topbar, with a quiet depth gradient and accent rule. */
    .scenario-sidebar-header {position:relative;padding:20px 20px 17px;color:#fff;
      background:linear-gradient(135deg,#20564E 0%,#20564E 100%);
      border-bottom:3px solid #DC704C;overflow:hidden;}
    .scenario-sidebar-header::after {content:"";position:absolute;right:-38px;top:-46px;
      width:140px;height:140px;border-radius:50%;
      background:radial-gradient(circle,rgba(214,185,148,.18) 0%,rgba(214,185,148,0) 70%);pointer-events:none;}
    .scenario-sidebar-header .eyebrow {font-size:10px;letter-spacing:1.7px;
      font-weight:700;text-transform:uppercase;color:#D6B994;margin-bottom:5px;}
    .scenario-sidebar-header .eyebrow:empty {display:none;}
    .scenario-sidebar-header h3 {position:relative;margin:0 0 5px;font-size:19px;font-weight:700;
      letter-spacing:-.2px;color:#fff;display:flex;align-items:center;gap:10px;}
    .scenario-sidebar-header h3 .header-icon {display:inline-flex;align-items:center;justify-content:center;
      width:30px;height:30px;border-radius:8px;background:rgba(255,255,255,.10);
      border:1px solid rgba(255,255,255,.16);font-size:13px;color:#F6EADC;flex-shrink:0;}
    .scenario-sidebar-header p {position:relative;margin:0;color:#F6EADC;font-size:12px;line-height:1.5;}

    /* Sections: numbered chip + title + hairline rule. */
    .scenario-sidebar-section {padding:17px 18px 16px;border-bottom:1px solid #F1E5D6;}
    .scenario-sidebar-section:last-child {border-bottom:0;}
    .scenario-sidebar-section.run-section {background:#FCF8F3;}
    .scenario-section-title {display:flex;align-items:center;gap:9px;margin:0 0 14px;
      color:#20564E;font-weight:700;font-size:11px;letter-spacing:.08em;text-transform:uppercase;}
    .scenario-section-title::after {content:"";flex:1;height:1px;background:#F1E5D6;margin-left:3px;}
    .scenario-section-index {display:inline-flex;align-items:center;justify-content:center;
      flex-shrink:0;width:24px;height:24px;border-radius:7px;background:#20564E;
      color:#fff;font-size:10px;font-weight:800;letter-spacing:.02em;
      box-shadow:0 2px 5px rgba(32,86,78,.18);}

    /* Labels, spacing, help text. */
    .scenario-sidebar .control-label {color:#20564E;font-size:12px;font-weight:700;margin-bottom:8px;line-height:1.4;}
    .scenario-sidebar .form-group {margin-bottom:12px;}
    .scenario-sidebar .form-group:last-child {margin-bottom:0;}
    .scenario-help {font-size:11px;color:#55736C;line-height:1.55;margin:6px 0 14px;}
    .scenario-sidebar-section > .scenario-help:last-child {margin-bottom:0;}
    .scenario-sidebar .radio-group-help {padding:8px 10px;margin:2px 0 16px;background:#FCF8F3;
      border-left:3px solid #E4D0B7;border-radius:0 6px 6px 0;}
    .scenario-sidebar #export_inputs + .scenario-help,
    .scenario-sidebar #reset + .scenario-help {text-align:center;}

    /* Radio options: selectable cards with a custom indicator. */
    .scenario-sidebar .shiny-options-group {display:flex;flex-direction:column;gap:6px;}
    .scenario-sidebar .radio {margin:0;padding:0;}
    .scenario-sidebar .radio label {display:flex;align-items:center;gap:10px;
      padding:10px 11px;margin:0;border:1px solid #F1E5D6;min-height:0;
      border-radius:8px;background:#FCF8F3;color:#20564E;font-size:12px;font-weight:400;line-height:1.4;
      cursor:pointer;transition:border-color .15s,background .15s,box-shadow .15s;}
    .scenario-sidebar .radio label:hover {border-color:#E4D0B7;background:#fff;}
    .scenario-sidebar .radio input[type=radio] {-webkit-appearance:none;appearance:none;
      position:static;margin:0;flex-shrink:0;width:16px;height:16px;border-radius:50%;
      border:1.5px solid #E4D0B7;background:#fff;cursor:pointer;
      transition:border-color .15s,box-shadow .15s,background .15s;}
    .scenario-sidebar .radio input[type=radio]:checked {border-color:#249D94;background:#249D94;
      box-shadow:inset 0 0 0 3px #fff;}
    .scenario-sidebar .radio input[type=radio]:focus-visible {outline:2px solid #249D94;outline-offset:2px;}
    .scenario-sidebar .radio label:has(input:checked) {border-color:#249D94;
      background:#E2F2EF;color:#20564E;font-weight:600;box-shadow:0 0 0 3px rgba(36,157,148,.07);}

    /* Checkboxes rendered as toggle switches. */
    .scenario-sidebar .checkbox {margin:0 0 6px;}
    .scenario-sidebar .checkbox label {display:flex;align-items:flex-start;gap:11px;padding:0;
      font-size:12px;font-weight:400;color:#20564E;line-height:1.5;cursor:pointer;}
    .scenario-sidebar .checkbox input[type=checkbox] {-webkit-appearance:none;appearance:none;
      position:relative;margin:1px 0 0;flex-shrink:0;width:32px;height:18px;border-radius:9px;
      background:#E4D0B7;cursor:pointer;transition:background .18s;}
    .scenario-sidebar .checkbox input[type=checkbox]::before {content:"";position:absolute;
      top:2px;left:2px;width:14px;height:14px;border-radius:50%;background:#fff;
      box-shadow:0 1px 3px rgba(32,86,78,.28);transition:transform .18s ease;}
    .scenario-sidebar .checkbox input[type=checkbox]:checked {background:#249D94;}
    .scenario-sidebar .checkbox input[type=checkbox]:checked::before {transform:translateX(14px);}
    .scenario-sidebar .checkbox input[type=checkbox]:focus-visible {outline:2px solid #249D94;outline-offset:2px;}
    .scenario-sidebar .checkbox label:has(input:checked) {color:#20564E;}

    /* Text and file inputs. */
    .scenario-sidebar .form-control {height:38px;border-radius:8px;border-color:#E4D0B7;
      box-shadow:none;font-size:13px;color:#20564E;transition:border-color .15s,box-shadow .15s;}
    .scenario-sidebar .form-control:focus {border-color:#249D94;box-shadow:0 0 0 3px rgba(36,157,148,.12);}
    .scenario-sidebar #initial_repo_balance {font-weight:700;font-size:14px;letter-spacing:.01em;
      font-variant-numeric:tabular-nums;background:#FCF8F3;}
    .scenario-sidebar .shiny-input-container:has(input[type=file]) {margin-bottom:12px;}
    .scenario-sidebar .input-group {display:flex;width:100%;border:1px dashed #E4D0B7;border-radius:8px;
      background:#FCF8F3;padding:4px;transition:border-color .15s,background .15s;}
    .scenario-sidebar .input-group:hover {border-color:#249D94;background:#FCF8F3;}
    .scenario-sidebar .input-group .input-group-btn {width:auto;display:block;}
    .scenario-sidebar .input-group .form-control {flex:1;height:32px;border:0;background:transparent;
      font-size:12px;color:#55736C;box-shadow:none;padding:6px 9px;}
    .scenario-sidebar .btn.btn-file {display:inline-block;width:auto;height:32px;border-radius:6px!important;background:#20564E;border-color:#20564E;
      color:#fff;font-size:12px;font-weight:700;padding:6px 12px;}
    .scenario-sidebar .btn.btn-file:hover,.scenario-sidebar .btn.btn-file:focus {background:#20564E;border-color:#20564E;color:#fff;}
    .scenario-sidebar .progress {height:5px;margin:7px 0 0;border-radius:5px;background:#F1E5D6;box-shadow:none;}
    .scenario-sidebar .progress-bar {background:#249D94;font-size:0;box-shadow:none;}

    /* Buttons. */
    .scenario-sidebar .btn {border-radius:8px;font-weight:600;transition:background .15s,border-color .15s,box-shadow .15s,transform .15s;}
    .scenario-sidebar .btn:focus-visible {outline:2px solid #249D94;outline-offset:2px;}
    .scenario-sidebar .btn .fa,.scenario-sidebar .btn .fas,.scenario-sidebar .btn svg {margin-right:6px;}
    .scenario-sidebar .btn-default,
    .scenario-sidebar .shiny-download-link {display:block;width:100%;padding:9px 12px;text-align:center;
      background:#fff;border:1px solid #E4D0B7;color:#20564E;font-size:12px;}
    .scenario-sidebar .btn-default:hover,.scenario-sidebar .btn-default:focus,
    .scenario-sidebar .shiny-download-link:hover,.scenario-sidebar .shiny-download-link:focus {
      background:#F6EADC;border-color:#D6B994;color:#20564E;}
    .scenario-sidebar .btn-default .fa,.scenario-sidebar .shiny-download-link .fa {color:#249D94;}
    .scenario-sidebar .btn-primary {display:block;width:100%;padding:12px 12px;
      background:linear-gradient(180deg,#20564E 0%,#20564E 100%);border-color:#20564E;
      font-size:13px;font-weight:700;letter-spacing:.01em;color:#ffffff !important;
      box-shadow:0 3px 9px rgba(32,86,78,.25);}
    .scenario-sidebar .btn-primary:hover,.scenario-sidebar .btn-primary:focus {
      background:#20564E;border-color:#20564E;color:#ffffff !important;
      box-shadow:0 5px 14px rgba(32,86,78,.30);transform:translateY(-1px);}
    .scenario-sidebar .btn-primary:active {transform:translateY(0);box-shadow:0 2px 6px rgba(32,86,78,.25);}
    .scenario-sidebar .btn-primary .fa {color:#F6EADC;}
    .scenario-sidebar #reset {margin-top:8px;}

    /* Run & export: status card and grouped exports. */
    .scenario-sidebar #status {position:relative;font-family:Arial,sans-serif;font-size:11px;color:#20564E;
      background:#fff;border:1px solid #F1E5D6;border-left:3px solid #249D94;border-radius:7px;
      padding:24px 11px 9px;margin:12px 0 0;white-space:pre-wrap;line-height:1.5;}
    .scenario-sidebar #status::before {content:"Model status";position:absolute;top:7px;left:11px;
      font-size:9.5px;font-weight:800;letter-spacing:.12em;text-transform:uppercase;color:#55736C;}
    .scenario-export-group {margin-top:14px;padding-top:12px;border-top:1px solid #F1E5D6;}
    .scenario-export-label {font-size:9.5px;font-weight:800;letter-spacing:.12em;text-transform:uppercase;
      color:#55736C;margin-bottom:7px;}
    .scenario-export-group .shiny-download-link + .shiny-download-link {margin-top:6px;}

    @media (max-width: 991px) {.scenario-sidebar-section {padding:14px 12px;}
      .scenario-sidebar-header {padding:16px 12px 14px;}}

    /* DataTables: center header and body cells on every tab (DT 1.x and 2.x,
       including scrollX header clones and redraws after sorting). */
    .dataTables_wrapper table.dataTable thead th,
    .dataTables_wrapper table.dataTable thead td,
    .dataTables_wrapper table.dataTable tbody th,
    .dataTables_wrapper table.dataTable tbody td,
    .dataTables_wrapper .dataTables_scrollHead th,
    .dataTables_wrapper .dataTables_scrollHead td,
    .dt-scroll-head thead th,
    .dataTables_wrapper table.dataTable thead th > div,
    .dataTables_wrapper table.dataTable thead th > span,
    .dataTables_wrapper table.dataTable thead th .dt-column-title,
    .dataTables_wrapper table.dataTable thead th .dt-column-order,
    .dt-scroll-head thead th .dt-column-title {
      text-align: center !important;
    }
    .dataTables_wrapper table.dataTable thead th > div,
    .dataTables_wrapper table.dataTable thead th .dt-column-header,
    .dt-scroll-head thead th .dt-column-header {
      justify-content: center !important;
    }

    /* Trigger status icons (Repayment Detail comparisons). */
    .trigger-icon {display:inline-flex;align-items:center;justify-content:center;
      width:22px;height:22px;border-radius:50%;color:#fff;font-size:12px;vertical-align:middle;}
    .trigger-icon.clear {background-color:#249D94;}
    .trigger-icon.triggered {background-color:#DC704C;}

    /* Dark-blue header for Allocation Breakdown only */
    .payoff-section-header.allocation-header {
      background: #20564E;
      border-bottom: 1px solid #20564E;
      border-left: 5px solid #20564E;
    }

   .payoff-section-header.allocation-header h3 {
     color: #ffffff;
    }

    /* Clear visual hierarchy for the three payoff trigger comparisons. */
    
    .payoff-section {
      background: #ffffff;
      border: 1px solid #E4D0B7;
      border-radius: 12px;
      margin: 20px 0 24px;
      overflow: hidden;
      box-shadow: 0 2px 7px rgba(32,86,78,.06);
    }
    .payoff-section-header {
      background: #F6EADC;
      border-bottom: 1px solid #E4D0B7;
      border-left: 5px solid #249D94;
      padding: 15px 20px 13px;
    }
    .payoff-section-header h3 {
      font-size: 19px;
      line-height: 1.35;
      font-weight: 700;
      color: #20564E;
      margin: 0 0 4px;
    }
    .payoff-section-subtitle {
      font-size: 12px;
      color: #55736C;
      margin: 0;
    }

    /* Collapsible comparison metrics. Headers are keyboard accessible. */
    .payoff-section-header.metric-toggle {padding:0;}
    .metric-toggle-button {display:flex;align-items:center;justify-content:space-between;
      width:100%;padding:15px 20px 13px;border:0;background:transparent;
      text-align:left;cursor:pointer;color:#20564E;}
    .metric-toggle-button:hover,.metric-toggle-button:focus {background:#F6EADC;outline-offset:-3px;}
    .metric-toggle-button h3 {margin:0;}
    .metric-toggle-button .collapse-chevron {font-size:15px;color:#249D94;transition:transform .15s ease;}
    .metric-toggle-button.collapsed .collapse-chevron {transform:rotate(-90deg);}
    .payoff-section .collapse.in .payoff-section-body {border-top:1px solid #E4D0B7;}
    .payoff-section-body { padding: 18px 20px 12px; }
    .payoff-section .metric {
      background: #FCF8F3;
      border-color: #F1E5D6;
      min-height: 104px;
    }
    .payoff-section .metric-value { font-size: 24px; }
    .payoff-section-body > .shiny-html-output { width: 100%; }
    @media (max-width: 767px) {
      .payoff-section-body { padding: 14px 12px 8px; }
      .payoff-section-header { padding: 13px 14px; }
    }
    .payoff-sticky-header {
      position: sticky;
      top: 0;
      z-index: 1000;
      background: #F6EADC;
      padding: 12px 0 8px;
      border-bottom: 1px solid #F1E5D6;
    }

    /* Repayment Calendar: one table for header, filters and body. */
    #timeline table.dataTable { width: 100% !important; }
    #timeline .dataTables_wrapper,
    #timeline .dt-container { width: 100%; overflow-x: auto; }
    /* Repayment Calendar: center DT headers at every panel width. */
    #timeline table.dataTable thead th,
    #timeline table.dataTable thead td,
    #timeline .dataTables_scrollHead thead th,
    #timeline .dt-scroll-head thead th {
      text-align: center !important;
      vertical-align: middle !important;
    }
    #timeline .dt-column-header {
      display: flex !important;
      justify-content: center !important;
      align-items: center !important;
      width: 100%;
    }
    #timeline .dt-column-title {text-align: center !important;}

    /* Keep the selected payoff and its principal proceeds summary visible. */
    .payoff-sticky-header .payoff-navigation {
      display: flex;
      align-items: flex-end;
      gap: 5px;
      margin-bottom: 10px;
    }
    .payoff-navigation-selector { flex: 0 1 305px; width: 420px; min-width: 0; }
    .payoff-navigation .btn { margin-bottom: 0; white-space: nowrap; }
    .partial-event-callout {display:inline-flex;align-items:center;gap:8px;align-self:flex-end;
      margin-bottom:0;margin-left:5px;padding:9px 13px;border:1px solid #D6B994;border-radius:7px;
      background:#F4E5D0;color:#70502F;font-weight:700;font-size:12px;white-space:nowrap;}
    .partial-event-callout .fa {font-size:14px;}
    /* Specified Asset Step-Down: green, matching the pro-rata / clear tiles. */
    .partial-event-callout.step-down-callout {background:#E2F2EF;border-color:#A8D6CF;color:#20564E;}
    .payoff-sticky-header .metric {
      padding: 10px 12px;
      min-height: 72px;
      margin-bottom: 6px;
    }
    .payoff-sticky-header .metric-value { font-size: 21px; margin-top: 4px; }
    .payoff-sticky-header .shiny-html-output p { margin-bottom: 3px; }
    @media (max-width: 767px) {
      .payoff-sticky-header .payoff-navigation { flex-wrap: wrap; }
      .payoff-navigation-selector { flex-basis: 100%; width: 100%; }
    }
    .payoff-sticky-header .form-group {margin-bottom:0;}
/* Portfolio edition: restrained editorial financial dashboard. */
body {background:#faf8f5;color:#263b37;font-family:system-ui,-apple-system,BlinkMacSystemFont,"Segoe UI",sans-serif;font-size:13px;line-height:1.55;}
body > .container-fluid {max-width:1920px;padding:0 30px 30px;}
.topbar {min-height:150px;margin:24px 0 24px;border:0;border-radius:18px;background:linear-gradient(110deg,#173e38,#20564E 72%,#2b6c60);box-shadow:0 12px 30px rgba(32,86,78,.12);}
.topbar-title {flex:1;width:auto;padding:24px 30px;}
.topbar h2 {font-size:30px;font-weight:650;letter-spacing:-1.2px;line-height:1.15;}
.topbar p {color:#e0e9e4;font-size:13px;}
.topbar-logo {flex:0 0 auto;padding:24px 30px;}
.topbar-logo-placeholder {color:#F6EADC;font-size:10px;font-weight:650;letter-spacing:1.5px;border:1px solid rgba(246,234,220,.35);border-radius:30px;padding:9px 15px;}
.topbar .controls-toggle.btn {background:transparent;color:#fff;border:1px solid rgba(255,255,255,.35);box-shadow:none;padding:7px 12px;font-size:12px;margin-top:14px;}
.topbar .controls-toggle.btn:hover,.topbar .controls-toggle.btn:focus {background:#F6EADC;color:#20564E;box-shadow:none;}
#mainContentAnchor ~ .tabbable > .nav-tabs {background:transparent;border:0;border-bottom:1px solid #e3ded5;border-radius:0;box-shadow:none;padding:0;gap:3px;margin-bottom:24px;}
#mainContentAnchor ~ .tabbable > .nav-tabs > li > a {border:0;border-bottom:3px solid transparent;border-radius:0;padding:12px 12px;color:#52645e;font-size:12px;}
#mainContentAnchor ~ .tabbable > .nav-tabs > li.active > a,#mainContentAnchor ~ .tabbable > .nav-tabs > li.active > a:hover,#mainContentAnchor ~ .tabbable > .nav-tabs > li.active > a:focus {background:transparent;color:#20564E;border:0;border-bottom:3px solid #249D94;box-shadow:none;}
.tab-content .well,.payoff-section,.scenario-sidebar.well {background:#fff;border:1px solid #e7e4dd;border-radius:14px;box-shadow:0 3px 12px rgba(32,86,78,.035);}
.tab-content .well {padding:22px 24px;margin-bottom:22px;}
.tab-content .well > h4,.tab-content .tab-pane > h4 {font-size:17px;letter-spacing:-.35px;font-weight:650;color:#20564E;margin-bottom:16px;}
.metric,.payoff-section .metric {background:#fff;border:1px solid #e7e4dd;border-radius:12px;box-shadow:0 2px 8px rgba(32,86,78,.035);padding:16px 18px;}
.summary-compact-tiles .metric {padding:15px 16px;min-height:91px;margin-bottom:12px;}
.metric-label {font-size:10px;font-weight:650;letter-spacing:.075em;color:#60736b;}
.metric-value,.summary-compact-tiles .metric-value {font-size:27px;font-weight:650;letter-spacing:-.9px;font-variant-numeric:tabular-nums;margin-top:6px;}
.metric.sweep-100,.metric.threshold-high {background:#fff8f5;border-color:#efdcd4;border-left:3px solid #DC704C;}
.metric.sweep-80,.metric.threshold-mid {background:#fcf9f3;border-color:#eee4d5;border-left:3px solid #D6B994;}
.metric.sweep-pro-rata,.metric.threshold-low {background:#f4faf8;border-color:#dbece6;border-left:3px solid #249D94;}
.scenario-sidebar-header {background:#fff;color:#20564E;border-bottom:1px solid #e7e4dd;padding:22px 18px;}
.scenario-sidebar-header::after {display:none;}
.scenario-sidebar-header h3 {color:#20564E;font-size:17px;letter-spacing:-.4px;}
.scenario-sidebar-header h3 .header-icon {background:#eaf4f0;color:#20564E;border:0;}
.scenario-sidebar-header p {color:#60736b;}
.scenario-sidebar-section {border-color:#eeebe5;}
.scenario-sidebar-section.run-section {background:#f7f9f7;}
.scenario-sidebar .btn-primary {background:#20564E;border-color:#20564E;box-shadow:none;}
.payoff-section-header,.payoff-section-header.allocation-header {background:#fff;border:0;border-bottom:1px solid #e7e4dd;padding:17px 20px;}
.payoff-section-header.allocation-header h3,.payoff-section-header h3 {color:#20564E;font-size:17px;letter-spacing:-.3px;}
.payoff-section-header.metric-toggle {padding:0;}
.payoff-sticky-header {background:#faf8f5;border-color:#e7e4dd;}
.tab-content table.dataTable thead th,.tab-content .table > thead > tr > th {background:#f3f5f1;color:#20564E;border-bottom:1px solid #dce4dd;font-size:11px;font-weight:650;}
.tab-content table.dataTable tbody td {border-color:#eeeee9;padding-top:10px;padding-bottom:10px;font-variant-numeric:tabular-nums;}
.tab-content table.dataTable tbody tr:hover {background:#f3f8f5;}
.tab-content .form-control,.scenario-sidebar .form-control {border-color:#dce3dc;border-radius:8px;}
.tab-content .btn-default {border-color:#dce3dc;background:#fff;}
.summary-principal-event {background:#f4faf8;border-color:#dbece6;border-left:3px solid #249D94;}
@media(max-width:900px) {body > .container-fluid {padding:0 15px 20px;}.topbar-title {padding:20px;}.topbar h2 {font-size:24px;}.topbar-logo {padding:15px;}}
@media(max-width:650px) {.topbar {flex-direction:column;}.topbar-logo {justify-content:flex-start;padding:0 20px 18px;}.tab-content .well {padding:15px;}}
  ')
    ),
    tags$script(
      HTML(
        "
        /* Recalculate DataTables after the MAIN CONTENT changes width.
           Hiding the Bootstrap sidebar changes the content width without
           necessarily triggering a native window resize. */
        var repoAdjustPending = false;
        function centerCalendarHeaders() {
          var table = $('#timeline table.dataTable');
          if (!table.length) return;
          var wrapper = table.closest('.dataTables_wrapper, .dt-container');
          wrapper.find('thead th, thead td').css('text-align', 'center');
          wrapper.find('.dt-column-header').css({
            'display':'flex', 'justify-content':'center',
            'align-items':'center', 'width':'100%'
          });
          wrapper.find('.dt-column-title').css('text-align', 'center');
        }
        function adjustRepoTables() {
          if (repoAdjustPending) return;
          repoAdjustPending = true;
          window.requestAnimationFrame(function() {
            repoAdjustPending = false;
            if (!$.fn.dataTable) return;
            $.fn.dataTable.tables({visible:true,api:true}).columns.adjust();
            centerCalendarHeaders();
          });
        }
        $(document).on('draw.dt init.dt column-sizing.dt', '#timeline table', centerCalendarHeaders);
        $(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"]', adjustRepoTables);
        $(document).ready(function() {
          var anchor = document.getElementById('mainContentAnchor');
          var panel = anchor ? anchor.closest('.col-sm-9, .col-sm-12') : null;
          if (panel && window.ResizeObserver) {
            var lastWidth = -1;
            new ResizeObserver(function(entries) {
              var width = Math.round(entries[0].contentRect.width);
              if (width !== lastWidth) {
                lastWidth = width;
                adjustRepoTables();
                // Shiny plotOutput bindings resize on the window resize event.
                // Sidebar toggling changes the Bootstrap column width without
                // changing the viewport, so explicitly notify those bindings.
                $(window).trigger('resize');
              }
            }).observe(panel);
          }
        });
        
        $(document).on('shown.bs.collapse hidden.bs.collapse', adjustRepoTables);         /* Repayment Detail: collapse/expand every section, including tables. */
         function detailSections() {
           return $(
             '#measure_above_target, ' +
             '#measure_ltltv, ' +
             '#measure_office, ' +
             '#measure_reduction'
           );
         }
         $(document).on('click', '#toggle_all_detail', function() {
           var sections = detailSections();
           var shouldCollapse = sections.filter('.in').length > 0;
           sections.collapse(shouldCollapse ? 'hide' : 'show');
         });
         $(document).on('shown.bs.collapse hidden.bs.collapse',
           '#repayment_detail_anchor ~ .payoff-section > .collapse', function() {
             var body = $(this);
             var button = body.siblings('.payoff-section-header').find('.metric-toggle-button');
             var open = body.hasClass('in');
             button.toggleClass('collapsed', !open).attr('aria-expanded', String(open));
             var anyOpen = detailSections().filter('.in').length > 0;
             var iconClass = anyOpen ? 'fa-compress' : 'fa-expand';
             var label = anyOpen ? 'Collapse all' : 'Expand all';

             $('#toggle_all_detail')
               .find('i.fa')
               .attr('class', 'fa ' + iconClass);

             $('#toggle_all_detail')
               .contents()
               .filter(function() {
                 return this.nodeType === 3;
               })
               .remove();

             $('#toggle_all_detail').append(' ' + label);
             adjustRepoTables();
           });


        /* Principal Events: display dollar amounts with grouping and two decimals. */
        $(document).on('blur', '#partial_amount', function() {
          var raw = String($(this).val() || '').replace(/[$, ]/g, '');
          if (raw === '') raw = '0';
          var amount = Number(raw);
          if (!Number.isFinite(amount) || amount < 0) return;
          $(this).val('$' + amount.toLocaleString('en-US', {
            minimumFractionDigits: 2, maximumFractionDigits: 2
          })).trigger('change');
        });
        $(document).on('focus', '#partial_amount', function() {
          this.select();
        });

        /* Loan Inputs: native calendar for Est Payoff Date (fifth column).
           The date column is excluded from DT inline editing. */
        $(document).on('click', '#input_table table.dataTable tbody td:nth-child(5)', function(e) {
          if (!$.fn.dataTable || !$.fn.dataTable.isDataTable($(this).closest('table')[0])) return;
          var cell = $(this);
          var table = cell.closest('table').DataTable();
          var rowIndex = table.row(cell.closest('tr')).index();
          if (rowIndex === undefined || rowIndex === null) return;
          $('#loan-payoff-calendar-editor').remove();
          var oldDate = $.trim(cell.text());
          var picker = $('<input>', {id:'loan-payoff-calendar-editor', type:'date'});
          picker.val(/^[0-9]{4}-[0-9]{2}-[0-9]{2}$/.test(oldDate) ? oldDate : '');
          var offset = cell.offset();
          picker.css({position:'absolute', left:offset.left, top:offset.top,
                      width:Math.max(cell.outerWidth(),170), height:cell.outerHeight(),
                      zIndex:20000, background:'#fff', border:'2px solid #249D94',
                      borderRadius:'4px', boxSizing:'border-box'});
          $('body').append(picker);
          picker.on('change', function() {
            var value = this.value;
            if (value && window.Shiny) {
              Shiny.setInputValue('loan_payoff_date_calendar',
                {row:rowIndex + 1, value:value, nonce:Date.now()}, {priority:'event'});
            }
            picker.remove();
          });
          picker.on('keydown', function(ev) {
            if (ev.key === 'Escape') { picker.remove(); ev.preventDefault(); }
          });
          picker.on('blur', function() {
            setTimeout(function() { if (document.activeElement !== picker[0]) picker.remove(); }, 200);
          });
          picker.trigger('focus');
          if (picker[0].showPicker) {
            try { picker[0].showPicker(); } catch (err) { /* Browser fallback: click calendar icon */ }
          }
        });

    Shiny.addCustomMessageHandler('toggleScenarioControls', function(msg) {
      var sidebar = $('#scenarioControlAnchor').closest('.col-sm-3');
      var content = $('#mainContentAnchor').closest('.col-sm-9, .col-sm-12');
      if (msg.hidden) { sidebar.hide(); content.removeClass('col-sm-9').addClass('col-sm-12'); }
      else { sidebar.show(); content.removeClass('col-sm-12').addClass('col-sm-9'); }
      /* Wait for Bootstrap's grid to settle before measuring widths. */
      window.requestAnimationFrame(function() {
        window.requestAnimationFrame(function() {
          adjustRepoTables();
          $(window).trigger('resize');
          setTimeout(function() {
            adjustRepoTables();
            $(window).trigger('resize');
          }, 120);
        });
      });
    });
  "
      )
    )
  ),
  div(
    class = 'topbar',
    div(
      class = 'topbar-title',
      h2('CRE Facility Simulator'),
      p('Repayment analytics, portfolio exposure and scenario modeling'),
      div(actionButton('toggle_controls', 'Hide Scenario Controls', class = 'controls-toggle'))
    ),
    div(
      class = 'topbar-logo',
      div(class = 'topbar-logo-placeholder', 'PORTFOLIO DEMO / SYNTHETIC DATA')
    )
  ),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      class = 'scenario-sidebar',
      tags$span(id = 'scenarioControlAnchor'),
      div(class = 'scenario-sidebar-header',
          div(class = 'eyebrow'),
          tags$h3(span(class = 'header-icon', icon('sliders-h')), 'Scenario Controls'),
          tags$p('Configure your assumptions, then run the repayment waterfall')),
      div(class = 'scenario-sidebar-section',
          div(class = 'scenario-section-title',
              span(class = 'scenario-section-index', '01'), 'Source data'),
          fileInput('upload', 'Loan input workbook', accept = c('.xlsx')),
          downloadButton('export_inputs', 'Download current loan inputs'),
          p(class = 'scenario-help', 'Download loan inputs (or edit in Loan Inputs tab)'),
          actionButton('reset', 'Restore assumptions', icon = icon('refresh')),
          p(class = 'scenario-help', 'Restore the original loan assumptions')),
      div(class = 'scenario-sidebar-section',
          div(class = 'scenario-section-title',
              span(class = 'scenario-section-index', '02'), 'Collateral & releases'),
          radioButtons('specified_milestone', 'Specified Asset Trigger Step-Down',
                       choices = c('100% Lender / 0% Borrower' = 'continue',
                                   'Custom Lender / Borrower Split' = 'split',
                                    'Use Cash' = 'cash'),
                       selected = 'split'),
          conditionalPanel(
            condition = "input.specified_milestone == 'split' || input.specified_milestone == 'cash'",
            sliderInput('specified_cure_pct', 'Post-cure lender share (%)', min = cure_floor_pct(initial), max = 100, value = max(80, cure_floor_pct(initial)), step = 0.1, post = '%'),
            textOutput('specified_cure_label')
          ),
          p(class = 'scenario-help radio-group-help', 'Minimum lender share is the lowest target advance rate in the current loan inputs (rounded up to the nearest 0.1 percentage point). Applies to remaining proceeds after the specified asset trigger is cured during a 100% sweep, provided no other sequential trigger remains. Use Cash tests a pre-payoff Seller contribution and uses it only if net Seller cash improves versus the selected step-down split'),
          radioButtons('office_zero_repo', 'Office loans with $0 repo balance',
                       choices = c('Keep as facility collateral until payoff' = 'retain',
                                   'Assume collateral is released immediately' = 'remove'),
                       selected = 'remove'),
          p(class = 'scenario-help radio-group-help',
            'When enabled, an office loan with zero repo is unpledged, excluded from facility concentration, and its later payoff belongs to Seller')),
      div(class = 'scenario-sidebar-section',
          div(class = 'scenario-section-title',
              span(class = 'scenario-section-index', '03'), 'Waterfall preferences'),
          checkboxInput('spreadsheet_tiebreak',
                        'Use spreadsheet order to break equal distance-to-target ties', FALSE),
          p(class = 'scenario-help',
            'Off: break ties using higher participation-adjusted look-through LTV. On: use the original input row order'),
          checkboxInput('release_unallocated',
                        'Show unallocatable proceeds as conditional Seller release', TRUE)),
      div(class = 'scenario-sidebar-section',
          div(class = 'scenario-section-title',
              span(class = 'scenario-section-index', '04'), 'Facility inputs'),
          textInput('initial_repo_balance',
                    'Initial repo balance | January 1, 2027',
                    value = '$372,550,000'),
          p(class = 'scenario-help',
            'Used to measure cumulative repo reduction against illustrative milestones')),
      div(class = 'scenario-sidebar-section run-section',
          div(class = 'scenario-section-title',
              span(class = 'scenario-section-index', '05'), 'Run & export'),
          actionButton('run', 'Recalculate scenario', icon = icon('calculator'),
                       class = 'btn-primary'),
          p(class = 'scenario-help',
            'Changes to scenario controls take effect when you click Recalculate scenario'),
          verbatimTextOutput('status', placeholder = TRUE),
          div(class = 'scenario-export-group',
              div(class = 'scenario-export-label', 'Exports'),
              downloadButton('export_monthly_repo', 'Export Month-End Repo Balances'),
              downloadButton('export_csv', 'Export daily data to CSV')))
    ),
    mainPanel(
      width = 9,
      tags$span(id = 'mainContentAnchor'),
      tabsetPanel(
        id = 'tab',
        
        
        tabPanel(
          'Summary',
          fluidRow(column(
            3,
            dateInput('daily_asof', 'Inspect facility on date', value = as.Date('2027-01-01'))
          ), column(
            9,
            div(class = 'summary-date-actions',
                div(class = 'section-note summary-date-note',
                    'Choose a date, or click a row in the daily timeline below. Loan balances reflect all payoffs processed through that day'),
                div(class = 'summary-event-nav',
                    tags$span(class = 'summary-event-nav-label', 'Go to Event'),
                    div(class = 'summary-event-buttons',
                        actionButton('summary_today', 'Opening date', icon = icon('calendar')),
                        actionButton('summary_previous_event', 'Previous', icon = icon('chevron-left')),
                        actionButton('summary_next_event', 'Next', icon = icon('chevron-right'))))
            )
          )),
          uiOutput('daily_summary'),
          wellPanel(
            h4('Projected Repo Balance'),
            plotOutput('combined_plot', height = '430px'),
            downloadButton('download_combined_plot', 'Download Plot', icon = icon('download')),
            checkboxInput('presentation_colors', 'Use presentation palette', value = TRUE),
            radioButtons(
              'repo_plot_months', 'Viewing range',
              choices = c('6 months' = 6, '12 months' = 12,
                          '18 months' = 18, '24 months' = 24),
              selected = 6, inline = TRUE
            ),
          ),
          wellPanel(
            h4('Portfolio on Selected Date'),
            p(
              class = 'section-note',
              'Includes repaid loans at zero UPB and zero repo. Effective advance rate = repo / financed UPB; look-through LTV allocates property value based on retained participation share'
            ),
            DTOutput('daily_loan_table')
          ),
          wellPanel(
            h4('Payoff activity on selected date'),
            DTOutput('daily_events')
          ),
          wellPanel(
            h4('Principal allocations on selected date'),
            DTOutput('daily_allocations')
          ),
          wellPanel(
            h4('Daily timeline — click a date to drill down'),
            DTOutput('daily_calendar')
          )
        ),
        tabPanel(
          'Repayment Detail',
          tags$span(id = 'repayment_detail_anchor'),
          div(
            class = 'payoff-sticky-header',
            div(
              class = 'payoff-navigation',
              div(class = 'payoff-navigation-selector',
                  selectInput('event', 'Select Principal Event', choices = NULL)),
              actionButton('previous_payoff', 'Previous', icon = icon('chevron-left')),
              actionButton('next_payoff', 'Next', icon = icon('chevron-right')),
              actionButton('toggle_all_detail', 'Collapse all', icon = icon('compress'), style = 'margin-left: 5px'),
              uiOutput('partial_event_callout', inline = TRUE),
              uiOutput('specified_step_down_callout', inline = TRUE)
            ),
            uiOutput('event_metrics'),
            uiOutput('milestone_audit')
          ),
          
          div(
            class = 'payoff-section',
            div(class = 'payoff-section-header metric-toggle',
                tags$button(
                  type = 'button',
                  class = 'metric-toggle-button',
                  `data-toggle` = 'collapse',
                  `data-target` = '#measure_above_target',
                  `aria-expanded` = 'true',
                  `aria-controls` = 'measure_above_target',
                  h3('Loans Above Target Advance Rate'),
                  tags$span(class = 'collapse-chevron', icon('chevron-down'))
                )),
            div(id = 'measure_above_target', class = 'collapse in',
                div(class = 'payoff-section-body',
                    uiOutput('payoff_above_target_comparison')))
          ),
          div(
            class = 'payoff-section',
            div(class = 'payoff-section-header metric-toggle',
                tags$button(
                  type = 'button',
                  class = 'metric-toggle-button',
                  `data-toggle` = 'collapse',
                  `data-target` = '#measure_ltltv',
                  `aria-expanded` = 'true',
                  `aria-controls` = 'measure_ltltv',
                  h3('Facility Look-Through LTV'),
                  tags$span(class = 'collapse-chevron', icon('chevron-down'))
                )),
            div(id = 'measure_ltltv', class = 'collapse in',
                div(class = 'payoff-section-body',
                    uiOutput('payoff_ltltv_comparison')))
          ),
          div(
            class = 'payoff-section',
            div(class = 'payoff-section-header metric-toggle',
                tags$button(
                  type = 'button',
                  class = 'metric-toggle-button',
                  `data-toggle` = 'collapse',
                  `data-target` = '#measure_office',
                  `aria-expanded` = 'true',
                  `aria-controls` = 'measure_office',
                  h3('Office Concentration'),
                  tags$span(class = 'collapse-chevron', icon('chevron-down'))
                )),
            div(id = 'measure_office', class = 'collapse in',
                div(class = 'payoff-section-body',
                    uiOutput('payoff_office_comparison')))
          ),
          div(
            class = 'payoff-section',
            div(class = 'payoff-section-header metric-toggle',
                tags$button(
                  type = 'button',
                  class = 'metric-toggle-button',
                  `data-toggle` = 'collapse',
                  `data-target` = '#measure_reduction',
                  `aria-expanded` = 'true',
                  `aria-controls` = 'measure_reduction',
                  h3('Purchase Price Reduction'),
                  tags$span(class = 'collapse-chevron', icon('chevron-down'))
                )),
            div(id = 'measure_reduction', class = 'collapse in',
                div(class = 'payoff-section-body',
                    uiOutput('payoff_reduction_comparison')))
          ),
          div(
            class = 'payoff-section',
            
            div(class = 'payoff-section-header allocation-header metric-toggle',
                tags$button(type = 'button', class = 'metric-toggle-button',
                            `data-toggle` = 'collapse', `data-target` = '#detail_allocations',
                            `aria-expanded` = 'true', `aria-controls` = 'detail_allocations',
                            h3('Allocation Breakdown'),
                            tags$span(class = 'collapse-chevron', icon('chevron-down')))),
            div(id = 'detail_allocations', class = 'collapse in',
                div(class = 'payoff-section-body', uiOutput('cash_comparison'), DTOutput('allocations')))
          ),
          div(class = 'payoff-section',
              div(class = 'payoff-section-header metric-toggle',
                  tags$button(type = 'button', class = 'metric-toggle-button',
                              `data-toggle` = 'collapse', `data-target` = '#detail_paydown_reason',
                              `aria-expanded` = 'true', `aria-controls` = 'detail_paydown_reason',
                              h3('Why each loan received a paydown'),
                              tags$span(class = 'collapse-chevron', icon('chevron-down')))),
              div(id = 'detail_paydown_reason', class = 'collapse in',
                  div(class = 'payoff-section-body',
                      p(class = 'section-note',
                        'Each step is ranked using balances immediately BEFORE that allocation. ',
                        'Selected rows show the actual recipient; alternative rows show other eligible loans. ',
                        'The ranking is recalculated after each allocation'),
                      uiOutput('paydown_explanation'), DTOutput('paydown_ranking')))),
          div(class = 'payoff-section',
              div(class = 'payoff-section-header metric-toggle',
                  tags$button(type = 'button', class = 'metric-toggle-button',
                              `data-toggle` = 'collapse', `data-target` = '#detail_collateral',
                              `aria-expanded` = 'true', `aria-controls` = 'detail_collateral',
                              h3('Office collateral removals caused by this payoff'),
                              tags$span(class = 'collapse-chevron', icon('chevron-down')))),
              div(id = 'detail_collateral', class = 'collapse in',
                  div(class = 'payoff-section-body', DTOutput('collateral_removals')))),
          div(class = 'payoff-section',
              div(class = 'payoff-section-header metric-toggle',
                  tags$button(type = 'button', class = 'metric-toggle-button',
                              `data-toggle` = 'collapse', `data-target` = '#detail_loan_states',
                              `aria-expanded` = 'true', `aria-controls` = 'detail_loan_states',
                              h3('Loan balances immediately after selected payoff'),
                              tags$span(class = 'collapse-chevron', icon('chevron-down')))),
              div(id = 'detail_loan_states', class = 'collapse in',
                  div(class = 'payoff-section-body', DTOutput('loan_states'))))
        ),
        tabPanel(
          'Repayment Calendar',
          fluidRow(column(
            4, selectInput('month', 'Month', choices = NULL)
          ), column(
            4, radioButtons(
              'timeline_mode',
              'View',
              c('Monthly summary' = 'month', 'Daily detail' = 'day'),
              inline = TRUE
            )
          )),
          DTOutput('timeline'),
          tags$p(
            class = 'section-note',
            'Select Daily detail to expand the selected month. All payoff dates identify the originating loan.'
          )
        ),
        tabPanel(
          'Principal Events',
          p(class = 'section-note', 'Enter partial principal repayments. Multiple payments per loan are allowed. Dates must precede the final payoff date.'),
          fluidRow(column(4, selectInput('partial_loan','Loan Name',choices=sort(initial[['Loan Name']]))),
                   column(4, dateInput('partial_date','Payment Date',value=as.Date('2027-03-01'))),
                   column(4, textInput('partial_amount','Principal amount (enter as positive value)',value='$0.00'))),
          div(class = 'principal-event-actions',
              actionButton('add_partial','Add principal event',icon=icon('plus')),
              actionButton('delete_partial','Remove selected event',icon=icon('trash'))),
          DTOutput('partial_table')
        ),
        tabPanel(
          'Loan Inputs',
          p(
            class = 'section-note',
            'Double-click a cell to edit. Date format: YYYY-MM-DD. Clear the payoff override to model par repayment. Uncheck Scheduled Payoff to keep that loan outstanding through the projection (no final payoff proceeds or sweep). Partial principal events remain in effect.'
          ),
          DTOutput('input_table'),
          tags$div(
            class = 'section-note',
            'Editing the table automatically recalculates the scenario. Use Restore Assumptions button to discard changes.'
          )
        ),
        tabPanel(
          'Loan Detail',
          selectInput('loan_asof', 'Loan balances as-of', choices = NULL),
          DTOutput('loan_detail'),
          h4('Opening loan metrics'),
          DTOutput('opening_loans')
        ),
        tabPanel(
          'Reporting',
          div(class = 'executive-report',
              div(class = 'report-eyebrow', 'PROJECTED FACILITY METRICS'),
              h3(class = 'report-heading', 'Month-End Facility Metrics'),
              div(class = 'report-period-control',
                  selectInput('report_period', 'Reporting Period',
                              choices = c('Current Quarter' = 'current_quarter',
                                          'Next 2 Quarters' = 'two_quarters',
                                          'Next 3 Quarters' = 'three_quarters',
                                          'Next 3 Months' = 'three_months',
                                          'Next 6 Months' = 'six_months',
                                          'Next 12 Months' = 'twelve_months',
                                          'All Projected Months' = 'all'),
                              selected = 'three_quarters', width = '220px')),
              DTOutput('reporting_month_end'))
        ),
        tabPanel(
          'Facility Terms',
          
          h3('Principal Repayment Waterfall'),
          
          tags$table(
            class = 'table table-striped table-bordered',
            tags$thead(tags$tr(
              tags$th('Repayment Structure'),
              tags$th('Applicable Conditions'),
              tags$th('Principal Application')
            )),
            tags$tbody(
              tags$tr(
                tags$td(strong('100% Sequential Sweep')),
                tags$td('One or more Sequential Pay Trigger Events are active.'),
                tags$td(
                  'Buyer retains 100% of applicable principal proceeds ',
                  'for repayment under the sequential waterfall.'
                )
              ),
              tags$tr(
                tags$td(strong('80% Sweep')),
                tags$td(
                  'No Sequential Pay Trigger Event is active, ',
                  'but the Pro Rata Application Requirement is not satisfied.'
                ),
                tags$td(
                  'Buyer retains 80% of applicable principal proceeds ',
                  'for repayment under the illustrative waterfall.'
                )
              ),
              tags$tr(
                tags$td(strong('Pro Rata Application')),
                tags$td(
                  'No Sequential Pay Trigger Event is active and ',
                  'the Pro Rata Application Requirement is satisfied.'
                ),
                tags$td(
                  'Principal is applied according to the contractual ',
                  'pro rata provisions, subject to Buyer determination.'
                )
              )
            )
          ),
          
          h3('Sequential Pay Trigger Events'),
          
          p(
            'A 100% sequential sweep applies when any applicable ',
            'Sequential Pay Trigger Event is active.'
          ),
          
          tags$table(
            class = 'table table-striped table-bordered',
            tags$thead(tags$tr(
              tags$th('Trigger'), tags$th('Trigger Condition')
            )),
            tags$tbody(
              tags$tr(
                tags$td(strong('LTV Trigger Event')),
                tags$td(
                  'Facility Look-Through LTV exceeds the applicable ',
                  'time-based threshold shown below.'
                )
              ),
              tags$tr(
                tags$td(strong('Office Concentration')),
                tags$td(
                  'Office concentration exceeds the applicable ',
                  'threshold shown below.'
                )
              ),
              tags$tr(
                tags$td(strong('Base Repo Reduction')),
                tags$td(
                  'Cumulative repo reduction is below the required ',
                  'reduction milestone.'
                )
              ),
              tags$tr(
                tags$td(strong('Specified Assets')),
                tags$td(
                  'One or more applicable specified assets remain ',
                  'above their required advance-rate targets.'
                )
              )
            )
          ),
          
          h3('Look-Through LTV Trigger Schedule'),
          
          tags$table(
            class = 'table table-striped table-bordered',
            tags$thead(tags$tr(
              tags$th('Effective Period'),
              tags$th('LTV Trigger Event Threshold')
            )),
            tags$tbody(
              tags$tr(
                tags$td('January 1, 2027 - December 31, 2027'),
                tags$td('Greater than 62%')
              ),
              tags$tr(
                tags$td('January 1, 2028 - December 31, 2028'),
                tags$td('Greater than 57%')
              ),
              tags$tr(
                tags$td('January 1, 2029 - December 31, 2029'),
                tags$td('Greater than 52%')
              ),
              tags$tr(tags$td('January 1, 2030 onward'), tags$td('Greater than 47%'))
            )
          ),
          
          p(
            class = 'section-note',
            'The LTV Trigger Event occurs when facility Look-Through LTV ',
            'is greater than the applicable threshold. ',
            'A value equal to the threshold does not trigger the event.'
          ),
          
          h3('Pro Rata Application Requirement'),
          
          tags$table(class = 'table table-striped table-bordered', tags$thead(tags$tr(
            tags$th('Requirement'),
            tags$th('LTLTV Threshold'),
            tags$th('Status Interpretation')
          )), tags$tbody(tags$tr(
            tags$td('Pro Rata Application Requirement'),
            tags$td('40%'),
            tags$td(
              'TRIGGERED when LTLTV exceeds 40%; ',
              'Clear when LTLTV is at or below 40%.'
            )
          ))),
          
          p(
            class = 'section-note',
            'The agreement provides that the Pro Rata Application ',
            'Requirement is satisfied when Buyer determines, in its ',
            'sole good faith discretion, that Look-Through LTV is ',
            'less than or equal to 40%. A Clear model status does ',
            'not itself establish Buyer approval.'
          ),
          
          h3('Office Concentration Trigger Schedule'),
          
          tags$table(
            class = 'table table-striped table-bordered',
            tags$thead(tags$tr(
              tags$th('Effective Period'),
              tags$th('Office Concentration Threshold')
            )),
            tags$tbody(
              tags$tr(tags$td('Before October 1, 2027'), tags$td('Greater than 58%')),
              tags$tr(tags$td('October 1, 2027 onward'), tags$td('Greater than 53%'))
            )
          ),
          
          p(
            class = 'section-note',
            'Office concentration is calculated as the UPB of active ',
            'office loans divided by the UPB of all active facility loans. ',
            'Mixed-use properties are included as office when the ',
            'corresponding scenario control is enabled.'
          ),
          
          h3('Base Repo Reduction Trigger Schedule'),
          
          p(
            'A Sequential Pay Trigger Event is active when cumulative repo ',
            'principal reduction is below the minimum required for the ',
            'applicable period.'
          ),
          
          tags$table(
            class = 'table table-striped table-bordered',
            tags$thead(tags$tr(
              tags$th('Purchase Price Reduction Deadline'),
              tags$th('Purchase Price Reduction Amount')
            )),
            tags$tbody(
              tags$tr(tags$td('June 30, 2027'), tags$td('$45,000,000')),
              tags$tr(tags$td('December 31, 2027'), tags$td('$95,000,000')),
              tags$tr(tags$td('June 30, 2028'), tags$td('$150,000,000')),
              tags$tr(tags$td('December 31, 2028'), tags$td('$210,000,000')),
              tags$tr(tags$td('June 30, 2029'), tags$td('$270,000,000'))
            )
          ),
          
          p(
            strong('Cumulative Repo Reduction = '),
            'Opening Facility Repo Balance - Current Facility Repo Balance'
          ),
          
          p(
            class = 'section-note',
            'TRIGGERED when cumulative repo reduction is below the ',
            'applicable minimum; Clear when the minimum is met or exceeded. ',
            'Milestone amounts and dates should be checked against the ',
            'illustrative rules and model.R.'
          ),
          
          h3('Additional Trigger Requirements'),
          
          tags$ul(
            tags$li(
              strong('Specified Asset Advance Rates: '),
              'Applicable specified assets must satisfy their required ',
              'advance-rate targets. The model supports both an effective-rate ',
              'scenario proxy and a contractual-rate proxy.'
            )
          ),
          
          tags$div(
            class = 'warn-note',
            strong('Modeling and Legal Interpretation'),
            p(
              'These terms summarize the repayment mechanics used in the ',
              'simulator. Model trigger calculations are scenario estimates ',
              'and do not replace the illustrative rules or Buyer determinations.'
            )
          )
        )  # Facility Terms tab
      )    # tabsetPanel
    )      # mainPanel
  )        # sidebarLayout
)          # fluidPage


# SERVER: manage reactive assumptions, execute scenarios, and populate the UI outputs.
server <- function(input, output, session) {
  controls_hidden <- reactiveVal(FALSE)
  # INPUT HANDLER toggle_controls: respond to this user action and update the relevant reactive state.
  observeEvent(input$toggle_controls, {
    new_state <- !controls_hidden()
    controls_hidden(new_state)
    session$sendCustomMessage('toggleScenarioControls', list(hidden = new_state))
    updateActionButton(
      session,
      'toggle_controls',
      label = if (new_state)
        'Show Scenario Controls'
      else
        'Hide Scenario Controls'
    )
  })
  # REACTIVE STATE: maintain editable loan inputs and scheduled payoff exclusions.
  edited <- reactiveVal(initial)
  excluded_payoffs <- reactiveVal(if (is.null(attr(initial, 'excluded_payoffs'))) character() else attr(initial, 'excluded_payoffs'))
  partial_events <- reactiveVal(initial_partials)
  observeEvent(edited(), {
    updateSelectInput(session,'partial_loan',choices=sort(edited()[['Loan Name']]))
  })
  # OUTPUT partial_table: render reactive content for this dashboard component.
  output$partial_table <- renderDT({
    {
      view <- partial_events()
      names(view) <- c('Loan', 'Date', 'Amount')
      view$Date <- as.character(view$Date)
      DT::formatRound(
        DT::datatable(view, rownames=FALSE, selection='single',
                      options=list(pageLength=15, dom='tip')),
        columns='Amount', digits=0, mark=',')
    }
  })
  # INPUT HANDLER add_partial: respond to this user action and update the relevant reactive state.
  observeEvent(input$add_partial, {
    tryCatch({
      e <- rbind(partial_events(),data.frame(loan=input$partial_loan,date=as.Date(input$partial_date),amount=parse_dollar_input(input$partial_amount)))
      e <- validate_principal_events(e,edited(),as.Date('2027-01-01'))
      partial_events(e); calculate()
    },error=function(e) showNotification(conditionMessage(e),type='error'))
  })
  # INPUT HANDLER delete_partial: respond to this user action and update the relevant reactive state.
  observeEvent(input$delete_partial, {
    i <- input$partial_table_rows_selected
    req(length(i)==1)
    e <- partial_events(); partial_events(e[-i,,drop=FALSE]); calculate()
  })
  edit_feedback <- reactiveVal('')
  # INPUT HANDLER edit_loan: respond to this user action and update the relevant reactive state.
  observeEvent(input$edit_loan, {
    z <- edited()
    i <- match(input$edit_loan, z[['Loan Name']])
    req(!is.na(i))
    updateDateInput(session, 'edit_date', value = z[['Est Payoff Date']][i])
    v <- z[['Est Payoff Amount (override)']][i]
    updateTextInput(session,
                    'edit_payoff',
                    value = if (is.na(v))
                      ''
                    else
                      format(v, scientific = FALSE, trim = TRUE))
    updateNumericInput(session, 'edit_value', value = z[['Property Value']][i])
  })
  # INPUT HANDLER apply_loan: respond to this user action and update the relevant reactive state.
  observeEvent(input$apply_loan, {
    z <- edited()
    i <- match(input$edit_loan, z[['Loan Name']])
    req(!is.na(i))
    d <- as.Date(input$edit_date)
    v <- suppressWarnings(as.numeric(gsub('[,$ ]', '', input$edit_payoff)))
    if (!nzchar(trimws(input$edit_payoff)))
      v <- NA_real_
    pv <- suppressWarnings(as.numeric(input$edit_value))
    if (is.na(d) ||
        d < as.Date('2027-01-01')) {
      showNotification('Repayment date must be on or after 2027-01-01', type =
                         'error')
      return()
    }
    if ((!is.na(v) &&
         (!is.finite(v) ||
          v < 0)) ||
        !is.finite(pv) ||
        pv <= 0) {
      showNotification('Enter a nonnegative payoff and positive property value',
                       type = 'error')
      return()
    }
    z[['Est Payoff Date']][i] <- d
    z[['Est Payoff Amount (override)']][i] <- v
    z[['Property Value']][i] <- pv
    edited(z)
    calculate()
    edit_feedback(paste('Applied scenario assumptions for', input$edit_loan))
  })
  # OUTPUT edit_feedback: render reactive content for this dashboard component.
  output$edit_feedback <- renderText(edit_feedback())
  # OUTPUT assumption_summary: render reactive content for this dashboard component.
  output$assumption_summary <- renderDT({
    z <- edited()[, c('Loan Name',
                      'Est Payoff Date',
                      'Est Payoff Amount (override)',
                      'Property Value'), drop = FALSE]
    z[['Est Payoff Date']] <- as.character(z[['Est Payoff Date']])
    z[['Est Payoff Amount (override)']] <- ifelse(is.na(z[['Est Payoff Amount (override)']]),
                                                  'Par',
                                                  format(round(z[['Est Payoff Amount (override)']], 0), big.mark = ',', scientific =
                                                           FALSE))
    z[['Property Value']] <- format(round(z[['Property Value']], 0), big.mark =
                                      ',', scientific = FALSE)
    datatable(
      z,
      rownames = FALSE,
      options = list(
        pageLength = 28,
        dom = 'tip',
        scrollX = TRUE
      )
    )
  })
  
  # SCENARIO EXECUTION: cache the last settings, model results, and validation messages.
  last_cfg <- reactiveVal(list())
  scenario <- reactiveVal(NULL)
  error_message <- reactiveVal('')
  # Collect scenario settings, run the calculation engine, and refresh dependent selectors.
  calculate <- function() {
    cfg <- list(
      mixed_use_office = FALSE,
      specified_milestone = input$specified_milestone,
      specified_cure_split = max(cure_floor_pct(edited()), input$specified_cure_pct) / 100,
      office_zero_repo = input$office_zero_repo,
      spreadsheet_tiebreak = isTRUE(input$spreadsheet_tiebreak),
      release_unallocated = isTRUE(input$release_unallocated),
      initial_repo_balance = parse_dollar_input(input$initial_repo_balance),
      excluded_payoffs = excluded_payoffs()
    )
    tryCatch({
      result <- make_model(edited(), cfg, principal_events=partial_events())
      scenario(result)
      last_cfg(cfg)
      error_message('')
      updateDateInput(
        session,
        'asof',
        min = min(result$daily$date),
        max = max(result$daily$date),
        value = min(result$daily$date)
      )
      updateDateInput(
        session,
        'daily_asof',
        min = min(result$daily$date),
        max = max(result$daily$date),
        value = min(max(as.Date('2027-01-01'), min(result$daily$date)), max(result$daily$date))
      )
      updateSelectInput(
        session,
        'month',
        choices = unique(result$daily$month),
        selected = unique(result$daily$month)[1]
      )
      opts <- paste(format(result$events$date, '%Y-%m-%d'),
                    result$events$loan,
                    sep = ' | ')
      updateSelectInput(
        session,
        'event',
        choices = setNames(seq_len(nrow(
          result$events
        )), opts),
        selected = if (length(opts))
          1
        else
          character()
      )
      updateSelectInput(
        session,
        'loan_asof',
        choices = as.character(result$daily$date),
        selected = as.character(min(result$daily$date))
      )
    }, error = function(e) {
      error_message(conditionMessage(e))
      showNotification(conditionMessage(e),
                       type = 'error',
                       duration = NULL)
    })
  }
  # INPUT HANDLER run: respond to this user action and update the relevant reactive state.
  output$specified_cure_label <- renderText({
    req(!is.null(input$specified_cure_pct))
    share <- max(cure_floor_pct(edited()), input$specified_cure_pct)
    sprintf('%.1f%% Lender / %.1f%% Borrower | Minimum: %.1f%%', share, 100 - share, cure_floor_pct(edited()))
  })
  observeEvent(edited(), {
    floor <- cure_floor_pct(edited())
    updateSliderInput(session, 'specified_cure_pct', min = floor, value = max(floor, if (is.null(input$specified_cure_pct)) 80 else input$specified_cure_pct))
  })
  observeEvent(input$run, calculate())
  # INPUT HANDLER reset: respond to this user action and update the relevant reactive state.
  observeEvent(input$reset, {
    excluded_payoffs(if (is.null(attr(initial, 'excluded_payoffs'))) character() else attr(initial, 'excluded_payoffs'))
    edited(initial)
    partial_events(initial_partials)
    edit_feedback('Restored bundled assumptions')
    updateRadioButtons(session, 'specified_milestone', selected = 'split')
    updateSliderInput(session, 'specified_cure_pct', min = cure_floor_pct(initial), value = max(80, cure_floor_pct(initial)))
    updateRadioButtons(session, 'office_zero_repo', selected = 'retain')
    updateCheckboxInput(session, 'spreadsheet_tiebreak', value = FALSE)
    updateCheckboxInput(session, 'release_unallocated', value = TRUE)
    updateTextInput(session, 'initial_repo_balance', value = '$372,550,000')
    calculate()
  })
  # INPUT HANDLER upload: respond to this user action and update the relevant reactive state.
  observeEvent(input$upload, {
    req(input$upload$datapath)
    tryCatch({
      new_inputs <- read_inputs(input$upload$datapath)
      new_partials <- read_principal_events(input$upload$datapath, new_inputs)
      excluded_payoffs(if (is.null(attr(new_inputs, 'excluded_payoffs'))) character() else attr(new_inputs, 'excluded_payoffs'))
      edited(new_inputs)
      partial_events(new_partials)
      calculate()
      updateSelectInput(session,
                        'edit_loan',
                        choices = edited()[['Loan Name']],
                        selected = edited()[['Loan Name']][1])
    }, error = function(e)
      showNotification(
        conditionMessage(e),
        type = 'error',
        duration = NULL
      ))
  })
  observeEvent(TRUE, {
    calculate()
  }, once = TRUE)
  # OUTPUT status: render reactive content for this dashboard component.
  output$status <- renderText({
    if (nzchar(error_message()))
      paste('Input error:', error_message())
    else if (is.null(scenario()))
      'Waiting for model...'
    else
      paste(
        'Ready:',
        nrow(scenario()$inputs),
        'loans,',
        nrow(scenario()$daily),
        'daily observations'
      )
  })
  # Loan-level toggle: exclude only the FINAL scheduled payoff, not the loan
  # itself. The collateral and repo borrowing remain in all facility metrics.
  # LOAN INPUT EDITOR: expose editable assumptions and final-payoff inclusion switches.
  output$input_table <- renderDT({
    z <- edited()
    z[['Est Payoff Date']] <- as.character(z[['Est Payoff Date']])
    excluded <- excluded_payoffs()
    z[['Scheduled Payoff']] <- vapply(z[['Loan Name']], function(loan) {
      checked <- if (loan %in% excluded) '' else ' checked'
      sprintf('<input type="checkbox" class="payoff-enabled-toggle"%s aria-label="Include scheduled payoff for %s" />',
              checked, htmltools::htmlEscape(loan, attribute = TRUE))
    }, character(1))
    tbl <- datatable(
      z,
      escape = setdiff(seq_len(ncol(z)), ncol(z)),
      editable = list(target = 'cell', disable = list(columns = c(4, ncol(z) - 1L))),
      rownames = FALSE,
      callback = DT::JS(
        "table.on('change', 'input.payoff-enabled-toggle', function() {",
        "  var row = table.row($(this).closest('tr')).index();",
        "  if (row === undefined) return;",
        "  Shiny.setInputValue('payoff_enabled_change', {row: row + 1, enabled: this.checked, nonce: Date.now()}, {priority: 'event'});",
        "});"
      ),
      options = list(scrollX = FALSE, paging = FALSE, dom = 't', autoWidth = FALSE)
    )
    style_dt(tbl, z)
  }, server = FALSE)
  # INPUT HANDLER payoff_enabled_change: respond to this user action and update the relevant reactive state.
  observeEvent(input$payoff_enabled_change, {
    change <- input$payoff_enabled_change
    i <- as.integer(change$row)
    z <- edited()
    if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(z)) return()
    loan <- as.character(z[['Loan Name']][i])
    excluded <- excluded_payoffs()
    if (isTRUE(change$enabled)) excluded <- setdiff(excluded, loan)
    else excluded <- union(excluded, loan)
    excluded_payoffs(excluded)
    calculate()
  })
  # Date-picker selections use the original DT row index (server = FALSE).
  # INPUT HANDLER loan_payoff_date_calendar: respond to this user action and update the relevant reactive state.
  observeEvent(input$loan_payoff_date_calendar, {
    info <- input$loan_payoff_date_calendar
    z <- edited()
    row <- suppressWarnings(as.integer(info$row))
    day <- as.Date(info$value, format = '%Y-%m-%d')
    if (length(row) != 1L || is.na(row) || row < 1L || row > nrow(z) ||
        length(day) != 1L || is.na(day) || day < as.Date('2027-01-01')) {
      showNotification('Select a valid payoff date on or after 2027-01-01', type = 'error')
      return()
    }
    z[['Est Payoff Date']][row] <- day
    edited(z)
    calculate()
  })
  # INPUT HANDLER input_table_cell_edit: respond to this user action and update the relevant reactive state.
  observeEvent(input$input_table_cell_edit, {
    info <- input$input_table_cell_edit
    z <- edited()
    row <- info$row
    col <- info$col + 1L
    if (row < 1 || row > nrow(z) || col < 1 || col > ncol(z))
      return()
    if (col > ncol(z)) return()
    nm <- names(z)[col]
    value <- as.character(info$value)
    if (nm == 'Est Payoff Date') {
      parsed <- as.Date(value, format = '%Y-%m-%d')
      if (is.na(parsed)) {
        showNotification('Date must be YYYY-MM-DD', type = 'error')
        return()
      }
      z[row, col] <- parsed
    } else if (nm %in% c('Loan Name', 'Property Type')) {
      z[row, col] <- value
    } else {
      clean <- gsub('[$,% ]', '', value)
      parsed <- if (!nzchar(trimws(value)) &&
                    nm == 'Est Payoff Amount (override)')
        NA_real_
      else
        suppressWarnings(as.numeric(clean))
      if (nm %in% c('Current Advance Rate', 'Target Advance Rate') &&
          !is.na(parsed) &&
          (grepl('%', value, fixed = TRUE) || parsed > 1))
        parsed <- parsed / 100
      if (is.na(parsed) &&
          !(nm == 'Est Payoff Amount (override)' &&
            !nzchar(trimws(value)))) {
        showNotification('Enter a numeric value', type = 'error')
        return()
      }
      z[row, col] <- parsed
    }
    edited(z)
    calculate()
  })
  current <- reactive({
    req(scenario())
    d <- scenario()$daily
    day <- as.Date(input$daily_asof)
    z <- d[d$date <= day, , drop = FALSE]
    req(nrow(z))
    z[nrow(z), , drop = FALSE]
  })
  # OUTPUT metrics: render reactive content for this dashboard component.
  output$metrics <- renderUI({
    z <- current()
    metric <- function(label, value)
      column(3, div(
        class = 'metric',
        div(class = 'metric-label', label),
        div(class = 'metric-value', value)
      ))
    tagList(fluidRow(
      metric('Repo borrowing', compact(z$repo)),
      metric('Look-through LTV (proxy)', pct(z$ltltv)),
      metric('Office concentration', pct(z$office)),
      metric('Cumulative repo reduction', compact(z$repo_reduction))
    ))
  })
  # SUMMARY CHART: select the forward projection window and monthly axis ticks.
  summary_plot_data <- reactive({
    req(scenario(), input$daily_asof)
    start_date <- as.Date(input$daily_asof)
    months <- suppressWarnings(as.integer(input$repo_plot_months))
    if (length(months) != 1L || is.na(months) ||
        !months %in% c(6L, 12L, 18L, 24L)) months <- 12L
    # Show only complete calendar months within the selected forward horizon.
    # Example: Nov 9 + 6 months reaches May 9, so stop at Apr 30.
    start_month <- as.Date(format(start_date, '%Y-%m-01'))
    end_date <- seq(start_month, by = 'month', length.out = months + 1L)[months + 1L] - 1L
    list(start = start_date, end = end_date, months = months,
         daily = scenario()$daily,
         ticks = seq(as.Date(format(start_date, '%Y-%m-01')),
                     end_date, by = 'month'))
  })
  # Draw projected repo balances with shading for the applicable sweep regimes.
  draw_combined_plot <- function() {
    info <- summary_plot_data()
    z <- info$daily
    z <- z[z$date >= info$start & z$date <= info$end, , drop = FALSE]
    validate(need(nrow(z) > 0, 'No projection data available for the selected period.'))
    # Daily snapshots describe the post-event facility state. Actual repayment
    # sweeps must instead use each event's PRE-event waterfall classification.
    # In particular, a month can contain 80% repayments and later become pro-rata.
    status <- ifelse(z$sequential, '100%',
                     ifelse(!z$pro_rata, '80%', 'Pro-Rata'))
    events <- scenario()$events
    events <- events[events$date >= info$start & events$date <= info$end, , drop = FALSE]
    event_status <- function(waterfall) {
      ifelse(grepl('^100% sequential', waterfall), '100%',
             ifelse(grepl('^80% sweep', waterfall), '80%',
                    ifelse(grepl('^Pro rata', waterfall), 'Pro-Rata', NA_character_)))
    }
    if (nrow(events)) {
      events$plot_status <- event_status(events$waterfall)
      # Show the status applying to the FIRST repayment on an event date.
      # Subsequent days revert to the actual daily facility state.
      for (day in unique(events$date)) {
        event_rows <- which(events$date == day & !is.na(events$plot_status))
        daily_row <- which(z$date == day)
        if (length(event_rows) && length(daily_row))
          status[daily_row] <- events$plot_status[event_rows[1L]]
      }
    }
    sweep_cols <- if (isTRUE(input$presentation_colors)) {
      c('100%' = '#20564E', '80%' = '#249D94', 'Pro-Rata' = '#D6B994')
    } else {
      c('100%' = '#DC704C', '80%' = '#D6B994', 'Pro-Rata' = '#249D94')
    }
    y <- z$repo / 1e6
    ymax <- ceiling(max(y, 1) / 100) * 100
    # Reserve space for full month-end dates on the primary x-axis.
    # The title is horizontal to avoid clipping on narrow Shiny panels.
    par(mar = c(6.3, 5.3, 1.5, 1.2), mgp = c(2.5, .65, 0),
        las = 1, family = 'sans', xpd = FALSE)
    plot(z$date, y, type = 'n', xlim = c(info$start, info$end),
         ylim = c(0, ymax), xlab = '', ylab = '', xaxt = 'n', yaxt = 'n', bty = 'n',
         xaxs = 'i', yaxs = 'i')
    # One contiguous shaded polygon per sweep regime, instead of many
    # overlapping translucent daily polygons (which cause visible seams).
    if (nrow(z) > 1L) {
      runs <- split(seq_len(nrow(z) - 1L),
                    cumsum(c(TRUE, status[2:(nrow(z) - 1L)] !=
                               status[1:(nrow(z) - 2L)])))
      for (idx in runs) {
        yy <- y[c(idx, tail(idx, 1L) + 1L)]
        xx <- z$date[c(idx, tail(idx, 1L) + 1L)]
        polygon(c(xx[1L], xx, tail(xx, 1L)), c(0, yy, 0),
                col = grDevices::adjustcolor(sweep_cols[status[idx[1L]]],
                                             alpha.f = 0.12), border = NA)
      }
    }
    grid_at <- pretty(c(0, ymax))
    grid_at <- grid_at[grid_at >= 0 & grid_at <= ymax]
    abline(h = grid_at, col = '#F1E5D6', lwd = .9)
    # Draw the repo balance as a regime-colored line, preserving the actual
    # event-date pre-repayment sweep classification.
    if (nrow(z) > 1L) {
      for (i in seq_len(nrow(z) - 1L)) {
        segments(z$date[i], y[i], z$date[i + 1L], y[i + 1L],
                 col = sweep_cols[status[i]], lwd = 2.7)
      }
    }
    if (nrow(events)) {
      for (j in which(!is.na(events$plot_status))) {
        idx <- which(z$date == events$date[j])
        if (length(idx))
          points(events$date[j], y[idx[1L]], pch = 16,
                 col = sweep_cols[events$plot_status[j]], cex = 1.6)
      }
    }
    axis(2, at = grid_at, labels = paste0('$', format(grid_at, trim = TRUE,
                                                      big.mark = ','), 'M'), col = NA, col.axis = '#55736C', cex.axis = 1.02,
         tick = FALSE)
    # Single-level date axis: viewing date and month-ends labeled;
    # the 15th of each month is an unlabeled tick mark.
    month_starts <- seq(as.Date(format(info$start, '%Y-%m-01')),
                        as.Date(format(info$end, '%Y-%m-01')), by = 'month')
    mid_dates <- as.Date(format(month_starts, '%Y-%m-15'))
    month_ends <- seq(month_starts[1L], by = 'month',
                      length.out = length(month_starts) + 1L)[-1L] - 1
    label_dates <- sort(unique(c(info$start, mid_dates, month_ends)))
    label_dates <- label_dates[label_dates >= info$start & label_dates <= info$end]
    # Retain a tick at each 15th, but do not label it.
    label_text <- ifelse(label_dates %in% month_ends & label_dates != info$start,
                         format(label_dates, '%m/%d/%Y'), '')
    # Draw the entire axis and its ticks in ONE call. Separate axis.Date()
    # calls drew three disconnected baselines; this also ensures both ends
    # reach the selected viewing date and the final month-end.
    axis.Date(1, at = label_dates, labels = FALSE, line = 0,
              tick = TRUE, tck = -.012, lwd = 1.2,
              col = '#D6B994', col.ticks = '#D6B994')
    # Place month-end labels on a single row; the viewing-date and
    # 15th tick marks remain visible but unlabeled.
    visible <- which(nzchar(label_text))
    label_y <- -0.055 * ymax
    for (i in visible) {
      horizontal_alignment <- if (i == length(label_dates)) 1 else .5
      text(x = label_dates[i], y = label_y, labels = label_text[i],
           adj = c(horizontal_alignment, .5), xpd = NA,
           col = '#55736C', cex = if (info$months <= 12) 1.02 else .76)
    }
    # A compact inset legend stays inside the chart without covering the title.
    legend('topright', inset = c(.012, .035),
           legend = c('100% sweep', '80% sweep', 'Pro-Rata'),
           col = unname(sweep_cols[c('100%', '80%', 'Pro-Rata')]),
           lty = 1, lwd = 3, bty = 'n', cex = .81,
           text.col = '#55736C', seg.len = 2.1, y.intersp = 1.2)
    
  }
  # OUTPUT combined_plot: render reactive content for this dashboard component.
  output$combined_plot <- renderPlot({ draw_combined_plot() })
  # OUTPUT download_combined_plot: provide a downloadable report for this dashboard component.
  output$download_combined_plot <- downloadHandler(
    filename = function() paste0('Lender_Repo_Balance_Color_Coded_Sweep_', format(as.Date(input$daily_asof), '%Y-%m-%d'), '.png'),
    content = function(file) {
      grDevices::png(file, width = 1800, height = 950, res = 150)
      on.exit(grDevices::dev.off(), add = TRUE)
      draw_combined_plot()
    }, contentType = 'image/png'
  )
  # OUTPUT triggers: render reactive content for this dashboard component.
  output$triggers <- renderTable({
    z <- current()
    data.frame(
      Trigger = c(
        'LTLTV',
        'Office concentration',
        'Base repo reduction',
        'Specified assets',
        'Sequential pay active'
      ),
      Actual = c(
        pct(z$ltltv),
        pct(z$office),
        compact(z$repo_reduction),
        as.character(z$specified_above),
        '—'
      ),
      Threshold = c(
        pct(z$ltltv_limit),
        pct(z$office_limit),
        compact(z$required_reduction),
        'Above target',
        'Any trigger'
      ),
      Status = ifelse(unlist(z[c(
        'trigger_ltltv',
        'trigger_office',
        'trigger_reduction',
        'trigger_specified',
        'sequential'
      )]), 'TRIGGERED', 'Clear'),
      check.names = FALSE
    )
  }, striped = TRUE, spacing = 's')
  # Display-friendly column headers: underscores become spaces, the first
  # letter is capitalized, and common abbreviations are upper-cased.
  pretty_header <- function(x) {
    x <- gsub('_', ' ', x, fixed = TRUE)
    x <- gsub('\\b(ltltv|ltv|upb|pp|id)\\b', '\\U\\1', x, perl = TRUE, ignore.case = TRUE)
    paste0(toupper(substr(x, 1, 1)), substring(x, 2))
  }
  # Shared presentation formatting across all read-only DT tables.
  # Values remain numeric for filtering, sorting, and CSV export.
  # Apply consistent numeric, currency, percentage, and alignment formatting to DataTables.
  style_dt <- function(tbl, df) {
    numeric_names <- names(df)[vapply(df, is.numeric, logical(1))]
    rate_pattern <- '(^|[_ ])(ltltv|ltv|office|office[_ ]limit|ltltv[_ ]limit|blended|effective[_ ]advance|loan[_ ]ltv|underlying[_ ]ltv|target|target[_ ]advance[_ ]rate|current[_ ]advance[_ ]rate|advance[_ ]rate)($|[_ ])|advance rate|loan ltv|underlying ltv|look.through ltv|office concentration'
    rate_cols <- numeric_names[grepl(rate_pattern, numeric_names, ignore.case =
                                       TRUE)]
    money_cols <- setdiff(numeric_names,
                          c(rate_cols, 'specified_above', 'source_row',
                            'Specified above', 'Source row'))
    # Explicitly exclude count and ordinal fields from currency formatting.
    money_cols <- money_cols[!grepl(
      '(^|[_ ])(count|rank|row|index|id|specified[_ ]above)($|[_ ])',
      money_cols,
      ignore.case = TRUE
    )]
    if (length(money_cols))
      tbl <- DT::formatCurrency(
        tbl,
        columns = money_cols,
        currency = '$',
        digits = 0,
        mark = ',',
        interval = 3
      )
    if (length(rate_cols))
      tbl <- DT::formatPercentage(tbl, columns = rate_cols, digits = 1)
    tbl
  }
  # DataTables runs this callback on every draw, including sorting.
  # Apply alignment to both the actual table and the scrollX header copy.
  center_header_callback <- DT::JS(
    "function(thead, data, start, end, display) {",
    "  var api = this.api();",
    "  var wrapper = $(api.table().container());",
    "  wrapper.find('thead th, thead td').css('text-align', 'center');",
    "  wrapper.find('thead th .dt-column-header, thead th .dt-column-title')",
    "    .css({'text-align':'center', 'justify-content':'center'});",
    "  $(thead).find('th,td').css('text-align','center');",
    "}"
  )
  
  # Build reusable, consistently styled loan and allocation tables.
  show_table <- function(df, n = 15, horizontal_scroll = TRUE, column_filters = TRUE) {
    names(df) <- pretty_header(names(df))
    tbl <- datatable(
      df,
      rownames = FALSE,
      filter = if (column_filters) 'top' else 'none',
      extensions = 'Buttons',
      options = list(
        scrollX = horizontal_scroll,
        pageLength = n,
        dom = 'Bftip',
        buttons = c('copy', 'csv'),
        autoWidth = TRUE,
        headerCallback = center_header_callback
      )
    )
    style_dt(tbl, df)
  }
  # OUTPUT history_table: render reactive content for this dashboard component.
  output$history_table <- renderDT({
    z <- scenario()$daily
    show_table(z[, c(
      'date',
      'payoff_loan',
      'repo',
      'ltltv',
      'office',
      'sequential',
      'repo_paydowns',
      'cash_released'
    )], 12)
  })
  # REPAYMENT CALENDAR: display monthly or daily repayment activity.
  output$timeline <- renderDT({
    z <- scenario()[[if (input$timeline_mode == 'day')
      'daily'
      else
        'monthly']]
    
    if (input$timeline_mode == 'day')
      z <- z[z$month == input$month, , drop = FALSE]
    
    z <- z[, c(
      'date',
      'payoff_loan',
      'repo',
      'upb',
      'ltltv',
      'office',
      'sequential',
      'payoff_proceeds',
      'repo_paydowns',
      'cash_released'
    )]
    
    # Clean up column headers
    names(z) <- c(
      'Date',
      'Payoff Loan',
      'Repo Balance',
      'Loan UPB',
      'Look-Through LTV',
      'Office Concentration',
      'Sequential Pay',
      'Payoff Proceeds',
      'Repo Paydowns',
      'Seller Cash'
    )
    
    # The calendar uses one header/body table rather than DataTables scrollX
    # clones, which can become misaligned when the sidebar changes width.
    tbl <- DT::datatable(
      z,
      rownames = FALSE,
      filter = 'top',
      extensions = 'Buttons',
      width = '100%',
      options = list(
        scrollX = FALSE,
        autoWidth = FALSE,
        pageLength = 32,
        dom = 'Bftip',
        buttons = c('copy', 'csv'),
        headerCallback = center_header_callback
      )
    )
    style_dt(tbl, z)
  })
  selected_event <- reactive({
    req(scenario(), input$event)
    i <- as.integer(input$event)
    req(!is.na(i))
    scenario()$events[i, , drop = FALSE]
  })
  # OUTPUT partial_event_callout: render reactive content for this dashboard component.
  output$partial_event_callout <- renderUI({
    z <- selected_event()
    if (!isTRUE(z$is_partial[1])) return(NULL)
    tags$span(class = 'partial-event-callout',
              icon('exclamation-triangle'), 'Partial Principal Repayment')
  })
  
  output$specified_step_down_callout <- renderUI({
    z <- selected_event()
    reason <- z$milestone_reason[1]
    if (length(reason) != 1L || is.na(reason) || !nzchar(reason)) return(NULL)
    if (!scenario()$config$specified_milestone %in% c('split', 'cash')) return(NULL)
    tags$span(class = 'partial-event-callout step-down-callout', title = reason,
              icon('check-circle'), if (z$seller_contribution[1] > 0) 'Specified Asset Step-Down | Use Cash' else 'Specified Asset Step-Down')
  })

  # Navigate chronologically through the payoff events in the active scenario.
  # The selector values are 1-based row indices in scenario()$events.
  # INPUT HANDLER previous_payoff: respond to this user action and update the relevant reactive state.
  observeEvent(input$previous_payoff, {
    req(scenario(), input$event)
    i <- suppressWarnings(as.integer(input$event))
    if (length(i) == 1L && !is.na(i) && i > 1L)
      updateSelectInput(session, 'event', selected = as.character(i - 1L))
  })
  # INPUT HANDLER next_payoff: respond to this user action and update the relevant reactive state.
  observeEvent(input$next_payoff, {
    req(scenario(), input$event)
    i <- suppressWarnings(as.integer(input$event))
    n <- nrow(scenario()$events)
    if (length(i) == 1L && !is.na(i) && i < n)
      updateSelectInput(session, 'event', selected = as.character(i + 1L))
  })
  # OUTPUT event_metrics: render reactive content for this dashboard component.
  output$event_metrics <- renderUI({
    z <- selected_event()
    tagList(
      fluidRow(
        column(3, div(
          class = 'metric',
          div(class = 'metric-label', 'Principal proceeds'),
          div(class = 'metric-value', compact(z$proceeds))
        )),
        column(3, div(
          class = 'metric',
          div(class = 'metric-label', 'Origin repo paid'),
          div(class = 'metric-value', compact(z$origin_repo_paid))
        )),
        column(3, div(
          class = 'metric',
          div(class = 'metric-label', 'Cross-asset paid'),
          div(class = 'metric-value', compact(z$cross_repo_paid))
        )),
        column(3, div(
          class = 'metric',
          div(class = 'metric-label', 'Seller cash'),
          div(class = 'metric-value', compact(z$cash_released))
        ))
      ),
      div(
        style = 'padding: 8px 15px 2px 0px;',
        p(
          strong('Waterfall: '),
          z$waterfall,
          ' | Cash Release: ', money(z$normal_release)
        )
      )
    )
  })
  # OUTPUT milestone_audit: render reactive content for this dashboard component.
  output$milestone_audit <- renderUI({
    z <- selected_event()
    m <- scenario()
    removals <- m$collateral_removals
    during <- removals[removals$date == z$date[1] &
                         removals$origin == z$loan[1], , drop = FALSE]
    prior <- removals[removals$loan == z$loan[1] &
                        removals$date <= z$date[1], , drop = FALSE]
    removal_enabled <- identical(m$config$office_zero_repo, 'remove')
    is_office <- m$inputs[['Property Type']][match(z$loan[1], m$inputs[['Loan Name']])] == 'Office'
    
    removal_notice <- if (nrow(during)) {
      div(class = 'warn-note',
          strong('Office collateral removed by this payoff'),
          tags$ul(lapply(seq_len(nrow(during)), function(i) {
            tags$li(strong(during$loan[i]),
                    ' — active office loan, repo reduced to $0; ',
                    'UPB excluded from facility concentration: ',
                    money(during$upb_excluded[i]), '.')
          })))
    } else NULL
    
    selected_notice <- if (is_office && nrow(prior)) {
      r <- prior[1, , drop = FALSE]
      div(class = 'warn-note',
          strong('Selected office loan was already unpledged'),
          p(strong(z$loan[1]), ' was removed from the repo facility on ',
            format(r$date[1], '%B %d, %Y'),
            ' following ', strong(r$origin[1]),
            '. It remained an active loan until this payoff, but its UPB ',
            'was excluded from office concentration after the removal.'),
          p('This loan is no longer pledged to the facility lender. Its payoff is outside ',
            'the facility sweep waterfall; 100% of its payoff proceeds are ',
            'modeled as Seller cash.'),
          p('Repo balance immediately before this payoff: ',
            money(z$origin_repo_open[1]),
            ' | Seller cash from this payoff: ', money(z$cash_released[1])))
    } else if (is_office && !removal_enabled) {
      div(class = 'warn-note',
          strong('Office collateral removal is disabled'),
          p('The scenario currently retains zero-repo office loans as facility ',
            'collateral until their payoff. Select ',
            strong('Assume collateral is released immediately'),
            ' and click Recalculate scenario to model an earlier release.'),
          p('Repo balance immediately before this payoff: ',
            money(z$origin_repo_open[1])))
    } else if (is_office && z$origin_repo_open[1] <= m$config$tol) {
      div(class = 'warn-note',
          strong('Review: office loan had no repo borrowing before payoff'),
          p('No prior collateral removal is recorded for this loan, despite a ',
            'zero opening repo balance. Review the scenario inputs and removal history.'))
    } else NULL
    
    if (is.null(removal_notice) && is.null(selected_notice)) return(NULL)
    tagList(removal_notice, selected_notice)
  })
  
  # OUTPUT payoff_above_target_comparison: render reactive content for this dashboard component.
  output$payoff_above_target_comparison <- renderUI({
    z <- selected_event()
    req(nrow(z) == 1L)
    before <- as.integer(z$above_target_before[1])
    after <- as.integer(z$above_target_after[1])
    req(!is.na(before), !is.na(after))
    metric <- function(label, value, width = 4) {
      column(width, div(
        class = 'metric',
        div(class = 'metric-label', label),
        div(class = 'metric-value', value)
      ))
    }
    tagList(
      fluidRow(
        metric('Before event', as.character(before)),
        metric('After event', as.character(after)),
        metric('Change in loans', sprintf('%+d', after - before))
      ),
      fluidRow(
        metric('$ Above Target Before Repayment', money(z$above_target_dollars_before[1]), 6),
        metric('$ Above Target After Repayment', money(z$above_target_dollars_after[1]), 6)
      ),
      p(strong('Target Advance Rate Test: '),
        'Before: ', status_icon(before > 0L),
        ' | After: ', status_icon(after > 0L)),
      p(class = 'section-note',
        'Counts pledged loans whose outstanding repo divided by ',
        'remaining financed UPB exceeds their target advance rate. ',
        'Dollar totals sum positive repo balances above target for active pledged loans. ',
        'The comparison is calculated immediately before and after the selected ',
        'principal event, including its cross-asset allocations')
    )
  })
  
  # OUTPUT payoff_ltltv_comparison: render reactive content for this dashboard component.
  output$payoff_ltltv_comparison <- renderUI({
    z <- selected_event()
    req(nrow(z) == 1,
        'ltltv_before' %in% names(z),
        'ltltv_after' %in% names(z))
    before <- as.numeric(z$ltltv_before[1])
    after <- as.numeric(z$ltltv_after[1])
    req(is.finite(before), is.finite(after))
    change_pp <- (after - before) * 100
    metric <- function(label, value) {
      column(4, div(
        class = 'metric',
        div(class = 'metric-label', label),
        div(class = 'metric-value', value)
      ))
    }
    tagList(
      fluidRow(
        metric('Before Event', sprintf('%.2f%%', 100 * before)),
        metric('After Event', sprintf('%.2f%%', 100 * after)),
        metric(
          'Change (percentage points)',
          sprintf('%+.2f pp', change_pp)
        )
      ),
      p(
        strong('Max LTV Trigger Event threshold: '),
        sprintf('%.2f%%', 100 * ltv_limit(as.Date(z$date[1]))),
        ' | Before: ',
        status_icon(before > ltv_limit(as.Date(z$date[1])) + 1e-7),
        ' | After: ',
        status_icon(after > ltv_limit(as.Date(z$date[1])) + 1e-7)
      ),
      p(
        strong('Max Pro Rata Application Requirement LTLTV threshold: '),
        '45.00%',
        ' | Before: ',
        status_icon(before > 0.40 + 1e-7),
        ' | After: ',
        status_icon(after > 0.40 + 1e-7)
      ),
      p(
        class = 'section-note',
        'Facility-level look-through LTV calculated immediately before and after ',
        'the selected payoff and all of its associated repo allocations. ',
        'These are model LTLTV values, not the underlying loan LTV'
      )
    )
  })
  # OUTPUT payoff_reduction_comparison: render reactive content for this dashboard component.
  output$payoff_reduction_comparison <- renderUI({
    z <- selected_event()
    req(nrow(z) == 1, 'repo_reduction_before' %in% names(z))
    day <- as.Date(z$date[1])
    opening <- as.numeric(scenario()$config$initial_repo_balance)
    before <- as.numeric(z$repo_reduction_before[1])
    after <- as.numeric(z$repo_reduction_after[1])
    required <- as.numeric(z$reduction_required[1])
    status <- function(amount) if (amount + 0.01 < required) 'TRIGGERED' else 'Clear'
    metric <- function(label, value) {
      column(4, div(
        class = 'metric',
        div(class = 'metric-label', label),
        div(class = 'metric-value', value)
      ))
    }
    deadlines <- as.Date(c('2027-06-30', '2027-12-31', '2028-06-30',
                           '2028-12-31', '2029-06-30'))
    amounts <- c(45, 95, 150, 210, 270) * 1e6
    milestone_status <- vapply(seq_along(deadlines), function(i) {
      if (day < deadlines[i]) 'Upcoming'
      else if (after + 0.01 < amounts[i]) 'Not met after payoff'
      else 'Met after payoff'
    }, character(1))
    tagList(
      fluidRow(
        metric('Cumulative reduction before', money(before)),
        metric('Cumulative reduction after', money(after)),
        metric('Required reduction on payoff date', money(required))
      ),
      p(strong('Initial facility repo balance (January 1, 2027): '), money(opening)),
      p(strong('Reduction from this payoff: '), money(after - before),
        ' | ', strong('Before: '), status(before),
        ' | ', strong('After: '), status(after)),
      p(class = 'section-note',
        'TRIGGERED means cumulative reduction is below the applicable milestone. ',
        'The sweep for this payoff is determined using the BEFORE status; ',
        'the AFTER status applies to subsequent payoffs')
    )
  })
  # OUTPUT payoff_office_comparison: render reactive content for this dashboard component.
  output$payoff_office_comparison <- renderUI({
    z <- selected_event()
    req(nrow(z) == 1,
        'office_before' %in% names(z),
        'office_after' %in% names(z))
    before <- as.numeric(z$office_before[1])
    after <- as.numeric(z$office_after[1])
    req(is.finite(before), is.finite(after))
    change_pp <- (after - before) * 100
    cutoff <- office_limit(as.Date(z$date[1]))
    tolerance <- 1e-7
    before_active <- before > cutoff + tolerance
    after_active <- after > cutoff + tolerance
    metric <- function(label, value) {
      column(4, div(
        class = 'metric',
        div(class = 'metric-label', label),
        div(class = 'metric-value', value)
      ))
    }
    tagList(
      fluidRow(
        metric('Before Event', sprintf('%.2f%%', 100 * before)),
        metric('After Event', sprintf('%.2f%%', 100 * after)),
        metric(
          'Change (percentage points)',
          sprintf('%+.2f pp', change_pp)
        )
      ),
      p(
        strong('Max Office Concentration: '),
        sprintf('%.2f%%', 100 * cutoff),
        ' | Before: ',
        status_icon(before_active),
        ' | After: ',
        status_icon(after_active)
      ),
      p(
        class = 'section-note',
        'Office concentration = UPB of pledged active office loans / total pledged active facility UPB. ',
        'Mixed-use loans are included as office only when the scenario control is enabled. ',
        'Values reflect the facility immediately before and after the selected payoff and associated allocations'
      )
    )
  })
  # REPAYMENT DETAIL: explain the selected event's principal allocations.
  output$cash_comparison <- renderUI({
    z <- selected_event()
    if (scenario()$config$specified_milestone != 'cash') return(NULL)
    if (is.na(z$baseline_net_seller[1])) return(NULL)
    fluidRow(
      column(3, div(class='metric', div(class='metric-label','Seller cash contribution'), div(class='metric-value',money(z$seller_contribution)))),
      column(3, div(class='metric', div(class='metric-label','Net cash remitted to Buyer'), div(class='metric-value',money(z$net_buyer)))),
      column(3, div(class='metric', div(class='metric-label','Net cash retained by Seller'), div(class='metric-value',money(z$cash_released)))),
      column(3, div(class='metric', div(class='metric-label','Seller cash without contribution'), div(class='metric-value',money(z$baseline_net_seller))))
    )
  })
  output$allocations <- renderDT({
    
    z <- selected_event()
    a <- scenario()$allocations
    
    # Filter allocations for the selected payoff
    a <- a[
      a$date == z$date & a$origin == z$loan,
      c("date", "origin", "destination", "kind", "amount"),
      drop = FALSE
    ]
    
    # Rename columns for display
    names(a) <- c(
      "Date",
      "Origin",
      "Destination",
      "Logic",
      "Amount"
    )
    
    show_table(a, 20, horizontal_scroll = FALSE, column_filters = FALSE)
    
  })
  selected_paydown_logic <- reactive({
    z <- selected_event()
    d <- scenario()$paydown_logic
    d[d$date == z$date & d$origin == z$loan, , drop = FALSE]
  })
  # OUTPUT paydown_explanation: render reactive content for this dashboard component.
  output$paydown_explanation <- renderUI({
    d <- selected_paydown_logic()
    if (!nrow(d))
      return(p('No eligible repo paydown was recorded for this payoff.'))
    chosen <- d[d$selected, , drop = FALSE]
    if (!nrow(chosen))
      return(p('No eligible cross-asset allocation was recorded.'))
    tags$div(lapply(seq_len(nrow(chosen)), function(i) {
      z <- chosen[i, , drop = FALSE]
      description <- if (z$stage == 'Originating loan') {
        paste0('First repay the originating loan: ',
               money(z$amount),
               '.')
      } else {
        paste0(
          'Step ',
          z$step,
          ': ',
          z$destination,
          ' received ',
          money(z$amount),
          ' (rank #',
          z$rank,
          '). ',
          z$reason,
          '. Repo/property value before allocation: ',
          pct(z$lookthrough_ltv),
          '; effective advance rate: ',
          pct(z$advance_rate),
          '; target: ',
          pct(z$target_rate),
          '; excess over target: ',
          sprintf('%.2f', z$excess_pp),
          ' percentage points.'
        )
      }
      tags$p(description)
    }))
  })
  # OUTPUT paydown_ranking: render reactive content for this dashboard component.
  output$paydown_ranking <- renderDT({
    d <- selected_paydown_logic()
    d <- d[d$stage != 'Originating loan', , drop = FALSE]
    if (!nrow(d))
      return(datatable(
        data.frame(Message = 'No cross-asset ranking was required.'),
        rownames = FALSE,
        options = list(dom = 't')
      ))
    view <- data.frame(
      Step = d$step,
      Stage = d$stage,
      Rank = d$rank,
      Loan = d$destination,
      Chosen = ifelse(d$selected, 'YES', ''),
      `Repo Before` = d$repo_before,
      `Effective Advance` = d$advance_rate,
      `Target Advance` = d$target_rate,
      `Excess (pp)` = round(d$excess_pp, 2),
      `Look-through LTV` = d$lookthrough_ltv,
      `Available Sweep` = d$available_budget,
      `Max Paydown` = d$capacity,
      `Actual Paydown` = d$amount,
      `Input Row` = d$source_row,
      check.names = FALSE
    )
    tbl <- datatable(
      view,
      rownames = FALSE,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        order = list(list(0, 'asc'), list(2, 'asc')),
        headerCallback = center_header_callback
      )
    )
    tbl <- formatCurrency(
      tbl,
      c(
        'Repo Before',
        'Available Sweep',
        'Max Paydown',
        'Actual Paydown'
      ),
      currency = '$',
      digits = 0,
      mark = ','
    )
    tbl <- formatPercentage(tbl,
                            c(
                              'Effective Advance',
                              'Target Advance',
                              'Look-through LTV'
                            ),
                            digits = 2)
    formatStyle(tbl,
                'Chosen',
                target = 'row',
                backgroundColor = styleEqual(c('YES', ''), c('#E2F2EF', 'white')))
  })
  # OUTPUT collateral_removals: render reactive content for this dashboard component.
  output$collateral_removals <- renderDT({
    z <- selected_event()
    d <- scenario()$collateral_removals
    show_table(d[d$date == z$date & d$origin == z$loan, , drop = FALSE], 10,
               horizontal_scroll = FALSE, column_filters = FALSE)
  })
  # OUTPUT loan_states: render reactive content for this dashboard component.
  output$loan_states <- renderDT({
    
    z <- selected_event()
    a <- scenario()$states
    
    a <- a[
      a$date == z$date & a$origin == z$loan,
      c(
        'loan',
        'active',
        'collateral',
        'repo',
        'upb',
        'financed_upb',
        'effective_advance',
        'target',
        'loan_ltv'
      ),
      drop = FALSE
    ]
    
    # Exclude loans that have been fully repaid
    a <- a[!is.na(a$active) & a$active, , drop = FALSE]
    
    # Calculate difference in advance rates
    a$rate_difference <- a$effective_advance - a$target
    
    # Both target differences use the same post-event financed UPB.
    # The model snapshots this balance after every partial principal event.
    a$rate_difference <- a$repo / a$financed_upb - a$target
    
    a$dollar_difference <- a$repo - (a$financed_upb * a$target)
    
    
    
    
    
    # Format percentage and dollar values
    view <- data.frame(
      Loan = a$loan,
      Active = a$active,
      `Pledged Collateral` = a$collateral,
      `Repo Balance` = a$repo,
      UPB = a$upb,
      `Effective Advance Rate` = a$effective_advance,
      `Target Advance Rate` = a$target,
      `Difference to Target (%)` = a$rate_difference,
      `Dollar Difference to Target` = a$dollar_difference,
      `Loan LTV` = a$loan_ltv,
      check.names = FALSE
    )
    
    # Create table 
    tbl <- DT::datatable(
      view,
      rownames = FALSE,
      extensions = "Buttons",
      options = list(
        scrollX = FALSE,
        pageLength = 30,
        dom = "Bftip",
        buttons = c("copy", "csv"),
        autoWidth = FALSE,
        order = list(list(7, "desc")),
        headerCallback = center_header_callback
      )
    )
    
    # Currency formatting
    tbl <- DT::formatCurrency(
      tbl,
      columns = c(
        'Repo Balance',
        'UPB',
        'Dollar Difference to Target'
      ),
      currency = '$',
      digits = 0,
      mark = ','
    )
    
    # Percentage formatting
    tbl <- DT::formatPercentage(
      tbl,
      columns = c(
        'Effective Advance Rate',
        'Target Advance Rate',
        'Difference to Target (%)',
        'Loan LTV'
      ),
      digits = 2
    )
    
    tbl
  })
  
  loan_snapshot <- reactive({
    req(scenario(), input$loan_asof)
    d <- as.Date(input$loan_asof)
    s <- scenario()$states
    # Most recent post-payoff state on/before date; if none, derive opening state.
    prev <- s[s$date <= d, , drop = FALSE]
    if (nrow(prev)) {
      lastday <- max(prev$date)
      o <- prev[prev$date == lastday, , drop = FALSE]
      lastorigin <- tail(unique(o$origin), 1)
      return(o[o$origin == lastorigin, , drop = FALSE])
    }
    x <- scenario()$inputs
    data.frame(
      loan = x[['Loan Name']],
      active = TRUE,
      collateral = !(identical(scenario()$config$office_zero_repo, 'remove') &
                       x[['Property Type']] == 'Office' & x[['Current Advance']] <= scenario()$config$tol),
      repo = x[['Current Advance']],
      upb = x$UPB,
      effective_advance = x[['Current Advance']] / x[['Financed UPB']],
      loan_ltv = x[['Current Advance']] / (x[['Property Value']] * x$UPB / (x$UPB + x[['Participations Sold UPB']])),
      target = x[['Target Advance Rate']]
    )
  })
  # Daily drilldown: take the latest full post-payoff loan state through the selected
  # date. Between payoff dates, balances carry forward unchanged.
  daily_selected <- reactive({
    req(scenario(), input$daily_asof)
    day <- as.Date(input$daily_asof)
    z <- scenario()$daily
    row <- z[z$date == day, , drop = FALSE]
    req(nrow(row) == 1)
    row
  })
  daily_loan_snapshot <- reactive({
    req(scenario(), input$daily_asof)
    m <- scenario()
    day <- as.Date(input$daily_asof)
    x <- m$inputs
    z <- data.frame(
      loan = x[['Loan Name']],
      property = x[['Property Type']],
      active = rep(TRUE, nrow(x)),
      collateral = !(identical(m$config$office_zero_repo, 'remove') &
                       x[['Property Type']] == 'Office' & as.numeric(x[['Current Advance']]) <= m$config$tol),
      upb = as.numeric(x[['UPB']]),
      financed_upb = as.numeric(x[['Financed UPB']]),
      repo = as.numeric(x[['Current Advance']]),
      property_value = as.numeric(x[['Property Value']]),
      sold_participation = as.numeric(x[['Participations Sold UPB']]),
      target = as.numeric(x[['Target Advance Rate']]),
      payoff_date = as.Date(x[['Est Payoff Date']]),
      stringsAsFactors = FALSE
    )
    st <- m$states[m$states$date <= day, , drop = FALSE]
    if (nrow(st)) {
      # One state row per loan per event; the final event on the latest date
      # is the complete portfolio snapshot after all same-day repayments.
      last_day <- max(st$date)
      st <- st[st$date == last_day, , drop = FALSE]
      last_origin <- tail(unique(st$origin), 1)
      st <- st[st$origin == last_origin, , drop = FALSE]
      idx <- match(z$loan, st$loan)
      if (anyNA(idx))
        stop('Daily loan state is missing a loan')
      z$active <- st$active[idx]
      z$collateral <- st$collateral[idx]
      z$upb <- st$upb[idx]
      z$financed_upb <- st$financed_upb[idx]
      z$repo <- st$repo[idx]
    }
    z$effective_advance <- z$repo / z$financed_upb
    z$sold_participation[!z$active] <- 0
    z$underlying_upb <- z$upb + z$sold_participation
    z$underlying_ltv <- z$underlying_upb / z$property_value
    z$target_shortfall <- ifelse(z$active, pmax(0, z$repo - z$target * z$financed_upb), 0)
    z$specified <- z$loan %in% schedule_ii
    z$payoff_today <- z$payoff_date == day
    z
  })
  # INPUT HANDLER summary_today: respond to this user action and update the relevant reactive state.
  observeEvent(input$summary_today, {
    updateDateInput(session, 'daily_asof', value = as.Date('2027-01-01'))
  })
  # Jump to the closest principal-activity date strictly before/after the inspected day.
  # Use the event ledger, so partial repayments and multiple same-day events count once.
  # INPUT HANDLER summary_previous_event: respond to this user action and update the relevant reactive state.
  observeEvent(input$summary_previous_event, {
    req(scenario(), input$daily_asof)
    dates <- sort(unique(as.Date(scenario()$events$date)))
    prior <- dates[!is.na(dates) & dates < as.Date(input$daily_asof)]
    if (length(prior))
      updateDateInput(session, 'daily_asof', value = max(prior))
  })
  # INPUT HANDLER summary_next_event: respond to this user action and update the relevant reactive state.
  observeEvent(input$summary_next_event, {
    req(scenario(), input$daily_asof)
    dates <- sort(unique(as.Date(scenario()$events$date)))
    upcoming <- dates[!is.na(dates) & dates > as.Date(input$daily_asof)]
    if (length(upcoming))
      updateDateInput(session, 'daily_asof', value = min(upcoming))
  })
  # When opening Repayment Detail from Summary, select the event on the
  # inspected date. If several occur that day, select the first in ledger order.
  # Dates without an event leave the existing Repayment Detail selection alone.
  # INPUT HANDLER tab: respond to this user action and update the relevant reactive state.
  observeEvent(input$tab, {
    if (!identical(input$tab, 'Repayment Detail')) return()
    req(scenario(), input$daily_asof)
    event_rows <- which(as.Date(scenario()$events$date) == as.Date(input$daily_asof))
    if (length(event_rows))
      updateSelectInput(session, 'event', selected = as.character(event_rows[1]))
  })
  # SUMMARY DASHBOARD: assemble facility metrics for the selected as-of date.
  output$daily_summary <- renderUI({
    z <- daily_selected()
    metric <- function(label, value, extra_class = NULL)
      column(3, div(
        class = paste(c('metric', extra_class), collapse = ' '),
        div(class = 'metric-label', label),
        div(class = 'metric-value', value)
      ))
    sweep_status <- if (isTRUE(z$sequential)) {
      list(value = '100%', style = 'sweep-100')
    } else if (!isTRUE(z$pro_rata)) {
      list(value = '80%', style = 'sweep-80')
    } else {
      list(value = 'Pro-Rata', style = 'sweep-pro-rata')
    }
    # Tile thresholds are based on the selected Summary date.
    office_tile_limit <- if (as.Date(input$daily_asof) < as.Date('2027-10-01')) 0.58 else 0.53
    ltv_tile_class <- if (isTRUE(z$ltltv > z$ltltv_limit)) {
      'threshold-high'
    } else if (isTRUE(z$ltltv > 0.40)) {
      'threshold-mid'
    } else {
      'threshold-low'
    }
    office_tile_class <- if (isTRUE(z$office > office_tile_limit)) 'threshold-high' else 'threshold-low'
    snapshot <- daily_loan_snapshot()
    above_target_count <- sum(snapshot$active & snapshot$target_shortfall > 0.01, na.rm = TRUE)
    above_target_class <- if (above_target_count > 0L) 'threshold-high' else 'threshold-low'
    tagList(
      div(class = 'summary-compact-tiles',
          fluidRow(
            metric('Outstanding repo', compact(z$repo)),
            metric('Principal proceeds today', compact(z$payoff_proceeds)),
            metric('Repo paydowns today', compact(z$repo_paydowns)),
            metric('Seller cash today', compact(z$cash_released))
          ),
          fluidRow(
            metric('Loans above target', as.character(above_target_count), above_target_class),
            metric('Look-through LTV', pct(z$ltltv), ltv_tile_class),
            metric('Office concentration', pct(z$office), office_tile_class),
            metric('Sweep percentage', sweep_status$value, sweep_status$style)
          )),
      local({
        day_events <- scenario()$events[
          as.Date(scenario()$events$date) == as.Date(input$daily_asof),
          , drop = FALSE
        ]
        if (!nrow(day_events)) {
          p(strong('Principal event loan(s): '), 'None')
        } else {
          partial_loans <- unique(as.character(day_events$loan[!is.na(day_events$is_partial) & day_events$is_partial]))
          div(class = 'summary-principal-event',
              strong('Principal event loan(s): '),
              paste(unique(as.character(day_events$loan)), collapse = '; '),
              if (length(partial_loans))
                tags$span(class = 'partial-event-tag',
                          icon('exclamation-triangle'),
                          paste0('Partial Principal Repayment: ', paste(partial_loans, collapse = '; ')))
          )
        }
      })
    )
  })
  # REPORTING: only true calendar month ends, beginning with the current month.
  # Use daily states (not the final partial month in scenario()$monthly).
  observeEvent(input$report_font_size, {
    session$sendCustomMessage('report_table_size', input$report_font_size)
  }, ignoreInit = FALSE)

  output$reporting_month_end <- renderDT({
    req(scenario())
    d <- scenario()$daily
    today <- as.Date('2027-01-01')
    current_month_start <- as.Date(format(today, '%Y-%m-01'))
    first_month_end <- seq(current_month_start, by = 'month', length.out = 2L)[2L] - 1L
    month_start <- as.Date(format(as.Date(d$date), '%Y-%m-01'))
    month_end <- as.Date(vapply(month_start, function(x)
      as.character(seq(x, by = 'month', length.out = 2L)[2L] - 1L), character(1L)))
    d <- d[!is.na(d$date) & d$date >= first_month_end & d$date == month_end, , drop = FALSE]
    d <- d[order(d$date), , drop = FALSE]
    # Quarter ends are March, June, September and December. Period choices
    # include the current quarter/month as the first reporting period.
    quarter_end <- function(date) {
      y <- as.integer(format(date, '%Y'))
      m <- as.integer(format(date, '%m'))
      end_month <- ceiling(m / 3) * 3
      next_y <- y + as.integer(end_month == 12)
      next_m <- if (end_month == 12) 1L else end_month + 1L
      as.Date(sprintf('%04d-%02d-01', next_y, next_m)) - 1L
    }
    add_months_end <- function(date, n) {
      start <- as.Date(format(date, '%Y-%m-01'))
      seq(start, by = 'month', length.out = n + 2L)[n + 2L] - 1L
    }
    period <- input$report_period
    if (is.null(period) || !length(period)) period <- 'two_quarters'
    end_date <- switch(period,
      current_quarter = quarter_end(today),
      two_quarters = add_months_end(quarter_end(today), 3L),
      three_quarters = add_months_end(quarter_end(today), 6L),
      three_months = add_months_end(first_month_end, 2L),
      six_months = add_months_end(first_month_end, 5L),
      twelve_months = add_months_end(first_month_end, 11L),
      all = as.Date('9999-12-31'),
      add_months_end(quarter_end(today), 3L))
    d <- d[d$date <= end_date, , drop = FALSE]
    if (!nrow(d)) {
      return(datatable(data.frame(Message = 'No projected month-end dates on or after the current month.'),
                       rownames = FALSE, options = list(dom = 't', ordering = FALSE)))
    }
    pct_report <- function(x) sprintf('%.1f%%', 100 * x)
    mm_report <- function(x) sprintf('$%.0fM', x / 1e6)
    test_status <- function(passed) {
      ifelse(passed,
             '<span class="report-pill report-pass">PASS</span>',
             '<span class="report-pill report-fail">FAIL</span>')
    }
    report <- data.frame(
      'Date' = format(as.Date(d$date), '%b %d, %Y'),
      'Projected<br>Look-Through LTV' = pct_report(d$ltltv),
      'Maximum<br>Look-Through LTV' = pct_report(d$ltltv_limit),
      'Result' = test_status(!d$trigger_ltltv),
      'Office<br>Concentration' = pct_report(d$office),
      'Maximum<br>Office<br>Concentration' = pct_report(d$office_limit),
      'Result' = test_status(!d$trigger_office),
      'Repo Reduction' = mm_report(d$repo_reduction),
      'Minimum Repo<br>Reduction' = mm_report(d$required_reduction),
      'Result' = test_status(!d$trigger_reduction),
      '.sort_date' = format(as.Date(d$date), '%Y-%m-%d'),
      check.names = FALSE
    )
    datatable(report, rownames = FALSE, escape = FALSE,
              extensions = 'Buttons',
              options = list(
                dom = 'Brtip',
                buttons = list(
                  list(extend = 'copy', text = 'Copy table', exportOptions = list(columns = 0:9, stripHtml = TRUE)),
                  list(extend = 'csv', text = 'Export CSV', exportOptions = list(columns = 0:9, stripHtml = TRUE)),
                  list(extend = 'excel', text = 'Export Excel', title = 'Month-End Facility Scorecard',
                       exportOptions = list(columns = 0:9, stripHtml = TRUE))
                ),
                scrollX = FALSE, pageLength = 25, ordering = FALSE,
                columnDefs = list(
                  list(targets = 10, visible = FALSE, searchable = FALSE),
                  list(targets = 0, orderData = 10),
                  list(targets = c(1,2,4,5,7,8), className = 'dt-right'),
                  list(targets = c(3,6,9), className = 'dt-center', orderable = FALSE)
                ),
                autoWidth = FALSE
              ))
  })

  # OUTPUT daily_loan_table: selected-date portfolio with business-facing column order.
  output$daily_loan_table <- renderDT({
    z <- daily_loan_snapshot()
    retained_share <- ifelse(z$upb + z$sold_participation > 0,
                             z$upb / (z$upb + z$sold_participation), 1)
    allocated_value <- z$property_value * retained_share
    z$lookthrough_ltv <- ifelse(allocated_value > 0, z$repo / allocated_value, 0)
    z <- z[, c('loan', 'payoff_date', 'property', 'property_value',
               'upb', 'financed_upb', 'repo', 'effective_advance',
               'target', 'lookthrough_ltv', 'target_shortfall', 'active',
               'collateral', 'specified'), drop = FALSE]
    names(z) <- c('Loan', 'Expected payoff date', 'Property type',
                  'Property value', 'UPB', 'Financed UPB', 'Repo balance',
                  'Effective advance rate', 'Target advance rate',
                  'Look-through LTV', 'Repo above target', 'Active',
                  'Pledged collateral', 'Specified asset')
    z[['Expected payoff date']] <- format(z[['Expected payoff date']], '%b %d, %Y')
    tbl <- datatable(
      z,
      rownames = FALSE,
      extensions = 'Buttons',
      options = list(
        scrollX = TRUE,
        pageLength = 30,
        dom = 'Bftip',
        buttons = c('copy', 'csv'),
        order = list(list(0, 'asc'))
      )
    )
    tbl <- DT::formatCurrency(
      tbl,
      columns = c('Property value', 'UPB', 'Financed UPB',
                  'Repo balance', 'Repo above target'),
      currency = '$',
      digits = 0
    )
    DT::formatPercentage(
      tbl,
      columns = c('Effective advance rate', 'Target advance rate',
                  'Look-through LTV'),
      digits = 1
    )
  })
  # OUTPUT daily_events: render reactive content for this dashboard component.
  output$daily_events <- renderDT({
    day <- as.Date(input$daily_asof)
    z <- scenario()$events
    z <- z[z$date == day, c(
      'loan',
      'waterfall',
      'proceeds',
      'origin_repo_paid',
      'cross_repo_paid',
      'cash_released',
      'conditional_release',
      'unresolved_cash'
    ), drop = FALSE]
    show_table(z, 10)
  })
  # OUTPUT daily_allocations: render reactive content for this dashboard component.
  output$daily_allocations <- renderDT({
    day <- as.Date(input$daily_asof)
    z <- scenario()$allocations
    show_table(z[z$date == day, , drop = FALSE], 15)
  })
  # OUTPUT daily_calendar: render reactive content for this dashboard component.
  output$daily_calendar <- renderDT({
    z <- scenario()$daily
    z <- z[, c(
      'date',
      'payoff_loan',
      'repo',
      'ltltv',
      'office',
      'sequential',
      'payoff_proceeds',
      'repo_paydowns',
      'cash_released'
    ), drop = FALSE]
    names(z) <- pretty_header(names(z))
    tbl <- datatable(
      z,
      rownames = FALSE,
      selection = 'single',
      options = list(
        scrollX = TRUE,
        pageLength = 12,
        searching = TRUE,
        order = list(list(0, 'asc'))
      )
    )
    style_dt(tbl, z)
  }, server = FALSE)
  # INPUT HANDLER daily_calendar_rows_selected: respond to this user action and update the relevant reactive state.
  observeEvent(input$daily_calendar_rows_selected, {
    i <- input$daily_calendar_rows_selected
    req(length(i) == 1, scenario())
    d <- scenario()$daily
    if (i >= 1 &&
        i <= nrow(d))
      updateDateInput(session, 'daily_asof', value = d$date[i])
  })
  # LOAN DETAIL: show each asset's projected balance and leverage on the selected date.
  output$loan_detail <- renderDT({
    a <- loan_snapshot()
    x <- scenario()$inputs
    # Allocate collateral value to the retained interest; sold principal is not swept.
    idx <- match(a$loan, x[['Loan Name']])
    property_value <- as.numeric(x[['Property Value']][idx])
    original_upb <- as.numeric(x[['UPB']][idx])
    sold_participation <- as.numeric(x[['Participations Sold UPB']][idx])
    a$ltltv <- ifelse(is.finite(property_value) & property_value > 0 &
                        is.finite(original_upb) & original_upb > 0,
                      (a$repo / original_upb) *
                        ((original_upb + sold_participation) / property_value),
                      NA_real_)
    view <- a[, c('loan', 'active', 'collateral', 'repo', 'upb',
                  'effective_advance', 'loan_ltv', 'ltltv', 'target'),
              drop = FALSE]
    names(view) <- c('Loan', 'Active', 'Pledged Collateral',
                     'Repo Balance', 'Loan UPB', 'Effective Advance Rate',
                     'Loan LTV', 'Look-Through LTV', 'Target Advance Rate')
    # No scrollX: keeps the header and body in one aligned table.
    show_table(view, 30, horizontal_scroll = FALSE, column_filters = FALSE)
  })
  # OUTPUT opening_loans: render reactive content for this dashboard component.
  output$opening_loans <- renderDT({
    x <- scenario()$inputs
    view <- data.frame(
      loan = x[['Loan Name']],
      type = x[['Property Type']],
      UPB = x$UPB,
      financed_UPB = x[['Financed UPB']],
      opening_repo = x[['Current Advance']],
      target = x[['Target Advance Rate']],
      property_value = x[['Property Value']],
      payoff_date = x[['Est Payoff Date']]
    )
    names(view) <- c('Loan', 'Property Type', 'Loan UPB',
                     'Financed UPB', 'Opening Repo Balance',
                     'Target Advance Rate', 'Property Value',
                     'Estimated Payoff Date')
    show_table(view, 30, horizontal_scroll = FALSE, column_filters = FALSE)
  })
  # OUTPUT flags: render reactive content for this dashboard component.
  output$flags <- renderDT({
    show_table(scenario()$flags, 25)
  })
  # OUTPUT export_csv: provide a downloadable report for this dashboard component.
  output$export_csv <- downloadHandler(
    filename = function()
      paste0('repo_daily_', as.Date('2027-01-01'), '.csv'),
    content = function(file)
      write.csv(scenario()$daily, file, row.names = FALSE)
  )
  # Loan-level month-end balance matrix, as a standalone Excel workbook.
  
  # OUTPUT export_monthly_repo: provide a downloadable report for this dashboard component.
  output$export_monthly_repo <- downloadHandler(
    filename = function() {
      paste0('Lender_Loan_Repo_Month_End_', as.Date('2027-01-01'), '.xlsx')
    },
    
    contentType = 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
    
    content = function(file) {
      
      if (!requireNamespace('openxlsx', quietly = TRUE)) {
        stop('Install openxlsx to export Excel')
      }
      
      req(scenario())
      balances <- monthly_loan_repo(scenario())
      
      w <- openxlsx::createWorkbook()
      sheet <- 'Monthly Loan Repo'
      
      openxlsx::addWorksheet(w, sheet)
      openxlsx::writeData(w, sheet, balances)
      
      # Worksheet layout
      openxlsx::freezePane(
        w, sheet,
        firstRow = TRUE,
        firstCol = TRUE
      )
      
      openxlsx::setColWidths(w, sheet, cols = 1, widths = 35)
      
      if (ncol(balances) > 1L) {
        openxlsx::setColWidths(
          w, sheet,
          cols = 2:ncol(balances),
          widths = 20
        )
      }
      
      # Accounting format: 2 decimals, parentheses for negatives,
      # and dashes for zero balances.
      accounting_format <- '_(* #,##0.00_);_(* (#,##0.00);_(* "-"??_);_(@_)'
      
      accounting_style <- openxlsx::createStyle(
        numFmt = accounting_format
      )
      
      # Navy column headers
      header_style <- openxlsx::createStyle(
        fgFill = '#20564E',
        fontColour = '#FFFFFF',
        textDecoration = 'bold'
      )
      
      openxlsx::addStyle(
        w, sheet,
        style = header_style,
        rows = 1,
        cols = 1:ncol(balances),
        gridExpand = TRUE
      )
      
      # Determine data and total rows
      total_row <- nrow(balances) + 1L
      first_data_row <- 2L
      last_data_row <- total_row - 1L
      
      # Format individual loan balances
      if (ncol(balances) > 1L && last_data_row >= first_data_row) {
        openxlsx::addStyle(
          w, sheet,
          style = accounting_style,
          rows = first_data_row:last_data_row,
          cols = 2:ncol(balances),
          gridExpand = TRUE
        )
      }
      
      # Light-blue Total row, with Accounting format
      total_style <- openxlsx::createStyle(
        fgFill = '#F6EADC',
        textDecoration = 'bold',
        border = 'top',
        borderColour = '#D6B994',
        numFmt = accounting_format
      )
      
      openxlsx::addStyle(
        w, sheet,
        style = total_style,
        rows = total_row,
        cols = 1:ncol(balances),
        gridExpand = TRUE
      )
      
      # Replace hardcoded totals with Excel SUM formulas
      # Column A is excluded.
      if (ncol(balances) > 1L && last_data_row >= first_data_row) {
        
        for (col in 2:ncol(balances)) {
          
          col_letter <- openxlsx::int2col(col)
          
          formula <- sprintf(
            'SUM(%s%d:%s%d)',
            col_letter,
            first_data_row,
            col_letter,
            last_data_row
          )
          
          openxlsx::writeFormula(
            w,
            sheet = sheet,
            x = formula,
            startCol = col,
            startRow = total_row
          )
        }
      }
      
      openxlsx::saveWorkbook(
        w,
        file,
        overwrite = TRUE
      )
    }
  )
  
  # Upload-compatible loan input template; read_inputs() skips the first row.
  # OUTPUT export_inputs: provide a downloadable report for this dashboard component.
  output$export_inputs <- downloadHandler(
    filename = function() paste0('Lender_Repo_Loan_Inputs_', as.Date('2027-01-01'), '.xlsx'),
    contentType = 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
    content = function(file) {
      if (!requireNamespace('openxlsx', quietly=TRUE))
        stop('Install openxlsx to export Excel')
      z <- edited()[, required_columns, drop=FALSE]
      z[['Exclude']] <- ifelse(z[['Loan Name']] %in% excluded_payoffs(), 'Y', 'N')
      z[['Est Payoff Date']] <- as.Date(z[['Est Payoff Date']])
      w <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(w, 'Loan Inputs', gridLines=FALSE)
      openxlsx::writeData(w, 'Loan Inputs', z, startCol=2, startRow=2,
                          colNames=TRUE, rowNames=FALSE, withFilter=TRUE)
      header <- openxlsx::createStyle(fgFill='#20564E', fontColour='#FFFFFF',
                                      textDecoration='bold', wrapText=TRUE)
      openxlsx::addStyle(w, 'Loan Inputs', header, rows=2,
                         cols=2:(ncol(z)+1L), gridExpand=TRUE)
      openxlsx::setRowHeights(w, 'Loan Inputs', rows=2, heights=34)
      openxlsx::setColWidths(w, 'Loan Inputs', cols=1, widths=3)
      openxlsx::setColWidths(w, 'Loan Inputs', cols=2, widths=30)
      openxlsx::setColWidths(w, 'Loan Inputs', cols=3:(ncol(z)+1L), widths=21)
      if(nrow(z)>0L) {
        rows <- seq.int(3L,nrow(z)+2L)
        openxlsx::addStyle(w,'Loan Inputs',openxlsx::createStyle(numFmt='yyyy-mm-dd'),
                           rows=rows,cols=6,gridExpand=TRUE)
        openxlsx::addStyle(w,'Loan Inputs',openxlsx::createStyle(numFmt='#,##0.00;[Red](#,##0.00);-'),
                           rows=rows,cols=c(3,4,7,10,11,12),gridExpand=TRUE)
        openxlsx::addStyle(w,'Loan Inputs',openxlsx::createStyle(numFmt='0.00%'),
                           rows=rows,cols=c(8,9),gridExpand=TRUE)
      }
      openxlsx::freezePane(w,'Loan Inputs',firstActiveRow=3,firstActiveCol=3)
      openxlsx::saveWorkbook(w,file,overwrite=TRUE)
    }
  )
}

shinyApp(ui, server)