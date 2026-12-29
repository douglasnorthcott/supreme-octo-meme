options(shiny.maxRequestSize = 500 * 1024^2)
library(shiny)
library(readr)
library(shinyBS)
library(shinyjs)
library(shinyjqui)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)
library(purrr)
library(bslib)
library(haven)
library(paws.storage)

config_env <- new.env(parent = globalenv())
source("config.R", local = config_env)
if (length(config_env) > 0L) {
  list2env(as.list(config_env, all.names = TRUE), envir = environment())
}

is_test <- isTRUE(config_env$TEST)
is_prod <- isTRUE(config_env$PROD)

if (is_test && is_prod) {
  stop("Configuration error in config.R: TEST and PROD cannot both be TRUE.")
} else if (is_prod) {
  s3_prefix <- "GTM_Inventory_datasets/Prod"
} else if (is_test) {
  s3_prefix <- "GTM_Inventory_datasets/Staging-Prod"
} else {
  stop("Configuration error in config.R: Set either TEST <- TRUE or PROD <- TRUE.")
}

s3_bucket <- "emmes.crid.rshiny"


# Optional admin passcode read from environment variable (e.g., in .Renviron or Posit Connect)
ADMIN_PASSCODE <- Sys.getenv("GTM_ADMIN_PASSCODE", unset = "")

# Format 5-digit (23024 -> 23-0024) or 6-digit (230024 -> 23-0024) protocol IDs for display
format_protocol_id <- function(protocol) {
  if (is.null(protocol)) return(character(0))
  p <- trimws(as.character(protocol))
  ifelse(
    grepl("^[0-9]{5}$", p),
    sub("^([0-9]{2})([0-9]{3})$", "\\1-0\\2", p),
    ifelse(
      grepl("^[0-9]{6}$", p),
      sub("^([0-9]{2})([0-9]{4})$", "\\1-\\2", p),
      p
    )
  )
}

# Normalize admin input (e.g. "23-0024" -> "23024", "23024" -> "23024") for consistent S3 keys
normalize_protocol_id <- function(input_str) {
  p <- trimws(as.character(or_default(input_str, "")))
  if (!nzchar(p)) {
    stop("Please enter a Protocol ID to onboard.")
  }
  
  # Convert formatted XX-0XXX back to canonical 5-digit XXXXX S3 folder key
  if (grepl("^[0-9]{2}-0[0-9]{3}$", p)) {
    p <- sub("^([0-9]{2})-0([0-9]{3})$", "\\1\\2", p)
  } else if (grepl("^[0-9]{2}-[0-9]{4}$", p)) {
    p <- gsub("-", "", p, fixed = TRUE)
  }
  
  if (!grepl("^[A-Za-z0-9_-]+$", p)) {
    stop("Protocol ID may only contain letters, numbers, underscores, or hyphens.")
  }
  
  p
}

run_aws <- function(args) {
  result <- suppressWarnings(
    system2(
      "aws",
      vapply(args, shQuote, character(1)),
      stdout = TRUE,
      stderr = TRUE
    )
  )
  
  status <- attr(result, "status")
  if (!is.null(status) && status != 0L) {
    stop("AWS command failed: ", paste(result, collapse = "\n"))
  }
  
  result
}

list_protocols_from_s3 <- function() {
  result <- run_aws(c(
    "s3api",
    "list-objects-v2",
    "--bucket", s3_bucket,
    "--prefix", paste0(s3_prefix, "/"),
    "--query", "Contents[].Key",
    "--output", "text"
  ))
  
  keys <- unlist(strsplit(paste(result, collapse = "\t"), "[\t\r\n ]+"))
  valid_pattern <- paste0("^", s3_prefix, "/([^/]+)/.+")
  keys <- keys[grepl(valid_pattern, keys)]
  if (length(keys) == 0L) return(character(0))
  
  protocols <- unique(sub(valid_pattern, "\\1", keys))
  protocols <- protocols[grepl("^[A-Za-z0-9_-]+$", protocols)]
  sort(protocols)
}

get_protocol_status <- function() {
  result <- run_aws(c(
    "s3api",
    "list-objects-v2",
    "--bucket", s3_bucket,
    "--prefix", paste0(s3_prefix, "/"),
    "--query", "Contents[].Key",
    "--output", "text"
  ))
  
  keys <- unlist(strsplit(paste(result, collapse = "\t"), "[\t\r\n ]+"))
  valid_pattern <- paste0("^", s3_prefix, "/([^/]+)/.+")
  keys <- keys[grepl(valid_pattern, keys)]
  protocols <- sort(unique(sub(valid_pattern, "\\1", keys)))
  protocols <- protocols[grepl("^[A-Za-z0-9_-]+$", protocols)]
  
  purrr::map_dfr(
    protocols,
    function(protocol) {
      protocol_keys <- keys[grepl(
        paste0("^", s3_prefix, "/", protocol, "/"),
        keys
      )]
      
      tibble(
        Protocol = format_protocol_id(protocol),
        `Raw ID` = protocol,
        GTM      = any(grepl("/gtm\\.rds$", protocol_keys)),
        CS       = any(grepl("/CS\\.rds$", protocol_keys)),
        Enroll   = any(grepl("/enroll\\.rds$", protocol_keys)),
        DataDict = any(grepl("/datadict\\.rds$", protocol_keys)),
        CodeList = any(grepl("/codelist\\.rds$", protocol_keys)),
        SiteName = any(grepl("/sitename\\.rds$", protocol_keys)),
        SNSP     = any(grepl("/snsp\\.rds$", protocol_keys))
      )
    }
  )
}

validate_protocol <- function(protocol) {
  protocol <- trimws(protocol)
  
  if (length(protocol) != 1L ||
      is.na(protocol) ||
      !nzchar(protocol)) {
    stop("Please select a protocol from the Protocol ID dropdown.")
  }
  
  if (!grepl("^[A-Za-z0-9_-]+$", protocol)) {
    stop("Protocol must contain only letters, numbers, underscores, or hyphens.")
  }
  
  protocol
}

s3_key <- function(protocol, filename) {
  paste(s3_prefix, validate_protocol(protocol), filename, sep = "/")
}

save_dataset_to_s3 <- function(data, protocol, filename) {
  local_file <- tempfile(fileext = ".rds")
  on.exit(unlink(local_file), add = TRUE)
  
  saveRDS(data, local_file, compress = FALSE)
  
  run_aws(c(
    "s3", "cp", local_file,
    paste0("s3://", s3_bucket, "/", s3_key(protocol, filename))
  ))
}

initialize_protocol_in_s3 <- function(protocol, created_by = "", notes = "") {
  meta <- list(
    protocol = protocol,
    formatted_protocol = format_protocol_id(protocol),
    initialized_at_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    created_by = trimws(as.character(created_by)),
    notes = trimws(as.character(notes))
  )
  save_dataset_to_s3(meta, protocol, "_protocol_meta.rds")
}

load_dataset_from_s3 <- function(protocol, filename) {
  local_file <- tempfile(fileext = ".rds")
  on.exit(unlink(local_file), add = TRUE)
  
  run_aws(c(
    "s3", "cp",
    paste0("s3://", s3_bucket, "/", s3_key(protocol, filename)),
    local_file
  ))
  
  readRDS(local_file)
}

get_last_updated <- function(protocol, filename) {
  result <- run_aws(c(
    "s3api", "head-object",
    "--bucket", s3_bucket,
    "--key", s3_key(protocol, filename),
    "--query", "LastModified",
    "--output", "text"
  ))
  
  timestamp <- as.POSIXct(
    substr(gsub("T", " ", result[1], fixed = TRUE), 1, 19),
    format = "%Y-%m-%d",
    tz = "UTC"
  )
  
  if (is.na(timestamp)) {
    stop("Could not parse S3 LastModified for ", filename)
  }
  
  timestamp
}

normalize_secondary_use <- function(data) {
  if (!"CS1FTRUS" %in% names(data)) {
    return(data)
  }
  
  if (!"CS2SDFUS" %in% names(data)) {
    names(data)[names(data) == "CS1FTRUS"] <- "CS2SDFUS"
    return(data)
  }
  
  old <- as.character(data$CS1FTRUS)
  current <- as.character(data$CS2SDFUS)
  conflict <- !is.na(old) & !is.na(current) & old != current
  
  if (any(conflict)) {
    stop("CS1FTRUS and CS2SDFUS contain conflicting values.")
  }
  
  data$CS2SDFUS <- dplyr::coalesce(current, old)
  data$CS1FTRUS <- NULL
  data
}

or_default <- function(x, y) {
  if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
}

LARGE_THRESHOLD <- 250L
DEFAULT_LARGE_VIEW <- "paginated" # Options: "paginated", "summary", "dense"

# Single-hue blue gradient (lighter = fewer samples, darker = more samples)
HEATMAP_COLORSCALE <- list(
  list(0.00, "#DCEAF7"),
  list(0.25, "#9ECAE1"),
  list(0.50, "#4292C6"),
  list(0.75, "#0F4C81"),
  list(1.00, "#08306B")
)

VISIT_ORDER <- c(
  "01", "01A", "01B", "01C", "01D", "01E", "01F", "01G", "01H", "01I", "01J", "01K", "01L", "01S", "01T",
  "02", "02A", "02B", "02C", "02D", "02S", "02T",
  "03", "03A", "03B", "03C", "03D", "03S", "03T",
  "04", "04A", "04C", "04D", "04S", "04T",
  "05", "05A", "05C", "05D", "05S", "05T",
  "06", "06A", "06C", "06D", "06S", "06T",
  "07", "07A", "07B", "07C", "07D", "07E", "07F", "07FS", "07G", "07GS", "07H", "07I", "07J", "07K", "07L", "07S", "07T",
  "08", "08B", "08C", "08D", "08E", "08S", "08T",
  "09", "09B", "09C", "09S", "09T",
  "10", "11", "12"
)


Inventory <- function() {
  tagList(
    fluidPage(
      useShinyjs(),
      shinyjqui::jqui_draggable(tags$div(style = "display:none;")),
      dashboardPage(
        skin = "blue",
        dashboardHeader(disable = TRUE),
        dashboardSidebar(disable = TRUE, width = 300),
        dashboardBody(
          tags$head(
            tags$style(HTML("
              .hero-banner {
                background: linear-gradient(135deg, #0F4C81, #2B7DB8);
                color: white;
                padding: 20px;
                border-radius: 12px;
                margin-bottom: 20px;
                display: flex;
                align-items: center;
                box-shadow: 0 4px 15px rgba(0,0,0,.15);
              }
              .hero-logo {
                height: 65px;
                margin-right: 20px;
              }
              .hero-text h2 {
                margin: 0;
                font-weight: 600;
              }
              .hero-text p {
                margin: 0;
                opacity: .85;
              }
              .upload-card {
                background: white;
                padding: 30px;
                border-radius: 12px;
                box-shadow: 0 4px 20px rgba(0,0,0,0.08);
                margin-top: 15px;
                border: 1px solid #f0f0f0;
              }
              .instructions-callout {
                background-color: #f8fbff;
                border-left: 6px solid #2B7DB8;
                padding: 20px;
                border-radius: 4px 8px 8px 4px;
                box-shadow: 0 2px 8px rgba(0,0,0,0.04);
                margin-top: 15px;
                margin-bottom: 20px;
              }
              .instructions-callout h4 {
                color: #0F4C81;
                font-weight: 600;
                margin-top: 0;
              }
              .instructions-callout ul {
                margin-bottom: 0;
                padding-left: 20px;
              }
              .instructions-callout li {
                margin-bottom: 6px;
              }
              .protocol-activation-zone {
                background-color: #fafbfc;
                border: 1px solid #e1e4e8;
                border-radius: 8px;
                padding: 20px;
                margin-bottom: 30px;
              }
              .admin-preview-box {
                background: #f4f8fc;
                border: 1px solid #cfe2f3;
                border-radius: 6px;
                padding: 10px 14px;
                margin-bottom: 15px;
                font-size: 13px;
                color: #0F4C81;
              }
              .draggable {
                border: 1px solid #ccc;
                border-radius: 5px;
                padding: 6px 10px;
                margin: 5px;
                cursor: move;
                text-align: center;
                box-shadow: 2px 2px 5px rgba(0, 0, 0, 0.3);
                background-color: #66C2A5;
                font-weight: 500;
                z-index: 100;
              }
              .drop-target {
                border: 1px dashed #ccc;
                border-radius: 5px;
                padding: 10px;
                min-height: 52px;
                text-align: center;
                display: flex;
                justify-content: center;
                align-items: center;
              }
              .drop-target p {
                margin: 0;
              }
              .bslib-value-box {
                padding: 2px;
              }
              .row {
                --bs-gutter-x: 0.5rem !important;
              }
              .nav-tabs {
                border-bottom: none;
                background: #f3f4f6;
                padding: 6px;
                border-radius: 10px;
              }
              .nav-tabs > li > a {
                border: none !important;
                border-radius: 8px;
                color: #555;
                padding: 10px 18px;
                font-weight: 500;
              }
              .nav-tabs > li.active > a,
              .nav-tabs > li.active > a:hover,
              .nav-tabs > li.active > a:focus {
                background: white !important;
                color: #0078D4 !important;
                box-shadow: 0 2px 6px rgba(0,0,0,.12);
              }
              .blue-gradient-box .box-header {
                background: linear-gradient(135deg, #0F4C81 0%, #2B7DB8 100%) !important;
                color: white !important;
              }
              .light-blue-gradient-box .box-header {
                background: linear-gradient(135deg, #3A90C4 0%, #EDF6FA 100%) !important;
                color: white !important;
              }
              .small-box {
                border-radius: 12px;
                box-shadow: 0 4px 12px rgba(0,0,0,0.12);
                transition: all 0.2s ease;
                margin-bottom: 20px;
              }
              .small-box:hover {
                transform: translateY(-2px);
                box-shadow: 0 6px 18px rgba(0,0,0,0.18);
              }
              .small-box h3 {
                font-size: 32px !important;
                font-weight: 600;
              }
              .small-box p {
                font-size: 14px !important;
                opacity: 0.9;
              }
              .tooltip-inner {
                max-width: 280px;
                font-size: 13px;
                padding: 8px 10px;
              }
            "))
          ),
          
          fluidRow(
            column(
              12,
              div(
                class = "hero-banner",
                img(src = "logo.png", class = "hero-logo"),
                div(
                  class = "hero-text",
                  h2("GTM Inventory Selector"),
                  p("Specimen Availability Dashboard")
                )
              )
            )
          ),
          
          tabsetPanel(
            id = "main_nav_tabs",
            tabPanel(
              "Upload",
              div(
                class = "instructions-callout",
                h4(icon("info-circle"), " Instructions"),
                tags$ul(
                  tags$li(HTML("<b>Selecting a Protocol:</b> Choose an existing formatted protocol (e.g., <code>23-0024</code>) from the <b>Protocol ID</b> dropdown and click <b>Activate Protocol</b>.")),
                  tags$li(HTML("<b>Adding a New Protocol:</b> Standard users should contact the GTM Inventory / Data Management team to onboard a brand-new protocol. Authorized administrators can click <b>Onboard New Protocol (Admin)</b> below to initialize a new protocol folder directly in S3.")),
                  tags$li(HTML("<b>Updating Datasets:</b> After activating a protocol, you can upload a more recent <code>.sas7bdat</code> version of any individual file at any time to replace the stored version and refresh its <i>Last Updated</i> timestamp.")),
                  tags$li(HTML("<b>Supported Files & Validation:</b> Only <code>.sas7bdat</code> files may be uploaded, and all uploaded files must contain <code>PROT</code> values matching the activated protocol.")),
                  tags$li(HTML("<b>Viewing Dashboard:</b> The <b>Main Page</b> tab populates automatically once all required datasets for the protocol are loaded."))
                )
              ),
              
              div(
                class = "upload-card",
                h2(
                  icon("database"),
                  " Dataset Management",
                  style = "color: #333; margin-top: 0; font-weight: 600; font-size: 24px;"
                ),
                
                div(
                  class = "protocol-activation-zone",
                  h4(
                    "1. Activate or Onboard Protocol",
                    style = "margin-top: 0; font-weight: 600; color: #2B7DB8; font-size: 16px;"
                  ),
                  fluidRow(
                    column(
                      4,
                      selectInput(
                        "storage_protocol",
                        "Protocol ID",
                        choices = c("Loading ingested protocols..." = ""),
                        width = "100%"
                      )
                    ),
                    column(
                      8,
                      tags$div(
                        style = "margin-top: 25px; display: flex; flex-wrap: wrap; gap: 8px;",
                        actionButton(
                          "load_protocol",
                          "Activate Protocol",
                          class = "btn-primary",
                          style = "background-color: #2B7DB8; border-color: #0F4C81;"
                        ),
                        actionButton(
                          "browse_protocols",
                          "Browse Available Data",
                          icon = icon("folder-open"),
                          class = "btn-default"
                        ),
                        actionButton(
                          "open_onboard_modal",
                          "Onboard New Protocol (Admin)",
                          icon = icon("plus-circle"),
                          class = "btn-default",
                          style = "border-color: #2B7DB8; color: #0F4C81; font-weight: 500;"
                        )
                      )
                    )
                  ),
                  tags$div(
                    style = "margin-top: 5px; font-weight: 500; color: #555;",
                    textOutput("active_protocol")
                  )
                ),
                
                h4(
                  "2. Upload or Refresh Datasets",
                  style = "font-weight: 600; color: #333; margin-bottom: 20px; font-size: 16px;"
                ),
                fluidRow(
                  column(
                    6,
                    fileInput("gtm_upload", "GTM", accept = ".sas7bdat"),
                    uiOutput("gtm_info"),
                    
                    fileInput("CS_upload", "CS", accept = ".sas7bdat"),
                    uiOutput("CS_info"),
                    
                    fileInput("enroll_upload", "Enrollment", accept = ".sas7bdat"),
                    uiOutput("enroll_info")
                  ),
                  column(
                    6,
                    fileInput("datadict_upload", "Data Dictionary", accept = ".sas7bdat"),
                    uiOutput("datadict_info"),
                    
                    fileInput("codelist_upload", "Code List", accept = ".sas7bdat"),
                    uiOutput("codelist_info"),
                    
                    fileInput("sitename_upload", "Site Names", accept = ".sas7bdat"),
                    uiOutput("sitename_info"),
                    
                    fileInput("snsp_upload", "SNSP", accept = ".sas7bdat"),
                    uiOutput("snsp_info")
                  )
                )
              )
            ),
            
            tabPanel(
              "Main Page",
              br(),
              fluidRow(
                column(
                  width = 4,
                  valueBoxOutput("participants_boxinv", width = 12)
                ),
                column(
                  width = 4,
                  valueBoxOutput("aliquots_box", width = 12)
                ),
                column(
                  width = 4,
                  valueBoxOutput("complete_sets_box", width = 12)
                )
              ),
              
              fluidRow(
                column(
                  2,
                  div(
                    class = "blue-gradient-box",
                    box(
                      title = "Filter Criteria",
                      status = "primary",
                      solidHeader = TRUE,
                      width = 12,
                      uiOutput("spec_filter"),
                      uiOutput("spec_filter2")
                    )
                  )
                ),
                column(
                  1,
                  br(), br(),
                  uiOutput("inputs3")
                ),
                column(
                  9,
                  div(
                    style = "margin: 15px 15px; padding-top: 0px;",
                    fluidRow(uiOutput("inputs1"), uiOutput("inputs2")),
                    br(),
                    fluidRow(uiOutput("inputs4"))
                  ),
                  div(
                    class = "blue-gradient-box",
                    box(
                      title = "Availability (Count) Across Variables",
                      status = "primary",
                      solidHeader = TRUE,
                      width = 12,
                      collapsible = TRUE,
                      collapsed = FALSE,
                      uiOutput("plot_controls"),
                      div(
                        style = "overflow-y: auto; max-height: 750px;",
                        uiOutput("plot_inv_container")
                      )
                    )
                  )
                )
              ),
              
              fluidRow(
                column(
                  12,
                  div(
                    class = "blue-gradient-box",
                    box(
                      title = "Inventory Breakdown & Specimen Tables",
                      status = "primary",
                      solidHeader = TRUE,
                      width = 12,
                      collapsible = TRUE,
                      collapsed = FALSE,
                      tabsetPanel(
                        id = "inventory_tables_tabs",
                        tabPanel(
                          "Data Breakdown",
                          br(),
                          DTOutput("dataTable_inv")
                        ),
                        tabPanel(
                          "Eligible Complete Sets",
                          br(),
                          downloadButton("download_complete_sets", "Download Complete Sets CSV"),
                          br(), br(),
                          DTOutput("complete_sets_table")
                        ),
                        tabPanel(
                          "Cohort Breakdown",
                          br(),
                          downloadButton("download_cohort", "Download Cohort CSV"),
                          br(), br(),
                          DTOutput("cohort_table")
                        ),
                        tabPanel(
                          "Specimens",
                          br(),
                          downloadButton("download_specimens", "Download Specimens CSV"),
                          downloadButton("download_participants", "Download Participants CSV"),
                          br(), br(),
                          DTOutput("specimens_table")
                        )
                      )
                    )
                  )
                )
              )
            )
          ),
          
          tags$script(HTML("
            var varDisplayLabels = {
              'Visit': 'Visit',
              'Participant ID': 'Participant ID',
              'Specimen Type': 'Specimen Type',
              'Specimen Purpose': 'Specimen Purpose',
              'Consent Secondary Use': 'Consent for secondary use',
              'Protocol Segment': 'Protocol Segment'
            };

            function makeDraggableChip(varId) {
              var label = varDisplayLabels[varId] || varId;
              return $('<p/>', {
                'class': 'draggable',
                'id': varId,
                'text': label
              });
            }

            function bindDraggables() {
              $('#draggableVars .draggable').each(function() {
                if ($(this).data('ui-draggable')) {
                  $(this).draggable('destroy');
                }
                $(this).draggable({
                  revert: 'invalid',
                  helper: 'clone',
                  cursor: 'move',
                  zIndex: 9999
                });
              });
            }

            function returnChipToTray(oldVar) {
              if (!oldVar) return;
              var exists = $('#draggableVars .draggable').filter(function() {
                return $(this).attr('id') === oldVar;
              }).length > 0;
              if (!exists && $('#draggableVars').length > 0) {
                var chip = makeDraggableChip(oldVar);
                var firstBtn = $('#draggableVars button').first();
                if (firstBtn.length > 0) {
                  chip.insertBefore(firstBtn);
                } else {
                  $('#draggableVars').append(chip);
                }
                bindDraggables();
              }
            }

            window.initInventoryDnD = function() {
              bindDraggables();

              if ($('#xaxis_drop').length > 0) {
                if ($('#xaxis_drop').data('ui-droppable')) {
                  $('#xaxis_drop').droppable('destroy');
                }
                $('#xaxis_drop').droppable({
                  accept: '.draggable',
                  drop: function(event, ui) {
                    var draggableId = ui.draggable.attr('id');
                    var prevVar = $('#xaxis_drop').attr('data-current-var');
                    ui.draggable.remove();
                    if (prevVar && prevVar !== draggableId) {
                      returnChipToTray(prevVar);
                    }
                    $('#xaxis_drop').attr('data-current-var', draggableId);
                    $('#xaxis_drop').html(
                      '<p style=\"background-color: #66C2A5; height: 36px; min-width: 175px; border-radius: 5px; padding: 6px 12px; margin: 5px; border: 1px solid #ccc; box-shadow: 2px 2px 5px rgba(0, 0, 0, 0.3); font-weight: bold;\">' +
                      draggableId + '</p>'
                    );
                    Shiny.setInputValue('xaxis_drop', draggableId, {priority: 'event'});
                  }
                });
              }

              if ($('#yaxis_drop').length > 0) {
                if ($('#yaxis_drop').data('ui-droppable')) {
                  $('#yaxis_drop').droppable('destroy');
                }
                $('#yaxis_drop').droppable({
                  accept: '.draggable',
                  drop: function(event, ui) {
                    var draggableId = ui.draggable.attr('id');
                    var prevVar = $('#yaxis_drop').attr('data-current-var');
                    ui.draggable.remove();
                    if (prevVar && prevVar !== draggableId) {
                      returnChipToTray(prevVar);
                    }
                    $('#yaxis_drop').attr('data-current-var', draggableId);
                    $('#yaxis_drop').html(
                      '<div style=\"background-color:#66C2A5; width:40px; height:180px; border-radius:5px; padding:5px; margin:5px auto; border:1px solid #ccc; box-shadow:2px 2px 5px rgba(0,0,0,0.3); writing-mode:vertical-lr; transform:rotate(180deg); display:flex; align-items:center; justify-content:center; font-weight:bold;\">' +
                      draggableId + '</div>'
                    );
                    Shiny.setInputValue('yaxis_drop', draggableId, {priority: 'event'});
                  }
                });
              }
            };

            $(document).on('shiny:value', function(event) {
              if (event.name === 'inputs1' || event.name === 'inputs3' || event.name === 'inputs4') {
                setTimeout(window.initInventoryDnD, 50);
              }
            });

            $(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"]', function(e) {
              setTimeout(window.initInventoryDnD, 50);
              if ($.fn.dataTable) {
                $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
              }
            });

            $(document).on('mouseenter', '[data-toggle=\"tooltip\"]', function() {
              if (!$(this).data('bs.tooltip')) {
                $(this).tooltip({ container: 'body' });
                $(this).tooltip('show');
              }
            });
          "))
        )
      )
    )
  )
}


server <- function(input, output, session) {
  
  dataset_specs <- list(
    gtm      = list(label = "GTM",             file = "gtm.rds"),
    CS       = list(label = "CS",              file = "CS.rds"),
    enroll   = list(label = "Enrollment",      file = "enroll.rds"),
    datadict = list(label = "Data Dictionary", file = "datadict.rds"),
    codelist = list(label = "Code List",       file = "codelist.rds"),
    sitename = list(label = "Site Names",      file = "sitename.rds"),
    snsp     = list(label = "SNSP",            file = "snsp.rds")
  )
  
  datasets <- lapply(dataset_specs, function(spec) reactiveVal(NULL))
  last_updated <- lapply(dataset_specs, function(spec) reactiveVal(NULL))
  active_protocol <- reactiveVal(NULL)
  ingested_protocols <- reactiveVal(character(0))
  
  gtm <- datasets$gtm
  CS <- datasets$CS
  enroll <- datasets$enroll
  datadict <- datasets$datadict
  codelist <- datasets$codelist
  sitename <- datasets$sitename
  snsp <- datasets$snsp
  
  refresh_protocol_choices <- function(selected = NULL) {
    prots <- tryCatch(
      list_protocols_from_s3(),
      error = function(e) {
        message("Could not list protocols from S3: ", conditionMessage(e))
        character(0)
      }
    )
    
    ingested_protocols(prots)
    
    if (length(prots) > 0L) {
      choices <- c(
        "Select an ingested protocol..." = "",
        stats::setNames(prots, format_protocol_id(prots))
      )
      sel <- if (!is.null(selected) && selected %in% prots) selected else ""
    } else {
      choices <- c("No ingested protocols found" = "")
      sel <- ""
    }
    
    updateSelectInput(
      session,
      "storage_protocol",
      choices = choices,
      selected = sel
    )
    
    prots
  }
  
  # Populate dropdown with formatted protocol IDs on startup
  refresh_protocol_choices()
  
  # Admin Modal: Initialize & Onboard New Protocol directly into S3
  observeEvent(input$open_onboard_modal, {
    passcode_required <- nzchar(ADMIN_PASSCODE)
    
    showModal(
      modalDialog(
        title = tagList(icon("shield-alt"), " Onboard New Protocol to S3 (Admin)"),
        size = "m",
        easyClose = FALSE,
        tags$p(
          "Initialize a new protocol folder in S3 so its ",
          tags$code(".sas7bdat"),
          " datasets can be uploaded and managed in the dashboard."
        ),
        textInput(
          "new_protocol_id",
          "New Protocol ID",
          placeholder = "e.g., 24015 or 24-0015",
          width = "100%"
        ),
        uiOutput("new_protocol_preview"),
        textInput(
          "new_protocol_admin_name",
          "Initialized By (Optional)",
          placeholder = "e.g., Data Management / Admin Name",
          width = "100%"
        ),
        textAreaInput(
          "new_protocol_notes",
          "Protocol Notes (Optional)",
          placeholder = "Study short title or onboarding notes...",
          rows = 2,
          width = "100%"
        ),
        if (passcode_required) {
          passwordInput(
            "admin_passcode_input",
            "Admin Passcode",
            placeholder = "Enter GTM_ADMIN_PASSCODE...",
            width = "100%"
          )
        } else {
          tags$div(
            style = "font-size: 12px; color: #666; margin-top: 4px;",
            # icon("unlock"),
            # " Tip: Set the ",
            # tags$code("GTM_ADMIN_PASSCODE"),
            # " environment variable on the server to require a passcode for onboarding."
          )
        },
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            "confirm_onboard_protocol",
            "Initialize & Activate in S3",
            icon = icon("cloud-upload-alt"),
            class = "btn-primary",
            style = "background-color: #2B7DB8; border-color: #0F4C81;"
          )
        )
      )
    )
  })
  
  output$new_protocol_preview <- renderUI({
    raw_in <- trimws(or_default(input$new_protocol_id, ""))
    if (!nzchar(raw_in)) return(NULL)
    
    norm_res <- tryCatch(
      list(ok = TRUE, val = normalize_protocol_id(raw_in)),
      error = function(e) list(ok = FALSE, err = conditionMessage(e))
    )
    
    if (!norm_res$ok) {
      return(
        div(
          style = "color: #b91c1c; font-size: 13px; margin-bottom: 12px;",
          icon("exclamation-triangle"), " ", norm_res$err
        )
      )
    }
    
    raw_key <- norm_res$val
    fmt_label <- format_protocol_id(raw_key)
    already_exists <- raw_key %in% ingested_protocols()
    
    div(
      class = "admin-preview-box",
      HTML(paste0(
        "<b>Dropdown Display Label:</b> ", htmltools::htmlEscape(fmt_label), "<br>",
        "<b>S3 Target Path:</b> <code>s3://",
        htmltools::htmlEscape(s3_bucket), "/",
        htmltools::htmlEscape(s3_prefix), "/",
        htmltools::htmlEscape(raw_key), "/</code>",
        if (already_exists) {
          "<br><span style='color:#b91c1c; font-weight:600;'>This protocol already exists in S3. Select it from the dropdown instead.</span>"
        } else {
          ""
        }
      ))
    )
  })
  
  observeEvent(input$confirm_onboard_protocol, {
    if (nzchar(ADMIN_PASSCODE)) {
      entered_pw <- or_default(input$admin_passcode_input, "")
      if (!identical(entered_pw, ADMIN_PASSCODE)) {
        showNotification("Invalid admin passcode. Protocol onboarding denied.", type = "error")
        return()
      }
    }
    
    new_prot <- tryCatch(
      normalize_protocol_id(input$new_protocol_id),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error")
        NULL
      }
    )
    if (is.null(new_prot)) return()
    
    # Re-check live S3 protocols so we never overwrite an existing protocol folder
    current_s3_prots <- tryCatch(
      list_protocols_from_s3(),
      error = function(e) {
        showNotification(
          paste("Could not verify existing protocols in S3:", conditionMessage(e)),
          type = "error"
        )
        NULL
      }
    )
    if (is.null(current_s3_prots)) return()
    
    if (new_prot %in% current_s3_prots) {
      refresh_protocol_choices(selected = new_prot)
      showNotification(
        paste("Protocol", format_protocol_id(new_prot), "already exists in S3."),
        type = "warning"
      )
      return()
    }
    
    ok <- tryCatch({
      withProgress(
        message = paste("Initializing Protocol", format_protocol_id(new_prot), "in S3..."),
        value = 0.5,
        {
          initialize_protocol_in_s3(
            protocol = new_prot,
            created_by = or_default(input$new_protocol_admin_name, ""),
            notes = or_default(input$new_protocol_notes, "")
          )
          incProgress(0.5)
        }
      )
      TRUE
    }, error = function(e) {
      showNotification(
        paste("Failed to initialize protocol in S3:", conditionMessage(e)),
        type = "error",
        duration = NULL
      )
      FALSE
    })
    
    if (!ok) return()
    
    removeModal()
    
    # Clear current session datasets and activate the newly initialized protocol immediately
    for (name in names(dataset_specs)) {
      datasets[[name]](NULL)
      last_updated[[name]](NULL)
      shinyjs::reset(paste0(name, "_upload"))
    }
    
    refresh_protocol_choices(selected = new_prot)
    active_protocol(new_prot)
    
    showNotification(
      paste0(
        "Protocol ", format_protocol_id(new_prot),
        " initialized in S3 and activated. You may now upload its .sas7bdat files below."
      ),
      type = "message",
      duration = 8
    )
  })
  
  observeEvent(input$browse_protocols, {
    refresh_protocol_choices(selected = shiny::isolate(input$storage_protocol))
    
    status_df <- tryCatch(
      get_protocol_status(),
      error = function(e) {
        showNotification(
          paste("Failed to retrieve S3 protocol status:", conditionMessage(e)),
          type = "error"
        )
        tibble()
      }
    )
    
    showModal(
      modalDialog(
        title = "Protocols Available to Load",
        DT::DTOutput("protocol_status"),
        easyClose = TRUE,
        size = "l"
      )
    )
    
    output$protocol_status <- DT::renderDT({
      if (nrow(status_df) == 0L) {
        return(datatable(data.frame(Message = "No ingested protocols available."), rownames = FALSE))
      }
      status_df %>%
        dplyr::select(-`Raw ID`) %>%
        datatable(options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
    })
  })
  
  output$active_protocol <- renderText({
    if (is.null(active_protocol())) {
      "No protocol activated"
    } else {
      paste("Active protocol:", format_protocol_id(active_protocol()))
    }
  })
  
  observeEvent(input$load_protocol, {
    active_protocol(NULL)
    
    for (name in names(dataset_specs)) {
      datasets[[name]](NULL)
      last_updated[[name]](NULL)
    }
    
    lapply(names(dataset_specs), function(name) {
      shinyjs::reset(paste0(name, "_upload"))
    })
    
    protocol <- tryCatch(
      validate_protocol(input$storage_protocol),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error")
        NULL
      }
    )
    
    if (is.null(protocol)) return()
    
    failed <- character()
    
    withProgress(
      message = paste("Loading Protocol", format_protocol_id(protocol)),
      detail = "Starting...",
      value = 0,
      {
        total_files <- length(dataset_specs)
        current_file <- 0
        
        for (name in names(dataset_specs)) {
          spec <- dataset_specs[[name]]
          current_file <- current_file + 1
          
          incProgress(
            1 / total_files,
            detail = paste(
              "Loading",
              spec$label,
              sprintf("(%s of %s)", current_file, total_files)
            )
          )
          
          tryCatch({
            dat <- load_dataset_from_s3(protocol, spec$file)
            datasets[[name]](as.data.frame(dat))
          }, error = function(e) {
            failed <<- c(failed, spec$label)
            message("Could not load ", spec$file, ": ", conditionMessage(e))
          })
          
          if (!is.null(shiny::isolate(datasets[[name]]()))) {
            tryCatch({
              last_updated[[name]](get_last_updated(protocol, spec$file))
            }, error = function(e) {
              message("Could not get timestamp for ", spec$file, ": ", conditionMessage(e))
            })
          }
        }
      }
    )
    
    active_protocol(protocol)
    
    if (length(failed)) {
      showNotification(
        paste(
          "Not yet uploaded or could not load:",
          paste(failed, collapse = ", "),
          ". Upload the .sas7bdat files below if this is a newly onboarded protocol."
        ),
        type = "warning",
        duration = NULL
      )
    } else {
      showNotification(
        paste("Successfully loaded protocol", format_protocol_id(protocol)),
        type = "message"
      )
    }
  })
  
  lapply(names(dataset_specs), function(name) {
    spec <- dataset_specs[[name]]
    
    observeEvent(input[[paste0(name, "_upload")]], {
      protocol <- active_protocol()
      
      if (is.null(protocol)) {
        showNotification("Activate a protocol before uploading.", type = "error")
        return()
      }
      
      tryCatch({
        dat <- haven::read_sas(input[[paste0(name, "_upload")]]$datapath)
        dat <- haven::zap_labels(dat)
        dat <- haven::zap_formats(dat)
        
        if (name %in% c("gtm", "datadict")) {
          dat[] <- lapply(dat, unclass)
        }
        
        dat <- as.data.frame(dat)
        
        if ("PROT" %in% names(dat)) {
          values <- trimws(as.character(dat$PROT))
          allowed_prot <- unique(c(protocol, format_protocol_id(protocol)))
          if (any(is.na(values) | !(values %in% allowed_prot))) {
            stop(
              paste0(
                "The file contains missing or different PROT values (expected ",
                format_protocol_id(protocol), " or ", protocol, ")."
              )
            )
          }
          dat$PROT <- protocol
        }
        
        save_dataset_to_s3(dat, protocol, spec$file)
        datasets[[name]](dat)
        last_updated[[name]](NULL)
        
        tryCatch({
          last_updated[[name]](get_last_updated(protocol, spec$file))
        }, error = function(e) {
          message("Upload succeeded, but timestamp lookup failed: ", conditionMessage(e))
          showNotification(
            paste(spec$label, "uploaded, but its timestamp could not be retrieved."),
            type = "warning"
          )
        })
        
        showNotification(
          paste("Updated", spec$label, "for protocol", format_protocol_id(protocol)),
          type = "message"
        )
      }, error = function(e) {
        message("Upload failed for ", spec$label, ": ", conditionMessage(e))
        showNotification(
          paste("Upload failed for", spec$label, ":", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
      })
    })
    
    output[[paste0(name, "_info")]] <- renderUI({
      updated <- last_updated[[name]]()
      req(updated)
      
      div(
        style = paste(
          "padding:10px; background:#f8f9fa;",
          "border:1px solid #ddd; border-radius:5px; margin-bottom:12px;"
        ),
        strong(spec$label),
        tags$br(),
        paste("Last Updated:", format(updated, "%Y-%m-%d", tz = "UTC"), "UTC")
      )
    })
  })
  
  specimen_data <- reactive({
    req(
      gtm(),
      enroll(),
      CS(),
      snsp(),
      sitename(),
      codelist(),
      datadict()
    )
    
    x <- gtm() %>% mutate(PROT = as.character(PROT))
    enroll_17 <- enroll() %>% mutate(PROT = as.character(PROT))
    cs2 <- CS() %>%
      mutate(PROT = as.character(PROT)) %>%
      normalize_secondary_use()
    
    x <- x %>%
      left_join(
        enroll_17 %>% dplyr::select(PROT, PATID, TRTTRUE, PROTSEG),
        by = c("PROT", "PATID")
      ) %>%
      left_join(
        cs2 %>% dplyr::select(PROT, PATID, CS2SDFUS, PROTSEG),
        by = c("PROT", "PATID", "PROTSEG")
      )
    
    x <- x %>% mutate(T_COL = as.character(T_COL))
    
    if (!is.null(sitename())) {
      x <- x %>%
        left_join(sitename(), by = c("SITE" = "SITECODE")) %>%
        mutate(SITE = paste(SITE, "-", SITENAME))
      
      x <- x %>%
        left_join(sitename(), by = c("ORIGSITE" = "SITECODE")) %>%
        mutate(ORIGSITE = paste(ORIGSITE, "-", SITENAME.y))
    }
    
    x <- x %>% left_join(snsp(), by = c("SP"))
    
    x <- x %>%
      distinct(PROT, SITE, PATID, VISNO, SN, .keep_all = TRUE) %>%
      dplyr::rename(`Protocol Segment` = PROTSEG)
    
    x
  })
  
  df_spec <- reactive({
    req(specimen_data(), datadict(), gtm(), codelist())
    x <- specimen_data()
    
    if (!is.data.frame(x)) {
      stop(paste("specimen_data() returned class:", paste(class(x), collapse = ", ")))
    }
    
    required_cols <- c(
      "PROT",
      "SITE",
      "PATID",
      "TRTTRUE",
      "Protocol Segment",
      "CS2SDFUS",
      "VISNO",
      "ST",
      "SN",
      "ORIGVOL",
      "STATUS",
      "COMMENT"
    )
    
    missing_cols <- setdiff(required_cols, names(x))
    if (length(missing_cols) > 0) {
      stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
    }
    
    dd <- datadict() %>% dplyr::select(FIELD_NAME, CODELIST)
    
    code_list_name <- dd %>%
      dplyr::filter(FIELD_NAME %in% c("CS2SDFUS", "CS1FTRUS")) %>%
      pull(CODELIST)
    
    codelist1 <- codelist() %>%
      dplyr::filter(LISTNAME %in% unique(stats::na.omit(code_list_name))) %>%
      dplyr::rename(Code = VALUE, Reason = LABEL) %>%
      dplyr::distinct(Code, .keep_all = TRUE)
    
    x <- x %>%
      left_join(codelist1, by = c("CS2SDFUS" = "Code")) %>%
      mutate(
        ST = case_when(
          ST == "PLM" ~ "Plasma",
          ST == "URN" ~ "Urine",
          ST == "SER" ~ "Serum",
          ST == "BAL" ~ "Bronchoalveolar Lavage",
          ST == "BLD" ~ "Whole Blood",
          ST == "PBM" ~ "Peripheral Blood Mononuclear",
          ST == "NSB" ~ "Nasal Swab",
          ST == "SAL" ~ "Saliva",
          TRUE ~ ST
        ),
        STATUS = case_when(
          STATUS == "A" ~ "Available",
          STATUS == "N" ~ "Not Available",
          STATUS == "S" ~ "Sent",
          STATUS == "P" ~ "Not Activated",
          STATUS == "W" ~ "In Prep",
          TRUE ~ STATUS
        )
      ) %>%
      dplyr::rename(
        `Protocol Segment` = `Protocol Segment`,
        Site = SITE,
        `Participant ID` = PATID,
        `Treatment Group` = TRTTRUE,
        Consent_Secondary_Use = Reason,
        Visit = VISNO,
        `Specimen Type` = ST,
        `Specimen Purpose` = SPNAME,
        `Aliquot ID` = SN,
        `Original Volume` = ORIGVOL,
        `Original Site` = ORIGSITE
      ) %>%
      mutate(
        `Original Volume` = suppressWarnings(as.numeric(`Original Volume`)),
        `Treatment Group` = if_else(
          grepl("^[A-Za-z0-9+/=]+$", `Treatment Group`) & nchar(`Treatment Group`) > 50,
          "Study not yet unblinded",
          `Treatment Group`
        )
      )
    
    x
  })
  
  output$spec_filter2 <- renderUI({
    req(df_spec1())
    
    visit_order <- VISIT_ORDER
    unique_vis <- unique(as.character(stats::na.omit(df_spec1()$Visit)))
    ordered_vis_choices <- c(
      visit_order[visit_order %in% unique_vis],
      sort(setdiff(unique_vis, visit_order))
    )
    
    pat_choices <- sort(unique(stats::na.omit(as.character(df_spec1()$`Participant ID`))))
    prev_pat <- shiny::isolate(input$patid_search)
    valid_prev_pat <- if (!is.null(prev_pat)) prev_pat[prev_pat %in% pat_choices] else character(0)
    
    session$onFlushed(function() {
      updateSelectizeInput(
        session,
        "patid_search",
        choices = pat_choices,
        selected = valid_prev_pat,
        server = TRUE
      )
    }, once = TRUE)
    
    site_choices <- unique(df_spec1()$Site)
    default_site <- if ("17MCK - Fisher BioServices" %in% site_choices) {
      "17MCK - Fisher BioServices"
    } else {
      "All"
    }
    
    fluidRow(
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "site",
          "Site",
          choices = c("All", site_choices),
          selected = default_site,
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "origsite",
          "Original Site",
          choices = c("All", unique(df_spec1()$`Original Site`)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "cohort",
          "Cohort/Protocol Segment",
          choices = c("All", unique(df_spec1()$`Protocol Segment`)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "speciment",
          "Specimen Type",
          choices = c("All", unique(df_spec1()$`Specimen Type`)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "specimenp",
          "Specimen Purpose",
          choices = c("All", unique(df_spec1()$`Specimen Purpose`)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "status",
          "Status",
          choices = c("All", unique(df_spec1()$STATUS)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectizeInput(
          "visits",
          "Visits",
          choices = c("All", ordered_vis_choices),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectizeInput(
          "treatment",
          "Treatment Group",
          choices = c("All", unique(df_spec1()$`Treatment Group`)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "consent",
          "Secondary Use Consent",
          choices = c("All", unique(df_spec1()$Consent_Secondary_Use)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectInput(
          "volume",
          "Original Volume",
          choices = c("All", unique(df_spec1()$`Original Volume`)),
          selected = "All",
          multiple = TRUE,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        selectizeInput(
          "patid_search",
          "Participant ID Search",
          choices = NULL,
          multiple = TRUE,
          width = "100%",
          options = list(placeholder = "All participants (type ID)...")
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        numericInput(
          "min_avail_visits",
          "Min. Available Visits / Participant",
          value = 1,
          min = 1,
          step = 1,
          width = "100%"
        )
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        checkboxInput("no_comment", "No Comment Specimens")
      ),
      div(
        class = "col-xs-12 col-sm-6 col-md-12",
        actionButton("main_reset", "Reset Filters")
      )
    )
  })
  
  filters <- c(
    "prot", "visits", "treatment", "status", "origsite",
    "consent", "speciment", "specimenp", "volume", "cohort", "site"
  )
  
  prev_vals <- reactiveValues()
  for (id in filters) prev_vals[[id]] <- "All"
  
  lapply(filters, function(id) {
    observeEvent(input[[id]], {
      curr <- input[[id]]
      prev <- prev_vals[[id]]
      
      if (is.null(curr)) {
        updateSelectizeInput(session, id, selected = "All")
        prev_vals[[id]] <- "All"
        return()
      }
      
      if ("All" %in% curr && length(curr) > 1) {
        if (!"All" %in% prev) {
          updateSelectizeInput(session, id, selected = "All")
          prev_vals[[id]] <- "All"
        } else {
          new_sel <- setdiff(curr, "All")
          updateSelectizeInput(session, id, selected = new_sel)
          prev_vals[[id]] <- new_sel
        }
      } else {
        prev_vals[[id]] <- curr
      }
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
  })
  
  observeEvent(input$main_reset, {
    updateSelectInput(session, "origsite", selected = "All")
    updateSelectInput(session, "status", selected = "All")
    updateSelectInput(session, "consent", selected = "All")
    updateSelectInput(session, "treatment", selected = "All")
    updateSelectInput(session, "visits", selected = "All")
    updateSelectInput(session, "speciment", selected = "All")
    updateSelectInput(session, "cohort", selected = "All")
    updateSelectInput(session, "prot", selected = "All")
    updateSelectInput(session, "specimenp", selected = "All")
    updateSelectInput(session, "volume", selected = "All")
    updateCheckboxInput(session, "no_comment", value = FALSE)
    updateNumericInput(session, "min_avail_visits", value = 1)
    if (!is.null(df_spec1())) {
      pat_choices <- sort(unique(stats::na.omit(as.character(df_spec1()$`Participant ID`))))
      updateSelectizeInput(
        session,
        "patid_search",
        choices = pat_choices,
        selected = character(0),
        server = TRUE
      )
    }
  })
  
  df_spec1 <- reactive({
    x <- df_spec()
    if (isTruthy(input$prot) && !"All" %in% input$prot) {
      x <- x %>% dplyr::filter(PROT %in% input$prot)
    }
    x
  })
  
  feasibility_data <- reactive({
    x <- df_spec1() %>%
      dplyr::rename(`Consent Secondary Use` = Consent_Secondary_Use)
    
    if (!is.null(input$site) && length(input$site) > 0 && !("All" %in% input$site)) {
      x <- x %>% dplyr::filter(Site %in% input$site)
    }
    if (!is.null(input$origsite) && length(input$origsite) > 0 && !("All" %in% input$origsite)) {
      x <- x %>% dplyr::filter(`Original Site` %in% input$origsite)
    }
    if (!is.null(input$cohort) && length(input$cohort) > 0 && !("All" %in% input$cohort)) {
      x <- x %>% dplyr::filter(`Protocol Segment` %in% input$cohort)
    }
    if (!is.null(input$speciment) && length(input$speciment) > 0 && !"All" %in% input$speciment) {
      x <- x %>% dplyr::filter(`Specimen Type` %in% input$speciment)
    }
    if (!is.null(input$specimenp) && length(input$specimenp) > 0 && !"All" %in% input$specimenp) {
      x <- x %>% dplyr::filter(`Specimen Purpose` %in% input$specimenp)
    }
    if (!is.null(input$visits) && length(input$visits) > 0 && !"All" %in% input$visits) {
      x <- x %>% dplyr::filter(Visit %in% input$visits)
    }
    if (!is.null(input$treatment) && length(input$treatment) > 0 && !"All" %in% input$treatment) {
      x <- x %>% dplyr::filter(`Treatment Group` %in% input$treatment)
    }
    if (!is.null(input$consent) && length(input$consent) > 0 && !("All" %in% input$consent)) {
      x <- x %>% dplyr::filter(`Consent Secondary Use` %in% input$consent)
    }
    if (!is.null(input$status) && length(input$status) > 0 && !"All" %in% input$status) {
      x <- x %>% dplyr::filter(STATUS %in% input$status)
    }
    if (!is.null(input$volume) && length(input$volume) > 0 && !"All" %in% input$volume) {
      x <- x %>% dplyr::filter(`Original Volume` %in% input$volume)
    }
    if (isTruthy(input$no_comment)) {
      x <- x %>% dplyr::filter(is.na(COMMENT) | trimws(COMMENT) == "")
    }
    if (!is.null(input$patid_search) && length(input$patid_search) > 0) {
      x <- x %>% dplyr::filter(as.character(`Participant ID`) %in% input$patid_search)
    }
    if (isTruthy(input$min_avail_visits) && as.numeric(input$min_avail_visits) > 1) {
      min_v <- as.numeric(input$min_avail_visits)
      eligible_ids <- x %>%
        dplyr::filter(STATUS == "Available") %>%
        dplyr::group_by(`Participant ID`) %>%
        dplyr::summarise(n_avail_vis = dplyr::n_distinct(Visit), .groups = "drop") %>%
        dplyr::filter(n_avail_vis >= min_v) %>%
        dplyr::pull(`Participant ID`)
      x <- x %>% dplyr::filter(`Participant ID` %in% eligible_ids)
    }
    
    x
  })
  
  feasibility_summary <- reactive({
    df <- feasibility_data()
    list(
      participants = dplyr::n_distinct(df$`Participant ID`),
      aliquots = nrow(df),
      total_volume = sum(df$`Original Volume`, na.rm = TRUE)
    )
  })
  
  output$participants_boxinv <- renderValueBox({
    req(feasibility_summary())
    valueBox(
      value = format(feasibility_summary()$participants, big.mark = ","),
      subtitle = "Participants Meeting Search Criteria",
      icon = icon("users"),
      color = "blue"
    )
  })
  
  output$aliquots_box <- renderValueBox({
    req(feasibility_summary())
    valueBox(
      value = format(feasibility_summary()$aliquots, big.mark = ","),
      subtitle = "Available Aliquots",
      icon = icon("vials"),
      color = "green"
    )
  })
  
  output$cohort_table <- renderDT({
    req(feasibility_data())
    feasibility_data() %>%
      dplyr::group_by(`Protocol Segment`) %>%
      dplyr::summarise(
        Participants = dplyr::n_distinct(`Participant ID`),
        Aliquots = dplyr::n(),
        .groups = "drop"
      ) %>%
      arrange(`Protocol Segment`)
  }, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  
  output$download_cohort <- downloadHandler(
    filename = function() {
      paste0("Cohort_Table_", Sys.Date(), ".csv")
    },
    content = function(file) {
      feasibility_data() %>%
        dplyr::select(`Protocol Segment`, `Participant ID`, `Aliquot ID`) %>%
        write.csv(file, row.names = FALSE)
    }
  )
  
  output$participants_table <- renderDT({
    feasibility_data() %>%
      distinct(`Participant ID`, COHORT, `Treatment Group`) %>%
      arrange(COHORT, `Participant ID`) %>%
      dplyr::select(
        `Participant ID` = `Participant ID`,
        Cohort = COHORT,
        `Treatment Group` = `Treatment Group`
      )
  }, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  
  output$specimens_table <- renderDT({
    req(feasibility_data())
    
    feasibility_data() %>%
      dplyr::mutate(Prot = format_protocol_id(PROT)) %>%
      dplyr::select(
        Prot, Site, `Participant ID`, Visit, `Protocol Segment`,
        `Specimen Type`,
        `Aliquot ID`,
        `Specimen Purpose`,
        Status = STATUS,
        `Treatment Group` = `Treatment Group`,
        `Original Volume` = `Original Volume`,
        `Residual Volume` = RESVOL,
        Comment = COMMENT,
        `Consent Secondary Use`
      ) %>%
      arrange(`Specimen Type`, `Aliquot ID`)
  }, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  
  output$download_participants <- downloadHandler(
    filename = function() {
      paste0("Eligible_Participants_", Sys.Date(), ".csv")
    },
    content = function(file) {
      feasibility_data() %>%
        distinct(`Participant ID`, `Protocol Segment`) %>%
        write.csv(file, row.names = FALSE)
    }
  )
  
  output$download_specimens <- downloadHandler(
    filename = function() {
      paste0("Available_Specimens_", Sys.Date(), ".csv")
    },
    content = function(file) {
      feasibility_data() %>%
        dplyr::mutate(Prot = format_protocol_id(PROT)) %>%
        dplyr::select(
          Prot, Site, `Participant ID`, Visit, `Protocol Segment`,
          `Specimen Type`,
          `Aliquot ID`,
          `Specimen Purpose`,
          Status = STATUS,
          `Treatment Group` = `Treatment Group`,
          `Original Volume` = `Original Volume`,
          `Residual Volume` = RESVOL,
          Comment = COMMENT,
          `Consent Secondary Use`
        ) %>%
        write.csv(file, row.names = FALSE)
    }
  )
  
  observeEvent(event_data("plotly_click", source = "heatmap"), {
    click_datainv <- event_data("plotly_click", source = "heatmap")
    print(click_datainv)
  })
  
  # Axis selection state and reactive counter for clean UI resets
  selectedVars <- reactiveValues(
    x = "Visit",
    y = "Participant ID"
  )
  axis_ui_version <- reactiveVal(0L)
  
  all_axis_vars <- c(
    "Visit" = "Visit",
    "Specimen Type" = "Specimen Type",
    "Participant ID" = "Participant ID",
    "Specimen Purpose" = "Specimen Purpose",
    "Consent Secondary Use" = "Consent for secondary use",
    "Protocol Segment" = "Protocol Segment"
  )
  
  render_axis_controls <- function(x_val, y_val) {
    selectedVars$x <- x_val
    selectedVars$y <- y_val
    axis_ui_version(shiny::isolate(axis_ui_version()) + 1L)
  }
  
  output$inputs1 <- renderUI({
    axis_ui_version()
    curr_x <- shiny::isolate(selectedVars$x)
    curr_y <- shiny::isolate(selectedVars$y)
    in_use <- c(curr_x, curr_y)
    avail_ids <- setdiff(names(all_axis_vars), in_use)
    
    column(
      12,
      h3("Drag these variables to X or Y axis:", style = "margin-top: 0px;"),
      tags$div(
        id = "draggableVars",
        style = "display:flex; gap:10px; flex-wrap:wrap; align-items:center;",
        lapply(avail_ids, function(vid) {
          tags$p(all_axis_vars[[vid]], class = "draggable", id = vid)
        }),
        actionButton("reset_default_axes", "Reset Default Axes", icon = icon("undo")),
        actionButton("clear_axes", "Clear Axes", icon = icon("eraser"))
      )
    )
  })
  
  output$inputs3 <- renderUI({
    axis_ui_version()
    curr_y <- shiny::isolate(selectedVars$y)
    
    inner_el <- if (is.null(curr_y)) {
      div(
        "Drop here for Y axis",
        style = "writing-mode:vertical-lr; transform:rotate(180deg); text-orientation:mixed; font-weight:bold;"
      )
    } else {
      div(
        curr_y,
        style = paste(
          "background-color:#66C2A5; width:40px; height:180px; border-radius:5px;",
          "padding:5px; margin:5px auto; border:1px solid #ccc;",
          "box-shadow:2px 2px 5px rgba(0,0,0,0.3); writing-mode:vertical-lr;",
          "transform:rotate(180deg); text-orientation:mixed; display:flex;",
          "align-items:center; justify-content:center; font-weight:bold;"
        )
      )
    }
    
    column(
      12,
      div(
        id = "yaxis_drop",
        class = "drop-target",
        `data-current-var` = if (is.null(curr_y)) "" else curr_y,
        inner_el,
        style = "height:450px; margin-top:300px;"
      ),
      br()
    )
  })
  
  output$inputs4 <- renderUI({
    axis_ui_version()
    curr_x <- shiny::isolate(selectedVars$x)
    
    inner_el <- if (is.null(curr_x)) {
      h4("Drop here for X axis")
    } else {
      HTML(paste0(
        '<p style="background-color: #66C2A5; height: 36px; min-width: 175px; border-radius: 5px; padding: 6px 12px; margin: 5px; border: 1px solid #ccc; box-shadow: 2px 2px 5px rgba(0, 0, 0, 0.3); font-weight: bold;">',
        curr_x,
        "</p>"
      ))
    }
    
    column(
      12,
      div(
        id = "xaxis_drop",
        class = "drop-target",
        `data-current-var` = if (is.null(curr_x)) "" else curr_x,
        inner_el
      ),
      HTML("<br>")
    )
  })
  
  observeEvent(input$reset_default_axes, {
    render_axis_controls("Visit", "Participant ID")
    if (!is.null(input$plot_page)) {
      updateSliderInput(session, "plot_page", value = 1)
    }
  })
  
  observeEvent(input$clear_axes, {
    render_axis_controls(NULL, NULL)
  })
  
  observeEvent(input$xaxis_drop, {
    selectedVars$x <- input$xaxis_drop
    if (!is.null(input$plot_page)) {
      updateSliderInput(session, "plot_page", value = 1)
    }
  })
  
  observeEvent(input$yaxis_drop, {
    selectedVars$y <- input$yaxis_drop
    if (!is.null(input$plot_page)) {
      updateSliderInput(session, "plot_page", value = 1)
    }
  })
  
  heat_dat <- reactive({
    req(selectedVars$x, selectedVars$y)
    df <- feasibility_data()
    req(
      selectedVars$x %in% names(df),
      selectedVars$y %in% names(df)
    )
    
    x_var <- selectedVars$x
    y_var <- selectedVars$y
    grp_vars <- unique(c(x_var, y_var))
    
    df_avail <- df %>%
      dplyr::filter(STATUS == "Available") %>%
      dplyr::mutate(
        across(
          all_of(grp_vars),
          ~ ifelse(is.na(.x) | !nzchar(trimws(as.character(.x))), "(Missing)", as.character(.x))
        )
      )
    
    counts_df <- df_avail %>%
      dplyr::count(across(all_of(grp_vars)), name = "Count")
    
    if ("COMMENT" %in% names(df_avail)) {
      cmt_rows <- df_avail %>%
        dplyr::mutate(.cmt = trimws(as.character(COMMENT))) %>%
        dplyr::filter(!is.na(.cmt) & nzchar(.cmt))
      if (nrow(cmt_rows) > 0L) {
        cmts_df <- cmt_rows %>%
          dplyr::distinct(across(all_of(c(grp_vars, ".cmt")))) %>%
          dplyr::group_by(across(all_of(grp_vars))) %>%
          dplyr::summarise(Comments = paste(.cmt, collapse = "; "), .groups = "drop")
        x <- counts_df %>%
          dplyr::left_join(cmts_df, by = grp_vars) %>%
          dplyr::mutate(Comments = dplyr::coalesce(Comments, ""))
      } else {
        x <- counts_df %>% dplyr::mutate(Comments = "")
      }
    } else {
      x <- counts_df %>% dplyr::mutate(Comments = "")
    }
    
    if (nrow(x) > 0) {
      x$hover_text <- paste0(
        x_var, ": ", x[[x_var]],
        "<br>", y_var, ": ", x[[y_var]],
        "<br>Count: ", x$Count,
        ifelse(nzchar(x$Comments), paste0("<br>Comments: ", x$Comments), "")
      )
    } else {
      x$hover_text <- character(0)
    }
    
    x
  })
  
  ordered_x_levels <- reactive({
    dat <- heat_dat()
    req(nrow(dat) > 0)
    x_var <- selectedVars$x
    raw_x <- unique(as.character(dat[[x_var]]))
    if (identical(x_var, "Visit")) {
      c(VISIT_ORDER[VISIT_ORDER %in% raw_x], sort(setdiff(raw_x, VISIT_ORDER)))
    } else {
      sort(raw_x)
    }
  })
  
  ordered_y_levels <- reactive({
    dat <- heat_dat()
    req(nrow(dat) > 0)
    y_var <- selectedVars$y
    x_var <- selectedVars$x
    sort_mode <- or_default(input$y_sort_order, "most_complete")
    
    summary_y <- dat %>%
      dplyr::group_by(.data[[y_var]]) %>%
      dplyr::summarise(
        n_cols = dplyr::n_distinct(.data[[x_var]]),
        total_aliquots = sum(Count, na.rm = TRUE),
        .groups = "drop"
      )
    
    if (identical(sort_mode, "most_complete")) {
      summary_y <- summary_y %>%
        dplyr::arrange(dplyr::desc(n_cols), dplyr::desc(total_aliquots), .data[[y_var]])
    } else if (identical(sort_mode, "most_aliquots")) {
      summary_y <- summary_y %>%
        dplyr::arrange(dplyr::desc(total_aliquots), dplyr::desc(n_cols), .data[[y_var]])
    } else if (identical(sort_mode, "least_complete")) {
      summary_y <- summary_y %>%
        dplyr::arrange(n_cols, total_aliquots, .data[[y_var]])
    } else if (identical(y_var, "Visit")) {
      raw_y <- summary_y[[y_var]]
      return(c(VISIT_ORDER[VISIT_ORDER %in% raw_y], sort(setdiff(raw_y, VISIT_ORDER))))
    } else {
      summary_y <- summary_y %>%
        dplyr::arrange(.data[[y_var]])
    }
    
    summary_y[[y_var]]
  })
  
  observeEvent(input$prev_plot_page, {
    curr <- as.integer(or_default(input$plot_page, 1L))
    if (curr > 1L) {
      updateSliderInput(session, "plot_page", value = curr - 1L)
    }
  })
  
  observeEvent(input$next_plot_page, {
    req(!is.null(selectedVars$x), !is.null(selectedVars$y))
    dat <- heat_dat()
    req(nrow(dat) > 0)
    n_y <- length(unique(dat[[selectedVars$y]]))
    page_size <- as.integer(or_default(input$plot_page_size, 100L))
    max_p <- max(1L, as.integer(ceiling(n_y / page_size)))
    curr <- as.integer(or_default(input$plot_page, 1L))
    if (curr < max_p) {
      updateSliderInput(session, "plot_page", value = curr + 1L)
    }
  })
  
  output$plot_controls <- renderUI({
    if (is.null(selectedVars$x) || is.null(selectedVars$y)) return(NULL)
    df <- feasibility_data()
    if (!(selectedVars$x %in% names(df)) || !(selectedVars$y %in% names(df))) return(NULL)
    
    dat <- heat_dat()
    if (nrow(dat) == 0) return(NULL)
    
    n_y <- length(unique(dat[[selectedVars$y]]))
    if (n_y <= 25L) return(NULL)
    
    is_large <- n_y > LARGE_THRESHOLD
    curr_mode <- if (is_large) (or_default(input$large_view_mode, DEFAULT_LARGE_VIEW)) else "paginated"
    page_size <- as.integer(or_default(input$plot_page_size, 100L))
    total_pages <- max(1L, as.integer(ceiling(n_y / page_size)))
    clamped_page <- min(as.integer(or_default(shiny::isolate(input$plot_page), 1L)), total_pages)
    
    wellPanel(
      style = "padding: 10px 15px; margin-bottom: 10px; background: #f8fbff; border-left: 4px solid #2B7DB8;",
      fluidRow(
        if (is_large) {
          column(
            4,
            radioButtons(
              "large_view_mode",
              label = paste0("Large Dataset (", format(n_y, big.mark = ","), " ", selectedVars$y, "s)"),
              choices = c(
                "Paginated Rows" = "paginated",
                "Summary View" = "summary",
                "Dense Overview (All Rows)" = "dense"
              ),
              selected = curr_mode,
              inline = TRUE
            )
          )
        },
        if (!identical(curr_mode, "summary")) {
          column(
            3,
            selectInput(
              "y_sort_order",
              "Sort Y-Axis By",
              choices = c(
                "Most Complete (X Coverage)" = "most_complete",
                "Most Aliquots" = "most_aliquots",
                "Least Complete (X Coverage)" = "least_complete",
                "Alphabetical / ID" = "alpha"
              ),
              selected = or_default(shiny::isolate(input$y_sort_order), "most_complete")
            )
          )
        },
        if (identical(curr_mode, "paginated")) {
          tagList(
            column(
              2,
              selectInput(
                "plot_page_size",
                "Rows / Page",
                choices = c("50" = 50, "100" = 100, "200" = 200, "250" = 250),
                selected = page_size
              )
            ),
            if (total_pages > 1L) {
              column(
                if (is_large) 3 else 5,
                div(
                  style = "display: flex; align-items: center; gap: 8px;",
                  actionButton(
                    "prev_plot_page",
                    label = NULL,
                    icon = icon("chevron-left"),
                    style = "margin-top: 15px;"
                  ),
                  div(
                    style = "flex: 1;",
                    sliderInput(
                      "plot_page",
                      label = paste0("Page (of ", total_pages, ")"),
                      min = 1L,
                      max = total_pages,
                      value = clamped_page,
                      step = 1L,
                      ticks = FALSE
                    )
                  ),
                  actionButton(
                    "next_plot_page",
                    label = NULL,
                    icon = icon("chevron-right"),
                    style = "margin-top: 15px;"
                  )
                )
              )
            }
          )
        }
      )
    )
  })
  
  computed_plot_height <- reactive({
    if (is.null(selectedVars$x) || is.null(selectedVars$y)) return(450L)
    df <- feasibility_data()
    if (!(selectedVars$x %in% names(df)) || !(selectedVars$y %in% names(df))) return(450L)
    
    dat <- heat_dat()
    if (nrow(dat) == 0) return(450L)
    
    y_levels <- ordered_y_levels()
    n_y <- length(y_levels)
    view_mode <- if (n_y > LARGE_THRESHOLD) (or_default(input$large_view_mode, DEFAULT_LARGE_VIEW)) else "paginated"
    
    if (identical(view_mode, "summary")) return(500L)
    if (identical(view_mode, "dense")) return(700L)
    
    page_size <- if (n_y <= 25L) n_y else as.integer(or_default(input$plot_page_size, 100L))
    total_pages <- max(1L, as.integer(ceiling(n_y / page_size)))
    page <- min(max(1L, as.integer(or_default(input$plot_page, 1L))), total_pages)
    idx_start <- (page - 1L) * page_size + 1L
    idx_end <- min(page * page_size, n_y)
    n_page_rows <- max(1L, idx_end - idx_start + 1L)
    
    as.integer(max(450L, n_page_rows * 18L + 100L))
  })
  
  plot_height_px <- reactiveVal(600L)
  observe({
    h <- computed_plot_height()
    if (!identical(h, plot_height_px())) {
      plot_height_px(h)
    }
  })
  
  output$plot_inv_container <- renderUI({
    plotlyOutput("plot_inv", height = paste0(plot_height_px(), "px"))
  })
  
  output$plot_inv <- renderPlotly({
    if (is.null(selectedVars$x) || is.null(selectedVars$y)) {
      return(
        plot_ly() %>%
          layout(
            annotations = list(
              text = "Drag variables to X and Y axes above",
              x = 0.5, y = 0.5, xref = "paper", yref = "paper",
              showarrow = FALSE, font = list(size = 16, color = "#666")
            ),
            xaxis = list(visible = FALSE),
            yaxis = list(visible = FALSE)
          )
      )
    }
    
    x_var <- selectedVars$x
    y_var <- selectedVars$y
    df <- feasibility_data()
    if (!(x_var %in% names(df)) || !(y_var %in% names(df))) {
      return(plot_ly())
    }
    
    dat <- heat_dat()
    if (nrow(dat) == 0) {
      return(
        plot_ly() %>%
          layout(
            annotations = list(
              text = "Status: Not Available",
              x = 0.5, y = 0.5, xref = "paper", yref = "paper",
              showarrow = FALSE, font = list(size = 20)
            ),
            xaxis = list(title = " ", visible = FALSE),
            yaxis = list(title = " ", visible = FALSE)
          )
      )
    }
    
    x_cats <- ordered_x_levels()
    y_levels <- ordered_y_levels()
    n_y <- length(y_levels)
    z_min <- min(dat$Count, na.rm = TRUE)
    z_max <- max(dat$Count, na.rm = TRUE)
    
    view_mode <- if (n_y > LARGE_THRESHOLD) (or_default(input$large_view_mode, DEFAULT_LARGE_VIEW)) else "paginated"
    
    # MODE 1: Aggregated Summary View
    if (identical(view_mode, "summary")) {
      sum_dat <- dat %>%
        dplyr::group_by(.data[[x_var]]) %>%
        dplyr::summarise(
          Unique_Y = dplyr::n_distinct(.data[[y_var]]),
          Total_Aliquots = sum(Count, na.rm = TRUE),
          .groups = "drop"
        )
      
      p <- plot_ly(
        data = sum_dat,
        x = ~get(x_var),
        y = ~Unique_Y,
        type = "bar",
        source = "heatmap",
        text = ~Unique_Y,
        textposition = "outside",
        marker = list(color = "#2B7DB8"),
        customdata = ~Total_Aliquots,
        hovertemplate = paste0(
          x_var, ": %{x}<br>Unique ", y_var, "s: %{y}<br>Total Available Aliquots: %{customdata}<extra></extra>"
        ),
        height = 500
      ) %>%
        layout(
          margin = list(t = 50),
          xaxis = list(
            title = x_var,
            type = "category",
            categoryorder = "array",
            categoryarray = x_cats
          ),
          yaxis = list(
            title = paste("Unique", y_var, "Count"),
            rangemode = "tozero"
          )
        ) %>%
        plotly::event_register("plotly_click")
      
      return(p)
    }
    
    # MODE 2: Dense Overview (single-hue light-to-dark blue)
    if (identical(view_mode, "dense")) {
      p <- plot_ly(
        data = dat,
        x = ~get(x_var),
        y = ~get(y_var),
        z = ~Count,
        zmin = z_min,
        zmax = z_max,
        colorscale = HEATMAP_COLORSCALE,
        reversescale = FALSE,
        text = ~hover_text,
        hoverinfo = "text",
        type = "heatmap",
        source = "heatmap",
        height = 700,
        hoverongaps = FALSE,
        xgap = 0,
        ygap = 0
      ) %>%
        layout(
          xaxis = list(
            title = x_var,
            side = "top",
            type = "category",
            categoryorder = "array",
            categoryarray = x_cats
          ),
          yaxis = list(
            title = paste0(y_var, " (", format(n_y, big.mark = ","), " total — drag vertically to zoom)"),
            type = "category",
            categoryorder = "array",
            categoryarray = rev(y_levels),
            showticklabels = FALSE
          )
        ) %>%
        colorbar(title = "Samples", lenmode = "pixels", len = 250, y = 1, yanchor = "top") %>%
        plotly::event_register("plotly_click")
      
      return(p)
    }
    
    # MODE 3: Paginated Individual Heatmap (single-hue light-to-dark blue)
    page_size <- if (n_y <= 25L) n_y else as.integer(or_default(input$plot_page_size, 100L))
    total_pages <- max(1L, as.integer(ceiling(n_y / page_size)))
    page <- min(max(1L, as.integer(or_default(input$plot_page, 1L))), total_pages)
    idx_start <- (page - 1L) * page_size + 1L
    idx_end <- min(page * page_size, n_y)
    page_y <- y_levels[idx_start:idx_end]
    
    page_dat <- dat %>% dplyr::filter(.data[[y_var]] %in% page_y)
    dynamic_height <- max(450L, length(page_y) * 18L + 100L)
    y_axis_title <- if (total_pages > 1L) {
      sprintf("%s (%d-%d of %s)", y_var, idx_start, idx_end, format(n_y, big.mark = ","))
    } else {
      y_var
    }
    
    plot_ly(
      data = page_dat,
      x = ~get(x_var),
      y = ~get(y_var),
      z = ~Count,
      zmin = z_min,
      zmax = z_max,
      colorscale = HEATMAP_COLORSCALE,
      reversescale = FALSE,
      text = ~hover_text,
      hoverinfo = "text",
      type = "heatmap",
      source = "heatmap",
      height = dynamic_height,
      hoverongaps = FALSE,
      xgap = 1,
      ygap = 1
    ) %>%
      layout(
        xaxis = list(
          title = x_var,
          side = "top",
          type = "category",
          categoryorder = "array",
          categoryarray = x_cats
        ),
        yaxis = list(
          title = y_axis_title,
          type = "category",
          categoryorder = "array",
          categoryarray = rev(page_y),
          tickfont = list(size = 10)
        )
      ) %>%
      colorbar(title = "Samples", lenmode = "pixels", len = 250, y = 1, yanchor = "top") %>%
      plotly::event_register("plotly_click")
  })
  
  # Data Breakdown table without Comments column
  output$dataTable_inv <- renderDT({
    if (is.null(selectedVars$x) || is.null(selectedVars$y)) {
      return(datatable(data.frame()))
    }
    df <- feasibility_data()
    if (!(selectedVars$x %in% names(df)) || !(selectedVars$y %in% names(df))) {
      return(datatable(data.frame()))
    }
    dat <- heat_dat()
    if (nrow(dat) == 0) {
      return(datatable(data.frame()))
    }
    cols <- intersect(c(selectedVars$x, selectedVars$y, "Count"), names(dat))
    datatable(
      dat[, cols, drop = FALSE],
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })
  
  complete_sample_set <- reactive({
    req(input$visits)
    req(!("All" %in% input$visits))
    
    x <- feasibility_data() %>%
      dplyr::group_by(`Participant ID`) %>%
      dplyr::summarise(
        Visits = list(unique(Visit)),
        Aliquot_Count = sum(!is.na(`Aliquot ID`)),
        .groups = "drop"
      ) %>%
      arrange(`Participant ID`) %>%
      mutate(
        across(
          where(is.list),
          ~ sapply(.x, paste, collapse = "; ")
        )
      )
    
    x
  })
  
  output$complete_sets_box <- renderValueBox({
    req(feasibility_summary())
    
    visits_selected <- input$visits
    
    subtitle_with_info <- tagList(
      "Complete Sample Sets",
      tags$span(
        icon("info-circle"),
        title = "Complete sample sets count will be populated after selections (including at least 2 visits) are made in Filter Criteria.",
        `data-toggle` = "tooltip",
        `data-placement` = "bottom",
        style = "cursor: help; margin-left: 6px;"
      )
    )
    
    if (is.null(visits_selected) ||
        "All" %in% visits_selected ||
        length(visits_selected) < 2) {
      valueBox(
        "- -",
        subtitle_with_info,
        icon = icon("check-circle"),
        color = "purple"
      )
    } else {
      valueBox(
        format(nrow(complete_sample_set()), big.mark = ","),
        subtitle_with_info,
        icon = icon("check-circle"),
        color = "purple"
      )
    }
  })
  
  output$complete_sets_table <- renderDT({
    if (is.null(input$visits) ||
        "All" %in% input$visits ||
        length(input$visits) < 2) {
      return(
        datatable(
          data.frame(Message = "Select at least 2 visits in Filter Criteria to display complete sample sets"),
          options = list(
            dom = "t",
            paging = FALSE,
            searching = FALSE,
            ordering = FALSE
          ),
          rownames = FALSE
        )
      )
    }
    
    dat <- complete_sample_set()
    
    if (is.null(dat) || nrow(dat) == 0) {
      return(
        datatable(
          data.frame(Message = "No data available for the selected filters"),
          options = list(
            dom = "t",
            paging = FALSE,
            searching = FALSE,
            ordering = FALSE
          ),
          rownames = FALSE
        )
      )
    }
    
    datatable(dat, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$download_complete_sets <- downloadHandler(
    filename = function() {
      paste0("Complete_Sample_Sets_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(complete_sample_set(), file, row.names = FALSE)
    }
  )
}

shinyApp(ui = Inventory, server = server)