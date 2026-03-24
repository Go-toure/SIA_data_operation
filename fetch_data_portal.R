
# ============================================================
# WHO AFRO - ONA Fetcher 
# ============================================================

library(shiny)
library(httr)
library(jsonlite)
library(data.table)
library(stringr)
library(tibble)
library(DT)
library(shinyjs)

ONA_BASE_URL <- "https://api.whonghub.org/api/v1/data"

# ------------------------------------------------------------
# 1) Mapping
# ------------------------------------------------------------
ona_dataset_ids <- tibble::tribble(
  ~country,      ~dataset, ~form_id,
  "Uganda",        "IM",     6767,
  "Uganda",        "LQAS",   6769,
  "Uganda",        "OTS",    6768,
  "Rwanda",        "IM",     9793,
  "Rwanda",        "LQAS",   9794,
  "Tanzania",      "IM",     7612,
  "Tanzania",      "LQAS",   7614,
  "Zimbabwe",      "IM",     7980,
  "Zimbabwe",      "LQAS",   7983,
  "Madagascar",    "IM",     8279,
  "Madagascar",    "LQAS",   8281,
  "Malawi",        "IM",     7600,
  "Malawi",        "LQAS",   7602,
  "Mozambique",    "IM",     7621,
  "Mozambique",    "LQAS",   7623,
  "Mali",          "IM",     4445,
  "Mali",          "LQAS",   4987,
  "Niger",         "IM",     5212,
  "Niger",         "LQAS",   5214,
  "Nigeria",       "IM",     7178,
  "Nigeria",       "LQAS",    272,
  "Congo",         "IM",     4997,
  "Congo",         "LQAS",   4999,
  "Guinea",        "IM",     5297,
  "Guinea",        "LQAS",   5299,
  "Kenya",         "IM",     6418,
  "Kenya",         "LQAS",   6420,
  "Côte d'Ivoire", "IM",     4479,
  "Côte d'Ivoire", "LQAS",   4481,
  "Algeria",       "IM",     8587,
  "Algeria",       "LQAS",   8588,
  "Angola",        "IM",     10267,
  "Angola",        "LQAS",   10271,
  "Benin",         "IM",     4385,
  "Benin",         "LQAS",   4388,
  "Cameroon",      "IM",     5710,
  "Cameroon",      "LQAS",   5203,
  "CAR",           "LQAS",   4436,
  "CAR",           "IM",     4434,
  "Burundi",       "IM",     9597,
  "Burundi",       "LQAS",   9601,
  "Burkina Faso",  "IM",     4459,
  "Burkina Faso",  "LQAS",   4450,
  "Chad",          "IM",     4445,
  "Chad",          "LQAS",   4431,
  "Ghana",         "IM",     3550,
  "Ghana",         "LQAS",   3583,
  "Guinea-Bissau", "IM",     7585,
  "Guinea-Bissau", "LQAS",   7589,
  "Liberia",       "IM",     5887,
  "Liberia",       "LQAS",   5889,
  "Mauritania",    "IM",     6427,
  "Mauritania",    "LQAS",   6429,
  "Senegal",       "IM",     6348,
  "Senegal",       "LQAS",   6350,
  "South Sudan",   "IM",     5772,
  "South Sudan",   "LQAS",   5777,
  "Togo",          "IM",     4413,
  "Togo",          "LQAS",   4419,
  "Zambia",        "IM",     4344,
  "Zambia",        "LQAS",   4351,
  "Botswana",      "IM",     8832,
  "Botswana",      "LQAS",   8834,
  "DRC",           "IM",     4498,
  "DRC",           "LQAS",   4500,
  "Ethiopia",      "IM",     6839,
  "Ethiopia",      "LQAS",   6837,
  "Ethiopia",      "OH",     6838,
  "Sierra Leon",   "IM",     6102,
  "Sierra Leon",   "LQAS",   6104,
  "Eritrea",       "IM",     8089,
  "Eritrea",       "LQAS",   8094,
  "Namibia",       "LQAS",   15782,
  "Namibia",       "IM",     15780
)

# ------------------------------------------------------------
# 2) Blocks / IST
# ------------------------------------------------------------
afro_blocks <- list(
  "LCB" = c("NIGERIA", "NIGER", "CAMEROON", "CHAD", "CENTRAL AFRICAN REPUBLIC"),
  "WA" = c("ALGERIA", "BURKINA FASO", "MAURITANIA", "MALI", "GUINEA", "GHANA", "TOGO", "BENIN",
           "COTE D IVOIRE", "SIERRA LEONE", "LIBERIA", "GUINEA-BISSAU", "GAMBIA", "SENEGAL"),
  "ESA" = c("ANGOLA", "BOTSWANA", "BURUNDI", "ERITREA", "ESWATINI", "ETHIOPIA", "KENYA", "LESOTHO",
            "MADAGASCAR", "MALAWI", "MAURITIUS", "MOZAMBIQUE", "NAMIBIA", "RWANDA", "SEYCHELLES",
            "SOUTH AFRICA", "SOUTH SUDAN", "UNITED REPUBLIC OF TANZANIA", "UGANDA", "ZAMBIA", "ZIMBABWE"),
  "DRC" = c("DEMOCRATIC REPUBLIC OF THE CONGO"),
  "ECA" = c("CONGO", "GABON", "EQUATORIAL GUINEA")
)

ist_blocks <- list(
  "CENTRAL" = c("ANGOLA", "BURUNDI", "CAMEROON", "CENTRAL AFRICAN REPUBLIC", "CONGO",
                "DEMOCRATIC REPUBLIC OF THE CONGO", "EQUATORIAL GUINEA", "GABON",
                "SAO TOME AND PRINCIPE", "TCHAD"),
  "ESA" = c("BOTSWANA", "COMOROES", "ERITREA", "ESWATINI", "ETHIOPIA", "KENYA",
            "LESOTHO", "MADAGASCAR", "MALAWI", "MAURITIUS", "MOZAMBIQUE", "NAMIBIA",
            "RWANDA", "SEYCHELLES", "SOUTH AFRICA", "SOUTH SUDAN", "TANZANIA",
            "UGANDA", "ZAMBIA", "ZIMBABWE"),
  "WEST" = c("ALGERIA", "BENIN", "BURKINA FASO", "CABO VERDE", "COTE D IVOIRE",
             "GAMBIA", "GHANA", "GUINEA", "GUINEA-BISSAU", "LIBERIA", "MALI",
             "MAURITANIA", "NIGER", "NIGERIA", "SENEGAL", "SIERRA LEONE", "TOGO")
)

# ------------------------------------------------------------
# 3) Standardization
# ------------------------------------------------------------
std_country <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- gsub("[^A-Z ]", " ", x)
  x <- gsub("\\s+", " ", x)
  x <- gsub("^IVORY COAST$", "COTE D IVOIRE", x)
  x <- gsub("^CAR$", "CENTRAL AFRICAN REPUBLIC", x)
  x <- gsub("^DRC$", "DEMOCRATIC REPUBLIC OF THE CONGO", x)
  x <- gsub("^UNITED REPUBLIC OF TANZANIA$", "TANZANIA", x)
  x <- gsub("^TCHAD$", "CHAD", x)
  x <- gsub("^SIERRA LEON$", "SIERRA LEONE", x)
  x
}

ona_map <- as.data.table(ona_dataset_ids)
ona_map[, dataset := toupper(as.character(dataset))]
ona_map[, form_id := as.integer(form_id)]
ona_map[, country_std := std_country(country)]
ona_map <- unique(ona_map, by = c("country_std", "dataset", "form_id"))
setkey(ona_map, country_std, dataset, form_id)

# ------------------------------------------------------------
# Helpers
# ------------------------------------------------------------
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !all(is.na(a))) a else b

safe_dir_create <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

flatten_any <- function(x, parent_key = "", sep = "/") {
  out <- list()
  add_key <- function(parent_key, key) {
    if (nzchar(parent_key) && !endsWith(parent_key, "Count_HH")) paste0(parent_key, sep, key)
    else if (nzchar(parent_key)) paste0(parent_key, key)
    else key
  }
  if (is.list(x)) {
    nms <- names(x)
    if (!is.null(nms) && any(nzchar(nms))) {
      for (k in nms) {
        v <- x[[k]]
        new_key <- add_key(parent_key, k)
        if (is.list(v)) out <- c(out, flatten_any(v, new_key, sep = sep)) else out[[new_key]] <- v
      }
    } else {
      for (i in seq_along(x)) {
        v <- x[[i]]
        idx_key <- sprintf("%s[%d]", parent_key, i)
        if (is.list(v)) out <- c(out, flatten_any(v, idx_key, sep = sep)) else out[[idx_key]] <- v
      }
    }
  } else {
    if (nzchar(parent_key)) out[[parent_key]] <- x
  }
  out
}

split_gps <- function(dt, col, prefix) {
  if (!col %in% names(dt)) return(dt)
  vals <- dt[[col]]
  vals <- ifelse(is.na(vals), "", as.character(vals))
  parts <- tstrsplit(trimws(vals), "\\s+", keep = 1:4)
  while (length(parts) < 4) parts[[length(parts) + 1]] <- rep("", nrow(dt))
  dt[[paste0(prefix, "_latitude")]]  <- parts[[1]]
  dt[[paste0(prefix, "_longitude")]] <- parts[[2]]
  dt[[paste0(prefix, "_altitude")]]  <- parts[[3]]
  dt[[paste0(prefix, "_precision")]] <- parts[[4]]
  dt
}

load_sync_state <- function(path) {
  if (!file.exists(path)) return(data.table(form_id = integer(), last_submission_time = character()))
  x <- tryCatch(fread(path), error = function(e) data.table())
  if (nrow(x) == 0) return(data.table(form_id = integer(), last_submission_time = character()))
  if (!"form_id" %in% names(x)) x[, form_id := as.integer(NA)]
  if (!"last_submission_time" %in% names(x)) x[, last_submission_time := ""]
  x[, form_id := as.integer(form_id)]
  x[, last_submission_time := as.character(last_submission_time)]
  unique(x, by = "form_id")
}

save_sync_state <- function(state_dt, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fwrite(unique(state_dt, by = "form_id"), path)
}

# ------------------------------------------------------------
# OPTIMIZED: Fast HTTP request with progress callback
# ------------------------------------------------------------
fetch_form_all_fast <- function(form_id, token, page_size, sep,
                                timeout_sec, retries, pause_min, pause_cap,
                                query_json = NULL,
                                progress_callback = NULL) {
  page <- 1L
  all_rows <- list()
  total_rows <- 0
  estimated_total <- NULL
  cumulative_rows <- 0
  
  tryCatch({
    url <- sprintf("%s/%s.json", ONA_BASE_URL, form_id)
    resp <- HEAD(
      url,
      query = list(page_size = 1),
      add_headers(Authorization = paste("Token", token))
    )
    if (status_code(resp) == 200) {
      total_count <- headers(resp)$`x-total-count`
      if (!is.null(total_count)) estimated_total <- as.numeric(total_count)
    }
  }, error = function(e) {})
  
  repeat {
    url <- sprintf("%s/%s.json", ONA_BASE_URL, form_id)
    q <- list(page = page, page_size = page_size)
    if (!is.null(query_json)) q$query <- jsonlite::toJSON(query_json, auto_unbox = TRUE)
    
    resp <- tryCatch({
      RETRY(
        "GET",
        url = url,
        query = q,
        add_headers(
          Authorization = paste("Token", token),
          "Accept-Encoding" = "gzip"
        ),
        timeout(timeout_sec),
        times = retries,
        pause_min = pause_min,
        pause_cap = pause_cap,
        terminate_on = c(401, 403, 404)
      )
    }, error = function(e) NULL)
    
    if (is.null(resp)) break
    if (status_code(resp) != 200) break
    
    txt <- content(resp, as = "text", encoding = "UTF-8")
    data <- fromJSON(txt, simplifyVector = FALSE)
    if (length(data) == 0) break
    
    for (i in seq_along(data)) {
      all_rows[[length(all_rows) + 1]] <- flatten_any(data[[i]], sep = sep)
    }
    
    total_rows <- total_rows + length(data)
    cumulative_rows <- cumulative_rows + length(data)
    
    if (!is.null(progress_callback)) {
      if (!is.null(estimated_total)) {
        progress_callback(
          page = page,
          rows_fetched = cumulative_rows,
          estimated_total = estimated_total,
          message = sprintf("Page %d (≈%.0f%% complete)", page, (cumulative_rows / estimated_total) * 100)
        )
      } else {
        progress_callback(
          page = page,
          rows_fetched = cumulative_rows,
          message = sprintf("Page %d (%d rows)", page, cumulative_rows)
        )
      }
    }
    
    page <- page + 1L
    if (length(data) < page_size) break
  }
  
  list(rows = all_rows, total = total_rows)
}

# ------------------------------------------------------------
# OPTIMIZED: Batch check for updates
# ------------------------------------------------------------
check_form_updates <- function(form_ids, token, timeout_sec, retries, pause_min, pause_cap) {
  results <- data.table(form_id = integer(), last_time = character())
  
  for (form_id in form_ids) {
    url <- sprintf("%s/%s.json", ONA_BASE_URL, form_id)
    resp <- RETRY(
      "GET",
      url = url,
      query = list(
        page_size = 1,
        fields = '["_submission_time"]',
        sort = '{"_submission_time":-1}'
      ),
      add_headers(Authorization = paste("Token", token)),
      timeout(timeout_sec),
      times = retries,
      pause_min = pause_min,
      pause_cap = pause_cap,
      terminate_on = c(401, 403, 404)
    )
    
    if (status_code(resp) == 200) {
      txt <- content(resp, as = "text", encoding = "UTF-8")
      dat <- fromJSON(txt, simplifyVector = TRUE)
      if (length(dat) > 0 && !is.null(dat[["_submission_time"]])) {
        results <- rbind(results, data.table(
          form_id = form_id,
          last_time = as.character(dat[["_submission_time"]][1])
        ))
      }
    }
  }
  
  results
}

rows_to_dt_fast <- function(rows) {
  if (length(rows) == 0) return(data.table())
  rbindlist(lapply(rows, as.data.table), fill = TRUE)
}

write_output_fast <- function(dt, out_path, format) {
  fmt <- tolower(format)
  switch(fmt,
         rds = saveRDS(dt, out_path),
         qs = {
           if (!requireNamespace("qs", quietly = TRUE)) saveRDS(dt, out_path)
           else qs::qsave(dt, out_path, preset = "fast")
         },
         csv = fwrite(dt, out_path, showProgress = FALSE),
         parquet = {
           if (!requireNamespace("arrow", quietly = TRUE)) {
             fwrite(dt, gsub("\\.parquet$", ".csv", out_path), showProgress = FALSE)
           } else {
             arrow::write_parquet(as.data.frame(dt), out_path)
           }
         },
         stop("Unsupported output format.")
  )
}

dedup_ona_fast <- function(dt) {
  if (!is.data.table(dt)) dt <- as.data.table(dt)
  if ("_uuid" %in% names(dt)) dt <- dt[!duplicated(dt[["_uuid"]])]
  else if ("_id" %in% names(dt)) dt <- dt[!duplicated(dt[["_id"]])]
  dt
}

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap"),
    
    tags$style(HTML("
      /* =========================================================
         THEME VARIABLES (Light default)
         ✅ Theme truth is html.dark
         ========================================================= */
      :root{
        --bg: #f6f7fb;
        --panel: rgba(0,0,0,0.03);
        --panel2: rgba(0,0,0,0.02);
        --border: rgba(0,0,0,0.10);
        --text: rgba(0,0,0,0.86);
        --muted: rgba(0,0,0,0.58);
        --accent: #2f6bff;
        --shadow: 0 12px 35px rgba(0,0,0,0.10);
        --shadow2: 0 10px 25px rgba(0,0,0,0.08);
        --radius: 16px;
      }

      html.dark{
        --bg: #0b1220;
        --panel: rgba(255,255,255,0.08);
        --panel2: rgba(255,255,255,0.06);
        --border: rgba(255,255,255,0.14);
        --text: rgba(255,255,255,0.92);
        --muted: rgba(255,255,255,0.68);
        --accent: #4f7cff;
        --shadow: 0 12px 35px rgba(0,0,0,0.35);
        --shadow2: 0 10px 25px rgba(0,0,0,0.25);
      }

      /* =========================================================
         HARD GLOBAL OVERRIDES (prevents half repaint)
         ========================================================= */
      html, body{
        height: 100% !important;
        background: var(--bg) !important;
        background-color: var(--bg) !important;
        color: var(--text) !important;
        font-family: Inter, system-ui, -apple-system, Segoe UI, Roboto, Arial, sans-serif !important;
      }

      /* Force all bootstrap panes to NOT have their own background */
      .container-fluid, .row,
      .col-xs-12, .col-sm-12, .col-md-12, .col-lg-12,
      .col-sm-8, .col-sm-4,
      .mainPanel, .tab-content, .tab-pane,
      .shiny-page-output, .navbar, .navbar-default,
      .panel, .panel-body{
        background: transparent !important;
        background-color: transparent !important;
      }

      /* Page background aesthetic */
      body{
        background:
          radial-gradient(900px 600px at 20% 10%, rgba(47,107,255,0.12), transparent 60%),
          radial-gradient(800px 500px at 85% 30%, rgba(35,196,131,0.10), transparent 55%),
          radial-gradient(900px 700px at 60% 85%, rgba(255,92,122,0.08), transparent 60%),
          var(--bg) !important;
      }
      html.dark body{
        background:
          radial-gradient(900px 600px at 20% 10%, rgba(79,124,255,0.22), transparent 60%),
          radial-gradient(800px 500px at 85% 30%, rgba(35,196,131,0.18), transparent 55%),
          radial-gradient(900px 700px at 60% 85%, rgba(255,92,122,0.14), transparent 60%),
          var(--bg) !important;
      }

      .container-fluid{ max-width: 1260px; }

      /* Panels / sidebar */
      .well, .sidebarPanel{
        background: var(--panel) !important;
        border: 1px solid var(--border) !important;
        color: var(--text) !important;
        border-radius: var(--radius) !important;
        box-shadow: var(--shadow2) !important;
      }
      .sidebarPanel{ padding: 14px !important; }

      .sidebarPanel{
        position: sticky;
        top: 16px;
        height: calc(100vh - 32px);
        overflow-y: auto;
      }

      .title-panel{
        background: linear-gradient(135deg, rgba(47,107,255,0.18), rgba(140,82,255,0.12));
        color: var(--text);
        border: 1px solid var(--border);
        box-shadow: var(--shadow);
        border-radius: calc(var(--radius) + 4px);
        padding: 18px;
        margin: 16px 0 18px 0;
      }
      html.dark .title-panel{
        color: white;
        background: linear-gradient(135deg, rgba(79,124,255,0.85), rgba(140,82,255,0.65));
        border: 1px solid rgba(255,255,255,0.18);
      }
      .title-panel h2{ font-size: 20px; font-weight: 900; margin:0; }
      .title-panel p{ font-size: 13px; margin:6px 0 0 0; opacity:0.9; }

      .progress-panel{
        background: var(--panel) !important;
        border-radius: var(--radius);
        padding: 18px;
        margin-bottom: 16px;
        border: 1px solid var(--border) !important;
        box-shadow: var(--shadow2);
      }

      .ui-card{
        background: var(--panel2) !important;
        border: 1px solid var(--border) !important;
        border-radius: 16px;
        padding: 12px;
        margin-bottom: 12px;
      }
      .ui-card h5{
        margin: 0 0 10px 0;
        font-size: 12px;
        letter-spacing: 0.35px;
        text-transform: uppercase;
        color: var(--muted);
        font-weight: 900;
      }
      .small-note{ font-size: 12px; color: var(--muted); }

      label, .control-label{ font-weight: 800; color: var(--text) !important; }
      .help-block{ color: var(--muted) !important; }

      /* Inputs */
      .form-control, input.form-control, textarea.form-control{
        background: rgba(255,255,255,0.92) !important;
        color: rgba(0,0,0,0.85) !important;
        border: 1px solid rgba(0,0,0,0.10) !important;
        border-radius: 12px !important;
      }
      .form-control::placeholder{ color: rgba(0,0,0,0.45) !important; opacity: 1 !important; }

      html.dark .form-control, html.dark input.form-control, html.dark textarea.form-control{
        color: rgba(255,255,255,0.92) !important;
        background: rgba(255,255,255,0.08) !important;
        border: 1px solid rgba(255,255,255,0.16) !important;
      }
      html.dark .form-control::placeholder,
      html.dark input.form-control::placeholder,
      html.dark textarea.form-control::placeholder{
        color: rgba(255,255,255,0.55) !important;
        opacity: 1 !important;
      }

      /* Selectize */
      .selectize-control .selectize-input{
        background: rgba(255,255,255,0.92) !important;
        color: rgba(0,0,0,0.85) !important;
        border: 1px solid rgba(0,0,0,0.10) !important;
        border-radius: 12px !important;
      }
      html.dark .selectize-control .selectize-input{
        color: rgba(255,255,255,0.92) !important;
        background: rgba(255,255,255,0.08) !important;
        border: 1px solid rgba(255,255,255,0.16) !important;
      }
      html.dark .selectize-dropdown,
      html.dark .selectize-dropdown-content{
        background: rgba(15,23,42,0.98) !important;
        border: 1px solid rgba(255,255,255,0.14) !important;
      }
      html.dark .selectize-dropdown .option,
      html.dark .selectize-dropdown .active,
      html.dark .selectize-dropdown .selected{
        color: rgba(255,255,255,0.92) !important;
      }

      /* Buttons */
      .btn{
        border-radius: 12px !important;
        border: 1px solid rgba(0,0,0,0.10) !important;
        font-weight: 900;
      }
      html.dark .btn{ border: 1px solid rgba(255,255,255,0.14) !important; }
      .btn-primary{
        background: linear-gradient(135deg, rgba(47,107,255,0.95), rgba(140,82,255,0.85)) !important;
        border: 0 !important;
        box-shadow: 0 10px 25px rgba(47,107,255,0.22);
      }
      html.dark .btn-primary{
        background: linear-gradient(135deg, rgba(79,124,255,0.95), rgba(140,82,255,0.85)) !important;
        box-shadow: 0 10px 25px rgba(79,124,255,0.30);
      }

      hr{ border-top: 1px solid rgba(0,0,0,0.10); }
      html.dark hr{ border-top: 1px solid rgba(255,255,255,0.12); }

      /* Stage badge */
      .stage-badge{
        display: inline-flex;
        align-items: center;
        gap: 8px;
        padding: 8px 12px;
        border-radius: 999px;
        font-weight: 900;
        font-size: 12px;
        margin-bottom: 12px;
        border: 1px solid var(--border);
        background: rgba(255,255,255,0.60);
      }
      html.dark .stage-badge{
        background: rgba(0,0,0,0.15);
        border: 1px solid rgba(255,255,255,0.14);
      }

      /* Progress */
      .progress{
        height: 26px;
        margin: 14px 0 10px 0;
        background-color: rgba(0,0,0,0.06);
        border-radius: 999px;
        overflow: hidden;
        border: 1px solid rgba(0,0,0,0.10);
      }
      html.dark .progress{
        background-color: rgba(255,255,255,0.12);
        border: 1px solid rgba(255,255,255,0.14);
      }
      .progress-bar{
        line-height: 26px;
        font-size: 12px;
        font-weight: 900;
        transition: width 0.25s ease;
      }

      .current-job{
        background: rgba(47,107,255,0.08);
        padding: 12px;
        border-radius: 14px;
        margin: 12px 0;
        border: 1px solid rgba(47,107,255,0.14);
        font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
        font-size: 13px;
        color: var(--text);
      }
      html.dark .current-job{
        background: rgba(79,124,255,0.12);
        border: 1px solid rgba(79,124,255,0.22);
      }

      .stage-message{
        background: rgba(255,204,102,0.12);
        padding: 10px 12px;
        border-radius: 14px;
        margin-top: 12px;
        border: 1px solid rgba(255,204,102,0.22);
        color: var(--text);
      }

      /* Log */
      .log-box{
        background: rgba(255,255,255,0.92);
        color: rgba(0,0,0,0.82);
        padding: 12px;
        border-radius: 16px;
        height: 260px;
        overflow-y: auto;
        white-space: pre-wrap;
        font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
        font-size: 12px;
        border: 1px solid rgba(0,0,0,0.10);
        box-shadow: 0 10px 25px rgba(0,0,0,0.06);
      }
      html.dark .log-box{
        background: rgba(0,0,0,0.32);
        color: rgba(210,230,255,0.92);
        border: 1px solid rgba(255,255,255,0.12);
        box-shadow: 0 10px 25px rgba(0,0,0,0.22);
      }

      h4{ margin-top: 14px; font-weight: 900; }

      /* DT */
      table.dataTable thead th{ color: var(--text) !important; }
      table.dataTable tbody td{ color: var(--text) !important; }

      /* =========================================================
         ✅ SUMMARY METRICS CARDS (HARD, LAST = NO OVERRIDE)
         ========================================================= */
      .stats-grid{
        display: grid !important;
        grid-template-columns: repeat(4, minmax(0, 1fr)) !important;
        gap: 12px !important;
        margin-top: 14px !important;
      }
      @media (max-width: 1100px){
        .stats-grid{ grid-template-columns: repeat(2, minmax(0, 1fr)) !important; }
      }

      .stat-card{
        position: relative !important;
        overflow: hidden !important;
        border-radius: 18px !important;
        padding: 14px 14px 12px 14px !important;
        background: rgba(255,255,255,0.92) !important;
        border: 1px solid rgba(0,0,0,0.10) !important;
        box-shadow: 0 14px 35px rgba(0,0,0,0.10) !important;
      }
      html.dark .stat-card{
        background: rgba(255,255,255,0.09) !important;
        border: 1px solid rgba(255,255,255,0.16) !important;
        box-shadow: 0 14px 35px rgba(0,0,0,0.28) !important;
      }

      .stat-card::before{
        content:'';
        position:absolute;
        top:0; left:0; right:0;
        height: 4px;
        background: linear-gradient(90deg, rgba(35,196,131,0.95), rgba(47,107,255,0.95));
        opacity: 0.95;
      }
      html.dark .stat-card::before{
        background: linear-gradient(90deg, rgba(35,196,131,0.95), rgba(79,124,255,0.95));
      }

      .stat-card:hover{
        transform: translateY(-2px);
        box-shadow: 0 18px 45px rgba(0,0,0,0.14) !important;
      }
      html.dark .stat-card:hover{
        box-shadow: 0 18px 45px rgba(0,0,0,0.34) !important;
      }

      .stat-label{
        font-size: 12px !important;
        color: var(--muted) !important;
        margin-bottom: 6px !important;
        font-weight: 800 !important;
      }
      .stat-value{
        font-size: 22px !important;
        font-weight: 900 !important;
        color: var(--text) !important;
        line-height: 1.10 !important;
      }
    ")),
    
    tags$script(HTML("
      Shiny.addCustomMessageHandler('update-progress', function(data) {
        var progressBar = document.getElementById('main_progress');
        if (progressBar) {
          progressBar.style.width = data.value + '%';
          progressBar.textContent = data.text;
          progressBar.setAttribute('aria-valuenow', data.value);
        }
      });

      var lastFormId = null;

      Shiny.addCustomMessageHandler('update-form-progress', function(data) {
        var progressBar = document.getElementById('main_progress');
        if (progressBar && data.overall_progress !== undefined && data.overall_progress !== null) {
          progressBar.style.width = data.overall_progress + '%';
          progressBar.textContent = Math.round(data.overall_progress) + '%';
        }

        if (lastFormId !== data.form_id) lastFormId = data.form_id;

        var formProgressDiv = document.getElementById('form_progress_details');
        if (!formProgressDiv) {
          formProgressDiv = document.createElement('div');
          formProgressDiv.id = 'form_progress_details';
          formProgressDiv.className = 'form-progress-details';

          var progressBarContainer = document.querySelector('.progress');
          if (progressBarContainer && progressBarContainer.parentNode) {
            progressBarContainer.parentNode.insertBefore(formProgressDiv, progressBarContainer.nextSibling);
          }
        }
        if (!formProgressDiv) return;

        if (data.estimated_total) {
          var percentComplete = ((data.rows_fetched / data.estimated_total) * 100).toFixed(1);
          formProgressDiv.innerHTML = `
            <div style='display:flex; align-items:center; gap:8px; margin-bottom:8px;'>
              <span style='background: rgba(47,107,255,0.90); color:white; padding:3px 10px; border-radius:999px; font-size:11px; border:1px solid rgba(255,255,255,0.18);'>
                Form ${data.form_id}
              </span>
              <span style='color: inherit; font-weight:900;'>${data.message}</span>
            </div>
            <div class='form-progress-bar'>
              <div class='form-progress-bar-fill' style='width: ${percentComplete}%;'></div>
            </div>
            <div class='form-stats'>
              <span>⬇️ Total: <strong>${data.rows_fetched.toLocaleString()}</strong> rows</span>
              <span>📊 Est.: <strong>${data.estimated_total.toLocaleString()}</strong></span>
              <span>📄 Page <strong>${data.page}</strong></span>
            </div>
          `;
        } else {
          formProgressDiv.innerHTML = `
            <div style='display:flex; align-items:center; gap:8px;'>
              <span style='background: rgba(47,107,255,0.90); color:white; padding:3px 10px; border-radius:999px; font-size:11px; border:1px solid rgba(255,255,255,0.18);'>
                Form ${data.form_id}
              </span>
              <span style='color: inherit;'><strong>${data.message}</strong></span>
            </div>
            <div style='margin-top:8px; color: inherit; opacity:0.75; display:flex; justify-content:space-between; gap:10px; flex-wrap:wrap;'>
              <span>⬇️ Downloaded: ${data.rows_fetched.toLocaleString()} rows</span>
              <span>📄 Page ${data.page}</span>
            </div>
          `;
        }
      });

      Shiny.addCustomMessageHandler('init-progress', function(data) {
        var progressBar = document.getElementById('main_progress');
        if (progressBar) {
          progressBar.style.width = '0%';
          progressBar.textContent = '0%';
          progressBar.setAttribute('aria-valuenow', 0);
        }
      });

      Shiny.addCustomMessageHandler('clear-form-progress', function(data) {
        var formProgressDiv = document.getElementById('form_progress_details');
        if (formProgressDiv) formProgressDiv.remove();
        lastFormId = null;
      });

      Shiny.addCustomMessageHandler('log-scroll', function(data){
        var el = document.querySelector('.log-box');
        if(el){ el.scrollTop = el.scrollHeight; }
      });
    "))
  ),
  
  div(class = "title-panel",
      h2("WHO AFRO - ONA Data Fetcher", style = "margin:0;"),
      p("SIA Data Operations", style = "margin:5px 0 0 0;")
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      
      div(class = "ui-card",
          h5("Theme"),
          checkboxInput("dark_mode", "🌙 Dark mode", value = FALSE),
          tags$div(class = "small-note", "Light mode is default. Enable dark mode if needed.")
      ),
      
      div(class = "ui-card",
          h5("Authentication"),
          passwordInput("token", "ONA API Token", value = Sys.getenv("ONA_API_TOKEN", "")),
          tags$div(class = "small-note", "Tip: leave blank if ONA_API_TOKEN is set")
      ),
      
      div(class = "ui-card",
          h5("Selection"),
          radioButtons(
            "select_mode",
            "Selection mode",
            choices = c("By Country" = "country", "By AFRO Block" = "afro", "By IST" = "ist"),
            selected = "afro",
            inline = TRUE
          ),
          conditionalPanel(
            condition = "input.select_mode == 'afro'",
            selectInput("afro_block", "AFRO Block", choices = names(afro_blocks), selected = "LCB")
          ),
          conditionalPanel(
            condition = "input.select_mode == 'ist'",
            selectInput("ist_block", "IST", choices = names(ist_blocks), selected = "WEST")
          ),
          conditionalPanel(
            condition = "input.select_mode == 'country'",
            selectInput("countries", "Country (multi-select)",
                        choices = sort(unique(ona_map$country_std)),
                        selected = c("CHAD", "CAMEROON"),
                        multiple = TRUE)
          ),
          checkboxGroupInput(
            "datasets",
            "Dataset type(s)",
            choices = sort(unique(ona_map$dataset)),
            selected = c("IM", "LQAS"),
            inline = TRUE
          )
      ),
      
      div(class = "ui-card",
          h5("Run options"),
          radioButtons(
            "run_mode",
            "Run mode",
            choices = c("Full run (all records)" = "full",
                        "Updated forms only (new submissions)" = "updated"),
            selected = "updated",
            inline = FALSE
          ),
          textInput("sync_state_file",
                    "Sync state file",
                    value = "C:/Users/TOURE/Documents/data/ona_sync_state.csv")
      ),
      
      div(class = "ui-card",
          h5("Performance"),
          numericInput("page_size", "Page size", value = 5000, min = 100, step = 500),
          selectInput("sep", "Separator", choices = c("/" = "/", "." = ".", "_" = "_"), selected = "/"),
          numericInput("timeout_sec", "HTTP timeout (sec)", value = 120, min = 30, step = 30),
          numericInput("retries", "Retries", value = 3, min = 0, step = 1)
      ),
      
      div(class = "ui-card",
          h5("Output"),
          textInput("out_lqas", "Output folder (LQAS)", value = "C:/Users/TOURE/Documents/PADACORD/LQAS"),
          textInput("out_im", "Output folder (IM)", value = "C:/Users/TOURE/Documents/PADACORD/IM"),
          selectInput("format", "Output format", choices = c("rds", "csv", "parquet", "qs"), selected = "rds"),
          checkboxInput("gps_split", "Split GPS columns", value = TRUE)
      ),
      
      div(class = "ui-card",
          h5("Actions"),
          actionButton("run", "START FETCHING", class = "btn-primary btn-lg", width = "100%"),
          br(), br(),
          actionButton("clear_log", "Clear log", width = "100%"),
          br(), br(),
          downloadButton("download_manifest", "Download manifest", width = "100%")
      )
    ),
    
    mainPanel(
      width = 8,
      
      div(class = "progress-panel",
          h4("Live Progress Dashboard", style = "margin-top: 0;"),
          uiOutput("stage_badge"),
          
          div(class = "progress",
              div(id = "main_progress", class = "progress-bar progress-bar-striped active",
                  style = "width: 0%; min-width: 2em; background: linear-gradient(90deg, rgba(35,196,131,0.95), rgba(47,107,255,0.90));",
                  "0%")
          ),
          
          uiOutput("current_job"),
          
          div(class = "stats-grid",
              div(class = "stat-card",
                  div(class = "stat-label", "Total Forms"),
                  div(class = "stat-value", textOutput("total_forms", inline = TRUE))
              ),
              div(class = "stat-card",
                  div(class = "stat-label", "Processed"),
                  div(class = "stat-value", textOutput("processed_forms", inline = TRUE))
              ),
              div(class = "stat-card",
                  div(class = "stat-label", "Successful"),
                  div(class = "stat-value", textOutput("forms_success", inline = TRUE))
              ),
              div(class = "stat-card",
                  div(class = "stat-label", "Skipped"),
                  div(class = "stat-value", textOutput("forms_skipped", inline = TRUE))
              ),
              div(class = "stat-card",
                  div(class = "stat-label", "Errors"),
                  div(class = "stat-value", textOutput("forms_error", inline = TRUE))
              ),
              div(class = "stat-card",
                  div(class = "stat-label", "Rows Fetched"),
                  div(class = "stat-value", textOutput("total_rows", inline = TRUE))
              ),
              div(class = "stat-card",
                  div(class = "stat-label", "Elapsed"),
                  div(class = "stat-value", textOutput("elapsed_time", inline = TRUE))
              ),
              div(class = "stat-card",
                  div(class = "stat-label", "Remaining"),
                  div(class = "stat-value", textOutput("est_remaining", inline = TRUE))
              )
          ),
          
          uiOutput("stage_message")
      ),
      
      h4("Jobs to process:"),
      DTOutput("resolved_tbl_dt"),
      hr(),
      h4("Live Log:"),
      div(class = "log-box", textOutput("log", inline = FALSE)),
      hr(),
      h4("Latest Data Preview:"),
      DTOutput("preview")
    )
  )
)

# ------------------------------------------------------------
# Server
# ------------------------------------------------------------
server <- function(input, output, session) {
  
  rv <- reactiveValues(
    log_lines = character(),
    manifest = data.table(),
    last_dt = NULL
  )
  
  progress <- reactiveValues(
    total_forms = 0,
    processed_forms = 0,
    forms_success = 0,
    forms_skipped = 0,
    forms_error = 0,
    total_rows = 0,
    
    stage = "idle",
    stage_message = "",
    current_form = "",
    current_form_id = 0,
    current_form_rows = 0,
    
    start_time = NULL,
    elapsed = 0,
    remaining = 0,
    
    update_trigger = 0
  )
  
  # ---- Theme toggle (single truth: html.dark)
  set_theme <- function(is_dark) {
    if (isTRUE(is_dark)) {
      shinyjs::runjs("
        document.documentElement.classList.add('dark');
        document.body.classList.add('dark');
      ")
    } else {
      shinyjs::runjs("
        document.documentElement.classList.remove('dark');
        document.body.classList.remove('dark');
      ")
    }
  }
  
  observeEvent(input$dark_mode, {
    set_theme(isTRUE(input$dark_mode))
  }, ignoreInit = FALSE)
  
  update_progress <- function(stage = NULL, stage_message = NULL,
                              current_form = NULL, current_id = NULL,
                              total = NULL, processed = NULL, success = NULL,
                              skipped = NULL, error = NULL, rows = NULL,
                              form_rows = NULL) {
    
    if (!is.null(stage)) progress$stage <- stage
    if (!is.null(stage_message)) progress$stage_message <- stage_message
    if (!is.null(current_form)) progress$current_form <- current_form
    if (!is.null(current_id)) progress$current_form_id <- current_id
    if (!is.null(form_rows)) progress$current_form_rows <- form_rows
    if (!is.null(total)) progress$total_forms <- total
    if (!is.null(processed)) progress$processed_forms <- processed
    if (!is.null(success)) progress$forms_success <- success
    if (!is.null(skipped)) progress$forms_skipped <- skipped
    if (!is.null(error)) progress$forms_error <- error
    if (!is.null(rows)) progress$total_rows <- progress$total_rows + rows
    
    if (!is.null(progress$start_time)) {
      progress$elapsed <- as.numeric(difftime(Sys.time(), progress$start_time, units = "secs"))
      if (progress$processed_forms > 0 && progress$total_forms > 0) {
        avg_time <- progress$elapsed / progress$processed_forms
        remaining_forms <- progress$total_forms - progress$processed_forms
        progress$remaining <- avg_time * remaining_forms
      }
    }
    
    progress$update_trigger <- progress$update_trigger + 1
    
    if (progress$total_forms > 0) {
      progress_value <- if (progress$stage == "complete") 100 else round((progress$processed_forms / progress$total_forms) * 100)
      session$sendCustomMessage("update-progress", list(
        value = progress_value,
        text = paste0(progress_value, "%")
      ))
    }
  }
  
  add_log <- function(line) {
    rv$log_lines <- c(rv$log_lines, sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), line))
    if (length(rv$log_lines) > 250) rv$log_lines <- tail(rv$log_lines, 250)
    session$sendCustomMessage("log-scroll", list())
  }
  
  output$log <- renderText({ paste(rv$log_lines, collapse = "\n") })
  observeEvent(input$clear_log, { rv$log_lines <- character() })
  
  output$stage_badge <- renderUI({
    stage <- progress$stage
    stage_names <- c(
      "idle" = "IDLE",
      "checking" = "CHECKING FOR UPDATES",
      "fetching" = "FETCHING DATA",
      "processing" = "PROCESSING DATA",
      "saving" = "SAVING FILES",
      "complete" = "COMPLETE"
    )
    div(class = "stage-badge", stage_names[stage] %||% stage)
  })
  
  output$current_job <- renderUI({
    req(progress$stage != "idle", progress$current_form != "")
    div(class = "current-job",
        strong("🔔 CURRENTLY PROCESSING: "),
        progress$current_form,
        if (progress$current_form_id > 0) sprintf(" (Form ID: %d)", progress$current_form_id),
        if (progress$current_form_rows > 0) sprintf(" - %s rows", format(progress$current_form_rows, big.mark = ","))
    )
  })
  
  output$stage_message <- renderUI({
    req(progress$stage_message != "")
    div(class = "stage-message", icon("info-circle"), " ", progress$stage_message)
  })
  
  output$total_forms <- renderText({ progress$update_trigger; progress$total_forms })
  output$processed_forms <- renderText({ progress$update_trigger; progress$processed_forms })
  output$forms_success <- renderText({ progress$update_trigger; progress$forms_success })
  output$forms_skipped <- renderText({ progress$update_trigger; progress$forms_skipped })
  output$forms_error <- renderText({ progress$update_trigger; progress$forms_error })
  output$total_rows <- renderText({ progress$update_trigger; format(progress$total_rows, big.mark = ",") })
  
  output$elapsed_time <- renderText({
    progress$update_trigger
    if (is.null(progress$start_time)) return("00:00")
    elapsed <- progress$elapsed
    sprintf("%02d:%02d", floor(elapsed / 60), floor(elapsed %% 60))
  })
  
  output$est_remaining <- renderText({
    progress$update_trigger
    if (progress$remaining <= 0 || progress$stage == "complete") return("--:--")
    sprintf("%02d:%02d", floor(progress$remaining / 60), floor(progress$remaining %% 60))
  })
  
  # Apply theme ONCE early (prevents flashes and mixed repaint)
  observe({
    session$onFlushed(function() {
      session$sendCustomMessage("init-progress", list())
      set_theme(isTRUE(isolate(input$dark_mode)))
    }, once = TRUE)
  })
  
  selected_countries <- reactive({
    mode <- input$select_mode
    if (mode == "afro") return(std_country(afro_blocks[[input$afro_block]]))
    if (mode == "ist")  return(std_country(ist_blocks[[input$ist_block]]))
    std_country(input$countries)
  })
  
  resolved_jobs <- reactive({
    req(selected_countries(), input$datasets)
    ctry <- selected_countries()
    ds <- toupper(input$datasets)
    jobs <- ona_map[country_std %in% ctry & dataset %in% ds, .(country_std, dataset, form_id)]
    jobs <- unique(jobs)
    setorder(jobs, country_std, dataset, form_id)
    jobs
  })
  
  output$resolved_tbl_dt <- renderDT({
    jobs <- resolved_jobs()
    if (nrow(jobs) == 0) {
      return(datatable(data.frame(Message = "No jobs found"), options = list(dom = "t"), rownames = FALSE))
    }
    datatable(
      as.data.frame(jobs),
      options = list(scrollX = TRUE, pageLength = 10, dom = "tip", autoWidth = TRUE),
      rownames = FALSE
    )
  })
  
  output$download_manifest <- downloadHandler(
    filename = function() sprintf("ona_manifest_%s.csv", format(Sys.time(), "%Y%m%d_%H%M%S")),
    content = function(file) {
      if (nrow(rv$manifest) > 0) fwrite(rv$manifest, file)
      else writeLines("No data processed yet", file)
    }
  )
  
  output$preview <- renderDT({
    if (is.null(rv$last_dt)) return(NULL)
    datatable(
      head(as.data.frame(rv$last_dt), 20),
      options = list(scrollX = TRUE, pageLength = 6, dom = "tip", autoWidth = TRUE),
      rownames = FALSE
    )
  })
  
  observeEvent(input$run, {
    
    shinyjs::disable("run")
    session$sendCustomMessage("clear-form-progress", list())
    
    progress$total_forms <- 0
    progress$processed_forms <- 0
    progress$forms_success <- 0
    progress$forms_skipped <- 0
    progress$forms_error <- 0
    progress$total_rows <- 0
    progress$current_form_rows <- 0
    progress$stage <- "checking"
    progress$stage_message <- "Initializing..."
    progress$current_form <- ""
    progress$current_form_id <- 0
    progress$start_time <- Sys.time()
    progress$remaining <- 0
    
    jobs <- resolved_jobs()
    if (nrow(jobs) == 0) {
      add_log("❌ No jobs found to process")
      update_progress(stage = "idle", stage_message = "No jobs to process")
      shinyjs::enable("run")
      return()
    }
    
    token <- input$token
    if (!nzchar(token)) token <- Sys.getenv("ONA_API_TOKEN", "")
    if (!nzchar(token)) {
      add_log("❌ No API token provided")
      update_progress(stage = "idle", stage_message = "Missing API token")
      shinyjs::enable("run")
      return()
    }
    
    out_lqas <- safe_dir_create(input$out_lqas)
    out_im <- safe_dir_create(input$out_im)
    
    update_progress(stage = "checking", stage_message = "Checking for updates...", total = nrow(jobs))
    
    sync_path <- input$sync_state_file
    state_dt <- load_sync_state(sync_path)
    
    add_log(sprintf("🚀 Starting %d jobs...", nrow(jobs)))
    add_log(sprintf("📁 Output: LQAS='%s', IM='%s'", out_lqas, out_im))
    
    if (input$run_mode == "updated") {
      add_log("🔍 Checking for updates...")
      
      updates <- check_form_updates(
        jobs$form_id, token,
        input$timeout_sec, input$retries, 1, 5
      )
      
      jobs_to_process <- data.table()
      for (i in 1:nrow(jobs)) {
        job <- jobs[i]
        prev_time <- state_dt[form_id == job$form_id, last_submission_time][1]
        latest_time <- updates[form_id == job$form_id, last_time][1]
        
        if (is.null(prev_time) || is.na(prev_time) ||
            is.null(latest_time) || is.na(latest_time) ||
            latest_time != prev_time) {
          jobs_to_process <- rbind(jobs_to_process, job)
        } else {
          progress$forms_skipped <- progress$forms_skipped + 1
          progress$processed_forms <- progress$processed_forms + 1
          add_log(sprintf("  ⏭️ Form %s is up to date", job$form_id))
        }
      }
      
      jobs <- jobs_to_process
      update_progress(total = nrow(jobs), processed = progress$processed_forms)
      
      if (nrow(jobs) == 0) {
        add_log("✅ All forms are up to date!")
        update_progress(stage = "complete", stage_message = "All forms are up to date")
        shinyjs::enable("run")
        return()
      }
      
      add_log(sprintf("📥 Will fetch %d forms", nrow(jobs)))
    }
    
    update_progress(stage = "fetching")
    
    for (i in 1:nrow(jobs)) {
      job <- jobs[i]
      progress$current_form_rows <- 0
      
      current_form_str <- sprintf("%s | %s", job$country_std, job$dataset)
      update_progress(
        current_form = current_form_str,
        current_id = job$form_id,
        stage_message = sprintf("Fetching form %d (%d of %d)", job$form_id, i, nrow(jobs))
      )
      
      add_log(sprintf("\n➡️ [%d/%d] %s | %s | Form %s",
                      i, nrow(jobs), job$country_std, job$dataset, job$form_id))
      
      form_progress <- function(page, rows_fetched, estimated_total = NULL, message) {
        overall_progress <- ((i - 1) / nrow(jobs)) * 100
        progress$current_form_rows <- rows_fetched
        
        update_progress(stage_message = sprintf("Form %d/%d | %s", i, nrow(jobs), message))
        
        session$sendCustomMessage("update-form-progress", list(
          form_id = job$form_id,
          page = page,
          rows_fetched = rows_fetched,
          estimated_total = estimated_total,
          message = message,
          overall_progress = overall_progress
        ))
      }
      
      result <- fetch_form_all_fast(
        form_id = job$form_id,
        token = token,
        page_size = input$page_size,
        sep = input$sep,
        timeout_sec = input$timeout_sec,
        retries = input$retries,
        pause_min = 1,
        pause_cap = 10,
        query_json = NULL,
        progress_callback = form_progress
      )
      
      update_progress(stage = "processing",
                      stage_message = sprintf("Processing %d rows from form %d...", length(result$rows), job$form_id))
      
      dt <- rows_to_dt_fast(result$rows)
      
      if (nrow(dt) == 0) {
        add_log("⚠️ No data returned")
        progress$forms_error <- progress$forms_error + 1
        progress$processed_forms <- progress$processed_forms + 1
        update_progress(processed = progress$processed_forms, error = progress$forms_error)
        next
      }
      
      update_progress(rows = nrow(dt))
      add_log(sprintf("📊 Fetched %d rows, %d columns", nrow(dt), ncol(dt)))
      
      if (input$gps_split) {
        dt <- split_gps(dt, "GPS_hh", "_GPS_hh")
        dt <- split_gps(dt, "GPS_hh_end", "_GPS_hh_end")
        add_log("📍 Split GPS columns")
      }
      
      dt <- dedup_ona_fast(dt)
      add_log(sprintf("🎯 After dedup: %d rows", nrow(dt)))
      
      is_im <- "Type_Monitoring" %in% names(dt)
      out_path <- file.path(
        if (is_im) out_im else out_lqas,
        sprintf("%s_%s_%s.%s", job$country_std, job$dataset, job$form_id, tolower(input$format))
      )
      
      update_progress(stage = "saving", stage_message = sprintf("Saving to %s", basename(out_path)))
      
      tryCatch({
        write_output_fast(dt, out_path, input$format)
        add_log(sprintf("💾 Saved to: %s", basename(out_path)))
        
        progress$forms_success <- progress$forms_success + 1
        
        rv$manifest <- rbind(rv$manifest, data.table(
          timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          country = job$country_std,
          dataset = job$dataset,
          form_id = job$form_id,
          rows = nrow(dt),
          cols = ncol(dt),
          file = basename(out_path),
          status = "SUCCESS"
        ))
        
        if (input$run_mode == "updated" && "_submission_time" %in% names(dt)) {
          new_time <- max(dt[["_submission_time"]], na.rm = TRUE)
          if (!is.na(new_time)) {
            if (nrow(state_dt[form_id == job$form_id]) == 0) {
              state_dt <- rbind(state_dt, data.table(form_id = job$form_id, last_submission_time = as.character(new_time)))
            } else {
              state_dt[form_id == job$form_id, last_submission_time := as.character(new_time)]
            }
            save_sync_state(state_dt, sync_path)
          }
        }
        
        rv$last_dt <- dt
        
      }, error = function(e) {
        add_log(sprintf("❌ Error saving: %s", e$message))
        progress$forms_error <- progress$forms_error + 1
        
        rv$manifest <- rbind(rv$manifest, data.table(
          timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          country = job$country_std,
          dataset = job$dataset,
          form_id = job$form_id,
          rows = nrow(dt),
          cols = ncol(dt),
          file = "",
          status = paste("ERROR:", e$message)
        ))
      })
      
      progress$processed_forms <- progress$processed_forms + 1
      update_progress(stage = "fetching",
                      processed = progress$processed_forms,
                      success = progress$forms_success,
                      error = progress$forms_error)
      
      session$sendCustomMessage("clear-form-progress", list())
      if (i < nrow(jobs)) Sys.sleep(1)
    }
    
    update_progress(stage = "complete",
                    stage_message = sprintf("Completed! Success: %d, Skipped: %d, Errors: %d",
                                            progress$forms_success, progress$forms_skipped, progress$forms_error))
    progress$remaining <- 0
    
    add_log("\n✅ ALL DONE!")
    add_log(sprintf("📊 Success: %d, Skipped: %d, Errors: %d",
                    progress$forms_success, progress$forms_skipped, progress$forms_error))
    add_log(sprintf("📈 Total rows fetched: %s", format(progress$total_rows, big.mark = ",")))
    
    session$sendCustomMessage("clear-form-progress", list())
    shinyjs::enable("run")
  })
}

shinyApp(ui, server)