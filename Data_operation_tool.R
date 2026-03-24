# ============================================================
# WHO AFRO - ONA Data Fetcher + AFRO LQAS Repository Builder
# ============================================================
# ✅ NEW tab: "Repository Builder (AFRO LQAS)"
# ✅ Workflow progress stages:
#    1) Row cleaning + district aggregation (per file) 0–60%
#    2) post_script_1 (combine)                         70%
#    3) post_script_2 (geonames + AFRO_LQAS_data_c.csv)  80%
#    4) Build District Store (analytics + fuzzy)         90%
#    5) post_script_3 (prepare dashboard inputs)         96–100%
#
# ✅ FIXED: No cur_column() in repo builder (works on older dplyr)
# ✅ FIXED: dynamic Count_HH indices (no hard-coded 1:10)
# ✅ FIXED: missing libraries (readxl, qs, stringdist, lubridate, purrr, rlang, tidyr)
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

# ============================================================
# ✅ Repository Builder utilities
# ============================================================
repo_require <- function(pkgs) {
  for (p in pkgs) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Missing package: ", p, ". Please install it (install.packages('", p, "')).")
    }
  }
}

repo_run_post_script <- function(script_path, log_fn) {
  if (!file.exists(script_path)) stop("❌ Post script not found: ", script_path)
  log_fn(paste0("▶️ Running post script: ", script_path))
  ok <- tryCatch(
    withCallingHandlers(
      {
        sys.source(script_path, envir = globalenv())
        TRUE
      },
      message = function(m) {
        txt <- conditionMessage(m)
        if (grepl("Column specification", txt, fixed = TRUE) ||
            grepl("Use `spec\\(\\)`", txt) ||
            grepl("Delimiter:", txt) ||
            grepl("Rows: \\d+ Columns:", txt) ||
            grepl("New names:", txt, fixed = TRUE)) {
          invokeRestart("muffleMessage")
        }
      },
      warning = function(w) {
        txt <- conditionMessage(w)
        if (grepl("One or more parsing issues", txt, fixed = TRUE)) {
          log_fn(paste0("⚠️ Parsing issues detected in: ", basename(script_path)))
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(e) {
      log_fn(paste0("❌ Post script failed: ", basename(script_path), " | ", e$message))
      FALSE
    }
  )
  if (isTRUE(ok)) log_fn(paste0("✅ Finished: ", basename(script_path)))
  ok
}

# ---- dynamic HH index detection
get_hh_indices <- function(df) {
  sex_cols <- grep("^Count_HH\\[\\d+\\]/Sex_Child$", names(df), value = TRUE)
  fm_cols  <- grep("^Count_HH\\[\\d+\\]/FM_Child$",  names(df), value = TRUE)
  
  sex_idx <- stringr::str_match(sex_cols, "^Count_HH\\[(\\d+)\\]/Sex_Child$")[,2]
  fm_idx  <- stringr::str_match(fm_cols,  "^Count_HH\\[(\\d+)\\]/FM_Child$")[,2]
  
  idx <- intersect(stats::na.omit(sex_idx), stats::na.omit(fm_idx))
  idx <- sort(unique(as.integer(idx)))
  idx
}

# ---- female vaccinated (NO cur_column)
add_fv_cols_no_cur_column <- function(df) {
  idx <- get_hh_indices(df)
  
  if (length(idx) == 0) {
    df$female_vaccinated <- NA_real_
    df$male_vaccinated   <- if ("total_vaccinated" %in% names(df)) df$total_vaccinated else NA_real_
    return(df)
  }
  
  for (ii in idx) {
    s_col <- sprintf("Count_HH[%d]/Sex_Child", ii)
    f_col <- sprintf("Count_HH[%d]/FM_Child",  ii)
    fv_col <- sprintf("FV%d", ii)
    
    df[[fv_col]] <- ifelse(
      !is.na(df[[s_col]]) & !is.na(df[[f_col]]) & ((df[[s_col]] + df[[f_col]]) >= 2),
      1, 0
    )
  }
  
  fv_cols <- grep("^FV\\d+$", names(df), value = TRUE)
  df$female_vaccinated <- if (length(fv_cols) > 0) rowSums(df[, fv_cols, drop = FALSE], na.rm = TRUE) else NA_real_
  df$male_vaccinated   <- if ("total_vaccinated" %in% names(df)) (df$total_vaccinated - df$female_vaccinated) else NA_real_
  df
}

# ---- build district store (same design you requested)
repo_build_district_store <- function(afro_clean_csv, dashboard_input_dir, log_fn) {
  repo_require(c("readr", "dplyr", "tibble", "purrr", "stringr", "lubridate", "stringdist", "qs"))
  
  perf_levels <- c("high", "moderate", "poor", "very poor")
  normalize_perf <- function(x) {
    x <- tolower(trimws(as.character(x)))
    dplyr::case_when(
      x %in% c("verypoor", "very_poor", "very-poor") ~ "very poor",
      TRUE ~ x
    )
  }
  
  build_district_store <- function(df) {
    date_cols <- intersect(c("round_start_date", "lqas_start_date", "lqas_end_date"), names(df))
    if (length(date_cols) > 0) df <- df %>% dplyr::mutate(dplyr::across(dplyr::all_of(date_cols), as.Date))
    
    df <- df %>%
      dplyr::mutate(
        district_id = paste(country_code, province, district, sep = "|"),
        round_id = dplyr::if_else(
          "rnd_distinct" %in% names(df),
          as.character(rnd_distinct),
          paste(country_code, province, district, response, roundNumber, sep = "|")
        )
      )
    
    r_cols    <- grep("^r_",    names(df), value = TRUE)
    prct_cols <- grep("^prct_", names(df), value = TRUE)
    
    districts_tbl <- df %>%
      dplyr::group_by(district_id, AFRO_block, country_code, country, province, district) %>%
      dplyr::summarise(
        rounds = list(
          df %>%
            dplyr::arrange(round_start_date, lqas_start_date) %>%
            dplyr::transmute(
              round_id,
              response, vaccine.type, roundNumber, year,
              numbercluster,
              round_start_date, lqas_start_date, lqas_end_date,
              male_sampled, female_sampled, total_sampled,
              male_vaccinated, female_vaccinated, total_vaccinated,
              total_missed,
              status, performance,
              coverage = ifelse(total_sampled > 0, total_vaccinated / total_sampled, NA_real_),
              reasons_counts = purrr::pmap(dplyr::select(., dplyr::all_of(r_cols)), ~ list(...)),
              reasons_prct   = purrr::pmap(dplyr::select(., dplyr::all_of(prct_cols)), ~ list(...))
            )
        ),
        .groups = "drop"
      )
    
    districts <- purrr::pmap(districts_tbl, function(district_id, AFRO_block, country_code, country, province, district, rounds) {
      list(
        id = district_id,
        location = list(
          AFRO_block   = AFRO_block,
          country_code = country_code,
          country      = country,
          province     = province,
          district     = district
        ),
        rounds = rounds[[1]]
      )
    })
    names(districts) <- districts_tbl$district_id
    
    idx_country <- split(names(districts), vapply(districts, function(x) x$location$country_code, character(1)))
    idx_block   <- split(names(districts), vapply(districts, function(x) x$location$AFRO_block, character(1)))
    
    round_index <- list()
    for (did in names(districts)) {
      rr <- districts[[did]]$rounds
      for (k in seq_along(rr$round_id)) {
        round_index[[ rr$round_id[[k]] ]] <- list(district_id = did, row = k)
      }
    }
    
    list(
      meta = list(n_districts = length(districts), built_at = Sys.time()),
      districts = districts,
      index = list(by_country = idx_country, by_block = idx_block, by_round_id = round_index)
    )
  }
  
  build_store_analytics <- function(store) {
    dids <- names(store$districts)
    
    perf_stats <- purrr::map_dfr(dids, function(did) {
      obj <- store$districts[[did]]
      rr  <- obj$rounds
      p <- normalize_perf(rr$performance)
      p <- p[!is.na(p) & p != ""]
      tab <- table(factor(p, levels = perf_levels))
      
      tibble::tibble(
        district_id = did,
        AFRO_block = obj$location$AFRO_block,
        country_code = obj$location$country_code,
        country = obj$location$country,
        province = obj$location$province,
        district = obj$location$district,
        n_rounds = length(p),
        n_high = as.integer(tab["high"]),
        n_moderate = as.integer(tab["moderate"]),
        n_poor = as.integer(tab["poor"]),
        n_very_poor = as.integer(tab["very poor"]),
        ever_high = as.integer(tab["high"]) > 0,
        never_high = as.integer(tab["high"]) == 0 && length(p) > 0,
        always_high = length(p) > 0 && all(p == "high")
      )
    })
    
    store$analytics <- list(perf_stats = perf_stats, built_at = Sys.time())
    store
  }
  
  build_fuzzy_index <- function(store) {
    dids <- names(store$districts)
    df <- purrr::map_dfr(dids, function(did) {
      loc <- store$districts[[did]]$location
      tibble::tibble(
        district_id = did,
        AFRO_block   = as.character(loc$AFRO_block),
        country_code = as.character(loc$country_code),
        province     = as.character(loc$province),
        district     = as.character(loc$district),
        key = paste(loc$country_code, loc$province, loc$district, sep = " ")
      )
    })
    
    norm <- function(s) {
      s %>%
        stringr::str_to_lower() %>%
        stringr::str_replace_all("[^a-z0-9]+", " ") %>%
        stringr::str_squish()
    }
    
    df <- df %>%
      dplyr::mutate(
        key_norm = norm(key),
        province_norm = norm(province),
        district_norm = norm(district)
      )
    
    list(table = df, norm_fn = norm)
  }
  
  if (!file.exists(afro_clean_csv)) {
    log_fn(paste0("⚠️ AFRO cleaned CSV not found: ", afro_clean_csv))
    return(FALSE)
  }
  
  log_fn(paste0("🧱 Building District Store from: ", afro_clean_csv))
  df <- readr::read_csv(afro_clean_csv, show_col_types = FALSE)
  if (nrow(df) == 0) {
    log_fn(paste0("⚠️ AFRO cleaned CSV is empty: ", afro_clean_csv))
    return(FALSE)
  }
  
  store <- build_district_store(df)
  store <- build_store_analytics(store)
  store$fuzzy <- build_fuzzy_index(store)
  
  if (!dir.exists(dashboard_input_dir)) dir.create(dashboard_input_dir, recursive = TRUE)
  out_rds <- file.path(dashboard_input_dir, "AFRO_LQAS_district_store.rds")
  out_qs  <- file.path(dashboard_input_dir, "AFRO_LQAS_district_store.qs")
  
  saveRDS(store, out_rds)
  qs::qsave(store, out_qs)
  
  log_fn("✅ District Store saved:")
  log_fn(paste0("   - ", out_rds))
  log_fn(paste0("   - ", out_qs))
  TRUE
}

# ============================================================
# UI (shared styles + NEW tab/panel for Repository Builder)
# ============================================================
ui <- fluidPage(
  shinyjs::useShinyjs(),
  
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap"),
    
    tags$style(HTML("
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
      html, body{
        height: 100% !important;
        background: var(--bg) !important;
        color: var(--text) !important;
        font-family: Inter, system-ui, -apple-system, Segoe UI, Roboto, Arial, sans-serif !important;
      }
      .container-fluid{ max-width: 1260px; }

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

      .form-control, input.form-control, textarea.form-control{
        background: rgba(255,255,255,0.92) !important;
        color: rgba(0,0,0,0.85) !important;
        border: 1px solid rgba(0,0,0,0.10) !important;
        border-radius: 12px !important;
      }
      html.dark .form-control, html.dark input.form-control, html.dark textarea.form-control{
        color: rgba(255,255,255,0.92) !important;
        background: rgba(255,255,255,0.08) !important;
        border: 1px solid rgba(255,255,255,0.16) !important;
      }

      .btn{ border-radius: 12px !important; font-weight: 900; }
      .btn-primary{
        background: linear-gradient(135deg, rgba(47,107,255,0.95), rgba(140,82,255,0.85)) !important;
        border: 0 !important;
        box-shadow: 0 10px 25px rgba(47,107,255,0.22);
      }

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

      .progress-panel{
        background: var(--panel) !important;
        border-radius: var(--radius);
        padding: 18px;
        margin-bottom: 16px;
        border: 1px solid var(--border) !important;
        box-shadow: var(--shadow2);
      }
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
      Shiny.addCustomMessageHandler('toggle-theme', function(data){
        if(data.dark){
          document.documentElement.classList.add('dark');
          document.body.classList.add('dark');
        } else {
          document.documentElement.classList.remove('dark');
          document.body.classList.remove('dark');
        }
      });

      Shiny.addCustomMessageHandler('update-progress', function(data) {
        var progressBar = document.getElementById(data.id);
        if (progressBar) {
          progressBar.style.width = data.value + '%';
          progressBar.textContent = data.text;
          progressBar.setAttribute('aria-valuenow', data.value);
        }
      });

      Shiny.addCustomMessageHandler('log-scroll', function(data){
        var el = document.getElementById(data.id);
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
          actionButton("clear_log", "Clear fetch log", width = "100%"),
          br(), br(),
          downloadButton("download_manifest", "Download manifest", width = "100%")
      )
    ),
    
    mainPanel(
      width = 8,
      
      tabsetPanel(
        id = "main_tabs",
        type = "pills",
        
        tabPanel(
          "ONA Fetcher",
          value = "tab_fetch",
          
          div(class = "progress-panel",
              h4("Live Progress Dashboard", style = "margin-top: 0;"),
              uiOutput("stage_badge"),
              
              div(class = "progress",
                  div(id = "main_progress_fetch", class = "progress-bar progress-bar-striped active",
                      style = "width: 0%; min-width: 2em; background: linear-gradient(90deg, rgba(35,196,131,0.95), rgba(47,107,255,0.90));",
                      "0%")
              ),
              
              uiOutput("current_job"),
              
              div(class = "stats-grid",
                  div(class = "stat-card", div(class = "stat-label", "Total Forms"),     div(class = "stat-value", textOutput("total_forms", inline = TRUE))),
                  div(class = "stat-card", div(class = "stat-label", "Processed"),       div(class = "stat-value", textOutput("processed_forms", inline = TRUE))),
                  div(class = "stat-card", div(class = "stat-label", "Successful"),      div(class = "stat-value", textOutput("forms_success", inline = TRUE))),
                  div(class = "stat-card", div(class = "stat-label", "Skipped"),         div(class = "stat-value", textOutput("forms_skipped", inline = TRUE))),
                  div(class = "stat-card", div(class = "stat-label", "Errors"),          div(class = "stat-value", textOutput("forms_error", inline = TRUE))),
                  div(class = "stat-card", div(class = "stat-label", "Rows Fetched"),    div(class = "stat-value", textOutput("total_rows", inline = TRUE))),
                  div(class = "stat-card", div(class = "stat-label", "Elapsed"),         div(class = "stat-value", textOutput("elapsed_time", inline = TRUE))),
                  div(class = "stat-card", div(class = "stat-label", "Remaining"),       div(class = "stat-value", textOutput("est_remaining", inline = TRUE)))
              ),
              
              uiOutput("stage_message")
          ),
          
          h4("Jobs to process:"),
          DTOutput("resolved_tbl_dt"),
          hr(),
          h4("Fetch Log:"),
          div(id = "log_fetch", class = "log-box", textOutput("log", inline = FALSE)),
          hr(),
          h4("Latest Data Preview:"),
          DTOutput("preview")
        ),
        
        # ============================================================
        # ✅ NEW PANEL: Repository Builder (AFRO LQAS)
        # ============================================================
        tabPanel(
          "Repository Builder (AFRO LQAS)",
          value = "tab_repo",
          
          sidebarLayout(
            sidebarPanel(
              width = 4,
              
              div(class = "ui-card",
                  h5("Workflow Inputs"),
                  textInput("repo_input_dir", "Raw LQAS folder (PADACORD/LQAS)", value = "C:/Users/TOURE/Documents/PADACORD/LQAS/"),
                  textInput("repo_level1_dir", "Level1 output folder", value = "C:/Users/TOURE/Mes documents/REPOSITORIES/LQAS_raw_data/LQAS_level1/"),
                  textInput("repo_afro_clean_csv", "Canonical AFRO cleaned CSV", value = "C:/Users/TOURE/Documents/REPOSITORIES/input/AFRO_LQAS_data_c.csv"),
                  textInput("repo_dashboard_input_dir", "Dashboard input folder", value = "C:/Users/TOURE/Documents/AFRO-SIA_Dashboard/input")
              ),
              
              div(class = "ui-card",
                  h5("Special cases"),
                  textInput("repo_script_272", "Script for Form 272 (Nigeria LQAS)", value = "C:/Users/TOURE/Documents/PADACORD/clean version/NIE_LQAS_data cleaning_aggregation_vf.R"),
                  textInput("repo_script_ng_csv", "Script for Nigeria CSV special", value = "C:/Users/TOURE/Documents/PADACORD/clean version/NIE_LQAS_cleaning_vi.R"),
                  textInput("repo_nigeria_csv_target", "Nigeria CSV target", value = "C:/Users/TOURE/Documents/PADACORD/LQAS/Nigeria_LQAS_int_oct_2025.csv")
              ),
              
              div(class = "ui-card",
                  h5("Post scripts"),
                  textInput("repo_post1", "post_script_1 (combine)", value = "C:/Users/TOURE/Documents/PADACORD/clean version/Combine_lqas_all_ctries.R"),
                  textInput("repo_post2", "post_script_2 (geonames cleaning)", value = "C:/Users/TOURE/Documents/PADACORD/clean version/AFRO_LQAS_geoname_cleaning.R"),
                  textInput("repo_post3", "post_script_3 (prepare dashboard inputs)", value = "C:/Users/TOURE/Documents/PADACORD/clean version/prepare_dashboard_inputs.R")
              ),
              
              div(class = "ui-card",
                  h5("Run mode"),
                  checkboxInput("repo_force_full", "Force full rebuild (reprocess ALL files)", value = FALSE),
                  actionButton("repo_run", "BUILD / UPDATE REPOSITORY", class = "btn-primary btn-lg", width = "100%"),
                  br(), br(),
                  actionButton("repo_clear_log", "Clear repo log", width = "100%")
              ),
              
              tags$div(class = "small-note",
                       "Tip: the builder runs row cleaning → post_script_1 → post_script_2 → District Store → post_script_3.")
            ),
            
            mainPanel(
              width = 8,
              
              div(class = "progress-panel",
                  h4("Repository Builder Progress", style = "margin-top: 0;"),
                  uiOutput("repo_stage_badge"),
                  
                  div(class = "progress",
                      div(id = "main_progress_repo", class = "progress-bar progress-bar-striped active",
                          style = "width: 0%; min-width: 2em; background: linear-gradient(90deg, rgba(255,204,102,0.95), rgba(47,107,255,0.90));",
                          "0%")
                  ),
                  
                  uiOutput("repo_current_job"),
                  
                  div(class = "stats-grid",
                      div(class = "stat-card", div(class = "stat-label", "Total Files"),      div(class = "stat-value", textOutput("repo_total_files", inline = TRUE))),
                      div(class = "stat-card", div(class = "stat-label", "Processed Files"),  div(class = "stat-value", textOutput("repo_processed_files", inline = TRUE))),
                      div(class = "stat-card", div(class = "stat-label", "Post Steps OK"),     div(class = "stat-value", textOutput("repo_post_ok", inline = TRUE))),
                      div(class = "stat-card", div(class = "stat-label", "Errors"),           div(class = "stat-value", textOutput("repo_errors", inline = TRUE)))
                  ),
                  
                  uiOutput("repo_stage_message")
              ),
              
              h4("Repo Log:"),
              div(id = "log_repo", class = "log-box", textOutput("repo_log", inline = FALSE)),
              hr(),
              h4("AFRO_LQAS_data_c.csv Preview (if exists):"),
              DTOutput("repo_preview"),
              hr(),
              h4("District Store Summary (if exists):"),
              verbatimTextOutput("repo_store_summary")
            )
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------
# Server
# ------------------------------------------------------------
server <- function(input, output, session) {
  
  # ---- Theme toggle (single truth: html.dark)
  observeEvent(input$dark_mode, {
    session$sendCustomMessage("toggle-theme", list(dark = isTRUE(input$dark_mode)))
  }, ignoreInit = FALSE)
  
  # ============================================================
  # Fetcher reactive values
  # ============================================================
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
        id = "main_progress_fetch",
        value = progress_value,
        text = paste0(progress_value, "%")
      ))
    }
  }
  
  add_log <- function(line) {
    rv$log_lines <- c(rv$log_lines, sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), line))
    if (length(rv$log_lines) > 250) rv$log_lines <- tail(rv$log_lines, 250)
    session$sendCustomMessage("log-scroll", list(id = "log_fetch"))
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
    div(class = "stage-message", "ℹ️ ", progress$stage_message)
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
    session$sendCustomMessage("update-progress", list(id="main_progress_fetch", value=0, text="0%"))
    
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
        progress$current_form_rows <- rows_fetched
        update_progress(stage_message = sprintf("Form %d/%d | %s", i, nrow(jobs), message))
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
      })
      
      progress$processed_forms <- progress$processed_forms + 1
      update_progress(stage = "fetching",
                      processed = progress$processed_forms,
                      success = progress$forms_success,
                      error = progress$forms_error)
      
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
    
    shinyjs::enable("run")
  })
  
  # ============================================================
  # ✅ Repository Builder state + progress wiring
  # ============================================================
  repo <- reactiveValues(
    log_lines = character(),
    stage = "idle",
    stage_message = "",
    current_job = "",
    total_files = 0,
    processed_files = 0,
    post_ok = 0,
    errors = 0,
    update_trigger = 0
  )
  
  repo_log <- function(line) {
    repo$log_lines <- c(repo$log_lines, sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), line))
    if (length(repo$log_lines) > 400) repo$log_lines <- tail(repo$log_lines, 400)
    repo$update_trigger <- repo$update_trigger + 1
    session$sendCustomMessage("log-scroll", list(id = "log_repo"))
  }
  
  repo_set_progress <- function(pct, text = NULL) {
    session$sendCustomMessage("update-progress", list(
      id = "main_progress_repo",
      value = max(0, min(100, round(pct))),
      text = text %||% paste0(round(pct), "%")
    ))
  }
  
  output$repo_log <- renderText({ repo$update_trigger; paste(repo$log_lines, collapse = "\n") })
  observeEvent(input$repo_clear_log, { repo$log_lines <- character(); repo$update_trigger <- repo$update_trigger + 1 })
  
  output$repo_stage_badge <- renderUI({
    stage_names <- c(
      "idle" = "IDLE",
      "cleaning" = "ROW CLEANING + DISTRICT AGGREGATION",
      "post1" = "COMBINING ALL COUNTRIES",
      "post2" = "STANDARDIZING PROVINCE/DISTRICT NAMES",
      "store" = "BUILDING DISTRICT STORE",
      "post3" = "PREPARING DASHBOARD INPUTS",
      "complete" = "COMPLETE"
    )
    div(class = "stage-badge", stage_names[repo$stage] %||% repo$stage)
  })
  
  output$repo_current_job <- renderUI({
    req(repo$stage != "idle", repo$current_job != "")
    div(class = "current-job", strong("🔧 CURRENT: "), repo$current_job)
  })
  
  output$repo_stage_message <- renderUI({
    req(repo$stage_message != "")
    div(class = "stage-message", "ℹ️ ", repo$stage_message)
  })
  
  output$repo_total_files <- renderText({ repo$update_trigger; repo$total_files })
  output$repo_processed_files <- renderText({ repo$update_trigger; repo$processed_files })
  output$repo_post_ok <- renderText({ repo$update_trigger; repo$post_ok })
  output$repo_errors <- renderText({ repo$update_trigger; repo$errors })
  
  output$repo_preview <- renderDT({
    repo$update_trigger
    f <- input$repo_afro_clean_csv
    if (!nzchar(f) || !file.exists(f)) return(NULL)
    if (!requireNamespace("readr", quietly = TRUE)) return(NULL)
    dt <- tryCatch(readr::read_csv(f, show_col_types = FALSE), error = function(e) NULL)
    if (is.null(dt) || nrow(dt) == 0) return(NULL)
    datatable(head(as.data.frame(dt), 25), options = list(scrollX = TRUE, pageLength = 8, dom = "tip"), rownames = FALSE)
  })
  
  output$repo_store_summary <- renderText({
    repo$update_trigger
    f <- file.path(input$repo_dashboard_input_dir, "AFRO_LQAS_district_store.qs")
    if (!file.exists(f)) return("No district store found yet.")
    if (!requireNamespace("qs", quietly = TRUE)) return("District store exists, but package 'qs' is missing.")
    store <- tryCatch(qs::qread(f), error = function(e) NULL)
    if (is.null(store)) return("District store exists, but could not be read.")
    paste0(
      "Store built_at: ", as.character(store$meta$built_at), "\n",
      "N districts: ", store$meta$n_districts, "\n",
      "Indexes: by_country=", length(store$index$by_country), ", by_block=", length(store$index$by_block), "\n",
      "Analytics perf_stats rows: ", if (!is.null(store$analytics$perf_stats)) nrow(store$analytics$perf_stats) else 0
    )
  })
  
  observeEvent(input$repo_run, {
    shinyjs::disable("repo_run")
    
    # packages needed for repo build
    repo_require(c("readr","dplyr","lubridate","stringr","tidyr","tibble","purrr","rlang","qs","stringdist","tools","readxl"))
    
    # reset state
    repo$stage <- "cleaning"
    repo$stage_message <- "Initializing repository build..."
    repo$current_job <- ""
    repo$total_files <- 0
    repo$processed_files <- 0
    repo$post_ok <- 0
    repo$errors <- 0
    repo$update_trigger <- repo$update_trigger + 1
    repo_set_progress(0, "0%")
    
    # inputs
    input_dir <- input$repo_input_dir
    level1_dir <- input$repo_level1_dir
    afro_clean_csv <- input$repo_afro_clean_csv
    dashboard_input_dir <- input$repo_dashboard_input_dir
    
    if (!dir.exists(input_dir)) {
      repo_log(paste0("❌ Raw input directory not found: ", input_dir))
      repo$errors <- repo$errors + 1
      repo$stage <- "idle"
      shinyjs::enable("repo_run")
      return()
    }
    if (!dir.exists(level1_dir)) dir.create(level1_dir, recursive = TRUE, showWarnings = FALSE)
    
    files <- list.files(input_dir, pattern = "\\.(rds|qs|csv|xlsx)$", full.names = TRUE)
    if (file.exists(input$repo_nigeria_csv_target) && !input$repo_nigeria_csv_target %in% files) {
      files <- unique(c(files, input$repo_nigeria_csv_target))
    }
    repo$total_files <- length(files)
    repo$update_trigger <- repo$update_trigger + 1
    
    if (length(files) == 0) {
      repo_log(paste0("⚠️ No compatible files found in: ", input_dir))
    } else {
      repo_log(paste0("📁 Found ", length(files), " files. Starting cleaning + aggregation..."))
    }
    
    # helpers (same as your pipeline)
    rename_repetitive_columns <- function(data) {
      pattern <- "^Count_HH\\[\\d+\\]/Count_HH/"
      new_columns <- sapply(colnames(data), function(col) {
        if (grepl(pattern, col)) gsub("Count_HH/", "", col) else col
      })
      colnames(data) <- new_columns
      data
    }
    
    apply_custom_rules <- function(data, file_name) {
      if (startsWith(file_name, "3583")) data <- data %>% dplyr::mutate(Country = "GHA")
      if (startsWith(file_name, "8834")) data <- data %>% dplyr::mutate(Region = District, District = District)
      if (startsWith(file_name, "4351")) data <- data %>% dplyr::mutate(District = district)
      data
    }
    
    standardize_yes_no <- function(x) {
      dplyr::case_when(
        x %in% c("Yes", "YES", "yes", "Y") ~ 1,
        x %in% c("No", "NO", "no", "N") ~ 0,
        TRUE ~ NA_real_
      )
    }
    standardize_informed_sia <- function(x) {
      dplyr::case_when(
        x %in% c("Y", "1") ~ 1,
        x %in% c("N", "0") ~ 0,
        TRUE ~ NA_real_
      )
    }
    
    update_fm_child_dynamic <- function(AC) {
      idx_from_any <- names(AC) |>
        stringr::str_match("^Count_HH\\[(\\d+)\\]/FM_Child(R|L)?$") |>
        (\(m) m[, 2])() |>
        stats::na.omit() |>
        unique() |>
        as.integer() |>
        sort()
      
      if (length(idx_from_any) == 0) return(AC)
      has_R <- any(stringr::str_detect(names(AC), "^Count_HH\\[\\d+\\]/FM_ChildR$"))
      has_L <- any(stringr::str_detect(names(AC), "^Count_HH\\[\\d+\\]/FM_ChildL$"))
      if (!(has_R && has_L)) return(AC)
      
      mutate_list <- list()
      for (ii in idx_from_any) {
        col_FM <- sprintf("Count_HH[%d]/FM_Child",  ii)
        col_R  <- sprintf("Count_HH[%d]/FM_ChildR", ii)
        col_L  <- sprintf("Count_HH[%d]/FM_ChildL", ii)
        if (!(col_R %in% names(AC) && col_L %in% names(AC))) next
        
        if (col_FM %in% names(AC)) {
          mutate_list[[col_FM]] <- rlang::expr(ifelse((!!rlang::sym(col_R) + !!rlang::sym(col_L)) >= 1 | !!rlang::sym(col_FM) == 1, 1, 0))
        } else {
          mutate_list[[col_FM]] <- rlang::expr(ifelse((!!rlang::sym(col_R) + !!rlang::sym(col_L)) >= 1, 1, 0))
        }
      }
      if (length(mutate_list) == 0) return(AC)
      dplyr::mutate(AC, !!!mutate_list)
    }
    
    # stage 1: per-file processing (0..60%)
    if (length(files) > 0) {
      for (i in seq_along(files)) {
        
        # if not force_full and output exists => skip (fast)
        f <- files[[i]]
        file_name <- basename(f)
        base_name <- tools::file_path_sans_ext(file_name)
        out_file <- file.path(level1_dir, paste0(base_name, ".csv"))
        
        repo$current_job <- paste0("Cleaning: ", file_name, " (", i, "/", length(files), ")")
        repo$stage_message <- "Row data cleaning and district aggregation..."
        repo$update_trigger <- repo$update_trigger + 1
        
        pct <- (i - 1) / max(1, length(files)) * 60
        repo_set_progress(pct, paste0(round(pct), "%"))
        
        if (!isTRUE(input$repo_force_full) && file.exists(out_file)) {
          repo_log(paste0("⏭️ Skipped (Level1 exists): ", file_name))
          repo$processed_files <- repo$processed_files + 1
          repo$update_trigger <- repo$update_trigger + 1
          next
        }
        
        repo_log(paste0("➡️ [", i, "/", length(files), "] ", file_name))
        
        # SPECIAL CASE #1: 272.rds
        if (identical(file_name, "272.rds") || identical(base_name, "272")) {
          if (!file.exists(input$repo_script_272)) {
            repo_log(paste0("❌ Special script missing for 272: ", input$repo_script_272))
            repo$errors <- repo$errors + 1
            repo$processed_files <- repo$processed_files + 1
            next
          }
          repo_log(paste0("🧩 Special-case: 272 detected -> running: ", basename(input$repo_script_272)))
          ok <- tryCatch({ sys.source(input$repo_script_272, envir = globalenv()); TRUE },
                         error = function(e){ repo_log(paste0("❌ 272 script failed: ", e$message)); FALSE })
          if (!isTRUE(ok)) repo$errors <- repo$errors + 1
          repo$processed_files <- repo$processed_files + 1
          repo$update_trigger <- repo$update_trigger + 1
          next
        }
        
        # SPECIAL CASE #2: Nigeria CSV target
        if (normalizePath(f, winslash = "/", mustWork = FALSE) ==
            normalizePath(input$repo_nigeria_csv_target, winslash = "/", mustWork = FALSE)) {
          if (!file.exists(input$repo_script_ng_csv)) {
            repo_log(paste0("❌ Special Nigeria script missing: ", input$repo_script_ng_csv))
            repo$errors <- repo$errors + 1
            repo$processed_files <- repo$processed_files + 1
            next
          }
          repo_log(paste0("🧩 Special-case: Nigeria target -> running: ", basename(input$repo_script_ng_csv)))
          ok <- tryCatch({ sys.source(input$repo_script_ng_csv, envir = globalenv()); TRUE },
                         error = function(e){ repo_log(paste0("❌ Nigeria script failed: ", e$message)); FALSE })
          if (!isTRUE(ok)) repo$errors <- repo$errors + 1
          repo$processed_files <- repo$processed_files + 1
          repo$update_trigger <- repo$update_trigger + 1
          next
        }
        
        # read file
        ext <- tools::file_ext(f)
        data <- tryCatch({
          switch(
            ext,
            "csv"  = readr::read_csv(f, show_col_types = FALSE),
            "xlsx" = readxl::read_excel(f),
            "rds"  = tryCatch(readr::read_rds(f), error = function(e) qs::qread(f)),
            "qs"   = qs::qread(f),
            stop("Unsupported type: ", ext)
          )
        }, error = function(e) {
          repo_log(paste0("❌ Failed to read: ", file_name, " | ", e$message))
          NULL
        })
        
        if (is.null(data) || nrow(data) == 0) {
          repo_log(paste0("⚠️ Empty / unreadable: ", file_name))
          repo$errors <- repo$errors + 1
          repo$processed_files <- repo$processed_files + 1
          repo$update_trigger <- repo$update_trigger + 1
          next
        }
        
        # cleaning steps
        AC <- data
        AC <- rename_repetitive_columns(AC)
        AC <- apply_custom_rules(AC, file_name)
        
        selected_columns <- c(
          "Response", "roundNumber", "Country", "Region", "District", "Date_of_LQAS",
          "_GPS_hh_latitude", "_GPS_hh_longitude", "_GPS_hh_altitude",
          grep("^Count_HH\\[\\d+\\]/(Sex_Child|FM_Child|FM_ChildR|FM_ChildL|Reason_Not_FM|Reason_NC_NFM|Reason_ABS_NFM|Care_Giver_Informed_SIA)$",
               names(AC), value = TRUE),
          "Count_HH_count", "Cluster"
        )
        selected_columns <- intersect(selected_columns, names(AC))
        AC <- dplyr::select(AC, dplyr::all_of(selected_columns))
        
        AC <- AC %>%
          dplyr::mutate(
            Country = toupper(Country),
            Region = toupper(Region),
            District = toupper(District)
          ) %>%
          dplyr::mutate(
            dplyr::across(stringr::str_subset(names(.), "^Count_HH\\[\\d+\\]/Sex_Child$"),
                          ~ ifelse(. == "F", 1, ifelse(. == "M", 0, .))),
            dplyr::across(stringr::str_subset(names(.), "^Count_HH\\[\\d+\\]/FM_Child$"), standardize_yes_no),
            dplyr::across(stringr::str_subset(names(.), "^Count_HH\\[\\d+\\]/FM_ChildR$"), standardize_yes_no),
            dplyr::across(stringr::str_subset(names(.), "^Count_HH\\[\\d+\\]/FM_ChildL$"), standardize_yes_no),
            dplyr::across(stringr::str_subset(names(.), "^Count_HH\\[\\d+\\]/Care_Giver_Informed_SIA$"), standardize_informed_sia)
          )
        
        AC <- update_fm_child_dynamic(AC)
        
        # reason flags
        AC <- AC %>%
          dplyr::mutate(
            dplyr::across(
              stringr::str_subset(names(.), "^Count_HH\\[\\d+\\]/Reason_Not_FM$"),
              .fns = list(
                House_not_visited = ~ as.numeric(. == "House_not_visited"),
                childabsent = ~ as.numeric(. == "childabsent"),
                Vaccinated_but_not_FM = ~ as.numeric(. == "Vaccinated_but_not_FM"),
                Non_Compliance = ~ as.numeric(. == "Non_Compliance"),
                Child_was_asleep = ~ as.numeric(. == "Child_was_asleep"),
                Child_is_a_visitor = ~ as.numeric(. == "Child_is_a_visitor")
              ),
              .names = "R_{.fn}_{col}"
            )
          ) %>%
          dplyr::mutate(dplyr::across(dplyr::starts_with("Count_"), ~ as.numeric(replace(., . %in% c(".", "NA", ""), NA))))
        
        # dynamic indices (no 1:10)
        hh_idx <- get_hh_indices(AC)
        sex_cols <- sprintf("Count_HH[%d]/Sex_Child", hh_idx)
        fm_cols  <- sprintf("Count_HH[%d]/FM_Child",  hh_idx)
        
        if (length(sex_cols) == 0 || length(fm_cols) == 0 || !"Count_HH_count" %in% names(AC)) {
          repo_log("⚠️ Missing expected Count_HH columns; skipping aggregation for this file.")
          repo$errors <- repo$errors + 1
          repo$processed_files <- repo$processed_files + 1
          repo$update_trigger <- repo$update_trigger + 1
          next
        }
        
        AF <- AC %>%
          dplyr::mutate(
            female_sampled = rowSums(dplyr::across(dplyr::all_of(sex_cols)), na.rm = TRUE),
            male_sampled = Count_HH_count - female_sampled,
            total_vaccinated = rowSums(dplyr::across(dplyr::all_of(fm_cols)), na.rm = TRUE),
            missed_child = Count_HH_count - total_vaccinated
          )
        
        AG <- add_fv_cols_no_cur_column(AF) %>%
          dplyr::mutate(dplyr::across(dplyr::starts_with("R_"), as.numeric))
        
        AS <- AG %>%
          dplyr::mutate(
            R_House_not_visited = rowSums(dplyr::across(stringr::str_subset(names(.), "^R_House_not_visited_Count_HH"), ~ tidyr::replace_na(., 0))),
            R_Vaccinated_but_not_FM = rowSums(dplyr::across(stringr::str_subset(names(.), "^R_Vaccinated_but_not_FM_Count_HH"), ~ tidyr::replace_na(., 0))),
            R_Non_Compliance = rowSums(dplyr::across(stringr::str_subset(names(.), "^R_Non_Compliance_Count_HH"), ~ tidyr::replace_na(., 0))),
            R_Child_was_asleep = rowSums(dplyr::across(stringr::str_subset(names(.), "^R_Child_was_asleep_Count_HH"), ~ tidyr::replace_na(., 0))),
            R_Child_is_a_visitor = rowSums(dplyr::across(stringr::str_subset(names(.), "^R_Child_is_a_visitor_Count_HH"), ~ tidyr::replace_na(., 0))),
            R_childabsent = rowSums(dplyr::across(stringr::str_subset(names(.), "^R_childabsent_Count_HH"), ~ tidyr::replace_na(., 0))),
            Care_Giver_Informed_SIA = rowSums(dplyr::across(stringr::str_subset(names(.), "^Count_HH\\[\\d+\\]/Care_Giver_Informed_SIA$"), ~ tidyr::replace_na(., 0)))
          )
        
        AQ <- AS %>%
          dplyr::select(
            Country, Region, District, Response, roundNumber, Date_of_LQAS,
            male_sampled, female_sampled,
            total_sampled = Count_HH_count,
            male_vaccinated, female_vaccinated, total_vaccinated, missed_child,
            R_Non_Compliance, R_House_not_visited, R_childabsent, R_Child_was_asleep,
            R_Child_is_a_visitor, R_Vaccinated_but_not_FM, Care_Giver_Informed_SIA,
            Cluster
          ) %>%
          dplyr::mutate(Cluster = suppressWarnings(as.numeric(Cluster)),
                        Date_of_LQAS = as.Date(Date_of_LQAS))
        
        F1 <- AQ %>%
          dplyr::group_by(Country, Region, District, Response, roundNumber) %>%
          dplyr::summarise(
            start_date = min(Date_of_LQAS, na.rm = TRUE),
            end_date = max(Date_of_LQAS, na.rm = TRUE),
            cluster = sum(Cluster, na.rm = TRUE),
            male_sampled = sum(male_sampled, na.rm = TRUE),
            female_sampled = sum(female_sampled, na.rm = TRUE),
            total_sampled = sum(total_sampled, na.rm = TRUE),
            male_vaccinated = sum(male_vaccinated, na.rm = TRUE),
            female_vaccinated = sum(female_vaccinated, na.rm = TRUE),
            total_vaccinated = sum(total_vaccinated, na.rm = TRUE),
            missed_child = sum(missed_child, na.rm = TRUE),
            r_Non_Compliance = sum(R_Non_Compliance, na.rm = TRUE),
            r_House_not_visited = sum(R_House_not_visited, na.rm = TRUE),
            r_childabsent = sum(R_childabsent, na.rm = TRUE),
            r_Child_was_asleep = sum(R_Child_was_asleep, na.rm = TRUE),
            r_Child_is_a_visitor = sum(R_Child_is_a_visitor, na.rm = TRUE),
            r_Vaccinated_but_not_FM = sum(R_Vaccinated_but_not_FM, na.rm = TRUE),
            Care_Giver_Informed_SIA = sum(Care_Giver_Informed_SIA, na.rm = TRUE),
            percent_care_Giver_Informed_SIA = Care_Giver_Informed_SIA / total_sampled,
            .groups = "drop"
          )
        
        F2 <- F1 %>%
          dplyr::filter(start_date > as.Date("2019-10-01")) %>%
          dplyr::mutate(
            percent_care_Giver_Informed_SIA = round(percent_care_Giver_Informed_SIA * 100, 2),
            total_missed = ifelse(total_sampled < 60, (60 - total_sampled) + missed_child, missed_child)
          ) %>%
          dplyr::filter(cluster >= 3) %>%
          dplyr::mutate(
            roundNumber = toupper(roundNumber),
            roundNumber = dplyr::case_when(
              stringr::str_detect(roundNumber, "0") ~ "Rnd0",
              stringr::str_detect(roundNumber, "1") ~ "Rnd1",
              stringr::str_detect(roundNumber, "2") ~ "Rnd2",
              stringr::str_detect(roundNumber, "3") ~ "Rnd3",
              stringr::str_detect(roundNumber, "4") ~ "Rnd4",
              stringr::str_detect(roundNumber, "5") ~ "Rnd5",
              stringr::str_detect(roundNumber, "6") ~ "Rnd6",
              TRUE ~ roundNumber
            ),
            Status = dplyr::case_when(total_missed <= 3 ~ "Pass", TRUE ~ "Fail"),
            Performance = dplyr::case_when(
              total_missed < 4 ~ "high",
              total_missed < 9 ~ "moderate",
              total_missed < 20 ~ "poor",
              TRUE ~ "very poor"
            )
          )
        
        ok_write <- tryCatch({
          readr::write_csv(F2, out_file)
          TRUE
        }, error = function(e) {
          repo_log(paste0("❌ Failed to write Level1: ", out_file, " | ", e$message))
          FALSE
        })
        
        if (isTRUE(ok_write)) repo_log(paste0("✅ Level1 saved: ", basename(out_file), " (rows=", nrow(F2), ")"))
        if (!isTRUE(ok_write)) repo$errors <- repo$errors + 1
        
        repo$processed_files <- repo$processed_files + 1
        repo$update_trigger <- repo$update_trigger + 1
      }
    }
    
    # ============================================================
    # Post steps (wired progress)
    # ============================================================
    repo$stage <- "post1"
    repo$current_job <- "Post step 1: Combine all country aggregated data"
    repo$stage_message <- "Running post_script_1..."
    repo$update_trigger <- repo$update_trigger + 1
    repo_set_progress(70, "70%")
    
    ok1 <- repo_run_post_script(input$repo_post1, repo_log)
    if (isTRUE(ok1)) repo$post_ok <- repo$post_ok + 1 else repo$errors <- repo$errors + 1
    repo$update_trigger <- repo$update_trigger + 1
    
    repo$stage <- "post2"
    repo$current_job <- "Post step 2: Province/District standardization + AFRO_LQAS_data_c.csv"
    repo$stage_message <- "Running post_script_2..."
    repo$update_trigger <- repo$update_trigger + 1
    repo_set_progress(80, "80%")
    
    ok2 <- repo_run_post_script(input$repo_post2, repo_log)
    if (isTRUE(ok2)) repo$post_ok <- repo$post_ok + 1 else repo$errors <- repo$errors + 1
    repo$update_trigger <- repo$update_trigger + 1
    
    repo$stage <- "store"
    repo$current_job <- "Build District Store (analytics + fuzzy)"
    repo$stage_message <- "Building store from AFRO_LQAS_data_c.csv..."
    repo$update_trigger <- repo$update_trigger + 1
    repo_set_progress(90, "90%")
    
    ok_store <- tryCatch(
      repo_build_district_store(afro_clean_csv, dashboard_input_dir, repo_log),
      error = function(e) { repo_log(paste0("❌ District Store failed: ", e$message)); FALSE }
    )
    if (isTRUE(ok_store)) repo$post_ok <- repo$post_ok + 1 else repo$errors <- repo$errors + 1
    repo$update_trigger <- repo$update_trigger + 1
    
    repo$stage <- "post3"
    repo$current_job <- "Post step 3: Prepare dashboard inputs"
    repo$stage_message <- "Running post_script_3..."
    repo$update_trigger <- repo$update_trigger + 1
    repo_set_progress(96, "96%")
    
    ok3 <- repo_run_post_script(input$repo_post3, repo_log)
    if (isTRUE(ok3)) repo$post_ok <- repo$post_ok + 1 else repo$errors <- repo$errors + 1
    repo$update_trigger <- repo$update_trigger + 1
    
    repo$stage <- "complete"
    repo$current_job <- ""
    repo$stage_message <- paste0(
      "Repository build complete. Post OK=", repo$post_ok,
      " | Errors=", repo$errors,
      " | Files processed=", repo$processed_files, "/", repo$total_files
    )
    repo$update_trigger <- repo$update_trigger + 1
    repo_set_progress(100, "100%")
    repo_log("✅ ALL DONE (Repository Builder).")
    
    shinyjs::enable("repo_run")
  })
}

shinyApp(ui, server)