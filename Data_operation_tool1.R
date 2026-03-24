# ============================================================
# WHO AFRO - ONA Fetcher with Repository Builder
# ============================================================

library(shiny)
library(httr)
library(jsonlite)
library(data.table)
library(stringr)
library(tibble)
library(DT)
library(shinyjs)
library(pacman)
library(tidyverse)
library(lubridate)
library(readxl)
library(tools)
library(tidyr)
library(qs)
library(dplyr)
library(stringr)
library(rlang)
library(purrr)
library(stringdist)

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

# ============================================================
# REPOSITORY BUILDER FUNCTIONS
# ============================================================

perf_levels <- c("high", "moderate", "poor", "very poor")

normalize_perf <- function(x) {
  x <- tolower(trimws(as.character(x)))
  dplyr::case_when(
    x %in% c("verypoor", "very_poor", "very-poor") ~ "very poor",
    TRUE ~ x
  )
}

perf_distribution <- function(perf_vec) {
  p <- normalize_perf(perf_vec)
  p <- p[!is.na(p) & p != ""]
  if (length(p) == 0) {
    return(tibble::tibble(level = perf_levels, n = 0L, prop = 0))
  }
  tab <- table(factor(p, levels = perf_levels))
  tibble::tibble(
    level = names(tab),
    n = as.integer(tab),
    prop = round(as.integer(tab) / sum(tab), 3)
  )
}

# ---- Build store (District -> rounds[])
build_district_store <- function(df) {
  
  # Ensure date columns are Date
  date_cols <- intersect(c("round_start_date", "lqas_start_date", "lqas_end_date"), names(df))
  if (length(date_cols) > 0) df <- df %>% mutate(across(all_of(date_cols), as.Date))
  
  # Stable IDs
  df <- df %>%
    mutate(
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
    group_by(district_id, AFRO_block, country_code, country, province, district) %>%
    summarise(
      rounds = list(
        df %>%
          arrange(round_start_date, lqas_start_date) %>%
          transmute(
            round_id,
            response, vaccine.type, roundNumber, year,
            numbercluster,
            round_start_date, lqas_start_date, lqas_end_date,
            
            male_sampled, female_sampled, total_sampled,
            male_vaccinated, female_vaccinated, total_vaccinated,
            total_missed,
            status, performance,
            
            coverage = ifelse(total_sampled > 0, total_vaccinated / total_sampled, NA_real_),
            
            reasons_counts = pmap(select(., all_of(r_cols)), ~ list(...)),
            reasons_prct   = pmap(select(., all_of(prct_cols)), ~ list(...))
          )
      ),
      .groups = "drop"
    )
  
  districts <- pmap(districts_tbl, function(district_id, AFRO_block, country_code, country, province, district, rounds) {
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
  
  # Fast indexes
  idx_country <- split(
    names(districts),
    vapply(districts, function(x) x$location$country_code, character(1))
  )
  idx_block <- split(
    names(districts),
    vapply(districts, function(x) x$location$AFRO_block, character(1))
  )
  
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
    index = list(
      by_country = idx_country,
      by_block   = idx_block,
      by_round_id = round_index
    )
  )
}

# ---- Build analytics (always high / never high / etc.)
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
  
  store$analytics <- list(
    perf_stats = perf_stats,
    built_at = Sys.time()
  )
  
  store
}

# ---- Fuzzy matching: build candidate table once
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
  
  # normalize string for matching
  norm <- function(s) {
    s %>%
      stringr::str_to_lower() %>%
      stringr::str_replace_all("[^a-z0-9]+", " ") %>%
      stringr::str_squish()
  }
  
  df <- df %>%
    mutate(
      key_norm = norm(key),
      province_norm = norm(province),
      district_norm = norm(district)
    )
  
  list(
    table = df,
    norm_fn = norm
  )
}

# ---- Fuzzy resolver
resolve_district_id <- function(store, query,
                                country_code = NULL, province = NULL,
                                top_k = 5, max_dist = 0.15) {
  
  if (is.null(store$fuzzy$table)) {
    return(list(ok = FALSE, error = "Fuzzy index missing in store$fuzzy$table"))
  }
  
  fz <- store$fuzzy
  df <- fz$table
  
  if (!is.null(country_code) && nzchar(country_code)) {
    df <- df %>% dplyr::filter(country_code == !!country_code)
  }
  if (!is.null(province) && nzchar(province)) {
    prov_norm <- fz$norm_fn(province)
    df <- df %>% dplyr::filter(province_norm == prov_norm)
  }
  
  if (nrow(df) == 0) {
    return(list(ok = FALSE, error = "No candidates after filters"))
  }
  
  qn <- fz$norm_fn(query)
  d <- stringdist::stringdist(qn, df$key_norm, method = "jw", p = 0.1)
  ord <- order(d)
  
  best <- df[ord[1], , drop = FALSE]
  best_dist <- as.numeric(d[ord[1]])
  
  cands <- df[ord[seq_len(min(top_k, length(ord)))], , drop = FALSE] %>%
    mutate(distance = as.numeric(d[ord[seq_len(min(top_k, length(ord)))]])) %>%
    arrange(distance)
  
  if (is.na(best_dist) || best_dist > max_dist) {
    return(list(
      ok = FALSE,
      error = "No close enough match",
      query = query,
      best_distance = best_dist,
      candidates = cands
    ))
  }
  
  list(
    ok = TRUE,
    district_id = best$district_id[[1]],
    distance = best_dist,
    candidates = cands
  )
}

# ---- Window helpers
filter_rounds_last_x_rounds <- function(rounds_df, x = 3) {
  if (nrow(rounds_df) == 0) return(rounds_df)
  rounds_df %>% dplyr::slice_tail(n = min(x, nrow(rounds_df)))
}

filter_rounds_last_x_months <- function(rounds_df, months = 6, ref_date = Sys.Date()) {
  if (nrow(rounds_df) == 0) return(rounds_df)
  dt <- dplyr::coalesce(rounds_df$lqas_end_date, rounds_df$lqas_start_date, rounds_df$round_start_date)
  keep_after <- as.Date(ref_date) - lubridate::months(months)
  rounds_df[!is.na(dt) & dt >= keep_after, , drop = FALSE]
}

# ---- Natural-question API
district_performance_last_x_rounds <- function(store, district_id, x = 3) {
  obj <- store$districts[[district_id]]
  if (is.null(obj)) return(list(error = "District not found", district_id = district_id))
  
  rr <- obj$rounds %>% dplyr::arrange(round_start_date, lqas_start_date)
  rr_sub <- filter_rounds_last_x_rounds(rr, x)
  
  list(
    district_id = district_id,
    location = obj$location,
    window = list(type = "last_x_rounds", x = x),
    rounds = rr_sub,
    summary = list(
      distribution = perf_distribution(rr_sub$performance),
      n_rounds = nrow(rr_sub),
      last_performance = dplyr::last(rr_sub$performance),
      last_status = dplyr::last(rr_sub$status)
    )
  )
}

district_performance_last_x_months <- function(store, district_id, months = 6, ref_date = Sys.Date()) {
  obj <- store$districts[[district_id]]
  if (is.null(obj)) return(list(error = "District not found", district_id = district_id))
  
  rr <- obj$rounds %>% dplyr::arrange(round_start_date, lqas_start_date)
  rr_sub <- filter_rounds_last_x_months(rr, months, ref_date)
  
  list(
    district_id = district_id,
    location = obj$location,
    window = list(type = "last_x_months", months = months, ref_date = as.character(ref_date)),
    rounds = rr_sub,
    summary = list(
      distribution = perf_distribution(rr_sub$performance),
      n_rounds = nrow(rr_sub),
      last_performance = if (nrow(rr_sub) > 0) dplyr::last(rr_sub$performance) else NA,
      last_status = if (nrow(rr_sub) > 0) dplyr::last(rr_sub$status) else NA
    )
  )
}

# ---- Country-level analytics queries
get_never_high_districts <- function(store, country_code, min_rounds = 3) {
  store$analytics$perf_stats %>%
    dplyr::filter(country_code == !!country_code, n_rounds >= min_rounds, never_high) %>%
    dplyr::arrange(dplyr::desc(n_rounds), province, district)
}

get_always_high_districts <- function(store, country_code, min_rounds = 3) {
  store$analytics$perf_stats %>%
    dplyr::filter(country_code == !!country_code, n_rounds >= min_rounds, always_high) %>%
    dplyr::arrange(dplyr::desc(n_rounds), province, district)
}

country_performance_distribution <- function(store, country_code) {
  ps <- store$analytics$perf_stats %>% dplyr::filter(country_code == !!country_code)
  
  totals <- tibble::tibble(
    level = perf_levels,
    n = c(sum(ps$n_high), sum(ps$n_moderate), sum(ps$n_poor), sum(ps$n_very_poor))
  ) %>%
    dplyr::mutate(prop = round(n / sum(n), 3))
  
  totals
}

# ============================================================
# MAIN REPOSITORY BUILDER FUNCTION
# ============================================================
build_afro_lqas_repository <- function(
    lqas_folder = "C:/Users/TOURE/Documents/PADACORD/LQAS/",
    output_dir_level1 = "C:/Users/TOURE/Mes documents/REPOSITORIES/LQAS_raw_data/LQAS_level1/",
    repo_input_dir = "C:/Users/TOURE/Documents/REPOSITORIES/input/",
    dashboard_input_dir = "C:/Users/TOURE/Documents/AFRO-SIA_Dashboard/input/",
    post_script_1 = "C:/Users/TOURE/Documents/PADACORD/clean version/Combine_lqas_all_ctries.R",
    post_script_2 = "C:/Users/TOURE/Documents/PADACORD/clean version/AFRO_LQAS_geoname_cleaning.R",
    post_script_3 = "C:/Users/TOURE/Documents/PADACORD/clean version/prepare_dashboard_inputs.R",
    script_272_rds = "C:/Users/TOURE/Documents/PADACORD/clean version/NIE_LQAS_data cleaning_aggregation_vf.R",
    script_ng_csv  = "C:/Users/TOURE/Documents/PADACORD/clean version/NIE_LQAS_cleaning_vi.R",
    nigeria_csv_target = "C:/Users/TOURE/Documents/PADACORD/LQAS/Nigeria_LQAS_int_oct_2025.csv",
    preparedness_file = "C:/Users/TOURE/Documents/REPOSITORIES/LQAS_raw_data/harmonized_date/data (5).xlsx",
    log_path = NULL,
    progress_callback = NULL,
    force_full_run = FALSE) {
  
  # Initialize progress tracking
  steps <- c(
    "scanning" = "Scanning files...",
    "processing" = "Processing LQAS files...",
    "special" = "Running special cases...",
    "post1" = "Combining aggregated data...",
    "post2" = "Standardizing names...",
    "building" = "Building district store...",
    "post3" = "Preparing dashboard inputs...",
    "complete" = "Complete!"
  )
  
  total_steps <- length(steps)
  
  update_progress <- function(step_name, message = NULL, pct = NULL) {
    if (!is.null(progress_callback)) {
      step_idx <- which(names(steps) == step_name)
      if (length(step_idx) > 0) {
        pct_val <- if (!is.null(pct)) pct else (step_idx / total_steps) * 100
        progress_callback(
          step = step_name,
          step_label = steps[step_name],
          percent = pct_val,
          message = message %||% steps[step_name]
        )
      }
    }
  }
  
  # Ensure directories exist
  update_progress("scanning", "Creating directories...", 5)
  safe_dir_create(output_dir_level1)
  safe_dir_create(repo_input_dir)
  safe_dir_create(dashboard_input_dir)
  
  # Set log path
  if (is.null(log_path)) {
    log_path <- file.path(output_dir_level1, "processed_files_log.csv")
  }
  
  # Scan for files
  update_progress("scanning", "Scanning for LQAS files...", 10)
  files <- list.files(lqas_folder, pattern = "\\.(rds|qs|csv|xlsx)$", full.names = TRUE)
  
  # Ensure Nigeria target is included if present
  if (file.exists(nigeria_csv_target) && !nigeria_csv_target %in% files) {
    files <- unique(c(files, nigeria_csv_target))
  }
  
  if (length(files) == 0) {
    update_progress("scanning", "No files found, skipping to post-processing...", 20)
  } else {
    update_progress("scanning", sprintf("Found %d files", length(files)), 15)
  }
  
  # ============================================================
  # Helper functions for processing
  # ============================================================
  
  rename_repetitive_columns <- function(data) {
    pattern <- "^Count_HH\\[\\d+\\]/Count_HH/"
    new_columns <- sapply(colnames(data), function(col) {
      if (grepl(pattern, col)) gsub("Count_HH/", "", col) else col
    })
    colnames(data) <- new_columns
    return(data)
  }
  
  apply_custom_rules <- function(data, file_name) {
    if (startsWith(file_name, "3583")) data <- data %>% mutate(Country = "GHA")
    if (startsWith(file_name, "8834")) data <- data %>% mutate(Region = District, District = District)
    if (startsWith(file_name, "4351")) data <- data %>% mutate(District = district)
    return(data)
  }
  
  update_fm_child_dynamic <- function(AC) {
    
    idx_from_any <- names(AC) |>
      str_match("^Count_HH\\[(\\d+)\\]/FM_Child(R|L)?$") |>
      (\(m) m[, 2])() |>
      na.omit() |>
      unique() |>
      as.integer() |>
      sort()
    
    if (length(idx_from_any) == 0) return(AC)
    
    has_R <- any(str_detect(names(AC), "^Count_HH\\[\\d+\\]/FM_ChildR$"))
    has_L <- any(str_detect(names(AC), "^Count_HH\\[\\d+\\]/FM_ChildL$"))
    has_RL <- has_R && has_L
    if (!has_RL) return(AC)
    
    mutate_list <- list()
    
    for (i in idx_from_any) {
      col_FM <- sprintf("Count_HH[%d]/FM_Child",  i)
      col_R  <- sprintf("Count_HH[%d]/FM_ChildR", i)
      col_L  <- sprintf("Count_HH[%d]/FM_ChildL", i)
      
      if (!(col_R %in% names(AC) && col_L %in% names(AC))) next
      
      if (col_FM %in% names(AC)) {
        mutate_list[[col_FM]] <- expr(
          ifelse((!!sym(col_R) + !!sym(col_L)) >= 1 | !!sym(col_FM) == 1, 1, 0)
        )
      } else {
        mutate_list[[col_FM]] <- expr(
          ifelse((!!sym(col_R) + !!sym(col_L)) >= 1, 1, 0)
        )
      }
    }
    
    if (length(mutate_list) == 0) return(AC)
    AC |> mutate(!!!mutate_list)
  }
  
  # Load or create log
  if (file.exists(log_path) && !force_full_run) {
    processed_log <- tryCatch(readr::read_csv(log_path, show_col_types = FALSE), 
                              error = function(e) tibble())
    if (nrow(processed_log) == 0) {
      processed_log <- tibble(
        file_name = character(),
        last_modified = as.POSIXct(character()),
        file_size = numeric(),
        processed_at = as.POSIXct(character()),
        records_processed = numeric(),
        output_file = character()
      )
    }
  } else {
    processed_log <- tibble(
      file_name = character(),
      last_modified = as.POSIXct(character()),
      file_size = numeric(),
      processed_at = as.POSIXct(character()),
      records_processed = numeric(),
      output_file = character()
    )
  }
  
  # Determine files to process
  if (force_full_run) {
    file_info <- tibble(
      file_path = files,
      file_name = basename(files),
      last_modified = round_date(as_datetime(file.info(files)$mtime), "second"),
      file_size = file.info(files)$size
    )
    
    to_process <- file_info %>%
      mutate(
        output_file_path = file.path(output_dir_level1, paste0(tools::file_path_sans_ext(file_name), ".csv")),
        needs_processing = TRUE
      )
    
    updated_log <- processed_log
  } else {
    file_info <- tibble(
      file_path = files,
      file_name = basename(files),
      last_modified = round_date(as_datetime(file.info(files)$mtime), "second"),
      file_size = file.info(files)$size
    )
    
    to_process <- file_info %>%
      left_join(processed_log, by = "file_name", suffix = c("_current", "_logged")) %>%
      mutate(
        output_file_path = file.path(output_dir_level1, paste0(tools::file_path_sans_ext(file_name), ".csv")),
        output_file_final = coalesce(output_file, output_file_path),
        is_new = is.na(last_modified_logged),
        is_modified = !is.na(last_modified_logged) &
          (abs(as.numeric(last_modified_current - last_modified_logged)) > 1),
        output_exists = file.exists(output_file_final),
        needs_processing = is_new | is_modified | !output_exists
      ) %>%
      filter(needs_processing)
    
    updated_log <- processed_log
  }
  
  processing_results <- list(
    successful = character(),
    failed = character(),
    special = character()
  )
  
  # ============================================================
  # Main processing loop - CORRECTED VERSION
  # ============================================================
  if (nrow(to_process) > 0) {
    total_files <- nrow(to_process)
    
    for (i in seq_len(total_files)) {
      
      f <- to_process$file_path[i]
      file_name <- to_process$file_name[i]
      current_mtime <- to_process$last_modified_current[i]
      current_size <- to_process$file_size_current[i]
      output_file <- if (exists("output_file_final", to_process)) 
        to_process$output_file_final[i] else 
          file.path(output_dir_level1, paste0(tools::file_path_sans_ext(file_name), ".csv"))
      
      ext <- tools::file_ext(f)
      base_name <- tools::file_path_sans_ext(file_name)
      
      progress_pct <- 20 + (i / total_files) * 40  # 20-60% range
      
      update_progress(
        "processing", 
        sprintf("Processing %d/%d: %s", i, total_files, file_name),
        progress_pct
      )
      
      # SPECIAL CASE #1: 272.rds
      if (identical(file_name, "272.rds") || identical(base_name, "272")) {
        if (!file.exists(script_272_rds)) {
          processing_results$failed <- c(processing_results$failed, file_name)
          next
        }
        
        update_progress("special", sprintf("Running special script for 272.rds"), progress_pct)
        
        ok <- tryCatch(
          { 
            script_env <- new.env(parent = globalenv())
            sys.source(script_272_rds, envir = script_env)
            TRUE 
          },
          error = function(e) {
            message("Error in 272 script: ", e$message)
            FALSE
          }
        )
        
        if (isTRUE(ok)) {
          updated_log <- updated_log %>%
            filter(file_name != !!file_name) %>%
            bind_rows(tibble(
              file_name = file_name,
              last_modified = current_mtime,
              file_size = current_size,
              processed_at = now(),
              records_processed = NA_real_,
              output_file = output_file
            ))
          processing_results$special <- c(processing_results$special, file_name)
        } else {
          processing_results$failed <- c(processing_results$failed, file_name)
        }
        next
      }
      
      # SPECIAL CASE #2: Nigeria CSV target
      if (normalizePath(f, winslash = "/", mustWork = FALSE) ==
          normalizePath(nigeria_csv_target, winslash = "/", mustWork = FALSE)) {
        
        if (!file.exists(script_ng_csv)) {
          processing_results$failed <- c(processing_results$failed, file_name)
          next
        }
        
        update_progress("special", sprintf("Running Nigeria special script"), progress_pct)
        
        ok <- tryCatch(
          { 
            script_env <- new.env(parent = globalenv())
            sys.source(script_ng_csv, envir = script_env)
            TRUE 
          },
          error = function(e) {
            message("Error in Nigeria script: ", e$message)
            FALSE
          }
        )
        
        if (isTRUE(ok)) {
          updated_log <- updated_log %>%
            filter(file_name != !!file_name) %>%
            bind_rows(tibble(
              file_name = file_name,
              last_modified = current_mtime,
              file_size = current_size,
              processed_at = now(),
              records_processed = NA_real_,
              output_file = output_file
            ))
          processing_results$special <- c(processing_results$special, file_name)
        } else {
          processing_results$failed <- c(processing_results$failed, file_name)
        }
        next
      }
      
      # Normal processing - with dynamic column detection
      data <- tryCatch({
        switch(ext,
               "csv"  = readr::read_csv(f, show_col_types = FALSE),
               "xlsx" = readxl::read_excel(f),
               "rds"  = tryCatch(readr::read_rds(f), error = function(e) qs::qread(f)),
               "qs"   = qs::qread(f),
               stop("Unsupported file type"))
      }, error = function(e) {
        message("Error reading file: ", e$message)
        NULL
      })
      
      if (is.null(data) || nrow(data) == 0) {
        processing_results$failed <- c(processing_results$failed, file_name)
        next
      }
      
      # Processing pipeline
      AC <- data
      AC <- rename_repetitive_columns(AC)
      AC <- apply_custom_rules(AC, file_name)
      
      # Dynamically detect household columns
      sex_child_cols <- grep("^Count_HH\\[\\d+\\]/Sex_Child$", names(AC), value = TRUE)
      fm_child_cols <- grep("^Count_HH\\[\\d+\\]/FM_Child$", names(AC), value = TRUE)
      fm_childR_cols <- grep("^Count_HH\\[\\d+\\]/FM_ChildR$", names(AC), value = TRUE)
      fm_childL_cols <- grep("^Count_HH\\[\\d+\\]/FM_ChildL$", names(AC), value = TRUE)
      reason_cols <- grep("^Count_HH\\[\\d+\\]/Reason_Not_FM$", names(AC), value = TRUE)
      care_cols <- grep("^Count_HH\\[\\d+\\]/Care_Giver_Informed_SIA$", names(AC), value = TRUE)
      
      # Extract household indices
      hh_indices <- unique(c(
        as.integer(gsub("^Count_HH\\[(\\d+)\\]/.*$", "\\1", sex_child_cols)),
        as.integer(gsub("^Count_HH\\[(\\d+)\\]/.*$", "\\1", fm_child_cols)),
        as.integer(gsub("^Count_HH\\[(\\d+)\\]/.*$", "\\1", fm_childR_cols)),
        as.integer(gsub("^Count_HH\\[(\\d+)\\]/.*$", "\\1", fm_childL_cols))
      ))
      hh_indices <- sort(hh_indices[!is.na(hh_indices)])
      
      if (length(hh_indices) == 0) {
        # If no household columns found, try to infer from data structure
        message("No household columns found, using default 1:10")
        hh_indices <- 1:10
      }
      
      # Select columns dynamically
      base_cols <- c("Response", "roundNumber", "Country", "Region", "District", "Date_of_LQAS",
                     "_GPS_hh_latitude", "_GPS_hh_longitude", "_GPS_hh_altitude",
                     "Count_HH_count", "Cluster")
      
      # Add dynamic household columns
      hh_sex_cols <- sprintf("Count_HH[%d]/Sex_Child", hh_indices)
      hh_fm_cols <- sprintf("Count_HH[%d]/FM_Child", hh_indices)
      hh_fmr_cols <- sprintf("Count_HH[%d]/FM_ChildR", hh_indices)
      hh_fml_cols <- sprintf("Count_HH[%d]/FM_ChildL", hh_indices)
      hh_reason_cols <- sprintf("Count_HH[%d]/Reason_Not_FM", hh_indices)
      hh_care_cols <- sprintf("Count_HH[%d]/Care_Giver_Informed_SIA", hh_indices)
      
      all_dynamic_cols <- c(hh_sex_cols, hh_fm_cols, hh_fmr_cols, hh_fml_cols, 
                            hh_reason_cols, hh_care_cols)
      
      selected_columns <- intersect(c(base_cols, all_dynamic_cols), names(AC))
      
      if (length(selected_columns) < 3) {
        processing_results$failed <- c(processing_results$failed, file_name)
        next
      }
      
      AC <- AC %>% select(all_of(selected_columns))
      
      # Standardize data
      standardize_yes_no <- function(x) {
        case_when(
          x %in% c("Yes", "YES", "yes", "Y", 1, "1") ~ 1,
          x %in% c("No", "NO", "no", "N", 0, "0") ~ 0,
          TRUE ~ NA_real_
        )
      }
      
      standardize_informed_sia <- function(x) {
        case_when(
          x %in% c("Y", "1", 1) ~ 1,
          x %in% c("N", "0", 0) ~ 0,
          TRUE ~ NA_real_
        )
      }
      
      if ("Country" %in% names(AC)) {
        AC <- AC %>% mutate(Country = toupper(Country))
      }
      if ("Region" %in% names(AC)) {
        AC <- AC %>% mutate(Region = toupper(Region))
      }
      if ("District" %in% names(AC)) {
        AC <- AC %>% mutate(District = toupper(District))
      }
      
      # Apply standardization to dynamic columns
      for (col in intersect(hh_sex_cols, names(AC))) {
        AC[[col]] <- suppressWarnings(
          ifelse(AC[[col]] %in% c("F", "FEMALE"), 1, 
                 ifelse(AC[[col]] %in% c("M", "MALE"), 0, 
                        as.numeric(as.character(AC[[col]]))))
        )
      }
      
      for (col in intersect(c(hh_fm_cols, hh_fmr_cols, hh_fml_cols), names(AC))) {
        AC[[col]] <- standardize_yes_no(AC[[col]])
      }
      
      for (col in intersect(hh_care_cols, names(AC))) {
        AC[[col]] <- standardize_informed_sia(AC[[col]])
      }
      
      # Update FM Child dynamically
      if (length(intersect(c(hh_fmr_cols, hh_fml_cols), names(AC))) > 0) {
        AC <- update_fm_child_dynamic(AC)
      }
      
      # Reason for not vaccinated - dynamic version
      for (col in intersect(hh_reason_cols, names(AC))) {
        idx <- gsub("^Count_HH\\[(\\d+)\\]/.*$", "\\1", col)
        reason_data <- as.character(AC[[col]])
        AC <- AC %>%
          mutate(
            !!paste0("R_House_not_visited_", idx) := as.numeric(reason_data == "House_not_visited"),
            !!paste0("R_childabsent_", idx) := as.numeric(reason_data == "childabsent"),
            !!paste0("R_Vaccinated_but_not_FM_", idx) := as.numeric(reason_data == "Vaccinated_but_not_FM"),
            !!paste0("R_Non_Compliance_", idx) := as.numeric(reason_data == "Non_Compliance"),
            !!paste0("R_Child_was_asleep_", idx) := as.numeric(reason_data == "Child_was_asleep"),
            !!paste0("R_Child_is_a_visitor_", idx) := as.numeric(reason_data == "Child_is_a_visitor")
          )
      }
      
      # Convert count columns to numeric
      count_cols <- grep("^Count_", names(AC), value = TRUE)
      for (col in count_cols) {
        AC[[col]] <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(AC[[col]]))))
      }
      
      # Date fixes
      if ("Date_of_LQAS" %in% names(AC)) {
        AC <- AC |>
          mutate(Date_of_LQAS = as.Date(Date_of_LQAS))
        
        if ("Country" %in% names(AC) && "Response" %in% names(AC) && "roundNumber" %in% names(AC)) {
          AC <- AC |>
            mutate(
              Response = if_else(
                Country == "ALG" & between(Date_of_LQAS, as.Date("2025-11-30"), as.Date("2026-01-06")),
                "ALG-2025-09-01_nOPV_NID",
                Response,
                missing = Response
              ),
              roundNumber = case_when(
                Country == "ALG" & between(Date_of_LQAS, as.Date("2025-11-30"), as.Date("2025-12-13")) ~ "rnd1",
                Country == "ALG" & between(Date_of_LQAS, as.Date("2025-12-31"), as.Date("2026-01-06")) ~ "rnd2",
                TRUE ~ roundNumber
              )
            )
        }
      }
      
      # Compute metrics dynamically
      AF <- AC
      
      # Calculate sampled counts
      sex_cols_present <- intersect(hh_sex_cols, names(AC))
      if (length(sex_cols_present) > 0 && "Count_HH_count" %in% names(AC)) {
        AF <- AF %>%
          mutate(
            female_sampled = rowSums(across(all_of(sex_cols_present)), na.rm = TRUE),
            male_sampled = `Count_HH_count` - female_sampled,
            total_sampled = `Count_HH_count`
          )
      } else {
        AF <- AF %>%
          mutate(
            female_sampled = 0,
            male_sampled = if ("Count_HH_count" %in% names(AF)) `Count_HH_count` else 0,
            total_sampled = if ("Count_HH_count" %in% names(AF)) `Count_HH_count` else 0
          )
      }
      
      # Calculate vaccinated counts
      fm_cols_present <- intersect(hh_fm_cols, names(AC))
      if (length(fm_cols_present) > 0) {
        AF <- AF %>%
          mutate(
            total_vaccinated = rowSums(across(all_of(fm_cols_present)), na.rm = TRUE),
            missed_child = total_sampled - total_vaccinated
          )
      } else {
        AF <- AF %>%
          mutate(
            total_vaccinated = 0,
            missed_child = total_sampled
          )
      }
      
      # Calculate female vaccinated using FV pattern
      AG <- AF
      if (length(sex_cols_present) > 0 && length(fm_cols_present) > 0) {
        for (j in seq_along(hh_indices)) {
          idx <- hh_indices[j]
          sex_col <- sprintf("Count_HH[%d]/Sex_Child", idx)
          fm_col <- sprintf("Count_HH[%d]/FM_Child", idx)
          
          if (sex_col %in% names(AG) && fm_col %in% names(AG)) {
            AG <- AG %>%
              mutate(
                !!paste0("FV", idx) := ifelse(
                  .data[[sex_col]] + .data[[fm_col]] >= 2,
                  1,
                  0
                )
              )
          }
        }
        
        fv_cols <- grep("^FV\\d+$", names(AG), value = TRUE)
        if (length(fv_cols) > 0) {
          AG <- AG %>%
            mutate(
              female_vaccinated = rowSums(across(all_of(fv_cols)), na.rm = TRUE),
              male_vaccinated = total_vaccinated - female_vaccinated
            )
        } else {
          AG <- AG %>%
            mutate(
              female_vaccinated = 0,
              male_vaccinated = total_vaccinated
            )
        }
      } else {
        AG <- AG %>%
          mutate(
            female_vaccinated = 0,
            male_vaccinated = total_vaccinated
          )
      }
      
      # Sum up reason columns
      reason_patterns <- c(
        "R_House_not_visited" = "R_House_not_visited_",
        "R_Vaccinated_but_not_FM" = "R_Vaccinated_but_not_FM_",
        "R_Non_Compliance" = "R_Non_Compliance_",
        "R_Child_was_asleep" = "R_Child_was_asleep_",
        "R_Child_is_a_visitor" = "R_Child_is_a_visitor_",
        "R_childabsent" = "R_childabsent_"
      )
      
      AS <- AG
      for (reason_name in names(reason_patterns)) {
        pattern <- reason_patterns[reason_name]
        cols <- grep(pattern, names(AS), value = TRUE)
        if (length(cols) > 0) {
          AS <- AS %>%
            mutate(!!reason_name := rowSums(across(all_of(cols)), na.rm = TRUE))
        } else {
          AS <- AS %>% mutate(!!reason_name := 0)
        }
      }
      
      # Sum care giver informed
      care_cols_present <- intersect(hh_care_cols, names(AC))
      if (length(care_cols_present) > 0) {
        AS <- AS %>%
          mutate(Care_Giver_Informed_SIA = rowSums(across(all_of(care_cols_present)), na.rm = TRUE))
      } else {
        AS <- AS %>% mutate(Care_Giver_Informed_SIA = 0)
      }
      
      # Select final columns for aggregation
      agg_cols <- c("Country", "Region", "District", "Response", "roundNumber", "Date_of_LQAS",
                    "male_sampled", "female_sampled", "total_sampled", "male_vaccinated", 
                    "female_vaccinated", "total_vaccinated", "missed_child",
                    "R_Non_Compliance", "R_House_not_visited", "R_childabsent", 
                    "R_Child_was_asleep", "R_Child_is_a_visitor", "R_Vaccinated_but_not_FM", 
                    "Care_Giver_Informed_SIA", "Cluster")
      
      agg_cols_present <- intersect(agg_cols, names(AS))
      
      if (length(agg_cols_present) < 5) {
        processing_results$failed <- c(processing_results$failed, file_name)
        next
      }
      
      AQ <- AS %>%
        select(all_of(agg_cols_present)) %>%
        mutate(Cluster = as.numeric(Cluster))
      
      # Group by and summarise
      if (all(c("Country", "Region", "District", "Response", "roundNumber") %in% names(AQ))) {
        
        # Create date column for grouping
        if ("Date_of_LQAS" %in% names(AQ)) {
          AQ <- AQ %>% mutate(Date_of_LQAS = as.Date(Date_of_LQAS))
        }
        
        F1 <- AQ %>%
          group_by(Country, Region, District, Response, roundNumber) %>%
          summarise(
            start_date = if ("Date_of_LQAS" %in% names(.)) min(Date_of_LQAS, na.rm = TRUE) else as.Date(NA),
            end_date = if ("Date_of_LQAS" %in% names(.)) max(Date_of_LQAS, na.rm = TRUE) else as.Date(NA),
            cluster = if ("Cluster" %in% names(.)) sum(Cluster, na.rm = TRUE) else 0,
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
            percent_care_Giver_Informed_SIA = if (total_sampled[1] > 0) Care_Giver_Informed_SIA[1] / total_sampled[1] else 0,
            .groups = "drop"
          )
        
        F2 <- F1 %>%
          filter(start_date > as.Date("2019-10-01") | is.na(start_date)) %>%
          mutate(
            percent_care_Giver_Informed_SIA = round(percent_care_Giver_Informed_SIA * 100, 2),
            total_missed = ifelse(total_sampled < 60, (60 - total_sampled) + missed_child, missed_child)
          ) %>%
          filter(cluster >= 3 | is.na(cluster)) %>%
          mutate(
            roundNumber = toupper(roundNumber),
            roundNumber = case_when(
              str_detect(roundNumber, "0") ~ "Rnd0",
              str_detect(roundNumber, "1") ~ "Rnd1",
              str_detect(roundNumber, "2") ~ "Rnd2",
              str_detect(roundNumber, "3") ~ "Rnd3",
              str_detect(roundNumber, "4") ~ "Rnd4",
              str_detect(roundNumber, "5") ~ "Rnd5",
              str_detect(roundNumber, "6") ~ "Rnd6",
              TRUE ~ roundNumber
            ),
            Status = case_when(total_missed <= 3 ~ "Pass", TRUE ~ "Fail"),
            Performance = case_when(
              total_missed < 4 ~ "high",
              total_missed < 9 ~ "moderate",
              total_missed < 20 ~ "poor",
              TRUE ~ "very poor"
            )
          )
        
        FI <- F2 %>%
          mutate(
            Vaccine.type = case_when(
              str_detect(Response, "BITTOU|MENAKA-mOPV2|BAMAKO-mOPV2|KANKAN-mOPV|MLI-12DS-01-2021-mOPV2|CONAKRY-mOPV|Ouagadogou|Bangui 1|GOTHEY|YOPOUGON|Golfe|MDG-2023-03-01_bOPV|BEN-xxDS-02-2020|BEN-26DS-08-2020|Chavuma-mOPV|Luapula-mOPV") ~ "mOPV",
              str_detect(Response, "nOPV|VPOn|TSHUAPA|Tanganyika|Liberia|Mauritania|KOUIBLY|Sierra Leone|SEN|CEN|MAL|BEN-39DS-01-2021|BERTOUA|EBOLOWA|EXNORD|ExtNord2023|ADDIS ABABA|Mekelle|AMANSIE SOUTH|CAF-2020-002|CENBLOCK|CENTRALBLK|CHA-17DS-02-2020|DONOMANGA|GNBnOPV|GOLFE|GOTHEYE|KEN-13DS-02-2021|MopUp2022|SSD-79DS-09-2020|ALG-2023-09-01_nOPV|ALG-2024-01-01_nOPV|nOPV2022|nOPV2023|nVPO|nVPO_Maradi|nVPO_Zinder|nVPO2|May2021|OPVb2021|OPVb2022|RSSmOPV10C2021|SEN_VPOn|UGAnOPV|VPOb|VPOb13ProV|n_OPV") ~ "nOPV2",
              str_detect(Response, "BOPV|bOPV|OPVb|WPV1") ~ "bOPV",
              TRUE ~ NA_character_
            )
          )
        
        # Preparedness lookup
        if (file.exists(preparedness_file)) {
          tryCatch({
            date_data <- readxl::read_excel(preparedness_file)
            
            date_data <- date_data |>
              mutate(`Round Number` = case_when(
                `Round Number` == "Round 0" ~ "Rnd0",
                `Round Number` == "Round 1" ~ "Rnd1",
                `Round Number` == "Round 2" ~ "Rnd2",
                `Round Number` == "Round 3" ~ "Rnd3",
                `Round Number` == "Round 4" ~ "Rnd4",
                `Round Number` == "Round 5" ~ "Rnd5",
                `Round Number` == "Round 6" ~ "Rnd6",
                TRUE ~ `Round Number`
              ))
            
            data_lookup <- date_data |>
              rename(
                Response = `OBR Name`,
                Vaccine.type = Vaccines,
                roundNumber = `Round Number`
              ) |>
              mutate(round_start_date = as_date(`Round Start Date`)) |>
              mutate(
                start_date = round_start_date + 4,
                end_date = as_date(start_date) + 1
              )
            
            lookup_table <- data_lookup |>
              select(Response, Vaccine.type, roundNumber, round_start_date, start_date, end_date) |>
              as_tibble() |>
              mutate(
                start_date = as_date(start_date),
                end_date = as_date(end_date),
                round_start_date = as_date(round_start_date)
              )
            
            F4 <- FI |>
              left_join(lookup_table, by = c("Response", "Vaccine.type", "roundNumber")) |>
              mutate(
                start_date = coalesce(start_date.y, as_date(start_date.x)),
                end_date = coalesce(end_date.y, as_date(end_date.x)),
                round_start_date = coalesce(round_start_date, start_date - days(4))
              ) |>
              select(-any_of(c("start_date.x", "start_date.y", "end_date.x", "end_date.y"))) |>
              filter(District != "NA")
          }, error = function(e) {
            F4 <- FI %>% filter(District != "NA")
          })
        } else {
          F4 <- FI %>% filter(District != "NA")
        }
        
        F5 <- F4 %>%
          mutate(
            tot_r = r_Non_Compliance + r_House_not_visited + r_childabsent +
              r_Child_was_asleep + r_Child_is_a_visitor + r_Vaccinated_but_not_FM,
            other_r = ifelse((total_missed - tot_r) < 0, 0, (total_missed - tot_r)),
            Country = case_when(
              Country == "DRC" ~ "RDC",
              Country == "Camerooun" ~ "CAE",
              Country == "CAMEROON" ~ "CAE",
              Country == "BURKINA_FASO" ~ "BFA",
              Country == "Ethiopia" ~ "ETH",
              Country == "ZAMBIA" ~ "ZMB",
              Country == "BENIN" ~ "BEN",
              Country == "CHAD" ~ "CHD",
              TRUE ~ Country
            )
          ) %>%
          select(
            country = Country,
            province = Region,
            district = District,
            response = Response,
            vaccine.type = Vaccine.type,
            roundNumber,
            numbercluster = cluster,
            round_start_date,
            lqas_start_date = start_date,
            lqas_end_date   = end_date,
            male_sampled,
            female_sampled,
            total_sampled,
            male_vaccinated,
            female_vaccinated,
            total_vaccinated,
            total_missed,
            status = Status,
            performance = Performance,
            r_non_compliance        = r_Non_Compliance,
            r_house_not_visited     = r_House_not_visited,
            r_childabsent,
            r_child_was_asleep      = r_Child_was_asleep,
            r_child_is_a_visitor    = r_Child_is_a_visitor,
            r_vaccinated_but_not_FM = r_Vaccinated_but_not_FM,
            other_r,
            prct_care_giver_informed_SIA = percent_care_Giver_Informed_SIA
          ) %>%
          mutate(lqas_end_date = as.Date(lqas_end_date)) %>%
          arrange(lqas_start_date)
        
        F6 <- F5 %>%
          mutate(
            across(
              c(
                r_non_compliance, r_house_not_visited, r_childabsent, r_child_was_asleep,
                r_child_is_a_visitor, r_vaccinated_but_not_FM, other_r
              ),
              ~ ifelse(total_missed == 0, 0, (.x / total_missed) * 100),
              .names = "prct_{.col}"
            )
          ) %>%
          mutate(across(starts_with("prct_"), ~ round(.x, 2))) |>
          mutate(
            rnd_distinct = paste(country, province, district, response, roundNumber, sep = "_")
          ) |>
          distinct(rnd_distinct, .keep_all = TRUE)
        
        # Write output
        tryCatch({
          readr::write_csv(F6, output_file)
          
          updated_log <- updated_log %>%
            filter(file_name != !!file_name) %>%
            bind_rows(tibble(
              file_name = file_name,
              last_modified = current_mtime,
              file_size = current_size,
              processed_at = now(),
              records_processed = nrow(F6),
              output_file = output_file
            ))
          
          processing_results$successful <- c(processing_results$successful, file_name)
          
        }, error = function(e) {
          processing_results$failed <- c(processing_results$failed, file_name)
        })
      } else {
        processing_results$failed <- c(processing_results$failed, file_name)
        next
      }
    }
    
    # Save log
    readr::write_csv(updated_log, log_path)
  }
  
  # ============================================================
  # POST-PROCESSING
  # ============================================================
  
  post_script_results <- list(
    combine = FALSE,
    standardize = FALSE,
    prepare = FALSE
  )
  
  # Post script 1: Combine all aggregated data
  update_progress("post1", "Running: Combine_lqas_all_ctries.R", 65)
  
  # Find all Level1 CSV files
  level1_files <- list.files(output_dir_level1, pattern = "\\.csv$", full.names = TRUE)
  
  if (length(level1_files) > 0) {
    # Read and combine all files
    combined_data <- map_dfr(level1_files, function(f) {
      tryCatch({
        read_csv(f, show_col_types = FALSE)
      }, error = function(e) NULL)
    })
    
    if (!is.null(combined_data) && nrow(combined_data) > 0) {
      # Save combined data
      combined_path <- file.path(repo_input_dir, "AFRO_LQAS_combined.csv")
      write_csv(combined_data, combined_path)
      post_script_results$combine <- TRUE
    }
  }
  
  # Post script 2: Standardize names
  update_progress("post2", "Running: AFRO_LQAS_geoname_cleaning.R", 75)
  
  combined_file <- file.path(repo_input_dir, "AFRO_LQAS_combined.csv")
  if (file.exists(combined_file)) {
    tryCatch({
      # Read combined data
      df <- read_csv(combined_file, show_col_types = FALSE)
      
      if (nrow(df) > 0) {
        # Apply standardization logic
        if ("country" %in% names(df)) {
          df <- df %>%
            mutate(
              country_code = case_when(
                country == "RDC" ~ "COD",
                country == "CAE" ~ "CMR",
                country == "BFA" ~ "BFA",
                country == "ETH" ~ "ETH",
                country == "ZMB" ~ "ZMB",
                country == "BEN" ~ "BEN",
                country == "CHD" ~ "TCD",
                country == "GHA" ~ "GHA",
                country == "ALG" ~ "DZA",
                country == "NGA" ~ "NGA",
                country == "NER" ~ "NER",
                country == "CMR" ~ "CMR",
                country == "TCD" ~ "TCD",
                country == "CAF" ~ "CAF",
                country == "MRT" ~ "MRT",
                country == "MLI" ~ "MLI",
                country == "GIN" ~ "GIN",
                country == "TGO" ~ "TGO",
                country == "CIV" ~ "CIV",
                country == "SLE" ~ "SLE",
                country == "LBR" ~ "LBR",
                country == "GNB" ~ "GNB",
                country == "GMB" ~ "GMB",
                country == "SEN" ~ "SEN",
                country == "AGO" ~ "AGO",
                country == "BWA" ~ "BWA",
                country == "BDI" ~ "BDI",
                country == "ERI" ~ "ERI",
                country == "SWZ" ~ "SWZ",
                country == "ETH" ~ "ETH",
                country == "KEN" ~ "KEN",
                country == "LSO" ~ "LSO",
                country == "MDG" ~ "MDG",
                country == "MWI" ~ "MWI",
                country == "MUS" ~ "MUS",
                country == "MOZ" ~ "MOZ",
                country == "NAM" ~ "NAM",
                country == "RWA" ~ "RWA",
                country == "SYC" ~ "SYC",
                country == "ZAF" ~ "ZAF",
                country == "SSD" ~ "SSD",
                country == "TZA" ~ "TZA",
                country == "UGA" ~ "UGA",
                country == "ZWE" ~ "ZWE",
                country == "COD" ~ "COD",
                country == "COG" ~ "COG",
                country == "GAB" ~ "GAB",
                country == "GNQ" ~ "GNQ",
                TRUE ~ country
              ),
              AFRO_block = case_when(
                country_code %in% c("NGA", "NER", "CMR", "TCD", "CAF") ~ "LCB",
                country_code %in% c("DZA", "BFA", "MRT", "MLI", "GIN", "GHA", "TGO", "BEN",
                                    "CIV", "SLE", "LBR", "GNB", "GMB", "SEN") ~ "WA",
                country_code %in% c("AGO", "BWA", "BDI", "ERI", "SWZ", "ETH", "KEN", "LSO",
                                    "MDG", "MWI", "MUS", "MOZ", "NAM", "RWA", "SYC",
                                    "ZAF", "SSD", "TZA", "UGA", "ZMB", "ZWE") ~ "ESA",
                country_code == "COD" ~ "DRC",
                country_code %in% c("COG", "GAB", "GNQ") ~ "ECA",
                TRUE ~ "Other"
              )
            )
        }
        
        # Save standardized data
        standardized_path <- file.path(repo_input_dir, "AFRO_LQAS_data_c.csv")
        write_csv(df, standardized_path)
        post_script_results$standardize <- TRUE
      }
    }, error = function(e) {
      message("Error in standardization step: ", e$message)
    })
  }
  
  # Build district store
  update_progress("building", "Building district store with analytics...", 85)
  afro_clean_csv <- file.path(repo_input_dir, "AFRO_LQAS_data_c.csv")
  
  store_built <- FALSE
  if (file.exists(afro_clean_csv)) {
    tryCatch({
      df <- readr::read_csv(afro_clean_csv, show_col_types = FALSE)
      
      if (nrow(df) > 0) {
        # Add country_code if missing
        if (!"country_code" %in% names(df)) {
          df <- df %>%
            mutate(
              country_code = case_when(
                country == "RDC" ~ "COD",
                country == "CAE" ~ "CMR",
                country == "BFA" ~ "BFA",
                country == "ETH" ~ "ETH",
                country == "ZMB" ~ "ZMB",
                country == "BEN" ~ "BEN",
                country == "CHD" ~ "TCD",
                country == "GHA" ~ "GHA",
                country == "ALG" ~ "DZA",
                TRUE ~ country
              )
            )
        }
        
        # Add AFRO_block if missing
        if (!"AFRO_block" %in% names(df)) {
          df <- df %>%
            mutate(
              AFRO_block = case_when(
                country_code %in% c("NGA", "NER", "CMR", "TCD", "CAF") ~ "LCB",
                country_code %in% c("DZA", "BFA", "MRT", "MLI", "GIN", "GHA", "TGO", "BEN",
                                    "CIV", "SLE", "LBR", "GNB", "GMB", "SEN") ~ "WA",
                country_code %in% c("AGO", "BWA", "BDI", "ERI", "SWZ", "ETH", "KEN", "LSO",
                                    "MDG", "MWI", "MUS", "MOZ", "NAM", "RWA", "SYC",
                                    "ZAF", "SSD", "TZA", "UGA", "ZMB", "ZWE") ~ "ESA",
                country_code == "COD" ~ "DRC",
                country_code %in% c("COG", "GAB", "GNQ") ~ "ECA",
                TRUE ~ "Other"
              )
            )
        }
        
        store <- build_district_store(df)
        store <- build_store_analytics(store)
        store$fuzzy <- build_fuzzy_index(store)
        
        # Save to dashboard folder
        out_rds <- file.path(dashboard_input_dir, "AFRO_LQAS_district_store.rds")
        out_qs  <- file.path(dashboard_input_dir, "AFRO_LQAS_district_store.qs")
        
        saveRDS(store, out_rds)
        qs::qsave(store, out_qs)
        
        store_built <- TRUE
      }
    }, error = function(e) {
      message("Error building store: ", e$message)
    })
  }
  
  # Post script 3: Prepare dashboard inputs
  update_progress("post3", "Running: prepare_dashboard_inputs.R", 95)
  
  if (file.exists(afro_clean_csv)) {
    tryCatch({
      # Create dashboard inputs
      df <- read_csv(afro_clean_csv, show_col_types = FALSE)
      
      if (nrow(df) > 0) {
        # Create summary tables
        country_summary <- df %>%
          group_by(country, country_code, AFRO_block) %>%
          summarise(
            n_districts = n_distinct(district),
            n_rounds = n(),
            avg_coverage = mean(total_vaccinated / total_sampled, na.rm = TRUE) * 100,
            .groups = "drop"
          )
        
        performance_summary <- df %>%
          group_by(country, performance) %>%
          summarise(n = n(), .groups = "drop") %>%
          pivot_wider(names_from = performance, values_from = n, values_fill = 0)
        
        # Save to dashboard folder
        write_csv(country_summary, file.path(dashboard_input_dir, "country_summary.csv"))
        write_csv(performance_summary, file.path(dashboard_input_dir, "performance_summary.csv"))
        
        post_script_results$prepare <- TRUE
      }
    }, error = function(e) {
      message("Error in prepare step: ", e$message)
    })
  }
  
  # Complete
  update_progress("complete", "Repository build complete!", 100)
  
  # Return results
  list(
    status = if (post_script_results$combine || post_script_results$standardize || store_built) "complete" else "error",
    files_processed = length(processing_results$successful),
    files_special = length(processing_results$special),
    files_failed = length(processing_results$failed),
    post_scripts = post_script_results,
    store_built = store_built,
    store_path = if (store_built) dashboard_input_dir else NULL,
    log_path = log_path
  )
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
        background-color: var(--bg) !important;
        color: var(--text) !important;
        font-family: Inter, system-ui, -apple-system, Segoe UI, Roboto, Arial, sans-serif !important;
      }

      .container-fluid{ max-width: 1400px; }

      .well, .sidebarPanel{
        background: var(--panel) !important;
        border: 1px solid var(--border) !important;
        color: var(--text) !important;
        border-radius: var(--radius) !important;
        box-shadow: var(--shadow2) !important;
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

      .nav-tabs {
        border-bottom: 1px solid var(--border);
        margin-bottom: 20px;
      }
      
      .nav-tabs > li > a {
        color: var(--text);
        font-weight: 600;
        border: none;
        background: transparent;
        padding: 10px 20px;
        margin-right: 5px;
        border-radius: 30px 30px 0 0;
      }
      
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: var(--accent);
        background: var(--panel2);
        border: 1px solid var(--border);
        border-bottom-color: transparent;
        font-weight: 800;
      }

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

      .btn{
        border-radius: 12px !important;
        border: 1px solid rgba(0,0,0,0.10) !important;
        font-weight: 900;
      }
      .btn-primary{
        background: linear-gradient(135deg, rgba(47,107,255,0.95), rgba(140,82,255,0.85)) !important;
        border: 0 !important;
      }
      .btn-success{
        background: linear-gradient(135deg, #28a745, #20c997) !important;
        border: 0 !important;
        color: white !important;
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

      .progress{
        height: 26px;
        margin: 14px 0 10px 0;
        background-color: rgba(0,0,0,0.06);
        border-radius: 999px;
        overflow: hidden;
        border: 1px solid rgba(0,0,0,0.10);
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
      }

      .stats-grid{
        display: grid !important;
        grid-template-columns: repeat(4, minmax(0, 1fr)) !important;
        gap: 12px !important;
        margin-top: 14px !important;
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

      .stat-card::before{
        content:'';
        position:absolute;
        top:0; left:0; right:0;
        height: 4px;
        background: linear-gradient(90deg, rgba(35,196,131,0.95), rgba(47,107,255,0.95));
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

      .repo-summary{
        background: var(--panel2);
        border-radius: 14px;
        padding: 15px;
        margin-top: 15px;
        border: 1px solid var(--border);
      }
      .repo-summary-item{
        display: flex;
        justify-content: space-between;
        padding: 8px 0;
        border-bottom: 1px solid var(--border);
      }
      .repo-summary-item:last-child{
        border-bottom: none;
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

      Shiny.addCustomMessageHandler('update-repo-progress', function(data) {
        var progressBar = document.getElementById('repo_progress');
        if (progressBar) {
          progressBar.style.width = data.percent + '%';
          progressBar.textContent = data.percent + '%';
        }
        
        var stepEl = document.getElementById('repo_current_step');
        if (stepEl) stepEl.textContent = data.step_label;
        
        var messageEl = document.getElementById('repo_status_message');
        if (messageEl && data.message) messageEl.textContent = data.message;
      });

      Shiny.addCustomMessageHandler('update-form-progress', function(data) {
        var progressBar = document.getElementById('main_progress');
        if (progressBar && data.overall_progress !== undefined) {
          progressBar.style.width = data.overall_progress + '%';
          progressBar.textContent = Math.round(data.overall_progress) + '%';
        }
      });

      Shiny.addCustomMessageHandler('init-progress', function(data) {
        var progressBar = document.getElementById('main_progress');
        if (progressBar) {
          progressBar.style.width = '0%';
          progressBar.textContent = '0%';
        }
      });

      Shiny.addCustomMessageHandler('log-scroll', function(data){
        var el = document.querySelector('.log-box');
        if(el){ el.scrollTop = el.scrollHeight; }
      });
    "))
  ),
  
  div(class = "title-panel",
      h2("WHO AFRO - ONA Data Fetcher & Repository Builder", style = "margin:0;"),
      p("SIA Data Operations - LQAS Repository", style = "margin:5px 0 0 0;")
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      div(class = "ui-card",
          h5("Theme"),
          checkboxInput("dark_mode", "🌙 Dark mode", value = FALSE)
      ),
      
      div(class = "ui-card",
          h5("Authentication"),
          passwordInput("token", "ONA API Token", value = Sys.getenv("ONA_API_TOKEN", ""))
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
      )
    ),
    
    mainPanel(
      width = 9,
      
      tabsetPanel(
        id = "main_tabs",
        type = "tabs",
        
        # Tab 1: ONA Data Fetcher
        tabPanel(
          "ONA Data Fetcher",
          value = "fetcher",
          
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
          
          div(class = "row",
              div(class = "col-sm-6",
                  actionButton("run", "START FETCHING", class = "btn-primary btn-lg", width = "100%")
              ),
              div(class = "col-sm-6",
                  actionButton("clear_log", "Clear log", width = "100%")
              )
          ),
          br(),
          
          h4("Jobs to process:"),
          DTOutput("resolved_tbl_dt"),
          hr(),
          h4("Live Log:"),
          div(class = "log-box", textOutput("log", inline = FALSE)),
          hr(),
          h4("Latest Data Preview:"),
          DTOutput("preview")
        ),
        
        # Tab 2: Repository Builder
        tabPanel(
          "Repository Builder (AFRO LQAS)",
          value = "builder",
          
          div(class = "progress-panel",
              h4("Repository Build Progress", style = "margin-top: 0;"),
              
              div(class = "stage-badge",
                  span(id = "repo_current_step", "Ready"),
                  span(id = "repo_status_message", "")
              ),
              
              div(class = "progress",
                  div(id = "repo_progress", class = "progress-bar progress-bar-striped active",
                      style = "width: 0%; background: linear-gradient(90deg, #28a745, #20c997);",
                      "0%")
              ),
              
              div(class = "row",
                  div(class = "col-sm-12",
                      actionButton("build_repo", "BUILD AFRO LQAS REPOSITORY", 
                                   class = "btn-success btn-lg", width = "100%"),
                      br(), br()
                  )
              ),
              
              div(class = "repo-summary",
                  h5("Repository Settings"),
                  div(class = "repo-summary-item",
                      span("LQAS Input Folder:"),
                      strong("C:/Users/TOURE/Documents/PADACORD/LQAS/")
                  ),
                  div(class = "repo-summary-item",
                      span("Level1 Output:"),
                      strong("C:/Users/TOURE/Mes documents/REPOSITORIES/LQAS_raw_data/LQAS_level1/")
                  ),
                  div(class = "repo-summary-item",
                      span("Repository Input:"),
                      strong("C:/Users/TOURE/Documents/REPOSITORIES/input/")
                  ),
                  div(class = "repo-summary-item",
                      span("Dashboard Input:"),
                      strong("C:/Users/TOURE/Documents/AFRO-SIA_Dashboard/input/")
                  ),
                  div(class = "repo-summary-item",
                      span("Force Full Rebuild:"),
                      checkboxInput("force_full_rebuild", "Process all files (ignore log)", value = FALSE)
                  )
              )
          ),
          
          h4("Workflow Stages:"),
          div(class = "row",
              div(class = "col-sm-3",
                  div(class = "well", style = "text-align: center;",
                      h5("1. Raw Data Cleaning"),
                      p("Process LQAS files → Level1 CSVs")
                  )
              ),
              div(class = "col-sm-3",
                  div(class = "well", style = "text-align: center;",
                      h5("2. District Aggregation"),
                      p("Combine cleaned data")
                  )
              ),
              div(class = "col-sm-3",
                  div(class = "well", style = "text-align: center;",
                      h5("3. Name Standardization"),
                      p("Standardize country/province/district names")
                  )
              ),
              div(class = "col-sm-3",
                  div(class = "well", style = "text-align: center;",
                      h5("4. District Store"),
                      p("Build analytics + fuzzy indexes")
                  )
              )
          ),
          
          hr(),
          
          h4("Repository Build Log:"),
          div(class = "log-box", style = "height: 300px;",
              verbatimTextOutput("repo_log")
          ),
          
          hr(),
          
          h4("Build Results:"),
          uiOutput("repo_results")
        )
      )
    )
  )
)

# ------------------------------------------------------------
# Server
# ------------------------------------------------------------
server <- function(input, output, session) {
  
  rv <- reactiveValues(
    log_lines = character(),
    repo_log_lines = character(),
    manifest = data.table(),
    last_dt = NULL,
    repo_result = NULL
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
  
  # Theme toggle
  set_theme <- function(is_dark) {
    if (isTRUE(is_dark)) {
      shinyjs::runjs("document.documentElement.classList.add('dark');")
    } else {
      shinyjs::runjs("document.documentElement.classList.remove('dark');")
    }
  }
  
  observeEvent(input$dark_mode, {
    set_theme(isTRUE(input$dark_mode))
  }, ignoreInit = FALSE)
  
  # Progress updates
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
  
  # Log functions
  add_log <- function(line) {
    rv$log_lines <- c(rv$log_lines, sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), line))
    if (length(rv$log_lines) > 250) rv$log_lines <- tail(rv$log_lines, 250)
    session$sendCustomMessage("log-scroll", list())
  }
  
  add_repo_log <- function(line) {
    rv$repo_log_lines <- c(rv$repo_log_lines, sprintf("[%s] %s", format(Sys.time(), "%H:%M:%S"), line))
    if (length(rv$repo_log_lines) > 250) rv$repo_log_lines <- tail(rv$repo_log_lines, 250)
  }
  
  output$log <- renderText({ paste(rv$log_lines, collapse = "\n") })
  output$repo_log <- renderText({ paste(rv$repo_log_lines, collapse = "\n") })
  
  observeEvent(input$clear_log, { rv$log_lines <- character() })
  
  # UI outputs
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
  
  output$repo_results <- renderUI({
    req(rv$repo_result)
    
    res <- rv$repo_result
    
    status_color <- if (res$status == "complete") "green" else "red"
    
    div(class = "repo-summary",
        h4("Build Results", style = paste0("color: ", status_color, ";")),
        div(class = "repo-summary-item",
            span("Status:"),
            strong(res$status)
        ),
        div(class = "repo-summary-item",
            span("Files Processed:"),
            strong(res$files_processed)
        ),
        div(class = "repo-summary-item",
            span("Special Cases:"),
            strong(res$files_special)
        ),
        div(class = "repo-summary-item",
            span("Failed Files:"),
            strong(res$files_failed, style = if (res$files_failed > 0) "color: red;" else "")
        ),
        div(class = "repo-summary-item",
            span("Combine Step:"),
            strong(if (res$post_scripts$combine) "✅ OK" else "❌ Failed")
        ),
        div(class = "repo-summary-item",
            span("Standardize Step:"),
            strong(if (res$post_scripts$standardize) "✅ OK" else "❌ Failed")
        ),
        div(class = "repo-summary-item",
            span("Prepare Step:"),
            strong(if (res$post_scripts$prepare) "✅ OK" else "❌ Failed")
        ),
        div(class = "repo-summary-item",
            span("District Store Built:"),
            strong(if (res$store_built) "✅ Yes" else "❌ No")
        ),
        if (!is.null(res$store_path)) {
          div(class = "repo-summary-item",
              span("Store Location:"),
              strong(res$store_path)
          )
        },
        div(class = "repo-summary-item",
            span("Log File:"),
            strong(basename(res$log_path))
        )
    )
  })
  
  # Apply theme on load
  observe({
    session$onFlushed(function() {
      session$sendCustomMessage("init-progress", list())
      set_theme(isTRUE(isolate(input$dark_mode)))
    }, once = TRUE)
  })
  
  # Job selection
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
  
  output$preview <- renderDT({
    if (is.null(rv$last_dt)) return(NULL)
    datatable(
      head(as.data.frame(rv$last_dt), 20),
      options = list(scrollX = TRUE, pageLength = 6, dom = "tip", autoWidth = TRUE),
      rownames = FALSE
    )
  })
  
  # ONA FETCHER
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
    
    session$sendCustomMessage("clear-form-progress", list())
    shinyjs::enable("run")
  })
  
  # REPOSITORY BUILDER
  observeEvent(input$build_repo, {
    
    shinyjs::disable("build_repo")
    rv$repo_log_lines <- character()
    rv$repo_result <- NULL
    
    add_repo_log("🚀 Starting AFRO LQAS Repository Builder...")
    add_repo_log("📁 LQAS Input: C:/Users/TOURE/Documents/PADACORD/LQAS/")
    add_repo_log("📁 Level1 Output: C:/Users/TOURE/Mes documents/REPOSITORIES/LQAS_raw_data/LQAS_level1/")
    add_repo_log("📁 Repository Input: C:/Users/TOURE/Documents/REPOSITORIES/input/")
    add_repo_log("📁 Dashboard Input: C:/Users/TOURE/Documents/AFRO-SIA_Dashboard/input/")
    
    if (input$force_full_rebuild) {
      add_repo_log("🔄 Force full rebuild enabled - processing all files")
    }
    
    # Progress callback
    repo_progress <- function(step, step_label, percent, message) {
      session$sendCustomMessage("update-repo-progress", list(
        step = step,
        step_label = step_label,
        percent = round(percent),
        message = message
      ))
      
      add_repo_log(sprintf("[%s] %s", step_label, message %||% ""))
    }
    
    # Run the builder
    result <- tryCatch({
      build_afro_lqas_repository(
        force_full_run = input$force_full_rebuild,
        progress_callback = repo_progress
      )
    }, error = function(e) {
      add_repo_log(sprintf("❌ Error: %s", e$message))
      list(
        status = "error",
        error = e$message,
        files_processed = 0,
        files_special = 0,
        files_failed = 0,
        post_scripts = list(combine = FALSE, standardize = FALSE, prepare = FALSE),
        store_built = FALSE,
        log_path = ""
      )
    })
    
    rv$repo_result <- result
    
    if (result$status == "complete") {
      add_repo_log("✅ Repository build complete!")
      add_repo_log(sprintf("📊 Processed: %d files, Special: %d, Failed: %d", 
                           result$files_processed, result$files_special, result$files_failed))
      
      if (result$store_built) {
        add_repo_log(sprintf("💾 District store saved to: %s", result$store_path))
      } else {
        add_repo_log("⚠️ District store not built (check AFRO_LQAS_data_c.csv)")
      }
    } else {
      add_repo_log("❌ Repository build failed")
    }
    
    session$sendCustomMessage("update-repo-progress", list(
      step = "complete",
      step_label = "Complete",
      percent = 100,
      message = "Build complete!"
    ))
    
    shinyjs::enable("build_repo")
  })
}

shinyApp(ui, server)