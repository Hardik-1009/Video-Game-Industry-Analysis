# ============================================================================
# STEAM API Video Game Scraper - Only for analysis & scraping purposes not for the APP (schema is totally different with missing columns)
# Focuses on: Ratings Analysis, Genre/Platform Performance, Pricing Insights
# Team 13 - MTH208 Project
# ============================================================================

# --- Parameters ---
CC         <- "US"
LANG       <- "en"
TARGET_N   <- 2000L
BUFFER_N   <- 4000L
OUT_CSV    <- "data/steam_2000_games_RAWGschema.csv"
CHECKPOINT_EVERY <- 200L

# --- Packages ---
need <- c("httr","jsonlite","dplyr","stringr","readr","tibble")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)
invisible(lapply(need, library, character.only = TRUE))

# --- Helpers ---
`%||%` <- function(x, y) if (is.null(x)) y else x
to_bool <- function(x) {
  if (is.logical(x)) return(x)
  if (is.numeric(x)) return(x != 0)
  if (is.character(x)) return(tolower(trimws(x)) %in% c("true","t","1","yes","y"))
  as.logical(x)
}
sleep_respecting_retry_after <- function(resp, fallback_sec) {
  ra <- headers(resp)[["retry-after"]]
  if (!is.null(ra)) {
    sec <- suppressWarnings(as.numeric(ra))
    if (is.finite(sec)) { Sys.sleep(sec); return(invisible()) }
  }
  Sys.sleep(runif(1, fallback_sec * 0.8, fallback_sec * 1.2))
}

# ============================================================
# STEP 1: Get app list
# ============================================================
message("Fetching Steam app list...")

apps_raw <- jsonlite::fromJSON("https://api.steampowered.com/ISteamApps/GetAppList/v2/")
apps <- tibble::as_tibble(apps_raw$applist$apps) %>%
  distinct(appid, .keep_all = TRUE) %>%
  filter(!is.na(name), nchar(name) > 0)

bad_pat <- "(?i)(soundtrack|demo|dlc|ost|editor|tool|test|server|sdk|trailer|beta|benchmark|dedicated server)"
apps_clean <- apps %>% filter(!stringr::str_detect(name, bad_pat), nchar(name) >= 3)

set.seed(42)
cand_ids <- sample(apps_clean$appid, min(BUFFER_N, nrow(apps_clean)))

# ============================================================
# STEP 2: Steam -> RAWG schema row
# ============================================================
steam_app_to_rawg_schema <- function(d) {
  
  rel_year <- {
    dt <- d$release_date$date %||% NA
    suppressWarnings(as.integer(sub(".*?(\\d{4}).*", "\\1", dt)))
  }
  
  has_pc    <- to_bool(d$platforms$windows %||% NA)
  has_mac   <- to_bool(d$platforms$mac %||% NA)
  has_linux <- to_bool(d$platforms$linux %||% NA)
  
  has_playst <- FALSE
  has_xbox   <- FALSE
  has_ninter <- FALSE
  
  platform_count <- sum(c(has_pc, has_mac, has_linux), na.rm = TRUE)
  platform_strategy <- if (platform_count > 1) "Multi-Platform" else "Exclusive"
  is_multiplatform  <- platform_count > 1
  
  primary_genre <- if (is.data.frame(d$genres) && nrow(d$genres) > 0)
    d$genres$description[1] else NA
  
  mc <- d$metacritic$score %||% NA_real_
  
  price_final    <- (d$price_overview$final %||% NA_real_) / 100
  price_currency <- d$price_overview$currency %||% NA
  
  data.frame(
    name                = d$name %||% NA,
    release_year        = rel_year,
    rating              = ifelse(!is.na(mc), mc / 20, NA),   # 0–5 scale
    rating_normalized   = mc,                                # 0–100 Metacritic
    metacritic_score    = mc,
    playtime_hours      = NA_real_,
    ratings_count       = d$recommendations$total %||% NA,
    primary_genre       = primary_genre,
    platform_strategy   = platform_strategy,
    platform_count      = platform_count,
    is_multiplatform    = is_multiplatform,
    has_pc              = has_pc,
    has_playst          = has_playst,
    has_xbox            = has_xbox,
    has_ninter          = has_ninter,
    playtime_category   = NA,
    rating_difference   = NA,
    rating_agreement    = NA,
    completion_rate     = NA,
    drop_rate           = NA,
    steam_appid         = as.integer(d$steam_appid %||% NA),
    is_free             = to_bool(d$is_free %||% NA),
    price_final         = price_final,
    price_currency      = price_currency,
    stringsAsFactors    = FALSE
  )
}

# ============================================================
# STEP 3: 429-safe fetcher
# ============================================================
get_appdetails_rawgish <- function(appid) {
  url <- modify_url("https://store.steampowered.com/api/appdetails",
                    query = list(appids = appid, cc = CC, l = LANG))
  
  Sys.sleep(runif(1, 1.2, 1.8))
  
  resp <- try(GET(url, add_headers(`User-Agent`="steam-dashboard/1.0")), silent = TRUE)
  
  if (inherits(resp, "try-error")) return(NULL)
  
  sc <- status_code(resp)
  
  if (sc == 200) {
    entry <- jsonlite::fromJSON(content(resp, as="text"), simplifyVector = FALSE)[[as.character(appid)]]
    if (is.null(entry) || isFALSE(entry$success) || is.null(entry$data)) return(NULL)
    d <- entry$data
    if (!is.null(d$type) && d$type != "game") return(NULL)
    return(steam_app_to_rawg_schema(d))
  }
  
  if (sc == 429 || sc >= 500) {
    sleep_respecting_retry_after(resp, 2.5)
    return(get_appdetails_rawgish(appid))
  }
  
  return(NULL)
}

# ============================================================
# STEP 4: Fetch Loop (resume-safe)
# ============================================================
accum <- if (file.exists(OUT_CSV)) readr::read_csv(OUT_CSV, show_col_types = FALSE) else tibble::tibble()

if (nrow(accum)) {
  have_ids <- suppressWarnings(as.integer(accum$steam_appid))
  cand_ids <- setdiff(cand_ids, have_ids)
}

for (i in seq_along(cand_ids)) {
  if (nrow(accum) >= TARGET_N) break
  
  row <- get_appdetails_rawgish(cand_ids[i])
  if (is.null(row)) next
  
  accum <- bind_rows(accum, row)
  
  if (nrow(accum) %% 50 == 0) message("Fetched: ", nrow(accum), "/", TARGET_N)
  if (nrow(accum) %% CHECKPOINT_EVERY == 0) {
    write_csv(accum, OUT_CSV)
    message("Checkpoint saved...")
  }
}

accum <- distinct(accum, steam_appid, .keep_all = TRUE) |> slice_head(n = TARGET_N)

write_csv(accum, OUT_CSV)
message("✅ Saved ", nrow(accum), " Steam games → ", OUT_CSV)
