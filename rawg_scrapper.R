# ============================================================================
# RAWG API Video Game Scraper - Optimized for EDA & Shiny Dashboard
# Focuses on: Ratings Analysis, Genre/Platform Performance, Pricing Insights
# Team 13 - MTH208 Project
# ============================================================================

library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)

# ============================================================================
# CONFIGURATION
# ============================================================================

RAWG_API_KEY <- "443d46eb081d4d798d1f323bd350fb20" ## Apologies for exposing it, free anyways :)
BASE_URL <- "https://api.rawg.io/api"

# Scraping settings
TARGET_GAMES <- 2000
PAGE_SIZE <-  40
RATE_LIMIT <- 0.5
MIN_YEAR <- 2000  

# ============================================================================
# UTILITY FUNCTIONS
# ============================================================================

safe_get <- function(x, default = NA) {
  if (is.null(x) || length(x) == 0) return(default)
  return(x)
}

extract_list <- function(items, field = "name") {
  if (is.null(items) || length(items) == 0) return(NA)
  names_vec <- sapply(items, function(x) {
    if (is.list(x) && !is.null(x[[field]])) {
      safe_get(x[[field]], "")
    } else {
      ""
    }
  })
  result <- paste(names_vec[names_vec != ""], collapse = "; ")
  if (result == "") return(NA)
  return(result)
}

api_call <- function(url, delay = RATE_LIMIT) {
  Sys.sleep(delay)
  tryCatch({
    response <- GET(url, timeout(30))
    if (status_code(response) == 200) {
      return(content(response, as = "parsed"))
    }
    return(NULL)
  }, error = function(e) NULL)
}

# =================
# DATA COLLECTION
# =================

fetch_games_page <- function(page, min_year = MIN_YEAR) {
  current_year <- format(Sys.Date(), "%Y")
  url <- sprintf(
    "%s/games?key=%s&page=%d&page_size=%d&dates=%s-01-01,%s-12-31&metacritic=1,100&ordering=-added",
    BASE_URL, RAWG_API_KEY, page, PAGE_SIZE, min_year, current_year
  )
  api_call(url)
}

fetch_game_details <- function(game_id) {
  url <- sprintf("%s/games/%s?key=%s", BASE_URL, game_id, RAWG_API_KEY)
  api_call(url)
}

# Parse game data
parse_game <- function(game, details = NULL) {

  platforms <- game$platforms
  platform_names <- if (!is.null(platforms) && length(platforms) > 0) {
    sapply(platforms, function(p) {
      if (is.list(p) && !is.null(p$platform)) {
        safe_get(p$platform$name, "")
      } else {
        ""
      }
    })
  } else character(0)
  
  # Determine platform categories
  has_pc <- any(grepl("PC", platform_names, ignore.case = TRUE))
  has_playstation <- any(grepl("PlayStation", platform_names, ignore.case = TRUE))
  has_xbox <- any(grepl("Xbox", platform_names, ignore.case = TRUE))
  has_nintendo <- any(grepl("Nintendo", platform_names, ignore.case = TRUE))
  
  # Genre extraction
  genres <- extract_list(game$genres)
  primary_genre <- if (!is.null(game$genres) && length(game$genres) > 0) {
    if (is.list(game$genres[[1]])) {
      safe_get(game$genres[[1]]$name, "Unknown")
    } else {
      "Unknown"
    }
  } else "Unknown"
  
  # Build base data frame
  df <- data.frame(
    # Identifiers
    game_id = safe_get(game$id),
    name = safe_get(game$name, "Unknown"),
    slug = safe_get(game$slug),
    
    # Release Information
    released = safe_get(game$released),
    release_year = as.integer(format(as.Date(safe_get(game$released, "2000-01-01")), "%Y")),
    tba = safe_get(game$tba, FALSE),
    

    rawg_rating = safe_get(game$rating, 0),
    rawg_rating_top = safe_get(game$rating_top, 5),
    rawg_ratings_count = safe_get(game$ratings_count, 0),
    metacritic_score = safe_get(game$metacritic),
    

    playtime_hours = safe_get(game$playtime, 0),
    reviews_count = safe_get(game$reviews_text_count, 0),
    added_count = safe_get(game$added, 0),
    suggestions_count = safe_get(game$suggestions_count, 0),
    

    genres_all = genres,
    primary_genre = primary_genre,
    genre_count = length(game$genres),
    

    platforms_all = extract_list(game$platforms, "name"),
    platform_count = length(platform_names),
    has_pc = has_pc,
    has_playstation = has_playstation,
    has_xbox = has_xbox,
    has_nintendo = has_nintendo,
    is_multiplatform = length(platform_names) > 1,
    is_exclusive = length(platform_names) == 1,
    

    esrb_rating = if (is.list(game$esrb_rating)) {
      safe_get(game$esrb_rating$name)
    } else {
      NA
    },
    
    stringsAsFactors = FALSE
  )
  
  if (!is.null(details)) {
    
    rating_data <- list(exceptional = 0, recommended = 0, meh = 0, skip = 0)
    if (!is.null(details$ratings)) {
      for (r in details$ratings) {
        title <- tolower(safe_get(r$title, ""))
        if (title %in% names(rating_data)) {
          rating_data[[title]] <- safe_get(r$count, 0)
        }
      }
    }
    
    status <- details$added_by_status
    
    df$publishers = extract_list(details$publishers)
    df$developers = extract_list(details$developers)
    df$website = safe_get(details$website)
    
    # Social/Community metrics
    df$reddit_count = safe_get(details$reddit_count, 0)
    df$twitch_count = safe_get(details$twitch_count, 0)
    df$youtube_count = safe_get(details$youtube_count, 0)
    
    # Rating sentiment breakdown
    df$rating_exceptional = rating_data$exceptional
    df$rating_recommended = rating_data$recommended
    df$rating_meh = rating_data$meh
    df$rating_skip = rating_data$skip
    
    # User engagement status
    df$users_owned = safe_get(status$owned, 0)
    df$users_beaten = safe_get(status$beaten, 0)
    df$users_toplay = safe_get(status$toplay, 0)
    df$users_dropped = safe_get(status$dropped, 0)
    df$users_playing = safe_get(status$playing, 0)
  }
  
  return(df)
}

# =========================
# MAIN COLLECTION PIPELINE
# =========================

collect_game_data <- function(target = TARGET_GAMES, fetch_details = TRUE) {
  
  cat("\n╔══════════════════════════════════════════════════════════════╗\n")
  cat("║          RAWG Game Data Collection for EDA & Shiny          ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n\n")
  cat(sprintf("Target: %d games (with Metacritic scores)\n", target))
  cat(sprintf("Year range: %d - present\n", MIN_YEAR))
  cat(sprintf("Fetching details: %s\n\n", ifelse(fetch_details, "YES", "NO")))
  
  all_games <- list()
  page <- 1
  collected <- 0
  
  # Phase 1: Collect game lists
  cat("Phase 1: Collecting game lists...\n")
  
  while (collected < target) {
    response <- fetch_games_page(page)
    
    if (is.null(response) || is.null(response$results)) {
      warning(sprintf("Failed at page %d", page))
      break
    }
    
    for (game in response$results) {
      # Only include games with Metacritic scores for quality
      if (!is.null(game$metacritic) && game$metacritic > 0) {
        game_df <- parse_game(game)
        all_games[[length(all_games) + 1]] <- list(game_df)
        collected <- collected + 1
        
        if (collected %% 50 == 0) {
          cat(sprintf("\rCollected: %d/%d games", collected, target))
        }
        
        if (collected >= target) break
      }
    }
    
    if (is.null(response$`next`) || collected >= target) break
    page <- page + 1
  }
  
  cat(sprintf("\n✓ Phase 1 complete: %d games\n\n", collected))
  
  games_df <- bind_rows(all_games)
  # Phase 2: Fetch detailed info (optional but recommended)
  if (fetch_details) {
    cat("Phase 2: Fetching detailed information...\n")
    
    details_list <- list()
    for (i in 1:nrow(games_df)) {
      details <- fetch_game_details(games_df$game_id[i])
      
      if (!is.null(details)) {
        enhanced <- parse_game(details,details)
        details_list[[i]] <- enhanced
      }
      
      if (i %% 50 == 0) {
        cat(sprintf("\rFetching details: %d/%d", i, nrow(games_df)))
      }
    }
    
    games_df <- bind_rows(details_list)
    cat(sprintf("\n✓ Phase 2 complete\n\n"))
  }
  
  return(games_df)
}

# ===============================================
# DATA ENRICHMENT - CALCULATED VARIABLES FOR EDA
# ===============================================

enrich_for_analysis <- function(df) {
  
  cat("Enriching data with calculated variables...\n\n")
  
  df_enriched <- df %>%
    mutate(
      # === QUESTION 1: Critic vs User Agreement ===
      # Normalize RAWG rating to 0-100 scale to compare with Metacritic
      rawg_rating_normalized = (rawg_rating / 5) * 100,
      rating_difference = rawg_rating_normalized - metacritic_score,
      rating_agreement = abs(rating_difference) <= 10,  # Within 10 points
      
      # === QUESTION 2: Genre/Platform Performance ===
      # Performance score combining rating and popularity
      performance_score = (rawg_rating / rawg_rating_top) * log1p(rawg_ratings_count),
      
      # Platform categories for analysis
      platform_category = case_when(
        has_pc & has_playstation & has_xbox ~ "PC + Consoles",
        has_pc & (has_playstation | has_xbox) ~ "PC + Console",
        has_playstation & has_xbox ~ "Multi-Console",
        has_pc ~ "PC Exclusive",
        has_playstation ~ "PlayStation Exclusive",
        has_xbox ~ "Xbox Exclusive",
        has_nintendo ~ "Nintendo Exclusive",
        TRUE ~ "Other"
      ),
      
      # === QUESTION 3: Multi-platform vs Exclusive ===
      platform_strategy = ifelse(is_multiplatform, "Multi-Platform", "Exclusive"),
      
      # === QUESTION 5: Playtime vs Satisfaction ===
      has_substantial_playtime = playtime_hours >= 10,
      playtime_category = case_when(
        playtime_hours < 5 ~ "Short (< 5hrs)",
        playtime_hours < 15 ~ "Medium (5-15hrs)",
        playtime_hours < 40 ~ "Long (15-40hrs)",
        playtime_hours >= 40 ~ "Very Long (40+hrs)",
        TRUE ~ "Unknown"
      ),
      
      # Engagement metrics
      total_users = users_owned + users_beaten + users_toplay + 
        users_dropped + users_playing,
      completion_rate = ifelse(total_users > 0, users_beaten / total_users, NA),
      drop_rate = ifelse(total_users > 0, users_dropped / total_users, NA),
      active_rate = ifelse(total_users > 0, users_playing / total_users, NA),
      
      # Rating sentiment
      total_ratings = rating_exceptional + rating_recommended + rating_meh + rating_skip,
      positive_sentiment = ifelse(total_ratings > 0,
                                  (rating_exceptional + rating_recommended) / total_ratings,
                                  NA),
      
      # Quality indicators
      is_highly_rated = rawg_rating >= 4.0,
      is_critically_acclaimed = !is.na(metacritic_score) & metacritic_score >= 80,
      is_popular = rawg_ratings_count >= 100,
      
      # Time-based
      years_since_release = as.integer(format(Sys.Date(), "%Y")) - release_year,
      is_recent = years_since_release <= 3,
      release_decade = paste0(floor(release_year / 10) * 10, "s"),
      
      # Social reach
      total_social = reddit_count + twitch_count + youtube_count,
      has_community = total_social > 100
    )
  
  return(df_enriched)
}

# =======================
# DATA QUALITY & SUMMARY
# =======================

generate_eda_summary <- function(df) {
  
  cat("\n╔══════════════════════════════════════════════════════════════╗\n")
  cat("║                    DATASET SUMMARY FOR EDA                   ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n\n")
  
  cat(sprintf("📊 DATASET OVERVIEW\n"))
  cat(sprintf("   Total Games: %d\n", nrow(df)))
  cat(sprintf("   Variables: %d\n", ncol(df)))
  cat(sprintf("   Date Range: %d - %d\n", 
              min(df$release_year, na.rm = TRUE),
              max(df$release_year, na.rm = TRUE)))
  
  cat(sprintf("\n🎯 QUESTION 1: Critic vs User Agreement\n"))
  cat(sprintf("   Games with both ratings: %d (%.1f%%)\n",
              sum(!is.na(df$rating_difference)),
              100 * mean(!is.na(df$rating_difference), na.rm = TRUE)))
  cat(sprintf("   Agreement rate: %.1f%%\n",
              100 * mean(df$rating_agreement, na.rm = TRUE)))
  cat(sprintf("   Avg difference: %.2f points\n",
              mean(abs(df$rating_difference), na.rm = TRUE)))
  
  cat(sprintf("\n🎮 QUESTION 2: Genre & Platform Performance\n"))
  genre_summary <- df %>%
    filter(!is.na(primary_genre)) %>%
    group_by(primary_genre) %>%
    summarise(
      count = n(),
      avg_rating = mean(rawg_rating, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(count)) %>%
    head(5)
  cat("   Top 5 Genres:\n")
  print(genre_summary, row.names = FALSE)
  
  cat(sprintf("\n📱 QUESTION 3: Platform Strategy\n"))
  cat(sprintf("   Multi-platform: %d (%.1f%%)\n",
              sum(df$is_multiplatform, na.rm = TRUE),
              100 * mean(df$is_multiplatform, na.rm = TRUE)))
  cat(sprintf("   Exclusive: %d (%.1f%%)\n",
              sum(df$is_exclusive, na.rm = TRUE),
              100 * mean(df$is_exclusive, na.rm = TRUE)))
  cat(sprintf("   Avg rating - Multi: %.2f vs Exclusive: %.2f\n",
              mean(df$rawg_rating[df$is_multiplatform], na.rm = TRUE),
              mean(df$rawg_rating[df$is_exclusive], na.rm = TRUE)))
  
  cat(sprintf("\n⏱️  QUESTION 5: Playtime vs Satisfaction\n"))
  cat(sprintf("   Games with playtime data: %d (%.1f%%)\n",
              sum(df$playtime_hours > 0, na.rm = TRUE),
              100 * mean(df$playtime_hours > 0, na.rm = TRUE)))
  cat(sprintf("   Avg playtime: %.1f hours\n",
              mean(df$playtime_hours, na.rm = TRUE)))
  
  playtime_summary <- df %>%
    filter(playtime_hours > 0) %>%
    group_by(playtime_category) %>%
    summarise(
      count = n(),
      avg_rating = mean(rawg_rating, na.rm = TRUE),
      .groups = "drop"
    )
  cat("   Playtime vs Rating:\n")
  print(playtime_summary, row.names = FALSE)
  
  cat(sprintf("\n📈 DATA QUALITY METRICS\n"))
  cat(sprintf("   Complete cases: %d (%.1f%%)\n",
              sum(complete.cases(df)),
              100 * mean(complete.cases(df))))
  cat(sprintf("   Missing Metacritic: %d (%.1f%%)\n",
              sum(is.na(df$metacritic_score)),
              100 * mean(is.na(df$metacritic_score))))
  cat(sprintf("   Missing playtime: %d (%.1f%%)\n",
              sum(df$playtime_hours == 0 | is.na(df$playtime_hours)),
              100 * mean(df$playtime_hours == 0 | is.na(df$playtime_hours))))
  
  cat("\n")
}

# ================
# MAIN EXECUTION
# ================

main <- function(target_games = TARGET_GAMES, 
                 include_details = TRUE,
                 save_output = TRUE) {
  
  start_time <- Sys.time()
  
  # Collect data
  raw_data <- collect_game_data(target_games, include_details)
  
  # Enrich with calculated variables
  enriched_data <- enrich_for_analysis(raw_data)
  
  # Generate summary
  generate_eda_summary(enriched_data)
  
  # Save output
  if (save_output) {
    filename <- sprintf("data/game_data_for_analysis_%s.csv", 
                        format(Sys.Date(), "%Y%m%d"))
    write.csv(enriched_data, filename, row.names = FALSE)
    
    cat("═══════════════════════════════════════════════════════════════\n")
    cat(sprintf("✓ Dataset saved: %s\n", filename))
    cat(sprintf("✓ Ready for EDA and Shiny development!\n"))
    
    # Also save an RDS for faster loading in R
    rds_filename <- gsub(".csv", ".rds", filename)
    saveRDS(enriched_data, rds_filename)
    cat(sprintf("✓ RDS file saved: %s (faster loading)\n", rds_filename))
  }
  
  end_time <- Sys.time()
  duration <- difftime(end_time, start_time, units = "mins")
  
  cat(sprintf("\n⏱️  Time elapsed: %.2f minutes\n", as.numeric(duration)))
  cat("═══════════════════════════════════════════════════════════════\n\n")
  
  return(enriched_data)
}

# ==============
# EXECUTION
# ==============

# Run the complete pipeline
game_data <- main(target_games = 2000)

# Quick test with smaller sample
# test_data <- main(target_games = 100)

# Load previously saved data (fast)
# game_data <- readRDS("game_data_for_analysis_YYYYMMDD.rds")

# game_id = c(1,2)
# game <- vector("list",length=2)
# for(i in 1:length(game_id)){
#   url <- sprintf("%s/games/%s?key=%s", BASE_URL, game_id[i], RAWG_API_KEY)
#   game[i] <- list(api_call(url))
#   length(game$rating)
#   safe_get(game$rating,0)
# }

