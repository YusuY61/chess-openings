#=====Convert all nine files from Phase_2=====
# Arrow reads Parquet. All game filters are in Script.R.
suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
})

OUT_CSV  <- "lichess_2025_9blok_all.csv"
META_DIR <- file.path("data", "meta")

manifest <- read.csv(file.path(META_DIR, "selected_files.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(manifest) == 9, all(manifest$verified))

# Speed category from the Lichess Event label (UltraBullet is checked before Bullet)
speed_of <- function(event) {
  case_when(
    grepl("UltraBullet",    event, fixed = TRUE) ~ "UltraBullet",
    grepl("Bullet",         event, fixed = TRUE) ~ "Bullet",
    grepl("Blitz",          event, fixed = TRUE) ~ "Blitz",
    grepl("Rapid",          event, fixed = TRUE) ~ "Rapid",
    grepl("Classical",      event, fixed = TRUE) ~ "Classical",
    grepl("Correspondence", event, fixed = TRUE) ~ "Correspondence",
    TRUE ~ "Other")
}

# movetext -> SAN moves only ("e4 e5 Nf3 ...")
clean_moves <- function(mt) {
  s <- gsub("\\{[^}]*\\}", " ", mt, perl = TRUE)              # comments: { [%clk ..] [%eval ..] }
  s <- gsub("[0-9]+\\.(\\.\\.)?", " ", s, perl = TRUE)        # move numbers: "1." and "1..."
  s <- gsub("(1-0|0-1|1/2-1/2|\\*)\\s*$", " ", s, perl = TRUE) # result token at the end
  s <- gsub("[?!]+", "", s, perl = TRUE)                        # annotation marks: "Bc4?!" -> "Bc4"
  trimws(gsub("\\s+", " ", s, perl = TRUE))
}

to_hms_text <- function(t) {                                  # hms -> "HH:MM:SS"
  s <- round(as.numeric(t))
  sprintf("%02d:%02d:%02d", s %/% 3600, (s %% 3600) %/% 60, s %% 60)
}

summaries <- list()
parts     <- list()

for (i in seq_len(nrow(manifest))) {
  t0   <- Sys.time()
  path <- manifest$local_path[i]
  mon  <- manifest$month[i]
  ds   <- open_dataset(path)

  # --- 1. File summary: total games, speed distribution, time span ----------
  ev    <- ds |> select(Event, UTCDate, UTCTime) |> collect()
  spd   <- table(factor(speed_of(ev$Event),
                        levels = c("UltraBullet", "Bullet", "Blitz", "Rapid",
                                   "Classical", "Correspondence", "Other")))
  start <- as.POSIXct(ev$UTCDate, tz = "UTC") + as.numeric(ev$UTCTime)

  # Read every game. Keep both rating changes too.
  g <- as.data.frame(read_parquet(path))
  stopifnot(nrow(g) == nrow(ev))

  # --- 3. Plies and FirstMoves ------------------------------------------------
  san          <- clean_moves(g$movetext)
  g$Plies      <- ifelse(san == "", 0L, lengths(strsplit(san, " ", fixed = TRUE)))
  g$FirstMoves <- ifelse(san == "", "", sub("^((\\S+ ){0,5}\\S+).*$", "\\1", san, perl = TRUE))
  # Check: Lichess adds one clock comment to every half-move -> the two counts should almost always match
  n_clk        <- (nchar(g$movetext, "bytes") - nchar(gsub("[%clk ", "", g$movetext, fixed = TRUE), "bytes")) / 6
  g$movetext   <- NULL

  g$Month   <- mon
  g$UTCDate <- format(g$UTCDate, "%Y-%m-%d")
  g$UTCTime <- to_hms_text(g$UTCTime)
  parts[[i]] <- g

  summaries[[i]] <- data.frame(
    month = mon, file = manifest$file[i], n_total_games = nrow(ev),
    n_ultrabullet = spd[["UltraBullet"]], n_bullet = spd[["Bullet"]], n_blitz = spd[["Blitz"]],
    n_rapid = spd[["Rapid"]], n_classical = spd[["Classical"]],
    n_correspondence = spd[["Correspondence"]], n_other = spd[["Other"]],
    n_exported = nrow(g),
    block_start_utc = format(min(start), "%Y-%m-%d %H:%M:%S"),
    block_end_utc   = format(max(start), "%Y-%m-%d %H:%M:%S"),
    block_hours     = round(as.numeric(difftime(max(start), min(start), units = "hours")), 2),
    plies_equal_clock_count_pct = round(100 * mean(n_clk == g$Plies), 3),
    stringsAsFactors = FALSE)

  cat(sprintf("%s | %s | total %s games | exported %s | %.1f s\n", mon, manifest$file[i],
              format(nrow(ev), big.mark = ","), format(nrow(g), big.mark = ","),
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  rm(ev, g, san, n_clk, start); invisible(gc())
}

games <- do.call(rbind, parts)
stopifnot(nrow(games) == 12642762)
rm(parts)
invisible(gc())

# --- 4. Anonymise usernames (same player = same number) ------------------------
players <- sort(unique(c(games$White, games$Black)), method = "radix")
set.seed(365)
player_id <- sample.int(length(players))
games$WhiteID <- player_id[match(games$White, players)]
games$BlackID <- player_id[match(games$Black, players)]
games$White <- NULL
games$Black <- NULL

# No title -> empty text instead of NA, so that filter(WhiteTitle != "BOT") works directly
games$WhiteTitle[is.na(games$WhiteTitle)] <- ""
games$BlackTitle[is.na(games$BlackTitle)] <- ""

games <- games |>
  select(Month, Site, Event, TimeControl, Result, Termination,
         WhiteElo, BlackElo, WhiteRatingDiff, BlackRatingDiff, WhiteTitle, BlackTitle, WhiteID, BlackID,
         ECO, Opening, UTCDate, UTCTime, Plies, FirstMoves)

# --- 5. Write --------------------------------------------------------------------
write.csv(games, OUT_CSV, row.names = FALSE)
file_summary <- do.call(rbind, summaries)
write.csv(file_summary, file.path(META_DIR, "file_summary.csv"), row.names = FALSE)

cat("\nWritten:", OUT_CSV, "|", format(nrow(games), big.mark = ","), "rows |",
    round(file.size(OUT_CSV) / 1024^2, 1), "MB\n")
cat("Distinct players:", format(length(players), big.mark = ","), "\n\n")
print(file_summary, row.names = FALSE)
cat("\n")
print(sessionInfo())
