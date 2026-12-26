library(dplyr)

#==========================================Data Filtering===============================

rawdata <- read.csv("lichess_2025_9blok_all.csv", header = TRUE)

head(rawdata)

step1 <- rawdata %>% filter(Event == "Rated Rapid game", TimeControl == "600+0")
step2 <- step1 %>% filter(Result %in% c("1-0", "1/2-1/2", "0-1"))
step3 <- step2 %>% filter(Termination %in% c("Normal", "Time forfeit", "Insufficient material"))
step4 <- step3 %>% filter(WhiteTitle != "BOT", BlackTitle != "BOT")
step5 <- step4 %>% filter(!is.na(WhiteElo), !is.na(BlackElo))
step6 <- step5 %>% filter(!is.na(ECO))



games <- step6 %>%
  select(Month, Site, Result, Termination, WhiteElo, BlackElo,
         WhiteID, BlackID, ECO, Opening, UTCDate, UTCTime, Plies, FirstMoves)

games_grouped <- games %>%
  mutate(family = case_when(
    ECO >= "B20" & ECO <= "B99" ~ "Sicilian Defense",
    ECO >= "B10" & ECO <= "B19" ~ "Caro-Kann Defense",
    ECO >= "C00" & ECO <= "C19" ~ "French Defense",
    ECO >= "C50" & ECO <= "C59" ~ "Italian Game",
    ECO >= "C60" & ECO <= "C99" ~ "Ruy Lopez",
    ECO >= "D06" & ECO <= "D69" ~ "Queen's Gambit complex",
    TRUE ~ "Other"
  ))

games_grouped %>% count(family)


games_v3 <- games_grouped %>%
  mutate(
    result = case_when(
      Result == "1-0"     ~ "White win",
      Result == "1/2-1/2" ~ "Draw",
      Result == "0-1"     ~ "Black win"
    ),
    result = factor(result, levels = c("White win", "Draw", "Black win")),
    S_W = case_when(
      Result == "1-0"     ~ 1,
      Result == "1/2-1/2" ~ 0.5,
      Result == "0-1"     ~ 0
    )
  )

#==========================================RQ1 (Table 5)=====================================

rq1 <- games_v3 %>%
  group_by(family) %>%
  summarise(
    n             = n(),
    white_win_pct = round(mean(result == "White win") * 100, 1),
    draw_pct      = round(mean(result == "Draw") * 100, 1),
    black_win_pct = round(mean(result == "Black win") * 100, 1),
    mean_score    = round(mean(S_W), 3)
  )

all_openings <- games_v3 %>%
  summarise(
    family        = "All openings",
    n             = n(),
    white_win_pct = round(mean(result == "White win") * 100, 1),
    draw_pct      = round(mean(result == "Draw") * 100, 1),
    black_win_pct = round(mean(result == "Black win") * 100, 1),
    mean_score    = round(mean(S_W), 3)
  )

rq1 <- rbind(rq1, all_openings)
rq1

sum(games_v3$S_W)

#==========================================RQ2=====================================


games_v4 <- games_v3 %>%
  mutate(
    mean_rating = (WhiteElo + BlackElo) / 2,
    band = cut(mean_rating,
               breaks = c(-Inf, 1200, 1600, 2000, Inf),
               labels = c("<1200", "1200-1599", "1600-1999", ">=2000"),
               right = FALSE)
  )

rq2 <- games_v4 %>%
  group_by(family, band) %>%
  summarise(
    n             = n(),
    white_win_pct = round(mean(result == "White win") * 100, 1),
    draw_pct      = round(mean(result == "Draw") * 100, 1),
    black_win_pct = round(mean(result == "Black win") * 100, 1),
    mean_score    = round(mean(S_W), 3),
    .groups = "drop"
  )

rq2_all <- games_v4 %>%
  group_by(band) %>%
  summarise(
    family        = "All openings",
    n             = n(),
    white_win_pct = round(mean(result == "White win") * 100, 1),
    draw_pct      = round(mean(result == "Draw") * 100, 1),
    black_win_pct = round(mean(result == "Black win") * 100, 1),
    mean_score    = round(mean(S_W), 3),
    .groups = "drop"
  )

rq2 <- rbind(rq2, rq2_all)

rq2 <- rq2 %>%
  mutate(note = case_when(n >= 500 ~ "",
                          n >= 200 ~ "low n",
                          TRUE     ~ "n only"))
as.data.frame(rq2)

xtabs(mean_score ~ family + band, data = rq2)

rq2_gap <- games_v4 %>%
  filter(family != "Other") %>%
  group_by(band, family) %>%
  summarise(score = mean(S_W), .groups = "drop") %>%
  group_by(band) %>%
  summarise(gap = round((max(score) - min(score)) * 100, 1))
rq2_gap

ruy_top <- games_v4 %>% filter(family == "Ruy Lopez", band == ">=2000")
sd(ruy_top$S_W) / sqrt(nrow(ruy_top)) * 100


#=========================================RQ2-B========================================

games_v5 <- games_v4 %>%
  mutate(
    d       = WhiteElo - BlackElo,
    matched = abs(d) <= 50
  )

games_matched <- games_v5 %>% filter(matched)

rq2_matched <- games_matched %>%
  group_by(family, band) %>%
  summarise(
    n             = n(),
    white_win_pct = round(mean(result == "White win") * 100, 1),
    draw_pct      = round(mean(result == "Draw") * 100, 1),
    black_win_pct = round(mean(result == "Black win") * 100, 1),
    mean_score    = round(mean(S_W), 3),
    .groups = "drop"
  )

rq2_matched_all <- games_matched %>%
  group_by(band) %>%
  summarise(
    family        = "All openings",
    n             = n(),
    white_win_pct = round(mean(result == "White win") * 100, 1),
    draw_pct      = round(mean(result == "Draw") * 100, 1),
    black_win_pct = round(mean(result == "Black win") * 100, 1),
    mean_score    = round(mean(S_W), 3),
    .groups = "drop"
  )

rq2_matched <- rbind(rq2_matched, rq2_matched_all)



xtabs(mean_score ~ family + band, data = rq2_matched)
round(xtabs(mean_score ~ family + band, data = rq2_matched) - xtabs(mean_score ~ family + band, data = rq2), 3)
round(xtabs(white_win_pct ~ family + band, data = rq2_matched) - xtabs(white_win_pct ~ family + band, data = rq2), 1)
round(xtabs(draw_pct ~ family + band, data = rq2_matched) - xtabs(draw_pct ~ family + band, data = rq2), 1)
round(xtabs(black_win_pct ~ family + band, data = rq2_matched) - xtabs(black_win_pct ~ family + band, data = rq2), 1)

nrow(games_matched)
xtabs(n ~ family + band, data = rq2_matched)

rq2_matched_gap <- games_matched %>%
  filter(family != "Other") %>%
  group_by(band, family) %>%
  summarise(score = mean(S_W), .groups = "drop") %>%
  group_by(band) %>%
  summarise(gap = round((max(score) - min(score)) * 100, 1))
rq2_matched_gap

#========================================RQ3 (Time forfeit)===========================================

games_v6 <- games_v5 %>%
  mutate(
    time_forfeit = Termination == "Time forfeit",
    outcome_type = factor(if_else(result == "Draw", "Drawn", "Decisive"),
                          levels = c("Decisive", "Drawn"))
  )

rq3_rates <- games_v6 %>%
  group_by(family, band) %>%
  summarise(
    n        = n(),
    draw_pct = round(mean(result == "Draw") * 100, 1),
    tf_pct   = round(mean(time_forfeit) * 100, 1),
    .groups = "drop"
  )

rq3_rates_all <- games_v6 %>%
  group_by(band) %>%
  summarise(
    family   = "All openings",
    n        = n(),
    draw_pct = round(mean(result == "Draw") * 100, 1),
    tf_pct   = round(mean(time_forfeit) * 100, 1),
    .groups = "drop"
  )

rq3_rates <- rbind(rq3_rates, rq3_rates_all)
rq3_rates_all
xtabs(tf_pct ~ family + band, data = rq3_rates)

#========================================RQ3 (Game length)===========================================

rq3_length <- games_v6 %>%
  group_by(family, band, outcome_type) %>%
  summarise(
    n            = n(),
    median_plies = median(Plies),
    iqr_plies    = IQR(Plies),
    .groups = "drop"
  )

rq3_length_all <- games_v6 %>%
  group_by(band, outcome_type) %>%
  summarise(
    family       = "All openings",
    n            = n(),
    median_plies = median(Plies),
    iqr_plies    = IQR(Plies),
    .groups = "drop"
  )

rq3_length <- rbind(rq3_length, rq3_length_all)

rq3_length <- rq3_length %>%
  mutate(
    note         = case_when(n >= 500 ~ "", n >= 200 ~ "low n", TRUE ~ "n only"),
    median_plies = if_else(n < 200, NA, median_plies),
    iqr_plies    = if_else(n < 200, NA, iqr_plies)
  )
rq3_length_all

#========================================Italian Game Length===========================================

italian <- games_v6 %>% filter(family == "Italian Game")
italian$game_length <- ifelse(italian$Plies < 40, "under 40", "40 or more")

italian_length <- italian %>%
  group_by(band, game_length) %>%
  summarise(
    n          = n(),
    mean_score = round(mean(S_W), 3),
    .groups = "drop"
  )
italian_length


#========================================Descriptive Statistics (Tables 2, 3 and 4)===========================================


skew <- function(x) {
  m3 <- mean((x - mean(x))^3)
  s  <- sqrt(mean((x - mean(x))^2))
  m3 / s^3
}

kurt <- function(x) {
  m4 <- mean((x - mean(x))^4)
  s  <- sqrt(mean((x - mean(x))^2))
  m4 / s^4
}

desc_stats <- function(name, x) {
  data.frame(
    variable = name,
    min      = min(x),
    q1       = quantile(x, 0.25, names = FALSE),
    median   = median(x),
    mean     = round(mean(x), 2),
    q3       = quantile(x, 0.75, names = FALSE),
    max      = max(x),
    sd       = round(sd(x), 2),
    skewness = round(skew(x), 2),
    kurtosis = round(kurt(x), 2)
  )
}

desc_all <- rbind(
  desc_stats("WhiteElo",    games_v6$WhiteElo),
  desc_stats("BlackElo",    games_v6$BlackElo),
  desc_stats("mean_rating", games_v6$mean_rating),
  desc_stats("d",           games_v6$d),
  desc_stats("Plies",       games_v6$Plies)
)

desc_family <- rbind(
  games_v6 %>% group_by(family) %>% summarise(n = n(), desc_stats("mean_rating", mean_rating)),
  games_v6 %>% group_by(family) %>% summarise(n = n(), desc_stats("Plies", Plies))
)

desc_all
as.data.frame(desc_family)

#========================================Flow Table (Table 1)===========================================

flow <- data.frame(
  step = c("All games in the CSV file",
           "1. Rated Rapid game, time control 600+0",
           "2. Final result (1-0, draw or 0-1)",
           "3. Normal, time forfeit or insufficient material",
           "4. No BOT players",
           "5. Both ratings present",
           "6. ECO code present"),
  remaining = c(nrow(rawdata), nrow(step1), nrow(step2),
                nrow(step3), nrow(step4), nrow(step5), nrow(step6))
)

flow$removed <- c(NA, -diff(flow$remaining))

flow

nrow(rawdata) / 9
nrow(step1) - nrow(step6)
table(step1$UTCDate[step1$Result == "*"])
table(weekdays(as.Date(step6$UTCDate)))
table(substr(step6$UTCTime, 1, 2))

#========================================Freq Tables===========================================



freq_table <- function(x) {
  y <- as.data.frame(table(x))
  colnames(y) <- c("X", "f")
  n <- sum(y$f)
  y$proportion   <- round(y$f / n, 4)
  y$prop_percent <- round(y$f / n * 100, 2)
  y$cf           <- cumsum(y$f)
  y$cf_percent   <- round(y$cf / n * 100, 2)
  y
}


freq_family      <- freq_table(games_v6$family)
freq_band        <- freq_table(games_v6$band)
freq_result      <- freq_table(games_v6$result)
freq_termination <- freq_table(games_v6$Termination)

freq_family
freq_band
freq_result
freq_termination


ply_class <- cut(games_v6$Plies,
                 breaks = c(0, 20, 40, 60, 80, 100, Inf),
                 labels = c("<20", "20-39", "40-59", "60-79", "80-99", ">=100"),
                 right  = FALSE)
freq_plies <- freq_table(ply_class)
freq_plies

sum(games_v6$Plies == max(games_v6$Plies))
mean(games_v6$Plies[games_v6$Plies < 100])
median(games_v6$Plies[games_v6$Plies < 100])

rating_class <- cut(games_v6$mean_rating,
                    breaks  = seq(400, 2800, by = 200),
                    right   = FALSE,
                    dig.lab = 4)
freq_rating <- freq_table(rating_class)
freq_rating$midpoint <- seq(500, 2700, by = 200)
freq_rating

sum(freq_rating$midpoint * freq_rating$f) / sum(freq_rating$f)

#========================================Graphs===========================================

library(ggplot2)

facet_order <- c("Sicilian Defense", "Italian Game", "French Defense", "Caro-Kann Defense",
                 "Queen's Gambit complex", "Ruy Lopez", "Other", "All openings")

flip_order <- c("All openings", "Other", "Ruy Lopez", "Queen's Gambit complex",
                "Italian Game", "Caro-Kann Defense", "French Defense", "Sicilian Defense")

family_colors <- c("Sicilian Defense" = "#007C83", "Italian Game" = "#DA592E",
                   "French Defense" = "#7061B6", "Caro-Kann Defense" = "#2C70B7",
                   "Queen's Gambit complex" = "#BB376D", "Ruy Lopez" = "#D8920E",
                   "Other" = "#8497A6", "All openings" = "#21354B")

band_colors <- c("<1200" = "lightskyblue", "1200-1599" = "deepskyblue3",
                 "1600-1999" = "dodgerblue4", ">=2000" = "black")

#========================================RQ1 Graphs===========================================

rq1$family <- factor(rq1$family, levels = flip_order)

#========================================Figure 1===========================================

rq1_ring <- rq1 %>% filter(family != "All openings")
rq1_ring$label <- sprintf("%.1f%%", rq1_ring$n / sum(rq1_ring$n) * 100)
rq1_ring$label[rq1_ring$family == "Other"] <- paste0("Other\n", rq1_ring$label[rq1_ring$family == "Other"])
rq1_ring$text_color <- ifelse(rq1_ring$family %in% c("Italian Game", "Ruy Lopez", "Other"), "black", "white")

rq1_middle <- data.frame(family = "Six families", n = sum(rq1_ring$n[rq1_ring$family != "Other"]))
rq1_middle$label <- sprintf("Six families\n%.1f%%", rq1_middle$n / sum(rq1_ring$n) * 100)

p_rq1_ring <- ggplot(data = rq1_ring, mapping = aes(x = 1, y = n, fill = family)) +
  geom_col(width = 2, color = "white", linewidth = 0.7, linejoin = "round") +
  geom_text(aes(x = 1.6, label = label, hjust = ifelse(family == "Ruy Lopez", 0.1, 0.5), vjust = ifelse(family == "Ruy Lopez", 0.9, 0.5)),
            color = rq1_ring$text_color, size = 3.5, position = position_stack(vjust = 0.5)) +
  geom_col(data = rq1_middle, aes(x = 0.5), width = 1, color = "white", linewidth = 0.7, linejoin = "round") +
  geom_text(data = rq1_middle, aes(x = 0.56, label = label), color = "white", size = 3.3, position = position_stack(vjust = 0.5)) +
  scale_fill_manual(values = c(family_colors, "Six families" = "grey30"), breaks = flip_order[8:3]) +
  coord_polar(theta = "y") +
  labs(fill = NULL) +
  theme_void() +
  theme(legend.text = element_text(size = 12))
p_rq1_ring

#========================================Figure 2===========================================

rq1_long <- rbind(
  data.frame(family = rq1$family, result = "White win", pct = rq1$white_win_pct),
  data.frame(family = rq1$family, result = "Draw",      pct = rq1$draw_pct),
  data.frame(family = rq1$family, result = "Black win", pct = rq1$black_win_pct)
)
rq1_long$result <- factor(rq1_long$result, levels = c("Black win", "Draw", "White win"))

p_rq1_shares <- ggplot(data = rq1_long, mapping = aes(x = family, y = pct, fill = result)) +
  geom_col(color = "grey25", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.1f", pct), color = result), size = 2.9, position = position_stack(vjust = 0.5)) +
  scale_fill_manual(breaks = c("White win", "Draw", "Black win"),
                    values = c("White win" = "white", "Draw" = "grey72", "Black win" = "grey15")) +
  scale_color_manual(values = c("White win" = "black", "Draw" = "black", "Black win" = "white"), guide = "none") +
  coord_flip() +
  labs(x = NULL, y = "Share of games (%)", fill = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
p_rq1_shares

#========================================Figure 3===========================================

p_rq1_score <- ggplot(data = rq1, mapping = aes(x = family, y = mean_score, color = family)) +
  geom_hline(yintercept = all_openings$mean_score, color = "grey55") +
  geom_segment(aes(xend = family, y = all_openings$mean_score, yend = mean_score)) +
  geom_point(size = 4) +
  geom_text(aes(label = sprintf("%.3f", mean_score), hjust = ifelse(family == "All openings", -0.2, 0.5)), vjust = -1.1, size = 3.3, color = "black") +
  scale_color_manual(values = family_colors) +
  scale_y_continuous(limits = c(0.49, 0.55), expand = c(0, 0)) +
  coord_flip() +
  labs(x = NULL, y = "White's mean score") +
  theme_minimal() +
  theme(legend.position = "none", plot.margin = margin(6, 14, 6, 6))
p_rq1_score

#========================================RQ2 Graphs===========================================

#========================================Figure 4===========================================

p_rating <- ggplot(data = games_v6, mapping = aes(x = mean_rating, fill = band, weight = 1 / 1000)) +
  geom_histogram(binwidth = 50, boundary = 400, closed = "left", color = "white") +
  scale_fill_manual(values = band_colors) +
  scale_x_continuous(breaks = seq(400, 2800, by = 200)) +
  ylim(0, 80) +
  labs(x = "Mean rating", y = "Games (thousands)", fill = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
p_rating

rating_bars <- table(cut(games_v6$mean_rating, breaks = seq(400, 2800, by = 50), right = FALSE))
sum(rating_bars < 500)

#========================================Figure 5===========================================

rq2_share <- rq2 %>%
  filter(family != "All openings") %>%
  group_by(band) %>%
  mutate(share = round(n / sum(n) * 100, 1)) %>%
  filter(family != "Other") %>%
  mutate(family = factor(family, levels = facet_order))
rq2_share %>% filter(family == "Sicilian Defense")

p_rq2_share <- ggplot(data = rq2_share, mapping = aes(x = band, y = share, color = family, group = family)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_color_manual(values = family_colors) +
  labs(x = "Mean rating band", y = "Share of games in the band (%)", color = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
p_rq2_share

#========================================Figure 6===========================================

rq2_edge <- rq2 %>%
  mutate(edge   = round((mean_score - 0.5) * 100, 1),
         side   = ifelse(edge < 0, "Black ahead", "White ahead"),
         family = factor(family, levels = flip_order))
rq2_edge$panel <- factor(rq2_edge$band, labels = paste0(rq2_gap$band, " (gap: ", sprintf("%.1f", rq2_gap$gap), ")"))

p_rq2_edge <- ggplot(data = rq2_edge, mapping = aes(x = family, y = edge, fill = side)) +
  geom_col(color = "grey20", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.1f", edge), hjust = ifelse(edge < 0, 1.2, -0.2)), size = 3) +
  facet_wrap(~ panel) +
  coord_flip(ylim = c(-2, 7)) +
  scale_y_continuous(breaks = c(0, 2, 4, 6)) +
  scale_fill_manual(values = c("Black ahead" = "grey20", "White ahead" = "white")) +
  labs(x = NULL, y = "White's score minus 50% (percentage points)", fill = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")
p_rq2_edge

#========================================RQ3 Graphs===========================================

#========================================Figure 7===========================================

rq3_short <- games_v6 %>%
  group_by(family, band) %>%
  summarise(short_pct = round(mean(Plies < 40) * 100, 1), .groups = "drop")

rq3_short_all <- games_v6 %>%
  group_by(band) %>%
  summarise(family = "All openings", short_pct = round(mean(Plies < 40) * 100, 1))

rq3_short <- rbind(rq3_short, rq3_short_all)
rq3_short$family <- factor(rq3_short$family, levels = flip_order)

p_rq3_short <- ggplot(data = rq3_short, mapping = aes(x = family, y = short_pct, fill = family)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.1f", short_pct)), hjust = -0.15, size = 3) +
  facet_wrap(~ band) +
  coord_flip() +
  ylim(0, 48) +
  scale_fill_manual(values = family_colors) +
  labs(x = NULL, y = "Games ending before 40 plies (%)") +
  theme_bw() +
  theme(legend.position = "none")
p_rq3_short

#========================================Figure 8===========================================

length_score <- games_v6 %>%
  mutate(length_class = ply_class) %>%
  filter(family != "Other") %>%
  group_by(family, length_class) %>%
  summarise(n = n(), mean_score = round(mean(S_W), 3), .groups = "drop")
length_score$family <- factor(length_score$family, levels = facet_order)
length_score %>% filter(family == "Caro-Kann Defense")
min(length_score$n)

p_rq3_length_score <- ggplot(data = length_score, mapping = aes(x = length_class, y = mean_score, color = family, group = family)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_color_manual(values = family_colors) +
  labs(x = "Game length (plies)", y = "White's mean score", color = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
p_rq3_length_score

#========================================Figure 9===========================================

rq3_low  <- rq3_rates %>% filter(band == "<1200")
rq3_high <- rq3_rates %>% filter(band == ">=2000")

rq3_rates_plot <- rbind(
  data.frame(family = rq3_low$family, type = "Draw",         low = rq3_low$draw_pct, high = rq3_high$draw_pct),
  data.frame(family = rq3_low$family, type = "Time forfeit", low = rq3_low$tf_pct,   high = rq3_high$tf_pct)
)
rq3_rates_plot$family <- factor(rq3_rates_plot$family, levels = flip_order)
rq3_rates_plot$left   <- ifelse(rq3_rates_plot$low < rq3_rates_plot$high, rq3_rates_plot$low, rq3_rates_plot$high)
rq3_rates_plot$right  <- ifelse(rq3_rates_plot$low < rq3_rates_plot$high, rq3_rates_plot$high, rq3_rates_plot$low)

p_rq3_rates <- ggplot(data = rq3_rates_plot, mapping = aes(y = family)) +
  geom_segment(aes(x = low, xend = high, yend = family), color = "grey60", linewidth = 1) +
  geom_point(aes(x = low, fill = "<1200"), shape = 21, size = 3.5) +
  geom_point(aes(x = high, fill = ">=2000"), shape = 21, size = 3.5) +
  geom_text(aes(x = left, label = sprintf("%.1f", left)), hjust = 1.55, size = 3.2) +
  geom_text(aes(x = right, label = sprintf("%.1f", right)), hjust = -0.55, size = 3.2) +
  facet_grid(~ type, scales = "free_x", space = "free_x") +
  scale_x_continuous(expand = c(0, 1.1)) +
  scale_fill_manual(values = band_colors, breaks = c("<1200", ">=2000")) +
  labs(x = "Share of games (%)", y = NULL, fill = "Mean rating") +
  theme_bw() +
  theme(legend.position = "bottom")
p_rq3_rates
