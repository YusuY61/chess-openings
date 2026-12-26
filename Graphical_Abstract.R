#========================================Graphical Abstract (run Script.R first)===========================================

block_arrow <- function(x1, y1, x2, y2, width, color) {
  len <- sqrt((x2 - x1)^2 + (y2 - y1)^2)
  a <- atan2(y2 - y1, x2 - x1)
  x <- c(0, len - 2.2, len - 2.2, len, len - 2.2, len - 2.2, 0)
  y <- c(width / 2, width / 2, width / 2 + 1.5, 0, -width / 2 - 1.5, -width / 2, -width / 2)
  polygon(x1 + x * cos(a) - y * sin(a), y1 + x * sin(a) + y * cos(a), col = color, lwd = 1.5)
}

dashed_box <- function(x1, x2, y1, y2) {
  a <- seq(0, pi / 2, length.out = 30)
  x <- c(x2 - 5 + 5 * cos(a), x1 + 5 - 5 * sin(a), x1 + 5 - 5 * cos(a), x2 - 5 + 5 * sin(a))
  y <- c(y2 - 5 + 5 * sin(a), y2 - 5 + 5 * cos(a), y1 + 5 - 5 * sin(a), y1 + 5 - 5 * cos(a))
  polygon(x, y, border = "#DA592E", lty = "longdash", lwd = 3)
}

par(mar = c(0, 0, 0, 0))
plot.new()
plot.window(xlim = c(0, 100), ylim = c(0, 60), xaxs = "i", yaxs = "i", asp = 1)
par(cex = min(par("pin") / c(10, 6)))

#========================================Dataset===========================================

dashed_box(0.8, 54.5, 10, 44.5)
text(4, 47, "Dataset", font = 2, cex = 1.3, col = "#2C70B7", adj = 0)
text(13.2, 46.9, paste0("(", format(nrow(games_v6), big.mark = ","), " Lichess rapid games, 2025)"), adj = 0)
text(14.6, 41.7, "Inputs", font = 2, cex = 1.15, col = "#B00020")

block_arrow(1.6, 34.7, 31, 34.7, 7, "#F8CDB0")
text(15, 36.8, "Opening family")
text(15, 34.7, "{Sicilian, Italian, French, Caro-Kann,", cex = 0.85)
text(15, 32.8, "Queen's Gambit, Ruy Lopez, Other}", cex = 0.85)

block_arrow(1.6, 24.7, 31, 24.7, 5, "#E4EB7A")
text(15, 25.8, "Mean rating")
text(15, 23.7, "{<1200, 1200-1599, 1600-1999, 2000+}", cex = 0.85)

block_arrow(1.6, 15.7, 31, 15.7, 5, "#CFD8E6")
text(15, 16.8, "Rating gap")
text(15, 14.7, "{all games, at most 50 points}", cex = 0.85)

rect(31, 11.2, 36.2, 43.3, col = "grey85", border = "#7061B6", lwd = 4)
word <- strsplit("DATA PREPARATION", "")[[1]]
text(33.6, seq(41.8, 12.8, length.out = length(word)), word, font = 2, cex = 1.1, col = "#BB376D")

text(43.6, 33.8, "Outputs", font = 2, cex = 1.15, col = "#B00020")
block_arrow(36.4, 26.5, 54.2, 26.5, 9.6, "#CDD6CF")
text(37.2, c(29.2, 27.1, 25, 22.9), c("- Result (%)", "- White's mean score", "- Game length (plies)", "- Time forfeits (%)"), cex = 0.9, adj = c(0, 0))

#========================================Analysis===========================================

block_arrow(52, 44, 58.2, 49.3, 2.4, "#CDB5E8")
angle <- seq(0, 300, by = 60) * pi / 180
polygon(64 + 6.6 * cos(angle), 52.8 + 6.6 * sin(angle), col = "#CBEBCF", border = "#DA592E", lwd = 3)
text(64, 52.8, "Descriptive\nStatistics", font = 2, col = "#21354B")

block_arrow(54.8, 26.5, 60.5, 26.5, 2.4, "#A9C04F")
dashed_box(60.8, 99.4, 11, 43.5)
text(63.2, 40, "Comparisons", font = 2, cex = 1.3, col = "#007C83", adj = 0)

low <- rq1$mean_score[rq1$family == "Sicilian Defense"]
high <- rq1$mean_score[rq1$family == "Queen's Gambit complex"]
text(63.2, 35.3, "RQ1: Opening families", font = 2, col = "#BB376D", adj = c(0, 0))
text(63.2, 33.1, paste("- Lowest White score: Sicilian,", low), cex = 0.95, adj = c(0, 0))
text(63.2, 31, paste("- Highest White score: Queen's Gambit,", high), cex = 0.95, adj = c(0, 0))

share <- rq2_share$share[rq2_share$family == "Sicilian Defense"]
gap <- rq2_gap$gap
text(63.2, 26.9, "RQ2: Rating bands (<1200 to 2000+)", font = 2, col = "#4F7F1F", adj = c(0, 0))
text(63.2, 24.7, paste0("- Sicilian share of games: ", share[1], "% to ", share[4], "%"), cex = 0.95, adj = c(0, 0))
text(63.2, 22.6, paste0("- Score gap: ", gap[1], " to ", gap[4], " percentage points"), cex = 0.95, adj = c(0, 0))

short <- rq3_short$short_pct[rq3_short$family == "All openings"]
draws <- rq3_rates$draw_pct[rq3_rates$family == "All openings"]
text(63.2, 18.5, "RQ3: Length and endings (<1200 to 2000+)", font = 2, col = "#7061B6", adj = c(0, 0))
text(63.2, 16.3, paste0("- Games under 40 plies: ", short[1], "% to ", short[4], "%"), cex = 0.95, adj = c(0, 0))
text(63.2, 14.2, paste0("- Draws: ", draws[1], "% to ", draws[4], "%"), cex = 0.95, adj = c(0, 0))

block_arrow(52, 10.6, 58.4, 6.6, 2.4, "#A9CBD3")
polygon(c(59.2, 73, 71, 57.2), c(9, 9, 1, 1), col = "#FFE79A", border = "#DA592E", lwd = 3)
text(65.1, 5, "Graphs\n(ggplot2)", font = 2, col = "#21354B")
