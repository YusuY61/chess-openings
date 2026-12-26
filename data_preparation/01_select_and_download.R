# =============================================================================
# 01_select_and_download.R
# CTIS 365 Phase II - Data collection (preparation step; run once)
#
# What it does:
#   1. Gets the January-September 2025 file lists of the official Lichess
#      Parquet release on Hugging Face, at the pinned revision de4e636.
#   2. Picks 1 random file per month with the Phase I rule
#      (default RNGkind + set.seed(365)). The result must be the 9 files
#      reported in Phase I.
#   3. Downloads the 9 files to data/raw/ (about 9.15 GB in total; if the
#      connection drops, running the script again resumes the download) and
#      checks the size and SHA-256 hash of every file.
#   4. Writes data/meta/selected_files.csv (manifest) and
#      data/meta/hf_file_list.csv (list of all 596 files).
#
# Note: this script was run on 26 Nov 2026. Running it again downloads the
#   9 files (about 9.15 GB) into data/raw/.
#
# Working directory: the project folder (RStudio sets it when the .Rproj is open).
# Packages: jsonlite (file list), curl (download). SHA-256: base R (tools).
# =============================================================================

suppressPackageStartupMessages({
  library(jsonlite)
  library(curl)
})

REV      <- "de4e636eddf568a9394cc01fb0b9e1da04a6babf"  # pinned revision
DATASET  <- "Lichess/standard-chess-games"
MONTHS   <- sprintf("%02d", 1:9)                          # January-September 2025
RAW_DIR  <- file.path("data", "raw")
META_DIR <- file.path("data", "meta")
dir.create(RAW_DIR,  recursive = TRUE, showWarnings = FALSE)
dir.create(META_DIR, recursive = TRUE, showWarnings = FALSE)

# Selection documented in the Phase I report (Section IV-B): file name and SHA-256
EXPECTED <- data.frame(
  month = MONTHS,
  file = c("train-00006-of-00072.parquet", "train-00033-of-00064.parquet",
           "train-00000-of-00069.parquet", "train-00036-of-00065.parquet",
           "train-00007-of-00067.parquet", "train-00003-of-00065.parquet",
           "train-00035-of-00066.parquet", "train-00030-of-00066.parquet",
           "train-00044-of-00062.parquet"),
  sha256 = c("ad295eabe2a7eaaee2bdefdab81df43dfee0d57beec8f6bb3c84d4ab53d005c9",
             "17998f3efafa2674b0a5a0b6b8eea7ce8c7c41c08c592a3fbf2c0698f5a1cb91",
             "c153596c62701f2268a9646f47566672ebedb8f117476eb3fda42a32c76b7a9a",
             "57ae77c7b62d1bbeec1f0952b961e44d5e35a5c90361bca9870a4eb8b8390bb3",
             "7e5b54abb14fde7a42602ca91384678c1e5e1855e7d330fb72d1cf2eda709bbf",
             "c3d8df17fe6c41be976c786abf1404f80ace443e5f82935a0ff70bf299ab0252",
             "89c73e68774077c0a37dfbefcebd0e987a094d7f1264beed8b81b2cd0a936ee6",
             "7e97ac54f2f853e84a0cd594144b7122da6b36c74589c8cfcf69c9f39c86782b",
             "ed1faad3ddb58d238ba9764d56f8ca545070861d4bbda659ae2e4ada55877ed3"),
  stringsAsFactors = FALSE)

# --- 1. File list of each month (Hugging Face API, pinned revision) ----------
list_month <- function(m) {
  api <- sprintf("https://huggingface.co/api/datasets/%s/tree/%s/data/year%%3D2025/month%%3D%s",
                 DATASET, REV, m)
  x <- fromJSON(api)
  x <- x[x$type == "file", ]
  data.frame(month = m, path = x$path, size = x$size, sha256 = x$lfs$oid,
             stringsAsFactors = FALSE)
}
files <- do.call(rbind, lapply(MONTHS, list_month))
files <- files[order(files$month, files$path), ]          # fixed order -> reproducible selection
write.csv(files, file.path(META_DIR, "hf_file_list.csv"), row.names = FALSE)
cat("Files per month:\n"); print(table(files$month))
cat("Total files:", nrow(files), "\n\n")

# --- 2. Pick 1 file per month (Phase I rule) ---------------------------------
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(365)
sel <- do.call(rbind, lapply(split(files, files$month),
                             function(d) d[sample.int(nrow(d), 1), ]))
sel$file <- basename(sel$path)
print(sel[, c("month", "file", "size")], row.names = FALSE)

# The selection must be identical to the one reported in Phase I
stopifnot(identical(unname(sel$file), EXPECTED$file),
          identical(unname(sel$sha256), EXPECTED$sha256))
cat("\nSelection is identical to Phase I (9 files, same SHA-256).\n\n")

# --- 3. Download (parallel; can resume where it stopped) ---------------------
sel$url  <- sprintf("https://huggingface.co/datasets/%s/resolve/%s/%s", DATASET, REV, sel$path)
sel$dest <- file.path(RAW_DIR, sprintf("2025-%s_%s", sel$month, sel$file))
done <- file.exists(sel$dest) & !is.na(file.size(sel$dest)) & file.size(sel$dest) == sel$size
if (any(!done)) {
  cat("Downloading:", sum(!done), "files ...\n")
  t0  <- Sys.time()
  res <- multi_download(sel$url[!done], sel$dest[!done], resume = TRUE, progress = FALSE)
  print(res[, c("success", "status_code", "destfile")], row.names = FALSE)
  cat("Download time:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
}

# --- 4. Verification: size + SHA-256 -------------------------------------------
sel$bytes_observed  <- file.size(sel$dest)
sel$sha256_observed <- unname(tools::sha256sum(sel$dest))
sel$verified <- sel$bytes_observed == sel$size & sel$sha256_observed == sel$sha256

manifest <- data.frame(
  month           = paste0("2025-", sel$month),
  file            = sel$file,
  local_path      = sel$dest,
  revision        = REV,
  url             = sel$url,
  bytes           = sel$size,
  sha256_expected = sel$sha256,
  sha256_observed = sel$sha256_observed,
  verified        = sel$verified,
  downloaded_on   = format(Sys.Date()),
  r_version       = R.version.string,
  rng_kind        = paste(RNGkind(), collapse = "/"),
  stringsAsFactors = FALSE)
write.csv(manifest, file.path(META_DIR, "selected_files.csv"), row.names = FALSE)
print(manifest[, c("month", "file", "bytes", "verified")], row.names = FALSE)
stopifnot(all(sel$verified))
cat("\nAll files verified. Total:", format(sum(sel$size), big.mark = ","), "bytes\n")
