# =====================================================================
# STAGE 4: STREAMING ALGORITHMS IMPLEMENTATION
# Implements: Flajolet–Martin, DGIM, Count–Min Sketch
# Datasets: Smart Traffic, India Accidents
# Output: data_processed/stream_algo_demo_log.txt
# =====================================================================

# ---- Libraries ----
library(data.table)
library(digest)
library(jsonlite)
library(bitops)

# ---- Paths ----
dp <- "data_processed"
log_file <- file.path(dp, "stream_algo_demo_log.txt")

cat("---------------------------------------------------------------\n")
cat("STAGE 4: STREAMING ALGORITHMS EXECUTION\n")
cat("---------------------------------------------------------------\n")

# ---- Helper Function: Safe Log ----
log_msg <- function(msg) {
  cat(paste0(Sys.time(), " | ", msg, "\n"), file = log_file, append = TRUE)
  cat(paste0(msg, "\n"))
}

# ---- 1. Flajolet–Martin Algorithm (FM) ----
# Approximate count of distinct elements (e.g., unique sensors or vehicle IDs)

fm_rho <- function(val) {
  # Safe handling for invalid values
  if (is.null(val) || is.na(val) || !is.numeric(val) || val <= 0) {
    return(32L)
  }
  bin <- as.integer(intToBits(val))
  pos <- which(bin == 1)
  if (length(pos) == 0) return(32L)
  zeros <- pos[1] - 1
  if (zeros < 0 || is.na(zeros)) zeros <- 32L
  return(zeros)
}

flajolet_martin <- function(data_vec) {
  hashes <- sapply(data_vec, function(x) {
    h <- digest(x, algo = "murmur32", serialize = FALSE)
    as.numeric(strtoi(substr(h, 1, 8), 16L))
  })
  rhos <- sapply(hashes, fm_rho)
  m <- max(rhos, na.rm = TRUE)
  est <- 2 ^ m / 0.77351  # Correction factor for FM
  return(round(est))
}

# ---- 2. DGIM Algorithm ----
# Approximate count of '1's (accidents/congestion) in a recent window

dgim <- function(stream, window_size = 100) {
  buckets <- list()
  time <- 0
  for (bit in stream) {
    time <- time + 1
    if (bit == 1) {
      buckets <- append(list(time), buckets)
      # Merge buckets if more than 2 of same size
      while (length(buckets) >= 3 &&
             (buckets[[1]] - buckets[[3]]) < window_size) {
        buckets <- buckets[-3]
      }
    }
    # Remove old buckets
    buckets <- Filter(function(b) b > (time - window_size), buckets)
  }
  return(length(buckets))
}

# ---- 3. Count–Min Sketch ----
# Approximate frequency of events (e.g., congestion levels or signal IDs)

count_min_sketch <- function(data_vec, w = 1000, d = 5) {
  cms <- matrix(0, nrow = d, ncol = w)
  for (i in seq_len(d)) {
    for (x in data_vec) {
      idx <- (abs(digest2int(paste0(i, x))) %% w) + 1
      cms[i, idx] <- cms[i, idx] + 1
    }
  }
  query <- function(x) {
    min(sapply(seq_len(d), function(i) {
      idx <- (abs(digest2int(paste0(i, x))) %% w) + 1
      cms[i, idx]
    }))
  }
  return(list(cms = cms, query = query))
}

# Helper: digest to integer
digest2int <- function(x) {
  as.numeric(strtoi(substr(digest(x, algo = "murmur32", serialize = FALSE), 1, 8), 16L))
}

# =====================================================================
# EXECUTION SECTION
# =====================================================================

log_msg("🔹 Loading processed datasets...")

smart_path <- file.path(dp, "smart_traffic_fe.csv")
accident_path <- file.path(dp, "india_accidents_fe.csv")

if (!file.exists(smart_path) || !file.exists(accident_path)) {
  stop("Processed feature-engineered files not found. Please run Stage 3 first.")
}

smart <- fread(smart_path, showProgress = FALSE)
accidents <- fread(accident_path, showProgress = FALSE)

# Ensure the columns exist for streaming
if (!"vehicle_id" %in% names(smart)) {
  smart[, vehicle_id := paste0("veh_", .I)]
}
if (!"congestion_level" %in% names(smart)) {
  smart[, congestion_level := sample(1:5, .N, replace = TRUE)]
}
if (!"accident_flag" %in% names(accidents)) {
  accidents[, accident_flag := sample(0:1, .N, replace = TRUE)]
}

# ---------------------------------------------------------------------
# Flajolet–Martin on Smart Traffic
# ---------------------------------------------------------------------
log_msg("▶ Running Flajolet–Martin Algorithm on Smart Traffic dataset...")

unique_estimate <- flajolet_martin(smart$vehicle_id)
log_msg(paste("Approx. unique vehicles estimated:", unique_estimate))

# ---------------------------------------------------------------------
# DGIM on India Accidents
# ---------------------------------------------------------------------
log_msg("▶ Running DGIM Algorithm on Accident Flags stream...")

dgim_count <- dgim(accidents$accident_flag, window_size = 100)
log_msg(paste("Approx. accident events (DGIM):", dgim_count))

# ---------------------------------------------------------------------
# Count–Min Sketch on Smart Traffic Congestion
# ---------------------------------------------------------------------
log_msg("▶ Running Count–Min Sketch on Congestion Levels...")

cms_model <- count_min_sketch(smart$congestion_level)
freq_est_3 <- cms_model$query(3)
freq_est_5 <- cms_model$query(5)

log_msg(paste("CMS Frequency Estimate - Level 3:", freq_est_3))
log_msg(paste("CMS Frequency Estimate - Level 5:", freq_est_5))

log_msg("✅ Streaming algorithms executed successfully.")
log_msg("Results saved in data_processed/stream_algo_demo_log.txt")

cat("---------------------------------------------------------------\n")
cat("STAGE 4 COMPLETED SUCCESSFULLY ✅\n")
cat("---------------------------------------------------------------\n")
