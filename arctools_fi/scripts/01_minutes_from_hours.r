#scripts/01_minutes_from_hours.r
#Stage 01 — From hourly .sensor.csv → minute-level counts files (min_*.csv)
# - If Axis1/VM already present → aggregate to 1-min by SUM and write min_*.
# - If raw X/Y/Z present and 'agcounts' is available → compute counts@epoch (default 60s).
# - Output: one minute-level CSV per input file in --deriveddir.

suppressPackageStartupMessages({
  require(data.table)
  require(lubridate)
})

.message <- function(fmt, ...) cat(sprintf(paste0("[01] ", fmt, "\n"), ...))

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(key, default = NULL) {
  k <- which(args == paste0("--", key))
  if (length(k) == 1 && k < length(args)) args[k + 1] else default
}

usage <- function() {
  cat("
Usage:
  Rscript 01_minutes_from_hours.r \\
    --inputdir  path/to/hourly_csvs \\
    --deriveddir path/to/derived        # where min_*.csv go \\
    [--file_glob \"*.sensor.csv\"]      # glob within inputdir \\
    [--tz_local \"America/Chicago\"]    # local tz for naming/logs \\
    [--epoch 60]                        # minute epoch (sec)

Notes:
 - Accepts inputs with either (Axis1[,Axis2,Axis3,VM]) or raw (X,Y,Z).
 - If raw X/Y/Z and 'agcounts' is installed, computes counts@epoch.
")
}

# ----- Help flag (safe) -----
if (any(args %in% c("-h","--help","help"))) { usage(); quit(save="no", status=0) }

# ----- Args -----
inputdir   <- get_arg("inputdir")
deriveddir <- get_arg("deriveddir")
file_glob  <- get_arg("file_glob", "*.sensor.csv")
tz_local   <- get_arg("tz_local", "America/Chicago")
epoch_sec  <- as.integer(get_arg("epoch", "60"))

stopifnot(!is.null(inputdir), dir.exists(inputdir))
if (is.null(deriveddir)) stop("--deriveddir is required")
dir.create(deriveddir, showWarnings = FALSE, recursive = TRUE)

files <- Sys.glob(file.path(inputdir, file_glob))
if (!length(files)) stop("No files matched in --inputdir with --file_glob")

# =========================
# Helpers (robust versions)
# =========================
normalize_names <- function(nms) tolower(gsub("[^a-z0-9]", "", nms))

pick_ts_col <- function(nms) {
  # 1) Direct common variants
  direct <- c(
    "HEADER_TIMESTAMP","HEADER_TIME_STAMP","TimeStamp","Timestamp","Time","DateTime",
    "Date","Local Time","Timestamp (UTC)","StartTime","Start Time","Start_Time"
  )
  idx <- which(nms %in% direct)
  if (length(idx)) return(nms[idx[1]])
  # 2) Normalized canonical names
  nn  <- normalize_names(nms)
  pri <- c("headertimestamp","headertimestampsec","timestamp","time","datetime",
           "date","epoch","timestamputc","timeutc","localtime","datetimelocal","starttime")
  hit <- which(nn %in% pri)
  if (length(hit)) return(nms[hit[1]])
  # 3) Fallback regex
  cand_idx <- grep("(time|date|epoch|stamp)", nn, perl=TRUE)
  if (length(cand_idx)) return(nms[cand_idx[1]])
  NA_character_
}

parse_ts <- function(v) {
  if (inherits(v, "integer64")) v <- as.numeric(v)
  if (is.numeric(v)) {
    vmax <- suppressWarnings(max(v, na.rm = TRUE))
    if (is.finite(vmax)) {
      if (vmax > 1e12)   return(as.POSIXct(v/1000, origin="1970-01-01", tz="UTC")) # ms
      if (vmax > 1e9)    return(as.POSIXct(v,      origin="1970-01-01", tz="UTC")) # sec
    }
    v <- as.character(v)
  }
  ts <- suppressWarnings(lubridate::ymd_hms(v, tz="UTC"))
  if (all(is.na(ts))) {
    ts <- suppressWarnings(lubridate::parse_date_time(
      v,
      orders = c(
        "Ymd HMS","Ymd HM","Ymd HMSz","Ymd HMSOS","Ymd",
        "mdY HMS","mdY HM","mdY HMSOS","mdY",
        "dmy HMS","dmy HM","dmy HMSOS","dmy",
        "YmdHMS","YmdHMSOS","YmdTz","YmdT","YmdTZ"
      ),
      tz = "UTC"
    ))
  }
  ts
}

has_agcounts <- function() suppressWarnings(requireNamespace("agcounts", quietly = TRUE))

estimate_hz <- function(TS) {
  d <- as.numeric(diff(TS), units = "secs")
  d <- d[is.finite(d) & d > 0]
  if (!length(d)) return(NA_real_)
  hz <- suppressWarnings(round(1 / stats::median(d, na.rm = TRUE)))
  if (!is.finite(hz) || hz <= 0) NA_real_ else hz
}

agcounts_counts <- function(raw_df, epoch_sec) {
  if (!has_agcounts()) stop("agcounts is not installed; cannot compute counts from raw acceleration")
  ns <- asNamespace("agcounts")
  f_name <- if ("calculate_counts" %in% getNamespaceExports("agcounts")) "calculate_counts" else
            if ("get_counts" %in% getNamespaceExports("agcounts"))        "get_counts"        else
            stop("agcounts installed but no calculate_counts() or get_counts() found")
  fun <- get(f_name, envir = ns)
  fml <- names(formals(fun))

  args <- list()
  if ("raw" %in% fml) {
    args$raw <- raw_df
  } else if (all(c("x","y","z") %in% fml)) {
    args$x <- raw_df$x; args$y <- raw_df$y; args$z <- raw_df$z
    if ("time" %in% fml) args$time <- raw_df$time
  } else if ("acc" %in% fml) {
    args$acc <- as.matrix(raw_df[, c("X","Y","Z")])
    if ("time" %in% fml) args$time <- raw_df$Time
  } else if ("xyz" %in% fml) {
    args$xyz <- as.matrix(raw_df[, c("X","Y","Z")])
    if ("time" %in% fml) args$time <- raw_df$Time
  } else if ("data" %in% fml) {
    args$data <- raw_df
  } else {
    args[[1]] <- as.matrix(raw_df[, c("X","Y","Z")])
  }

  # Epoch parameter name variants
  for (nm in c("epoch","epoch_sec","epoch_len","epochLength","epochlength")) {
    if (nm %in% fml) { args[[nm]] <- epoch_sec; break }
  }
  # Frequency (Hz) if accepted
  if ("hz" %in% fml) {
    hz <- estimate_hz(raw_df$Time)
    if (is.finite(hz)) args$hz <- hz
  }

  .message("agcounts::%s using args: %s", f_name, paste(names(args), collapse=", "))
  cc <- try(do.call(fun, args), silent = TRUE)
  if (inherits(cc, "try-error")) stop(sprintf("agcounts::%s failed: %s", f_name, as.character(cc)))

  Axis1 <- NULL; VM <- NULL
  if (is.data.frame(cc)) {
    if ("Axis1" %in% names(cc)) Axis1 <- cc$Axis1
    if (is.null(Axis1) && "axis1" %in% names(cc)) Axis1 <- cc$axis1
    if ("VM" %in% names(cc)) VM <- cc$VM
    if (is.null(VM) && "vm" %in% names(cc)) VM <- cc$vm
    if (is.null(Axis1) && ncol(cc) == 1 && is.numeric(cc[[1]])) Axis1 <- cc[[1]]
  } else if (is.list(cc)) {
    if (!is.null(cc$Axis1)) Axis1 <- cc$Axis1
    if (is.null(Axis1) && !is.null(cc$axis1)) Axis1 <- cc$axis1
    if (is.null(Axis1) && length(cc)) {
      cand <- cc[[1]]
      if (is.data.frame(cand)) {
        if ("Axis1" %in% names(cand)) Axis1 <- cand$Axis1
        if (is.null(Axis1) && "axis1" %in% names(cand)) Axis1 <- cand$axis1
        if ("VM" %in% names(cand)) VM <- cand$VM
        if (is.null(VM) && "vm" %in% names(cand)) VM <- cand$vm
        if (is.null(Axis1) && ncol(cand) == 1 && is.numeric(cand[[1]])) Axis1 <- cand[[1]]
      }
    }
  } else if (is.numeric(cc)) {
    Axis1 <- as.numeric(cc)
  }
  if (is.null(Axis1)) stop("Could not extract Axis1 from agcounts result")
  list(Axis1 = Axis1, VM = VM)
}

# =========================
# Process each file
# =========================
for (f in files) {
  base <- basename(f)
  .message("Reading: %s", base)
  DT <- suppressWarnings(fread(f, showProgress = FALSE, nThread = 2L))
  if (!nrow(DT)) { .message("SKIP empty: %s", base); next }

  # --- Timestamp detection & parsing (robust) ---
  cn <- names(DT)
  tscol <- pick_ts_col(cn)
  if (is.na(tscol)) {
    .message("Could not find a timestamp column. Headers were: %s", paste(head(cn, 20), collapse=", "))
    stop(sprintf("No timestamp column found in %s", base))
  }
  .message("Using timestamp column: %s", tscol)
  TS <- parse_ts(DT[[tscol]])

  # If parse quality < 70%, try other time-like columns
  good <- mean(!is.na(TS)); if (!is.finite(good)) good <- 0
  if (good < 0.7) {
    nn <- normalize_names(cn)
    cand_idx <- grep("(time|date|epoch|stamp)", nn, perl=TRUE)
    tried <- match(tscol, cn)
    cand_idx <- setdiff(cand_idx, tried)
    for (j in cand_idx) {
      TS2 <- parse_ts(DT[[cn[j]]]); g2 <- mean(!is.na(TS2)); if (!is.finite(g2)) g2 <- 0
      if (g2 > good) { TS <- TS2; tscol <- cn[j]; good <- g2 }
      if (good >= 0.7) break
    }
    .message("Fallback timestamp column: %s (coverage=%.1f%%)", tscol, 100*good)
  }
  if (all(is.na(TS))) {
    .message("Failed to parse timestamps from candidate column: %s", tscol)
    stop(sprintf("Failed to parse timestamps in %s", base))
  }

  # Build UTC minute epochs and key for later aggregation
  DT[, Epoch := lubridate::floor_date(TS, unit = "minute")]
  setkey(DT, Epoch)

  # --- Decide mode: already counts vs raw accel ---
  has_axis1 <- "Axis1" %in% names(DT)
  has_vm    <- "VM"    %in% names(DT) || "Vector.Magnitude" %in% names(DT)
  has_raw   <- all(c("X","Y","Z") %in% names(DT)) ||
               all(c("AccelerometerX","AccelerometerY","AccelerometerZ") %in% names(DT)) ||
               all(c("Acceleration.X","Acceleration.Y","Acceleration.Z") %in% names(DT))

  out <- NULL

  if (has_axis1) {
    # Aggregate to minute by SUM (counts are additive).
    ax1 <- "Axis1"
    vmn <- if ("VM" %in% names(DT)) "VM" else if ("Vector.Magnitude" %in% names(DT)) "Vector.Magnitude" else NULL
    agg <- DT[, .(
      Axis1 = sum(get(ax1), na.rm = TRUE),
      VM    = if (!is.null(vmn)) sum(get(vmn), na.rm = TRUE) else NA_real_
    ), by = .(Epoch)]
    out <- agg[order(Epoch)]
  } else if (has_raw && has_agcounts()) {
    .message("Computing counts with agcounts@%ds: %s", epoch_sec, base)

    xcol <- if ("X" %in% names(DT)) "X" else if ("AccelerometerX" %in% names(DT)) "AccelerometerX" else "Acceleration.X"
    ycol <- if ("Y" %in% names(DT)) "Y" else if ("AccelerometerY" %in% names(DT)) "AccelerometerY" else "Acceleration.Y"
    zcol <- if ("Z" %in% names(DT)) "Z" else if ("AccelerometerZ" %in% names(DT)) "AccelerometerZ" else "Acceleration.Z"

    # --- Clean & prepare raw stream for agcounts ---
    ax <- as.numeric(DT[[xcol]]); ay <- as.numeric(DT[[ycol]]); az <- as.numeric(DT[[zcol]])
    time_posix <- TS

    ok <- is.finite(as.numeric(time_posix)) & is.finite(ax) & is.finite(ay) & is.finite(az)
    dropped <- sum(!ok, na.rm = TRUE)
    if (dropped > 0) .message("Dropped %d rows with non-finite time/x/y/z before agcounts", dropped)

    ax <- ax[ok]; ay <- ay[ok]; az <- az[ok]; time_posix <- time_posix[ok]
    if (length(ax) < 2) { .message("Too few clean samples; SKIP %s", base); next }

    # collapse duplicate timestamps by mean and enforce strict monotonic increase
    raw_sec <- data.table(Time = time_posix, X = ax, Y = ay, Z = az)[
      , .(X = mean(X), Y = mean(Y), Z = mean(Z)), by = .(Time)]
    setorder(raw_sec, Time)

    # drop any non-increasing steps (defensive for agcounts' seq() logic)
    d <- diff(as.numeric(raw_sec$Time))
    keep <- c(TRUE, d > 0)
    if (any(!keep)) .message("Removed %d non-increasing timestamp rows before agcounts", sum(!keep))
    raw_sec <- raw_sec[keep]
    if (nrow(raw_sec) < 2) { .message("Not enough monotonic samples; SKIP %s", base); next }

    # Build a raw_df with names that satisfy different agcounts forks
    raw_df <- data.frame(
      time     = raw_sec$Time,                 # POSIXct (forks require POSIXct here)
      time_sec = as.numeric(raw_sec$Time),     # numeric helper (some forks peek)
      Time     = raw_sec$Time,                 # POSIXct duplicate
      X = raw_sec$X, Y = raw_sec$Y, Z = raw_sec$Z,
      x = raw_sec$X, y = raw_sec$Y, z = raw_sec$Z
    )

    # Call agcounts; if it still errors, skip this hour (don’t kill the whole run)
    res <- try(agcounts_counts(raw_df = raw_df, epoch_sec = epoch_sec), silent = TRUE)
    if (inherits(res, "try-error")) {
      .message("agcounts failed on %s; SKIP hour. Reason: %s", base, as.character(res))
      next
    }

    # Align counts to unique minute epochs
    mins <- sort(unique(DT$Epoch))
    n <- min(length(mins), length(res$Axis1))
    out <- data.table(
      Epoch = mins[seq_len(n)],
      Axis1 = as.numeric(res$Axis1[seq_len(n)]),
      VM    = if (!is.null(res$VM)) as.numeric(res$VM[seq_len(n)]) else NA_real_
    )
  } else {
    stop(sprintf("Neither Axis1/VM nor raw X,Y/Z present (or agcounts not installed) in %s", base))
  }

  # Write minute file
  out[, Epoch_local := lubridate::with_tz(Epoch, tz = tz_local)]
  setcolorder(out, c("Epoch","Epoch_local","Axis1","VM"))
  ofile <- file.path(deriveddir, sprintf("min_%s", base))
  fwrite(out, ofile)
  .message("Wrote %s rows → %s", nrow(out), basename(ofile))
}

.message("Done.")
