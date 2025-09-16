#!/usr/bin/env Rscript
#Stage 02 — Stitch per-hour min_*.csv -> full minute grid -> FI summary (arctools)

suppressPackageStartupMessages({
  require(data.table)
  require(lubridate)
})

.message <- function(fmt, ...) cat(sprintf(paste0("[02] ", fmt, "\n"), ...))

# ---------- CLI ----------
args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(key, default = NULL) {
  k <- which(args == paste0("--", key))
  if (length(k) == 1 && k < length(args)) args[k + 1] else default
}
usage <- function() {
  cat('
Usage:
  Rscript 02_arctools_FI.r \\
    --deriveddir derived \\
    --outdir out \\
    --id 73557 \\
    [--fi_engine arctools] \\
    [--fi_counts Axis1] \\
    [--tz_local "America/Chicago"]
')
}
if (any(args %in% c("-h","--help","help"))) { usage(); quit(save="no", status=0) }

# ---------- Args ----------
deriveddir <- get_arg("deriveddir")
outdir     <- get_arg("outdir")
id         <- get_arg("id", "run")
fi_engine  <- tolower(get_arg("fi_engine", "arctools"))
fi_counts  <- get_arg("fi_counts", "Axis1")
tz_local   <- get_arg("tz_local", "America/Chicago")

if (is.null(deriveddir) || !dir.exists(deriveddir)) stop("--deriveddir is required and must exist")
if (is.null(outdir)) stop("--outdir is required")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

# ---------- Load minute files ----------
files <- Sys.glob(file.path(deriveddir, "min_*.csv"))
if (!length(files)) stop("No min_*.csv files found in --deriveddir")

.message("Stitching %d minute files …", length(files))
DTlist <- lapply(files, function(f) {
  x <- suppressWarnings(fread(f, showProgress = FALSE))
  if (!("Epoch" %in% names(x))) stop(sprintf("Missing 'Epoch' in %s", basename(f)))
  # Ensure POSIXct Epoch (UTC)
  if (!inherits(x$Epoch, "POSIXct")) {
    suppressWarnings({
      x[, Epoch := {
        if (is.numeric(Epoch)) as.POSIXct(Epoch, origin="1970-01-01", tz="UTC")
        else lubridate::ymd_hms(Epoch, tz="UTC")
      }]
    })
  }
  keep <- intersect(c("Epoch","Axis1","VM"), names(x))
  x[, ..keep]
})
DT <- rbindlist(DTlist, use.names = TRUE, fill = TRUE)
setorder(DT, Epoch)

# Collapse duplicates at minute edges by SUM (counts are additive)
DT <- DT[, .(
  Axis1 = if ("Axis1" %in% names(.SD)) sum(Axis1, na.rm = TRUE) else NA_real_,
  VM    = if ("VM"    %in% names(.SD)) sum(VM,    na.rm = TRUE) else NA_real_
), by = .(Epoch)]
setorder(DT, Epoch)

if (!(fi_counts %in% names(DT))) {
  stop(sprintf("Requested --fi_counts=%s not found (have: %s)", fi_counts, paste(names(DT), collapse=", ")))
}

# Strict 1-min grid, add local time
start_utc <- lubridate::floor_date(min(DT$Epoch, na.rm = TRUE), "minute")
end_utc   <- lubridate::floor_date(max(DT$Epoch, na.rm = TRUE), "minute")
grid <- data.table(Epoch = seq(from = start_utc, to = end_utc, by = "1 min"))
DT <- merge(grid, DT, by = "Epoch", all.x = TRUE)
DT[, Epoch_local := with_tz(Epoch, tz_local)]
DT[, date_local  := as.Date(Epoch_local)]

# ---------- Save counts grid ----------
counts_out <- DT[, { v <- get(fi_counts); .(Epoch, Epoch_local, v) }]
setnames(counts_out, "v", fi_counts)
f_counts <- file.path(outdir, sprintf("counts_%s.csv", id))
fwrite(counts_out, f_counts)
.message("Wrote %s", basename(f_counts))

# ---------- Per-day minutes (placeholder for wear when using arctools engine) ----------
per_day <- DT[, .(n_minutes = sum(!is.na(get(fi_counts)))), by = .(date_local)]
f_pdw <- file.path(outdir, sprintf("per_day_wear_%s.csv", id))
fwrite(per_day, f_pdw)
.message("Wrote %s (placeholder for arctools engine)", basename(f_pdw))

# ---------- FI via arctools (POSIXct local acc_ts, full days, dedup) ----------
if (fi_engine != "arctools") stop("Only arctools engine is enabled in this build.")
if (!requireNamespace("arctools", quietly = TRUE)) stop("arctools is not installed.")

# Keep only full 1440-min local days (non-NA)
DT[, has_val := !is.na(get(fi_counts))]
full_days <- DT[, .(n = sum(has_val)), by = date_local][n == 1440, date_local]
sub <- DT[date_local %in% full_days][order(Epoch_local)]

# If none, fall back to all non-NA minutes (but warn)
if (!nrow(sub)) {
  warning("No full local days found; arctools may return NAs")
  sub <- DT[!is.na(get(fi_counts))][order(Epoch_local)]
}

# Deduplicate local timestamps (exact duplicates), keep POSIXct in local tz
if (nrow(sub)) {
  dup <- duplicated(sub$Epoch_local)
  if (any(dup)) {
    .message("Removed %d duplicate local timestamps before arctools", sum(dup))
    sub <- sub[!dup]
  }
}

vec     <- sub[[fi_counts]]
ts_posx <- sub$Epoch_local
# Make absolutely sure it's POSIXct with tz attribute set to tz_local
if (!inherits(ts_posx, "POSIXct")) ts_posx <- as.POSIXct(ts_posx, tz = tz_local)
attr(ts_posx, "tzone") <- tz_local

# Resolve arctools function & formals
expo <- getNamespaceExports("arctools")
afn_name <- if ("activity_stats" %in% expo) "activity_stats" else
            if ("activity.stats" %in% expo) "activity.stats" else
            stop("arctools does not export activity_stats/activity.stats")
afn <- get(afn_name, envir = asNamespace("arctools"))
fml <- names(formals(afn))

# --- Primary attempt: POSIXct timestamps (your build requires this) ---
args1 <- list()
if ("acc" %in% fml) {
  args1$acc <- vec
} else if (length(fml) >= 1 && nzchar(fml[1])) {
  args1[[fml[1]]] <- vec
} else {
  args1[[1]] <- vec
}
for (nm in c("acc_ts","acc.ts","ts","time","timestamp","acc_time","accTime")) {
  if (nm %in% fml) { args1[[nm]] <- ts_posx; break }
}
for (nm in c("epoch","epoch_sec","epochLength","epoch_len","epochlength")) {
  if (nm %in% fml) { args1[[nm]] <- 60L; break }
}
res <- try(do.call(afn, args1), silent = TRUE)

# --- Fallback: try CHARACTER timestamps if primary fails mysteriously ---
if (inherits(res, "try-error")) {
  ts_char <- format(ts_posx, "%Y-%m-%d %H:%M:%S")
  args2 <- args1
  for (nm in c("acc_ts","acc.ts","ts","time","timestamp","acc_time","accTime")) {
    if (nm %in% names(args2)) { args2[[nm]] <- ts_char; break }
  }
  res <- try(do.call(afn, args2), silent = TRUE)
}
if (inherits(res, "try-error")) {
  stop(paste0("arctools::", afn_name, " failed: ", as.character(res)))
}

# Normalize result and write
sumdf <- if (is.data.frame(res)) res else if (is.list(res)) as.data.frame(as.list(res)) else as.data.frame(as.list(res))
sumdf$id <- id
sumdf$engine <- "arctools"
sumdf$counts_col <- fi_counts
sumdf$start_utc <- as.character(start_utc)
sumdf$end_utc   <- as.character(end_utc)

f_sum <- file.path(outdir, sprintf("fi_summary_%s.csv", id))
fwrite(sumdf, f_sum)
.message("Wrote %s", basename(f_sum))
.message("Done.")
